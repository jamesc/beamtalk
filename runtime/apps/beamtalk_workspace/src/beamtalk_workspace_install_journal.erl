%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_install_journal).

%%% **DDD Context:** Workspace Context

-moduledoc """
The install journal and its recovery rule (ADR 0157, stage A1b, BT-5927).

An install has no transaction: the class is live as soon as
`code:load_binary/3` returns (the module's `on_load` runs `register_class/0`),
and the source store and the ChangeLog entry come after. A job that dies
between those steps (a crash, a node-level kill, the job's memory bound or
deadline, a hot-reload failure) leaves loaded code and stored source
disagreeing. Nothing can be rolled back, so recovery rolls **forward**.

This module is the one place that knows the journal format and the rule:

* The job calls `open/1` before the load and `mark/2` as each step completes.
  The markers follow what is live, not what the code calls a step
  (`markers/0`): `journaled` (before the load) → `loaded` (`load_binary`
  returned, hot reload not started) → `activating` (`activate_module` entered)
  → `activated` → `stored` → `logged`. A job that finishes calls `close/1`.
* The journal is a named ETS table. It is created by
  `beamtalk_workspace_install_job_sup` with the workspace supervisor as heir,
  so it outlives a restart of the job supervisor; the wrapper that monitors a
  job (`beamtalk_workspace_install_job`) outlives the job and calls
  `recover/1` when the job is gone.
* `recover/1` applies the rule from what is live, not from what was
  intended (see `rule/1`).

Only the method-save path (`beamtalk_repl_loader_methods`) journals so far; the
other sites that store source after a load share the shape and take the same
`open/1` once their post-load steps are expressed as a `step()`.
""".

-include_lib("kernel/include/logger.hrl").

-export([
    ensure_table/1,
    markers/0,
    open/1,
    mark/2,
    close/1,
    recover/1,
    entries/0,
    has_entries/1,
    store_sources/1,
    log_change/1
]).

-export_type([marker/0, step/0, id/0, outcome/0]).

-define(TABLE, beamtalk_workspace_install_journal).

-type marker() :: journaled | loaded | activating | activated | stored | logged.
-type id() :: reference() | undefined.

-type step() :: #{
    %% The loaded module and the classes it defines (the `activate_module/2` argument).
    module := atom(),
    classes := [map()],
    %% `beam_lib:md5/1` of the binary being loaded: the evidence of whether a
    %% job that died inside `code:load_binary/3` got as far as loading.
    binary => binary(),
    md5 => binary(),
    %% The module's md5 when the step was opened (`undefined`: not loaded).
    %% Recovery runs after the job's lock is released, so a newer edit may have
    %% replaced the module in between: only a live md5 equal to one of these
    %% two is this step's to finish or undo.
    md5_before => binary() | undefined,
    %% The merged class sources to store: `{ClassKey, Source}`.
    sources := [{binary(), string() | binary()}],
    %% What the ChangeLog entry is written from, and what the signature
    %% generation is rolled back from.
    method_info := map(),
    %% ChangeLog entries for the class and selector when the step was opened:
    %% a job killed between writing its entry and marking `logged` must not
    %% have it written twice.
    logged_before => non_neg_integer(),
    capture := term(),
    side := instance | class
}.

-type outcome() ::
    discarded
    | rolled_forward
    | superseded
    | {activation_failed, term()}
    | {failed, term()}.

%%% Public API

-doc "The markers in order. The one list: `mark/2` and the rule both read it.".
-spec markers() -> [marker()].
markers() -> [journaled, loaded, activating, activated, stored, logged].

-doc """
Create the journal table if it is not there. `Heir` receives it if its owner
dies (`undefined` for none).
""".
-spec ensure_table(pid() | undefined) -> ok.
ensure_table(Heir) ->
    case ets:whereis(?TABLE) of
        undefined ->
            Opts = [named_table, public, set, {write_concurrency, true}],
            try
                _ = ets:new(?TABLE, heir_option(Heir) ++ Opts),
                ok
            catch
                %% Lost the creation race to another process.
                error:badarg -> ok
            end;
        _ ->
            ok
    end.

-doc """
Journal a step before its load. A no-op (`undefined`) outside an install job:
with no wrapper there is nothing to recover it.
""".
-spec open(step()) -> id().
open(Step0) ->
    case beamtalk_workspace_install_job:in_job() andalso ets:whereis(?TABLE) =/= undefined of
        true ->
            Step = with_logged_before(with_md5(Step0)),
            Id = make_ref(),
            true = ets:insert(?TABLE, {Id, self(), journaled, Step}),
            Id;
        false ->
            undefined
    end.

-doc "Record that the step reached `Marker`.".
-spec mark(id(), marker()) -> ok.
mark(undefined, _Marker) ->
    ok;
mark(Id, Marker) ->
    _ = ets:update_element(?TABLE, Id, {3, Marker}),
    ok.

-doc "The step finished (or failed before anything took effect); forget it.".
-spec close(id()) -> ok.
close(undefined) ->
    ok;
close(Id) ->
    _ = ets:delete(?TABLE, Id),
    ok.

-doc "Every journal entry, for tests and the operator view.".
-spec entries() -> [{id(), pid(), marker(), step()}].
entries() ->
    case ets:whereis(?TABLE) of
        undefined -> [];
        _ -> ets:tab2list(?TABLE)
    end.

-doc "Whether `Owner` left an entry behind.".
-spec has_entries(pid()) -> boolean().
has_entries(Owner) ->
    ets:whereis(?TABLE) =/= undefined andalso
        ets:match_object(?TABLE, {'_', Owner, '_', '_'}, 1) =/= '$end_of_table'.

-doc """
Apply the recovery rule to every entry the (now dead) `Owner` job left, oldest
marker last, and drop them. Never raises: a failing recovery is logged and
reported as `{failed, Reason}`.
""".
-spec recover(pid()) -> [outcome()].
recover(Owner) ->
    case ets:whereis(?TABLE) of
        undefined ->
            [];
        _ ->
            Entries = ets:match_object(?TABLE, {'_', Owner, '_', '_'}),
            [recover_entry(E) || E <- Entries]
    end.

-doc """
Store the step's merged class sources. The forward path and recovery both call
this, so the two cannot disagree on what "stored" means.
""".
-spec store_sources(step()) -> ok.
store_sources(#{sources := Sources}) ->
    lists:foreach(
        fun({Key, Source}) -> beamtalk_repl_loader_support:store_class_source(Key, Source) end,
        Sources
    ).

-doc """
Write the step's ChangeLog entry (best effort, as in the forward path). Returns
the reply warnings for an entry that was not recorded.
""".
-spec log_change(step()) -> [binary()].
log_change(#{method_info := MethodInfo}) ->
    beamtalk_repl_loader_methods:changelog_warnings(
        beamtalk_repl_loader_changelog_entries:emit_change_entry(MethodInfo)
    ).

%%% The recovery rule

-spec recover_entry({reference(), pid(), marker(), step()}) -> outcome().
recover_entry({Id, _Owner, Marker, Step}) ->
    Outcome =
        try
            under_class_lock(Step, fun() -> guarded_rule(Marker, Step) end)
        catch
            Class:Reason:Stack ->
                ?LOG_ERROR(
                    "Install recovery failed",
                    #{
                        marker => Marker,
                        module => maps:get(module, Step),
                        error_class => Class,
                        reason => Reason,
                        stack => Stack,
                        domain => [beamtalk, runtime]
                    }
                ),
                {failed, {Class, Reason}}
        end,
    close(Id),
    Outcome.

%% The job's death released its class lock before recovery took it again, so
%% another edit of the class may have landed in between. What is live decides
%% whether this entry is still ours: the journaled module (`md5`) means finish
%% it; the module as it was before the step (`md5_before`) means it never
%% loaded, so `rule/2` discards it; anything else is a newer edit's code, which
%% this entry must not overwrite, store over or roll back.
-spec guarded_rule(marker(), step()) -> outcome().
guarded_rule(Marker, #{module := Module, md5 := Md5} = Step) ->
    Live = live_md5(Module),
    case Live =:= Md5 orelse (Marker =:= journaled andalso Live =:= maps:get(md5_before, Step)) of
        true ->
            rule(Marker, Step);
        false ->
            ?LOG_WARNING(
                "Install recovery: the class was changed again; the interrupted edit is dropped",
                #{module => Module, marker => Marker, domain => [beamtalk, runtime]}
            ),
            superseded
    end.

%% The rule, from what is live:
%%
%%   journaled          the job may have died inside `code:load_binary/3`:
%%                      equal md5 means it loaded, so continue as `loaded`;
%%                      otherwise nothing took effect: roll the signature
%%                      generation back and drop the entry
%%   loaded|activating  the class is live: run `activate_module/2` once, then
%%                      store and log; an activation error is a failed
%%                      activation (BT-5015): no store, no ChangeLog, roll back
%%   activated          store, then log
%%   stored             log
%%   logged             nothing (autoflush and recheck are best effort and are
%%                      not repeated)
-spec rule(marker(), step()) -> outcome().
rule(journaled, #{module := Module, md5 := Md5} = Step) ->
    case live_md5(Module) of
        Md5 -> rule(loaded, Step);
        _ -> discard(Step)
    end;
rule(Marker, #{module := Module, classes := Classes} = Step) when
    Marker =:= loaded; Marker =:= activating
->
    case beamtalk_repl_loader_activate:activate_module(Module, Classes) of
        ok ->
            rule(activated, Step);
        {error, Reason} ->
            rollback_signature(Step),
            ?LOG_ERROR(
                "Install recovery: activation failed after the load",
                #{module => Module, reason => Reason, domain => [beamtalk, runtime]}
            ),
            {activation_failed, Reason}
    end;
rule(activated, Step) ->
    ok = store_sources(Step),
    rule(stored, Step);
rule(stored, #{method_info := MethodInfo, logged_before := Before} = Step) ->
    case logged_count(MethodInfo) > Before of
        %% The job died between writing the entry and marking it.
        true -> rolled_forward;
        false -> log_recovered(Step)
    end;
rule(stored, Step) ->
    log_recovered(Step);
rule(logged, _Step) ->
    rolled_forward.

-spec log_recovered(step()) -> outcome().
log_recovered(Step) ->
    %% No caller is waiting for these warnings: the original one was told the
    %% job died.
    lists:foreach(
        fun(W) ->
            ?LOG_WARNING("Install recovery: ChangeLog", #{
                warning => W, domain => [beamtalk, runtime]
            })
        end,
        log_change(Step)
    ),
    rolled_forward.

-spec discard(step()) -> outcome().
discard(Step) ->
    rollback_signature(Step),
    discarded.

-spec rollback_signature(step()) -> ok.
rollback_signature(#{method_info := #{class_name := ClassNameBin, selector := SelectorBin}} = Step) ->
    beamtalk_repl_loader_recheck:rollback_signature_generation(
        ClassNameBin, SelectorBin, maps:get(side, Step), maps:get(capture, Step)
    );
rollback_signature(_Step) ->
    ok.

%%% Internal

-spec with_md5(step()) -> step().
with_md5(#{binary := Binary} = Step) ->
    {ok, {_Module, Md5}} = beam_lib:md5(Binary),
    Before = live_md5(maps:get(module, Step)),
    maps:put(md5_before, Before, maps:put(md5, Md5, maps:remove(binary, Step)));
with_md5(Step) ->
    Step.

-spec with_logged_before(step()) -> step().
with_logged_before(#{method_info := MethodInfo} = Step) ->
    maps:put(logged_before, logged_count(MethodInfo), Step).

-spec logged_count(map()) -> non_neg_integer().
logged_count(#{class_name := ClassNameBin, selector := SelectorBin}) ->
    try
        length([
            E
         || E <- beamtalk_workspace_changelog:active_entries(),
            beamtalk_workspace_changelog:entry_class(E) =:= ClassNameBin,
            beamtalk_workspace_changelog:entry_selector(E) =:= SelectorBin
        ])
    catch
        _:_ -> 0
    end.

-spec live_md5(atom()) -> binary() | undefined.
live_md5(Module) ->
    try
        erlang:get_module_info(Module, md5)
    catch
        error:badarg -> undefined
    end.

%% Recovery holds the classes' edit locks, as the install it finishes did. The
%% lock server is the one place that knows whether the job's death released
%% them (it monitors its holder).
-spec under_class_lock(step(), fun(() -> T)) -> T.
under_class_lock(#{classes := Classes}, Fun) ->
    case whereis(beamtalk_workspace_class_lock) of
        undefined ->
            Fun();
        _ ->
            beamtalk_workspace_class_lock:with_classes(
                beamtalk_repl_loader_support:class_lock_keys(Classes), Fun
            )
    end.

-spec heir_option(pid() | undefined) -> [{heir, pid(), term()}].
heir_option(Heir) when is_pid(Heir) -> [{heir, Heir, install_journal}];
heir_option(_) -> [].
