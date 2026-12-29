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
  An interrupt before the load ends at `cancelled` instead (`cancelled/0`).
* The journal is a named ETS table. It is created by
  `beamtalk_workspace_install_job_sup` with the workspace supervisor as heir,
  so it outlives a restart of the job supervisor; the wrapper that monitors a
  job (`beamtalk_workspace_install_job`) outlives the job and calls
  `recover/1` when the job is gone. If the wrapper is gone too, the edit executor has
  another process `adopt/0` the entries and recover them (BT-6965).
* `recover/1` applies the rule from what is live, not from what was
  intended (see `rule/1`).

Every install path the job runs journals through this module (BT-5943): the
method save (`beamtalk_repl_loader_methods`) drives `open/1`/`mark/2` itself;
file load, inline class load, protocol load, reload, rewrite, `newClass:at:`
and `save-class` (`beamtalk_repl_loader_{,reload,rewrite,newclass}`) call
`install/2`, which runs the same sequence of markers and the same rule for a
step that carries its own post-load work (`sources`, `track`, `log`).

A class removal loads nothing, and its commit is the drop of the class's row. It
runs through `remove_class/3` with a rule of its own (BT-7208): while the class
exists nothing was removed, and once it is gone the rest of the removal is
finished (`recover_removal/1`).

**Not covered: an edit of several modules.** A rename, a method rename and a protocol
edit install one class after another, each with a journal entry of its own. A job
that dies between two of them leaves the ones before it changed and the ones after it
not, with no ChangeLog entry for the whole. Nothing a user does ends a job there: an
interrupt after the first load lets it finish. Only the job's deadline and memory
bound (`beamtalk_workspace_install_job`) or a kill do.

Nor is the undo of an added method (`beamtalk_workspace_revert`): a job that dies after the
method is removed and before its entries are retired leaves them pending, and a flush would
write the method. To undo it again finishes the job.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([
    ensure_table/1,
    markers/0,
    open/1,
    mark/2,
    cancelled/0,
    close/1,
    recover/1,
    keepers/0,
    adopt/0,
    drop/1,
    entries/0,
    has_entries/1,
    note/3,
    install/2,
    remove_class/3,
    store_sources/1,
    log_change/1,
    is_installing/1
]).

-export_type([marker/0, step/0, id/0, outcome/0, finish_removal/1]).

-define(TABLE, beamtalk_workspace_install_journal).

-type marker() :: journaled | cancelled | loaded | activating | activated | stored | logged.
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
    %% Recovery runs after the job is gone. The executor holds its slot until
    %% the recovery has finished, but with no executor (a unit test) or a class
    %% process's edit a newer edit may have replaced the module in between: only
    %% a live md5 equal to one of these two is this step's to finish or undo.
    md5_before => binary() | undefined,
    %% The merged class sources to store: `{ClassKey, Source}`.
    sources := [{binary(), string() | binary()}],
    %% What the ChangeLog entry is written from, and what the signature
    %% generation is rolled back from (the method-save path).
    method_info => map(),
    %% `activate_module/4`'s third and fourth arguments for a module the
    %% install path loads with them (`beamtalk_repl_loader_support:load_class_binary/5`
    %% notes the second one before it loads).
    source_path => string() | undefined,
    newly_non_leaf => [binary()],
    %% Other bookkeeping that follows the store and that recovery must repeat, so it may be done
    %% twice (the protocol sources `beamtalk_workspace_meta` tracks, the signature of a method
    %% that is gone).
    track => fun(() -> ok),
    %% The ChangeLog entry of a path that is not a method save: `emit` writes it, and the
    %% entries of `class` tell whether it did (so a job killed between writing it and marking
    %% `logged` does not write it twice).
    log => #{
        emit := fun(() -> beamtalk_repl_loader_changelog_entries:emit_result()),
        class := binary()
    },
    %% The process that recovers the entry if the job dies: the job's wrapper, or the one
    %% that took its place (`adopt/0`).
    wrapper => pid(),
    %% Whether the job was for a request that may save, and for which turn (ADR 0169 Decision 4).
    save_mark => beamtalk_refactor_support:save_mark(),
    %% The step's ChangeLog entries (`logged/1`) when it was opened: a job killed between
    %% writing its entry and marking `logged` must not have it written twice.
    logged_before => [non_neg_integer()],
    capture => term(),
    side => instance | class,
    %% A class removal (`remove_class/3`): the class, and the rest of its removal.
    removes => atom(),
    finish => finish_removal(term())
}.

%% Finish the removal of a class whose row is dropped. `recorded`: its ChangeLog entry is
%% written already.
-type finish_removal(T) :: fun((record | recorded) -> T).

-type outcome() ::
    discarded
    | rolled_forward
    | removed
    | superseded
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
            Step1 = with_logged_before(with_md5(Step0)),
            Step = Step1#{
                wrapper => beamtalk_workspace_install_job:wrapper(),
                %% Recovery runs in another process, and its entry is for the same request.
                save_mark => beamtalk_refactor_support:save_mark()
            },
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

-doc """
The calling job was interrupted before it claimed its commit, so the step that it was about to
load is undone when it ends. The module that is live does not tell: it is the same as the step's
when the edit changes nothing of the code.
""".
-spec cancelled() -> ok.
cancelled() ->
    _ =
        ets:whereis(?TABLE) =/= undefined andalso
            ets:select_replace(?TABLE, [
                {{'$1', self(), journaled, '$2'}, [], [{{'$1', self(), cancelled, '$2'}}]}
            ]),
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

-doc "Whether a step that has not loaded its module yet defines the class `ClassName`.".
-spec is_installing(atom()) -> boolean().
is_installing(ClassName) ->
    Name = atom_to_binary(ClassName),
    lists:any(
        fun({_Id, _Owner, Marker, #{classes := Classes}}) ->
            Marker =:= journaled andalso
                lists:member(Name, beamtalk_repl_loader_support:class_keys(Classes))
        end,
        entries()
    ).

-doc "Whether `Owner` left an entry behind.".
-spec has_entries(pid()) -> boolean().
has_entries(Owner) ->
    ets:whereis(?TABLE) =/= undefined andalso
        ets:match_object(?TABLE, {'_', Owner, '_', '_'}, 1) =/= '$end_of_table'.

-doc """
The live processes that still see to an entry: a job, or the process that recovers what
a dead one left. An entry without either has nobody.
""".
-spec keepers() -> [pid()].
keepers() ->
    Pids = lists:append([
        [Owner | [Wrapper || #{wrapper := Wrapper} <- [Step]]]
     || {_Id, Owner, _Marker, Step} <- entries()
    ]),
    [Pid || Pid <- lists:usort(Pids), is_process_alive(Pid)].

-doc """
Make the calling process the one that recovers every entry, and answer the entries' (dead)
owners. Only for when there are no `keepers/0`.

Limit: until the new process has called this, it is no keeper. If the executor is killed
in that moment, the next executor starts a second recovery, and both replay the entries.
""".
-spec adopt() -> [pid()].
adopt() ->
    lists:usort([
        begin
            ok = note(Id, wrapper, self()),
            Owner
        end
     || {Id, Owner, _Marker, _Step} <- entries()
    ]).

-doc "Give up an entry (as `entries/0` answers it) that cannot be recovered.".
-spec drop({id(), pid(), marker(), step()}) -> ok.
drop({Id, _Owner, Marker, #{module := Module}}) ->
    ?LOG_ERROR(
        "Install recovery given up: the class may be loaded without its source stored",
        #{module => Module, marker => Marker, domain => [beamtalk, runtime]}
    ),
    close(Id).

-doc "Add `Key` to a journaled step (a value only known once the load has started).".
-spec note(id(), atom(), term()) -> ok.
note(undefined, _Key, _Value) ->
    ok;
note(Id, Key, Value) ->
    case ets:lookup(?TABLE, Id) of
        [{Id, Owner, Marker, Step}] ->
            _ = ets:insert(?TABLE, {Id, Owner, Marker, maps:put(Key, Value, Step)}),
            ok;
        [] ->
            ok
    end.

-doc """
Run one install the way every path except the method save runs it: journal
`Step`, call `Load(Journal)` (which loads the module and answers `{ok,
NewlyNonLeafSuperclasses}` or `{error, Reason}`), activate, store the step's
sources, write its ChangeLog entry, and mark each point as it is reached.
`Load` is given the journal id so a load that learns something recovery needs
(`note/3`) before the module is live can record it.

Answers `{ok, Warnings}` or `{load_error, Reason}` (nothing took effect, and what
the caller noted before the load is its own to undo).

If the install raises, the entry stays for the job's wrapper, which finishes an
install whose module is live and undoes one whose module is not (BT-7208).
""".
-spec install(step(), fun((id()) -> {ok, [binary()]} | {error, term()})) ->
    {ok, [binary()]} | {load_error, term()}.
install(Step0, Load) ->
    Journal = open(Step0),
    Answer =
        case Load(Journal) of
            {ok, NewlyNonLeaf} ->
                Step = maps:put(newly_non_leaf, NewlyNonLeaf, Step0),
                ?MODULE:mark(Journal, loaded),
                ?MODULE:mark(Journal, activating),
                ok = activate(Step),
                ?MODULE:mark(Journal, activated),
                ok = store_sources(Step),
                ?MODULE:mark(Journal, stored),
                Warnings = log_change(Step),
                ?MODULE:mark(Journal, logged),
                {ok, Warnings};
            {error, Reason} ->
                {load_error, Reason}
        end,
    close(Journal),
    Answer.

-doc """
Run the removal of `ClassName` from its commit on: `Drop()` drops the class's row, and
`Finish(record)` does what is left (its code, its derived facts, its stored source, its
ChangeLog entry). `Drop` raises if it removed nothing. If the job ends after `Drop`,
recovery calls `Finish`, so all that `Finish` does may be done twice, except for the
ChangeLog entry (`recorded`).
""".
-spec remove_class(atom(), fun(() -> ok), finish_removal(T)) -> T.
remove_class(ClassName, Drop, Finish) ->
    Journal = open(#{
        module => ClassName,
        classes => [],
        sources => [],
        removes => ClassName,
        finish => Finish
    }),
    try
        ok = Drop()
    catch
        Class:Reason:Stack ->
            close(Journal),
            erlang:raise(Class, Reason, Stack)
    end,
    Answer = Finish(record),
    close(Journal),
    Answer.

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
store_sources(#{sources := Sources} = Step) ->
    lists:foreach(
        fun({Key, Source}) -> beamtalk_repl_loader_support:store_class_source(Key, Source) end,
        Sources
    ),
    case Step of
        #{track := Track} -> Track();
        _ -> ok
    end.

-doc """
Write the step's ChangeLog entry (best effort, as in the forward path). Returns
the reply warnings for an entry that was not recorded.
""".
-spec log_change(step()) -> [binary()].
log_change(#{method_info := MethodInfo}) ->
    beamtalk_repl_loader_methods:changelog_warnings(
        beamtalk_repl_loader_changelog_entries:emit_change_entry(MethodInfo)
    );
log_change(#{log := #{emit := Emit}}) ->
    beamtalk_repl_loader_methods:changelog_warnings(Emit());
log_change(_Step) ->
    [].

%%% The recovery rule

-spec recover_entry({reference(), pid(), marker(), step()}) -> outcome().
recover_entry({Id, _Owner, Marker, Step}) ->
    Outcome =
        try
            case Step of
                #{save_mark := Mark} ->
                    beamtalk_refactor_support:with_save_mark(Mark, fun() ->
                        recover_step(Marker, Step)
                    end);
                _ ->
                    recover_step(Marker, Step)
            end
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

-spec recover_step(marker(), step()) -> outcome().
recover_step(_Marker, #{removes := _} = Step) -> recover_removal(Step);
recover_step(Marker, Step) -> guarded_rule(Marker, Step).

%% The rule of a class removal: its commit is the drop of the class's row. The markers say
%% nothing here, since a job can die inside the drop.
-spec recover_removal(step()) -> outcome().
recover_removal(#{removes := ClassName, finish := Finish, logged_before := Before} = Step) ->
    case beamtalk_class_registry:class_exists(ClassName) of
        true ->
            discarded;
        false ->
            Log =
                case logged(Step) of
                    Before -> record;
                    _ -> recorded
                end,
            case Finish(Log) of
                %% A define brought the class back meanwhile.
                retry -> superseded;
                _ -> removed
            end
    end.

%% Under the edit executor no other edit runs between the job's death and the
%% end of its recovery; without one, another edit of the class may have landed
%% in between. What is live decides
%% whether this entry is still ours: the journaled module (`md5`) means finish
%% it; the module as it was before the step (`md5_before`) means it never
%% loaded, so `rule/2` discards it; anything else is a newer edit's code, which
%% this entry must not overwrite, store over or roll back.
-spec guarded_rule(marker(), step()) -> outcome().
guarded_rule(cancelled, Step) ->
    discard(Step);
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
%%                      otherwise nothing took effect: undo what the edit
%%                      noted before the load and drop the entry
%%   cancelled          interrupted before the load: the same undo
%%                      (`guarded_rule/2`)
%%   loaded|activating  the class is live: run `activate_module/2` once, then
%%                      store and log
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
rule(Marker, Step) when Marker =:= loaded; Marker =:= activating ->
    ok = activate(Step),
    rule(activated, Step);
rule(activated, Step) ->
    ok = store_sources(Step),
    rule(stored, Step);
rule(stored, #{logged_before := Before} = Step) ->
    case logged(Step) of
        Before -> log_recovered(Step);
        %% The job died between writing the entry and marking it.
        _ -> rolled_forward
    end;
rule(stored, Step) ->
    log_recovered(Step);
rule(logged, _Step) ->
    rolled_forward.

%% `activate_module/4` as the install path called it: the one place that knows
%% the arguments, so the forward path and recovery cannot differ.
-spec activate(step()) -> ok.
activate(#{module := Module, classes := Classes} = Step) ->
    beamtalk_repl_loader_activate:activate_module(
        Module,
        Classes,
        maps:get(source_path, Step, undefined),
        maps:get(newly_non_leaf, Step, [])
    ).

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
with_logged_before(Step) ->
    maps:put(logged_before, logged(Step), Step).

%% The pending ChangeLog entries that change when the step's entry is written, by sequence
%% number. Not a count, and not only the new ones: the removal of something that was never in a
%% file retires the entries that added it, and writes none.
-spec logged(step()) -> [non_neg_integer()].
logged(#{method_info := #{class_name := ClassNameBin, selector := SelectorBin}}) ->
    entries_where(fun(E) ->
        beamtalk_workspace_changelog:entry_class(E) =:= ClassNameBin andalso
            beamtalk_workspace_changelog:entry_selector(E) =:= SelectorBin
    end);
logged(#{log := #{class := ClassNameBin}}) ->
    entries_where(fun(E) -> beamtalk_workspace_changelog:entry_class(E) =:= ClassNameBin end);
logged(#{removes := ClassName}) ->
    entries_where(fun(E) ->
        beamtalk_workspace_changelog:entry_class(E) =:= atom_to_binary(ClassName)
    end);
logged(_Step) ->
    [].

-spec entries_where(fun((term()) -> boolean())) -> [non_neg_integer()].
entries_where(Match) ->
    try
        [
            beamtalk_workspace_changelog:entry_seq(E)
         || E <- beamtalk_workspace_changelog:active_entries(), Match(E)
        ]
    catch
        _:_ -> []
    end.

-spec live_md5(atom()) -> binary() | undefined.
live_md5(Module) ->
    try
        erlang:get_module_info(Module, md5)
    catch
        error:badarg -> undefined
    end.

-spec heir_option(pid() | undefined) -> [{heir, pid(), term()}].
heir_option(Heir) when is_pid(Heir) -> [{heir, Heir, install_journal}];
heir_option(_) -> [].
