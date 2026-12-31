%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_callback_impl).
-behaviour(beamtalk_workspace_callback).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The workspace's implementation of `beamtalk_workspace_callback` (BT-4895).

`beamtalk_workspace_callback:install/1` registers this module. Each callback
goes straight to the module that owns the behaviour — the loader, the rewrite
mechanism, or the ChangeLog entry builders — so no callback takes more than one
hop beyond this module. The few callbacks whose logic lives in
`beamtalk_repl_eval` (evaluate-in-context, method compile / precheck /
removal) forward there.
""".

-ifdef(TEST).
-export([structured_error/1]).
-endif.

-export([
    reload_class_file/2,
    eval_with_self/2,
    compile_method/7,
    precheck_method/4,
    remove_method/5,
    rewrite_sites/2,
    validate_sites/2,
    emit_rewrite_change_entry/2,
    capture_class_removal_snapshot/1,
    emit_remove_class_change_entry/4,
    report_late_hot_reload_failure/3,
    installs_class/1,
    with_class_edit_lock/2,
    commit_class_removal/3,
    claim_commit/0,
    with_free_class_edit_lock/3,
    with_discovered_classes_edit_lock/2
]).

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_repl_loader.hrl").

-spec reload_class_file(string(), atom()) -> {ok, [map()]} | {error, term()}.
reload_class_file(Path, ExpectedClassName) ->
    structured_error(beamtalk_repl_loader_reload:reload_class_file(Path, ExpectedClassName)).

-spec eval_with_self(term(), binary() | string()) -> {ok, term()} | {error, term()}.
eval_with_self(Self, Source) ->
    beamtalk_repl_eval:eval_with_self(Self, Source).

-spec compile_method(
    binary(),
    atom() | binary(),
    binary(),
    durable | ephemeral,
    binary(),
    human | agent,
    instance | class
) -> {ok, binary()} | {error, term()}.
compile_method(ClassNameBin, Selector, Source, Intent, Author, AuthorKind, Side) ->
    Was = beamtalk_workspace_lint:text(ClassNameBin),
    Result = beamtalk_repl_eval:compile_method(
        ClassNameBin, Selector, Source, Intent, Author, AuthorKind, Side
    ),
    case Result of
        {ok, _} ->
            Name = beamtalk_repl_protocol:to_binary(Selector),
            Recorded = beamtalk_repl_ops_browse:method_source(ClassNameBin, Side, Name),
            By = {Author, AuthorKind},
            beamtalk_refactor_support:note_warnings(
                beamtalk_workspace_lint:notes(ClassNameBin, Was, {Side, Name}, By) ++
                    beamtalk_workspace_layout:recorded_note(Source, Recorded, By)
            );
        {error, _} ->
            ok
    end,
    structured_error(Result).

-spec precheck_method(binary(), atom() | binary(), binary(), instance | class) ->
    {ok, term()} | {error, term()}.
precheck_method(ClassNameBin, Selector, Source, Side) ->
    structured_error(beamtalk_repl_eval:precheck_method(ClassNameBin, Selector, Source, Side)).

%% A failure crossing this boundary becomes a `#beamtalk_error{}` so the
%% runtime re-raises readable text instead of formatting a raw Erlang term
%% (BT-5882; known shapes change kind/class, e.g. `reload_failed` on the
%% receiver becomes `file_not_found` on `File`). `class_not_found` keeps its
%% raw shape: the runtime pattern-matches it to name the classes the file
%% still defines.
-spec structured_error({ok, T} | {error, term()}) -> {ok, T} | {error, term()}.
structured_error({error, {class_not_found, _, _, _}} = Err) ->
    Err;
structured_error({error, no_workspace} = Err) ->
    Err;
structured_error({error, #beamtalk_error{}} = Err) ->
    Err;
structured_error({error, Reason} = Err) ->
    %% An unrecognised reason passes through unchanged so the runtime's own
    %% fallback keeps adding class/operation context.
    case beamtalk_repl_errors:is_known_error_reason(Reason) of
        true -> {error, beamtalk_repl_errors:ensure_structured_error(Reason)};
        false -> Err
    end;
structured_error(Other) ->
    Other.

-spec remove_method(binary(), atom() | binary(), instance | class, binary(), human | agent) ->
    {ok, binary()} | {error, term()}.
remove_method(ClassNameBin, Selector, Side, Author, AuthorKind) ->
    beamtalk_repl_eval:remove_method(
        ClassNameBin, Selector, Side, allow_stdlib, {Author, AuthorKind}
    ).

-spec rewrite_sites(
    beamtalk_repl_loader_rewrite:rewrite_site() | undefined,
    [beamtalk_repl_loader_rewrite:rewrite_site()]
) -> {ok, beamtalk_repl_loader_rewrite:rewrite_result()} | {error, term()}.
rewrite_sites(DefinitionSite, ReferenceSites) ->
    beamtalk_repl_loader_rewrite:rewrite_sites(DefinitionSite, ReferenceSites).

-spec validate_sites(
    beamtalk_repl_loader_rewrite:rewrite_site() | undefined,
    [beamtalk_repl_loader_rewrite:rewrite_site()]
) -> ok | {error, term()}.
validate_sites(DefinitionSite, ReferenceSites) ->
    beamtalk_repl_loader_rewrite:validate_sites(DefinitionSite, ReferenceSites).

-spec emit_rewrite_change_entry(map(), beamtalk_repl_loader_rewrite:rewrite_result()) ->
    beamtalk_workspace_callback:emit_result().
emit_rewrite_change_entry(Spec, RewriteResult) ->
    ?ENTRIES:emit_rewrite_change_entry(Spec, RewriteResult).

-spec capture_class_removal_snapshot(binary()) -> map().
capture_class_removal_snapshot(ClassNameBin) ->
    ?ENTRIES:capture_class_removal_snapshot(ClassNameBin).

-spec emit_remove_class_change_entry(binary(), map(), binary(), human | agent) ->
    beamtalk_workspace_callback:emit_result() | {appended, non_neg_integer()}.
emit_remove_class_change_entry(ClassNameBin, Snapshot, Author, AuthorKind) ->
    ?ENTRIES:emit_remove_class_change_entry(ClassNameBin, Snapshot, Author, AuthorKind).

-spec report_late_hot_reload_failure(atom(), pid(), {error, term()}) -> ok.
report_late_hot_reload_failure(ModuleName, Pid, {error, {left_suspended, _}} = Failure) ->
    beamtalk_repl_loader_activate:report_late_suspended(ModuleName, Pid, Failure);
report_late_hot_reload_failure(_ModuleName, _Pid, _Failure) ->
    ok.

-spec installs_class(atom()) -> boolean().
installs_class(ClassName) ->
    beamtalk_workspace_install_journal:is_installing(ClassName).

-spec with_class_edit_lock(atom(), fun(() -> T)) -> T.
with_class_edit_lock(ClassName, Fun) ->
    %% BT-5955: `removeFromSystem` is one edit of the single writer (ADR 0157 A2).
    Keys = beamtalk_repl_loader_support:module_class_keys(ClassName),
    case beamtalk_workspace_edit_executor:run(#{keys => Keys}, Fun) of
        {ok, Result} -> Result;
        {error, Busy} -> beamtalk_error:raise(Busy)
    end.

%% The commit of a removal (BT-7208): claimed, so an interrupt that comes later answers that
%% the class is gone, and journaled, so a job that dies has the rest of the removal finished.
-spec commit_class_removal(atom(), fun(() -> ok), fun((record | recorded) -> T)) -> T.
commit_class_removal(ClassName, Drop, Finish) ->
    beamtalk_workspace_install_journal:remove_class(ClassName, Drop, fun(Log) ->
        Result = Finish(Log),
        ok = confirm_source_dropped(ClassName),
        Result
    end).

%% The runtime drops a removed class's stored source with a cast to `beamtalk_workspace_meta`.
%% A call from this same process is served after that cast, so the drop has landed before the
%% edit ends and the next edit of the class reads the source as gone. It only orders the drop:
%% a slow server must not fail the edit that ran.
-spec confirm_source_dropped(atom()) -> ok.
confirm_source_dropped(ClassName) ->
    try beamtalk_workspace_meta:get_class_source(beamtalk_workspace_edit_executor:key(ClassName)) of
        _ -> ok
    catch
        exit:Reason ->
            ?LOG_WARNING("Class edit: could not confirm the stored-source update", #{
                domain => [beamtalk, runtime], class => ClassName, reason => Reason
            }),
            ok
    end.

-spec claim_commit() -> ok.
claim_commit() ->
    beamtalk_workspace_install_job:claim_commit().

%% A `ClassBuilder` registration as an edit of the single writer (ADR 0157 A2,
%% BT-5956, BT-5957). It runs inside the builder actor's 5 s call, so it must not
%% wait behind a long edit: it queues with a deadline below that call's, and past
%% it is refused with the workspace's structured busy error ("nothing changed,
%% try again"), removed from the queue in the same step (BT-5844). It is excluded
%% from a rename or removal of its class or superclass because both are edits of
%% the same single writer (BT-5850); sibling registrations under one superclass
%% simply queue behind each other (BT-5858). The deadline counts from `StartedAt`,
%% when the registration began, so the time it already spent waiting for a rename
%% of its superclass (BT-6558) comes off it; with none left it does not queue.
-spec with_free_class_edit_lock([atom()], fun(() -> T), integer()) -> T.
with_free_class_edit_lock(ClassNames, Fun, StartedAt) ->
    Left = registration_deadline() - (erlang:monotonic_time(millisecond) - StartedAt),
    Wait =
        case Left > 0 of
            true -> {deadline, Left};
            false -> no_wait
        end,
    Edit = #{keys => ClassNames, wait => Wait},
    %% A registration is one change of the class's row, so an interrupt that comes once it runs is
    %% too late.
    Register = fun() ->
        ok = claim_commit(),
        Fun()
    end,
    case beamtalk_workspace_edit_executor:run(Edit, Register) of
        {ok, Result} -> Result;
        {error, Refusal} -> beamtalk_error:raise(Refusal)
    end.

%% How long a registration may queue. Below the builder actor's 5000 ms call, so
%% the refusal is answered before that call times out; the application key lets
%% a test shorten it.
-spec registration_deadline() -> pos_integer().
registration_deadline() ->
    application:get_env(beamtalk_workspace, registration_deadline_ms, 4500).

-spec with_discovered_classes_edit_lock(
    fun(() -> {[atom() | binary()], P}), fun((P) -> T)
) -> T.
with_discovered_classes_edit_lock(Discover, Fun) ->
    beamtalk_repl_loader_support:edit_discovered_module_classes(
        Discover, Fun, fun beamtalk_error:raise/1
    ).
