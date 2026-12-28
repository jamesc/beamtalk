%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_refactor_support).

%%% **DDD Context:** Object System Context

-moduledoc """
Shared guards and change-log helpers for the live-refactoring primitives.

Leaf module: depends on nothing in `beamtalk_behaviour_intrinsics`,
`beamtalk_class_refactor` or `beamtalk_selector_refactor`, all of which call
into it. It holds only what two or more of those modules need:

* reentrancy guards: `refuse_in_own_constructor/2`,
  `require_class_responsive/3` (BT-4262, BT-4290);
* capability guards: `require_class_capability/3`,
  `require_method_capability/3`;
* removal change-log helpers: `has_runtime_class_fun/2`,
  `capture_class_removal_snapshot/1`, `log_class_removal/3`,
  `current_author_context/0`;
* the rename pipeline shared by class rename (`beamtalk_class_refactor`) and
  method rename (`beamtalk_selector_refactor`): `raise_if_colliding/2`,
  `rename_collision_error/3`, `rename_rewrite_failed_error/5` and
  `log_rename_change/3`, each parameterised by class-or-selector, and
  `invalid_new_name_error/4`, the refusal of a new name that is not a name
  (BT-5728).

Extracted from `beamtalk_behaviour_intrinsics` (BT-4703); the code moved
verbatim.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export_type([author/0, session_author/0]).

%% The audit author of an edit: the name and whether a human or an agent made it
%% (ADR 0082). Passed to every ChangeLog-recording primitive as an argument
%% (ADR 0157); `current_author_context/0` resolves it once, where a request
%% enters, and is the only reader of the caller's process dictionary.
-type author() :: {binary(), human | agent}.

%% Who a session acts for: a person's name, or an agent's (ADR 0169). It travels
%% with a message, a `fork' and a spawn, where a bare name has always meant a person.
-type person_or_agent() :: binary() | {agent, binary()}.

%% The same, for a request of a connection whose access grant has no `save' (ADR 0169
%% Decision 4). The mark is part of who the work is for, so it goes wherever the author goes.
%% It says that no file may be written for it; it does not stop evaluated code from doing so.
-type session_author() :: person_or_agent() | {no_save, person_or_agent() | undefined}.

%% The session author an actor message or `fork` carried in (BT-5842).
-define(PROPAGATED_AUTHOR_KEY, '$beamtalk_propagated_author').

%% The longest audit author recorded, in bytes (BT-5728). A longer one is cut
%% to this on a character boundary. Documented in `docs/repl-protocol.md`.
-define(AUTHOR_MAX_BYTES, 256).

-export([
    site_classes/2,
    unique_sites/1,
    method_site/5,
    indentation/1,
    refuse_in_own_constructor/2,
    raise_class_not_found/1,
    class_not_found_error/1,
    current_name_and_module/1,
    argument_class/1,
    current_class/1,
    require_class_responsive/3,
    raise_constructor_running/2,
    require_class_capability/3,
    require_method_capability/3,
    has_runtime_class_fun/2,
    capture_class_removal_snapshot/1,
    classify_class/1,
    require_not_a_protocol/2,
    protocol_refusal/2,
    log_class_removal/3,
    current_author_context/0,
    raise_in_context/4,
    %% BT-5842: carry the session author across actor sends and `fork`.
    session_author/0,
    set_propagated_author/1,
    propagated_author/0,
    with_session_author/1,
    without_save/1,
    keep_save_mark/1,
    may_save/0,
    %% The one bound on a client-named audit author (BT-5728, BT-5842).
    bound_author/1,
    note_changelog_result/1,
    note_warnings/1,
    take_changelog_warnings/0,
    begin_changelog_warnings/0,
    collect_changelog_warnings/1,
    end_changelog_warnings/0,
    requeue_changelog_warnings/1,
    %% Shared by the class-rename and method-rename pipelines (BT-4703).
    raise_if_colliding/2,
    rename_collision_error/3,
    rename_rewrite_failed_error/5,
    log_rename_change/3,
    %% The new-name check of `renameTo:` and `renameSelector:to:` (BT-5728).
    invalid_new_name_error/4
]).

%% A constructor that runs in its class's constructor owner (ADR 0167 §4) cannot make an edit
%% that stops the owner: it would wait for itself. Refused up front, before any side effect.
-spec refuse_in_own_constructor(atom(), atom()) -> ok.
refuse_in_own_constructor(ClassName, Selector) ->
    case beamtalk_constructor_owner:is_owner_of(ClassName) of
        true ->
            Error = beamtalk_error:new(dispatch_error, ClassName, Selector),
            beamtalk_error:raise(
                beamtalk_error:with_hint(
                    Error,
                    <<"A constructor of the class sent this, and removing the class waits for that constructor to end. The class can be removed once the constructor has returned.">>
                )
            );
        false ->
            ok
    end.

%% The structured `class_not_found` an edit raises when no class holds the name (BT-6443):
%% an edit to a class that is not there fails loudly. The one raise for every such edit.
-spec raise_class_not_found(atom()) -> no_return().
raise_class_not_found(ClassName) ->
    beamtalk_error:raise(class_not_found_error(ClassName)).

-spec class_not_found_error(atom()) -> #beamtalk_error{}.
class_not_found_error(ClassName) ->
    beamtalk_error:with_message(
        beamtalk_class_dispatch:no_class_error(ClassName, undefined),
        iolist_to_binary([<<"Class not found: '">>, atom_to_binary(ClassName, utf8), <<"'">>])
    ).

%% The name and the module of the class a class object given as an argument names, from its row.
%% `class_not_found` when no class has the name, also after a rename: the argument is what the
%% code says, and `Foo` fails once `Foo` is called `Bar` (ADR 0167 §2).
-spec argument_class(beamtalk_class_object:t()) -> {atom(), module()}.
argument_class(ClassObject) ->
    ClassName = beamtalk_class_object:name(ClassObject),
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} -> {ClassName, Module};
        not_found -> raise_class_not_found(ClassName)
    end.

%% The name and the module of the class that the receiver of a send under way stands for now,
%% from its row: what an FFI shim behind a class-side message works on. The send found the class
%% by its name, so a rename since is followed. `class_not_found` when none holds the name.
-spec current_name_and_module(beamtalk_class_object:t()) -> {atom(), module()}.
current_name_and_module(Self) ->
    ClassName = beamtalk_class_object:current_name(Self),
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} -> {ClassName, Module};
        not_found -> raise_class_not_found(ClassName)
    end.

%% The name of the class a class object stands for now (BT-6443, BT-6479): its name resolved
%% through a rename (`beamtalk_class_object:current_name/1`). An edit takes the name from here
%% once and never resolves it again. `class_not_found` when no class holds it: an edit to a
%% class that is not there fails loudly.
-spec current_class(beamtalk_class_object:t()) -> atom().
current_class(Self) ->
    ClassName = beamtalk_class_object:current_name(Self),
    case beamtalk_class_registry:class_exists(ClassName) of
        true -> ClassName;
        false -> raise_class_not_found(ClassName)
    end.

%% BT-4290: `removeFromSystem` stops the class's constructor owner
%% (`beamtalk_constructor_owner`). When the owner is itself blocked waiting on
%% the caller (a block passed to a constructor, run by an actor while the
%% constructor waits on it, removes the class), that stop would wait for a
%% constructor that cannot return. A process blocked in `gen_server:call/3`
%% sits in `gen:do_call/4` and monitors the process it waits on, so follow that
%% wait chain from the owner, through other processes (bounded). If it reaches
%% the caller, ask the owner to answer, bounded, before any side effect, and
%% raise a structured `timeout` if it does not (the probe guards against a
%% monitor held for another reason). An owner that is merely busy is not
%% waiting on the caller, so it is left to the stop.
%%
%% Limits: the walk follows every monitor of a waiting process, so a busy owner
%% whose wait chain passes a process that monitors the caller for another
%% reason is probed and times out if it stays busy past the probe; and the
%% check is one-shot, so an owner that starts waiting on the caller after it is
%% found out by the stop, which gives up after the same time
%% (`raise_constructor_running/2`).
-define(WAIT_CHAIN_MAX_PROCESSES, 64).

-spec require_class_responsive(pid(), atom(), atom()) -> ok.
require_class_responsive(OwnerPid, ClassName, Selector) ->
    case waits_on([OwnerPid], self(), #{OwnerPid => true}, ?WAIT_CHAIN_MAX_PROCESSES) of
        false -> ok;
        true -> probe_class(OwnerPid, ClassName, Selector)
    end.

%% Whether the processes in `Queue` are blocked in a `gen_server:call/3`
%% chain that reaches `Target`: a breadth-first walk with one visited set,
%% examining at most `Budget` processes. Local processes only.
-spec waits_on([pid()], pid(), #{pid() => true}, non_neg_integer()) -> boolean().
waits_on([], _Target, _Seen, _Budget) ->
    false;
waits_on(_Queue, _Target, _Seen, 0) ->
    false;
waits_on([Pid | Rest], Target, Seen, Budget) ->
    Callees = callees(Pid),
    case lists:member(Target, Callees) of
        true ->
            true;
        false ->
            New = [Callee || Callee <- Callees, not maps:is_key(Callee, Seen)],
            Seen1 = maps:merge(Seen, maps:from_keys(New, true)),
            waits_on(Rest ++ New, Target, Seen1, Budget - 1)
    end.

-spec callees(pid()) -> [pid()].
callees(Pid) when node(Pid) =:= node() ->
    case erlang:process_info(Pid, [current_function, monitors]) of
        [{current_function, {gen, do_call, 4}}, {monitors, Monitors}] ->
            [Callee || {process, Callee} <- Monitors, is_pid(Callee)];
        _ ->
            []
    end;
callees(_Pid) ->
    [].

-doc """
Raise the structured `timeout` of a removal that gave up on a running constructor of the class
(`beamtalk_constructor_owner:stop_all/1`), which started after `require_class_responsive/3`
looked. The class's actors have been stopped by then.
""".
-spec raise_constructor_running(atom(), atom()) -> no_return().
raise_constructor_running(ClassName, Selector) ->
    beamtalk_error:raise(
        class_busy_error(
            ClassName,
            Selector,
            <<" is running a constructor and">>,
            <<" was given up: the class is still there, and its actors were stopped">>,
            <<
                "End the constructor, or wait until it has ended, and remove the class "
                "again."
            >>
        )
    ).

%% The class's constructor owner did not answer in time. `Doing` says what it does, and `Outcome`
%% what became of the edit `Selector`.
-spec class_busy_error(atom(), atom(), binary(), binary(), binary()) -> #beamtalk_error{}.
class_busy_error(ClassName, Selector, Doing, Outcome, Hint) ->
    Message = iolist_to_binary([
        <<"Class '">>,
        atom_to_binary(ClassName, utf8),
        <<"'">>,
        Doing,
        <<" did not answer within ">>,
        integer_to_binary(beamtalk_constructor_owner:responsive_timeout() div 1000),
        <<" seconds; ">>,
        atom_to_binary(Selector, utf8),
        Outcome
    ]),
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(timeout, ClassName, Selector), Message
        ),
        Hint
    ).

-spec probe_class(pid(), atom(), atom()) -> ok.
probe_class(OwnerPid, ClassName, Selector) ->
    try gen_server:call(OwnerPid, class_name, beamtalk_constructor_owner:responsive_timeout()) of
        _ -> ok
    catch
        exit:{timeout, _} ->
            beamtalk_error:raise(
                class_busy_error(
                    ClassName,
                    Selector,
                    <<" is waiting on this process and">>,
                    <<" was not started and nothing was changed">>,
                    <<
                        "A block from one of its class methods, run by another class or actor "
                        "while the class waits on it, cannot change that class. Change it from "
                        "outside."
                    >>
                )
            );
        exit:_ ->
            %% The owner exited before or during the probe: nothing is
            %% waiting on the caller any more.
            ok
    end.

%% BT-4438: whether `ClassName` itself (not an ancestor) has an ADR 0084
%% runtime class-method fun for `Selector` -- the store dispatch reads.
-spec has_runtime_class_fun(atom(), atom()) -> boolean().
has_runtime_class_fun(ClassName, Selector) ->
    beamtalk_class_metadata:lookup_class_method_fun(ClassName, Selector) =/= error.

%% best-effort snapshot of a class's current full source and its
%% on-disk flushability classification, taken by
%% classRemoveFromSystemByName/1 before its teardown begins (see that call
%% site's comment for why the ordering matters). Routed via
%% `beamtalk_workspace_callback`. Degrades to a not-flushable/`"dynamic"`
%% snapshot on ANY failure — not just `{error, no_workspace}` (no workspace
%% running) — because unlike that helper's post-mutation logging, this
%% call runs BEFORE teardown starts: an uncaught exception here (e.g. a
%% transient `gen_server:call` failure against `beamtalk_workspace_meta`)
%% would abort the removal itself, not just degrade its audit trail. A
%% snapshot capture failure must never block the removal it is only trying to
%% describe.
-spec capture_class_removal_snapshot(binary()) -> map().
capture_class_removal_snapshot(ClassNameBin) ->
    case classify_class(ClassNameBin) of
        {ok, Snapshot} ->
            Snapshot;
        {error, no_workspace} ->
            %% Expected when no workspace is running (e.g. plain runtime, no
            %% live ChangeLog) — not a bug, so no log line.
            #{flushable => false, not_flushable_reason => <<"dynamic">>};
        {error, {classify_failed, _}} ->
            %% Already logged by classify_class/1.
            #{flushable => false, not_flushable_reason => <<"dynamic">>}
    end.

%% The same snapshot, but a missing workspace is reported instead of being
%% read as "dynamic". For operations that act on the classification (class
%% rename moves a registry identity, so mistaking a stdlib class for a dynamic
%% one is not harmless): the answer and the check that a workspace exists
%% come from ONE callback call, so they cannot disagree. An unexpected failure
%% is reported as `{error, {classify_failed, _}}` rather than read as
%% "dynamic": only `capture_class_removal_snapshot/1`, which must never block a
%% removal, degrades it.
-spec classify_class(binary()) ->
    {ok, map()} | {error, no_workspace | {classify_failed, {atom(), term()}}}.
classify_class(ClassNameBin) ->
    try beamtalk_workspace_callback:capture_class_removal_snapshot(ClassNameBin) of
        Snapshot when is_map(Snapshot) ->
            {ok, Snapshot};
        {error, no_workspace} ->
            {error, no_workspace}
    catch
        Class:Reason:Stack ->
            ?LOG_WARNING(
                "capture_class_removal_snapshot failed unexpectedly for ~p",
                [ClassNameBin],
                #{
                    error_class => Class,
                    reason => Reason,
                    stack => Stack,
                    class => ClassNameBin,
                    domain => [beamtalk, runtime]
                }
            ),
            {error, {classify_failed, {Class, Reason}}}
    end.

-doc """
Raise when `Name` is a protocol: `Selector` (`renameTo:`, `moveClass:to:`) rewrites a
class, and would leave a protocol registered under its old name or file (BT-6993).
""".
-spec require_not_a_protocol(atom(), atom()) -> ok.
require_not_a_protocol(Name, Selector) ->
    case protocol_refusal(Name, Selector) of
        none -> ok;
        {error, Error} -> beamtalk_error:raise(Error)
    end.

-doc "`require_not_a_protocol/2` for a caller that answers the error.".
-spec protocol_refusal(atom(), atom()) -> none | {error, #beamtalk_error{}}.
protocol_refusal(Name, Selector) ->
    case beamtalk_protocol_registry:is_protocol(Name) of
        false ->
            none;
        true ->
            Error = beamtalk_error:with_message(
                beamtalk_error:new(runtime_error, Name, Selector),
                beamtalk_error:format_text("~ts is a protocol, and ~ts only takes a class", [
                    Name, Selector
                ])
            ),
            {error,
                beamtalk_error:with_hint(
                    Error,
                    <<
                        "Protocols and type aliases are changed in their source file for now: "
                        "edit the file and load it again."
                    >>
                )}
    end.

%% Best-effort ChangeLog append after a successful class removal,
%% called at classRemoveFromSystemByName/1's existing success point
%% (immediately after publish_class_removed/2) with the snapshot captured
%% before teardown. The removal is already complete and
%% irreversible in memory by this point, so a logging failure must never
%% surface to the caller. Returns the seq of the `remove-class` entry it
%% appended, or `undefined` when it appended none (BT-5819).
-spec log_class_removal(binary(), map(), author()) -> non_neg_integer() | undefined.
log_class_removal(ClassNameBin, Snapshot, {Author, AuthorKind}) ->
    %% `{error, no_workspace}` (no workspace running) is ignored: no live
    %% ChangeLog to append to. A failed append becomes an eval warning.
    case
        beamtalk_workspace_callback:emit_remove_class_change_entry(
            ClassNameBin, Snapshot, Author, AuthorKind
        )
    of
        {appended, Seq} ->
            Seq;
        Other ->
            ok = note_changelog_result(Other),
            undefined
    end.

%% ADR 0125 §1.5: refuse a method-level compile or workspace operation on a
%% node that cannot perform it (a release without a compiler, or any release
%% for a workspace mutation), naming the method as `Class >> selector`.
%% The subject is built lazily (only on refusal) and formats a non-atom
%% selector rather than crashing, so the primitive's own argument validation
%% still reports a bad selector on nodes where the operation is allowed.
-spec require_method_capability(beamtalk_capability:operation(), atom(), term()) -> ok.
require_method_capability(Op, ClassName, Selector) ->
    beamtalk_capability:require(Op, ClassName, fun() ->
        SelectorFormat =
            case is_atom(Selector) orelse is_binary(Selector) of
                true -> "~ts";
                false -> "~tp"
            end,
        beamtalk_error:chars_to_binary(
            io_lib:format("~ts >> " ++ SelectorFormat, [ClassName, Selector])
        )
    end).

%% `Class <Suffix>` subject for a class-level capability refusal, built lazily.
-spec require_class_capability(beamtalk_capability:operation(), atom(), iodata()) -> ok.
require_class_capability(Op, ClassName, Suffix) ->
    beamtalk_capability:require(Op, ClassName, fun() ->
        iolist_to_binary([atom_to_binary(ClassName, utf8), <<" ">>, Suffix])
    end).

%% BT-5084: a ChangeLog entry that could not be recorded for a change that is
%% already live. These primitives return a plain value to Beamtalk, so they have
%% no reply to put a warning on; the warning is queued in the calling (eval)
%% process and `take_changelog_warnings/0` hands it to the eval reply, which is
%% where a patch's warning already shows up. `ok` / `{error, no_workspace}` need
%% nothing.
-define(CHANGELOG_WARNINGS_KEY, '$beamtalk_changelog_warnings').
-define(CHANGELOG_EVAL_KEY, '$beamtalk_changelog_eval').

-spec note_changelog_result(term()) -> ok.
note_changelog_result({warning, Text}) when is_binary(Text) ->
    %% Queue only inside `with_changelog_warnings/1`, which marks its process and
    %% drains the queue. `beamtalk_session_id` is not a safe marker: a class
    %% gen_server carries it too while it runs a class method for a session caller,
    %% and nothing there would ever drain the queue. Everywhere else the ERROR log
    %% `append_entry/3` already wrote is the report.
    case erlang:get(?CHANGELOG_EVAL_KEY) of
        true ->
            Queued =
                case erlang:get(?CHANGELOG_WARNINGS_KEY) of
                    undefined -> [];
                    List -> List
                end,
            _ = erlang:put(?CHANGELOG_WARNINGS_KEY, [Text | Queued]),
            ok;
        _ ->
            ok
    end;
note_changelog_result(_) ->
    ok.

%% Queue warnings for whoever collects this process's, as `note_changelog_result/1`.
-spec note_warnings([binary()]) -> ok.
note_warnings(Warnings) ->
    lists:foreach(fun(W) -> note_changelog_result({warning, W}) end, Warnings).

%% Start collecting in this process (an eval worker): clears any stale queue and
%% marks the process so `note_changelog_result/1` queues. Pair with
%% `end_changelog_warnings/0`.
-spec begin_changelog_warnings() -> ok.
begin_changelog_warnings() ->
    _ = erlang:erase(?CHANGELOG_WARNINGS_KEY),
    _ = erlang:put(?CHANGELOG_EVAL_KEY, true),
    ok.

%% Run `Fun`, collecting the ChangeLog warnings it queues. Returns its result and
%% the warnings, oldest first. A raise from `Fun` ends collection first, so the
%% process is never left marked as collecting. Inside another collection, that one goes
%% on afterwards with what it had: only the warnings `Fun` queued are answered here.
-spec collect_changelog_warnings(fun(() -> Result)) -> {Result, [binary()]} when
    Result :: term().
collect_changelog_warnings(Fun) ->
    Outer = [{K, V} || K <- [?CHANGELOG_EVAL_KEY, ?CHANGELOG_WARNINGS_KEY], V <- [erlang:get(K)]],
    ok = begin_changelog_warnings(),
    try
        Result = Fun(),
        {Result, take_changelog_warnings()}
    after
        _ = end_changelog_warnings(),
        lists:foreach(
            fun
                ({_, undefined}) -> ok;
                ({K, V}) -> erlang:put(K, V)
            end,
            Outer
        )
    end.

%% Stop collecting and return what was queued, oldest first.
-spec end_changelog_warnings() -> [binary()].
end_changelog_warnings() ->
    _ = erlang:erase(?CHANGELOG_EVAL_KEY),
    take_changelog_warnings().

%% Hand warnings an install job queued (oldest first) to this process's queue, if
%% it is collecting (`begin_changelog_warnings/0`); a process that is not drops
%% them, as `note_changelog_result/1` would have.
-spec requeue_changelog_warnings([binary()]) -> ok.
requeue_changelog_warnings([]) ->
    ok;
requeue_changelog_warnings(Warnings) ->
    case erlang:get(?CHANGELOG_EVAL_KEY) of
        true ->
            Queued =
                case erlang:get(?CHANGELOG_WARNINGS_KEY) of
                    undefined -> [];
                    List -> List
                end,
            _ = erlang:put(?CHANGELOG_WARNINGS_KEY, lists:reverse(Warnings) ++ Queued),
            ok;
        _ ->
            ok
    end.

%% Drain the warnings queued by `note_changelog_result/1`, oldest first.
-spec take_changelog_warnings() -> [binary()].
take_changelog_warnings() ->
    case erlang:erase(?CHANGELOG_WARNINGS_KEY) of
        undefined -> [];
        List -> lists:reverse(List)
    end.

%% Resolve the audit author for the current patch. ADR 0082 distinguishes
%% `human' (REPL / interactive) from `agent' (MCP `save_method' / `try_method').
%% The submission boundary stamps the kind into the process dictionary before
%% dispatching; absent that stamp (e.g. a direct REPL `compile:source:' call) we
%% default to `human'/`repl'. Returns `{Author, AuthorKind}'.
%%
%% BT-5805: between the two, the `author' the evaluating session was started
%% with (a LiveView session carries its signed-in user), read from the session
%% metadata the eval worker is seeded with and a process-bound class method
%% carries into the constructor owner (`beamtalk_class_session').
%%
%% BT-5842: an actor message sent on behalf of that session carries the author
%% too (`beamtalk_actor_send:get_propagated_ctx/0`), and so does a block the
%% session `fork`s. The receiving process holds it under
%% `?PROPAGATED_AUTHOR_KEY' through the callback that handles that message and
%% the `continueWith:' steps it queues, until the next callback a new message
%% (or a shutdown) starts clears it, so an edit an actor makes because of the
%% session's message records the session's user.
%%
%% ADR 0169: every edit made on an MCP connection is an agent's, the ones it
%% makes by evaluating code included, not only its editing tools' (which stamp
%% `author_kind' on the op). The session author says so itself (`{agent, Name}'),
%% so it stays an agent's in a forked block and in an actor the session messages.
-spec current_author_context() -> author().
current_author_context() ->
    case erlang:get('$beamtalk_author_kind') of
        agent ->
            {stamped_author(<<"agent">>), agent};
        _ ->
            case without_mark(session_author()) of
                {agent, Name} -> {stamped_author(Name), agent};
                undefined -> {stamped_author(<<"repl">>), human};
                Name -> {stamped_author(Name), human}
            end
    end.

-spec stamped_author(binary()) -> binary().
stamped_author(Default) ->
    case erlang:get('$beamtalk_author') of
        A when is_binary(A) -> A;
        _ -> Default
    end.

%% The session author this process acts for, if any (BT-5842): the `author' of
%% its session metadata, else one an actor message or `fork' carried in. An
%% explicit `'$beamtalk_author'' stamp is per op, not per session, and is not
%% propagated. `{agent, Name}' is an agent's session (ADR 0169), a bare name a
%% person's.
%%
%% The mark of a request without `save' (`without_save/1') is held with the
%% propagated author, and counts next to an author that the session metadata names.
-spec session_author() -> session_author() | undefined.
session_author() ->
    Held = propagated_author(),
    Meta = erlang:get(beamtalk_session_meta),
    Author =
        case meta_author(Meta) of
            undefined -> without_mark(Held);
            Named -> Named
        end,
    case {Held, Meta} of
        {{no_save, _}, _} -> {no_save, Author};
        {_, #{may_save := false}} -> {no_save, Author};
        _ -> Author
    end.

-spec meta_author(term()) -> person_or_agent() | undefined.
meta_author(#{kind := <<"mcp">>, author := A}) when is_binary(A) -> {agent, A};
meta_author(#{kind := <<"mcp">>}) -> {agent, <<"mcp">>};
meta_author(#{author := {agent, A} = Agent}) when is_binary(A) -> Agent;
meta_author(#{author := A}) when is_binary(A) -> A;
meta_author(_) -> undefined.

-spec without_mark(session_author() | undefined) -> person_or_agent() | undefined.
without_mark({no_save, Author}) -> Author;
without_mark(Author) -> Author.

%% Whether the work this process does now is for a connection that may save (ADR 0169
%% Decision 4). `true' for everything that did not come in over a connection.
-spec may_save() -> boolean().
may_save() ->
    case session_author() of
        {no_save, _} -> false;
        _ -> true
    end.

%% `Fun()', for a request of a connection that may not save: the ChangeLog entries it makes are
%% marked, and so is all the work it hands on together with the session author.
-spec without_save(fun(() -> T)) -> T when T :: term().
without_save(Fun) when is_function(Fun, 0) ->
    Prior = propagated_author(),
    ok = set_propagated_author({no_save, without_mark(Prior)}),
    try
        Fun()
    after
        ok = set_propagated_author(Prior)
    end.

%% `Fun', wrapped to run in another process with the `without_save/1' mark that this process
%% has, if any, and nothing else: for a process that is not to inherit the author, such as an
%% edit's job, which gets it as an argument (ADR 0157).
-spec keep_save_mark(fun(() -> T)) -> fun(() -> T) when T :: term().
keep_save_mark(Fun) when is_function(Fun, 0) ->
    case may_save() of
        true -> Fun;
        false -> fun() -> without_save(Fun) end
    end.

%% The raw propagated author (BT-5863), for save/restore around a scoped set.
-spec propagated_author() -> session_author() | undefined.
propagated_author() ->
    case erlang:get(?PROPAGATED_AUTHOR_KEY) of
        A when is_binary(A) -> A;
        {agent, A} = Agent when is_binary(A) -> Agent;
        {no_save, _} = Marked -> Marked;
        _ -> undefined
    end.

%% Hold the session author a message or `fork' carried in (BT-5842), or clear
%% the one a previous message left. The author may come from another node, so
%% it gets the same bound as an op's `author' param; anything that is not a
%% non-empty UTF-8 String, alone, as `{agent, String}' or marked `no_save', clears it. Every
%% generated callback a new message starts clears it first
%% (`beamtalk_actor:clear_propagated_author/0'), so a `handleInfo:',
%% `terminate:' or later message never runs under it.
-spec set_propagated_author(term()) -> ok.
set_propagated_author({no_save, Author}) ->
    %% Whatever the name is, the mark stays.
    ok = set_propagated_author(Author),
    hold_propagated_author({no_save, without_mark(propagated_author())});
set_propagated_author({agent, Name}) when is_binary(Name), Name =/= <<>> ->
    case bound_author(Name) of
        {ok, Bounded} -> hold_propagated_author({agent, Bounded});
        error -> set_propagated_author(undefined)
    end;
set_propagated_author(Author) when is_binary(Author), Author =/= <<>> ->
    case bound_author(Author) of
        {ok, Bounded} -> hold_propagated_author(Bounded);
        error -> set_propagated_author(undefined)
    end;
set_propagated_author(_) ->
    case erlang:get(?PROPAGATED_AUTHOR_KEY) of
        undefined ->
            ok;
        _ ->
            _ = erlang:erase(?PROPAGATED_AUTHOR_KEY),
            ok
    end.

-spec hold_propagated_author(session_author()) -> ok.
hold_propagated_author(Author) ->
    _ = erlang:put(?PROPAGATED_AUTHOR_KEY, Author),
    ok.

%% `Fun', wrapped to run in a new process for the session author this process
%% acts for now (BT-5842). The one way a spawn site hands the author on:
%% `Block fork', `Timer after:do:' / `every:do:' and `Parallel' workers.
-spec with_session_author(fun(() -> T)) -> fun(() -> T) when T :: term().
with_session_author(Fun) when is_function(Fun, 0) ->
    case session_author() of
        undefined ->
            Fun;
        Author ->
            fun() ->
                ok = set_propagated_author(Author),
                Fun()
            end
    end.

%% A client-supplied audit author, bounded: a UTF-8 String is cut to at most
%% `?AUTHOR_MAX_BYTES' bytes on a character boundary; anything else is `error'.
%% The one bound for every author a client names: an op's `author' param
%% (`beamtalk_repl_ops_edit'), a session's `author' meta
%% (`beamtalk_session_sup'), and an author an actor message carries in.
-spec bound_author(term()) -> {ok, binary()} | error.
bound_author(Name) when is_binary(Name) ->
    case unicode:characters_to_binary(Name, utf8, utf8) of
        Name -> {ok, beamtalk_text:utf8_prefix(Name, ?AUTHOR_MAX_BYTES)};
        _ -> error
    end;
bound_author(_Other) ->
    error.

%%====================================================================
%% Rename pipeline shared by class rename and method rename (ADR 0114)
%%====================================================================

%% Collision refusal (ADR 0114 § Decision): raises the error `MkError`
%% builds when the rename target already exists, otherwise `ok`. `MkError` is
%% a fun so the error (and anything it looks up) is only built on a collision.
-spec raise_if_colliding(boolean(), fun(() -> #beamtalk_error{})) -> ok.
raise_if_colliding(false, _MkError) ->
    ok;
raise_if_colliding(true, MkError) ->
    beamtalk_error:raise(MkError()).

%% `renameTo: #Existing` when `Existing` already names a loaded class
%% (`class`, `class_already_exists` — a class-identity collision), or
%% `renameSelector: #a to: #b` when `#b` is already locally defined on the
%% same side (`selector`, `selector_already_exists` — a NEW kind, not a reuse
%% of `class_already_exists`, mirroring `selector_not_found`'s selector-level
%% vs class-level split, ADR 0112). Exact hint text from ADR 0114's worked
%% examples.
-spec rename_collision_error(class | selector, atom(), atom()) -> #beamtalk_error{}.
rename_collision_error(class, OldName, NewName) ->
    OldBin = atom_to_binary(OldName, utf8),
    NewBin = atom_to_binary(NewName, utf8),
    Error0 = beamtalk_error:new(class_already_exists, OldName),
    Error1 = beamtalk_error:with_message(
        Error0,
        iolist_to_binary([
            <<"cannot rename ">>,
            OldBin,
            <<" to ">>,
            NewBin,
            <<" — "/utf8>>,
            NewBin,
            <<" already exists">>
        ])
    ),
    beamtalk_error:with_hint(Error1, <<"remove or rename the existing class first">>);
rename_collision_error(selector, ClassName, NewSelector) ->
    ClassBin = atom_to_binary(ClassName, utf8),
    NewBin = atom_to_binary(NewSelector, utf8),
    Error0 = beamtalk_error:new(selector_already_exists, ClassName, NewSelector),
    Error1 = beamtalk_error:with_message(
        Error0,
        iolist_to_binary([
            ClassBin,
            <<" already defines #">>,
            NewBin,
            <<" locally — refusing to overwrite"/utf8>>
        ])
    ),
    beamtalk_error:with_hint(
        Error1,
        iolist_to_binary([
            <<"removeSelector: #">>,
            NewBin,
            <<" first, or choose a different target name">>
        ])
    ).

%% The `invalid_argument` a rename raises for a new name that is not a name.
-spec invalid_new_name_error(atom(), atom(), binary(), binary()) -> #beamtalk_error{}.
invalid_new_name_error(ClassName, Sent, Message, Hint) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(beamtalk_error:new(invalid_argument, ClassName, Sent), Message),
        Hint
    ).

%% The `rewrite_class_sites/5` failure shared by `renameTo:` and
%% `renameSelector:to:`. `Op` names the message in the "requires a running
%% workspace" text, `Noun` (`<<"class">>` | `<<"selector">>`) the generic
%% "Could not rename ..." text, and `NoSitesMsg` the (caller-specific) text for
%% a classification with neither a definition nor any reference site.
-spec rename_rewrite_failed_error(atom(), binary(), binary(), binary(), term()) ->
    #beamtalk_error{}.
rename_rewrite_failed_error(ErrClass, Op, _Noun, _NoSitesMsg, Reason) when
    Reason =:= workspace_unavailable; Reason =:= no_workspace
->
    Error0 = beamtalk_error:new(runtime_error, ErrClass),
    beamtalk_error:with_message(
        Error0,
        <<"Workspace not available; ", Op/binary, " requires a running workspace">>
    );
rename_rewrite_failed_error(_ErrClass, _Op, _Noun, _NoSitesMsg, #beamtalk_error{} = Error) ->
    %% Already structured (a busy class, BT-5749): keep its message and hint.
    Error;
rename_rewrite_failed_error(ErrClass, _Op, _Noun, NoSitesMsg, no_sites) ->
    Error0 = beamtalk_error:new(runtime_error, ErrClass),
    beamtalk_error:with_message(Error0, NoSitesMsg);
rename_rewrite_failed_error(ErrClass, _Op, Noun, _NoSitesMsg, Reason) ->
    Error0 = beamtalk_error:new(runtime_error, ErrClass),
    Msg = beamtalk_error:format_text("Could not rename ~ts: ~tp", [Noun, Reason]),
    beamtalk_error:with_message(Error0, Msg).

%% Best-effort ChangeLog append after a successful rename (ADR 0114 §
%% ChangeLog schema): `Fields` carries the kind-specific entries
%% (`rename-class` or `rename-method`); the durable intent and author are
%% common. The rename is already live in memory by this point, so a logging
%% failure must never surface to the caller.
-spec log_rename_change(map(), map(), author()) -> ok.
log_rename_change(Fields, RewriteResult, {Author, AuthorKind}) ->
    Spec = Fields#{intent => durable, author => Author, author_kind => AuthorKind},
    note_changelog_result(
        beamtalk_workspace_callback:emit_rewrite_change_entry(Spec, RewriteResult)
    ).

-doc """
The sites of a rename with each place in a class's source once. A method's span is of whole
lines, so two methods on one line both have every use on it (BT-7105).
""".
-spec unique_sites([map()]) -> [map()].
unique_sites(Sites) ->
    lists:uniq(fun(#{class := Class, span := Span}) -> {Class, Span} end, Sites).

-doc """
The `method` key of a rename's sites in one method (BT-6910): which method holds them, and
where it starts in the class's source. `Text` is the text of its span. The span begins with
the indentation when the method has lines of its own, and without it when it shares one, so
`indent` says which it was: that can change before the rename is written (BT-7154).
""".
-spec method_site(binary(), binary(), instance | class, non_neg_integer(), binary()) -> map().
method_site(Class, Selector, Side, Start, Text) ->
    #{
        class => Class,
        selector => Selector,
        side => Side,
        start => Start,
        indent => indentation(Text)
    }.

-doc "How many bytes of indentation `Text` begins with.".
-spec indentation(binary()) -> non_neg_integer().
indentation(Text) ->
    byte_size(Text) - byte_size(string:trim(Text, leading, " \t")).

-doc """
The classes a rewrite's sites belong to, the definition site's first when
there is one: what a rename, a selector rename, their reverts and
`rewrite_sites/2` itself lock (BT-5724, BT-5798, BT-5824).
""".
-spec site_classes(map() | undefined, [map()]) -> [binary()].
site_classes(DefinitionSite, ReferenceSites) ->
    %% An `undefined` definition site matches no `#{class := _}`.
    [Class || #{class := Class} <- [DefinitionSite | ReferenceSites]].

-doc """
Re-raise a structured error from the workspace with the receiver context the
user ran the operation against (BT-5882).

The workspace converts known failure reasons to errors of class `Compiler` /
`File`, which no longer name the class being reloaded or edited. This keeps
that kind and readable text, and adds the context: `selector` is the
operation, `details` gains `receiver` (and `method`, the edited selector, when
there is one), and a message from another class is prefixed with
`<Receiver> <operation> failed: `. An error already raised on the receiver, or
one of the protocol-reload fan-out's own (class `'Protocol'`) refusals, keeps
its message. A `selector` or a
`receiver` / `method` detail already on the error is kept, never overwritten.
""".
-spec raise_in_context(#beamtalk_error{}, atom(), atom(), atom() | binary() | undefined) ->
    no_return().
raise_in_context(#beamtalk_error{class = ErrClass} = Err0, ClassName, Operation, Method) ->
    Err1 =
        %% Errors on the receiver, and the protocol-reload fan-out's own
        %% errors (class `'Protocol'`; they already name the protocol), keep
        %% their message as-is.
        case ErrClass =:= ClassName orelse ErrClass =:= 'Protocol' of
            true ->
                Err0;
            false ->
                {beamtalk_string, Msg} = Err0#beamtalk_error.message,
                Prefixed = iolist_to_binary([
                    atom_to_binary(ClassName, utf8),
                    <<" ">>,
                    atom_to_binary(Operation, utf8),
                    <<" failed: ">>,
                    Msg
                ]),
                beamtalk_error:with_message(Err0, Prefixed)
        end,
    %% Context already on the error wins: a protocol-reload fan-out error
    %% (BT-3593) may carry its own selector, `receiver` or `method`.
    Context0 = #{receiver => ClassName},
    Context =
        case Method of
            undefined -> Context0;
            _ -> Context0#{method => Method}
        end,
    Details = maps:merge(Context, Err1#beamtalk_error.details),
    Selector =
        case Err1#beamtalk_error.selector of
            undefined -> Operation;
            Existing -> Existing
        end,
    beamtalk_error:raise(Err1#beamtalk_error{selector = Selector, details = Details}).
