%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_shell_tests).

-moduledoc """
Unit tests for beamtalk_repl_shell module.

Tests session lifecycle, eval, bindings, and gen_server callbacks.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Test Setup
%%====================================================================

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% show_codegen compiles through the real compiler port (BT-4934).
    ok = beamtalk_test_boot:compiler(),
    ok.

teardown(_) ->
    ok.

%%====================================================================
%% Session Lifecycle Tests
%%====================================================================

shell_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        fun start_stop/0,
        fun starts_without_default_pg_scope/0,
        fun bindings_initially_empty/0,
        fun get_session_id_returns_started_id/0,
        fun clear_bindings/0,
        fun eval_empty_expression/0,
        fun show_codegen_returns_core_erlang/0,
        fun show_codegen_rejects_during_eval/0,
        fun handle_call_unknown_request/0,
        fun handle_cast_ignored/0,
        fun handle_info_ignored/0,
        fun code_change_preserves_state/0,
        fun multiple_sessions_independent/0,
        fun unload_module_purges_code/0,
        fun unload_module_not_loaded_returns_error/0,
        fun unload_module_not_in_workspace_meta/0,
        fun named_ets_table_outlives_eval_worker_and_ends_with_session/0
    ]}.

%% BT-5729: the shell joins `beamtalk_repl_shells` in pg's default scope, and
%% the class registry no longer starts that scope (its groups moved to the
%% node-local scope), so the shell must start it itself before joining. Checked
%% by the call, not by stopping the node-wide `pg` (which would drop every other
%% shell's membership in this node).
starts_without_default_pg_scope() ->
    meck:new(beamtalk_local_pg, [passthrough]),
    try
        {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-default-pg">>),
        try
            ?assert(meck:called(beamtalk_local_pg, ensure_default_started, [])),
            ?assert(lists:member(Pid, pg:get_local_members(beamtalk_repl_shells)))
        after
            beamtalk_repl_shell:stop(Pid),
            beamtalk_test_wait:dead(Pid)
        end
    after
        meck:unload(beamtalk_local_pg)
    end.

start_stop() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-session-1">>),
    ?assert(is_process_alive(Pid)),
    beamtalk_repl_shell:stop(Pid),
    beamtalk_test_wait:dead(Pid),
    ?assertNot(is_process_alive(Pid)).

%%====================================================================
%% Bindings Tests
%%====================================================================

bindings_initially_empty() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-bindings-1">>),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(Pid),
    %% ADR 0019: Workspace bindings are injected automatically;
    %% verify no USER bindings are present.
    UserBindings = maps:without(
        ['Transcript', 'Workspace'], Bindings
    ),
    ?assertEqual(#{}, UserBindings),
    beamtalk_repl_shell:stop(Pid).

%% ADR 0081 Phase 7: the shell answers its own protocol session id so
%% liveSessions/0 can mint Session values with the id withId/1 would resolve.
get_session_id_returns_started_id() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-session-id-1">>),
    ?assertEqual(
        {ok, <<"test-session-id-1">>}, beamtalk_repl_shell:get_session_id(Pid)
    ),
    beamtalk_repl_shell:stop(Pid).

clear_bindings() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-clear-1">>),
    %% Clear on empty bindings should be ok
    ok = beamtalk_repl_shell:clear_bindings(Pid),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(Pid),
    %% ADR 0019: Workspace bindings re-injected after clear
    UserBindings = maps:without(
        ['Transcript', 'Workspace'], Bindings
    ),
    ?assertEqual(#{}, UserBindings),
    beamtalk_repl_shell:stop(Pid).

%%====================================================================
%% Eval Tests (basic - without compiler daemon)
%%====================================================================

eval_empty_expression() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-eval-1">>),
    %% Empty expression should return error
    Result = beamtalk_repl_shell:eval(Pid, ""),
    ?assertMatch({error, _, _, _}, Result),
    beamtalk_repl_shell:stop(Pid).

%%====================================================================
%% Show Codegen Tests
%%====================================================================

show_codegen_returns_core_erlang() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-codegen-1">>),
    Result = beamtalk_repl_shell:show_codegen(Pid, "1 + 2"),
    ?assertMatch({ok, _, _}, Result),
    {ok, CoreErlang, Warnings} = Result,
    ?assert(is_binary(CoreErlang)),
    ?assert(byte_size(CoreErlang) > 0),
    ?assert(is_list(Warnings)),
    beamtalk_repl_shell:stop(Pid).

%% White-box: helpers. The shell's state is the tuple `{SessionId, ReplState,
%% Worker}` with `Worker = {Pid, MonitorRef, Reply} | undefined`; the tests
%% below pin that shape, the pending-mutation queue inside `ReplState`, and
%% that a state-preserving message leaves the tuple untouched. None of it has a
%% public reader. A stand-in worker is installed with
%% `beamtalk_test_repl:inject_shell_worker/4,5`.
shell_state(Pid) ->
    sys:get_state(Pid).

%% Public-API view of "no eval running": `show_codegen/2` is refused with
%% `eval_busy` exactly while the shell holds a worker.
shell_idle(Pid) ->
    case beamtalk_repl_shell:show_codegen(Pid, "42") of
        {error, #beamtalk_error{kind = eval_busy}, _} -> false;
        {ok, _, _} -> true
    end.

show_codegen_rejects_during_eval() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-codegen-busy">>),
    %% Park the eval worker: a process that never finishes stands in for a
    %% running eval, so the shell is busy for exactly as long as the test says.
    Worker = spawn(fun() ->
        receive
            release -> ok
        end
    end),
    beamtalk_test_repl:inject_shell_worker(Pid, Worker, fun(_) -> make_ref() end, {async, self()}),
    ?assertMatch(
        {error, #beamtalk_error{kind = eval_busy}, _},
        beamtalk_repl_shell:show_codegen(Pid, "42")
    ),
    %% Interrupting frees the slot: the same request now compiles.
    ok = beamtalk_repl_shell:interrupt(Pid),
    ?assertMatch({ok, _, _}, beamtalk_repl_shell:show_codegen(Pid, "42")),
    beamtalk_repl_shell:stop(Pid).

%%====================================================================
%% gen_server Callback Tests
%%====================================================================

handle_call_unknown_request() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-unknown-1">>),
    Result = gen_server:call(Pid, unknown_request),
    ?assertEqual({error, unknown_request}, Result),
    beamtalk_repl_shell:stop(Pid).

handle_cast_ignored() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-cast-1">>),
    gen_server:cast(Pid, some_message),
    ok = beamtalk_test_wait:sync(Pid),
    ?assert(is_process_alive(Pid)),
    beamtalk_repl_shell:stop(Pid).

handle_info_ignored() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-info-1">>),
    Pid ! random_info,
    ok = beamtalk_test_wait:sync(Pid),
    ?assert(is_process_alive(Pid)),
    beamtalk_repl_shell:stop(Pid).

code_change_preserves_state() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-code-1">>),
    State = shell_state(Pid),
    {ok, NewState} = beamtalk_repl_shell:code_change(old_vsn, State, extra),
    ?assertEqual(State, NewState),
    beamtalk_repl_shell:stop(Pid).

%%====================================================================
%% Session Independence Tests
%%====================================================================

multiple_sessions_independent() ->
    {ok, Pid1} = beamtalk_repl_shell:start_link(<<"session-a">>),
    {ok, Pid2} = beamtalk_repl_shell:start_link(<<"session-b">>),
    ?assertNotEqual(Pid1, Pid2),
    %% ADR 0019: Both have only workspace bindings (no user bindings)
    {ok, B1} = beamtalk_repl_shell:get_bindings(Pid1),
    {ok, B2} = beamtalk_repl_shell:get_bindings(Pid2),
    UserB1 = maps:without(
        ['Transcript', 'Workspace'], B1
    ),
    UserB2 = maps:without(
        ['Transcript', 'Workspace'], B2
    ),
    ?assertEqual(#{}, UserB1),
    ?assertEqual(#{}, UserB2),
    beamtalk_repl_shell:stop(Pid1),
    beamtalk_repl_shell:stop(Pid2).

%%====================================================================
%% Unload Module Tests
%%====================================================================

unload_module_purges_code() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-unload-1">>),
    %% Create a dummy module in the code server
    DummyMod = 'bt519_test_dummy',
    Forms = [
        {attribute, 1, module, DummyMod},
        {attribute, 2, export, [{hello, 0}]},
        {function, 3, hello, 0, [{clause, 3, [], [], [{atom, 3, world}]}]}
    ],
    ok = beamtalk_test_module:load(DummyMod, Forms),
    try
        %% Unload the module
        ok = beamtalk_repl_shell:unload_module(Pid, DummyMod),
        %% Verify module is no longer loaded in code server
        ?assertEqual(false, code:is_loaded(DummyMod))
    after
        _ = code:soft_purge(DummyMod),
        _ = code:delete(DummyMod),
        beamtalk_repl_shell:stop(Pid)
    end.

unload_module_not_loaded_returns_error() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-unload-2">>),
    try
        Result = beamtalk_repl_shell:unload_module(Pid, 'nonexistent_module_xyz'),
        ?assertMatch({error, #beamtalk_error{kind = module_not_loaded}}, Result)
    after
        beamtalk_repl_shell:stop(Pid)
    end.

unload_module_not_in_workspace_meta() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-unload-3">>),
    %% Create and load a module that workspace_meta never registered
    DummyMod = 'bt519_test_untracked',
    Forms = [
        {attribute, 1, module, DummyMod},
        {attribute, 2, export, [{hello, 0}]},
        {function, 3, hello, 0, [{clause, 3, [], [], [{atom, 3, world}]}]}
    ],
    ok = beamtalk_test_module:load(DummyMod, Forms),
    try
        %% Unload succeeds even though the module isn't registered anywhere
        ok = beamtalk_repl_shell:unload_module(Pid, DummyMod),
        %% Module is purged from code server
        ?assertEqual(false, code:is_loaded(DummyMod))
    after
        _ = code:soft_purge(DummyMod),
        _ = code:delete(DummyMod),
        beamtalk_repl_shell:stop(Pid)
    end.

%% ADR 0157: the session holds no module state, so the runtime's
%% {class_removed, ClassName, Module} broadcast has nothing to update. It must
%% be ignored in every shell state (idle or eval worker active).
class_removed_event_is_ignored_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            ?_test(begin
                {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-class-removed-1">>),
                Before = shell_state(Pid),
                Pid ! {class_removed, 'BT1242TestClass', bt1242_shell_test_module},
                ok = beamtalk_test_wait:sync(Pid),
                ?assert(is_process_alive(Pid)),
                ?assertEqual(Before, shell_state(Pid)),
                beamtalk_repl_shell:stop(Pid)
            end),
            %% class_removed for unknown module must not crash the shell.
            ?_test(begin
                {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-class-removed-2">>),
                Pid ! {class_removed, 'BT1242NoSuchClass', bt1242_no_such_mod},
                ok = beamtalk_test_wait:sync(Pid),
                ?assert(is_process_alive(Pid)),
                beamtalk_repl_shell:stop(Pid)
            end),
            %% class_removed while a worker is active changes nothing: no
            %% pending queue, so an eval_result cannot reinstate anything.
            ?_test(begin
                {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-class-removed-3">>),
                %% FakeWorkerPid must be a real (but idle) process — terminate/2
                %% calls exit(WorkerPid, kill), so using self() here would kill
                %% the test process when the shell is stopped.
                FakeWorkerPid = spawn(fun() ->
                    receive
                        _ -> ok
                    end
                end),
                FakeFrom = self(),
                beamtalk_test_repl:inject_shell_worker(
                    Pid, FakeWorkerPid, fun(_) -> make_ref() end, FakeFrom
                ),
                Before = shell_state(Pid),
                Pid ! {class_removed, 'BT1242PendingClass', bt1242_shell_pending_removal},
                ok = beamtalk_test_wait:sync(Pid),
                ?assert(is_process_alive(Pid)),
                ?assertEqual(Before, shell_state(Pid)),
                beamtalk_repl_shell:stop(Pid)
            end)
        ]
    end}.

%% The module-tracker surface is gone from the shell and the session state.
session_module_state_not_exported_test_() ->
    Checks = [
        {beamtalk_repl_shell, remove_from_tracker, 2},
        {beamtalk_repl_shell, get_module_tracker, 1},
        {beamtalk_repl_state, get_module_tracker, 1},
        {beamtalk_repl_state, set_module_tracker, 2},
        {beamtalk_repl_state, get_loaded_modules, 1},
        {beamtalk_repl_state, add_loaded_module, 2},
        {beamtalk_repl_state, get_pending_module_removals, 1},
        {beamtalk_repl_state, add_pending_module_removal, 2},
        {beamtalk_repl_state, clear_pending_module_removals, 1}
    ],
    [
        {
            lists:flatten(io_lib:format("~p:~p/~p", [M, F, A])),
            ?_assertNot(lists:member({F, A}, M:module_info(exports)))
        }
     || {M, F, A} <- Checks
    ].

class_removed_drained_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        fun interrupt_returns_shell_to_idle/0,
        fun worker_crash_returns_shell_to_idle/0
    ]}.

%% Interrupting a worker (killed by user) returns the shell to idle.
interrupt_returns_shell_to_idle() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-interrupt-drain-1">>),
    FakeWorkerPid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    %% Use {async, Self} so reply_eval sends a message rather than
    %% calling gen_server:reply (which requires a {Pid,Tag} tuple).
    FakeFrom = {async, self()},
    beamtalk_test_repl:inject_shell_worker(Pid, FakeWorkerPid, fun(_) -> make_ref() end, FakeFrom),
    ok = beamtalk_repl_shell:interrupt(Pid),
    ?assert(shell_idle(Pid)),
    ?assertNot(is_process_alive(FakeWorkerPid)),
    beamtalk_repl_shell:stop(Pid).

%% A worker crash (DOWN message) returns the shell to idle.
worker_crash_returns_shell_to_idle() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-crash-drain-1">>),
    Self = self(),
    {FakeWorkerPid, MonRef} = spawn_monitor(fun() ->
        receive
            _ -> ok
        end
    end),
    erlang:demonitor(MonRef, [flush]),
    %% Use {async, Self} so reply_eval sends a message rather than
    %% calling gen_server:reply (which requires a {Pid,Tag} tuple).
    beamtalk_test_repl:inject_shell_worker(
        Pid, FakeWorkerPid, fun(W) -> erlang:monitor(process, W) end, {async, Self}
    ),
    %% Kill the fake worker — shell receives DOWN
    exit(FakeWorkerPid, kill),
    %% Wait for the shell to handle the worker's DOWN, not merely for
    %% the worker to die: the DOWN reaches the shell on its own signal
    %% path, unordered against this process's calls.
    beamtalk_test_wait:until(fun() -> shell_idle(Pid) end),
    ?assert(is_process_alive(Pid)),
    beamtalk_repl_shell:stop(Pid).

%%====================================================================
%% Pending session-local mutations (ADR 0081 Phase 2)
%%====================================================================

%% Inject a fake worker + a queued list of pending mutations + seed locals,
%% then return the shell pid.  Mirrors the worker-injection pattern above.
setup_shell_with_mutations(SessionId, Locals, Mutations) ->
    {ok, Pid} = beamtalk_repl_shell:start_link(SessionId),
    FakeWorkerPid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    Self = self(),
    beamtalk_test_repl:inject_shell_worker(
        Pid,
        FakeWorkerPid,
        fun(_) -> make_ref() end,
        {async, Self},
        fun(State) ->
            State1 = beamtalk_repl_state:set_bindings(Locals, State),
            lists:foldl(
                fun(M, S) -> beamtalk_repl_state:add_pending_mutation(M, S) end,
                State1,
                Mutations
            )
        end
    ),
    {Pid, FakeWorkerPid}.

pending_mutations_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        fun enqueue_mutation_appends/0,
        fun pending_mutations_applied_on_success/0,
        fun pending_clear_applied_on_success/0,
        fun pending_clear_dropped_on_error/0,
        fun pending_mutations_drained_on_interrupt/0,
        fun pending_mutations_discarded_on_crash/0,
        fun pending_clear_then_put_ordering/0
    ]}.

%% enqueue_mutation/2 appends to the pending queue (handle_call path).
enqueue_mutation_appends() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-enqueue-1">>),
    ok = beamtalk_repl_shell:enqueue_mutation(Pid, {put, x, 1}),
    ok = beamtalk_repl_shell:enqueue_mutation(Pid, {put, y, 2}),
    {_SId, State, _W} = shell_state(Pid),
    ?assertEqual(
        [{put, x, 1}, {put, y, 2}],
        beamtalk_repl_state:get_pending_mutations(State)
    ),
    beamtalk_repl_shell:stop(Pid).

%% Success path: removals + all mutations apply on top of the worker's locals.
pending_mutations_applied_on_success() ->
    {Pid, FakeWorker} = setup_shell_with_mutations(
        <<"test-mut-success-1">>,
        #{},
        [{put, x, 1}, {put, y, 2}, {remove, z, undefined}]
    ),
    %% Worker returns locals carrying z (to be removed) and its own w.
    WorkerState = worker_state_with_bindings(#{z => 99, w => 7}),
    Pid ! {eval_result, FakeWorker, {ok, nil, <<>>, [], WorkerState}},
    ok = beamtalk_test_wait:sync(Pid),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(Pid),
    ?assertEqual(#{x => 1, y => 2, w => 7}, Bindings),
    {_SId, CleanState, undefined} = shell_state(Pid),
    ?assertEqual([], beamtalk_repl_state:get_pending_mutations(CleanState)),
    beamtalk_repl_shell:stop(Pid).

%% Success path: a queued `clear` empties the worker's locals.
pending_clear_applied_on_success() ->
    {Pid, FakeWorker} = setup_shell_with_mutations(
        <<"test-mut-clear-success-1">>,
        #{},
        [{clear, undefined, undefined}]
    ),
    WorkerState = worker_state_with_bindings(#{a => 1, b => 2}),
    Pid ! {eval_result, FakeWorker, {ok, nil, <<>>, [], WorkerState}},
    ok = beamtalk_test_wait:sync(Pid),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(Pid),
    ?assertEqual(#{}, Bindings),
    beamtalk_repl_shell:stop(Pid).

%% Error path: put/remove apply, but a queued `clear` is DROPPED.
pending_clear_dropped_on_error() ->
    {Pid, FakeWorker} = setup_shell_with_mutations(
        <<"test-mut-error-1">>,
        #{},
        [{put, x, 1}, {clear, undefined, undefined}]
    ),
    %% Worker carries an existing local; clear must NOT wipe it.
    WorkerState = worker_state_with_bindings(#{keep => 42}),
    Err = beamtalk_error:new(runtime_error, 'Test'),
    Pid ! {eval_result, FakeWorker, {error, Err, <<>>, [], WorkerState}},
    ok = beamtalk_test_wait:sync(Pid),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(Pid),
    %% put applied, keep preserved, clear dropped
    ?assertEqual(#{keep => 42, x => 1}, Bindings),
    {_SId, CleanState, undefined} = shell_state(Pid),
    ?assertEqual([], beamtalk_repl_state:get_pending_mutations(CleanState)),
    beamtalk_repl_shell:stop(Pid).

%% Interrupt path: all mutations drain over the shell's own state.
pending_mutations_drained_on_interrupt() ->
    {Pid, _FakeWorker} = setup_shell_with_mutations(
        <<"test-mut-interrupt-1">>,
        #{existing => 5},
        [{put, x, 1}, {clear, undefined, undefined}, {put, y, 2}]
    ),
    ok = beamtalk_repl_shell:interrupt(Pid),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(Pid),
    %% clear wipes existing+x, then y is set after clear
    ?assertEqual(#{y => 2}, Bindings),
    {_SId, CleanState, undefined} = shell_state(Pid),
    ?assertEqual([], beamtalk_repl_state:get_pending_mutations(CleanState)),
    beamtalk_repl_shell:stop(Pid).

%% Worker-crash path: the mutation queue is DISCARDED.
pending_mutations_discarded_on_crash() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-mut-crash-1">>),
    {FakeWorkerPid, MonRef} = spawn_monitor(fun() ->
        receive
            _ -> ok
        end
    end),
    erlang:demonitor(MonRef, [flush]),
    Self = self(),
    beamtalk_test_repl:inject_shell_worker(
        Pid,
        FakeWorkerPid,
        fun(W) -> erlang:monitor(process, W) end,
        {async, Self},
        fun(State) ->
            State1 = beamtalk_repl_state:set_bindings(#{existing => 5}, State),
            beamtalk_repl_state:add_pending_mutation({put, x, 1}, State1)
        end
    ),
    exit(FakeWorkerPid, kill),
    beamtalk_test_wait:dead(FakeWorkerPid),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(Pid),
    %% Mutation discarded: existing preserved, x NOT applied
    ?assertEqual(#{existing => 5}, Bindings),
    {_SId, CleanState, undefined} = shell_state(Pid),
    ?assertEqual([], beamtalk_repl_state:get_pending_mutations(CleanState)),
    beamtalk_repl_shell:stop(Pid).

%% clear-then-put ordering: clear empties, then the later put survives (success).
pending_clear_then_put_ordering() ->
    {Pid, FakeWorker} = setup_shell_with_mutations(
        <<"test-mut-clear-put-1">>,
        #{},
        [{put, a, 1}, {clear, undefined, undefined}, {put, b, 2}]
    ),
    WorkerState = worker_state_with_bindings(#{old => 99}),
    Pid ! {eval_result, FakeWorker, {ok, nil, <<>>, [], WorkerState}},
    ok = beamtalk_test_wait:sync(Pid),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(Pid),
    %% a set, then clear wipes (old + a), then b set
    ?assertEqual(#{b => 2}, Bindings),
    beamtalk_repl_shell:stop(Pid).

%% Build a worker-result state record carrying the given locals map.  The worker
%% always returns pending_mutations = [] (it never enqueues into its own snapshot).
worker_state_with_bindings(Bindings) ->
    State = beamtalk_repl_state:new(undefined, 0),
    beamtalk_repl_state:set_bindings(Bindings, State).

%%====================================================================
%% Connected-session Program exit: (ADR 0099 §3 / Phase 5)
%%====================================================================

shell_exit_and_unload_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        fun script_exit_replies_and_terminates_session/0,
        fun unload_module_in_use_returns_error/0
    ]}.

%% A {script_exit, Code, Output, Warnings} eval result surfaces the exit status to
%% the caller and then terminates the session shell (normal stop), leaving the
%% shared node up. Mirrors the worker-injection pattern above: a fake worker +
%% an {async, self()} From so reply_eval sends us a message we can match.
script_exit_replies_and_terminates_session() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-script-exit-1">>),
    MonRef = erlang:monitor(process, Pid),
    FakeWorkerPid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    beamtalk_test_repl:inject_shell_worker(
        Pid, FakeWorkerPid, fun(_) -> make_ref() end, {async, self()}
    ),
    %% The worker→shell result is the 5-tuple
    %% {script_exit, Code, Output, Warnings, WorkerState}.
    WorkerState = worker_state_with_bindings(#{}),
    Pid ! {eval_result, FakeWorkerPid, {script_exit, 5, <<>>, [], WorkerState}},
    %% The shell surfaces the exit status to the caller...
    ?awaitMessage({eval_script_exit, Code, Output, Warnings}, 2000),
    ?assertEqual(5, Code),
    ?assertEqual(<<>>, Output),
    ?assertEqual([], Warnings),
    %% ...and then ends the session with a normal stop.
    ?awaitMessage({'DOWN', MonRef, process, Pid, Reason}, 2000),
    ?assertEqual(normal, Reason),
    ?assertNot(is_process_alive(Pid)),
    %% Tidy up the stand-in worker (harmless if already gone).
    exit(FakeWorkerPid, kill).

unload_module_in_use_returns_error() ->
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"test-unload-4">>),
    %% Create a module with a long-running function
    DummyMod = 'bt519_test_in_use',
    Forms = [
        {attribute, 1, module, DummyMod},
        {attribute, 2, export, [{loop, 0}]},
        {function, 3, loop, 0, [
            {clause, 3, [], [], [{call, 3, {atom, 3, receive_loop}, []}]}
        ]},
        {function, 4, receive_loop, 0, [
            {clause, 4, [], [], [
                {'receive', 4, [{clause, 4, [{atom, 4, stop}], [], [{atom, 4, ok}]}]}
            ]}
        ]}
    ],
    {DummyMod, Binary} = beamtalk_test_module:compile(Forms),
    ok = beamtalk_test_module:load_binary(DummyMod, Binary),
    %% Spawn a process running old code, then load new version
    %% so soft_purge will fail (old code still in use)
    LoopPid = spawn(DummyMod, loop, []),
    %% Load a new version to make the running process use "old" code
    ok = beamtalk_test_module:load_binary(DummyMod, Binary),
    try
        %% Now soft_purge should fail because LoopPid runs old code
        Result = beamtalk_repl_shell:unload_module(Pid, DummyMod),
        ?assertMatch({error, #beamtalk_error{kind = module_in_use}}, Result)
    after
        LoopPid ! stop,
        beamtalk_test_wait:dead(LoopPid),
        _ = code:soft_purge(DummyMod),
        _ = code:delete(DummyMod),
        _ = code:soft_purge(DummyMod),
        beamtalk_repl_shell:stop(Pid)
    end.

%% BT-6225: a named Ets table made in one eval worker is still usable in the
%% next evaluation, and goes away when the session ends. The worker is
%% simulated by seeding `beamtalk_session_pid` exactly as
%% `beamtalk_repl_shell:seed_session_context/3` does.
named_ets_table_outlives_eval_worker_and_ends_with_session() ->
    {ok, Shell} = beamtalk_repl_shell:start_link(<<"test-ets-heir">>),
    Name = beamtalk_test_unique:atom("ets_heir"),
    Run = fun(Fun) ->
        Parent = self(),
        {Pid, Ref} = spawn_monitor(fun() ->
            %% White-box: seeds the key `beamtalk_repl_shell:seed_session_context/3` puts in a real eval worker
            put(beamtalk_session_pid, Shell),
            Parent ! {result, self(), Fun()}
        end),
        receive
            {result, Pid, R} ->
                receive
                    {'DOWN', Ref, process, Pid, _} -> R
                end
        end
    end,
    %% Evaluation 1 creates the table and exits; evaluation 2 uses it.
    Run(fun() -> beamtalk_ets:insert(beamtalk_ets:new(Name, set), a, 1) end),
    ?assertEqual(Shell, ets:info(Name, owner)),
    ?assertEqual(1, Run(fun() -> beamtalk_ets:lookup(beamtalk_ets:named(Name), a) end)),
    %% Ending the session deletes the table.
    beamtalk_repl_shell:stop(Shell),
    beamtalk_test_wait:until(fun() -> ets:whereis(Name) =:= undefined end).
