%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_shape_recheck_worker_tests).

-moduledoc """
Unit tests for `beamtalk_workspace_shape_recheck_worker`'s gen_server OTP
interface and the enqueue variants whose cast handlers the integration test
suites (`beamtalk_repl_loader_shape_recheck_tests`,
`beamtalk_repl_loader_leaf_change_recheck_tests`,
`beamtalk_repl_alias_change_recheck_tests`) leave uncovered because they go
through the high-level `enqueue/1` → `handle_cast({recheck,...})` path only.

Specifically covers (from the 2026-07-20 coverage artifact, 30.8% baseline):

  - `enqueue_leaf_change/1` (line 115) — the `{leaf_change, ...}` cast send
  - `enqueue_alias_change/1` (line 129) — the `{alias_change, ...}` cast send
  - `handle_cast({leaf_change, ...}, State)` (lines 139-157)
  - `handle_cast({alias_change, ...}, State)` (lines 177-195)
  - `handle_cast(_Msg, State)` catch-all (lines 196-197)
  - `handle_call/3` returning `{error, unknown_request}` (lines 199-200)
  - `handle_info/2` no-op (lines 202-203)
  - `terminate/2` (lines 205-206)
  - `code_change/3` (lines 208-209)

Each test uses a minimal setup — only the worker itself is started. The
`leaf_change` and `alias_change` cast handlers call
`beamtalk_repl_loader_recheck:maybe_trigger_*` functions that require the full compiler
stack; without it those functions will fail, but each handler's try/catch (see
the moduledoc's "Crash isolation" section) swallows any exception and returns
`{noreply, State}` — the worker stays alive.
""".

-include_lib("eunit/include/eunit.hrl").

-define(WORKER, beamtalk_workspace_shape_recheck_worker).

%%====================================================================
%% Minimal fixture: just the worker process, no compiler stack
%%====================================================================

worker_setup() ->
    {ok, _} = beamtalk_test_proc:restart(beamtalk_workspace_shape_recheck_worker),
    ok.

worker_teardown(_) ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_shape_recheck_worker),
    ok.

%%====================================================================
%% handle_call/3: unknown requests return {error, unknown_request}
%%====================================================================

handle_call_returns_error_for_unknown_request_test_() ->
    {setup, fun worker_setup/0, fun worker_teardown/1, fun(_) ->
        [
            ?_test(begin
                Result = gen_server:call(
                    beamtalk_workspace_shape_recheck_worker, some_unknown_request
                ),
                ?assertEqual({error, unknown_request}, Result)
            end)
        ]
    end}.

%%====================================================================
%% handle_info/2: unexpected messages are silently ignored
%%====================================================================

%% White-box: reads the worker's gen_server state to pin that the message left it `[]`; the state is private and also serves as the barrier.
handle_info_ignores_unexpected_messages_test_() ->
    {setup, fun worker_setup/0, fun worker_teardown/1, fun(_) ->
        [
            ?_test(begin
                beamtalk_workspace_shape_recheck_worker ! some_unexpected_info,
                %% A synchronous sys:get_state/1 only returns after all
                %% messages enqueued ahead of it (our info message) have been
                %% processed — confirming the worker is still alive and the
                %% message did not crash it.
                ?assertEqual([], sys:get_state(beamtalk_workspace_shape_recheck_worker))
            end)
        ]
    end}.

%%====================================================================
%% terminate/2: returns ok (OTP callback, called by gen_server on stop)
%%====================================================================

terminate_returns_ok_test() ->
    ?assertEqual(ok, beamtalk_workspace_shape_recheck_worker:terminate(normal, [])).

%%====================================================================
%% code_change/3: returns {ok, State} (OTP hot-reload callback)
%%====================================================================

code_change_returns_ok_test() ->
    State = [<<"Waiting">>],
    ?assertEqual(
        {ok, State},
        beamtalk_workspace_shape_recheck_worker:code_change(<<"1.0">>, State, [])
    ).

%%====================================================================
%% handle_cast: leaf_change — worker survives even without the compiler stack
%%====================================================================

leaf_change_cast_worker_survives_test_() ->
    {setup, fun worker_setup/0, fun worker_teardown/1, fun(_) ->
        [
            ?_test(begin
                %% enqueue_leaf_change/1 sends {leaf_change, NewlyNonLeafSuperclasses}.
                %% The handler calls maybe_trigger_leaf_change_recheck/2 which
                %% requires the full compiler stack (not started here) — the
                %% try/catch in handle_cast({leaf_change,...}) swallows any
                %% exception, so the worker must still be alive afterwards.
                ok = beamtalk_workspace_shape_recheck_worker:enqueue_leaf_change([
                    <<"SomeParentClass">>
                ]),
                ?assertEqual(ok, beamtalk_workspace_shape_recheck_worker:sync(5000))
            end)
        ]
    end}.

%%====================================================================
%% handle_cast: alias_change — worker survives even without the compiler stack
%%====================================================================

%% White-box: reads the worker's gen_server state to pin that the cast left it `[]`; the state is private and also serves as the barrier.
alias_change_cast_worker_survives_test_() ->
    {setup, fun worker_setup/0, fun worker_teardown/1, fun(_) ->
        [
            ?_test(begin
                %% enqueue_alias_change/1 sends {alias_change, AliasNameBins}.
                %% Same defensive reasoning as leaf_change above.
                ok = beamtalk_workspace_shape_recheck_worker:enqueue_alias_change([
                    <<"SomeAliasName">>
                ]),
                ?assertEqual([], sys:get_state(beamtalk_workspace_shape_recheck_worker))
            end)
        ]
    end}.

%%====================================================================
%% handle_cast: catch-all — unknown casts are silently dropped
%%====================================================================

%% White-box: reads the worker's gen_server state to pin that the cast left it `[]`; the state is private and also serves as the barrier.
unknown_cast_is_silently_dropped_test_() ->
    {setup, fun worker_setup/0, fun worker_teardown/1, fun(_) ->
        [
            ?_test(begin
                gen_server:cast(
                    beamtalk_workspace_shape_recheck_worker, {totally_unknown, payload}
                ),
                ?assertEqual([], sys:get_state(beamtalk_workspace_shape_recheck_worker))
            end)
        ]
    end}.

%%====================================================================
%% One leaf-change sweep for all that wait, and what may not overtake it
%%====================================================================

many_waiting_leaf_changes_are_one_sweep_test_() ->
    recorded(fun(Recorded) ->
        while_suspended(fun() ->
            [
                begin
                    Name = <<"Parent", (integer_to_binary(N))/binary>>,
                    ok = ?WORKER:enqueue([#{name => <<"Child">>}]),
                    ok = ?WORKER:enqueue_leaf_change([Name, <<"Shared">>])
                end
             || N <- lists:seq(1, 50)
            ],
            ok = ?WORKER:enqueue_alias_change([<<"SomeAlias">>])
        end),
        ok = ?WORKER:sync(5000),
        Calls = Recorded(),
        [Sweep] = [Names || {leaf, Names} <- Calls],
        ?assertEqual(
            lists:sort([
                <<"Shared">>
                | [<<"Parent", (integer_to_binary(N))/binary>> || N <- lists:seq(1, 50)]
            ]),
            lists:sort(Sweep)
        ),
        ?assertEqual(50, length([x || {shape, _} <- Calls])),
        %% The cheap re-checks queued behind a leaf change don't wait for the sweep.
        ?assertEqual([{alias, [<<"SomeAlias">>]}, {leaf, Sweep}], lists:nthtail(50, Calls))
    end).

an_idle_worker_sweeps_without_being_asked_test_() ->
    recorded(fun(Recorded) ->
        ok = ?WORKER:enqueue_leaf_change([<<"Parent">>]),
        ok = beamtalk_test_wait:until(fun() -> Recorded() =:= [{leaf, [<<"Parent">>]}] end)
    end).

%% A message that is none of the re-checks must not cancel the waiting sweep.
other_messages_do_not_cancel_the_sweep_test_() ->
    recorded(fun(Recorded) ->
        while_suspended(fun() ->
            ok = ?WORKER:enqueue_leaf_change([<<"Parent">>]),
            ?WORKER ! unexpected_info,
            ok = gen_server:cast(?WORKER, unexpected_cast),
            ReqId = gen_server:send_request(?WORKER, unexpected_call),
            put(req_id, ReqId)
        end),
        ?assertEqual(
            {reply, {error, unknown_request}}, gen_server:receive_response(erase(req_id), 5000)
        ),
        ok = beamtalk_test_wait:until(fun() -> Recorded() =:= [{leaf, [<<"Parent">>]}] end)
    end).

%% Both write the findings of the origin `Parent`, and the later one replaces
%% the earlier one's, so their order must stay the queue's.
a_shape_recheck_of_a_waiting_superclass_keeps_its_place_test_() ->
    recorded(fun(Recorded) ->
        while_suspended(fun() ->
            ok = ?WORKER:enqueue([#{name => "Parent"}]),
            ok = ?WORKER:enqueue_leaf_change([<<"Parent">>]),
            ok = ?WORKER:enqueue([#{name => "Other"}]),
            ok = ?WORKER:enqueue_leaf_change([<<"Second">>]),
            ok = ?WORKER:enqueue([#{name => "Parent"}]),
            ok = ?WORKER:enqueue_leaf_change([<<"Third">>])
        end),
        ok = ?WORKER:sync(5000),
        ?assertEqual(
            [
                {shape, ["Parent"]},
                {shape, ["Other"]},
                {leaf, [<<"Parent">>, <<"Second">>]},
                {shape, ["Parent"]},
                {leaf, [<<"Third">>]}
            ],
            Recorded()
        )
    end).

%% A crash would lose the superclasses that wait, and the mailbox.
a_bad_class_entry_does_not_lose_the_sweep_test_() ->
    recorded(fun(Recorded) ->
        while_suspended(fun() ->
            ok = ?WORKER:enqueue_leaf_change([<<"Parent">>]),
            ok = ?WORKER:enqueue([#{name => {not_a, name}}])
        end),
        ok = ?WORKER:sync(5000),
        ?assertEqual([{shape, [{not_a, name}]}, {leaf, [<<"Parent">>]}], Recorded())
    end).

%% `sync/1` answers after the sweeps queued before it, not before later ones.
sync_waits_for_the_sweep_test_() ->
    recorded(fun(Recorded) ->
        while_suspended(fun() ->
            ok = ?WORKER:enqueue_leaf_change([<<"Before">>]),
            put(req_id, gen_server:send_request(?WORKER, sync)),
            ok = ?WORKER:enqueue_leaf_change([<<"After">>])
        end),
        ?assertEqual({reply, ok}, gen_server:receive_response(erase(req_id), 5000)),
        ?assertMatch([{leaf, [<<"Before">>]} | _], Recorded()),
        ok = ?WORKER:sync(5000),
        ?assertEqual([{leaf, [<<"Before">>]}, {leaf, [<<"After">>]}], Recorded())
    end).

%%====================================================================
%% A sync holds the sweep back while it loads (BT-7374)
%%====================================================================

a_held_sweep_runs_once_and_leaves_out_what_was_compiled_together_test_() ->
    recorded(fun(Recorded) ->
        ok = ?WORKER:hold(),
        ok = ?WORKER:enqueue_leaf_change([<<"Parent">>]),
        ok = ?WORKER:enqueue([#{name => "Child"}]),
        ok = ?WORKER:enqueue_leaf_change([<<"Second">>]),
        ?assertEqual({error, unknown_request}, gen_server:call(?WORKER, barrier)),
        ?assertEqual([{shape, ["Child"]}], Recorded()),
        ok = ?WORKER:release(#{
            classes => [<<"Child">>], superclasses => [<<"Parent">>, <<"Second">>, <<"Third">>]
        }),
        ok = ?WORKER:sync(5000),
        ?assertEqual(
            [{shape, ["Child"]}, {leaf, [<<"Parent">>, <<"Second">>], [<<"Child">>]}], Recorded()
        )
    end).

%% The classes were not compiled with the subclass of `Other`, which someone else brought.
a_held_sweep_checks_everything_for_a_superclass_from_elsewhere_test_() ->
    recorded(fun(Recorded) ->
        ok = ?WORKER:hold(),
        ok = ?WORKER:enqueue_leaf_change([<<"Parent">>, <<"Other">>]),
        ok = ?WORKER:release(#{classes => [<<"Child">>], superclasses => [<<"Parent">>]}),
        ok = ?WORKER:sync(5000),
        ?assertEqual([{leaf, [<<"Parent">>, <<"Other">>]}], Recorded())
    end).

%% A stopped sync is killed and releases nothing.
the_sweep_runs_when_its_holder_dies_test_() ->
    recorded(fun(Recorded) ->
        {Holder, Monitor} = spawn_monitor(fun() ->
            ok = ?WORKER:hold(),
            ok = ?WORKER:enqueue_leaf_change([<<"Parent">>]),
            receive
                never -> ok
            end
        end),
        exit(Holder, kill),
        receive
            {'DOWN', Monitor, process, Holder, killed} -> ok
        end,
        ok = ?WORKER:enqueue_leaf_change([<<"Second">>]),
        ok = beamtalk_test_wait:until(fun() ->
            lists:member(<<"Second">>, lists:append([Names || {leaf, Names} <- Recorded()]))
        end),
        ok = ?WORKER:enqueue_leaf_change([<<"Third">>]),
        ok = beamtalk_test_wait:until(fun() -> lists:last(Recorded()) =:= {leaf, [<<"Third">>]} end)
    end).

only_the_holder_releases_the_sweep_test_() ->
    recorded(fun(Recorded) ->
        ok = ?WORKER:hold(),
        ok = ?WORKER:enqueue_leaf_change([<<"Parent">>]),
        {Other, Monitor} = spawn_monitor(fun() ->
            ok = ?WORKER:hold(),
            ok = ?WORKER:release(#{classes => [], superclasses => []})
        end),
        receive
            {'DOWN', Monitor, process, Other, normal} -> ok
        end,
        ?assertEqual({error, unknown_request}, gen_server:call(?WORKER, barrier)),
        ?assertEqual([], Recorded()),
        %% Who needs the findings now does not wait for the holder.
        ok = ?WORKER:sync(5000),
        ?assertEqual([{leaf, [<<"Parent">>]}], Recorded())
    end).

%% Run `Test` with the worker's three re-checks replaced by ones that only record
%% that they were called. `Recorded()` answers the calls so far, in order.
recorded(Test) ->
    Module = beamtalk_repl_loader_recheck,
    {setup,
        fun() ->
            ok = meck:new(Module, [passthrough]),
            ok = meck:expect(Module, maybe_trigger_leaf_change_recheck, fun(_, _) -> ok end),
            ok = meck:expect(Module, maybe_trigger_shape_recheck, fun(_) -> ok end),
            ok = meck:expect(Module, maybe_trigger_alias_change_recheck, fun(_) -> ok end),
            worker_setup()
        end,
        fun(Started) ->
            worker_teardown(Started),
            meck:unload(Module)
        end,
        fun(_) -> ?_test(Test(fun recorded_calls/0)) end}.

recorded_calls() ->
    lists:append([
        case Call of
            {_, maybe_trigger_leaf_change_recheck, [Names, []]} ->
                [{leaf, Names}];
            {_, maybe_trigger_leaf_change_recheck, [Names, Except]} ->
                [{leaf, Names, Except}];
            {_, maybe_trigger_shape_recheck, [Classes]} ->
                [{shape, [N || #{name := N} <- Classes]}];
            {_, maybe_trigger_alias_change_recheck, [Names]} ->
                [{alias, Names}];
            _ ->
                []
        end
     || {_, Call, _} <- meck:history(beamtalk_repl_loader_recheck)
    ]).

while_suspended(Enqueue) ->
    ok = sys:suspend(?WORKER),
    Enqueue(),
    ok = sys:resume(?WORKER).
