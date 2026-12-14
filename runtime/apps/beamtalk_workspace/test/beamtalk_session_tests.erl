%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_session_tests).

-moduledoc """
Integration tests for REPL sessions

Tests the session-per-connection architecture.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% Test Fixture

%% Setup: Start supervisor for each test
session_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun session_creation/1,
        fun start_session/1,
        fun multiple_sessions/1,
        fun independent_bindings/1,
        fun clear_bindings/1,
        fun session_cleanup/1,
        fun invalid_request/1,
        fun supervisor_flags/1,
        fun supervisor_child_count/1
    ]}.

setup() ->
    %% Defensively stop any supervisor a prior fixture/module left registered, so
    %% this start_link/0 never hits {already_started, _}. Unlink the
    %% fresh one so the cleanup shutdown below does not propagate to the runner.
    stop_session_sup(),
    {ok, SupPid} = beamtalk_session_sup:start_link(),
    unlink(SupPid),
    SupPid.

cleanup(_SupPid) ->
    %% Synchronously stop the supervisor and wait until its registered name is
    %% gone before the next fixture's setup runs. `exit(_, kill) + timer:sleep/1`
    %% is a non-deterministic wait that, under CI load/ordering, can leave the
    %% registered `beamtalk_session_sup` alive into the next test.
    stop_session_sup(),
    ok.

%% Stop the locally-registered session supervisor (and all supervised shells) if
%% one is running, blocking until the registered name clears so a later fixture's
%% start_link/0 never collides with {already_started, _}.
stop_session_sup() ->
    case whereis(beamtalk_session_sup) of
        undefined ->
            ok;
        SupPid ->
            Ref = erlang:monitor(process, SupPid),
            exit(SupPid, shutdown),
            receive
                {'DOWN', Ref, process, SupPid, _} -> ok
            after 5000 ->
                %% Graceful shutdown stalled — force-kill and block on the DOWN so
                %% the name is guaranteed clear before returning.
                erlang:demonitor(Ref, [flush]),
                Ref2 = erlang:monitor(process, SupPid),
                exit(SupPid, kill),
                receive
                    {'DOWN', Ref2, process, SupPid, _} -> ok
                after 5000 -> erlang:demonitor(Ref2, [flush])
                end
            end
    end.

%%% Session Creation Tests

session_creation(SupPid) ->
    %% Session supervisor should be running
    [
        ?_assert(is_pid(SupPid)),
        ?_assert(is_process_alive(SupPid))
    ].

start_session(_SupPid) ->
    %% Start a session
    SessionId = <<"test_session">>,
    {ok, SessionPid} = beamtalk_session_sup:start_session(SessionId),

    [
        ?_assert(is_pid(SessionPid)),
        ?_assert(is_process_alive(SessionPid))
    ].

multiple_sessions(_SupPid) ->
    %% Start two sessions
    {ok, Session1} = beamtalk_session_sup:start_session(<<"session_1">>),
    {ok, Session2} = beamtalk_session_sup:start_session(<<"session_2">>),

    [
        ?_assert(is_pid(Session1)),
        ?_assert(is_pid(Session2)),
        ?_assertNot(Session1 =:= Session2)
    ].

%%% Session Isolation Tests

independent_bindings(_SupPid) ->
    %% Start two sessions
    {ok, Session1} = beamtalk_session_sup:start_session(<<"session_1">>),
    {ok, Session2} = beamtalk_session_sup:start_session(<<"session_2">>),

    %% Get bindings from both sessions
    {ok, Bindings1} = beamtalk_repl_shell:get_bindings(Session1),
    {ok, Bindings2} = beamtalk_repl_shell:get_bindings(Session2),

    %% Both should start with empty bindings
    [
        ?_assertEqual(#{}, Bindings1),
        ?_assertEqual(#{}, Bindings2)
    ].

clear_bindings(_SupPid) ->
    %% A queued `clear` mutation (what `Session current clear` enqueues) empties
    %% the locals when the running eval is interrupted.
    {ok, SessionPid} = beamtalk_session_sup:start_session(<<"session_1">>),
    FakeWorker = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    beamtalk_test_repl:inject_shell_worker(
        SessionPid,
        FakeWorker,
        fun(_) -> make_ref() end,
        {async, self()},
        fun(State) ->
            State1 = beamtalk_repl_state:set_bindings(#{existing => 5}, State),
            beamtalk_repl_state:add_pending_mutation({clear, undefined, undefined}, State1)
        end
    ),
    ok = beamtalk_repl_shell:interrupt(SessionPid),
    {ok, Bindings} = beamtalk_repl_shell:get_bindings(SessionPid),
    [?_assertEqual(#{}, Bindings)].

%%% Session Cleanup Tests

session_cleanup(_SupPid) ->
    %% Start session
    {ok, SessionPid} = beamtalk_session_sup:start_session(<<"session_1">>),
    ?assert(is_process_alive(SessionPid)),

    %% Monitor session to detect when it dies
    MRef = erlang:monitor(process, SessionPid),

    %% Kill session
    exit(SessionPid, kill),

    %% Wait for session to die
    ?awaitMessage({'DOWN', MRef, process, SessionPid, _Reason}, 1000),

    %% Session should be gone
    [?_assertNot(is_process_alive(SessionPid))].

%%% Error Handling Tests

invalid_request(_SupPid) ->
    %% Start session
    {ok, SessionPid} = beamtalk_session_sup:start_session(<<"session_1">>),

    %% Send invalid request (gen_server should respond with error)
    Response = gen_server:call(SessionPid, {invalid_request}),

    [
        ?_assertMatch({error, _}, Response),
        ?_assert(is_process_alive(SessionPid))
    ].

%%% Supervisor Tests

supervisor_flags(SupPid) ->
    %% Get supervisor children
    Children = supervisor:which_children(SupPid),

    %% Should start with no children (simple_one_for_one)
    [?_assertEqual([], Children)].

supervisor_child_count(SupPid) ->
    %% Start sessions
    {ok, _Session1} = beamtalk_session_sup:start_session(<<"s1">>),
    {ok, _Session2} = beamtalk_session_sup:start_session(<<"s2">>),

    %% Count children
    ChildCount = supervisor:count_children(SupPid),
    Active = proplists:get_value(active, ChildCount),

    %% Should have 2 active sessions
    [?_assertEqual(2, Active)].
