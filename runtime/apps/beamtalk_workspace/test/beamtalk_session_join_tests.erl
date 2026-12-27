%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_session_join_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Joined sessions (BT-5768, ADR 0081 amendment): a second shell attaches to an
existing session and shares its locals and eval queue. The session is
reference-counted by connection (no owner), each remaining shell is told when a
peer leaves, and `connections` is visible through `sessions` and `Session info`.
An unknown, ended or malformed id is refused with a structured error. A session
nobody joined keeps its old behaviour.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_ws_state.hrl").

join_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun join_counts_connections/1,
        fun joined_session_ends_when_last_connection_leaves/1,
        fun joined_session_survives_first_leaving_and_notifies_peer/1,
        fun leaving_order_does_not_matter/1,
        fun unjoined_session_keeps_detach_behaviour/1,
        fun a_gone_client_ends_only_its_own_eval_and_only_when_asked/1,
        fun busy_unjoined_session_refuses_second_eval/1,
        fun joined_session_queues_evals_in_arrival_order/1,
        fun queued_eval_of_a_departed_shell_is_skipped/1,
        fun interrupt_of_queued_eval_leaves_running_eval_alone/1,
        fun interrupt_op_targets_an_eval_with_a_numeric_message_id/1,
        fun interrupt_of_running_eval_starts_the_next_queued/1,
        fun stale_interrupt_target_does_not_kill_a_synchronous_eval/1,
        fun interrupt_drops_a_queued_entry_run/1,
        fun untargeted_interrupt_on_joined_session_is_refused/1,
        fun untargeted_interrupt_on_unjoined_session_still_cancels/1,
        fun untargeted_interrupt_works_again_once_the_peer_has_left/1,
        fun untargeted_interrupt_on_an_idle_joined_session_is_ok/1,
        fun interrupt_target_shared_by_two_evals_is_refused/1,
        fun a_second_leave_by_the_same_caller_never_stops_the_session/1,
        fun close_against_a_busy_joined_shell_does_not_stop_it/1,
        fun close_op_on_the_websocket_closes_the_socket_of_a_joined_session/1,
        fun close_op_on_the_websocket_closes_the_socket_of_a_plain_session/1,
        fun read_only_close_leaves_a_session_that_another_client_resumed/1,
        fun read_only_close_leaves_a_session_whose_other_client_is_disconnected/1,
        fun read_only_close_ends_a_session_nobody_else_used/1,
        fun untargeted_interrupt_stops_a_synchronous_eval_on_a_joined_session/1,
        fun close_on_joined_session_only_disconnects_caller/1,
        fun close_on_unjoined_session_stops_it/1,
        fun targeted_close_on_joined_session_leaves_the_other_shell_running/1,
        fun targeted_close_on_unjoined_session_stops_it/1,
        fun program_exit_on_joined_session_ends_it_for_every_shell/1,
        fun join_to_stopped_session_answers_gone/1,
        fun sessions_op_reports_connections/1,
        fun session_meta_reports_connections/1,
        fun join_error_is_structured_and_names_the_id/1,
        fun valid_id_shape/1
    ]}.

setup() ->
    ok = beamtalk_test_boot:boot_real_stdlib('TestCase'),
    ok = beamtalk_test_boot:compiler(),
    ok = beamtalk_session_table:new(),
    {ok, SupPid} = beamtalk_session_sup:start_link(),
    unlink(SupPid),
    SupPid.

cleanup(SupPid) ->
    exit(SupPid, shutdown),
    beamtalk_test_wait:dead(SupPid),
    ets:delete_all_objects(beamtalk_sessions),
    ok.

new_session(Id) ->
    {ok, Pid} = beamtalk_session_sup:start_session(Id, #{kind => <<"repl">>}),
    true = beamtalk_session_table:insert(Id, Pid),
    Pid.

%% A stand-in for a WebSocket handler: it forwards what it receives to its owner.
new_client() ->
    Owner = self(),
    spawn(fun() -> client_loop(Owner) end).

client_loop(Owner) ->
    receive
        stop ->
            ok;
        Msg ->
            Owner ! {client_got, self(), Msg},
            client_loop(Owner)
    end.

disconnect(Client) ->
    Client ! stop,
    beamtalk_test_wait:dead(Client).

%% White-box: pins the shell's state as `{SessionId, State, Worker}` with
%% `Worker = {Pid, MonitorRef, {async, Subscriber}} | undefined`. No public API
%% reads the running eval's pid, and none installs a worker without a real eval.
worker_of(Session) ->
    {_, _, Worker} = sys:get_state(Session),
    Worker.

fake_worker(Session) ->
    fake_worker(Session, self()).

fake_worker(Session, Subscriber) ->
    fake_worker(Session, Subscriber, async).

fake_worker(Session, Subscriber, Kind) ->
    Worker = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    %% Monitored from inside the shell, as a real eval worker is, so its death
    %% reaches the shell's `DOWN` clause.
    beamtalk_test_repl:inject_shell_worker(
        Session, Worker, fun(W) -> erlang:monitor(process, W) end, {Kind, Subscriber}
    ),
    Worker.

join_counts_connections(_) ->
    {"join returns the connection count, attach is idempotent per client", fun() ->
        S = new_session(<<"j-1">>),
        A = new_client(),
        B = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        ?assertEqual({ok, 1}, beamtalk_repl_shell:connections(S)),
        ?assertEqual({ok, 2}, beamtalk_repl_shell:join(S, B)),
        ?assertEqual({ok, 2}, beamtalk_repl_shell:join(S, B)),
        ?assertEqual({ok, 2}, beamtalk_repl_shell:connections(S)),
        disconnect(A),
        disconnect(B)
    end}.

joined_session_ends_when_last_connection_leaves(_) ->
    {"a joined session ends, and its row goes, when the last connection leaves", fun() ->
        S = new_session(<<"j-2">>),
        Mon = erlang:monitor(process, S),
        A = new_client(),
        B = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        {ok, 2} = beamtalk_repl_shell:join(S, B),
        disconnect(A),
        beamtalk_test_wait:until(fun() -> beamtalk_repl_shell:connections(S) =:= {ok, 1} end),
        ?assert(is_process_alive(S)),
        disconnect(B),
        receive
            {'DOWN', Mon, process, S, normal} -> ok
        after 5000 -> ?assert(false)
        end,
        ?assertEqual(error, beamtalk_session_table:lookup(<<"j-2">>))
    end}.

joined_session_survives_first_leaving_and_notifies_peer(_) ->
    {"the first shell may leave: the session lives and the peer gets a notice", fun() ->
        S = new_session(<<"j-3">>),
        A = new_client(),
        B = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        {ok, 2} = beamtalk_repl_shell:join(S, B),
        disconnect(A),
        receive
            {client_got, B, {session_peer_left, 1}} -> ok
        after 5000 -> ?assert(false)
        end,
        ?assert(is_process_alive(S)),
        ?assertEqual({ok, S}, beamtalk_session_table:lookup_alive(<<"j-3">>)),
        disconnect(B)
    end}.

leaving_order_does_not_matter(_) ->
    {"there is no owner: the joiner leaving first leaves the creator's session up", fun() ->
        S = new_session(<<"j-4">>),
        A = new_client(),
        B = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        {ok, 2} = beamtalk_repl_shell:join(S, B),
        disconnect(B),
        receive
            {client_got, A, {session_peer_left, 1}} -> ok
        after 5000 -> ?assert(false)
        end,
        ?assert(is_process_alive(S)),
        Mon = erlang:monitor(process, S),
        disconnect(A),
        receive
            {'DOWN', Mon, process, S, normal} -> ok
        after 5000 -> ?assert(false)
        end
    end}.

unjoined_session_keeps_detach_behaviour(_) ->
    {"without a join the last disconnect only detaches (still resumable)", fun() ->
        S = new_session(<<"j-5">>),
        A = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        disconnect(A),
        beamtalk_test_wait:until(fun() ->
            beamtalk_repl_shell:lifecycle_state(S) =:= detached
        end),
        ?assert(is_process_alive(S)),
        ?assertMatch({ok, S}, beamtalk_session_table:lookup_alive(<<"j-5">>))
    end}.

a_gone_client_ends_only_its_own_eval_and_only_when_asked(_) ->
    {"interrupt_on_disconnect ends the eval of the client that asked, in a shared session too",
        fun() ->
            Run = fun(Id, Asks, Runner, Leaver, Leave, Kind) ->
                S = new_session(Id),
                Clients = #{agent => new_client(), person => new_client()},
                [{ok, _} = beamtalk_repl_shell:join(S, C) || C <- maps:values(Clients)],
                [
                    ok = beamtalk_repl_shell:interrupt_on_disconnect(S, maps:get(agent, Clients))
                 || Asks
                ],
                W = fake_worker(S, maps:get(Runner, Clients), Kind),
                Leave(S, maps:get(Leaver, Clients)),
                beamtalk_test_wait:until(fun() ->
                    beamtalk_repl_shell:connections(S) =:= {ok, 1}
                end),
                Alive = is_process_alive(W),
                ?assertEqual(Alive, worker_of(S) =/= undefined),
                ?assert(is_process_alive(S)),
                Alive
            end,
            Lost = fun(_, C) -> disconnect(C) end,
            Closed = fun(S, C) -> left = beamtalk_repl_shell:leave(S, C) end,
            ?assertNot(Run(<<"j-5a">>, true, agent, agent, Lost, async)),
            ?assertNot(Run(<<"j-5t">>, true, agent, agent, Lost, async_trace)),
            ?assertNot(Run(<<"j-5b">>, true, agent, agent, Closed, async)),
            ?assert(Run(<<"j-5c">>, false, agent, agent, Lost, async)),
            ?assert(Run(<<"j-5d">>, true, person, agent, Lost, async)),
            ?assert(Run(<<"j-5e">>, true, person, person, Lost, async))
        end}.

busy_unjoined_session_refuses_second_eval(_) ->
    {"an unjoined session still answers eval_busy to a concurrent eval", fun() ->
        S = new_session(<<"j-6">>),
        W = fake_worker(S),
        ?assertMatch(
            {error, #beamtalk_error{kind = eval_busy}, _, _}, beamtalk_repl_shell:eval(S, <<"1">>)
        ),
        W ! stop
    end}.

joined_session_queues_evals_in_arrival_order(_) ->
    {"a joined session queues evals mid-eval and runs them in arrival order",
        {timeout, 60, fun() ->
            S = new_session(<<"j-7">>),
            A = new_client(),
            B = new_client(),
            ok = beamtalk_repl_shell:attach(S, A),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            W = fake_worker(S),
            Me = self(),
            %% Each shell's eval is its own subscriber, so it gets its own result only.
            SubA = spawn(fun() -> sub(Me, a) end),
            SubB = spawn(fun() -> sub(Me, b) end),
            ok = beamtalk_repl_shell:eval_async(S, "x := 1", SubA, #{}),
            ok = beamtalk_repl_shell:eval_async(S, "x + 1", SubB, #{}),
            %% Nothing is refused: both are queued behind the running worker.
            beamtalk_test_wait:until(fun() -> queue_len(S) =:= 2 end),
            %% Let the fake worker finish: the shell sees its DOWN and drains the queue.
            exit(W, kill),
            ?assertEqual({a, ok, 1}, recv(a)),
            ?assertEqual({b, ok, 2}, recv(b)),
            %% Both ran against the one session's bindings: B saw A's `x`.
            disconnect(A),
            disconnect(B)
        end}}.

sub(Me, Who) ->
    receive
        {eval_done, Value, _Output, _Warnings} -> Me ! {Who, ok, Value};
        {eval_error, Err, _, _} -> Me ! {Who, error, Err};
        _ -> sub(Me, Who)
    end.

recv(Who) ->
    receive
        {Who, Tag, V} -> {Who, Tag, V}
    after 15000 -> timeout
    end.

recv_within(Who, Ms) ->
    receive
        {Who, Tag, V} -> {Who, Tag, V}
    after Ms -> timeout
    end.

%% White-box: reads the shell's `beamtalk_session_eval_queue` process-dictionary entry; the queue is private to the shell.
queue_len(S) ->
    %% The queue lives in the shell's process dictionary.
    {dictionary, Dict} = erlang:process_info(S, dictionary),
    case lists:keyfind(beamtalk_session_eval_queue, 1, Dict) of
        {_, Q} -> queue:len(Q);
        false -> 0
    end.

queued_eval_of_a_departed_shell_is_skipped(_) ->
    {"a queued eval whose shell has gone is dropped, not run", fun() ->
        S = new_session(<<"j-8">>),
        A = new_client(),
        B = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        {ok, 2} = beamtalk_repl_shell:join(S, B),
        W = fake_worker(S),
        Gone = spawn(fun() -> ok end),
        beamtalk_test_wait:dead(Gone),
        ok = beamtalk_repl_shell:eval_async(S, <<"1">>, Gone, #{}),
        beamtalk_test_wait:until(fun() -> queue_len(S) =:= 1 end),
        exit(W, kill),
        beamtalk_test_wait:until(fun() ->
            worker_of(S) =:= undefined andalso queue_len(S) =:= 0
        end),
        disconnect(A),
        disconnect(B)
    end}.

stale_interrupt_target_does_not_kill_a_synchronous_eval(_) ->
    {"a late interrupt for a finished streaming eval leaves a later synchronous eval alone",
        {timeout, 60, fun() ->
            S = new_session(<<"j-16">>),
            A = new_client(),
            B = new_client(),
            ok = beamtalk_repl_shell:attach(S, A),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            Me = self(),
            SubA = spawn(fun() -> sub(Me, a) end),
            ok = beamtalk_repl_shell:eval_async(S, "1", SubA, #{msg_id => <<"old">>}),
            ?assertEqual({a, ok, 1}, recv(a)),
            Caller = spawn(fun() ->
                Me ! {sync, beamtalk_repl_shell:eval(S, "Timer sleep: 30000. 2")}
            end),
            beamtalk_test_wait:until(fun() ->
                worker_of(S) =/= undefined
            end),
            {WPid, _, _} = worker_of(S),
            ok = beamtalk_repl_shell:interrupt(S, <<"old">>),
            ?assert(is_process_alive(WPid)),
            %% An untargeted interrupt still stops it, as before.
            ok = beamtalk_repl_shell:interrupt(S),
            receive
                {sync, {error, #beamtalk_error{kind = interrupted}, _, _}} -> ok
            after 5000 -> ?assert(false)
            end,
            _ = Caller,
            disconnect(A),
            disconnect(B)
        end}}.

interrupt_drops_a_queued_entry_run(_) ->
    {"a queued `beamtalk run` entry is dropped by an interrupt naming it (BT-5768)",
        {timeout, 60, fun() ->
            {S, A, B} = two_shells_one_running_one_queued(<<"j-17">>),
            Me = self(),
            SubB = spawn(fun() -> sub(Me, run) end),
            ok = beamtalk_repl_shell:dispatch_async(
                S, <<"Greeter">>, <<"run">>, [], SubB, <<"run1">>
            ),
            beamtalk_test_wait:until(fun() -> queue_len(S) =:= 2 end),
            ok = beamtalk_repl_shell:interrupt(S, <<"run1">>),
            ?assertMatch({run, error, #beamtalk_error{kind = interrupted}}, recv(run)),
            ?assertEqual(1, queue_len(S)),
            disconnect(A),
            disconnect(B)
        end}}.

untargeted_interrupt_on_joined_session_is_refused(_) ->
    {"without a target a joined session cannot tell whose eval to cancel, so it cancels none",
        {timeout, 60, fun() ->
            {S, A, B} = two_shells_one_running_one_queued(<<"j-18">>),
            {WPid, _, _} = worker_of(S),
            ?assertEqual({error, target_required}, beamtalk_repl_shell:interrupt(S, undefined)),
            ?assert(is_process_alive(WPid)),
            ?assertEqual(1, queue_len(S)),
            %% The request the op builds is a structured refusal.
            Msg = beamtalk_test_repl:make_msg(<<"interrupt">>, <<"i-1">>, <<"j-18">>),
            ?assertMatch(
                {error, #beamtalk_error{kind = interrupt_target_required}},
                beamtalk_repl_ops_actors:handle_term(<<"interrupt">>, #{}, Msg, S)
            ),
            ?assert(is_process_alive(WPid)),
            disconnect(A),
            disconnect(B)
        end}}.

untargeted_interrupt_on_unjoined_session_still_cancels(_) ->
    {"a session nobody joined keeps cancelling whatever runs, as before",
        {timeout, 60, fun() ->
            S = new_session(<<"j-19">>),
            A = new_client(),
            ok = beamtalk_repl_shell:attach(S, A),
            Me = self(),
            SubA = spawn(fun() -> sub(Me, a) end),
            ok = beamtalk_repl_shell:eval_async(S, "Timer sleep: 30000. 1", SubA, #{}),
            beamtalk_test_wait:until(fun() ->
                worker_of(S) =/= undefined
            end),
            ?assertEqual(ok, beamtalk_repl_shell:interrupt(S, undefined)),
            ?assertMatch({a, error, #beamtalk_error{kind = interrupted}}, recv(a)),
            disconnect(A)
        end}}.

untargeted_interrupt_works_again_once_the_peer_has_left(_) ->
    {"join, leave, untargeted interrupt: back to cancelling the running eval (IDE / MCP)",
        {timeout, 60, fun() ->
            {S, A, B} = two_shells_one_running_one_queued(<<"j-20">>),
            disconnect(B),
            beamtalk_test_wait:until(fun() -> beamtalk_repl_shell:connections(S) =:= {ok, 1} end),
            ?assertEqual(ok, beamtalk_repl_shell:interrupt(S, undefined)),
            ?assertMatch({a, error, #beamtalk_error{kind = interrupted}}, recv(a)),
            disconnect(A)
        end}}.

untargeted_interrupt_stops_a_synchronous_eval_on_a_joined_session(_) ->
    {"a synchronous eval has no shell to name it, so an untargeted interrupt still stops it",
        {timeout, 60, fun() ->
            S = new_session(<<"j-21">>),
            A = new_client(),
            B = new_client(),
            ok = beamtalk_repl_shell:attach(S, A),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            Me = self(),
            _ = spawn(fun() ->
                Me ! {sync, beamtalk_repl_shell:eval(S, "Timer sleep: 30000. 2")}
            end),
            beamtalk_test_wait:until(fun() ->
                worker_of(S) =/= undefined
            end),
            ?assertEqual(ok, beamtalk_repl_shell:interrupt(S, undefined)),
            receive
                {sync, {error, #beamtalk_error{kind = interrupted}, _, _}} -> ok
            after 5000 -> ?assert(false)
            end,
            disconnect(A),
            disconnect(B)
        end}}.

untargeted_interrupt_on_an_idle_joined_session_is_ok(_) ->
    {"nothing running (even after a finished streaming eval): an untargeted interrupt is just ok",
        {timeout, 60, fun() ->
            S = new_session(<<"j-22">>),
            A = new_client(),
            B = new_client(),
            ok = beamtalk_repl_shell:attach(S, A),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            Me = self(),
            SubA = spawn(fun() -> sub(Me, a) end),
            ok = beamtalk_repl_shell:eval_async(S, "1", SubA, #{msg_id => <<"done1">>}),
            ?assertEqual({a, ok, 1}, recv(a)),
            ?assertEqual(ok, beamtalk_repl_shell:interrupt(S, undefined)),
            disconnect(A),
            disconnect(B)
        end}}.

interrupt_target_shared_by_two_evals_is_refused(_) ->
    {"two shells that picked the same message id: the interrupt guesses neither",
        {timeout, 60, fun() ->
            {S, A, B} = two_shells_one_running_one_queued(<<"j-23">>),
            {WPid, _, _} = worker_of(S),
            Me = self(),
            SubB = spawn(fun() -> sub(Me, dup) end),
            %% B's eval reuses the id of A's running one.
            ok = beamtalk_repl_shell:eval_async(S, "3", SubB, #{msg_id => <<"a1">>}),
            beamtalk_test_wait:until(fun() -> queue_len(S) =:= 2 end),
            ?assertEqual({error, target_ambiguous}, beamtalk_repl_shell:interrupt(S, <<"a1">>)),
            ?assert(is_process_alive(WPid)),
            ?assertEqual(2, queue_len(S)),
            disconnect(A),
            disconnect(B)
        end}}.

a_second_leave_by_the_same_caller_never_stops_the_session(_) ->
    {"a caller that already left is `not_connected`, which must not stop the others' session",
        fun() ->
            S = new_session(<<"j-24">>),
            A = new_client(),
            B = new_client(),
            ok = beamtalk_repl_shell:attach(S, A),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            ?assertEqual(left, beamtalk_repl_shell:leave(S, A)),
            ?assertEqual(not_connected, beamtalk_repl_shell:leave(S, A)),
            ?assert(is_process_alive(S)),
            ?assertEqual({ok, 1}, beamtalk_repl_shell:connections(S)),
            disconnect(A),
            disconnect(B)
        end}.

close_against_a_busy_joined_shell_does_not_stop_it(_) ->
    {"a shell too busy to answer `leave` is alive and shared: `close` reports it, never stops it",
        {timeout, 60, fun() ->
            S = new_session(<<"j-25">>),
            A = new_client(),
            B = new_client(),
            ok = beamtalk_repl_shell:attach(S, A),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            Msg = beamtalk_test_repl:make_msg(<<"close">>, <<"c-1">>, undefined),
            ok = sys:suspend(S),
            %% BT-6081: a short control timeout instead of the 5 s default.
            Result = beamtalk_test_boot:with_app_env(
                beamtalk_workspace,
                shell_control_timeout_ms,
                200,
                fun() -> beamtalk_repl_ops_session:handle_term(<<"close">>, #{}, Msg, S) end
            ),
            ok = sys:resume(S),
            ?assertMatch({error, #beamtalk_error{kind = session_unavailable}}, Result),
            ?assert(is_process_alive(S)),
            ?assertEqual({ok, 2}, beamtalk_repl_shell:connections(S)),
            disconnect(A),
            disconnect(B)
        end}}.

ws_state_for(S, Id) ->
    #ws_state{
        authenticated = true,
        session_id = Id,
        session_pid = S,
        session_mon = make_ref(),
        peer = {{127, 0, 0, 1}, 54321},
        pending_eval = undefined,
        io_capture_pid = undefined,
        stdin_ref = undefined,
        log_subscribed = false
    }.

ws_close_frames(S, Id) ->
    ws_close_frames_in(ws_state_for(S, Id)).

ws_close_frames_in(State) ->
    Json = iolist_to_binary(json:encode(#{<<"op">> => <<"close">>, <<"id">> => <<"c-9">>})),
    {Frames, _State} = beamtalk_ws_handler:websocket_handle({text, Json}, State),
    Frames.

close_op_on_the_websocket_closes_the_socket_of_a_joined_session(_) ->
    {"`close` on a joined session answers ok, closes this socket, and the session lives on",
        fun() ->
            S = new_session(<<"j-26">>),
            B = new_client(),
            ok = beamtalk_repl_shell:attach(S, self()),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            Frames = ws_close_frames(S, <<"j-26">>),
            ?assertMatch([{text, _}, {close, 1000, _}], Frames),
            ?assert(is_process_alive(S)),
            ?assertEqual({ok, 1}, beamtalk_repl_shell:connections(S)),
            disconnect(B)
        end}.

%% `resume` attaches a second client and does not join, whichever of the two came
%% first and whichever closes.
read_only_close_leaves_a_session_that_another_client_resumed(_) ->
    {"`close` without `change` access only leaves a session another client is attached to", fun() ->
            S = new_session(<<"j-28">>),
            Other = new_client(),
            ok = beamtalk_repl_shell:attach(S, self()),
            ok = beamtalk_repl_shell:attach(S, Other),
            Frames = ws_close_frames_in((ws_state_for(S, <<"j-28">>))#ws_state{grant = [read]}),
            ?assertMatch([{text, _}, {close, 1000, _}], Frames),
            ?assertEqual({ok, 1}, beamtalk_repl_shell:connections(S)),
            disconnect(Other)
        end}.

read_only_close_leaves_a_session_whose_other_client_is_disconnected(_) ->
    {"`close` without `change` access leaves the running evaluation of a client that is away",
        fun() ->
            S = new_session(<<"j-30">>),
            Other = new_client(),
            ok = beamtalk_repl_shell:attach(S, Other),
            ok = beamtalk_repl_shell:attach(S, self()),
            Eval = fake_worker(S),
            disconnect(Other),
            ok = beamtalk_test_wait:until(fun() ->
                beamtalk_repl_shell:connections(S) =:= {ok, 1}
            end),
            Frames = ws_close_frames_in((ws_state_for(S, <<"j-30">>))#ws_state{grant = [read]}),
            ?assertMatch([{text, _}, {close, 1000, _}], Frames),
            ?assertEqual({ok, 0}, beamtalk_repl_shell:connections(S)),
            ?assertEqual(busy, beamtalk_repl_shell:lifecycle_state(S, 1000)),
            ?assert(is_process_alive(Eval)),
            Eval ! stop
        end}.

read_only_close_ends_a_session_nobody_else_used(_) ->
    {"`close` without `change` access ends the session of its only client", fun() ->
        S = new_session(<<"j-29">>),
        Mon = erlang:monitor(process, S),
        ok = beamtalk_repl_shell:attach(S, self()),
        Frames = ws_close_frames_in((ws_state_for(S, <<"j-29">>))#ws_state{grant = [read]}),
        ?assertMatch([{text, _}, {close, 1000, _}], Frames),
        receive
            {'DOWN', Mon, process, S, normal} -> ok
        after 5000 -> ?assert(false)
        end
    end}.

close_op_on_the_websocket_closes_the_socket_of_a_plain_session(_) ->
    {"`close` on a session nobody joined still stops it, and closes the socket", fun() ->
        S = new_session(<<"j-27">>),
        Mon = erlang:monitor(process, S),
        ok = beamtalk_repl_shell:attach(S, self()),
        Frames = ws_close_frames(S, <<"j-27">>),
        ?assertMatch([{text, _}, {close, 1000, _}], Frames),
        receive
            {'DOWN', Mon, process, S, _} -> ok
        after 5000 -> ?assert(false)
        end
    end}.

close_on_joined_session_only_disconnects_caller(_) ->
    {"`close` from one shell of a joined session leaves; the last one ends it", fun() ->
        S = new_session(<<"j-9">>),
        A = new_client(),
        B = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        {ok, 2} = beamtalk_repl_shell:join(S, B),
        ?assertEqual(left, beamtalk_repl_shell:leave(S, A)),
        ?assert(is_process_alive(S)),
        ?assertEqual({ok, 1}, beamtalk_repl_shell:connections(S)),
        Mon = erlang:monitor(process, S),
        ?assertEqual(ended, beamtalk_repl_shell:leave(S, B)),
        receive
            {'DOWN', Mon, process, S, normal} -> ok
        after 5000 -> ?assert(false)
        end,
        disconnect(A),
        disconnect(B)
    end}.

close_on_unjoined_session_stops_it(_) ->
    {"leave on an unjoined session is `not_joined`, so `close` stops it as before", fun() ->
        S = new_session(<<"j-10">>),
        A = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        ?assertEqual(not_joined, beamtalk_repl_shell:leave(S, A)),
        ?assert(is_process_alive(S)),
        disconnect(A)
    end}.

targeted_close_on_joined_session_leaves_the_other_shell_running(_) ->
    {"BT-5899: an id-targeted `close` from one of two joined shells drops only that shell", fun() ->
            Id = <<"j-30">>,
            S = new_session(Id),
            B = new_client(),
            %% The test process is the closing shell; `B` is the other one.
            ok = beamtalk_repl_shell:attach(S, self()),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            Msg = beamtalk_test_repl:make_msg(<<"close">>, <<"c-30">>, Id),
            ?assertEqual(
                {status, ok},
                beamtalk_repl_ops_session:handle_term(<<"close">>, #{}, Msg, undefined)
            ),
            ?assert(is_process_alive(S)),
            ?assertEqual({ok, 1}, beamtalk_repl_shell:connections(S)),
            ?assertMatch({ok, S}, beamtalk_session_table:lookup_alive(Id)),
            %% The last connection going ends the session.
            Mon = erlang:monitor(process, S),
            ?assertEqual(ended, beamtalk_repl_shell:leave(S, B)),
            receive
                {'DOWN', Mon, process, S, normal} -> ok
            after 5000 -> ?assert(false)
            end,
            disconnect(B)
        end}.

targeted_close_on_unjoined_session_stops_it(_) ->
    {"BT-5899: an id-targeted `close` on a session nobody joined still stops it", fun() ->
        Id = <<"j-31">>,
        S = new_session(Id),
        Mon = erlang:monitor(process, S),
        Msg = beamtalk_test_repl:make_msg(<<"close">>, <<"c-31">>, Id),
        ?assertEqual(
            {status, ok}, beamtalk_repl_ops_session:handle_term(<<"close">>, #{}, Msg, undefined)
        ),
        receive
            {'DOWN', Mon, process, S, _} -> ok
        after 5000 -> ?assert(false)
        end
    end}.

program_exit_on_joined_session_ends_it_for_every_shell(_) ->
    {"BT-5899: `Program exit:` from one joined shell ends the session; every shell sees it end",
        {timeout, 60, fun() ->
            Id = <<"j-32">>,
            S = new_session(Id),
            A = new_client(),
            B = new_client(),
            ok = beamtalk_repl_shell:attach(S, A),
            {ok, 2} = beamtalk_repl_shell:join(S, B),
            %% Each shell's WebSocket handler monitors the session; model both.
            MonA = erlang:monitor(process, S),
            MonB = erlang:monitor(process, S),
            Me = self(),
            Sub = spawn(fun() -> exit_sub(Me) end),
            %% A real `Program exit:` needs the exit-policy capability, so inject the
            %% worker's `script_exit` result the way beamtalk_repl_shell_tests does.
            Worker = spawn(fun() ->
                receive
                    stop -> ok
                end
            end),
            beamtalk_test_repl:inject_shell_worker(
                S, Worker, fun(_) -> make_ref() end, {async, Sub}
            ),
            S !
                {eval_result, Worker, {script_exit, 3, <<>>, [], beamtalk_repl_state:new()}},
            ?assertEqual({exit, 3}, recv_exit()),
            lists:foreach(
                fun(Mon) ->
                    receive
                        {'DOWN', Mon, process, S, normal} -> ok
                    after 5000 -> ?assert(false)
                    end
                end,
                [MonA, MonB]
            ),
            ?assertNot(is_process_alive(S)),
            %% Each shell's handler turns the session DOWN into a deliberate close.
            lists:foreach(
                fun(Mon) ->
                    {Frames, _} = beamtalk_ws_handler:websocket_info(
                        {'DOWN', Mon, process, S, normal},
                        (ws_state_for(S, Id))#ws_state{session_mon = Mon}
                    ),
                    ?assertMatch([{close, 1000, _}], Frames)
                end,
                [MonA, MonB]
            ),
            disconnect(A),
            disconnect(B)
        end}}.

exit_sub(Me) ->
    receive
        {eval_script_exit, Code, _, _} -> Me ! {exit, Code};
        {eval_error, Err, _, _} -> Me ! {exit, {error, Err}};
        _ -> exit_sub(Me)
    end.

recv_exit() ->
    receive
        {exit, _} = M -> M
    after 5000 -> timeout
    end.

join_to_stopped_session_answers_gone(_) ->
    {"joining a shell that has stopped answers `gone`", fun() ->
        S = new_session(<<"j-11">>),
        ok = beamtalk_repl_shell:stop(S),
        beamtalk_test_wait:dead(S),
        C = new_client(),
        ?assertEqual(gone, beamtalk_repl_shell:join(S, C)),
        disconnect(C)
    end}.

sessions_op_reports_connections(_) ->
    {"the `sessions` op lists one row per session with its connection count", fun() ->
        S = new_session(<<"j-12">>),
        A = new_client(),
        B = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        {ok, 2} = beamtalk_repl_shell:join(S, B),
        {sessions, Rows} = beamtalk_repl_ops_session:handle_term(
            <<"sessions">>, #{}, #{}, self()
        ),
        ?assertEqual([#{id => <<"j-12">>, connections => 2}], Rows),
        disconnect(A),
        disconnect(B)
    end}.

session_meta_reports_connections(_) ->
    {"Session info reads the live count; the stored meta carries none", fun() ->
        S = new_session(<<"j-13">>),
        A = new_client(),
        ok = beamtalk_repl_shell:attach(S, A),
        {ok, <<"j-13">>, Meta1} = beamtalk_repl_shell:get_session_meta(S),
        %% Not copied into the minted Session value: that would break value
        %% equality and go stale.
        ?assertNot(maps:is_key(connections, Meta1)),
        Session = #{
            ?BT_CLASS_TAG_KEY => 'Session', id => <<"j-13">>, pid => S, meta => Meta1
        },
        ?assertEqual(1, maps:get(connections, beamtalk_session_primitives:info(Session))),
        B = new_client(),
        {ok, 2} = beamtalk_repl_shell:join(S, B),
        Info = beamtalk_session_primitives:info(Session),
        ?assertEqual(2, maps:get(connections, Info)),
        ?assertEqual(<<"j-13">>, maps:get(id, Info)),
        disconnect(A),
        disconnect(B)
    end}.

%% Two joined shells; A's slow eval is running and B's is queued behind it.
two_shells_one_running_one_queued(Id) ->
    S = new_session(Id),
    A = new_client(),
    B = new_client(),
    ok = beamtalk_repl_shell:attach(S, A),
    {ok, 2} = beamtalk_repl_shell:join(S, B),
    Me = self(),
    SubA = spawn(fun() -> sub(Me, a) end),
    SubB = spawn(fun() -> sub(Me, b) end),
    ok = beamtalk_repl_shell:eval_async(
        S, "Timer sleep: 30000. 1", SubA, #{msg_id => <<"a1">>}
    ),
    beamtalk_test_wait:until(fun() ->
        worker_of(S) =/= undefined
    end),
    ok = beamtalk_repl_shell:eval_async(S, "2", SubB, #{msg_id => <<"b1">>}),
    beamtalk_test_wait:until(fun() -> queue_len(S) =:= 1 end),
    {S, A, B}.

interrupt_of_queued_eval_leaves_running_eval_alone(_) ->
    {"B interrupting its own queued eval does not touch A's running one",
        {timeout, 60, fun() ->
            {S, A, B} = two_shells_one_running_one_queued(<<"j-14">>),
            {WPid, _, _} = worker_of(S),
            ok = beamtalk_repl_shell:interrupt(S, <<"b1">>),
            ?assertMatch({b, error, #beamtalk_error{kind = interrupted}}, recv(b)),
            ?assertEqual(0, queue_len(S)),
            ?assert(is_process_alive(WPid)),
            ?assertEqual(timeout, recv_within(a, 200)),
            disconnect(A),
            disconnect(B)
        end}}.

%% BT-5900: a request `id` may be a JSON number; `interrupt` must be able to name it.
interrupt_op_targets_an_eval_with_a_numeric_message_id(_) ->
    {"the interrupt op's numeric `target` cancels the eval whose message id is that number",
        {timeout, 60, fun() ->
            {S, A, B} = two_shells_one_running_one_queued(<<"j-90">>),
            {WPid, _, _} = worker_of(S),
            Me = self(),
            SubC = spawn(fun() -> sub(Me, c) end),
            ok = beamtalk_repl_shell:eval_async(S, "3", SubC, #{msg_id => 42}),
            beamtalk_test_wait:until(fun() -> queue_len(S) =:= 2 end),
            {ok, Msg} = beamtalk_repl_protocol:decode(
                <<"{\"op\":\"interrupt\",\"id\":\"i1\",\"target\":42}">>
            ),
            ?assertEqual(
                {status, ok},
                beamtalk_repl_ops_actors:handle_term(
                    <<"interrupt">>, #{<<"target">> => 42}, Msg, S
                )
            ),
            ?assertMatch({c, error, #beamtalk_error{kind = interrupted}}, recv(c)),
            ?assertEqual(1, queue_len(S)),
            ?assert(is_process_alive(WPid)),
            ?assertEqual(timeout, recv_within(a, 200)),
            disconnect(A),
            disconnect(B)
        end}}.

interrupt_of_running_eval_starts_the_next_queued(_) ->
    {"interrupting A's running eval answers A and then runs B's queued one",
        {timeout, 60, fun() ->
            {S, A, B} = two_shells_one_running_one_queued(<<"j-15">>),
            ok = beamtalk_repl_shell:interrupt(S, <<"a1">>),
            ?assertMatch({a, error, #beamtalk_error{kind = interrupted}}, recv(a)),
            ?assertEqual({b, ok, 2}, recv(b)),
            disconnect(A),
            disconnect(B)
        end}}.

join_error_is_structured_and_names_the_id(_) ->
    {"unknown / ended / malformed ids give structured errors naming the id", fun() ->
        lists:foreach(
            fun({Kind, Id}) ->
                Err = beamtalk_repl_ops_session:join_error(Kind, Id),
                ?assertMatch(#beamtalk_error{kind = Kind}, Err),
                Text = beamtalk_repl_ops_session:join_error_text(Err),
                ?assertNotEqual(nomatch, binary:match(Text, <<"workspace status">>)),
                case is_binary(Id) of
                    true -> ?assertNotEqual(nomatch, binary:match(Text, Id));
                    false -> ok
                end
            end,
            [
                {session_not_found, <<"session_123_deadbeef">>},
                {invalid_session_id, <<"bad id!">>},
                {invalid_session_id, 42}
            ]
        )
    end}.

valid_id_shape(_) ->
    {"only well-formed ids pass the shape check", fun() ->
        ?assert(beamtalk_session_table:valid_id(<<"session_1700000000_abcdef0123456789">>)),
        ?assertNot(beamtalk_session_table:valid_id(<<>>)),
        ?assertNot(beamtalk_session_table:valid_id(<<"has space">>)),
        ?assertNot(beamtalk_session_table:valid_id(<<"a/b">>)),
        ?assertNot(beamtalk_session_table:valid_id(binary:copy(<<"a">>, 129))),
        ?assertNot(beamtalk_session_table:valid_id(undefined)),
        ?assertNot(beamtalk_session_table:valid_id(42))
    end}.
