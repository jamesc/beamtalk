%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_session_api_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The shared session API on the operation layer (BT-5202).

`beamtalk_repl_ops:start_session/2`, `attach_session/2` and `session_bindings/1`,
plus the `interrupt`, `sessions` and `close` ops, are the one implementation the
WebSocket handler and LiveView both call. These tests drive the whole
start → eval → interrupt → bindings → close path through that layer, the way
LiveView does (`request/3` with the session pid), and check the busy and
timeout semantics both transports share.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

session_api_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun start_normalises_kind/1,
        fun two_sessions_are_independent_shells/1,
        fun lifecycle_start_eval_interrupt_bindings_close/1,
        fun attach_reports_ok_gone_and_timeout/1,
        fun interrupt_frees_a_busy_session/1,
        fun interrupt_of_a_dead_session_is_ok/1,
        fun bindings_of_a_dead_session_is_a_structured_error/1,
        fun a_term_is_given_a_name/1,
        fun a_name_is_refused/1,
        fun a_message_goes_to_a_term/1,
        fun a_message_is_answered_as_an_eval/1,
        fun alive_and_count_do_not_depend_on_other_sessions/1,
        fun interrupt_of_a_wedged_session_is_a_structured_error/1,
        fun liveview_sessions_are_not_registered_by_id/1,
        fun error_replies_carry_the_formatted_text/1
    ]}.

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_session_table:new(),
    {ok, SupPid} = beamtalk_session_sup:start_link(),
    unlink(SupPid),
    SupPid.

cleanup(SupPid) ->
    exit(SupPid, shutdown),
    beamtalk_test_wait:dead(SupPid),
    ets:delete_all_objects(beamtalk_sessions),
    ok.

%% A stand-in for the owner process (the LiveView, or the WebSocket handler).
new_owner() ->
    spawn(fun() ->
        receive
            stop -> ok
        end
    end).

%% Park a fake eval worker in the shell: it is busy until interrupted.
park_busy(Session) ->
    Worker = spawn(fun() ->
        receive
            release -> ok
        end
    end),
    %% The shell itself is the reply target, as when this ran inside the shell process.
    beamtalk_test_repl:inject_shell_worker(
        Session, Worker, fun(_) -> make_ref() end, {async, Session}
    ),
    Worker.

start_normalises_kind(_) ->
    {"start_session starts a supervised shell and normalises `kind`", fun() ->
        {ok, Session} = beamtalk_repl_ops:start_session(<<"api-start">>, #{kind => <<"LiveView">>}),
        %% Not registered by id: other clients cannot resume or close it by guessing.
        ?assertEqual(error, beamtalk_session_table:lookup(<<"api-start">>)),
        ?assertMatch(
            {ok, <<"api-start">>, #{kind := <<"liveview">>}},
            beamtalk_repl_shell:get_session_meta(Session)
        )
    end}.

two_sessions_are_independent_shells(_) ->
    {"two sessions can be started; each is its own shell", fun() ->
        {ok, A} = beamtalk_repl_ops:start_session(<<"api-a">>, #{}),
        {ok, B} = beamtalk_repl_ops:start_session(<<"api-b">>, #{}),
        ?assertNotEqual(A, B)
    end}.

lifecycle_start_eval_interrupt_bindings_close(_) ->
    {"start -> eval -> interrupt -> bindings -> close, all through the operation layer",
        {timeout, 60, fun() ->
            ok = beamtalk_test_boot:compiler(),
            Owner = new_owner(),
            {ok, Session} = beamtalk_repl_ops:start_session(<<"api-life">>, #{
                kind => <<"liveview">>
            }),
            ok = beamtalk_repl_ops:attach_session(Session, Owner),
            %% eval: a binding is created in the session
            ?assertMatch(
                {ok, 42, _, _},
                beamtalk_repl_ops:request(<<"eval">>, #{<<"code">> => <<"x := 42">>}, Session)
            ),
            %% interrupt with nothing running is idempotent
            ?assertEqual(
                {status, ok}, beamtalk_repl_ops:request(<<"interrupt">>, #{}, Session)
            ),
            %% bindings: the live value, not a printed string
            ?assertMatch({ok, #{x := 42}}, beamtalk_repl_ops:session_bindings(Session)),
            %% the session probes see it
            ?assert(beamtalk_repl_ops:session_alive(Session)),
            ?assertEqual(1, beamtalk_repl_ops:session_count()),
            %% close stops it and removes the row
            ?assertEqual(
                {status, ok}, beamtalk_repl_ops:request(<<"close">>, #{}, Session)
            ),
            beamtalk_test_wait:dead(Session),
            ?assertNot(beamtalk_repl_ops:session_alive(Session)),
            ?assertEqual(0, beamtalk_repl_ops:session_count()),
            Owner ! stop
        end}}.

attach_reports_ok_gone_and_timeout(_) ->
    {"attach answers ok, gone (stopped shell) and timeout (busy shell), as on the WebSocket",
        {timeout, 30, fun() ->
            Owner = new_owner(),
            {ok, Live} = beamtalk_repl_ops:start_session(<<"api-attach-live">>, #{}),
            ?assertEqual(ok, beamtalk_repl_ops:attach_session(Live, Owner)),
            {ok, Gone} = beamtalk_repl_ops:start_session(<<"api-attach-gone">>, #{}),
            ok = beamtalk_repl_shell:stop(Gone),
            ?assertEqual(gone, beamtalk_repl_ops:attach_session(Gone, Owner)),
            {ok, Busy} = beamtalk_repl_ops:start_session(<<"api-attach-busy">>, #{}),
            ok = sys:suspend(Busy),
            %% BT-6081: a short control timeout instead of the 5 s default.
            ?assertEqual(
                timeout,
                beamtalk_test_boot:with_app_env(
                    beamtalk_workspace,
                    shell_control_timeout_ms,
                    200,
                    fun() -> beamtalk_repl_ops:attach_session(Busy, Owner) end
                )
            ),
            ok = sys:resume(Busy),
            Owner ! stop
        end}}.

%% White-box: reads the shell's gen_server state to pin that the worker slot is `undefined` after an interrupt; the slot has no public reader.
interrupt_frees_a_busy_session(_) ->
    {"interrupt through the op layer stops the running eval and frees the shell", fun() ->
        {ok, Session} = beamtalk_repl_ops:start_session(<<"api-busy">>, #{}),
        Worker = park_busy(Session),
        ?assertEqual({status, ok}, beamtalk_repl_ops:request(<<"interrupt">>, #{}, Session)),
        beamtalk_test_wait:dead(Worker),
        ?assertMatch({_, _, undefined}, sys:get_state(Session))
    end}.

interrupt_of_a_dead_session_is_ok(_) ->
    {"interrupt of a session that has ended is idempotent", fun() ->
        {ok, Session} = beamtalk_repl_ops:start_session(<<"api-dead-int">>, #{}),
        ok = beamtalk_repl_shell:stop(Session),
        beamtalk_test_wait:dead(Session),
        ?assertEqual({status, ok}, beamtalk_repl_ops:request(<<"interrupt">>, #{}, Session))
    end}.

bindings_of_a_dead_session_is_a_structured_error(_) ->
    {"session_bindings of an ended session is a structured session_not_found", fun() ->
        {ok, Session} = beamtalk_repl_ops:start_session(<<"api-dead-b">>, #{}),
        ok = beamtalk_repl_shell:stop(Session),
        beamtalk_test_wait:dead(Session),
        ?assertMatch(
            {error, #beamtalk_error{kind = session_not_found}},
            beamtalk_repl_ops:session_bindings(Session)
        )
    end}.

a_term_is_given_a_name(_) ->
    {"session_bind names a live term, for later evals too, and replaces what had the name", fun() ->
            {ok, Session} = beamtalk_repl_ops:start_session(<<"api-bind">>, #{}),
            Ref = make_ref(),
            ?assertEqual(ok, beamtalk_repl_ops:session_bind(Session, <<"x">>, 1)),
            ?assertEqual(ok, beamtalk_repl_ops:session_bind(Session, <<"x">>, Ref)),
            ?assertEqual({ok, #{x => Ref}}, beamtalk_repl_ops:session_bindings(Session))
        end}.

a_name_is_refused(_) ->
    {"session_bind refuses text that is no name, and a session that evaluates or is gone", fun() ->
        {ok, Session} = beamtalk_repl_ops:start_session(<<"api-bind-no">>, #{}),
        [
            ?assertMatch(
                {error, #beamtalk_error{kind = type_error}},
                beamtalk_repl_ops:session_bind(Session, Name, 1)
            )
         || Name <- [<<>>, <<"X">>, <<"a b">>, <<"self">>, <<"_a">>, <<"a\n">>, <<"é"/utf8>>]
        ],
        _ = park_busy(Session),
        ?assertMatch(
            {error, #beamtalk_error{kind = session_busy}},
            beamtalk_repl_ops:session_bind(Session, <<"x">>, 1)
        ),
        ok = beamtalk_repl_shell:stop(Session),
        beamtalk_test_wait:dead(Session),
        ?assertMatch(
            {error, #beamtalk_error{kind = session_not_found}},
            beamtalk_repl_ops:session_bind(Session, <<"x">>, 1)
        )
    end}.

a_message_goes_to_a_term(_) ->
    {"session_send sends to the term itself, and the session gets no name for it", fun() ->
        ok = beamtalk_test_boot:compiler(),
        {ok, Session} = beamtalk_repl_ops:start_session(<<"api-send">>, #{}),
        ok = beamtalk_repl_ops:session_bind(Session, <<"k">>, 2),
        Send = fun(Term, Message) ->
            beamtalk_repl_ops:session_send(Session, Term, Message)
        end,
        ?assertMatch({ok, 42, _, _}, Send(41, <<"+ 1">>)),
        %% The names of the session are there, and what the message assigns stays.
        ?assertMatch({ok, 7, _, _}, Send(5, <<"+ k">>)),
        ?assertMatch({ok, 6, _, _}, Send(5, <<"+ k\nm := 6">>)),
        ?assertEqual({ok, #{k => 2, m => 6}}, beamtalk_repl_ops:session_bindings(Session)),
        %% One character of two bytes, one of three and one of four.
        ?assertMatch(
            {ok, {beamtalk_string, <<"5 é€🙂"/utf8>>}, _, _},
            Send({beamtalk_string, <<"5 ">>}, <<"++ \"é€🙂\""/utf8>>)
        ),
        %% Nor does a message that fails leave one.
        ?assertMatch({error, #beamtalk_error{}, _, _}, Send(5, <<"noSuchMessage">>)),
        {ok, Left} = beamtalk_repl_ops:session_bindings(Session),
        ?assertNot(is_map_key(self, Left)),
        ?assertMatch(
            {error, #beamtalk_error{}, _, _},
            beamtalk_repl_ops:request(<<"eval">>, #{<<"code">> => <<"self + 1">>}, Session)
        )
    end}.

a_message_is_answered_as_an_eval(_) ->
    {"session_send says when the actor has ended, the text is wrong or the session is busy",
        fun() ->
            ok = beamtalk_test_boot:compiler(),
            {ok, Session} = beamtalk_repl_ops:start_session(<<"api-send-no">>, #{}),
            Gone = spawn(fun() -> ok end),
            beamtalk_test_wait:dead(Gone),
            Actor = {beamtalk_object, 'Counter', 'bt@counter', Gone},
            {error, Ended, _, _} =
                beamtalk_repl_ops:session_send(Session, Actor, <<"increment">>),
            #beamtalk_error{kind = actor_dead, details = #{formatted := Text}} = Ended,
            ?assertMatch({_, _}, binary:match(Text, <<"This Counter has ended">>)),
            ?assertMatch(
                {error, #beamtalk_error{details = #{formatted := _}}, _, _},
                beamtalk_repl_ops:session_send(Session, 1, <<"+ (">>)
            ),
            _ = park_busy(Session),
            ?assertMatch(
                {error, #beamtalk_error{kind = eval_busy}, _, _},
                beamtalk_repl_ops:session_send(Session, 1, <<"+ 1">>)
            )
        end}.

alive_and_count_do_not_depend_on_other_sessions(_) ->
    {"session_alive/session_count stay exact while another shell is wedged",
        {timeout, 30, fun() ->
            {ok, Live} = beamtalk_repl_ops:start_session(<<"api-alive-1">>, #{}),
            {ok, Wedged} = beamtalk_repl_ops:start_session(<<"api-alive-2">>, #{}),
            ok = sys:suspend(Wedged),
            %% A pid that is not a session of this workspace is not alive as one.
            Stranger = new_owner(),
            ?assert(beamtalk_repl_ops:session_alive(Live)),
            ?assert(beamtalk_repl_ops:session_alive(Wedged)),
            ?assertNot(beamtalk_repl_ops:session_alive(Stranger)),
            ?assertEqual(2, beamtalk_repl_ops:session_count()),
            ok = sys:resume(Wedged),
            Stranger ! stop
        end}}.

interrupt_of_a_wedged_session_is_a_structured_error(_) ->
    {"interrupt of a shell that does not answer is session_busy, not a crash",
        {timeout, 30, fun() ->
            {ok, Session} = beamtalk_repl_ops:start_session(<<"api-wedged">>, #{}),
            ok = sys:suspend(Session),
            %% BT-6081: a short control timeout instead of the 5 s default.
            ?assertMatch(
                {error, #beamtalk_error{kind = session_busy}},
                beamtalk_test_boot:with_app_env(
                    beamtalk_workspace,
                    shell_control_timeout_ms,
                    200,
                    fun() -> beamtalk_repl_ops:request(<<"interrupt">>, #{}, Session) end
                )
            ),
            ok = sys:resume(Session)
        end}}.

liveview_sessions_are_not_registered_by_id(_) ->
    {"a session started for LiveView cannot be closed by id from another client", fun() ->
        {ok, Session} = beamtalk_repl_ops:start_session(<<"phoenix-1">>, #{kind => <<"liveview">>}),
        Msg = beamtalk_test_repl:make_msg(<<"close">>, <<"c-1">>, <<"phoenix-1">>),
        %% Refused, not a silent `ok` (BT-5807).
        ?assertMatch(
            {error, #beamtalk_error{kind = session_not_found}},
            beamtalk_repl_ops:dispatch(<<"close">>, #{}, Msg, self())
        ),
        ?assert(is_process_alive(Session))
    end}.

error_replies_carry_the_formatted_text(_) ->
    {"an op's error reply carries beamtalk_error:format/1's text, workspace-only parts included (BT-5801)",
        {timeout, 60, fun() ->
            ok = beamtalk_test_boot:compiler(),
            {ok, Session} = beamtalk_repl_ops:start_session(<<"api-fmt">>, #{}),
            Formatted = fun(Err) -> maps:get(formatted, Err#beamtalk_error.details) end,
            %% The class-side hint `format/1` looks up for a DNU: `superclass`
            %% is a message to a class, not to an Integer.
            {error, Dnu, _, _} =
                beamtalk_repl_ops:request(<<"eval">>, #{<<"code">> => <<"3 superclass">>}, Session),
            ?assertEqual(beamtalk_error:format(Dnu), Formatted(Dnu)),
            ?assertNotEqual(nomatch, binary:match(Formatted(Dnu), <<"is a class-side message">>)),
            %% The `Reason:` line `format/1` prints for `signal:reason:`.
            {error, Signal, _, _} = beamtalk_repl_ops:request(
                <<"eval">>,
                #{<<"code">> => <<"Error signal: \"closed\" reason: #econnreset">>},
                Session
            ),
            ?assertEqual(beamtalk_error:format(Signal), Formatted(Signal)),
            ?assertNotEqual(nomatch, binary:match(Formatted(Signal), <<"\nReason: ">>)),
            %% A refusal before the op runs carries it too.
            {error, Denied} = beamtalk_repl_ops:request(<<"eval">>, #{}, Session, [read]),
            ?assertEqual(beamtalk_error:format(Denied), Formatted(Denied)),
            %% And so do the session API's own errors.
            ok = beamtalk_repl_shell:stop(Session),
            beamtalk_test_wait:dead(Session),
            {error, Gone} = beamtalk_repl_ops:session_bindings(Session),
            ?assertEqual(beamtalk_error:format(Gone), Formatted(Gone))
        end}}.
