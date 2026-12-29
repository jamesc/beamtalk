%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_waits_tests).

-moduledoc """
EUnit tests for beamtalk_actor_waits (ADR 0172 §7): the table of messages that an
actor sent to itself, or gets when another one has ended or has answered. This module
stands in for the actor's compiled module. What an actor sees of it is tested in
`stdlib/test/later_send_test.bt`, `watch_test.bt` and `ask_test.bt`.
""".
-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([handle_cast/2]).

a_message_arrives_as_a_cast_with_an_empty_context_test() ->
    {Ref, _} = beamtalk_actor_waits:later(0, 'look:', [1]),
    ?assert(beamtalk_actor_waits:is_waiting(Ref)),
    Message = arrival(),
    %% It carries the selector and nothing of the arguments.
    ?assertEqual({?BT_LATER_TAG, Ref, 'look:'}, Message),
    ?assertEqual(
        {noreply, {handled, 'look:', [1], #{}, later}},
        beamtalk_actor_waits:intercept(Message, state(), 'Watch')
    ),
    ?assertNot(beamtalk_actor_waits:is_waiting(Ref)),
    ?assertEqual(cast, beamtalk_actor_waits:arriving()),
    %% A second one with the same key has no effect.
    ?assertEqual(
        {noreply, state()}, beamtalk_actor_waits:intercept(Message, state(), 'Watch')
    ).

cancelling_is_final_with_the_message_in_the_mailbox_test() ->
    {Ref, TRef} = beamtalk_actor_waits:later(0, look, []),
    Message = arrival(),
    ?assertEqual(false, erlang:cancel_timer(TRef)),
    ?assert(beamtalk_actor_waits:cancel(Ref)),
    ?assertNot(beamtalk_actor_waits:cancel(Ref)),
    ?assertEqual(
        {noreply, state()}, beamtalk_actor_waits:intercept(Message, state(), 'Watch')
    ).

%% White-box: an actor that waits for nothing has no table.
the_table_is_gone_when_nothing_waits_test() ->
    ?assertEqual(undefined, get(?BT_WAITS_KEY)),
    {First, _} = beamtalk_actor_waits:later(60000, look, []),
    {Second, _} = beamtalk_actor_waits:later(60000, 'look:', [2]),
    ?assertEqual(#{First => {look, []}, Second => {'look:', [2]}}, get(?BT_WAITS_KEY)),
    true = beamtalk_actor_waits:cancel(First),
    ?assert(beamtalk_actor_waits:is_waiting(Second)),
    true = beamtalk_actor_waits:cancel(Second),
    ?assertEqual(undefined, get(?BT_WAITS_KEY)).

%% What another process may read: the selectors, and no argument.
the_selectors_are_kept_apart_test() ->
    Selectors = fun() -> beamtalk_actor_waits:selectors(get()) end,
    ?assertEqual([], Selectors()),
    {First, _} = beamtalk_actor_waits:later(60000, 'look:', [secret]),
    {Second, _} = beamtalk_actor_waits:later(60000, 'look:', [secret]),
    {Third, _} = beamtalk_actor_waits:later(60000, add, []),
    ?assertEqual([add, 'look:'], Selectors()),
    true = beamtalk_actor_waits:cancel(First),
    ?assertEqual([add, 'look:'], Selectors()),
    true = beamtalk_actor_waits:cancel(Second),
    ?assertEqual([add], Selectors()),
    true = beamtalk_actor_waits:cancel(Third),
    ?assertEqual([], Selectors()).

other_messages_pass_test() ->
    [
        ?assertEqual(pass, beamtalk_actor_waits:intercept(Message, state(), 'Watch'))
     || Message <- [tick, {?BT_LATER_TAG, no_reference, look}, {?BT_LATER_TAG, look}]
    ].

%%====================================================================
%% watch:then:
%%====================================================================

the_end_of_an_actor_arrives_with_it_and_the_reason_test() ->
    Job = job(),
    Ref = in_actor(fun() -> beamtalk_actor_waits:watch(me(), Job, 'ended:reason:') end),
    ?assert(beamtalk_actor_waits:is_waiting(Ref)),
    %% A reload that removes the method finds it here.
    ?assertEqual(['ended:reason:'], beamtalk_actor_waits:selectors(get())),
    Pid = element(4, Job),
    exit(Pid, broken),
    Notice = ended_notice(),
    %% The mark names the selector, and nothing in it is code.
    ?assertEqual({{?BT_ENDED_TAG, 'ended:reason:'}, Ref, process, Pid, broken}, Notice),
    Args = [Job, beamtalk_exit_reason:from_term(broken)],
    ?assertEqual(
        {noreply, {handled, 'ended:reason:', Args, #{}, {ended, 'Job'}}},
        beamtalk_actor_waits:intercept(Notice, state(), 'Watch')
    ),
    ?assertNot(beamtalk_actor_waits:is_waiting(Ref)),
    ?assertEqual([], beamtalk_actor_waits:selectors(get())),
    ?assertEqual(cast, beamtalk_actor_waits:arriving()),
    ?assertEqual({noreply, state()}, beamtalk_actor_waits:intercept(Notice, state(), 'Watch')).

%% The same notice in an actor that is no `Server`.
an_actor_handles_the_notice_test() ->
    Job = job(),
    _ = in_actor(fun() -> beamtalk_actor_waits:watch(me(), Job, 'ended:reason:') end),
    exit(element(4, Job), kill),
    ?assertMatch(
        {noreply, {handled, 'ended:reason:', [Job, #{kind := killed}], #{}, _}},
        beamtalk_actor:handle_info(ended_notice(), state())
    ).

demonitor_is_final_with_the_notice_in_the_mailbox_test() ->
    Job = job(),
    Ref = in_actor(fun() -> beamtalk_actor_waits:watch(me(), Job, 'ended:reason:') end),
    exit(element(4, Job), broken),
    Notice = ended_notice(),
    self() ! Notice,
    ?assertEqual(true, beamtalk_actor_waits:demonitor(Ref)),
    ?assertNot(beamtalk_actor_waits:is_waiting(Ref)),
    ?assertEqual(none, ended_notice(0)).

%% A plain monitor is as before: what has arrived still comes.
demonitor_of_a_plain_monitor_keeps_what_has_arrived_test() ->
    Pid = element(4, job()),
    Ref = erlang:monitor(process, Pid),
    exit(Pid, broken),
    receive
        {'DOWN', Ref, process, Pid, broken} = Down -> self() ! Down
    end,
    ?assertEqual(true, beamtalk_actor_waits:demonitor(Ref)),
    receive
        {'DOWN', Ref, process, Pid, broken} -> ok
    after 0 -> error(no_message)
    end.

nobody_with_the_name_is_gone_test() ->
    Named = #beamtalk_object{
        class = 'Job',
        class_mod = ?MODULE,
        pid = {registered, beamtalk_test_unique:atom("nobody")}
    },
    Ref = in_actor(fun() -> beamtalk_actor_waits:watch(me(), Named, 'ended:reason:') end),
    {_, Ref, process, _, noproc} = Notice = ended_notice(),
    ?assertMatch(
        {noreply, {handled, _, [Named, #{kind := gone}], _, _}},
        beamtalk_actor_waits:intercept(Notice, state(), 'Watch')
    ).

only_in_a_method_of_the_actor_test() ->
    Job = job(),
    Watch = fun(Self) -> beamtalk_actor_waits:watch(Self, Job, 'ended:reason:') end,
    ?assertBtError(unsupported_operation, Watch(me())),
    ?assertBtError(unsupported_operation, in_actor(fun() -> Watch(Job) end)),
    ?assertBtError(
        unsupported_operation,
        in_actor(fun() -> beamtalk_actor_waits:watch(me(), me(), 'ended:reason:') end)
    ),
    exit(element(4, Job), kill).

%%====================================================================
%% ask:then:
%%====================================================================

the_answer_arrives_with_the_extra_arguments_test() ->
    {Worker, Call} = asked('answered:for:', [ticket]),
    %% White-box: the handle and the questions hold nothing of the arguments, and the
    %% extra ones sit with the selector, where a crash report redacts them.
    Ref = maps:get(asked, Call),
    ?assertEqual(#{Ref => {'answered:for:', [ticket]}}, get(?BT_WAITS_KEY)),
    ?assertEqual(
        nomatch,
        string:find(beamtalk_error:term_text({Call, get(?BT_QUESTIONS_KEY)}), "my argument")
    ),
    Worker ! {answer, {ok, 42}},
    Message = next(),
    ?assertEqual(
        {noreply,
            {handled, 'answered:for:', [beamtalk_result:from_tagged_tuple({ok, 42}), ticket], #{},
                {answered, 'Job', 'run:'}}},
        beamtalk_actor_waits:intercept(Message, state(), 'Watch')
    ),
    ?assertNot(beamtalk_actor_waits:is_waiting(Ref)),
    %% White-box: an actor that waits for nothing has no table.
    ?assertEqual({undefined, undefined}, {get(?BT_WAITS_KEY), get(?BT_QUESTIONS_KEY)}),
    ?assertNot(in_actor(fun() -> beamtalk_pending_call:cancel(Call) end)),
    %% A second answer is no message of this module's.
    ?assertEqual(pass, beamtalk_actor_waits:intercept(Message, state(), 'Watch')).

%% The same in an actor that is no `Server`, for a receiver that ends.
an_actor_handles_the_end_of_who_it_asked_test() ->
    {Worker, _Call} = asked('answered:', []),
    exit(Worker, kill),
    ?assertMatch(
        {noreply,
            {handled, 'answered:',
                [
                    #{
                        'isOk' := false,
                        'errReason' := #{error := #beamtalk_error{kind = actor_dead}}
                    }
                ],
                #{}, {answered, 'Job', 'run:'}}},
        beamtalk_actor:handle_info(next(), state())
    ).

%% One question is answered and one is taken back; the others go on.
questions_are_told_apart_test() ->
    [{First, _}, {Second, Cancelled}, {Third, _}] =
        [asked(Selector, []) || Selector <- ['first:', 'second:', 'third:']],
    ?assert(in_actor(fun() -> beamtalk_pending_call:cancel(Cancelled) end)),
    ?assertNot(in_actor(fun() -> beamtalk_pending_call:cancel(Cancelled) end)),
    [Worker ! {answer, {ok, Worker}} || Worker <- [Second, Third]],
    ?assertMatch(
        {noreply, {handled, 'third:', [#{'okValue' := Third}], _, _}},
        beamtalk_actor_waits:intercept(next(), state(), 'Watch')
    ),
    First ! {answer, {ok, First}},
    ?assertMatch(
        {noreply, {handled, 'first:', [#{'okValue' := First}], _, _}},
        beamtalk_actor_waits:intercept(next(), state(), 'Watch')
    ),
    ?assertNoMessage(_, 0).

%% `cancel` is `true` with the answer, or the news of the end, in the mailbox, and
%% takes it out.
cancel_takes_the_answer_out_of_the_mailbox_test() ->
    [
        begin
            {Worker, Call} = asked('answered:', []),
            Worker ! Do,
            ok = beamtalk_test_wait:until(fun() ->
                process_info(self(), message_queue_len) =/= {message_queue_len, 0}
            end),
            ?assert(in_actor(fun() -> beamtalk_pending_call:cancel(Call) end)),
            ?assertNoMessage(_, 0)
        end
     || Do <- [{answer, {ok, 1}}, stop]
    ].

%%====================================================================
%% Helpers
%%====================================================================

%% This process as an actor has asked a worker `run: "my argument"`. The worker
%% answers what it is told, or ends.
asked(Selector, Extra) ->
    Worker = spawn(fun() ->
        receive
            {'$gen_call', From, {'run:', [<<"my argument">>], _}} ->
                receive
                    {answer, Reply} -> gen_server:reply(From, Reply);
                    stop -> ok
                end
        end
    end),
    Job = #beamtalk_object{class = 'Job', class_mod = none, pid = Worker},
    Call = in_actor(fun() ->
        beamtalk_pending_call:ask(me(), Job, Selector, Extra, 'run:', [<<"my argument">>])
    end),
    {Worker, Call}.

next() ->
    receive
        Message -> Message
    after 1000 -> error(no_message)
    end.

handle_cast({cast, Selector, Args, Ctx}, _State) ->
    {noreply, {handled, Selector, Args, Ctx, beamtalk_actor_waits:arriving()}}.

arrival() ->
    receive
        {?BT_LATER_TAG, _, _} = Message -> Message
    after 1000 -> error(no_message)
    end.

%% An actor that does nothing.
job() ->
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    #beamtalk_object{class = 'Job', class_mod = ?MODULE, pid = Pid}.

me() -> #beamtalk_object{class = 'Watch', class_mod = ?MODULE, pid = self()}.

%% White-box: a method of the actor runs while its state is installed.
in_actor(Fun) ->
    Saved = beamtalk_actor_state:install(state()),
    try
        Fun()
    after
        beamtalk_actor_state:uninstall(Saved)
    end.

ended_notice() ->
    case ended_notice(1000) of
        none -> error(no_message);
        Notice -> Notice
    end.

ended_notice(Ms) ->
    receive
        {{?BT_ENDED_TAG, _}, _, process, _, _} = Notice -> Notice
    after Ms -> none
    end.

state() -> #{?BT_CLASS_TAG_KEY => 'Watch', ?BT_CLASS_MOD_KEY => ?MODULE}.
