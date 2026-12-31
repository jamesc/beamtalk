%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_pending_call_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
`beamtalk_pending_call` (ADR 0168) with the test process as the sender, so its
mailbox can be read: that `cancel` leaves nothing behind however it races the
answer, and what each kind of death notice becomes. This module is also the
`gen_server` the calls go to, speaking a compiled actor's request and reply shapes.

The class itself is covered by `stdlib/test/pending_call_test.bt` and `ask_test.bt`, two nodes by
`beamtalk_dist_pending_call_tests`.
""".

-behaviour(gen_server).

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([init/1, handle_call/3, handle_cast/2]).

%%% ----------------------------------------------------------------------
%%% The receiver
%%% ----------------------------------------------------------------------

init(State) -> {ok, State}.

handle_call({value, [V], Ctx}, _From, State) when is_map(Ctx) -> {reply, {ok, V}, State};
handle_call({context, [], Ctx}, _From, State) -> {reply, {ok, Ctx}, State};
handle_call({reply, [Raw], _Ctx}, _From, State) -> {reply, Raw, State};
handle_call({die, [Reason], _Ctx}, _From, State) -> {stop, Reason, State};
handle_call({park, [], _Ctx}, From, _State) -> {noreply, From};
handle_call(sync, _From, State) -> {reply, ok, State};
handle_call({release, V}, _From, Parked) -> {reply, gen_server:reply(Parked, {ok, V}), Parked}.

handle_cast(_Msg, State) -> {noreply, State}.

actor() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {ok, Pid} = gen_server:start(?MODULE, none, []),
    actor(Pid).

actor(Ref) -> #beamtalk_object{class = 'Receiver', class_mod = none, pid = Ref}.

pid(#beamtalk_object{pid = Pid}) -> Pid.

%% The answer in the next message, which must be this call's.
answer(Call) ->
    receive
        Msg -> beamtalk_pending_call:'answerIn'(Call, Msg)
    after 2000 -> no_message
    end.

kind(#{'isOk' := false, 'errReason' := #{error := #beamtalk_error{kind = Kind}}}) -> Kind.

messages() ->
    {messages, Messages} = process_info(self(), messages),
    Messages.

%% Every reply the receiver has sent is in this process's mailbox once a later call
%% to it was answered.
settle(Actor) -> ok = gen_server:call(pid(Actor), sync).

%% Each test in a process of its own, so that its mailbox starts empty.
pending_call_test_() ->
    Simple = [
        {"cancel_before_the_answer", fun cancel_before_the_answer/0},
        {"cancel_with_the_answer_in_the_mailbox", fun cancel_with_the_answer_in_the_mailbox/0},
        {"cancel_with_the_answer_and_the_death_in_the_mailbox",
            fun cancel_with_the_answer_and_the_death_in_the_mailbox/0},
        {"cancel_of_a_call_to_a_dead_receiver", fun cancel_of_a_call_to_a_dead_receiver/0},
        {"cancel_after_the_answer_was_read", fun cancel_after_the_answer_was_read/0},
        {"cancel_races_the_answer", fun cancel_races_the_answer/0},
        {"other_messages_are_nil", fun other_messages_are_nil/0},
        {"request_carries_no_call_chain", fun request_carries_no_call_chain/0},
        {"to_itself_by_any_name", fun to_itself_by_any_name/0},
        {"handle_holds_no_arguments", fun handle_holds_no_arguments/0},
        {"ask_refuses_what_is_no_message", fun ask_refuses_what_is_no_message/0},
        {"ask_checks_before_it_sends", fun ask_checks_before_it_sends/0},
        {"ask_says_what_arguments_came", fun ask_says_what_arguments_came/0},
        {"ask_says_what_message_name_came", fun ask_says_what_message_name_came/0},
        {"ask_refuses_a_perform_without_a_name", fun ask_refuses_a_perform_without_a_name/0}
    ],
    [{spawn, Test} || Test <- Simple ++ reply_shapes() ++ death_notices() ++ unregistered_names()].

%%% ----------------------------------------------------------------------
%%% `(self ask: actor then: #answered:) message` (ADR 0172)
%%% ----------------------------------------------------------------------

%% This process as the actor that asks. What becomes of the answer is tested in
%% `beamtalk_actor_waits_tests`.
ask(Actor, Answer, Extra, Selector, Args) ->
    Self = #beamtalk_object{class = 'Asker', class_mod = none, pid = self()},
    %% White-box: a method of the actor runs while its state is installed.
    Saved = beamtalk_actor_state:install(#{?BT_CLASS_TAG_KEY => 'Asker'}),
    try
        beamtalk_pending_call:ask(Self, Actor, Answer, Extra, Selector, Args)
    after
        beamtalk_actor_state:uninstall(Saved)
    end.

%% The compiler half is `the_refused_selectors_match_the_fixture` in
%% `actor_send_forms.rs`.
ask_refuses_what_is_no_message() ->
    #{
        <<"refused">> := Refused,
        <<"refused_only_for_questions">> := OnlyHere,
        <<"allowed">> := Allowed
    } = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "later_send_refused_selectors.json"
    ]),
    Actor = actor(),
    Message = fun(Name) ->
        Selector = binary_to_atom(Name),
        {Selector, lists:duplicate(beamtalk_class_builder:selector_arity(Selector), look)}
    end,
    [
        begin
            {Selector, Args} = Message(Name),
            ?assertBtError(
                unsupported_operation, ask(Actor, 'answered:', [], Selector, Args)
            ),
            ?assertBtError(
                unsupported_operation,
                ask(Actor, 'answered:', [], 'perform:withArguments:', [Selector, Args])
            )
        end
     || Name <- Refused ++ OnlyHere
    ],
    %% To an actor that is gone, so that nothing but the refusal is tested.
    gen_server:stop(pid(Actor)),
    [
        begin
            {Selector, Args} = Message(Name),
            Call = ask(Actor, 'answered:', [], Selector, Args),
            ?assert(beamtalk_pending_call:cancel(Call))
        end
     || Name <- Allowed -- OnlyHere
    ],
    ?assertEqual([], messages()).

ask_checks_before_it_sends() ->
    Actor = actor(),
    [
        ?assertBtError(Kind, ask(To, Answer, Extra, Selector, Args))
     || {Kind, To, Answer, Extra, Selector, Args} <- [
            {type_error, Actor, <<"answered:">>, [], park, []},
            {type_error, Actor, 'answered:', nothing, park, []},
            {arity_mismatch, Actor, answered, [], park, []},
            {arity_mismatch, Actor, 'answered:', [more], park, []},
            {arity_mismatch, Actor, 'answered:for:', [], park, []},
            {unsupported_operation, Actor, 'perform:', [], park, []},
            {arity_mismatch, Actor, 'answered:', [], 'perform:withArguments:', [park, [1]]},
            {type_error, Actor, 'answered:', [], 'perform:', [<<"park">>]},
            {type_error, Actor, 'answered:', [], 'perform:withArguments:', [park, 1]},
            {unsupported_operation, Actor, 'answered:', [], 'perform:withArguments:timeout:', [
                park, [], 5000
            ]},
            {type_error, 3, 'answered:', [], park, []},
            {unsupported_operation, actor(self()), 'answered:', [], park, []}
        ]
    ],
    settle(Actor),
    %% White-box: nothing was noted that will never come.
    ?assertEqual({undefined, undefined}, {get(?BT_WAITS_KEY), get(?BT_QUESTIONS_KEY)}),
    ?assertEqual([], messages()),
    gen_server:stop(pid(Actor)).

ask_says_what_arguments_came() ->
    Actor = actor(),
    ?assertBtErrorMatch(
        #beamtalk_error{
            kind = type_error,
            class = 'Actor',
            selector = 'ask:then:withArguments:',
            message =
                {beamtalk_string,
                    <<"`ask:then:withArguments:` got 3. The arguments must be a List.">>},
            hint = {beamtalk_string, <<"The arguments must be a List">>}
        },
        ask(Actor, 'answered:', 3, park, [])
    ),
    gen_server:stop(pid(Actor)).

ask_says_what_message_name_came() ->
    Actor = actor(),
    [
        ?assertBtErrorMatch(
            #beamtalk_error{
                kind = type_error,
                class = 'Actor',
                selector = 'ask:then:',
                message =
                    {beamtalk_string,
                        <<"`ask:then:` got a String. The message to ask with must be named by a Symbol.">>},
                hint = {beamtalk_string, <<"The message to ask with must be named by a Symbol">>}
            },
            ask(Actor, 'answered:', [], Selector, Args)
        )
     || {Selector, Args} <- [
            {'perform:', [{beamtalk_string, <<"park">>}]},
            {'perform:withArguments:', [{beamtalk_string, <<"park">>}, []]}
        ]
    ],
    gen_server:stop(pid(Actor)).

%% Unwrapping `perform: #perform:` leaves a `perform:` that names nothing.
ask_refuses_a_perform_without_a_name() ->
    Actor = actor(),
    [
        ?assertBtErrorMatch(
            #beamtalk_error{
                kind = type_error,
                class = 'Actor',
                selector = 'ask:then:',
                message = {beamtalk_string, <<"Type error in 'ask:then:' on Actor">>},
                hint = {beamtalk_string, <<"The message to ask with must be named by a Symbol">>}
            },
            ask(Actor, 'answered:', [], Selector, Args)
        )
     || {Selector, Args} <- [
            {'perform:', ['perform:']},
            {'perform:withArguments:', ['perform:', 3]}
        ]
    ],
    gen_server:stop(pid(Actor)).

%%% ----------------------------------------------------------------------
%%% cancel
%%% ----------------------------------------------------------------------

cancel_before_the_answer() ->
    Actor = actor(),
    Call = beamtalk_pending_call:send(park, Actor),
    ?assert(beamtalk_pending_call:cancel(Call)),
    ok = gen_server:call(pid(Actor), {release, 1}),
    ?assertEqual([], messages()),
    ?assertNot(beamtalk_pending_call:cancel(Call)),
    gen_server:stop(pid(Actor)).

cancel_with_the_answer_in_the_mailbox() ->
    Actor = actor(),
    Call = beamtalk_pending_call:send(value, Actor, [1]),
    settle(Actor),
    ?assertMatch([{[alias | _], {ok, 1}}], messages()),
    ?assertNot(beamtalk_pending_call:cancel(Call)),
    ?assertEqual([], messages()),
    gen_server:stop(pid(Actor)).

cancel_with_the_answer_and_the_death_in_the_mailbox() ->
    Actor = actor(),
    Call = beamtalk_pending_call:send(value, Actor, [1]),
    settle(Actor),
    beamtalk_test_proc:kill_and_wait(pid(Actor)),
    ?assertNot(beamtalk_pending_call:cancel(Call)),
    ?assertEqual([], messages()).

cancel_of_a_call_to_a_dead_receiver() ->
    Actor = actor(),
    beamtalk_test_proc:kill_and_wait(pid(Actor)),
    Call = beamtalk_pending_call:send(value, Actor, [1]),
    %% The notice of a monitor on a dead process is a signal from the VM.
    ok = beamtalk_test_wait:until(fun() -> messages() =/= [] end),
    ?assertMatch([{'DOWN', _, process, _, noproc}], messages()),
    ?assertNot(beamtalk_pending_call:cancel(Call)),
    ?assertEqual([], messages()).

cancel_after_the_answer_was_read() ->
    Actor = actor(),
    Call = beamtalk_pending_call:send(value, Actor, [1]),
    ?assertMatch(#{'okValue' := 1}, answer(Call)),
    ?assertNot(beamtalk_pending_call:cancel(Call)),
    gen_server:stop(pid(Actor)).

%% Whichever comes first, nothing of the call is left in the mailbox.
cancel_races_the_answer() ->
    Actor = actor(),
    Cancel = fun(N) ->
        Call = beamtalk_pending_call:send(value, Actor, [N]),
        _ = [erlang:yield() || _ <- lists:seq(1, N rem 5)],
        Waiting = beamtalk_pending_call:cancel(Call),
        settle(Actor),
        ?assertEqual([], messages()),
        Waiting
    end,
    ?assert(lists:all(fun is_boolean/1, [Cancel(N) || N <- lists:seq(1, 500)])),
    gen_server:stop(pid(Actor)).

%%% ----------------------------------------------------------------------
%%% answerIn:
%%% ----------------------------------------------------------------------

other_messages_are_nil() ->
    Actor = actor(),
    Call = beamtalk_pending_call:send(park, Actor),
    Other = beamtalk_pending_call:send(value, Actor, [1]),
    settle(Actor),
    [OtherAnswer] = messages(),
    Messages = [
        OtherAnswer, tick, {'DOWN', make_ref(), process, self(), x}, {[alias | make_ref()], 1}
    ],
    ?assertEqual([nil, nil, nil, nil], [beamtalk_pending_call:'answerIn'(Call, M) || M <- Messages]),
    ?assertMatch(#{'okValue' := 1}, answer(Other)),
    ?assert(beamtalk_pending_call:cancel(Call)),
    gen_server:stop(pid(Actor)).

reply_shapes() ->
    Error = beamtalk_error:new(type_error, 'Integer', '+'),
    [
        {"a wrapped error", fun() -> ?assertEqual(type_error, kind(reply({error, Error}))) end},
        {"an error with a stacktrace", fun() ->
            ?assertEqual(type_error, kind(reply({error, {error, Error, []}})))
        end},
        {"a raw value of a hand-written server", fun() ->
            ?assertMatch(#{'okValue' := 7}, reply(7))
        end},
        {"a `^` of a block", fun() ->
            ?assertEqual(
                invalid_pending_call, kind(reply({error, {'$bt_nlr', make_ref(), 1, #{}}}))
            )
        end},
        {"a `^` of a block names the form that asked", fun() ->
            Actor = actor(),
            Call = beamtalk_pending_call:send(park, Actor),
            Returned = {reply, {error, {'$bt_nlr', make_ref(), 1, #{}}}},
            [
                ?assertMatch(
                    #{'errReason' := #{error := #beamtalk_error{class = Class, selector = Method}}},
                    beamtalk_pending_call:result(Call, Returned, Method)
                )
             || {Class, Method} <- [{'Actor', 'ask:then:'}, {'PendingCall', 'answerIn:'}]
            ],
            gen_server:stop(pid(Actor))
        end}
    ].

reply(Raw) ->
    Actor = actor(),
    Answer = answer(beamtalk_pending_call:send(reply, Actor, [Raw])),
    gen_server:stop(pid(Actor)),
    Answer.

%% `timeout` is what a sync send's own timeout looks like; here only the
%% receiver can have ended with it.
death_notices() ->
    [
        {lists:flatten(io_lib:format("~p", [Reason])), fun() ->
            ?assertEqual(Kind, kind(answer(beamtalk_pending_call:send(die, actor(), [Reason]))))
        end}
     || {Reason, Kind} <- [
            {normal, actor_dead},
            {shutdown, actor_dead},
            {timeout, actor_dead},
            {{timeout, x}, actor_dead},
            {{oops, []}, actor_dead}
        ]
    ].

unregistered_names() ->
    Name = beamtalk_test_unique:atom("pending_call_nobody"),
    %% Titles are fixed: they name the kind of reference, and the nightly `eunit-one-node` compares
    %% the titles of two runs, which the unique name and the node name would change.
    [
        {Title, fun() ->
            {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
            ?assertEqual(
                no_such_process, kind(answer(beamtalk_pending_call:send(value, actor(Ref), [1])))
            )
        end}
     || {Title, Ref} <- [
            {"a registered name", {registered, Name}},
            {"a registered name with its node", {registered, Name, node()}},
            {"a global name", {global, Name}}
        ]
    ].

%%% ----------------------------------------------------------------------
%%% send:to:
%%% ----------------------------------------------------------------------

%% The receiver may call back, so the sender must not be in the call chain.
request_carries_no_call_chain() ->
    Actor = actor(),
    %% White-box: only an actor's own dispatch sets the chain, and this is a plain process.
    put(?BT_CALL_STACK_KEY, [self()]),
    try
        #{'okValue' := Ctx} = answer(beamtalk_pending_call:send(context, Actor)),
        ?assertNot(is_map_key(call_stack, Ctx))
    after
        %% White-box: undoes the put above.
        erase(?BT_CALL_STACK_KEY),
        gen_server:stop(pid(Actor))
    end.

to_itself_by_any_name() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Name = beamtalk_test_unique:atom("pending_call_self"),
    true = register(Name, self()),
    try
        [
            ?assertBtError(invalid_pending_call, beamtalk_pending_call:send(value, actor(Ref), [1]))
         || Ref <- [self(), {registered, Name}, {registered, Name, node()}]
        ],
        ?assertEqual([], messages())
    after
        unregister(Name)
    end.

handle_holds_no_arguments() ->
    Actor = actor(),
    Call = beamtalk_pending_call:send(value, Actor, [<<"zqxv-argument">>]),
    ?assertEqual(nomatch, string:find(io_lib:format("~p", [Call]), "zqxv")),
    _ = beamtalk_pending_call:cancel(Call),
    gen_server:stop(pid(Actor)).
