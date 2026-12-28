%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_waits_tests).

-moduledoc """
EUnit tests for beamtalk_actor_waits (ADR 0172 §7): the table of messages that an
actor sent to itself. This module stands in for the actor's compiled module.
""".
-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").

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
%% Helpers
%%====================================================================

handle_cast({cast, Selector, Args, Ctx}, _State) ->
    {noreply, {handled, Selector, Args, Ctx, beamtalk_actor_waits:arriving()}}.

arrival() ->
    receive
        {?BT_LATER_TAG, _, _} = Message -> Message
    after 1000 -> error(no_message)
    end.

state() -> #{?BT_CLASS_TAG_KEY => 'Watch', ?BT_CLASS_MOD_KEY => ?MODULE}.
