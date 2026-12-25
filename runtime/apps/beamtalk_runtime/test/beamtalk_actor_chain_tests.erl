%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_chain_tests).

%%% **DDD Context:** Actor System Context

-moduledoc """
EUnit tests for `beamtalk_actor_chain` on classes that are not in the class table.
What it answers for a chain of real classes, and how that follows a reload, is in
`tests/repl-protocol/cases/actor_chain_reload.btscript`.
""".

-include_lib("eunit/include/eunit.hrl").

%% An actor whose class was removed while it runs, or a module started by hand.
unknown_class_has_nothing_to_run_test() ->
    ?assertEqual(
        #{initializers => [], required => [], traps_exit => false, exit_hook => false},
        beamtalk_actor_chain:facts('NoSuchActorChainClass')
    ).

linked_exit_without_a_hook_is_handled_as_in_an_actor_test() ->
    State = #{value => 0},
    Exit = fun(Reason) ->
        beamtalk_actor_chain:linked_exit({'EXIT', self(), Reason}, State, 'NoSuchActorChainClass')
    end,
    ?assertEqual({noreply, State}, Exit(normal)),
    ?assertEqual({stop, boom, State}, Exit(boom)).

linked_exit_passes_other_messages_test() ->
    ?assertEqual(pass, beamtalk_actor_chain:linked_exit(tick, #{}, 'NoSuchActorChainClass')).
