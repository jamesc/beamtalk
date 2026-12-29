%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Runtime Context

-module(beamtalk_call_failure_tests).
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-export([kill_self/0]).

%% BT-7379: gone before the call or stopped cleanly during it, but not crashed.
callee_ended_test() ->
    Call = {gen_server, call, [self(), request]},
    [
        ?assertEqual(Expected, beamtalk_call_failure:callee_ended(Reason), Reason)
     || {Expected, Reason} <- [
            {true, noproc},
            {true, {noproc, Call}},
            {true, {normal, Call}},
            {true, {shutdown, Call}},
            {true, {{shutdown, done}, Call}},
            {false, {killed, Call}},
            {false, {{badmatch, 1}, Call}},
            {false, {timeout, Call}},
            {false, {{nodedown, 'n@h'}, Call}},
            {false, {noconnection, Call}}
        ]
    ].

classify_test() ->
    MFA = {gen_server, call, [self(), x, 5000]},
    lists:foreach(
        fun({Class, Reason, Expected}) ->
            ?assertEqual(Expected, beamtalk_call_failure:classify(Class, Reason), Reason)
        end,
        [
            {exit, noproc, dead},
            {exit, {noproc, MFA}, dead},
            {exit, {{nodedown, n@h}, MFA}, {unreachable, nodedown}},
            {exit, {nodedown, n@h}, {unreachable, nodedown}},
            {exit, noconnection, {unreachable, noconnection}},
            {exit, {noconnection, MFA}, {unreachable, noconnection}},
            {exit, timeout, timeout},
            {exit, {timeout, MFA}, timeout},
            {error, {erpc, noconnection}, {unreachable, noconnection}},
            {error, {erpc, timeout}, timeout},
            %% shutdown/killed/normal mid-call are `other` by explicit policy
            {exit, {shutdown, MFA}, other},
            {exit, {killed, MFA}, other},
            {exit, {normal, MFA}, other},
            {exit, killed, other},
            {error, badarg, other},
            {throw, noproc, other}
        ]
    ).

unreachable_node_test() ->
    MFA = {gen_server, call, []},
    ?assertEqual(n@h, beamtalk_call_failure:unreachable_node({{nodedown, n@h}, MFA}, d@h)),
    ?assertEqual(n@h, beamtalk_call_failure:unreachable_node({nodedown, n@h}, d@h)),
    ?assertEqual(d@h, beamtalk_call_failure:unreachable_node(noconnection, d@h)).

system_error_constructors_test() ->
    NodeDown = beamtalk_error:node_down('Node', foo, n@h),
    ?assertEqual(node_down, NodeDown#beamtalk_error.kind),
    ?assertEqual(#{node => n@h}, NodeDown#beamtalk_error.details),
    ?assertEqual(
        {beamtalk_string,
            <<"The node may come back; retry, or use monitors to detect when it does">>},
        NodeDown#beamtalk_error.hint
    ),
    ?assertEqual(timeout, (beamtalk_error:actor_timeout(foo))#beamtalk_error.kind),
    ?assertEqual(actor_dead, (beamtalk_error:actor_dead(unknown, foo))#beamtalk_error.kind),
    ?assertEqual(
        {beamtalk_string, <<"Check spelling or use 'respondsTo:' to verify method exists">>},
        (beamtalk_error:does_not_understand('X', foo))#beamtalk_error.hint
    ).

%%% erpc/5 -----------------------------------------------------------------

erpc_ok_test() ->
    ?assertEqual({ok, 3}, beamtalk_call_failure:erpc(node(), erlang, '+', [1, 2], 1000)).

erpc_node_down_test() ->
    ?assertEqual(
        {error, {node_down, 'nope@nowhere.invalid'}},
        beamtalk_call_failure:erpc('nope@nowhere.invalid', erlang, node, [], 1000)
    ).

erpc_timeout_test() ->
    ?assertEqual(
        {error, timeout},
        beamtalk_call_failure:erpc(node(), timer, sleep, [2000], 20)
    ).

erpc_remote_error_test() ->
    ?assertEqual(
        {error, {other, boom}},
        beamtalk_call_failure:erpc(node(), erlang, error, [boom], 1000)
    ),
    ?assertEqual(
        {error, {other, undef}},
        beamtalk_call_failure:erpc(node(), beamtalk_no_such_module, f, [], 1000)
    ).

erpc_remote_exit_test() ->
    ?assertEqual(
        {error, {other, bye}},
        beamtalk_call_failure:erpc(node(), erlang, exit, [bye], 1000)
    ).

%% BT-5192: the process running the call is killed by an exit signal before it
%% answers. `erpc:call/5` raises `exit:{signal, killed}`, which escaped before.
erpc_remote_signal_test() ->
    ?assertEqual(
        {error, {other, {signal, killed}}},
        beamtalk_call_failure:erpc(node(), ?MODULE, kill_self, [], 1000)
    ).

-doc "erpc target for `erpc_remote_signal_test/0`.".
kill_self() ->
    exit(self(), kill).

erpc_other_erpc_failure_test() ->
    %% A non-function MFA is an `{erpc, badarg}` failure, not a remote exception.
    ?assertEqual(
        {error, {other, {erpc, badarg}}},
        beamtalk_call_failure:erpc(node(), erlang, "bad", [], 1000)
    ).

erpc_no_room_in_the_called_function_test() ->
    [
        ?assertEqual(
            {error, {no_room, node()}},
            beamtalk_call_failure:erpc(node(), erlang, Raise, [system_limit], 1000)
        )
     || Raise <- [error, exit]
    ].

erpc_throw_propagates_test() ->
    ?assertThrow(oops, beamtalk_call_failure:erpc(node(), erlang, throw, [oops], 1000)).

%%% when_room/2 (BT-6962) --------------------------------------------------

%% A call that fails with each of `Errors` in turn and then answers.
failing_call(Errors) ->
    Left = atomics:new(1, []),
    Call = fun() ->
        case atomics:add_get(Left, 1, 1) of
            N when N =< length(Errors) -> {error, lists:nth(N, Errors)};
            N -> {ok, N}
        end
    end,
    {Call, fun() -> atomics:get(Left, 1) end}.

a_full_peer_is_asked_again_test() ->
    {Call, _} = failing_call([{no_room, 'p@h'}, {no_room, 'p@h'}]),
    ?assertEqual({ok, 3}, beamtalk_call_failure:when_room(node(), Call)).

an_error_that_cannot_pass_is_not_asked_again_test() ->
    [
        begin
            {Call, Calls} = failing_call([Error]),
            ?assertEqual({error, Error}, beamtalk_call_failure:when_room(node(), Call)),
            ?assertEqual(1, Calls())
        end
     || Error <- [{other, undef}, {other, {erpc, badarg}}, {node_down, 'p@h'}, timeout]
    ].

a_peer_that_stays_full_is_given_up_test() ->
    beamtalk_test_boot:with_app_env(beamtalk_runtime, remote_call_timeout_ms, 250, fun() ->
        Full = {no_room, 'p@h'},
        {Call, Calls} = failing_call(lists:duplicate(100, Full)),
        ?assertEqual({error, Full}, beamtalk_call_failure:when_room(node(), Call)),
        ?assert(Calls() =< 3)
    end).

a_full_peer_that_has_gone_is_not_asked_again_test() ->
    Full = {no_room, 'p@h'},
    {Call, Calls} = failing_call([Full]),
    ?assertEqual({error, Full}, beamtalk_call_failure:when_room('gone@nowhere.invalid', Call)),
    ?assertEqual(1, Calls()).

%%% tolerate_gone ----------------------------------------------------------

tolerate_gone_test() ->
    MFA = {gen_server, call, []},
    Tolerated = [noproc, {noproc, MFA}, {{nodedown, n@h}, MFA}, {nodedown, n@h}, noconnection],
    lists:foreach(
        fun(R) ->
            ?assertEqual(dflt, beamtalk_call_failure:tolerate_gone(thrower(exit, R), dflt), R)
        end,
        Tolerated
    ),
    ?assertEqual(7, beamtalk_call_failure:tolerate_gone(fun() -> 7 end, dflt)).

tolerate_gone_propagates_by_default_test() ->
    MFA = {gen_server, call, []},
    lists:foreach(
        fun(R) ->
            ?assertExit(R, beamtalk_call_failure:tolerate_gone(thrower(exit, R), dflt))
        end,
        [{normal, MFA}, {shutdown, MFA}, {timeout, MFA}, killed, {boom, MFA}]
    ),
    ?assertError(badarg, beamtalk_call_failure:tolerate_gone(thrower(error, badarg), dflt)),
    ?assertThrow(noproc, beamtalk_call_failure:tolerate_gone(thrower(throw, noproc), dflt)).

tolerate_gone_stopping_option_test() ->
    MFA = {gen_server, call, []},
    Opts = #{stopping => true},
    lists:foreach(
        fun(R) ->
            ?assertEqual(dflt, beamtalk_call_failure:tolerate_gone(thrower(exit, R), dflt, Opts), R)
        end,
        [normal, shutdown, {normal, MFA}, {shutdown, MFA}, {{normal, x}, MFA}, {{shutdown, x}, MFA}]
    ),
    ?assertExit(
        {timeout, MFA},
        beamtalk_call_failure:tolerate_gone(thrower(exit, {timeout, MFA}), dflt, Opts)
    ),
    ?assertExit(killed, beamtalk_call_failure:tolerate_gone(thrower(exit, killed), dflt, Opts)).

tolerate_gone_timeout_option_test() ->
    MFA = {gen_server, call, []},
    Opts = #{timeout => true},
    ?assertEqual(
        dflt, beamtalk_call_failure:tolerate_gone(thrower(exit, {timeout, MFA}), dflt, Opts)
    ),
    ?assertExit(
        {normal, MFA}, beamtalk_call_failure:tolerate_gone(thrower(exit, {normal, MFA}), dflt, Opts)
    ).

thrower(Class, Reason) -> fun() -> erlang:raise(Class, Reason, []) end.

%% BT-6770: the request is gone, and the reason still classifies the same.
without_arguments_test() ->
    Call = fun(Why) -> {Why, {gen_server, call, [self(), {'login:', [pw], #{}}]}} end,
    Clean = fun(Why) -> {Why, {gen_server, call, [self(), '...']}} end,
    lists:foreach(
        fun(Why) ->
            Reason = beamtalk_call_failure:without_arguments(Call(Why)),
            ?assertEqual(Clean(Why), Reason),
            ?assertEqual(
                beamtalk_call_failure:classify(exit, Call(Why)),
                beamtalk_call_failure:classify(exit, Reason)
            )
        end,
        [noproc, normal, timeout, killed, {shutdown, bye}, {nodedown, n@h}, noconnection]
    ),
    ?assertEqual(
        {timeout, {gen_server, call, [name, '...', 100]}},
        beamtalk_call_failure:without_arguments(
            {timeout, {gen_server, call, [name, {'login:', [pw]}, 100]}}
        )
    ).

%% The callee died of its own failed call, or of a clause error on the request.
without_arguments_cleans_the_callees_own_reason_test() ->
    Inner = {noproc, {gen_server, call, [other, {'login:', [pw]}]}},
    ?assertEqual(
        {{noproc, {gen_server, call, [other, '...']}}, {gen_server, call, [name, '...']}},
        beamtalk_call_failure:without_arguments({Inner, {gen_server, call, [name, {go, []}]}})
    ),
    Crash = {function_clause, [{srv, handle_call, [{'login:', [pw]}, from, state], []}]},
    ?assertEqual(
        {{function_clause, [{srv, handle_call, 3, []}]}, {gen_server, call, [name, '...']}},
        beamtalk_call_failure:without_arguments({Crash, {gen_server, call, [name, {go, []}]}})
    ).

without_arguments_leaves_other_reasons_test() ->
    [
        ?assertEqual(R, beamtalk_call_failure:without_arguments(R))
     || R <- [
            normal,
            {shutdown, bye},
            {bad, [a | b]},
            {a, []},
            {x, y, z},
            "text",
            {my_reason, [{m, f, [arg], []}]}
        ]
    ].
