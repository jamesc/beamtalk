%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_start_instance_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The functions behind every actor module's `spawn*` and `new` (ADR 0170 §3):
`spawn_instance/4`, `refuse_spawn/3` and `refuse_new/1`.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(NATIVE, beamtalk_test_native_counter_facade).

-define(KEYWORD, ['spawnWith:', 'spawnMonitoredWith:', 'spawnMonitoredAsyncWith:']).
-define(SELECTORS, [spawn, spawnMonitored, spawnMonitoredAsync | ?KEYWORD]).

setup() ->
    ok = beamtalk_test_boot:boot_real_stdlib('Actor'),
    ok = beamtalk_test_class:ensure_counter_loaded().

spawn_instance_test_() ->
    {foreach, fun setup/0, fun(_) -> ok end, [
        {"a plain start answers the actor, not linked to the caller", fun() ->
            #beamtalk_object{class = 'Counter', class_mod = 'bt@counter', pid = Pid} =
                start(#{value => 7}, 'spawnWith:'),
            {links, Links} = process_info(self(), links),
            ?assertNot(lists:member(Pid, Links)),
            ?assertEqual({ok, 7}, gen_server:call(Pid, {getValue, []})),
            beamtalk_test_proc:kill_and_wait(Pid)
        end},
        {"a monitored start answers the actor and the caller's monitor", fun() ->
            [
                begin
                    {#beamtalk_object{class = 'Counter', pid = Pid}, Ref} = start(#{}, Selector),
                    exit(Pid, kill),
                    receive
                        {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(killed, Reason)
                    after 4000 -> erlang:error(no_down)
                    end
                end
             || Selector <- [spawnMonitored, spawnMonitoredAsync]
            ]
        end},
        {"an argument that is not a map is refused under the selector sent", fun() ->
            [
                ?assertBtError(type_error, 'Counter', Selector, start(42, Selector))
             || Selector <- ?KEYWORD
            ]
        end},
        {"a rejected option is raised as itself", fun() ->
            ?assertBtError(
                unknown_field, 'Counter', 'spawnWith:', start(#{nope => 1}, 'spawnWith:')
            ),
            ?assertBtError(
                argument_error,
                _,
                _,
                start_native(#{initFailure => rejectOptions})
            )
        end},
        {"a native start that fails has its reason in the details", fun() ->
            try start_native(#{initFailure => crash}) of
                _ -> ?assert(false)
            catch
                error:#{error := #beamtalk_error{kind = Kind, selector = Selector, details = D}} ->
                    ?assertEqual({instantiation_error, 'spawnWith:'}, {Kind, Selector}),
                    ?assertMatch(#{reason := _}, D)
            end
        end}
    ]}.

start(InitArgs, Selector) ->
    beamtalk_actor_start:spawn_instance('Counter', 'bt@counter', InitArgs, Selector).

start_native(InitArgs) ->
    beamtalk_actor_start:spawn_instance('NativeCounter', ?NATIVE, InitArgs, 'spawnWith:').

refuse_spawn_names_the_selector_test() ->
    [
        ?assertBtError(
            instantiation_error,
            'Shape',
            Selector,
            beamtalk_actor_start:refuse_spawn('Shape', Selector, Why)
        )
     || Selector <- ?SELECTORS, Why <- [abstract, native_monitored]
    ].

refuse_new_names_the_spawn_to_use_test() ->
    [
        ?assertBtErrorHint(
            instantiation_error,
            'Actor',
            Selector,
            Hint,
            beamtalk_actor_start:refuse_new(Selector)
        )
     || {Selector, Hint} <- [
            {new, {beamtalk_string, <<"Use spawn instead">>}},
            {'new:', {beamtalk_string, <<"Use spawnWith: instead">>}}
        ]
    ].
