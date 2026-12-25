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
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% `init/1` and the `initialize` step of an actor whose class has no row.
unregistered_class_does_not_start_test() ->
    ?assertBtError(
        class_not_found,
        'NoSuchActorChainClass',
        beamtalk_actor_chain:enter('NoSuchActorChainClass')
    ),
    ?assertMatch(
        {stop, #{error := #beamtalk_error{kind = class_not_found}}, #{}},
        beamtalk_test_log:quietly(fun() ->
            beamtalk_actor_chain:run_initialize('NoSuchActorChainClass', #{})
        end)
    ).

%% A runtime that starts finds modules loaded that nothing registered: loaded before it, or
%% left by an earlier run of it. Their actors ran without their `initialize`, and said
%% nothing. `LoggingCounter` has a superclass to register first.
loaded_classes_are_registered_when_the_runtime_starts_test_() ->
    {setup, fun restarted_runtime/0, fun(_) -> ok end, fun() ->
        ?assertEqual(
            {ok, 'bt@init_hook_counter'}, beamtalk_class_metadata:lookup_module('InitHookCounter')
        ),
        ?assertEqual({ok, 'Counter'}, beamtalk_class_metadata:lookup_superclass('LoggingCounter')),
        ?assert(beamtalk_class_registry:class_exists('Counter')),
        {ok, Pid} = gen_server:start('bt@init_hook_counter', #{}, []),
        ?assertEqual(
            {ok, {beamtalk_string, <<"initialized">>}}, gen_server:call(Pid, {getLabel, []})
        ),
        ok = beamtalk_test_proc:stop(Pid)
    end}.

restarted_runtime() ->
    lists:foreach(fun beamtalk_test_class:fixture/1, [
        'bt@init_hook_counter', 'bt@counter', 'bt@logging_counter'
    ]),
    ok = application:stop(beamtalk_runtime),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_module('InitHookCounter')),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime).

linked_exit_without_a_hook_is_handled_as_in_an_actor_test() ->
    State = #{value => 0},
    Exit = fun(Reason) ->
        beamtalk_actor_chain:linked_exit({'EXIT', self(), Reason}, State, 'NoSuchActorChainClass')
    end,
    ?assertEqual({noreply, State}, Exit(normal)),
    ?assertEqual({stop, boom, State}, Exit(boom)).

linked_exit_passes_other_messages_test() ->
    ?assertEqual(pass, beamtalk_actor_chain:linked_exit(tick, #{}, 'NoSuchActorChainClass')).
