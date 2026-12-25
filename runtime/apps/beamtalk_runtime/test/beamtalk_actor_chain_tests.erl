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

%% A class that was loaded into another module keeps that one when the runtime starts again,
%% although its old module is still loaded. Both names, so that the order of the loaded
%% modules cannot decide it.
moved_class_keeps_its_module_after_a_restart_test_() ->
    [
        {atom_to_list(Current), fun() -> moved_class_after_a_restart(Old, Current) end}
     || {Old, Current} <- [
            {'bt@moved_a', 'bt@moved_b'},
            {'bt@moved_b', 'bt@moved_a'}
        ]
    ].

moved_class_after_a_restart(Old, Current) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    try
        lists:foreach(
            fun(Module) ->
                Module = beamtalk_test_module:load(moved_class_source(Module)),
                ok = Module:register_class()
            end,
            [Old, Current]
        ),
        ?assertEqual({ok, Current}, beamtalk_class_metadata:lookup_module('MovedClass')),
        ok = application:stop(beamtalk_runtime),
        {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
        ?assertEqual({ok, Current}, beamtalk_class_metadata:lookup_module('MovedClass'))
    after
        ok = beamtalk_test_class:stop('MovedClass'),
        lists:foreach(fun beamtalk_test_module:unload/1, [Old, Current])
    end.

%% A class that was removed stays removed, although its module is still loaded.
removed_class_stays_removed_after_a_restart_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Module = beamtalk_test_module:load(moved_class_source('bt@moved_a')),
    try
        ok = Module:register_class(),
        ok = beamtalk_test_class:stop('MovedClass'),
        ok = application:stop(beamtalk_runtime),
        {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
        ?assertEqual(not_found, beamtalk_class_metadata:lookup_module('MovedClass'))
    after
        ok = beamtalk_test_class:stop('MovedClass'),
        ok = beamtalk_test_module:unload(Module)
    end.

moved_class_source(Module) ->
    io_lib:format(
        "-module('~ts').\n"
        "-beamtalk_class([{'MovedClass', 'Object'}]).\n"
        "-export(['__beamtalk_meta'/0, register_class/0]).\n"
        "'__beamtalk_meta'() ->\n"
        "    #{class => 'MovedClass', superclass => 'Object', kind => object,\n"
        "      module_abi => ~p}.\n"
        "register_class() ->\n"
        "    {ok, _} = beamtalk_class_builder:register(#{className => 'MovedClass',\n"
        "        superclassRef => 'Object', moduleName => '~ts', meta => '__beamtalk_meta'()}),\n"
        "    ok.\n",
        [Module, beamtalk_module_abi:abi(), Module]
    ).

%% Loading a class does not load its superclass. A start loads it before it asks what the
%% chain decides: a first start skipped the superclass's `initialize`.
superclass_that_was_never_loaded_is_loaded_test() ->
    ok = only_the_subclass_is_loaded(),
    ?assertMatch(#{unregistered := 'Counter'}, beamtalk_actor_chain:facts('LoggingCounter')),
    {ok, Pid} = start_logging_counter(),
    ?assertMatch(#{unregistered := none}, beamtalk_actor_chain:facts('LoggingCounter')),
    ok = beamtalk_test_proc:stop(Pid).

%% A class that was removed is not loaded again for it.
removed_superclass_is_not_brought_back_test() ->
    'bt@logging_counter' = beamtalk_test_class:fixture('bt@logging_counter'),
    'bt@counter' = beamtalk_test_class:fixture('bt@counter'),
    ok = beamtalk_test_class:stop('Counter'),
    ?assertMatch(
        {error, {#{error := #beamtalk_error{kind = class_not_found, class = 'Counter'}}, _}},
        start_logging_counter()
    ),
    'bt@counter' = beamtalk_test_class:fixture('bt@counter').

only_the_subclass_is_loaded() ->
    'bt@logging_counter' = beamtalk_test_class:fixture('bt@logging_counter'),
    ok = beamtalk_test_class:stop('LoggingCounter'),
    ok = beamtalk_test_class:stop('Counter'),
    ok = beamtalk_test_module:unload('bt@logging_counter'),
    ok = beamtalk_test_module:unload('bt@counter'),
    %% White-box: forget that `Counter` was removed, to stand for a class never loaded.
    _ = persistent_term:erase(beamtalk_superclass_module:key('Counter')),
    {module, _} = code:ensure_loaded('bt@logging_counter'),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_module('Counter')),
    ok.

%% Not `spawn/0`: its start options happen to load the superclass first.
start_logging_counter() ->
    gen_server:start('bt@logging_counter', #{}, []).

linked_exit_without_a_hook_is_handled_as_in_an_actor_test() ->
    State = #{value => 0},
    Exit = fun(Reason) ->
        beamtalk_actor_chain:linked_exit({'EXIT', self(), Reason}, State, 'NoSuchActorChainClass')
    end,
    ?assertEqual({noreply, State}, Exit(normal)),
    ?assertEqual({stop, boom, State}, Exit(boom)).

linked_exit_passes_other_messages_test() ->
    ?assertEqual(pass, beamtalk_actor_chain:linked_exit(tick, #{}, 'NoSuchActorChainClass')).
