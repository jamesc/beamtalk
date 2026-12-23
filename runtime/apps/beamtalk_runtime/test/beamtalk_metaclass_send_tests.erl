%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_metaclass_send_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
A send to a metaclass object (`cls class foo`) runs in the caller, as the class send
`cls foo` does (ADR 0167): `beamtalk_class_dispatch:metaclass_object_send/3`. Every class
process here is suspended while the send is made, so a send that asked it anything would
wait for it.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(HELPER, beamtalk_class_dispatch_test_helper).
-define(META, #{process_bound_class_selectors => [new, 'new:', startLink, 'startLink:']}).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

metaclass_send_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"a compiled class's method runs in the caller", fun compiled_class/0},
        {"an inherited class method runs in the caller, for the receiving class",
            fun inherited_method/0},
        {"a ClassBuilder class's own and inherited funs run in the caller", fun builder_class/0},
        {"a reload takes effect between two sends", fun reload/0},
        {"a class method that sends to its own metaclass is answered", fun nested_send/0},
        {"the Metaclass chain answers what no class method does", fun metaclass_chain/0},
        {"the actor's spawn selectors start the actor", fun spawn_selectors/0},
        {"TestCase's run selectors run the tests", fun run_selectors/0},
        {"a class that was killed is restarted for the send", fun killed_class/0},
        {"a removed class raises class_not_found", fun removed_class/0}
    ]}.

compiled_class() ->
    with_suspended('BtMetaSendCompiled', none, methods(), fun(Name, _Pid) ->
        ?assertEqual(self(), send(Name, testSelf, [])),
        ?assertEqual({with_arg, 7}, send(Name, 'testWith:', [7])),
        %% The receiver a class method sees is the class, not its metaclass.
        ?assertEqual({?BT_CLASS_OBJECT_TAG, Name}, send(Name, testClassSelf, []))
    end).

inherited_method() ->
    with_suspended('BtMetaSendRoot', none, methods(), fun(Root, _) ->
        with_suspended('BtMetaSendLeaf', Root, #{}, fun(Leaf, _) ->
            ?assertEqual(self(), send(Leaf, testSelf, [])),
            ?assertEqual({?BT_CLASS_OBJECT_TAG, Leaf}, send(Leaf, testClassSelf, []))
        end)
    end).

builder_class() ->
    Funs = #{
        whereAmI => fun(_Self) -> self() end,
        'echo:' => fun(Self, X) -> {Self, X} end
    },
    with_builder_class('BtMetaSendBuilt', 'Object', Funs, fun(Root) ->
        with_builder_class('BtMetaSendBuiltLeaf', Root, #{}, fun(Leaf) ->
            [
                begin
                    ?assertEqual(self(), send(Name, whereAmI, [])),
                    ?assertEqual({{?BT_CLASS_OBJECT_TAG, Name}, 3}, send(Name, 'echo:', [3]))
                end
             || Name <- [Root, Leaf]
            ]
        end)
    end).

reload() ->
    Module = bt_meta_send_reload_mod,
    Info = #{
        superclass => none,
        module => Module,
        class_methods => #{testSelf => #{arity => 0}},
        meta => ?META
    },
    ok = load_versioned_module(Module, v1),
    try
        Class = beamtalk_test_class:start('BtMetaSendReload', Info),
        beamtalk_test_class:with_class(Class, fun() ->
            with_suspended('BtMetaSendReloadLeaf', 'BtMetaSendReload', #{}, fun(Leaf, _) ->
                Both = fun() -> [send(N, testSelf, []) || N <- ['BtMetaSendReload', Leaf]] end,
                ?assertEqual([v1, v1], Both()),
                %% New code, then the `-on_load` registration.
                ok = load_versioned_module(Module, v2),
                {ok, _} = beamtalk_object_class:update_class('BtMetaSendReload', Info),
                ?assertEqual([v2, v2], Both()),
                %% A redefinition without the method: the sends stop finding it.
                {ok, _} = beamtalk_object_class:update_class(
                    'BtMetaSendReload', Info#{class_methods => #{}}
                ),
                ?assertBtError(does_not_understand, send(Leaf, testSelf, []))
            end)
        end)
    after
        _ = code:purge(Module),
        _ = code:delete(Module),
        _ = code:purge(Module)
    end.

nested_send() ->
    Funs = #{
        inner => fun(_Self) -> self() end,
        outer => fun(Self) -> send(beamtalk_class_object:name(Self), inner, []) end
    },
    with_builder_class('BtMetaSendNested', 'Object', Funs, fun(Name) ->
        ?assertEqual(self(), send(Name, outer, []))
    end).

metaclass_chain() ->
    with_suspended('BtMetaSendChain', 'Object', methods(), fun(Name, _) ->
        ?assertEqual('BtMetaSendChain class', send(Name, name, [])),
        ?assertBtError(
            does_not_understand, Name, zzNoSuchSelector, send(Name, zzNoSuchSelector, [])
        )
    end).

spawn_selectors() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    suspended('Counter', fun() ->
        #beamtalk_object{pid = Plain} = send('Counter', spawn, []),
        #beamtalk_object{pid = With} = send('Counter', 'spawnWith:', [#{value => 5}]),
        try
            {links, Links} = process_info(self(), links),
            ?assertEqual([], [P || P <- [Plain, With], lists:member(P, Links)])
        after
            [beamtalk_test_proc:stop(P) || P <- [Plain, With]]
        end
    end).

run_selectors() ->
    with_suspended('BtMetaSendTests', 'TestCase', #{}, fun(Name, _) ->
        ?assertEqual(
            {beamtalk_string, <<"No test methods found in BtMetaSendTests">>},
            send(Name, runAll, [])
        )
    end).

killed_class() ->
    ok = beamtalk_test_class:ensure_counter_loaded(),
    Pid = beamtalk_class_registry:whereis_class('Counter'),
    exit(Pid, kill),
    ok = beamtalk_test_wait:dead(Pid),
    #beamtalk_object{pid = Actor} = send('Counter', spawn, []),
    ok = beamtalk_test_proc:stop(Actor),
    ?assertEqual('Counter class', send('Counter', name, [])).

removed_class() ->
    Name = 'BtMetaSendRemoved',
    Class = beamtalk_test_class:start(Name, info(none, methods())),
    ?assertEqual(self(), send(Name, testSelf, [])),
    beamtalk_test_class:stop_graceful(Class),
    ?assertBtError(class_not_found, Name, testSelf, send(Name, testSelf, [])).

%%% ----------------------------------------------------------------------------

send(Name, Selector, Args) ->
    beamtalk_class_dispatch:metaclass_object_send(Name, Selector, Args).

methods() ->
    #{
        testSelf => #{arity => 0},
        testClassSelf => #{arity => 0},
        'testWith:' => #{arity => 1}
    }.

info(Superclass, Methods) ->
    #{superclass => Superclass, module => ?HELPER, class_methods => Methods, meta => ?META}.

%% Run `Fun(Name, Pid)` for a class whose process answers nothing meanwhile.
with_suspended(Name, Superclass, Methods, Fun) ->
    Class = beamtalk_test_class:start(Name, info(Superclass, Methods)),
    beamtalk_test_class:with_class(Class, fun() ->
        suspended(Class, fun() -> Fun(Name, Class) end)
    end).

with_builder_class(Name, Superclass, ClassMethods, Fun) ->
    {ok, _} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Superclass,
        fieldSpecs => #{},
        methodSpecs => #{},
        classMethods => ClassMethods
    }),
    beamtalk_test_class:with_class(Name, fun() -> suspended(Name, fun() -> Fun(Name) end) end).

suspended(Name, Fun) ->
    Pid = beamtalk_class_registry:whereis_class(Name),
    ok = sys:suspend(Pid),
    try
        Fun()
    after
        ok = sys:resume(Pid)
    end.

%% `Module` with `class_testSelf/1` answering `Version`: a recompiled class module.
load_versioned_module(Module, Version) ->
    Src = io_lib:format(
        "-module(~p).~n-export([class_testSelf/1]).~nclass_testSelf(_ClassSelf) -> ~p.~n",
        [Module, Version]
    ),
    {Module, Bin} = beamtalk_test_module:compile(lists:flatten(Src)),
    _ = code:purge(Module),
    {module, Module} = code:load_binary(Module, atom_to_list(Module) ++ ".erl", Bin),
    ok.
