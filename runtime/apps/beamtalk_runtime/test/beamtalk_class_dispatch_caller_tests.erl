%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_dispatch_caller_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The spawn family and the test run selectors run in the caller (ADR 0167 §3).

The class process of each class sent to is suspended (`sys:suspend/1`), so a send that asks
it anything gets no answer. The rest covers what the class process used to guarantee: a
`native:` actor is not linked to its sender, a start that meets a removal or a new module,
and the bounds. `beamtalk_class_load_window_tests` covers a class that is loading.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Called by the source of `held_source/2`.
-export([held_spawn/2]).
%% Called by the source of `with_native/2`.
-export([start_while_peer_exits/1]).

setup() ->
    ok = beamtalk_test_boot:boot_real_stdlib('TestCase'),
    ok = beamtalk_test_class:ensure_counter_loaded(),
    ok = beamtalk_test_class:ensure_fixture_loaded(
        'BifFallbackTestCase', 'bt@bif_fallback_test_case'
    ),
    ok.

teardown(_) ->
    _ = meck:unload(),
    ok.

suspended_class_process_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"spawn", fun() -> spawns('Counter', spawn, [], 0) end},
        {"spawnWith:", fun() -> spawns('Counter', 'spawnWith:', [#{value => 10}], 10) end},
        {"spawnAs:", fun() -> spawns_named('spawnAs:', [], [], 0) end},
        {"spawnWith:as:", fun() -> spawns_named('spawnWith:as:', [#{value => 10}], [], 10) end},
        {"spawnAs:scope:", fun() -> spawns_named('spawnAs:scope:', [], [local], 0) end},
        {"spawnWith:as:scope:", fun() ->
            spawns_named('spawnWith:as:scope:', [#{value => 10}], [local], 10)
        end},
        {"runAll", fun() ->
            assert_summary(<<"2 tests, 1 passed, 1 failed">>, runAll, [])
        end},
        {"run:", fun() -> assert_summary(<<"1 tests, 1 passed">>, 'run:', [testPasses]) end},
        {"run:replay:", fun() ->
            assert_summary(<<"Invalid property replay ">>, 'run:replay:', [testPasses, <<"no">>])
        end},
        {"TestRunner run:", fun() -> runs('run:', [class_object('BifFallbackTestCase')], 2) end},
        {"TestRunner run:method:", fun() ->
            runs('run:method:', [class_object('BifFallbackTestCase'), testPasses], 1)
        end},
        {"TestRunner runAll and runAll:", fun() ->
            %% Not the real thing, which would run every loaded test class.
            ok = meck:new(beamtalk_test_runner, [passthrough]),
            ok = meck:expect(beamtalk_test_runner, runAll, fun() -> {all, self()} end),
            ok = meck:expect(beamtalk_test_runner, runAll, fun(N) -> {all, N, self()} end),
            ?assertMatch({value, Pid, {all, Pid}}, suspended_in('TestRunner', runAll, [])),
            ?assertMatch({value, Pid, {all, 2, Pid}}, suspended_in('TestRunner', 'runAll:', [2]))
        end},
        {"a class whose published list still names the selectors", fun older_build/0},
        {"spawnAs: of a class whose published list still names it", fun older_build_named/0},
        {"spawn, while the class is renamed", fun() ->
            while_renamed('Counter', fun() ->
                #beamtalk_object{pid = Pid} = class_send('Counter', spawn, []),
                beamtalk_test_proc:kill_and_wait(Pid)
            end)
        end},
        {"run:, while the class is renamed", fun() ->
            while_renamed('BifFallbackTestCase', fun() ->
                {beamtalk_string, Summary} =
                    class_send('BifFallbackTestCase', 'run:', [testPasses]),
                ?assertMatch({_, _}, binary:match(Summary, <<"1 tests, 1 passed">>))
            end)
        end}
    ]}.

%% BT-6711: `Send` finds the class under its name, and the class is renamed before the send
%% reads the class's facts.
while_renamed(Class, Send) ->
    New = beamtalk_test_unique:atom("BT6711Renamed"),
    Pid = beamtalk_class_registry:whereis_class(Class),
    Sender = self(),
    ok = meck:new(beamtalk_class_metadata, [passthrough, no_history]),
    ok = meck:expect(beamtalk_class_metadata, lookup_is_abstract, fun(Name) ->
        self() =:= Sender andalso Name =:= Class andalso
            beamtalk_class_registry:whereis_class(Class) =:= Pid andalso
            ({ok, Pid} = beamtalk_class_registrar:rename(Class, New)),
        meck:passthrough([Name])
    end),
    try
        Send(),
        ?assertEqual({ok, New}, beamtalk_class_registry:class_name_for_pid(Pid))
    after
        {ok, Pid} = beamtalk_class_registrar:rename(New, Class)
    end.

spawns(ClassName, Selector, Args, Value) ->
    {value, #beamtalk_object{class = ClassName, pid = Pid}} = suspended(ClassName, Selector, Args),
    ?assertEqual({ok, Value}, gen_server:call(Pid, {getValue, []})),
    beamtalk_test_proc:kill_and_wait(Pid).

spawns_named(Selector, Before, After, Value) ->
    Name = beamtalk_test_unique:atom("caller_spawn"),
    {value, Result} = suspended('Counter', Selector, Before ++ [Name] ++ After),
    #{okValue := #beamtalk_object{class = 'Counter', pid = Pid}} = Result,
    ?assertEqual(Pid, whereis(Name)),
    ?assertEqual({ok, Value}, gen_server:call(Pid, {getValue, []})),
    beamtalk_test_proc:kill_and_wait(Pid).

assert_summary(Expected, Selector, Args) ->
    {value, {beamtalk_string, Summary}} = suspended('BifFallbackTestCase', Selector, Args),
    ?assertNotEqual({Summary, nomatch}, {Summary, binary:match(Summary, Expected)}).

runs(Selector, Args, Total) ->
    ?assertMatch({value, #{total := Total}}, suspended('TestRunner', Selector, Args)).

%% A class an older build compiled publishes the list it was built with.
older_build() ->
    {ok, Current} = beamtalk_class_metadata:lookup_process_bound_selectors('BifFallbackTestCase'),
    Older =
        Current ++ [spawn, 'spawnWith:', runAll, 'runAll:', 'run:', 'run:replay:', 'run:method:'],
    ok = beamtalk_test_class_row:put_facts('BifFallbackTestCase', #{
        process_bound_selectors => Older
    }),
    try
        assert_summary(<<"1 tests, 1 passed">>, 'run:', [testPasses])
    after
        ok = beamtalk_test_class_row:put_facts('BifFallbackTestCase', #{
            process_bound_selectors => Current
        })
    end.

older_build_named() ->
    {ok, Current} = beamtalk_class_metadata:lookup_process_bound_selectors('Counter'),
    ok = beamtalk_test_class_row:put_facts('Counter', #{
        process_bound_selectors => Current ++ ['spawnAs:', 'spawnWith:as:', supervise]
    }),
    try
        spawns_named('spawnAs:', [], [], 0),
        spawns_named('spawnWith:as:', [#{value => 10}], [], 10)
    after
        ok = beamtalk_test_class_row:put_facts('Counter', #{process_bound_selectors => Current})
    end.

%%% ============================================================================
%%% native: actors
%%% ============================================================================

native_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"an actor outlives the process that spawned it", fun() ->
            native_outlives_sender("beamtalk_actor:safe_spawn_linked(?MODULE, C)")
        end},
        {"so does one whose facade an older build compiled", fun() ->
            native_outlives_sender("beamtalk_test_native_counter:start_link(C)")
        end},
        {"in a supervised child's factory it stays linked", fun native_supervised/0},
        {"in that factory, with an explicit timeout, it is linked too",
            fun native_supervised_with_timeout/0},
        {"a start that fails is raised, and the sender lives", fun native_start_fails/0},
        {"a process linked to the sender that crashes meanwhile still ends the sender", fun() ->
            ?assertEqual(boom, native_start_while_peer_exits(boom))
        end},
        {"one that ends normally leaves no message", fun() ->
            ?assertEqual({messages, []}, native_start_while_peer_exits(normal))
        end}
    ]}.

native_outlives_sender(Start) ->
    with_native(Start, fun(Class) ->
        {Sender, Ref} = spawn_monitor(fun() ->
            #beamtalk_object{pid = Actor} = class_send(Class, 'spawnWith:', [#{initial => 3}]),
            {links, Links} = process_info(self(), links),
            false = lists:member(Actor, Links),
            {trap_exit, false} = process_info(self(), trap_exit),
            exit({died, Actor})
        end),
        Pid =
            receive
                {'DOWN', Ref, process, Sender, {died, Actor}} -> Actor
            after 4000 -> erlang:error(no_answer)
            end,
        ?assertEqual({ok, 3}, gen_server:call(Pid, {getValue, []})),
        beamtalk_test_proc:kill_and_wait(Pid)
    end).

native_supervised() ->
    with_native("beamtalk_actor:safe_spawn_linked(?MODULE, C)", fun(Class) ->
        %% White-box: the mark `start_child_via_class_method/4` sets around a factory.
        put(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY, true),
        try
            #beamtalk_object{pid = Pid} = class_send(Class, spawn, []),
            {links, Links} = process_info(self(), links),
            ?assert(lists:member(Pid, Links)),
            beamtalk_test_proc:kill_and_wait(Pid)
        after
            erase(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY)
        end
    end).

native_supervised_with_timeout() ->
    with_native("beamtalk_actor:safe_spawn_linked(?MODULE, C)", fun(Class) ->
        ClassPid = beamtalk_class_registry:whereis_class(Class),
        %% White-box: the mark `start_child_via_class_method/4` sets around a factory.
        put(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY, true),
        try
            #beamtalk_object{pid = Pid} = beamtalk_class_dispatch:class_send(
                ClassPid, spawn, [], 4000
            ),
            {links, Links} = process_info(self(), links),
            ?assert(lists:member(Pid, Links)),
            true = unlink(Pid),
            beamtalk_test_proc:kill_and_wait(Pid)
        after
            erase(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY)
        end
    end).

%% The sender's exit reason: that of the peer it is linked to, which exits with `Reason`
%% while the actor starts, or its messages when it got the actor and went on.
native_start_while_peer_exits(Reason) ->
    Test = self(),
    with_native("beamtalk_class_dispatch_caller_tests:start_while_peer_exits(C)", fun(Class) ->
        {Sender, Ref} = spawn_monitor(fun() ->
            Peer = spawn_link(fun() ->
                receive
                    stop -> exit(Reason)
                end
            end),
            _ = class_send(Class, 'spawnWith:', [#{peer => Peer, test => Test}]),
            exit(process_info(self(), messages))
        end),
        receive
            {started, Actor} -> beamtalk_test_proc:kill_and_wait(Actor)
        after 4000 -> erlang:error(not_started)
        end,
        receive
            {'DOWN', Ref, process, Sender, Exit} -> Exit
        after 4000 -> erlang:error(no_answer)
        end
    end).

start_while_peer_exits(#{peer := Peer, test := Test}) ->
    Peer ! stop,
    ok = beamtalk_test_wait:until(fun() ->
        {links, Links} = process_info(self(), links),
        not lists:member(Peer, Links)
    end),
    {ok, Pid} = beamtalk_test_native_counter:start_link(#{initial => 0}),
    Test ! {started, Pid},
    {ok, Pid}.

native_start_fails() ->
    with_native("{error, {instantiation_error, C}}", fun(Class) ->
        {trap_exit, false} = process_info(self(), trap_exit),
        ?assertException(error, _, class_send(Class, spawn, [])),
        ?assertEqual({trap_exit, false}, process_info(self(), trap_exit))
    end).

%% A class whose module has the shape of a `native:` facade, starting with `Start`.
with_native(Start, Fun) ->
    Class = beamtalk_test_unique:atom("Bt6706Native"),
    Module = beamtalk_test_unique:atom("bt6706_native"),
    Source = [
        io_lib:format("-module(~p).\n", [Module]),
        "-export([spawn/0, spawn/1, '__beamtalk_meta'/0]).\n",
        io_lib:format(
            "'__beamtalk_meta'() -> #{native => true, module_abi => ~p,\n"
            "    backing_module => beamtalk_test_native_counter}.\n",
            [beamtalk_module_abi:abi()]
        ),
        "spawn() -> spawn(#{}).\n",
        "spawn(C) ->\n    case ",
        string:replace(Start, "?MODULE", atom_to_list(Module)),
        " of\n",
        io_lib:format("        {ok, P} -> {beamtalk_object, ~p, ~p, P};\n", [Class, Module]),
        "        {error, R} -> erlang:error(R)\n    end.\n"
    ],
    beamtalk_test_module:with_module(Module, lists:flatten(Source), fun() ->
        with_actor_class(Class, Module, fun() -> Fun(Class) end)
    end).

%%% ============================================================================
%%% Removal, reload, a class process that is down
%%% ============================================================================

race_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"an actor started while its class was removed is stopped", fun removed_during_start/0},
        {"a removal that failed keeps the actor", fun failed_removal_during_start/0},
        {"a spawn sent while the class is being removed", fun spawn_during_removal/0},
        {"a module replaced before its spawn is entered", fun module_replaced/0},
        {"a spawn through the object of a removed class", fun removed_class_object/0},
        {"a class process that is down is restarted, and one actor starts", fun class_down/0},
        {"a named actor started while its class was removed is stopped", fun named_removed/0},
        {"a named start that fails answers a Result, and the sender lives", fun named_fails/0},
        {"a named actor outlives its sender", fun named_outlives_sender/0},
        {"a process linked to the sender that crashes during a named start ends the sender",
            fun named_start_while_peer_crashes/0}
    ]}.

removed_during_start() ->
    with_held_class(fun(Class) ->
        {Sender, Actor} = held_start(Class),
        nil = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Class),
        Sender ! go,
        ?assertBtError(class_not_found, Class, spawn, answer(Sender)),
        ?assertNot(is_process_alive(Actor))
    end).

failed_removal_during_start() ->
    with_held_class(fun(Class) ->
        {Sender, Actor} = held_start(Class),
        ok = beamtalk_class_removal:mark(Class),
        ok = beamtalk_class_removal:unmark(Class),
        Sender ! go,
        ?assertMatch({value, #beamtalk_object{pid = Actor}}, answer(Sender)),
        beamtalk_test_proc:kill_and_wait(Actor)
    end).

spawn_during_removal() ->
    with_held_class(fun(Class) ->
        ok = beamtalk_class_removal:mark(Class),
        Kept = send(Class, spawn, []),
        ok = beamtalk_test_wait:until(fun() ->
            process_info(Kept, status) =:= {status, waiting}
        end),
        ok = beamtalk_class_removal:unmark(Class),
        Actor = held(Kept),
        Kept ! go,
        ?assertMatch({value, #beamtalk_object{pid = Actor}}, answer(Kept)),
        beamtalk_test_proc:kill_and_wait(Actor),
        ok = beamtalk_class_removal:mark(Class),
        Gone = send(Class, spawn, []),
        ok = beamtalk_test_wait:until(fun() ->
            process_info(Gone, status) =:= {status, waiting}
        end),
        ok = beamtalk_test_class:stop_graceful(Class),
        ok = beamtalk_class_removal:row_dropped(Class),
        ok = beamtalk_class_removal:unmark(Class),
        ?assertBtError(class_not_found, Class, spawn, answer(Gone))
    end).

module_replaced() ->
    Class = beamtalk_test_unique:atom("Bt6706Replaced"),
    Old = beamtalk_test_unique:atom("bt6706_old"),
    New = beamtalk_test_unique:atom("bt6706_new"),
    [ok = beamtalk_test_module:load(M, held_source(M, Class)) || M <- [Old, New]],
    with_actor_class(Class, Old, fun() ->
        ok = meck:new(beamtalk_class_instantiation, [passthrough]),
        ok = meck:expect(beamtalk_class_instantiation, handle_spawn, fun(Args, C, Module, Abstract) ->
            case Module of
                Old ->
                    ok = beamtalk_test_module:unload(Old),
                    {ok, _} = beamtalk_class_registrar:register(C, #{
                        superclass => 'Actor', module => New, class_methods => #{}
                    });
                New ->
                    ok
            end,
            meck:passthrough([Args, C, Module, Abstract])
        end),
        Sender = send(Class, spawn, []),
        Actor = held(Sender),
        Sender ! go,
        ?assertMatch({value, #beamtalk_object{class_mod = New, pid = Actor}}, answer(Sender)),
        beamtalk_test_proc:kill_and_wait(Actor)
    end),
    beamtalk_test_module:unload(New).

%% A held class object stands for its name (BT-6776).
removed_class_object() ->
    with_held_class(fun(Class) ->
        Held = beamtalk_class_registry:whereis_class(Class),
        nil = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Class),
        ?assertBtError(
            class_not_found, Class, spawn, beamtalk_class_dispatch:class_send(Held, spawn, [])
        ),
        %% Defined again, with another module.
        Module = beamtalk_test_unique:atom("bt6706_again"),
        beamtalk_test_module:with_module(Module, held_source(Module, Class), fun() ->
            with_actor_class(Class, Module, fun() ->
                Sender = send_to(Held, spawn, []),
                Actor = held(Sender),
                Sender ! go,
                ?assertMatch(
                    {value, #beamtalk_object{class_mod = Module, pid = Actor}}, answer(Sender)
                ),
                beamtalk_test_proc:kill_and_wait(Actor)
            end)
        end)
    end).

class_down() ->
    ClassPid = beamtalk_class_registry:whereis_class('Counter'),
    beamtalk_test_proc:kill_and_wait(ClassPid),
    #beamtalk_object{pid = Pid} = beamtalk_class_dispatch:class_send(ClassPid, spawn, []),
    ?assert(is_process_alive(Pid)),
    ?assertNotEqual(ClassPid, beamtalk_class_registry:whereis_class('Counter')),
    beamtalk_test_proc:kill_and_wait(Pid).

named_removed() ->
    Name = beamtalk_test_unique:atom("caller_spawn"),
    with_held_named(fun(Class) ->
        Sender = send(Class, 'spawnAs:', [Name]),
        Actor = held(Sender),
        nil = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Class),
        Sender ! go,
        ?assertBtError(class_not_found, Class, 'spawnAs:', answer(Sender)),
        ?assertNot(is_process_alive(Actor))
    end).

named_fails() ->
    Name = beamtalk_test_unique:atom("caller_spawn"),
    #{okValue := #beamtalk_object{pid = Pid}} = class_send('Counter', 'spawnAs:', [Name]),
    ?assertMatch(
        #{
            isOk := false,
            errReason := #{
                error := #beamtalk_error{
                    kind = name_registered, class = 'Counter', selector = 'spawnAs:'
                }
            }
        },
        class_send('Counter', 'spawnAs:', [Name])
    ),
    ?assertEqual({trap_exit, false}, process_info(self(), trap_exit)),
    beamtalk_test_proc:kill_and_wait(Pid).

named_outlives_sender() ->
    Name = beamtalk_test_unique:atom("caller_spawn"),
    {Sender, Ref} = spawn_monitor(fun() ->
        #{isOk := true} = class_send('Counter', 'spawnAs:', [Name]),
        exit(died)
    end),
    receive
        {'DOWN', Ref, process, Sender, Reason} -> ?assertEqual(died, Reason)
    after 4000 -> erlang:error(no_answer)
    end,
    ?assertEqual({ok, 0}, gen_server:call(Name, {getValue, []})),
    beamtalk_test_proc:kill_and_wait(whereis(Name)).

named_start_while_peer_crashes() ->
    Name = beamtalk_test_unique:atom("caller_spawn"),
    Test = self(),
    with_held_named(fun(Class) ->
        {Sender, Ref} = spawn_monitor(fun() ->
            put(bt6706_test, Test),
            Peer = spawn_link(fun() ->
                receive
                    stop -> exit(boom)
                end
            end),
            Test ! {peer, self(), Peer},
            _ = class_send(Class, 'spawnAs:', [Name]),
            exit(went_on)
        end),
        Peer =
            receive
                {peer, Sender, P} -> P
            after 4000 -> erlang:error(no_peer)
            end,
        Actor = held(Sender),
        Peer ! stop,
        ok = beamtalk_test_wait:dead(Peer),
        Sender ! go,
        receive
            {'DOWN', Ref, process, Sender, Exit} -> ?assertEqual(boom, Exit)
        after 4000 -> erlang:error(no_answer)
        end,
        beamtalk_test_proc:kill_and_wait(Actor)
    end).

%% A `native:` class whose start is held as `held_spawn/2` holds one.
with_held_named(Fun) ->
    ok = meck:new(beamtalk_test_native_counter, [passthrough]),
    ok = meck:expect(beamtalk_test_native_counter, start_link, fun(_Config) ->
        #beamtalk_object{pid = Actor} = held_spawn(held, held),
        true = link(Actor),
        {ok, Actor}
    end),
    with_native("{error, not_named}", Fun).

%% A class whose `spawn` starts its actor and then waits for `go`, outside its own module
%% so that a removal can unload that.
with_held_class(Fun) ->
    Class = beamtalk_test_unique:atom("Bt6706Held"),
    Module = beamtalk_test_unique:atom("bt6706_held"),
    beamtalk_test_module:with_module(Module, held_source(Module, Class), fun() ->
        with_actor_class(Class, Module, fun() -> Fun(Class) end)
    end).

held_source(Module, Class) ->
    lists:flatten(
        io_lib:format(
            "-module(~p).\n-export([spawn/0]).\n"
            "spawn() -> 'beamtalk_class_dispatch_caller_tests':held_spawn(~p, ~p).\n",
            [Module, Class, Module]
        )
    ).

held_spawn(Class, Module) ->
    %% Without the class marker, so that a removal's scan does not find it.
    Actor = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    get(bt6706_test) ! {held, self(), Actor},
    receive
        go -> ok
    end,
    #beamtalk_object{class = Class, class_mod = Module, pid = Actor}.

held_start(Class) ->
    Sender = send(Class, spawn, []),
    {Sender, held(Sender)}.

held(Sender) ->
    receive
        {held, Sender, Actor} -> Actor
    after 4000 -> erlang:error({not_held, process_info(Sender, current_stacktrace)})
    end.

%%% ============================================================================
%%% Bounds
%%% ============================================================================

bounds_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"an explicit timeout bounds a spawn", fun spawn_timeout/0},
        {"a named spawn that times out stops its actor", fun named_spawn_timeout/0},
        {"a spawn with an explicit timeout answers and raises as one without", fun() ->
            Pid = beamtalk_class_registry:whereis_class('Counter'),
            #beamtalk_object{pid = Actor} = beamtalk_class_dispatch:class_send(
                Pid, spawn, [], 4000
            ),
            ?assert(is_process_alive(Actor)),
            beamtalk_test_proc:kill_and_wait(Actor),
            ?assertBtError(
                type_error, beamtalk_class_dispatch:class_send(Pid, 'spawnWith:', [notAMap], 4000)
            )
        end},
        {"a run that outlasts its timeout", fun run_timeout/0},
        {"a run whose process is killed", fun run_killed/0}
    ]}.

spawn_timeout() ->
    with_actor_class('Bt6706Slow', beamtalk_slow_spawn_test_helper, fun() ->
        ClassPid = beamtalk_class_registry:whereis_class('Bt6706Slow'),
        ?assertBtError(
            timeout,
            'Bt6706Slow',
            spawn,
            beamtalk_class_dispatch:class_send(ClassPid, spawn, [], 50)
        )
    end).

named_spawn_timeout() ->
    Name = beamtalk_test_unique:atom("caller_spawn"),
    Test = self(),
    with_actor_class('Bt6706Slow', test_init_ack_actor, fun() ->
        ClassPid = beamtalk_class_registry:whereis_class('Bt6706Slow'),
        {Sender, Ref} = spawn_monitor(fun() ->
            Args = [#{mode => slow_initialize, delay => 4000}, Name],
            ?assertBtError(
                timeout,
                'Bt6706Slow',
                'spawnWith:as:',
                beamtalk_class_dispatch:class_send(ClassPid, 'spawnWith:as:', Args, 300)
            ),
            Test ! timed_out
        end),
        ok = beamtalk_test_wait:until(fun() -> is_pid(whereis(Name)) end),
        Actor = monitor(process, Name),
        ?awaitMessage(timed_out),
        %% Killed with the helper it is linked to, long before its `initialize` is over.
        receive
            {'DOWN', Actor, process, _, Reason} -> ?assertEqual(killed, Reason)
        after 2000 -> erlang:error(still_running)
        end,
        ?assertEqual(undefined, whereis(Name)),
        ?awaitMessage({'DOWN', Ref, process, Sender, normal})
    end).

run_timeout() ->
    Test = self(),
    ok = meck:new(beamtalk_test_case, [passthrough]),
    ok = meck:expect(beamtalk_test_case, spawn_test_execution, fun(_, _, _, _, _, From) ->
        spawn(fun() ->
            receive
                finish -> ok
            end,
            gen_server:reply(From, {ok, <<"late">>}),
            Test ! replied
        end)
    end),
    ClassPid = beamtalk_class_registry:whereis_class('BifFallbackTestCase'),
    ?assertBtError(
        timeout,
        'BifFallbackTestCase',
        runAll,
        beamtalk_class_dispatch:class_send(ClassPid, runAll, [], 50)
    ),
    [Runner] = [
        Pid
     || {_, {_, spawn_test_execution, _}, Pid} <- meck:history(beamtalk_test_case)
    ],
    Runner ! finish,
    ?awaitMessage(replied),
    %% The late reply does not reach the sender.
    ?assertEqual({messages, []}, process_info(self(), messages)).

run_killed() ->
    ok = meck:new(beamtalk_test_case, [passthrough]),
    ok = meck:expect(beamtalk_test_case, spawn_test_execution, fun(_, _, _, _, _, _) ->
        spawn(fun() -> exit(kill_me) end)
    end),
    ClassPid = beamtalk_class_registry:whereis_class('BifFallbackTestCase'),
    ?assertBtError(
        test_execution_failed,
        'BifFallbackTestCase',
        'run:',
        beamtalk_class_dispatch:class_send(ClassPid, 'run:', [testPasses])
    ).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

with_actor_class(Class, Module, Fun) ->
    Pid = beamtalk_test_class:start(Class, #{
        superclass => 'Actor', module => Module, class_methods => #{}
    }),
    try
        Fun()
    after
        beamtalk_test_class:stop(Class),
        beamtalk_test_class:stop(Pid)
    end.

class_object(Name) ->
    beamtalk_class_object:new(Name, beamtalk_class_registry:whereis_class(Name)).

class_send(Name, Selector, Args) ->
    beamtalk_class_dispatch:class_send(
        beamtalk_class_registry:whereis_class(Name), Selector, Args
    ).

%% The result of a send made while the class process is suspended.
suspended(Name, Selector, Args) ->
    {value, _Sender, Value} = suspended_in(Name, Selector, Args),
    {value, Value}.

suspended_in(Name, Selector, Args) ->
    ClassPid = beamtalk_class_registry:whereis_class(Name),
    ok = sys:suspend(ClassPid),
    try
        Sender = send(Name, Selector, Args),
        {value, Value} = answer(Sender),
        {value, Sender, Value}
    after
        ok = sys:resume(ClassPid)
    end.

%% Send from a process of its own, so that one that is never answered cannot outlast the test.
send(Name, Selector, Args) ->
    send_to(beamtalk_class_registry:whereis_class(Name), Selector, Args).

send_to(ClassPid, Selector, Args) ->
    Test = self(),
    spawn(fun() ->
        put(bt6706_test, Test),
        Answer =
            try
                {value, beamtalk_class_dispatch:class_send(ClassPid, Selector, Args)}
            catch
                error:Wrapped -> {raised, Wrapped}
            end,
        Test ! {answer, self(), Answer}
    end).

%% What the send answered, or raise what it raised.
answer(Sender) ->
    receive
        {answer, Sender, {value, _} = Answer} -> Answer;
        {answer, Sender, {raised, Wrapped}} -> erlang:error(Wrapped)
    after 4000 ->
        Stack = process_info(Sender, current_stacktrace),
        exit(Sender, kill),
        erlang:error({no_answer, Stack})
    end.
