%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_waiting_caller_reload_tests).

-moduledoc """
BT-6765: a process that waits below a method that only delegates must hold no
frame of the method's class, so loading the class twice does not kill it.

Every method here runs in its caller. The delegate, `Bt6765Gate wait:`, lives in
a class of its own that is never reloaded, and waits in `await/1` until the test
releases it.

BT-7200: a constructor runs in its caller too. Two loads during one end the process that
still runs the code of before the first, and no other: not one that an earlier
constructor of the class left a port with.
""".

-include_lib("eunit/include/eunit.hrl").

%% Called from the compiled `Bt6765Gate` and `Bt7200Maker`.
-export([await/1, port/0]).

-define(PKG, "bt@bt6765_pkg@").

-define(GATE_SOURCE, <<
    "Object subclass: Bt6765Gate\n"
    "\n"
    "  class wait: test => Erlang beamtalk_waiting_caller_reload_tests await: test\n"
>>).

-define(SUPERVISOR_SOURCE, <<
    "Supervisor subclass: Bt6765Sup\n"
    "\n"
    "  children => #()\n"
    "\n"
    "  resultOf: test => Bt6765Gate wait: test\n"
    "\n"
    "  typedResultOf: test :: Object -> Object => Bt6765Gate wait: test\n"
    "\n"
    "  viaSelf: test => self resultOf: test\n"
>>).

-define(VALUE_SOURCE, <<
    "Value subclass: Bt6765Value\n"
    "\n"
    "  resultOf: test => Bt6765Gate wait: test\n"
    "\n"
    "  viaSelf: test => self resultOf: test\n"
    "\n"
    "  class resultOf: test => Bt6765Gate wait: test\n"
    "\n"
    "  class viaSelf: test => self resultOf: test\n"
>>).

-define(NATIVE_SOURCE, <<
    "Object subclass: Bt6765Native native: beamtalk_waiting_caller_reload_tests\n"
    "\n"
    "  class await: test => self delegate\n"
>>).

-define(ACTOR_SOURCE, <<
    "Actor subclass: Bt6765Actor\n"
    "\n"
    "  resultOf: test => Bt6765Gate wait: test\n"
>>).

%% The constructors with an argument go on in the class's own code after the wait.
-define(MAKER_SOURCE(Version), <<
    "Object subclass: Bt7200Maker\n"
    "\n"
    "  class new: test => #((Bt6765Gate wait: test), self version)\n"
    "\n"
    "  class startLink: test => #((Bt6765Gate wait: test), self version)\n"
    "\n"
    "  class startLink => #((Erlang beamtalk_waiting_caller_reload_tests port), self version)\n"
    "\n"
    "  class version => ",
    (integer_to_binary(Version))/binary,
    "\n"
>>).

setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Supervisor'),
    Before = beamtalk_test_class:live_names(),
    _ = install("bt6765_gate", 'Bt6765Gate', ?GATE_SOURCE),
    {Before, #{
        supervisor => install("bt6765_sup", 'Bt6765Sup', ?SUPERVISOR_SOURCE),
        value => install("bt6765_value", 'Bt6765Value', ?VALUE_SOURCE),
        native => install("bt6765_native", 'Bt6765Native', ?NATIVE_SOURCE),
        actor => install("bt6765_actor", 'Bt6765Actor', ?ACTOR_SOURCE)
    }}.

%% The classes, what `beamtalk_xref` knows of them (BT-7480) and their modules, so that
%% nothing outlives this suite.
cleanup({Before, Modules}) ->
    ok = beamtalk_test_class:remove_since(Before),
    beamtalk_test_module:unload(binary_to_atom(<<?PKG, "bt6765_gate">>)),
    maps:foreach(fun(_, {Module, _}) -> beamtalk_test_module:unload(Module) end, Modules).

double_reload_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun({_, Modules}) ->
        [
            {Name, fun() -> survives_two_loads(maps:get(Key, Modules), Receiver, Selector) end}
         || {Name, Key, Receiver, Selector} <- [
                {"supervisor method", supervisor, fun supervisor/1, 'resultOf:'},
                {"typed supervisor method", supervisor, fun supervisor/1, 'typedResultOf:'},
                {"supervisor method through self", supervisor, fun supervisor/1, 'viaSelf:'},
                {"Value method", value, fun value/1, 'resultOf:'},
                {"Value method through self", value, fun value/1, 'viaSelf:'},
                {"class method", value, class_object('Bt6765Value'), 'resultOf:'},
                {"class method through self", value, class_object('Bt6765Value'), 'viaSelf:'},
                {"native: class method", native, class_object('Bt6765Native'), 'await:'}
            ]
        ] ++
            [
                {"caller of an actor", fun() ->
                    actor_caller_holds_no_frame(maps:get(actor, Modules))
                end}
            ]
    end}.

%% `code:load_binary/3` is what a release does, the loader what a dev node does.
constructor_reload_test_() ->
    {setup, fun setup_maker/0, fun cleanup_maker/1, fun({_, Versions}) ->
        [
            {atom_to_list(Selector) ++ " loaded by " ++ By, fun() ->
                ends_only_the_process_in_old_code(Versions, Selector, Load)
            end}
         || Selector <- ['new:', 'startLink:'],
            {By, Load} <- [
                {"the code server", fun load/1}, {"the dev node", fun load_in_dev_node/1}
            ]
        ]
    end}.

setup_maker() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Object'),
    Before = beamtalk_test_class:live_names(),
    _ = install("bt6765_gate", 'Bt6765Gate', ?GATE_SOURCE),
    {Before, [compile("bt7200_maker", ?MAKER_SOURCE(Version)) || Version <- [1, 2, 3]]}.

cleanup_maker({Before, [{Module, _} | _]}) ->
    ok = beamtalk_test_class:remove_since(Before),
    lists:foreach(fun beamtalk_test_module:unload/1, [
        binary_to_atom(<<?PKG, "bt6765_gate">>), Module
    ]).

ends_only_the_process_in_old_code([First, Second, Third], Selector, Load) ->
    ok = load(First),
    Maker = beamtalk_class_object:new('Bt7200Maker'),
    Test = self(),
    {Keeper, KeeperMon} = spawn_monitor(fun() ->
        [Port, 1] = beamtalk_message_dispatch:send(Maker, startLink, []),
        Test ! {port, self(), Port},
        receive
            stop -> ok
        end
    end),
    Port =
        receive
            {port, Keeper, Opened} -> Opened
        end,
    {Making, MakingMon} = start_waiting(Maker, Selector),
    %% The first load ends nobody: the constructor goes on in the code it started with.
    ok = Load(Second),
    ?assert(erlang:check_process_code(Making, element(1, First))),
    ?assert(is_process_alive(Making)),
    ?assertMatch([_, 2], made(Maker, Selector)),
    ok = Load(Third),
    receive
        {'DOWN', MakingMon, process, Making, Reason} -> ?assertEqual(killed, Reason)
    end,
    ?assert(is_process_alive(Keeper)),
    ?assertEqual({connected, Keeper}, erlang:port_info(Port, connected)),
    ?assertMatch([_, 3], made(Maker, Selector)),
    Keeper ! stop,
    receive
        {'DOWN', KeeperMon, process, Keeper, Stopped} -> ?assertEqual(normal, Stopped)
    end,
    %% As with every resource of a class method: the port goes with the process that made it.
    ?assertEqual(undefined, erlang:port_info(Port, connected)).

%% What `Selector` answers when nothing holds it up.
made(Maker, Selector) ->
    {Pid, Mon} = start_waiting(Maker, Selector),
    Pid ! {release, made},
    receive
        {'DOWN', Mon, process, Pid, {answered, Answer}} -> Answer
    end.

load_in_dev_node({Module, Binary}) ->
    {module, Module} = beamtalk_repl_loader_support:load_binary_scoped(
        Module, atom_to_list(Module) ++ ".beam", Binary, [#{name => "Bt7200Maker"}]
    ),
    ok.

port() ->
    {ok, Socket} = gen_udp:open(0),
    Socket.

%% A handle is enough: a supervisor's methods run in the caller, never in it.
supervisor({Module, _}) -> {beamtalk_supervisor, 'Bt6765Sup', Module, self()}.

value({Module, _}) -> Module:new().

class_object(ClassName) ->
    fun(_) ->
        beamtalk_class_object:new(ClassName)
    end.

%% The actor waits in its own method, so it runs the class's code; the process
%% that sent to it does not. One load only: a second would kill the actor.
actor_caller_holds_no_frame({Module, _} = Installed) ->
    Actor = beamtalk_message_dispatch:send(
        (class_object('Bt6765Actor'))(Installed), spawn, []
    ),
    Test = self(),
    {Caller, Mon} = spawn_monitor(fun() ->
        exit({answered, beamtalk_message_dispatch:send(Actor, 'resultOf:', [Test])})
    end),
    ActorPid =
        receive
            {waiting, Pid} -> Pid
        end,
    ok = load(Installed),
    ?assertEqual(true, erlang:check_process_code(ActorPid, Module)),
    ?assertEqual(false, erlang:check_process_code(Caller, Module), frames(Caller)),
    ActorPid ! {release, answer},
    receive
        {'DOWN', Mon, process, Caller, Reason} -> ?assertEqual({answered, answer}, Reason)
    end,
    ok = beamtalk_test_proc:stop(ActorPid).

survives_two_loads({Module, _} = Installed, Receiver, Selector) ->
    {Caller, Mon} = start_waiting(Receiver(Installed), Selector),
    ok = load(Installed),
    ?assertEqual(false, erlang:check_process_code(Caller, Module), frames(Caller)),
    ok = load(Installed),
    Caller ! {release, answer},
    receive
        {'DOWN', Mon, process, Caller, Reason} -> ?assertEqual({answered, answer}, Reason)
    end.

%% A process that sends `Selector` and exits with what it answered. Returns once
%% it waits in `await/1`.
start_waiting(Receiver, Selector) ->
    Test = self(),
    {Caller, Mon} = spawn_monitor(fun() ->
        exit({answered, beamtalk_message_dispatch:send(Receiver, Selector, [Test])})
    end),
    receive
        {waiting, Caller} -> {Caller, Mon};
        {'DOWN', Mon, process, Caller, Reason} -> error({not_waiting, Reason})
    end.

await(Test) ->
    Test ! {waiting, self()},
    receive
        {release, Answer} -> Answer
    end.

frames(Pid) ->
    {current_stacktrace, Frames} = erlang:process_info(Pid, current_stacktrace),
    lists:flatten(io_lib:format("~p", [Frames])).

install(Name, ClassName, Source) ->
    Compiled = compile(Name, Source),
    ok = load(Compiled),
    ok = beamtalk_test_boot:wait_for_class(ClassName, 50),
    Compiled.

compile(Name, Source) ->
    ModuleName = list_to_binary(?PKG ++ Name),
    {ok, Result} = beamtalk_compiler:compile(Source, #{module_name => ModuleName}),
    {ok, Module, Binary} = beamtalk_compiler:compile_core_erlang(maps:get(core_erlang, Result)),
    {Module, Binary}.

%% What a plain Erlang load does: `code:load_binary/3` purges the old code hard,
%% killing the processes that run it.
load({Module, Binary}) ->
    {module, Module} = code:load_binary(Module, atom_to_list(Module) ++ ".beam", Binary),
    ok.
