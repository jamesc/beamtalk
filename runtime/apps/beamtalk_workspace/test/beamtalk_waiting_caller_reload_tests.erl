%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_waiting_caller_reload_tests).

-moduledoc """
BT-6765: a process that waits below a method that only delegates must hold no
frame of the method's class, so loading the class twice does not kill it.

Every method here runs in its caller. The delegate, `Bt6765Gate wait:`, lives in
a class of its own that is never reloaded, and waits in `await/1` until the test
releases it.
""".

-include_lib("eunit/include/eunit.hrl").

%% Called from the compiled `Bt6765Gate`.
-export([await/1]).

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

setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Supervisor'),
    _ = install("bt6765_gate", 'Bt6765Gate', ?GATE_SOURCE),
    #{
        supervisor => install("bt6765_sup", 'Bt6765Sup', ?SUPERVISOR_SOURCE),
        value => install("bt6765_value", 'Bt6765Value', ?VALUE_SOURCE),
        native => install("bt6765_native", 'Bt6765Native', ?NATIVE_SOURCE),
        actor => install("bt6765_actor", 'Bt6765Actor', ?ACTOR_SOURCE)
    }.

%% The classes and their modules, so that nothing outlives this suite.
cleanup(Modules) ->
    lists:foreach(fun beamtalk_test_class:stop/1, [
        'Bt6765Gate', 'Bt6765Sup', 'Bt6765Value', 'Bt6765Native', 'Bt6765Actor'
    ]),
    beamtalk_test_module:unload(binary_to_atom(<<?PKG, "bt6765_gate">>)),
    maps:foreach(fun(_, {Module, _}) -> beamtalk_test_module:unload(Module) end, Modules).

double_reload_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(Modules) ->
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

%% A handle is enough: a supervisor's methods run in the caller, never in it.
supervisor({Module, _}) -> {beamtalk_supervisor, 'Bt6765Sup', Module, self()}.

value({Module, _}) -> Module:new().

class_object(ClassName) ->
    fun(_) ->
        beamtalk_class_object:new(ClassName, beamtalk_class_registry:whereis_class(ClassName))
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
    ModuleName = list_to_binary(?PKG ++ Name),
    {ok, Result} = beamtalk_compiler:compile(Source, #{module_name => ModuleName}),
    {ok, Module, Binary} = beamtalk_compiler:compile_core_erlang(maps:get(core_erlang, Result)),
    ok = load({Module, Binary}),
    ok = beamtalk_test_boot:wait_for_class(ClassName, 50),
    {Module, Binary}.

%% What a plain Erlang load does: `code:load_binary/3` purges the old code hard,
%% killing the processes that run it.
load({Module, Binary}) ->
    {module, Module} = code:load_binary(Module, atom_to_list(Module) ++ ".beam", Binary),
    ok.
