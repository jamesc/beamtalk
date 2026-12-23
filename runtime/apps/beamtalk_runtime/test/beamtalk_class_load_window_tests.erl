%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_load_window_tests).

-moduledoc """
A class is never found before its methods while it loads (BT-6781).

Each test stops the loader at one step of class loading or registration and sends to the
class from another process, as generated code does: `erlang:whereis/1` of the registered
name, then `beamtalk_object_class:class_send/3`. A class process holds its name before
`beamtalk_class_registrar` publishes the class, so such a send can reach a class that is not
there yet. The registrar is what a test stops, by holding one of the
`beamtalk_class_publish` calls it makes. `new` and
`spawn` wait in the sender (ADR 0167 §3, §4), and so does a class method, which runs
there (BT-6714); none may run before the module's code is current, nor hold the load up.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

setup() ->
    beamtalk_test_boot:registry(),
    StopOwners = beamtalk_test_boot:constructor_owners(),
    Registrar = beamtalk_test_boot:ensure_server(beamtalk_class_registrar, [], #{unlink => true}),
    ok = beamtalk_class_shadow_flags:mark_ready(),
    ok = meck:new(beamtalk_class_publish, [passthrough]),
    {StopOwners, Registrar}.

teardown({StopOwners, Registrar}) ->
    %% Every module a test mocked too.
    _ = meck:unload(),
    ok = beamtalk_test_boot:stop_server(Registrar),
    StopOwners().

load_window_start_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {atom_to_list(Sel) ++ " " ++ Title, fun() -> Test(Sel) end}
     || Sel <- [new, spawn, foo],
        {Title, Test} <- [
            {"sent before the row is published does not stall the load", fun start_before_row/1},
            {"sent while the on_load runs on after the start does not stall the load",
                fun start_during_on_load/1},
            {"waits for the module an update gave the class meanwhile",
                fun start_during_load_of_new_module/1},
            {"sent while a deleted module loads again does not stall the load",
                fun start_during_load_of_deleted_module/1},
            {"to a class whose module is not loaded loads it", fun start_loads_module/1}
        ]
    ]}.

load_window_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"a send in a first start, after the row and the pid are published, gets the method",
            fun send_during_first_start/0},
        {"a send in a first start, before the row is published, gets the method",
            fun send_before_row/0},
        {"an unknown selector in a first start is still not understood", fun unknown_selector/0},
        {"an inherited class method in the subclass's first start", fun inherited/0},
        {"a class loaded by on_load, sent to while its load is held", fun send_during_on_load/0},
        {"a class method sent before the row, to a class loaded by on_load, does not stall the load",
            fun no_stall/0},
        {"a class that stays in its first start is reported as loading", fun still_loading/0},
        {"two loads that send to each other's class, one still in its first start",
            fun loads_send_to_each_other/0},
        {"an owner lookup under the class's tag lock does not wait for a start that needs it",
            fun no_wait_under_tag_lock/0},
        {"a class being removed is not waited for", fun no_wait_for_a_removal/0},
        {"spawn during a reload does not wait for the class process", fun spawn_during_reload/0},
        {"spawn of a class whose module does not load raises, and does not wait",
            fun spawn_module_never_loads/0},
        {"new during a reload does not stall the load", fun new_during_reload/0},
        {"new to a class whose superclass is loading", fun new_with_superclass_loading/0},
        {"the caller's timeout bounds the wait for a loading class", fun caller_timeout/0},
        {"a slow class whose module does not exist is not called loading", fun missing_module/0},
        {"a reload that adds an override: the inherited method answers until the code is current",
            fun reload_adds_override/0}
    ]}.

%%% ============================================================================
%%% Tests
%%% ============================================================================

send_during_first_start() ->
    Name = beamtalk_test_unique:atom("BT6781First"),
    hold_at(register_xref, 2, Name),
    Definer = define(Name, info(none, #{foo => fun(_Self) -> foo end})),
    Registrar = held(),
    Class = class_pid(Name),
    ?assert(beamtalk_class_metadata:is_published(Name)),
    ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(Class)),
    %% The class is there, so the send does not wait for the rest of the definition.
    ?assertEqual({value, foo}, answer(send(Name, foo))),
    Registrar ! release,
    ?assertEqual({ok, Class}, answer(Definer)),
    ?assertEqual({value, foo}, answer(send(Name, foo))),
    beamtalk_test_class:stop(Name).

send_before_row() ->
    Name = beamtalk_test_unique:atom("BT6781NoRow"),
    hold_at(publish_class, 5, Name),
    Definer = define(Name, info(none, #{foo => fun(_Self) -> foo end})),
    Registrar = held(),
    Class = class_pid(Name),
    ?assertNot(beamtalk_class_metadata:is_published(Name)),
    Sender = send(Name, foo),
    settled(Sender),
    Registrar ! release,
    ?assertEqual({ok, Class}, answer(Definer)),
    ?assertEqual({value, foo}, answer(Sender)),
    beamtalk_test_class:stop(Name).

unknown_selector() ->
    Name = beamtalk_test_unique:atom("BT6781Unknown"),
    hold_at(register_xref, 2, Name),
    Definer = define(Name, info(none, #{})),
    Registrar = held(),
    Class = class_pid(Name),
    Sender = run(fun() ->
        ?assertBtError(does_not_understand, class_send(Name, 'bt6781Unknown')),
        not_understood
    end),
    settled(Sender),
    Registrar ! release,
    ?assertEqual({ok, Class}, answer(Definer)),
    ?assertEqual({value, not_understood}, answer(Sender)),
    beamtalk_test_class:stop(Name).

inherited() ->
    Base = beamtalk_test_unique:atom("BT6781Base"),
    Name = beamtalk_test_unique:atom("BT6781Sub"),
    {ok, _} = beamtalk_class_registrar:register(
        Base, info(none, #{foo => fun(_Self) -> base_foo end})
    ),
    hold_at(register_xref, 2, Name),
    Definer = define(Name, info(Base, #{})),
    Registrar = held(),
    Class = class_pid(Name),
    Sender = send(Name, foo),
    settled(Sender),
    Registrar ! release,
    ?assertEqual({ok, Class}, answer(Definer)),
    ?assertEqual({value, base_foo}, answer(Sender)),
    beamtalk_test_class:stop(Name),
    beamtalk_test_class:stop(Base).

%% The whole path of a compiled module: `-on_load` registers the class, so a sender that
%% finds it runs the method only once the module's code is current.
send_during_on_load() ->
    Name = beamtalk_test_unique:atom("BT6781OnLoad"),
    Module = beamtalk_test_unique:atom("bt6781_on_load"),
    hold_at(register_xref, 2, Name),
    {Module, Bin} = beamtalk_test_module:compile(class_source(Module, Name, none, [foo])),
    Loader = run(fun() -> beamtalk_test_module:load_binary(Module, Bin) end),
    Registrar = held(),
    Sender = send(Name, foo),
    settled(Sender),
    Registrar ! release,
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual({value, {Module, foo}}, answer(Sender)),
    beamtalk_test_class:stop(Name),
    beamtalk_test_module:unload(Module).

%% A request that reaches the class process while its module's `-on_load` runs must not make
%% that process wait for the module: the `-on_load` waits for the class process in turn.
no_stall() ->
    Name = beamtalk_test_unique:atom("BT6781Stall"),
    Module = beamtalk_test_unique:atom("bt6781_stall"),
    hold_at(publish_class, 5, Name),
    {Module, Bin} = beamtalk_test_module:compile(class_source(Module, Name, none, [foo])),
    Loader = run(fun() -> beamtalk_test_module:load_binary(Module, Bin) end),
    Registrar = held(),
    Sender = send(Name, foo),
    settled(Sender),
    Registrar ! release,
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual({value, {Module, foo}}, answer(Sender)),
    beamtalk_test_class:stop(Name),
    beamtalk_test_module:unload(Module).

%% The wait is bounded, and running out of it does not say "does not understand". Before the
%% row is published only the registered name tells which class it is.
still_loading() ->
    Name = beamtalk_test_unique:atom("BT6781Slow"),
    hold_at(publish_class, 5, Name),
    Definer = define(Name, info(none, #{foo => fun(_Self) -> foo end})),
    Registrar = held(),
    Class = class_pid(Name),
    ?assertBtError(
        timeout, Name, foo, beamtalk_class_dispatch:started_class_name(Class, foo, 10)
    ),
    Registrar ! release,
    ?assertEqual({ok, Class}, answer(Definer)),
    ?assertEqual({ok, Name}, beamtalk_class_dispatch:started_class_name(Class, foo, 10)),
    beamtalk_test_class:stop(Name).

%% Each loader registers its own class and then sends to the other's, as an `-on_load` that
%% uses another class does. Class starts run one at a time under `beamtalk_class_sup`, so
%% `B` starts once `A` has; `A`'s loader sends to `B` while `B` is held in its first start,
%% and `B`'s loader then sends to `A`.
loads_send_to_each_other() ->
    A = beamtalk_test_unique:atom("BT6781MutualA"),
    B = beamtalk_test_unique:atom("BT6781MutualB"),
    hold_at(register_xref, 2, [A, B]),
    Load = fun(Name, Other) ->
        run(fun() ->
            Info = info(none, #{foo => fun(_Self) -> Name end}),
            {ok, _} = beamtalk_class_registrar:register(Name, Info),
            receive
                send -> class_send(Other, foo)
            end
        end)
    end,
    {LoaderA, _} = LoadA = Load(A, B),
    Registrar = held(),
    {LoaderB, _} = LoadB = Load(B, A),
    LoaderB ! send,
    Registrar ! release,
    Registrar = held(),
    LoaderA ! send,
    settled(LoadA),
    Registrar ! release,
    ?assertEqual({value, B}, answer(LoadA)),
    ?assertEqual({value, A}, answer(LoadB)),
    beamtalk_test_class:stop(A),
    beamtalk_test_class:stop(B).

%% `static_call_target/4` looks the owner up under the class's tag lock, which the start
%% takes to publish its row: waiting for the start there would hold both up. The lock is
%% held until the lookup has answered, with the start already waiting for it.
no_wait_under_tag_lock() ->
    Name = beamtalk_test_unique:atom("BT6781Locked"),
    Tag = beamtalk_class_registry:class_object_tag(Name),
    hold_at(publish_class, 5, Name),
    Definer = define(Name, info(none, #{foo => fun(_Self) -> foo end})),
    Registrar = held(),
    Class = class_pid(Name),
    Lookup = run(fun() ->
        beamtalk_class_shadow_flags:with_tag_lock(Tag, fun() ->
            Registrar ! release,
            ok = beamtalk_test_wait:until(fun() -> waits_for_lock(Registrar) end),
            beamtalk_class_dispatch:in_caller_owner(Name, foo)
        end)
    end),
    ?assertEqual({value, decline}, answer(Lookup)),
    ?assertEqual({ok, Class}, answer(Definer)),
    ?assertEqual({value, foo}, answer(send(Name, foo))),
    beamtalk_test_class:stop(Name).

waits_for_lock(Pid) ->
    {current_stacktrace, Stack} = erlang:process_info(Pid, current_stacktrace),
    lists:keymember(beamtalk_fifo_lock, 1, Stack) andalso
        erlang:process_info(Pid, status) =:= {status, waiting}.

no_wait_for_a_removal() ->
    Name = beamtalk_test_unique:atom("BT6781Removed"),
    hold_at(publish_class, 5, Name),
    Definer = define(Name, info(none, #{foo => fun(_Self) -> foo end})),
    Registrar = held(),
    Class = class_pid(Name),
    ok = beamtalk_class_removal:mark(Name),
    ?assertEqual(not_found, beamtalk_class_dispatch:started_class_name(Class, foo, 10)),
    ok = beamtalk_class_removal:unmark(Name),
    Registrar ! release,
    _ = answer(Definer),
    beamtalk_test_class:stop(Name).

%% BT-6804: the module's code is held back until the load has ended. `new`, which runs in
%% the class's constructor owner, and `spawn` wait for that end in the sender.
start_before_row(Sel) ->
    {Name, Module, Bin} = instantiable_class(Sel, "BT6804Row"),
    hold_at(publish_class, 5, Name),
    Loader = run(fun() -> beamtalk_test_module:load_binary(Module, Bin) end),
    Registrar = held(),
    Sender = send(Name, Sel),
    settled(Sender),
    Registrar ! release,
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual(Module, started(answer(Sender))),
    unload(Name, Module).

%% The start has returned and the `-on_load` is still running: the class process answers
%% the load's next call while the send waits, and the send answers once the load has ended.
start_during_on_load(Sel) ->
    {Name, Module, Bin} = instantiable_class(Sel, "BT6804Load"),
    ok = hold_after_start(Name),
    {Loader, OnLoad} = load_held(Module, Bin),
    Class = class_pid(Name),
    Sender = send(Name, Sel),
    settled(Sender),
    ?assertEqual(Name, gen_server:call(Class, class_name, 1000)),
    ?assertMatch({match, _}, re:run(timeout_message(Class, Sel), "is still loading")),
    OnLoad ! release,
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual(Module, started(answer(Sender))),
    ?assertEqual(Module, started(answer(send(Name, Sel)))),
    unload(Name, Module).

start_during_load_of_new_module(Sel) ->
    {Name, Module1, Bin1} = instantiable_class(Sel, "BT6804Swap"),
    Module2 = beamtalk_test_unique:atom("bt6804_module"),
    {Module2, Bin2} = beamtalk_test_module:compile(
        class_source(Module2, Name, superclass(Sel), [foo], published_list(Sel))
    ),
    ok = hold_after_start(Name),
    {Loader1, OnLoad1} = load_held(Module1, Bin1),
    Class = class_pid(Name),
    Sender = send(Name, Sel),
    settled(Sender),
    {Loader2, OnLoad2} = load_held(Module2, Bin2),
    OnLoad1 ! release,
    ?assertEqual({value, ok}, answer(Loader1)),
    %% The class process stays free: it answers before and after another send.
    ?assertEqual(Name, gen_server:call(Class, class_name, 1000)),
    ?assertBtError(timeout, Name, Sel, beamtalk_object_class:class_send(Class, Sel, [], 10)),
    ?assertEqual(Name, gen_server:call(Class, class_name, 1000)),
    OnLoad2 ! release,
    ?assertEqual({value, ok}, answer(Loader2)),
    ?assertEqual(Module2, started(answer(Sender))),
    unload(Name, Module1),
    beamtalk_test_module:unload(Module2).

%% The class outlives its module's code. The load then updates the class, held here before
%% that call, with the send already waiting.
start_during_load_of_deleted_module(Sel) ->
    {Name, Module, Bin} = instantiable_class(Sel, "BT6804Again"),
    ok = beamtalk_test_module:load_binary(Module, Bin),
    beamtalk_test_module:unload(Module),
    Test = self(),
    ok = meck:new(beamtalk_class_registrar, [passthrough]),
    ok = meck:expect(beamtalk_class_registrar, register, fun(N, Info) ->
        N =:= Name andalso hold(Test),
        meck:passthrough([N, Info])
    end),
    Loader = run(fun() -> beamtalk_test_module:load_binary(Module, Bin) end),
    OnLoad = held(),
    Sender = send(Name, Sel),
    settled(Sender),
    OnLoad ! release,
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual(Module, started(answer(Sender))),
    unload(Name, Module).

%% Nobody else is loading it: the send itself brings the module in, whose `-on_load` calls
%% the class process that got the send.
start_loads_module(Sel) ->
    {Name, Module, Bin} = instantiable_class(Sel, "BT6804Lazy"),
    ok = beamtalk_test_module:load_binary(Module, Bin),
    beamtalk_test_module:unload(Module),
    {beamtalk_string, Tmp} = beamtalk_file:'tempDirectory'(),
    Dir = filename:join(binary_to_list(Tmp), "bt6804_" ++ atom_to_list(Module)),
    File = filename:join(Dir, atom_to_list(Module) ++ ".beam"),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, Bin),
    true = code:add_patha(Dir),
    try
        ?assertEqual(Module, started(answer(send(Name, Sel))))
    after
        code:del_path(Dir),
        file:del_dir_r(Dir)
    end,
    unload(Name, Module).

%% The registrar is held inside the update, which does not concern a `spawn`: the module's
%% old code is current until the load ends.
spawn_during_reload() ->
    {Name, Module, Bin} = instantiable_class(spawn, "BT6706Reload"),
    ok = beamtalk_test_module:load_binary(Module, Bin),
    ?assertEqual(Module, started(answer(send(Name, spawn)))),
    hold_at(refresh_xref, 2, Name),
    {Module, Bin2} = beamtalk_test_module:compile(
        class_source(Module, Name, 'Actor', [foo, bar])
    ),
    Loader = run(fun() -> beamtalk_test_module:load_binary(Module, Bin2) end),
    Registrar = held(),
    ?assertEqual(Module, started(answer(send(Name, spawn)))),
    Registrar ! release,
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual(Module, started(answer(send(Name, spawn)))),
    unload(Name, Module).

spawn_module_never_loads() ->
    {Name, Module, Bin} = instantiable_class(spawn, "BT6706Gone"),
    ok = beamtalk_test_module:load_binary(Module, Bin),
    beamtalk_test_module:unload(Module),
    ?assertException(error, _, class_send(Name, spawn)),
    beamtalk_test_class:stop(Name).

new_during_reload() ->
    {Name, Module, Bin} = compiled_class("BT6804Reload", [foo]),
    ok = beamtalk_test_module:load_binary(Module, Bin),
    ?assertEqual({value, {new, Module}}, answer(send(Name, new))),
    hold_at(refresh_xref, 2, Name),
    {Module, Bin2} = beamtalk_test_module:compile(class_source(Module, Name, none, [foo, bar])),
    Loader = run(fun() -> beamtalk_test_module:load_binary(Module, Bin2) end),
    Registrar = held(),
    %% The registrar is held in the update, and the sender waits for the load to end.
    Sender = send(Name, new),
    settled(Sender),
    Registrar ! release,
    ?assertEqual({value, {new, Module}}, answer(Sender)),
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual({value, {new, Module}}, answer(send(Name, new))),
    unload(Name, Module).

new_with_superclass_loading() ->
    {Base, BaseModule, BaseBin} = compiled_class("BT6804Base", [foo]),
    Name = beamtalk_test_unique:atom("BT6804Sub"),
    Module = beamtalk_test_unique:atom("bt6804_sub"),
    {Module, Bin} = beamtalk_test_module:compile(class_source(Module, Name, Base, [bar])),
    ok = hold_after_start(Base),
    {Loader, OnLoad} = load_held(BaseModule, BaseBin),
    ok = beamtalk_test_module:load_binary(Module, Bin),
    Sender = send(Name, new),
    ?assertEqual({value, {new, Module}}, answer(Sender)),
    OnLoad ! release,
    ?assertEqual({value, ok}, answer(Loader)),
    unload(Name, Module),
    unload(Base, BaseModule).

caller_timeout() ->
    Name = beamtalk_test_unique:atom("BT6804Timeout"),
    hold_at(publish_class, 5, Name),
    Definer = define(Name, info(none, #{foo => fun(_Self) -> foo end})),
    Registrar = held(),
    Class = class_pid(Name),
    [
        ?assertBtError(
            timeout, Name, Selector, beamtalk_object_class:class_send(Class, Selector, Args, 10)
        )
     || {Selector, Args} <- [
            {foo, []}, {new, []}, {'new:', [#{}]}, {spawn, []}, {'spawnWith:', [#{}]}
        ]
    ],
    Registrar ! release,
    ?assertEqual({ok, Class}, answer(Definer)),
    beamtalk_test_class:stop(Name).

%% The class names a module there is no code for. It runs the method, which takes long.
missing_module() ->
    Name = beamtalk_test_unique:atom("BT6804Missing"),
    Module = beamtalk_test_unique:atom("bt6804_missing"),
    Test = self(),
    Info = info(none, #{'new:' => fun(_Self, _Arg) -> hold(Test) end}),
    {ok, Class} = answer(define(Name, Info#{module => Module})),
    Sender = run(fun() -> beamtalk_object_class:class_send(Class, 'new:', [1]) end),
    Owner = held(),
    ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(Name)),
    %% Long enough for the search of the code path for the module.
    ?assertMatch({match, _}, re:run(timeout_message(Class, new, 500), "did not finish")),
    Owner ! release,
    ?assertEqual({value, ok}, answer(Sender)),
    beamtalk_test_class:stop(Name).

%% `Sub` inherits `foo`; its reload defines one. The new row is published from the new
%% module's `-on_load`, while `Sub`'s old code is still current. A send in that moment
%% answers the inherited method, as before the reload, not `does_not_understand`.
reload_adds_override() ->
    Base = beamtalk_test_unique:atom("BT6781ReloadBase"),
    Name = beamtalk_test_unique:atom("BT6781ReloadSub"),
    BaseModule = beamtalk_test_unique:atom("bt6781_reload_base"),
    Module = beamtalk_test_unique:atom("bt6781_reload_sub"),
    beamtalk_test_module:load(class_source(BaseModule, Base, none, [foo])),
    beamtalk_test_module:load(class_source(Module, Name, Base, [bar])),
    ?assertEqual({value, {BaseModule, foo}}, answer(send(Name, foo))),
    {Module, Bin} = beamtalk_test_module:compile(class_source(Module, Name, Base, [bar, foo])),
    hold_at(refresh_xref, 2, Name),
    Loader = run(fun() -> beamtalk_test_module:load_binary(Module, Bin) end),
    Registrar = held(),
    ?assertEqual({value, {BaseModule, foo}}, answer(send(Name, foo))),
    Registrar ! release,
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual({value, {Module, foo}}, answer(send(Name, foo))),
    beamtalk_test_class:stop(Name),
    beamtalk_test_class:stop(Base),
    beamtalk_test_module:unload(Module),
    beamtalk_test_module:unload(BaseModule).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

compiled_class(Prefix, Selectors) ->
    compiled_class(Prefix, none, Selectors, published_list(any)).

%% A class that answers `Sel`: `new`, `spawn` or the class method `foo`.
instantiable_class(Sel, Prefix) ->
    compiled_class(Prefix, superclass(Sel), [foo], published_list(Sel)).

superclass(new) -> none;
superclass(foo) -> none;
superclass(spawn) -> 'Actor'.

%% The module that answered a `new`, a `spawn` or a `foo`.
started({value, {new, Module}}) ->
    Module;
started({value, {Module, foo}}) ->
    Module;
started({value, #beamtalk_object{class_mod = Module, pid = Pid}}) ->
    beamtalk_test_proc:kill_and_wait(Pid),
    Module.

compiled_class(Prefix, Superclass, Selectors, List) ->
    Name = beamtalk_test_unique:atom(Prefix),
    Module = beamtalk_test_unique:atom("bt6804_module"),
    {Module, Bin} = beamtalk_test_module:compile(
        class_source(Module, Name, Superclass, Selectors, List)
    ),
    {Name, Module, Bin}.

%% The class that `foo` is sent to publishes no list of process-bound selectors, so the send
%% cannot know that `foo` is not one (BT-6714).
published_list(foo) -> #{};
published_list(_) -> #{process_bound_class_selectors => [new, 'new:', spawn, 'spawnWith:']}.

unload(Name, Module) ->
    beamtalk_test_class:stop(Name),
    beamtalk_test_module:unload(Module).

class_pid(Name) ->
    erlang:whereis(beamtalk_class_registry:registry_name(Name)).

%% Stop each `-on_load` that defines `Name` after the start or update has returned.
hold_after_start(Name) ->
    Test = self(),
    ok = meck:new(beamtalk_class_registrar, [passthrough]),
    ok = meck:expect(beamtalk_class_registrar, register, fun(N, Info) ->
        Result = meck:passthrough([N, Info]),
        N =:= Name andalso hold(Test),
        Result
    end).

load_held(Module, Bin) ->
    Loader = run(fun() -> beamtalk_test_module:load_binary(Module, Bin) end),
    {Loader, held()}.

hold(Test) ->
    Test ! {held, self()},
    %% sleep: bounded, so a failed test does not hold every later class start.
    receive
        release -> ok
    after 4500 -> ok
    end.

%% The message of the timeout error a send with a short timeout raises.
timeout_message(Class, Selector) -> timeout_message(Class, Selector, 10).

timeout_message(Class, Selector, Timeout) ->
    try beamtalk_object_class:class_send(Class, Selector, [], Timeout) of
        Answer -> erlang:error({answered, Answer})
    catch
        error:Wrapped ->
            #beamtalk_error{kind = timeout, message = Message} = maps:get(error, Wrapped),
            {beamtalk_string, Text} = Message,
            Text
    end.

%% Stop the registrar where it calls `beamtalk_class_publish:Fun` for each of `Names`,
%% once, until it is told `release`.
hold_at(Fun, Arity, Name) when is_atom(Name) ->
    hold_at(Fun, Arity, [Name]);
hold_at(Fun, Arity, Names) ->
    Test = self(),
    Once = atomics:new(length(Names), []),
    Hold = fun(Args) ->
        [
            begin
                hold(Test)
            end
         || {I, Name} <- lists:enumerate(Names),
            lists:any(fun(Arg) -> named(Arg, Name) end, Args),
            atomics:compare_exchange(Once, I, 0, 1) =:= ok
        ],
        meck:passthrough(Args)
    end,
    ok = meck:expect(
        beamtalk_class_publish,
        Fun,
        case Arity of
            2 -> fun(A, B) -> Hold([A, B]) end;
            5 -> fun(A, B, C, D, E) -> Hold([A, B, C, D, E]) end
        end
    ).

named(Name, Name) -> true;
named(#{name := Name}, Name) -> true;
named(_, _) -> false.

held() ->
    receive
        {held, Pid} -> Pid
    after 5000 -> erlang:error(loader_not_held)
    end.

info(Superclass, ClassMethods) ->
    #{
        superclass => Superclass,
        instance_methods => #{},
        class_methods => maps:map(fun(_, F) -> #{block => F, arity => 1} end, ClassMethods)
    }.

define(Name, Info) ->
    run_raw(fun() -> beamtalk_class_registrar:register(Name, Info) end).

%% What generated code does for `Name selector`.
send(Name, Selector) ->
    run(fun() -> class_send(Name, Selector) end).

class_send(Name, Selector) ->
    beamtalk_object_class:class_send(class_pid(Name), Selector, []).

run(Fun) ->
    run_raw(fun() -> {value, Fun()} end).

run_raw(Fun) -> spawn_monitor(fun() -> exit({answer, Fun()}) end).

answer({Pid, Ref}) ->
    receive
        {'DOWN', Ref, process, Pid, {answer, Answer}} -> Answer;
        {'DOWN', Ref, process, Pid, Reason} -> {down, Reason}
    after 4000 -> erlang:error({no_answer, erlang:process_info(Pid, current_stacktrace)})
    end.

%% The sender has answered, or waits for the class.
settled({Pid, _Ref}) ->
    ok = beamtalk_test_wait:until(fun() ->
        case erlang:process_info(Pid, status) of
            undefined -> true;
            {status, Status} -> Status =:= waiting
        end
    end).

%% A module shaped like a compiled class module: `-on_load` registers the class, and
%% `class_<sel>/1` answers `{Module, Sel}`. `spawn/0` starts a process that only waits.
class_source(Module, Name, Superclass, Selectors) ->
    class_source(Module, Name, Superclass, Selectors, published_list(any)).

class_source(Module, Name, Superclass, Selectors, List) ->
    lists:flatten([
        io_lib:format("-module(~p).\n-on_load(register_class/0).\n", [Module]),
        "-export([new/0, spawn/0, register_class/0, '$handle_undefined_function'/2]).\n",
        [io_lib:format("-export([class_~p/1]).\n", [S]) || S <- Selectors],
        "'$handle_undefined_function'(F, A) ->\n",
        io_lib:format(
            "    beamtalk_class_dispatch:undefined_class_function(~p, ~p, F, A).\n", [Module, Name]
        ),
        io_lib:format("new() -> {new, ~p}.\n", [Module]),
        io_lib:format(
            "spawn() -> {beamtalk_object, ~p, ~p, spawn(erlang, hibernate, [m, f, []])}.\n",
            [Name, Module]
        ),
        [io_lib:format("class_~p(_Self) -> {~p, ~p}.\n", [S, Module, S]) || S <- Selectors],
        io_lib:format(
            "register_class() ->\n"
            "    {ok, _} = beamtalk_class_registrar:register(~p, ~p),\n"
            "    ok.\n",
            [Name, compiled_info(Module, Superclass, Selectors, List)]
        )
    ]).

compiled_info(Module, Superclass, Selectors, List) ->
    #{
        superclass => Superclass,
        module => Module,
        instance_methods => #{},
        class_methods => #{},
        meta => List#{
            superclass =>
                case Superclass of
                    none -> nil;
                    _ -> Superclass
                end,
            module_abi => beamtalk_module_abi:abi(),
            class_method_info => maps:from_keys(Selectors, #{arity => 0})
        }
    }.
