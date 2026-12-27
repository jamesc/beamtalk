%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_code_switch_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
A class module registers from its `-on_load`, while the code it replaces is still
current. No answer derived from that code may stay cached once the new code is
current, whoever loads it: here `code:load_file/1` and the instructions of a release
upgrade, neither of which knows about the caches (BT-6956).

Each `-on_load` here waits after it has registered, so the test can ask in between.
The class's row lists no selectors, so its module's `has_method/1` decides, as for a
method that is not in the row.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include("beamtalk_class_derived_cache.hrl").

-define(OLD_PAUSES, {beamtalk_class_derived_cache, pauses}).

code_switch_test_() ->
    {setup, fun() -> {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime) end, fun(_) -> ok end,
        [
            {Name, fun() -> registered(fun() -> with_class(Fun) end) end}
         || {Name, Fun} <- [
                {"code:load_file/1", fun(F) -> replaced(fun load_file/1, F) end},
                {"a release upgrade", fun(F) -> replaced(fun release_upgrade/1, F) end},
                {"a first load", fun first_load/1},
                {"a load that fails keeps the old code's answers", fun failed_load/1},
                {"two loads at once", fun two_loads/1},
                {"a generation that shows during a load", fun generation_shows/1},
                {"a load that defines another module's class", fun other_module/1},
                {"a module unloaded at once", fun unloaded_at_once/1},
                {"the same code loaded again and purged at once", fun same_code/1},
                {"the process that ends the pause is killed", fun killed_settler/1},
                {"it is killed just before the caches work again", fun killed_last/1},
                {"the module that ends the pause is purged", fun purged_settler/1},
                {"a load of another module that goes on", fun unrelated_load/1},
                {"a code server that is late", fun late_code_server/1},
                {"an upgrade from version 0.11 during a load", fun upgraded/1}
            ]
        ]}.

%% The name an `-on_load` reaches the test by.
registered(Fun) ->
    true = register(?MODULE, self()),
    try
        Fun()
    after
        unregister(?MODULE)
    end.

replaced(Load, Fixture) ->
    ok = finish(hold(Load, Fixture, [removed], ok)),
    ?assertEqual({true, 1}, ask(Fixture, removed)),
    ?assertEqual({false, not_understood}, ask(Fixture, added)),
    Held = hold(Load, Fixture, [added], ok),
    ?assertEqual({true, 1}, ask(Fixture, removed)),
    ?assertEqual({false, not_understood}, ask(Fixture, added)),
    ok = finish(Held),
    ?assertEqual({false, not_understood}, ask(Fixture, removed)),
    ?assertEqual({true, 1}, ask(Fixture, added)),
    caches_again().

%% Before the first version is current the class has a row and no code.
first_load(Fixture) ->
    Held = hold(fun load_file/1, Fixture, [added], ok),
    ?assertNot(conforms(Fixture, added)),
    ok = finish(Held),
    ?assertEqual({true, 1}, ask(Fixture, added)),
    caches_again().

failed_load(Fixture) ->
    ok = finish(hold(fun load_file/1, Fixture, [removed], ok)),
    Held = hold(fun load_file/1, Fixture, [added], refused),
    ?assertEqual({true, 1}, ask(Fixture, removed)),
    ?assertMatch({error, _}, finish(Held)),
    ?assertEqual({true, 1}, ask(Fixture, removed)),
    caches_again().

%% The first load to finish does not end the wait for the other.
two_loads(Fixture) ->
    with_class(fun(Other) ->
        ok = finish(hold(fun load_file/1, Fixture, [removed], ok)),
        Held = hold(fun load_file/1, Fixture, [added], ok),
        ok = finish(hold(fun load_file/1, Other, [added], ok)),
        ?assertEqual({true, 1}, ask(Other, added)),
        ?assertEqual({true, 1}, ask(Fixture, removed)),
        ok = finish(Held),
        ?assertEqual({false, not_understood}, ask(Fixture, removed)),
        caches_again()
    end).

%% A writer that found no pause can put its generation after one has begun; it takes it back
%% soon after. The conformance cache has a generation of its own, so that is no sign to store.
generation_shows(Fixture) ->
    ok = finish(hold(fun load_file/1, Fixture, [removed], ok)),
    Held = hold(fun load_file/1, Fixture, [added], ok),
    persistent_term:put(?DERIVED_CACHE_GENERATION_KEY, beamtalk_test_unique:id()),
    ?assert(conforms(Fixture, removed)),
    ok = finish(Held),
    ?assertNot(conforms(Fixture, removed)),
    ?assert(conforms(Fixture, added)),
    caches_again().

%% A protocol's module registers a class of `beamtalk_protocol_object`, which is not loaded
%% then, so there is no switch to wait for.
other_module(#{class := Class, module := Mod}) ->
    {Mod, Bin} = beamtalk_test_module:compile(
        io_lib:format(
            "-module(~p).\n"
            "-on_load(on_load/0).\n"
            "-export([on_load/0]).\n"
            "on_load() ->\n"
            "    {ok, _} = beamtalk_class_registrar:register(~p, #{\n"
            "        module => beamtalk_protocol_object, superclass => none,\n"
            "        instance_methods => #{}, class_methods => #{}}),\n"
            "    ok.\n",
            [Mod, Class]
        )
    ),
    {module, Mod} = code:load_binary(Mod, "", Bin),
    ?assertNot(beamtalk_class_derived_cache:is_paused()).

%% The module looks as it did before the load when the settler (the process that ends the pause)
%% first looks: it is suspended until then. The caches still resume at once.
unloaded_at_once(#{module := Mod} = Fixture) ->
    hidden_switch(Fixture, fun() -> beamtalk_test_module:unload(Mod) end).

same_code(#{module := Mod} = Fixture) ->
    ok = finish(hold(fun load_file/1, Fixture, [added], ok)),
    caches_again(),
    hidden_switch(Fixture, fun() -> code:purge(Mod) end).

hidden_switch(Fixture, Hide) ->
    Held = hold(fun load_file/1, Fixture, [added], ok),
    Settler = settler(Held),
    true = erlang:suspend_process(Settler),
    ok = finish(Held),
    _ = Hide(),
    ?assert(beamtalk_class_derived_cache:is_paused()),
    true = erlang:resume_process(Settler),
    ok = beamtalk_test_wait:dead(Settler, 2000),
    ?assertNot(beamtalk_class_derived_cache:is_paused()),
    caches_again().

%% Whenever it is killed, the caches stay paused for the load, and resume after it.
killed_settler(Fixture) ->
    ends_without_settler(Fixture, fun(Settler) -> exit(Settler, kill) end),
    Held = hold(fun load_file/1, Fixture, [removed], ok),
    Settler = settler(Held),
    true = erlang:suspend_process(Settler),
    ok = finish(Held),
    exit(Settler, kill),
    ok = beamtalk_test_wait:dead(Settler),
    ?assert(beamtalk_class_derived_cache:is_paused()),
    caches_again().

%% The state it leaves then: no load is under way, and there is no generation.
killed_last(_Fixture) ->
    caches_again(),
    persistent_term:put(?DERIVED_CACHE_GENERATION_KEY, undefined),
    ?assertNot(beamtalk_class_derived_cache:is_paused()),
    caches_again().

%% Its `-on_load` defines no class, and does not keep the caches paused after a class load.
unrelated_load(#{module := ClassMod} = Fixture) ->
    Mod = beamtalk_test_unique:atom("code_switch_unrelated"),
    {Mod, Bin} = beamtalk_test_module:compile(
        io_lib:format(
            "-module(~p).\n"
            "-on_load(on_load/0).\n"
            "-export([on_load/0]).\n"
            "on_load() -> ~p ! {held, ~p, self()}, receive go -> ok end.\n",
            [Mod, ?MODULE, Mod]
        )
    ),
    Loader = spawn_monitor(fun() -> exit({loaded, code:load_binary(Mod, "", Bin)}) end),
    OnLoad =
        receive
            {held, Mod, Pid} -> Pid
        after 4000 -> error(not_held)
        end,
    ok = finish(hold(fun load_file/1, Fixture, [added], ok)),
    caches_again(),
    ?assert(is_process_alive(OnLoad)),
    ?assert(erlang:module_loaded(ClassMod)),
    ok = finish({Loader, OnLoad}),
    beamtalk_test_module:unload(Mod).

%% As a release upgrade that replaces the runtime does.
purged_settler(Fixture) ->
    ends_without_settler(Fixture, fun(_) ->
        _ = code:purge(beamtalk_class_derived_cache),
        {module, _} = code:load_file(beamtalk_class_derived_cache),
        ?assert(code:purge(beamtalk_class_derived_cache))
    end).

ends_without_settler(Fixture, End) ->
    ok = finish(hold(fun load_file/1, Fixture, [removed], ok)),
    caches_again(),
    Held = hold(fun load_file/1, Fixture, [added], ok),
    Settler = settler(Held),
    _ = End(Settler),
    ok = beamtalk_test_wait:dead(Settler),
    ?assertEqual({true, 1}, ask(Fixture, removed)),
    ?assert(beamtalk_class_derived_cache:is_paused()),
    ok = finish(Held),
    ?assertEqual({false, not_understood}, ask(Fixture, removed)),
    ?assertEqual({true, 1}, ask(Fixture, added)),
    caches_again().

%% The `-on_load` has ended, and the switch is still to come: the old code answers.
late_code_server(Fixture) ->
    ok = finish(hold(fun load_file/1, Fixture, [removed], ok)),
    {_, OnLoad} = Held = hold(fun load_file/1, Fixture, [added], ok),
    Settler = settler(Held),
    ?assertEqual({true, 1}, ask(Fixture, removed)),
    CodeServer = whereis(code_server),
    true = erlang:suspend_process(CodeServer),
    try
        OnLoad ! go,
        ok = beamtalk_test_wait:dead(OnLoad),
        ok = beamtalk_test_wait:idle(Settler),
        ?assert(beamtalk_class_derived_cache:is_paused()),
        ?assertEqual({true, 1}, ask(Fixture, removed))
    after
        erlang:resume_process(CodeServer)
    end,
    ok = finish(Held),
    ?assertEqual({false, not_understood}, ask(Fixture, removed)),
    ?assertEqual({true, 1}, ask(Fixture, added)),
    caches_again().

%% Versions up to 0.11 counted the pauses under another key, and its process that would have ended this
%% one was killed by the purge.
upgraded(Fixture) ->
    ok = finish(hold(fun load_file/1, Fixture, [removed], ok)),
    caches_again(),
    Held = hold(fun load_file/1, Fixture, [added], ok),
    Settler = settler(Held),
    Pauses = atomics:new(1, [{signed, true}]),
    ok = atomics:put(Pauses, 1, 1),
    exit(Settler, kill),
    ok = beamtalk_test_wait:dead(Settler),
    try
        persistent_term:put(?OLD_PAUSES, Pauses),
        true = persistent_term:erase({beamtalk_class_derived_cache, loads}),
        ?assert(beamtalk_class_derived_cache:is_paused()),
        ?assertEqual({true, 1}, ask(Fixture, removed)),
        ?assert(beamtalk_class_derived_cache:is_paused()),
        ok = finish(Held),
        ?assertEqual({false, not_understood}, ask(Fixture, removed)),
        ?assertEqual({true, 1}, ask(Fixture, added)),
        caches_again()
    after
        persistent_term:erase(?OLD_PAUSES)
    end.

%% The process that ends the pause of this load, once it waits for the `-on_load`.
settler({_Loader, OnLoad}) ->
    %% The settler goes by this to know when the code server has heard of the end.
    {monitors, Monitored} = process_info(whereis(code_server), monitors),
    ?assert(lists:member({process, OnLoad}, Monitored)),
    beamtalk_test_wait:value(
        fun() ->
            {monitored_by, Pids} = process_info(OnLoad, monitored_by),
            case Pids -- [whereis(code_server)] of
                [Settler] -> {ok, Settler};
                Other -> Other
            end
        end,
        2000
    ).

%% Answers are cached again soon after a load.
caches_again() ->
    Key = {?MODULE, make_ref()},
    ok = beamtalk_test_wait:until(fun() ->
        _ = beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, first} end),
        beamtalk_class_derived_cache:fetch(Key, fun() -> {nocache, second} end) =:= first
    end).

%%====================================================================
%% Asking
%%====================================================================

%% Whether the class conforms to a protocol that requires `Selector`, and what a send
%% of it answers.
ask(#{class := Class} = Fixture, Selector) ->
    Sent =
        case beamtalk_dispatch:lookup(Selector, [], #{}, #{}, Class) of
            {reply, Answer, _} -> Answer;
            {error, #beamtalk_error{kind = does_not_understand}} -> not_understood;
            {error, Other} -> Other
        end,
    {conforms(Fixture, Selector), Sent}.

conforms(#{class := Class, protocols := Protocols}, Selector) ->
    beamtalk_protocol_registry:conforms_to(Class, maps:get(Selector, Protocols)).

%%====================================================================
%% Loading
%%====================================================================

load_file(#{module := Mod}) ->
    _ = code:purge(Mod),
    code:load_file(Mod).

%% The instructions `systools` makes of an appup's `{load_module, Mod}`.
release_upgrade(#{dir := Dir, module := Mod}) ->
    Script = [
        {load_object_code, {code_switch, "2", [Mod]}},
        point_of_no_return,
        {load, {Mod, brutal_purge, brutal_purge}}
    ],
    case release_handler_1:eval_script(Script, [], [{code_switch, "2", Dir}], [], []) of
        {ok, _} -> {module, Mod};
        Other -> Other
    end.

%% Load a version that has `Selectors`, and stop in its `-on_load`.
hold(Load, #{class := Class, module := Mod, dir := Dir} = Fixture, Selectors, Answer) ->
    Mod = beamtalk_test_module:write_beam(
        filename:join(Dir, "ebin"),
        io_lib:format(
            "-module(~p).\n"
            "-on_load(register_class/0).\n"
            "-export([register_class/0, has_method/1, dispatch/4]).\n"
            "has_method(Selector) -> lists:member(Selector, ~p).\n"
            "dispatch(Selector, _, _, State) ->\n"
            "    true = has_method(Selector),\n"
            "    {reply, 1, State}.\n"
            "register_class() ->\n"
            "    {ok, _} = beamtalk_class_registrar:register(~p, #{module => ~p,\n"
            "        superclass => none, instance_methods => #{}, class_methods => #{}}),\n"
            "    ~p ! {held, ~p, self()},\n"
            "    receive go -> ~p end.\n",
            [Mod, Selectors, Class, Mod, ?MODULE, Mod, Answer]
        )
    ),
    Loader = spawn_monitor(fun() -> exit({loaded, Load(Fixture)}) end),
    receive
        {held, Mod, OnLoad} -> {Loader, OnLoad};
        {'DOWN', _, process, _, Reason} -> error(Reason)
    after 4000 -> error(not_held)
    end.

finish({{Pid, Ref}, OnLoad}) ->
    OnLoad ! go,
    receive
        {'DOWN', Ref, process, Pid, {loaded, {module, _}}} -> ok;
        {'DOWN', Ref, process, Pid, {loaded, Failed}} -> Failed
    after 4000 -> error(not_loaded)
    end.

with_class(Fun) ->
    Class = beamtalk_test_unique:atom("CodeSwitch"),
    Mod = beamtalk_test_unique:atom("code_switch"),
    Dir = beamtalk_test_fs:tmp_dir("code_switch"),
    Ebin = filename:join(Dir, "ebin"),
    ok = filelib:ensure_path(Ebin),
    true = code:add_patha(Ebin),
    Protocols = #{S => beamtalk_test_unique:atom("CodeSwitchProtocol") || S <- [removed, added]},
    maps:foreach(
        fun(Selector, Protocol) ->
            ok = beamtalk_protocol_registry:register_protocol(#{
                name => Protocol,
                required_methods => [#{selector => Selector, arity => 0}],
                type_params => []
            })
        end,
        Protocols
    ),
    try
        Fun(#{class => Class, module => Mod, dir => Dir, protocols => Protocols})
    after
        _ = beamtalk_runtime_api:remove_class_from_system(Class),
        beamtalk_test_module:unload(Mod),
        maps:foreach(fun(_, P) -> beamtalk_protocol_registry:unregister_protocol(P) end, Protocols),
        _ = code:del_path(Ebin),
        beamtalk_test_fs:rm_rf(Dir)
    end.
