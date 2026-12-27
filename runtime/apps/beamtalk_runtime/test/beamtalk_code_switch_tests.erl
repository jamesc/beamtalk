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
                {"a purge of beamtalk_code_switch during a load", fun purged_watcher/1}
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

%% The module looks as it did before the load when the watcher first looks (it is suspended until
%% then), and the caches still resume, well before the 5 s that they once stayed paused.
unloaded_at_once(#{module := Mod} = Fixture) ->
    hidden_switch(Fixture, fun() -> beamtalk_test_module:unload(Mod) end).

same_code(#{module := Mod} = Fixture) ->
    ok = finish(hold(fun load_file/1, Fixture, [added], ok)),
    caches_again(),
    hidden_switch(Fixture, fun() -> code:purge(Mod) end).

hidden_switch(Fixture, Hide) ->
    Held = hold(fun load_file/1, Fixture, [added], ok),
    Watcher = watcher(Held),
    true = erlang:suspend_process(Watcher),
    ok = finish(Held),
    _ = Hide(),
    ?assert(beamtalk_class_derived_cache:is_paused()),
    true = erlang:resume_process(Watcher),
    ok = beamtalk_test_wait:dead(Watcher, 2000),
    ?assertNot(beamtalk_class_derived_cache:is_paused()),
    caches_again().

%% As a release upgrade that replaces the runtime does. The caches stay paused for the load,
%% and resume after it.
purged_watcher(Fixture) ->
    Held = hold(fun load_file/1, Fixture, [added], ok),
    Watcher = watcher(Held),
    _ = code:purge(beamtalk_code_switch),
    {module, _} = code:load_file(beamtalk_code_switch),
    ?assertNot(code:purge(beamtalk_code_switch)),
    ?assert(is_process_alive(Watcher)),
    ?assert(beamtalk_class_derived_cache:is_paused()),
    ok = finish(Held),
    caches_again().

%% The process that waits for the end of this `-on_load`, beside the code server.
watcher({_Loader, OnLoad}) ->
    {monitored_by, Pids} = process_info(OnLoad, monitored_by),
    [Watcher] = Pids -- [whereis(code_server)],
    %% The watcher goes by this to know when the code server has heard of the end.
    {monitors, Monitored} = process_info(whereis(code_server), monitors),
    ?assert(lists:member({process, OnLoad}, Monitored)),
    ok = beamtalk_test_wait:idle(Watcher),
    Watcher.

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
