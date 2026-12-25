%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The guard of a class answers `false` exactly until the class changes (BT-7120).
`beamtalk_superclass_module_tests` checks what is written for each kind of change.
""".

-include_lib("eunit/include/eunit.hrl").

-define(CLASS, 'ClassGuardFx').
-define(OTHER, 'ClassGuardFxOther').
-define(MOD, 'bt@class_guard_fx').

guard_test_() ->
    {foreach,
        fun() ->
            forget(),
            ok = beamtalk_class_guard:set([{?CLASS, unchanged}, {?OTHER, unchanged}])
        end,
        fun(_) -> forget() end, [
            {"a class that stays in its module changes nothing", fun stays/0},
            {"a class that moves changes its own guard", fun moves/0},
            {"a class that nobody relies on gets no guard", fun nobody_relies_on_it/0},
            {"the guard changes before the key can be seen", fun changed_before_the_key/0},
            {"many changes at once load one version", fun concurrent_changes/0},
            {"a second change loads nothing", fun second_change/0},
            {"nothing puts the first version back", fun no_way_back/0},
            {"all classes at once", fun all_at_once/0},
            {"names of any length", fun names/0}
        ]}.

forget() ->
    _ = [
        persistent_term:erase(beamtalk_superclass_module:key(Class))
     || Class <- [?CLASS, ?OTHER]
    ],
    beamtalk_test_class_guard:forget([?CLASS, ?OTHER]).

%% The bootstrap stubs give way to the modules of the standard library at each start. That is no
%% move, and no other class changes either.
starting_the_standard_library_changes_nothing_test_() ->
    {setup,
        fun() ->
            {ok, Peer, _Node} = peer:start_link(#{
                connection => standard_io, args => ["-pa" | code:get_path()]
            }),
            {ok, _} = peer:call(Peer, application, ensure_all_started, [beamtalk_stdlib], 60000),
            Peer
        end,
        fun peer:stop/1, fun(Peer) ->
            Loaded = [
                atom_to_list(Module)
             || {Module, _} <- peer:call(Peer, code, all_loaded, [])
            ],
            Guards = [Name || "bt_class_guard@" ++ _ = Name <- Loaded],
            [
                ?_assertEqual(
                    {ok, 'bt@stdlib@class_builder'},
                    peer:call(Peer, beamtalk_class_metadata, lookup_module, ['ClassBuilder'])
                ),
                ?_assertNotEqual([], Guards),
                ?_assertEqual(
                    [],
                    [Name || Name <- Guards, peer:call(Peer, list_to_atom(Name), changed, [])]
                )
            ]
        end}.

changed(Class) -> beamtalk_class_guard:has_changed(Class).

stays() ->
    ok = beamtalk_superclass_module:note_publish(?CLASS, undefined, ?MOD),
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?MOD, ?MOD),
    ?assertEqual({false, false}, {changed(?CLASS), changed(?OTHER)}).

moves() ->
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?MOD, 'bt@class_guard_fx__2'),
    ?assertEqual({true, false}, {changed(?CLASS), changed(?OTHER)}),
    %% Back in its module: the key says so, and the guard stays as it is.
    ok = beamtalk_superclass_module:note_publish(?CLASS, 'bt@class_guard_fx__2', ?MOD),
    ?assert(changed(?CLASS)).

%% Or each class that `ClassBuilder` makes would leave a module behind. Code that relies on the class
%% later finds out that it moved.
nobody_relies_on_it() ->
    ok = beamtalk_test_class_guard:forget([?CLASS]),
    ok = beamtalk_superclass_module:note_gone(?CLASS, removed),
    ?assertEqual(none, changed(?CLASS)),
    ok = beamtalk_class_assumptions:record([{module, ?CLASS}, {module, ?OTHER}]),
    ?assertEqual({true, false}, {changed(?CLASS), changed(?OTHER)}).

%% A reader that sees the key also sees the guard changed.
changed_before_the_key() ->
    Key = beamtalk_superclass_module:key(?CLASS),
    Self = self(),
    Reader = spawn_link(fun() ->
        Self ! {self(), ready},
        Self ! {self(), wait_for_key(Key)}
    end),
    receive
        {Reader, ready} -> ok
    end,
    ok = beamtalk_superclass_module:note_gone(?CLASS, removed),
    receive
        {Reader, Changed} -> ?assert(Changed)
    end.

wait_for_key(Key) ->
    case persistent_term:get(Key, undefined) of
        undefined -> wait_for_key(Key);
        _ -> changed(?CLASS)
    end.

concurrent_changes() ->
    Guard = beamtalk_class_guard:name(?CLASS),
    First = Guard:module_info(md5),
    Writers = [
        spawn_monitor(fun() -> beamtalk_class_guard:change(?CLASS, test) end)
     || _ <- lists:seq(1, 20)
    ],
    [
        receive
            {'DOWN', Ref, process, Pid, Why} -> ?assertEqual(normal, Why)
        end
     || {Pid, Ref} <- Writers
    ],
    ?assert(changed(?CLASS)),
    ?assertNotEqual(First, Guard:module_info(md5)),
    %% The first version is the old code still: a second load would have purged it.
    ?assert(erlang:check_old_code(Guard)).

%% A process that the scheduler stopped in the guard is not killed, however often the class changes.
second_change() ->
    Guard = beamtalk_class_guard:name(?CLASS),
    Caller = suspended_in(Guard),
    try
        ok = beamtalk_class_guard:change(?CLASS, first),
        ?assertNot(code:soft_purge(Guard)),
        ok = beamtalk_class_guard:change(?CLASS, second),
        ok = beamtalk_class_guard:set([{?CLASS, {changed, third}}, {?CLASS, unchanged}]),
        ok = beamtalk_class_guard:change_all(fourth),
        ?assert(changed(?CLASS)),
        ?assert(erlang:check_process_code(Caller, Guard)),
        ?assert(is_process_alive(Caller))
    after
        exit(Caller, kill)
    end.

suspended_in(Guard) ->
    Caller = spawn(fun() -> ask_forever(Guard) end),
    suspended_in(Guard, Caller).

suspended_in(Guard, Caller) ->
    true = erlang:suspend_process(Caller),
    case erlang:check_process_code(Caller, Guard) orelse current(Caller) =:= Guard of
        true ->
            Caller;
        false ->
            true = erlang:resume_process(Caller),
            suspended_in(Guard, Caller)
    end.

current(Pid) ->
    {current_function, {Module, _, _}} = erlang:process_info(Pid, current_function),
    Module.

%% Three calls in a round: the scheduler stops a process after an even number of them, so with two it
%% could stop at the other call each time.
ask_forever(Guard) ->
    Guard:changed(),
    Guard:changed(),
    ask_forever(Guard).

no_way_back() ->
    Guard = beamtalk_class_guard:name(?CLASS),
    ok = beamtalk_class_guard:change(?CLASS, test),
    %% Without the version before it, `l/1` in a shell would load the file, if there were one.
    _ = code:soft_purge(Guard),
    ?assertEqual({error, nofile}, code:load_file(Guard)),
    ok = beamtalk_class_guard:set([{?CLASS, unchanged}]),
    ?assert(changed(?CLASS)).

all_at_once() ->
    ok = beamtalk_class_guard:change_all(test),
    ?assertEqual({true, true}, {changed(?CLASS), changed(?OTHER)}).

names() ->
    %% `bt_class_guard@` and 240 bytes are the 255 that a module's name can have.
    Long = list_to_atom("G" ++ lists:duplicate(239, $x)),
    Wide = list_to_atom("G" ++ lists:duplicate(119, 16#e9)),
    TooLong = list_to_atom("G" ++ lists:duplicate(120, 16#e9)),
    try
        ok = beamtalk_class_guard:set([{Name, unchanged} || Name <- [Long, Wide, TooLong]]),
        ?assertEqual([false, false, none], [changed(Name) || Name <- [Long, Wide, TooLong]]),
        ok = beamtalk_class_guard:change(Wide, test),
        ?assertEqual([false, true], [changed(Name) || Name <- [Long, Wide]]),
        ok = beamtalk_class_guard:change(TooLong, test)
    after
        beamtalk_test_class_guard:forget([Long, Wide])
    end.
