%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
`beamtalk_class_guard:changed/0` answers `false` exactly until a class leaves its module (BT-7120).
`beamtalk_superclass_module_tests` checks what is written for each kind of change.
""".

-include_lib("eunit/include/eunit.hrl").

-define(CLASS, 'ClassGuardFx').
-define(MOD, 'bt@class_guard_fx').

%% A node of its own state: another test may have moved a class before.
guard_test_() ->
    {foreach, fun put_first_version_back/0,
        fun(_) ->
            persistent_term:erase(beamtalk_superclass_module:key(?CLASS)),
            %% Any other class that moved in this node still needs the second version.
            beamtalk_class_guard_swap:note_change(test)
        end,
        [
            {"a class that stays in its module changes nothing", fun stays/0},
            {"the first class that moves", fun first_move/0},
            {"it is swapped before the key can be seen", fun swapped_before_the_key/0},
            {"many first changes at once load one version", fun concurrent_changes/0},
            {"the file can't be loaded over the second version", fun file_is_refused/0}
        ]}.

%% The bootstrap stubs give way to the modules of the standard library at each start. That is no
%% move: were it one, no node would keep the first version.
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
            [
                ?_assertEqual(
                    {ok, 'bt@stdlib@class_builder'},
                    peer:call(Peer, beamtalk_class_metadata, lookup_module, ['ClassBuilder'])
                ),
                ?_assertNot(peer:call(Peer, beamtalk_class_guard, changed, []))
            ]
        end}.

put_first_version_back() ->
    _ = persistent_term:erase(beamtalk_class_guard_swap),
    true = code:soft_purge(beamtalk_class_guard),
    {module, _} = code:load_file(beamtalk_class_guard),
    true = code:soft_purge(beamtalk_class_guard),
    false = beamtalk_class_guard:changed().

stays() ->
    ok = beamtalk_superclass_module:note_publish(?CLASS, undefined, ?MOD),
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?MOD, ?MOD),
    ?assertNot(beamtalk_class_guard:changed()).

first_move() ->
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?MOD, 'bt@class_guard_fx__2'),
    ?assert(beamtalk_class_guard:changed()),
    %% Back in its module: the key says so, and the guard stays as it is.
    ok = beamtalk_superclass_module:note_publish(?CLASS, 'bt@class_guard_fx__2', ?MOD),
    ?assert(beamtalk_class_guard:changed()).

%% A reader that sees the key also sees the swapped guard.
swapped_before_the_key() ->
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
        _ -> beamtalk_class_guard:changed()
    end.

concurrent_changes() ->
    Writers = [
        spawn_monitor(fun() -> beamtalk_class_guard_swap:note_change(test) end)
     || _ <- lists:seq(1, 20)
    ],
    [
        receive
            {'DOWN', Ref, process, Pid, Why} -> ?assertEqual(normal, Why)
        end
     || {Pid, Ref} <- Writers
    ],
    ?assert(beamtalk_class_guard:changed()),
    %% The first version is the old code still: a second load would have purged it.
    ?assert(erlang:check_old_code(beamtalk_class_guard)).

file_is_refused() ->
    ok = beamtalk_class_guard_swap:note_change(test),
    true = code:soft_purge(beamtalk_class_guard),
    ?assertMatch({error, on_load_failure}, code:load_file(beamtalk_class_guard)),
    ?assert(beamtalk_class_guard:changed()).
