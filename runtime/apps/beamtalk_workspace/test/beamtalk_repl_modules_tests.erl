%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** REPL Session Context

-module(beamtalk_repl_modules_tests).
-beamtalk_path_sensitive(true).

-moduledoc """
EUnit tests for beamtalk_repl_modules (ADR 0157: module state is derived from
`beamtalk_workspace_meta` at read time, not copied into the session).
""".

-include_lib("eunit/include/eunit.hrl").

%% ===================================================================
%% The session-side copy is gone
%% ===================================================================

session_copy_api_not_exported_test_() ->
    Exports = beamtalk_repl_modules:module_info(exports),
    [
        {atom_to_list(F) ++ "/" ++ integer_to_list(A), ?_assertNot(lists:member({F, A}, Exports))}
     || {F, A} <- [
            {new, 0},
            {add_module, 3},
            {remove_module, 2},
            {get_module_info, 2},
            {list_modules, 1},
            {module_exists, 2},
            {get_source_file, 1},
            {format_module_info, 2},
            {format_time_ago, 1}
        ]
    ].

%% ===================================================================
%% loaded/0 reads beamtalk_workspace_meta
%% ===================================================================

loaded_is_empty_when_workspace_meta_not_started_test() ->
    stop_meta_if_running(),
    ?assertEqual(#{}, beamtalk_repl_modules:loaded()).

loaded_derives_from_workspace_meta_test() ->
    stop_meta_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"bt5932-modules">>,
        project_path => <<"/bt_test/workspace">>,
        created_at => erlang:system_time(second)
    }),
    try
        Mod = bt5932_loaded_mod,
        %% The file is kept by its whole name: on Windows "/path" lacks its drive.
        File = filename:absname("/path/to/file.bt"),
        lists:foreach(
            fun(Spelling) ->
                ok = beamtalk_workspace_meta:register_module(Mod, Spelling),
                %% register_module/2 is a cast; loaded_modules/0 is a call from the same
                %% process, so it is ordered after the cast.
                #{Mod := Path} = beamtalk_repl_modules:loaded(),
                ?assertEqual(File, Path),
                ok = beamtalk_workspace_meta:unregister_module(Mod),
                ?assertNot(maps:is_key(Mod, beamtalk_repl_modules:loaded()))
            end,
            ["/path/to/file.bt", File]
        )
    after
        gen_server:stop(Pid)
    end.

%% ===================================================================
%% get_actor_count/2
%% ===================================================================

get_actor_count_unloaded_module_is_zero_test() ->
    ?assertEqual(0, beamtalk_repl_modules:get_actor_count(nonexistent, #{})).

get_actor_count_loaded_module_without_actors_is_zero_test() ->
    Loaded = #{bt4950_no_actors_mod => "/path.bt"},
    ?assertEqual(0, beamtalk_repl_modules:get_actor_count(bt4950_no_actors_mod, Loaded)).

get_actor_count_counts_live_actors_test() ->
    {ok, ActorPid} = beamtalk_actor:safe_spawn_linked(test_counter, 0),
    try
        [#{module := Module}] = [
            M
         || #{pid := P} = M <- beamtalk_workspace_actors:list(), P =:= ActorPid
        ],
        ?assert(beamtalk_repl_modules:get_actor_count(Module, #{Module => "/path.bt"}) >= 1),
        %% Not in the loaded set: not counted, even with a live actor.
        ?assertEqual(0, beamtalk_repl_modules:get_actor_count(Module, #{}))
    after
        unlink(ActorPid),
        exit(ActorPid, kill)
    end.

%% ===================================================================
%% resolve_source_path/1
%% ===================================================================

resolve_source_path_unknown_module_test() ->
    ?assertEqual("unknown", beamtalk_repl_modules:resolve_source_path(bt5932_no_such_module)).

%% ===================================================================
%% Helpers
%% ===================================================================

stop_meta_if_running() ->
    case whereis(beamtalk_workspace_meta) of
        undefined ->
            ok;
        Pid ->
            gen_server:stop(Pid),
            ok
    end.
