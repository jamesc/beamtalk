%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_meta_tests).
-beamtalk_path_sensitive(true).

-moduledoc """
Unit tests for beamtalk_workspace_meta module

Tests workspace metadata tracking and activity updates.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% logger handler callback (load_corrupt_json_logs_warning_test).
-export([log/2]).

%%====================================================================
%% Tests
%%====================================================================

%%% Test helpers

test_metadata() ->
    #{
        workspace_id => <<"meta-test123">>,
        project_path => <<"/bt_test/workspace">>,
        % Use seconds, not milliseconds
        created_at => erlang:system_time(second),
        last_activity => erlang:system_time(second)
    }.

%% Run Fun with BEAMTALK_NO_FOREGROUND_PRUNE=1 so starting a workspace with a
%% foreground-shaped id never prunes the developer's real workspaces dir.
with_no_prune(Fun) ->
    Old = os:getenv("BEAMTALK_NO_FOREGROUND_PRUNE"),
    os:putenv("BEAMTALK_NO_FOREGROUND_PRUNE", "1"),
    try
        Fun()
    after
        case Old of
            false -> os:unsetenv("BEAMTALK_NO_FOREGROUND_PRUNE");
            V -> os:putenv("BEAMTALK_NO_FOREGROUND_PRUNE", V)
        end
    end.

%% Run Fun under a non-English locale (prune must force LC_ALL=C itself).
with_locale(Fun) ->
    Old = [{K, os:getenv(K)} || K <- ["LC_ALL", "LANG"]],
    os:putenv("LC_ALL", "de_DE.UTF-8"),
    os:putenv("LANG", "de_DE.UTF-8"),
    try
        Fun()
    after
        [
            case V of
                false -> os:unsetenv(K);
                _ -> os:putenv(K, V)
            end
         || {K, V} <- Old
        ]
    end.

stop_if_running() ->
    case whereis(beamtalk_workspace_meta) of
        undefined ->
            ok;
        Pid ->
            gen_server:stop(Pid),
            beamtalk_test_wait:dead(Pid)
    end.

%% compile and load a trivial module named after ClassNameAtom's
%% static bt@{snake_case} module (ADR 0016), so `code:is_loaded/1` reports it
%% loaded the same way a real compiled .bt class would — without needing the
%% full compiler pipeline in a unit test. Returns the module atom.
load_fake_class_module(ClassNameAtom) ->
    ModuleAtom = beamtalk_module_name:to_module_atom(ClassNameAtom),
    Forms = [
        {attribute, 1, module, ModuleAtom},
        {attribute, 2, export, [{noop, 0}]},
        {function, 3, noop, 0, [
            {clause, 3, [], [], [{atom, 3, ok}]}
        ]}
    ],
    Mod = beamtalk_test_module:load(Forms),
    Mod.

%% like load_fake_class_module/1, but under the package-qualified module name
%% a src/-located file in a packaged project compiles under
%% (bt@{PackageName}@{Segments}, the compiler port's module_name_for_path rule,
%% BT-4868) — used to cover class_module_loaded/2 resolving the class's live
%% module from class metadata. `Segments` is the `@`-joined path below src/.
load_fake_class_module_qualified(ClassNameAtom, PackageName) ->
    Snake = beamtalk_module_name:camel_to_snake(atom_to_list(ClassNameAtom)),
    load_fake_class_module_qualified(ClassNameAtom, PackageName, Snake).

load_fake_class_module_qualified(ClassNameAtom, PackageName, Segments) ->
    _ = ClassNameAtom,
    ModNameStr = "bt@" ++ binary_to_list(PackageName) ++ "@" ++ Segments,
    % elp:fixme W0023 intentional atom creation
    ModuleAtom = list_to_atom(ModNameStr),
    Forms = [
        {attribute, 1, module, ModuleAtom},
        {attribute, 2, export, [{noop, 0}]},
        {function, 3, noop, 0, [
            {clause, 3, [], [], [{atom, 3, ok}]}
        ]}
    ],
    Mod = beamtalk_test_module:load(Forms),
    Mod.

%% Resolve via the shared resolver (BT-3680) so tests check the same file the
%% module would write to.
metadata_path_for(WsId) ->
    filename:join(beamtalk_platform:workspace_dir(WsId), "metadata.json").

%%% Metadata initialization tests

init_state_test() ->
    %% Test that init/1 creates proper state
    %% We can't directly test records, so just verify init succeeds
    InitMeta = test_metadata(),
    {ok, _State} = beamtalk_workspace_meta:init(InitMeta),
    ok.

%%% Project root on load-project (BT-6625)

project_root_adopts_loaded_project_when_current_root_is_not_a_project_test() ->
    stop_if_running(),
    NotProject = filename:absname(beamtalk_test_fs:tmp_dir("bt6625_cwd")),
    Project = filename:absname(beamtalk_test_fs:tmp_dir("bt6625_proj")),
    ok = file:write_file(filename:join(Project, "beamtalk.toml"), <<"[package]\nname = \"p\"\n">>),
    {ok, Pid} = beamtalk_workspace_meta:start_link(
        (test_metadata())#{project_path => list_to_binary(NotProject)}
    ),
    try
        ok = beamtalk_workspace_meta:set_project_root_if_not_project(list_to_binary(Project)),
        {ok, #{project_path := Root}} = beamtalk_workspace_meta:get_metadata(),
        ?assertEqual(list_to_binary(Project), Root),
        %% A root that is a project is not replaced by a second load.
        Other = filename:absname(beamtalk_test_fs:tmp_dir("bt6625_other")),
        ok = file:write_file(
            filename:join(Other, "beamtalk.toml"), <<"[package]\nname = \"o\"\n">>
        ),
        ok = beamtalk_workspace_meta:set_project_root_if_not_project(list_to_binary(Other)),
        {ok, #{project_path := Root2}} = beamtalk_workspace_meta:get_metadata(),
        ?assertEqual(list_to_binary(Project), Root2),
        beamtalk_test_fs:rm_rf(Other)
    after
        gen_server:stop(Pid),
        beamtalk_test_fs:rm_rf(NotProject),
        beamtalk_test_fs:rm_rf(Project)
    end.

project_root_is_set_when_workspace_has_none_test() ->
    stop_if_running(),
    Project = filename:absname(beamtalk_test_fs:tmp_dir("bt6625_none")),
    ok = file:write_file(filename:join(Project, "beamtalk.toml"), <<"[package]\nname = \"p\"\n">>),
    {ok, Pid} = beamtalk_workspace_meta:start_link((test_metadata())#{project_path => undefined}),
    try
        ok = beamtalk_workspace_meta:set_project_root_if_not_project(list_to_binary(Project)),
        ?assertEqual({ok, list_to_binary(Project)}, beamtalk_repl_paths:project_root())
    after
        gen_server:stop(Pid),
        beamtalk_test_fs:rm_rf(Project)
    end.

%%% Activity tracking tests

update_activity_updates_timestamp_test() ->
    stop_if_running(),

    %% Start the server
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    %% Get initial metadata
    {ok, InitialMeta} = beamtalk_workspace_meta:get_metadata(),
    InitialActivity = maps:get(last_activity, InitialMeta),

    %% Wait for the wall clock to tick past the (seconds-resolution) timestamp
    ok = wait_clock_tick(InitialActivity),

    %% Update activity
    ok = beamtalk_workspace_meta:update_activity(),

    %% Get updated metadata
    {ok, UpdatedMeta} = beamtalk_workspace_meta:get_metadata(),
    UpdatedActivity = maps:get(last_activity, UpdatedMeta),

    %% last_activity should have changed
    ?assert(UpdatedActivity > InitialActivity),

    %% Other fields should remain the same
    ?assertEqual(maps:get(workspace_id, InitialMeta), maps:get(workspace_id, UpdatedMeta)),
    ?assertEqual(maps:get(project_path, InitialMeta), maps:get(project_path, UpdatedMeta)),
    ?assertEqual(maps:get(created_at, InitialMeta), maps:get(created_at, UpdatedMeta)),

    %% Cleanup
    gen_server:stop(Pid).

get_last_activity_test() ->
    stop_if_running(),

    %% Start the server
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    %% Get last activity
    {ok, Activity1} = beamtalk_workspace_meta:get_last_activity(),
    ?assert(is_integer(Activity1)),

    %% Update activity

    % Ensure time passes (seconds resolution)
    ok = wait_clock_tick(Activity1),
    ok = beamtalk_workspace_meta:update_activity(),

    %% Get updated activity
    {ok, Activity2} = beamtalk_workspace_meta:get_last_activity(),
    ?assert(Activity2 > Activity1),

    %% Cleanup
    gen_server:stop(Pid).

%%% Metadata retrieval tests

get_metadata_includes_all_fields_test() ->
    stop_if_running(),

    %% Start the server with repl_port
    Meta = (test_metadata())#{repl_port => 9001},
    {ok, Pid} = beamtalk_workspace_meta:start_link(Meta),

    %% Get metadata
    {ok, M} = beamtalk_workspace_meta:get_metadata(),

    %% Should have all required fields (including new ones)
    ?assert(maps:is_key(workspace_id, M)),
    ?assert(maps:is_key(project_path, M)),
    ?assert(maps:is_key(created_at, M)),
    ?assert(maps:is_key(last_activity, M)),
    ?assert(maps:is_key(node_name, M)),
    ?assert(maps:is_key(repl_port, M)),
    ?assertNot(maps:is_key(supervised_actors, M)),
    ?assert(maps:is_key(loaded_modules, M)),

    %% Verify values
    ?assertEqual(<<"meta-test123">>, maps:get(workspace_id, M)),
    ?assertEqual(<<"/bt_test/workspace">>, maps:get(project_path, M)),
    ?assertEqual(9001, maps:get(repl_port, M)),
    ?assert(is_atom(maps:get(node_name, M))),

    %% Cleanup
    gen_server:stop(Pid).

%%% Gen_server behavior tests - Removed (test public API instead)
%%% These test internal implementation details (records) which are private

%%% Public API correctness tests

get_metadata_when_not_started_test() ->
    stop_if_running(),

    %% Should return error when not started
    ?assertEqual({error, not_started}, beamtalk_workspace_meta:get_metadata()).

get_last_activity_when_not_started_test() ->
    stop_if_running(),

    %% Should return error when not started
    ?assertEqual({error, not_started}, beamtalk_workspace_meta:get_last_activity()).

%%% Alias test

get_alias_returns_same_as_get_metadata_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    ?assertEqual(
        beamtalk_workspace_meta:get_metadata(),
        beamtalk_workspace_meta:get()
    ),
    gen_server:stop(Pid).

%%% Module tracking tests

register_module_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    %% Get initial module count
    {ok, InitialModules} = beamtalk_workspace_meta:loaded_modules(),
    InitialCount = length(InitialModules),

    %% Register a fresh module name unlikely to already exist
    % elp:fixme W0023 intentional atom creation
    ModuleName = list_to_atom("test_module_" ++ beamtalk_test_unique:id()),
    ok = beamtalk_workspace_meta:register_module(ModuleName),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),

    {ok, Modules} = beamtalk_workspace_meta:loaded_modules(),
    ?assertEqual(InitialCount + 1, length(Modules)),
    ?assert(lists:keymember(ModuleName, 1, Modules)),

    %% Registering same module again should not duplicate
    ok = beamtalk_workspace_meta:register_module(ModuleName),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    {ok, Modules2} = beamtalk_workspace_meta:loaded_modules(),
    ?assertEqual(InitialCount + 1, length(Modules2)),

    gen_server:stop(Pid).

%%% Not-started behavior tests for new APIs

loaded_modules_when_not_started_test() ->
    stop_if_running(),
    ?assertEqual({error, not_started}, beamtalk_workspace_meta:loaded_modules()).

%% ADR 0150 (BT-4950): workspace_meta hears of spawned actors on the
%% `ActorSpawned` announcement (SystemAnnouncer bus) and counts each as
%% workspace activity; it keeps no actor registry (that is the actor scan).
spawned_actor_announcement_is_handled_test() ->
    stop_if_running(),
    BusStarted = ensure_bus(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    ActorPid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    try
        beamtalk_announcements:system_announce('ActorSpawned', #{
            actorClass => 'Counter', pid => ActorPid
        }),
        ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
        ?assert(is_process_alive(Pid)),
        {ok, Meta} = beamtalk_workspace_meta:get_metadata(),
        ?assertNot(maps:is_key(supervised_actors, Meta))
    after
        exit(ActorPid, kill),
        gen_server:stop(Pid),
        %% A bare announcement bus left running makes the next module's
        %% `ensure_all_started(beamtalk_runtime)` fail (BT-4922, BT-4962).
        BusStarted andalso beamtalk_test_proc:stop_registered(beamtalk_announcements)
    end.

%% True when this call started the bus (and so must stop it again).
ensure_bus() ->
    {Kind, _} = beamtalk_test_boot:ensure_server(beamtalk_announcements),
    Kind =:= started.

register_module_when_not_started_test() ->
    stop_if_running(),
    %% Should not crash
    ?assertEqual(ok, beamtalk_workspace_meta:register_module(some_module)).

%% unregister_module removes a module from the loaded_modules map.
unregister_module_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    % elp:fixme W0023 intentional atom creation
    ModuleName = list_to_atom(
        "test_unrg_" ++ beamtalk_test_unique:id()
    ),
    ok = beamtalk_workspace_meta:register_module(ModuleName),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    {ok, Modules1} = beamtalk_workspace_meta:loaded_modules(),
    ?assert(lists:keymember(ModuleName, 1, Modules1)),

    ok = beamtalk_workspace_meta:unregister_module(ModuleName),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    {ok, Modules2} = beamtalk_workspace_meta:loaded_modules(),
    ?assertNot(lists:keymember(ModuleName, 1, Modules2)),

    gen_server:stop(Pid).

unregister_module_nonexistent_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    %% Unregistering a module that was never registered should not crash.
    ?assertEqual(ok, beamtalk_workspace_meta:unregister_module(never_registered_xyz)),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),

    gen_server:stop(Pid).

unregister_module_when_not_started_test() ->
    stop_if_running(),
    %% Should not crash when server is not running.
    ?assertEqual(ok, beamtalk_workspace_meta:unregister_module(some_module)).

%%% Persistence round-trip tests

persist_and_restore_modules_test() ->
    %% Use a unique workspace ID so we control the metadata file
    WsId = <<"persist_test_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),

    %% Clean up any leftover file
    _ = file:delete(MetaFile),

    stop_if_running(),

    %% Start server, register a module, then stop (triggers terminate persist)
    {ok, Pid1} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"/bt_test/persist">>,
        created_at => 1000000
    }),
    ok = beamtalk_workspace_meta:register_module(lists),
    ok = beamtalk_workspace_meta:register_module(maps, "/bt_test/src/maps_test.bt"),
    %% Wait for debounce timer to fire
    ok = beamtalk_test_wait:until(fun() -> filelib:is_file(MetaFile) end),
    gen_server:stop(Pid1),
    beamtalk_test_wait:dead(Pid1),

    %% Verify file was written
    ?assert(filelib:is_file(MetaFile)),

    %% Start a new server with same workspace - modules should be restored
    {ok, Pid2} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"/bt_test/persist">>,
        created_at => 1000000
    }),

    {ok, Modules} = beamtalk_workspace_meta:loaded_modules(),
    ?assert(lists:keymember(lists, 1, Modules)),
    %% Source path should survive the persist/restore round-trip
    %% (by its whole name: on Windows with the drive).
    ?assertEqual(
        {maps, filename:absname("/bt_test/src/maps_test.bt")}, lists:keyfind(maps, 1, Modules)
    ),
    %% Module registered without source should have undefined
    ?assertEqual({lists, undefined}, lists:keyfind(lists, 1, Modules)),

    %% Cleanup
    gen_server:stop(Pid2),
    _ = file:delete(MetaFile),
    _ = file:del_dir(MetaDir).

stale_metadata_project_path_does_not_override_launcher_test() ->
    %% BT-3664: a stale metadata.json (workspace ids are per-VM counters) with a
    %% different project_path must not change how sync names project modules.
    WsId = <<"stale_pp_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),
    StaleDir = "bt_test_3664_stale_project",
    RealDir = "bt_test_3664_real_project",
    filelib:ensure_dir(MetaFile),
    ok = file:write_file(
        MetaFile,
        json:encode(#{
            <<"project_path">> => list_to_binary(StaleDir),
            <<"created_at">> => 1,
            <<"last_active">> => 1
        })
    ),
    PrevPkg = application:get_env(beamtalk_runtime, root_package),
    ok = beamtalk_package:set_root_package(<<"mypkg">>),
    stop_if_running(),
    %% The module name comes from the compiler port (BT-4868).
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_compiler),
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => list_to_binary(RealDir),
        created_at => 2000000
    }),
    try
        {ok, Meta} = beamtalk_workspace_meta:get_metadata(),
        ?assertEqual(list_to_binary(RealDir), maps:get(project_path, Meta)),
        ?assertEqual(
            {ok, <<"bt@mypkg@lib_thing">>},
            beamtalk_repl_loader_reload:compute_package_module_name(
                filename:join([RealDir, "src", "lib_thing.bt"])
            )
        )
    after
        gen_server:stop(Pid),
        %% Restore the baseline "compiler not running" state later modules expect.
        _ = application:stop(beamtalk_compiler),
        case PrevPkg of
            {ok, V} -> application:set_env(beamtalk_runtime, root_package, V);
            undefined -> application:unset_env(beamtalk_runtime, root_package)
        end,
        _ = file:delete(MetaFile),
        _ = file:del_dir(MetaDir)
    end.

new_foreground_id_is_unique_test() ->
    %% BT-3670: foreground ids must not repeat across runs.
    A = beamtalk_workspace_meta:new_foreground_id(),
    B = beamtalk_workspace_meta:new_foreground_id(),
    ?assertNotEqual(A, B),
    ?assertMatch(<<"foreground_", _/binary>>, A),
    %% Embeds the OS pid so concurrent VMs can never share an id.
    ?assertNotEqual(nomatch, binary:match(A, list_to_binary(os:getpid()))),
    %% Not the old bare per-VM counter form `foreground_<integer>'.
    %% (foreground, pid, microseconds, counter).
    ?assertEqual(4, length(binary:split(A, <<"_">>, [global]))).

stale_metadata_under_colliding_id_does_not_leak_into_foreground_workspace_test() ->
    with_no_prune(fun stale_metadata_no_leak_case/0).

stale_metadata_no_leak_case() ->
    %% BT-3670: a stale metadata.json left under an old-style colliding id
    %% (`foreground_1') must not affect a workspace started with a fresh id.
    OldId = <<"foreground_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    OldFile = metadata_path_for(OldId),
    OldDir = filename:dirname(OldFile),
    filelib:ensure_dir(OldFile),
    ok = file:write_file(
        OldFile,
        json:encode(#{
            <<"created_at">> => 1,
            <<"last_active">> => 1,
            <<"settings">> => #{<<"autoflush">> => true}
        })
    ),
    NewId = beamtalk_workspace_meta:new_foreground_id(),
    ?assertNotEqual(OldId, NewId),
    NewFile = metadata_path_for(NewId),
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => NewId,
        project_path => <<"bt_test_3670_project">>,
        created_at => 2000000
    }),
    try
        {ok, Meta} = beamtalk_workspace_meta:get_metadata(),
        ?assertEqual(2000000, maps:get(created_at, Meta)),
        ?assert(maps:get(last_activity, Meta) > 1),
        ?assertEqual(unset, beamtalk_workspace_meta:get_setting(autoflush, unset))
    after
        gen_server:stop(Pid),
        _ = file:delete(OldFile),
        _ = file:del_dir(OldDir),
        _ = file:delete(NewFile),
        _ = file:del_dir(filename:dirname(NewFile))
    end.

named_workspace_still_restores_metadata_test() ->
    %% BT-3670: explicitly named/persistent workspaces intentionally reuse
    %% their id and must keep restoring timestamps and settings.
    WsId = <<"named_ws_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),
    filelib:ensure_dir(MetaFile),
    ok = file:write_file(
        MetaFile,
        json:encode(#{
            <<"created_at">> => 12345,
            <<"last_active">> => 12346,
            <<"settings">> => #{<<"autoflush">> => true}
        })
    ),
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"bt_test_3670_named">>,
        created_at => 2000000
    }),
    try
        {ok, Meta} = beamtalk_workspace_meta:get_metadata(),
        ?assertEqual(12345, maps:get(created_at, Meta)),
        ?assertEqual(true, beamtalk_workspace_meta:get_setting(autoflush, false))
    after
        gen_server:stop(Pid),
        _ = file:delete(MetaFile),
        _ = file:del_dir(MetaDir)
    end.

is_foreground_id_test() ->
    %% BT-3672: strict shape, so user-chosen names stay persistent.
    ?assert(beamtalk_workspace_meta:is_foreground_id(beamtalk_workspace_meta:new_foreground_id())),
    ?assert(beamtalk_workspace_meta:is_foreground_id("foreground_12_345_6")),
    ?assertNot(beamtalk_workspace_meta:is_foreground_id(<<"foreground_demo">>)),
    ?assertNot(beamtalk_workspace_meta:is_foreground_id(<<"foreground_1">>)),
    ?assertNot(beamtalk_workspace_meta:is_foreground_id(<<"foreground_1_2_x">>)),
    ?assertNot(beamtalk_workspace_meta:is_foreground_id(<<"foreground_1__3">>)),
    ?assertNot(beamtalk_workspace_meta:is_foreground_id(<<"named_ws_1_2_3">>)).

anonymous_foreground_workspace_does_not_persist_metadata_test() ->
    with_no_prune(fun anonymous_foreground_no_persist_case/0).

anonymous_foreground_no_persist_case() ->
    %% BT-3672: an anonymous foreground workspace must not leave a
    %% metadata.json behind (neither on debounce nor on terminate).
    WsId = beamtalk_workspace_meta:new_foreground_id(),
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"bt_test_3672_foreground">>,
        created_at => 2000000
    }),
    ok = beamtalk_workspace_meta:set_setting(autoflush, true),
    beamtalk_workspace_meta:update_activity(),
    {ok, _} = beamtalk_workspace_meta:get_metadata(),
    gen_server:stop(Pid),
    try
        ?assertNot(filelib:is_regular(MetaFile)),
        ?assertNot(filelib:is_dir(MetaDir))
    after
        _ = file:delete(MetaFile),
        _ = file:del_dir(MetaDir)
    end.

named_workspace_still_persists_metadata_test() ->
    %% BT-3672 regression: explicitly named ids keep writing metadata.json.
    WsId = <<"named_ws_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"bt_test_3672_named">>,
        created_at => 2000000
    }),
    gen_server:stop(Pid),
    try
        ?assert(filelib:is_regular(MetaFile))
    after
        _ = file:delete(MetaFile),
        _ = file:del_dir(MetaDir)
    end.

prune_stale_foreground_workspaces_test_() ->
    %% BT-3672: only stale, strictly-shaped foreground dirs with a provably
    %% dead owner are removed. Needs POSIX `kill -0` for the dead-pid proof.
    case os:type() of
        {unix, _} ->
            [
                {"prune", fun prune_cases/0},
                {"prune under a non-English locale", fun() -> with_locale(fun prune_cases/0) end}
            ];
        _ ->
            []
    end.

prune_cases() ->
    Base = filename:join("bt_test_3672_prune", beamtalk_test_unique:id()),
    Now = erlang:system_time(second),
    Week = 7 * 24 * 3600,
    %% pid 2147483000 exceeds any kernel pid_max, so `kill -0` => No such process.
    DeadPid = "2147483000",
    Id = fun(Pid, N) -> "foreground_" ++ Pid ++ "_" ++ N ++ "_1" end,
    %% Back-date Path (and its parent dir, whose mtime a new entry bumps).
    Backdate = fun(Path) ->
        T = calendar:system_time_to_local_time(Now - 2 * Week, second),
        ok = file:write_file_info(Path, #file_info{mtime = T, atime = T}),
        ok = file:write_file_info(filename:dirname(Path), #file_info{mtime = T, atime = T})
    end,
    Mk = fun(Name, Age) ->
        Dir = filename:join(Base, Name),
        ok = filelib:ensure_path(filename:join(Dir, "changes")),
        T = calendar:system_time_to_local_time(Now - Age, second),
        FI = #file_info{mtime = T, atime = T},
        File = filename:join(Dir, "workspace.log"),
        ok = file:write_file(File, <<"x">>),
        ok = file:write_file_info(File, FI),
        ok = file:write_file_info(filename:join(Dir, "changes"), FI),
        ok = file:write_file_info(Dir, FI),
        Dir
    end,
    Stale = Mk(Id(DeadPid, "1"), 2 * Week),
    Fresh = Mk(Id(DeadPid, "2"), 60),
    NamedDir = Mk("foreground_demo", 2 * Week),
    OtherDir = Mk("named_ws_1", 2 * Week),
    %% Quiet >7d but the owner pid is alive (this VM).
    AlivePid = Mk(Id(os:getpid(), "3"), 2 * Week),
    %% Quiet changes/ dir but a fresh append inside it.
    ChangesBusy = Mk(Id(DeadPid, "4"), 2 * Week),
    ok = file:write_file(filename:join([ChangesBusy, "changes", "changes.jsonl"]), <<"{}">>),
    %% Dead pid but a port file pointing at a live listener.
    {ok, L} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, LivePort} = inet:port(L),
    PortLive = Mk(Id(DeadPid, "5"), 2 * Week),
    ok = file:write_file(
        filename:join(PortLive, "port"), [integer_to_list(LivePort), "\nnonce"]
    ),
    Backdate(filename:join(PortLive, "port")),
    %% Dead pid, port file pointing at a closed port => dead.
    {ok, L2} = gen_tcp:listen(0, [{ip, {127, 0, 0, 1}}]),
    {ok, ClosedPort} = inet:port(L2),
    ok = gen_tcp:close(L2),
    PortDead = Mk(Id(DeadPid, "6"), 2 * Week),
    ok = file:write_file(
        filename:join(PortDead, "port"), [integer_to_list(ClosedPort), "\nnonce"]
    ),
    Backdate(filename:join(PortDead, "port")),
    %% Dead pid, garbage port file => inconclusive => kept.
    PortGarbage = Mk(Id(DeadPid, "7"), 2 * Week),
    ok = file:write_file(filename:join(PortGarbage, "port"), <<"not-a-port">>),
    Backdate(filename:join(PortGarbage, "port")),
    try
        ?assertEqual(2, beamtalk_workspace_meta:prune_stale_foreground_workspaces(Base, Week, Now)),
        ?assertNot(filelib:is_dir(Stale)),
        ?assertNot(filelib:is_dir(PortDead)),
        [
            ?assert(filelib:is_dir(D))
         || D <- [Fresh, NamedDir, OtherDir, AlivePid, ChangesBusy, PortLive, PortGarbage]
        ],
        %% Missing base dir is a no-op.
        ?assertEqual(
            0,
            beamtalk_workspace_meta:prune_stale_foreground_workspaces("bt_no_such_dir", Week, Now)
        )
    after
        _ = gen_tcp:close(L),
        _ = file:del_dir_r("bt_test_3672_prune")
    end.

prune_stale_foreground_workspaces_async_test_() ->
    case os:type() of
        {unix, _} -> {"async prune", fun prune_async_case/0};
        _ -> []
    end.

prune_async_case() ->
    Base = filename:join("bt_test_3672_async", beamtalk_test_unique:id()),
    Now = erlang:system_time(second),
    Week = 7 * 24 * 3600,
    Dir = filename:join(Base, "foreground_2147483000_1_1"),
    ok = filelib:ensure_path(Dir),
    T = calendar:system_time_to_local_time(Now - 2 * Week, second),
    FI = #file_info{mtime = T, atime = T},
    ok = file:write_file_info(Dir, FI),
    try
        Pid = beamtalk_workspace_meta:prune_stale_foreground_workspaces_async(Base, Week, Now),
        %% The worker exits only after pruning finishes: wait on it, no sleeps.
        Ref = erlang:monitor(process, Pid),
        ?awaitMessage({'DOWN', Ref, process, Pid, _}, 30000),
        ?assertNot(filelib:is_dir(Dir))
    after
        _ = file:del_dir_r("bt_test_3672_async")
    end.

load_corrupt_json_falls_back_test() ->
    %% Use a unique workspace ID
    WsId = <<"corrupt_test_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),

    %% Write corrupt JSON
    filelib:ensure_dir(MetaFile),
    ok = file:write_file(MetaFile, <<"not valid json {{{{">>),

    stop_if_running(),

    %% Should start successfully despite corrupt file
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"/bt_test/corrupt">>,
        created_at => 2000000
    }),

    %% Should have default state (not crash)
    {ok, Meta} = beamtalk_workspace_meta:get_metadata(),
    ?assertEqual(<<"/bt_test/corrupt">>, maps:get(project_path, Meta)),
    ?assertEqual(2000000, maps:get(created_at, Meta)),

    gen_server:stop(Pid),
    _ = file:delete(MetaFile),
    _ = file:del_dir(MetaDir).

%% BT-5017: a metadata.json that cannot be parsed is logged at WARNING (it used
%% to fall back to defaults silently, losing created_at / settings).
load_corrupt_json_logs_warning_test() ->
    WsId = <<"corrupt_warn_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),
    filelib:ensure_dir(MetaFile),
    ok = file:write_file(MetaFile, <<"{\"created_at\": 12">>),
    stop_if_running(),
    HandlerId = beamtalk_test_unique:atom("bt5017_meta_warn"),
    OldLevel = maps:get(level, logger:get_primary_config()),
    ok = logger:set_primary_config(level, all),
    ok = logger:add_handler(HandlerId, ?MODULE, #{config => #{parent => self()}, level => all}),
    try
        {ok, Pid} = beamtalk_workspace_meta:start_link(#{
            workspace_id => WsId,
            project_path => <<"/bt_test/corrupt_warn">>,
            created_at => 2000000
        }),
        ?awaitMessage({meta_log_event, warning}),
        gen_server:stop(Pid)
    after
        logger:remove_handler(HandlerId),
        logger:set_primary_config(level, OldLevel),
        _ = file:delete(MetaFile),
        _ = file:del_dir(MetaDir)
    end.

%% logger handler callback for the test above.
%% Forwards only warning-or-worse events that name metadata.json.
log(#{level := Level, msg := {Fmt, Args}}, #{config := #{parent := Parent}}) when
    Level =:= warning; Level =:= error
->
    case string:find(lists:flatten(io_lib:format(Fmt, Args)), "metadata.json") of
        nomatch ->
            ok;
        _ ->
            Parent ! {meta_log_event, Level},
            ok
    end;
log(_LogEvent, _Config) ->
    ok.

%% BT-5017: persisting goes through a temp file and rename, so the file a
%% reader sees is always a whole one. A rename gives the path a new inode; the
%% old in-place `file:write_file/2` kept the same one (inode is 0 off POSIX,
%% where the check is skipped).
persist_metadata_replaces_file_by_rename_test() ->
    WsId = <<"atomic_meta_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),
    filelib:ensure_dir(MetaFile),
    ok = file:write_file(MetaFile, <<"{}">>),
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"/bt_test/atomic">>,
        created_at => 2000000
    }),
    %% init/1 also persists by rename (BT-5422), so take the inode the
    %% terminate/2 persist must replace only now: comparing with the seed
    %% file's would let the filesystem hand that freed inode back.
    {ok, #file_info{inode = Before}} = file:read_file_info(MetaFile),
    try
        %% terminate/2 persists.
        gen_server:stop(Pid),
        {ok, #file_info{inode = After}} = file:read_file_info(MetaFile),
        case Before of
            0 -> ok;
            _ -> ?assertNotEqual(Before, After)
        end,
        {ok, Bin} = file:read_file(MetaFile),
        ?assertEqual(2000000, maps:get(<<"created_at">>, json:decode(Bin))),
        %% No staging file is left behind.
        ?assertEqual([], filelib:wildcard("*.bt-staging.*", MetaDir))
    after
        _ = file:delete(MetaFile),
        _ = file:del_dir(MetaDir)
    end.

%%% Class source storage tests

set_get_class_source_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    %% Unknown class returns undefined
    ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"Unknown">>)),

    %% Store and retrieve source text
    Source = "Object subclass: Counter [\n  count := 0\n]\n",
    ok = beamtalk_workspace_meta:set_class_source(<<"Counter">>, Source),
    ?assertEqual(Source, beamtalk_workspace_meta:get_class_source(<<"Counter">>)),

    %% Overwrite with updated source
    Source2 = "Object subclass: Counter [\n  count := 0\n  increment => count := count + 1\n]\n",
    ok = beamtalk_workspace_meta:set_class_source(<<"Counter">>, Source2),
    ?assertEqual(Source2, beamtalk_workspace_meta:get_class_source(<<"Counter">>)),

    %% Other class names are still undefined
    ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"Point">>)),

    gen_server:stop(Pid).

set_class_source_when_not_started_test() ->
    stop_if_running(),
    %% Should not crash
    ?assertEqual(ok, beamtalk_workspace_meta:set_class_source(<<"Foo">>, "source")).

get_class_source_when_not_started_test() ->
    stop_if_running(),
    %% Should return undefined gracefully
    ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"Foo">>)).

%%% Class source removal tests

remove_class_source_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    Source = "Object subclass: BT3105Removed [\n  x := 0\n]\n",
    ok = beamtalk_workspace_meta:set_class_source(<<"BT3105Removed">>, Source),
    ?assertEqual(Source, beamtalk_workspace_meta:get_class_source(<<"BT3105Removed">>)),

    ok = beamtalk_workspace_meta:remove_class_source(<<"BT3105Removed">>),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"BT3105Removed">>)),

    gen_server:stop(Pid).

%% Removing one class's source leaves a sibling class's source untouched.
remove_class_source_leaves_others_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    ok = beamtalk_workspace_meta:set_class_source(<<"BT3105A">>, "source A"),
    ok = beamtalk_workspace_meta:set_class_source(<<"BT3105B">>, "source B"),

    ok = beamtalk_workspace_meta:remove_class_source(<<"BT3105A">>),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),

    ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"BT3105A">>)),
    ?assertEqual("source B", beamtalk_workspace_meta:get_class_source(<<"BT3105B">>)),

    gen_server:stop(Pid).

remove_class_source_nonexistent_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    %% Removing a class source that was never set should not crash.
    ?assertEqual(ok, beamtalk_workspace_meta:remove_class_source(<<"NeverSet">>)),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),

    gen_server:stop(Pid).

remove_class_source_when_not_started_test() ->
    stop_if_running(),
    %% Should not crash when server is not running.
    ?assertEqual(ok, beamtalk_workspace_meta:remove_class_source(<<"Foo">>)).

%%% Protocol sources

%% BT-6949: two packages can have a protocol of one name. A new text replaces the one
%% of its package, and a module that goes takes only its own text along.
protocol_sources_are_per_package_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    Greets = fun(Package, Module, Source) ->
        tracked_protocol(<<"Greets">>, Package, Module, Source, "src")
    end,
    One = Greets(<<"one">>, 'bt@one@greets', "one"),
    Two = Greets(<<"two">>, 'bt@two@greets', "two"),
    [[] = replace_protocols([P]) || P <- [One, Two]],
    ?assertEqual([One, Two], lists:sort(beamtalk_workspace_meta:protocol_sources(<<"Greets">>))),
    ?assertEqual([], beamtalk_workspace_meta:protocol_sources(<<"Other">>)),

    %% An edit is another module of the same package.
    Edited = Greets(<<"two">>, 'bt@greets', "edited"),
    [] = replace_protocols([Edited]),
    ok = beamtalk_workspace_meta:unregister_module('bt@two@greets'),
    ?assertEqual([Edited, One], lists:sort(beamtalk_workspace_meta:all_protocol_sources())),
    ok = beamtalk_workspace_meta:unregister_module('bt@one@greets'),
    ?assertEqual([Edited], beamtalk_workspace_meta:all_protocol_sources()),

    gen_server:stop(Pid).

%% A new version of a file replaces all that the old one had: what it declares no more
%% goes, wherever the package is now, and whichever module a live edit had.
a_file_replaces_all_its_protocol_sources_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    Tracked = fun() -> lists:sort(beamtalk_workspace_meta:all_protocol_sources()) end,
    Old = [
        tracked_protocol(Name, <<"one">>, 'bt@one@greets', "old", "old")
     || Name <- [<<"Greets">>, <<"Waves">>]
    ],
    %% The same module name as a live edit of the other package's file has.
    Other = tracked_protocol(<<"Greets">>, <<"two">>, 'bt@greets', "other", "two"),
    [] = replace_protocols(Old),
    [] = replace_protocols([Other]),

    %% The package has moved.
    [_, Waves] = Old,
    Moved = tracked_protocol(<<"Greets">>, <<"one">>, 'bt@one@greets', "moved", "new"),
    ?assertEqual([Waves], replace_protocols([Moved])),
    ?assertEqual(lists:sort([Moved, Other]), Tracked()),

    %% A live edit, and then a file without any protocol.
    Edited = Moved#{module := 'bt@greets', source := "edited"},
    ?assertEqual([], replace_protocols([Edited])),
    File = maps:with([package, path], Moved),
    ?assertEqual(
        [Edited],
        beamtalk_workspace_meta:replace_protocol_sources(File#{module => 'bt@one@greets'}, [])
    ),
    ?assertEqual([Other], Tracked()),

    gen_server:stop(Pid).

%% BT-6964: a sync that was stopped has not told every class of its changes, so the next
%% one still sees them, and another project's sync does not hide them.
protocols_changed_since_an_unfinished_sync_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    Greets = fun(Source) ->
        tracked_protocol(<<"Greets">>, <<"one">>, 'bt@one@greets', Source, "one")
    end,
    Waves = tracked_protocol(<<"Waves">>, <<"two">>, 'bt@two@waves', "waves", "two"),
    [] = replace_protocols([Greets("old")]),
    ok = beamtalk_workspace_meta:sync_started("a"),
    ?assertEqual([], beamtalk_workspace_meta:changed_protocols("a")),
    [] = replace_protocols([Greets("new")]),
    [] = replace_protocols([Waves]),
    ?assertEqual([<<"Greets">>, <<"Waves">>], beamtalk_workspace_meta:changed_protocols("a")),

    ok = beamtalk_workspace_meta:sync_started("b"),
    ?assertEqual([], beamtalk_workspace_meta:changed_protocols("b")),
    ok = beamtalk_workspace_meta:sync_finished("b", []),

    %% The change is undone.
    ok = beamtalk_workspace_meta:sync_started("a"),
    [] = replace_protocols([Greets("old")]),
    ?assertEqual([<<"Greets">>, <<"Waves">>], beamtalk_workspace_meta:changed_protocols("a")),

    ok = beamtalk_workspace_meta:sync_started("a"),
    ok = beamtalk_workspace_meta:unregister_module('bt@one@greets'),
    ?assertEqual([<<"Greets">>, <<"Waves">>], beamtalk_workspace_meta:changed_protocols("a")),
    Stale = [{'Greeter', <<"Greets">>}],
    ok = beamtalk_workspace_meta:sync_finished("a", Stale),
    ?assertEqual(Stale, beamtalk_workspace_meta:stale_uses()),
    ok = beamtalk_workspace_meta:sync_started("a"),
    ?assertEqual([], beamtalk_workspace_meta:changed_protocols("a")),

    gen_server:stop(Pid).

tracked_protocol(Name, Package, Module, Source, Dir) ->
    #{
        name => Name,
        package => Package,
        module => Module,
        source => Source,
        path => filename:join(Dir, "greets.bt")
    }.

%% Track these protocols, all of one file.
replace_protocols([First | _] = Protocols) ->
    File = maps:with([package, module, path], First),
    beamtalk_workspace_meta:replace_protocol_sources(File, Protocols).

%%% Debounce coalescing test

debounce_coalesces_rapid_changes_test() ->
    %% Use a unique workspace ID to control the metadata file
    WsId = <<"debounce_test_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    MetaDir = filename:dirname(MetaFile),

    %% Clean up any leftover file
    _ = file:delete(MetaFile),

    stop_if_running(),

    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"/bt_test/debounce">>,
        created_at => 3000000
    }),

    %% Register 3 modules in rapid succession (< 2s debounce window)
    % elp:fixme W0023 intentional atom creation
    Mod1 = list_to_atom("debounce_mod1_" ++ beamtalk_test_unique:id()),
    % elp:fixme W0023 intentional atom creation
    Mod2 = list_to_atom("debounce_mod2_" ++ beamtalk_test_unique:id()),
    % elp:fixme W0023 intentional atom creation
    Mod3 = list_to_atom("debounce_mod3_" ++ beamtalk_test_unique:id()),
    ok = beamtalk_workspace_meta:register_module(Mod1),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    ok = beamtalk_workspace_meta:register_module(Mod2),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    ok = beamtalk_workspace_meta:register_module(Mod3),

    %% All 3 should be in state immediately
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    {ok, Modules} = beamtalk_workspace_meta:loaded_modules(),
    ?assert(lists:keymember(Mod1, 1, Modules)),
    ?assert(lists:keymember(Mod2, 1, Modules)),
    ?assert(lists:keymember(Mod3, 1, Modules)),

    %% Wait for debounce to fire (2s from LAST change, not first)
    ok = beamtalk_test_wait:until(fun() ->
        Names = persisted_module_names(MetaFile),
        lists:all(fun(M) -> lists:member(atom_to_binary(M, utf8), Names) end, [Mod1, Mod2, Mod3])
    end),

    %% Verify all 3 modules were persisted to disk
    ?assert(filelib:is_file(MetaFile)),
    {ok, Binary} = file:read_file(MetaFile),
    Map = json:decode(Binary),
    PersistedModules = maps:get(<<"loaded_modules">>, Map, []),
    PersistedNames = [maps:get(<<"name">>, E) || E <- PersistedModules, is_map(E)],
    ?assert(lists:member(atom_to_binary(Mod1, utf8), PersistedNames)),
    ?assert(lists:member(atom_to_binary(Mod2, utf8), PersistedNames)),
    ?assert(lists:member(atom_to_binary(Mod3, utf8), PersistedNames)),

    %% Cleanup
    gen_server:stop(Pid),
    _ = file:delete(MetaFile),
    _ = file:del_dir(MetaDir).

%%% Run mode tests (mode => run)

run_mode_no_disk_write_test() ->
    %% In run mode (mode => run), no entry should be written to ~/.beamtalk/workspaces/
    WsId = <<"run_mode_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    %% Mirror beamtalk_workspace_meta's metadata path computation exactly.
    MetaFile = metadata_path_for(WsId),

    %% Ensure no leftover file
    _ = file:delete(MetaFile),

    stop_if_running(),

    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"/bt_test/run_mode">>,
        created_at => erlang:system_time(second),
        mode => run
    }),

    %% Register a module and wait longer than the debounce window
    ok = beamtalk_workspace_meta:register_module(lists),
    %% sleep: asserts-nothing-happens window (debounce is 2s); nothing to wait for
    timer:sleep(2500),

    %% No file should have been written
    ?assertNot(filelib:is_file(MetaFile)),

    gen_server:stop(Pid).

release_mode_no_disk_write_test() ->
    %% ADR 0125 §1.4: release mode, like run mode, writes no workspace
    %% artifacts to disk.
    WsId = <<"release_mode_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => undefined,
        created_at => erlang:system_time(second),
        mode => release
    }),
    ok = beamtalk_workspace_meta:register_module(lists),
    %% sleep: asserts-nothing-happens window (debounce is 2s); nothing to wait for
    timer:sleep(2500),
    ?assertNot(filelib:is_file(MetaFile)),
    gen_server:stop(Pid).

removed_repl_key_fails_loudly_test() ->
    %% The removed `repl => boolean()` key must not be silently ignored — a
    %% stale caller would otherwise fall into workspace mode and write to disk.
    stop_if_running(),
    OldTrap = process_flag(trap_exit, true),
    try
        ?assertMatch(
            {error, {{bad_config, {removed_key, repl, use_mode}}, _}},
            beamtalk_workspace_meta:start_link(#{
                workspace_id => <<"removed_repl_key">>,
                created_at => erlang:system_time(second),
                repl => false
            })
        )
    after
        process_flag(trap_exit, OldTrap)
    end.

run_mode_metadata_accessible_test() ->
    %% Even in run mode, get_metadata/0 must work normally
    WsId = <<"run_meta_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,

    stop_if_running(),

    {ok, Pid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WsId,
        project_path => <<"/bt_test/run_meta">>,
        created_at => erlang:system_time(second),
        mode => run
    }),

    {ok, Meta} = beamtalk_workspace_meta:get_metadata(),
    ?assertEqual(WsId, maps:get(workspace_id, Meta)),
    ?assertEqual(<<"/bt_test/run_meta">>, maps:get(project_path, Meta)),

    gen_server:stop(Pid).

%%% ADR 0082 Phase 4: workspace-scoped settings (autoflush)

settings_get_returns_default_when_unset_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    %% Never-set key returns the caller's default.
    ?assertEqual(false, beamtalk_workspace_meta:get_setting(autoflush, false)),
    ?assertEqual(<<"x">>, beamtalk_workspace_meta:get_setting(any_key, <<"x">>)),
    gen_server:stop(Pid).

settings_set_then_get_roundtrips_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    ok = beamtalk_workspace_meta:set_setting(autoflush, true),
    ?assertEqual(true, beamtalk_workspace_meta:get_setting(autoflush, false)),
    ok = beamtalk_workspace_meta:set_setting(autoflush, false),
    ?assertEqual(false, beamtalk_workspace_meta:get_setting(autoflush, true)),
    gen_server:stop(Pid).

settings_survive_restart_test() ->
    %% A boolean setting persisted on shutdown must be re-readable after restart.
    stop_if_running(),
    WsId = <<"settings_persist_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    %% Clean up any leftover metadata from a prior run with a colliding id.
    _ = file:delete(MetaFile),
    try
        Init = #{
            workspace_id => WsId,
            project_path => <<"/bt_test/settings">>,
            created_at => erlang:system_time(second)
        },
        {ok, Pid1} = beamtalk_workspace_meta:start_link(Init),
        ok = beamtalk_workspace_meta:set_setting(autoflush, true),
        %% Force a synchronous persist by stopping the gen_server — `terminate/2`
        %% calls `persist_metadata_to_disk/1` (the debounced timer path could
        %% leave the test racing, so we use the deterministic shutdown path).
        gen_server:stop(Pid1),
        beamtalk_test_wait:dead(Pid1),
        {ok, Pid2} = beamtalk_workspace_meta:start_link(Init),
        ?assertEqual(true, beamtalk_workspace_meta:get_setting(autoflush, false)),
        gen_server:stop(Pid2)
    after
        _ = file:delete(MetaFile)
    end.

%%% BT-5014: metadata.json has two writers (Rust CLI, this server)

schema_fixture() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_workspace",
        "test",
        "fixtures",
        "workspace_metadata_schema.json"
    ]).

%% Start the server over a metadata.json seeded from `Seed`, deliver
%% `persist_to_disk` directly (no debounce wait) and return the decoded file.
persist_over(WsId, Seed) ->
    stop_if_running(),
    MetaFile = metadata_path_for(WsId),
    ok = filelib:ensure_dir(MetaFile),
    ok = file:write_file(MetaFile, iolist_to_binary(json:encode(Seed))),
    try
        {ok, Pid} = beamtalk_workspace_meta:start_link(#{
            workspace_id => WsId,
            project_path => <<"/bt_test/fixture_project">>,
            created_at => 1700000000
        }),
        Pid ! persist_to_disk,
        ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
        {ok, Bin} = file:read_file(MetaFile),
        gen_server:stop(Pid),
        beamtalk_test_wait:dead(Pid),
        json:decode(Bin)
    after
        _ = file:delete(MetaFile)
    end.

%% BT-5422: the file names the node as soon as the server is up, before any
%% debounced persist, so a client that reads it right after the CLI returns
%% (`bin/server <id>`) finds `node_name`.
init_persists_node_name_immediately_test() ->
    stop_if_running(),
    WsId = <<"init_persist_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    ok = filelib:ensure_dir(MetaFile),
    %% What the CLI writes before it starts the node: no node_name.
    Seed = #{
        <<"workspace_id">> => WsId,
        <<"created_at">> => 1700000000,
        <<"project_path">> => <<"/bt_test/fixture_project">>,
        <<"project_fingerprint">> => <<"fixture_pkg">>
    },
    ok = file:write_file(MetaFile, iolist_to_binary(json:encode(Seed))),
    try
        {ok, Pid} = beamtalk_workspace_meta:start_link(#{
            workspace_id => WsId,
            project_path => <<"/bt_test/fixture_project">>,
            created_at => 1700000000
        }),
        %% No persist_to_disk message and no wait: start_link/1 has returned.
        {ok, Bin} = file:read_file(MetaFile),
        gen_server:stop(Pid),
        beamtalk_test_wait:dead(Pid),
        Persisted = json:decode(Bin),
        ?assertEqual(atom_to_binary(node(), utf8), maps:get(<<"node_name">>, Persisted, missing)),
        %% BT-7347: lists of workspaces show the version from here.
        ?assertEqual(
            beamtalk_version:app_vsn(beamtalk_runtime),
            maps:get(<<"beamtalk_version">>, Persisted, missing)
        ),
        %% BT-7348: and of which run it is.
        ?assertEqual(
            list_to_integer(os:getpid()),
            maps:get(<<"beamtalk_version_pid">>, Persisted, missing)
        ),
        ?assertEqual(<<"fixture_pkg">>, maps:get(<<"project_fingerprint">>, Persisted))
    after
        _ = file:delete(MetaFile)
    end.

an_idle_stop_is_written_down_with_its_process_test() ->
    stop_if_running(),
    WsId = <<"idle_stop_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    Read = fun() ->
        {ok, Bin} = file:read_file(MetaFile),
        maps:get(<<"idle_stop_pid">>, json:decode(Bin), missing)
    end,
    try
        {ok, Pid} = beamtalk_workspace_meta:start_link(#{
            workspace_id => WsId, created_at => 1700000000
        }),
        ?assertEqual(missing, Read()),
        ok = beamtalk_workspace_meta:stopping_idle(),
        ?assertEqual(list_to_integer(os:getpid()), Read()),
        gen_server:stop(Pid),
        beamtalk_test_wait:dead(Pid),
        ?assertEqual(ok, beamtalk_workspace_meta:stopping_idle()),
        {ok, Later} = beamtalk_workspace_meta:start_link(#{
            workspace_id => WsId, created_at => 1700000000
        }),
        ?assertEqual(missing, Read()),
        gen_server:stop(Later),
        beamtalk_test_wait:dead(Later)
    after
        _ = file:delete(MetaFile)
    end.

persist_preserves_keys_it_does_not_own_test() ->
    #{<<"sample">> := Sample, <<"erlang_owned">> := ErlangOwned} = schema_fixture(),
    WsId = <<"schema_fixture_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    Persisted = persist_over(WsId, Sample#{<<"workspace_id">> => WsId}),
    %% Rust-owned key and a key from a future writer survive the Erlang persist.
    ?assertEqual(<<"fixture_pkg">>, maps:get(<<"project_fingerprint">>, Persisted)),
    ?assertEqual(#{<<"kept">> => true}, maps:get(<<"unknown_future_key">>, Persisted)),
    %% Every key this writer owns is present.
    [?assert(maps:is_key(K, Persisted), K) || K <- ErlangOwned].

persist_keeps_recorded_project_path_when_unknown_test() ->
    %% A server started without a project_path must not erase the CLI's.
    stop_if_running(),
    #{<<"sample">> := Sample} = schema_fixture(),
    WsId = <<"schema_nopath_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    ok = filelib:ensure_dir(MetaFile),
    ok = file:write_file(
        MetaFile, iolist_to_binary(json:encode(Sample#{<<"workspace_id">> => WsId}))
    ),
    try
        {ok, Pid} = beamtalk_workspace_meta:start_link(#{
            workspace_id => WsId, created_at => 1700000000
        }),
        Pid ! persist_to_disk,
        ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
        {ok, Bin} = file:read_file(MetaFile),
        gen_server:stop(Pid),
        beamtalk_test_wait:dead(Pid),
        ?assertEqual(
            <<"/bt_test/fixture_project">>,
            maps:get(<<"project_path">>, json:decode(Bin))
        )
    after
        _ = file:delete(MetaFile)
    end.

settings_get_returns_default_in_run_mode_test() ->
    %% No gen_server running ⇒ get_setting/2 must return the default rather
    %% than crash, mirroring the other graceful-on-noproc accessors.
    stop_if_running(),
    ?assertEqual(false, beamtalk_workspace_meta:get_setting(autoflush, false)),
    ?assertEqual(123, beamtalk_workspace_meta:get_setting(any_key, 123)).

settings_set_in_run_mode_is_noop_test() ->
    %% No gen_server running ⇒ set_setting/2 must succeed (returns ok) without
    %% spawning a server, so caller code that runs in non-workspace contexts
    %% (release nodes, test harnesses) is safe.
    stop_if_running(),
    ?assertEqual(ok, beamtalk_workspace_meta:set_setting(autoflush, true)).

%%% class_removed cast triggered by classRemoveFromSystemByName

class_removed_cast_unregisters_module_test() ->
    %% Verify that casting {unregister_module, Module} to beamtalk_workspace_meta
    %% (which is what publish_class_removed/2 does) removes the module entry.
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    % elp:fixme W0023 intentional atom creation
    ModuleName = list_to_atom(
        "bt1242_meta_" ++ beamtalk_test_unique:id()
    ),
    ok = beamtalk_workspace_meta:register_module(ModuleName),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    {ok, Modules1} = beamtalk_workspace_meta:loaded_modules(),
    ?assert(lists:keymember(ModuleName, 1, Modules1)),

    %% Simulate the direct cast from publish_class_removed/2
    gen_server:cast(beamtalk_workspace_meta, {unregister_module, ModuleName}),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    {ok, Modules2} = beamtalk_workspace_meta:loaded_modules(),
    ?assertNot(lists:keymember(ModuleName, 1, Modules2)),

    gen_server:stop(Pid).

%%% file mtime tracking (set/get/clear/remove)

set_get_file_mtimes_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    %% Initially empty.
    ?assertEqual({ok, #{}}, beamtalk_workspace_meta:get_file_mtimes()),

    Mtime1 = {{2026, 1, 1}, {12, 0, 0}},
    Mtime2 = {{2026, 2, 2}, {9, 30, 15}},
    ok = beamtalk_workspace_meta:set_file_mtime("/bt_test/a.bt", Mtime1),
    ok = beamtalk_workspace_meta:set_file_mtime("/bt_test/b.bt", Mtime2),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),

    {ok, Mtimes} = beamtalk_workspace_meta:get_file_mtimes(),
    ?assertEqual(Mtime1, maps:get("/bt_test/a.bt", Mtimes)),
    ?assertEqual(Mtime2, maps:get("/bt_test/b.bt", Mtimes)),
    ?assertEqual(2, map_size(Mtimes)),

    gen_server:stop(Pid).

remove_file_mtime_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    Mtime = {{2026, 1, 1}, {12, 0, 0}},
    ok = beamtalk_workspace_meta:set_file_mtime("/bt_test/a.bt", Mtime),
    ok = beamtalk_workspace_meta:set_file_mtime("/bt_test/b.bt", Mtime),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),

    ok = beamtalk_workspace_meta:remove_file_mtime("/bt_test/a.bt"),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    {ok, Mtimes} = beamtalk_workspace_meta:get_file_mtimes(),
    ?assertEqual(false, maps:is_key("/bt_test/a.bt", Mtimes)),
    ?assert(maps:is_key("/bt_test/b.bt", Mtimes)),

    gen_server:stop(Pid).

clear_file_mtimes_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    Mtime = {{2026, 1, 1}, {12, 0, 0}},
    ok = beamtalk_workspace_meta:set_file_mtime("/bt_test/a.bt", Mtime),
    ok = beamtalk_workspace_meta:set_file_mtime("/bt_test/b.bt", Mtime),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    {ok, Before} = beamtalk_workspace_meta:get_file_mtimes(),
    ?assertEqual(2, map_size(Before)),

    ok = beamtalk_workspace_meta:clear_file_mtimes(),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    ?assertEqual({ok, #{}}, beamtalk_workspace_meta:get_file_mtimes()),

    gen_server:stop(Pid).

set_file_mtime_when_not_started_test() ->
    stop_if_running(),
    %% No server: cast helpers must return ok without crashing.
    ?assertEqual(ok, beamtalk_workspace_meta:set_file_mtime("/x.bt", {{2026, 1, 1}, {0, 0, 0}})).

clear_file_mtimes_when_not_started_test() ->
    stop_if_running(),
    ?assertEqual(ok, beamtalk_workspace_meta:clear_file_mtimes()).

remove_file_mtime_when_not_started_test() ->
    stop_if_running(),
    ?assertEqual(ok, beamtalk_workspace_meta:remove_file_mtime("/x.bt")).

get_file_mtimes_when_not_started_test() ->
    stop_if_running(),
    ?assertEqual({error, not_started}, beamtalk_workspace_meta:get_file_mtimes()).

%%% package name detection

get_package_name_when_not_started_test() ->
    stop_if_running(),
    %% No server: must return undefined gracefully.
    ?assertEqual(undefined, beamtalk_workspace_meta:get_package_name()).

get_package_name_undefined_without_root_package_test() ->
    %% No launcher recorded a root package => package name undefined.
    stop_if_running(),
    with_root_package(unset, fun() ->
        {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
        ?assertEqual(undefined, beamtalk_workspace_meta:get_package_name()),
        {ok, Meta} = beamtalk_workspace_meta:get_metadata(),
        ?assertEqual(undefined, maps:get(package_name, Meta)),
        gen_server:stop(Pid)
    end).

get_package_name_read_from_root_package_env_test() ->
    %% BT-3651: the name is the launcher-recorded `root_package` runtime fact,
    %% not parsed from beamtalk.toml (which need not even exist).
    stop_if_running(),
    with_root_package(<<"my_package">>, fun() ->
        {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
        ?assertEqual(<<"my_package">>, beamtalk_workspace_meta:get_package_name()),
        {ok, Meta} = beamtalk_workspace_meta:get_metadata(),
        ?assertEqual(<<"my_package">>, maps:get(package_name, Meta)),
        gen_server:stop(Pid)
    end).

get_package_name_undefined_when_root_package_ambiguous_test() ->
    stop_if_running(),
    with_root_package(ambiguous, fun() ->
        {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
        ?assertEqual(undefined, beamtalk_workspace_meta:get_package_name()),
        gen_server:stop(Pid)
    end).

with_root_package(Value, Fun) ->
    Old = application:get_env(beamtalk_runtime, root_package),
    case Value of
        unset -> application:unset_env(beamtalk_runtime, root_package);
        _ -> application:set_env(beamtalk_runtime, root_package, Value)
    end,
    try
        Fun()
    after
        case Old of
            {ok, V} -> application:set_env(beamtalk_runtime, root_package, V);
            undefined -> application:unset_env(beamtalk_runtime, root_package)
        end
    end.

%%% Unknown request + code_change coverage

unknown_call_returns_error_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    ?assertEqual(
        {error, unknown_request},
        gen_server:call(beamtalk_workspace_meta, some_bogus_request)
    ),
    gen_server:stop(Pid).

unknown_cast_is_ignored_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    %% An unknown cast must not crash the server.
    gen_server:cast(beamtalk_workspace_meta, some_bogus_cast),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    ?assert(is_process_alive(Pid)),
    gen_server:stop(Pid).

unknown_info_is_ignored_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),
    %% An unknown info message must not crash the server.
    Pid ! some_bogus_info,
    ok = beamtalk_test_wait:sync(Pid),
    ?assert(is_process_alive(Pid)),
    gen_server:stop(Pid).

code_change_returns_state_test() ->
    stop_if_running(),
    {ok, State} = beamtalk_workspace_meta:init(test_metadata()),
    ?assertEqual({ok, State}, beamtalk_workspace_meta:code_change(old_vsn, State, extra)).

%%% Settings persistence of integer and binary values (whitelist coverage)

settings_int_and_binary_survive_restart_test() ->
    %% persistable_setting_value/1 whitelists boolean, integer, binary. Exercise
    %% the integer and binary branches via a persist/restore round-trip.
    stop_if_running(),
    WsId = <<"settings_int_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    try
        Init = #{
            workspace_id => WsId,
            project_path => <<"/bt_test/settings_int">>,
            created_at => erlang:system_time(second)
        },
        {ok, Pid1} = beamtalk_workspace_meta:start_link(Init),
        ok = beamtalk_workspace_meta:set_setting(max_depth, 42),
        ok = beamtalk_workspace_meta:set_setting(label, <<"hello">>),
        %% A non-whitelisted value (list) must be dropped from persistence but
        %% still readable in-memory before restart.
        ok = beamtalk_workspace_meta:set_setting(weird, [1, 2, 3]),
        ?assertEqual([1, 2, 3], beamtalk_workspace_meta:get_setting(weird, none)),
        gen_server:stop(Pid1),
        beamtalk_test_wait:dead(Pid1),
        {ok, Pid2} = beamtalk_workspace_meta:start_link(Init),
        ?assertEqual(42, beamtalk_workspace_meta:get_setting(max_depth, none)),
        ?assertEqual(<<"hello">>, beamtalk_workspace_meta:get_setting(label, none)),
        %% The non-whitelisted list value was not persisted ⇒ default returned.
        ?assertEqual(none, beamtalk_workspace_meta:get_setting(weird, none)),
        gen_server:stop(Pid2)
    after
        _ = file:delete(MetaFile)
    end.

%%% git repo prefix cache (set/get, project-path invalidation)

git_prefix_cache_roundtrips_test() ->
    stop_if_running(),
    {ok, Pid} = beamtalk_workspace_meta:start_link(test_metadata()),

    %% Never-set ⇒ miss.
    ?assertEqual(miss, beamtalk_workspace_meta:get_git_prefix(<<"/bt_test/proj">>)),

    %% After caching, the exact project path resolves to the stored prefix.
    ok = beamtalk_workspace_meta:set_git_prefix(<<"/bt_test/proj">>, <<"/bt_test/repo">>),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    ?assertEqual(
        {ok, <<"/bt_test/repo">>},
        beamtalk_workspace_meta:get_git_prefix(<<"/bt_test/proj">>)
    ),

    %% A different project path misses — the cache self-invalidates on project
    %% switch rather than returning a stale prefix.
    ?assertEqual(miss, beamtalk_workspace_meta:get_git_prefix(<<"/bt_test/other">>)),

    %% Re-caching under a new project path overwrites the single entry.
    ok = beamtalk_workspace_meta:set_git_prefix(<<"/bt_test/other">>, <<"/bt_test/other_repo">>),
    ok = beamtalk_test_wait:sync(beamtalk_workspace_meta),
    ?assertEqual(
        {ok, <<"/bt_test/other_repo">>},
        beamtalk_workspace_meta:get_git_prefix(<<"/bt_test/other">>)
    ),
    ?assertEqual(miss, beamtalk_workspace_meta:get_git_prefix(<<"/bt_test/proj">>)),

    gen_server:stop(Pid).

git_prefix_cache_not_persisted_test() ->
    %% The toplevel cache is derived state living only in ETS — it must never be
    %% written to metadata.json, so it cannot be restored stale across restarts
    %% (or across machines, where the cached path would not exist).
    stop_if_running(),
    WsId = <<"gittop_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    try
        Init = #{
            workspace_id => WsId,
            project_path => <<"/bt_test/gittop">>,
            created_at => erlang:system_time(second)
        },
        {ok, Pid} = beamtalk_workspace_meta:start_link(Init),
        %% Distinctive token unlikely to occur elsewhere in the metadata blob.
        ok = beamtalk_workspace_meta:set_git_prefix(
            <<"/bt_test/gittop">>, <<"/bt_test/repo_toplevel_token">>
        ),
        %% terminate/2 persists synchronously on stop.
        gen_server:stop(Pid),
        beamtalk_test_wait:dead(Pid),
        ?assert(filelib:is_file(MetaFile)),
        {ok, Bin} = file:read_file(MetaFile),
        ?assertEqual(nomatch, binary:match(Bin, <<"repo_toplevel_token">>))
    after
        _ = file:delete(MetaFile)
    end.

git_prefix_cache_miss_when_not_started_test() ->
    stop_if_running(),
    %% No server: lookup gracefully misses rather than crashing.
    ?assertEqual(miss, beamtalk_workspace_meta:get_git_prefix(<<"/x">>)).

set_git_prefix_when_not_started_test() ->
    stop_if_running(),
    %% No server: the cast helper returns ok without spawning a server.
    ?assertEqual(ok, beamtalk_workspace_meta:set_git_prefix(<<"/x">>, <<"/y">>)).

%%% Class source persistence round-trip (covers class_sources restore branch)

%% a class_sources entry survives restore only when its class
%% resolves to a currently-loaded module (here: an in-process gen_server
%% restart, so the fake module stays loaded across it, same as a real .bt
%% class would after a supervisor-restart rather than a full VM restart).
class_source_survives_restart_when_module_loaded_test() ->
    stop_if_running(),
    WsId = <<"clssrc_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    ModuleAtom = load_fake_class_module('Bt3108Foo'),
    try
        Init = #{
            workspace_id => WsId,
            project_path => <<"/bt_test/clssrc">>,
            created_at => erlang:system_time(second)
        },
        {ok, Pid1} = beamtalk_workspace_meta:start_link(Init),
        Source = "Object subclass: Bt3108Foo [\n  bar => 1\n]\n",
        ok = beamtalk_workspace_meta:register_module(ModuleAtom),
        ok = beamtalk_workspace_meta:set_class_source(<<"Bt3108Foo">>, Source),
        gen_server:stop(Pid1),
        beamtalk_test_wait:dead(Pid1),
        {ok, Pid2} = beamtalk_workspace_meta:start_link(Init),
        ?assertEqual(Source, beamtalk_workspace_meta:get_class_source(<<"Bt3108Foo">>)),
        gen_server:stop(Pid2)
    after
        _ = file:delete(MetaFile),
        beamtalk_test_module:unload(ModuleAtom)
    end.

%% a class_sources entry for a class in a
%% *packaged* project — the common case, not an edge case — survives restore.
%% Its module is registered under the package-qualified bt@{pkg}@{snake} name
%% (the compiler port's module_name_for_path shape for a src/-located file),
%% not the unqualified bt@{snake} name; class_module_loaded/2 finds it through
%% the class's live metadata row.
class_source_survives_restart_for_packaged_project_test() ->
    stop_if_running(),
    ProjectDir = filename:join(
        temp_dir_meta(),
        "bt-meta-pkg-" ++ beamtalk_test_unique:id()
    ),
    ok = filelib:ensure_path(ProjectDir),
    ok = file:write_file(
        filename:join(ProjectDir, "beamtalk.toml"),
        <<"[package]\nname = \"bt3108pkg\"\n">>
    ),
    ProjectPath = list_to_binary(ProjectDir),
    application:set_env(beamtalk_runtime, root_package, <<"bt3108pkg">>),
    WsId = <<"clssrc_pkg_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    ModuleAtom = load_fake_class_module_qualified('Bt3108Pkg', <<"bt3108pkg">>),
    ok = beamtalk_class_metadata:new(),
    ok = beamtalk_test_class_row:insert('Bt3108Pkg', ModuleAtom, [], 'Object', false),
    try
        Init = #{
            workspace_id => WsId,
            project_path => ProjectPath,
            created_at => erlang:system_time(second)
        },
        {ok, Pid1} = beamtalk_workspace_meta:start_link(Init),
        Source = "Object subclass: Bt3108Pkg [\n  bar => 1\n]\n",
        ok = beamtalk_workspace_meta:register_module(ModuleAtom),
        ok = beamtalk_workspace_meta:set_class_source(<<"Bt3108Pkg">>, Source),
        gen_server:stop(Pid1),
        beamtalk_test_wait:dead(Pid1),
        {ok, Pid2} = beamtalk_workspace_meta:start_link(Init),
        ?assertEqual(Source, beamtalk_workspace_meta:get_class_source(<<"Bt3108Pkg">>)),
        gen_server:stop(Pid2)
    after
        application:unset_env(beamtalk_runtime, root_package),
        _ = beamtalk_test_class_row:delete('Bt3108Pkg'),
        _ = file:delete(MetaFile),
        _ = file:del_dir_r(ProjectDir),
        beamtalk_test_module:unload(ModuleAtom)
    end.

%% BT-4868: a class in a src/ SUBDIRECTORY (module bt@{pkg}@util@{snake}) used to
%% fail class_module_loaded's class-name-only derivation and be dropped on
%% restore. Reading the class's live module from metadata covers every shape the
%% loader's naming rule can produce, with no second copy of that rule here.
class_source_survives_restart_for_subdirectory_class_test() ->
    stop_if_running(),
    WsId = <<"clssrc_sub_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    ModuleAtom = load_fake_class_module_qualified(
        'Bt4868Sub', <<"bt4868pkg">>, "util@bt4868_sub_file"
    ),
    ok = beamtalk_class_metadata:new(),
    ok = beamtalk_test_class_row:insert('Bt4868Sub', ModuleAtom, [], 'Object', false),
    try
        Init = #{
            workspace_id => WsId,
            project_path => <<"/bt_test/clssrc_sub">>,
            created_at => erlang:system_time(second)
        },
        {ok, Pid1} = beamtalk_workspace_meta:start_link(Init),
        Source = "Object subclass: Bt4868Sub [\n  bar => 1\n]\n",
        ok = beamtalk_workspace_meta:register_module(ModuleAtom),
        ok = beamtalk_workspace_meta:set_class_source(<<"Bt4868Sub">>, Source),
        gen_server:stop(Pid1),
        beamtalk_test_wait:dead(Pid1),
        {ok, Pid2} = beamtalk_workspace_meta:start_link(Init),
        ?assertEqual(Source, beamtalk_workspace_meta:get_class_source(<<"Bt4868Sub">>)),
        gen_server:stop(Pid2)
    after
        _ = beamtalk_test_class_row:delete('Bt4868Sub'),
        _ = file:delete(MetaFile),
        _ = code:purge(ModuleAtom),
        _ = code:delete(ModuleAtom)
    end.

%% a class_sources entry whose class never resolves to a loaded
%% module (no register_module call, module never compiled/loaded this
%% session) is dropped on restore rather than served as if still current.
class_source_dropped_when_module_not_loaded_test() ->
    stop_if_running(),
    WsId = <<"clssrc_gone_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    %% Ensure the class-name atom itself exists (so restore gets past
    %% safe_existing_atom/1) without ever loading a module for it — isolates
    %% "atom exists but module isn't loaded" from "atom never existed".
    % elp:fixme W0023 intentional atom creation
    ClassAtom = list_to_atom(
        "Bt3108Gone" ++ beamtalk_test_unique:id()
    ),
    ClassBin = atom_to_binary(ClassAtom, utf8),
    try
        Init = #{
            workspace_id => WsId,
            project_path => <<"/bt_test/clssrc_gone">>,
            created_at => erlang:system_time(second)
        },
        {ok, Pid1} = beamtalk_workspace_meta:start_link(Init),
        Source = "Object subclass: " ++ atom_to_list(ClassAtom) ++ " [\n  bar => 1\n]\n",
        ok = beamtalk_workspace_meta:set_class_source(ClassBin, Source),
        gen_server:stop(Pid1),
        beamtalk_test_wait:dead(Pid1),
        {ok, Pid2} = beamtalk_workspace_meta:start_link(Init),
        ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(ClassBin)),
        gen_server:stop(Pid2)
    after
        _ = file:delete(MetaFile)
    end.

%% a class_sources entry whose backing .bt file was edited (mtime
%% bumped) after metadata.json's own last-write snapshot is discarded on
%% restore, even though its module is still loaded — the persisted text can
%% no longer be trusted to match what's on disk.
class_source_dropped_when_source_file_newer_than_snapshot_test() ->
    stop_if_running(),
    WsId = <<"clssrc_stale_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    Tmp = filename:join(
        temp_dir_meta(), "bt-meta-clssrc-" ++ beamtalk_test_unique:id()
    ),
    ok = filelib:ensure_path(Tmp),
    SourceFile = filename:join(Tmp, "bt3108stale.bt"),
    ModuleAtom = load_fake_class_module('Bt3108Stale'),
    try
        ok = file:write_file(SourceFile, <<"Object subclass: Bt3108Stale [\n  bar => 1\n]\n">>),
        Init = #{
            workspace_id => WsId,
            project_path => <<"/bt_test/clssrc_stale">>,
            created_at => erlang:system_time(second)
        },
        {ok, Pid1} = beamtalk_workspace_meta:start_link(Init),
        Source = "Object subclass: Bt3108Stale [\n  bar => 1\n]\n",
        ok = beamtalk_workspace_meta:register_module(ModuleAtom, SourceFile),
        ok = beamtalk_workspace_meta:set_class_source(<<"Bt3108Stale">>, Source),
        %% terminate/2 persists synchronously, so metadata.json's mtime is
        %% pinned to "now" the moment gen_server:stop/1 returns.
        gen_server:stop(Pid1),
        beamtalk_test_wait:dead(Pid1),
        %% Bump the source file's mtime strictly past metadata.json's.
        {ok, MetaFileInfo} = file:read_file_info(MetaFile),
        NewerMtime = calendar:gregorian_seconds_to_datetime(
            calendar:datetime_to_gregorian_seconds(MetaFileInfo#file_info.mtime) + 10
        ),
        ok = file:write_file_info(SourceFile, MetaFileInfo#file_info{mtime = NewerMtime}),
        {ok, Pid2} = beamtalk_workspace_meta:start_link(Init),
        ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"Bt3108Stale">>)),
        gen_server:stop(Pid2)
    after
        _ = file:delete(MetaFile),
        _ = file:del_dir_r(Tmp),
        beamtalk_test_module:unload(ModuleAtom)
    end.

%%% loaded_modules entries are also validated against code:is_loaded
%%% on restore, not just restored on the strength of their atom still existing.

loaded_modules_dropped_when_module_not_loaded_test() ->
    stop_if_running(),
    WsId = <<"ldmod_gone_", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    MetaFile = metadata_path_for(WsId),
    _ = file:delete(MetaFile),
    % elp:fixme W0023 intentional atom creation
    ModuleAtom = list_to_atom(
        "bt3108_unloaded_" ++ beamtalk_test_unique:id()
    ),
    try
        Init = #{
            workspace_id => WsId,
            project_path => <<"/bt_test/ldmod_gone">>,
            created_at => erlang:system_time(second)
        },
        {ok, Pid1} = beamtalk_workspace_meta:start_link(Init),
        %% Registered, but no module code was ever compiled/loaded for this atom.
        ok = beamtalk_workspace_meta:register_module(ModuleAtom),
        gen_server:stop(Pid1),
        beamtalk_test_wait:dead(Pid1),
        {ok, Pid2} = beamtalk_workspace_meta:start_link(Init),
        {ok, Modules} = beamtalk_workspace_meta:loaded_modules(),
        ?assertNot(lists:keymember(ModuleAtom, 1, Modules)),
        gen_server:stop(Pid2)
    after
        _ = file:delete(MetaFile)
    end.

%% Cross-platform absolute temp dir (AGENTS.md: never hardcode /tmp in tests).
temp_dir_meta() ->
    unicode:characters_to_list(element(2, beamtalk_file:'tempDirectory'())).

%% Block until the wall clock (seconds resolution) is past `Last`.
wait_clock_tick(Last) ->
    beamtalk_test_wait:until(fun() -> erlang:system_time(second) > Last end, 3000, 10).

%% Names of the modules persisted in the metadata file; [] if unreadable/partial.
persisted_module_names(MetaFile) ->
    try
        {ok, Binary} = file:read_file(MetaFile),
        Map = json:decode(Binary),
        [maps:get(<<"name">>, E) || E <- maps:get(<<"loaded_modules">>, Map, []), is_map(E)]
    catch
        _:_ -> []
    end.
