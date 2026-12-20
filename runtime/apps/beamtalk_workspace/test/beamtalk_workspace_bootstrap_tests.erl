%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_bootstrap_tests).

-moduledoc """
Unit tests for beamtalk_workspace_bootstrap module (ADR 0019 Phase 2).

Tests the bootstrap worker: value-singleton wiring (none since ADR 0129) and
project module activation.
""".
-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% Test helpers
%%====================================================================

ensure_runtime() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime).

cleanup_singleton(Name) ->
    case erlang:whereis(Name) of
        undefined ->
            ok;
        Pid ->
            unlink(Pid),
            gen_server:stop(Pid, normal, 1000),
            beamtalk_test_wait:dead(Pid)
    end.

cleanup_bootstrap() ->
    case erlang:whereis(beamtalk_workspace_bootstrap) of
        undefined ->
            ok;
        Pid ->
            unlink(Pid),
            gen_server:stop(Pid, normal, 1000),
            beamtalk_test_wait:dead(Pid)
    end.

cleanup_all() ->
    cleanup_bootstrap(),
    cleanup_singleton('Transcript'),
    cleanup_singleton('Workspace').

%%====================================================================
%% Tests
%%====================================================================

%% Test that bootstrap handles missing singletons gracefully
bootstrap_missing_singleton_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                {ok, _} = beamtalk_workspace_bootstrap:start_link(),
                ok
            end)
        ]
    end}.

%% Test that DOWN from unknown monitor ref is ignored
unknown_monitor_down_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                {ok, BPid} = beamtalk_workspace_bootstrap:start_link(),
                %% Send a DOWN message with a bogus monitor ref
                FakeRef = make_ref(),
                BPid ! {'DOWN', FakeRef, process, self(), normal},
                ok = beamtalk_test_wait:sync(BPid),
                %% Bootstrap should still be alive and responsive
                ?assert(is_process_alive(BPid)),
                ?assertEqual(ok, gen_server:call(BPid, ping))
            end)
        ]
    end}.

%% Test that handle_call returns ok for unknown messages
handle_call_returns_ok_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                {ok, BPid} = beamtalk_workspace_bootstrap:start_link(),
                ?assertEqual(ok, gen_server:call(BPid, some_unknown_message)),
                ?assert(is_process_alive(BPid))
            end)
        ]
    end}.

%% Test that handle_cast is a noop
handle_cast_noop_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                {ok, BPid} = beamtalk_workspace_bootstrap:start_link(),
                gen_server:cast(BPid, some_unknown_cast),
                ok = beamtalk_test_wait:sync(BPid),
                ?assert(is_process_alive(BPid))
            end)
        ]
    end}.

%% Test that unknown info messages are ignored
unknown_info_ignored_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                {ok, BPid} = beamtalk_workspace_bootstrap:start_link(),
                BPid ! {some, random, message},
                ok = beamtalk_test_wait:sync(BPid),
                ?assert(is_process_alive(BPid))
            end)
        ]
    end}.

%% Test that terminate returns ok
terminate_ok_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                {ok, BPid} = beamtalk_workspace_bootstrap:start_link(),
                ?assert(is_process_alive(BPid)),
                gen_server:stop(BPid, normal, 1000),
                beamtalk_test_wait:dead(BPid),
                ?assertNot(is_process_alive(BPid))
            end)
        ]
    end}.

%%====================================================================
%% Tests for project module discovery
%%====================================================================

%% Test that find_bt_modules_in_dir returns bt@* modules from a directory.
find_bt_modules_returns_project_modules_test() ->
    Dir = make_temp_beam_dir([
        "bt@MyClass.beam",
        "bt@AnotherClass.beam",
        "other_module.beam"
    ]),
    try
        Result = beamtalk_module_activation:find_bt_modules_in_dir(Dir),
        ?assertEqual(lists:sort(['bt@AnotherClass', 'bt@MyClass']), lists:sort(Result))
    after
        remove_temp_dir(Dir)
    end.

%% Test that find_bt_modules_in_dir excludes bt@stdlib@* modules.
find_bt_modules_excludes_stdlib_test() ->
    Dir = make_temp_beam_dir([
        "bt@MyClass.beam",
        "bt@stdlib@String.beam",
        "bt@stdlib@Integer.beam"
    ]),
    try
        Result = beamtalk_module_activation:find_bt_modules_in_dir(Dir),
        ?assertEqual(['bt@MyClass'], Result)
    after
        remove_temp_dir(Dir)
    end.

%% Test that find_bt_modules_in_dir returns [] for a nonexistent directory.
find_bt_modules_missing_dir_test() ->
    Result = beamtalk_module_activation:find_bt_modules_in_dir("/nonexistent/path/xyz"),
    ?assertEqual([], Result).

%% Test that find_bt_modules_in_dir returns [] for an empty directory.
find_bt_modules_empty_dir_test() ->
    Dir = make_temp_beam_dir([]),
    try
        Result = beamtalk_module_activation:find_bt_modules_in_dir(Dir),
        ?assertEqual([], Result)
    after
        remove_temp_dir(Dir)
    end.

%% Test that find_bt_modules_in_dir ignores non-.beam files.
find_bt_modules_ignores_non_beam_test() ->
    Dir = make_temp_beam_dir([
        "bt@MyClass.beam",
        "bt@MyClass.erl",
        "bt@MyClass.app"
    ]),
    try
        Result = beamtalk_module_activation:find_bt_modules_in_dir(Dir),
        ?assertEqual(['bt@MyClass'], Result)
    after
        remove_temp_dir(Dir)
    end.

%% Test that bootstrap starts without error even with no project modules on path.
bootstrap_starts_with_no_project_modules_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                {ok, BPid} = beamtalk_workspace_bootstrap:start_link(),
                ?assert(is_process_alive(BPid))
            end)
        ]
    end}.

%% Test that start_link/1 with a nonexistent project path starts without error.
bootstrap_start_link_with_nonexistent_path_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                %% A nonexistent path should not crash the bootstrap worker —
                %% find_bt_modules_in_dir returns [] for missing directories.
                {ok, BPid} = beamtalk_workspace_bootstrap:start_link(
                    <<"/nonexistent/project/path">>
                ),
                ?assert(is_process_alive(BPid))
            end)
        ]
    end}.

%%====================================================================
%% Integration test for full module activation path
%%====================================================================

%% Test that activate_project_modules/1 loads a compiled module, calls
%% register_class/0, and makes the class visible via the class registry.
activate_project_modules_registers_class_test_() ->
    {setup, fun() -> ensure_runtime() end,
        fun(_) ->
            cleanup_activation_test_class(),
            purge_activation_fixture_module()
        end,
        fun(_) ->
            [
                ?_test(begin
                    ModName = 'bt@BT748ActivationFixture',
                    ClassName = 'BT748ActivationFixture',
                    {ProjDir, EbinDir} = make_temp_project_dir(),
                    try
                        BeamBin = compile_activation_fixture(ModName, ClassName),
                        BeamFile = filename:join(EbinDir, "bt@BT748ActivationFixture.beam"),
                        ok = file:write_file(BeamFile, BeamBin),
                        ok = beamtalk_workspace_bootstrap:activate_project_modules(
                            list_to_binary(ProjDir)
                        ),
                        ?assertNotEqual(
                            undefined,
                            beamtalk_class_registry:whereis_class(ClassName)
                        ),
                        ?assertEqual({module, ModName}, code:ensure_loaded(ModName))
                    after
                        remove_temp_project_dir(ProjDir),
                        code:del_path(EbinDir)
                    end
                end)
            ]
        end}.

cleanup_activation_test_class() ->
    case beamtalk_class_registry:whereis_class('BT748ActivationFixture') of
        undefined ->
            ok;
        Pid ->
            gen_server:stop(Pid, normal, 1000),
            beamtalk_test_wait:dead(Pid)
    end.

purge_activation_fixture_module() ->
    beamtalk_test_module:unload('bt@BT748ActivationFixture'),
    ok.

make_temp_project_dir() ->
    Base = filename:join(
        beamtalk_test_fs:base_dir(),
        "beamtalk_proj_" ++ beamtalk_test_unique:id()
    ),
    ok = file:make_dir(Base),
    ok = file:make_dir(filename:join(Base, "_build")),
    ok = file:make_dir(filename:join([Base, "_build", "dev"])),
    EbinDir = filename:join([Base, "_build", "dev", "ebin"]),
    ok = file:make_dir(EbinDir),
    {Base, EbinDir}.

remove_temp_project_dir(Dir) ->
    EbinDir = filename:join([Dir, "_build", "dev", "ebin"]),
    BuildDevDir = filename:join([Dir, "_build", "dev"]),
    BuildDir = filename:join(Dir, "_build"),
    case file:list_dir(EbinDir) of
        {ok, Files} ->
            lists:foreach(fun(F) -> file:delete(filename:join(EbinDir, F)) end, Files);
        _ ->
            ok
    end,
    file:del_dir(EbinDir),
    file:del_dir(BuildDevDir),
    file:del_dir(BuildDir),
    file:del_dir(Dir),
    ok.

-doc """
Build a minimal bt@ module with register_class/0 using abstract forms.
The function calls beamtalk_object_class:start/2 to register the class.
""".
compile_activation_fixture(ModName, ClassName) ->
    compile_activation_fixture(ModName, ClassName, 'Object').

-doc """
Build a minimal bt@ module with register_class/0 and a specified superclass.
Also emits a -beamtalk_class([{ClassName, Superclass}]) attribute for
dependency-ordered loading.
""".
compile_activation_fixture(ModName, ClassName, Superclass) ->
    Forms = [
        {attribute, 1, module, ModName},
        {attribute, 2, export, [{register_class, 0}]},
        {attribute, 2, beamtalk_class, [{ClassName, Superclass}]},
        {function, 3, register_class, 0, [
            {clause, 3, [], [], [
                {'case', 4,
                    {call, 4, {remote, 4, {atom, 4, beamtalk_object_class}, {atom, 4, start}}, [
                        {atom, 4, ClassName},
                        {map, 4, [
                            {map_field_assoc, 4, {atom, 4, name}, {atom, 4, ClassName}},
                            {map_field_assoc, 4, {atom, 4, superclass}, {atom, 4, Superclass}},
                            {map_field_assoc, 4, {atom, 4, module}, {atom, 4, ModName}},
                            {map_field_assoc, 4, {atom, 4, instance_variables}, {nil, 4}},
                            {map_field_assoc, 4, {atom, 4, class_methods}, {map, 4, []}},
                            {map_field_assoc, 4, {atom, 4, instance_methods}, {map, 4, []}}
                        ]}
                    ]},
                    [
                        {clause, 5, [{tuple, 5, [{atom, 5, ok}, {var, 5, '_Pid'}]}], [], [
                            {atom, 5, ok}
                        ]},
                        {clause, 6, [{tuple, 6, [{atom, 6, error}, {var, 6, '_'}]}], [], [
                            {atom, 6, ok}
                        ]}
                    ]}
            ]}
        ]}
    ],
    {ModName, BeamBin} = beamtalk_test_module:compile(Forms),
    BeamBin.

%%====================================================================
%% Integration test for dependency-ordered activation
%%====================================================================

%% Test that activate_project_modules/1 sorts modules by superclass dependency
%% so that a parent class is loaded before a child class. We compile two fixture
%% modules: BT745Parent (extends Object) and BT745Child (extends BT745Parent).
%% Both must be registered after activation regardless of filesystem order.
activate_project_modules_dependency_order_test_() ->
    {setup, fun() -> ensure_runtime() end,
        fun(_) ->
            cleanup_bt745_classes(),
            purge_bt745_modules()
        end,
        fun(_) ->
            [
                ?_test(begin
                    ParentMod = 'bt@BT745Parent',
                    ChildMod = 'bt@BT745Child',
                    ParentClass = 'BT745Parent',
                    ChildClass = 'BT745Child',
                    {ProjDir, EbinDir} = make_temp_project_dir(),
                    try
                        ParentBin = compile_activation_fixture(ParentMod, ParentClass, 'Object'),
                        ChildBin = compile_activation_fixture(ChildMod, ChildClass, ParentClass),
                        %% Write child FIRST to maximize chance of wrong fs order
                        ok = file:write_file(
                            filename:join(EbinDir, "bt@BT745Child.beam"), ChildBin
                        ),
                        ok = file:write_file(
                            filename:join(EbinDir, "bt@BT745Parent.beam"), ParentBin
                        ),
                        ok = beamtalk_workspace_bootstrap:activate_project_modules(
                            list_to_binary(ProjDir)
                        ),
                        %% Both classes must be registered
                        ?assertNotEqual(
                            undefined,
                            beamtalk_class_registry:whereis_class(ParentClass)
                        ),
                        ?assertNotEqual(
                            undefined,
                            beamtalk_class_registry:whereis_class(ChildClass)
                        )
                    after
                        remove_temp_project_dir(ProjDir),
                        code:del_path(EbinDir)
                    end
                end)
            ]
        end}.

%% Test that sort_modules_by_dependency/2 orders superclass before subclass.
sort_modules_by_dependency_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> ok end, fun(_) ->
        [
            ?_test(begin
                ParentMod = 'bt@BT745SortParent',
                ChildMod = 'bt@BT745SortChild',
                {ProjDir, EbinDir} = make_temp_project_dir(),
                try
                    ParentBin = compile_activation_fixture(
                        ParentMod, 'BT745SortParent', 'Object'
                    ),
                    ChildBin = compile_activation_fixture(
                        ChildMod, 'BT745SortChild', 'BT745SortParent'
                    ),
                    ok = file:write_file(
                        filename:join(EbinDir, atom_to_list(ParentMod) ++ ".beam"), ParentBin
                    ),
                    ok = file:write_file(
                        filename:join(EbinDir, atom_to_list(ChildMod) ++ ".beam"), ChildBin
                    ),
                    %% Modules in reverse dependency order (child first)
                    Input = [ChildMod, ParentMod],
                    Sorted = beamtalk_module_activation:sort_modules_by_dependency(
                        EbinDir, Input
                    ),
                    %% Parent must come before child
                    ?assertEqual([ParentMod, ChildMod], Sorted)
                after
                    remove_temp_project_dir(ProjDir)
                end
            end)
        ]
    end}.

cleanup_bt745_classes() ->
    lists:foreach(
        fun(ClassName) ->
            case beamtalk_class_registry:whereis_class(ClassName) of
                undefined ->
                    ok;
                Pid ->
                    gen_server:stop(Pid, normal, 1000),
                    beamtalk_test_wait:dead(Pid)
            end
        end,
        ['BT745Parent', 'BT745Child']
    ).

purge_bt745_modules() ->
    lists:foreach(
        fun(Mod) ->
            beamtalk_test_module:unload(Mod)
        end,
        ['bt@BT745Parent', 'bt@BT745Child']
    ),
    ok.

%%====================================================================
%% Tests for module name validation
%%====================================================================

%% Test that valid Beamtalk module names are accepted.
is_valid_module_name_accepts_valid_names_test() ->
    ?assert(beamtalk_module_activation:is_valid_module_name("bt@MyClass")),
    ?assert(beamtalk_module_activation:is_valid_module_name("bt@stdlib@String")),
    ?assert(beamtalk_module_activation:is_valid_module_name("bt@My_Class_123")),
    ?assert(beamtalk_module_activation:is_valid_module_name("abc")).

%% Test that invalid module names are rejected.
is_valid_module_name_rejects_invalid_names_test() ->
    ?assertNot(beamtalk_module_activation:is_valid_module_name("")),
    ?assertNot(beamtalk_module_activation:is_valid_module_name("bt@My-Class")),
    ?assertNot(beamtalk_module_activation:is_valid_module_name("bt@My Class")),
    ?assertNot(beamtalk_module_activation:is_valid_module_name("bt@My.Class")),
    ?assertNot(beamtalk_module_activation:is_valid_module_name("bt@My/Class")),
    ?assertNot(beamtalk_module_activation:is_valid_module_name("bt@My;Class")).

%% Test that find_bt_modules_in_dir skips files with invalid module names.
find_bt_modules_skips_invalid_names_test() ->
    Dir = make_temp_beam_dir([
        "bt@ValidClass.beam",
        "bt@Invalid-Name.beam",
        "bt@Also Invalid.beam",
        "bt@OK_Name.beam"
    ]),
    try
        Result = beamtalk_module_activation:find_bt_modules_in_dir(Dir),
        ?assertEqual(
            lists:sort(['bt@OK_Name', 'bt@ValidClass']),
            lists:sort(Result)
        )
    after
        remove_temp_dir(Dir)
    end.

%%====================================================================
%% Test helpers for temp directories
%%====================================================================

make_temp_beam_dir(FileNames) ->
    Dir = filename:join(
        beamtalk_test_fs:base_dir(),
        "beamtalk_bootstrap_test_" ++ beamtalk_test_unique:id()
    ),
    ok = file:make_dir(Dir),
    lists:foreach(
        fun(Name) ->
            ok = file:write_file(filename:join(Dir, Name), <<>>)
        end,
        FileNames
    ),
    Dir.

remove_temp_dir(Dir) ->
    Files =
        case file:list_dir(Dir) of
            {ok, Fs} -> Fs;
            _ -> []
        end,
    lists:foreach(fun(F) -> file:delete(filename:join(Dir, F)) end, Files),
    file:del_dir(Dir).

%%====================================================================
%% Tests for rebootstrap message retry-exhaustion clauses
%%====================================================================

%% Test the max-retries clause for process-singleton rebootstrap.
%% Sending Retries=5 bypasses the `when Retries < 5` guard, exercising
%% the LOG_ERROR branch that fires when all retries are spent.
rebootstrap_actor_max_retries_direct_test_() ->
    {setup, fun() -> ensure_runtime() end, fun(_) -> cleanup_all() end, fun(_) ->
        [
            ?_test(begin
                {ok, BPid} = beamtalk_workspace_bootstrap:start_link(),
                BPid ! {rebootstrap, 'TestSingletonXYZ', test_singleton_xyz_reg, 5},
                ok = beamtalk_test_wait:sync(BPid),
                ?assert(is_process_alive(BPid))
            end)
        ]
    end}.

%%====================================================================
%% Tests for activate_project_modules edge cases
%%====================================================================

%% Test the _Other catch-all clause with an empty binary (byte_size = 0).
activate_project_modules_empty_binary_test() ->
    ok = beamtalk_workspace_bootstrap:activate_project_modules(<<>>).

%% Test that a LOG_WARNING is emitted when some modules fail to activate.
%% Compiles a bt@ module whose register_class/0 raises an error so that
%% activate_ebin returns a non-empty Errors list.
activate_project_modules_activation_error_test_() ->
    {setup, fun() -> ensure_runtime() end,
        fun(_) ->
            beamtalk_test_module:unload('bt@BT_FailActivation')
        end,
        fun(_) ->
            [
                ?_test(begin
                    ModName = 'bt@BT_FailActivation',
                    ClassName = 'BT_FailActivation',
                    Forms = [
                        {attribute, 1, module, ModName},
                        {attribute, 2, export, [{register_class, 0}]},
                        {attribute, 3, beamtalk_class, [{ClassName, 'Object'}]},
                        {function, 4, register_class, 0, [
                            {clause, 4, [], [], [
                                {call, 4, {atom, 4, error}, [{atom, 4, deliberate_test_failure}]}
                            ]}
                        ]}
                    ],
                    {ModName, BeamBin} = beamtalk_test_module:compile(Forms),
                    {ProjDir, EbinDir} = make_temp_project_dir(),
                    try
                        BeamFile = filename:join(EbinDir, "bt@BT_FailActivation.beam"),
                        ok = file:write_file(BeamFile, BeamBin),
                        ok = beamtalk_workspace_bootstrap:activate_project_modules(
                            list_to_binary(ProjDir)
                        )
                    after
                        remove_temp_project_dir(ProjDir),
                        code:del_path(EbinDir)
                    end
                end)
            ]
        end}.

%%====================================================================
%% Tests for store_bootstrap_class_source via activation callbacks
%%====================================================================

%% Test store_bootstrap_class_source when the declared source file is absent.
%% A module compiled with a beamtalk_source attribute pointing to a
%% non-existent path is activated; file:read_file returns {error, enoent},
%% triggering the LOG_DEBUG branch.
store_bootstrap_class_source_missing_file_test_() ->
    {setup, fun() -> ensure_runtime() end,
        fun(_) ->
            cleanup_test_source_class('BT_SrcMissing'),
            beamtalk_test_module:unload('bt@BT_SrcMissing')
        end,
        fun(_) ->
            [
                ?_test(begin
                    ModName = 'bt@BT_SrcMissing',
                    ClassName = 'BT_SrcMissing',
                    NonExistentPath = "/nonexistent/path/to/src_missing_xyz.bt",
                    BeamBin = compile_activation_fixture_with_source(
                        ModName, ClassName, NonExistentPath
                    ),
                    {ProjDir, EbinDir} = make_temp_project_dir(),
                    try
                        BeamFile = filename:join(EbinDir, "bt@BT_SrcMissing.beam"),
                        ok = file:write_file(BeamFile, BeamBin),
                        ok = beamtalk_workspace_bootstrap:activate_project_modules(
                            list_to_binary(ProjDir)
                        ),
                        ?assertNotEqual(undefined, beamtalk_class_registry:whereis_class(ClassName))
                    after
                        remove_temp_project_dir(ProjDir),
                        code:del_path(EbinDir)
                    end
                end)
            ]
        end}.

%% Test store_bootstrap_class_source when the declared source file exists.
%% A module compiled with a beamtalk_source attribute pointing to a real
%% temp file is activated; file:read_file succeeds and the source text is
%% stored in workspace_meta via set_class_source.
store_bootstrap_class_source_success_test_() ->
    {setup,
        fun() ->
            ensure_runtime(),
            %% get_class_source/1 degrades silently to `undefined` unless
            %% beamtalk_workspace_meta is actually running — it is started by
            %% the beamtalk_workspace app supervision tree, not
            %% beamtalk_runtime, so start it explicitly here (mirrors
            %% beamtalk_repl_loader_precheck_tests.erl's fixture).
            beamtalk_test_boot:ensure_server(beamtalk_workspace_meta, [
                #{
                    workspace_id => <<"bootstrap_src_test_ws">>,
                    project_path => undefined,
                    created_at => erlang:system_time(second),
                    mode => run
                }
            ])
        end,
        fun(_) ->
            cleanup_test_source_class('BT_SrcPresent'),
            beamtalk_test_module:unload('bt@BT_SrcPresent'),
            beamtalk_test_proc:stop_registered(beamtalk_workspace_meta)
        end,
        fun(_) ->
            [
                ?_test(begin
                    ModName = 'bt@BT_SrcPresent',
                    ClassName = 'BT_SrcPresent',
                    TempDir = beamtalk_test_fs:base_dir(),
                    SourceFile = filename:join(TempDir, "bt_src_present_test.bt"),
                    ok = file:write_file(
                        SourceFile, <<"Object subclass: BT_SrcPresent.\n">>
                    ),
                    BeamBin = compile_activation_fixture_with_source(
                        ModName, ClassName, SourceFile
                    ),
                    {ProjDir, EbinDir} = make_temp_project_dir(),
                    try
                        BeamFile = filename:join(EbinDir, "bt@BT_SrcPresent.beam"),
                        ok = file:write_file(BeamFile, BeamBin),
                        ok = beamtalk_workspace_bootstrap:activate_project_modules(
                            list_to_binary(ProjDir)
                        ),
                        ?assertNotEqual(
                            undefined, beamtalk_class_registry:whereis_class(ClassName)
                        ),
                        ?assertEqual(
                            "Object subclass: BT_SrcPresent.\n",
                            beamtalk_workspace_meta:get_class_source(<<"BT_SrcPresent">>)
                        )
                    after
                        remove_temp_project_dir(ProjDir),
                        code:del_path(EbinDir),
                        file:delete(SourceFile)
                    end
                end)
            ]
        end}.

%%====================================================================
%% Helpers for new tests above
%%====================================================================

%% Compile a bt@ module whose register_class/0 also sets the beamtalk_source
%% attribute, so that beamtalk_module_activation:extract_source_path/1 returns
%% the given path and store_bootstrap_class_source/2 is exercised.
compile_activation_fixture_with_source(ModName, ClassName, SourcePath) ->
    Forms = [
        {attribute, 1, module, ModName},
        {attribute, 2, export, [{register_class, 0}]},
        {attribute, 3, beamtalk_class, [{ClassName, 'Object'}]},
        {attribute, 4, beamtalk_source, [SourcePath]},
        {function, 5, register_class, 0, [
            {clause, 5, [], [], [
                {'case', 6,
                    {call, 6, {remote, 6, {atom, 6, beamtalk_object_class}, {atom, 6, start}}, [
                        {atom, 6, ClassName},
                        {map, 6, [
                            {map_field_assoc, 6, {atom, 6, name}, {atom, 6, ClassName}},
                            {map_field_assoc, 6, {atom, 6, superclass}, {atom, 6, 'Object'}},
                            {map_field_assoc, 6, {atom, 6, module}, {atom, 6, ModName}},
                            {map_field_assoc, 6, {atom, 6, instance_variables}, {nil, 6}},
                            {map_field_assoc, 6, {atom, 6, class_methods}, {map, 6, []}},
                            {map_field_assoc, 6, {atom, 6, instance_methods}, {map, 6, []}}
                        ]}
                    ]},
                    [
                        {clause, 7, [{tuple, 7, [{atom, 7, ok}, {var, 7, '_Pid'}]}], [], [
                            {atom, 7, ok}
                        ]},
                        {clause, 8, [{tuple, 8, [{atom, 8, error}, {var, 8, '_'}]}], [], [
                            {atom, 8, ok}
                        ]}
                    ]}
            ]}
        ]}
    ],
    {ModName, BeamBin} = beamtalk_test_module:compile(Forms),
    BeamBin.

cleanup_test_source_class(ClassName) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        undefined ->
            ok;
        Pid ->
            gen_server:stop(Pid, normal, 1000),
            beamtalk_test_wait:dead(Pid)
    end.

%%====================================================================
%% `:sync` baseline seeded from the activated build
%%
%% A workspace started on a built project activates `_build/dev/ebin`. The
%% first `Workspace sync` must then reload only the sources edited since that
%% build, not every project file: a full recompile delays the one edited class
%% by the time the others take to compile (under load, past the end of the
%% traffic that was meant to see the new method).
%%====================================================================

sync_baseline_seeded_from_fresh_build_test_() ->
    sync_baseline_fixture(fun(Ctx) ->
        [
            {"a beam newer than its source: the first sync reloads nothing",
                ?_test(begin
                    {ProjDir, Src} = sync_baseline_project(Ctx, "Fresh", fresh, -60, -30),
                    ?assertEqual(
                        {ok, beamtalk_workspace_project_files:get_file_mtime(Src)},
                        baseline_mtime(Src)
                    ),
                    {ok, Result} = beamtalk_workspace_project_sync:sync_project(ProjDir, #{}),
                    ?assertEqual([], maps:get(errors, Result)),
                    ?assertEqual(0, maps:get(changed_count, Result)),
                    ?assertEqual(1, maps:get(unchanged_count, Result))
                end)},
            {"a source edited after the build is left for the sync to reload",
                ?_test(begin
                    {_ProjDir, Src} = sync_baseline_project(Ctx, "Edited", fresh, -30, -60),
                    ?assertEqual(error, baseline_mtime(Src))
                end)},
            {"a source written in the build's own second is not taken as built",
                ?_test(begin
                    {_ProjDir, Src} = sync_baseline_project(Ctx, "SameSec", fresh, -30, -30),
                    ?assertEqual(error, baseline_mtime(Src))
                end)},
            {"no build stamp: nothing is seeded",
                ?_test(begin
                    {_ProjDir, Src} = sync_baseline_project(Ctx, "NoStamp", none, -60, -30),
                    ?assertEqual(error, baseline_mtime(Src))
                end)},
            {"a stamp from another toolchain: nothing is seeded",
                ?_test(begin
                    {_ProjDir, Src} = sync_baseline_project(Ctx, "Stale", stale, -60, -30),
                    ?assertEqual(error, baseline_mtime(Src))
                end)}
        ]
    end).

-define(SYNC_BASELINE_LABELS, ["Fresh", "Edited", "SameSec", "NoStamp", "Stale"]).

%% One base directory for every project the tests build; `Tests` gets it.
sync_baseline_fixture(Tests) ->
    {setup,
        fun() ->
            ensure_runtime(),
            beamtalk_test_boot:ensure_server(beamtalk_workspace_meta, [
                #{
                    workspace_id => <<"bootstrap_sync_baseline_ws">>,
                    project_path => undefined,
                    created_at => erlang:system_time(second),
                    mode => run
                }
            ]),
            filename:absname(beamtalk_test_fs:tmp_dir("sync_baseline"))
        end,
        fun(Base) ->
            lists:foreach(
                fun(Label) ->
                    {ClassName, ModName} = sync_baseline_names(Label),
                    cleanup_test_source_class(ClassName),
                    beamtalk_test_module:unload(ModName),
                    code:del_path(filename:join([Base, Label, "_build", "dev", "ebin"]))
                end,
                ?SYNC_BASELINE_LABELS
            ),
            beamtalk_test_fs:rm_rf(Base),
            beamtalk_test_proc:stop_registered(beamtalk_workspace_meta)
        end,
        Tests}.

sync_baseline_names(Label) ->
    ClassName = list_to_atom("BTSyncBaseline" ++ Label),
    {ClassName, list_to_atom("bt@" ++ atom_to_list(ClassName))}.

%% A built project: `src/<Label>.bt` and its `.beam` in `_build/dev/ebin`, the
%% source and the beam `SrcAge`/`BeamAge` seconds from now, with a build stamp
%% that is `fresh` (this toolchain's), `stale` (another OTP) or `none`. The
%% project is activated as the bootstrap does; answers its dir and source path.
sync_baseline_project(Base, Label, Stamp, SrcAge, BeamAge) ->
    true = lists:member(Label, ?SYNC_BASELINE_LABELS),
    {ClassName, ModName} = sync_baseline_names(Label),
    ProjDir = filename:join(Base, Label),
    ok = filelib:ensure_path(ProjDir),
    ok = file:write_file(
        filename:join(ProjDir, "beamtalk.toml"), <<"[package]\nname = \"sync_baseline\"\n">>
    ),
    SrcDir = filename:join(ProjDir, "src"),
    ok = filelib:ensure_path(SrcDir),
    Src = filename:join(SrcDir, Label ++ ".bt"),
    ok = file:write_file(Src, ["Object subclass: ", atom_to_list(ClassName), "\n"]),
    EbinDir = filename:join([ProjDir, "_build", "dev", "ebin"]),
    ok = filelib:ensure_path(EbinDir),
    Beam = filename:join(EbinDir, atom_to_list(ModName) ++ ".beam"),
    ok = file:write_file(
        Beam,
        compile_activation_fixture_with_source(ModName, ClassName, "src/" ++ Label ++ ".bt")
    ),
    write_sync_baseline_stamp(ProjDir, Stamp),
    Now = erlang:system_time(second),
    ok = file:change_time(Src, posix_to_local(Now + SrcAge)),
    ok = file:change_time(Beam, posix_to_local(Now + BeamAge)),
    ok = beamtalk_workspace_bootstrap:activate_project_modules(list_to_binary(ProjDir)),
    {ProjDir, Src}.

write_sync_baseline_stamp(_ProjDir, none) ->
    ok;
write_sync_baseline_stamp(ProjDir, Kind) ->
    Version =
        case beamtalk_workspace_build_provenance:current_beamtalk_version() of
            {ok, V} -> V;
            error -> <<"unavailable">>
        end,
    Otp =
        case Kind of
            fresh -> beamtalk_workspace_build_provenance:current_otp_release();
            stale -> <<"0-0">>
        end,
    ok = file:write_file(
        filename:join([ProjDir, "_build", "dev", ".beamtalk-stamp.json"]),
        json:encode(#{
            <<"schema">> => 1,
            <<"beamtalk_version">> => Version,
            <<"otp_release">> => Otp
        })
    ).

posix_to_local(Seconds) ->
    calendar:system_time_to_local_time(Seconds, second).

%% The baseline the next `:sync` compares the file against, `error` if none.
%% The seed is a cast from this process, so this call is ordered after it.
baseline_mtime(Path) ->
    {ok, Mtimes} = beamtalk_workspace_meta:get_file_mtimes(),
    maps:find(Path, Mtimes).
