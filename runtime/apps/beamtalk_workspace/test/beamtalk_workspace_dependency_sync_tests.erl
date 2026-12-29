%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_dependency_sync_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
What a sync does with the compiled dependencies of a project (BT-6888): which
code it loads, that it is all or nothing, and when it runs a build. The
dependencies here are hand-written modules in a `_build` directory; the whole path
from a changed `.bt` file is `repl_protocol.rs`'s
`e2e_sync_reloads_changed_dependency`.
""".

%% Runs in a hibernated process.
-export([answer_with/2]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_runtime/include/beamtalk_module_abi.hrl").

-define(BASE, 'bt@bt6888_a@base').
-define(CHILD, 'bt@bt6888_b@child').
-define(EDIT, 'bt@base').
-define(NATIVE, bt6888_native).
-define(PACKAGE, bt6888_package).

%%====================================================================
%% Fixture
%%====================================================================

dependency_sync_test_() ->
    {setup, fun boot/0, fun(_) -> ok end,
        {foreach, fun project/0, fun cleanup/1, [
            with(fun changed_code_is_loaded_in_dependency_order/1),
            with(fun dependencies_are_activated_in_dependency_order/1),
            with(fun a_loaded_class_is_registered_once/1),
            with(fun unchanged_code_is_left_alone/1),
            with(fun a_rewritten_file_with_the_same_code_is_no_change/1),
            with(fun a_load_that_fails_halfway_restores_the_previous_code/1),
            with(fun a_new_module_is_removed_when_a_later_load_fails/1),
            with(fun rebuilt_subclass_fits_its_rebuilt_superclass/1),
            with(fun rebuilt_subclass_moves_from_a_rebuilt_superclass/1),
            with(fun subclass_fits_the_superclass_that_a_failed_load_restores/1),
            with(fun subclass_rebuilt_without_its_changed_superclass/1),
            with(fun rebuilt_classes_below_a_changed_superclass/1),
            with(fun rebuilt_subclass_of_an_edited_superclass/1),
            with(fun unchanged_subclass_fits_its_rebuilt_superclass/1),
            with(fun a_stopped_sync_leaves_what_a_class_was_built_for/1),
            with(fun superclass_changed_after_its_install/1),
            with(fun superclass_changed_before_its_install_ends/1),
            with(fun replaced_edits_are_reported/1),
            with(fun edits_survive_a_failed_load/1),
            with(fun a_changed_method_survives_a_failed_load/1),
            with(fun a_change_that_does_not_come_back_is_named/1),
            with(fun a_change_during_a_sync_is_replaced_with_a_warning/1),
            with(fun a_change_during_a_sync_survives_its_failure/1),
            with(fun changes_come_back_in_the_order_of_the_classes/1),
            with(fun a_change_of_the_new_version_during_a_sync_stays/1),
            with(fun a_change_after_a_replaced_definition_stays/1),
            with(fun a_removal_that_is_refused_is_a_warning/1),
            with(fun a_change_of_a_new_version_that_goes_back_is_named/1),
            with(fun a_method_is_changed_in_the_source_that_runs/1),
            with(fun a_change_without_a_source_file_is_never_saved/1),
            with(fun a_registered_protocol_survives_a_failed_load/1),
            with(fun a_protocol_that_moved_leaves_the_others_registered/1),
            with(fun modules_that_are_gone_are_removed/1),
            with(fun the_old_module_of_a_moved_class_is_unloaded/1),
            with(fun an_old_module_that_runs_stays/1),
            with(fun an_old_module_with_a_kept_block_stays/1),
            with(fun old_code_can_ask_for_the_sync/1),
            with(fun a_block_that_nobody_can_see_goes_on_working/1),
            with(fun an_old_module_whose_block_names_it_stays/1),
            with(fun an_old_module_that_was_reloaded_stays/1),
            with(fun a_class_that_moved_back_leaves_again_when_a_later_load_fails/1),
            with(fun undoing_a_move_ends_no_process/1),
            with(fun a_move_that_was_undone_is_done_by_the_next_sync/1),
            with(fun a_module_without_a_class_is_unloaded/1),
            with(fun a_class_moves_back_to_a_module_that_stayed/1),
            with(fun a_class_that_moved_goes_back_when_a_later_load_fails/1),
            with(fun a_removed_class_stays_while_it_runs/1),
            with(fun a_dependency_that_is_taken_out_is_unloaded/1),
            with(fun a_dependency_added_later_is_loaded/1),
            with(fun an_unchanged_module_costs_one_file_operation/1),
            with(fun an_unchanged_project_runs_no_build/1),
            with(fun a_failed_build_loads_nothing/1),
            with(fun a_build_overtaken_by_changes_is_not_loaded/1),
            with(fun a_raised_dependency_is_in_the_warnings/1),
            with(fun a_missing_command_is_reported/1),
            with(fun a_changed_package_is_loaded/1),
            with(fun a_package_whose_old_code_still_runs_is_refused/1),
            with(fun a_package_stays_when_other_code_does_not_load/1),
            with(fun a_package_that_does_not_load_undoes_the_other_code/1),
            with(fun other_code_that_cannot_be_undone_is_named/1),
            with(fun an_added_package_is_stopped_when_other_code_does_not_load/1),
            with(fun a_package_with_code_at_load_is_refused/1),
            with(fun an_added_package_is_started/1),
            with(fun an_added_package_that_does_not_start_is_refused/1),
            with(fun two_syncs_do_not_interleave/1),
            with(fun a_stopped_sync_leaves_the_project_to_be_compiled/1),
            with(fun a_stopped_sync_leaves_the_users_of_a_protocol_to_be_compiled/1),
            with(fun a_file_that_no_change_reaches_is_not_compiled/1),
            with(fun a_native_file_that_failed_is_compiled_again/1),
            with(fun a_native_file_that_never_loaded_is_not_unloaded/1),
            with(fun a_deleted_native_file_goes_once_nothing_uses_it/1),
            with(fun an_unsaved_edit_that_failed_is_compiled_again/1),
            with(fun an_edit_of_a_file_that_failed_stays/1),
            with(fun an_edit_of_a_loaded_test_stays/1),
            with(fun a_file_that_failed_in_a_forced_load_is_compiled_again/1)
        ]}}.

with(Test) ->
    fun({Dir, _Owner}) ->
        {atom_to_list(element(2, erlang:fun_info(Test, name))), fun() -> Test(Dir) end}
    end.

boot() ->
    ok = beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Actor'),
    ok = beamtalk_test_boot:lock_table().

%% A project with the dependencies `bt6888_a` and, on top of it, `bt6888_b`, all
%% version 1 and activated as at the workspace's start.
project() ->
    Owner = table_owner(),
    meck:new(beamtalk_compiler, [passthrough]),
    meck:new(beamtalk_compiler_port, [passthrough]),
    meck:expect(beamtalk_compiler, check_min_beamtalk, fun(_) -> supported end),
    meck:expect(beamtalk_compiler_port, cli_binary, fun() -> error(no_build_expected) end),
    Dir = beamtalk_test_fs:tmp_dir("bt6888"),
    ok = filelib:ensure_path(filename:join(Dir, "src")),
    ok = file:write_file(
        filename:join(Dir, "beamtalk.toml"), <<"[package]\nname = \"bt6888\"\n">>
    ),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 1),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 1),
    write_native(Dir, 1),
    state(true),
    [] = beamtalk_workspace_bootstrap:activate_dependency_modules(Dir),
    {Dir, Owner}.

%% The table of loaded code lives as long as its owner, as in a workspace.
table_owner() ->
    Test = self(),
    Owner = spawn(fun() ->
        ok = beamtalk_workspace_dependency_sync:ensure_table(),
        Test ! {table_ready, self()},
        receive
            stop -> ok
        end
    end),
    receive
        {table_ready, Owner} -> Owner
    end.

cleanup({Dir, Owner}) ->
    meck:unload(),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
    [beamtalk_workspace_module_removal:remove_class(M, ModToClass) || M <- [?CHILD, ?BASE]],
    %% `ClassBuilder` may have made it (`build_base/1`): no module has it then.
    ok = beamtalk_test_class:stop('Bt6888Base'),
    [beamtalk_test_module:unload(M) || M <- [?CHILD, ?BASE, ?EDIT, ?NATIVE, ?PACKAGE]],
    [application:stop(A) || A <- [bt6888_added, bt6888_hex]],
    [application:unload(A) || A <- [bt6888_added, bt6888_hex]],
    [code:del_path(P) || P <- code:get_path(), lists:prefix(Dir, P)],
    ok = beamtalk_test_proc:kill_and_wait(Owner),
    beamtalk_test_fs:rm_rf(Dir).

%% The compiler port's answer about the dependencies.
state(Current) ->
    meck:expect(beamtalk_compiler, dependency_state, fun(_) -> answer(Current) end).

answer(Current) ->
    {ok, #{
        current => Current,
        dependencies => [
            #{name => <<"bt6888_a">>, native_modules => [atom_to_binary(?NATIVE)]},
            #{name => <<"bt6888_b">>, native_modules => []}
        ],
        packages => []
    }}.

write_class(Dir, Dependency, Module, Class, Superclass, Version) ->
    write_class(Dir, Dependency, Module, Class, Superclass, Version, "{ok, _} -> ok").

%% As the compiler makes them, a class module registers its class when it is loaded.
write_class(Dir, Dependency, Module, Class, Superclass, Version, RegisteredClause) ->
    Source = io_lib:format(
        "-module(~p).\n"
        "-on_load(register_class/0).\n"
        "-export(['__beamtalk_meta'/0, register_class/0, version/0, wait/0, block/0, call/1]).\n"
        "-beamtalk_class([{~p, ~p}]).\n"
        "'__beamtalk_meta'() -> #{class => ~p, superclass => ~p, kind => object,\n"
        "                         module_abi => ~p}.\n"
        "version() -> ~p.\n"
        "wait() -> receive {answer, To} -> To ! {self(), ~p:version()} end, wait(), ok.\n"
        "call(Block) -> Result = Block(), {Result, ~p:version()}.\n"
        "block() -> Version = version(), fun() -> Version end.\n"
        "register_class() ->\n"
        "    case beamtalk_class_builder:register(#{\n"
        "        className => ~p, superclassRef => ~p, moduleName => ~p,\n"
        "        meta => '__beamtalk_meta'()}) of\n"
        "        ~s;\n"
        "        {error, _} = Err -> Err\n"
        "    end.\n",
        [
            Module,
            Class,
            Superclass,
            Class,
            Superclass,
            ?BT_MODULE_ABI,
            Version,
            Module,
            Module,
            Class,
            Superclass,
            Module,
            RegisteredClause
        ]
    ),
    write_module(filename:join([Dir, "_build", "deps", Dependency, "ebin"]), Source).

write_native(Dir, Version) ->
    write_module(
        filename:join([Dir, "_build", "dev", "native", "ebin"]), version_source(?NATIVE, Version)
    ).

write_package(Dir, Version) ->
    write_package(Dir, Version, "").

write_package(Dir, Version, Attributes) ->
    Ebin = write_app(Dir, bt6888_hex, []),
    write_module(Ebin, [
        "-module(bt6888_package).\n",
        Attributes,
        "-export([init/0, version/0, serve/0]).\n"
        "init() -> ok.\n"
        "version() -> ",
        integer_to_list(Version),
        ".\n"
        "serve() -> receive {version, From} -> From ! {self(), version()}, serve() end.\n"
    ]),
    Ebin.

write_app(Dir, App, Properties) ->
    Ebin = filename:join([Dir, "_build/dev/native/default/lib", App, "ebin"]),
    ok = filelib:ensure_path(Ebin),
    ok = file:write_file(
        filename:join(Ebin, atom_to_list(App) ++ ".app"),
        io_lib:format("~p.~n", [{application, App, [{vsn, "1.0.0"} | Properties]}])
    ),
    Ebin.

version_source(Module, Version) ->
    io_lib:format("-module(~p).\n-export([version/0]).\nversion() -> ~p.\n", [Module, Version]).

%% A new file in place of the old one, as a build leaves it.
write_module(Ebin, Source) ->
    ok = filelib:ensure_path(Ebin),
    {Module, Binary} = beamtalk_test_module:compile(Source),
    File = filename:join(Ebin, atom_to_list(Module) ++ ".beam"),
    ok = file:write_file(File ++ ".new", Binary),
    ok = file:rename(File ++ ".new", File).

sync(Dir) ->
    beamtalk_workspace_project_sync:sync_project(Dir, #{}).

versions() ->
    {?BASE:version(), ?CHILD:version(), ?NATIVE:version()}.

message(#beamtalk_error{message = {beamtalk_string, Text}}) ->
    binary_to_list(Text).

assert_says(Expected, Error) ->
    ?assertNotEqual({Expected, nomatch}, {Expected, string:find(message(Error), Expected)}),
    ok.

%%====================================================================
%% Loading
%%====================================================================

changed_code_is_loaded_in_dependency_order(Dir) ->
    ?assertEqual({1, 1, 1}, versions()),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    write_native(Dir, 2),
    Loads = traced_loads(fun() ->
        ?assertMatch({ok, #{dependencies := [<<"bt6888_a">>, <<"bt6888_b">>]}}, sync(Dir))
    end),
    ?assertEqual({2, 2, 2}, versions()),
    ?assertEqual([?NATIVE, ?BASE, ?CHILD], Loads).

%% BT-6925. `bt6925_a` depends on `bt6925_b`: when its class registers itself, the
%% superclass must be there.
dependencies_are_activated_in_dependency_order(Dir) ->
    [Child, Base] = Modules = ['bt@bt6925_a@child', 'bt@bt6925_b@base'],
    Registered =
        "{ok, _} -> true = beamtalk_class_registry:class_exists('Bt6925Base'), ok",
    write_class(Dir, "bt6925_a", Child, 'Bt6925Child', 'Bt6925Base', 1, Registered),
    write_class(Dir, "bt6925_b", Base, 'Bt6925Base', 'Object', 1),
    {ok, #{dependencies := Dependencies} = State} = answer(true),
    Added = [#{name => N, native_modules => []} || N <- [<<"bt6925_b">>, <<"bt6925_a">>]],
    meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
        {ok, State#{dependencies := Dependencies ++ Added}}
    end),
    try
        ?assertEqual([], beamtalk_workspace_bootstrap:activate_dependency_modules(Dir)),
        ?assertEqual([1, 1], [M:version() || M <- Modules])
    after
        ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
        [beamtalk_workspace_module_removal:remove_class(M, ModToClass) || M <- Modules],
        [beamtalk_test_module:unload(M) || M <- Modules]
    end.

%% BT-6923. The start of the workspace, in `project/0`, was the first load.
a_loaded_class_is_registered_once(Dir) ->
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    ?assertMatch(
        {{ok, #{dependencies := [<<"bt6888_a">>]}}, 1},
        beamtalk_test_registrations:count('Bt6888Base', fun() -> sync(Dir) end)
    ),
    ?assertEqual({2, 1, 1}, versions()).

%% The modules loaded during `Fun`, in order.
traced_loads(Fun) ->
    meck:new(beamtalk_repl_loader_support, [passthrough]),
    Fun(),
    [
        Module
     || {_, {_, Function, [Module | _]}, _} <- meck:history(beamtalk_repl_loader_support),
        lists:member(Function, [load_module_binary, load_class_binary])
    ].

unchanged_code_is_left_alone(Dir) ->
    Loads = traced_loads(fun() ->
        {ok, Result} = sync(Dir),
        ?assertMatch(#{dependencies := [], errors := []}, Result),
        ?assertEqual(<<"Reloaded 0 of 0 files">>, maps:get(summary, Result))
    end),
    ?assertEqual([], Loads).

%% BT-7291. A project can have more modules in its dependencies than files of its own.
an_unchanged_module_costs_one_file_operation(Dir) ->
    Modules = [bt7291_dep_1, bt7291_dep_2, bt7291_dep_3],
    Ebin = filename:join([Dir, "_build", "dev", "native", "ebin"]),
    [write_module(Ebin, version_source(M, 1)) || M <- Modules],
    {ok, #{dependencies := [A, B]} = State} = answer(true),
    meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
        {ok, State#{dependencies := [A#{native_modules := [atom_to_binary(M) || M <- Modules]}, B]}}
    end),
    try
        ?assertMatch({ok, #{dependencies := [<<"bt6888_a">>]}}, sync(Dir)),
        {Result, Ops} = beamtalk_test_trace:file_operations(fun() -> sync(Dir) end),
        ?assertMatch({ok, #{dependencies := []}}, Result),
        ?assertEqual(
            %% Files as new as these are read too, since they can change without another time.
            [{read_info, atom_to_list(M) ++ ".beam", raw} || M <- Modules],
            lists:sort([
                {Op, filename:basename(Path), Way}
             || {Op, Path, Way} <- Ops,
                Path =/= undefined,
                Op =/= read_file,
                string:find(Path, "bt7291_dep_") =/= nomatch
            ])
        )
    after
        [beamtalk_test_module:unload(M) || M <- Modules]
    end.

a_rewritten_file_with_the_same_code_is_no_change(Dir) ->
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 1),
    write_native(Dir, 1),
    ?assertMatch({ok, #{dependencies := []}}, sync(Dir)).

a_load_that_fails_halfway_restores_the_previous_code(Dir) ->
    write_native(Dir, 2),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_load_failed, Error#beamtalk_error.kind),
    assert_says("'bt6888_b'", Error),
    assert_says("the previous code goes on", Error),
    ?assertEqual({1, 1, 1}, versions()),
    %% Nothing is marked as loaded, so the mended dependency is loaded whole.
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 3),
    ?assertMatch({ok, #{dependencies := [<<"bt6888_a">>, <<"bt6888_b">>]}}, sync(Dir)),
    ?assertEqual({2, 3, 2}, versions()).

a_new_module_is_removed_when_a_later_load_fails(Dir) ->
    New = 'bt@bt6888_a@added',
    write_class(Dir, "bt6888_a", New, 'Bt6888Added', 'Object', 1),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    ?assertMatch({error, #beamtalk_error{kind = dependency_load_failed}}, sync(Dir)),
    ?assertNot(beamtalk_class_registry:class_exists('Bt6888Added')),
    ?assertEqual({1, 1, 1}, versions()).

%% The build has compiled the subclass for the new superclass (BT-7196).
rebuilt_subclass_fits_its_rebuilt_superclass(Dir) ->
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Actor', 2),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
    ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
    ?assertEqual({2, 2, 1}, versions()),
    ?assertEqual([], beamtalk_class_heritage:stale()).

rebuilt_subclass_moves_from_a_rebuilt_superclass(Dir) ->
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Actor', 2),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Value', 2),
    ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
    ?assertEqual([], beamtalk_class_heritage:stale()).

%% The first time the new subclass does not load, the second time it does and a package does not.
subclass_fits_the_superclass_that_a_failed_load_restores(Dir) ->
    ok = with_package(Dir),
    Process = serve(),
    write_package(Dir, 2),
    {ok, _} = sync(Dir),
    Fails = fun(Registered) ->
        write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Actor', 2),
        write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, Registered),
        ?assertMatch({error, #beamtalk_error{kind = dependency_load_failed}}, sync(Dir)),
        ?assertEqual({1, 1, 1}, versions()),
        ?assertEqual([], beamtalk_class_heritage:stale())
    end,
    Fails("{ok, _} -> {error, broken}"),
    write_package(Dir, 3),
    meck:new(beamtalk_repl_loader_support, [passthrough]),
    meck:expect(beamtalk_repl_loader_support, await_old_code_unused, fun([?PACKAGE]) -> ok end),
    Fails("{ok, _} -> ok"),
    ok = beamtalk_test_proc:kill_and_wait(Process).

%% The build knows nothing of what `ClassBuilder` made of the superclass.
subclass_rebuilt_without_its_changed_superclass(Dir) ->
    ok = build_base('Actor'),
    ?assertEqual([{'Bt6888Child', 'Bt6888Base'}], beamtalk_class_heritage:stale()),
    Warnings = fun() ->
        {ok, #{warnings := All}} = sync(Dir),
        [W || W <- All, string:find(W, "Bt6888Child") =/= nomatch]
    end,
    %% Each new code of it is told of once.
    [
        begin
            write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', Version),
            ?assertMatch([_], Warnings()),
            ?assertEqual([], Warnings())
        end
     || Version <- [2, 3]
    ].

%% One that was there, one below it that was built with it, one that is new, and one that moves.
rebuilt_classes_below_a_changed_superclass(Dir) ->
    [Low, New, Moved] = Modules = ['bt@bt6888_b@low', 'bt@bt6888_b@new', 'bt@bt6888_b@moved'],
    write_class(Dir, "bt6888_b", Low, 'Bt6888Low', 'Bt6888Child', 1),
    write_class(Dir, "bt6888_b", Moved, 'Bt6888Moved', 'Object', 1),
    {ok, _} = sync(Dir),
    ?assertEqual([], beamtalk_class_heritage:stale()),
    ok = build_base('Actor'),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
    write_class(Dir, "bt6888_b", Low, 'Bt6888Low', 'Bt6888Child', 2),
    write_class(Dir, "bt6888_b", New, 'Bt6888New', 'Bt6888Base', 1),
    write_class(Dir, "bt6888_b", Moved, 'Bt6888Moved', 'Bt6888Base', 2),
    {ok, #{warnings := Warnings}} = sync(Dir),
    [
        ?assertMatch([_], [W || W <- Warnings, string:find(W, Class) =/= nomatch])
     || Class <- ["Bt6888Child", "Bt6888Low", "Bt6888New", "Bt6888Moved"]
    ],
    %% The superclass is again what all were built for.
    ok = build_base('Object'),
    ?assertEqual([], beamtalk_class_heritage:stale()),
    ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
    [beamtalk_workspace_module_removal:remove_class(M, ModToClass) || M <- Modules],
    [beamtalk_test_module:unload(M) || M <- Modules].

%% The superclass was edited, which the build did not know. Only a late field matters.
rebuilt_subclass_of_an_edited_superclass(Dir) ->
    ok = edit_base(#{}),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
    ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
    ?assertEqual([], beamtalk_class_heritage:stale()),
    ok = edit_base(#{proc => late}),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 3),
    {ok, #{warnings := Warnings}} = sync(Dir),
    ?assertMatch([_], [W || W <- Warnings, string:find(W, "Bt6888Child") =/= nomatch]).

edit_base(FieldKinds) ->
    Meta = #{
        class => 'Bt6888Base',
        superclass => 'Object',
        kind => object,
        module_abi => ?BT_MODULE_ABI,
        field_kinds => FieldKinds
    },
    {ok, ?BASE, Binary} = compile:forms([
        {attribute, 1, module, ?BASE},
        {attribute, 1, export, [{'__beamtalk_meta', 0}]},
        {function, 1, '__beamtalk_meta', 0, [{clause, 1, [], [], [erl_parse:abstract(Meta)]}]}
    ]),
    _ = code:purge(?BASE),
    {module, ?BASE} = code:load_binary(?BASE, "edited", Binary),
    ok.

%% Its code came out the same, so the sync does not load it.
unchanged_subclass_fits_its_rebuilt_superclass(Dir) ->
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Actor', 2),
    ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
    ?assertEqual([], beamtalk_class_heritage:stale()).

%% The sync stops when the row of the new class is stored; the next one does not load it again.
a_stopped_sync_leaves_what_a_class_was_built_for(Dir) ->
    New = 'bt@bt6888_b@new',
    ok = build_base('Actor'),
    write_class(Dir, "bt6888_b", New, 'Bt6888New', 'Bt6888Base', 1),
    meck:new(beamtalk_repl_loader_support, [passthrough]),
    meck:expect(beamtalk_repl_loader_support, track_module_protocols, fun(_, _, _) ->
        exit(self(), kill)
    end),
    {Pid, Ref} = spawn_monitor(fun() -> sync(Dir) end),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(killed, Reason)
    end,
    meck:unload(beamtalk_repl_loader_support),
    {ok, #{warnings := Warnings}} = sync(Dir),
    ?assertMatch([_], [W || W <- Warnings, string:find(W, "Bt6888New") =/= nomatch]),
    beamtalk_workspace_module_removal:remove_class(
        New, beamtalk_workspace_module_removal:module_to_class_name_map()
    ),
    beamtalk_test_module:unload(New).

%% `ClassBuilder` changes the superclass when the sync has installed that and not the subclass yet.
superclass_changed_after_its_install(Dir) ->
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Actor', 2),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
    meck:new(beamtalk_repl_loader_recheck, [passthrough]),
    meck:expect(beamtalk_repl_loader_recheck, prime_shape_capture, fun(Classes) ->
        [ok = build_base('Value') || #{name := "Bt6888Child"} <- Classes],
        meck:passthrough([Classes])
    end),
    {ok, #{warnings := Warnings}} = sync(Dir),
    ?assertMatch([_], [W || W <- Warnings, string:find(W, "Bt6888Child") =/= nomatch]).

%% The class is there as soon as its module is loaded.
superclass_changed_before_its_install_ends(Dir) ->
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Actor', 2),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
    meck:new(beamtalk_repl_loader_support, [passthrough]),
    meck:expect(beamtalk_repl_loader_support, module_protocols, fun(Module) ->
        [ok = build_base('Value') || Module =:= ?BASE],
        meck:passthrough([Module])
    end),
    {ok, #{warnings := Warnings}} = sync(Dir),
    ?assertMatch([_], [W || W <- Warnings, string:find(W, "Bt6888Child") =/= nomatch]).

build_base(Superclass) ->
    beamtalk_test_log:quietly(fun() ->
        {ok, _} = beamtalk_class_builder:register(#{
            className => 'Bt6888Base', superclassRef => Superclass
        })
    end),
    ok.

replaced_edits_are_reported(Dir) ->
    ok = edit(Dir),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
    ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
    ?assertEqual({ok, ?EDIT}, defined_by(<<"Bt6888Base">>)),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    {ok, #{warnings := Warnings}} = sync(Dir),
    ?assertMatch([_], [
        W
     || W <- Warnings, string:find(W, "replaced the Bt6888Base that was loaded") =/= nomatch
    ]),
    ?assertEqual({ok, ?BASE}, defined_by(<<"Bt6888Base">>)).

edits_survive_a_failed_load(Dir) ->
    ok = edit(Dir),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    ?assertMatch({error, #beamtalk_error{kind = dependency_load_failed}}, sync(Dir)),
    ?assertEqual({ok, ?EDIT}, defined_by(<<"Bt6888Base">>)).

%% BT-5166: the previous code that comes back is the file's, so the change is made to it again.
a_changed_method_survives_a_failed_load(Dir) ->
    ok = with_workspace(Dir),
    ok = write_base(Dir, "1"),
    {ok, _} = sync(Dir),
    ok = change_base("2"),
    ?assertEqual(2, base_answer()),
    ok = write_base(Dir, "3"),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_load_failed, Error#beamtalk_error.kind),
    ?assertEqual(nomatch, string:find(message(Error), "did not come back")),
    ?assertEqual(2, base_answer()),
    ?assertNotEqual(
        nomatch, string:find(beamtalk_workspace_class_source:find(<<"Bt6888Base">>), "=> 2")
    ),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 3),
    {ok, #{warnings := Warnings}} = sync(Dir),
    ?assertMatch([_], [W || W <- Warnings, string:find(W, "Bt6888Base") =/= nomatch]),
    ?assertEqual(3, base_answer()),
    %% What the workspace had of the old version is gone.
    ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"Bt6888Base">>)).

a_change_that_does_not_come_back_is_named(Dir) ->
    ok = with_workspace(Dir),
    ok = write_base(Dir, "1"),
    {ok, _} = sync(Dir),
    ok = change_base("2"),
    ok = write_base(Dir, "3"),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    meck:new(beamtalk_repl_loader_methods, [passthrough]),
    meck:expect(beamtalk_repl_loader_methods, restore_class_source, fun(_, _) ->
        {error, broken}
    end),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_load_failed, Error#beamtalk_error.kind),
    assert_says("did not come back", Error),
    assert_says("Bt6888Base", Error),
    ?assertEqual(1, base_answer()).

%% Another client saves a method while the sync loads the modules before the class.
a_change_during_a_sync_is_replaced_with_a_warning(Dir) ->
    with_changes_during_sync(Dir, ?NATIVE, "2", fun() ->
        {ok, #{warnings := Warnings}} = sync(Dir),
        ?assertMatch([_], [W || W <- Warnings, string:find(W, "Bt6888Base") =/= nomatch]),
        ?assertEqual(3, base_answer()),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries())
    end).

a_change_during_a_sync_survives_its_failure(Dir) ->
    with_changes_during_sync(Dir, ?NATIVE, "2", fun() ->
        ok = break_child(Dir),
        {error, Error} = sync(Dir),
        ?assertEqual(nomatch, string:find(message(Error), "did not come back")),
        ?assertEqual(2, base_answer()),
        ?assertMatch([_], beamtalk_workspace_changelog:active_entries())
    end).

%% The save comes when the sync has loaded the class already, so it is a change of that.
a_change_of_the_new_version_during_a_sync_stays(Dir) ->
    with_changes_during_sync(Dir, ?BASE, "4", fun() ->
        {ok, #{warnings := Warnings}} = sync(Dir),
        ?assertEqual([], [W || W <- Warnings, string:find(W, "Bt6888Base") =/= nomatch]),
        ?assertEqual(4, base_answer()),
        ?assertMatch([_], beamtalk_workspace_changelog:active_entries())
    end).

%% The dependency's class had a live definition in a module of its own.
a_change_after_a_replaced_definition_stays(Dir) ->
    with_changes_during_sync(Dir, ?BASE, "4", fun() ->
        ok = edit(Dir),
        ok = beamtalk_repl_loader_support:store_class_source(
            <<"Bt6888Base">>, "Object subclass: Bt6888Base\n  class answer => 9\n"
        ),
        {ok, #{warnings := Warnings}} = sync(Dir),
        ?assertMatch([_], [W || W <- Warnings, string:find(W, "Bt6888Base") =/= nomatch]),
        ?assertEqual(4, base_answer()),
        ?assertMatch([_], beamtalk_workspace_changelog:active_entries())
    end).

%% A changed class can need what was changed in its superclass, so that comes first.
changes_come_back_in_the_order_of_the_classes(Dir) ->
    ok = with_workspace(Dir),
    ok = write_base(Dir, "1"),
    ok = write_child(Dir, "1"),
    {ok, _} = sync(Dir),
    ok = change_base("2"),
    ok = change_answer(<<"Bt6888Child">>, "2"),
    ok = write_base(Dir, "3"),
    ok = write_child(Dir, "3"),
    write_class(
        Dir,
        "bt6888_b",
        'bt@bt6888_b@grandchild',
        'Bt6888Grandchild',
        'Bt6888Child',
        1,
        "{ok, _} -> {error, broken}"
    ),
    Test = self(),
    meck:new(beamtalk_repl_loader_methods, [passthrough]),
    meck:expect(beamtalk_repl_loader_methods, restore_class_source, fun(Class, Source) ->
        Test ! {comes_back, Class},
        meck:passthrough([Class, Source])
    end),
    {error, Error} = sync(Dir),
    %% It was registered before its load failed.
    ok = beamtalk_test_class:stop('Bt6888Grandchild'),
    ?assertEqual(nomatch, string:find(message(Error), "did not come back")),
    ?assertEqual(
        [<<"Bt6888Base">>, <<"Bt6888Child">>],
        [
            receive
                {comes_back, Class} -> Class
            after 0 -> none
            end
         || _ <- [1, 2]
        ]
    ),
    ?assertEqual(2, beamtalk_class_dispatch:class_send('Bt6888Child', answer, [])).

%% The next sync tries again.
a_removal_that_is_refused_is_a_warning(Dir) ->
    ok = file:delete(
        filename:join([Dir, "_build/deps/bt6888_b/ebin", atom_to_list(?CHILD) ++ ".beam"])
    ),
    Busy = beamtalk_error:with_message(
        beamtalk_error:new(runtime_error, 'Workspace'), <<"edits are not available">>
    ),
    meck:new(beamtalk_repl_loader_support, [passthrough]),
    meck:expect(beamtalk_repl_loader_support, run_edit, fun
        ([<<"Bt6888Child">>], _Edit, Refused) -> Refused(Busy);
        (Classes, Edit, Refused) -> meck:passthrough([Classes, Edit, Refused])
    end),
    {ok, #{warnings := Warnings}} = sync(Dir),
    ?assertMatch([_], [
        W
     || W <- Warnings, string:find(W, "stays loaded: edits are not available") =/= nomatch
    ]),
    meck:unload(beamtalk_repl_loader_support),
    ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
    ?assertNot(beamtalk_class_registry:class_exists('Bt6888Child')).

a_change_of_a_new_version_that_goes_back_is_named(Dir) ->
    with_changes_during_sync(Dir, ?BASE, "4", fun() ->
        ok = break_child(Dir),
        {error, Error} = sync(Dir),
        assert_says("did not come back", Error),
        assert_says("your edits of Bt6888Base", Error),
        ?assertEqual(1, base_answer()),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries())
    end).

%% `Test` runs with a new version of the native module and the base class to be synced, and
%% somebody makes the base class answer `Answer` just after the sync has loaded `Module`.
with_changes_during_sync(Dir, Module, Answer, Test) ->
    ok = with_workspace(Dir),
    ok = write_base(Dir, "1"),
    {ok, _} = sync(Dir),
    write_native(Dir, 2),
    ok = write_base(Dir, "3"),
    ChangeLog = beamtalk_test_fs:start_changelog_workspace(),
    Made = atomics:new(1, []),
    meck:new(beamtalk_class_heritage, [passthrough]),
    meck:expect(beamtalk_class_heritage, own_field_kinds, fun(M) ->
        Kinds = meck:passthrough([M]),
        M =:= Module andalso atomics:exchange(Made, 1, 1) =:= 0 andalso change_base(Answer),
        Kinds
    end),
    try
        Test(),
        ?assertEqual(1, atomics:get(Made, 1))
    after
        beamtalk_test_fs:stop_changelog_workspace(ChangeLog)
    end.

break_child(Dir) ->
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ).

%% BT-5166: a file that a build has replaced is not what runs, and nothing is read from it.
a_method_is_changed_in_the_source_that_runs(Dir) ->
    ok = with_workspace(Dir),
    ok = write_base(Dir, "1"),
    {ok, _} = sync(Dir),
    ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(<<"Bt6888Base">>)),
    ok = write_base(Dir, "3"),
    Kept = beamtalk_workspace_class_source:find(<<"Bt6888Base">>),
    ?assertNotEqual(nomatch, string:find(Kept, "=> 1")),
    %% A release does not hold the loaded files, so there only the file on disk says it.
    meck:new(beamtalk_workspace_dependency_sync, [passthrough]),
    meck:expect(beamtalk_workspace_dependency_sync, loaded_binary, fun(_) -> error end),
    ?assertEqual(undefined, beamtalk_workspace_class_source:find(<<"Bt6888Base">>)),
    ok = write_base(Dir, "1"),
    ?assertEqual(Kept, beamtalk_workspace_class_source:find(<<"Bt6888Base">>)),
    ?assertEqual(undefined, beamtalk_workspace_class_source:find(<<"Object">>)),
    ?assertEqual(undefined, beamtalk_workspace_class_source:find(<<"Bt6888NoSuchClass">>)).

%% BT-5166: a class of a release has its `.beam` and no source file, and stays the module of
%% that `.beam`.
a_change_without_a_source_file_is_never_saved(Dir) ->
    ok = with_workspace(Dir),
    ok = write_base(Dir, "1"),
    {ok, _} = sync(Dir),
    Beam = code:which(?BASE),
    ChangeLog = beamtalk_test_fs:start_changelog_workspace(),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    try
        ok = change_base("2"),
        ok = change_base("3"),
        ?assertEqual(3, base_answer()),
        ?assertEqual(Beam, code:which(?BASE)),
        ?assertEqual(
            [<<"no-source-file">>, <<"no-source-file">>],
            [
                beamtalk_workspace_changelog:entry_not_flushable_reason(E)
             || E <- beamtalk_workspace_changelog:entries()
            ]
        ),
        ?assertEqual([], beamtalk_workspace_changelog:flushable_pending()),
        %% There is no source of the project to rewrite.
        Self = beamtalk_class_registry:resolve_class_object('Bt6888Base'),
        ?assertError(
            #{
                error := #beamtalk_error{
                    message = {beamtalk_string, <<"Cannot rename dependency class", _/binary>>}
                }
            },
            beamtalk_class_refactor:classRenameTo(Self, 'Bt6888Renamed')
        ),
        ?assertNot(beamtalk_class_registry:class_exists('Bt6888Renamed'))
    after
        ok = beamtalk_workspace_callback:unregister(),
        beamtalk_test_fs:stop_changelog_workspace(ChangeLog)
    end.

%% The base class as `beamtalk build` leaves it, with the source it was compiled from.
write_base(Dir, Answer) ->
    write_answer(Dir, "bt6888_a", ?BASE, "Object subclass: Bt6888Base", Answer).

write_child(Dir, Answer) ->
    write_answer(Dir, "bt6888_b", ?CHILD, "Bt6888Base subclass: Bt6888Child", Answer).

write_answer(Dir, Dependency, Module, Header, Answer) ->
    Source = Header ++ "\n  class answer => " ++ Answer ++ "\n",
    {ok, Binary, _Classes, Module, _Warnings} =
        beamtalk_repl_compiler:compile_class_file(Source, "", atom_to_binary(Module)),
    File = filename:join([Dir, "_build/deps", Dependency, "ebin", atom_to_list(Module) ++ ".beam"]),
    ok = file:write_file(
        File ++ ".new", beamtalk_source_chunk:add(Binary, list_to_binary(Source))
    ),
    file:rename(File ++ ".new", File).

change_base(Answer) ->
    change_answer(<<"Bt6888Base">>, Answer).

change_answer(Class, Answer) ->
    {ok, _, _, _, _} = beamtalk_repl_loader_methods:install_method(
        Class,
        <<"answer">>,
        list_to_binary("answer => " ++ Answer),
        durable,
        <<"test">>,
        human,
        [],
        beamtalk_repl_state:new(),
        true
    ),
    ok.

base_answer() ->
    beamtalk_class_dispatch:class_send('Bt6888Base', answer, []).

%% Both dependencies have a protocol of one name (BT-6949): the one that was registered
%% still is, though the other one's previous code was loaded again after it.
a_registered_protocol_survives_a_failed_load(Dir) ->
    ok = with_workspace(Dir),
    Declares = fun(Module) -> declares(Module, ['Bt6949Greets']) end,
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2, Declares(?BASE)),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, Declares(?CHILD)),
    ?assertMatch({ok, _}, sync(Dir)),
    [
        beamtalk_workspace_meta:replace_protocol_sources(File, [
            File#{name => <<"Bt6949Greets">>, source => ""}
        ])
     || {Package, Module} <- [{<<"bt6888_a">>, ?BASE}, {<<"bt6888_b">>, ?CHILD}],
        File <- [#{package => Package, module => Module}]
    ],
    Registered = fun() ->
        maps:get(module, beamtalk_protocol_registry:protocol_info('Bt6949Greets'))
    end,
    ?assertEqual(?CHILD, Registered()),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 3, Declares(?BASE)),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 3, "{ok, _} -> {error, broken}"
    ),
    ?assertMatch({error, #beamtalk_error{kind = dependency_load_failed}}, sync(Dir)),
    ?assertEqual(?CHILD, Registered()),
    [ok = beamtalk_protocol_registry:unregister_protocol(M) || M <- [?BASE, ?CHILD]].

%% BT-6964: both packages have one protocol, the second's is registered, and another
%% protocol moves from the first package to the second. Its old module is not to be
%% activated for it: that would register the first package's protocol of the shared name.
a_protocol_that_moved_leaves_the_others_registered(Dir) ->
    ok = with_workspace(Dir),
    Track = fun(Package, Module, Names) ->
        File = #{package => Package, module => Module},
        beamtalk_workspace_meta:replace_protocol_sources(File, [
            File#{name => atom_to_binary(Name), source => ""}
         || Name <- Names
        ])
    end,
    Registered = fun(Name) -> maps:get(module, beamtalk_protocol_registry:protocol_info(Name)) end,
    Write = fun(Version, OfBase, OfChild) ->
        write_class(
            Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', Version, declares(?BASE, OfBase)
        ),
        write_class(
            Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', Version, declares(?CHILD, OfChild)
        )
    end,
    Write(2, ['Bt6964Shared', 'Bt6964Moves'], ['Bt6964Shared']),
    ?assertMatch({ok, _}, sync(Dir)),
    ?assertEqual({?CHILD, ?BASE}, {Registered('Bt6964Shared'), Registered('Bt6964Moves')}),
    Write(3, ['Bt6964Shared'], ['Bt6964Shared', 'Bt6964Moves']),
    meck:new(beamtalk_repl_loader_support, [passthrough]),
    try
        %% These modules carry no protocol text of their own.
        meck:expect(beamtalk_repl_loader_support, track_module_protocols, fun
            (?BASE, _, _) ->
                _ = Track(<<"bt6888_a">>, ?BASE, ['Bt6964Shared']),
                ok;
            (?CHILD, _, _) ->
                _ = Track(<<"bt6888_b">>, ?CHILD, ['Bt6964Shared', 'Bt6964Moves']),
                ok
        end),
        ?assertMatch({ok, _}, sync(Dir))
    after
        meck:unload(beamtalk_repl_loader_support)
    end,
    ?assertEqual({?CHILD, ?CHILD}, {Registered('Bt6964Shared'), Registered('Bt6964Moves')}),
    [ok = beamtalk_protocol_registry:unregister_protocol(M) || M <- [?BASE, ?CHILD]].

%% The clause with which `write_class/7` registers protocols too.
declares(Module, Names) ->
    lists:flatten([
        "{ok, _} -> ",
        lists:join(", ", [
            io_lib:format(
                "ok = beamtalk_protocol_registry:register_protocol(#{"
                "name => ~p, module => ~p, required_methods => [], type_params => []})",
                [Name, Module]
            )
         || Name <- Names
        ])
    ]).

%% A live definition of the base class: another module than the dependency's.
edit(Dir) ->
    Elsewhere = filename:join(Dir, "elsewhere"),
    write_class(Elsewhere, "bt6888_a", ?EDIT, 'Bt6888Base', 'Object', 9),
    true = code:add_pathz(filename:join(Elsewhere, "_build/deps/bt6888_a/ebin")),
    {module, ?EDIT} = code:ensure_loaded(?EDIT),
    ?assertEqual({ok, ?EDIT}, defined_by(<<"Bt6888Base">>)),
    ok.

defined_by(Class) ->
    beamtalk_repl_loader_changelog_entries:class_module(Class).

modules_that_are_gone_are_removed(Dir) ->
    ?assertEqual({1, 1, 1}, versions()),
    ok = file:delete(
        filename:join([Dir, "_build/deps/bt6888_b/ebin", atom_to_list(?CHILD) ++ ".beam"])
    ),
    ok = file:delete(
        filename:join([Dir, "_build/dev/native/ebin", atom_to_list(?NATIVE) ++ ".beam"])
    ),
    %% The user removed nothing, so nothing is recorded (BT-6970).
    ChangeLog = beamtalk_test_fs:start_changelog_workspace(),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    try
        ?assertMatch({ok, #{dependencies := [<<"bt6888_b">>]}}, sync(Dir)),
        ?assertEqual([], beamtalk_workspace_changelog:entries())
    after
        ok = beamtalk_workspace_callback:unregister(),
        beamtalk_test_fs:stop_changelog_workspace(ChangeLog)
    end,
    ?assertNot(beamtalk_class_registry:class_exists('Bt6888Child')),
    ?assertEqual(false, code:is_loaded(?NATIVE)),
    ?assertEqual(1, ?BASE:version()),
    ?assertMatch({ok, #{dependencies := []}}, sync(Dir)).

%% BT-7365: a dependency whose files moved into folders has all its classes in other modules.
the_old_module_of_a_moved_class_is_unloaded(Dir) ->
    New = move_child(Dir, 2),
    try
        ?assertMatch({ok, #{warnings := [], dependencies := [<<"bt6888_b">>]}}, sync(Dir)),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_module('Bt6888Child')),
        ?assertNot(erlang:module_loaded(?CHILD)),
        ?assertMatch({ok, #{warnings := [], dependencies := []}}, sync(Dir))
    after
        remove_moved(New)
    end.

%% The process is not ended and goes on with the old code. A process with the module's callbacks
%% runs none of it while it waits.
an_old_module_that_runs_stays(Dir) ->
    Running = spawn(?CHILD, wait, []),
    Idle = idle_actor(?CHILD),
    New = move_child(Dir, 2),
    try
        {ok, #{warnings := [Warning]}} = sync(Dir),
        ?assertNotEqual(nomatch, string:find(Warning, "Old code of dependency 'bt6888_b'")),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_module('Bt6888Child')),
        ok = beamtalk_test_proc:kill_and_wait(Idle),
        %% The project is up to date: nothing is loaded or said again.
        ?assertMatch({ok, #{warnings := [], dependencies := []}}, sync(Dir)),
        ?assertEqual(1, answer_of(Running)),
        ok = beamtalk_test_proc:kill_and_wait(Running),
        ?assertMatch({ok, #{warnings := [], dependencies := []}}, sync(Dir)),
        ?assertNot(erlang:module_loaded(?CHILD))
    after
        [exit(P, kill) || P <- [Running, Idle]],
        remove_moved(New)
    end.

%% Freeing the module would break the block, wherever it is.
an_old_module_with_a_kept_block_stays(Dir) ->
    Table = ets:new(bt7365_blocks, [public]),
    true = ets:insert(Table, {block, #{do => [?CHILD:block()]}}),
    Block0 = ?CHILD:block(),
    Holder = spawn(fun() ->
        receive
            {answer, To} -> To ! {self(), Block0()}
        end
    end),
    New = move_child(Dir, 2),
    try
        {ok, #{warnings := [Warning]}} = sync(Dir),
        ?assertNotEqual(nomatch, string:find(Warning, pid_to_list(Holder))),
        ?assertEqual(1, answer_of(Holder)),
        ?assertMatch({ok, _}, sync(Dir)),
        [{block, #{do := [Block]}}] = ets:lookup(Table, block),
        ?assertEqual(1, Block()),
        ?assert(erlang:module_loaded(?CHILD))
    after
        ets:delete(Table),
        remove_moved(New)
    end.

old_code_can_ask_for_the_sync(Dir) ->
    New = move_child(Dir, 2),
    try
        ?assertMatch({{ok, #{warnings := [_]}}, 1}, ?CHILD:call(fun() -> sync(Dir) end)),
        ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
        ?assertNot(erlang:module_loaded(?CHILD))
    after
        remove_moved(New)
    end.

%% A hibernated process has no stack, and nobody else can read a private table.
a_block_that_nobody_can_see_goes_on_working(Dir) ->
    Hibernated = spawn(fun() ->
        Table = ets:new(bt7365_blocks, [private]),
        true = ets:insert(Table, {block, ?CHILD:block()}),
        erlang:hibernate(?MODULE, answer_with, [?CHILD:block(), Table])
    end),
    ok = beamtalk_test_wait:until(fun() ->
        erlang:process_info(Hibernated, current_function) =:=
            {current_function, {erlang, hibernate, 3}}
    end),
    New = move_child(Dir, 2),
    try
        ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
        ?assertNot(erlang:module_loaded(?CHILD)),
        ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
        ?assertEqual({1, 1}, answer_of(Hibernated))
    after
        exit(Hibernated, kill),
        remove_moved(New)
    end.

%% Such a block would fail without the module, and can be where nobody sees it.
an_old_module_whose_block_names_it_stays(Dir) ->
    Registered = io_lib:format("{ok, _} -> put(block, fun() -> ~p:version() end), ok", [?CHILD]),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, Registered),
    {ok, _} = sync(Dir),
    %% Only the block is a reason to stay.
    true = code:soft_purge(?CHILD),
    stays_for_good(Dir, 2).

%% What the code from before the reload has for blocks can't be told.
an_old_module_that_was_reloaded_stays(Dir) ->
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
    {ok, _} = sync(Dir),
    stays_for_good(Dir, 2).

stays_for_good(Dir, Version) ->
    New = move_child(Dir, 3),
    try
        {ok, #{warnings := [Warning]}} = sync(Dir),
        ?assertNotEqual(
            nomatch, string:find(Warning, "'bt6888_b' that stay loaded until the workspace")
        ),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_module('Bt6888Child')),
        ?assertEqual(Version, ?CHILD:version()),
        ?assertMatch({ok, #{warnings := [], dependencies := []}}, sync(Dir))
    after
        remove_moved(New)
    end.

a_class_moves_back_to_a_module_that_stayed(Dir) ->
    Idle = idle_actor(?CHILD),
    New = move_child(Dir, 2),
    try
        ?assertMatch({ok, #{warnings := [_]}}, sync(Dir)),
        ok = file:delete(child_file(Dir, New)),
        %% The code that the module still has.
        write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 1),
        ?assertMatch({ok, #{warnings := [], dependencies := [<<"bt6888_b">>]}}, sync(Dir)),
        ?assertEqual({ok, ?CHILD}, beamtalk_class_metadata:lookup_module('Bt6888Child')),
        ?assertNot(erlang:module_loaded(New)),
        ?assert(is_process_alive(Idle))
    after
        exit(Idle, kill),
        beamtalk_test_module:unload(New)
    end.

a_class_that_moved_goes_back_when_a_later_load_fails(Dir) ->
    Running = spawn(?BASE, wait, []),
    New = move_base(Dir, ?BASE, 'bt@bt6888_a@folder@base', 2),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    try
        {error, Error} = sync(Dir),
        assert_says("Nothing was loaded and the previous code goes on", Error),
        ?assertEqual({ok, ?BASE}, beamtalk_class_metadata:lookup_module('Bt6888Base')),
        ?assertEqual({1, 1, 1}, versions()),
        ?assertNot(erlang:module_loaded(New)),
        ?assertEqual(1, answer_of(Running))
    after
        exit(Running, kill),
        beamtalk_test_module:unload(New)
    end.

%% The class is where it was, and the module that had stayed has its own code.
a_class_that_moved_back_leaves_again_when_a_later_load_fails(Dir) ->
    Idle = idle_actor(?BASE),
    New = move_base(Dir, ?BASE, 'bt@bt6888_a@folder@base', 2),
    try
        Error = move_back_and_fail(Dir, New),
        assert_says("Nothing was loaded and the previous code goes on", Error),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_module('Bt6888Base')),
        ?assertEqual({2, 1}, {New:version(), ?BASE:version()}),
        ?assert(is_process_alive(Idle)),
        %% The next sync has all of it to do again.
        write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
        {ok, _} = sync(Dir),
        ?assertEqual({ok, ?BASE}, beamtalk_class_metadata:lookup_module('Bt6888Base')),
        ?assertEqual(3, ?BASE:version())
    after
        exit(Idle, kill),
        beamtalk_test_module:unload(New)
    end.

%% The VM has room for two versions of a module: the first one can't come back while a process still
%% runs it, below the one that failed.
undoing_a_move_ends_no_process(Dir) ->
    Running = spawn(?BASE, wait, []),
    New = move_base(Dir, ?BASE, 'bt@bt6888_a@folder@base', 2),
    try
        Error = move_back_and_fail(Dir, New),
        assert_says(atom_to_list(?BASE) ++ " could not be restored", Error),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_module('Bt6888Base')),
        ?assertEqual(2, New:version()),
        ?assert(is_process_alive(Running))
    after
        exit(Running, kill),
        beamtalk_test_module:unload(New)
    end.

%% Its module stayed loaded, and the file is still the same.
a_move_that_was_undone_is_done_by_the_next_sync(Dir) ->
    New = 'bt@bt6888_a@folder@base',
    Block = io_lib:format("{ok, _} -> put(block, fun() -> ~p:version() end), ok", [New]),
    ok = file:delete(
        filename:join([Dir, "_build/deps/bt6888_a/ebin", atom_to_list(?BASE) ++ ".beam"])
    ),
    write_class(Dir, "bt6888_a", New, 'Bt6888Base', 'Object', 2, Block),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    %% sleep: a file counts as the same by its times once it is two seconds old
    timer:sleep(2100),
    try
        {error, _} = sync(Dir),
        ?assertEqual({ok, ?BASE}, beamtalk_class_metadata:lookup_module('Bt6888Base')),
        ?assert(erlang:module_loaded(New)),
        write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2),
        ?assertMatch({ok, _}, sync(Dir)),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_module('Bt6888Base'))
    after
        beamtalk_test_module:unload(New)
    end.

%% As one that only defines a protocol.
a_module_without_a_class_is_unloaded(Dir) ->
    Module = 'bt@bt6888_b@shapes',
    Ebin = filename:join(Dir, "_build/deps/bt6888_b/ebin"),
    write_module(Ebin, version_source(Module, 1)),
    try
        ?assertMatch({ok, #{errors := []}}, sync(Dir)),
        ?assertEqual(1, Module:version()),
        ok = file:delete(filename:join(Ebin, atom_to_list(Module) ++ ".beam")),
        ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
        ?assertNot(erlang:module_loaded(Module))
    after
        beamtalk_test_module:unload(Module)
    end.

move_back_and_fail(Dir, New) ->
    ?assertMatch({ok, #{warnings := [_]}}, sync(Dir)),
    ?BASE = move_base(Dir, New, ?BASE, 3),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    {error, Error} = sync(Dir),
    Error.

%% With it stays the rest that went, which its code can call.
a_removed_class_stays_while_it_runs(Dir) ->
    Idle = idle_actor(?CHILD),
    ok = file:delete(child_file(Dir, ?CHILD)),
    try
        {ok, #{warnings := [Warning]}} = sync(Dir),
        ?assertNotEqual(nomatch, string:find(Warning, "Bt6888Child is no longer part")),
        ?assert(is_process_alive(Idle)),
        ?assert(beamtalk_class_registry:class_exists('Bt6888Child')),
        ok = beamtalk_test_proc:kill_and_wait(Idle),
        ?assertMatch({ok, #{warnings := [], dependencies := [<<"bt6888_b">>]}}, sync(Dir)),
        ?assertNot(beamtalk_class_registry:class_exists('Bt6888Child'))
    after
        exit(Idle, kill)
    end.

a_dependency_that_is_taken_out_is_unloaded(Dir) ->
    %% Loads the native module, and the sync learns whose it is.
    {1, 1, 1} = versions(),
    {ok, _} = sync(Dir),
    Idle = idle_actor(?NATIVE),
    ok = beamtalk_test_fs:rm_rf(filename:join(Dir, "_build/deps/bt6888_b")),
    ok = beamtalk_test_fs:rm_rf(filename:join(Dir, "_build/deps/bt6888_a")),
    ok = file:delete(
        filename:join([Dir, "_build/dev/native/ebin", atom_to_list(?NATIVE) ++ ".beam"])
    ),
    meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
        {ok, #{current => true, dependencies => [], packages => []}}
    end),
    try
        {ok, _} = sync(Dir),
        %% Nothing of `bt6888_b` runs, but `bt6888_a` has a native process.
        ?assertNot(erlang:module_loaded(?CHILD)),
        ?assert(is_process_alive(Idle)),
        ?assert(erlang:module_loaded(?NATIVE)),
        ?assert(beamtalk_class_registry:class_exists('Bt6888Base')),
        ok = beamtalk_test_proc:kill_and_wait(Idle),
        ?assertMatch({ok, #{warnings := []}}, sync(Dir)),
        ?assertNot(erlang:module_loaded(?NATIVE)),
        ?assertNot(erlang:module_loaded(?BASE)),
        ?assertNot(beamtalk_class_registry:class_exists('Bt6888Base'))
    after
        exit(Idle, kill)
    end.

move_base(Dir, Old, New, Version) ->
    ok = file:delete(
        filename:join([Dir, "_build/deps/bt6888_a/ebin", atom_to_list(Old) ++ ".beam"])
    ),
    write_class(Dir, "bt6888_a", New, 'Bt6888Base', 'Object', Version),
    New.

%% The class `Bt6888Child` as from a file in a folder.
move_child(Dir, Version) ->
    New = 'bt@bt6888_b@folder@child',
    ok = file:delete(child_file(Dir, ?CHILD)),
    write_class(Dir, "bt6888_b", New, 'Bt6888Child', 'Bt6888Base', Version),
    New.

child_file(Dir, Module) ->
    filename:join([Dir, "_build/deps/bt6888_b/ebin", atom_to_list(Module) ++ ".beam"]).

remove_moved(Module) ->
    beamtalk_workspace_module_removal:remove_class(Module, #{Module => <<"Bt6888Child">>}),
    beamtalk_test_module:unload(Module).

%% A process that waits as a behaviour does, in none of the callback module's functions.
%% White-box: `proc_lib` puts the callback module there, which tells whose process an idle one is.
idle_actor(Module) ->
    Test = self(),
    Pid = spawn(fun() ->
        put('$initial_call', {Module, init, 1}),
        Test ! {ready, self()},
        receive
            stop -> ok
        end
    end),
    receive
        {ready, Pid} -> Pid
    end.

answer_with(Block, Table) ->
    receive
        {answer, To} ->
            [{block, InTable}] = ets:lookup(Table, block),
            To ! {self(), {Block(), InTable()}}
    end.

answer_of(Pid) ->
    Pid ! {answer, self()},
    receive
        {Pid, Answer} -> Answer
    after 1000 -> no_answer
    end.

a_dependency_added_later_is_loaded(Dir) ->
    New = 'bt@bt6888_c@late',
    write_class(Dir, "bt6888_c", New, 'Bt6888Late', 'Object', 1),
    meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
        {ok, #{dependencies := Dependencies} = State} = answer(true),
        {ok, State#{
            dependencies := Dependencies ++ [#{name => <<"bt6888_c">>, native_modules => []}]
        }}
    end),
    try
        ?assertMatch({ok, #{dependencies := [<<"bt6888_c">>]}}, sync(Dir)),
        ?assertEqual(1, New:version())
    after
        {ok, _} = beamtalk_runtime_api:remove_class_from_system('Bt6888Late'),
        beamtalk_test_module:unload(New)
    end.

%%====================================================================
%% Building
%%====================================================================

an_unchanged_project_runs_no_build(Dir) ->
    {ok, _} = sync(Dir),
    ?assertEqual(0, meck:num_calls(beamtalk_compiler_port, cli_binary, '_')).

%% The build replaced files before it failed. The code of a module that had not
%% been used by then is still the previous one.
a_failed_build_loads_nothing(Dir) ->
    ?assertEqual(false, code:is_loaded(?NATIVE)),
    state(false),
    building(fun(_ProjectPath) ->
        write_native(Dir, 2),
        write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
        {error, <<"Failed to compile dependency 'bt6888_b'">>}
    end),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_build_failed, Error#beamtalk_error.kind),
    assert_says("'bt6888_b'", Error),
    ?assertEqual({1, 1, 1}, versions()).

a_build_overtaken_by_changes_is_not_loaded(Dir) ->
    state(false),
    building(fun(_ProjectPath) ->
        write_native(Dir, 2),
        {ok, []}
    end),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_build_failed, Error#beamtalk_error.kind),
    assert_says("changed again", Error),
    ?assertEqual({1, 1, 1}, versions()).

a_raised_dependency_is_in_the_warnings(Dir) ->
    state(false),
    building(fun(_ProjectPath) ->
        write_native(Dir, 2),
        state(true),
        {ok, [<<"b 0.1.0 -> 0.1.1 (a 0.1.0 needs 0.1.1)">>]}
    end),
    {ok, #{warnings := Warnings}} = sync(Dir),
    ?assert(
        lists:member(<<"Dependency versions: b 0.1.0 -> 0.1.1 (a 0.1.0 needs 0.1.1)">>, Warnings)
    ),
    {ok, #{warnings := Later}} = sync(Dir),
    ?assertEqual([], [W || <<"Dependency versions", _/binary>> = W <- Later]).

%% `Build` in place of `beamtalk deps build`.
building(Build) ->
    meck:expect(beamtalk_compiler_port, cli_binary, fun() -> {ok, "beamtalk"} end),
    meck:new(beamtalk_workspace_dependency_build, [passthrough]),
    meck:expect(beamtalk_workspace_dependency_build, run, fun(_Cli, Path) -> Build(Path) end).

a_missing_command_is_reported(Dir) ->
    state(false),
    meck:expect(beamtalk_compiler_port, cli_binary, fun() -> error end),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_build_failed, Error#beamtalk_error.kind),
    assert_says("not found", Error).

%%====================================================================
%% rebar3 packages, two syncs
%%====================================================================

a_changed_package_is_loaded(Dir) ->
    true = code:add_pathz(write_package(Dir, 1)),
    %% Not in use yet: a new version is simply the one that gets loaded.
    write_package(Dir, 2),
    ?assertMatch({ok, #{dependencies := []}}, sync(Dir)),
    ?assertEqual(2, ?PACKAGE:version()),
    ?assertMatch({ok, #{dependencies := []}}, sync(Dir)),
    Process = serve(),
    write_package(Dir, 3),
    write_native(Dir, 2),
    Mark = beamtalk_class_derived_cache:generation(),
    ?assertMatch({ok, #{dependencies := [<<"bt6888_a">>, <<"bt6888_hex">>]}}, sync(Dir)),
    ?assertNotEqual(Mark, beamtalk_class_derived_cache:generation()),
    ?assertEqual(3, ?PACKAGE:version()),
    ?assertEqual({1, 1, 2}, versions()),
    ?assertEqual(2, version_of(Process)),
    ?assertMatch({ok, #{dependencies := []}}, sync(Dir)),
    ok = beamtalk_test_proc:kill_and_wait(Process).

%% The VM keeps two versions of a module: the next load would end the process.
a_package_whose_old_code_still_runs_is_refused(Dir) ->
    ok = with_package(Dir),
    Process = serve(),
    write_package(Dir, 2),
    {ok, _} = sync(Dir),
    write_package(Dir, 3),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    write_native(Dir, 2),
    Loads = traced_loads(fun() ->
        {error, Error} = sync(Dir),
        ?assertEqual(dependency_load_failed, Error#beamtalk_error.kind),
        assert_says("bt6888_hex (module bt6888_package)", Error),
        assert_says(pid_to_list(Process), Error)
    end),
    %% The native module had not been used, so its previous code is loaded.
    ?assertEqual([?NATIVE], Loads),
    ?assertEqual({1, 1, 1}, versions()),
    ?assertEqual(2, ?PACKAGE:version()),
    ?assertEqual(1, version_of(Process)),
    ok = beamtalk_test_proc:kill_and_wait(Process),
    ?assertMatch({ok, #{dependencies := [<<"bt6888_a">>, <<"bt6888_hex">>]}}, sync(Dir)),
    ?assertEqual({2, 1, 2}, versions()),
    ?assertEqual(3, ?PACKAGE:version()).

a_package_stays_when_other_code_does_not_load(Dir) ->
    ok = with_package(Dir),
    write_package(Dir, 2),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    ?assertMatch({error, #beamtalk_error{kind = dependency_load_failed}}, sync(Dir)),
    ?assertEqual(1, ?PACKAGE:version()),
    ?assertEqual({1, 1, 1}, versions()).

%% A process enters the old code between the check and the load.
a_package_that_does_not_load_undoes_the_other_code(Dir) ->
    ok = with_package(Dir),
    Process = serve(),
    write_package(Dir, 2),
    {ok, _} = sync(Dir),
    write_package(Dir, 3),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    meck:new(beamtalk_repl_loader_support, [passthrough]),
    meck:expect(beamtalk_repl_loader_support, await_old_code_unused, fun([?PACKAGE]) -> ok end),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_load_failed, Error#beamtalk_error.kind),
    assert_says("bt6888_hex (module bt6888_package)", Error),
    ?assertEqual({1, 1, 1}, versions()),
    ?assertEqual(2, ?PACKAGE:version()),
    ?assertEqual(1, version_of(Process)),
    ok = beamtalk_test_proc:kill_and_wait(Process).

other_code_that_cannot_be_undone_is_named(Dir) ->
    ok = with_package(Dir),
    Process = serve(),
    write_package(Dir, 2),
    {ok, _} = sync(Dir),
    write_package(Dir, 3),
    write_native(Dir, 2),
    meck:new(beamtalk_repl_loader_support, [passthrough]),
    meck:expect(beamtalk_repl_loader_support, await_old_code_unused, fun([?PACKAGE]) -> ok end),
    meck:expect(
        beamtalk_repl_loader_support,
        load_module_binary,
        ['_', '_', '_'],
        %% The previous module, the new one, and going back.
        meck:seq([meck:passthrough(), meck:passthrough(), meck:val({error, busy})])
    ),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_load_failed, Error#beamtalk_error.kind),
    assert_says("The previous code of " ++ atom_to_list(?NATIVE) ++ " could not be", Error),
    ?assertEqual(nomatch, string:find(message(Error), "nothing was loaded")),
    ?assertEqual({1, 1, 2}, versions()),
    ok = beamtalk_test_proc:kill_and_wait(Process).

an_added_package_is_stopped_when_other_code_does_not_load(Dir) ->
    _ = write_app(Dir, bt6888_added, []),
    added(<<"bt6888_added">>),
    write_class(
        Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 2, "{ok, _} -> {error, broken}"
    ),
    ?assertMatch({error, #beamtalk_error{kind = dependency_load_failed}}, sync(Dir)),
    ?assertNot(is_running(bt6888_added)),
    write_class(Dir, "bt6888_b", ?CHILD, 'Bt6888Child', 'Bt6888Base', 3),
    ?assertMatch({ok, _}, sync(Dir)),
    ?assert(is_running(bt6888_added)).

a_package_with_code_at_load_is_refused(Dir) ->
    ok = with_package(Dir),
    write_package(Dir, 2, "-on_load(init/0).\n"),
    write_native(Dir, 2),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_load_failed, Error#beamtalk_error.kind),
    assert_says("bt6888_hex (module bt6888_package): it runs code of its own", Error),
    ?assertEqual(1, ?PACKAGE:version()),
    ?assertEqual({1, 1, 1}, versions()).

an_added_package_is_started(Dir) ->
    _ = write_app(Dir, bt6888_added, []),
    added(<<"bt6888_added">>),
    ?assertMatch({ok, _}, sync(Dir)),
    ?assert(is_running(bt6888_added)),
    %% One that somebody stopped is left so.
    ok = application:stop(bt6888_added),
    ?assertMatch({ok, _}, sync(Dir)),
    ?assertNot(is_running(bt6888_added)).

an_added_package_that_does_not_start_is_refused(Dir) ->
    _ = write_app(Dir, bt6888_added, [{applications, [bt6888_no_such_app]}]),
    added(<<"bt6888_added">>),
    write_native(Dir, 2),
    {error, Error} = sync(Dir),
    ?assertEqual(dependency_load_failed, Error#beamtalk_error.kind),
    assert_says("bt6888_added", Error),
    assert_says("bt6888_no_such_app", Error),
    ?assertEqual({1, 1, 1}, versions()),
    %% Tried again when it is mended.
    _ = write_app(Dir, bt6888_added, []),
    ?assertMatch({ok, #{dependencies := [<<"bt6888_a">>]}}, sync(Dir)),
    ?assert(is_running(bt6888_added)).

%% The package `bt6888_hex`, version 1, in use as from the workspace's start.
with_package(Dir) ->
    added(<<"bt6888_hex">>),
    true = code:add_pathz(write_package(Dir, 1)),
    {ok, _} = application:ensure_all_started(bt6888_hex),
    ?assertEqual(1, ?PACKAGE:version()),
    ok.

added(Package) ->
    meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
        {ok, #{packages := Packages} = State} = answer(true),
        {ok, State#{packages := [Package | Packages]}}
    end).

is_running(App) ->
    lists:keymember(App, 1, application:which_applications()).

%% A process that stays in the package's code of now.
serve() ->
    Process = spawn(?PACKAGE, serve, []),
    _ = version_of(Process),
    Process.

version_of(Process) ->
    Process ! {version, self()},
    receive
        {Process, Version} -> Version
    end.

two_syncs_do_not_interleave(Dir) ->
    Test = self(),
    meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
        Test ! {in_sync, self()},
        receive
            go_on -> answer(true)
        end
    end),
    [A, B] = [spawn_monitor(fun() -> {ok, _} = sync(Dir) end) || _ <- [1, 2]],
    First = in_sync(),
    ok = beamtalk_test_wait:until(fun() ->
        length(beamtalk_fifo_lock:queue(beamtalk_workspace_project_sync)) =:= 2
    end),
    receive
        {in_sync, _} -> error(two_syncs_at_once)
    after 0 -> ok
    end,
    First ! go_on,
    Second = in_sync(),
    ?assertNotEqual(First, Second),
    Second ! go_on,
    [
        receive
            {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
        end
     || {Pid, Ref} <- [A, B]
    ].

in_sync() ->
    receive
        {in_sync, Pid} -> Pid
    end.

%%====================================================================
%% The project after its dependencies
%%====================================================================

%% The dependency's code is loaded and the project's is not when a sync dies there
%% (an interrupt, a closed connection), so the next sync still has it to do.
a_stopped_sync_leaves_the_project_to_be_compiled(Dir) ->
    ok = with_workspace(Dir),
    File = filename:join([Dir, "src", "bt6888_app.bt"]),
    ok = file:write_file(File, "Object subclass: Bt6888App\n"),
    compiling(fun(_) -> {ok, []} end),
    {ok, _} = sync(Dir),
    ?assertEqual([{File, disk}], compiled()),
    {ok, _} = sync(Dir),
    ?assertEqual([], compiled()),

    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    compiling(fun(_) -> exit(self(), kill) end),
    {Pid, Ref} = spawn_monitor(fun() -> sync(Dir) end),
    receive
        {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(killed, Reason)
    end,
    ?assertEqual({2, 1, 1}, versions()),

    ?assertEqual([{File, disk}], compiled()),
    compiling(fun(_) -> {ok, []} end),
    {ok, _} = sync(Dir),
    ?assertEqual([{File, disk}], compiled()),
    {ok, _} = sync(Dir),
    ?assertEqual([], compiled()).

%% BT-6964: the sync stops when the changed file is loaded, or the deleted one is gone, and
%% the class that uses the protocol is not compiled yet.
a_stopped_sync_leaves_the_users_of_a_protocol_to_be_compiled(Dir) ->
    ok = with_workspace(Dir),
    Executor = beamtalk_test_boot:ensure_server(beamtalk_workspace_edit_executor),
    [Greets, User] = [
        filename:join([Dir, "src", Name])
     || Name <- ["bt6964_greets.bt", "bt6964_user.bt"]
    ],
    Write = fun(Protocol) ->
        ok = file:write_file(
            Greets, ["Protocol define: ", Protocol, "\n  greeting -> Integer => 1\n"]
        )
    end,
    StopAtUser = fun() ->
        meck:expect(beamtalk_repl_loader_reload, reload_class_file, fun(Path, Session, Options) ->
            Path =:= User andalso exit(self(), kill),
            meck:passthrough([Path, Session, Options])
        end),
        {Pid, Ref} = spawn_monitor(fun() -> sync(Dir) end),
        receive
            {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(killed, Reason)
        end,
        meck:delete(beamtalk_repl_loader_reload, reload_class_file, 3)
    end,
    Errors = fun() ->
        {ok, #{errors := Found}} = sync(Dir),
        [{Path, Message} || #{<<"path">> := Path, <<"message">> := Message} <- Found]
    end,
    try
        ok = file:write_file(User, "Value subclass: Bt6964User\n  uses: Bt6964Greets\n"),
        Write("Bt6964Greets"),
        ?assertEqual([], Errors()),
        lists:foreach(
            fun(Change) ->
                Change(),
                ok = StopAtUser(),
                [{Path, Message}] = Errors(),
                ?assertEqual(User, beamtalk_native_text:to_native(Path)),
                Old = "Bt6964User still has the methods of the old Bt6964Greets",
                ?assertNotEqual(nomatch, string:find(Message, Old)),
                %% The protocol is back.
                Write("Bt6964Greets"),
                ?assertEqual([], Errors())
            end,
            [fun() -> Write("Bt6964Hello") end, fun() -> ok = file:delete(Greets) end]
        ),
        ?assertEqual([], beamtalk_workspace_meta:stale_uses())
    after
        ok = file:delete(User),
        file:delete(Greets),
        sync(Dir),
        beamtalk_test_boot:stop_server(Executor)
    end.

%% BT-7365: the port says by the record of the build which files looked up nothing that changed.
a_file_that_no_change_reaches_is_not_compiled(Dir) ->
    meck:new(beamtalk_package, [passthrough]),
    meck:expect(beamtalk_package, root_package_name, fun() -> <<"bt6888">> end),
    ok = with_workspace(Dir),
    ok = write_base(Dir, "1"),
    ok = write_child(Dir, "1"),
    {ok, _} = sync(Dir),
    %% As when a workspace starts with these.
    [] = beamtalk_workspace_bootstrap:activate_dependency_modules(Dir),
    Classes = ["Bt7365Left", "Bt7365Loaded", "Bt7365Reached"],
    [Left, Loaded, Reached] = Files = [loaded_file(Dir, "src", Class) || Class <- Classes],
    Modules = [project_module(Dir, Class) || Class <- Classes],
    %% Built again since it was loaded.
    ok = write_project_module(Dir, "Bt7365Loaded", "  class answer => 2\n"),
    Test = self(),
    meck:expect(beamtalk_compiler, unaffected_files, fun
        (Ebin, #{files := []} = Request) ->
            meck:passthrough([Ebin, Request]);
        (_, #{files := [_, _, _], names := Names}) ->
            Test ! {changed, Names},
            Unaffected = [beamtalk_native_text:from_native(File) || File <- [Left, Loaded]],
            {ok, Unaffected, Names}
    end),
    compiling(fun(_) -> {ok, []} end),
    Compiled = fun() -> lists:sort([File || {File, disk} <- compiled()]) end,
    Changed = fun() ->
        receive
            {changed, Names} -> Names
        after 0 -> none
        end
    end,
    try
        ok = write_child(Dir, "2"),
        {ok, _} = sync(Dir),
        ?assertEqual([<<"Bt6888Child">>], Changed()),
        ?assertEqual([Loaded, Reached], Compiled()),
        {ok, _} = sync(Dir),
        ?assertEqual({none, []}, {Changed(), Compiled()}),

        %% With the subclass that has not changed itself, and what changed before.
        ok = write_base(Dir, "2"),
        {ok, _} = sync(Dir),
        ?assertEqual([<<"Bt6888Base">>, <<"Bt6888Child">>], Changed()),
        ?assertEqual([Loaded, Reached], Compiled()),

        %% A type alias is in the source only, and the module stays.
        ok = write_answer(
            Dir,
            "bt6888_b",
            ?CHILD,
            "type Bt7365Size = Integer\n\nBt6888Base subclass: Bt6888Child",
            "2"
        ),
        ?assertMatch({ok, #{dependencies := []}}, sync(Dir)),
        ?assertEqual([<<"Bt6888Base">>, <<"Bt6888Child">>, <<"Bt7365Size">>], Changed()),
        ?assertEqual([Loaded, Reached], Compiled()),

        %% Nothing records which files a `native/` module reaches.
        ok = write_native(Dir, 2),
        {ok, _} = sync(Dir),
        ?assertEqual({none, Files}, {Changed(), Compiled()})
    after
        ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
        [ok = beamtalk_workspace_module_removal:remove_class(M, ModToClass) || M <- Modules]
    end.

%% The module of the project's `Class`, built and loaded.
project_module(Dir, Class) ->
    ok = write_project_module(Dir, Class, ""),
    Module = list_to_atom("bt@bt6888@" ++ string:lowercase(Class)),
    File = filename:join([Dir, "_build/dev/ebin", atom_to_list(Module)]),
    {module, Module} = code:load_abs(File),
    ok = beamtalk_module_activation:activate_module(Module),
    Module.

write_project_module(Dir, Class, Methods) ->
    Module = "bt@bt6888@" ++ string:lowercase(Class),
    Source = "Object subclass: " ++ Class ++ "\n" ++ Methods,
    {ok, Binary, _, _, _} =
        beamtalk_repl_compiler:compile_class_file(Source, "", list_to_binary(Module)),
    File = filename:join([Dir, "_build/dev/ebin", Module ++ ".beam"]),
    ok = filelib:ensure_dir(File),
    file:write_file(File, Binary).

compiled() ->
    receive
        {compiled, File} -> [File | compiled()]
    after 0 -> []
    end.

a_native_file_that_failed_is_compiled_again(Dir) ->
    ok = with_workspace(Dir),
    %% The first sync with a native file writes the class header, for which it compiles
    %% every native file.
    File = filename:join([Dir, "native", "bt6888_app_native.erl"]),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, "-module(bt6888_app_native).\n"),
    ?assertMatch({ok, #{errors := []}}, sync(Dir)),
    ok = file:write_file(File, "-module(bt6888_app_native).\nbroken(\n"),
    %% As after a sync that compiled the file.
    ok = beamtalk_workspace_meta:set_file_mtime(
        File, beamtalk_workspace_project_files:get_file_mtime(File)
    ),
    ?assertMatch({ok, #{errors := []}}, sync(Dir)),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)).

%% Its name can be that of a module the project did not load.
a_native_file_that_never_loaded_is_not_unloaded(Dir) ->
    ok = with_workspace(Dir),
    {ok, _} = sync(Dir),
    File = filename:join([Dir, "native", atom_to_list(?PACKAGE) ++ ".erl"]),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, ["-module(", atom_to_list(?PACKAGE), ").\nbroken(\n"]),
    true = code:add_patha(write_package(Dir, 1)),
    ?assertEqual(1, ?PACKAGE:version()),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)),
    ok = file:delete(File),
    ?assertMatch({ok, #{errors := []}}, sync(Dir)),
    ?assertMatch({file, _}, code:is_loaded(?PACKAGE)).

a_deleted_native_file_goes_once_nothing_uses_it(Dir) ->
    ok = with_workspace(Dir),
    File = filename:join([Dir, "native", "bt6888_app_native.erl"]),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, "-module(bt6888_app_native).\n"),
    ?assertMatch({ok, #{errors := []}}, sync(Dir)),
    Idle = idle_actor(bt6888_app_native),
    ok = file:delete(File),
    try
        {ok, #{warnings := [Warning], deleted_count := 0}} = sync(Dir),
        ?assertNotEqual(nomatch, string:find(Warning, "bt6888_app_native is no longer part")),
        ?assertNotEqual(nomatch, string:find(Warning, pid_to_list(Idle))),
        ?assert(erlang:module_loaded(bt6888_app_native)),
        ok = beamtalk_test_proc:kill_and_wait(Idle),
        ?assertMatch({ok, #{warnings := [], deleted_count := 1}}, sync(Dir)),
        ?assertNot(erlang:module_loaded(bt6888_app_native)),
        ?assertMatch({ok, #{warnings := [], deleted_count := 0}}, sync(Dir))
    after
        exit(Idle, kill)
    end.

an_unsaved_edit_that_failed_is_compiled_again(Dir) ->
    ok = with_workspace(Dir),
    File = loaded_file(Dir, "src", "Bt6888App"),
    ok = beamtalk_workspace_meta:set_class_source(<<"Bt6888App">>, "live"),
    compiling(fun(_) -> {error, {compile_error, <<"no such method">>}} end),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)),
    ?assertEqual([{File, "live"}], compiled()),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)),
    ?assertEqual([{File, "live"}], compiled()),
    compiling(fun(_) -> {ok, []} end),
    ?assertMatch({ok, #{errors := []}}, sync(Dir)),
    ?assertEqual([{File, "live"}], compiled()),
    ?assertMatch({ok, #{errors := []}}, sync(Dir)),
    ?assertEqual([], compiled()).

%% As when the user mends the class in the workspace.
an_edit_of_a_file_that_failed_stays(Dir) ->
    ok = with_workspace(Dir),
    File = loaded_file(Dir, "src", "Bt6888App"),
    compiling(fun(_) -> {error, {compile_error, <<"no such method">>}} end),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)),
    ?assertEqual([{File, disk}], compiled()),
    ok = beamtalk_workspace_meta:set_class_source(<<"Bt6888App">>, "live"),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)),
    ?assertEqual([{File, "live"}], compiled()),
    %% Mended in the file instead: the file counts, as for any that changed.
    ok = file:write_file(File, "Object subclass: Bt6888App\n  mended => 1\n"),
    ok = file:change_time(File, {{2030, 1, 1}, {0, 0, 0}}),
    compiling(fun(_) -> {ok, []} end),
    ?assertMatch({ok, #{errors := []}}, sync(Dir)),
    ?assertEqual([{File, disk}], compiled()).

%% A sync without tests puts off the test files that are loaded.
an_edit_of_a_loaded_test_stays(Dir) ->
    ok = with_workspace(Dir),
    Before = loaded_file(Dir, "test", "Bt6888EditedBefore"),
    After = loaded_file(Dir, "test", "Bt6888EditedAfter"),
    ok = beamtalk_workspace_meta:set_class_source(<<"Bt6888EditedBefore">>, "live before"),
    compiling(fun(_) -> {ok, []} end),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    {ok, _} = sync(Dir),
    ?assertEqual([], compiled()),
    ok = beamtalk_workspace_meta:set_class_source(<<"Bt6888EditedAfter">>, "live after"),
    WithTests = #{include_tests => true},
    {ok, _} = beamtalk_workspace_project_sync:sync_project(Dir, WithTests),
    ?assertEqual(
        [{After, "live after"}, {Before, "live before"}], lists:sort(compiled())
    ),
    {ok, _} = beamtalk_workspace_project_sync:sync_project(Dir, WithTests),
    ?assertEqual([], compiled()).

a_file_that_failed_in_a_forced_load_is_compiled_again(Dir) ->
    ok = with_workspace(Dir),
    File = loaded_file(Dir, "src", "Bt6888App"),
    compiling(fun(_) -> {error, {compile_error, <<"no such method">>}} end),
    write_class(Dir, "bt6888_a", ?BASE, 'Bt6888Base', 'Object', 2),
    ?assertMatch(
        {ok, #{errors := [_]}},
        beamtalk_workspace_project_sync:sync_project(Dir, #{force => true})
    ),
    ?assertMatch({ok, #{errors := [_]}}, sync(Dir)),
    ?assertEqual([{File, disk}, {File, disk}], compiled()).

%% A file of the project that is loaded as it is on disk.
loaded_file(Dir, Folder, Class) ->
    File = filename:join([Dir, Folder, string:lowercase(Class) ++ ".bt"]),
    ok = filelib:ensure_dir(File),
    Source = "Object subclass: " ++ Class ++ "\n",
    ok = file:write_file(File, Source),
    ok = beamtalk_workspace_meta:set_class_source(list_to_binary(Class), Source),
    ok = beamtalk_workspace_meta:set_file_mtime(
        File, beamtalk_workspace_project_files:get_file_mtime(File)
    ),
    File.

%% Compile files with `Answer` from now on; `compiled/0` tells which, and from what.
compiling(Answer) ->
    Test = self(),
    meck:expect(beamtalk_repl_loader_reload, reload_class_file, fun(Path, _, _) ->
        Test ! {compiled, {Path, disk}},
        Answer(Path)
    end),
    meck:expect(beamtalk_repl_loader_reload, reload_class_source, fun(Source, Path, _) ->
        Test ! {compiled, {Path, Source}},
        Answer(Path)
    end).

with_workspace(Dir) ->
    meck:new(beamtalk_repl_loader_reload, [passthrough]),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"bt6888">>,
        project_path => beamtalk_native_text:from_native(Dir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    ok.
