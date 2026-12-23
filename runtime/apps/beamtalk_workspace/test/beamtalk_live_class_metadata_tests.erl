%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_live_class_metadata_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
Every way to load new code for a live class publishes the new version's
metadata: its `uses:` list, which `Protocol usersOf:` answers from, and
the metadata the compiler server types later code with.

A module's `on_load` updates the live class before the module is current: a call
to `Module:'__beamtalk_meta'/0` then reaches the version being replaced, or
nothing if there is none. Loads that do not go through the workspace loader or
`beamtalk_module_activation` (a release upgrade, `code:load_file/1`) register once
only, so nothing repairs a wrong read afterwards.

Version 1 of each class uses no protocol; version 2 uses `Comparable` and adds the
method `added`.
""".

-include_lib("eunit/include/eunit.hrl").

-define(PROTOCOL, 'Comparable').

live_class_metadata_test_() ->
    {setup, fun start/0, fun stop/1, [
        {Name, fun() -> with_class(Fun) end}
     || {Name, Fun} <- [
            {"code:load_binary/3", fun load_binary/1},
            {"code:load_file/1", fun load_file/1},
            {"a release upgrade", fun release_upgrade/1},
            {"activation of an unloaded module", fun activate_unloaded/1},
            {"activation of another package's class", fun activate_other_package/1},
            {":reload", fun reload/1},
            {":sync", fun sync/1},
            {"an inline redefinition", fun redefine_inline/1},
            {"compile:source:", fun compile_source/1},
            {">>", fun patch/1}
        ]
    ]}.

fixture_opts() ->
    #{
        workspace_id => <<"live_class_metadata_test_ws">>,
        restart => [beamtalk_workspace_shape_store, beamtalk_workspace_findings_store]
    }.

start() ->
    ok = beamtalk_test_recheck_fixtures:setup(fixture_opts()),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    {ok, _} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, _} = beamtalk_workspace_edit_executor:start_link(),
    %% `compile:source:` needs a workspace on record, and reaches it through the callback.
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:install(beamtalk_workspace_callback_impl).

stop(_) ->
    ok = beamtalk_workspace_callback:uninstall(),
    ok = beamtalk_capability:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    beamtalk_test_recheck_fixtures:teardown(fixture_opts()).

%%====================================================================
%% Loads that register the class once
%%====================================================================

load_binary(#{module := Mod} = Fixture) ->
    install_v1(Fixture),
    ?assertEqual({module, Mod}, code:load_binary(Mod, "", beam(Fixture, v2))),
    assert_v2(Fixture).

load_file(#{module := Mod} = Fixture) ->
    install_v1(Fixture),
    ok = file:write_file(beam_path(Fixture), beam(Fixture, v2)),
    _ = code:purge(Mod),
    ?assertEqual({module, Mod}, code:load_file(Mod)),
    assert_v2(Fixture).

%% The instructions `systools` makes of an appup's `{load_module, Mod}`.
release_upgrade(#{dir := Dir, module := Mod} = Fixture) ->
    install_v1(Fixture),
    ok = file:write_file(beam_path(Fixture), beam(Fixture, v2)),
    Script = [
        {load_object_code, {live_meta, "2", [Mod]}},
        point_of_no_return,
        {load, {Mod, brutal_purge, brutal_purge}}
    ],
    ?assertMatch(
        {ok, _}, release_handler_1:eval_script(Script, [], [{live_meta, "2", Dir}], [], [])
    ),
    assert_v2(Fixture).

activate_unloaded(#{module := Mod} = Fixture) ->
    install_v1(Fixture),
    ok = file:write_file(beam_path(Fixture), beam(Fixture, v2)),
    _ = code:purge(Mod),
    true = code:delete(Mod),
    ?assertEqual(ok, beamtalk_module_activation:activate_module(Mod)),
    assert_v2(Fixture).

activate_other_package(#{dir := Dir, class := Class} = Fixture) ->
    install_v1(Fixture),
    Other = <<"bt@live_meta_other@", (string:lowercase(Class))/binary>>,
    {ok, Beam, _, OtherMod} = compile(Fixture, v2, Other),
    Path = filename:join([Dir, "ebin", atom_to_list(OtherMod) ++ ".beam"]),
    ok = file:write_file(Path, Beam),
    try
        ?assertEqual(ok, beamtalk_module_activation:activate_module(OtherMod)),
        ?assertEqual(
            {ok, OtherMod}, beamtalk_class_metadata:lookup_module(binary_to_atom(Class))
        ),
        assert_v2(Fixture)
    after
        beamtalk_test_module:unload(OtherMod)
    end.

%%====================================================================
%% Workspace edits
%%====================================================================

reload(#{path := Path} = Fixture) ->
    ok = file:write_file(Path, source(Fixture, v1)),
    ?assertMatch({ok, [_]}, beamtalk_repl_loader_reload:reload_class_file(Path)),
    assert_v1(Fixture),
    ok = file:write_file(Path, source(Fixture, v2)),
    ?assertMatch({ok, [_]}, beamtalk_repl_loader_reload:reload_class_file(Path)),
    assert_v2(Fixture).

sync(#{dir := Dir, path := Path} = Fixture) ->
    Toml = filename:join(Dir, "beamtalk.toml"),
    ok = file:write_file(Toml, <<"[package]\nname = \"live_meta\"\n">>),
    ok = file:write_file(Path, source(Fixture, v1)),
    sync_project(Dir),
    assert_v1(Fixture),
    ok = file:write_file(Path, source(Fixture, v2)),
    sync_project(Dir),
    assert_v2(Fixture).

sync_project(Dir) ->
    {ok, Result} = beamtalk_workspace_project_sync:sync_project(Dir, #{force => true}),
    ?assertEqual([], maps:get(errors, Result, [])).

redefine_inline(Fixture) ->
    eval(source(Fixture, v1)),
    assert_v1(Fixture),
    eval(source(Fixture, v2)),
    assert_v2(Fixture).

%% A method edit keeps the class's `uses:` list and adds the method.
compile_source(#{class := Class} = Fixture) ->
    eval(source(Fixture, uses_only)),
    eval([Class, " compile: #added source: \"added => 1\""]),
    assert_v2(Fixture).

patch(#{class := Class} = Fixture) ->
    eval(source(Fixture, uses_only)),
    eval([Class, " >> added => 1"]),
    assert_v2(Fixture).

%%====================================================================
%% Helpers
%%====================================================================

with_class(Fun) ->
    Class = iolist_to_binary(["LiveMeta", beamtalk_test_unique:id()]),
    Dir = filename:absname(filename:join(beamtalk_test_fs:base_dir(), binary_to_list(Class))),
    ok = filelib:ensure_path(filename:join(Dir, "src")),
    Ebin = filename:join(Dir, "ebin"),
    ok = filelib:ensure_path(Ebin),
    Fixture0 = #{
        class => Class, dir => Dir, path => filename:join([Dir, "src", "live_meta.bt"])
    },
    {ok, _, _, Mod} = compile(Fixture0, v1, undefined),
    true = code:add_patha(Ebin),
    try
        Fun(Fixture0#{module => Mod})
    after
        _ = code:del_path(Ebin),
        file:del_dir_r(Dir)
    end.

source(#{class := Class}, Version) ->
    {Uses, Added} =
        case Version of
            v1 -> {"", ""};
            uses_only -> {"  uses: Comparable\n", ""};
            v2 -> {"  uses: Comparable\n", "  added => 1\n"}
        end,
    iolist_to_binary([
        ["Object subclass: ", Class, "\n"],
        Uses,
        ["  < other :: ", Class, " -> Boolean => false\n"],
        Added
    ]).

compile(#{path := Path} = Fixture, Version, ModuleName) ->
    beamtalk_repl_compiler:compile_file(
        binary_to_list(source(Fixture, Version)), Path, false, ModuleName
    ).

beam(Fixture, Version) ->
    {ok, Beam, _, _} = compile(Fixture, Version, undefined),
    Beam.

beam_path(#{dir := Dir, module := Mod}) ->
    filename:join([Dir, "ebin", atom_to_list(Mod) ++ ".beam"]).

install_v1(#{module := Mod} = Fixture) ->
    ok = file:write_file(beam_path(Fixture), beam(Fixture, v1)),
    ?assertEqual(ok, beamtalk_module_activation:activate_module(Mod)),
    assert_v1(Fixture).

eval(Source) ->
    Text = binary_to_list(iolist_to_binary(Source)),
    ?assertMatch(
        {ok, _, _, _, _}, beamtalk_repl_eval:do_eval(Text, beamtalk_repl_state:new())
    ).

assert_v1(Fixture) -> assert_published(Fixture, #{uses => [], added => false}).

assert_v2(Fixture) -> assert_published(Fixture, #{uses => [?PROTOCOL], added => true}).

%% `usersOf:` and the compiler server both hold the expected version.
assert_published(#{class := ClassBin}, #{uses := Uses} = Expected) ->
    Class = binary_to_atom(ClassBin),
    ?assertEqual(
        Uses, [P || P <- [?PROTOCOL], lists:member(Class, beamtalk_protocol_registry:users_of(P))]
    ),
    #{Class := Meta} = beamtalk_compiler_server:get_classes(),
    ?assertEqual(Expected, #{
        uses => maps:get(uses, Meta),
        added => maps:is_key(added, maps:get(method_info, Meta))
    }).
