%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_release_shapes_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_release_shapes (ADR 0125 §2.2/§3.4, BT-3571).

Runs `extract_shapes/2` against the real compiled `release_shapes_root.bt`/
`release_shapes_leaf.bt` fixtures (`test_fixtures/`, compiled by
`compile_fixtures.escript` and copied next to this very test module's own
`.beam`, so `code:which(?MODULE)`'s directory is exactly the directory to
scan — the same directory every other fixture in this suite already lives
in) — a real subclass, with a real declared `shapeVersion: 2` +
`migrateFromV1:` class method, asserting the extractor's flattened field
map (ReleaseShapesLeaf's own `qty` merged with inherited `label`) and
migration table.
""".

-include_lib("eunit/include/eunit.hrl").

%% Also for `beamtalk_release_tests`
-export([register_fixture_classes/0]).

fixtures_dir() ->
    filename:dirname(code:which(?MODULE)).

%% `extract_shapes/2` runs in a node of its own in production. Here earlier suites can have left:
%% - no class table under a running runtime, when the test process that owned it is gone;
%% - a fixture module loaded with no class registry up, which leaves its class unregistered (BT-6478);
%% - the mark that a fixture's class was removed (`beamtalk_object_class_tests` removes every class):
%%   `activate_modules/2` then passes over its module.
register_fixture_classes() ->
    _ = beamtalk_test_boot:registry(),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    lists:foreach(
        fun beamtalk_test_module:unload/1,
        ['bt@release_shapes_root', 'bt@release_shapes_leaf']
    ),
    ok = beamtalk_test_class:forget_moves(['ReleaseShapesRoot', 'ReleaseShapesLeaf']),
    {ok, Shapes} = beamtalk_release_shapes:extract_shapes([], [fixtures_dir()]),
    Shapes.

%%====================================================================
%% extract_shapes/2 — the real, compiled two-class fixture
%%====================================================================

extract_shapes_finds_both_fixture_classes_test() ->
    Shapes = register_fixture_classes(),
    ?assert(maps:is_key(<<"ReleaseShapesRoot">>, Shapes)),
    ?assert(maps:is_key(<<"ReleaseShapesLeaf">>, Shapes)).

extract_shapes_returns_error_when_a_collection_is_in_progress_test() ->
    %% A leftover collector must surface as {error, _}, not a badarg crash,
    %% and must not be consumed or deleted by the failing call.
    Table = ets:new(beamtalk_abi_refusals, [named_table, public, set]),
    try
        ?assertMatch(
            {error, {extraction_failed, {error, abi_collection_in_progress}}},
            beamtalk_release_shapes:extract_shapes([], [fixtures_dir()])
        ),
        ?assertNotEqual(undefined, ets:whereis(beamtalk_abi_refusals)),
        ?assertEqual([], ets:tab2list(Table))
    after
        ets:delete(Table)
    end.

extract_shapes_root_entry_has_default_version_and_own_field_test() ->
    Shapes = register_fixture_classes(),
    RootEntry = maps:get(<<"ReleaseShapesRoot">>, Shapes),
    ?assertEqual(1, maps:get(version, RootEntry)),
    ?assertEqual(#{<<"label">> => <<"String">>}, maps:get(fields, RootEntry)),
    ?assertEqual(#{}, maps:get(migrations, RootEntry)),
    %% BT-3721: the module's module_abi rides along so `--upgrade-from`
    %% can diff it.
    ?assertEqual(beamtalk_module_abi:abi(), maps:get(module_abi, RootEntry)).

extract_shapes_leaf_entry_has_declared_version_and_flattened_fields_test() ->
    Shapes = register_fixture_classes(),
    LeafEntry = maps:get(<<"ReleaseShapesLeaf">>, Shapes),
    ?assertEqual(2, maps:get(version, LeafEntry)),
    %% Flattened: this class's own `qty` merged with the inherited `label`.
    ?assertEqual(
        #{<<"qty">> => <<"Integer">>, <<"label">> => <<"String">>},
        maps:get(fields, LeafEntry)
    ),
    ?assertEqual(
        #{<<"1">> => <<"migrateFromV1:">>}, maps:get(migrations, LeafEntry)
    ).

%%====================================================================
%% class_shape_entry/1 — direct calls once the fixtures are activated
%%====================================================================

class_shape_entry_returns_undefined_for_an_unregistered_class_test() ->
    ?assertEqual(undefined, beamtalk_release_shapes:class_shape_entry('NoSuchClassAtAll')).

class_shape_entry_matches_the_extract_shapes_projection_test() ->
    Shapes = register_fixture_classes(),
    %% Now that extract_shapes/2 has activated the fixtures, calling
    %% class_shape_entry/1 directly (as a future live `Beamtalk
    %% shapeManifest` would) must report the exact same entry —
    %% the "one shared projection" contract ADR 0125 §2.2 requires.
    ?assertEqual(
        maps:get(<<"ReleaseShapesLeaf">>, Shapes),
        beamtalk_release_shapes:class_shape_entry('ReleaseShapesLeaf')
    ).

%%====================================================================
%% class_field_shape/1
%%====================================================================

class_field_shape_returns_undefined_for_an_unregistered_class_test() ->
    ?assertEqual(undefined, beamtalk_release_shapes:class_field_shape('NoSuchClassAtAll')).

class_field_shape_returns_own_fields_for_registered_root_class_test() ->
    _ = register_fixture_classes(),
    Shape = beamtalk_release_shapes:class_field_shape('ReleaseShapesRoot'),
    ?assertEqual(#{<<"label">> => {<<"String">>, <<"eager">>}}, Shape).

class_field_shape_returns_flattened_fields_for_registered_subclass_test() ->
    _ = register_fixture_classes(),
    Shape = beamtalk_release_shapes:class_field_shape('ReleaseShapesLeaf'),
    ?assertEqual(
        #{
            <<"qty">> => {<<"Integer">>, <<"eager">>},
            <<"label">> => {<<"String">>, <<"eager">>}
        },
        Shape
    ).

%%====================================================================
%% write_shapes_json/4
%%====================================================================

write_shapes_json_writes_a_parseable_manifest_test() ->
    _ = register_fixture_classes(),
    Dir = fixtures_dir(),
    {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
    OutPath = filename:join(
        TmpDir, "beamtalk_release_shapes_tests_shapes.json"
    ),
    ok = filelib:ensure_dir(OutPath),
    try
        ok = beamtalk_release_shapes:write_shapes_json([], [Dir], OutPath, <<"1.0.0">>),
        {ok, Bin} = file:read_file(OutPath),
        Decoded = json:decode(Bin),
        ?assertEqual(1, maps:get(<<"schema">>, Decoded)),
        ?assertEqual(<<"1.0.0">>, maps:get(<<"release_version">>, Decoded)),
        ShapesJson = maps:get(<<"shapes">>, Decoded),
        LeafJson = maps:get(<<"ReleaseShapesLeaf">>, ShapesJson),
        ?assertEqual(2, maps:get(<<"version">>, LeafJson)),
        ?assertEqual(beamtalk_module_abi:abi(), maps:get(<<"module_abi">>, LeafJson)),
        ?assertEqual(
            #{<<"qty">> => <<"Integer">>, <<"label">> => <<"String">>},
            maps:get(<<"fields">>, LeafJson)
        ),
        ?assertEqual(
            #{<<"1">> => <<"migrateFromV1:">>}, maps:get(<<"migrations">>, LeafJson)
        ),
        %% BT-7071: `--upgrade-from` compares these. `Array` inherits `count:`.
        Inlined = maps:get(<<"inlined_methods">>, Decoded),
        ?assertMatch(#{<<"Integer>>+">> := <<_, _/binary>>}, Inlined),
        ?assertMatch(#{<<"Array>>count:">> := null}, Inlined)
    after
        file:delete(OutPath)
    end.
