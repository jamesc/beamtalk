%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_package_tests).

-moduledoc """
EUnit tests for beamtalk_package module.

Tests package reflection: enumeration, lookup, reverse-lookup,
class listing, and dependency queries.
""".

-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% Test setup — ensure beamtalk_stdlib app metadata is loaded
%%% ============================================================================

setup() ->
    _ = application:load(beamtalk_stdlib),
    _ = application:load(beamtalk_runtime),
    ok.

%%% ============================================================================
%%% all/0 tests
%%% ============================================================================

all_includes_stdlib_test() ->
    setup(),
    Result = beamtalk_package:all(),
    ?assert(lists:member({beamtalk_string, <<"stdlib">>}, Result)).

all_excludes_non_package_apps_test() ->
    setup(),
    Result = beamtalk_package:all(),
    %% kernel and stdlib (Erlang's) are not Beamtalk packages
    ?assertNot(lists:member({beamtalk_string, <<"kernel">>}, Result)),
    ?assertNot(lists:member({beamtalk_string, <<"stdlib_erlang">>}, Result)).

all_returns_strings_test() ->
    setup(),
    Result = beamtalk_package:all(),
    lists:foreach(
        fun(Name) -> ?assertMatch({beamtalk_string, _}, Name) end,
        Result
    ).

%%% ============================================================================
%%% named/1 tests
%%% ============================================================================

named_returns_tagged_package_map_test() ->
    setup(),
    Info = beamtalk_package:named(<<"stdlib">>),
    ?assert(is_map(Info)),
    ?assertEqual('Package', maps:get('$beamtalk_class', Info)),
    ?assertEqual({beamtalk_string, <<"stdlib">>}, maps:get(name, Info)),
    ?assertMatch({beamtalk_string, _}, maps:get(version, Info)),
    ?assert(is_list(maps:get(classes, Info))),
    ?assert(is_list(maps:get(dependencies, Info))),
    ?assertMatch({beamtalk_string, _}, maps:get(source, Info)).

named_accepts_atom_test() ->
    setup(),
    Info = beamtalk_package:named(stdlib),
    ?assertEqual({beamtalk_string, <<"stdlib">>}, maps:get(name, Info)).

named_classes_contains_known_classes_test() ->
    setup(),
    Info = beamtalk_package:named(<<"stdlib">>),
    Classes = maps:get(classes, Info),
    ?assert(lists:member('Object', Classes)),
    ?assert(lists:member('Integer', Classes)),
    ?assert(lists:member('String', Classes)),
    ?assert(lists:member('Array', Classes)).

named_raises_error_for_unknown_package_test() ->
    setup(),
    ?assertBtError(package_not_found, beamtalk_package:named(<<"nonexistent_package_xyz">>)).

named_raises_error_for_unknown_atom_test() ->
    setup(),
    ?assertBtError(package_not_found, beamtalk_package:named(nonexistent_package_xyz)).

named_error_includes_hint_with_loaded_packages_test() ->
    setup(),
    %% Hint should mention loaded packages
    ?assertBtErrorHintContains(
        _, _, _, <<"stdlib">>, beamtalk_package:named(<<"nonexistent_package_xyz">>)
    ).

a_class_given_as_a_package_is_named_in_the_hint_test_() ->
    [
        {atom_to_list(Function), fun() ->
            setup(),
            ?assertBtErrorHintContains(
                package_not_found,
                'Package',
                _,
                <<"Integer is a class of the package stdlib. Loaded packages: ">>,
                beamtalk_package:Function(<<"Integer">>)
            )
        end}
     || Function <- [named, classes, dependencies]
    ].

%%% ============================================================================
%%% package_name/1 tests
%%% ============================================================================

package_name_returns_stdlib_for_stdlib_class_test() ->
    setup(),
    %% Object is a stdlib class — should return <<"stdlib">>
    Result = beamtalk_package:package_name('Object'),
    ?assertEqual(<<"stdlib">>, Result).

package_name_returns_nil_for_unknown_class_test() ->
    setup(),
    Result = beamtalk_package:package_name('CompletelyFakeClass_BT1656'),
    ?assertEqual(nil, Result).

package_name_returns_stdlib_for_integer_test() ->
    setup(),
    Result = beamtalk_package:package_name('Integer'),
    ?assertEqual(<<"stdlib">>, Result).

%%% ============================================================================
%%% classes/1 tests
%%% ============================================================================

classes_returns_list_for_stdlib_test() ->
    setup(),
    Result = beamtalk_package:classes(<<"stdlib">>),
    ?assert(is_list(Result)),
    ?assert(length(Result) > 0).

classes_accepts_atom_test() ->
    setup(),
    Result = beamtalk_package:classes(stdlib),
    ?assert(is_list(Result)),
    ?assert(length(Result) > 0).

classes_contains_known_classes_test() ->
    setup(),
    Result = beamtalk_package:classes(<<"stdlib">>),
    ?assert(lists:member('Object', Result)),
    ?assert(lists:member('Array', Result)),
    ?assert(lists:member('Dictionary', Result)).

classes_raises_error_for_unknown_package_test() ->
    setup(),
    ?assertBtError(
        package_not_found,
        'Package',
        'classes:',
        beamtalk_package:classes(<<"nonexistent_package_xyz">>)
    ).

classes_if_loaded_test() ->
    setup(),
    ?assertEqual([], beamtalk_package:classes_if_loaded(<<"nonexistent_package_xyz">>)),
    ?assertEqual(
        beamtalk_package:classes(<<"stdlib">>), beamtalk_package:classes_if_loaded(<<"stdlib">>)
    ).

classes_returns_atoms_test() ->
    setup(),
    Result = beamtalk_package:classes(<<"stdlib">>),
    ?assertNotEqual([], Result),
    ?assertEqual([], [Name || Name <- Result, not is_atom(Name)]).

%%% ============================================================================
%%% dependencies/1 tests
%%% ============================================================================

dependencies_returns_list_test() ->
    setup(),
    Result = beamtalk_package:dependencies(<<"stdlib">>),
    ?assert(is_list(Result)).

dependencies_accepts_atom_test() ->
    setup(),
    Result = beamtalk_package:dependencies(stdlib),
    ?assert(is_list(Result)).

dependencies_raises_error_for_unknown_package_test() ->
    setup(),
    ?assertBtError(
        package_not_found,
        'Package',
        'dependencies:',
        beamtalk_package:dependencies(<<"nonexistent_package_xyz">>)
    ).

dependencies_if_loaded_test() ->
    setup(),
    ?assertEqual([], beamtalk_package:dependencies_if_loaded(<<"nonexistent_package_xyz">>)),
    ?assertEqual(
        beamtalk_package:dependencies(<<"stdlib">>),
        beamtalk_package:dependencies_if_loaded(<<"stdlib">>)
    ).

dependencies_returns_strings_test() ->
    setup(),
    Result = beamtalk_package:dependencies(<<"stdlib">>),
    lists:foreach(
        fun(Name) -> ?assertMatch({beamtalk_string, _}, Name) end,
        Result
    ).

%%% ============================================================================
%%% Synthetic-app tests — exercise package metadata branches that need OTP
%%% application env shapes the stdlib package does not provide (BT coverage push).
%%% ============================================================================

%% Load a throwaway OTP application from an in-memory spec so we control its
%% `classes`/`applications`/`vsn` env. Unloads any prior copy first.
load_fake_app(Name, ExtraProps) ->
    _ = application:unload(Name),
    Props = [{description, "fake"}, {vsn, "1.0.0"} | ExtraProps],
    ok = application:load({application, Name, Props}).

%% all/0 must drop an app whose classes carry no package key
%% (package_name_from_classes/1 -> undefined -> filtered out).
all_excludes_app_with_unpackaged_classes_test() ->
    setup(),
    App = bt_fake_nopkg_app,
    load_fake_app(App, [{env, [{classes, [#{name => 'FooNoPkg'}]}]}]),
    try
        Result = beamtalk_package:all(),
        ?assert(is_list(Result)),
        %% A classes list without a `package` key never surfaces as a package.
        ?assertNot(lists:member(undefined, Result))
    after
        _ = application:unload(App)
    end.

%% all/0 surfaces a package declared with a binary `package` value
%% (package_name_from_classes/1 binary clause).
all_includes_binary_package_test() ->
    setup(),
    App = bt_fake_binpkg_app,
    load_fake_app(App, [{env, [{classes, [#{package => <<"binpkg">>, name => 'FooBin'}]}]}]),
    try
        ?assert(lists:member({beamtalk_string, <<"binpkg">>}, beamtalk_package:all()))
    after
        _ = application:unload(App)
    end.

%% dependencies/1 includes deps that are themselves Beamtalk packages.
dependencies_includes_beamtalk_package_deps_test() ->
    setup(),
    Dep = bt_fake_dep_pkg,
    Main = bt_fake_main_pkg,
    load_fake_app(Dep, [{env, [{classes, [#{package => depp, name => 'D'}]}]}]),
    load_fake_app(
        Main,
        [{applications, [Dep]}, {env, [{classes, [#{package => mainp, name => 'M'}]}]}]
    ),
    try
        Deps = beamtalk_package:dependencies(<<"mainp">>),
        ?assert(lists:member({beamtalk_string, <<"depp">>}, Deps))
    after
        _ = application:unload(Main),
        _ = application:unload(Dep)
    end.

%% dependencies/1 drops a dep app whose classes carry no package key.
dependencies_excludes_unpackaged_dep_test() ->
    setup(),
    Dep = bt_fake_dep_nopkg,
    Main = bt_fake_main2_pkg,
    load_fake_app(Dep, [{env, [{classes, [#{name => 'XNoPkg'}]}]}]),
    load_fake_app(
        Main,
        [{applications, [Dep]}, {env, [{classes, [#{package => main2p, name => 'M2'}]}]}]
    ),
    try
        Deps = beamtalk_package:dependencies(<<"main2p">>),
        ?assert(is_list(Deps)),
        ?assertNot(lists:member(undefined, Deps))
    after
        _ = application:unload(Main),
        _ = application:unload(Dep)
    end.

%% dependencies/1 includes a types-only dep app (non-empty `type_aliases`,
%% no `classes`) — mirrors dependencies_includes_beamtalk_package_deps_test/0
%% but the dependency has no class entries to extract a `#{package := ...}`
%% key from, so its binary name must come from `package_name_for_app/1`'s
%% type_aliases fallback (the OTP application's own atom name via
%% `atom_to_binary/2`), not a classes-derived package key.
dependencies_includes_types_only_dep_test() ->
    setup(),
    Dep = bt_fake_types_only_dep,
    Main = bt_fake_main3_pkg,
    load_fake_app(
        Dep,
        [{env, [{type_aliases, [#{name => 'JsonValue', internal => false}]}]}]
    ),
    load_fake_app(
        Main,
        [{applications, [Dep]}, {env, [{classes, [#{package => main3p, name => 'M3'}]}]}]
    ),
    try
        Deps = beamtalk_package:dependencies(<<"main3p">>),
        %% Binary name is the app-atom-derived name, not a classes `package` key.
        ?assert(lists:member({beamtalk_string, <<"bt_fake_types_only_dep">>}, Deps))
    after
        _ = application:unload(Main),
        _ = application:unload(Dep)
    end.

%% classes/1 accepts the legacy `{Mod, Name, Super}` tuple entry shape alongside
%% the map shape (class_entry_name/1 tuple clause).
classes_handles_legacy_tuple_entries_test() ->
    setup(),
    App = bt_fake_legacy_pkg,
    load_fake_app(
        App,
        [
            {env, [
                {classes, [
                    #{package => legacyp, name => 'LegacyA'}, {some_mod, 'LegacyB', 'Object'}
                ]}
            ]}
        ]
    ),
    try
        Classes = beamtalk_package:classes(<<"legacyp">>),
        ?assert(lists:member('LegacyA', Classes)),
        ?assert(lists:member('LegacyB', Classes))
    after
        _ = application:unload(App)
    end.

%% packageNameFor/1 is the Beamtalk FFI shim: same name as package_name/1
%% but answered as a String (nil stays nil).
package_name_for_delegates_to_package_name_test() ->
    setup(),
    case beamtalk_package:package_name('Object') of
        nil ->
            ?assertEqual(nil, beamtalk_package:packageNameFor('Object'));
        Name ->
            ?assertEqual(
                {beamtalk_string, Name},
                beamtalk_package:packageNameFor('Object')
            )
    end.

%%% ============================================================================
%%% Types-only package tests — a package with zero classes and a
%%% non-empty `type_aliases` env key must still be discoverable.
%%% ============================================================================

%% all/0 discovers a package that declares only `type_aliases`, no `classes`,
%% deriving the package name from the OTP application's own atom name (app
%% name == package name by construction for `beamtalk build`'s `.app` files).
all_includes_types_only_app_test() ->
    setup(),
    App = bt_fake_types_only_pkg,
    load_fake_app(
        App,
        [{env, [{type_aliases, [#{name => 'RestartStrategy', internal => false}]}]}]
    ),
    try
        ?assert(
            lists:member({beamtalk_string, <<"bt_fake_types_only_pkg">>}, beamtalk_package:all())
        )
    after
        _ = application:unload(App)
    end.

%% all/0 excludes an app with neither `classes` nor `type_aliases` (or with
%% both empty) — no discovery signal at all.
all_excludes_app_with_no_classes_or_aliases_test() ->
    setup(),
    App = bt_fake_empty_pkg,
    load_fake_app(App, [{env, [{classes, []}, {type_aliases, []}]}]),
    try
        ?assertNot(lists:member({beamtalk_string, <<"bt_fake_empty_pkg">>}, beamtalk_package:all()))
    after
        _ = application:unload(App)
    end.

%% find_app_for_package/1 resolves a types-only package's name back to its
%% OTP application — exercised by `browse-type-aliases`
%% (`beamtalk_repl_ops_browse_aliases:type_aliases_of_package/1`).
find_app_for_package_resolves_types_only_app_test() ->
    setup(),
    App = bt_fake_types_only_pkg2,
    load_fake_app(
        App,
        [{env, [{type_aliases, [#{name => 'JsonValue', internal => false}]}]}]
    ),
    try
        ?assertEqual(
            {ok, App}, beamtalk_package:find_app_for_package(<<"bt_fake_types_only_pkg2">>)
        )
    after
        _ = application:unload(App)
    end.

%% named/1 builds a Package info map for a types-only package — `classes` is
%% empty but the package itself still resolves (no `package_not_found`).
named_resolves_types_only_package_test() ->
    setup(),
    App = bt_fake_types_only_pkg3,
    load_fake_app(
        App,
        [{env, [{type_aliases, [#{name => 'JsonValue', internal => false}]}]}]
    ),
    try
        Info = beamtalk_package:named(<<"bt_fake_types_only_pkg3">>),
        ?assertEqual({beamtalk_string, <<"bt_fake_types_only_pkg3">>}, maps:get(name, Info)),
        ?assertEqual([], maps:get(classes, Info)),
        ?assertEqual({beamtalk_string, <<"1.0.0">>}, maps:get(version, Info)),
        ?assertEqual([], maps:get(dependencies, Info))
    after
        _ = application:unload(App)
    end.

%% BT-7367: what `[package]` says for people comes from the env key that
%% `beamtalk build` writes; a key the package does not declare is `nil`.
named_reads_package_metadata_test() ->
    setup(),
    App = bt_fake_metadata_pkg,
    Info = fun(Env) ->
        _ = application:unload(App),
        ok = application:load(
            {application, App, [
                {description, "Köln"},
                {vsn, "1.0.0"},
                {env, [{type_aliases, [#{name => 'J', internal => false}]} | Env]}
            ]}
        ),
        try
            maps:with(
                [source, description, licenses, repository, documentation],
                beamtalk_package:named(<<"bt_fake_metadata_pkg">>)
            )
        after
            _ = application:unload(App)
        end
    end,
    S = fun(Text) -> {beamtalk_string, Text} end,
    ?assertEqual(
        #{
            source => S(<<"Köln"/utf8>>),
            description => S(<<"Köln"/utf8>>),
            licenses => [S(<<"MIT">>)],
            repository => S(<<"https://example.test/p">>),
            documentation => nil
        },
        Info([
            {package_metadata, #{
                description => <<"Köln"/utf8>>,
                licenses => [<<"MIT">>],
                repository => <<"https://example.test/p">>
            }}
        ])
    ),
    %% Built by a Beamtalk that did not write the key yet.
    ?assertMatch(
        #{description := nil, licenses := [], repository := nil, documentation := nil},
        Info([])
    ).

%% BT-7367: the page of the repository in the lock file, for a dependency.
fetched_from_test() ->
    setup(),
    App = bt_fake_fetched_pkg,
    Page = <<"https://example.test/p">>,
    load_fake_app(App, [
        {env, [
            {type_aliases, [#{name => 'J', internal => false}]},
            {package_metadata, #{
                fetched_from => Page,
                fetched_commit => <<"4f2a">>,
                repository_directory => <<"libs/p">>
            }}
        ]}
    ]),
    try
        ?assertEqual(Page, beamtalk_package:fetched_from(<<"bt_fake_fetched_pkg">>)),
        ?assertEqual(<<"4f2a">>, beamtalk_package:fetched_commit(<<"bt_fake_fetched_pkg">>)),
        ?assertEqual(
            <<"libs/p">>, beamtalk_package:repository_directory(<<"bt_fake_fetched_pkg">>)
        ),
        ?assertMatch(#{repository := nil}, beamtalk_package:named(<<"bt_fake_fetched_pkg">>))
    after
        _ = application:unload(App)
    end,
    ?assertEqual(undefined, beamtalk_package:fetched_from(<<"stdlib">>)),
    ?assertEqual(undefined, beamtalk_package:fetched_commit(<<"stdlib">>)),
    ?assertEqual(undefined, beamtalk_package:repository_directory(<<"stdlib">>)),
    ?assertEqual(undefined, beamtalk_package:fetched_from(<<"bt_fake_fetched_pkg">>)).

%% BT-7474: the README beside the package's `.app` file on the code path.
readme_test_() ->
    App = bt_fake_readme_pkg,
    Name = <<"bt_fake_readme_pkg">>,
    {setup,
        fun() ->
            setup(),
            Dir = beamtalk_test_fs:tmp_dir("readme"),
            Properties = [
                {vsn, "1.0.0"}, {env, [{type_aliases, [#{name => 'J', internal => false}]}]}
            ],
            ok = file:write_file(
                filename:join(Dir, "bt_fake_readme_pkg.app"),
                io_lib:format("~tp.~n", [{application, App, Properties}])
            ),
            true = code:add_patha(Dir),
            ok = application:load(App),
            Dir
        end,
        fun(Dir) ->
            _ = application:unload(App),
            true = code:del_path(Dir),
            beamtalk_test_fs:rm_rf(Dir)
        end,
        fun(Dir) ->
            Path = filename:join(Dir, "README.md"),
            Readme = fun() -> beamtalk_package:readme(beamtalk_package:named(Name)) end,
            Written = fun(Bytes) ->
                ok = file:write_file(Path, Bytes),
                Readme()
            end,
            S = fun(Text) -> {beamtalk_string, Text} end,
            [
                {"none", ?_assertEqual(nil, Readme())},
                {"one", ?_assertEqual(S(<<"# Köln\n"/utf8>>), Written(<<"# Köln\n"/utf8>>))},
                {"a changed one", ?_assertEqual(S(<<"two">>), Written(<<"two">>))},
                {"not UTF-8",
                    ?_assertEqual(S(<<"caf", 16#FFFD/utf8, "!">>), Written(<<"caf", 16#E9, "!">>))},
                {"cut", fun() ->
                    {beamtalk_string, Text} = Written(binary:copy(<<"ä"/utf8>>, 200_000)),
                    ?assertMatch(
                        [
                            <<_:262_144/binary>>,
                            <<"[Cut here: the README is longer than 256 KB.]\n">>
                        ],
                        binary:split(Text, <<"\n\n">>)
                    ),
                    ?assertMatch({ok, _, true}, beamtalk_package:readme_start(Name))
                end},
                {"removed", fun() ->
                    ok = file:delete(Path),
                    ?assertEqual(nil, Readme()),
                    ?assertEqual(none, beamtalk_package:readme_start(Name))
                end},
                {"a link", fun() ->
                    ok = file:write_file(filename:join(Dir, "other.md"), <<"other">>),
                    case file:make_symlink("other.md", Path) of
                        ok -> ?assertEqual(nil, Readme());
                        %% Windows, without the privilege for it.
                        {error, eperm} -> ok
                    end
                end}
            ]
        end}.

readme_of_other_packages_test() ->
    setup(),
    ?assertEqual(none, beamtalk_package:readme_start(<<"stdlib">>)),
    ?assertEqual(none, beamtalk_package:readme_start(<<"bt_no_such_package">>)),
    %% Loaded, but not from the code path.
    App = bt_fake_unfound_pkg,
    load_fake_app(App, [{env, [{type_aliases, [#{name => 'J', internal => false}]}]}]),
    try
        ?assertEqual(none, beamtalk_package:readme_start(atom_to_binary(App)))
    after
        _ = application:unload(App)
    end.

%% package_name_for_app/1 must NOT fall through to type_aliases when classes
%% is non-empty but malformed (no `package` key on any entry) — a non-empty
%% classes env means "not types-only", even if type_aliases is also present.
types_only_not_used_when_classes_env_nonempty_test() ->
    setup(),
    App = bt_fake_malformed_classes_pkg,
    load_fake_app(
        App,
        [
            {env, [
                {classes, [#{name => 'X'}]},
                {type_aliases, [#{name => 'Y', internal => false}]}
            ]}
        ]
    ),
    try
        ?assertNot(lists:member(atom_to_binary(App, utf8), beamtalk_package:all()))
    after
        _ = application:unload(App)
    end.

%%% ============================================================================
%%% root_package (BT-3651)
%%% ============================================================================

with_root_env(Value, Fun) ->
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

root_package_undefined_when_unset_test() ->
    with_root_env(unset, fun() ->
        ?assertEqual(undefined, beamtalk_package:root_package()),
        ?assertEqual(undefined, beamtalk_package:root_package_name())
    end).

set_root_package_records_name_test() ->
    with_root_env(unset, fun() ->
        %% No such .app: the best-effort load must not raise.
        ?assertEqual(ok, beamtalk_package:set_root_package(<<"bt3651_no_such_app">>)),
        ?assertEqual({ok, <<"bt3651_no_such_app">>}, beamtalk_package:root_package()),
        ?assertEqual(<<"bt3651_no_such_app">>, beamtalk_package:root_package_name())
    end).

set_ambiguous_root_package_test() ->
    with_root_env(unset, fun() ->
        ok = beamtalk_package:set_ambiguous_root_package(),
        ?assertEqual(ambiguous, beamtalk_package:root_package()),
        ?assertEqual(undefined, beamtalk_package:root_package_name())
    end).

%%% ============================================================================
%%% refresh_app_classes/1 tests (BT-3662)
%%% ============================================================================

refresh_app_classes_unknown_package_test() ->
    setup(),
    ?assertEqual([], beamtalk_package:refresh_app_classes(<<"bt3662_no_such_package">>)).

refresh_app_classes_does_not_mint_atoms_test() ->
    %% The name comes from a wire request: an unknown package must not create an atom.
    Name = iolist_to_binary(["bt3662_unminted_", beamtalk_test_unique:id()]),
    ?assertEqual([], beamtalk_package:refresh_app_classes(Name)),
    ?assertError(badarg, binary_to_existing_atom(Name, utf8)).

refresh_app_classes_leaves_existing_entries_test() ->
    %% A loaded package with a build-time class entry and no live classes of its
    %% own: the refresh adds nothing and never rewrites the existing entry.
    setup(),
    App = bt3662_refresh_app,
    Entry = #{
        name => 'Bt3662Built',
        module => 'bt@bt3662_refresh_app@bt3662_built',
        parent => 'Object',
        package => App,
        kind => object,
        type_params => []
    },
    ok = application:load({application, App, [{vsn, "0.1.0"}, {env, [{classes, [Entry]}]}]}),
    try
        ?assertEqual([], beamtalk_package:refresh_app_classes(<<"bt3662_refresh_app">>)),
        ?assertEqual({ok, [Entry]}, application:get_env(App, classes)),
        ?assertEqual(['Bt3662Built'], beamtalk_package:classes(<<"bt3662_refresh_app">>))
    after
        application:unload(App)
    end.

%%% ============================================================================
%%% class_entry_module/1
%%% ============================================================================

class_entry_module_test_() ->
    [
        ?_assertEqual(Module, beamtalk_package:class_entry_module(Entry))
     || {Module, Entry} <- [
            {'bt@stdlib@integer', #{name => 'Integer', module => 'bt@stdlib@integer'}},
            {mod_a, {mod_a, 'A', 'Object'}},
            {undefined, #{name => 'A'}}
        ]
    ].
