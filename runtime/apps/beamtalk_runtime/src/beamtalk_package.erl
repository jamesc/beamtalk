%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_package).

%%% **DDD Context:** Object System Context

-moduledoc """
Package reflection for Beamtalk.

Provides runtime access to package metadata backed by OTP application
environment and the `bt@{pkg}@{class}` BEAM module naming convention.

Packages map 1:1 to OTP applications whose env contains a non-empty
`classes` key (the metadata format defined by ADR 0070 Phase 4) *or* a
non-empty `type_aliases` key (ADR 0108 Phase 8) — the latter covers a
"types-only" package with `type` alias declarations and zero classes,
which has no class entry to derive a package name from, so its
name is instead taken from the OTP application's own atom name (app name
== package name by construction for `beamtalk build`'s generated `.app`
files).

## Responsibilities

- Enumerate loaded packages (`all/0`)
- Look up package info by name (`named/1`)
- Reverse-lookup: which package owns a class? (`package_name/1`)
- List classes within a package (`classes/1`, `classes_if_loaded/1`)
- List dependencies of a package (`dependencies/1`, `dependencies_if_loaded/1`)
- Find the OTP application hosting a package (`find_app_for_package/1`) —
  exported so other package-discovery consumers (e.g.
  `beamtalk_repl_ops_browse_aliases:browse_type_aliases/0`) share this logic
  instead of re-deriving it against only `classes`.

See also: docs/ADR/0070-package-namespaces-and-dependencies.md Section 8
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").
-include_lib("kernel/include/file.hrl").

-export([
    all/0,
    named/1,
    package_name/1,
    classes/1,
    classes_if_loaded/1,
    declared_modules/1,
    class_entry_module/1,
    dependencies/1,
    dependencies_if_loaded/1,
    fetched_from/1,
    fetched_commit/1,
    repository_directory/1,
    find_app_for_package/1,
    declared_native_modules/0,
    native_modules_of_app/1,
    root_package/0,
    root_package_name/0,
    supervisorClass/1,
    readme/1,
    readme_start/1,
    set_root_package/1,
    set_ambiguous_root_package/0,
    refresh_app_classes/1,
    %% Beamtalk FFI shim: `Package packageNameFor: #ClassName`
    packageNameFor/1
]).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Returns a list of loaded package names (binaries).

A "package" is any OTP application whose env includes a non-empty
`{classes, [...]}` list, or a non-empty `{type_aliases, [...]}`
list with no classes. The stdlib package is always present; user packages
appear after their OTP application is loaded.
""".
-spec all() -> [beamtalk_string:t()].
all() ->
    Apps = application:loaded_applications(),
    lists:filtermap(
        fun({AppName, _Desc, _Vsn}) ->
            case package_name_for_app(AppName) of
                undefined -> false;
                %% BT-4173: package names are text — answer Strings.
                Name -> {true, beamtalk_primitive:string_from_binary(Name)}
            end
        end,
        Apps
    ).

-doc """
The package's declared `[application]` supervisor class (`Package supervisorClass`),
read from the `{supervisor, 'X'}` entry `beamtalk build` writes into the `.app`
env for every package with an `[application]` section (path deps included).
Answers the class object, or `nil` when the package declares none or the class
is not loaded. A manifest fact, distinct from `Program rootSupervisor` (the live
supervisor process).
""".
-spec supervisorClass(map()) -> term().
supervisorClass(#{?BT_CLASS_TAG_KEY := 'Package', name := PkgName}) ->
    case find_app_for_package(PkgName) of
        {ok, AppName} ->
            case application:get_env(AppName, supervisor) of
                {ok, ClassName} when is_atom(ClassName) ->
                    case beamtalk_class_registry:class_exists(ClassName) of
                        false ->
                            nil;
                        true ->
                            beamtalk_class_object:new(ClassName)
                    end;
                _ ->
                    nil
            end;
        error ->
            nil
    end.

-doc """
The `README.md` of a package (`Package readme`), or `nil`. The text of a longer
file ends with a line that says that it was cut.
""".
-spec readme(map()) -> beamtalk_string:t() | nil.
readme(#{?BT_CLASS_TAG_KEY := 'Package', name := PkgName}) ->
    case readme_start(PkgName) of
        {ok, Text, false} ->
            beamtalk_primitive:string_from_binary(Text);
        {ok, Text, true} ->
            beamtalk_primitive:string_from_binary(
                <<Text/binary, "\n\n[Cut here: the README is longer than 256 KB.]\n">>
            );
        none ->
            nil
    end.

-doc """
The start of a loaded package's `README.md`, and whether the file goes on.

`beamtalk build` puts it beside the package's `.app` file, which the code path
finds in a project, a release and on another machine alike. It is read each time.
Bytes that aren't UTF-8 become U+FFFD. `none` for a package that has no README or
one that can't be read, is not loaded, or is in an escript, and for the standard
library.
""".
-spec readme_start(binary() | beamtalk_string:t()) -> {ok, binary(), boolean()} | none.
readme_start(PkgName) ->
    maybe
        {ok, App} ?= find_app_for_package(PkgName),
        AppFile = [_ | _] ?= code:where_is_file(atom_to_list(App) ++ ".app"),
        Path = filename:join(filename:dirname(AppFile), "README.md"),
        %% The build writes a file. Anything else isn't from it.
        {ok, #file_info{type = regular}} ?= file:read_link_info(Path),
        {ok, Start, Truncated} ?= beamtalk_text_file:read_start(Path),
        {ok, beamtalk_text:replace_invalid(Start), Truncated}
    else
        _ -> none
    end.

-doc """
Returns a package info map for the given package name.

The name can be a binary (`<<"stdlib">>`) or an atom (`stdlib`).
Returns a map with keys: name, version, classes, dependencies, source,
description, licenses, repository, documentation.
Raises `#beamtalk_error{}` with kind `package_not_found` if no such package.
""".
-spec named(binary() | beamtalk_string:t() | atom()) -> term().
named(Name) when is_atom(Name) ->
    named(atom_to_binary(Name, utf8));
named({beamtalk_string, Name}) when is_binary(Name) ->
    %% BT-4173: a tagged String unwraps to the same name bytes.
    named(Name);
named(Name) when is_binary(Name) ->
    build_package_info(loaded_app(Name, 'named:'), Name).

-doc """
Returns the package name (binary) for a given class name.

Extracts the package segment from the BEAM module name (`bt@{pkg}@{class}`)
via `__beamtalk_meta/0` or from the `.app` class list metadata.
Returns `nil` if the class is not found or has no package.
""".
-spec package_name(atom()) -> binary() | nil.
package_name(ClassName) when is_atom(ClassName) ->
    %% Strategy 1: Read the module name from the class's row,
    %% then extract from the bt@{pkg}@{class} convention.
    case beamtalk_class_metadata:is_published(ClassName) of
        false ->
            %% Class not registered — try scanning .app metadata
            package_name_from_app_metadata(ClassName);
        true ->
            case
                beamtalk_module_name:package_of(beamtalk_object_class_read:named_module(ClassName))
            of
                undefined -> nil;
                Pkg -> Pkg
            end
    end.

-doc """
Returns the list of class names (atoms) belonging to a package.

Reads from the `.app` environment `{classes, [...]}` metadata.
Raises `package_not_found`, as `named/1` does, if no such package is loaded.
""".
-spec classes(binary() | beamtalk_string:t() | atom()) -> [atom()].
classes(Name) when is_atom(Name) ->
    classes(atom_to_binary(Name, utf8));
classes({beamtalk_string, Name}) when is_binary(Name) ->
    classes(Name);
classes(Name) when is_binary(Name) ->
    declared_classes(loaded_app(Name, 'classes:')).

-doc "As `classes/1`, but the empty list for a package that is not loaded.".
-spec classes_if_loaded(binary()) -> [atom()].
classes_if_loaded(Name) ->
    case find_app_for_package(Name) of
        {ok, AppName} -> declared_classes(AppName);
        error -> []
    end.

-doc """
Returns the list of dependency package names (Strings) for a package.

Reads the OTP application dependency list and filters to only those
applications that are themselves Beamtalk packages (have a non-empty
`classes` env, or — when `classes` is absent/empty — a non-empty
`type_aliases` env).
Raises `package_not_found`, as `named/1` does, if no such package is loaded.
""".
-spec dependencies(binary() | beamtalk_string:t() | atom()) -> [beamtalk_string:t()].
dependencies(Name) when is_atom(Name) ->
    dependencies(atom_to_binary(Name, utf8));
dependencies({beamtalk_string, Name}) when is_binary(Name) ->
    dependencies(Name);
dependencies(Name) when is_binary(Name) ->
    app_dependencies(loaded_app(Name, 'dependencies:')).

-doc "As `dependencies/1`, but the empty list for a package that is not loaded.".
-spec dependencies_if_loaded(binary()) -> [beamtalk_string:t()].
dependencies_if_loaded(Name) ->
    case find_app_for_package(Name) of
        {ok, AppName} -> app_dependencies(AppName);
        error -> []
    end.

-doc """
Beamtalk FFI shim for `Package packageNameFor: #ClassName`.

Delegates to `package_name/1`. The Beamtalk FFI maps `packageNameFor:`
to `packageNameFor/1`.
""".
-spec packageNameFor(atom()) -> beamtalk_string:t() | nil.
packageNameFor(ClassName) ->
    %% BT-4173: a package name is text — answer a String.
    case package_name(ClassName) of
        nil -> nil;
        Name -> beamtalk_primitive:string_from_binary(Name)
    end.

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

-doc """
The OTP application of the package `Name`. Raises `package_not_found` for the
message `Selector` of `Package` if it is not loaded.
""".
-spec loaded_app(binary(), atom()) -> atom().
loaded_app(Name, Selector) ->
    case find_app_for_package(Name) of
        {ok, AppName} ->
            AppName;
        error ->
            Error0 = beamtalk_error:new(package_not_found, 'Package', Selector),
            Error1 = beamtalk_error:with_message(
                Error0, <<"Package not found: ", Name/binary>>
            ),
            Hint = iolist_to_binary([class_hint(Name), loaded_packages_hint()]),
            beamtalk_error:raise(beamtalk_error:with_hint(Error1, Hint))
    end.

%% For a class that was given where its package is asked for.
-spec class_hint(binary()) -> iodata().
class_hint(Name) ->
    case beamtalk_text:to_existing_atom(Name) of
        {ok, ClassName} ->
            case package_name(ClassName) of
                nil -> [];
                Package -> [Name, <<" is a class of the package ">>, Package, <<". ">>]
            end;
        error ->
            []
    end.

-spec loaded_packages_hint() -> iodata().
loaded_packages_hint() ->
    %% BT-4173: all/0 answers Strings — unwrap for joining.
    case [P || {beamtalk_string, P} <- all()] of
        [] -> <<"No packages are currently loaded.">>;
        Packages -> [<<"Loaded packages: ">>, lists:join(<<", ">>, Packages)]
    end.

-spec app_dependencies(atom()) -> [beamtalk_string:t()].
app_dependencies(AppName) ->
    case application:get_key(AppName, applications) of
        {ok, DepApps} ->
            lists:filtermap(
                fun(DepApp) ->
                    case package_name_for_app(DepApp) of
                        undefined -> false;
                        %% BT-4173: dependency names are Strings.
                        N -> {true, beamtalk_primitive:string_from_binary(N)}
                    end
                end,
                DepApps
            );
        undefined ->
            []
    end.

-doc """
Extract the package name from the first entry in a class list.

All classes in a package share the same package name, so we only need
to check the first entry.
""".
-spec package_name_from_classes([map() | tuple()]) -> binary() | undefined.
package_name_from_classes([#{package := Pkg} | _]) when is_atom(Pkg) ->
    atom_to_binary(Pkg, utf8);
package_name_from_classes([#{package := Pkg} | _]) when is_binary(Pkg) ->
    Pkg;
package_name_from_classes(_) ->
    undefined.

-doc """
Returns the package name (binary) an OTP application hosts, or `undefined`
if it is not a Beamtalk package.

Prefers a non-empty `classes` env key (ADR 0070), deriving the name from
the class entries via `package_name_from_classes/1`. Falls back to a
non-empty `type_aliases` env key when there are no classes to
derive a name from — a types-only package has no class entry at all, so
the OTP application's own atom name is used instead (app name == package
name by construction for `beamtalk build`'s generated `.app` files).
""".
-spec package_name_for_app(atom()) -> binary() | undefined.
package_name_for_app(AppName) ->
    case application:get_env(AppName, classes) of
        %% A non-empty but malformed classes list (no `package` key on any
        %% entry) intentionally does NOT fall through to type_aliases below:
        %% a non-empty classes env means "not types-only", so this app is
        %% correctly reported as undiscoverable rather than misidentified.
        {ok, ClassList} when is_list(ClassList), ClassList =/= [] ->
            package_name_from_classes(ClassList);
        _ ->
            case application:get_env(AppName, type_aliases) of
                {ok, Aliases} when is_list(Aliases), Aliases =/= [] ->
                    atom_to_binary(AppName, utf8);
                _ ->
                    undefined
            end
    end.

-doc """
Bring the loaded `.app`'s `classes` env up to date with the live class registry
(BT-3662).

`beamtalk build` is the only thing that writes a package's `.app` file, so a
class added in the REPL (or through workspace `sync`) is otherwise invisible to
`Package classes` until the next build. This adds one entry, in the same shape
`beamtalk build` writes (ADR 0070 Phase 4), for every live class whose
`bt@<package>@<class>` module belongs to `PkgName` and is not already listed.
Existing entries are never touched, so the build-time metadata (kind, type
parameters) stays authoritative. Only the in-memory application environment
changes; the `.app` file on disk is rewritten by the next `beamtalk build`.

Returns the names of the classes added. A package whose `.app` is not loaded
yields `[]`. Concurrent refreshes of one package can race on the env write;
the loss is transient and the next sync re-adds whatever was dropped.
""".
-spec refresh_app_classes(binary()) -> [atom()].
refresh_app_classes(PkgName) when is_binary(PkgName) ->
    %% `PkgName` can come straight from a `load-project` request, so it must
    %% never mint an atom (the atom table is node-wide and never collected).
    %% A package with live classes already has its atom, so an unknown name has
    %% nothing to refresh.
    try binary_to_existing_atom(PkgName, utf8) of
        AppAtom -> refresh_app_classes(PkgName, AppAtom)
    catch
        error:badarg -> []
    end.

-spec refresh_app_classes(binary(), atom()) -> [atom()].
refresh_app_classes(PkgName, AppAtom) ->
    %% A library with no classes yet has an empty `classes` env, which
    %% `find_app_for_package/1` does not recognise as a Beamtalk package, so
    %% resolve the app by its name (app name == package name) first.
    AppName =
        case lists:keymember(AppAtom, 1, application:loaded_applications()) of
            true ->
                {ok, AppAtom};
            false ->
                find_app_for_package(PkgName)
        end,
    case AppName of
        {ok, App} ->
            Existing =
                case application:get_env(App, classes) of
                    {ok, L} when is_list(L) -> L;
                    _ -> []
                end,
            Known = [class_entry_name(E) || E <- Existing],
            Added = [
                #{
                    name => Name,
                    module => Mod,
                    parent => beamtalk_object_class_read:named_superclass(Name),
                    package => AppAtom,
                    kind => object,
                    type_params => []
                }
             || {Name, Mod} <- beamtalk_class_registry:live_class_entries(),
                is_atom(Mod),
                beamtalk_module_name:package_of(Mod) =:= atom_to_binary(AppAtom, utf8),
                not lists:member(Name, Known)
            ],
            case Added of
                [] ->
                    [];
                _ ->
                    application:set_env(App, classes, Existing ++ Added, [{persistent, true}]),
                    [maps:get(name, E) || E <- Added]
            end;
        error ->
            []
    end.

-doc """
The program's root package as recorded by whichever launcher booted this
node (BT-3651): the `beamtalk_runtime` app-env key `root_package`.

* `{ok, Name}` - a single root package (a binary).
* `ambiguous` - several packages are under test (`beamtalk test`), so no one
  package is "the program".
* `undefined` - no launcher recorded one (bare `beamtalk repl`, bare runtime).
""".
-spec root_package() -> {ok, binary()} | ambiguous | undefined.
root_package() ->
    case application:get_env(beamtalk_runtime, root_package) of
        {ok, Name} when is_binary(Name), Name =/= <<>> -> {ok, Name};
        {ok, ambiguous} -> ambiguous;
        _ -> undefined
    end.

-doc "The root package name as a binary, or `undefined` (none or ambiguous).".
-spec root_package_name() -> binary() | undefined.
root_package_name() ->
    case root_package() of
        {ok, Name} -> Name;
        _ -> undefined
    end.

-doc """
Record `Name` as the program's root package and best-effort load its OTP
application so `Package named:` can see it. A missing `.app` (project never
built) is not an error here; `Program package` reports it as
`package_not_loaded` when asked. Called by every launcher, from the
Rust-parsed manifest.
""".
-spec set_root_package(binary()) -> ok.
set_root_package(Name) when is_binary(Name) ->
    application:set_env(beamtalk_runtime, root_package, Name),
    _ = application:load(binary_to_atom(Name, utf8)),
    ok.

-doc "Record that several packages are under test, so there is no single root.".
-spec set_ambiguous_root_package() -> ok.
set_ambiguous_root_package() ->
    application:set_env(beamtalk_runtime, root_package, ambiguous).

-doc """
Every native Erlang module a loaded Beamtalk package declares it ships, as a
set (`#{Module => true}`) (ADR 0072). The source is the generated
`{native_modules, [...]}` app-env key of each loaded package application (the
`native/*.erl` stems of the project and of its Beamtalk dependencies); no
other module list is kept. An application without the key (stdlib, whose
`beamtalk_*` backing modules are runtime internals) contributes nothing.
Reads application env only: no process round trip, safe while an exception
is being read.
""".
-spec declared_native_modules() -> #{atom() => true}.
declared_native_modules() ->
    %% No classes-or-aliases gate: a class-less native library still ships its
    %% modules, and only a Beamtalk build writes the key.
    lists:foldl(
        fun({App, _Desc, _Vsn}, Acc) ->
            lists:foldl(fun(M, A) -> A#{M => true} end, Acc, native_modules_of_app(App))
        end,
        #{},
        application:loaded_applications()
    ).

-doc """
The native Erlang modules one application declares in its generated
`{native_modules, [...]}` env key (ADR 0072), `[]` when it has none. The one
reader of that key: `declared_native_modules/0` and the System Browser's
`browse-native-modules` both go through it.
""".
-spec native_modules_of_app(atom()) -> [atom()].
native_modules_of_app(App) ->
    case application:get_env(App, native_modules) of
        {ok, Mods} when is_list(Mods) -> [M || M <- Mods, is_atom(M)];
        _ -> []
    end.

-doc """
Find the OTP application that hosts a given package name.

Exported so other package-discovery consumers (e.g.
`beamtalk_repl_ops_browse_aliases:browse_type_aliases/0`,
`browse_native_modules/0`) can resolve a package name back to its OTP
application without re-deriving the classes-or-type_aliases discovery
signal themselves.
""".
-spec find_app_for_package(binary() | beamtalk_string:t()) -> {ok, atom()} | error.
find_app_for_package({beamtalk_string, PkgName}) when is_binary(PkgName) ->
    %% BT-4173: e.g. supervisorClass/1 reads the tagged `name` field.
    find_app_for_package(PkgName);
find_app_for_package(PkgName) ->
    Apps = application:loaded_applications(),
    find_app_for_package(PkgName, Apps).

find_app_for_package(_PkgName, []) ->
    error;
find_app_for_package(PkgName, [{AppName, _Desc, _Vsn} | Rest]) ->
    case package_name_for_app(AppName) of
        PkgName -> {ok, AppName};
        _ -> find_app_for_package(PkgName, Rest)
    end.

-doc """
Build a Package tagged map from OTP application metadata.

Returns a map with `$beamtalk_class => 'Package'` so the runtime
dispatches instance methods defined in package.bt.
""".
-spec build_package_info(atom(), binary()) -> map().
build_package_info(AppName, PkgName) ->
    Version =
        case application:get_key(AppName, vsn) of
            {ok, Vsn} when is_list(Vsn) -> list_to_binary(Vsn);
            {ok, Vsn} when is_binary(Vsn) -> Vsn;
            _ -> <<"unknown">>
        end,
    ClassNames = declared_classes(AppName),
    Deps = app_dependencies(AppName),
    Source =
        case application:get_key(AppName, description) of
            {ok, Desc} when is_list(Desc) -> unicode:characters_to_binary(Desc);
            {ok, Desc} when is_binary(Desc) -> Desc;
            _ -> <<"">>
        end,
    %% BT-4173: name/version/source are Strings (`Deps` already tagged by
    %% app_dependencies/1); class names stay symbols.
    S = fun beamtalk_primitive:string_from_binary/1,
    Metadata = package_metadata(AppName),
    Text = fun(Key) ->
        case Metadata of
            #{Key := Value} when is_binary(Value) -> S(Value);
            _ -> nil
        end
    end,
    #{
        ?BT_CLASS_TAG_KEY => 'Package',
        name => S(PkgName),
        version => S(Version),
        classes => ClassNames,
        dependencies => Deps,
        source => S(Source),
        description => Text(description),
        licenses => [S(L) || L <- maps:get(licenses, Metadata, []), is_binary(L)],
        repository => Text(repository),
        documentation => Text(documentation)
    }.

-doc """
The `https` page of the Git repository that a package was fetched from, as the
`beamtalk.lock` of the project that built it had it. `undefined` for a package
that was not fetched, whose repository has no such page, or that isn't there.

Unlike `repository` it is not what the package says about itself.
""".
-spec fetched_from(binary()) -> binary() | undefined.
fetched_from(PkgName) ->
    origin(fetched_from, PkgName).

-doc """
The commit of that repository that the package was last compiled from. If a dependency
moves to a commit that changes no source, the old one stays, though its README is the
new one. `undefined` as for `fetched_from/1`, and for a package built by a Beamtalk that
did not write it yet.
""".
-spec fetched_commit(binary()) -> binary() | undefined.
fetched_commit(PkgName) ->
    origin(fetched_commit, PkgName).

-doc """
The directory of a package within its `repository`, such as `libs/http`. `undefined` for a
package at the top of it, for one that was built outside a Git checkout of that repository, and
for one built by a Beamtalk that did not write it yet.
""".
-spec repository_directory(binary()) -> binary() | undefined.
repository_directory(PkgName) ->
    origin(repository_directory, PkgName).

-spec origin(fetched_from | fetched_commit | repository_directory, binary()) ->
    binary() | undefined.
origin(Key, PkgName) ->
    case find_app_for_package(PkgName) of
        {ok, AppName} -> maps:get(Key, package_metadata(AppName), undefined);
        error -> undefined
    end.

-doc """
What the `[package]` section of a package's `beamtalk.toml` says about it for
people: the `{package_metadata, #{...}}` env key that `beamtalk build` writes,
with only the keys the package declares, and those of `fetched_from/1`,
`fetched_commit/1` and `repository_directory/1`. `#{}` when it declares none, or was built by a Beamtalk that did not write the key yet.
""".
-spec package_metadata(atom()) -> map().
package_metadata(AppName) ->
    case application:get_env(AppName, package_metadata) of
        {ok, #{} = Metadata} -> Metadata;
        _ -> #{}
    end.

-doc "Look up the package name for a class from .app metadata.".
-spec package_name_from_app_metadata(atom()) -> binary() | nil.
package_name_from_app_metadata(ClassName) ->
    Apps = application:loaded_applications(),
    search_apps_for_class(ClassName, Apps).

search_apps_for_class(_ClassName, []) ->
    nil;
search_apps_for_class(ClassName, [{AppName, _Desc, _Vsn} | Rest]) ->
    case application:get_env(AppName, classes) of
        {ok, ClassList} when is_list(ClassList) ->
            case lists:any(fun(E) -> class_entry_name(E) =:= ClassName end, ClassList) of
                true ->
                    case package_name_from_classes(ClassList) of
                        undefined -> nil;
                        PkgName -> PkgName
                    end;
                false ->
                    search_apps_for_class(ClassName, Rest)
            end;
        _ ->
            search_apps_for_class(ClassName, Rest)
    end.

-doc "The classes that the loaded application `AppName` declares, `[]` when it is no package.".
-spec declared_classes(atom()) -> [atom()].
declared_classes(AppName) ->
    case application:get_env(AppName, classes) of
        {ok, ClassList} when is_list(ClassList) -> [class_entry_name(E) || E <- ClassList];
        _ -> []
    end.

-doc """
The classes that the loaded application `AppName` declares, each with its module, or `undefined`
when the entry names none.
""".
-spec declared_modules(atom()) -> #{atom() => module() | undefined}.
declared_modules(AppName) ->
    case application:get_env(AppName, classes) of
        {ok, ClassList} when is_list(ClassList) ->
            #{class_entry_name(E) => class_entry_module(E) || E <- ClassList};
        _ ->
            #{}
    end.

-doc """
Extract the class name from a class entry.

Supports both the new map format (ADR 0070) and legacy tuple format.
""".
-spec class_entry_name(map() | tuple()) -> atom().
class_entry_name(#{name := Name}) -> Name;
class_entry_name({_Mod, Name, _Super}) -> Name.

-doc "The module of a class entry (map or legacy tuple), `undefined` when it names none.".
-spec class_entry_module(map() | tuple()) -> module() | undefined.
class_entry_module(#{} = Entry) -> maps:get(module, Entry, undefined);
class_entry_module({Mod, _Name, _Super}) -> Mod.
