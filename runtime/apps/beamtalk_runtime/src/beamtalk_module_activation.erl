%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_module_activation).

%%% **DDD Context:** Object System Context

-moduledoc """
Unified module discovery, sorting, and activation for Beamtalk.

Every code path that loads compiled Beamtalk modules (stdlib init, workspace
bootstrap, REPL load-project) needs the same sequence: discover `bt@*.beam`
files, topologically sort by superclass, load each module (calling
`register_class/0` if the load did not register it), and optionally load the OTP `.app` metadata so that
`beamtalk_package:all/0` can see the package.

Previously this logic was duplicated across `beamtalk_stdlib`,
`beamtalk_workspace_bootstrap`, and `beamtalk_repl_ops_load` with slight
variations.  This module is the single implementation.

## Callers

- `beamtalk_stdlib` — stdlib startup (topo_sort + activate_module)
- `beamtalk_workspace_bootstrap` — dependency + project activation at boot and :sync

Caller-specific side effects (e.g. registering in workspace_meta, storing
source text) are handled via the `on_activate` callback in activation options.
""".

-include_lib("kernel/include/logger.hrl").

-export([
    activate_ebin/1,
    activate_ebin/2,
    activate_dependencies/1,
    activate_dependencies/2,
    activate_module/1,
    activate_module/2,
    activate_modules/2,
    activate_loaded/1,
    collect_loaded_app_modules/0,
    find_bt_modules_in_dir/1,
    sort_modules_by_dependency/2,
    topo_sort/1,
    extract_class_names/1,
    load_app_from_ebin/1,
    safe_module_exports/1
]).

-ifdef(TEST).
-export([extract_source_path/1]).
-endif.

%% Exported for callers that need validation (e.g. workspace_bootstrap backwards compat).
-export([is_valid_module_name/1]).

%% Exported so `beamtalk_release:shape_manifest/0` (ADR 0125 §3.4, BT-3575) can
%% filter a live node's registered classes down to the same "project, not
%% stdlib" set `releases/<vsn>/shapes.json` uses (BT-3571) — the one
%% `bt@stdlib@*`-exclusion predicate, not a second copy of the string prefix
%% check (AGENTS.md's no-duplicate-implementations rule).
-export([is_release_class_module/1]).

%% Maximum number of modules activated per ebin directory.
%% Prevents atom table exhaustion if the directory contains excessive files.
-define(MAX_MODULES, 1000).

%%% ============================================================================
%%% Types
%%% ============================================================================

%% Options map for activate_ebin/2 and activate_module/2.
%%
%% - `on_activate`: Called after each module is successfully loaded and
%%   registered.  Receives `{Module, SourcePath}` where SourcePath may be
%%   `undefined`.  Defaults to no-op.
%%
%% - `log_domain`: Logger domain for `activate_module/2` log messages.
%%   Infrastructure helpers (`load_app_from_ebin`, `find_bt_modules_in_dir`)
%%   always log under `[beamtalk, runtime]`.  Defaults to `[beamtalk, runtime]`.
%% - `dependency_order`: for `activate_dependencies/2`, see there.
-type opts() :: #{
    on_activate => fun(({module(), string() | undefined}) -> ok),
    log_domain => [atom()],
    dependency_order => [file:filename()]
}.

-export_type([opts/0]).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Activate all Beamtalk modules in an ebin directory.

Equivalent to `activate_ebin(EbinDir, #{})`.
""".
-spec activate_ebin(file:filename()) -> {ok, [{module(), term()}]}.
activate_ebin(EbinDir) ->
    activate_ebin(EbinDir, #{}).

-doc """
Activate all Beamtalk modules in an ebin directory with options.

1. Adds the directory to the BEAM code path
2. Loads any `.app` file found (so `beamtalk_package:all/0` sees it)
3. Discovers `bt@*.beam` modules (excluding `bt@stdlib@*`)
4. Topologically sorts by superclass dependency
5. Loads each module, and calls `register_class/0` if the load did not register it
6. Invokes `on_activate` callback for each successfully activated module

Returns `{ok, Errors}` where `Errors` is a (possibly empty) list of
`{Module, Reason}` pairs for modules that failed to load or register.
Activation is never aborted — all modules are attempted regardless of
individual failures.
""".
-spec activate_ebin(file:filename(), opts()) -> {ok, [{module(), term()}]}.
activate_ebin(EbinDir, Opts) ->
    case filelib:is_dir(EbinDir) of
        false ->
            {ok, []};
        true ->
            _ = code:add_pathz(EbinDir),
            {ok, AppErrors} = load_app_from_ebin(EbinDir),
            Modules = find_bt_modules_in_dir(EbinDir),
            Sorted = sort_modules_by_dependency(EbinDir, Modules),
            ModErrors = do_activate_all(Sorted, Opts),
            {ok, AppErrors ++ ModErrors}
    end.

-doc """
Activate all dependency packages and native ebin paths for a project.

Scans `{ProjectPath}/_build/deps/*/ebin/` for compiled dependency packages,
activates each via `activate_ebin/2`, and adds native code paths
(`_build/dev/native/ebin/` and rebar3 hex deps) to the BEAM code path.

Equivalent to `activate_dependencies(ProjectPath, #{})`.
""".
-spec activate_dependencies(file:filename()) -> [{atom(), term()}].
activate_dependencies(ProjectPath) ->
    activate_dependencies(ProjectPath, #{}).

-doc """
Activate all dependency packages with custom activation options.

The packages are the directories under `_build/deps`. Those named in the option
`dependency_order` come first, in that order (BT-6925): a dependency after the ones it
depends on. The others follow by name.

Returns a (possibly empty) list of `{Name, Reason}` error pairs, where
`Name` may be a module atom (activation failure) or an application name
(`.app` load failure).
""".
-spec activate_dependencies(file:filename(), opts()) -> [{atom(), term()}].
activate_dependencies(ProjectPath, Opts) ->
    DepsDir = filename:join([ProjectPath, "_build", "deps"]),
    DepErrors =
        case filelib:is_dir(DepsDir) of
            false ->
                [];
            true ->
                case file:list_dir(DepsDir) of
                    {ok, DepNames} ->
                        lists:flatmap(
                            fun(DepName) ->
                                EbinDir = filename:join([DepsDir, DepName, "ebin"]),
                                {ok, Errors} = activate_ebin(EbinDir, Opts),
                                Errors
                            end,
                            in_order(maps:get(dependency_order, Opts, []), DepNames)
                        );
                    {error, _} ->
                        []
                end
        end,
    %% Add native ebin paths for FFI modules.
    NativeEbin = filename:join([ProjectPath, "_build", "dev", "native", "ebin"]),
    case filelib:is_dir(NativeEbin) of
        true ->
            _ = code:add_pathz(NativeEbin),
            ok;
        false ->
            ok
    end,
    %% Add rebar3 hex dependency ebin paths (cowboy, gun, etc.).
    Rebar3LibDir = filename:join([ProjectPath, "_build", "dev", "native", "default", "lib"]),
    case filelib:is_dir(Rebar3LibDir) of
        false ->
            ok;
        true ->
            case file:list_dir(Rebar3LibDir) of
                {ok, HexDeps} ->
                    lists:foreach(
                        fun(HexDep) ->
                            HexEbin = filename:join([Rebar3LibDir, HexDep, "ebin"]),
                            case filelib:is_dir(HexEbin) of
                                true ->
                                    _ = code:add_pathz(HexEbin),
                                    ok;
                                false ->
                                    ok
                            end
                        end,
                        HexDeps
                    );
                {error, _} ->
                    ok
            end
    end,
    DepErrors.

-spec in_order([file:filename()], [file:filename()]) -> [file:filename()].
in_order(Order, Names) ->
    First = [Name || Name <- Order, lists:member(Name, Names)],
    First ++ (lists:sort(Names) -- First).

-doc """
Activate an explicit list of (loadable) Beamtalk class modules, in dependency
(topo) order.

Unlike `activate_ebin/2`, this takes a module list rather than scanning an ebin
*directory*, and reads each module's `beamtalk_class` attribute from the
**loaded module** (`code:ensure_loaded/1` + `module_info/1`) instead of a
`.beam` file on disk. That makes it usable where the modules are supplied by an
escript archive (ADR 0099 §4) — there is no source ebin directory to scan, but
the modules are loadable by name from the archive's code path.

A module that a class has left since the VM started, by a removal, a rename or a move into
another module, is passed over (BT-7176): it is still listed, and registering it would bring
the class back.

Returns `{ok, Errors}` where `Errors` is a (possibly empty) list of
`{Module, Reason}` activation failures.
""".
-spec activate_modules([module()], opts()) -> {ok, [{module(), term()}]}.
activate_modules(Modules, Opts) ->
    Sorted = sort_loaded_modules_by_dependency(Modules),
    {ok, do_activate_all(Sorted, Opts)}.

-doc """
Register the compiled classes and protocols whose modules are loaded already while the
runtime starts, the standard library's apart.

A module registers what it defines when it is loaded, which needs a running runtime. A
host that loads the modules before it starts the runtime, or that starts the runtime
again in the same VM, has them loaded but unregistered:
their actors would run without `initialize`, and a send would not find the class. A
class that has a row is left alone, whichever module it is from. Of a class that was
loaded into another module since, only the module it was in last is registered, and a
class that was removed or renamed stays so.
""".
-spec activate_loaded(opts()) -> {ok, [{module(), term()}]}.
activate_loaded(Opts) ->
    activate_modules(
        [M || {M, _File} <- code:all_loaded(), is_release_class_module(M), unregistered(M)], Opts
    ).

%% A module without a class defines protocols: registering one again changes nothing.
-spec unregistered(module()) -> boolean().
unregistered(Module) ->
    lists:all(
        fun(Name) ->
            beamtalk_class_metadata:lookup_module(Name) =:= not_found andalso
                not beamtalk_superclass_module:has_left(Name, Module)
        end,
        extract_class_names(Module)
    ).

-doc """
Collect `bt@*` class modules (excluding `bt@stdlib@*`) from every currently
*loaded* OTP application's `{modules, …}` key (ADR 0125 §1.4 release mode).

Unlike `find_bt_modules_in_dir/1` — a `_build/` directory scan — this reads
each application's own module list via `application:get_key/2`, the same
list `systools:make_script/2` already validated when the release was
assembled. A release host has no `_build/` directory to scan, so
`beamtalk_workspace_app` calls this instead when it activates a release's
classes.

`application:loaded_applications/0` includes every application that
`application:load/1` has resolved, whether or not it has been *started*
yet — and a `.rel` boot script loads every listed application before it
starts any of them, so by the time `beamtalk_workspace` (a dependency of
the project's own application, ADR 0125 §1.2) reaches its own `start/2`,
every other shipped app — including the project's — is already loaded and
its module list is readable here. No caller sorts this result:
`activate_modules/2` already topo-sorts by superclass dependency.
""".
-spec collect_loaded_app_modules() -> [module()].
collect_loaded_app_modules() ->
    lists:flatmap(
        fun({App, _Desc, _Vsn}) ->
            case application:get_key(App, modules) of
                {ok, Modules} ->
                    lists:filter(fun is_release_class_module/1, Modules);
                undefined ->
                    []
            end
        end,
        application:loaded_applications()
    ).

%%% ============================================================================
%%% Private helpers
%%% ============================================================================

%% Activate a pre-sorted module list, collecting {Mod, Reason} pairs for any
%% that fail. Shared by activate_ebin/2 and activate_modules/2 so the error-
%% collection logic lives in one place.
-spec do_activate_all([module()], opts()) -> [{module(), term()}].
do_activate_all(Modules, Opts) ->
    lists:filtermap(
        fun(Mod) ->
            case activate_module(Mod, Opts) of
                ok -> false;
                {error, Reason} -> {true, {Mod, Reason}}
            end
        end,
        Modules
    ).

-doc "Activate a single module with default options.".
-spec activate_module(module()) -> ok | {error, term()}.
activate_module(Module) ->
    activate_module(Module, #{}).

-doc """
Load a module, register its classes, and invoke the callback.

Loading a compiled class module runs its `-on_load`, which is `register_class/0`.
So `register_class/0` is called here only when this call did not load the module, or
the load registered nothing (`load_registered/1`): a second registration is a whole
reload of the class just loaded (BT-6701).

Returns `ok` on success or `{error, Reason}` if the module could not
be loaded or class registration failed.
""".
-spec activate_module(module(), opts()) -> ok | {error, term()}.
activate_module(Module, Opts) ->
    Domain = maps:get(log_domain, Opts, [beamtalk, runtime]),
    %% `false` while another process runs the module's first `-on_load` too:
    %% `ensure_loaded/1` waits for that load.
    WasLoaded = erlang:module_loaded(Module),
    case code:ensure_loaded(Module) of
        {module, Module} ->
            Registered =
                case not WasLoaded andalso load_registered(Module) of
                    true -> ok;
                    false -> try_register_class(Module, Domain)
                end,
            case Registered of
                ok ->
                    SourcePath = extract_source_path(Module),
                    % elp:fixme W0032 maps:find with complex branch logic
                    case maps:find(on_activate, Opts) of
                        {ok, Callback} ->
                            try
                                Callback({Module, SourcePath})
                            catch
                                Class:Reason:Stacktrace ->
                                    ?LOG_WARNING(
                                        "on_activate callback failed for ~p: ~p:~p",
                                        [Module, Class, Reason],
                                        #{stacktrace => Stacktrace, domain => Domain}
                                    )
                            end;
                        error ->
                            ok
                    end,
                    ?LOG_DEBUG(
                        "Activated module ~p",
                        [Module],
                        #{domain => Domain}
                    ),
                    ok;
                {error, _} = Err ->
                    Err
            end;
        {error, Reason} ->
            ?LOG_WARNING(
                "Failed to load module ~p: ~p",
                [Module, Reason],
                #{domain => Domain}
            ),
            {error, Reason}
    end.

-doc """
Scan a directory for `bt@*.beam` files, excluding `bt@stdlib@*`.

Returns a list of module atoms.  Returns `[]` for missing or unreadable
directories.  Capped at 1000 modules to guard against atom table
exhaustion.
""".
-spec find_bt_modules_in_dir(file:filename()) -> [module()].
find_bt_modules_in_dir(Dir) ->
    case file:list_dir(Dir) of
        {ok, Files} ->
            Eligible = lists:sort(lists:filter(fun is_project_beam_file/1, Files)),
            Count = length(Eligible),
            Capped =
                case Count > ?MAX_MODULES of
                    true ->
                        ?LOG_WARNING(
                            "Too many project modules, capping at limit",
                            #{
                                found => Count,
                                limit => ?MAX_MODULES,
                                dir => Dir,
                                domain => [beamtalk, runtime]
                            }
                        ),
                        lists:sublist(Eligible, ?MAX_MODULES);
                    false ->
                        Eligible
                end,
            lists:filtermap(fun beam_file_to_module/1, Capped);
        {error, _} ->
            []
    end.

-doc """
Sort modules by superclass dependency order.

Reads the `beamtalk_class` attribute from each BEAM file to determine
`{ClassName, SuperclassName}`, then topologically sorts so superclasses
are loaded before subclasses.  Modules without the attribute are placed
first (no known dependencies).
""".
-spec sort_modules_by_dependency(file:filename(), [module()]) -> [module()].
sort_modules_by_dependency(_EbinDir, []) ->
    [];
sort_modules_by_dependency(EbinDir, Modules) ->
    {WithClass, WithoutClass} = lists:foldl(
        fun(Mod, {WC, WOC}) ->
            case extract_class_info_from_beam(EbinDir, Mod) of
                {ok, ClassName, Superclass} ->
                    {[{Mod, ClassName, Superclass} | WC], WOC};
                error ->
                    {WC, [Mod | WOC]}
            end
        end,
        {[], []},
        Modules
    ),
    Sorted = topo_sort(lists:reverse(WithClass)),
    lists:reverse(WithoutClass, [Mod || {Mod, _, _} <- Sorted]).

-doc """
Topological sort of class entries by superclass dependency.

Accepts entries in two formats:
- `{Module, ClassName, SuperclassName}` tuples (from BEAM attribute scan)
- Maps with `name`, `module`, `parent` keys (from `.app` class metadata)

Returns entries ordered so that each class's superclass appears before it.
On circular or unresolvable dependencies, logs a warning and appends the
remaining entries as-is.
""".
-spec topo_sort([Entry]) -> [Entry] when
    Entry :: {module(), atom(), atom()} | map().
topo_sort(Entries) ->
    ClassSet = sets:from_list([entry_class(E) || E <- Entries]),
    topo_sort_waves(Entries, ClassSet, sets:new(), []).

-doc """
Extract the `.bt` source file path from a loaded module's attributes.

The compiler embeds `beamtalk_source = ["path/to/file.bt"]` (package-relative,
BT-4940) in every user module. Returns it resolved to an absolute path, or
`undefined` for stdlib modules or older compiled modules.
""".
-spec extract_source_path(module()) -> file:filename_all() | undefined.
extract_source_path(ModuleName) ->
    try
        Attrs = erlang:get_module_info(ModuleName, attributes),
        case proplists:get_value(beamtalk_source, Attrs) of
            [Path] when is_list(Path) ->
                %% The attribute holds UTF-8 bytes, not a native string.
                case beamtalk_reflection:source_file_bytes_from_module(ModuleName) of
                    %% BT-4957: unreadable source root, never a relative path.
                    nil -> undefined;
                    Resolved -> beamtalk_native_text:to_path(Resolved)
                end;
            _ ->
                undefined
        end
    catch
        Class:Reason:Stacktrace ->
            ?LOG_DEBUG(
                "Failed to extract source path from ~p: ~p:~p",
                [ModuleName, Class, Reason],
                #{stacktrace => Stacktrace, domain => [beamtalk, runtime]}
            ),
            undefined
    end.

-doc "Extract class name atoms from a loaded module's `beamtalk_class` attribute.".
-spec extract_class_names(module()) -> [atom()].
extract_class_names(ModuleName) ->
    try
        Attrs = erlang:get_module_info(ModuleName, attributes),
        Classes = proplists:get_value(beamtalk_class, Attrs, []),
        [ClassName || {ClassName, _Superclass} <- Classes]
    catch
        Class:Reason:Stacktrace ->
            ?LOG_DEBUG(
                "Failed to extract class names from ~p: ~p:~p",
                [ModuleName, Class, Reason],
                #{stacktrace => Stacktrace, domain => [beamtalk, runtime]}
            ),
            []
    end.

-doc """
Load the OTP `.app` file from an ebin directory.

Scans the directory for `.app` files and calls `application:load/1` for
each one found.  This makes the application's env (including `{classes, [...]}`
metadata) visible to `application:loaded_applications/0` and
`application:get_env/2`, which `beamtalk_package:all/0` relies on.

Returns `{ok, Errors}` where `Errors` is a list of `{AppName, Reason}`
pairs for any `.app` files that could not be loaded.

Safe to call multiple times — `application:load/1` is idempotent when the
application is already loaded.
""".
-spec load_app_from_ebin(file:filename()) -> {ok, [{atom(), term()}]}.
load_app_from_ebin(EbinDir) ->
    case file:list_dir(EbinDir) of
        {ok, Files} ->
            AppFiles = [F || F <- Files, filename:extension(F) =:= ".app"],
            Errors = lists:filtermap(
                fun(AppFile) ->
                    BaseName = filename:rootname(AppFile),
                    case is_valid_module_name(BaseName) of
                        false -> false;
                        % elp:fixme W0023 intentional atom creation
                        true -> load_single_app(list_to_atom(BaseName))
                    end
                end,
                AppFiles
            ),
            {ok, Errors};
        {error, _} ->
            {ok, []}
    end.

-doc """
Load a single OTP application by name.
Returns false on success, {true, {AppName, Reason}} on failure.
""".
-spec load_single_app(atom()) -> {true, {atom(), term()}} | false.
load_single_app(AppName) ->
    case application:load(AppName) of
        ok ->
            ?LOG_DEBUG(
                "Loaded OTP application metadata: ~p",
                [AppName],
                #{domain => [beamtalk, runtime]}
            ),
            false;
        {error, {already_loaded, _}} ->
            false;
        {error, Reason} ->
            ?LOG_WARNING(
                "Could not load OTP application ~p: ~p",
                [AppName, Reason],
                #{domain => [beamtalk, runtime]}
            ),
            {true, {AppName, Reason}}
    end.

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

%% Whether the load of `Module` registered every class it defines: each has a row that
%% names the module. `false` for a module that defines no class (a protocol-only one).
-spec load_registered(module()) -> boolean().
load_registered(Module) ->
    case extract_class_names(Module) of
        [] ->
            false;
        ClassNames ->
            lists:all(
                fun(Name) -> beamtalk_class_metadata:lookup_module(Name) =:= {ok, Module} end,
                ClassNames
            )
    end.

-doc "Call register_class/0 on a module if it exports one.".
-spec try_register_class(module(), [atom()]) -> ok | {error, term()}.
try_register_class(Module, Domain) ->
    case erlang:function_exported(Module, register_class, 0) of
        true ->
            try
                case Module:register_class() of
                    ok ->
                        ok;
                    Other ->
                        ?LOG_WARNING(
                            "Unexpected return from register_class/0: ~p",
                            [Other],
                            #{module => Module, domain => Domain}
                        ),
                        ok
                end
            catch
                error:undef ->
                    ?LOG_WARNING(
                        "Module ~p missing register_class/0",
                        [Module],
                        #{domain => Domain}
                    ),
                    ok;
                Class:Reason:Stacktrace ->
                    ?LOG_WARNING(
                        "register_class/0 failed for ~p: ~p:~p",
                        [Module, Class, Reason],
                        #{domain => Domain, stacktrace => Stacktrace}
                    ),
                    {error, {Class, Reason}}
            end;
        false ->
            ok
    end.

-doc "Iteratively emit classes whose superclass dependencies are satisfied.".
-spec topo_sort_waves(
    [Entry],
    sets:set(atom()),
    sets:set(atom()),
    [Entry]
) -> [Entry] when
    Entry :: {module(), atom(), atom()} | map().
topo_sort_waves([], _ClassSet, _Emitted, Acc) ->
    lists:reverse(Acc);
topo_sort_waves(Remaining, ClassSet, Emitted, Acc) ->
    {Ready, Deferred} = lists:partition(
        fun(Entry) ->
            Super = entry_parent(Entry),
            (not sets:is_element(Super, ClassSet)) orelse sets:is_element(Super, Emitted)
        end,
        Remaining
    ),
    case Ready of
        [] ->
            ?LOG_WARNING(
                "topo_sort: unresolvable dependencies",
                #{
                    remaining => [entry_class(E) || E <- Deferred],
                    domain => [beamtalk, runtime]
                }
            ),
            lists:reverse(Acc, Deferred);
        _ ->
            NewEmitted = lists:foldl(
                fun(Entry, S) ->
                    sets:add_element(entry_class(Entry), S)
                end,
                Emitted,
                Ready
            ),
            topo_sort_waves(Deferred, ClassSet, NewEmitted, lists:reverse(Ready, Acc))
    end.

-doc "Extract class name from an entry (map or tuple).".
-spec entry_class(map() | {module(), atom(), atom()}) -> atom().
entry_class(#{name := Name}) -> Name;
entry_class({_Mod, Name, _Super}) -> Name.

-doc "Extract parent/superclass from an entry (map or tuple).".
-spec entry_parent(map() | {module(), atom(), atom()}) -> atom().
entry_parent(#{parent := Parent}) -> Parent;
entry_parent({_Mod, _Name, Parent}) -> Parent.

-doc """
Check if a filename is a candidate project beam file (bt@* but not bt@stdlib@*).
Does NOT validate the module name — that is deferred to beam_file_to_module/1 so
invalid names trigger a warning rather than being silently filtered out.
""".
-spec is_project_beam_file(string()) -> boolean().
is_project_beam_file(File) ->
    case filename:extension(File) of
        ".beam" ->
            ModName = filename:rootname(filename:basename(File)),
            is_user_class_module(ModName);
        _ ->
            false
    end.

-doc """
Map a filename to a module atom, or false to skip.
Logs a warning for user-class modules with invalid names (e.g. containing
dots or spaces) so corrupted .beam files are not silently ignored.
""".
-spec beam_file_to_module(string()) -> {true, module()} | false.
beam_file_to_module(File) ->
    case filename:extension(File) of
        ".beam" ->
            ModName = filename:rootname(filename:basename(File)),
            case is_user_class_module(ModName) of
                true ->
                    case is_valid_module_name(ModName) of
                        true ->
                            % elp:fixme W0023 intentional atom creation
                            {true, list_to_atom(ModName)};
                        false ->
                            ?LOG_WARNING(
                                "Skipping module with invalid name",
                                #{filename => File, domain => [beamtalk, runtime]}
                            ),
                            false
                    end;
                false ->
                    false
            end;
        _ ->
            false
    end.

-doc "Returns true if ModName is a user-defined class module.".
-spec is_user_class_module(string()) -> boolean().
is_user_class_module(ModName) ->
    beamtalk_module_name:is_user_class_module(ModName).

-doc "Module-atom wrapper around `is_user_class_module/1`, for `lists:filter/2`.".
-spec is_release_class_module(module()) -> boolean().
is_release_class_module(Module) ->
    beamtalk_module_name:is_user_class_module(Module).

-doc "Validate that a module name contains only valid Beamtalk characters.".
-spec is_valid_module_name(string()) -> boolean().
is_valid_module_name([]) ->
    false;
is_valid_module_name(Name) ->
    lists:all(fun is_valid_module_char/1, Name).

-spec is_valid_module_char(char()) -> boolean().
is_valid_module_char(C) when C >= $a, C =< $z -> true;
is_valid_module_char(C) when C >= $A, C =< $Z -> true;
is_valid_module_char(C) when C >= $0, C =< $9 -> true;
is_valid_module_char($@) -> true;
is_valid_module_char($_) -> true;
is_valid_module_char(_) -> false.

-doc """
Topo-sort loaded class modules by superclass dependency (escript-friendly).

Mirrors `sort_modules_by_dependency/2` but reads the `beamtalk_class` attribute
from the loaded module rather than a `.beam` file in a directory.
Leaves out a module that one of its classes has left (`has_lost_class/2`).
""".
-spec sort_loaded_modules_by_dependency([module()]) -> [module()].
sort_loaded_modules_by_dependency([]) ->
    [];
sort_loaded_modules_by_dependency(Modules) ->
    {WithClass, WithoutClass} = lists:foldl(
        fun(Mod, {WC, WOC}) ->
            case classes_without_loading(Mod) of
                [{ClassName, Superclass} | _] = Classes ->
                    case has_lost_class(Mod, Classes) of
                        true -> {WC, WOC};
                        false -> {[{Mod, ClassName, Superclass} | WC], WOC}
                    end;
                [] ->
                    {WC, [Mod | WOC]}
            end
        end,
        {[], []},
        Modules
    ),
    Sorted = topo_sort(lists:reverse(WithClass)),
    lists:reverse(WithoutClass, [Mod || {Mod, _, _} <- Sorted]).

-doc """
Read a module's `beamtalk_class` attribute: from the loaded code, which may have no
file or an older one, or else from its object code (escript-friendly).

For the object code this uses `code:get_object_code/1` (which resolves through the code path, including
an escript archive) + `beam_lib`, rather than `Module:module_info/1`. A `bt@`
class module has an `on_load` (its `register_class/0`); querying it via
`module_info` before activation would force an early load mid-`on_load`, so we
read the BEAM binary directly here and let `activate_module/2` do the real load.
""".
-spec classes_without_loading(module()) -> [{atom(), atom()}].
classes_without_loading(Module) ->
    try erlang:get_module_info(Module, attributes) of
        Attrs -> proplists:get_value(beamtalk_class, Attrs, [])
    catch
        error:badarg -> classes_in_object_code(Module)
    end.

-spec classes_in_object_code(module()) -> [{atom(), atom()}].
classes_in_object_code(Module) ->
    case code:get_object_code(Module) of
        {Module, Beam, _Filename} ->
            case beam_lib:chunks(Beam, [attributes]) of
                {ok, {_, [{attributes, Attrs}]}} ->
                    proplists:get_value(beamtalk_class, Attrs, []);
                _ ->
                    []
            end;
        error ->
            []
    end.

-spec has_lost_class(module(), [{atom(), atom()}]) -> boolean().
has_lost_class(Module, Classes) ->
    lists:any(
        fun({Name, _Superclass}) -> beamtalk_superclass_module:has_left(Name, Module) end, Classes
    ).

-doc "Extract class name and superclass from a BEAM file's attributes.".
-spec extract_class_info_from_beam(file:filename(), module()) -> {ok, atom(), atom()} | error.
extract_class_info_from_beam(EbinDir, ModuleName) ->
    BeamFile = filename:join(EbinDir, atom_to_list(ModuleName) ++ ".beam"),
    case beam_lib:chunks(BeamFile, [attributes]) of
        {ok, {_, [{attributes, Attrs}]}} ->
            case proplists:get_value(beamtalk_class, Attrs) of
                [{ClassName, Superclass}] ->
                    {ok, ClassName, Superclass};
                [{ClassName, Superclass} | _] ->
                    {ok, ClassName, Superclass};
                _ ->
                    error
            end;
        _ ->
            error
    end.

-doc """
Read a module's exports without depending on `Module:module_info/1`.

Beamtalk compiles from Core Erlang (`from_core`), which skips the `v3_core`
pass that adds `module_info/0,1` to Erlang sources. Codegen has emitted the
functions itself since BT-4067, but a `bt@...` module compiled before that
has no `module_info/1`, and `Module:module_info(exports)` raises `undef` for
one.

Tries `erlang:get_module_info/2` first — a BIF that reads the VM's
already-loaded code table directly, independent of whether the module itself
exports `module_info/1`. This is the primary path (not merely a fast path)
because it is the only one of the two that works for a module loaded via
`code:load_binary/3` with a `Filename` that isn't a real path on the code
path — e.g. every REPL/System-Browser-defined class (`beamtalk_repl_loader`
loads each edited class straight from its compiled `Binary`, never writing
it to disk first) — and because it reads the binary actually resident in the
VM rather than whatever currently sits at that path on disk, so a hot-reloaded
class can't return stale exports the way a disk re-read could.

Falls back to `code:get_object_code/1` + `beam_lib:chunks/2` — reading the
compiled Exports chunk straight from a `.beam` file on the code path — only
when the module isn't loaded yet (`get_module_info/2` raises `badarg` for
that case), the same pattern `classes_without_loading/1` above uses to
read the `beamtalk_class` attribute without forcing a load. Returns `[]` when
neither path resolves the module (not loaded and not on the code path,
or the Exports chunk can't be read), so callers get an honest "no exports
found" rather than a crash.

Used by `beamtalk_repl_ops_browse` (native-delegate callers), so the
read-exports-safely rule has one implementation.
""".
-spec safe_module_exports(module()) -> [{atom(), arity()}].
safe_module_exports(Module) ->
    try erlang:get_module_info(Module, exports) of
        Exports -> Exports
    catch
        error:badarg -> safe_module_exports_from_object_code(Module)
    end.

%% @private Fallback for a module that is on the code path but not (yet)
%% loaded — `erlang:get_module_info/2` only reads already-loaded code.
-spec safe_module_exports_from_object_code(module()) -> [{atom(), arity()}].
safe_module_exports_from_object_code(Module) ->
    case code:get_object_code(Module) of
        {Module, Beam, _Filename} ->
            case beam_lib:chunks(Beam, [exports]) of
                {ok, {Module, [{exports, Exports}]}} -> Exports;
                _ -> []
            end;
        _ ->
            []
    end.
