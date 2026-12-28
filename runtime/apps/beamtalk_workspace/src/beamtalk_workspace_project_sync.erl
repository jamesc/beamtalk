%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_project_sync).

%%% **DDD Context:** Workspace Context

-moduledoc """
Incremental project sync and demand-driven native recompilation for a running
workspace: scan a project for `.bt` / `.erl` files, classify them as
changed/unchanged/deleted by mtime, compile changed files in superclass-first
order, compile native `.erl` files (and regenerate their class headers), and
validate the on-disk build stamp (ADR 0098) so a toolchain change forces a full
recompile.


This module holds the build/sync logic only. The REPL protocol op handlers
(`load-project`, `load-source`, `save-section`, `save-native-source`) stay in
`beamtalk_repl_ops_load`, which calls into here; `sync_project/2` is also
the entry point for `Workspace` primitives.


Extracted from beamtalk_repl_ops_load (BT-4706).

""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-include_lib("kernel/include/logger.hrl").

%% Shared sync logic callable from both protocol handler and primitives.
-export([sync_project/2]).

%% Used by the native-source authoring path and the `load-source` op in
%% beamtalk_repl_ops_load (previously TEST-only exports of the same module).
-export([
    collect_load_warnings/1,
    sync_errors/1,
    resolve_package_name/2
]).

%% Export internals for white-box testing of load-project helpers.
-ifdef(TEST).

-export([
    sort_bt_files_by_deps/1,
    structured_file_errors/2,
    format_collision_warning/3,
    classify_files_by_change/2,
    filter_mtimes_under_project/3,
    %% White-box coverage for the pure load-result-shape helpers
    %% behind sync_project/2 and handle_term/4's `load-source` clause.
    build_incremental_summary/6
]).

-endif.

%%% ============================================================================
%%% sync_project/2 — shared incremental sync logic
%%% ============================================================================

-doc """
Perform an incremental project sync.

Scans the project at `Path` for `.bt` and `.erl` files, classifies them
as changed/unchanged/deleted by mtime, compiles changed files in dependency
order, and returns a result map with summary statistics.

`Options` is a map with optional keys:
  - `include_tests` (boolean, default false) — include test/ directory
  - `force` (boolean, default false) — recompile all files regardless of mtime
  - `session_pid` (pid() | undefined) — REPL session for module tracking
  - `package_name` (binary()) — the project's package name, as supplied by the
    caller (the `load-project` request's optional `package_name` field). When
    absent it falls back to the `root_package` runtime fact if `Path` is the
    launcher's project root (see `resolve_package_name/2`).

Returns `{ok, ResultMap}` where ResultMap contains:
  - `classes` — list of loaded class name binaries
  - `errors` — list of structured error maps
  - `summary` — human-readable summary binary
  - `changed_count` — number of files reloaded
  - `unchanged_count` — number of unchanged files
  - `deleted_count` — number of deleted files
  - `total_files` — total file count including deleted

  - `dependencies` — names of the dependencies whose changed code was loaded

Changed dependencies are built and loaded before anything of the project
(`beamtalk_workspace_dependency_sync`, BT-6888); all project files are then
compiled again.

Returns `{error, #beamtalk_error{}}` if no beamtalk.toml found, if the project or
a dependency needs a newer Beamtalk (`min-beamtalk`, BT-6837), or if a changed
dependency could not be built or loaded. Nothing was loaded then.
""".
-spec sync_project(string(), map()) ->
    {ok, map()} | {error, #beamtalk_error{}}.
sync_project(Path, Options) ->
    IncludeTests = maps:get(include_tests, Options, false),
    Force = maps:get(force, Options, false),
    SessionPid = maps:get(session_pid, Options, undefined),
    AbsPath = beamtalk_repl_paths:project_file(Path),
    PackageName = resolve_package_name(AbsPath, maps:get(package_name, Options, undefined)),
    ManifestPath = filename:join(AbsPath, "beamtalk.toml"),
    case filelib:is_file(ManifestPath) of
        false ->
            {error,
                beamtalk_repl_errors:make(
                    file_not_found,
                    'Workspace',
                    iolist_to_binary([
                        "No beamtalk.toml found in: ", beamtalk_native_text:from_native(AbsPath)
                    ]),
                    <<"Provide a directory path containing beamtalk.toml">>
                )};
        true ->
            %% One sync at a time, from the check for changed dependencies to the
            %% last load: two would mix the code of two states of the project.
            Result = beamtalk_fifo_lock:with_lock_or_raise(
                ?MODULE,
                infinity,
                {'Workspace', sync},
                fun() ->
                    case check_min_beamtalk(AbsPath) of
                        {ok, ToolchainWarnings} ->
                            add_warnings(
                                ToolchainWarnings,
                                do_sync_project(
                                    AbsPath, IncludeTests, Force, SessionPid, PackageName
                                )
                            );
                        {error, _} = Unsupported ->
                            Unsupported
                    end
                end
            ),
            %% BT-6625: a node started outside a project learns its root from
            %% the first project it loads, so `:help <ProjectAlias>` finds the
            %% project's aliases. Every caller (the `load-project` op, the
            %% `Workspace` primitives) goes through here.
            case Result of
                {ok, _} ->
                    ok = beamtalk_workspace_meta:set_project_root_if_not_project(
                        beamtalk_native_text:from_native(AbsPath)
                    );
                _ ->
                    ok
            end,
            Result
    end.

%% Whether this toolchain is new enough for the project and its dependencies
%% (BT-6837). The compiler port reads the manifests (no TOML parsing in Erlang)
%% and writes the message, the one `beamtalk build` gives. Runs before anything
%% is loaded. A port that cannot answer is not a reason to refuse the load: the
%% compiles that follow report it.
-spec check_min_beamtalk(string()) -> {ok, [binary()]} | {error, #beamtalk_error{}}.
check_min_beamtalk(AbsPath) ->
    case beamtalk_compiler:check_min_beamtalk(beamtalk_native_text:from_native(AbsPath)) of
        supported ->
            {ok, []};
        {allowed, Message} ->
            ?LOG_WARNING("~ts", [Message], #{domain => [beamtalk, runtime]}),
            {ok, [Message]};
        {refused, Message} ->
            {error,
                beamtalk_repl_errors:make(
                    unsupported_toolchain,
                    'Workspace',
                    Message,
                    <<
                        "`beamtalk doctor` also names the newest package versions that support "
                        "this Beamtalk. After changing beamtalk.toml, run `beamtalk build`. The "
                        "variable is read when the workspace starts"
                    >>
                )};
        {error, Reason, Detail} ->
            ?LOG_DEBUG(
                "min-beamtalk not checked: ~p ~ts",
                [Reason, Detail],
                #{domain => [beamtalk, runtime]}
            ),
            {ok, []}
    end.

-spec add_warnings([binary()], {ok, map()} | {error, #beamtalk_error{}}) ->
    {ok, map()} | {error, #beamtalk_error{}}.
add_warnings(New, {ok, #{warnings := Warnings} = Result}) ->
    {ok, Result#{warnings := New ++ Warnings}};
add_warnings(_New, {error, _} = Error) ->
    Error.

-doc "Core sync logic, called after validating beamtalk.toml exists.".
-spec do_sync_project(string(), boolean(), boolean(), pid() | undefined, binary() | undefined) ->
    {ok, map()} | {error, #beamtalk_error{}}.
do_sync_project(AbsPath, IncludeTests, Force0, SessionPid, PackageName) ->
    %% ADR 0098 Phase 4: provenance gate, evaluated BEFORE any module is loaded so
    %% a failure leaves the code server in its pre-attach state (no partial loads
    %% to roll back, per ADR §4).
    %%
    %% Project scope: a stamp produced by a different toolchain forces a full
    %% in-memory recompile from source (generalizing the header-content
    %% force-rebuild). Dependency scope: a dependency whose sources changed is
    %% built first; one that still carries another toolchain's stamp cannot
    %% self-heal here — per ADR §4 we FAIL the attach with a directed message
    %% rather than activating stale dep `.beam`, which would re-open the
    %% beamtalk-http mojibake/stale-doc failure mode.
    maybe
        {ok, State, Notes} ?= beamtalk_workspace_dependency_sync:build_if_changed(AbsPath),
        [] ?= beamtalk_workspace_build_provenance:collect_stale_dep_provenance(AbsPath),
        ProvenanceStale = beamtalk_workspace_build_provenance:project_provenance_stale(AbsPath),
        %% One wait for processes in old code, whatever this load loads (BT-6801).
        LoadWait = beamtalk_repl_loader_support:new_load_wait(),
        try
            maybe
                ok = beamtalk_workspace_meta:sync_started(AbsPath),
                {ok, Loaded} ?=
                    beamtalk_workspace_dependency_sync:load_changed(
                        AbsPath, State, LoadWait
                    ),
                Result = do_sync_project_clean(
                    AbsPath,
                    IncludeTests,
                    Force0 orelse ProvenanceStale,
                    SessionPid,
                    PackageName,
                    LoadWait,
                    Loaded
                ),
                add_warnings([<<"Dependency versions: ", N/binary>> || N <- Notes], Result)
            end
        after
            beamtalk_repl_loader_support:end_load_wait(LoadWait)
        end
    else
        {error, _} = Error -> Error;
        StaleDeps -> beamtalk_workspace_build_provenance:fail_stale_dep_attach(StaleDeps)
    end.

-spec do_sync_project_clean(
    string(),
    boolean(),
    boolean(),
    pid() | undefined,
    binary() | undefined,
    beamtalk_repl_loader_support:load_wait(),
    beamtalk_workspace_dependency_sync:loaded()
) -> {ok, map()}.
do_sync_project_clean(
    AbsPath, IncludeTests, Force, SessionPid, PackageName, LoadWait, LoadedDependencies
) ->
    #{
        reloaded := ReloadedDeps,
        recompile := RecompileAll,
        errors := DepErrors,
        warnings := DepWarnings
    } = LoadedDependencies,
    %% Load the workspace project's own .app metadata so that
    %% beamtalk_package:all/0 and Workspace dependencies can discover it.
    ProjectEbin = filename:join([AbsPath, "_build", "dev", "ebin"]),
    case filelib:is_dir(ProjectEbin) of
        true ->
            _ = code:add_pathz(ProjectEbin),
            case beamtalk_module_activation:load_app_from_ebin(ProjectEbin) of
                {ok, []} ->
                    ok;
                {ok, AppErrors} ->
                    ?LOG_WARNING(
                        "Failed to load project .app metadata: ~p",
                        [AppErrors],
                        #{domain => [beamtalk, runtime]}
                    )
            end;
        false ->
            ok
    end,
    %% The one look at the project's files: what follows takes their times from here.
    #{files := SrcFound, left_out := SrcLeftOut} =
        beamtalk_workspace_project_files:scan(filename:join(AbsPath, "src"), ".bt"),
    #{files := TestFound, left_out := TestLeftOut} =
        case IncludeTests of
            true -> beamtalk_workspace_project_files:scan(filename:join(AbsPath, "test"), ".bt");
            false -> #{files => [], left_out => []}
        end,
    BtFound = SrcFound ++ TestFound,
    AllBtFiles = found_paths(BtFound),
    NativeDir = filename:join(AbsPath, "native"),
    %% On the test-load path (include_tests=true), also discover
    %% native/test/ helper modules (e.g. a test server that a `.bt` test drives
    %% via `(Erlang <helper>) <msg>`). Under normal load-project they stay
    %% skipped — they are EUnit helpers, not runtime modules — mirroring how the
    %% `beamtalk test` CLI compiles native/test/ into _build/dev/native_test/ebin/.
    #{files := NativeFound, left_out := NativeLeftOut} =
        beamtalk_workspace_project_files:scan(NativeDir, ".erl"),
    ErlFound = beamtalk_workspace_project_files:erl_modules(NativeDir, NativeFound, IncludeTests),
    AllErlFiles = found_paths(ErlFound),
    AllFiles = AllErlFiles ++ AllBtFiles,
    LeftOut = [
        <<"Not loaded: ", (beamtalk_native_text:shown_path(File))/binary,
            " is not valid UTF-8. File and folder names must be valid UTF-8: rename it.">>
     || File <- lists:sort(SrcLeftOut ++ TestLeftOut ++ NativeLeftOut)
    ],
    PreviousMtimes =
        case beamtalk_workspace_meta:get_file_mtimes() of
            {ok, Mtimes} -> Mtimes;
            {error, _} -> #{}
        end,
    %% Scope previous-mtime tracking to the project being synced.
    %% The workspace meta table accumulates mtimes for every project ever
    %% loaded into this workspace, so unfiltered classification would treat
    %% every other project's files as "deleted" and unload their classes.
    %% Only files whose path lies under AbsPath belong to this project sync.
    ProjectMtimes = filter_mtimes_under_project(PreviousMtimes, AbsPath, BtFound ++ NativeFound),
    %% When include_tests=false, also drop previously-tracked test
    %% files from the baseline. Otherwise an `Op::Load` (which defaults to
    %% include_tests=false) classifies the test files loaded by an earlier
    %% `:test`/include_tests=true sync as "deleted" and unregisters them.
    TestDirPrefix = filename:join(AbsPath, "test") ++ "/",
    BaselineMtimes =
        case IncludeTests of
            true ->
                ProjectMtimes;
            false ->
                maps:filter(
                    fun
                        (P, _M) when is_list(P) ->
                            not lists:prefix(TestDirPrefix, P);
                        (_NonString, _M) ->
                            false
                    end,
                    ProjectMtimes
                )
        end,
    PrevErlMtimes =
        maps:filter(
            fun(P, _Mtime) -> filename:extension(P) =:= ".erl" end,
            BaselineMtimes
        ),
    PrevBtMtimes =
        maps:filter(
            fun(P, _Mtime) -> filename:extension(P) =:= ".bt" end,
            BaselineMtimes
        ),
    %% Before the files are compared: what is written to one later has another time.
    Settled = settled_stamps(ProjectMtimes),
    {ChangedErl, UnchangedErl, DeletedErl} =
        case Force of
            true -> {AllErlFiles, [], deleted_files(AllErlFiles, PrevErlMtimes)};
            false -> classify_files_by_change(ErlFound, PrevErlMtimes)
        end,
    {ChangedBt, UnchangedBt, DeletedBt} =
        case Force of
            true -> {AllBtFiles, [], deleted_files(AllBtFiles, PrevBtMtimes)};
            false -> classify_files_by_change(BtFound, PrevBtMtimes)
        end,
    ok = record_file_mtimes_from_snapshot([
        {P, Stamp}
     || P <- UnchangedErl ++ UnchangedBt, #{P := Stamp} <- [Settled]
    ]),
    %% Before a deleted or changed file takes its protocols along.
    Tracked =
        case ChangedBt =:= [] andalso DeletedBt =:= [] andalso not RecompileAll of
            true -> #{};
            false -> tracked_protocols()
        end,
    DeletedBtCount = handle_deleted_files(DeletedBt),
    %% One that was loaded again by hand is settled.
    {LoadedAgain, RemovedProtocols} = lists:partition(
        fun({Name, _File}) -> beamtalk_repl_loader_protocol:is_protocol_name(Name) end,
        beamtalk_workspace_meta:removed_protocols()
    ),
    ok = beamtalk_workspace_meta:forget_removed_protocols(LoadedAgain),
    ChangedInfos = [bt_file_info(P, Tracked) || P <- ChangedBt],
    Protocols = lists:usort(
        [N || #{defined := Defined} <- ChangedInfos, {protocol, N} <- Defined] ++
            [N || P <- DeletedBt, N <- maps:get(P, Tracked, [])] ++
            %% A dependency's, and those of a sync that was stopped.
            beamtalk_workspace_meta:changed_protocols(AbsPath)
    ),
    %% A changed dependency can change what the compiler makes of a file that did
    %% not (the methods of a protocol it uses, a superclass's fields). So can a changed
    %% protocol.
    Pending = beamtalk_workspace_meta:stale_uses(),
    {FileUses, OtherUses} = protocol_uses(Protocols, Pending, AllBtFiles, PackageName),
    Recompiled =
        case RecompileAll of
            false -> [P || P <- UnchangedBt, is_map_key(P, FileUses)];
            true -> UnchangedBt
        end,
    %% Not for a forced load, which takes every file from disk.
    PutOff = [P || not Force, P <- put_off(ChangedBt, PrevBtMtimes)],
    LiveSources = unsaved_sources(Recompiled ++ PutOff),
    lists:foreach(
        fun(P) ->
            ?LOG_INFO(
                "sync-project: native .erl file deleted: ~ts",
                [P],
                #{domain => [beamtalk, runtime]}
            ),
            %% Unload the native module from the VM before removing the mtime.
            % elp:fixme W0023 intentional atom creation
            ModName = list_to_atom(filename:basename(P, ".erl")),
            ok = beamtalk_workspace_module_removal:remove_native(ModName),
            beamtalk_workspace_meta:remove_file_mtime(P)
        end,
        DeletedErl
    ),
    DeletedCount = DeletedBtCount + length(DeletedErl),
    %% Before compiling any native .erl, regenerate the
    %% beamtalk_classes.hrl header from the live class→module index so native
    %% modules that `-include("beamtalk_classes.hrl")` build against the current
    %% class set. A stale header (or a stale .beam compiled against one) causes a
    %% `spec for undefined function …` cascade that fails the test-load even when
    %% the package's `beamtalk test` CLI is green. The CLI regenerates this header
    %% on every build (build.rs generate_class_header/2); the workspace
    %% incremental path must do the same to stay in sync.
    %% Without a native module nothing includes the header, and saving one writes it.
    HeaderChanged =
        NativeFound =/= [] andalso
            beamtalk_workspace_native_build:regenerate_native_class_header(
                AbsPath, PackageName, SrcFound
            ),
    %% Decide which native .erl to (re)compile. The mtime check only
    %% catches .erl edits; it misses the case where the *header* changed (a class
    %% added/moved/renamed) while the .erl is byte-identical — the already-loaded
    %% .beam would stay compiled against the old macro values (stale cascade,
    %% symptom 2). So when the header content changed, recompile every native
    %% file, not just the mtime-changed ones. On the test-load path we also force
    %% a full native rebuild unconditionally so the runner always loads native
    %% modules fresh, exactly as the `beamtalk test` CLI does from a clean build.
    NativeToCompile =
        case IncludeTests orelse HeaderChanged orelse RecompileAll of
            true -> AllErlFiles;
            false -> ChangedErl
        end,
    ErlPreLoadMtimes = snapshot_file_mtimes(NativeToCompile),
    {NativeErrors, _NativeCompiledCount} =
        beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
            beamtalk_workspace_native_build:compile_native_erl_files(NativeToCompile, AbsPath)
        end),
    %% Only record mtimes for .erl files that compiled successfully (no error entry).
    ErlErrorPaths = sets:from_list([
        beamtalk_native_text:to_native(maps:get(<<"path">>, E))
     || E <- NativeErrors
    ]),
    SuccessfulErlMtimes = [
        {P, M}
     || {P, M} <- ErlPreLoadMtimes,
        not sets:is_element(P, ErlErrorPaths)
    ],
    record_file_mtimes_from_snapshot(SuccessfulErlMtimes),
    BatchInfos = ChangedInfos ++ [bt_file_info(P, Tracked) || P <- Recompiled],
    SortedChanged = sort_bt_infos(BatchInfos),
    PreLoadMtimes = snapshot_file_mtimes(SortedChanged),
    %% Loads in a session answer their warnings, those in this process queue them.
    {
        {
            {AllClasses, FileErrors, SessionWarnings},
            {OtherErrors, OtherStale},
            {SubclassErrors, SubclassWarnings}
        },
        QueuedWarnings
    } =
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            Loaded =
                case SessionPid of
                    undefined ->
                        {Cs, Es} = load_files_stateless(SortedChanged, LiveSources, LoadWait),
                        {Cs, Es, []};
                    _ ->
                        load_files_sequential(SortedChanged, LiveSources, SessionPid, LoadWait)
                end,
            Others = reload_other_users(OtherUses, LoadWait),
            {Loaded, Others, recompile_subclasses(LoadWait)}
        end),
    %% Each class that uses a protocol gives the warnings of the protocol's methods again.
    LoadWarnings = lists:uniq(SessionWarnings ++ QueuedWarnings ++ SubclassWarnings),
    BtErrors =
        name_stale_uses(
            name_old_versions(FileErrors, BatchInfos, LiveSources), FileUses
        ) ++ OtherErrors ++ SubclassErrors,
    %% Only record mtimes for .bt files that compiled successfully (no error entry).
    BtErrorPaths = sets:from_list([
        beamtalk_native_text:to_native(maps:get(<<"path">>, E))
     || E <- FileErrors
    ]),
    FileStale = [
        Use
     || {File, Uses} <- maps:to_list(FileUses), sets:is_element(File, BtErrorPaths), Use <- Uses
    ],
    %% Those of another project's sync stay.
    StillStale =
        lists:usort(
            (Pending -- (lists:append(maps:values(FileUses)) ++ OtherUses)) ++
                FileStale ++ OtherStale
        ),
    SuccessfulBtMtimes = [
        {P, M}
     || {P, M} <- PreLoadMtimes,
        not sets:is_element(P, BtErrorPaths)
    ],
    record_file_mtimes_from_snapshot(SuccessfulBtMtimes),
    BroughtBack = removed_protocols_loaded(
        RemovedProtocols, DeletedBt ++ [P || {P, _} <- SuccessfulBtMtimes]
    ),
    %% A file that failed is still to be loaded: the next sync tries it again, though
    %% it may not have changed (a dependency did, or the load was forced). So is a
    %% loaded test file, which only a sync with tests compiles.
    Failed = sets:to_list(sets:union(ErlErrorPaths, BtErrorPaths)),
    ToLoadWithTests = [
        P
     || RecompileAll,
        P <- maps:keys(ProjectMtimes),
        not is_map_key(P, BaselineMtimes)
    ],
    %% A new file is tried again without this, and must not count as loaded: when a
    %% native one goes, the module of its name would be removed, which can be another's.
    ok = load_again_next_time(Failed ++ ToLoadWithTests, ProjectMtimes),
    ok = beamtalk_workspace_meta:sync_finished(AbsPath, StillStale),
    RecompileAll andalso beamtalk_workspace_dependency_sync:project_compiled(AbsPath),
    Errors = lists:reverse(NativeErrors, BtErrors),
    %% BT-3662: `beamtalk build` is the only writer of the `.app` class list, so
    %% classes loaded here (or defined in the REPL) would stay invisible to
    %% `Package classes` until the next build. Refresh the loaded `.app`'s
    %% `classes` env from the live registry — the in-memory equivalent of
    %% regenerating it.
    ok = refresh_package_classes(PackageName),
    ClassNames =
        [
            case maps:get(name, C, "") of
                N when is_binary(N) -> N;
                N -> list_to_binary(N)
            end
         || C <- AllClasses
        ],
    %% Drain class collision warnings so cross-project class
    %% redefinitions produce a clear diagnostic instead of silent eviction.
    CollisionWarnings = collect_load_warnings(AllClasses),
    TotalFiles = length(AllFiles) + DeletedCount,
    ChangedCount = length(SortedChanged) + length(ChangedErl),
    UnchangedCount = length(UnchangedBt) - length(Recompiled) + length(UnchangedErl),
    %% BT-6528: a file that failed to compile was not reloaded. Count distinct
    %% failing paths (one file can carry several diagnostics).
    FailedCount = sets:size(sets:union(ErlErrorPaths, BtErrorPaths)),
    %% Native files can be recompiled although unchanged (test load, header
    %% change), so the reloaded count is taken over what was attempted.
    AttemptedCount = length(SortedChanged) + length(NativeToCompile),
    DepErrorMsgs = [format_dep_error(Mod, Reason) || {Mod, Reason} <- DepErrors],
    {ok, #{
        classes => ClassNames,
        errors => Errors,
        dep_errors => DepErrorMsgs,
        warnings => LeftOut ++ DepWarnings ++ CollisionWarnings ++ BroughtBack ++ LoadWarnings,
        dependencies => ReloadedDeps,
        summary => build_incremental_summary(
            AttemptedCount, TotalFiles, UnchangedCount, DeletedCount, FailedCount, ReloadedDeps
        ),
        changed_count => ChangedCount,
        failed_count => FailedCount,
        unchanged_count => UnchangedCount,
        deleted_count => DeletedCount,
        total_files => TotalFiles
    }}.

-doc """
Format a dependency activation error as a structured error map.
Matches the `#{<<"path">> => ..., <<"kind">> => ..., <<"message">> => ...}`
format used by native Erlang and Beamtalk compilation errors.
""".
-spec format_dep_error(module(), term()) -> map().
format_dep_error(Mod, Reason) ->
    #{
        <<"path">> => atom_to_binary(Mod, utf8),
        <<"kind">> => <<"dep_activation_error">>,
        <<"message">> => beamtalk_error:format_text(
            "Failed to activate dependency module ~tp: ~tp", [Mod, Reason]
        )
    }.

-doc """
The package name to use for `ProjectRoot`'s source class index.

Resolution order (no `beamtalk.toml` parsing in Erlang; Rust owns the manifest):

  1. `Requested`, when the caller supplied one (the `load-project` request's
     `package_name` field, or the `package_name` sync option).
  2. The `root_package` runtime fact recorded by the launcher
     (`beamtalk_package:root_package_name/0`), when `ProjectRoot` is the
     launcher's project root (or the workspace does not know its project path).
  3. `undefined` - the source index is then empty and the class header relies on
     the live registry alone.
""".
-spec resolve_package_name(string(), binary() | undefined) -> binary() | undefined.
resolve_package_name(_ProjectRoot, Requested) when is_binary(Requested), Requested =/= <<>> ->
    Requested;
resolve_package_name(ProjectRoot, _Requested) ->
    case beamtalk_package:root_package_name() of
        undefined ->
            undefined;
        RootName ->
            case launcher_project_path() of
                undefined ->
                    RootName;
                LauncherRoot ->
                    case beamtalk_workspace_file:same_dir(LauncherRoot, ProjectRoot) of
                        true -> RootName;
                        false -> undefined
                    end
            end
    end.

-doc "Refresh the root package's loaded `.app` class list (BT-3662).".
-spec refresh_package_classes(binary() | undefined) -> ok.
refresh_package_classes(undefined) ->
    ok;
refresh_package_classes(PackageName) ->
    _ = beamtalk_package:refresh_app_classes(PackageName),
    ok.

-spec launcher_project_path() -> string() | undefined.
launcher_project_path() ->
    case beamtalk_workspace_meta:get_metadata() of
        {ok, #{project_path := P}} when is_binary(P) -> beamtalk_native_text:to_native(P);
        _ -> undefined
    end.

-type definition() :: binary() | {protocol, binary()}.
%% The compile options of one load.
-type project_batch() :: #{
    project_batch := binary(),
    batch_failed := [binary()],
    load_wait := beamtalk_repl_loader_support:load_wait(),
    compiled_ahead := beamtalk_workspace_compile_ahead:ahead(),
    users_later := true,
    report_warnings := true
}.
-type bt_file_info() :: #{path := string(), defined := [definition()], needs := [definition()]}.

%% What the file defines and what it needs from other files. A protocol that it had when
%% it was last loaded (`Tracked`) goes when it is loaded, so that is before its users too.
-spec bt_file_info(string(), #{string() => [binary()]}) -> bt_file_info().
bt_file_info(Path, Tracked) ->
    {Classes, Declared} =
        case beamtalk_workspace_project_files:scan_bt_file(Path) of
            {ok, #{classes := Cs, protocols := Ps}} -> {Cs, Ps};
            error -> {[], []}
        end,
    Defined =
        [Name || #{name := Name} <- Classes] ++
            [{protocol, Name} || Name <- lists:usort(Declared ++ maps:get(Path, Tracked, []))],
    Needs =
        [Superclass || #{superclass := Superclass} <- Classes] ++
            [{protocol, Name} || #{uses := Uses} <- Classes, Name <- Uses],
    #{path => Path, defined => Defined, needs => lists:usort(Needs) -- Defined}.

-ifdef(TEST).
-spec sort_bt_files_by_deps([string()]) -> [string()].
sort_bt_files_by_deps(Files) ->
    sort_bt_infos([bt_file_info(Path, #{}) || Path <- Files]).
-endif.

-doc """
Sort .bt files in topological dependency order: a superclass before its subclasses, and a
protocol before the classes that use it.
A file declaring several classes is ordered after every other project file
that defines a superclass of any of its classes; a superclass declared in the
same file never counts as a dependency. A superclass that is loaded and in none of these
files stands for the nearest class above it that is in one: it decides too how the class is
compiled. Files with no superclass here come first, and independent files keep their
original order.
""".
-spec sort_bt_infos([bt_file_info()]) -> [string()].
sort_bt_infos(Infos) ->
    %% A file can have the old name of a renamed class, and a loaded class has the new one.
    Current = [Info#{defined := lists:map(fun now_named/1, D)} || #{defined := D} = Info <- Infos],
    Here = sets:from_list([D || #{defined := Defined} <- Current, D <- Defined]),
    Sortable = [
        Info#{needs := lists:usort([nearest_in(now_named(N), Here) || N <- Needs]) -- Defined}
     || #{defined := Defined, needs := Needs} = Info <- Current
    ],
    topo_sort_loop(Sortable, Here, sets:new(), []).

-spec now_named(definition()) -> definition().
now_named(Name) when is_binary(Name) ->
    maybe
        {ok, Held} ?= beamtalk_text:to_existing_atom(Name),
        {ok, Current} ?= beamtalk_class_registry:current_name(Held),
        atom_to_binary(Current)
    else
        _ -> Name
    end;
now_named(Protocol) ->
    Protocol.

%% `Need`, or for a class that is in none of the files the nearest one above it that is.
-spec nearest_in(definition(), sets:set(definition())) -> definition().
nearest_in(Need, Here) when is_binary(Need) ->
    Step = fun(Name, _Depth) ->
        maybe
            false ?= sets:is_element(Name, Here),
            {ok, Class} ?= beamtalk_text:to_existing_atom(Name),
            {ok, Super} ?= beamtalk_class_metadata:lookup_superclass(Class),
            true ?= Super =/= none,
            {next, atom_to_binary(Super)}
        else
            _ -> {found, Name}
        end
    end,
    case beamtalk_hierarchy:walk_or_warn(Need, Step, "sort_bt_infos", #{}) of
        {found, Name} -> Name;
        {cycle, _} -> Need
    end;
nearest_in(Protocol, _Here) ->
    Protocol.

%% The protocols that each file had when it was last loaded.
-spec tracked_protocols() -> #{string() => [binary()]}.
tracked_protocols() ->
    maps:map(fun(_File, Sources) -> [N || #{name := N} <- Sources] end, protocols_by_file()).

-spec protocols_by_file() -> #{string() => [beamtalk_workspace_meta:protocol_source()]}.
protocols_by_file() ->
    maps:groups_from_list(
        fun({File, _}) -> File end,
        fun({_, Source}) -> Source end,
        beamtalk_repl_loader_protocol:sources_with_files()
    ).

%% The user removed these in the workspace before. What the sync made of their files, `Done`,
%% settles it: one that its file still declares is back, which the answer says (BT-7011).
-spec removed_protocols_loaded([beamtalk_workspace_meta:removed_protocol()], [string()]) ->
    [binary()].
removed_protocols_loaded(Removed, Done) ->
    Settled = [R || {_, File} = R <- Removed, lists:member(File, Done)],
    ok = beamtalk_workspace_meta:forget_removed_protocols(Settled),
    [
        iolist_to_binary([
            Name,
            <<" was removed in the workspace, but is loaded again: ">>,
            beamtalk_native_text:from_native(File),
            <<" still declares it. To remove it for good, delete it from that file.">>
        ])
     || {Name, File} <- Settled, beamtalk_repl_loader_protocol:is_protocol_name(Name)
    ].

-type stale_uses() :: #{string() => [beamtalk_workspace_meta:stale_use()]}.

%% The loaded classes that use one of these protocols, or that could not be compiled for
%% one before (`Pending`) and still are what they were: by the project's file that they
%% are in, and the classes that are in none of them (defined at the prompt, in a test
%% file that this sync leaves alone). A class of another package has a protocol of that
%% name from its own package or its dependencies, not this one.
-spec protocol_uses([binary()], [Use], [string()], binary() | undefined) ->
    {stale_uses(), [Use]}
when
    Use :: beamtalk_workspace_meta:stale_use().
protocol_uses(Protocols, Pending, Files, PackageName) ->
    StillPending = [
        Use
     || Use <- beamtalk_repl_loader_protocol:uses_of(lists:usort([P || {_, P} <- Pending])),
        lists:member(Use, Pending)
    ],
    Located = [
        {class_file(Class), Use}
     || {Class, _} = Use <- lists:usort(
            beamtalk_repl_loader_protocol:uses_of(Protocols) ++ StillPending
        )
    ],
    {InFiles, Others} = lists:partition(fun({File, _}) -> lists:member(File, Files) end, Located),
    {
        maps:groups_from_list(
            fun({File, _}) -> File end, fun({_, Use}) -> Use end, InFiles
        ),
        [
            Use
         || {_, {Class, _} = Use} <- Others,
            {ok, Module} <- [
                beamtalk_repl_loader_changelog_entries:class_module(atom_to_binary(Class))
            ],
            lists:member(beamtalk_module_name:package_of(Module), [undefined, PackageName])
        ]
    }.

%% Say in the first error of each file which old methods its classes go on with.
-spec name_stale_uses([map()], stale_uses()) -> [map()].
name_stale_uses(Errors, Stale) ->
    {Named, _} = lists:mapfoldl(
        fun(#{<<"path">> := PathBin} = Error, Rest) ->
            case maps:take(beamtalk_native_text:to_native(PathBin), Rest) of
                {Uses, Rest1} -> {name_stale_use(Error, Uses, "sync"), Rest1};
                error -> {Error, Rest}
            end
        end,
        Stale,
        Errors
    ),
    Named.

-spec name_stale_use(map(), [beamtalk_workspace_meta:stale_use()], string()) -> map().
name_stale_use(#{<<"message">> := Message} = Error, Uses, WayOut) ->
    ByClass = maps:groups_from_list(
        fun({Class, _}) -> Class end, fun({_, Protocol}) -> Protocol end, Uses
    ),
    Notes = [
        [
            "\n",
            atom_to_binary(Class),
            " still has the methods of the old ",
            lists:join(" and ", lists:usort(Protocols)),
            "; fix it and ",
            WayOut,
            " again"
        ]
     || {Class, Protocols} <- lists:sort(maps:to_list(ByClass))
    ],
    Error#{<<"message">> := iolist_to_binary([Message, Notes])}.

%% Say in the first error of a file that the old version of its class stays loaded, when another file
%% that was loaded names the class: that file was checked against the version with the error.
-spec name_old_versions(
    [map()], [bt_file_info()], #{string() => string()}
) -> [map()].
name_old_versions([], _Infos, _LiveSources) ->
    [];
name_old_versions(Errors, Infos, LiveSources) ->
    PathOf = fun(#{<<"path">> := PathBin}) -> beamtalk_native_text:to_native(PathBin) end,
    Failed = lists:usort([PathOf(E) || E <- Errors]),
    Loaded = [
        {Needs, batch_source(Path, LiveSources)}
     || #{path := Path, needs := Needs} <- Infos, not lists:member(Path, Failed)
    ],
    Old =
        #{
            Path => Names
         || #{path := Path, defined := Defined} <- Infos,
            lists:member(Path, Failed),
            Names <- [
                [N || N <- Defined, is_binary(N), is_file_class(N), is_named_in(N, Loaded)]
            ],
            Names =/= []
        },
    {Named, _} = lists:mapfoldl(
        fun(Error, Rest) ->
            case maps:take(PathOf(Error), Rest) of
                {Names, Rest1} -> {name_old_version(Error, Names), Rest1};
                error -> {Error, Rest}
            end
        end,
        Old,
        Errors
    ),
    Named.

%% Whether a class of that name is loaded from a file.
-spec is_file_class(binary()) -> boolean().
is_file_class(Name) ->
    beamtalk_repl_loader_changelog_entries:class_source_file(Name) =/= nil.

-spec name_old_version(map(), [binary()]) -> map().
name_old_version(#{<<"message">> := Message} = Error, Names) ->
    Error#{
        <<"message">> := iolist_to_binary([
            Message,
            "\nThe old version of ",
            lists:join(" and ", Names),
            " stays loaded, but the other files were checked against this one; fix it and sync again"
        ])
    }.

-spec batch_source(string(), #{string() => string()}) -> binary().
batch_source(Path, LiveSources) ->
    case LiveSources of
        #{Path := Source} ->
            beamtalk_repl_loader_support:encode_source(Source);
        #{} ->
            case file:read_file(Path) of
                {ok, Source} -> Source;
                {error, _} -> <<>>
            end
    end.

%% Whether another file than a subclass names the class. A subclass was compiled against the old
%% version.
-spec is_named_in(binary(), [{[definition()], binary()}]) -> boolean().
is_named_in(Name, Loaded) ->
    Pattern = [<<"\\b">>, Name, <<"\\b">>],
    lists:any(
        fun({Needs, Source}) ->
            not lists:member(Name, Needs) andalso
                re:run(Source, Pattern, [{capture, none}]) =:= match
        end,
        Loaded
    ).

-spec class_file(atom()) -> string() | undefined.
class_file(Class) ->
    case beamtalk_repl_loader_changelog_entries:class_source_file(atom_to_binary(Class)) of
        nil -> undefined;
        File -> beamtalk_repl_paths:project_file(beamtalk_native_text:to_native(File))
    end.

%% The errors, and the uses of the classes that did not compile. This sync does not read
%% these classes from a file, so a class that is fixed is to be loaded.
-spec reload_other_users([Use], beamtalk_repl_loader_support:load_wait()) -> {[map()], [Use]} when
    Use :: beamtalk_workspace_meta:stale_use().
reload_other_users([], _LoadWait) ->
    {[], []};
reload_other_users(Uses, LoadWait) ->
    Classes = lists:usort([Class || {Class, _} <- Uses]),
    Protocols = lists:usort([Protocol || {_, Protocol} <- Uses]),
    Failed = beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
        beamtalk_repl_loader_protocol:reload_users(Classes, Protocols, #{
            report_warnings => true
        })
    end),
    Errors = [
        begin
            Name =
                case Path of
                    "" -> atom_to_list(Class);
                    _ -> Path
                end,
            [First | Rest] = structured_file_errors(Name, Reason),
            [name_stale_use(First, [Use || {C, _} = Use <- Uses, C =:= Class], "load it") | Rest]
        end
     || {Class, Path, Reason} <- Failed
    ],
    {lists:append(Errors), [Use || {Class, _} = Use <- Uses, lists:keymember(Class, 1, Failed)]}.

%% Compile the subclasses again that a superclass this sync loaded needs it of
%% (BT-7127, BT-7128). Answers the errors of those that did not compile, which the next sync
%% tries again, and the warnings.
-spec recompile_subclasses(beamtalk_repl_loader_support:load_wait()) -> {[map()], [binary()]}.
recompile_subclasses(LoadWait) ->
    {Changed, #{failed := Failed} = Left} = beamtalk_repl_loader_support:with_load_wait(
        LoadWait, fun beamtalk_repl_loader_recompile:stale_subclasses/0
    ),
    Errors = [
        begin
            Name =
                case Path of
                    "" -> atom_to_list(Class);
                    _ -> Path
                end,
            [First | Rest] = structured_file_errors(Name, Reason),
            [
                First#{
                    <<"message">> := iolist_to_binary([
                        maps:get(<<"message">>, First),
                        "\n",
                        atom_to_binary(Class),
                        " keeps the code compiled for its old superclass (",
                        lists:join(", ", [atom_to_binary(C) || C <- Changed]),
                        " changed), which may not work; fix it and sync again"
                    ])
                }
                | Rest
            ]
        end
     || {Class, Path, Reason} <- Failed
    ],
    Warnings = beamtalk_repl_loader_recompile:not_recompiled(Changed, Left#{failed := []}),
    {lists:append(Errors), Warnings}.

-spec topo_sort_loop(
    [bt_file_info()], sets:set(definition()), sets:set(definition()), [string()]
) -> [string()].
topo_sort_loop([], _ProjectClasses, _Loaded, Acc) ->
    lists:reverse(Acc);
topo_sort_loop(Pending, ProjectClasses, Loaded, Acc) ->
    IsReady = fun(#{needs := Needs}) ->
        lists:all(
            fun(S) ->
                not sets:is_element(S, ProjectClasses) orelse sets:is_element(S, Loaded)
            end,
            Needs
        )
    end,
    case lists:partition(IsReady, Pending) of
        {[], _} ->
            %% Unresolved entries remain (likely a cycle or an unparseable class declaration).
            %% Warn and append them in original order so load proceeds best-effort.
            ?LOG_WARNING(
                "load-project: ~B file(s) have unresolved superclass dependencies "
                "(possible cycle or missing class declaration); loading in original order",
                [length(Pending)],
                #{domain => [beamtalk, runtime]}
            ),
            lists:reverse(Acc, [maps:get(path, I) || I <- Pending]);
        {Ready, StillPending} ->
            Loaded1 = lists:foldl(
                fun(#{defined := Defined}, L) ->
                    lists:foldl(fun sets:add_element/2, L, Defined)
                end,
                Loaded,
                Ready
            ),
            topo_sort_loop(
                StillPending,
                ProjectClasses,
                Loaded1,
                lists:reverse([maps:get(path, I) || I <- Ready], Acc)
            )
    end.

-doc """
Load files one by one, accumulating class maps and per-file error maps.
Accumulates in reverse to avoid quadratic ++ and reverses at the end.
Per-file errors are returned as structured maps with path, kind, and message
so callers can handle partial failures programmatically. The third element is
the loads' own warnings, such as a protocol recheck that left classes on the
old provisions (BT-5776).

Class indexes are rebuilt after each successful file load so that
later files in the batch can reference classes loaded earlier (e.g. test
files referencing fixture classes). The original optimisation of
building indexes once caused "Undefined function" errors when test files
were compiled before their fixture dependencies were visible in the index.
""".
-spec load_files_sequential(
    [string()], #{string() => string()}, pid(), beamtalk_repl_loader_support:load_wait()
) ->
    {[map()], [map()], [binary()]}.
load_files_sequential(Files, LiveSources, SessionPid, LoadWait) ->
    %% BT-4378: every compile of this batch carries the same `project_batch'
    %% token (merged into the compile options with the indexes), so the
    %% compiler port verifies the project scope once per load, not per file.
    #{compiled_ahead := Ahead} = Batch0 = new_project_batch(Files, LiveSources, LoadWait),
    Indexes0 = beamtalk_repl_compiler:build_class_indexes(),
    {RevClasses, RevErrors, RevWarnings, _, _} =
        try
            lists:foldl(
                fun({Index, Path}, {ClassesAcc, ErrorsAcc, WarningsAcc, Indexes, Batch}) ->
                    ok = beamtalk_workspace_compile_ahead:reached(Ahead, Index, Batch),
                    Loaded =
                        case LiveSources of
                            #{Path := Source} ->
                                load_live_source(Source, Path, Batch);
                            _ ->
                                beamtalk_repl_shell:load_file(
                                    SessionPid, Path, maps:merge(Indexes, Batch)
                                )
                        end,
                    case Loaded of
                        {ok, Classes, Warnings} ->
                            {
                                lists:reverse(Classes, ClassesAcc),
                                ErrorsAcc,
                                lists:reverse(Warnings, WarningsAcc),
                                beamtalk_repl_compiler:build_class_indexes(),
                                Batch
                            };
                        {error, Reason} ->
                            ErrMaps = structured_file_errors(Path, Reason),
                            {
                                ClassesAcc,
                                lists:reverse(ErrMaps, ErrorsAcc),
                                WarningsAcc,
                                Indexes,
                                failed_in_batch(Path, Batch)
                            }
                    end
                end,
                {[], [], [], Indexes0, Batch0},
                lists:enumerate(Files)
            )
        after
            ok = beamtalk_workspace_compile_ahead:stop(Ahead)
        end,
    {lists:reverse(RevClasses), lists:reverse(RevErrors), lists:reverse(RevWarnings)}.

-doc """
Load files without a session.
Uses beamtalk_repl_loader_reload:reload_class_file/3 for stateless compilation.
Called by sync_project when no SessionPid is available (e.g., from
the Workspace sync primitive).

Like `load_files_sequential/4', every compile of the load — each file's own
and any protocol-reload fan-out recompile it triggers — carries one
`project_batch' token (BT-4394), so the compiler port verifies the project
scope once per load rather than after every fan-out.
""".
-spec load_files_stateless(
    [string()], #{string() => string()}, beamtalk_repl_loader_support:load_wait()
) ->
    {[map()], [map()]}.
load_files_stateless(Files, LiveSources, LoadWait) ->
    #{compiled_ahead := Ahead} = Batch0 = new_project_batch(Files, LiveSources, LoadWait),
    {RevClasses, RevErrors, _} =
        try
            lists:foldl(
                fun({Index, Path}, {ClassesAcc, ErrorsAcc, Batch}) ->
                    ok = beamtalk_workspace_compile_ahead:reached(Ahead, Index, Batch),
                    Loaded =
                        case LiveSources of
                            #{Path := Source} ->
                                beamtalk_repl_loader_reload:reload_class_source(
                                    Source, Path, Batch
                                );
                            _ ->
                                beamtalk_repl_loader_reload:reload_class_file(
                                    Path, undefined, Batch
                                )
                        end,
                    case Loaded of
                        {ok, Classes} ->
                            {lists:reverse(Classes, ClassesAcc), ErrorsAcc, Batch};
                        {error, Reason} ->
                            ErrMaps = structured_file_errors(Path, Reason),
                            {
                                ClassesAcc,
                                lists:reverse(ErrMaps, ErrorsAcc),
                                failed_in_batch(Path, Batch)
                            }
                    end
                end,
                {[], [], Batch0},
                lists:enumerate(Files)
            )
        after
            ok = beamtalk_workspace_compile_ahead:stop(Ahead)
        end,
    {lists:reverse(RevClasses), lists:reverse(RevErrors)}.

%% `beamtalk_repl_loader_reload:reload_class_source/3` in the shape of a session's load.
-spec load_live_source(string(), string(), map()) -> {ok, [map()], [binary()]} | {error, term()}.
load_live_source(Source, Path, Batch) ->
    Reloaded = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
        beamtalk_repl_loader_reload:reload_class_source(Source, Path, Batch)
    end),
    case Reloaded of
        {{ok, Classes}, Warnings} -> {ok, Classes, Warnings};
        {{error, _} = Error, _Warnings} -> Error
    end.

%% The live source of each file with a class or protocol that was edited in the
%% workspace and not flushed. Compiling the file from disk would lose the edits.
-spec unsaved_sources([string()]) -> #{string() => string()}.
unsaved_sources([]) ->
    #{};
unsaved_sources(Paths) ->
    ProtocolsOf = maps:map(
        fun(_File, Sources) -> [S || #{source := S} <- Sources] end, protocols_by_file()
    ),
    maps:from_list([
        {Path, Source}
     || Path <- Paths,
        {ok, Binary} <- [file:read_file(Path)],
        OnDisk <- [beamtalk_repl_loader_support:source_text(Binary)],
        Source <- lists:sublist([S || S <- tracked_sources(Path, ProtocolsOf), S =/= OnDisk], 1)
    ]).

%% The source the workspace holds for what the file at `Path` defines: a class, or else
%% a protocol. The protocol recorded for a file that defines a class now is one that was
%% there before it.
-spec tracked_sources(string(), #{string() => [string()]}) -> [string()].
tracked_sources(Path, ProtocolsOf) ->
    Tracked =
        case beamtalk_workspace_project_files:extract_bt_class_infos(Path) of
            [] ->
                maps:get(beamtalk_repl_paths:project_file(Path), ProtocolsOf, []);
            Classes ->
                [beamtalk_workspace_meta:get_class_source(C) || {C, _} <- Classes]
        end,
    [Source || Source <- Tracked, is_list(Source)].

%% A fresh `project_batch' compile option for one `load_project' (BT-4378):
%% the compiler port verifies a project's scope on the first compile tagged
%% with a given token and reuses it for the rest of that batch.
%% `load_wait' is the loaders' (`beamtalk_repl_loader_support:take_load_wait/1'),
%% not a compile option.
%%
%% The compiler reads the interfaces of all `Files` first, as `beamtalk build' does, so
%% that each is compiled against the new version of the others, also of those that are
%% loaded after it (BT-7240).
-spec new_project_batch(
    [string()], #{string() => string()}, beamtalk_repl_loader_support:load_wait()
) -> project_batch().
new_project_batch(Files, LiveSources, LoadWait) ->
    Token = integer_to_binary(erlang:unique_integer([positive])),
    ok = send_interfaces(Token, Files, LiveSources),
    #{
        project_batch => Token,
        batch_failed => [],
        load_wait => LoadWait,
        compiled_ahead => compile_ahead(Files, LiveSources),
        %% The load has them among its files, or loads them at its end.
        users_later => true,
        report_warnings => true
    }.

%% Starts the Erlang compiler on the next files while one is loaded (BT-7297).
-spec compile_ahead([string()], #{string() => string()}) ->
    beamtalk_workspace_compile_ahead:ahead().
compile_ahead(Files, LiveSources) ->
    beamtalk_workspace_compile_ahead:start(Files, fun(Path, Batch) ->
        Source =
            case LiveSources of
                #{Path := Live} ->
                    Live;
                #{} ->
                    {ok, Binary} = file:read_file(Path),
                    {ok, OnDisk} = beamtalk_repl_loader_support:decode_source(Binary),
                    OnDisk
            end,
        {ok, Module} = beamtalk_repl_loader_reload:compute_package_module_name(Path),
        Options = maps:with([project_batch, batch_failed], Batch),
        beamtalk_repl_compiler:core_erlang_of_file(
            Source,
            Path,
            beamtalk_repl_loader_support:is_stdlib_path(Path),
            Module,
            maps:merge(beamtalk_repl_compiler:build_class_indexes(), Options)
        )
    end).

%% Without them each file is compiled against what is loaded, which is right for one alone.
-spec send_interfaces(binary(), [string()], #{string() => string()}) -> ok.
send_interfaces(_Token, Files, _LiveSources) when length(Files) < 2 ->
    ok;
send_interfaces(Token, Files, LiveSources) ->
    case beamtalk_compiler:batch_interfaces(Token, [batch_file(P, LiveSources) || P <- Files]) of
        ok ->
            ok;
        {error, Reason, Message} ->
            ?LOG_WARNING(
                "sync-project: the compiler could not read the changed files first (~p): ~ts. "
                "Their warnings about each other can be wrong.",
                [Reason, Message],
                #{domain => [beamtalk, runtime]}
            )
    end.

-spec batch_file(string(), #{string() => string()}) -> beamtalk_compiler:batch_file().
batch_file(Path, LiveSources) ->
    File0 = #{path => beamtalk_native_text:from_native(Path)},
    File =
        case LiveSources of
            #{Path := Source} ->
                File0#{source => beamtalk_repl_loader_support:encode_source(Source)};
            #{} ->
                File0
        end,
    case beamtalk_repl_loader_reload:compute_package_module_name(Path) of
        {ok, Module} when is_binary(Module) -> File#{module_name => Module};
        %% The load of the file gives the error.
        _ -> File
    end.

%% The rest of the batch is compiled with the file at `Path` as it was where code depends on
%% that: a subclass has the fields of the superclass that is loaded.
-spec failed_in_batch(string(), project_batch()) -> project_batch().
failed_in_batch(Path, #{batch_failed := Failed} = Batch) ->
    Batch#{batch_failed := [beamtalk_native_text:from_native(Path) | Failed]}.

-doc """
Build structured error maps for a per-file load failure.
For compile errors with a diagnostic list, returns one error map per diagnostic
with line numbers preserved. Other errors return a single-element list.
""".
-spec structured_file_errors(string(), term()) -> [map()].
structured_file_errors(Path, {compile_error, Diagnostics}) when
    is_list(Diagnostics), Diagnostics =/= []
->
    PathBin = beamtalk_native_text:from_native(Path),
    [diagnostic_to_error_map(PathBin, D) || D <- Diagnostics];
structured_file_errors(Path, Reason) ->
    #beamtalk_error{kind = Kind, message = Msg, hint = Hint} =
        beamtalk_repl_errors:ensure_structured_error(Reason),
    %% BT-4332: #beamtalk_error{} messages/hints are Beamtalk Strings
    %% ({beamtalk_string, Bin}); route through normalize_diagnostic so the
    %% load-project wire encoder only ever sees binaries.
    D0 = #{message => Msg},
    D1 =
        case Hint of
            undefined -> D0;
            _ -> D0#{hint => Hint}
        end,
    Norm = beamtalk_repl_errors:normalize_diagnostic(D1),
    Base = #{
        <<"path">> => beamtalk_native_text:from_native(Path),
        <<"kind">> => atom_to_binary(Kind, utf8),
        <<"message">> => maps:get(message, Norm)
    },
    [
        case maps:find(hint, Norm) of
            {ok, NormHint} -> Base#{<<"hint">> => NormHint};
            error -> Base
        end
    ].

-doc "Convert a single compiler diagnostic map to a structured error map.".
-spec diagnostic_to_error_map(binary(), term()) -> map().
diagnostic_to_error_map(PathBin, D) ->
    Norm = beamtalk_repl_errors:normalize_diagnostic(D),
    Base = #{
        <<"path">> => PathBin,
        <<"kind">> => <<"compile_error">>,
        <<"message">> => maps:get(message, Norm)
    },
    Base1 =
        case maps:find(line, Norm) of
            {ok, Line} -> Base#{<<"line">> => Line};
            error -> Base
        end,
    case maps:find(hint, Norm) of
        {ok, Hint} -> Base1#{<<"hint">> => Hint};
        error -> Base1
    end.

-doc """
Every error of a `sync_project/2` result: the per-file errors, then the
dependency activation errors (`dep_activation_error` maps). The one rule
`load-project` and `load-tests` report errors by (BT-5848).
""".
-spec sync_errors(map()) -> [map()].
sync_errors(Result) ->
    maps:get(errors, Result, []) ++ maps:get(dep_errors, Result, []).

-doc """
Collect collision warnings for the loaded classes after a file load.
Drains warnings from the ETS table keyed by class name and
formats them as human-readable binary strings for the protocol response.
""".
-spec collect_load_warnings([map()]) -> [binary()].
collect_load_warnings(Classes) ->
    %% Use safe_to_existing_atom (not list_to_atom) to avoid leaking atoms for
    %% user-defined class names. Class atoms must already exist after loading.
    ClassNames = lists:filtermap(
        fun
            (#{name := N}) when N =/= "" ->
                case beamtalk_repl_errors:safe_to_existing_atom(list_to_binary(N)) of
                    {ok, Atom} -> {true, Atom};
                    {error, badarg} -> false
                end;
            (_) ->
                false
        end,
        Classes
    ),
    Collisions = beamtalk_runtime_api:drain_class_warnings_by_names(ClassNames),
    [
        format_collision_warning(ClassName, OldModule, NewModule)
     || {ClassName, OldModule, NewModule} <- Collisions
    ].

-spec format_collision_warning(atom(), atom(), atom()) -> binary().
format_collision_warning(ClassName, OldModule, NewModule) ->
    ClassBin = atom_to_binary(ClassName, utf8),
    OldPkg = beamtalk_module_name:package_of(OldModule),
    NewPkg = beamtalk_module_name:package_of(NewModule),
    %% When both modules come from packages, add a qualified-name hint.
    QualifiedHint =
        case {OldPkg, NewPkg} of
            {OldP, NewP} when OldP =/= undefined, NewP =/= undefined ->
                iolist_to_binary([
                    ". Use ",
                    OldP,
                    "@",
                    ClassBin,
                    " or ",
                    NewP,
                    "@",
                    ClassBin,
                    " to be explicit"
                ]);
            _ ->
                <<>>
        end,
    iolist_to_binary([
        "Class '",
        ClassBin,
        "' redefined (was ",
        atom_to_binary(OldModule, utf8),
        ", now ",
        atom_to_binary(NewModule, utf8),
        ")",
        QualifiedHint
    ]).

%%% ===================================================================
%%% Incremental load-project helpers
%%% ===================================================================

-doc """
Classify files into changed, unchanged, and deleted lists.

A file is "changed" if:
  - It is new (not in PreviousMtimes)
  - It is another version than the stored stamp tells

A file is "unchanged" if it is still the version of the stored stamp
(`beamtalk_workspace_project_files:is_current/2`).

"Deleted" files are those present in PreviousMtimes but not in
the current file list.
""".
-spec classify_files_by_change(
    [beamtalk_workspace_project_files:found_file()], beamtalk_workspace_meta:file_mtimes()
) ->
    {Changed :: [string()], Unchanged :: [string()], Deleted :: [string()]}.
classify_files_by_change(CurrentFiles, PreviousMtimes) ->
    {Changed, Unchanged} = lists:partition(
        fun(#{path := Path, mtime := Mtime}) ->
            case maps:find(Path, PreviousMtimes) of
                {ok, {load_again, _}} ->
                    true;
                {ok, Stamp} ->
                    not beamtalk_workspace_project_files:is_current(Path, Stamp, Mtime);
                error ->
                    %% New file — always changed
                    true
            end
        end,
        CurrentFiles
    ),
    {
        found_paths(Changed),
        found_paths(Unchanged),
        deleted_files(found_paths(CurrentFiles), PreviousMtimes)
    }.

%% Those that were in PreviousMtimes but aren't in the current file list.
-spec deleted_files([string()], beamtalk_workspace_meta:file_mtimes()) -> [string()].
deleted_files(CurrentFiles, PreviousMtimes) ->
    maps:keys(maps:without(CurrentFiles, PreviousMtimes)).

-spec found_paths([beamtalk_workspace_project_files:found_file()]) -> [string()].
found_paths(Files) ->
    [Path || #{path := Path} <- Files].

-doc """
Filter previously-tracked file mtimes to only those under the given project root.

Multiple `load-project` calls against the same workspace should
accumulate, not evict. The workspace meta table accumulates mtimes across
every project loaded into the workspace, so unfiltered "deleted file"
detection treats files from sibling projects as deleted and unloads
their classes. Scoping by project root keeps each sync responsible only
for its own files.

The `ProjectRoot` is expected to be an absolute path. Files under it are
matched component-wise with links followed (`beamtalk_workspace_file:paths_inside/3`);
the path `/p/foo/src/a.bt` matches root `/p/foo` (or `/p/foo/`) but
`/p/foobar/src/a.bt` does not.

`Found` are the files of the project that this sync just found
(`beamtalk_workspace_project_files:scan/2`). It is known of those which are links.
""".
-spec filter_mtimes_under_project(
    beamtalk_workspace_meta:file_mtimes(),
    string(),
    [beamtalk_workspace_project_files:found_file()]
) -> beamtalk_workspace_meta:file_mtimes().
filter_mtimes_under_project(Mtimes, ProjectRoot, Found) ->
    Plain = #{Path => true || #{path := Path, is_link := false} <- Found},
    Paths = [Path || Path <- maps:keys(Mtimes), is_list(Path)],
    maps:with(
        beamtalk_workspace_file:paths_inside(
            ProjectRoot, Paths, fun(Path) -> is_map_key(Path, Plain) end
        ),
        Mtimes
    ).

-doc """
Snapshot mtimes for a list of files before loading.
Returns a list of {Path, Mtime} tuples.
""".
-spec snapshot_file_mtimes([string()]) ->
    [{string(), beamtalk_workspace_project_files:file_stamp()}].
snapshot_file_mtimes(Files) ->
    [{Path, beamtalk_workspace_project_files:file_stamp(Path)} || Path <- Files].

%% Have the next sync that covers these files compile them, though they have not
%% changed. `Recorded` tells which version of each is loaded; a file that is not in it
%% is new, and tried again anyway.
-spec load_again_next_time([string()], beamtalk_workspace_meta:file_mtimes()) -> ok.
load_again_next_time(Paths, Recorded) ->
    lists:foreach(
        fun(Path) ->
            case Recorded of
                #{Path := {load_again, _}} ->
                    ok;
                #{Path := Stamp} ->
                    beamtalk_workspace_meta:set_file_mtime(Path, {load_again, Stamp});
                #{} ->
                    ok
            end
        end,
        Paths
    ).

%% Of `Paths`, those that are to be loaded only because `load_again_next_time/2` said
%% so: the file on disk is still the version that was loaded.
-spec put_off([string()], beamtalk_workspace_meta:file_mtimes()) -> [string()].
put_off(Paths, Recorded) ->
    [
        Path
     || Path <- Paths,
        #{Path := {load_again, Stamp}} <- [Recorded],
        beamtalk_workspace_project_files:is_current(Path, Stamp)
    ].

%% The new stamps of the files whose time is enough by now, if they are unchanged: they
%% need no hash from then on.
-spec settled_stamps(beamtalk_workspace_meta:file_mtimes()) ->
    #{string() => beamtalk_workspace_project_files:file_stamp()}.
settled_stamps(Recorded) ->
    #{
        Path => Settled
     || Path := {recent, _, _} = Stamp <- Recorded,
        Settled <- [beamtalk_workspace_project_files:settled_stamp(Stamp)],
        Settled =/= Stamp
    }.

-doc "Record file mtimes from a pre-load snapshot.".
-spec record_file_mtimes_from_snapshot([
    {string(), beamtalk_workspace_project_files:file_stamp()}
]) -> ok.
record_file_mtimes_from_snapshot(Snapshot) ->
    lists:foreach(
        fun({Path, Mtime}) ->
            beamtalk_workspace_meta:set_file_mtime(Path, Mtime)
        end,
        Snapshot
    ).

-doc """
Handle files that were previously loaded but have been deleted.
Unregisters their classes from the class registry and unloads their BEAM modules.
Returns the count of deleted files processed.
""".
-spec handle_deleted_files([string()]) -> non_neg_integer().
handle_deleted_files([]) ->
    0;
handle_deleted_files(DeletedFiles) ->
    %% Build the module-to-class map once for all deleted files.
    ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
    LoadedModules =
        case beamtalk_workspace_meta:loaded_modules() of
            {ok, Mods} -> Mods;
            {error, _} -> []
        end,
    lists:foreach(
        fun(Path) ->
            ?LOG_INFO(
                "load-project: file deleted, unloading: ~ts",
                [Path],
                #{domain => [beamtalk, runtime]}
            ),
            %% Find modules loaded from this path and unregister them.
            unload_modules_for_path(Path, ModToClass, LoadedModules),
            beamtalk_workspace_meta:remove_file_mtime(Path)
        end,
        DeletedFiles
    ),
    length(DeletedFiles).

-doc "Find and unload all modules that were loaded from a given source path.".
-spec unload_modules_for_path(string(), #{atom() => binary()}, [
    {atom(), string() | undefined}
]) -> ok.
unload_modules_for_path(Path, ModToClass, LoadedModules) ->
    lists:foreach(
        fun(ModuleName) ->
            beamtalk_workspace_module_removal:remove_class(ModuleName, ModToClass)
        end,
        [ModuleName || {ModuleName, SourcePath} <- LoadedModules, SourcePath =:= Path]
    ).

-doc """
Build the incremental summary message.
`ChangedCount` is the number of files attempted (compiled); `FailedCount` of them failed
to compile, so only `ChangedCount - FailedCount` are reported as reloaded (BT-6528).
Format: "Reloaded 2 of 7 files (5 unchanged)", "Reloaded 2 of 7 files (3 unchanged, 2 deleted)"
or "Reloaded 1 of 2 files (1 failed)", with "; dependencies reloaded: json, http" after it
when there are any.
""".
-spec build_incremental_summary(
    non_neg_integer(),
    non_neg_integer(),
    non_neg_integer(),
    non_neg_integer(),
    non_neg_integer(),
    [binary()]
) -> binary().
build_incremental_summary(
    ChangedCount, TotalFiles, UnchangedCount, DeletedCount, FailedCount, ReloadedDeps
) ->
    BaseParts = [
        "Reloaded ",
        integer_to_list(max(0, ChangedCount - FailedCount)),
        " of ",
        integer_to_list(TotalFiles),
        " files"
    ],
    Details =
        [
            [integer_to_list(N), " ", Label]
         || {N, Label} <- [
                {UnchangedCount, "unchanged"},
                {DeletedCount, "deleted"},
                {FailedCount, "failed"}
            ],
            N > 0
        ],
    DetailParts =
        case Details of
            [] -> [];
            _ -> [" (", lists:join(", ", Details), ")"]
        end,
    DependencyParts =
        case ReloadedDeps of
            [] -> [];
            _ -> ["; dependencies reloaded: ", lists:join(", ", ReloadedDeps)]
        end,
    iolist_to_binary(BaseParts ++ DetailParts ++ DependencyParts).
