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
-export_type([progress/0]).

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
    build_incremental_summary/7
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
  - `test_files` (list of paths) — with `include_tests`, load only these files of test/, and those
    that are loaded already
  - `force` (boolean, default false) — recompile all files regardless of mtime
  - `session_pid` (pid() | undefined) — REPL session for module tracking
  - `package_name` (binary()) — the project's package name, as supplied by the
    caller (the `load-project` request's optional `package_name` field). When
    absent it falls back to the `root_package` runtime fact if `Path` is the
    launcher's project root (see `resolve_package_name/2`).

  - `progress` (`t:progress/0`) — told about each file before it is compiled and before it is
    loaded. With its answer `stop` that file and those after it stay as they are, and the next
    sync loads them.

Returns `{ok, ResultMap}` where ResultMap contains:
  - `classes` — list of loaded class name binaries
  - `errors` — list of structured error maps
  - `stopped` — how many files were left because of a `stop` (`progress`)
  - `summary` — human-readable summary binary
  - `changed_count` — number of files reloaded
  - `unchanged_count` — number of unchanged files
  - `deleted_count` — number of deleted files whose classes and modules are gone too
  - `total_files` — total file count including deleted

  - `dependencies` — names of the dependencies whose changed code was loaded

Changed dependencies are built and loaded before anything of the project
(`beamtalk_workspace_dependency_sync`, BT-6888). The project files that the change can
reach are then compiled again (BT-7365).

What the project or a dependency has no more is taken out at the end, when all else is loaded
(`beamtalk_workspace_sync_removal`, BT-7464).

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
    TestFiles = maps:get(test_files, Options, all),
    Progress = maps:get(progress, Options, fun(_, _, _) -> continue end),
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
                                    AbsPath,
                                    IncludeTests andalso TestFiles,
                                    Force,
                                    SessionPid,
                                    PackageName,
                                    Progress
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

%% Which files of test/ a sync loads.
-type tests() :: false | all | [string()].

-doc "Core sync logic, called after validating beamtalk.toml exists.".
-spec do_sync_project(
    string(), tests(), boolean(), pid() | undefined, binary() | undefined, progress()
) ->
    {ok, map()} | {error, #beamtalk_error{}}.
do_sync_project(AbsPath, Tests, Force0, SessionPid, PackageName, Progress) ->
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
        %% One check of the other classes for all that this sync loads (BT-7374).
        ok = beamtalk_workspace_shape_recheck_worker:hold(),
        try
            maybe
                ok = beamtalk_workspace_meta:sync_started(AbsPath),
                {ok, Loaded} ?=
                    beamtalk_workspace_dependency_sync:load_changed(
                        AbsPath, State, LoadWait
                    ),
                Result = do_sync_project_clean(
                    AbsPath,
                    Tests,
                    Force0 orelse ProvenanceStale,
                    SessionPid,
                    PackageName,
                    LoadWait,
                    Loaded,
                    Progress
                ),
                add_warnings([<<"Dependency versions: ", N/binary>> || N <- Notes], Result)
            end
        after
            %% Does nothing when the load has released it.
            ok = beamtalk_workspace_shape_recheck_worker:release(compiled_together([])),
            beamtalk_repl_loader_support:end_load_wait(LoadWait)
        end
    else
        {error, _} = Error -> Error;
        StaleDeps -> beamtalk_workspace_build_provenance:fail_stale_dep_attach(StaleDeps)
    end.

-spec do_sync_project_clean(
    string(),
    tests(),
    boolean(),
    pid() | undefined,
    binary() | undefined,
    beamtalk_repl_loader_support:load_wait(),
    beamtalk_workspace_dependency_sync:loaded(),
    progress()
) -> {ok, map()}.
do_sync_project_clean(
    AbsPath, Tests, Force, SessionPid, PackageName, LoadWait, LoadedDependencies, Progress
) ->
    IncludeTests = Tests =/= false,
    #{
        reloaded := ReloadedDeps,
        recompile := RecompileAll,
        errors := DepErrors,
        warnings := DepWarnings,
        gone := GoneInDependencies
    } = LoadedDependencies,
    %% Load the workspace project's own .app metadata so that
    %% beamtalk_package:all/0 and Workspace dependencies can discover it.
    ProjectEbin = filename:join([beamtalk_module_activation:build_dir(AbsPath), "dev", "ebin"]),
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
            true -> beamtalk_workspace_project_files:scan_tests(AbsPath);
            false -> #{files => [], left_out => []}
        end,
    PreviousMtimes =
        case beamtalk_workspace_meta:get_file_mtimes() of
            {ok, Mtimes} -> Mtimes;
            {error, _} -> #{}
        end,
    BtFound = SrcFound ++ wanted_tests(TestFound, Tests, PreviousMtimes),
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
            true -> UnchangedBt -- unaffected(AbsPath, UnchangedBt -- maps:keys(FileUses))
        end,
    %% Not for a forced load, which takes every file from disk.
    PutOff = [P || not Force, P <- put_off(ChangedBt, PrevBtMtimes)],
    BatchInfos = ChangedInfos ++ [bt_file_info(P, Tracked) || P <- Recompiled],
    %% Before the sources: an edit from here on is noticed when the file is loaded.
    %% Not of a class that two files define: the load of the first looks like an edit then.
    AllDefined = lists:append([Defined || #{defined := Defined} <- BatchInfos]),
    Twice = AllDefined -- lists:usort(AllDefined),
    TrackedSources =
        #{
            P => beamtalk_repl_loader_support:tracked_sources(Defined -- Twice)
         || #{path := P, defined := Defined} <- BatchInfos
        },
    LiveSources = unsaved_sources(Recompiled ++ PutOff),
    %% What is gone stays loaded until all else is: the actors run on (BT-7464).
    Gone = beamtalk_workspace_sync_removal:new(#{
        files => DeletedBt,
        natives => DeletedErl,
        native_files => AllErlFiles,
        dependencies => GoneInDependencies,
        defined => [now_named(N) || N <- AllDefined, is_binary(N)],
        needs => [N || #{needs := Needs} <- BatchInfos, N <- Needs, is_binary(N)]
    }),
    %% Compiled (again) once the protocol is gone. One of that name can be loaded from another file.
    GoneProtocols = beamtalk_workspace_sync_removal:protocols(Gone, Tracked),
    {_, UsesOfGone} = protocol_uses(GoneProtocols, [], AllBtFiles, PackageName),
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
                AbsPath, PackageName, SrcFound, beamtalk_workspace_sync_removal:class_names(Gone)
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
    SortedChanged = sort_bt_infos(BatchInfos),
    Plan = load_plan(SortedChanged, BatchInfos),
    PreLoadMtimes = snapshot_file_mtimes(SortedChanged),
    %% Loads in a session answer their warnings, those in this process queue them.
    {
        {
            {AllClasses, FileErrors, SessionWarnings, Together, Stopped},
            {LoadedOtherErrors, LoadedOtherStale},
            {SubclassErrors, SubclassWarnings}
        },
        QueuedWarnings
    } =
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            Sources = #{
                live => LiveSources, live_first => Recompiled ++ PutOff, tracked => TrackedSources
            },
            Loaded = load_files(
                SortedChanged,
                Plan,
                Sources,
                SessionPid,
                #{
                    load_wait => LoadWait,
                    gone => beamtalk_workspace_sync_removal:compile_options(Gone)
                },
                Progress
            ),
            Others = reload_other_users(OtherUses, LoadWait),
            {Loaded, Others, recompile_subclasses(LoadWait)}
        end),
    #{
        files := Removed,
        dependencies := LessDependencies,
        warnings := RemovalWarnings,
        kept := Kept
    } =
        case {Stopped, NativeErrors ++ FileErrors ++ LoadedOtherErrors ++ SubclassErrors} of
            {[], []} ->
                beamtalk_workspace_sync_removal:remove(Gone, LoadWait);
            {[_ | _], _} ->
                beamtalk_workspace_sync_removal:keep(Gone, <<"the sync was stopped">>);
            {[], _} ->
                beamtalk_workspace_sync_removal:keep(
                    Gone, <<"not everything that changed could be loaded">>
                )
        end,
    lists:foreach(fun beamtalk_workspace_meta:remove_file_mtime/1, Removed),
    DeletedCount = length(Removed),
    {{GoneErrors, GoneStale}, GoneWarnings} =
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            case Kept of
                %% The sync that removes them finds them again.
                true -> {[], []};
                false -> reload_other_users(UsesOfGone, LoadWait)
            end
        end),
    OtherErrors = LoadedOtherErrors ++ GoneErrors,
    OtherStale = LoadedOtherStale ++ GoneStale,
    %% Else a class can have been compiled without the new subclasses in the files after it.
    Checked = [Class || Together, Class <- AllClasses],
    ok = beamtalk_workspace_shape_recheck_worker:release(compiled_together(Checked)),
    %% Each class that uses a protocol gives the warnings of the protocol's methods again.
    LoadWarnings = lists:uniq(
        SessionWarnings ++ QueuedWarnings ++ SubclassWarnings ++ GoneWarnings
    ),
    BtErrors =
        name_stale_uses(
            name_old_versions(FileErrors, BatchInfos, LiveSources), FileUses
        ) ++ OtherErrors ++ SubclassErrors,
    %% Only record mtimes for .bt files that compiled successfully (no error entry).
    BtErrorPaths = sets:from_list([
        beamtalk_native_text:to_native(maps:get(<<"path">>, E))
     || E <- FileErrors
    ]),
    %% Neither loaded nor failed: those that a stop left.
    NotLoaded = sets:union(BtErrorPaths, sets:from_list(Stopped)),
    FileStale = [
        Use
     || {File, Uses} <- maps:to_list(FileUses), sets:is_element(File, NotLoaded), Use <- Uses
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
        not sets:is_element(P, NotLoaded)
    ],
    record_file_mtimes_from_snapshot(SuccessfulBtMtimes),
    BroughtBack = removed_protocols_loaded(
        RemovedProtocols, Removed ++ [P || {P, _} <- SuccessfulBtMtimes]
    ),
    %% A file that failed is still to be loaded: the next sync tries it again, though
    %% it may not have changed (a dependency did, or the load was forced). So is a
    %% loaded test file, which only a sync with tests compiles.
    Failed = sets:to_list(sets:union(ErlErrorPaths, NotLoaded)),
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
    CollisionWarnings = collect_load_warnings(
        AllClasses, beamtalk_workspace_sync_removal:modules(Gone)
    ),
    TotalFiles = length(AllFiles) + DeletedCount,
    ChangedDeps = ReloadedDeps ++ (LessDependencies -- ReloadedDeps),
    ChangedCount = length(SortedChanged) - length(Stopped) + length(ChangedErl),
    UnchangedCount = length(UnchangedBt) - length(Recompiled) + length(UnchangedErl),
    %% BT-6528: a file that failed to compile was not reloaded. Count distinct
    %% failing paths (one file can carry several diagnostics).
    FailedCount = sets:size(sets:union(ErlErrorPaths, BtErrorPaths)),
    %% Native files can be recompiled although unchanged (test load, header
    %% change), so the reloaded count is taken over what was attempted.
    AttemptedCount = length(SortedChanged) - length(Stopped) + length(NativeToCompile),
    DepErrorMsgs = [format_dep_error(Mod, Reason) || {Mod, Reason} <- DepErrors],
    {ok, #{
        classes => ClassNames,
        errors => Errors,
        dep_errors => DepErrorMsgs,
        warnings => LeftOut ++ DepWarnings ++ RemovalWarnings ++ CollisionWarnings ++ BroughtBack ++
            LoadWarnings,
        dependencies => ChangedDeps,
        stopped => length(Stopped),
        summary => build_incremental_summary(
            AttemptedCount,
            TotalFiles,
            UnchangedCount,
            DeletedCount,
            FailedCount,
            length(Stopped),
            ChangedDeps
        ),
        changed_count => ChangedCount,
        failed_count => FailedCount,
        unchanged_count => UnchangedCount,
        deleted_count => DeletedCount,
        total_files => TotalFiles
    }}.

%% Those that are loaded already stay, and are loaded again when they changed.
-spec wanted_tests([Found], tests(), beamtalk_workspace_meta:file_mtimes()) -> [Found] when
    Found :: beamtalk_workspace_project_files:found_file().
wanted_tests(Found, Tests, Loaded) when is_list(Tests) ->
    [F || #{path := Path} = F <- Found, lists:member(Path, Tests) orelse is_map_key(Path, Loaded)];
wanted_tests(Found, _All, _Loaded) ->
    Found.

-spec compiled_together([map()]) -> beamtalk_workspace_shape_recheck_worker:compiled().
compiled_together(Classes) ->
    #{
        classes => beamtalk_repl_loader_support:class_keys(Classes),
        superclasses => lists:usort([
            beamtalk_repl_loader_support:normalize_class_source_key(Superclass)
         || #{superclass := Superclass} <- Classes, Superclass =/= undefined
        ])
    }.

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

%% The kind of the error of a file that is left out for a new class or protocol that can't be loaded.
-define(NEEDS_MISSING, <<"needs_missing">>).

-type sources() :: #{
    %% The files that are loaded from an unsaved source.
    live := #{string() => string()},
    %% Those for which an unsaved source counts, and not the file.
    live_first := [string()],
    %% What the workspace held for each file when the sync read the sources.
    tracked := #{string() => beamtalk_repl_loader_support:tracked_sources()}
}.
-doc "Told what comes next: `Done` of `Total` files are compiled, or loaded, before it.".
-type progress() :: fun(
    (compiling | loading, Done :: non_neg_integer(), Total :: pos_integer()) -> continue | stop
).
-type definition() :: binary() | {protocol, binary()}.
%% What a load needs besides its files.
-type batch_options() :: #{
    load_wait := beamtalk_repl_loader_support:load_wait(),
    %% `beamtalk_workspace_sync_removal:compile_options/1`.
    gone := #{batch_gone_classes := [binary()], batch_gone_files := [binary()]}
}.
%% The compile options of one load.
-type project_batch() :: #{
    project_batch := binary(),
    batch_failed := [binary()],
    batch_gone_classes := [binary()],
    batch_gone_files := [binary()],
    batch_ahead => true,
    compiled_first => beamtalk_workspace_compile_first:compiled(),
    tracked_sources => beamtalk_repl_loader_support:tracked_sources(),
    load_wait := beamtalk_repl_loader_support:load_wait(),
    users_later := true,
    report_warnings := true
}.
-type bt_file_info() :: #{
    path := string(),
    defined := [definition()],
    needs := [definition()],
    %% The classes that its code refers to when it runs.
    refers := [binary()]
}.

%% Those of these files that a changed dependency leaves as they are.
-spec unaffected(string(), [string()]) -> [string()].
unaffected(AbsPath, Files) ->
    beamtalk_workspace_dependency_sync:unaffected(AbsPath, [
        % elp:fixme W0023 intentional atom creation
        {File, binary_to_atom(Module)}
     || File <- Files,
        {ok, Module} <- [beamtalk_repl_loader_reload:compute_package_module_name(File)],
        is_binary(Module)
    ]).

%% What the file defines and what it needs from other files. A protocol that it had when
%% it was last loaded (`Tracked`) goes when it is loaded, so that is before its users too.
-spec bt_file_info(string(), #{string() => [binary()]}) -> bt_file_info().
bt_file_info(Path, Tracked) ->
    {Classes, Declared, Refers} =
        case beamtalk_workspace_project_files:scan_bt_file(Path) of
            {ok, #{classes := Cs, protocols := Ps, class_refs := Rs}} -> {Cs, Ps, Rs};
            error -> {[], [], []}
        end,
    Defined =
        [Name || #{name := Name} <- Classes] ++
            [{protocol, Name} || Name <- lists:usort(Declared ++ maps:get(Path, Tracked, []))],
    Needs =
        [Superclass || #{superclass := Superclass} <- Classes] ++
            [{protocol, Name} || #{uses := Uses} <- Classes, Name <- Uses],
    #{path => Path, defined => Defined, needs => lists:usort(Needs) -- Defined, refers => Refers}.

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
    {Sortable, Here} = with_needs_here(Infos),
    topo_sort_loop(Sortable, Here, sets:new(), []).

%% The files with the names that their classes have now, and with the needs that are in one of
%% them; and all that they define.
-spec with_needs_here([bt_file_info()]) -> {[bt_file_info()], sets:set(definition())}.
with_needs_here(Infos) ->
    %% A file can have the old name of a renamed class, and a loaded class has the new one.
    Current = [Info#{defined := lists:map(fun now_named/1, D)} || #{defined := D} = Info <- Infos],
    Here = sets:from_list([D || #{defined := Defined} <- Current, D <- Defined]),
    Sortable = [
        Info#{needs := lists:usort([nearest_in(now_named(N), Here) || N <- Needs]) -- Defined}
     || #{defined := Defined, needs := Needs} = Info <- Current
    ],
    {Sortable, Here}.

%% One step of a load: a file, the classes in it (its protocols when it has none) as it names them,
%% the classes and protocols in it that are not loaded yet, whether it replaces what is loaded, and
%% the names that it needs. Code names a protocol as it does a class.
-type load_step() :: #{
    path := string(),
    defined := [binary()],
    new := [binary()],
    replaces := boolean(),
    refers := [binary()]
}.

%% The order in which the files are loaded. Between two loads the actors run, those of a changed
%% class with its new code. So what is new comes first: nothing runs it yet, and what needs it finds
%% it (BT-7303). A superclass, and a protocol that is used, are always before the class. So the new
%% ones that need a changed one are next, each right after that. One that needs another new one,
%% itself or because of the changed class above it, comes after that, unless they need each other.
%% The rest is last. Otherwise `Sorted` decides.
-spec load_plan([string()], [bt_file_info()]) -> [load_step()].
load_plan(Sorted, Infos) ->
    {Files, _Here} = with_needs_here(Infos),
    InFile = #{Path => names_in_file(Defined) || #{path := Path, defined := Defined} <- Infos},
    FileOf = #{D => Path || #{path := Path, defined := Defined} <- Files, D <- Defined},
    NeededBy =
        #{
            Path => [maps:get(N, FileOf) || N <- Needs, is_map_key(N, FileOf)]
         || #{path := Path, needs := Needs} <- Files
        },
    Steps =
        #{
            Path => #{
                path => Path,
                defined => maps:get(Path, InFile),
                new => lists:map(fun name_of/1, New),
                replaces => New =:= [] orelse New =/= Defined,
                refers => lists:usort(Refers ++ lists:map(fun name_of/1, Needs))
            }
         || #{path := Path, defined := Defined, needs := Needs, refers := Refers} <- Files,
            New <- [[D || D <- Defined, not is_loaded(D)]]
        },
    InOrder = [maps:get(Path, Steps) || Path <- Sorted],
    IsNew = #{Path => true || #{path := Path, replaces := false} <- InOrder},
    WithNeeds = fun(Path) -> (add_needed(NeededBy))(Path, #{}) end,
    IsAlone = fun(Path) ->
        lists:all(fun(P) -> is_map_key(P, IsNew) end, maps:keys(WithNeeds(Path)))
    end,
    {NewAlone, WithNew} = lists:partition(
        IsAlone, [Path || #{path := Path, new := [_ | _]} <- InOrder]
    ),
    NewIn = #{Name => Path || #{path := Path, new := New} <- InOrder, Name <- New},
    AllNeeded =
        #{
            Path => maps:get(Path, NeededBy) ++
                [maps:get(Name, NewIn) || Name <- Refers, is_map_key(Name, NewIn)]
         || #{path := Path, refers := Refers} <- InOrder
        },
    %% What a file needs has fewer needs than the file itself, unless they need each other.
    ByNeeds = lists:keysort(1, [
        {map_size((add_needed(AllNeeded))(Path, #{})), Path}
     || Path <- WithNew
    ]),
    Ordered = lists:foldl(
        fun(Path, Before) ->
            Now = WithNeeds(Path),
            Before ++ [P || P <- Sorted, is_map_key(P, Now), not lists:member(P, Before)]
        end,
        NewAlone,
        [Path || {_, Path} <- ByNeeds]
    ),
    [maps:get(Path, Steps) || Path <- Ordered ++ (Sorted -- Ordered)].

-spec names_in_file([definition()]) -> [binary()].
names_in_file(Defined) ->
    case [Class || Class <- Defined, is_binary(Class)] of
        [] -> lists:map(fun name_of/1, Defined);
        Classes -> Classes
    end.

%% Adds a file to a set of files, with all that it needs.
-spec add_needed(#{string() => [string()]}) -> fun((string(), Set) -> Set) when
    Set :: #{string() => true}.
add_needed(NeededBy) ->
    fun Add(Path, Set) ->
        case Set of
            #{Path := true} -> Set;
            #{} -> lists:foldl(Add, Set#{Path => true}, maps:get(Path, NeededBy))
        end
    end.

-spec name_of(definition()) -> binary().
name_of({protocol, Name}) -> Name;
name_of(Name) -> Name.

-spec is_loaded(definition()) -> boolean().
is_loaded({protocol, Name}) ->
    beamtalk_repl_loader_protocol:is_protocol_name(Name);
is_loaded(Name) ->
    case beamtalk_text:to_existing_atom(Name) of
        {ok, Class} -> beamtalk_class_registry:class_exists(Class);
        _ -> false
    end.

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
%% that was loaded names the class: that file was checked against the version with the error. A file
%% that was left out has nothing to fix.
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
name_old_version(#{<<"message">> := Message, <<"kind">> := ?NEEDS_MISSING} = Error, Names) ->
    Error#{
        <<"message">> := iolist_to_binary([
            Message,
            "\nThe other files were checked against the new version of ",
            lists:join(" and ", Names)
        ])
    };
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
Load the files of `Plan` one by one, in a session, or without one for `undefined`. Answers the
class maps, the errors and the loads' own warnings, such as a protocol recheck that left classes
on the old provisions (BT-5776): in the order of `Sorted`, whatever the order of the loads.

Per-file errors are returned as structured maps with path, kind, and message
so callers can handle partial failures programmatically.

A new class or protocol that can't be loaded leaves the classes that need it as they are (`missing_for/3`).
""".
-spec load_files(
    [string()],
    [load_step()],
    sources(),
    pid() | undefined,
    batch_options(),
    progress()
) ->
    {[map()], [map()], [binary()], Together :: boolean(), Stopped :: [string()]}.
load_files(Sorted, Plan, #{live := LiveSources} = Sources, SessionPid, Options, Progress) ->
    %% BT-4378: every compile of this batch carries the same `project_batch'
    %% token (merged into the compile options with the indexes), so the
    %% compiler port verifies the project scope once per load, not per file
    %% or per fan-out recompile (BT-4394).
    Modules = #{Path => own_module(Step, LiveSources) || #{path := Path} = Step <- Plan},
    Batch = new_project_batch(
        [Path || #{path := Path} <- Plan], Modules, LiveSources, Options
    ),
    Refers = #{Class => Refs || #{new := New, refers := Refs} <- Plan, Class <- New},
    {Compiled, Edits0} = compile_first(
        Plan, Refers, Modules, LiveSources, Batch, tell(compiling, Plan, Progress)
    ),
    Protocols = loaded_protocols(),
    Load = fun(Path, FileBatch, Edits) ->
        Next = beamtalk_workspace_edit_executor:next_edit(Edits),
        FileBatch1 =
            case Compiled of
                #{Path := First} -> FileBatch#{compiled_first => First#{edits => Next}};
                #{} -> FileBatch
            end,
        {Loaded, _} = Result = load_unedited(SessionPid, Path, Sources, FileBatch1),
        %% The files were compiled ahead for the module of each file (`own_module/2`), and with all
        %% protocols that were there. When a load uses another module, or takes a protocol away, as
        %% its file declares it no more, those after it are compiled again.
        AsPredicted =
            Next =/= none andalso Protocols -- loaded_protocols() =:= [] andalso
                case Compiled of
                    #{Path := This} -> beamtalk_workspace_compile_first:arrived(This);
                    #{} -> true
                end,
        Edits1 =
            case AsPredicted of
                true -> own_edits(Loaded, Next);
                false -> none
            end,
        {Result, Edits1}
    end,
    {Done, Missing, _} = each_file(
        Plan, Refers, Batch, Load, Edits0, tell(loading, Plan, Progress)
    ),
    Stopped = [Path || #{path := Path} <- Plan, not is_map_key(Path, Done)],
    %% A superclass is loaded before a new class below it, also when it refers to that.
    TooSoon = [
        {Class, Root}
     || #{path := Path, replaces := true} = Step <- Plan,
        {ok, {[_ | _] = Classes, _, _}} <- [maps:find(Path, Done)],
        Root <- missing_for(Step, Refers, Missing),
        #{name := Class} <- Classes
    ],
    StepOf = #{Path => Step || #{path := Path} = Step <- Plan},
    {Classes, Errors, Warnings} = lists:unzip3([
        name_too_soon(Step, TooSoon, What)
     || Path <- Sorted, #{Path := Step} <- [StepOf], {ok, What} <- [maps:find(Path, Done)]
    ]),
    Together = length(Plan) < 2 orelse batch_known(Batch),
    {lists:append(Classes), lists:append(Errors), lists:append(Warnings), Together, Stopped}.

%% Whether each file was compiled with what is in the others.
-spec batch_known(project_batch()) -> boolean().
batch_known(#{project_batch := Token}) ->
    beamtalk_compiler:batch_known(Token) =:= true.

%% Asks `Progress` with the number of files that are done.
-spec tell(compiling | loading, [load_step()], progress()) ->
    fun((non_neg_integer()) -> continue | stop).
tell(What, Plan, Progress) ->
    Total = length(Plan),
    fun(Done) -> Progress(What, Done, Total) end.

%% Go through the files of `Plan` with `Do`, which loads or compiles one with the options of the
%% batch, and leave out those that need a new class that failed. Answers what became of each file,
%% and what is missing at the end. `State` goes from one `Do` to the next. `Ask` is asked before each
%% file: after a `stop` nothing is done with the others, and the answer doesn't have them.
-spec each_file(
    [load_step()], #{binary() => [binary()]}, project_batch(), Do, State, Ask
) -> {#{string() => {[map()], [map()], [binary()]}}, missing(), State} when
    Do :: fun(
        (string(), project_batch(), State) -> {{{ok, [map()]} | {error, term()}, [binary()]}, State}
    ),
    Ask :: fun((non_neg_integer()) -> continue | stop).
each_file(Plan, Refers, Batch0, Do, State0, Ask) ->
    {Done, _, Missing, State} = fold_until_stop(
        Ask,
        fun(#{path := Path, new := New} = Step, {DoneAcc, Batch, MissingAcc, StateAcc}) ->
            {{Result, Warnings}, State1} =
                case {Step, missing_for(Step, Refers, MissingAcc)} of
                    {#{replaces := true}, [_ | _] = Needed} ->
                        {{{needs_missing, Needed}, []}, StateAcc};
                    _ ->
                        Do(Path, Batch, StateAcc)
                end,
            {Classes, Errors, Missing1} =
                case Result of
                    {ok, Cs} ->
                        {Cs, [], MissingAcc};
                    {needs_missing, Roots} ->
                        {
                            [],
                            [needs_missing_error(Path, Roots)],
                            maps:merge(MissingAcc, maps:from_keys(New, Roots))
                        };
                    {error, Reason} ->
                        {
                            [],
                            structured_file_errors(Path, Reason),
                            maps:merge(MissingAcc, #{Class => [Class] || Class <- New})
                        }
                end,
            Batch1 =
                case Errors of
                    [] -> Batch;
                    _ -> failed_in_batch(Path, Batch)
                end,
            {DoneAcc#{Path => {Classes, Errors, Warnings}}, Batch1, Missing1, State1}
        end,
        {#{}, Batch0, #{}, State0},
        Plan
    ),
    {Done, Missing, State}.

-spec fold_until_stop(fun((non_neg_integer()) -> continue | stop), fun((A, Acc) -> Acc), Acc, [A]) ->
    Acc.
fold_until_stop(Ask, Do, Acc0, Items) ->
    Step = fun
        Step(_Done, [], Acc) ->
            Acc;
        Step(Done, [Item | Rest], Acc) ->
            case Ask(Done) of
                continue -> Step(Done + 1, Rest, Do(Item, Acc));
                stop -> Acc
            end
    end,
    Step(0, Items, Acc0).

%% Compile all files before the first is loaded, so that nothing but the loads lies between two of
%% them. Answers the results, and the edits of the workspace that had started before.
-spec compile_first(
    [load_step()],
    #{binary() => [binary()]},
    modules(),
    #{string() => string()},
    project_batch(),
    fun((non_neg_integer()) -> continue | stop)
) ->
    {
        #{string() => beamtalk_workspace_compile_first:compiled()},
        beamtalk_workspace_edit_executor:edits()
    }.
compile_first(Plan, _Refers, _Modules, _LiveSources, _Batch, _Ask) when length(Plan) < 2 ->
    {#{}, none};
compile_first(Plan, Refers, Modules, LiveSources, Batch, Ask) ->
    %% In an edit, so that all that started before are over.
    case
        beamtalk_repl_loader_support:run_edit(
            [], fun beamtalk_workspace_edit_executor:edits/0, fun(_Refusal) -> none end
        )
    of
        %% Nobody counts the edits, so no result could be used.
        none -> {#{}, none};
        Edits -> {compile_files_first(Plan, Refers, Modules, LiveSources, Batch, Ask), Edits}
    end.

-spec compile_files_first(
    [load_step()],
    #{binary() => [binary()]},
    modules(),
    #{string() => string()},
    project_batch(),
    fun((non_neg_integer()) -> continue | stop)
) -> #{string() => beamtalk_workspace_compile_first:compiled()}.
compile_files_first(Plan, Refers, Modules, LiveSources, Batch, AskFirst) ->
    %% Once for all files: nothing is loaded here. A result from before an edit of somebody else is
    %% not used (`beamtalk_workspace_compile_first:fits/5`).
    Indexes = beamtalk_repl_compiler:build_class_indexes(),
    Compile = fun(Path, FileBatch, Pool) ->
        #{Path := Module} = Modules,
        Ask = fun() ->
            ask_for_file(Path, Module, LiveSources, Indexes, FileBatch#{batch_ahead => true})
        end,
        {Result, Pool1} = beamtalk_workspace_compile_first:compile(Path, Ask, Pool),
        case Result of
            ok -> {{{ok, []}, []}, Pool1};
            {error, _} = Error -> {{Error, []}, Pool1}
        end
    end,
    Pool0 = beamtalk_workspace_compile_first:start(
        length(Plan), erlang:system_info(schedulers_online)
    ),
    try
        {_, _, Pool} = each_file(Plan, Refers, Batch, Compile, Pool0, AskFirst),
        beamtalk_workspace_compile_first:finish(Pool)
    after
        beamtalk_workspace_compile_first:stop(Pool0)
    end.

-spec ask_for_file(string(), file_module(), #{string() => string()}, map(), map()) ->
    {ok, binary(), map(), term()} | {error, term()}.
ask_for_file(Path, FileModule, LiveSources, Indexes, Batch) ->
    maybe
        {ok, Module} ?=
            case FileModule of
                {error, _} -> FileModule;
                {_, Name} -> {ok, Name}
            end,
        {ok, Source} ?=
            case LiveSources of
                #{Path := Live} -> {ok, Live};
                #{} -> read_source(Path)
            end,
        Options = maps:merge(
            Indexes,
            maps:with(
                [
                    project_batch,
                    batch_failed,
                    batch_ahead,
                    batch_gone_classes,
                    batch_gone_files
                ],
                Batch
            )
        ),
        {SourceBin, Asked, Answer} = beamtalk_repl_compiler:ask_for_file(
            Source, Path, beamtalk_repl_loader_support:is_stdlib_path(Path), Module, Options
        ),
        {ok, SourceBin, Asked, Answer}
    end.

-spec read_source(string()) -> {ok, string()} | {error, term()}.
read_source(Path) ->
    maybe
        {ok, Binary} ?= file:read_file(Path),
        beamtalk_repl_loader_support:decode_source(Binary)
    end.

-spec loaded_protocols() -> [{binary() | file:filename() | undefined, binary()}].
loaded_protocols() ->
    [
        {maps:get(package, Protocol, undefined), Name}
     || #{name := Name} = Protocol <- beamtalk_workspace_meta:all_protocol_sources()
    ].

%% The edits that have started after the load of a file, `Next`, if that load was the only one. A
%% load that ended before it could start its edit counts as somebody else's edit: the files after
%% it are compiled again then, which is only slower.
-spec own_edits({ok, [map()]} | {error, term()}, beamtalk_workspace_edit_executor:edits()) ->
    beamtalk_workspace_edit_executor:edits().
own_edits({error, Reason}, _Next) when not is_tuple(Reason); element(1, Reason) =/= compile_error ->
    none;
own_edits(_Loaded, Next) ->
    case beamtalk_workspace_edit_executor:edits() of
        Next -> Next;
        _ -> none
    end.

%% The new classes and protocols that could not be loaded, each with those to fix for it: itself, or
%% the ones that it was left out for.
-type missing() :: #{binary() => [binary()]}.

%% The missing ones that the file needs, itself or through other new ones (`Refers`).
-spec missing_for(load_step(), #{binary() => [binary()]}, missing()) -> [binary()].
missing_for(_Step, _Refers, Missing) when map_size(Missing) =:= 0 ->
    [];
missing_for(#{refers := Refs}, Refers, Missing) ->
    Reach = fun Reach(Class, Seen) ->
        case Seen of
            #{Class := true} -> Seen;
            #{} -> lists:foldl(Reach, Seen#{Class => true}, maps:get(Class, Refers, []))
        end
    end,
    Reached = lists:foldl(Reach, #{}, Refs),
    lists:usort(lists:append(maps:values(maps:with(maps:keys(Reached), Missing)))).

%% Say in the first error of a new class which changed ones run already and need it.
-spec name_too_soon(load_step(), [{string() | binary(), binary()}], Done) -> Done when
    Done :: {[map()], [map()], [binary()]}.
name_too_soon(#{new := New}, TooSoon, {Classes, [Error | Errors], Warnings}) ->
    #{<<"message">> := Message} = Error,
    Notes = [
        ["\n", Class, " is loaded and needs ", Root, "; fix it and sync again"]
     || {Class, Root} <- TooSoon, lists:member(Root, New)
    ],
    {Classes, [Error#{<<"message">> := iolist_to_binary([Message, Notes])} | Errors], Warnings};
name_too_soon(_Step, _TooSoon, Done) ->
    Done.

%% The class that runs goes on as it is: its new code would fail as soon as it needs the class.
-spec needs_missing_error(string(), [binary()]) -> map().
needs_missing_error(Path, Needed) ->
    #{
        <<"path">> => beamtalk_native_text:from_native(Path),
        <<"kind">> => ?NEEDS_MISSING,
        <<"message">> => iolist_to_binary([
            "Not loaded: it needs ",
            lists:join(" and ", Needed),
            ", which could not be loaded. What was loaded before stays; fix ",
            lists:join(" and ", Needed),
            " and sync again"
        ])
    }.

%% Somebody can edit a class of the file while the sync compiles or loads others (BT-7305). An edit
%% from before the sync gives way to a file that changed, and is kept when only another file did.
%% So does this one, and the answer says which. A load that finds an edit loads nothing, so it is
%% done again, with the source that counts now.
-spec load_unedited(pid() | undefined, string(), sources(), project_batch()) ->
    {{ok, [map()]} | {error, term()}, [binary()]}.
load_unedited(SessionPid, Path, Sources, Batch) ->
    #{live := Live, live_first := LiveFirst, tracked := #{Path := Tracked} = AllTracked} = Sources,
    case load_file(SessionPid, Path, Live, Batch#{tracked_sources => Tracked}) of
        {{error, edited_meanwhile}, _} ->
            Definitions = [Definition || {Definition, _} <- Tracked],
            Now = beamtalk_repl_loader_support:tracked_sources(Definitions),
            {Live1, Outcome} =
                case lists:member(Path, LiveFirst) of
                    true ->
                        {
                            maps:merge(maps:remove(Path, Live), unsaved_sources([Path])),
                            <<"That version was kept">>
                        };
                    false ->
                        {Live, <<
                            "Its file had changed too, and the version in the file was loaded. "
                            "`Workspace changes` lists the edits that are not in the file"
                        >>}
                end,
            New = [
                iolist_to_binary([
                    name_of(D),
                    case After =:= undefined orelse After =:= [] of
                        true ->
                            <<
                                " was removed from the workspace while this sync ran. "
                                "Its file was loaded all the same, with what it defines"
                            >>;
                        false ->
                            [<<" was changed in the workspace while this sync ran. ">>, Outcome]
                    end
                ])
             || {{D, Before}, {D, After}} <- lists:zip(Tracked, Now), Before =/= After
            ],
            {Result, Warnings} = load_unedited(
                SessionPid,
                Path,
                Sources#{live := Live1, tracked := AllTracked#{Path := Now}},
                Batch
            ),
            case Result of
                {ok, _} -> {Result, lists:usort(New ++ Warnings)};
                %% The edited version is still the loaded one.
                {error, _} -> {Result, Warnings}
            end;
        Loaded ->
            Loaded
    end.

%% Class indexes are built for each file of a session, so that later files can refer to
%% classes loaded earlier (such as test files to their fixtures).
-spec load_file(pid() | undefined, string(), #{string() => string()}, project_batch()) ->
    {{ok, [map()]} | {error, term()}, [binary()]}.
load_file(undefined, Path, LiveSources, Batch) ->
    beamtalk_refactor_support:collect_changelog_warnings(fun() ->
        case LiveSources of
            #{Path := Source} ->
                beamtalk_repl_loader_reload:reload_class_source(Source, Path, Batch);
            #{} ->
                beamtalk_repl_loader_reload:reload_class_file(Path, undefined, Batch)
        end
    end);
load_file(SessionPid, Path, LiveSources, Batch) when not is_map_key(Path, LiveSources) ->
    Indexes = beamtalk_repl_compiler:build_class_indexes(),
    case beamtalk_repl_shell:load_file(SessionPid, Path, maps:merge(Indexes, Batch)) of
        {ok, Classes, Warnings} -> {{ok, Classes}, Warnings};
        {error, _} = Error -> {Error, []}
    end;
load_file(_SessionPid, Path, LiveSources, Batch) ->
    case load_file(undefined, Path, LiveSources, Batch) of
        {{ok, _}, _} = Loaded -> Loaded;
        {{error, _} = Error, _Warnings} -> {Error, []}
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
    [string()], modules(), #{string() => string()}, batch_options()
) -> project_batch().
new_project_batch(Files, Modules, LiveSources, #{load_wait := LoadWait, gone := Gone}) ->
    Token = integer_to_binary(erlang:unique_integer([positive])),
    ok = send_interfaces(Token, Files, Modules, LiveSources),
    Gone#{
        project_batch => Token,
        batch_failed => [],
        load_wait => LoadWait,
        %% The load has them among its files, or loads them at its end.
        users_later => true,
        report_warnings => true
    }.

%% Without them each file is compiled against what is loaded, which is right for one alone.
-spec send_interfaces(binary(), [string()], modules(), #{string() => string()}) -> ok.
send_interfaces(_Token, Files, _Modules, _LiveSources) when length(Files) < 2 ->
    ok;
send_interfaces(Token, Files, Modules, LiveSources) ->
    BatchFiles = [batch_file(P, maps:get(P, Modules), LiveSources) || P <- Files],
    case beamtalk_compiler:batch_interfaces(Token, BatchFiles) of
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

-spec batch_file(string(), file_module(), #{string() => string()}) ->
    beamtalk_compiler:batch_file().
batch_file(Path, Module, LiveSources) ->
    File0 = #{path => beamtalk_native_text:from_native(Path)},
    File =
        case LiveSources of
            #{Path := Source} ->
                File0#{source => beamtalk_repl_loader_support:encode_source(Source)};
            #{} ->
                File0
        end,
    case Module of
        {usual, Name} when is_binary(Name) -> File#{module_name => Name};
        {other, Name} -> File#{module_name => Name, other_module => true};
        %% The load of the file gives the error.
        _ -> File
    end.

%% The module that the load of a file compiles it into: the usual one, which the path of the file
%% gives (`undefined` for a file outside the project), or another one. A class with a new name in its
%% file gets another one, as the old class stays in the usual one (`beamtalk_repl_module_owner`), and
%% keeps it until the workspace starts again.
-type file_module() :: {usual, binary() | undefined} | {other, binary()} | {error, term()}.
-type modules() :: #{string() => file_module()}.

%% It is asked before the first load, and an earlier load can change it, such as when two classes
%% change places. `beamtalk_workspace_compile_first:arrived/1` tells.
-spec own_module(load_step(), #{string() => string()}) -> file_module().
own_module(#{path := Path, defined := InFile}, LiveSources) ->
    Defined =
        case LiveSources of
            %% An unsaved source has the names that its classes have now.
            #{Path := _} -> lists:map(fun now_named/1, InFile);
            #{} -> InFile
        end,
    case beamtalk_repl_loader_reload:compute_package_module_name(Path) of
        {ok, Usual} when is_binary(Usual), Defined =/= [] ->
            case beamtalk_repl_module_owner:module_for(Usual, Defined, [], Path) of
                Usual -> {usual, Usual};
                Module -> {other, Module}
            end;
        {ok, Usual} ->
            {usual, Usual};
        {error, _} = Error ->
            Error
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
    collect_load_warnings(Classes, []).

%% A class whose file moved, or that came from another package, takes the place of itself: nothing is
%% said when it was in one of the modules `Gone`.
-spec collect_load_warnings([map()], [module()]) -> [binary()].
collect_load_warnings(Classes, Gone) ->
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
     || {ClassName, OldModule, NewModule} <- Collisions, not lists:member(OldModule, Gone)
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
    non_neg_integer(),
    [binary()]
) -> binary().
build_incremental_summary(
    ChangedCount, TotalFiles, UnchangedCount, DeletedCount, FailedCount, StoppedCount, ReloadedDeps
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
                {FailedCount, "failed"},
                {StoppedCount, "left when stopped"}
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
