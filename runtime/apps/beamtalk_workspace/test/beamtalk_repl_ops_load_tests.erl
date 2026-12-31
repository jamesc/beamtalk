%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_load_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
EUnit tests for beamtalk_repl_ops_load module.

Tests the load-project helpers: find_bt_files, extract_bt_class_infos,
sort_bt_files_by_deps, and structured_file_errors. These are pure
filesystem/parsing functions that do not require a running REPL workspace.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Helpers
%%====================================================================

%% Write a file to a temp directory for testing.
write_temp_file(Dir, Name, Content) ->
    Path = filename:join(Dir, Name),
    ok = file:write_file(Path, Content),
    Path.

%% Create a fresh temp directory for a test using a relative path.
%% Relative directories work cross-platform and avoid POSIX /tmp assumptions.
make_temp_dir() ->
    Base = "bt_ops_load_test_" ++ beamtalk_test_unique:id(),
    ok = file:make_dir(Base),
    Base.

%% Delete a temp directory and all its contents recursively.
rm_temp_dir(Dir) ->
    case file:list_dir(Dir) of
        {ok, Entries} ->
            lists:foreach(
                fun(F) ->
                    Path = filename:join(Dir, F),
                    case filelib:is_dir(Path) of
                        true -> rm_temp_dir(Path);
                        false -> file:delete(Path)
                    end
                end,
                Entries
            ),
            file:del_dir(Dir);
        {error, _} ->
            ok
    end.

%%====================================================================
%% find_bt_files/1
%%====================================================================

find_bt_files_empty_dir_test() ->
    Dir = make_temp_dir(),
    try
        ?assertEqual([], beamtalk_workspace_project_files:find_bt_files(Dir))
    after
        rm_temp_dir(Dir)
    end.

find_bt_files_nonexistent_dir_test() ->
    Missing = "missing_bt_ops_load_test_dir_" ++ beamtalk_test_unique:id(),
    ?assertEqual([], beamtalk_workspace_project_files:find_bt_files(Missing)).

find_bt_files_finds_bt_files_test() ->
    Dir = make_temp_dir(),
    try
        write_temp_file(Dir, "a.bt", <<"Object subclass: A">>),
        write_temp_file(Dir, "b.bt", <<"A subclass: B">>),
        write_temp_file(Dir, "readme.md", <<"docs">>),
        Found = beamtalk_workspace_project_files:find_bt_files(Dir),
        ?assertEqual(2, length(Found)),
        ?assert(lists:any(fun(F) -> lists:suffix("a.bt", F) end, Found)),
        ?assert(lists:any(fun(F) -> lists:suffix("b.bt", F) end, Found))
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% extract_bt_class_infos/1 (BT-4861: real parser, not a regex)
%%====================================================================

extract_bt_class_infos_simple_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(
            Dir, "counter.bt", <<"Object subclass: Counter\n  state: count = 0\n">>
        ),
        ?assertEqual(
            [{<<"Counter">>, <<"Object">>}],
            beamtalk_workspace_project_files:extract_bt_class_infos(Path)
        )
    after
        rm_temp_dir(Dir)
    end.

extract_bt_class_infos_no_class_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(Dir, "empty.bt", <<"// just a comment\n">>),
        ?assertEqual([], beamtalk_workspace_project_files:extract_bt_class_infos(Path))
    after
        rm_temp_dir(Dir)
    end.

extract_bt_class_infos_missing_file_test() ->
    ?assertEqual([], beamtalk_workspace_project_files:extract_bt_class_infos("/no/such/file.bt")).

%% A `X subclass: Y' example in a doc comment above the real header must not
%% be mistaken for the declaration (stdlib/src/reactive_subprocess.bt shape).
extract_bt_class_infos_ignores_doc_comment_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(
            Dir,
            "reactive.bt",
            <<
                "/// Example:\n"
                "///   Actor subclass: MyDelegate\n"
                "typed Actor subclass: Reactive\n"
            >>
        ),
        ?assertEqual(
            [{<<"Reactive">>, <<"Actor">>}],
            beamtalk_workspace_project_files:extract_bt_class_infos(Path)
        )
    after
        rm_temp_dir(Dir)
    end.

extract_bt_class_infos_multiple_classes_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(
            Dir, "two.bt", <<"Object subclass: One\n\nOne subclass: Two\n">>
        ),
        ?assertEqual(
            [{<<"One">>, <<"Object">>}, {<<"Two">>, <<"One">>}],
            beamtalk_workspace_project_files:extract_bt_class_infos(Path)
        )
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% sort_bt_files_by_deps/1
%%====================================================================

sort_bt_files_empty_test() ->
    ?assertEqual([], beamtalk_workspace_project_sync:sort_bt_files_by_deps([])).

sort_bt_files_superclass_before_subclass_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        PathA = write_temp_file(Dir, "a.bt", <<"Object subclass: A">>),
        PathB = write_temp_file(Dir, "b.bt", <<"A subclass: B">>),
        %% Provide in "wrong" order — B before A; sort must reorder so A loads first.
        Sorted = beamtalk_workspace_project_sync:sort_bt_files_by_deps([PathB, PathA]),
        ?assertEqual([PathA, PathB], Sorted)
    after
        rm_temp_dir(Dir)
    end.

%% BT-6964: a class has the methods of the protocols it uses.
sort_bt_files_protocol_before_user_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        User = write_temp_file(Dir, "a.bt", <<"Object subclass: A\n  uses: Greets\n">>),
        Greets = write_temp_file(
            Dir, "greets.bt", <<"Protocol define: Greets\n  hi -> Integer => 1\n">>
        ),
        ?assertEqual(
            [Greets, User], beamtalk_workspace_project_sync:sort_bt_files_by_deps([User, Greets])
        )
    after
        rm_temp_dir(Dir)
    end.

sort_bt_files_independent_files_stable_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        %% Both files declare a direct Object subclass (superclass is outside the project).
        %% Neither depends on the other, so input order should be preserved.
        PathA = write_temp_file(Dir, "a.bt", <<"Object subclass: A">>),
        PathB = write_temp_file(Dir, "b.bt", <<"Object subclass: B">>),
        Sorted = beamtalk_workspace_project_sync:sort_bt_files_by_deps([PathA, PathB]),
        ?assertEqual([PathA, PathB], Sorted)
    after
        rm_temp_dir(Dir)
    end.

%% BT-4861 regression: the doc comment's `Actor subclass: MyDelegate' used to
%% be read as the file's header, so `late.bt' (a subclass of Base) was seen as
%% a subclass of the unrelated Actor and loaded before `base.bt'.
sort_bt_files_ignores_doc_comment_header_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        PathLate = write_temp_file(
            Dir,
            "late.bt",
            <<
                "/// Usage:\n"
                "///   Actor subclass: MyDelegate\n"
                "Base subclass: Late\n"
            >>
        ),
        PathBase = write_temp_file(Dir, "base.bt", <<"Object subclass: Base">>),
        ?assertEqual(
            [PathBase, PathLate],
            beamtalk_workspace_project_sync:sort_bt_files_by_deps([PathLate, PathBase])
        )
    after
        rm_temp_dir(Dir)
    end.

%% BT-4861 regression: only the first class in a file used to be registered, so
%% a dependency on the file's second class was invisible to the sort.
sort_bt_files_multiple_classes_per_file_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        PathUser = write_temp_file(Dir, "user.bt", <<"Beta subclass: User">>),
        PathPair = write_temp_file(
            Dir, "pair.bt", <<"Object subclass: Alpha\n\nAlpha subclass: Beta\n">>
        ),
        ?assertEqual(
            [PathPair, PathUser],
            beamtalk_workspace_project_sync:sort_bt_files_by_deps([PathUser, PathPair])
        )
    after
        rm_temp_dir(Dir)
    end.

sort_bt_files_cycle_keeps_original_order_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        PathA = write_temp_file(Dir, "a.bt", <<"B subclass: A">>),
        PathB = write_temp_file(Dir, "b.bt", <<"A subclass: B">>),
        ?assertEqual(
            [PathA, PathB],
            beamtalk_workspace_project_sync:sort_bt_files_by_deps([PathA, PathB])
        )
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% structured_file_errors/2
%%====================================================================

structured_file_errors_compile_diagnostics_test() ->
    Diags = [
        #{message => <<"undefined variable 'x'">>, line => 5, hint => <<"Did you mean 'self'?">>},
        #{message => <<"unexpected token">>}
    ],
    Result = beamtalk_workspace_project_sync:structured_file_errors(
        "/src/Broken.bt", {compile_error, Diags}
    ),
    ?assertEqual(2, length(Result)),
    [E1, E2] = Result,
    ?assertEqual(<<"/src/Broken.bt">>, maps:get(<<"path">>, E1)),
    ?assertEqual(<<"compile_error">>, maps:get(<<"kind">>, E1)),
    ?assertEqual(<<"undefined variable 'x'">>, maps:get(<<"message">>, E1)),
    ?assertEqual(5, maps:get(<<"line">>, E1)),
    ?assertEqual(<<"Did you mean 'self'?">>, maps:get(<<"hint">>, E1)),
    %% Second diagnostic has no line or hint.
    ?assertEqual(<<"unexpected token">>, maps:get(<<"message">>, E2)),
    ?assertEqual(error, maps:find(<<"line">>, E2)),
    ?assertEqual(error, maps:find(<<"hint">>, E2)).

structured_file_errors_binary_diagnostic_test() ->
    Result = beamtalk_workspace_project_sync:structured_file_errors(
        "/src/Bad.bt", {compile_error, [<<"raw error text">>]}
    ),
    ?assertEqual(1, length(Result)),
    [E] = Result,
    ?assertEqual(<<"raw error text">>, maps:get(<<"message">>, E)).

structured_file_errors_non_compile_error_test() ->
    Result = beamtalk_workspace_project_sync:structured_file_errors(
        "/src/Missing.bt", {file_not_found, "/src/Missing.bt"}
    ),
    ?assertEqual(1, length(Result)),
    [E] = Result,
    ?assertEqual(<<"/src/Missing.bt">>, maps:get(<<"path">>, E)),
    ?assertEqual(<<"file_not_found">>, maps:get(<<"kind">>, E)).

structured_file_errors_beamtalk_string_message_test() ->
    %% BT-4332: #beamtalk_error{} messages are Beamtalk Strings
    %% ({beamtalk_string, Bin}); the wire map must carry binaries or the
    %% raw json:encode in the load-project reply fails the whole load.
    Err = beamtalk_error:with_message(
        beamtalk_error:new(internal_error, 'Workspace'),
        {beamtalk_string, <<"boom">>}
    ),
    Result = beamtalk_workspace_project_sync:structured_file_errors("/src/X.bt", Err),
    ?assertEqual(1, length(Result)),
    [E] = Result,
    ?assertEqual(<<"boom">>, maps:get(<<"message">>, E)),
    ?assert(is_binary(iolist_to_binary(json:encode(E)))).

%%====================================================================
%% format_collision_warning/3
%%====================================================================

format_collision_warning_with_packages_test() ->
    %% When both modules are package-qualified, the warning should include a hint.
    Result = beamtalk_workspace_project_sync:format_collision_warning(
        'Parser', 'bt@json@parser', 'bt@xml@parser'
    ),
    ?assert(binary:match(Result, <<"Class 'Parser' redefined">>) =/= nomatch),
    ?assert(binary:match(Result, <<"json@Parser">>) =/= nomatch),
    ?assert(binary:match(Result, <<"xml@Parser">>) =/= nomatch),
    ?assert(binary:match(Result, <<"to be explicit">>) =/= nomatch).

format_collision_warning_without_packages_test() ->
    %% When modules aren't package-qualified, no hint is added.
    Result = beamtalk_workspace_project_sync:format_collision_warning(
        'Counter', 'bt@counter', 'bt@counter_v2'
    ),
    ?assert(binary:match(Result, <<"Class 'Counter' redefined">>) =/= nomatch),
    %% No qualified name hint when there's no second @ segment
    ?assertEqual(nomatch, binary:match(Result, <<"to be explicit">>)).

%%====================================================================
%% classify_files_by_change/2
%%====================================================================

%% As a sync finds the files.
found(Paths) ->
    [
        #{
            path => Path,
            mtime => beamtalk_workspace_project_files:get_file_mtime(Path),
            is_link => false
        }
     || Path <- Paths
    ].

classify_files_all_new_test() ->
    %% No previous mtimes — all files should be classified as changed.
    Files = ["/src/a.bt", "/src/b.bt"],
    {Changed, Unchanged, Deleted} =
        beamtalk_workspace_project_sync:classify_files_by_change(found(Files), #{}),
    ?assertEqual(2, length(Changed)),
    ?assertEqual(0, length(Unchanged)),
    ?assertEqual(0, length(Deleted)).

classify_files_unchanged_test() ->
    %% When mtimes match, files are unchanged.
    Dir = make_temp_dir(),
    try
        PathA = write_temp_file(Dir, "a.bt", <<"Object subclass: A">>),
        PathB = write_temp_file(Dir, "b.bt", <<"Object subclass: B">>),
        MtimeA = beamtalk_workspace_project_files:get_file_mtime(PathA),
        MtimeB = beamtalk_workspace_project_files:get_file_mtime(PathB),
        PrevMtimes = #{PathA => MtimeA, PathB => MtimeB},
        {Changed, Unchanged, Deleted} =
            beamtalk_workspace_project_sync:classify_files_by_change(
                found([PathA, PathB]), PrevMtimes
            ),
        ?assertEqual(0, length(Changed)),
        ?assertEqual(2, length(Unchanged)),
        ?assertEqual(0, length(Deleted))
    after
        rm_temp_dir(Dir)
    end.

%% BT-6964: a file written again in the second of its last load has the same time.
classify_files_same_second_test() ->
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(Dir, "a.bt", <<"Object subclass: A">>),
        Now = calendar:local_time(),
        ok = file:change_time(Path, Now),
        Stamp = beamtalk_workspace_project_files:file_stamp(Path),
        Classify = fun() ->
            beamtalk_workspace_project_sync:classify_files_by_change(
                found([Path]), #{Path => Stamp}
            )
        end,
        ?assertEqual({[], [Path], []}, Classify()),
        Path = write_temp_file(Dir, "a.bt", <<"Object subclass: B">>),
        ok = file:change_time(Path, Now),
        ?assertEqual({[Path], [], []}, Classify())
    after
        rm_temp_dir(Dir)
    end.

%% The content is read only while the time is not enough.
settled_stamp_test() ->
    Old = {{2020, 1, 1}, {0, 0, 0}},
    ?assertEqual(Old, beamtalk_workspace_project_files:settled_stamp({recent, Old, <<"h">>})),
    ?assertEqual(Old, beamtalk_workspace_project_files:settled_stamp(Old)),
    Recent = {recent, calendar:local_time(), <<"h">>},
    ?assertEqual(Recent, beamtalk_workspace_project_files:settled_stamp(Recent)),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(Dir, "a.bt", <<"Object subclass: A">>),
        ok = file:change_time(Path, Old),
        ?assertEqual(Old, beamtalk_workspace_project_files:file_stamp(Path))
    after
        rm_temp_dir(Dir)
    end.

classify_files_deleted_test() ->
    %% Files in PreviousMtimes but not in current list are deleted.
    Dir = make_temp_dir(),
    try
        PathA = write_temp_file(Dir, "a.bt", <<"Object subclass: A">>),
        MtimeA = beamtalk_workspace_project_files:get_file_mtime(PathA),
        PrevMtimes = #{
            PathA => MtimeA,
            "/src/deleted.bt" => {{2025, 1, 1}, {0, 0, 0}}
        },
        {Changed, Unchanged, Deleted} =
            beamtalk_workspace_project_sync:classify_files_by_change(found([PathA]), PrevMtimes),
        ?assertEqual(0, length(Changed)),
        ?assertEqual(1, length(Unchanged)),
        ?assertEqual(1, length(Deleted)),
        ?assertEqual(["/src/deleted.bt"], Deleted)
    after
        rm_temp_dir(Dir)
    end.

classify_files_mixed_test() ->
    %% Mix of new, changed, unchanged, and deleted files.
    Dir = make_temp_dir(),
    try
        PathA = write_temp_file(Dir, "a.bt", <<"Object subclass: A">>),
        PathB = write_temp_file(Dir, "b.bt", <<"Object subclass: B">>),
        PathC = write_temp_file(Dir, "c.bt", <<"Object subclass: C">>),
        MtimeA = beamtalk_workspace_project_files:get_file_mtime(PathA),
        PrevMtimes = #{
            PathA => MtimeA,
            %% b.bt has a stale mtime — will be detected as changed
            PathB => {{2020, 1, 1}, {0, 0, 0}},
            %% deleted.bt is not in current files
            "/src/deleted.bt" => {{2025, 1, 1}, {0, 0, 0}}
        },
        %% c.bt is new (not in PrevMtimes)
        {Changed, Unchanged, Deleted} =
            beamtalk_workspace_project_sync:classify_files_by_change(
                found([PathA, PathB, PathC]), PrevMtimes
            ),
        ?assertEqual(1, length(Unchanged)),
        ?assert(lists:member(PathA, Unchanged)),
        ?assertEqual(2, length(Changed)),
        ?assert(lists:member(PathB, Changed)),
        ?assert(lists:member(PathC, Changed)),
        ?assertEqual(1, length(Deleted)),
        ?assertEqual(["/src/deleted.bt"], Deleted)
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% filter_mtimes_under_project/3
%%====================================================================

filter_mtimes_under_project_basic_test() ->
    %% Files under the project root are kept; files outside are dropped.
    Mtimes = #{
        "/projects/foo/src/a.bt" => {{2026, 4, 26}, {0, 0, 0}},
        "/projects/foo/src/b.bt" => {{2026, 4, 26}, {0, 0, 0}},
        "/projects/bar/src/c.bt" => {{2026, 4, 26}, {0, 0, 0}}
    },
    Filtered = beamtalk_workspace_project_sync:filter_mtimes_under_project(
        Mtimes, "/projects/foo", []
    ),
    ?assertEqual(2, maps:size(Filtered)),
    ?assert(maps:is_key("/projects/foo/src/a.bt", Filtered)),
    ?assert(maps:is_key("/projects/foo/src/b.bt", Filtered)),
    ?assertNot(maps:is_key("/projects/bar/src/c.bt", Filtered)).

filter_mtimes_under_project_prefix_boundary_test() ->
    %% A path that shares a string prefix with the project root but lies in
    %% a different directory must NOT match — `/projects/foobar` is not a
    %% child of `/projects/foo`.
    Mtimes = #{
        "/projects/foo/src/a.bt" => {{2026, 4, 26}, {0, 0, 0}},
        "/projects/foobar/src/c.bt" => {{2026, 4, 26}, {0, 0, 0}}
    },
    Filtered = beamtalk_workspace_project_sync:filter_mtimes_under_project(
        Mtimes, "/projects/foo", []
    ),
    ?assertEqual(1, maps:size(Filtered)),
    ?assert(maps:is_key("/projects/foo/src/a.bt", Filtered)),
    ?assertNot(maps:is_key("/projects/foobar/src/c.bt", Filtered)).

filter_mtimes_under_project_trailing_slash_test() ->
    %% A trailing slash on the project root must be tolerated.
    Mtimes = #{
        "/projects/foo/src/a.bt" => {{2026, 4, 26}, {0, 0, 0}},
        "/projects/bar/src/b.bt" => {{2026, 4, 26}, {0, 0, 0}}
    },
    Filtered = beamtalk_workspace_project_sync:filter_mtimes_under_project(
        Mtimes, "/projects/foo/", []
    ),
    ?assertEqual(1, maps:size(Filtered)),
    ?assert(maps:is_key("/projects/foo/src/a.bt", Filtered)).

filter_mtimes_under_project_empty_test() ->
    %% Empty input map yields empty output.
    ?assertEqual(
        #{},
        beamtalk_workspace_project_sync:filter_mtimes_under_project(#{}, "/projects/foo", [])
    ).

filter_mtimes_under_project_no_matches_test() ->
    %% No files under the root → empty result.
    Mtimes = #{
        "/other/a.bt" => {{2026, 4, 26}, {0, 0, 0}},
        "/elsewhere/b.bt" => {{2026, 4, 26}, {0, 0, 0}}
    },
    ?assertEqual(
        #{},
        beamtalk_workspace_project_sync:filter_mtimes_under_project(Mtimes, "/projects/foo", [])
    ).

filter_mtimes_under_project_keeps_test_dir_test() ->
    %% Test files under the project root are still scoped in.
    %% (Scoping out test/ when include_tests=false is the caller's
    %% responsibility — this helper only filters by project root.)
    Mtimes = #{
        "/projects/foo/src/a.bt" => {{2026, 4, 26}, {0, 0, 0}},
        "/projects/foo/test/b.bt" => {{2026, 4, 26}, {0, 0, 0}}
    },
    Filtered = beamtalk_workspace_project_sync:filter_mtimes_under_project(
        Mtimes, "/projects/foo", []
    ),
    ?assertEqual(2, maps:size(Filtered)).

%% BT-7291: a tracked file that has become a link to a file outside, or whose folder has, is
%% not the project's, although the scan finds it.
filter_mtimes_under_project_link_outside_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        Project = filename:join(Dir, "project"),
        Src = filename:join(Project, "src"),
        Outside = filename:join(Dir, "outside"),
        ok = filelib:ensure_path(Src),
        ok = filelib:ensure_path(Outside),
        Kept = write_temp_file(Src, "kept.bt", <<"k">>),
        Target = write_temp_file(Outside, "out.bt", <<"o">>),
        ok = file:make_symlink(Target, filename:join(Src, "file_link.bt")),
        ok = file:make_symlink(Outside, filename:join(Src, "folder_link")),
        #{files := Found} = beamtalk_workspace_project_files:scan(Src, ".bt"),
        ?assertEqual(
            [
                {filename:join(Src, "file_link.bt"), true},
                {filename:join(Src, "folder_link/out.bt"), false},
                {Kept, false}
            ],
            lists:sort([{P, L} || #{path := P, is_link := L} <- Found])
        ),
        Mtimes = #{P => M || #{path := P, mtime := M} <- Found},
        ?assertEqual(
            [Kept],
            maps:keys(
                beamtalk_workspace_project_sync:filter_mtimes_under_project(Mtimes, Project, Found)
            )
        )
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% scan/2
%%====================================================================

%% The order of loading depends on it: that of `filelib:fold_files/5`, as before BT-7291.
scan_order_and_times_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        Names = [
            "b.bt",
            "a.bt",
            "m/z.bt",
            "m/a.bt",
            "m/n/q.bt",
            "c/x.bt",
            "c.txt",
            "m/y.erl",
            "d.bt/e.bt"
        ],
        [
            begin
                Path = filename:join(Dir, Name),
                ok = filelib:ensure_dir(Path),
                ok = file:write_file(Path, Name)
            end
         || Name <- Names
        ],
        ok = file:make_symlink(filename:join(Dir, "m"), filename:join(Dir, "linked")),
        ok = file:make_symlink(filename:join(Dir, "a.bt"), filename:join(Dir, "link.bt")),
        ok = file:make_symlink(filename:join(Dir, "gone"), filename:join(Dir, "broken.bt")),
        #{files := Found, left_out := []} = beamtalk_workspace_project_files:scan(Dir, ".bt"),
        ?assertEqual(
            filelib:fold_files(Dir, "\\.bt$", true, fun(F, Acc) -> [F | Acc] end, []),
            [P || #{path := P} <- Found]
        ),
        ?assertEqual(11, length(Found)),
        [
            ?assertEqual(beamtalk_workspace_project_files:get_file_mtime(P), M)
         || #{path := P, mtime := M} <- Found
        ]
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% get_file_mtime/1
%%====================================================================

get_file_mtime_existing_file_test() ->
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(Dir, "test.bt", <<"hello">>),
        Mtime = beamtalk_workspace_project_files:get_file_mtime(Path),
        %% Mtime should be a valid datetime tuple
        ?assertMatch({{_, _, _}, {_, _, _}}, Mtime),
        %% Should not be the zero tuple
        ?assertNotEqual({{0, 0, 0}, {0, 0, 0}}, Mtime)
    after
        rm_temp_dir(Dir)
    end.

get_file_mtime_missing_file_test() ->
    Mtime = beamtalk_workspace_project_files:get_file_mtime("/no/such/file.bt"),
    ?assertEqual({{0, 0, 0}, {0, 0, 0}}, Mtime).

%%====================================================================
%% find_erl_files/2
%%====================================================================

find_erl_files_nonexistent_dir_test() ->
    Missing = "missing_native_test_" ++ beamtalk_test_unique:id(),
    ?assertEqual([], beamtalk_workspace_project_files:find_erl_files(Missing, false)).

find_erl_files_empty_dir_test() ->
    Dir = make_temp_dir(),
    try
        ?assertEqual([], beamtalk_workspace_project_files:find_erl_files(Dir, false))
    after
        rm_temp_dir(Dir)
    end.

find_erl_files_finds_erl_only_test() ->
    Dir = make_temp_dir(),
    try
        write_temp_file(Dir, "my_mod.erl", <<"-module(my_mod).">>),
        write_temp_file(Dir, "readme.md", <<"docs">>),
        write_temp_file(Dir, "something.bt", <<"Object subclass: X">>),
        Found = beamtalk_workspace_project_files:find_erl_files(Dir, false),
        ?assertEqual(1, length(Found)),
        ?assert(lists:any(fun(F) -> lists:suffix("my_mod.erl", F) end, Found))
    after
        rm_temp_dir(Dir)
    end.

find_erl_files_skips_test_dir_test() ->
    Dir = make_temp_dir(),
    try
        write_temp_file(Dir, "my_mod.erl", <<"-module(my_mod).">>),
        TestDir = filename:join(Dir, "test"),
        ok = file:make_dir(TestDir),
        write_temp_file(TestDir, "my_mod_tests.erl", <<"-module(my_mod_tests).">>),
        %% include_tests=false: native/test/ helpers are excluded.
        Found = beamtalk_workspace_project_files:find_erl_files(Dir, false),
        ?assertEqual(1, length(Found)),
        ?assert(lists:any(fun(F) -> lists:suffix("my_mod.erl", F) end, Found)),
        %% Test file should not be included.
        ?assertNot(lists:any(fun(F) -> lists:suffix("my_mod_tests.erl", F) end, Found))
    after
        rm_temp_dir(Dir)
    end.

%% include_tests=true MUST include native/test/ helpers so a `.bt`
%% test can drive them via `(Erlang <helper>) <msg>` on the test-load path.
find_erl_files_includes_test_dir_when_flag_set_test() ->
    Dir = make_temp_dir(),
    try
        write_temp_file(Dir, "my_mod.erl", <<"-module(my_mod).">>),
        TestDir = filename:join(Dir, "test"),
        ok = file:make_dir(TestDir),
        write_temp_file(TestDir, "my_helper.erl", <<"-module(my_helper).">>),
        Found = beamtalk_workspace_project_files:find_erl_files(Dir, true),
        ?assertEqual(2, length(Found)),
        ?assert(lists:any(fun(F) -> lists:suffix("my_mod.erl", F) end, Found)),
        %% Test helper IS included when the flag is set.
        ?assert(lists:any(fun(F) -> lists:suffix("my_helper.erl", F) end, Found))
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% compile_native_erl_files/2
%%====================================================================

compile_native_erl_files_empty_test() ->
    {Errors, Count} = beamtalk_workspace_native_build:compile_native_erl_files([], "."),
    ?assertEqual([], Errors),
    ?assertEqual(0, Count).

compile_native_erl_files_valid_module_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        ErlSrc = <<
            "-module(bt_native_test_valid_mod).\n"
            "-export([hello/0]).\n"
            "hello() -> world.\n"
        >>,
        ErlPath = write_temp_file(NativeDir, "bt_native_test_valid_mod.erl", ErlSrc),
        {Errors, Count} = beamtalk_workspace_native_build:compile_native_erl_files([ErlPath], Dir),
        ?assertEqual([], Errors),
        ?assertEqual(1, Count),
        %% Module should be loadable and callable.
        ?assertEqual(world, bt_native_test_valid_mod:hello()),
        %% Cleanup: purge test module.
        beamtalk_test_module:unload(bt_native_test_valid_mod)
    after
        rm_temp_dir(Dir)
    end.

%% No `ClassLoaded` comes for an Erlang module, and the IDE marks test results as old by this.
compile_native_erl_files_announces_test() ->
    beamtalk_test_boot:ensure_server(beamtalk_announcements),
    Dir = make_temp_dir(),
    Mod = bt_native_test_announced_mod,
    Source = <<"-module(bt_native_test_announced_mod).\n-export([a/0]).\na() -> ">>,
    Load = fun(Value) ->
        File = "bt_native_test_announced_mod.erl",
        ErlPath = write_temp_file(Dir, File, <<Source/binary, Value/binary, ".\n">>),
        {[], 1} = beamtalk_workspace_native_build:compile_native_erl_files([ErlPath], Dir)
    end,
    Announced = fun() ->
        receive
            {beamtalk_announcement, _, 'NativeModuleLoaded', _, #{module := Mod} = Event} ->
                maps:get(replaced, Event)
        after 2000 -> none
        end
    end,
    ok = beamtalk_repl_subscriptions:subscribe(classes, self()),
    try
        Load(<<"1">>),
        ?assertEqual(false, Announced()),
        %% The same code again, as with each load of the tests, is no news. The next one that
        %% comes is of the load after it.
        Load(<<"1">>),
        Load(<<"2">>),
        ?assertEqual(true, Announced()),
        ?assertEqual(2, Mod:a()),
        receive
            {beamtalk_announcement, _, 'NativeModuleLoaded', _, #{module := Mod}} ->
                ?assert(false)
        after 0 -> ok
        end
    after
        beamtalk_repl_subscriptions:unsubscribe(classes, self()),
        beamtalk_test_module:unload(Mod),
        rm_temp_dir(Dir)
    end.

compile_native_erl_files_syntax_error_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        ErlSrc = <<
            "-module(bt_native_test_bad_mod).\n"
            "-export([hello/0]).\n"
            "hello( -> world.\n"
        >>,
        ErlPath = write_temp_file(NativeDir, "bt_native_test_bad_mod.erl", ErlSrc),
        {Errors, Count} = beamtalk_workspace_native_build:compile_native_erl_files([ErlPath], Dir),
        ?assertEqual(0, Count),
        ?assert(length(Errors) > 0),
        [ErrMap | _] = Errors,
        ?assertEqual(<<"compile_error">>, maps:get(<<"kind">>, ErrMap)),
        ?assert(is_binary(maps:get(<<"message">>, ErrMap)))
    after
        rm_temp_dir(Dir)
    end.

compile_native_erl_files_with_include_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        IncludeDir = filename:join(NativeDir, "include"),
        ok = file:make_dir(IncludeDir),
        %% Write a header file.
        write_temp_file(
            IncludeDir,
            "bt_native_test_inc.hrl",
            <<"-define(BT_TEST_VAL, 42).\n">>
        ),
        %% Write a module that uses the header.
        ErlSrc = <<
            "-module(bt_native_test_inc_mod).\n"
            "-include(\"bt_native_test_inc.hrl\").\n"
            "-export([val/0]).\n"
            "val() -> ?BT_TEST_VAL.\n"
        >>,
        ErlPath = write_temp_file(NativeDir, "bt_native_test_inc_mod.erl", ErlSrc),
        {Errors, Count} = beamtalk_workspace_native_build:compile_native_erl_files([ErlPath], Dir),
        ?assertEqual([], Errors),
        ?assertEqual(1, Count),
        ?assertEqual(42, bt_native_test_inc_mod:val()),
        %% Cleanup.
        beamtalk_test_module:unload(bt_native_test_inc_mod)
    after
        rm_temp_dir(Dir)
    end.

compile_native_erl_files_multiple_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        ErlSrc1 = <<
            "-module(bt_native_test_multi1).\n"
            "-export([a/0]).\n"
            "a() -> one.\n"
        >>,
        ErlSrc2 = <<
            "-module(bt_native_test_multi2).\n"
            "-export([b/0]).\n"
            "b() -> two.\n"
        >>,
        Path1 = write_temp_file(NativeDir, "bt_native_test_multi1.erl", ErlSrc1),
        Path2 = write_temp_file(NativeDir, "bt_native_test_multi2.erl", ErlSrc2),
        {Errors, Count} = beamtalk_workspace_native_build:compile_native_erl_files(
            [Path1, Path2], Dir
        ),
        ?assertEqual([], Errors),
        ?assertEqual(2, Count),
        ?assertEqual(one, bt_native_test_multi1:a()),
        ?assertEqual(two, bt_native_test_multi2:b()),
        %% Cleanup.
        beamtalk_test_module:unload(bt_native_test_multi1),
        beamtalk_test_module:unload(bt_native_test_multi2)
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% extract_native_refs/1
%%====================================================================

extract_native_refs_native_annotation_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(
            Dir,
            "server.bt",
            <<
                "Actor subclass: HTTPServer native: beamtalk_http_server\n"
                "  start => self\n"
            >>
        ),
        Refs = beamtalk_workspace_native_build:extract_native_refs(Path),
        ?assertEqual([<<"beamtalk_http_server">>], Refs)
    after
        rm_temp_dir(Dir)
    end.

extract_native_refs_ffi_reference_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(
            Dir,
            "datetime.bt",
            <<
                "Object subclass: DateTime\n"
                "  now => (Erlang beamtalk_datetime) now\n"
                "  year => (Erlang beamtalk_datetime) year: self\n"
            >>
        ),
        Refs = beamtalk_workspace_native_build:extract_native_refs(Path),
        %% Should be deduplicated.
        ?assertEqual([<<"beamtalk_datetime">>], Refs)
    after
        rm_temp_dir(Dir)
    end.

extract_native_refs_both_native_and_ffi_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(
            Dir,
            "mixed.bt",
            <<
                "Actor subclass: MyActor native: my_native_mod\n"
                "  helper => (Erlang my_ffi_mod) doStuff\n"
            >>
        ),
        Refs = beamtalk_workspace_native_build:extract_native_refs(Path),
        ?assertEqual([<<"my_ffi_mod">>, <<"my_native_mod">>], Refs)
    after
        rm_temp_dir(Dir)
    end.

extract_native_refs_no_refs_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(
            Dir,
            "pure.bt",
            <<
                "Object subclass: Counter\n"
                "  state: count = 0\n"
                "  increment => self.count := self.count + 1\n"
            >>
        ),
        Refs = beamtalk_workspace_native_build:extract_native_refs(Path),
        ?assertEqual([], Refs)
    after
        rm_temp_dir(Dir)
    end.

%% BT-4861 regression: `native:' / `(Erlang m)' text inside comments and string
%% literals is not a reference.
extract_native_refs_ignores_comments_and_strings_test() ->
    ensure_compiler_started(),
    Dir = make_temp_dir(),
    try
        Path = write_temp_file(
            Dir,
            "tricky.bt",
            <<
                "// Stays inline (Erlang commented_out) rather than native: commented_native\n"
                "Object subclass: Tricky\n"
                "  doc => 'see (Erlang in_string) and native: in_string_native'\n"
                "  real => (Erlang lists) reverse: #(1, 2)\n"
            >>
        ),
        ?assertEqual([<<"lists">>], beamtalk_workspace_native_build:extract_native_refs(Path))
    after
        rm_temp_dir(Dir)
    end.

extract_native_refs_missing_file_test() ->
    Refs = beamtalk_workspace_native_build:extract_native_refs("/no/such/file.bt"),
    ?assertEqual([], Refs).

%%====================================================================
%% find_project_root/1
%%====================================================================

find_project_root_with_manifest_test() ->
    Dir = make_temp_dir(),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"test\"\n">>),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        BtFile = filename:join(SrcDir, "Counter.bt"),
        ok = file:write_file(BtFile, <<"Object subclass: Counter">>),
        AbsDir = filename:absname(Dir),
        ?assertEqual(AbsDir, beamtalk_workspace_native_build:find_project_root(BtFile))
    after
        rm_temp_dir(Dir)
    end.

find_project_root_no_manifest_test() ->
    %% A path with no beamtalk.toml anywhere up the tree should return undefined.
    %% Use a temp directory outside the checkout: a checkout can itself sit below a directory
    %% with a beamtalk.toml, which the walk up from the current directory would find.
    Dir = beamtalk_test_fs:tmp_dir("ops_load_no_manifest"),
    try
        NoProjectDir = filename:join(Dir, "no_project"),
        ok = file:make_dir(NoProjectDir),
        SrcDir = filename:join(NoProjectDir, "src"),
        ok = file:make_dir(SrcDir),
        FakePath = write_temp_file(SrcDir, "X.bt", <<"">>),
        ?assertEqual(undefined, beamtalk_workspace_native_build:find_project_root(FakePath))
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%%====================================================================
%% maybe_recompile_native_deps/2
%%====================================================================

maybe_recompile_native_deps_no_project_root_test() ->
    ?assertEqual(
        {ok, 0},
        beamtalk_workspace_native_build:maybe_recompile_native_deps("/src/X.bt", undefined)
    ).

maybe_recompile_native_deps_no_refs_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        BtPath = write_temp_file(
            SrcDir,
            "Pure.bt",
            <<"Object subclass: Pure\n  hello => \"world\"\n">>
        ),
        ?assertEqual(
            {ok, 0},
            beamtalk_workspace_native_build:maybe_recompile_native_deps(BtPath, Dir)
        )
    after
        rm_temp_dir(Dir)
    end.

maybe_recompile_native_deps_compiles_stale_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        %% Write native .erl module.
        ErlSrc = <<
            "-module(bt_native_test_demand_mod).\n"
            "-export([greet/0]).\n"
            "greet() -> hello.\n"
        >>,
        write_temp_file(NativeDir, "bt_native_test_demand_mod.erl", ErlSrc),
        %% Write .bt file referencing it via native: annotation.
        BtPath = write_temp_file(
            SrcDir,
            "MyActor.bt",
            <<
                "Actor subclass: MyActor native: bt_native_test_demand_mod\n"
                "  start => self\n"
            >>
        ),
        %% Module is not loaded — should trigger compilation.
        beamtalk_test_module:unload(bt_native_test_demand_mod),
        ?assertEqual(
            {ok, 1},
            beamtalk_workspace_native_build:maybe_recompile_native_deps(BtPath, Dir)
        ),
        %% Module should now be callable.
        ?assertEqual(hello, bt_native_test_demand_mod:greet()),
        %% Cleanup.
        beamtalk_test_module:unload(bt_native_test_demand_mod)
    after
        rm_temp_dir(Dir)
    end.

maybe_recompile_native_deps_skips_unchanged_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        %% Write and compile native .erl module.
        ErlSrc = <<
            "-module(bt_native_test_nochange_mod).\n"
            "-export([val/0]).\n"
            "val() -> 42.\n"
        >>,
        ErlPath = write_temp_file(NativeDir, "bt_native_test_nochange_mod.erl", ErlSrc),
        %% Pre-compile it so it's already loaded.
        {[], 1} = beamtalk_workspace_native_build:compile_native_erl_files([ErlPath], Dir),
        %% Write .bt file referencing it.
        BtPath = write_temp_file(
            SrcDir,
            "MyActor2.bt",
            <<
                "Actor subclass: MyActor2 native: bt_native_test_nochange_mod\n"
                "  start => self\n"
            >>
        ),
        %% The module is already loaded from the same .erl file, and the .erl file
        %% has not been modified — should not recompile.
        %% Note: Since compile_native_erl_files uses code:load_binary which sets
        %% the file path as the .erl source, and the .erl file hasn't changed,
        %% the mtime comparison should show it's not stale.
        Result = beamtalk_workspace_native_build:maybe_recompile_native_deps(BtPath, Dir),
        ?assertEqual({ok, 0}, Result),
        %% Cleanup.
        beamtalk_test_module:unload(bt_native_test_nochange_mod)
    after
        rm_temp_dir(Dir)
    end.

maybe_recompile_native_deps_no_erl_file_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        %% .bt references a module but no .erl exists in native/.
        BtPath = write_temp_file(
            SrcDir,
            "Missing.bt",
            <<
                "Actor subclass: Missing native: bt_nonexistent_mod\n"
                "  start => self\n"
            >>
        ),
        ?assertEqual(
            {ok, 0},
            beamtalk_workspace_native_build:maybe_recompile_native_deps(BtPath, Dir)
        )
    after
        rm_temp_dir(Dir)
    end.

maybe_recompile_native_deps_ffi_ref_compiles_test() ->
    Dir = make_temp_dir(),
    try
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        %% Write native .erl module.
        ErlSrc = <<
            "-module(bt_native_test_ffi_demand).\n"
            "-export([work/0]).\n"
            "work() -> done.\n"
        >>,
        write_temp_file(NativeDir, "bt_native_test_ffi_demand.erl", ErlSrc),
        %% Write .bt file referencing it via (Erlang ...) FFI.
        BtPath = write_temp_file(
            SrcDir,
            "Worker.bt",
            <<
                "Object subclass: Worker\n"
                "  doWork => (Erlang bt_native_test_ffi_demand) work\n"
            >>
        ),
        %% Module is not loaded — should trigger compilation.
        beamtalk_test_module:unload(bt_native_test_ffi_demand),
        ?assertEqual(
            {ok, 1},
            beamtalk_workspace_native_build:maybe_recompile_native_deps(BtPath, Dir)
        ),
        ?assertEqual(done, bt_native_test_ffi_demand:work()),
        %% Cleanup.
        beamtalk_test_module:unload(bt_native_test_ffi_demand)
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% activate_dependency_modules tests
%%====================================================================

activate_deps_no_build_dir_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        %% No _build dir — should be a no-op.
        ?assertEqual([], beamtalk_workspace_bootstrap:activate_dependency_modules(Dir))
    after
        rm_temp_dir(Dir)
    end.

activate_deps_adds_code_path_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        EbinDir = filename:join([Dir, "_build", "deps", "testdep", "ebin"]),
        ok = filelib:ensure_dir(filename:join(EbinDir, "dummy")),
        %% Ensure it's not already on the code path.
        code:del_path(EbinDir),
        ?assertNot(lists:member(EbinDir, code:get_path())),
        ?assertEqual([], beamtalk_workspace_bootstrap:activate_dependency_modules(Dir)),
        ?assert(lists:member(EbinDir, code:get_path())),
        %% Cleanup.
        code:del_path(EbinDir)
    after
        rm_temp_dir(Dir)
    end.

activate_deps_adds_native_ebin_path_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        NativeEbin = filename:join([Dir, "_build", "dev", "native", "ebin"]),
        ok = filelib:ensure_dir(filename:join(NativeEbin, "dummy")),
        code:del_path(NativeEbin),
        ?assertNot(lists:member(NativeEbin, code:get_path())),
        ?assertEqual([], beamtalk_workspace_bootstrap:activate_dependency_modules(Dir)),
        ?assert(lists:member(NativeEbin, code:get_path())),
        code:del_path(NativeEbin)
    after
        rm_temp_dir(Dir)
    end.

activate_deps_adds_hex_ebin_paths_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        HexEbin = filename:join([Dir, "_build", "dev", "native", "default", "lib", "cowboy", "ebin"]),
        ok = filelib:ensure_dir(filename:join(HexEbin, "dummy")),
        code:del_path(HexEbin),
        ?assertNot(lists:member(HexEbin, code:get_path())),
        ?assertEqual([], beamtalk_workspace_bootstrap:activate_dependency_modules(Dir)),
        ?assert(lists:member(HexEbin, code:get_path())),
        code:del_path(HexEbin)
    after
        rm_temp_dir(Dir)
    end.

activate_dep_ebin_nonexistent_test() ->
    %% Non-existent dir should be a no-op (delegated to beamtalk_module_activation).
    ?assertEqual({ok, []}, beamtalk_module_activation:activate_ebin("/nonexistent/path")).

%%====================================================================
%% render_class_header/1
%%====================================================================

render_class_header_empty_test() ->
    %% An empty index still produces a valid, guarded header.
    Bin = iolist_to_binary(beamtalk_workspace_native_build:render_class_header(#{})),
    ?assert(binary:match(Bin, <<"-ifndef(BEAMTALK_CLASSES_HRL)">>) =/= nomatch),
    ?assert(binary:match(Bin, <<"-define(BEAMTALK_CLASSES_HRL, true)">>) =/= nomatch),
    ?assert(binary:match(Bin, <<"-endif">>) =/= nomatch),
    %% No class macros for an empty index.
    ?assertEqual(nomatch, binary:match(Bin, <<"BT_CLASS_MODULE_">>)).

render_class_header_defines_macros_test() ->
    Index = #{
        <<"HTTPResponse">> => <<"bt@http@http_response">>,
        <<"Counter">> => <<"bt@counter">>
    },
    Bin = iolist_to_binary(beamtalk_workspace_native_build:render_class_header(Index)),
    ?assert(
        binary:match(
            Bin, <<"-define(BT_CLASS_MODULE_HTTPResponse, 'bt@http@http_response').">>
        ) =/= nomatch
    ),
    ?assert(
        binary:match(Bin, <<"-define(BT_CLASS_MODULE_Counter, 'bt@counter').">>) =/= nomatch
    ).

render_class_header_sorted_test() ->
    %% Entries are sorted for deterministic output (Aaa before Zzz).
    Index = #{<<"Zzz">> => <<"bt@zzz">>, <<"Aaa">> => <<"bt@aaa">>},
    Bin = iolist_to_binary(beamtalk_workspace_native_build:render_class_header(Index)),
    {AaaPos, _} = binary:match(Bin, <<"BT_CLASS_MODULE_Aaa">>),
    {ZzzPos, _} = binary:match(Bin, <<"BT_CLASS_MODULE_Zzz">>),
    ?assert(AaaPos < ZzzPos).

render_class_header_skips_unsafe_names_test() ->
    %% A class name that is not a bare identifier, or a module name that would
    %% break out of the quoted atom, must be skipped so the generated header
    %% stays compilable. The safe entry survives; the unsafe ones are dropped
    %% and the result still includes/compiles to a valid Erlang header.
    Index = #{
        <<"Good">> => <<"bt@good">>,
        %% Class name with a space → invalid macro identifier.
        <<"Bad Name">> => <<"bt@bad">>,
        %% Module name with a quote → would break the quoted atom.
        <<"Quoted">> => <<"bt@qu'ote">>
    },
    Bin = iolist_to_binary(beamtalk_workspace_native_build:render_class_header(Index)),
    ?assert(binary:match(Bin, <<"-define(BT_CLASS_MODULE_Good, 'bt@good').">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(Bin, <<"Bad Name">>)),
    ?assertEqual(nomatch, binary:match(Bin, <<"qu'ote">>)),
    %% Sanity: the rendered header is parseable by erl_scan (no stray tokens).
    {ok, _Tokens, _} = erl_scan:string(binary_to_list(Bin)).

%%====================================================================
%% regenerate_native_class_header/2
%%====================================================================

regenerate_native_class_header_writes_file_test() ->
    %% The header is written under _build/dev/native/include/ even when no
    %% classes are registered (empty index → guarded, macro-free header).
    %% The first write reports `true` (content changed from nothing).
    Dir = filename:absname(make_temp_dir()),
    try
        ?assertEqual(
            true, beamtalk_workspace_native_build:regenerate_native_class_header(Dir, undefined)
        ),
        HrlPath = filename:join(
            beamtalk_workspace_native_build:native_generated_include_dir(Dir),
            "beamtalk_classes.hrl"
        ),
        ?assert(filelib:is_file(HrlPath)),
        {ok, Content} = file:read_file(HrlPath),
        ?assert(binary:match(Content, <<"BEAMTALK_CLASSES_HRL">>) =/= nomatch)
    after
        rm_temp_dir(Dir)
    end.

regenerate_native_class_header_idempotent_test() ->
    %% A second regeneration with the same class set must report `false` (no
    %% change) so callers don't force a needless native rebuild. No leftover
    %% .tmp files should remain.
    Dir = filename:absname(make_temp_dir()),
    try
        ?assertEqual(
            true, beamtalk_workspace_native_build:regenerate_native_class_header(Dir, undefined)
        ),
        ?assertEqual(
            false, beamtalk_workspace_native_build:regenerate_native_class_header(Dir, undefined)
        ),
        IncludeDir = beamtalk_workspace_native_build:native_generated_include_dir(Dir),
        {ok, Entries} = file:list_dir(IncludeDir),
        ?assertEqual(
            [], [E || E <- Entries, lists:prefix("beamtalk_classes.hrl.tmp", E)]
        )
    after
        rm_temp_dir(Dir)
    end.

native_generated_include_dir_layout_test() ->
    %% Matches the CLI's BuildLayout native_include_dir/0 location so the
    %% workspace and CLI share one generated-header directory.
    Dir = "/projects/foo",
    ?assertEqual(
        "/projects/foo/_build/dev/native/include",
        beamtalk_workspace_native_build:native_generated_include_dir(Dir)
    ).

%%====================================================================
%% compile_native_erl_files/2 — generated-header include path
%%====================================================================

compile_native_uses_generated_class_header_test() ->
    %% Regression for the symptom-2 `spec for undefined function` cascade: a
    %% native module that `-include("beamtalk_classes.hrl")` must compile
    %% against the freshly generated header on the workspace path, the same way
    %% the `beamtalk test` CLI builds it.
    Dir = filename:absname(make_temp_dir()),
    try
        %% Regenerate the header into _build/dev/native/include/.
        ?assertEqual(
            true, beamtalk_workspace_native_build:regenerate_native_class_header(Dir, undefined)
        ),
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        %% A native module that includes the generated header. Even with an
        %% empty class index the include must resolve (guard + no macros), so
        %% compilation succeeds rather than failing on a missing header.
        ErlSrc = <<
            "-module(bt_native_test_uses_header).\n"
            "-include(\"beamtalk_classes.hrl\").\n"
            "-export([ok/0]).\n"
            "ok() -> included.\n"
        >>,
        ErlPath = write_temp_file(NativeDir, "bt_native_test_uses_header.erl", ErlSrc),
        {Errors, Count} = beamtalk_workspace_native_build:compile_native_erl_files([ErlPath], Dir),
        ?assertEqual([], Errors),
        ?assertEqual(1, Count),
        ?assertEqual(included, bt_native_test_uses_header:ok())
    after
        %% Cleanup in `after` so a failed assertion can't leave the module loaded.
        beamtalk_test_module:unload(bt_native_test_uses_header),
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% Test-load native path: native/test/ helper end-to-end
%%
%% Mirrors the beamtalk-http failure: a `.bt` test drives a test-only native
%% helper in native/test/ via `(Erlang <helper>) <msg>`. On the test-load path
%% (sync_project with include_tests=true) the helper must be discovered,
%% compiled, and code-pathed so the call resolves.
%%====================================================================

test_load_compiles_native_test_helper_test() ->
    ok = ensure_runtime_started(),
    Dir = filename:absname(make_temp_dir()),
    try
        %% A minimal package: beamtalk.toml + a native/test/ helper module.
        write_temp_file(
            Dir, "beamtalk.toml", <<"[package]\nname = \"fixture\"\n">>
        ),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        NativeTestDir = filename:join(NativeDir, "test"),
        ok = file:make_dir(NativeTestDir),
        HelperSrc = <<
            "-module(bt_native_test_helper_e2e).\n"
            "-export([start/0]).\n"
            "start() -> started.\n"
        >>,
        write_temp_file(NativeTestDir, "bt_native_test_helper_e2e.erl", HelperSrc),
        %% Ensure the helper is not loaded before the test-load path runs.
        beamtalk_test_module:unload(bt_native_test_helper_e2e),
        ?assertEqual(false, code:is_loaded(bt_native_test_helper_e2e)),
        %% Run the shared test-load path (include_tests=true).
        {ok, Result} = beamtalk_workspace_project_sync:sync_project(
            Dir, #{include_tests => true}
        ),
        ?assertEqual([], maps:get(errors, Result, [])),
        %% The native/test/ helper is now compiled and callable.
        ?assertNotEqual(false, code:is_loaded(bt_native_test_helper_e2e)),
        ?assertEqual(started, bt_native_test_helper_e2e:start())
    after
        %% Cleanup in `after` so a failed assertion can't leave the module loaded.
        beamtalk_test_module:unload(bt_native_test_helper_e2e),
        rm_temp_dir(Dir)
    end.

sync_project_summary_counts_only_loaded_files_test() ->
    ok = ensure_runtime_started(),
    %% BT-6528: one good and one broken native file => "1 of 2 (1 failed)",
    %% not "2 of 2". The REPL load-project op and MCP read this same summary.
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"fixture_b6528\"\n">>),
        ok = file:make_dir(filename:join(Dir, "src")),
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        write_temp_file(
            NativeDir,
            "bt_b6528_good.erl",
            <<"-module(bt_b6528_good).\n-export([f/0]).\nf() -> ok.\n">>
        ),
        write_temp_file(
            NativeDir,
            "bt_b6528_bad.erl",
            <<"-module(bt_b6528_bad).\n-export([f/0]).\nf() -> ok\n">>
        ),
        {ok, Result} = beamtalk_workspace_project_sync:sync_project(Dir, #{}),
        ?assertNotEqual([], maps:get(errors, Result)),
        ?assertEqual(1, maps:get(failed_count, Result)),
        ?assertEqual(<<"Reloaded 1 of 2 files (1 failed)">>, maps:get(summary, Result))
    after
        beamtalk_test_module:unload(bt_b6528_good),
        beamtalk_test_module:unload(bt_b6528_bad),
        rm_temp_dir(Dir)
    end.

%% BT-6867: Linux only, other file systems refuse such a name.
sync_project_names_files_it_leaves_out_test_() ->
    case os:type() of
        {unix, linux} -> fun sync_project_names_files_it_leaves_out/0;
        _ -> []
    end.

sync_project_names_files_it_leaves_out() ->
    ok = ensure_runtime_started(),
    Dir = filename:absname(make_temp_dir()),
    Root = beamtalk_native_text:from_native(Dir),
    LeftOut = [
        <<Root/binary, "/native/n", 16#EF, ".erl">>,
        <<Root/binary, "/src/caf", 16#E9, "/plain.bt">>,
        <<Root/binary, "/src/na", 16#EF, "ve.bt">>
    ],
    InTest = <<Root/binary, "/test/t", 16#EF, ".bt">>,
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"fixture_b6867\"\n">>),
        [
            begin
                ok = filelib:ensure_dir(File),
                ok = file:write_file(File, <<"Object subclass: Bt6867\n">>)
            end
         || File <- [InTest, <<Root/binary, "/src/notes", 16#EF, ".txt">> | LeftOut]
        ],
        Warnings = fun(Options) ->
            {ok, #{errors := [], warnings := Texts}} =
                beamtalk_workspace_project_sync:sync_project(Dir, Options),
            Texts
        end,
        Text = fun(Shown) ->
            <<"Not loaded: ", Root/binary, Shown/binary,
                " is not valid UTF-8. File and folder names must be valid UTF-8: rename it.">>
        end,
        Expected = [
            Text(<<"/native/n\\xEF.erl">>),
            Text(<<"/src/caf\\xE9/plain.bt">>),
            Text(<<"/src/na\\xEFve.bt">>)
        ],
        ?assertEqual(Expected, Warnings(#{})),
        ?assertEqual(
            Expected ++ [Text(<<"/test/t\\xEF.bt">>)], Warnings(#{include_tests => true})
        )
    after
        rm_temp_dir(Dir)
    end.

sync_project_summary_forced_native_recompile_test() ->
    ok = ensure_runtime_started(),
    %% BT-6528 review: with include_tests every native file is recompiled, so
    %% failures among unchanged native files must not push "reloaded" below 0
    %% or out of step with what was attempted.
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"fixture_b6528b\"\n">>),
        ok = file:make_dir(filename:join(Dir, "src")),
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        write_temp_file(
            NativeDir,
            "bt_b6528b_good.erl",
            <<"-module(bt_b6528b_good).\n-export([f/0]).\nf() -> ok.\n">>
        ),
        write_temp_file(
            NativeDir,
            "bt_b6528b_bad.erl",
            <<"-module(bt_b6528b_bad).\n-export([f/0]).\nf() -> ok\n">>
        ),
        {ok, R1} = beamtalk_workspace_project_sync:sync_project(Dir, #{include_tests => true}),
        ?assertEqual(<<"Reloaded 1 of 2 files (1 failed)">>, maps:get(summary, R1)),
        %% Second load: nothing changed on disk, but include_tests recompiles all.
        {ok, R2} = beamtalk_workspace_project_sync:sync_project(Dir, #{include_tests => true}),
        ?assertEqual(1, maps:get(failed_count, R2)),
        ?assertEqual(<<"Reloaded 1 of 2 files (1 failed)">>, maps:get(summary, R2))
    after
        beamtalk_test_module:unload(bt_b6528b_good),
        beamtalk_test_module:unload(bt_b6528b_bad),
        rm_temp_dir(Dir)
    end.

test_load_excludes_native_test_helper_without_flag_test() ->
    ok = ensure_runtime_started(),
    %% Symmetry check: a plain load (include_tests=false) must NOT compile the
    %% native/test/ helper — those stay EUnit-only, off the runtime code path.
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(
            Dir, "beamtalk.toml", <<"[package]\nname = \"fixture2\"\n">>
        ),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        NativeTestDir = filename:join(NativeDir, "test"),
        ok = file:make_dir(NativeTestDir),
        HelperSrc = <<
            "-module(bt_native_test_helper_excluded).\n"
            "-export([start/0]).\n"
            "start() -> started.\n"
        >>,
        write_temp_file(
            NativeTestDir, "bt_native_test_helper_excluded.erl", HelperSrc
        ),
        beamtalk_test_module:unload(bt_native_test_helper_excluded),
        {ok, _Result} = beamtalk_workspace_project_sync:sync_project(
            Dir, #{include_tests => false}
        ),
        %% Helper must remain unloaded under the normal load path.
        ?assertEqual(false, code:is_loaded(bt_native_test_helper_excluded))
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% Source-AST-derived class index (cold-load header parity)
%%====================================================================

resolve_package_name_request_wins_test() ->
    %% An explicit request/option name wins over the root_package env.
    with_root_package(<<"envpkg">>, fun() ->
        ?assertEqual(
            <<"reqpkg">>, beamtalk_workspace_project_sync:resolve_package_name("/x", <<"reqpkg">>)
        )
    end).

resolve_package_name_falls_back_to_root_package_test() ->
    %% No request name, no known launcher project path: the root_package fact.
    with_root_package(<<"envpkg">>, fun() ->
        ?assertEqual(
            <<"envpkg">>, beamtalk_workspace_project_sync:resolve_package_name("/x", undefined)
        ),
        ?assertEqual(<<"envpkg">>, beamtalk_workspace_project_sync:resolve_package_name("/x", <<>>))
    end).

resolve_package_name_none_test() ->
    %% No request name and no root_package: undefined (never parses a manifest,
    %% even when a beamtalk.toml is present).
    with_root_package(undefined, fun() ->
        Dir = filename:absname(make_temp_dir()),
        try
            write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"my_pkg\"\n">>),
            ?assertEqual(
                undefined, beamtalk_workspace_project_sync:resolve_package_name(Dir, undefined)
            )
        after
            rm_temp_dir(Dir)
        end
    end).

resolve_package_name_ambiguous_test() ->
    with_root_package(ambiguous, fun() ->
        ?assertEqual(
            undefined, beamtalk_workspace_project_sync:resolve_package_name("/x", undefined)
        )
    end).

%% Run Fun with the `root_package` app env set to Value (undefined = unset),
%% restoring the previous value afterwards.
with_root_package(Value, Fun) ->
    Prev = application:get_env(beamtalk_runtime, root_package),
    case Value of
        undefined -> application:unset_env(beamtalk_runtime, root_package);
        _ -> application:set_env(beamtalk_runtime, root_package, Value)
    end,
    try
        Fun()
    after
        case Prev of
            {ok, V} -> application:set_env(beamtalk_runtime, root_package, V);
            undefined -> application:unset_env(beamtalk_runtime, root_package)
        end
    end.

%% build_source_class_module_index/2 indexes each file via the
%% compiler port (beamtalk_compiler:build_class_module_index_in_source/3)
%% instead of a regex + hand-rolled snake-case, so every test below needs the
%% compiler application (and its port) running. Idempotent and never stopped
%% here — mirrors beamtalk_compiler_tests's own setup/teardown convention of
%% leaving the app started for the rest of the shared EUnit node.
ensure_compiler_started() ->
    beamtalk_test_boot:compiler().

%% A sync asks which subclasses are out of date, from a table that the runtime application makes
%% when it starts (`beamtalk_runtime_app`), as it has before any sync of a workspace.
ensure_runtime_started() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok.

relative_bt_path_root_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        Path = filename:join(SrcDir, "http_response.bt"),
        ?assertEqual(
            <<"http_response.bt">>,
            beamtalk_workspace_native_build:relative_bt_path(Path, SrcDir)
        )
    after
        rm_temp_dir(Dir)
    end.

relative_bt_path_subdir_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        SrcDir = filename:join(Dir, "src"),
        SubDir = filename:join(SrcDir, "util"),
        ok = file:make_dir(SrcDir),
        ok = file:make_dir(SubDir),
        Path = filename:join(SubDir, "math_helper.bt"),
        ?assertEqual(
            <<"util/math_helper.bt">>,
            beamtalk_workspace_native_build:relative_bt_path(Path, SrcDir)
        )
    after
        rm_temp_dir(Dir)
    end.

build_source_class_module_index_cold_test() ->
    %% On a COLD load (no class registered yet) the source index already
    %% knows every class defined in src/, keyed to its package-qualified
    %% module atom. Also exercises a multi-class file (the real parser must
    %% find every declared class, not just the first).
    ensure_compiler_started(),
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"coldpkg\"\n">>),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        write_temp_file(SrcDir, "foo.bt", <<"Object subclass: Foo\n">>),
        write_temp_file(
            SrcDir,
            "bar.bt",
            <<"Actor subclass: Bar\n  state: x = 0\n\nValue subclass: Baz\n">>
        ),
        Index = beamtalk_workspace_native_build:build_source_class_module_index(Dir, <<"coldpkg">>),
        ?assertEqual(<<"bt@coldpkg@foo">>, maps:get(<<"Foo">>, Index)),
        ?assertEqual(<<"bt@coldpkg@bar">>, maps:get(<<"Bar">>, Index)),
        ?assertEqual(<<"bt@coldpkg@bar">>, maps:get(<<"Baz">>, Index))
    after
        rm_temp_dir(Dir)
    end.

%% BT-7291: with the table, only a file that changed is read again; a file that is gone
%% leaves the index.
build_source_class_module_index_again_test() ->
    ensure_compiler_started(),
    Dir = filename:absname(make_temp_dir()),
    SrcDir = filename:join(Dir, "src"),
    Write = fun(Name, Text, Second) ->
        Path = write_temp_file(SrcDir, Name, Text),
        ok = file:change_time(Path, {{2020, 1, 1}, {0, 0, Second}}),
        Path
    end,
    Index = fun() ->
        {Index, Ops} = beamtalk_test_trace:file_operations(fun() ->
            beamtalk_workspace_native_build:build_source_class_module_index(Dir, <<"again">>)
        end),
        Read = [filename:basename(P) || {read_file, P, _} <- Ops, filename:extension(P) =:= ".bt"],
        {Index, lists:sort(Read)}
    end,
    Test = self(),
    Owner = spawn(fun() ->
        ok = beamtalk_workspace_native_build:ensure_table(),
        Test ! {table_ready, self()},
        receive
            stop -> ok
        end
    end),
    receive
        {table_ready, Owner} -> ok
    end,
    try
        ok = file:make_dir(SrcDir),
        One = Write("one.bt", <<"Object subclass: One\n">>, 1),
        _ = Write("two.bt", <<"Object subclass: Two\n">>, 1),
        Both = #{<<"One">> => <<"bt@again@one">>, <<"Two">> => <<"bt@again@two">>},
        ?assertEqual({Both, ["one.bt", "two.bt"]}, Index()),
        ?assertEqual({Both, []}, Index()),
        _ = Write("two.bt", <<"Object subclass: Second\n">>, 2),
        ?assertEqual(
            {#{<<"One">> => <<"bt@again@one">>, <<"Second">> => <<"bt@again@two">>}, ["two.bt"]},
            Index()
        ),
        ok = file:delete(One),
        ?assertEqual({#{<<"Second">> => <<"bt@again@two">>}, []}, Index()),
        %% Another package name is another index.
        ?assertEqual(
            #{<<"Second">> => <<"bt@other@two">>},
            beamtalk_workspace_native_build:build_source_class_module_index(Dir, <<"other">>)
        )
    after
        ok = beamtalk_test_proc:kill_and_wait(Owner),
        rm_temp_dir(Dir)
    end.

build_source_class_module_index_no_package_test() ->
    %% No package name → empty index (caller falls back to the live registry).
    ensure_compiler_started(),
    Dir = filename:absname(make_temp_dir()),
    try
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        write_temp_file(SrcDir, "foo.bt", <<"Object subclass: Foo\n">>),
        ?assertEqual(
            #{}, beamtalk_workspace_native_build:build_source_class_module_index(Dir, undefined)
        )
    after
        rm_temp_dir(Dir)
    end.

%% Acceptance criterion: a subdirectory class whose file-stem casing
%% (HttpResponse.bt, PascalCase) differs from its snake_case module
%% segment. The module-name segment must come out snake-cased exactly as
%% `beamtalk build` (compute_relative_module/relative_module_segments)
%% would produce, never a lossy or divergent guess.
build_source_class_module_index_subdir_casing_mismatch_test() ->
    ensure_compiler_started(),
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"webpkg\"\n">>),
        SrcDir = filename:join(Dir, "src"),
        SubDir = filename:join(SrcDir, "util"),
        ok = file:make_dir(SrcDir),
        ok = file:make_dir(SubDir),
        write_temp_file(
            SubDir,
            "HttpResponse.bt",
            <<"Object subclass: HttpResponse\n  ok -> Boolean => true\n">>
        ),
        Index = beamtalk_workspace_native_build:build_source_class_module_index(Dir, <<"webpkg">>),
        ?assertEqual(<<"bt@webpkg@util@http_response">>, maps:get(<<"HttpResponse">>, Index))
    after
        rm_temp_dir(Dir)
    end.

regenerate_header_includes_cold_source_class_test() ->
    %% Acceptance: regenerate_native_class_header/2 must emit a
    %% -define for a class defined in src/ even though it is NOT registered
    %% (cold load). The previous registry-only path produced no macro for it.
    ensure_compiler_started(),
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"coldhdr\"\n">>),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        write_temp_file(SrcDir, "widget.bt", <<"Object subclass: Widget\n">>),
        ?assertEqual(
            true, beamtalk_workspace_native_build:regenerate_native_class_header(Dir, <<"coldhdr">>)
        ),
        HrlPath = filename:join(
            beamtalk_workspace_native_build:native_generated_include_dir(Dir),
            "beamtalk_classes.hrl"
        ),
        {ok, Content} = file:read_file(HrlPath),
        ?assert(
            binary:match(
                Content, <<"-define(BT_CLASS_MODULE_Widget, 'bt@coldhdr@widget').">>
            ) =/= nomatch
        )
    after
        rm_temp_dir(Dir)
    end.

cold_load_native_macro_compiles_test() ->
    %% End-to-end cold-load parity (acceptance criterion 1): a native module
    %% using ?BT_CLASS_MODULE_<Class> for a class defined in the SAME package
    %% being loaded must compile+resolve, with the class NEVER registered. The
    %% previous registry-only header would omit the macro → compile failure
    %% (relocated symptom-2 cascade).
    ensure_compiler_started(),
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"e2ecold\"\n">>),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        %% A source class that is NOT registered into the live class registry.
        write_temp_file(SrcDir, "gadget.bt", <<"Object subclass: Gadget\n">>),
        %% Regenerate the header from source (cold path).
        ?assertEqual(
            true, beamtalk_workspace_native_build:regenerate_native_class_header(Dir, <<"e2ecold">>)
        ),
        NativeDir = filename:join(Dir, "native"),
        ok = file:make_dir(NativeDir),
        %% A native module that expands the macro for the same-package class.
        ErlSrc = <<
            "-module(bt_native_cold_macro).\n"
            "-include(\"beamtalk_classes.hrl\").\n"
            "-export([gadget_module/0]).\n"
            "gadget_module() -> ?BT_CLASS_MODULE_Gadget.\n"
        >>,
        ErlPath = write_temp_file(NativeDir, "bt_native_cold_macro.erl", ErlSrc),
        {Errors, Count} = beamtalk_workspace_native_build:compile_native_erl_files([ErlPath], Dir),
        ?assertEqual([], Errors),
        ?assertEqual(1, Count),
        %% The macro resolved to the package-qualified module atom.
        ?assertEqual('bt@e2ecold@gadget', bt_native_cold_macro:gadget_module())
    after
        %% Cleanup in `after` so a failed assertion can't leave the module loaded.
        beamtalk_test_module:unload(bt_native_cold_macro),
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% Live-registry vs CLI module-atom casing parity (gap 2)
%%
%% Loads a real class into the live class registry, then asserts the registry's
%% module_name/1 atom equals the module atom the source-AST index derives for
%% the same class. The source index uses the identical snake-case transform the
%% CLI build applies (build.rs compute_relative_module → to_module_name), so a
%% match locks the casing parity between the workspace runtime atom and the
%% CLI-generated `.beam' module name.
%%====================================================================

module_atom_casing_parity_test_() ->
    {setup, fun parity_setup/0, fun parity_teardown/1, fun parity_assert/1}.

parity_setup() ->
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Tmp = unicode:characters_to_list(element(2, beamtalk_file:'tempDirectory'())),
    Proj =
        Tmp ++ "/bt_ops_parity_" ++ beamtalk_test_unique:id(),
    ok = file:make_dir(Proj),
    ok = file:write_file(
        filename:join(Proj, "beamtalk.toml"),
        <<"[package]\nname = \"paritypkg\"\n">>
    ),
    %% A workspace_meta with a real project_path so compute_package_module_name/1
    %% derives the package-qualified module atom on load.
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"ops_parity_ws">>,
        project_path => list_to_binary(Proj),
        created_at => erlang:system_time(second)
    }),
    Proj.

parity_teardown(Proj) ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    %% NB: only stop beamtalk_compiler here. Do NOT stop beamtalk_runtime — it is
    %% a shared OTP application other tests in this EUnit node rely on being up
    %% (e.g. beamtalk_repl_server_tests' ranch listener, beamtalk_workspace_sup_tests).
    %% `parity_setup` uses ensure_all_started, so when it was already running we
    %% must leave it running; stopping it here triggers a `noproc`/`already_started`
    %% cascade in sibling tests.
    _ = application:stop(beamtalk_compiler),
    rm_temp_dir(Proj),
    ok.

parity_assert(Proj) ->
    %% A multi-word class name exercises the snake_case transform (the place
    %% casing could diverge between the runtime atom and the CLI-built module
    %% name). Load it into the live registry under src/.
    SrcDir = filename:join(Proj, "src"),
    ok = filelib:ensure_dir(filename:join(SrcDir, "anchor")),
    Path = filename:join(SrcDir, "HttpResponse.bt"),
    ok = file:write_file(
        Path, <<"Object subclass: HttpResponse\n\n  ok -> Boolean => true\n">>
    ),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% The atom the live registry records for the loaded class.
    LiveModule = beamtalk_object_class:module_name('HttpResponse'),
    %% The atom the source-AST index derives — built the same way the CLI does
    %% (build.rs compute_relative_module → to_module_name), so this binary is
    %% byte-identical to the CLI-generated `.beam' module name.
    SourceIndex = beamtalk_workspace_native_build:build_source_class_module_index(
        Proj, <<"paritypkg">>
    ),
    SourceModuleBin = maps:get(<<"HttpResponse">>, SourceIndex),
    %% Compare the casing-sensitive class-name segment (the last `@'-part) of the
    %% live atom against the source/CLI atom. The package prefix can legitimately
    %% differ when the live workspace-meta singleton (shared across the EUnit
    %% node) resolved a stem-only module name, but the *casing* of the class
    %% segment — the only thing this parity check guards — must always agree.
    LiveSegment = last_module_segment(atom_to_binary(LiveModule, utf8)),
    SourceSegment = last_module_segment(SourceModuleBin),
    [
        %% Casing parity: the runtime atom and the CLI-formula atom snake-case
        %% the class name identically.
        ?_assertEqual(<<"http_response">>, SourceSegment),
        ?_assertEqual(LiveSegment, SourceSegment),
        %% The source/CLI atom is the expected snake-cased, package-qualified one.
        ?_assertEqual(<<"bt@paritypkg@http_response">>, SourceModuleBin)
    ].

%% Last `@'-delimited segment of a `bt@…@class' module-name binary.
last_module_segment(ModuleBin) ->
    lists:last(binary:split(ModuleBin, <<"@">>, [global])).

%%====================================================================
%% atomic_write_file
%%
%% Shared write-back helper for save-native-source and save-section. Before
%% the fix, the temp path was a FIXED name (`Path ++ ".bt_native_write_tmp"`),
%% so two concurrent writers to the same `Path` wrote to the identical temp
%% file — one writer's `file:write_file/2` could interleave with or clobber
%% the other's in-flight temp write before either renamed, corrupting the
%% final file into neither writer's intended content. These tests exercise
%% `atomic_write_file/2,3` directly (exported under `-ifdef(TEST)`).
%%====================================================================

atomic_write_file_concurrent_writers_never_corrupt_test() ->
    %% Regression for the core bug: N processes atomically writing distinct,
    %% large content to the SAME path concurrently. With the old fixed temp
    %% name, concurrent `file:write_file/2` calls into the same temp file
    %% could interleave, so the final content could end up as a splice of
    %% two (or more) writers' bytes — never matching any single writer's
    %% content exactly. With a unique-per-call temp path, every writer's
    %% bytes land in its own temp file first, so whichever rename happens
    %% last simply wins outright: the final content must always be byte-
    %% identical to exactly one writer's full content.
    Dir = make_temp_dir(),
    try
        Path = filename:join(Dir, "concurrent_target.txt"),
        ok = file:write_file(Path, <<"initial\n">>),
        Writers = [$A, $B, $C, $D, $E, $F, $G, $H],
        Contents = [
            {C, binary:copy(<<C>>, 200000)}
         || C <- Writers
        ],
        Parent = self(),
        Pids = [
            spawn(fun() ->
                Result = beamtalk_repl_ops_load:atomic_write_file(Path, Content),
                Parent ! {done, self(), Tag, Result}
            end)
         || {Tag, Content} <- Contents
        ],
        Results = [
            receive
                {done, Pid, Tag, Result} -> {Tag, Result}
            after 10000 -> {timeout, Pid}
            end
         || Pid <- Pids
        ],
        %% Every writer succeeded — no error from a temp-path collision.
        ?assertEqual(
            [],
            [R || {_Tag, R} <- Results, R =/= ok]
        ),
        {ok, Final} = file:read_file(Path),
        %% The final content is byte-identical to exactly one writer's full
        %% content — never a mix of two, and never truncated.
        MatchingTags = [Tag || {Tag, Content} <- Contents, Content =:= Final],
        ?assertEqual(1, length(MatchingTags)),
        ?assertEqual(200000, byte_size(Final)),
        %% No stray `.tmp` files leaked by any writer.
        {ok, Entries} = file:list_dir(Dir),
        TmpEntries = [E || E <- Entries, lists:suffix(".tmp", E)],
        ?assertEqual([], TmpEntries)
    after
        rm_temp_dir(Dir)
    end.

atomic_write_file_two_writers_use_distinct_temp_paths_test() ->
    %% Direct evidence the old fixed-suffix collision is gone: two writers
    %% racing on the same Path never see EEXIST/overwrite each other's temp
    %% file, because each gets a unique `erlang:unique_integer/1`-suffixed
    %% name. Verified indirectly: both succeed, both report `ok`, and the
    %% winner's content survives untouched by the loser's temp write.
    Dir = make_temp_dir(),
    try
        Path = filename:join(Dir, "target.txt"),
        ok = file:write_file(Path, <<"seed\n">>),
        ?assertEqual(ok, beamtalk_repl_ops_load:atomic_write_file(Path, <<"one">>)),
        ?assertEqual(ok, beamtalk_repl_ops_load:atomic_write_file(Path, <<"two">>)),
        ?assertEqual({ok, <<"two">>}, file:read_file(Path))
    after
        rm_temp_dir(Dir)
    end.

atomic_write_file_no_recheck_when_expected_undefined_test() ->
    %% atomic_write_file/2 (no ExpectedCurrent) behaves exactly like
    %% atomic_write_file/3 with `undefined`: no recheck, always overwrites.
    Dir = make_temp_dir(),
    try
        Path = filename:join(Dir, "no_recheck.txt"),
        ok = file:write_file(Path, <<"before">>),
        ?assertEqual(ok, beamtalk_repl_ops_load:atomic_write_file(Path, <<"after">>, undefined)),
        ?assertEqual({ok, <<"after">>}, file:read_file(Path))
    after
        rm_temp_dir(Dir)
    end.

atomic_write_file_recheck_rejects_changed_on_disk_test() ->
    %% The pre-rename recheck: when `ExpectedCurrent` no
    %% longer matches `Path`'s actual on-disk content, abort with a
    %% structured reason and write nothing.
    Dir = make_temp_dir(),
    try
        Path = filename:join(Dir, "recheck_target.txt"),
        Original = <<"original content\n">>,
        ok = file:write_file(Path, Original),
        ChangedOnDisk = <<"a concurrent writer changed this\n">>,
        ok = file:write_file(Path, ChangedOnDisk),
        Result = beamtalk_repl_ops_load:atomic_write_file(
            Path, <<"my new content\n">>, Original
        ),
        ?assertEqual({error, changed_on_disk}, Result),
        %% Nothing was written: the concurrent writer's content survives,
        %% not this call's `Content` (which would silently revert it) and
        %% not the stale `Original` either.
        ?assertEqual({ok, ChangedOnDisk}, file:read_file(Path)),
        %% The temp file this call staged is cleaned up, not leaked.
        {ok, Entries} = file:list_dir(Dir),
        TmpEntries = [E || E <- Entries, lists:suffix(".tmp", E)],
        ?assertEqual([], TmpEntries)
    after
        rm_temp_dir(Dir)
    end.

atomic_write_file_recheck_succeeds_when_unchanged_test() ->
    Dir = make_temp_dir(),
    try
        Path = filename:join(Dir, "recheck_ok_target.txt"),
        Original = <<"still the same\n">>,
        ok = file:write_file(Path, Original),
        Result = beamtalk_repl_ops_load:atomic_write_file(
            Path, <<"new content\n">>, Original
        ),
        ?assertEqual(ok, Result),
        ?assertEqual({ok, <<"new content\n">>}, file:read_file(Path))
    after
        rm_temp_dir(Dir)
    end.

%%====================================================================
%% save-native-source
%%
%% Edit -> compile -> reload -> write-back for a *project-owned* native `.erl`.
%% These set up a real on-disk project (beamtalk.toml + native/<mod>.erl),
%% compile + load the module so its `module_info(compile)` source resolves (the
%% server-side ownership re-derivation reads it), then drive the op via the
%% protocol-shaped `handle_term/4` entry point. With no workspace-meta singleton
%% set, a freshly-compiled temp native classifies as `project` (the path-origin
%% fallback) — exactly the editable case. Each test purges its module and removes
%% its temp dir in an `after` block so reuse never pollutes a later run.
%%====================================================================

%% Create a temp project: <Dir>/beamtalk.toml + <Dir>/native/<Mod>.erl, compile
%% the module from that path (so its compile-info `source` is the project path)
%% and load it. Returns {AbsErlPath, Module}.
setup_project_native(ModName, Src) ->
    Dir = make_temp_dir(),
    AbsDir = filename:absname(Dir),
    ok = file:write_file(
        filename:join(AbsDir, "beamtalk.toml"), <<"[package]\nname = \"proj\"\n">>
    ),
    NativeDir = filename:join(AbsDir, "native"),
    ok = file:make_dir(NativeDir),
    FileName = atom_to_list(ModName) ++ ".erl",
    ErlPath = filename:join(NativeDir, FileName),
    ok = file:write_file(ErlPath, Src),
    {ok, ModName, Bin} = compile:file(ErlPath, [debug_info, binary, return_errors]),
    {module, ModName} = code:load_binary(ModName, ErlPath, Bin),
    {Dir, ErlPath, ModName}.

teardown_project_native(Dir, ModName) ->
    beamtalk_test_module:unload(ModName),
    rm_temp_dir(Dir).

native_module_editable_target_project_test() ->
    Mod = bt_native_save_editable_mod,
    Src = <<
        "-module(bt_native_save_editable_mod).\n"
        "-export([go/0]).\n"
        "go() -> ok.\n"
    >>,
    {Dir, ErlPath, _} = setup_project_native(Mod, Src),
    try
        %% A project-owned, loaded native with readable source is editable.
        ?assertEqual(
            {ok, ErlPath},
            beamtalk_repl_ops_browse_native:native_module_editable_target(Mod)
        )
    after
        teardown_project_native(Dir, Mod)
    end.

native_module_editable_target_unknown_test() ->
    %% A module that is not even loaded has no compile-info source → not editable.
    ?assertEqual(
        {error, not_editable},
        beamtalk_repl_ops_browse_native:native_module_editable_target(
            bt_native_save_definitely_not_loaded_xyz
        )
    ).

save_native_source_clean_compile_test() ->
    Mod = bt_native_save_clean_mod,
    Src = <<
        "-module(bt_native_save_clean_mod).\n"
        "-export([go/0]).\n"
        "go() -> v1.\n"
    >>,
    {Dir, ErlPath, _} = setup_project_native(Mod, Src),
    try
        ?assertEqual(v1, bt_native_save_clean_mod:go()),
        NewSrc = <<
            "-module(bt_native_save_clean_mod).\n"
            "-export([go/0]).\n"
            "go() -> v2.\n"
        >>,
        Params = #{
            <<"module">> => <<"bt_native_save_clean_mod">>,
            <<"source">> => NewSrc
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-native-source">>, Params, undefined, self()
        ),
        ?assertMatch({value, #{<<"ok">> := true}}, Result),
        %% The module was reloaded into the live VM (new code runs).
        ?assertEqual(v2, bt_native_save_clean_mod:go()),
        %% The source was written to disk.
        ?assertEqual({ok, NewSrc}, file:read_file(ErlPath))
    after
        teardown_project_native(Dir, Mod)
    end.

%% BT-6784: a process waits in a native module while the module is loaded twice.
%% The second load needs the place of the code it runs: the load goes through,
%% and its reply names the process it ended.
native_reload_names_the_ended_process_test() ->
    with_native_waiter(bt_native_waiter_stuck_mod, fun(Reload, Pid, Mon) ->
        ?assertMatch({load_project, _, [], _, []}, Reload(2)),
        ?assert(is_process_alive(Pid)),
        {load_project, _, [], _, Warnings} = Reload(3),
        receive
            {'DOWN', Mon, process, Pid, Reason} -> ?assertEqual(killed, Reason)
        end,
        ?assertEqual(
            [
                iolist_to_binary([
                    "Loading bt_native_waiter_stuck_mod ended 1 process(es) that still ran its "
                    "code from before the previous load: ",
                    pid_to_list(Pid),
                    " in bt_native_waiter_stuck_mod:wait/1"
                ])
            ],
            Warnings
        ),
        ?assertEqual(3, bt_native_waiter_stuck_mod:version())
    end).

%% BT-6784: a process that leaves the old code while the load waits for it
%% survives, and gives its answer.
native_reload_waits_for_a_finishing_process_test() ->
    Mod = bt_native_waiter_finishing_mod,
    with_native_waiter(Mod, fun(Reload, Pid, Mon) ->
        ?assertMatch({load_project, _, [], _, []}, Reload(2)),
        ?assert(erlang:check_process_code(Pid, Mod)),
        %% Compiled first, so that the release falls inside the load's wait.
        Path = proplists:get_value(source, Mod:module_info(compile)),
        {ok, Mod, Binary} = compile:file(Path, [binary]),
        _ = erlang:send_after(100, Pid, release),
        ?assertEqual(
            {{module, Mod}, []},
            beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                beamtalk_repl_loader_support:load_module_binary(Mod, Path, Binary)
            end)
        ),
        receive
            {'DOWN', Mon, process, Pid, Reason} -> ?assertEqual({answered, 1}, Reason)
        end
    end).

%% BT-6802: a save loads the module once, so a process that waits in the running
%% version survives it. The next save needs that version's place: it ends the
%% process and names it.
save_native_source_loads_once_test() ->
    Mod = bt_native_waiter_saved_mod,
    with_native_waiter(Mod, fun(_Reload, Pid, _Mon) ->
        {value, First} = save_native(Mod, native_waiter_source(Mod, 2)),
        ?assertMatch(#{<<"ok">> := true}, First),
        ?assertNot(is_map_key(<<"warnings">>, First)),
        ?assertEqual(2, Mod:version()),
        ?assert(is_process_alive(Pid)),
        {value, #{<<"ok">> := true, <<"warnings">> := [Warning]}} =
            save_native(Mod, native_waiter_source(Mod, 3)),
        ?assertNotEqual(nomatch, binary:match(Warning, list_to_binary(pid_to_list(Pid)))),
        ?assertNot(is_process_alive(Pid))
    end).

%% BT-6802: a source that compiles but that the load refuses leaves the file and
%% the running version as they were.
save_native_source_refused_by_the_load_test() ->
    Mod = bt_native_save_on_load_mod,
    Src = <<"-module(bt_native_save_on_load_mod).\n-export([go/0]).\ngo() -> v1.\n">>,
    {Dir, ErlPath, _} = setup_project_native(Mod, Src),
    try
        {value, #{<<"errors">> := [Error]}} = save_native(Mod, [
            "-module(bt_native_save_on_load_mod).\n-export([go/0]).\n-on_load(refuse/0).\n"
            "refuse() -> refused.\ngo() -> v2.\n"
        ]),
        ?assertMatch(
            #{
                <<"kind">> := <<"load_error">>,
                <<"message">> := <<"Failed to load compiled module: on_load_failure">>
            },
            Error
        ),
        ?assertEqual(list_to_binary(ErlPath), maps:get(<<"path">>, Error)),
        ?assertEqual({ok, Src}, file:read_file(ErlPath)),
        ?assertEqual(v1, bt_native_save_on_load_mod:go())
    after
        teardown_project_native(Dir, Mod)
    end.

%% A file in Latin-1 is read as UTF-8 text, and saving it keeps its encoding.
save_native_source_keeps_latin1_test() ->
    Mod = bt_native_save_latin1_mod,
    Head = <<"%% coding: latin-1\n-module(bt_native_save_latin1_mod).\n-export([go/0]).\n">>,
    {Dir, ErlPath, _} = setup_project_native(Mod, <<Head/binary, "go() -> \"caf", 16#E9, "\".\n">>),
    try
        {value, #{<<"content">> := Content}} = beamtalk_repl_ops_browse:handle_term(
            <<"browse-native-source">>, #{<<"module">> => atom_to_binary(Mod)}, undefined, self()
        ),
        ?assertEqual(<<Head/binary, "go() -> \"café\".\n"/utf8>>, Content),

        {value, Saved} = save_native(Mod, <<Head/binary, "go() -> \"thé\".\n"/utf8>>),
        ?assertMatch(#{<<"ok">> := true}, Saved),
        Written = <<Head/binary, "go() -> \"th", 16#E9, "\".\n">>,
        ?assertEqual({ok, Written}, file:read_file(ErlPath)),
        ?assertEqual([$t, $h, 16#E9], bt_native_save_latin1_mod:go()),

        {value, #{<<"errors">> := [Error]}} =
            save_native(Mod, <<Head/binary, "go() -> \"∞\".\n"/utf8>>),
        ?assertMatch(
            #{<<"message">> := <<"The file says that it is in Latin-1", _/binary>>}, Error
        ),
        ?assertEqual({ok, Written}, file:read_file(ErlPath))
    after
        teardown_project_native(Dir, Mod)
    end.

save_native(Mod, Source) ->
    beamtalk_repl_ops_load:handle_term(
        <<"save-native-source">>,
        #{<<"module">> => atom_to_binary(Mod), <<"source">> => iolist_to_binary(Source)},
        undefined,
        self()
    ).

%% Run `Fun(Reload, Pid, Monitor)` with a project whose native module `Mod` has a
%% process waiting in it. `Reload(Version)` rewrites the module and loads the project.
with_native_waiter(Mod, Fun) ->
    {Dir, ErlPath, _} = setup_project_native(Mod, native_waiter_source(Mod, 1)),
    Project = filename:absname(Dir),
    Reload = fun(Version) ->
        ok = file:write_file(ErlPath, native_waiter_source(Mod, Version)),
        beamtalk_repl_ops_load:handle_term(
            <<"load-project">>,
            #{<<"path">> => list_to_binary(Project), <<"force">> => true},
            undefined,
            undefined
        )
    end,
    Test = self(),
    {Pid, Mon} = spawn_monitor(fun() -> exit({answered, Mod:wait(Test)}) end),
    receive
        {waiting, Pid} -> ok
    end,
    try
        Fun(Reload, Pid, Mon)
    after
        exit(Pid, kill),
        teardown_project_native(Dir, Mod)
    end.

native_waiter_source(Mod, Version) ->
    V = integer_to_list(Version),
    [
        "-module(",
        atom_to_list(Mod),
        ").\n-export([wait/1, version/0]).\nversion() -> ",
        V,
        ".\nwait(Test) ->\n    Test ! {waiting, self()},\n"
        "    receive release -> ",
        V,
        " end.\n"
    ].

save_native_source_second_save_targets_real_file_test() ->
    %% Regression: after the first save, the validation compile must NOT leave the
    %% module's compile-info `source` pointing at the (deleted) temp `.erl`.
    %% Otherwise the SECOND save re-derives the editable target as the temp path
    %% and writes there, leaving the real `.erl` stale. Two consecutive saves must
    %% both land on the real file.
    Mod = bt_native_save_twice_mod,
    Src = <<
        "-module(bt_native_save_twice_mod).\n"
        "-export([go/0]).\n"
        "go() -> v1.\n"
    >>,
    {Dir, ErlPath, _} = setup_project_native(Mod, Src),
    try
        Save = fun(NewSrc) ->
            Params = #{
                <<"module">> => <<"bt_native_save_twice_mod">>,
                <<"source">> => NewSrc
            },
            beamtalk_repl_ops_load:handle_term(
                <<"save-native-source">>, Params, undefined, self()
            )
        end,
        Src2 = <<
            "-module(bt_native_save_twice_mod).\n"
            "-export([go/0]).\n"
            "go() -> v2.\n"
        >>,
        ?assertMatch({value, #{<<"ok">> := true}}, Save(Src2)),
        ?assertEqual(v2, bt_native_save_twice_mod:go()),
        ?assertEqual({ok, Src2}, file:read_file(ErlPath)),
        %% After the first save, the editable target must still be the REAL file
        %% (not a deleted temp) — this is the property the bug violated.
        ?assertEqual(
            {ok, ErlPath},
            beamtalk_repl_ops_browse_native:native_module_editable_target(Mod)
        ),
        %% The second save must also write the real file and reload the module.
        Src3 = <<
            "-module(bt_native_save_twice_mod).\n"
            "-export([go/0]).\n"
            "go() -> v3.\n"
        >>,
        ?assertMatch({value, #{<<"ok">> := true}}, Save(Src3)),
        ?assertEqual(v3, bt_native_save_twice_mod:go()),
        ?assertEqual({ok, Src3}, file:read_file(ErlPath)),
        %% No orphaned validation-temp file left behind.
        ?assertEqual([ErlPath], filelib:wildcard(filename:join(filename:dirname(ErlPath), "*")))
    after
        teardown_project_native(Dir, Mod)
    end.

%% BT-5017: the validation compile reads a copy staged under a unique
%% `.bt-staging.*` directory, not a fixed sibling `.erl` in native/ that the
%% project scan would pick up after a crash. Observed by call-tracing
%% `compile:file/2` in this process, so there is no timing in it.
save_native_source_stages_in_unique_scratch_dir_test() ->
    Mod = bt_native_save_stage_mod,
    Src = <<
        "-module(bt_native_save_stage_mod).\n"
        "-export([go/0]).\n"
        "go() -> v1.\n"
    >>,
    {Dir, ErlPath, _} = setup_project_native(Mod, Src),
    NewSrc = <<
        "-module(bt_native_save_stage_mod).\n"
        "-export([go/0]).\n"
        "go() -> v2.\n"
    >>,
    try
        {Result, Calls} = beamtalk_test_trace:calls_during(
            fun() ->
                beamtalk_repl_ops_load:handle_term(
                    <<"save-native-source">>,
                    #{<<"module">> => <<"bt_native_save_stage_mod">>, <<"source">> => NewSrc},
                    undefined,
                    self()
                )
            end,
            [{compile, file, 2}]
        ),
        ?assertMatch({value, #{<<"ok">> := true}}, Result),
        Compiled = [Path || {compile, file, [Path, _Opts]} <- Calls],
        %% First compile reads the staged copy, the second the real file.
        ?assertMatch([Staged, ErlPath] when Staged =/= ErlPath, Compiled),
        [Staged | _] = Compiled,
        ?assertEqual(filename:basename(ErlPath), filename:basename(Staged)),
        StagingName = filename:basename(filename:dirname(Staged)),
        ?assert(beamtalk_workspace_file:is_staging_dir_name(StagingName)),
        %% Nothing is left in native/ after the save.
        ?assertEqual([ErlPath], filelib:wildcard(filename:join(filename:dirname(ErlPath), "*"))),
        ?assertEqual(
            [ErlPath],
            beamtalk_workspace_project_files:find_erl_files(filename:dirname(ErlPath), false)
        )
    after
        teardown_project_native(Dir, Mod)
    end.

%% A `.bt-staging.*` directory a crashed save left behind is not a project
%% module: the load-project scan skips it.
find_erl_files_skips_staging_dirs_test() ->
    Mod = bt_native_save_skip_mod,
    Src = <<"-module(bt_native_save_skip_mod).\n">>,
    {Dir, ErlPath, _} = setup_project_native(Mod, Src),
    try
        Stray = filename:join([
            filename:dirname(ErlPath), ".bt-staging.42", filename:basename(ErlPath)
        ]),
        ok = filelib:ensure_path(filename:dirname(Stray)),
        ok = file:write_file(Stray, Src),
        ?assertEqual(
            [ErlPath],
            beamtalk_workspace_project_files:find_erl_files(filename:dirname(ErlPath), false)
        )
    after
        teardown_project_native(Dir, Mod)
    end.

save_native_source_compile_error_leaves_disk_untouched_test() ->
    Mod = bt_native_save_err_mod,
    Src = <<
        "-module(bt_native_save_err_mod).\n"
        "-export([go/0]).\n"
        "go() -> ok.\n"
    >>,
    {Dir, ErlPath, _} = setup_project_native(Mod, Src),
    try
        %% A syntactically broken edit.
        BadSrc = <<
            "-module(bt_native_save_err_mod).\n"
            "-export([go/0]).\n"
            "go( -> ok.\n"
        >>,
        Params = #{
            <<"module">> => <<"bt_native_save_err_mod">>,
            <<"source">> => BadSrc
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-native-source">>, Params, undefined, self()
        ),
        %% Structured compile errors, not a crash.
        ?assertMatch({value, #{<<"errors">> := [_ | _]}}, Result),
        {value, #{<<"errors">> := [ErrMap | _]}} = Result,
        ?assertEqual(<<"compile_error">>, maps:get(<<"kind">>, ErrMap)),
        %% The error is retargeted at the real `.erl` path (not the temp file).
        ?assertEqual(list_to_binary(ErlPath), maps:get(<<"path">>, ErrMap)),
        %% Fail-safe: the on-disk source is untouched and the live module still
        %% runs the original code.
        ?assertEqual({ok, Src}, file:read_file(ErlPath)),
        ?assertEqual(ok, bt_native_save_err_mod:go())
    after
        teardown_project_native(Dir, Mod)
    end.

save_native_source_rejects_unknown_module_test() ->
    %% A module the workspace never loaded is rejected read-only (no atom / no
    %% project source), as a structured #beamtalk_error{}, never a disk write.
    Params = #{
        <<"module">> => <<"bt_native_save_unknown_module_qwerty">>,
        <<"source">> => <<"-module(x).\n">>
    },
    Result = beamtalk_repl_ops_load:handle_term(
        <<"save-native-source">>, Params, undefined, self()
    ),
    ?assertMatch({error, _}, Result).

save_native_source_requires_module_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_repl_ops_load:handle_term(
            <<"save-native-source">>,
            #{<<"module">> => <<>>, <<"source">> => <<"x">>},
            undefined,
            self()
        )
    ).

save_native_source_requires_source_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_repl_ops_load:handle_term(
            <<"save-native-source">>,
            #{<<"module">> => <<"bt_native_save_clean_mod">>, <<"source">> => <<>>},
            undefined,
            self()
        )
    ).

%%====================================================================
%% save-section
%%
%% Add/rename a `// === Name ===` divider comment directly in a project-owned
%% `.bt` source file. Real project + real loaded class (workspace_meta with a
%% project_path, so `classify_source_file/1` sees the source as flushable) —
%% mirrors `save-native-source`'s real-project setup above, just for a `.bt`
%% class instead of a native `.erl` module.
%%====================================================================

setup_project_class(ClassName, Src) ->
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Tmp = unicode:characters_to_list(element(2, beamtalk_file:'tempDirectory'())),
    Proj = Tmp ++ "/bt_section_" ++ beamtalk_test_unique:id(),
    ok = file:make_dir(Proj),
    ok = file:write_file(
        filename:join(Proj, "beamtalk.toml"), <<"[package]\nname = \"sectionpkg\"\n">>
    ),
    SrcDir = filename:join(Proj, "src"),
    ok = filelib:ensure_dir(filename:join(SrcDir, "anchor")),
    Path = filename:join(SrcDir, atom_to_list(ClassName) ++ ".bt"),
    ok = file:write_file(Path, Src),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"section_ws">>,
        project_path => list_to_binary(Proj),
        created_at => erlang:system_time(second),
        %% `mode => run` is "run mode" (see `beamtalk_workspace_meta:init/1`):
        %% it skips computing a `metadata_path` under the real
        %% `~/.beamtalk/workspaces/<id>/metadata.json`, so `init/1`'s
        %% `load_metadata_from_disk/1` never re-loads a STALE `project_path`
        %% persisted there by an earlier test run using the same
        %% `workspace_id`. Without this, a second run of this suite silently
        %% clobbers the freshly-passed `project_path` with whatever an earlier
        %% run last persisted — a real bug found while writing this test, not
        %% a hypothetical.
        mode => run
    }),
    State0 = beamtalk_repl_state:new(),
    {ok, _, _State1} = beamtalk_repl_loader:handle_load(
        Path, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    {Proj, Path}.

teardown_project_class(Proj) ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    %% The loaded `BtSection*Class` classes (and their xref rows) would otherwise
    %% outlive the test and show up as implementors in later modules (BT-4962).
    lists:foreach(
        fun({Name, Module}) ->
            case atom_to_list(Name) of
                "BtSection" ++ _ ->
                    beamtalk_test_class:stop(Name),
                    ok = beamtalk_test_module:unload(Module),
                    ok = beamtalk_xref:purge_class(Name);
                _ ->
                    ok
            end
        end,
        beamtalk_class_registry:live_class_entries()
    ),
    rm_temp_dir(Proj).

save_section_renames_existing_divider_test() ->
    Src = <<
        "Object subclass: BtSectionRenameClass\n"
        "\n"
        "  foo => 1\n"
        "\n"
        "  // === Old Section ===\n"
        "\n"
        "  bar => 2\n"
    >>,
    {Proj, Path} = setup_project_class(bt_section_rename_class, Src),
    try
        Params = #{
            <<"class">> => <<"BtSectionRenameClass">>,
            <<"new_name">> => <<"New Section">>,
            <<"old_name">> => <<"Old Section">>
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-section">>, Params, undefined, self()
        ),
        ?assertMatch({value, #{<<"ok">> := true}}, Result),
        {ok, NewSrc} = file:read_file(Path),
        ?assert(binary:match(NewSrc, <<"// === New Section ===">>) =/= nomatch),
        ?assertEqual(nomatch, binary:match(NewSrc, <<"Old Section">>)),
        %% Everything else — including the method bodies — is untouched.
        ?assert(binary:match(NewSrc, <<"foo => 1">>) =/= nomatch),
        ?assert(binary:match(NewSrc, <<"bar => 2">>) =/= nomatch)
    after
        teardown_project_class(Proj)
    end.

%% `finish_section_write/4` must re-read the target
%% file immediately before writing and reject the write if it no longer
%% matches the `Source` the edit was computed from — e.g. a concurrent
%% method-body flush landed on the file after this op's own read. Exercises
%% `finish_section_write/4` directly (exported under `-ifdef(TEST)`) since
%% racing a real concurrent write against the near-instantaneous read-then-
%% write window inside `save_section/5` isn't reliably reproducible.
save_section_write_rejects_stale_source_test() ->
    Dir = make_temp_dir(),
    try
        OriginalSource = <<"Object subclass: BtSectionConflictClass\n\n  foo => 1\n">>,
        Path = write_temp_file(Dir, "bt_section_conflict_class.bt", OriginalSource),
        %% Simulate a concurrent write (e.g. another session's ADR 0082 flush)
        %% landing on `Path` after this op's own read but before its write.
        ConcurrentSource = <<"Object subclass: BtSectionConflictClass\n\n  foo => 99\n">>,
        ok = file:write_file(Path, ConcurrentSource),
        NewSource =
            <<"Object subclass: BtSectionConflictClass\n\n  // === New ===\n\n  foo => 1\n">>,
        Result = beamtalk_repl_ops_load:finish_section_write(
            Path, <<"BtSectionConflictClass">>, OriginalSource, NewSource
        ),
        ?assertMatch(
            {error, {beamtalk_error, external_edit, 'Workspace', _, _, _, _}}, Result
        ),
        %% Nothing was written: disk still holds the concurrent write, not
        %% this op's `NewSource` (which would have silently reverted it) and
        %% not the original stale `Source` either.
        {ok, OnDisk} = file:read_file(Path),
        ?assertEqual(ConcurrentSource, OnDisk)
    after
        rm_temp_dir(Dir)
    end.

save_section_inserts_new_divider_before_method_test() ->
    Src = <<
        "Object subclass: BtSectionInsertClass\n"
        "\n"
        "  foo => 1\n"
        "\n"
        "  bar => 2\n"
    >>,
    {Proj, Path} = setup_project_class(bt_section_insert_class, Src),
    try
        Params = #{
            <<"class">> => <<"BtSectionInsertClass">>,
            <<"new_name">> => <<"New Section">>,
            <<"before_selector">> => <<"bar">>,
            <<"before_side">> => <<"instance">>
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-section">>, Params, undefined, self()
        ),
        ?assertMatch({value, #{<<"ok">> := true}}, Result),
        {ok, NewSrc} = file:read_file(Path),
        %% The new divider line lands directly above `bar`, at `bar`'s own
        %% two-space indentation.
        ?assert(binary:match(NewSrc, <<"  // === New Section ===\n">>) =/= nomatch),
        {DividerPos, _} = binary:match(NewSrc, <<"// === New Section ===">>),
        {BarPos, _} = binary:match(NewSrc, <<"bar => 2">>),
        ?assert(DividerPos < BarPos)
    after
        teardown_project_class(Proj)
    end.

%% The divider goes directly above the method. When it stands behind another one on its line,
%% it goes above that line and its doc comment (BT-7141).
save_section_puts_the_divider_above_the_line_test_() ->
    Header = <<"Object subclass: BtSectionSharedClass\n\n">>,
    New = <<"  // === Mine ===\n">>,
    [
        fun() ->
            {Proj, Path} = setup_project_class(
                bt_section_shared_class, <<Header/binary, Above/binary, Below/binary>>
            ),
            try
                Params = #{
                    <<"class">> => <<"BtSectionSharedClass">>,
                    <<"new_name">> => <<"Mine">>,
                    <<"before_selector">> => Selector,
                    <<"before_side">> => <<"instance">>
                },
                ?assertMatch(
                    {value, #{<<"ok">> := true}},
                    beamtalk_repl_ops_load:handle_term(
                        <<"save-section">>, Params, undefined, self()
                    )
                ),
                ?assertEqual(
                    {ok, <<Header/binary, Above/binary, New/binary, Below/binary>>},
                    file:read_file(Path)
                ),
                %% The file still parses, and the method is in the section.
                {ok, Written} = file:read_file(Path),
                {ok, Categories} = beamtalk_compiler:categorize_methods(
                    Written, 'BtSectionSharedClass'
                ),
                ?assert(
                    lists:member(Selector, [
                        S
                     || #{name := <<"Mine">>, methods := Methods} <- Categories,
                        #{selector := S} <- Methods
                    ])
                ),
                ?assertMatch(
                    {ok, _, _},
                    beamtalk_repl_loader:handle_load(
                        Path,
                        beamtalk_repl_state:new(),
                        beamtalk_repl_compiler:build_class_indexes()
                    )
                )
            after
                teardown_project_class(Proj)
            end
        end
     || {Selector, Above, Below} <- [
            {<<"one">>, <<>>, <<"  /// One.\n  one => 1. two => 2\n  three => 3\n">>},
            {<<"two">>, <<>>, <<"  /// One.\n  one => 1. two => 2\n  three => 3\n">>},
            {<<"three">>, <<"  /// One.\n  one => 1. two => 2\n">>, <<"  three => 3\n">>},
            {<<"one">>, <<>>,
                <<"  /// One.\n  @expect unused\n  one => 1. two => 2\n  three => 3\n">>},
            %% A directive can have its method on the same line: that one stays above.
            {<<"two">>, <<"  // === Old ===\n  @expect unused one => 1\n">>,
                <<"  two => 2\n  three => 3\n">>},
            {<<"three">>, <<"  // === Old ===\n  @expect unused one => 1\n">>,
                <<"  two => 2. three => 3\n">>},
            {<<"two">>, <<"  zero => 0\n">>,
                <<"  /// One.\n  @expect unused\n  one => 1. two => 2\n">>},
            {<<"two">>, <<"  zero => 0\n">>, <<"  one => [\n    1\n  ] value. two => 2\n">>}
        ]
    ].

%% No line of its own to go above, and one that a section starts at already (BT-7154).
save_section_refuses_a_place_that_is_not_free_test_() ->
    [
        fun() ->
            {Proj, Path} = setup_project_class(bt_section_refused_class, Text),
            try
                Params = #{
                    <<"class">> => <<"BtSectionRefusedClass">>,
                    <<"new_name">> => <<"Mine">>,
                    <<"before_selector">> => <<"two">>,
                    <<"before_side">> => <<"instance">>
                },
                {error, #beamtalk_error{kind = invalid_argument, message = Message}} =
                    beamtalk_repl_ops_load:handle_term(
                        <<"save-section">>, Params, undefined, self()
                    ),
                ?assert(beamtalk_test_assert:contains(Message, Says)),
                ?assertEqual({ok, Text}, file:read_file(Path))
            after
                teardown_project_class(Proj)
            end
        end
     || {Text, Says} <- [
            {<<"Object subclass: BtSectionRefusedClass one => 1. two => 2\n">>,
                <<"No section can start above 'two'">>},
            {
                <<
                    "Object subclass: BtSectionRefusedClass\n"
                    "  // === Old ===\n  one => 1. two => 2\n"
                >>,
                <<"already has a section">>
            }
        ]
    ].

%% Inserting a new divider directly above a method that already starts a
%% NAMED category would write two divider lines back-to-back with nothing
%% between them — `find_divider_span` keeps only the nearer one, so the
%% existing "Old Section" divider would be silently orphaned rather than
%% cleanly split. This must be rejected, not silently corrupt the file.
save_section_insert_before_existing_section_start_is_rejected_test() ->
    Src = <<
        "Object subclass: BtSectionCollideClass\n"
        "\n"
        "  foo => 1\n"
        "\n"
        "  // === Old Section ===\n"
        "\n"
        "  bar => 2\n"
    >>,
    {Proj, Path} = setup_project_class(bt_section_collide_class, Src),
    try
        Params = #{
            <<"class">> => <<"BtSectionCollideClass">>,
            <<"new_name">> => <<"New Section">>,
            <<"before_selector">> => <<"bar">>,
            <<"before_side">> => <<"instance">>
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-section">>, Params, undefined, self()
        ),
        ?assertMatch({error, _}, Result),
        %% The source file is untouched — a rejected insert must not partially
        %% write.
        ?assertEqual({ok, Src}, file:read_file(Path))
    after
        teardown_project_class(Proj)
    end.

%% Inserting before a method that is NOT a category's first method (i.e. a
%% later method already inside a named section) is a legitimate split and
%% must succeed.
save_section_insert_splits_an_existing_section_test() ->
    Src = <<
        "Object subclass: BtSectionSplitClass\n"
        "\n"
        "  // === Section ===\n"
        "\n"
        "  foo => 1\n"
        "\n"
        "  bar => 2\n"
    >>,
    {Proj, Path} = setup_project_class(bt_section_split_class, Src),
    try
        Params = #{
            <<"class">> => <<"BtSectionSplitClass">>,
            <<"new_name">> => <<"Later Half">>,
            <<"before_selector">> => <<"bar">>,
            <<"before_side">> => <<"instance">>
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-section">>, Params, undefined, self()
        ),
        ?assertMatch({value, #{<<"ok">> := true}}, Result),
        {ok, NewSrc} = file:read_file(Path),
        ?assert(binary:match(NewSrc, <<"// === Section ===">>) =/= nomatch),
        ?assert(binary:match(NewSrc, <<"// === Later Half ===">>) =/= nomatch)
    after
        teardown_project_class(Proj)
    end.

save_section_old_name_not_found_test() ->
    Src = <<"Object subclass: BtSectionMissingClass\n\n  foo => 1\n">>,
    {Proj, _Path} = setup_project_class(bt_section_missing_class, Src),
    try
        Params = #{
            <<"class">> => <<"BtSectionMissingClass">>,
            <<"new_name">> => <<"New Section">>,
            <<"old_name">> => <<"Nonexistent Section">>
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-section">>, Params, undefined, self()
        ),
        ?assertMatch({error, _}, Result)
    after
        teardown_project_class(Proj)
    end.

save_section_rejects_unknown_class_test() ->
    Params = #{
        <<"class">> => <<"BtSectionDefinitelyNotLoadedQwerty">>,
        <<"new_name">> => <<"New Section">>,
        <<"old_name">> => <<"Old Section">>
    },
    Result = beamtalk_repl_ops_load:handle_term(<<"save-section">>, Params, undefined, self()),
    ?assertMatch({error, _}, Result).

save_section_requires_class_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_repl_ops_load:handle_term(
            <<"save-section">>,
            #{<<"class">> => <<>>, <<"new_name">> => <<"X">>, <<"old_name">> => <<"Y">>},
            undefined,
            self()
        )
    ).

save_section_requires_new_name_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_repl_ops_load:handle_term(
            <<"save-section">>,
            #{<<"class">> => <<"Counter">>, <<"new_name">> => <<>>, <<"old_name">> => <<"Y">>},
            undefined,
            self()
        )
    ).

save_section_requires_old_name_or_before_selector_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_repl_ops_load:handle_term(
            <<"save-section">>,
            #{<<"class">> => <<"Counter">>, <<"new_name">> => <<"X">>},
            undefined,
            self()
        )
    ).

%% A `new_name` with an embedded newline would inject arbitrary extra source
%% lines into the file if spliced verbatim — must be rejected, not written.
save_section_rejects_new_name_with_newline_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_repl_ops_load:handle_term(
            <<"save-section">>,
            #{
                <<"class">> => <<"Counter">>,
                <<"new_name">> => <<"Bad\nName">>,
                <<"old_name">> => <<"Y">>
            },
            undefined,
            self()
        )
    ).

%% A whitespace-only `new_name` composes a line `parse_divider_name` itself
%% rejects — the section would silently vanish with no error if allowed.
save_section_rejects_blank_new_name_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_repl_ops_load:handle_term(
            <<"save-section">>,
            #{
                <<"class">> => <<"Counter">>,
                <<"new_name">> => <<"   ">>,
                <<"old_name">> => <<"Y">>
            },
            undefined,
            self()
        )
    ).

%% Passing both `old_name` and `before_selector` is an ambiguous request —
%% the mode dispatch must not silently pick rename over insert.
save_section_rejects_old_name_and_before_selector_together_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_repl_ops_load:handle_term(
            <<"save-section">>,
            #{
                <<"class">> => <<"Counter">>,
                <<"new_name">> => <<"X">>,
                <<"old_name">> => <<"Y">>,
                <<"before_selector">> => <<"increment">>
            },
            undefined,
            self()
        )
    ).

%% Two categories sharing the same divider name — renaming must not silently
%% pick the first match; the ambiguity has to be surfaced.
save_section_rename_rejects_duplicate_section_names_test() ->
    Src = <<
        "Object subclass: BtSectionDupClass\n"
        "\n"
        "  // === Dup ===\n"
        "\n"
        "  foo => 1\n"
        "\n"
        "  // === Dup ===\n"
        "\n"
        "  bar => 2\n"
    >>,
    {Proj, Path} = setup_project_class(bt_section_dup_class, Src),
    try
        Params = #{
            <<"class">> => <<"BtSectionDupClass">>,
            <<"new_name">> => <<"New">>,
            <<"old_name">> => <<"Dup">>
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-section">>, Params, undefined, self()
        ),
        ?assertMatch({error, _}, Result),
        %% Rejected — the source file is untouched.
        ?assertEqual({ok, Src}, file:read_file(Path))
    after
        teardown_project_class(Proj)
    end.

%% A divider name containing `/`/`=` (all legal per `parse_divider_name`)
%% must not confuse the rename splice — the line is rebuilt from the
%% located span's own indentation, never by substring-searching for the old
%% name inside the divider line's bytes.
save_section_rename_handles_name_with_slash_and_equals_test() ->
    Src = <<
        "Object subclass: BtSectionSlashClass\n"
        "\n"
        "  // === A/B = C ===\n"
        "\n"
        "  foo => 1\n"
    >>,
    {Proj, Path} = setup_project_class(bt_section_slash_class, Src),
    try
        Params = #{
            <<"class">> => <<"BtSectionSlashClass">>,
            <<"new_name">> => <<"Renamed">>,
            <<"old_name">> => <<"A/B = C">>
        },
        Result = beamtalk_repl_ops_load:handle_term(
            <<"save-section">>, Params, undefined, self()
        ),
        ?assertMatch({value, #{<<"ok">> := true}}, Result),
        {ok, NewSrc} = file:read_file(Path),
        ?assert(binary:match(NewSrc, <<"// === Renamed ===">>) =/= nomatch),
        ?assertEqual(nomatch, binary:match(NewSrc, <<"A/B = C">>)),
        ?assert(binary:match(NewSrc, <<"foo => 1">>) =/= nomatch)
    after
        teardown_project_class(Proj)
    end.

%%====================================================================
%% ADR 0098 Phase 4 — build-artifact provenance on workspace attach
%%====================================================================

%% A schema this reader doesn't understand → stale (rebuild), never an error.
provenance_unknown_schema_is_stale_test() ->
    Stamp = #{
        <<"schema">> => 999,
        <<"beamtalk_version">> => <<"9.9.9">>,
        <<"otp_release">> => beamtalk_workspace_build_provenance:current_otp_release()
    },
    ?assertMatch({stale, _}, beamtalk_workspace_build_provenance:stamp_matches_current(Stamp)).

%% A stamp built for a different OTP release → stale even if the version matches.
provenance_otp_mismatch_is_stale_test() ->
    Stamp = #{
        <<"schema">> => 1,
        <<"beamtalk_version">> => stamp_version(),
        <<"otp_release">> => <<"1-0.0">>
    },
    ?assertMatch({stale, _}, beamtalk_workspace_build_provenance:stamp_matches_current(Stamp)).

%% A stamp with no OTP key → stale (the older-toolchain case).
provenance_missing_otp_key_is_stale_test() ->
    Stamp = #{<<"schema">> => 1, <<"beamtalk_version">> => stamp_version()},
    ?assertMatch({stale, _}, beamtalk_workspace_build_provenance:stamp_matches_current(Stamp)).

%% A stamp matching the running toolchain → fresh.
provenance_matching_stamp_is_fresh_test() ->
    Stamp = #{
        <<"schema">> => 1,
        <<"beamtalk_version">> => stamp_version(),
        <<"otp_release">> => beamtalk_workspace_build_provenance:current_otp_release()
    },
    ?assertEqual(fresh, beamtalk_workspace_build_provenance:stamp_matches_current(Stamp)).

%% Version mismatch → stale. Only assert when the compiler port can report a
%% version; otherwise the version axis is not testable and the OTP axis covers
%% staleness (the compiler server is not started in this EUnit context).
provenance_version_mismatch_is_stale_test() ->
    case safe_version() of
        undefined ->
            ok;
        _ ->
            Stamp = #{
                <<"schema">> => 1,
                <<"beamtalk_version">> => <<"0.0.0-not-current">>,
                <<"otp_release">> => beamtalk_workspace_build_provenance:current_otp_release()
            },
            ?assertMatch(
                {stale, _}, beamtalk_workspace_build_provenance:stamp_matches_current(Stamp)
            )
    end.

provenance_read_stamp_round_trip_test() ->
    Dir = make_temp_dir(),
    try
        StampPath = filename:join(Dir, ".beamtalk-stamp.json"),
        ok = file:write_file(StampPath, <<"{\"schema\":1,\"beamtalk_version\":\"x\"}">>),
        ?assertMatch(
            {ok, #{<<"schema">> := 1}},
            beamtalk_workspace_build_provenance:read_provenance_stamp(StampPath)
        )
    after
        rm_temp_dir(Dir)
    end.

provenance_read_corrupt_stamp_is_error_test() ->
    Dir = make_temp_dir(),
    try
        StampPath = filename:join(Dir, ".beamtalk-stamp.json"),
        ok = file:write_file(StampPath, <<"{ not json">>),
        ?assertMatch(
            {error, _}, beamtalk_workspace_build_provenance:read_provenance_stamp(StampPath)
        )
    after
        rm_temp_dir(Dir)
    end.

provenance_read_missing_stamp_is_error_test() ->
    ?assertMatch(
        {error, _},
        beamtalk_workspace_build_provenance:read_provenance_stamp(
            "does/not/exist/.beamtalk-stamp.json"
        )
    ).

%% A project with no stamp is NOT forced: the workspace recompiles project
%% sources from scratch on attach anyway, so there is nothing on-disk to
%% invalidate — and it must never fabricate a stamp the CLI's Phase-1 gate would
%% trust (the workspace compiles in-memory and never writes _build/dev/ebin).
provenance_missing_stamp_does_not_force_test() ->
    Dir = make_temp_dir(),
    try
        ?assertEqual(false, beamtalk_workspace_build_provenance:project_provenance_stale(Dir))
    after
        rm_temp_dir(Dir)
    end.

%% A project whose on-disk stamp matches the running toolchain is fresh; once the
%% stamp's OTP is tampered (an older-toolchain artifact), the next attach is
%% stale → recompile. (The full compile cycle is exercised end-to-end by the
%% repl-protocol `sync_project` case, which needs the compiler port.)
provenance_stale_stamp_flips_attach_decision_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        ProfileDir = filename:join([Dir, "_build", "dev"]),
        ok = filelib:ensure_dir(filename:join(ProfileDir, ".keep")),
        StampPath = filename:join(ProfileDir, ".beamtalk-stamp.json"),

        Fresh = #{
            <<"schema">> => 1,
            <<"beamtalk_version">> => stamp_version(),
            <<"otp_release">> => beamtalk_workspace_build_provenance:current_otp_release()
        },
        ok = file:write_file(StampPath, iolist_to_binary(json:encode(Fresh))),
        ?assertEqual(false, beamtalk_workspace_build_provenance:project_provenance_stale(Dir)),

        Tampered = Fresh#{<<"otp_release">> => <<"1-0.0">>},
        ok = file:write_file(StampPath, iolist_to_binary(json:encode(Tampered))),
        ?assertEqual(true, beamtalk_workspace_build_provenance:project_provenance_stale(Dir))
    after
        rm_temp_dir(Dir)
    end.

%% ADR 0098 §4: a dependency whose stamp was produced by a different toolchain
%% FAILS the attach (the workspace can't recompile deps) rather than loading the
%% stale dep .beam. The check runs before any module load, so this returns an
%% error without needing the compiler port.
provenance_stale_dep_fails_attach_test() ->
    Dir = filename:absname(make_temp_dir()),
    %% The sources did not change, so no build replaces the stale artifacts.
    meck:new(beamtalk_compiler, [passthrough]),
    meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
        {ok, #{current => true, dependencies => [], packages => []}}
    end),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"depfail\"\n">>),
        ok = file:make_dir(filename:join(Dir, "src")),
        %% A dep with a mismatched-OTP stamp (definitively foreign toolchain).
        DepDir = filename:join([Dir, "_build", "deps", "utils"]),
        ok = filelib:ensure_dir(filename:join(DepDir, ".keep")),
        DepStamp = filename:join(DepDir, ".beamtalk-stamp.json"),
        Stamp = #{
            <<"schema">> => 1,
            <<"beamtalk_version">> => stamp_version(),
            <<"otp_release">> => <<"1-0.0">>
        },
        ok = file:write_file(DepStamp, iolist_to_binary(json:encode(Stamp))),
        ?assertMatch(
            {error, #beamtalk_error{kind = stale_dependency}},
            beamtalk_workspace_project_sync:sync_project(Dir, #{})
        )
    after
        meck:unload(beamtalk_compiler),
        rm_temp_dir(Dir)
    end.

%% A stale dep stamp is collected; an unstamped dep (a pre-stamp build) is not —
%% only a definitively foreign-toolchain dep blocks the attach.
provenance_collect_stale_deps_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        %% Dep A: mismatched-OTP stamp → stale.
        StaleDep = filename:join([Dir, "_build", "deps", "stale_dep"]),
        ok = filelib:ensure_dir(filename:join(StaleDep, ".keep")),
        ok = file:write_file(
            filename:join(StaleDep, ".beamtalk-stamp.json"),
            iolist_to_binary(
                json:encode(#{
                    <<"schema">> => 1,
                    <<"beamtalk_version">> => stamp_version(),
                    <<"otp_release">> => <<"1-0.0">>
                })
            )
        ),
        %% Dep B: no stamp (pre-stamp build) → not flagged.
        FreshDep = filename:join([Dir, "_build", "deps", "unstamped_dep", "ebin"]),
        ok = filelib:ensure_dir(filename:join(FreshDep, ".keep")),

        Stale = beamtalk_workspace_build_provenance:collect_stale_dep_provenance(Dir),
        ?assertMatch([{"stale_dep", _}], Stale)
    after
        rm_temp_dir(Dir)
    end.

%% A stamp present but missing the beamtalk_version key is foreign/corrupt →
%% stale (fail toward rebuild), even if OTP matches and the port is down.
provenance_missing_version_key_is_stale_test() ->
    Stamp = #{
        <<"schema">> => 1,
        <<"otp_release">> => beamtalk_workspace_build_provenance:current_otp_release()
    },
    ?assertMatch({stale, _}, beamtalk_workspace_build_provenance:stamp_matches_current(Stamp)).

%% The running OTP version is the compound `<release>-<erts>` key.
provenance_current_otp_release_is_compound_test() ->
    Otp = beamtalk_workspace_build_provenance:current_otp_release(),
    ?assert(is_binary(Otp)),
    ?assertMatch([_Rel, _Erts], binary:split(Otp, <<"-">>)).

%% The compiler port's version, or `undefined` if the server isn't running
%% (the compiler app is not started in this EUnit context). Crash-safe.
safe_version() ->
    try beamtalk_compiler_server:version() of
        {ok, V} when is_binary(V) -> V;
        _ -> undefined
    catch
        _:_ -> undefined
    end.

%% A binary version for stamps that should pass the version axis: the real
%% running version when the port is up (so it matches), or a placeholder when
%% it's down (the version axis is skipped, so the value is irrelevant). Always a
%% binary, so `json:encode/1` never sees the `undefined` atom.
stamp_version() ->
    case safe_version() of
        V when is_binary(V) -> V;
        undefined -> <<"0.0.0-test-placeholder">>
    end.

%%====================================================================
%% handle_term/4 — the protocol-shaped load-project/load-source/unload
%% entry points. Everything above this point drives the
%% underlying helpers (sync_project/2, find_bt_files/1, ...) directly;
%% these instead exercise handle_term/4 itself — the params extraction,
%% empty-source/bad-module guards, and result-tuple shaping that only run
%% at the protocol boundary.
%%====================================================================

handle_term_load_project_success_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"htlp_pkg\"\n">>),
        SrcDir = filename:join(Dir, "src"),
        ok = file:make_dir(SrcDir),
        write_temp_file(
            SrcDir, "HtlpFoo.bt", <<"Object subclass: HtlpFoo\n  value => 1\n">>
        ),
        Params = #{<<"path">> => list_to_binary(Dir)},
        Result = beamtalk_repl_ops_load:handle_term(
            <<"load-project">>, Params, undefined, undefined
        ),
        ?assertMatch({load_project, _Classes, [], _Summary, _Warnings}, Result),
        {load_project, Classes, [], Summary, _Warnings} = Result,
        ?assert(lists:member(<<"HtlpFoo">>, Classes)),
        ?assert(is_binary(Summary))
    after
        rm_temp_dir(Dir)
    end.

handle_term_load_project_missing_manifest_returns_error_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        Params = #{<<"path">> => list_to_binary(Dir)},
        Result = beamtalk_repl_ops_load:handle_term(
            <<"load-project">>, Params, undefined, undefined
        ),
        ?assertMatch({error, _}, Result)
    after
        rm_temp_dir(Dir)
    end.

%% include_tests/force default to `false` when absent from Params.
handle_term_load_project_defaults_include_tests_and_force_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"htlp_defaults\"\n">>),
        ok = file:make_dir(filename:join(Dir, "src")),
        TestDir = filename:join(Dir, "test"),
        ok = file:make_dir(TestDir),
        write_temp_file(
            TestDir, "HtlpHiddenTest.bt", <<"Object subclass: HtlpHiddenTest\n  x => 1\n">>
        ),
        Params = #{<<"path">> => list_to_binary(Dir)},
        {load_project, Classes, _Errors, _Summary, _Warnings} =
            beamtalk_repl_ops_load:handle_term(<<"load-project">>, Params, undefined, undefined),
        %% include_tests defaults to false: the test/ class is not loaded.
        ?assertNot(lists:member(<<"HtlpHiddenTest">>, Classes))
    after
        rm_temp_dir(Dir)
    end.

handle_term_load_source_empty_returns_error_test() ->
    Result = beamtalk_repl_ops_load:handle_term(
        <<"load-source">>, #{<<"source">> => <<>>}, undefined, self()
    ),
    ?assertMatch({error, #beamtalk_error{kind = empty_expression}}, Result).

handle_term_load_source_missing_key_returns_error_test() ->
    %% `source` absent from Params falls to the same `<<>>` default as an
    %% explicit empty binary.
    Result = beamtalk_repl_ops_load:handle_term(<<"load-source">>, #{}, undefined, self()),
    ?assertMatch({error, #beamtalk_error{kind = empty_expression}}, Result).

handle_term_load_source_success_test() ->
    SessionId = list_to_binary(
        "htls-ok-" ++ beamtalk_test_unique:id()
    ),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(SessionId),
    try
        ClassName = list_to_binary(
            "HtlsOk" ++ beamtalk_test_unique:id()
        ),
        Source = iolist_to_binary([<<"Object subclass: ">>, ClassName, <<"\n  value => 1\n">>]),
        Result = beamtalk_repl_ops_load:handle_term(
            <<"load-source">>, #{<<"source">> => Source}, undefined, SessionPid
        ),
        ?assertMatch({loaded, _Classes, _Warnings}, Result),
        {loaded, Classes, Warnings} = Result,
        ?assertEqual([], Warnings),
        ?assert(
            lists:any(
                fun(#{name := N}) -> iolist_to_binary([N]) =:= ClassName end, Classes
            )
        )
    after
        gen_server:stop(SessionPid)
    end.

handle_term_load_source_compile_error_returns_structured_error_test() ->
    SessionId = list_to_binary(
        "htls-err-" ++ beamtalk_test_unique:id()
    ),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(SessionId),
    try
        Result = beamtalk_repl_ops_load:handle_term(
            <<"load-source">>, #{<<"source">> => <<"invalid @@@ syntax">>}, undefined, SessionPid
        ),
        ?assertMatch({error, #beamtalk_error{}}, Result)
    after
        gen_server:stop(SessionPid)
    end.

handle_term_unload_unknown_module_returns_class_not_found_test() ->
    Result = beamtalk_repl_ops_load:handle_term(
        <<"unload">>, #{<<"module">> => <<"HtlUnloadNoSuchClassXyz">>}, undefined, self()
    ),
    ?assertMatch({error, #beamtalk_error{kind = class_not_found}}, Result).

handle_term_unload_success_test() ->
    SessionId = list_to_binary(
        "htlu-ok-" ++ beamtalk_test_unique:id()
    ),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(SessionId),
    Dir = filename:absname(make_temp_dir()),
    try
        ClassName = list_to_binary(
            "HtluOk" ++ beamtalk_test_unique:id()
        ),
        Path = write_temp_file(
            Dir,
            binary_to_list(ClassName) ++ ".bt",
            iolist_to_binary([<<"Object subclass: ">>, ClassName, <<"\n  value => 1\n">>])
        ),
        {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
        ClassAtom = binary_to_atom(ClassName, utf8),
        ?assert(beamtalk_runtime_api:class_exists(ClassAtom)),
        Result = beamtalk_repl_ops_load:handle_term(
            <<"unload">>, #{<<"module">> => ClassName}, undefined, SessionPid
        ),
        ?assertMatch({ok, _Message, <<>>, []}, Result),
        ?assertNot(beamtalk_runtime_api:class_exists(ClassAtom))
    after
        gen_server:stop(SessionPid),
        rm_temp_dir(Dir)
    end.

%% handle/4 — the WebSocket-facing wrapper: same dispatch, JSON-encoded at
%% the edge via beamtalk_repl_ops:encode/2.
handle_load_source_empty_encodes_json_error_test() ->
    Msg = {protocol_msg, <<"load-source">>, <<"h-1">>, undefined, #{}},
    Result = beamtalk_repl_ops_load:handle(
        <<"load-source">>, #{<<"source">> => <<>>}, Msg, self()
    ),
    ?assert(is_binary(Result)),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)).

handle_load_source_success_encodes_json_result_test() ->
    SessionId = list_to_binary(
        "htl-json-ok-" ++ beamtalk_test_unique:id()
    ),
    {ok, SessionPid} = beamtalk_repl_shell:start_link(SessionId),
    try
        ClassName = list_to_binary(
            "HtlJsonOk" ++ beamtalk_test_unique:id()
        ),
        Source = iolist_to_binary([<<"Object subclass: ">>, ClassName, <<"\n  value => 1\n">>]),
        Msg = {protocol_msg, <<"load-source">>, <<"h-2">>, undefined, #{}},
        Result = beamtalk_repl_ops_load:handle(
            <<"load-source">>, #{<<"source">> => Source}, Msg, SessionPid
        ),
        ?assert(is_binary(Result)),
        Decoded = json:decode(Result),
        ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded))
    after
        gen_server:stop(SessionPid)
    end.

%%====================================================================
%% collect_load_warnings/1 — the load-result-shape wrapper over
%% drain_class_warnings_by_names/1 + format_collision_warning/3.
%%
%% `beamtalk_runtime_api`/`beamtalk_class_registry` are shared, heavily-used
%% modules (per-test `meck` scoping is still process-wide for the lifetime of
%% the mock, and rebar3 eunit can run different test modules concurrently in
%% the same node — see `beamtalk_repl_loader_reindent_failure_tests`'s
%% moduledoc for the general reasoning against mocking a shared module), so
%% these drive `beamtalk_class_registry:record_class_collision_warning/3` for
%% real — the actual producer `beamtalk_object_class:update_class/2` calls on
%% a genuine collision — against a fresh, uniquely-named atom rather
%% than faulting the drain call itself.
%%====================================================================

%% A class name with no recorded collision drains to an empty warnings list.
collect_load_warnings_no_collisions_test() ->
    Name = "ClwNoCollision" ++ beamtalk_test_unique:id(),
    _ = list_to_atom(Name),
    ?assertEqual([], beamtalk_workspace_project_sync:collect_load_warnings([#{name => Name}])).

collect_load_warnings_with_collision_test() ->
    Name = "ClwCollision" ++ beamtalk_test_unique:id(),
    ClassAtom = list_to_atom(Name),
    ok = beamtalk_class_registry:record_class_collision_warning(
        ClassAtom, 'bt@pkgA@ClwFoo', 'bt@pkgB@ClwFoo'
    ),
    [Warning] = beamtalk_workspace_project_sync:collect_load_warnings([#{name => Name}]),
    ?assert(binary:match(Warning, list_to_binary(Name)) =/= nomatch),
    %% Draining is destructive (ets:delete_object) — a second call over the
    %% same class finds nothing left to warn about.
    ?assertEqual([], beamtalk_workspace_project_sync:collect_load_warnings([#{name => Name}])).

%% A class name that is not (yet) an existing atom is dropped by the
%% safe_to_existing_atom filter rather than minting a fresh atom.
collect_load_warnings_skips_unknown_atom_class_name_test() ->
    ?assertEqual(
        [],
        beamtalk_workspace_project_sync:collect_load_warnings([
            #{name => "CwUnknownAtomXyzzy123456789"}
        ])
    ).

%%====================================================================
%% build_incremental_summary/6 — the four unchanged/deleted-count
%% shape branches (all pure).
%%====================================================================

build_incremental_summary_no_extras_test() ->
    Summary = beamtalk_workspace_project_sync:build_incremental_summary(2, 5, 0, 0, 0, 0, []),
    ?assertEqual(<<"Reloaded 2 of 5 files">>, Summary).

build_incremental_summary_unchanged_only_test() ->
    Summary = beamtalk_workspace_project_sync:build_incremental_summary(2, 5, 3, 0, 0, 0, []),
    ?assertEqual(<<"Reloaded 2 of 5 files (3 unchanged)">>, Summary).

build_incremental_summary_deleted_only_test() ->
    Summary = beamtalk_workspace_project_sync:build_incremental_summary(2, 3, 0, 1, 0, 0, []),
    ?assertEqual(<<"Reloaded 2 of 3 files (1 deleted)">>, Summary).

build_incremental_summary_unchanged_and_deleted_test() ->
    Summary = beamtalk_workspace_project_sync:build_incremental_summary(2, 6, 3, 1, 0, 0, []),
    ?assertEqual(<<"Reloaded 2 of 6 files (3 unchanged, 1 deleted)">>, Summary).

build_incremental_summary_dependencies_test() ->
    ?assertEqual(
        <<"Reloaded 2 of 2 files; dependencies reloaded: json, http">>,
        beamtalk_workspace_project_sync:build_incremental_summary(2, 2, 0, 0, 0, 0, [
            <<"json">>, <<"http">>
        ])
    ).

build_incremental_summary_failed_test() ->
    %% BT-6528: a failed file is not "reloaded".
    ?assertEqual(
        <<"Reloaded 1 of 2 files (1 failed)">>,
        beamtalk_workspace_project_sync:build_incremental_summary(2, 2, 0, 0, 1, 0, [])
    ),
    ?assertEqual(
        <<"Reloaded 0 of 4 files (2 unchanged, 1 deleted, 1 failed)">>,
        beamtalk_workspace_project_sync:build_incremental_summary(1, 4, 2, 1, 1, 0, [])
    ).

%%====================================================================
%% resolve_module_atoms/2, resolve_class_to_module/1 — mirrors
%% beamtalk_repl_server_tests.erl's coverage of the (separately
%% implemented — not shared) analogous functions on that module.
%%====================================================================

ops_load_resolve_class_to_module_no_registry_test() ->
    ?assertEqual(
        some_unknown_class_xyz,
        beamtalk_repl_ops_load:resolve_class_to_module(some_unknown_class_xyz)
    ).

ops_load_resolve_module_atoms_explicit_test() ->
    ?assertEqual([my_module], beamtalk_repl_ops_load:resolve_module_atoms(my_module, [])).

ops_load_resolve_module_atoms_empty_classes_test() ->
    ?assertEqual([], beamtalk_repl_ops_load:resolve_module_atoms(undefined, [])).

ops_load_resolve_module_atoms_from_list_name_test() ->
    _ = list_to_atom("erlang"),
    Classes = [#{name => "erlang"}],
    Result = beamtalk_repl_ops_load:resolve_module_atoms(undefined, Classes),
    ?assert(lists:member(erlang, Result)).

ops_load_resolve_module_atoms_from_binary_name_test() ->
    _ = list_to_atom("erlang"),
    Classes = [#{name => <<"erlang">>}],
    Result = beamtalk_repl_ops_load:resolve_module_atoms(undefined, Classes),
    ?assert(lists:member(erlang, Result)).

ops_load_resolve_module_atoms_unknown_list_name_test() ->
    Classes = [#{name => "xyzzy_nonexistent_ops_load_99"}],
    ?assertEqual([], beamtalk_repl_ops_load:resolve_module_atoms(undefined, Classes)).

ops_load_resolve_module_atoms_unknown_binary_name_test() ->
    Classes = [#{name => <<"xyzzy_nonexistent_ops_load_binary_99">>}],
    ?assertEqual([], beamtalk_repl_ops_load:resolve_module_atoms(undefined, Classes)).

ops_load_resolve_module_atoms_empty_name_test() ->
    ?assertEqual([], beamtalk_repl_ops_load:resolve_module_atoms(undefined, [#{name => ""}])).

ops_load_resolve_module_atoms_other_type_test() ->
    ?assertEqual([], beamtalk_repl_ops_load:resolve_module_atoms(undefined, [#{name => 42}])).

%%====================================================================
%% Provenance edge cases not reached by the existing suite:
%% a stamp file whose JSON is valid but not an object, the
%% current_beamtalk_version/0 error branches, and a dependency whose stamp
%% is fresh (filtered out of collect_stale_dep_provenance/1, rather than
%% collected).
%%====================================================================

read_provenance_stamp_non_map_json_is_corrupt_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        StampPath = filename:join(Dir, ".beamtalk-stamp.json"),
        %% A syntactically valid JSON array, not an object.
        ok = file:write_file(StampPath, <<"[1,2,3]">>),
        ?assertMatch(
            {error, <<"corrupt provenance stamp">>},
            beamtalk_workspace_build_provenance:read_provenance_stamp(StampPath)
        )
    after
        rm_temp_dir(Dir)
    end.

read_provenance_stamp_invalid_json_is_corrupt_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        StampPath = filename:join(Dir, ".beamtalk-stamp.json"),
        ok = file:write_file(StampPath, <<"not json at all {{{">>),
        ?assertMatch(
            {error, <<"corrupt provenance stamp">>},
            beamtalk_workspace_build_provenance:read_provenance_stamp(StampPath)
        )
    after
        rm_temp_dir(Dir)
    end.

%% A dependency with a FRESH stamp is filtered out of
%% collect_stale_dep_provenance/1 (the `fresh -> false` arm of
%% stale_dep_entry/2) — the existing suite only covers the stale case.
provenance_collect_stale_deps_skips_fresh_dep_test() ->
    Dir = filename:absname(make_temp_dir()),
    try
        FreshDep = filename:join([Dir, "_build", "deps", "fresh_dep"]),
        ok = filelib:ensure_dir(filename:join(FreshDep, ".keep")),
        ok = file:write_file(
            filename:join(FreshDep, ".beamtalk-stamp.json"),
            iolist_to_binary(
                json:encode(#{
                    <<"schema">> => 1,
                    <<"beamtalk_version">> => stamp_version(),
                    <<"otp_release">> => beamtalk_workspace_build_provenance:current_otp_release()
                })
            )
        ),
        ?assertEqual([], beamtalk_workspace_build_provenance:collect_stale_dep_provenance(Dir))
    after
        rm_temp_dir(Dir)
    end.

%% current_beamtalk_version/0's `_ -> error` and `catch _:_ -> error` arms
%% (reached via check_version/1 -> stamp_matches_current/1, without needing
%% the compiler port up): faulting beamtalk_compiler_server:version/0.
stamp_matches_current_falls_back_to_otp_axis_when_version_unavailable_test() ->
    meck:new(beamtalk_compiler_server, [passthrough, non_strict]),
    meck:expect(beamtalk_compiler_server, version, fun() -> {error, not_running} end),
    try
        FreshOtp = #{
            <<"schema">> => 1,
            <<"beamtalk_version">> => <<"some-other-version">>,
            <<"otp_release">> => beamtalk_workspace_build_provenance:current_otp_release()
        },
        %% Version axis unavailable -> skipped; OTP matches -> fresh.
        ?assertEqual(fresh, beamtalk_workspace_build_provenance:stamp_matches_current(FreshOtp))
    after
        meck:unload(beamtalk_compiler_server)
    end.

stamp_matches_current_version_check_survives_a_throwing_port_test() ->
    meck:new(beamtalk_compiler_server, [passthrough, non_strict]),
    meck:expect(beamtalk_compiler_server, version, fun() -> error(port_down) end),
    try
        FreshOtp = #{
            <<"schema">> => 1,
            <<"beamtalk_version">> => <<"some-other-version">>,
            <<"otp_release">> => beamtalk_workspace_build_provenance:current_otp_release()
        },
        ?assertEqual(fresh, beamtalk_workspace_build_provenance:stamp_matches_current(FreshOtp))
    after
        meck:unload(beamtalk_compiler_server)
    end.

%% BT-6837: a project that needs a newer Beamtalk is refused with the port's
%% message, before anything is loaded; with the escape the message is a warning;
%% a compiler that cannot answer does not stop the load.
sync_project_checks_min_beamtalk_test() ->
    Dir = filename:absname(make_temp_dir()),
    Message = <<"This project needs a newer Beamtalk">>,
    meck:new(beamtalk_compiler, [passthrough]),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"toonew\"\n">>),
        ok = file:make_dir(filename:join(Dir, "src")),
        Answer = fun(Verdict) ->
            meck:expect(beamtalk_compiler, check_min_beamtalk, fun(_Root) -> Verdict end),
            beamtalk_workspace_project_sync:sync_project(Dir, #{})
        end,
        Refused = Answer({refused, Message}),
        ?assertMatch({error, #beamtalk_error{kind = unsupported_toolchain}}, Refused),
        {error, #beamtalk_error{message = {beamtalk_string, Text}}} = Refused,
        ?assertEqual(Message, Text),
        ?assertMatch({ok, #{warnings := [Message]}}, Answer({allowed, Message})),
        ?assertMatch({ok, #{warnings := []}}, Answer(supported)),
        ?assertMatch({ok, #{warnings := []}}, Answer({error, port_error, <<"down">>}))
    after
        meck:unload(beamtalk_compiler),
        rm_temp_dir(Dir)
    end.

%% fail_stale_dep_attach/1's ?LOG_ERROR + directed-error path, driven end to
%% end via sync_project/2 with TWO stale deps (the existing
%% provenance_stale_dep_fails_attach_test only exercises one) so the
%% lists:join/2 multi-name message path also runs.
sync_project_fails_attach_with_multiple_stale_deps_test() ->
    Dir = filename:absname(make_temp_dir()),
    %% The sources did not change, so no build replaces the stale artifacts.
    meck:new(beamtalk_compiler, [passthrough]),
    meck:expect(beamtalk_compiler, dependency_state, fun(_) ->
        {ok, #{current => true, dependencies => [], packages => []}}
    end),
    try
        write_temp_file(Dir, "beamtalk.toml", <<"[package]\nname = \"multidepfail\"\n">>),
        ok = file:make_dir(filename:join(Dir, "src")),
        StaleStamp = iolist_to_binary(
            json:encode(#{
                <<"schema">> => 1,
                <<"beamtalk_version">> => stamp_version(),
                <<"otp_release">> => <<"1-0.0">>
            })
        ),
        lists:foreach(
            fun(Name) ->
                DepDir = filename:join([Dir, "_build", "deps", Name]),
                ok = filelib:ensure_dir(filename:join(DepDir, ".keep")),
                ok = file:write_file(
                    filename:join(DepDir, ".beamtalk-stamp.json"), StaleStamp
                )
            end,
            ["dep_one", "dep_two"]
        ),
        Result = beamtalk_workspace_project_sync:sync_project(Dir, #{}),
        ?assertMatch({error, #beamtalk_error{kind = stale_dependency}}, Result),
        {error, #beamtalk_error{message = Message}} = Result,
        ?assert(binary:match(element(2, Message), <<"dep_one">>) =/= nomatch),
        ?assert(binary:match(element(2, Message), <<"dep_two">>) =/= nomatch)
    after
        meck:unload(beamtalk_compiler),
        rm_temp_dir(Dir)
    end.
