%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_file_tests).
-beamtalk_path_sensitive(true).

-moduledoc """
Unit tests for `beamtalk_workspace_file` (BT-4683): component-wise path
containment and the unique-temp atomic write shared by
`beamtalk_repl_ops_load`, `beamtalk_workspace_changelog` and
`beamtalk_workspace_flush`.

The last two groups pin the BT-4683 behaviour change for ChangeLog and
flush writes: they used to stage through a fixed `<file>.tmp`, so a second
writer's staging file at that name was overwritten and renamed into place.
They now stage through a unique name and leave a foreign `<file>.tmp` alone.
A successful flush commit sweeps only stale unique staging files.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").

%%====================================================================
%% path_inside/2, relative_parts/2
%%====================================================================

path_inside_test_() ->
    [
        ?_assert(beamtalk_workspace_file:path_inside("/proj", "/proj/src/a.bt")),
        ?_assert(beamtalk_workspace_file:path_inside("/proj", "/proj")),
        ?_assert(beamtalk_workspace_file:path_inside("/proj/", "/proj/src/a.bt")),
        ?_assert(beamtalk_workspace_file:path_inside("/proj", "/proj//src/a.bt")),
        ?_assertNot(beamtalk_workspace_file:path_inside("/proj", "/proj-other/a.bt")),
        ?_assertNot(beamtalk_workspace_file:path_inside("/proj/src", "/proj")),
        ?_assertNot(beamtalk_workspace_file:path_inside("/proj", "/elsewhere/a.bt"))
    ].

%% The answer starts with the root as given; a file that is not inside has none.
path_from_test_() ->
    [
        ?_assertEqual(
            {ok, "/proj/src/a.bt"}, beamtalk_workspace_file:path_from("/proj", "/proj/src/a.bt")
        ),
        ?_assertEqual(
            {ok, "/proj/src/a.bt"}, beamtalk_workspace_file:path_from("/proj/", "/proj//src/a.bt")
        ),
        ?_assertEqual({ok, "/proj"}, beamtalk_workspace_file:path_from("/proj", "/proj")),
        ?_assertEqual(false, beamtalk_workspace_file:path_from("/proj", "/proj-other/a.bt")),
        ?_assertEqual(false, beamtalk_workspace_file:path_from("/proj", "/proj/../a.bt"))
    ].

%% BT-5070: `filename:absname/1` leaves `..` in place, so a component-prefix
%% test alone passed `/proj/src/../../x/Foo.bt`.
path_inside_dotdot_test_() ->
    [
        ?_assertNot(beamtalk_workspace_file:path_inside("/proj", "/proj/src/../../x/Foo.bt")),
        ?_assertNot(beamtalk_workspace_file:path_inside("/proj", "/proj/../proj/a.bt")),
        ?_assertNot(beamtalk_workspace_file:path_inside("/proj/../proj", "/proj/a.bt")),
        ?_assertEqual(false, beamtalk_workspace_file:relative_parts("/proj", "/proj/src/../a.bt")),
        ?_assertNot(
            beamtalk_workspace_file:path_inside(<<"/proj">>, <<"/proj/src/../../x/Foo.bt">>)
        ),
        ?_assert(beamtalk_workspace_file:path_inside(<<"/proj">>, <<"/proj/src/a.bt">>)),
        %% Invalid UTF-8 cannot be judged: not inside, never a crash.
        ?_assertNot(beamtalk_workspace_file:path_inside("/proj", <<"/proj/", 255, ".bt">>))
    ].

%% BT-5070: a symlink under the root that points outside it is not inside.
path_inside_symlink_test_() ->
    {setup, fun() -> make_link_fixture() end, fun(Dir) -> beamtalk_test_fs:rm_rf(Dir) end, fun(Dir) ->
        Root = long_root(Dir),
        RootLink = filename:join(Dir, "rootlink"),
        [
            ?_assert(beamtalk_workspace_file:path_inside(Root, filename:join(Root, "src/a.bt"))),
            ?_assertNot(
                beamtalk_workspace_file:path_inside(Root, filename:join(Root, "link/Foo.bt"))
            ),
            ?_assertNot(
                beamtalk_workspace_file:path_inside(Root, filename:join(Root, "link"))
            ),
            %% A link that stays inside the root is fine.
            ?_assert(
                beamtalk_workspace_file:path_inside(Root, filename:join(Root, "inner/a.bt"))
            ),
            %% A root reached through a link compares equal to its target.
            %% On failure, show the raw link target (BT-5122).
            ?_assertEqual(
                {true, file:read_link_all(RootLink)},
                {
                    beamtalk_workspace_file:path_inside(
                        RootLink, filename:join(Root, "src/a.bt")
                    ),
                    file:read_link_all(RootLink)
                }
            )
        ] ++ windows_case_cases(RootLink, Root)
    end}.

%% BT-7291: a sync asks about all of a project's files at once. The answer is that of
%% `path_inside/2` for each, whatever was looked at for the paths before it.
paths_inside_agrees_with_path_inside_test_() ->
    {setup, fun make_link_fixture/0, fun beamtalk_test_fs:rm_rf/1, fun(Dir) ->
        Root = long_root(Dir),
        Outside = filename:join(filename:dirname(Root), "outside"),
        RootLink = filename:join(Dir, "rootlink"),
        ok = file:write_file(filename:join(Root, "src/a.bt"), "a"),
        ok = file:write_file(filename:join(Outside, "b.bt"), "b"),
        ok = file:make_symlink(Outside, filename:join(Root, "src/sub")),
        ok = file:make_symlink(Root, filename:join(Outside, "back")),
        ok = file:make_symlink(filename:join(Outside, "b.bt"), filename:join(Root, "src/out.bt")),
        ok = file:make_symlink(filename:join(Root, "src/a.bt"), filename:join(Root, "src/in.bt")),
        ok = file:make_symlink(filename:join(Outside, "c.bt"), filename:join(Root, "src/gone.bt")),
        Escaping = [
            filename:join(Root, Name)
         || Name <- [
                "link/b.bt",
                "src/sub/b.bt",
                "src/out.bt",
                "src/gone.bt",
                "inner/sub/b.bt",
                "inner/out.bt",
                "src/../../outside/b.bt",
                "src/sub"
            ]
        ],
        Inside = [
            filename:join(Root, Name)
         || Name <- ["src/a.bt", "src/in.bt", "src/new.bt", "inner/a.bt", "src/sub/back/src/a.bt"]
        ],
        Others = [
            Root,
            Root ++ "-other/a.bt",
            filename:join(Outside, "b.bt"),
            filename:join(Outside, "back/src/a.bt"),
            filename:join(RootLink, "src/a.bt"),
            filename:join(RootLink, "src/out.bt"),
            "src/a.bt",
            unicode:characters_to_binary(filename:join(Root, "src/a.bt")),
            <<(unicode:characters_to_binary(Root))/binary, "/", 255, ".bt">>
        ],
        Paths = Escaping ++ Inside ++ Others,
        %% What a listing of the folder has just told a sync.
        IsPlain = fun(Path) ->
            case file:read_link_info(Path) of
                {ok, Info} -> element(3, Info) =:= regular;
                {error, _} -> false
            end
        end,
        Never = fun(_) -> false end,
        [
            ?_assertEqual([], beamtalk_workspace_file:paths_inside(Root, Escaping, IsPlain)),
            ?_assertEqual(Inside, beamtalk_workspace_file:paths_inside(Root, Inside, IsPlain)),
            ?_assertEqual(
                [], beamtalk_workspace_file:paths_inside(Root ++ "/../proj", Paths, Never)
            )
        ] ++
            [
                ?_assertEqual(
                    [P || P <- Order, beamtalk_workspace_file:path_inside(R, P)],
                    beamtalk_workspace_file:paths_inside(R, Order, Known)
                )
             || R <- [
                    Root, RootLink, Outside, filename:join(Root, "src"), filename:join(Root, "no")
                ],
                Order <- [Paths, lists:reverse(Paths)],
                Known <- [IsPlain, Never]
            ]
    end}.

%% BT-7291: each directory is listed once for all paths; the answers are those of one by one.
listed_paths_agrees_with_listed_path_test() ->
    Dir = make_link_fixture(),
    try
        Root = long_root(Dir),
        ok = file:write_file(filename:join(Root, "src/a.bt"), "a"),
        Paths =
            [
                filename:join(Root, Name)
             || Name <- ["src/a.bt", "SRC/A.bt", "src/A.bt", "src/new.bt", "no/a.bt", "inner/a.bt"]
            ] ++ [Root, "/elsewhere/a.bt"],
        ?assertEqual(
            [beamtalk_workspace_file:listed_path(Root, P) || P <- Paths],
            beamtalk_workspace_file:listed_paths(Root, Paths)
        ),
        {_, Ops} = beamtalk_test_trace:file_operations(fun() ->
            beamtalk_workspace_file:listed_paths(Root, Paths)
        end),
        Src = filename:join(Root, "src"),
        ?assertMatch([_], [Op || {list_dir, Path, _} = Op <- Ops, Path =:= Src])
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%% BT-6823: a link to something that does not exist yet is judged by where it
%% points: a write through it creates the file there. On Windows OTP cannot
%% read such a link, so it passed for a plain name.
path_inside_broken_link_test_() ->
    {setup, fun make_link_fixture/0, fun beamtalk_test_fs:rm_rf/1, fun(Dir) ->
        Root = long_root(Dir),
        Outside = filename:join(filename:dirname(Root), "outside"),
        Link = fun(Name, Target) -> ok = file:make_symlink(Target, filename:join(Root, Name)) end,
        Link("out é", filename:join(Outside, "new file.bt")),
        Link("out_dir", filename:join(Outside, "no/such/dir")),
        Link("chain", filename:join(Root, "out é")),
        Link("in", filename:join(Root, "src/new.bt")),
        Link("in_dir", filename:join(Root, "new_dir")),
        ok = make_relative_link("../outside/gone", filename:join(Root, "relative_out")),
        ok = make_relative_link("new_dir", filename:join(Root, "relative_in")),
        Inside = fun(Name) ->
            beamtalk_workspace_file:path_inside(Root, filename:join(Root, Name))
        end,
        RootBin = unicode:characters_to_binary(Root),
        [
            {Name, ?_assertEqual(Expected, Inside(Name))}
         || {Name, Expected} <-
                [
                    {"out é", false},
                    {"out_dir", false},
                    {"out_dir/a.bt", false},
                    {"chain", false},
                    {"in", true},
                    {"in_dir/a.bt", true},
                    {"relative_out/a.bt", false},
                    {"relative_in/a.bt", true},
                    {"src/not_there_yet.bt", true}
                ] ++ junction_cases(Root, Outside)
        ] ++
            [
                {"a tool's path through it is refused",
                    ?_assertEqual(
                        {error, outside}, beamtalk_repl_paths:resolve(RootBin, <<"out_dir/a.bt">>)
                    )}
            ]
    end}.

%% A Windows junction is a link to a directory that needs no privilege.
junction_cases(Root, Outside) ->
    case os:type() of
        {win32, _} ->
            [
                begin
                    ok = beamtalk_test_fs:mklink("/J", filename:join(Root, Name), Target),
                    {Name ++ "/a.bt", Expected}
                end
             || {Name, Target, Expected} <- [
                    {"junction", Outside, false},
                    {"junction_broken", filename:join(Outside, "gone"), false},
                    {"junction_in", filename:join(Root, "src"), true}
                ]
            ];
        _ ->
            []
    end.

%% The Windows reading of a failed `file:read_link_all/1`, on any platform.
windows_link_step_test_() ->
    Step = fun(Path, Reason) ->
        beamtalk_workspace_file:link_step({win32, nt}, Path, {error, Reason})
    end,
    {setup,
        fun() ->
            Dir = beamtalk_test_fs:tmp_dir("bt6823"),
            ok = file:make_symlink(filename:join(Dir, "missing"), filename:join(Dir, "broken")),
            Dir
        end,
        fun beamtalk_test_fs:rm_rf/1, fun(Dir) ->
            In = fun(Name) -> filename:join(Dir, Name) end,
            [
                {"a broken link is read",
                    ?_assertEqual({link, In("missing")}, Step(In("broken"), enoent))},
                {"a path that does not exist",
                    ?_assertEqual(not_a_link, Step(In("missing"), enoent))},
                {"a path that is no link", ?_assertEqual(not_a_link, Step(Dir, einval))},
                %% `Dir` is no link, so the helper fails on it.
                {"a link that cannot be read", ?_assertEqual(unreadable, Step(Dir, eacces))},
                {"elsewhere the first answer stands",
                    ?_assertEqual(
                        not_a_link,
                        beamtalk_workspace_file:link_step(
                            {unix, linux}, In("broken"), {error, enoent}
                        )
                    )}
            ]
        end}.

%% BT-7024: the names of one file. `same_entry/2` is how Windows tells, which has no
%% inodes; it works on any platform.
same_file_test_() ->
    {setup,
        fun() ->
            Dir = beamtalk_test_fs:tmp_dir("bt7024"),
            [ok = filelib:ensure_path(filename:join(Dir, D)) || D <- ["src", "other"]],
            [
                ok = file:write_file(filename:join(Dir, F), <<"same text">>)
             || F <- ["src/a.bt", "src/b.bt", "other/a.bt"]
            ],
            {Dir, file:make_symlink(filename:join(Dir, "src"), filename:join(Dir, "link"))}
        end,
        fun({Dir, _}) -> beamtalk_test_fs:rm_rf(Dir) end, fun({Dir, Linked}) ->
            In = fun(Name) -> filename:join(Dir, Name) end,
            %% The disk decides whether another case is another name.
            OtherCase = [
                {"SRC/A.bt", true}
             || filelib:is_file(In("SRC/A.bt"))
            ],
            [
                {
                    lists:flatten(io_lib:format("~p ~ts", [Compare, Name])),
                    ?_assertEqual(
                        Expected, beamtalk_workspace_file:Compare(In("src/a.bt"), In(Name))
                    )
                }
             || {Name, Expected} <-
                    [{"src/a.bt", true}, {"src/b.bt", false}, {"other/a.bt", false}] ++
                        [{"link/a.bt", true} || Linked =:= ok] ++
                        [{"link/b.bt", false} || Linked =:= ok] ++
                        OtherCase,
                Compare <- [same_file, same_entry]
            ] ++
                [
                    ?_assertEqual(
                        false, beamtalk_workspace_file:same_file(In("src/a.bt"), In("src/gone.bt"))
                    ),
                    %% No marker is left behind.
                    ?_assertEqual({ok, ["a.bt", "b.bt"]}, sorted_names(In("src"))),
                    ?_assertEqual(
                        unknown, beamtalk_workspace_file:same_entry(In("gone/a.bt"), In("src/a.bt"))
                    )
                ]
        end}.

sorted_names(Dir) ->
    {ok, Names} = file:list_dir(Dir),
    {ok, lists:sort(Names)}.

%% BT-7025: a name that another spelling of it finds, as the directory lists it.
listed_name_test_() ->
    Names = ["greets.bt", "Sub", [$c, $a, $f, 16#e9]],
    [
        ?_assertEqual(
            Listed, beamtalk_workspace_file:listed_name(Name, Names, fun() -> Exists end)
        )
     || {Name, Exists, Listed} <- [
            {"greets.bt", true, "greets.bt"},
            {"Greets.BT", true, "greets.bt"},
            {"sub", true, "Sub"},
            {[$c, $a, $f, $e, 16#301], true, [$c, $a, $f, 16#e9]},
            %% A disk that tells case apart has no such file, or lists both.
            {"Greets.bt", false, "Greets.bt"},
            {"other.bt", true, "other.bt"}
        ]
    ].

%% BT-7024: the long name of an 8.3 short name, as `file:altname/1` gives the short ones.
long_name_test_() ->
    ShortOf = fun
        ("runneradmin") -> {ok, "RUNNER~1"};
        ("runneradmin2") -> {ok, "RUNNER~2"};
        ("Public") -> {ok, "Public"};
        (_) -> {error, enoent}
    end,
    Names = ["locked", "Public", "runneradmin", "runneradmin2", "Backup~1"],
    [
        ?_assertEqual(Long, beamtalk_workspace_file:long_name(Name, Names, ShortOf))
     || {Name, Long} <- [
            {"RUNNER~1", "runneradmin"},
            {"runner~2", "runneradmin2"},
            {"Backup~1", "Backup~1"},
            {"NOBODY~1", "NOBODY~1"}
        ]
    ].

%% BT-7024: a root written with a short name has the files that a link leads to.
windows_short_name_test_() ->
    case os:type() of
        {win32, _} ->
            Dir = beamtalk_test_fs:tmp_dir("a_long_directory_name"),
            {ok, Short} = file:altname(Dir),
            ShortDir = filename:join(filename:dirname(Dir), Short),
            ok = file:write_file(filename:join(Dir, "a.bt"), <<>>),
            Link = Dir ++ "-link",
            ok = beamtalk_test_fs:mklink("/J", Link, Dir),
            Answers = [
                beamtalk_workspace_file:path_inside(Root, filename:join(Of, "a.bt"))
             || Root <- [Dir, ShortDir, Link], Of <- [Dir, ShortDir, Link]
            ],
            beamtalk_test_fs:rm_rf(Link),
            beamtalk_test_fs:rm_rf(Dir),
            [?_assertEqual(lists:duplicate(9, true), Answers)];
        _ ->
            []
    end.

%% The project root in the spelling Windows reports for a link to it (BT-5122).
%% `TMP` on a Windows runner holds an 8.3 short name (`RUNNER~1`), while
%% `file:read_link_all/1` answers the long name. Building the root from the link
%% target keeps this test about links, not 8.3 names. On other systems the target is the root as created.
long_root(Dir) ->
    {ok, Target} = file:read_link_all(filename:join(Dir, "rootlink")),
    filename:join(filename:dirname(Target), "proj").

%% BT-5122: Windows compares paths case-insensitively, and reports a link
%% target in its own spelling (`c:/Users/...`), so a root reached through a
%% link still contains the same file written in another case. Elsewhere case
%% is significant: there is nothing to check.
windows_case_cases(RootLink, Root) ->
    case os:type() of
        {win32, _} ->
            [
                ?_assert(
                    beamtalk_workspace_file:path_inside(
                        RootLink, string:uppercase(filename:join(Root, "src/a.bt"))
                    )
                )
            ];
        _ ->
            []
    end.

%% BT-5122, BT-5748: how `path_inside/2` compares components. On Windows the
%% drive and the components above the root's name always fold, because a link
%% target comes back in the system's own spelling; the root's name and below
%% fold only when the root's directory ignores case. Elsewhere only the probe
%% decides.
parts_inside_test_() ->
    %% Windows parts are spelled as `filename:split/1` gives them there (the
    %% drive as `"c:/"`), so these cases hold on any host.
    Inside = fun(RootParts, PathParts, Os, Insensitive) ->
        beamtalk_workspace_file:parts_inside(RootParts, PathParts, Os, Insensitive)
    end,
    Unix = fun(Root, Path, Os, Insensitive) ->
        Inside(filename:split(Root), filename:split(Path), Os, Insensitive)
    end,
    Win = {win32, nt},
    Linux = {unix, linux},
    [
        %% A case-insensitive Windows directory (the default).
        ?_assert(Inside(["C:/", "Users", "PROJ"], ["c:/", "users", "proj", "a.bt"], Win, true)),
        ?_assert(
            Inside(["C:/", "Users", "RunnerAdmin"], ["c:/", "users", "runneradmin", "x"], Win, true)
        ),
        %% A different name is still different, whatever its case.
        ?_assertNot(
            Inside(["C:/", "Users", "proj"], ["C:/", "Users", "proj-other", "a.bt"], Win, true)
        ),
        %% A case-sensitive Windows directory: its case-swapped sibling is
        %% another directory, not inside (BT-5748)...
        ?_assertNot(
            Inside(["C:/", "Users", "x", "proj"], ["C:/", "Users", "x", "PROJ", "a.bt"], Win, false)
        ),
        %% ...but the drive and the components above the root still fold.
        ?_assert(
            Inside(["C:/", "Users", "x", "proj"], ["c:/", "users", "X", "proj", "a.bt"], Win, false)
        ),
        %% A drive root is all drive, and a root directly under it keeps the
        %% drive folded.
        ?_assert(Inside(["C:/"], ["c:/", "proj", "a.bt"], Win, false)),
        ?_assert(Inside(["C:/", "proj"], ["c:/", "proj", "a.bt"], Win, false)),
        ?_assertNot(Inside(["C:/", "proj"], ["c:/", "PROJ", "a.bt"], Win, false)),
        %% Case is significant elsewhere unless the probe says otherwise.
        ?_assertNot(Unix("/home/Proj", "/home/proj/a.bt", Linux, false)),
        ?_assertNot(Unix("/Home/proj", "/home/proj/a.bt", Linux, false)),
        ?_assert(Unix("/Users/Proj", "/users/proj/a.bt", {unix, darwin}, true))
    ].

%% BT-5748: a probe that cannot decide (here, a root that does not exist yet)
%% folds on Windows, its default, and reads as case-sensitive elsewhere.
root_folds_undecided_test() ->
    Missing = filename:join(
        beamtalk_test_fs:base_dir(), "bt5748-missing-" ++ beamtalk_test_unique:id()
    ),
    ?assert(beamtalk_workspace_file:root_folds(Missing, {win32, nt})),
    ?assertNot(beamtalk_workspace_file:root_folds(Missing, {unix, linux})).

make_link_fixture() ->
    Dir = beamtalk_test_fs:tmp_dir("bt5070_path_inside"),
    Root = filename:join(Dir, "proj"),
    ok = filelib:ensure_path(filename:join(Root, "src")),
    ok = filelib:ensure_path(filename:join(Dir, "outside")),
    ok = file:make_symlink(filename:join(Dir, "outside"), filename:join(Root, "link")),
    ok = make_relative_link("src", filename:join(Root, "inner")),
    ok = file:make_symlink(Root, filename:join(Dir, "rootlink")),
    Dir.

%% A link to a directory that stores `Target` as given. On Windows
%% `file:make_symlink/2` stores a relative target as a path from the current
%% directory, which leads out of the fixture; `mklink` does not.
make_relative_link(Target, Path) ->
    case os:type() of
        {win32, _} -> beamtalk_test_fs:mklink("/D", Path, Target);
        _ -> file:make_symlink(Target, Path)
    end.

relative_parts_test_() ->
    [
        ?_assertEqual(
            {ok, ["src", "a.bt"]},
            beamtalk_workspace_file:relative_parts("/proj", "/proj/src/a.bt")
        ),
        ?_assertEqual({ok, []}, beamtalk_workspace_file:relative_parts("/proj", "/proj")),
        ?_assertEqual(false, beamtalk_workspace_file:relative_parts("/proj", "/projx/a.bt"))
    ].

%%====================================================================
%% write_temp/2, atomic_write/3
%%====================================================================

%% BT-5017: the staged bytes are fsynced before the caller renames them into
%% place. Without it a power loss can leave the renamed file empty. Observed by
%% call-tracing `file:sync/1` and `file:rename/2` (beamtalk_test_trace), so the
%% test needs no timing.
write_temp_syncs_before_returning_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "target.bt"),
        {{ok, Tmp}, Calls} = beamtalk_test_trace:calls_during(
            fun() -> beamtalk_workspace_file:write_temp(Path, <<"body">>) end,
            [{file, sync, 1}]
        ),
        ?assertEqual({ok, <<"body">>}, file:read_file(Tmp)),
        ?assertMatch([{file, sync, _}], Calls)
    end).

atomic_write_syncs_before_rename_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "target.bt"),
        {ok, Calls} = beamtalk_test_trace:calls_during(
            fun() -> beamtalk_workspace_file:atomic_write(Path, <<"body">>, undefined) end,
            [{file, sync, 1}, {file, rename, 2}]
        ),
        ?assertEqual([sync, rename], [F || {file, F, _} <- Calls]),
        ?assertEqual({ok, <<"body">>}, file:read_file(Path))
    end).

write_temp_uses_a_fresh_name_per_call_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "target.bt"),
        {ok, T1} = beamtalk_workspace_file:write_temp(Path, <<"one">>),
        {ok, T2} = beamtalk_workspace_file:write_temp(Path, <<"two">>),
        ?assertNotEqual(T1, T2),
        ?assertNotEqual(Path ++ ".tmp", T1),
        ?assert(lists:prefix(Path ++ ".bt-staging.", T1)),
        ?assertEqual(Dir, filename:dirname(T1)),
        %% The second staging write did not touch the first one's file.
        ?assertEqual({ok, <<"one">>}, file:read_file(T1)),
        ?assertEqual({ok, <<"two">>}, file:read_file(T2))
    end).

%% BT-5258: Windows has no POSIX permission bits (`file:read_file_info/1`
%% reports 0666 / 0777 whatever `file:change_mode/2` was asked), so only the
%% mode-bit comparison is skipped there. Every other assertion in the calling
%% test still runs on Windows.
-define(assertPosixMode(Expected, Mode),
    case os:type() of
        {win32, _} -> ok;
        _ -> ?assertEqual(Expected, (Mode) band 8#777)
    end
).

write_temp_is_private_and_exclusive_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "target.bt"),
        {ok, T} = beamtalk_workspace_file:write_temp(Path, <<"x">>, #{private => true}),
        {ok, #file_info{mode = Mode}} = file:read_file_info(T),
        ?assertPosixMode(8#600, Mode),
        %% Unpredictable: a random suffix beyond the counter.
        ?assertMatch([_, _, _ | _], string:split(T, ".", all))
    end).

atomic_write_keeps_existing_mode_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "target.bt"),
        ok = file:write_file(Path, <<"old">>),
        ok = file:change_mode(Path, 8#640),
        ok = beamtalk_workspace_file:atomic_write(Path, <<"new">>, undefined),
        {ok, #file_info{mode = Mode}} = file:read_file_info(Path),
        ?assertPosixMode(8#640, Mode),
        New = filename:join(Dir, "fresh.bt"),
        ok = beamtalk_workspace_file:atomic_write(New, <<"n">>, undefined, #{private => true}),
        {ok, #file_info{mode = M2}} = file:read_file_info(New),
        ?assertPosixMode(8#600, M2),
        %% A staged (flush-style) temp for an existing file takes its mode.
        {ok, T} = beamtalk_workspace_file:write_temp(Path, <<"s">>),
        {ok, #file_info{mode = M3}} = file:read_file_info(T),
        ?assertPosixMode(8#640, M3)
    end).

atomic_write_private_tightens_existing_0644_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "metadata.json"),
        ok = file:write_file(Path, <<"old">>),
        ok = file:change_mode(Path, 8#644),
        ok = beamtalk_workspace_file:atomic_write(Path, <<"new">>, undefined, #{private => true}),
        {ok, #file_info{mode = Mode}} = file:read_file_info(Path),
        ?assertPosixMode(8#600, Mode),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path))
    end).

ensure_private_dir_is_0700_test() ->
    with_dir(fun(Dir) ->
        Sub = filename:join([Dir, "a", "ws"]),
        ok = beamtalk_workspace_file:ensure_private_dir(Sub),
        {ok, #file_info{mode = Mode}} = file:read_file_info(Sub),
        ?assertPosixMode(8#700, Mode)
    end).

write_temp_failure_is_tagged_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join([Dir, "missing_dir", "target.bt"]),
        ?assertEqual({error, {write, enoent}}, beamtalk_workspace_file:write_temp(Path, <<"x">>))
    end).

atomic_write_replaces_and_leaves_no_temp_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "target.bt"),
        ok = file:write_file(Path, <<"old">>),
        ?assertEqual(ok, beamtalk_workspace_file:atomic_write(Path, <<"new">>, undefined)),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path)),
        ?assertEqual([], tmp_files(Dir))
    end).

atomic_write_recheck_mismatch_writes_nothing_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "target.bt"),
        ok = file:write_file(Path, <<"changed by someone else">>),
        ?assertEqual(
            {error, {recheck, changed_on_disk}},
            beamtalk_workspace_file:atomic_write(Path, <<"mine">>, <<"what I read">>)
        ),
        ?assertEqual({ok, <<"changed by someone else">>}, file:read_file(Path)),
        ?assertEqual([], tmp_files(Dir))
    end).

atomic_write_rename_failure_cleans_up_test() ->
    with_dir(fun(Dir) ->
        %% A non-empty directory at the target path makes the rename fail.
        Path = filename:join(Dir, "target.bt"),
        ok = filelib:ensure_path(filename:join(Path, "child")),
        ?assertMatch(
            {error, {rename, _}}, beamtalk_workspace_file:atomic_write(Path, <<"x">>, undefined)
        ),
        ?assertEqual([], tmp_files(Dir))
    end).

atomic_write_concurrent_writers_never_mix_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "target.bt"),
        Contents = [binary:copy(<<C>>, 100000) || C <- "ABCDEFGH"],
        Parent = self(),
        Pids = [
            spawn(fun() ->
                Parent ! {done, self(), beamtalk_workspace_file:atomic_write(Path, C, undefined)}
            end)
         || C <- Contents
        ],
        Results = [
            receive
                {done, Pid, R} -> R
            after 10000 -> timeout
            end
         || Pid <- Pids
        ],
        ?assertEqual([ok || _ <- Pids], Results),
        {ok, Final} = file:read_file(Path),
        ?assert(lists:member(Final, Contents)),
        ?assertEqual([], tmp_files(Dir))
    end).

%%====================================================================
%% sweep_stale_temps/2
%%====================================================================

sweep_stale_temps_deletes_only_old_unique_temps_of_that_file_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        Old = Path ++ ".bt-staging.17.tmp",
        Young = Path ++ ".bt-staging.18.tmp",
        Legacy = Path ++ ".tmp",
        %% Another tool's `<file>.<digits>.tmp`: no `.bt-staging.` marker.
        Unmarked = Path ++ ".17.tmp",
        NotDigits = Path ++ ".bt-staging.x1.tmp",
        Sibling = filename:join(Dir, "b.bt.bt-staging.17.tmp"),
        Prefixed = filename:join(Dir, "a.bt2.bt-staging.17.tmp"),
        OldKept = [Legacy, Unmarked, NotDigits, Sibling, Prefixed],
        Kept = [Young | OldKept],
        lists:foreach(fun(F) -> ok = file:write_file(F, <<>>) end, [Old | Kept]),
        lists:foreach(fun(F) -> ok = set_age(F, 7200) end, [Old | OldKept]),
        ?assertEqual([Old], beamtalk_workspace_file:sweep_stale_temps(Path, 3600)),
        ?assertNot(filelib:is_regular(Old)),
        lists:foreach(fun(F) -> ?assert(filelib:is_regular(F)) end, Kept),
        %% A missing directory is not an error.
        ?assertEqual(
            [], beamtalk_workspace_file:sweep_stale_temps(filename:join([Dir, "no", "x.bt"]), 0)
        )
    end).

sweep_stale_temps_in_deletes_any_old_unique_temp_in_the_dir_test() ->
    with_dir(fun(Dir) ->
        Old1 = filename:join(Dir, "changes.jsonl.bt-staging.5.tmp"),
        Old2 = filename:join(Dir, "000001-source.bt.bt-staging.77.tmp"),
        Young = filename:join(Dir, "changes.jsonl.bt-staging.6.tmp"),
        Legacy = filename:join(Dir, "changes.jsonl.tmp"),
        Unmarked = filename:join(Dir, "changes.jsonl.5.tmp"),
        NoBase = filename:join(Dir, ".bt-staging.5.tmp"),
        Plain = filename:join(Dir, "000001-source.bt"),
        Kept = [Young, Legacy, Unmarked, NoBase, Plain],
        lists:foreach(fun(F) -> ok = file:write_file(F, <<>>) end, [Old1, Old2 | Kept]),
        lists:foreach(fun(F) -> ok = set_age(F, 7200) end, [
            Old1, Old2, Legacy, Unmarked, NoBase, Plain
        ]),
        ?assertEqual(
            lists:sort([Old1, Old2]),
            lists:sort(beamtalk_workspace_file:sweep_stale_temps_in(Dir, 3600))
        ),
        lists:foreach(fun(F) -> ?assert(filelib:is_regular(F)) end, Kept)
    end).

%% `beamtalk_repl_ops_load`'s direct source writes (save-native-source,
%% section dividers) sweep a crashed earlier write's stale staging file too.
ops_load_atomic_write_sweeps_stale_temps_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        Stale = Path ++ ".bt-staging.5.tmp",
        Unmarked = Path ++ ".6.tmp",
        ok = file:write_file(Stale, <<>>),
        ok = file:write_file(Unmarked, <<>>),
        ok = set_age(Stale, 7200),
        ok = set_age(Unmarked, 7200),
        ok = beamtalk_repl_ops_load:atomic_write_file(Path, <<"new">>),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path)),
        ?assertNot(filelib:is_regular(Stale)),
        ?assert(filelib:is_regular(Unmarked))
    end).

%%====================================================================
%% beamtalk_workspace_flush stages through a unique temp name
%%====================================================================

flush_does_not_touch_a_foreign_fixed_tmp_test() ->
    with_changelog(fun(_WorkspaceId, Home) ->
        ProjDir = filename:join([Home, "proj", "src"]),
        ok = filelib:ensure_path(ProjDir),
        File = filename:join(ProjDir, "counter.bt"),
        Original = <<"Object subclass: Counter\n  value => 0\nend\n">>,
        ok = file:write_file(File, Original),
        %% Another writer's in-flight staging file at the old fixed name.
        Foreign = File ++ ".tmp",
        ok = file:write_file(Foreign, <<"another writer's half-written body">>),
        OldBody = <<"value => 0\n">>,
        {Start, Len} = binary:match(Original, OldBody),
        {ok, _} = beamtalk_workspace_changelog:append(#{
            class => <<"Counter">>,
            selector => <<"value">>,
            kind => instance,
            source => <<"value => 42\n">>,
            prev_source => OldBody,
            intent => durable,
            flushable => true,
            author => <<"sess-test">>,
            author_kind => human,
            source_file => list_to_binary(File),
            span => #{start => Start, 'end' => Start + Len}
        }),
        {ok, Summary} = beamtalk_workspace_flush:flush(),
        ?assertEqual(1, maps:get(flushed, Summary)),
        ?assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 42\nend\n">>}, file:read_file(File)
        ),
        ?assertEqual({ok, <<"another writer's half-written body">>}, file:read_file(Foreign)),
        %% Only the foreign file is left; flush's own staging file is gone.
        ?assertEqual(["counter.bt.tmp"], tmp_files(ProjDir))
    end).

%% A crashed earlier flush's unique staging file is swept by the next
%% successful commit to the same file once it is stale; a fresh one (which
%% could be another flush in flight) is left alone.
flush_sweeps_a_stale_unique_tmp_but_not_a_fresh_one_test() ->
    with_changelog(fun(_WorkspaceId, Home) ->
        ProjDir = filename:join([Home, "proj", "src"]),
        ok = filelib:ensure_path(ProjDir),
        File = filename:join(ProjDir, "counter.bt"),
        Original = <<"Object subclass: Counter\n  value => 0\nend\n">>,
        ok = file:write_file(File, Original),
        Stale = File ++ ".bt-staging.111.tmp",
        Fresh = File ++ ".bt-staging.222.tmp",
        %% An old `<file>.<digits>.tmp` some other tool left: not ours.
        Unmarked = File ++ ".333.tmp",
        ok = file:write_file(Stale, <<"crashed attempt">>),
        ok = file:write_file(Fresh, <<"in flight">>),
        ok = file:write_file(Unmarked, <<"another tool's file">>),
        ok = set_age(Stale, 2 * 3600),
        ok = set_age(Unmarked, 2 * 3600),
        OldBody = <<"value => 0\n">>,
        {Start, Len} = binary:match(Original, OldBody),
        {ok, _} = beamtalk_workspace_changelog:append(#{
            class => <<"Counter">>,
            selector => <<"value">>,
            kind => instance,
            source => <<"value => 42\n">>,
            prev_source => OldBody,
            intent => durable,
            flushable => true,
            author => <<"sess-test">>,
            author_kind => human,
            source_file => list_to_binary(File),
            span => #{start => Start, 'end' => Start + Len}
        }),
        {ok, Summary} = beamtalk_workspace_flush:flush(),
        ?assertEqual(1, maps:get(flushed, Summary)),
        ?assertEqual(["counter.bt.333.tmp", "counter.bt.bt-staging.222.tmp"], tmp_files(ProjDir))
    end).

%%====================================================================
%% beamtalk_workspace_changelog writes through a unique temp name
%%====================================================================

changelog_log_rewrite_does_not_touch_a_foreign_fixed_tmp_test() ->
    with_changelog(fun(WorkspaceId, _Home) ->
        ChangesDir = beamtalk_workspace_changelog_log:changes_dir(WorkspaceId),
        ok = filelib:ensure_path(ChangesDir),
        Foreign = filename:join(ChangesDir, "changes.jsonl.tmp"),
        ok = file:write_file(Foreign, <<"foreign">>),
        %% `clear/0` truncates changes.jsonl through write_file_atomic/2.
        ok = beamtalk_workspace_changelog:clear(),
        ?assertEqual({ok, <<>>}, file:read_file(filename:join(ChangesDir, "changes.jsonl"))),
        ?assertEqual({ok, <<"foreign">>}, file:read_file(Foreign))
    end).

%% A crashed write's stale temp file under changes/ or changes/sources/ is
%% swept when the ChangeLog starts; a fresh one is left alone.
changelog_start_sweeps_stale_temps_test() ->
    WorkspaceId = list_to_binary("test-ws-file-sweep-" ++ beamtalk_test_unique:id()),
    beamtalk_test_fs:with_tmp_home(fun(_Home) ->
        ChangesDir = beamtalk_workspace_changelog_log:changes_dir(WorkspaceId),
        SourcesDir = filename:join(ChangesDir, "sources"),
        ok = filelib:ensure_path(SourcesDir),
        StaleLog = filename:join(ChangesDir, "changes.jsonl.bt-staging.11.tmp"),
        StaleSource = filename:join(SourcesDir, "000003-source.bt.bt-staging.12.tmp"),
        Fresh = filename:join(ChangesDir, "changes.jsonl.bt-staging.13.tmp"),
        lists:foreach(
            fun(F) -> ok = file:write_file(F, <<>>) end, [StaleLog, StaleSource, Fresh]
        ),
        ok = set_age(StaleLog, 7200),
        ok = set_age(StaleSource, 7200),
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
        beamtalk_test_proc:shutdown(Pid),
        ?assertNot(filelib:is_regular(StaleLog)),
        ?assertNot(filelib:is_regular(StaleSource)),
        ?assert(filelib:is_regular(Fresh))
    end).

%%====================================================================
%% Helpers
%%====================================================================

with_dir(Fun) ->
    Dir = filename:join(beamtalk_test_fs:base_dir(), "bt-wsfile-" ++ beamtalk_test_unique:id()),
    ok = filelib:ensure_path(Dir),
    try
        Fun(Dir)
    after
        _ = file:del_dir_r(Dir)
    end.

%% A `beamtalk_workspace_changelog` server for a fresh workspace under a
%% throwaway `HOME`, as `beamtalk_workspace_flush_tests` sets one up.
with_changelog(Fun) ->
    %% A flush asks the compiler whether the new text parses.
    ok = beamtalk_test_boot:compiler(),
    WorkspaceId = list_to_binary("test-ws-file-" ++ beamtalk_test_unique:id()),
    beamtalk_test_fs:with_tmp_home(fun(Home) ->
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
        try
            Fun(WorkspaceId, Home)
        after
            beamtalk_test_proc:shutdown(Pid)
        end
    end).

%% Backdate `File`'s modification time by `Seconds`.
set_age(File, Seconds) ->
    MTime = erlang:system_time(second) - Seconds,
    file:write_file_info(File, #file_info{mtime = MTime}, [{time, posix}]).

tmp_files(Dir) ->
    {ok, Names} = file:list_dir(Dir),
    lists:sort([N || N <- Names, lists:suffix(".tmp", N)]).

%% BT-5727: the case probe. A directory whose case-swapped name is another
%% directory, or absent, is on a case-sensitive file system; a name with no
%% cased letter cannot be probed and reads as case-sensitive.
case_insensitive_fs_probe_test() ->
    Dir = beamtalk_test_fs:tmp_dir("bt5727_case"),
    Lower = filename:join(Dir, "proj"),
    Digits = filename:join(Dir, "123"),
    ok = filelib:ensure_path(Lower),
    ok = filelib:ensure_path(Digits),
    try
        ?assertNot(beamtalk_workspace_file:case_insensitive_fs(Digits)),
        Upper = filename:join(Dir, "PROJ"),
        case filelib:is_dir(Upper) of
            true ->
                %% A case-insensitive volume (macOS, Windows): the probe sees it,
                %% and a path spelled in another case is inside.
                ?assert(beamtalk_workspace_file:case_insensitive_fs(Lower)),
                ?assert(beamtalk_workspace_file:path_inside(Lower, filename:join(Upper, "a.bt")));
            false ->
                ?assertNot(beamtalk_workspace_file:case_insensitive_fs(Lower)),
                %% A sibling differing only in case is another directory.
                ok = filelib:ensure_path(Upper),
                ?assertNot(beamtalk_workspace_file:case_insensitive_fs(Lower)),
                ?assertNot(beamtalk_workspace_file:path_inside(Lower, filename:join(Upper, "a.bt")))
        end
    after
        _ = file:del_dir_r(Dir)
    end.

%% BT-5748: a Windows directory marked case-sensitive holds `proj` and `PROJ`
%% as two directories, so `path_inside/2` must not fold the root's name there.
%% Skipped where `fsutil` cannot mark the directory (it needs the WSL feature)
%% and off Windows, where `case_insensitive_fs_probe_test/0` covers the same.
windows_case_sensitive_dir_test() ->
    case os:type() of
        {win32, _} ->
            Dir = beamtalk_test_fs:tmp_dir("bt5748_case"),
            try
                _ = os:cmd(
                    "fsutil file setCaseSensitiveInfo \"" ++ filename:nativename(Dir) ++
                        "\" enable"
                ),
                Lower = filename:join(Dir, "proj"),
                Upper = filename:join(Dir, "PROJ"),
                ok = filelib:ensure_path(Lower),
                case filelib:is_dir(Upper) of
                    true ->
                        %% `fsutil` could not mark it (it needs the WSL feature):
                        %% an ordinary folding directory, nothing to check.
                        ?debugMsg("skipped: fsutil could not mark a directory case-sensitive");
                    false ->
                        ?assertNot(beamtalk_workspace_file:case_insensitive_fs(Lower)),
                        ?assertNot(
                            beamtalk_workspace_file:path_inside(Lower, filename:join(Upper, "a.bt"))
                        ),
                        %% The drive and the components above the root still fold.
                        ?assert(
                            beamtalk_workspace_file:path_inside(
                                Lower, filename:join(string:uppercase(Dir), "proj/a.bt")
                            )
                        ),
                        ok = filelib:ensure_path(Upper),
                        ?assertNot(beamtalk_workspace_file:case_insensitive_fs(Lower)),
                        ?assertNot(
                            beamtalk_workspace_file:path_inside(Lower, filename:join(Upper, "a.bt"))
                        )
                end
            after
                _ = file:del_dir_r(Dir)
            end;
        _ ->
            ok
    end.
