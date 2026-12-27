%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_host_tests).
%% Not only paths: PATHEXT, symbolic links and the rules of time zones differ per system
%% too, so these run on macOS and Windows before a merge (`just test-runtime-paths`).
-beamtalk_path_sensitive(true).

-moduledoc """
EUnit tests for the methods that ask the machine something each system answers in its
own way (BT-7267): `System findExecutable:`, `System processorCount`, `File size:` and
`DateTime toLocal`.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% System findExecutable:
%%% ============================================================================

finds_the_first_program_in_path_test() ->
    with_programs(fun(Root, Tool) ->
        [First, Second] = [filename:join(Root, D) || D <- ["first", "second"]],
        with_path([First, Second], fun() ->
            ?assertEqual(path(First, Tool), find("bt7267tool"))
        end),
        with_path([Second, First], fun() ->
            ?assertEqual(path(Second, Tool), find("bt7267tool"))
        end),
        with_path([filename:join(Root, "missing"), Second], fun() ->
            ?assertEqual(path(Second, Tool), find("bt7267tool"))
        end)
    end).

finds_a_program_by_its_whole_file_name_test() ->
    with_programs(fun(Root, Tool) ->
        First = filename:join(Root, "first"),
        with_path([First], fun() -> ?assertEqual(path(First, Tool), find(Tool)) end)
    end).

answers_nil_for_what_is_no_program_test() ->
    with_programs(fun(Root, _Tool) ->
        First = filename:join(Root, "first"),
        ok = file:write_file(filename:join(First, "bt7267text"), <<"text">>),
        ok = file:make_dir(filename:join(First, "bt7267dir")),
        with_path([First], fun() ->
            [
                ?assertEqual({Name, nil}, {Name, find(Name)})
             || Name <- ["", ".", "..", "bt7267text", "bt7267dir", "bt7267none", "a\0b"]
            ]
        end)
    end).

%% `os:find_executable/1` would find both: the first below `Root`, the second on Windows.
a_name_with_a_slash_is_a_path_test() ->
    with_programs(fun(Root, Tool) ->
        with_path([Root], fun() ->
            ?assertEqual(nil, find("first/bt7267tool")),
            Absolute = filename:join([Root, "first", "bt7267tool"]),
            ?assertEqual(path(filename:join(Root, "first"), Tool), find(Absolute))
        end)
    end).

the_current_directory_counts_only_when_named_test() ->
    with_programs(fun(Root, Tool) ->
        First = filename:join(Root, "first"),
        {ok, Cwd} = file:get_cwd(),
        ok = file:set_cwd(First),
        try
            {ok, Here} = file:get_cwd(),
            with_path([filename:join(Root, "missing")], fun() ->
                ?assertEqual(nil, find("bt7267tool")),
                ?assertEqual(path(Here, Tool), find("./bt7267tool"))
            end),
            with_path(["."], fun() ->
                ?assertEqual(
                    filename:absname(path(Here, Tool)), filename:absname(find("bt7267tool"))
                )
            end)
        after
            ok = file:set_cwd(Cwd)
        end
    end).

%% Windows does not let a current directory be deleted.
a_deleted_current_directory_has_no_program_test() ->
    with_programs(fun(Root, Tool) ->
        First = filename:join(Root, "first"),
        Gone = filename:join(Root, "gone"),
        ok = file:make_dir(Gone),
        Expected = path(First, Tool),
        {ok, Cwd} = file:get_cwd(),
        ok = file:set_cwd(Gone),
        try file:del_dir(Gone) of
            ok ->
                with_path([".", First], fun() ->
                    ?assertEqual(Expected, find("bt7267tool")),
                    ?assertEqual(nil, find("./bt7267tool"))
                end);
            {error, _} ->
                ?assertMatch({win32, _}, os:type())
        after
            ok = file:set_cwd(Cwd)
        end
    end).

no_path_finds_nothing_test() ->
    Old = os:getenv("PATH"),
    os:unsetenv("PATH"),
    try
        ?assertEqual(nil, find("erl"))
    after
        os:putenv("PATH", Old)
    end.

find_executable_non_string_test() ->
    ?assertBtError(type_error, 'System', 'findExecutable:', beamtalk_system:findExecutable(42)).

%% The rules of the other system, on every system.
path_entries_test() ->
    Windows = {win32, nt},
    Unix = {unix, linux},
    ?assertEqual(["c:\\a b", "d:\\"], beamtalk_system:path_dirs(Windows, "\"c:\\a b\";;d:\\;")),
    ?assertEqual(["/a", ".", "/b"], beamtalk_system:path_dirs(Unix, "/a::/b")),
    ?assertEqual([], beamtalk_system:path_dirs(Windows, "")),
    ?assertEqual([], beamtalk_system:path_dirs(Unix, "")).

names_with_a_directory_test() ->
    Dirs = fun beamtalk_system:executable_dirs/2,
    [?assertEqual(["."], Dirs({win32, nt}, N)) || N <- ["a/b", "a\\b", "c:b"]],
    ?assertEqual(["."], Dirs({unix, linux}, "a/b")),
    with_path(["/bt7267"], fun() ->
        ?assertEqual(["/bt7267"], Dirs({unix, linux}, "a\\b")),
        ?assertEqual(["/bt7267"], Dirs({unix, linux}, "c:b"))
    end).

%% `Root` with a program of the same name in `first` and in `second`.
with_programs(Fun) ->
    Root = beamtalk_test_fs:tmp_dir("bt7267 é"),
    Tool =
        case os:type() of
            {win32, _} -> "bt7267tool.exe";
            _ -> "bt7267tool"
        end,
    try
        [
            begin
                File = filename:join([Root, Dir, Tool]),
                ok = filelib:ensure_dir(File),
                ok = file:write_file(File, <<>>),
                ok = file:change_mode(File, 8#755)
            end
         || Dir <- ["first", "second"]
        ],
        Fun(Root, Tool)
    after
        beamtalk_test_fs:rm_rf(Root)
    end.

with_path(Dirs, Fun) ->
    Old = os:getenv("PATH"),
    Separator =
        case os:type() of
            {win32, _} -> ";";
            _ -> ":"
        end,
    os:putenv("PATH", lists:flatten(lists:join(Separator, Dirs))),
    try
        Fun()
    after
        os:putenv("PATH", Old)
    end.

find(Name) ->
    case beamtalk_system:findExecutable(beamtalk_native_text:from_native(Name)) of
        nil -> nil;
        {beamtalk_string, Path} -> unicode:characters_to_list(Path)
    end.

path(Dir, Tool) ->
    filename:absname(filename:join(Dir, Tool)).

%%% ============================================================================
%%% System processorCount
%%% ============================================================================

processor_count_is_the_online_schedulers_test() ->
    Count = beamtalk_system:processorCount(),
    ?assertEqual(erlang:system_info(schedulers_online), Count),
    ?assert(Count >= 1).

%%% ============================================================================
%%% File size:
%%% ============================================================================

size_test_() ->
    {foreach, fun() -> beamtalk_test_fs:tmp_dir("bt7267_size") end, fun beamtalk_test_fs:rm_rf/1, [
        fun(Root) -> {"a file", fun() -> size_of_a_file(Root) end} end,
        fun(Root) -> {"a link answers for its target", fun() -> size_of_a_link(Root) end} end,
        fun(Root) -> {"no file", fun() -> size_of_no_file(Root) end} end
    ]}.

size_of_a_file(Root) ->
    File = filename:join(Root, "f"),
    ok = file:write_file(File, <<"12345">>),
    ?assertMatch(#{'isOk' := true, 'okValue' := 5}, size(File)),
    ok = file:write_file(File, <<>>),
    ?assertMatch(#{'isOk' := true, 'okValue' := 0}, size(File)).

size_of_a_link(Root) ->
    Target = filename:join(Root, "target"),
    Link = filename:join(Root, "link"),
    ok = file:write_file(Target, <<"0123456789">>),
    case file:make_symlink(Target, Link) of
        ok ->
            ?assertMatch(#{'isOk' := true, 'okValue' := 10}, size(Link)),
            ok = file:delete(Target),
            ?assertEqual(file_not_found, size_error(Link));
        {error, _} ->
            %% Windows without the privilege to make links.
            ?assertMatch({win32, _}, os:type())
    end.

size_of_no_file(Root) ->
    ?assertEqual(file_not_found, size_error(filename:join(Root, "missing"))),
    ?assertEqual(io_error, size_error(Root)),
    ?assertBtError(type_error, 'File', 'size:', beamtalk_file:size(42)).

size(Path) ->
    beamtalk_file:size(unicode:characters_to_binary(Path)).

size_error(Path) ->
    #{'isOk' := false, 'errReason' := #{error := Error}} = size(Path),
    ?assertMatch(#beamtalk_error{class = 'File', selector = 'size:'}, Error),
    Error#beamtalk_error.kind.

%%% ============================================================================
%%% DateTime toLocal
%%% ============================================================================

%% The zone is read when a node starts, so each zone has a node of its own. The rules
%% are given in full on Unix, so that no zone database is needed.
to_local_test_() ->
    [
        zone("GMT0BST,M3.5.0/1,M10.5.0/2", "GMT Standard Time", [
            {"2026-01-15T12:00:00Z", "2026-01-15T12:00:00Z"},
            {"2026-07-15T12:00:00Z", "2026-07-15T13:00:00+01:00"},
            {"2026-07-15T14:00:00.123+02:00", "2026-07-15T13:00:00.123+01:00"},
            %% The clocks go forward: 01:00 to 02:00 is skipped.
            {"2026-03-29T00:59:59Z", "2026-03-29T00:59:59Z"},
            {"2026-03-29T01:00:00Z", "2026-03-29T02:00:00+01:00"},
            %% The clocks go back: 01:30 comes twice.
            {"2026-10-25T00:30:00Z", "2026-10-25T01:30:00+01:00"},
            {"2026-10-25T01:30:00Z", "2026-10-25T01:30:00Z"}
        ]),
        %% South of the equator: summer time over the new year.
        zone("AEST-10AEDT,M10.1.0,M4.1.0/3", "AUS Eastern Standard Time", [
            {"2026-07-15T12:00:00Z", "2026-07-15T22:00:00+10:00"},
            {"2026-01-15T13:30:00Z", sydney_summer(os:type())}
        ]),
        zone("IST-5:30", "India Standard Time", [
            {"2026-01-15T20:00:00Z", "2026-01-16T01:30:00+05:30"}
        ])
    ] ++ seconds_zone(os:type()).

%% OTP on Windows applies summer time from its start until its end within one year
%% (`sys_localtime_r` in erts/emulator/sys/win32/sys_time.c), which is never true here.
%% `toLocal` documents it. If this fails, OTP was fixed: change the documentation too.
sydney_summer({win32, _}) -> "2026-01-15T23:30:00+10:00";
sydney_summer(_) -> "2026-01-16T00:30:00+11:00".

%% Amsterdam until 1937. No zone of Windows has an offset with seconds.
seconds_zone({win32, _}) ->
    [];
seconds_zone(_) ->
    [zone("AMT-0:19:32", none, [{"1930-01-01T00:00:00Z", "1930-01-01T00:20:00+00:20"}])].

zone(UnixName, WindowsName, Cases) ->
    Name =
        case os:type() of
            {win32, _} -> WindowsName;
            _ -> UnixName
        end,
    {setup, fun() -> start_node_in(Name) end, fun peer:stop/1, fun(Peer) ->
        [
            {Name ++ " " ++ Utc, fun() -> ?assertEqual(Local, to_local(Peer, Utc)) end}
         || {Utc, Local} <- Cases
        ]
    end}.

start_node_in(Zone) ->
    {ok, Peer, _Node} = peer:start_link(#{
        name => peer:random_name("bt7267"),
        connection => standard_io,
        env => [{"TZ", Zone}],
        args => lists:append([["-pa", P] || P <- code:get_path()]),
        wait_boot => 60000
    }),
    Peer.

to_local(Peer, Text) ->
    DateTime = beamtalk_datetime:fromString(list_to_binary(Text)),
    Local = peer:call(Peer, beamtalk_datetime, toLocal, [DateTime]),
    ?assert(beamtalk_datetime:sameInstant(DateTime, Local)),
    {beamtalk_string, Printed} = beamtalk_datetime:asString(Local),
    binary_to_list(Printed).

to_local_before_1902_test() ->
    DateTime = beamtalk_datetime:fromString(<<"1901-12-31T23:59:59Z">>),
    ?assertBtError(type_error, 'DateTime', toLocal, beamtalk_datetime:toLocal(DateTime)).
