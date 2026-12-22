%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_tree_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for `beamtalk_file_tree` (BT-6834): links in a tree are removed,
not followed, and everything else is as `file:del_dir_r/1` has it.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/file.hrl").

%%% ============================================================================
%%% Links
%%% ============================================================================

links_in_a_tree_test_() ->
    [
        {Title, fun() ->
            with_target(fun(Root, Target) ->
                Tree = filename:join(Root, "tree"),
                ok = filelib:ensure_path(filename:join(Tree, "sub")),
                ok = file:write_file(filename:join([Tree, "sub", "own.txt"]), <<"x">>),
                Link = filename:join([Tree, "sub", "link"]),
                ok = make_link(Kind, LinkTo(Root), Link),
                ?assertEqual(ok, beamtalk_file_tree:delete(Tree)),
                ?assertEqual({error, enoent}, file:read_link_info(Tree)),
                assert_untouched(Target)
            end)
        end}
     || {Title, Kind, LinkTo} <- link_cases()
    ].

%% The path itself is the link.
link_itself_test_() ->
    [
        {Title, fun() ->
            with_target(fun(Root, Target) ->
                Link = filename:join(Root, "link"),
                ok = make_link(Kind, LinkTo(Root), Link),
                ?assertEqual(ok, beamtalk_file_tree:delete(Link)),
                ?assertEqual({error, enoent}, file:read_link_info(Link)),
                assert_untouched(Target)
            end)
        end}
     || {Title, Kind, LinkTo} <- link_cases()
    ].

%% A link written with a trailing separator names its target (BT-6813).
link_with_a_trailing_separator_test_() ->
    [
        {Title ++ " " ++ End, fun() ->
            with_target(fun(Root, Target) ->
                Link = filename:join(Root, "link"),
                ok = make_link(symlink, filename:join(Root, Name), Link),
                Path = As(Link ++ End),
                ?assertEqual({error, follows_link}, beamtalk_file_tree:delete(Path)),
                ?assertMatch({ok, _}, file:read_link_info(Link)),
                assert_untouched(Target)
            end)
        end}
     || {Title, Name} <- [{"directory", "target"}, {"file", "target/file.txt"}, {"nothing", "no"}],
        As <- [fun(Path) -> Path end, fun unicode:characters_to_binary/1],
        End <- ["/", "//", "/."] ++ ["\\" || element(1, os:type()) =:= win32]
    ].

%% Every target is absolute: OTP stores a relative one wrongly on Windows.
link_cases() ->
    In = fun(Name) -> fun(Root) -> filename:join(Root, Name) end end,
    [
        {"to a directory", symlink, In("target")},
        {"to an empty directory", symlink, In("empty")},
        {"to a file", symlink, In("target/file.txt")},
        {"to nothing", symlink, In("no_such_target")},
        {"to a folder it is in", symlink, fun(Root) -> Root end}
    ] ++
        case os:type() of
            {win32, _} ->
                [
                    {"junction", junction, In("target")},
                    {"junction to an empty directory", junction, In("empty")},
                    {"junction to a folder it is in", junction, fun(Root) -> Root end}
                ];
            _ ->
                []
        end.

make_link(symlink, Target, Link) ->
    file:make_symlink(Target, Link);
make_link(junction, Target, Link) ->
    Quoted = fun(Path) -> ["\"", filename:nativename(Path), "\""] end,
    _ = os:cmd(lists:flatten(["mklink /J ", Quoted(Link), " ", Quoted(Target)])),
    ?assertMatch({ok, #file_info{type = symlink}}, file:read_link_info(Link)),
    ok.

with_target(Fun) ->
    with_root(fun(Root) ->
        Target = filename:join(Root, "target"),
        ok = filelib:ensure_path(filename:join(Target, "sub")),
        ok = file:make_dir(filename:join(Root, "empty")),
        ok = file:write_file(filename:join(Target, "file.txt"), <<"data">>),
        ok = file:write_file(filename:join([Target, "sub", "deep.txt"]), <<"deep">>),
        Fun(Root, Target)
    end).

assert_untouched(Target) ->
    ?assertEqual({ok, <<"data">>}, file:read_file(filename:join(Target, "file.txt"))),
    ?assertEqual({ok, <<"deep">>}, file:read_file(filename:join([Target, "sub", "deep.txt"]))),
    ?assert(filelib:is_dir(filename:join(filename:dirname(Target), "empty"))).

%%% ============================================================================
%%% As `file:del_dir_r/1` has it
%%% ============================================================================

%% Each tree is made twice; both functions answer the same and leave the same.
same_as_del_dir_r_test_() ->
    [
        {Title, fun() ->
            with_root(fun(Root) ->
                [Ours, Otp] = [
                    begin
                        Dir = filename:join(Root, Name),
                        ok = file:make_dir(Dir),
                        Path = Make(Dir),
                        Result = Delete(Path),
                        {Result, left(Dir)}
                    end
                 || {Name, Delete} <- [
                        {"ours", fun beamtalk_file_tree:delete/1},
                        {"otp", fun file:del_dir_r/1}
                    ]
                ],
                ?assertEqual(Otp, Ours)
            end)
        end}
     || {Title, Make} <- [
            {"missing path", fun(Dir) -> filename:join(Dir, "missing") end},
            {"below a file", fun(Dir) -> filename:join(file(Dir, "a"), "b") end},
            {"single file", fun(Dir) -> file(Dir, "a") end},
            {"empty directory", fun(Dir) -> Dir end},
            {"nested directories", fun nested/1},
            {"trailing separator", fun(Dir) -> nested(Dir) ++ "/" end},
            {"binary path", fun(Dir) -> unicode:characters_to_binary(nested(Dir)) end},
            {"read-only file", fun(Dir) -> read_only(file(Dir, "a")) end},
            {"read-only file in a tree", fun(Dir) ->
                _ = nested(Dir),
                _ = read_only(file(Dir, "read only")),
                Dir
            end}
        ]
    ].

file(Dir, Name) ->
    Path = filename:join(Dir, Name),
    ok = file:write_file(Path, <<"x">>),
    Path.

nested(Dir) ->
    Sub = filename:join([Dir, "one", "two"]),
    ok = filelib:ensure_path(Sub),
    _ = [file(D, "f") || D <- [Dir, filename:dirname(Sub), Sub]],
    Dir.

read_only(Path) ->
    ok = file:change_mode(Path, 8#444),
    Path.

left(Dir) ->
    lists:sort(filelib:wildcard("**", Dir)).

%% A directory whose entries cannot be removed: the rest of the tree goes, and
%% the error is the outer directory's.
undeletable_entry_test_() ->
    case os:type() of
        {unix, _} ->
            [
                fun() ->
                    with_root(fun(Root) ->
                        Locked = filename:join(Root, "locked"),
                        ok = file:make_dir(Locked),
                        Kept = file(Locked, "kept"),
                        Gone = file(Root, "gone"),
                        ok = file:change_mode(Locked, 8#555),
                        try
                            case file:write_file(filename:join(Locked, "probe"), <<>>) of
                                %% `root` ignores the mode: nothing is undeletable.
                                ok ->
                                    ok;
                                {error, _} ->
                                    {error, Reason} = beamtalk_file_tree:delete(Root),
                                    ?assert(lists:member(Reason, [eexist, enotempty])),
                                    ?assert(filelib:is_file(Kept)),
                                    ?assertNot(filelib:is_file(Gone))
                            end
                        after
                            ok = file:change_mode(Locked, 8#755)
                        end
                    end)
                end
            ];
        _ ->
            []
    end.

with_root(Fun) ->
    Root = beamtalk_test_fs:tmp_dir("file tree"),
    try
        Fun(Root)
    after
        make_writable(Root),
        beamtalk_test_fs:rm_rf(Root)
    end.

%% Windows does not delete a read-only file.
make_writable(Root) ->
    lists:foreach(
        fun(Name) ->
            Path = filename:join(Root, Name),
            case filelib:is_regular(Path) of
                true -> _ = file:change_mode(Path, 8#644);
                false -> ok
            end
        end,
        left(Root)
    ).
