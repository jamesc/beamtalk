%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_staging_tests).
-beamtalk_path_sensitive(true).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5409: a flush interrupted by SIGTERM, or by an orderly stop, must not leave
its `<file>.bt-staging.<unique>.tmp` in the source tree. BT-5648: a project's
files are staged under its `_build/`, never in the source tree at all.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk_workspace_flush.hrl").

-export([start_detached_server/0, start_detached_server/1, commit_forever/2]).

%%% Without a server: plain write / rename / delete.

untracked_stage_commit_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"new">>),
        ?assert(filelib:is_regular(Tmp)),
        ?assertEqual(ok, beamtalk_workspace_staging:commit(Tmp, Path)),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path)),
        ?assertEqual([], leftovers(Dir))
    end).

%%% With a server.

stage_commit_and_discard_forget_the_file_test() ->
    with_server(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        {ok, Tmp1} = beamtalk_workspace_staging:stage(Path, <<"one">>),
        {ok, Tmp2} = beamtalk_workspace_staging:stage(Path, <<"two">>),
        ?assertEqual(lists:sort([Tmp1, Tmp2]), lists:sort(beamtalk_workspace_staging:staged())),
        ok = beamtalk_workspace_staging:commit(Tmp1, Path),
        ok = beamtalk_workspace_staging:discard(Tmp2),
        ?assertEqual([], beamtalk_workspace_staging:staged()),
        ?assertEqual(["a.bt"], file_names(Dir))
    end).

%% The flush's own staging helpers go through the tracker.
flush_staging_is_tracked_test() ->
    beamtalk_test_boot:compiler(),
    with_server(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        {ok, Tmp} = beamtalk_workspace_flush_support:stage(
            unicode:characters_to_binary(Path), none, <<"type Sign = #plus\n">>, []
        ),
        ?assertEqual([Tmp], beamtalk_workspace_staging:staged()),
        ok = beamtalk_workspace_flush_support:cleanup_tmps([#prepared{op = write, tmp = Tmp}]),
        ?assertEqual([], beamtalk_workspace_staging:staged()),
        ?assertEqual([], leftovers(Dir))
    end).

abort_all_deletes_and_closes_test() ->
    with_server(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"body">>),
        ?assertEqual([Tmp], beamtalk_workspace_staging:abort_all()),
        ?assertEqual([], leftovers(Dir)),
        %% A flush still running after the stop began cannot stage again.
        ?assertEqual(
            {error, {write, workspace_stopping}},
            beamtalk_workspace_staging:stage(Path, <<"later">>)
        ),
        ?assertEqual([], leftovers(Dir))
    end).

%% A commit pass that has begun is left alone by the SIGTERM path, so a
%% multi-file flush is not torn; a pass that begins after it is refused.
claimed_files_survive_abort_all_test() ->
    with_server(fun(Dir) ->
        A = filename:join(Dir, "a.bt"),
        B = filename:join(Dir, "b.bt"),
        {ok, TmpA} = beamtalk_workspace_staging:stage(A, <<"a">>),
        {ok, TmpB} = beamtalk_workspace_staging:stage(B, <<"b">>),
        ok = beamtalk_workspace_staging:begin_commit([TmpA, TmpB]),
        ?assertEqual([], beamtalk_workspace_staging:abort_all()),
        ok = beamtalk_workspace_staging:commit(TmpA, A),
        ok = beamtalk_workspace_staging:commit(TmpB, B),
        ?assertEqual(["a.bt", "b.bt"], file_names(Dir)),
        ?assertEqual(
            {error, {write, workspace_stopping}}, beamtalk_workspace_staging:stage(A, <<"c">>)
        )
    end).

begin_commit_refused_once_stopping_test() ->
    with_server(fun(Dir) ->
        {ok, Tmp} = beamtalk_workspace_staging:stage(filename:join(Dir, "a.bt"), <<"a">>),
        _ = beamtalk_workspace_staging:abort_all(),
        ?assertNot(filelib:is_regular(Tmp)),
        ?assertEqual(
            {error, workspace_stopping}, beamtalk_workspace_staging:begin_commit([Tmp])
        )
    end).

orderly_stop_deletes_staged_files_test() ->
    Dir = beamtalk_test_fs:tmp_dir("bt5409_stop"),
    try
        {ok, Pid} = start_unlinked(),
        {ok, _Tmp} = beamtalk_workspace_staging:stage(filename:join(Dir, "a.bt"), <<"x">>),
        ?assertEqual(1, length(leftovers(Dir))),
        ok = beamtalk_test_proc:stop(Pid),
        ?assertEqual([], leftovers(Dir))
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%%% BT-5648: a project's files are staged outside its source tree.

%% A flush outlives a client killed mid-call; the client (or `git add -A`) must
%% not find the staging file in `src/` while the node finishes the commit.
project_file_is_staged_under_build_test() ->
    beamtalk_test_boot:compiler(),
    with_project(fun(Root) ->
        Path = filename:join([Root, "src", "a.bt"]),
        ok = file:write_file(Path, <<"old">>),
        {ok, Tmp} = beamtalk_workspace_flush_support:stage(
            unicode:characters_to_binary(Path), <<"old">>, <<"new">>, []
        ),
        ?assertEqual(
            filename:join([Root, "_build", "flush-staging"]), filename:dirname(Tmp)
        ),
        ?assertEqual(["a.bt"], file_names(filename:join(Root, "src"))),
        ?assertEqual([Tmp], beamtalk_workspace_staging:staged()),
        ok = beamtalk_workspace_staging:commit(Tmp, Path),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path)),
        ?assertEqual([], beamtalk_workspace_staging:staged()),
        ?assertEqual([], file_names(filename:join([Root, "_build", "flush-staging"])))
    end).

%% A nested source directory is staged in the same place, under its basename.
nested_project_file_is_staged_under_build_test() ->
    with_project(fun(Root) ->
        Path = filename:join([Root, "src", "deep", "b.bt"]),
        ok = filelib:ensure_dir(Path),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"b">>),
        ?assertEqual(
            filename:join([Root, "_build", "flush-staging"]), filename:dirname(Tmp)
        ),
        ?assertEqual([], file_names(filename:join([Root, "src", "deep"]))),
        ok = beamtalk_workspace_staging:commit(Tmp, Path),
        ?assertEqual({ok, <<"b">>}, file:read_file(Path))
    end).

%% BT-5878: a root spelled differently from the target's path (a Windows 8.3
%% short name, here a `..`) is still the same directory, so the file is staged
%% under `_build/`, not in `src/` where a hard kill would leave it.
differently_spelled_root_still_stages_under_build_test() ->
    with_dir(fun(Dir) ->
        Real = filename:join(Dir, "proj"),
        ok = filelib:ensure_path(filename:join(Real, "src")),
        ok = filelib:ensure_path(filename:join(Dir, "other")),
        Spelled = filename:join([Dir, "other", "..", "proj"]),
        {ok, Pid} = beamtalk_workspace_staging:start_link(#{project_path => list_to_binary(Spelled)}),
        unlink(Pid),
        try
            Path = filename:join([Real, "src", "a.bt"]),
            {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"new">>),
            ?assertEqual(
                filename:join([Spelled, "_build", "flush-staging"]), filename:dirname(Tmp)
            ),
            ?assertEqual([], file_names(filename:join(Real, "src"))),
            ok = beamtalk_workspace_staging:discard(Tmp)
        after
            beamtalk_test_proc:stop(Pid)
        end
    end).

%% BT-6026: `_build` deleted while the node runs (`beamtalk clean`) takes the
%% root marker with it; a differently spelled root must still stage under
%% `_build/`, not in `src/`, where a hard kill leaves the file behind.
differently_spelled_root_stages_under_build_after_build_is_deleted_test() ->
    with_dir(fun(Dir) ->
        Real = filename:join(Dir, "proj"),
        ok = filelib:ensure_path(filename:join(Real, "src")),
        ok = filelib:ensure_path(filename:join(Dir, "other")),
        Spelled = filename:join([Dir, "other", "..", "proj"]),
        {ok, Pid} = beamtalk_workspace_staging:start_link(#{project_path => list_to_binary(Spelled)}),
        unlink(Pid),
        try
            ok = file:del_dir_r(filename:join(Real, "_build")),
            Path = filename:join([Real, "src", "a.bt"]),
            {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"new">>),
            ?assertEqual(
                filename:join([Spelled, "_build", "flush-staging"]), filename:dirname(Tmp)
            ),
            ?assertEqual([], file_names(filename:join(Real, "src"))),
            ok = beamtalk_workspace_staging:discard(Tmp)
        after
            beamtalk_test_proc:stop(Pid)
        end
    end).

%% BT-6348: no "is the target inside the project?" test decides where a file is
%% staged, because its wrong answer put the file in the target's directory
%% for a hard kill to leave there. A target the root's spelling cannot be matched
%% to (a sibling directory stands in for a Windows path form no comparison
%% equates) is staged under `_build/` like any other.
target_unrelated_to_the_root_is_staged_under_build_test() ->
    with_dir(fun(Dir) ->
        ok = filelib:ensure_path(filename:join([Dir, "proj", "src"])),
        ok = filelib:ensure_path(filename:join([Dir, "elsewhere"])),
        Root = filename:join(Dir, "proj"),
        {ok, Pid} = beamtalk_workspace_staging:start_link(#{project_path => list_to_binary(Root)}),
        unlink(Pid),
        try
            Path = filename:join([Dir, "elsewhere", "c.bt"]),
            {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"c">>),
            ?assertEqual(
                filename:join([Root, "_build", "flush-staging"]), filename:dirname(Tmp)
            ),
            ?assertEqual([], file_names(filename:join(Dir, "elsewhere"))),
            ok = beamtalk_workspace_staging:commit(Tmp, Path),
            ?assertEqual(["c.bt"], file_names(filename:join(Dir, "elsewhere")))
        after
            beamtalk_test_proc:stop(Pid)
        end
    end).

%% Without a project there is nothing to stage under: next to the target.
no_project_stages_beside_the_target_test() ->
    with_server(fun(Dir) ->
        Path = filename:join(Dir, "c.bt"),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"c">>),
        ?assertEqual(Dir, filename:dirname(Tmp)),
        ok = beamtalk_workspace_staging:commit(Tmp, Path),
        ?assertEqual(["c.bt"], file_names(Dir))
    end).

%% SIGTERM and an orderly stop still delete a staged file under `_build/`.
abort_all_deletes_a_file_staged_under_build_test() ->
    with_project(fun(Root) ->
        Path = filename:join([Root, "src", "a.bt"]),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"x">>),
        ?assertEqual([Tmp], beamtalk_workspace_staging:abort_all()),
        ?assertNot(filelib:is_regular(Tmp))
    end).

%% The cross-filesystem commit (`exdev`) restages next to the target and
%% renames from there, leaving neither staging file behind.
commit_via_sibling_test() ->
    with_project(fun(Root) ->
        Path = filename:join([Root, "src", "a.bt"]),
        ok = file:write_file(Path, <<"old">>),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"new">>),
        ?assertEqual(ok, beamtalk_workspace_staging:commit_via_sibling(Tmp, Path)),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path)),
        ?assertEqual(["a.bt"], file_names(filename:join(Root, "src"))),
        ok = beamtalk_workspace_staging:discard(Tmp),
        ?assertEqual([], beamtalk_workspace_staging:staged())
    end).

%% BT-6282: a project target is never staged in `src/`, even when its staging
%% directory cannot be used: the flush fails and `src/` is untouched. (This was
%% a fallback "beside the target", which a hard kill leaves behind.) A regular
%% file where the directory belongs fails `ensure_path` on every platform and
%% for root, which a mode bit does not.
unusable_staging_dir_fails_the_stage_and_never_uses_src_test() ->
    with_project(fun(Root) ->
        break_staging_dir(Root),
        Path = filename:join([Root, "src", "a.bt"]),
        ?assertMatch({error, {write, _}}, beamtalk_workspace_staging:stage(Path, <<"a">>)),
        ?assertEqual([], file_names(filename:join(Root, "src"))),
        ?assertEqual([], beamtalk_workspace_staging:staged())
    end).

%% Leftovers of a SIGKILLed node in the staging directory are swept at start
%% once they are an hour old; a fresh one may be a live flush's and stays.
start_sweeps_stale_leftovers_of_the_staging_dir_test() ->
    with_dir(fun(Root) ->
        Staging = filename:join([Root, "_build", "flush-staging"]),
        ok = filelib:ensure_path(Staging),
        Old = beamtalk_workspace_file:temp_path(filename:join(Staging, "a.bt")),
        Fresh = beamtalk_workspace_file:temp_path(filename:join(Staging, "b.bt")),
        ok = file:write_file(Old, <<"old">>),
        ok = file:write_file(Fresh, <<"fresh">>),
        TwoHoursAgo = calendar:system_time_to_universal_time(
            erlang:system_time(second) - 7200, second
        ),
        ok = file:change_time(Old, TwoHoursAgo, TwoHoursAgo),
        {ok, Pid} = beamtalk_workspace_staging:start_link(#{project_path => list_to_binary(Root)}),
        unlink(Pid),
        try
            ?assertNot(filelib:is_regular(Old)),
            ?assert(filelib:is_regular(Fresh))
        after
            beamtalk_test_proc:stop(Pid)
        end
    end).

%% BT-6379: a writer killed while its staging file sat in the source tree (the
%% `exdev` window, or a build from before BT-6348) left it there for good. The
%% next start reclaims it, in nested directories too, and leaves a user's own
%% `.tmp` and a source file alone.
start_reclaims_killed_writers_files_in_the_source_trees_test() ->
    with_dir(fun(Root) ->
        Nested = filename:join([Root, "src", "deep"]),
        ok = filelib:ensure_path(Nested),
        ok = filelib:ensure_path(filename:join(Root, "test")),
        Dead = [
            beamtalk_workspace_file:temp_path(filename:join([Root, "src", "big.bt"])),
            beamtalk_workspace_file:temp_path(filename:join(Nested, "n.bt")),
            beamtalk_workspace_file:temp_path(filename:join([Root, "test", "t.bt"])),
            %% OTP's Windows rename scratch file (BT-6379), with the bytes of
            %% the files beside it.
            filename:join([Root, "src", "erl-1ab0-1.tmp"])
        ],
        Keep = [
            filename:join([Root, "src", "big.bt"]),
            filename:join([Root, "src", "notes.123.tmp"]),
            filename:join([Root, "src", "erl-notes.tmp"])
        ],
        Fresh = filename:join([Root, "src", "erl-1ab0-2.tmp"]),
        ok = file:write_file(Fresh, <<"live">>),
        lists:foreach(fun(F) -> ok = file:write_file(F, <<"x">>) end, Dead ++ Keep),
        Past = calendar:system_time_to_universal_time(erlang:system_time(second) - 600, second),
        lists:foreach(fun(F) -> ok = file:change_time(F, Past, Past) end, Dead),
        {ok, Pid} = beamtalk_workspace_staging:start_link(#{project_path => list_to_binary(Root)}),
        unlink(Pid),
        try
            ?assertEqual([], [F || F <- Dead, filelib:is_regular(F)]),
            ?assertEqual([], [F || F <- Keep, not filelib:is_regular(F)]),
            %% Too young to be a dead writer's.
            ?assert(filelib:is_regular(Fresh))
        after
            beamtalk_test_proc:stop(Pid)
        end
    end).

%% BT-6379: OTP's scratch file holds the previous text of a source file. When its
%% writer was killed between OTP's two moves it is the only copy, so a start
%% keeps it and warns; it deletes one that is empty or has a copy beside it.
start_keeps_a_scratch_file_that_may_be_the_only_copy_test() ->
    with_dir(fun(Root) ->
        Src = filename:join(Root, "src"),
        Nested = filename:join(Src, "deep"),
        ok = filelib:ensure_path(Nested),
        [OnlyCopy, OnlyCopyBelow, SameContent, Empty] =
            Files = [
                filename:join(Src, "erl-1ab0-1.tmp"),
                filename:join(Nested, "erl-1ab0-2.tmp"),
                filename:join(Src, "erl-1ab0-3.tmp"),
                filename:join(Src, "erl-1ab0-4.tmp")
            ],
        ok = file:write_file(filename:join(Src, "a.bt"), <<"text">>),
        %% As long as `a.bt`, and the same as the other scratch file.
        ok = file:write_file(OnlyCopy, <<"TEXT">>),
        ok = file:write_file(OnlyCopyBelow, <<"text">>),
        ok = file:write_file(SameContent, <<"text">>),
        ok = file:write_file(Empty, <<>>),
        Past = calendar:system_time_to_universal_time(erlang:system_time(second) - 600, second),
        [ok = file:change_time(F, Past, Past) || F <- Files],
        {Deleted, Kept} = beamtalk_workspace_file:sweep_stale_temps_tree(Src, 120),
        ?assertEqual(lists:sort([SameContent, Empty]), lists:sort(Deleted)),
        ?assertEqual(lists:sort([OnlyCopy, OnlyCopyBelow]), lists:sort(Kept)),
        {ok, Pid} = beamtalk_workspace_staging:start_link(#{project_path => list_to_binary(Root)}),
        unlink(Pid),
        beamtalk_test_proc:stop(Pid),
        ?assertEqual({ok, <<"TEXT">>}, file:read_file(OnlyCopy)),
        ?assertEqual({ok, <<"text">>}, file:read_file(OnlyCopyBelow)),
        ?assertEqual(["a.bt", "deep", "erl-1ab0-1.tmp"], file_names(Src))
    end).

%% BT-6379: a commit over an existing file leaves the directory holding the one
%% new file. On Windows it never calls `file:rename/2`, whose third file a kill
%% leaves in `src/`: a rename that ends well leaves nothing to see, so the calls
%% are what this checks. The paths are built as a flush builds them, with
%% forward slashes, and with names that a shell would read as syntax.
commit_over_existing_file_test_() ->
    %% A node with a Latin-1 locale cannot name the second file.
    NonAscii =
        case file:native_name_encoding() of
            utf8 -> ["caf\x{E9}.bt", "\x{65E5}.bt"];
            latin1 -> ["caf\x{E9}.bt"]
        end,
    [
        {"commit over " ++ Name, fun() -> commit_over_existing(Name) end}
     || Name <- ["a.bt", "with space.bt", "100%PATH%&b^c!.bt" | NonAscii]
    ].

commit_over_existing(Name) ->
    with_dir(fun(Dir) ->
        Src = filename:join(Dir, "src"),
        ok = filelib:ensure_path(Src),
        Path = filename:join(Src, Name),
        ok = file:write_file(Path, <<"old">>),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"new">>),
        {Result, Renames} = beamtalk_test_trace:calls_during(
            fun() -> beamtalk_workspace_staging:commit(Tmp, Path) end, [{file, rename, 2}]
        ),
        ?assertEqual(ok, Result),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path)),
        ?assertEqual([Name], file_names(Src)),
        case os:type() of
            {win32, _} -> ?assertEqual([], Renames);
            _ -> ?assertMatch([_], Renames)
        end
    end).

%% The way Windows takes, on every platform: the helper's error is the answer,
%% and both files are as they were.
replace_existing_answers_the_helpers_error_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        ok = file:write_file(Path, <<"old">>),
        {Result, Renames} = beamtalk_test_trace:calls_during(
            fun() ->
                beamtalk_workspace_file:replace_existing(filename:join(Dir, "missing"), Path)
            end,
            [{file, rename, 2}]
        ),
        ?assertEqual({error, enoent}, Result),
        ?assertEqual([], Renames),
        ?assertEqual({ok, <<"old">>}, file:read_file(Path))
    end).

%% A file that another handle reads is replaced, as with `file:rename/2`.
replace_existing_replaces_a_file_that_is_being_read_test() ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        New = filename:join(Dir, "new"),
        ok = file:write_file(Path, <<"old">>),
        ok = file:write_file(New, <<"new">>),
        {ok, Reader} = file:open(Path, [read, raw, binary]),
        try
            ?assertEqual(ok, beamtalk_workspace_file:replace_existing(New, Path))
        after
            file:close(Reader)
        end,
        ?assertEqual({ok, <<"new">>}, file:read_file(Path)),
        ?assertEqual(["a.bt"], file_names(Dir))
    end).

%% Windows without the helper: `move` takes the paths a flush builds, and
%% `file:rename/2` is used only for a name `cmd.exe` would read as syntax.
replace_without_helper_test_() ->
    case os:type() of
        {win32, _} ->
            [
                {Name, fun() -> replace_without_helper(Name, Renames) end}
             || {Name, Renames} <- [{"a.bt", 0}, {"with space.bt", 0}, {"100%.bt", 1}]
            ];
        _ ->
            []
    end.

replace_without_helper(Name, ExpectedRenames) ->
    with_dir(fun(Dir) ->
        Path = filename:join(Dir, Name),
        New = filename:join(Dir, "new"),
        ok = file:write_file(Path, <<"old">>),
        ok = file:write_file(New, <<"new">>),
        {Result, Renames} = beamtalk_test_trace:calls_during(
            fun() -> beamtalk_workspace_file:replace_without_helper(New, Path, <<"test">>) end,
            [{file, rename, 2}]
        ),
        ?assertEqual({ok, ExpectedRenames}, {Result, length(Renames)}),
        ?assertEqual({ok, <<"new">>}, file:read_file(Path)),
        ?assertEqual([Name], file_names(Dir))
    end).

windows_move_args_test() ->
    ?assertEqual(
        {ok, ["/D", "/C", "move", "/Y", "\\p\\a b\\t.tmp", "\\p\\a b\\x.bt"]},
        beamtalk_workspace_file:windows_move_args("/p/a b/t.tmp", "/p/a b/x.bt")
    ),
    [
        ?assertEqual(unsafe, beamtalk_workspace_file:windows_move_args(Tmp, Path))
     || Bad <- ["%PATH%", "a&b", "a^b", "a|b", "a<b", "a>b", "a!b", "a\"b", [16#E9]],
        {Tmp, Path} <- [{"t" ++ Bad, "x.bt"}, {"t", "x" ++ Bad ++ ".bt"}]
    ].

is_otp_swap_name_matches_shared_conformance_fixture_test() ->
    #{<<"swap">> := Swap, <<"not_swap">> := NotSwap} = beamtalk_test_corpus:load_json_fixture([
        "tests", "conformance", "otp_swap_name_conformance.json"
    ]),
    ?assert(length(Swap) > 0 andalso length(NotSwap) > 0),
    IsSwapName = fun(Name) ->
        beamtalk_workspace_file:is_otp_swap_name(binary_to_list(Name))
    end,
    [?assertEqual({Name, true}, {Name, IsSwapName(Name)}) || #{<<"name">> := Name} <- Swap],
    [?assertEqual({Name, false}, {Name, IsSwapName(Name)}) || Name <- NotSwap].

%% The name is OTP's own, so check it against a real rename. It can move a read-only
%% destination aside but not delete it, which leaves the file that a kill would leave.
otp_rename_uses_the_swap_name_test_() ->
    case os:type() of
        {win32, _} -> [fun otp_rename_uses_the_swap_name/0];
        _ -> []
    end.

otp_rename_uses_the_swap_name() ->
    with_dir(fun(Dir) ->
        New = filename:join(Dir, "new"),
        Old = filename:join(Dir, "old"),
        ok = file:write_file(New, "new"),
        ok = file:write_file(Old, "old"),
        ok = file:change_mode(Old, 8#400),
        ok = file:rename(New, Old),
        {ok, Names} = file:list_dir(Dir),
        [Swap] = Names -- ["old"],
        ok = file:change_mode(filename:join(Dir, Swap), 8#600),
        ?assert(beamtalk_workspace_file:is_otp_swap_name(Swap)),
        ["erl", Pid, _] = string:split(Swap, "-", all),
        ?assertEqual(list_to_integer(os:getpid()), list_to_integer(Pid, 16))
    end).

%% The handler sits in front of OTP's own SIGTERM handler, so it runs first.
sigterm_handler_runs_before_otp_handler_test() ->
    with_server(fun(_Dir) ->
        Handlers = gen_event:which_handlers(erl_signal_server),
        ?assertMatch([beamtalk_workspace_sigterm | _], Handlers),
        %% Installed once, however many times the server starts.
        ok = beamtalk_workspace_sigterm:install(),
        ?assertEqual(
            1,
            length([
                H
             || H <- gen_event:which_handlers(erl_signal_server), H =:= beamtalk_workspace_sigterm
            ])
        )
    end).

%% The uat case: a real SIGTERM to a node with a staged, uncommitted file.
%% Unix only: Windows has no SIGTERM to send.
sigterm_removes_staged_files_test_() ->
    case os:type() of
        {unix, _} -> {timeout, 90, fun sigterm_removes_staged_files/0};
        _ -> []
    end.

sigterm_removes_staged_files() ->
    Dir = beamtalk_test_fs:tmp_dir("bt5409_sigterm"),
    {ok, Peer, _Node} = peer:start(#{
        connection => standard_io,
        args => lists:append([["-pa", P] || P <- code:get_path()]),
        wait_boot => 60000
    }),
    Mon = erlang:monitor(process, Peer),
    try
        ok = peer:call(Peer, ?MODULE, start_detached_server, []),
        {ok, Tmp} = peer:call(
            Peer, beamtalk_workspace_staging, stage, [filename:join(Dir, "a.bt"), <<"half">>]
        ),
        ?assert(filelib:is_regular(Tmp)),
        OsPid = peer:call(Peer, os, getpid, []),
        _ = os:cmd("kill -TERM " ++ OsPid),
        receive
            {'DOWN', Mon, process, Peer, _} -> ok
        after 60000 -> error(peer_did_not_stop_on_sigterm)
        end,
        ?assertEqual([], leftovers(Dir))
    after
        erlang:demonitor(Mon, [flush]),
        %% The peer has normally exited already (the SIGTERM), so stop may fail.
        try
            peer:stop(Peer)
        catch
            _:_ -> ok
        end,
        beamtalk_test_fs:rm_rf(Dir)
    end.

%% BT-6282: the uat step "SIGTERM during an MCP flush ... never part of each".
%% Windows has no SIGTERM: the harness hard-kills (`TerminateProcess`), no
%% cleanup runs in the dying process, so `src/` is clean only if nothing was
%% ever put there. Each case stages a file in a peer node, kills the peer the
%% hard way, and looks at `src/`. Runs on every platform
%% (`-beamtalk_path_sensitive`, `just test-runtime-paths`).
hard_kill_mid_flush_leaves_no_temp_file_in_src_test_() ->
    {timeout, 120, fun() ->
        hard_kill_case(fun(_Root) -> ok end, ok),
        %% The staging directory is unusable: the old code staged in `src/` here.
        hard_kill_case(fun break_staging_dir/1, error),
        %% BT-6348: a target the project root's spelling cannot be matched to
        %% (the shape of a Windows path form the old membership test missed).
        hard_kill_case(fun(_Root) -> ok end, ok, unrelated)
    end}.

hard_kill_case(Prepare, Expect) ->
    hard_kill_case(Prepare, Expect, same).

hard_kill_case(Prepare, Expect, Layout) ->
    Root = beamtalk_test_fs:tmp_dir("bt6282_kill"),
    Src =
        case Layout of
            same -> filename:join(Root, "src");
            unrelated -> filename:join([Root, "other", "src"])
        end,
    %% `unrelated`: the project is a sibling of the directory the target is in.
    Project =
        case Layout of
            same -> Root;
            unrelated -> filename:join(Root, "proj")
        end,
    ok = filelib:ensure_path(Src),
    ok = filelib:ensure_path(filename:join(Project, "src")),
    Path = filename:join(Src, "big.bt"),
    ok = file:write_file(Path, <<"old">>),
    {ok, Peer, _Node} = peer:start(#{
        connection => standard_io,
        args => lists:append([["-pa", P] || P <- code:get_path()]),
        wait_boot => 60000
    }),
    Mon = erlang:monitor(process, Peer),
    try
        ok = peer:call(Peer, ?MODULE, start_detached_server, [Project]),
        Prepare(Project),
        %% Staged, not yet renamed: the moment a kill must survive.
        Staged = peer:call(Peer, beamtalk_workspace_staging, stage, [
            Path, binary:copy(<<"x">>, 65536)
        ]),
        ?assertEqual(Expect, element(1, Staged)),
        hard_kill(peer:call(Peer, os, getpid, [])),
        receive
            {'DOWN', Mon, process, Peer, _} -> ok
        after 60000 -> error(peer_did_not_die)
        end,
        ?assertEqual({ok, <<"old">>}, file:read_file(Path)),
        ?assertEqual(["big.bt"], file_names(Src))
    after
        erlang:demonitor(Mon, [flush]),
        try
            peer:stop(Peer)
        catch
            _:_ -> ok
        end,
        beamtalk_test_fs:rm_rf(Root)
    end.

%% BT-6379: a node is killed while it commits one file after another. Whatever
%% the moment, `src/` holds the one file, whole: the old text or a new one.
hard_kill_during_commits_leaves_one_whole_file_test_() ->
    {timeout, 120, fun() ->
        Root = beamtalk_test_fs:tmp_dir("bt6379_kill"),
        Src = filename:join(Root, "src"),
        ok = filelib:ensure_path(Src),
        Path = filename:join(Src, "big.bt"),
        ok = file:write_file(Path, commit_text(0)),
        {ok, Peer, _Node} = peer:start(#{
            connection => standard_io,
            args => lists:append([["-pa", P] || P <- code:get_path()]),
            wait_boot => 60000
        }),
        Mon = erlang:monitor(process, Peer),
        try
            ok = peer:call(Peer, ?MODULE, start_detached_server, [Root]),
            OsPid = peer:call(Peer, os, getpid, []),
            ok = peer:cast(Peer, ?MODULE, commit_forever, [Path, 1]),
            %% The first commit has landed, so the node is in the middle of them.
            ok = beamtalk_test_wait:until(fun() ->
                file:read_file(Path) =/= {ok, commit_text(0)}
            end),
            hard_kill(OsPid),
            receive
                {'DOWN', Mon, process, Peer, _} -> ok
            after 60000 -> error(peer_did_not_die)
            end,
            {ok, <<C, _/binary>> = Text} = file:read_file(Path),
            ?assertEqual(binary:copy(<<C>>, 65536), Text),
            ?assertEqual(["big.bt"], file_names(Src))
        after
            erlang:demonitor(Mon, [flush]),
            try
                peer:stop(Peer)
            catch
                _:_ -> ok
            end,
            beamtalk_test_fs:rm_rf(Root)
        end
    end}.

commit_text(N) ->
    binary:copy(<<($a + N rem 26)>>, 65536).

-doc "Run in the peer: commit over `Path` until the node dies.".
commit_forever(Path, N) ->
    {ok, Tmp} = beamtalk_workspace_staging:stage(Path, commit_text(N)),
    ok = beamtalk_workspace_staging:commit(Tmp, Path),
    commit_forever(Path, N + 1).

hard_kill(OsPid) ->
    case os:type() of
        {win32, _} -> os:cmd("taskkill /F /PID " ++ OsPid);
        _ -> os:cmd("kill -KILL " ++ OsPid)
    end.

%% Replace `_build/flush-staging` with a regular file.
break_staging_dir(Root) ->
    Staging = filename:join([Root, "_build", "flush-staging"]),
    ok = file:del_dir_r(Staging),
    ok = file:write_file(Staging, <<"not a directory">>).

%%% Helpers

-doc "Run in the peer: start the server outside the rpc caller's link.".
start_detached_server() ->
    start_detached_server(#{}).

start_detached_server(Root) when is_list(Root) ->
    start_detached_server(#{project_path => list_to_binary(Root)});
start_detached_server(Config) when is_map(Config) ->
    Parent = self(),
    _ = spawn(fun() ->
        {ok, _} = beamtalk_workspace_staging:start_link(Config),
        Parent ! started,
        receive
            stop -> ok
        end
    end),
    receive
        started -> ok
    after 10000 -> error(staging_server_start_timeout)
    end.

start_unlinked() ->
    {ok, Pid} = beamtalk_workspace_staging:start_link(),
    unlink(Pid),
    {ok, Pid}.

with_server(Fun) ->
    with_dir(fun(Dir) ->
        {ok, Pid} = start_unlinked(),
        try
            Fun(Dir)
        after
            beamtalk_test_proc:stop(Pid)
        end
    end).

%% A server for a project at a fresh `Root` with an empty `src/`.
with_project(Fun) ->
    with_dir(fun(Root) ->
        ok = filelib:ensure_path(filename:join(Root, "src")),
        {ok, Pid} = beamtalk_workspace_staging:start_link(#{project_path => list_to_binary(Root)}),
        unlink(Pid),
        try
            Fun(Root)
        after
            beamtalk_test_proc:stop(Pid)
        end
    end).

with_dir(Fun) ->
    Dir = beamtalk_test_fs:tmp_dir("bt5409"),
    try
        Fun(Dir)
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

file_names(Dir) ->
    {ok, Names} = file:list_dir(Dir),
    lists:sort(Names).

leftovers(Dir) ->
    [N || N <- file_names(Dir), string:find(N, ".bt-staging.") =/= nomatch].
