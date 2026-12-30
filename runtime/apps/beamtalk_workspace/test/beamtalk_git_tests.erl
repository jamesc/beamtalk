%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_tests).
-beamtalk_path_sensitive(true).

-moduledoc """
Unit tests for beamtalk_git porcelain/log parsing (ADR 0082).

These exercise the pure parsing seam (fixture porcelain → typed maps) without
spawning git. The fixtures mirror real `git status --porcelain=v2 -b -z` and
`git log --format=...` output, including paths with spaces and unicode, which
the `-z` NUL-delimited parsing must handle without whitespace splitting.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/file.hrl").

%%% ============================================================================
%%% Status classification (XY → {index, worktree})
%%% ============================================================================

classify_modified_worktree_test() ->
    ?assertEqual({unmodified, modified}, beamtalk_git:classify_xy(<<".M">>)).

classify_staged_modification_test() ->
    ?assertEqual({modified, unmodified}, beamtalk_git:classify_xy(<<"M.">>)).

classify_added_then_modified_test() ->
    ?assertEqual({added, modified}, beamtalk_git:classify_xy(<<"AM">>)).

classify_deleted_test() ->
    ?assertEqual({deleted, unmodified}, beamtalk_git:classify_xy(<<"D.">>)).

classify_unknown_char_is_unmodified_test() ->
    ?assertEqual({unmodified, unmodified}, beamtalk_git:classify_xy(<<"XY">>)).

classify_type_changed_worktree_test() ->
    ?assertEqual({unmodified, type_changed}, beamtalk_git:classify_xy(<<".T">>)).

classify_type_changed_index_test() ->
    ?assertEqual({type_changed, unmodified}, beamtalk_git:classify_xy(<<"T.">>)).

%%% ============================================================================
%%% Status parsing (git status --porcelain=v2 -b -z)
%%% ============================================================================

%% A clean repo on `main` with an upstream and no changed files.
status_clean_branch_test() ->
    Bin = nul_join([
        <<"# branch.oid abc123">>,
        <<"# branch.head main">>,
        <<"# branch.upstream origin/main">>,
        <<"# branch.ab +0 -0">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(<<"main">>, maps:get(branch, Status)),
    ?assertEqual(<<"origin/main">>, maps:get(upstream, Status)),
    ?assertEqual(0, maps:get(ahead, Status)),
    ?assertEqual(0, maps:get(behind, Status)),
    ?assertEqual([], maps:get(files, Status)).

%% Ahead/behind counts are parsed from `# branch.ab +A -B`.
status_ahead_behind_test() ->
    Bin = nul_join([
        <<"# branch.head feature">>,
        <<"# branch.ab +3 -2">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(3, maps:get(ahead, Status)),
    ?assertEqual(2, maps:get(behind, Status)).

%% Detached HEAD reports a nil branch rather than the literal "(detached)".
status_detached_head_test() ->
    Bin = nul_join([<<"# branch.head (detached)">>]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(nil, maps:get(branch, Status)).

%% A modified-in-worktree ordinary entry (`1 .M ... <path>`).
status_modified_file_test() ->
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"1 .M N... 100644 100644 100644 aaa bbb src/foo.bt">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<"src/foo.bt">>, index => unmodified, worktree => modified}],
        maps:get(files, Status)
    ).

%% A staged-and-then-modified entry classifies both columns (`1 AM`).
status_staged_and_modified_test() ->
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"1 AM N... 100644 100644 100644 aaa bbb src/new.bt">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<"src/new.bt">>, index => added, worktree => modified}],
        maps:get(files, Status)
    ).

%% Untracked entries (`? <path>`) are surfaced with worktree => untracked.
status_untracked_file_test() ->
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"? notes.txt">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<"notes.txt">>, index => unmodified, worktree => untracked}],
        maps:get(files, Status)
    ).

%% Paths with spaces survive because `-z` is NUL-delimited, not whitespace-split.
status_path_with_spaces_test() ->
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"1 .M N... 100644 100644 100644 aaa bbb my dir/has spaces.bt">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<"my dir/has spaces.bt">>, index => unmodified, worktree => modified}],
        maps:get(files, Status)
    ).

%% Unicode paths round-trip unchanged.
status_unicode_path_test() ->
    Path = <<"src/café.bt"/utf8>>,
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"1 .M N... 100644 100644 100644 aaa bbb ", Path/binary>>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => Path, index => unmodified, worktree => modified}],
        maps:get(files, Status)
    ).

%% A rename entry (`2 ...`) emits an extra NUL record for the original path,
%% which must be skipped so it is not mis-parsed as a separate entry. The new
%% path is kept verbatim.
status_rename_skips_orig_path_test() ->
    Bin = nul_join_with_orig(
        <<"# branch.head main">>,
        <<"2 R. N... 100644 100644 100644 aaa bbb R100 new/name.bt">>,
        <<"old/name.bt">>
    ),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<"new/name.bt">>, index => renamed, worktree => unmodified}],
        maps:get(files, Status)
    ).

%% A copy entry (`2 C...`) is classified `copied` and its orig-path record skipped.
status_copy_skips_orig_path_test() ->
    Bin = nul_join_with_orig(
        <<"# branch.head main">>,
        <<"2 C. N... 100644 100644 100644 aaa bbb C100 dup.bt">>,
        <<"orig.bt">>
    ),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<"dup.bt">>, index => copied, worktree => unmodified}],
        maps:get(files, Status)
    ).

%% An ordinary (`1`) entry whose path contains a literal tab must NOT be
%% truncated (regression: tab-splitting once corrupted the path, feeding the
%% wrong path to stage/revert/diff).
status_path_with_tab_test() ->
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"1 .M N... 100644 100644 100644 aaa bbb weird\tname.bt">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<"weird\tname.bt">>, index => unmodified, worktree => modified}],
        maps:get(files, Status)
    ).

%% A merge-conflict entry (`u UU ...`) must surface as an unmerged file, not be
%% silently dropped. The `u` layout has 9 metadata fields
%% before the path.
status_unmerged_conflict_test() ->
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"u UU N... 100644 100644 100644 100644 aaa bbb ccc conflict.bt">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<"conflict.bt">>, index => unmerged, worktree => unmerged}],
        maps:get(files, Status)
    ).

%% Mixed entries preserve source order (modified, then untracked).
status_preserves_order_test() ->
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"1 .M N... 100644 100644 100644 aaa bbb a.bt">>,
        <<"? z.bt">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    [F1, F2] = maps:get(files, Status),
    ?assertEqual(<<"a.bt">>, maps:get(path, F1)),
    ?assertEqual(<<"z.bt">>, maps:get(path, F2)).

%% Empty output (no header, no files) degrades to defaults, not a crash.
status_empty_test() ->
    Status = beamtalk_git:parse_status(<<>>),
    ?assertEqual(nil, maps:get(branch, Status)),
    ?assertEqual([], maps:get(files, Status)).

%% The `! <path>` clause maps ignored-file entries to worktree => ignored. This
%% is forward-looking/defensive parser coverage: `git_status/0` invokes
%% `git status --porcelain=v2 -b -z` *without* `--ignored`, so git never emits
%% `!` entries in production today. The test documents the parser contract for
%% when/if `--ignored` is added, not current `git_status/0` behaviour.
status_ignored_file_test() ->
    Bin = nul_join([<<"# branch.head main">>, <<"! .env">>]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(
        [#{path => <<".env">>, index => unmodified, worktree => ignored}],
        maps:get(files, Status)
    ).

%% A `# branch.ab` line that does not match `+A -B` degrades to {0, 0}.
status_malformed_ahead_behind_defaults_to_zero_test() ->
    Bin = nul_join([<<"# branch.head main">>, <<"# branch.ab malformed">>]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(0, maps:get(ahead, Status)),
    ?assertEqual(0, maps:get(behind, Status)).

%% Non-integer values in `+A -B` reach the to_int error:badarg arm and fall back
%% to 0, not a crash.
status_non_integer_ahead_behind_defaults_to_zero_test() ->
    Bin = nul_join([<<"# branch.head main">>, <<"# branch.ab +xyz -abc">>]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual(0, maps:get(ahead, Status)),
    ?assertEqual(0, maps:get(behind, Status)).

%% An entry whose prefix does not match any known type (`1`, `2`, `u`, `?`, `!`,
%% `#`) is silently dropped — `fold_status` matches on multi-byte prefixes (e.g.
%% `<<"1 ">>`), so `<<"X some-unknown-entry">>` falls through to the catch-all.
status_unknown_entry_is_dropped_test() ->
    Bin = nul_join([<<"# branch.head main">>, <<"X some-unknown-entry">>]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual([], maps:get(files, Status)).

%%% ============================================================================
%%% Log parsing (git log --format=%H<FS>%h<FS>%an<FS>%aI<FS>%s<RS>)
%%% ============================================================================

log_single_commit_test() ->
    Bin = log_record(
        <<"abc123def456">>,
        <<"abc123d">>,
        <<"Jane Dev">>,
        <<"2026-06-19T10:00:00+00:00">>,
        <<"feat: add git panel">>
    ),
    [Commit] = beamtalk_git:parse_log(Bin),
    ?assertEqual(<<"abc123def456">>, maps:get(sha, Commit)),
    ?assertEqual(<<"abc123d">>, maps:get(short_sha, Commit)),
    ?assertEqual(<<"feat: add git panel">>, maps:get(subject, Commit)),
    ?assertEqual(<<"Jane Dev">>, maps:get(author, Commit)),
    ?assertEqual(<<"2026-06-19T10:00:00+00:00">>, maps:get(ts, Commit)).

log_multiple_commits_in_order_test() ->
    Bin = <<
        (log_record(<<"sha1">>, <<"s1">>, <<"A">>, <<"t1">>, <<"first">>))/binary,
        (log_record(<<"sha2">>, <<"s2">>, <<"B">>, <<"t2">>, <<"second">>))/binary
    >>,
    Commits = beamtalk_git:parse_log(Bin),
    ?assertEqual(2, length(Commits)),
    ?assertEqual([<<"first">>, <<"second">>], [maps:get(subject, C) || C <- Commits]).

%% A subject containing the field separator's neighbours (spaces, colons) parses
%% intact because fields are delimited by US, not whitespace.
log_subject_with_punctuation_test() ->
    Bin = log_record(
        <<"sha">>, <<"s">>, <<"Dev">>, <<"t">>, <<"fix: handle a, b; c (edge: case)">>
    ),
    [Commit] = beamtalk_git:parse_log(Bin),
    ?assertEqual(<<"fix: handle a, b; c (edge: case)">>, maps:get(subject, Commit)).

%% A subject containing the field-separator byte (US, 0x1F) must not drop the
%% commit: because subject is the last field, trailing parts rejoin into it.
log_subject_with_field_separator_test() ->
    FS = 16#1f,
    Subject = <<"weird", FS, "subject">>,
    Bin = log_record(<<"sha">>, <<"s">>, <<"Dev">>, <<"t">>, Subject),
    [Commit] = beamtalk_git:parse_log(Bin),
    ?assertEqual(Subject, maps:get(subject, Commit)),
    ?assertEqual(<<"sha">>, maps:get(sha, Commit)).

log_empty_test() ->
    ?assertEqual([], beamtalk_git:parse_log(<<>>)).

%% A record with only 4 fields (missing subject) does not match the 5-field
%% pattern and is silently dropped rather than crashing.
log_too_few_fields_is_dropped_test() ->
    FS = 16#1f,
    RS = 16#1e,
    Bin = <<"sha", FS, "short", FS, "Author", FS, "ts", RS>>,
    ?assertEqual([], beamtalk_git:parse_log(Bin)).

%%% ============================================================================
%%% Argument validation
%%% ============================================================================

git_commit_rejects_empty_message_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_commit(<<>>)).

%% A whitespace-only message must not slip past the guard into `git commit`.
git_commit_rejects_whitespace_only_message_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_commit(<<"   ">>)).

git_commit_rejects_non_binary_message_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_commit(42)).

git_diff_rejects_non_binary_path_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_diff(42)).

git_stage_rejects_non_binary_path_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_stage(42)).

git_unstage_rejects_non_binary_path_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_unstage(42)).

git_revert_file_rejects_non_binary_path_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_revert_file(42)).

git_log_rejects_zero_count_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_log(0)).

git_log_rejects_negative_count_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_log(-1)).

git_log_rejects_non_integer_test() ->
    ?assertMatch({error, _}, beamtalk_git:git_log(<<"3">>)).

%%% ============================================================================
%%% classify_xy catch-all — non-2-byte binaries
%%%
%%% The `<<X, Y>>` binary pattern matches exactly 2 bytes. Empty, 1-byte, and
%%% 3+-byte binaries all fall through to `classify_xy(_)` which returns
%%% `{unmodified, unmodified}`.
%%% ============================================================================

classify_xy_empty_binary_is_unmodified_test() ->
    ?assertEqual({unmodified, unmodified}, beamtalk_git:classify_xy(<<>>)).

classify_xy_one_byte_binary_is_unmodified_test() ->
    ?assertEqual({unmodified, unmodified}, beamtalk_git:classify_xy(<<"M">>)).

classify_xy_three_byte_binary_is_unmodified_test() ->
    ?assertEqual({unmodified, unmodified}, beamtalk_git:classify_xy(<<"MMA">>)).

%%% ============================================================================
%%% Status parsing — malformed ordinary entries (silently dropped)
%%%
%%% Exercises `add_ordinary`'s error arm, `parse_ordinary`'s two error arms,
%%% and `drop_fields`'s `_ -> error` arm. In all cases the entry is silently
%%% dropped and does not crash the parser.
%%% ============================================================================

%% An entry whose body after XY has only one space-separated field — fewer than
%% the 6 required by `1`-type entries — causes `drop_fields` to run out of
%% spaces and return `error`, which propagates up to `add_ordinary` as a drop.
status_ordinary_entry_too_few_fields_is_dropped_test() ->
    %% Body after "1 " = ".M only-one-field". binary:split produces [".M",
    %% "only-one-field"]; drop_fields("only-one-field", 6) fails immediately
    %% because there are no spaces left.
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"1 .M only-one-field">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual([], maps:get(files, Status)).

%% An entry whose body (after the "1 " prefix) contains no space at all fails
%% the `[XY, RestFields]` pattern in `parse_ordinary` and takes the `_ -> error`
%% clause; the entry is silently dropped rather than crashing.
status_ordinary_entry_no_space_body_is_dropped_test() ->
    %% binary:split("nospace", " ") = ["nospace"] — one element, not two — so
    %% parse_ordinary returns error via the catch-all `_` arm.
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"1 nospace">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertEqual([], maps:get(files, Status)).

%% A rename entry (`2 R.`) that is the *last* NUL-delimited record in the output
%% (no following orig-path record) exercises the `[] -> []` defensive clause in
%% fold_status and still surfaces the renamed file entry correctly.
status_rename_entry_at_end_of_list_test() ->
    %% After split_nul, Rest = [] when fold_status processes the rename entry.
    %% The `[] -> []` arm fires (Rest1 = []), then add_ordinary is called with
    %% the full-enough entry and produces the renamed-file map.
    Bin = nul_join([
        <<"# branch.head main">>,
        <<"2 R. N... 100644 100644 100644 aaa bbb R100 renamed.bt">>
    ]),
    Status = beamtalk_git:parse_status(Bin),
    ?assertMatch([#{path := <<"renamed.bt">>, index := renamed}], maps:get(files, Status)).

%%% ============================================================================
%%% finish/4 and with_stderr/2 paths via real git subprocess (run_git_in)
%%%
%%% These exercise the branches of `finish/4` and `with_stderr/2` that are
%%% unreachable through the happy-path integration tests: specifically the
%%% `is_not_a_repo=false` non-zero exit arm and both `with_stderr` branches.
%%% ============================================================================

%% `git log` on a repo with no commits exits non-zero with a "does not have any
%% commits yet" message — not "not a git repository" — so `finish/4` takes the
%% `is_not_a_repo=false` branch and returns `{ok, Msg, Code}` via `with_stderr`
%% (the non-empty stderr arm). Msg is non-empty because it carries git's message.
run_git_in_nonzero_non_repo_error_returns_ok_tuple_test() ->
    Top = make_temp_repo(),
    try
        Result = beamtalk_git:run_git_in(
            git_log,
            [<<"log">>, <<"-n">>, <<"1">>],
            list_to_binary(Top)
        ),
        ?assertMatch({ok, _, _}, Result),
        {ok, Msg, Code} = Result,
        ?assert(Code =/= 0),
        ?assertNotEqual(<<>>, Msg)
    after
        beamtalk_test_fs:rm_rf(Top)
    end.

%% `git diff --exit-code` exits with code 1 when files differ and writes the
%% diff to stdout with no stderr. `finish/4` calls `with_stderr(Stdout, <<>>)`,
%% hitting the `<<>> -> Base` branch (empty Extra returns Base unchanged). The
%% returned Msg is the unmodified diff and names the changed file.
run_git_in_diff_exit_code_empty_stderr_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        Result = beamtalk_git:run_git_in(
            git_diff,
            [<<"diff">>, <<"--exit-code">>, <<"--">>, RelFile],
            Top
        ),
        ?assertMatch({ok, _, 1}, Result),
        {ok, Msg, 1} = Result,
        ?assertNotEqual(<<>>, Msg),
        ?assertNotEqual(nomatch, binary:match(Msg, RelFile))
    end).

%%% ============================================================================
%%% Work bounded at the source (BT-5728)
%%% ============================================================================

%% Output past `max_bytes` is cut there: git is stopped, never read to the end.
run_git_in_cuts_output_at_max_bytes_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        Big = binary:copy(<<"line of changed text\n">>, 100000),
        ok = file:write_file(filename:join(Top, RelFile), Big),
        Limits = #{deadline => erlang:monotonic_time(millisecond) + 20000, max_bytes => 1000},
        Result = beamtalk_git:run_git_in(git_diff, [<<"diff">>, <<"--">>, RelFile], Top, Limits),
        ?assertMatch({truncated, _}, Result),
        {truncated, Cut} = Result,
        ?assertEqual(1000, byte_size(Cut)),
        %% Under the cap the call is whole.
        Whole = beamtalk_git:run_git_in(
            git_diff, [<<"diff">>, <<"--">>, RelFile], Top, Limits#{max_bytes => 10000000}
        ),
        ?assertMatch({ok, _, 0}, Whole),
        %% `overflow => drop` (mutating ops) keeps the first bytes and lets git
        %% run to its exit.
        Dropped = beamtalk_git:run_git_in(
            git_diff, [<<"diff">>, <<"--">>, RelFile], Top, Limits#{overflow => drop}
        ),
        ?assertMatch({ok, _, 0}, Dropped),
        {ok, Kept, 0} = Dropped,
        ?assertEqual(1000, byte_size(Kept))
    end).

%% A child that never stops printing is killed at the cap rather than buffered
%% until the deadline. (An alias starting with `!` runs a shell command.)
run_git_in_kills_endless_output_test_() ->
    case os:type() of
        {unix, _} ->
            {timeout, 30, fun() ->
                with_repo_root_project(fun(Top, _RelFile) ->
                    Start = erlang:monotonic_time(millisecond),
                    Limits = #{deadline => Start + 20000, max_bytes => 65536},
                    Result = beamtalk_git:run_git_in(
                        git_log, [<<"-c">>, <<"alias.flood=!yes">>, <<"flood">>], Top, Limits
                    ),
                    ?assertMatch({truncated, _}, Result),
                    {truncated, Cut} = Result,
                    ?assertEqual(65536, byte_size(Cut)),
                    ?assert(erlang:monotonic_time(millisecond) - Start < 10000)
                end)
            end};
        _ ->
            []
    end.

%% BT-5814: the timeout warning logs how long the call waited in all. Each
%% packet starts a new receive, so the time left at the last one (the old
%% `waited_ms`) says a child that prints after 1 s and then hangs waited ~1 s
%% of a 2 s deadline.
run_git_in_timeout_logs_the_elapsed_time_test_() ->
    case os:type() of
        {unix, _} ->
            {timeout, 30, fun() ->
                with_repo_root_project(fun(Top, _RelFile) ->
                    beamtalk_test_log:with_capture(warning, fun() ->
                        Start = erlang:monotonic_time(millisecond),
                        Limits = #{deadline => Start + 2000, max_bytes => 65536},
                        ?assertMatch(
                            {error, #beamtalk_error{kind = timeout}},
                            beamtalk_git:run_git_in(
                                git_log,
                                [
                                    <<"-c">>,
                                    <<"alias.stall=!sleep 1; echo hi; sleep 5">>,
                                    <<"stall">>
                                ],
                                Top,
                                Limits
                            )
                        ),
                        {ok, #{meta := Meta}} = beamtalk_test_log:await(
                            fun(#{meta := M}) -> maps:get(selector, M, undefined) =:= git_log end,
                            5000
                        ),
                        ?assertNot(maps:is_key(waited_ms, Meta)),
                        %% The old value was ~1000 ms (the time left after
                        %% the packet at 1 s); spawning git comes before the
                        %% wait starts, so the bound leaves room for it.
                        ?assert(maps:get(elapsed_ms, Meta) > 1500)
                    end)
                end)
            end};
        _ ->
            []
    end.

%% BT-5814: a path asked about on its own (the status listing was cut) is
%% reported as the uncut listing would report it. In `normal` mode git lists
%% an untracked directory as one `dir/` entry, so a file inside it is not
%% reported, although a pathspec naming the file makes git list it.
reported_alone_matches_the_listing_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        Write = fun(Rel) ->
            Abs = filename:join(Top, Rel),
            ok = filelib:ensure_dir(Abs),
            ok = file:write_file(Abs, <<"new\n">>)
        end,
        lists:foreach(
            Write, ["newdir/inner.bt", "outer/nested/deep.bt", "src/sibling.bt", "top.bt"]
        ),
        %% A user's own untracked mode does not change what is reported.
        git_in(binary_to_list(Top), ["config", "status.showUntrackedFiles", "all"]),
        Project = #{
            dir => Top, prefix => <<>>, deadline => erlang:monotonic_time(millisecond) + 20000
        },
        Alone = fun(Path, Mode) -> beamtalk_git:reported_alone(git_diff, Project, Path, Mode) end,
        %% The listing itself, for comparison: `dir/`, not the file.
        {ok, Status, 0} = beamtalk_git:run_git_in(
            git_status,
            [<<"status">>, <<"--porcelain=v2">>, <<"-z">>, <<"--untracked-files=normal">>],
            Top
        ),
        ?assertNotEqual(nomatch, binary:match(Status, <<"? newdir/", 0>>)),
        ?assertEqual(nomatch, binary:match(Status, <<"newdir/inner.bt">>)),
        ?assertEqual({ok, false}, Alone(<<"newdir/inner.bt">>, normal)),
        %% The directory entry itself, as the listing prints it, is reported;
        %% a directory inside an untracked one is not.
        ?assertEqual({ok, true}, Alone(<<"newdir/">>, normal)),
        ?assertEqual({ok, false}, Alone(<<"outer/nested/">>, normal)),
        ?assertEqual({ok, false}, Alone(<<"outer/nested/deep.bt">>, normal)),
        %% Under `--untracked-files=all` the listing names the file.
        ?assertEqual({ok, true}, Alone(<<"newdir/inner.bt">>, all)),
        %% Listed on their own: a changed tracked file, an untracked file in a
        %% directory that holds a tracked file, and one at the project root.
        ?assertEqual({ok, true}, Alone(RelFile, normal)),
        ?assertEqual({ok, true}, Alone(<<"src/sibling.bt">>, normal)),
        ?assertEqual({ok, true}, Alone(<<"top.bt">>, normal)),
        ?assertEqual({ok, false}, Alone(<<"missing.bt">>, normal))
    end).

%% A call past its deadline fails at once; git is not started.
run_git_in_past_deadline_is_timeout_test() ->
    with_repo_root_project(fun(Top, _RelFile) ->
        Limits = #{deadline => erlang:monotonic_time(millisecond), max_bytes => 1000},
        ?assertMatch(
            {error, #beamtalk_error{kind = timeout}},
            beamtalk_git:run_git_in(git_status, [<<"status">>], Top, Limits)
        )
    end).

%% Both diff sides share the operation's one deadline: once it has passed, the
%% diff fails rather than giving each side a fresh 30 s.
diff_shares_the_operation_deadline_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        Spent = #{dir => Top, prefix => <<>>, deadline => erlang:monotonic_time(millisecond)},
        ?assertMatch(
            {error, #beamtalk_error{kind = timeout}}, beamtalk_git:diff(Spent, RelFile)
        ),
        Fresh = Spent#{deadline => erlang:monotonic_time(millisecond) + 20000},
        ?assertMatch({ok, #{truncated := false}}, beamtalk_git:diff(Fresh, RelFile))
    end).

%% A mutating command gets extra time past the operation's read deadline, so a
%% commit hook that runs past it is not killed mid-run (which can leave
%% `.git/index.lock` behind), and the op stays bounded: past the extra time it
%% fails with a timeout.
mutate_gets_extra_time_past_the_read_deadline_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        ok = file:write_file(filename:join(Top, RelFile), <<"changed\n">>),
        Now = erlang:monotonic_time(millisecond),
        Stage = [<<"add">>, <<"--">>, RelFile],
        ?assertEqual(
            {ok, nil},
            beamtalk_git:mutate(git_stage, Stage, <<"stage failed">>, #{
                dir => Top, prefix => <<>>, deadline => Now
            })
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = timeout}},
            beamtalk_git:mutate(git_stage, Stage, <<"stage failed">>, #{
                dir => Top, prefix => <<>>, deadline => Now - 25000
            })
        )
    end).

%% A diff side past 1 MiB is cut at 1 MiB and reported.
diff_cuts_a_side_at_one_mib_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        Big = binary:copy(<<"line of changed text\n">>, 100000),
        ok = file:write_file(filename:join(Top, RelFile), Big),
        Project = #{
            dir => Top, prefix => <<>>, deadline => erlang:monotonic_time(millisecond) + 20000
        },
        {ok, #{worktree := Worktree, staged := Staged, truncated := true}} =
            beamtalk_git:diff(Project, RelFile),
        ?assertEqual(1048576, byte_size(Worktree)),
        ?assertEqual(<<>>, Staged)
    end).

%% A status output cut mid-record keeps only its whole records.
whole_records_drops_a_cut_record_test() ->
    ?assertEqual(<<"a", 0, "b", 0>>, beamtalk_git:whole_records(<<"a", 0, "b", 0, "c">>)),
    ?assertEqual(<<"a", 0>>, beamtalk_git:whole_records(<<"a", 0>>)),
    ?assertEqual(<<>>, beamtalk_git:whole_records(<<"abc">>)).

%%% ============================================================================
%%% exit_error/3 reachable via full stack (workspace_meta + empty repo)
%%%
%%% `exit_error/3` is only reached when a git subprocess exits non-zero with a
%%% non-"not a git repository" message. `git_log/1` on a no-commits repo is the
%%% cleanest way to trigger this through the full run_git/2 → git_log/1 stack.
%%% ============================================================================

%% git_log/1 on a workspace whose project points at a repo with no commits:
%% git exits non-zero, `finish/4` returns `{ok, Msg, Code}`, and git_log/1's
%% `{ok, Stdout, Code}` arm calls `exit_error/3` to produce a structured error.
git_log_on_empty_repo_returns_structured_error_test() ->
    Top = make_temp_repo(),
    try
        with_workspace_meta(list_to_binary(Top), <<"git_log_empty_test">>, fun() ->
            ?assertMatch({error, _}, beamtalk_git:git_log(1))
        end)
    after
        beamtalk_test_fs:rm_rf(Top)
    end.

%%% ============================================================================
%%% Project scope: a project in a subdirectory of a larger repository (BT-5727)
%%%
%%% These drive the public API through the workspace_meta gen_server against a
%%% throwaway repo whose project root is `sub/proj`, beside an `other/` tree
%%% outside the project. Every op must see and touch the project only, with
%%% paths relative to the project root.
%%% ============================================================================

%% `git rev-parse --show-prefix` names the project's path below the toplevel,
%% spelled the way git prints status paths; at the root it is empty.
repo_prefix_from_subdir_test() ->
    with_subdir_repo(fun(_Top, ProjectDir, _RelFile) ->
        ?assertEqual({ok, <<"sub/proj/">>}, beamtalk_git:repo_prefix(git_status, ProjectDir))
    end).

repo_prefix_at_root_is_empty_test() ->
    with_repo_root_project(fun(Top, _RelFile) ->
        ?assertEqual({ok, <<>>}, beamtalk_git:repo_prefix(git_status, Top))
    end).

project_relative_test_() ->
    [
        ?_assertEqual({ok, <<"a.bt">>}, beamtalk_git:project_relative(<<>>, <<"a.bt">>)),
        ?_assertEqual(
            {ok, <<"src/a.bt">>}, beamtalk_git:project_relative(<<"p/">>, <<"p/src/a.bt">>)
        ),
        %% A sibling sharing a string prefix is outside.
        ?_assertEqual(error, beamtalk_git:project_relative(<<"p/">>, <<"p2/a.bt">>)),
        ?_assertEqual(error, beamtalk_git:project_relative(<<"p/">>, <<"other/a.bt">>)),
        %% The project directory itself names no file in it.
        ?_assertEqual(error, beamtalk_git:project_relative(<<"p/">>, <<"p/">>))
    ].

%% Status lists only the project's changes, relative to the project root; the
%% modified and untracked files outside it are not reported.
status_in_subdir_project_reports_project_paths_only_test() ->
    with_subdir_project(fun(_Top, _ProjectDir) ->
        {ok, Status} = beamtalk_git:git_status(),
        ?assertEqual(
            [<<"src/counter.bt">>, <<"src/fresh.bt">>],
            lists:sort([maps:get(path, F) || F <- maps:get(files, Status)])
        )
    end).

%% Diff, stage, unstage and revert all take the project-relative path status
%% reports, and act on that file.
diff_stage_revert_in_subdir_project_test() ->
    with_subdir_project(fun(Top, _ProjectDir) ->
        {ok, Diff} = beamtalk_git:git_diff(<<"src/counter.bt">>),
        ?assertNotEqual(nomatch, binary:match(maps:get(worktree, Diff), <<"counter.bt">>)),
        ?assertEqual({ok, nil}, beamtalk_git:git_stage(<<"src/counter.bt">>)),
        ?assertEqual({ok, nil}, beamtalk_git:git_unstage(<<"src/counter.bt">>)),
        ?assertEqual({ok, nil}, beamtalk_git:git_revert_file(<<"src/counter.bt">>)),
        ?assertEqual(
            {ok, <<"original\n">>},
            file:read_file(filename:join(Top, "sub/proj/src/counter.bt"))
        ),
        %% The file outside the project was not touched.
        ?assertEqual(
            {ok, <<"modified\n">>},
            file:read_file(filename:join(Top, "other/outside.bt"))
        )
    end).

%% A revert writes the file as git checks it out, under the repository's own
%% line-ending policy: with core.autocrlf=true (Git for Windows' default) a file
%% committed with LF comes back with CRLF, on every platform (BT-5746).
revert_follows_the_repos_line_ending_policy_test() ->
    with_subdir_project(fun(Top, _ProjectDir) ->
        git_in(binary_to_list(Top), ["config", "core.autocrlf", "true"]),
        ?assertEqual({ok, nil}, beamtalk_git:git_revert_file(<<"src/counter.bt">>)),
        ?assertEqual(
            {ok, <<"original\r\n">>},
            file:read_file(filename:join(Top, "sub/proj/src/counter.bt"))
        ),
        ?assertEqual({ok, [<<"other/outside.bt">>]}, changed_paths(Top))
    end).

%% The repository-relative spelling of a project file, and any file outside the
%% project, are not paths status reports: diff and revert refuse them.
diff_and_revert_refuse_paths_status_does_not_report_test() ->
    with_subdir_project(fun(Top, _ProjectDir) ->
        [
            ?assertMatch(
                {error, #beamtalk_error{kind = invalid_argument}}, Fun(Path)
            )
         || Fun <- [fun beamtalk_git:git_diff/1, fun beamtalk_git:git_revert_file/1],
            Path <- [<<"sub/proj/src/counter.bt">>, <<"src/unchanged.bt">>]
        ],
        ?assertEqual(
            {ok, <<"modified\n">>},
            file:read_file(filename:join(Top, "sub/proj/src/counter.bt"))
        ),
        %% The refusal says why, in the message (not only the generic text).
        {error, #beamtalk_error{message = Message}} = beamtalk_git:git_diff(<<"src/unchanged.bt">>),
        ?assertNotEqual(
            nomatch,
            binary:match(iolist_to_binary(io_lib:format("~p", [Message])), <<"git-status">>)
        )
    end).

%% A symlink inside the project that points outside it cannot carry a path out:
%% every path op refuses it before git runs, and nothing outside is staged.
symlink_out_of_project_is_refused_test() ->
    with_subdir_project(fun(Top, ProjectDir) ->
        case file:make_symlink(filename:join(Top, "other"), filename:join(ProjectDir, "escape")) of
            ok ->
                Path = <<"escape/outside.bt">>,
                [
                    ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, Fun(Path))
                 || Fun <- [
                        fun beamtalk_git:git_diff/1,
                        fun beamtalk_git:git_stage/1,
                        fun beamtalk_git:git_unstage/1,
                        fun beamtalk_git:git_revert_file/1
                    ]
                ],
                ?assertEqual({ok, []}, staged_paths(Top));
            {error, _} ->
                %% No symlink privilege (Windows without developer mode).
                ok
        end
    end).

%% A tracked symlink in the project is the project's entry even when its target
%% lies outside: git stores the link, never follows it, so it can be diffed,
%% staged and reverted, and nothing outside is touched. A link in a parent
%% directory still cannot carry a path out (`symlink_out_of_project_is_refused_test`).
tracked_symlink_to_outside_target_is_the_projects_entry_test() ->
    case symlink_probe() of
        symlinks_supported ->
            with_tracked_symlink(true, fun(_Top, Link) ->
                ?assertMatch({ok, #file_info{type = symlink}}, file:read_link_info(Link)),
                case os:type() of
                    {win32, _} ->
                        %% Windows' read_link/1 answers the resolved target,
                        %% never the stored text; git's clean status (checked
                        %% by with_tracked_symlink/2) says the text is HEAD's.
                        ok;
                    _ ->
                        ?assertEqual({ok, "../../libs/a"}, file:read_link(Link))
                end
            end);
        symlinks_unsupported ->
            %% No symlink privilege (Windows without developer mode): git
            %% cannot write a link here, and Git for Windows runs with
            %% core.symlinks=false, so the entry is the plain file holding
            %% the link text.
            with_tracked_symlink(false, fun plain_file_link_entry/2)
    end.

%% With `core.symlinks=false` (Git for Windows' default) git keeps the entry a
%% link in the index and writes it as a plain file holding the link text. It is
%% still the project's entry, and a revert restores HEAD's text.
tracked_symlink_as_plain_file_is_the_projects_entry_test() ->
    with_tracked_symlink(false, fun plain_file_link_entry/2).

plain_file_link_entry(_Top, Link) ->
    ?assertMatch({ok, #file_info{type = regular}}, file:read_link_info(Link)),
    ?assertEqual({ok, <<"../../libs/a">>}, file:read_file(Link)).

%% Commit `sub/proj/vendor` as a link to `../../libs/a`, point the working-tree
%% entry at `../../libs/b`, run diff, stage, unstage and revert on it from the
%% project `sub/proj`, check git reports it clean and `libs/` untouched, then
%% run Check(Top, Link). Git writes both links itself, so their text is the
%% same on every platform (`file:make_symlink/2` on Windows resolves a relative
%% target against the cwd, BT-5746).
with_tracked_symlink(Symlinks, Check) ->
    Top = make_temp_repo(),
    try
        git_in(Top, ["config", "core.symlinks", atom_to_list(Symlinks)]),
        ProjectDir = filename:join(Top, "sub/proj"),
        ok = filelib:ensure_path(ProjectDir),
        ok = filelib:ensure_path(filename:join(Top, "libs/a")),
        ok = filelib:ensure_path(filename:join(Top, "libs/b")),
        checkout_link(Top, "sub/proj/vendor", "../../libs/a"),
        commit(Top),
        checkout_link(Top, "sub/proj/vendor", "../../libs/b"),
        git_in(Top, ["reset", "-q", "--", "sub/proj/vendor"]),
        ?assertEqual({ok, [<<"sub/proj/vendor">>]}, changed_paths(list_to_binary(Top))),
        with_workspace_meta(list_to_binary(ProjectDir), <<"git_symlink_entry">>, fun() ->
            ?assertMatch(
                {ok, #{worktree := <<_, _/binary>>}}, beamtalk_git:git_diff(<<"vendor">>)
            ),
            ?assertEqual({ok, nil}, beamtalk_git:git_stage(<<"vendor">>)),
            ?assertEqual({ok, nil}, beamtalk_git:git_unstage(<<"vendor">>)),
            ?assertEqual({ok, nil}, beamtalk_git:git_revert_file(<<"vendor">>))
        end),
        ?assertEqual({ok, []}, changed_paths(list_to_binary(Top))),
        ?assertEqual({ok, []}, staged_paths(list_to_binary(Top))),
        ?assertEqual({ok, []}, file:list_dir(filename:join(Top, "libs/a"))),
        ?assertEqual({ok, []}, file:list_dir(filename:join(Top, "libs/b"))),
        Check(Top, filename:join(ProjectDir, "vendor"))
    after
        beamtalk_test_fs:rm_rf(Top)
    end.

%% Put a symlink to Target at Rel in the index and have git write it to the
%% working tree (setup-side; a plain file holding Target under core.symlinks=false).
checkout_link(Top, Rel, Target) ->
    TextFile = filename:join(make_temp_dir(), "link"),
    ok = file:write_file(TextFile, Target),
    {ok, Sha, 0} = beamtalk_git:run_git_in(
        git_status,
        [<<"hash-object">>, <<"-w">>, <<"--no-filters">>, list_to_binary(TextFile)],
        list_to_binary(Top)
    ),
    beamtalk_test_fs:rm_rf(filename:dirname(TextFile)),
    CacheInfo = "120000," ++ string:trim(binary_to_list(Sha)) ++ "," ++ Rel,
    git_in(Top, ["update-index", "--add", "--cacheinfo", CacheInfo]),
    git_in(Top, ["checkout-index", "-f", "--", Rel]).

%% `symlinks_unsupported` when this platform cannot create a symlink.
symlink_probe() ->
    Dir = make_temp_dir(),
    try
        case file:make_symlink(Dir, filename:join(Dir, "probe-link")) of
            ok -> symlinks_supported;
            {error, _} -> symlinks_unsupported
        end
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%% A user's `diff.relative=true` must not hide what is staged outside the
%% project, nor make the project's own files look outside.
commit_scope_ignores_diff_relative_config_test() ->
    with_subdir_project(fun(Top, _ProjectDir) ->
        git_in(binary_to_list(Top), ["config", "diff.relative", "true"]),
        git_in(binary_to_list(Top), ["add", "other/outside.bt"]),
        ?assertEqual({ok, nil}, beamtalk_git:git_stage(<<"src/counter.bt">>)),
        ?assertMatch(
            {error, #beamtalk_error{
                kind = invalid_argument, details = #{paths := [<<"other/outside.bt">>]}
            }},
            beamtalk_git:git_commit(<<"project change">>)
        ),
        git_in(binary_to_list(Top), ["restore", "--staged", "other/outside.bt"]),
        ?assertEqual({ok, nil}, beamtalk_git:git_commit(<<"project change">>))
    end).

%% A staged outside path that is not UTF-8 still gives a refusal whose text is
%% valid UTF-8 (the message is a String).
commit_refusal_text_is_utf8_for_a_non_utf8_path_test() ->
    with_subdir_project(fun(Top, _ProjectDir) ->
        Name = <<"other/bad", 16#ff, ".bt">>,
        case file:write_file(filename:join(binary_to_list(Top), Name), <<"x\n">>) of
            ok ->
                git_in(binary_to_list(Top), ["add", "--", binary_to_list(Name)]),
                {error, #beamtalk_error{message = {beamtalk_string, Text}}} =
                    beamtalk_git:git_commit(<<"project change">>),
                ?assert(is_binary(unicode:characters_to_binary(Text)));
            {error, _} ->
                %% A file system that refuses the name (Windows, macOS).
                ok
        end
    end).

%% A commit from the workspace never carries a file outside the project: while
%% one is staged it is refused, and once only project files are staged it runs.
commit_refuses_changes_staged_outside_project_test() ->
    with_subdir_project(fun(Top, _ProjectDir) ->
        git_in(binary_to_list(Top), ["add", "other/outside.bt"]),
        ?assertEqual({ok, nil}, beamtalk_git:git_stage(<<"src/counter.bt">>)),
        {error, #beamtalk_error{kind = invalid_argument, message = Message}} =
            beamtalk_git:git_commit(<<"project change">>),
        ?assertNotEqual(
            nomatch,
            binary:match(iolist_to_binary(io_lib:format("~p", [Message])), <<"other/outside.bt">>)
        ),
        git_in(binary_to_list(Top), ["restore", "--staged", "other/outside.bt"]),
        ?assertEqual({ok, nil}, beamtalk_git:git_commit(<<"project change">>)),
        ?assertEqual({ok, [<<"other/outside.bt">>]}, changed_paths(Top))
    end).

%% The log lists the commits that touched the project, not the repository's.
log_in_subdir_project_lists_project_commits_only_test() ->
    with_subdir_project(fun(Top, _ProjectDir) ->
        git_in(binary_to_list(Top), ["add", "other/outside.bt"]),
        git_in(binary_to_list(Top), ["commit", "-q", "-m", "outside only"]),
        {ok, Commits} = beamtalk_git:git_log(10),
        ?assertEqual([<<"init">>], [maps:get(subject, C) || C <- Commits])
    end).

%% A project directory that git does not track yet is listed file by file, not
%% as the one directory entry that names no file inside it.
status_of_untracked_project_lists_its_files_test() ->
    Top = make_temp_repo(),
    try
        ok = file:write_file(filename:join(Top, "seed.txt"), <<"x\n">>),
        git_in(Top, ["add", "-A"]),
        commit(Top),
        ProjectDir = filename:join(Top, "newproj"),
        ok = filelib:ensure_dir(filename:join(ProjectDir, "src/a.bt")),
        ok = file:write_file(filename:join(ProjectDir, "src/a.bt"), <<"a\n">>),
        with_workspace_meta(list_to_binary(ProjectDir), <<"git_untracked_proj">>, fun() ->
            {ok, Status} = beamtalk_git:git_status(),
            ?assertEqual([<<"src/a.bt">>], [maps:get(path, F) || F <- maps:get(files, Status)])
        end)
    after
        beamtalk_test_fs:rm_rf(Top)
    end.

repo_prefix_outside_repo_errors_test() ->
    Dir = make_temp_dir(),
    try
        ?assertMatch(
            {error, _},
            beamtalk_git:repo_prefix(git_status, list_to_binary(Dir))
        )
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%%% ============================================================================
%%% Project prefix caching through beamtalk_workspace_meta
%%% ============================================================================

%% A git op resolves the project's prefix once and caches it per project path;
%% a second op reuses it and behaves the same.
git_status_populates_prefix_cache_test() ->
    with_subdir_repo(fun(_Top, ProjectDir, _RelFile) ->
        with_workspace_meta(ProjectDir, <<"git_cache_test">>, fun() ->
            {ok, Root} = beamtalk_repl_paths:project_root(),
            ?assertEqual(miss, beamtalk_workspace_meta:get_git_prefix(Root)),
            {ok, Status1} = beamtalk_git:git_status(),
            ?assertEqual(
                [<<"src/counter.bt">>], [maps:get(path, F) || F <- maps:get(files, Status1)]
            ),
            %% Barrier: a synchronous call flushes the set_git_prefix cast.
            {ok, _} = beamtalk_workspace_meta:get_metadata(),
            ?assertEqual({ok, <<"sub/proj/">>}, beamtalk_workspace_meta:get_git_prefix(Root)),
            ?assertEqual({ok, Status1}, beamtalk_git:git_status())
        end)
    end).

stop_meta_if_running() ->
    case whereis(beamtalk_workspace_meta) of
        undefined ->
            ok;
        Pid ->
            gen_server:stop(Pid),
            beamtalk_test_wait:dead(Pid)
    end.

%%% ============================================================================
%%% Public API via workspace_meta — full-stack integration
%%%
%%% git_diff/1, git_log/1, git_stage/1, git_unstage/1, git_commit/1, and
%%% git_revert_file/1 all route through with_project/2, which calls project_dir/0
%%% → cached_repo_prefix/2 → repo_prefix/2, then run_git_in/3. The tests above
%%% either exercise argument-validation guards (bad types) or call run_git_in
%%% directly, leaving the full stack uncovered for these six functions.
%%% ============================================================================

%% git_diff/1 with a binary path goes through the full stack and returns a
%% #{worktree, staged} map. An unstaged modification produces a non-empty
%% worktree diff and an empty staged diff; the diff must name the file.
git_diff_returns_worktree_diff_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        with_workspace_meta(Top, <<"git_diff_test">>, fun() ->
            {ok, Diff} = beamtalk_git:git_diff(RelFile),
            ?assertNotEqual(<<>>, maps:get(worktree, Diff)),
            ?assertEqual(<<>>, maps:get(staged, Diff)),
            ?assertNotEqual(nomatch, binary:match(maps:get(worktree, Diff), RelFile))
        end)
    end).

%% git_diff/1 after staging: staged diff is non-empty and names the file; the
%% worktree diff is empty because the staged and working-tree versions match.
git_diff_returns_staged_diff_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        with_workspace_meta(Top, <<"git_diff_staged_test">>, fun() ->
            ?assertEqual({ok, nil}, beamtalk_git:git_stage(RelFile)),
            {ok, Diff} = beamtalk_git:git_diff(RelFile),
            ?assertEqual(<<>>, maps:get(worktree, Diff)),
            ?assertNotEqual(<<>>, maps:get(staged, Diff)),
            ?assertNotEqual(nomatch, binary:match(maps:get(staged, Diff), RelFile))
        end)
    end).

%% git_log/1 with a positive integer runs through the full stack and returns a
%% list of commit maps with the expected keys and non-empty values.
git_log_returns_commits_test() ->
    with_repo_root_project(fun(Top, _RelFile) ->
        with_workspace_meta(Top, <<"git_log_test">>, fun() ->
            {ok, Commits} = beamtalk_git:git_log(1),
            ?assertEqual(1, length(Commits)),
            [Commit] = Commits,
            ?assertEqual(<<"init">>, maps:get(subject, Commit)),
            ?assertEqual(<<"Test">>, maps:get(author, Commit)),
            ?assertEqual(40, byte_size(maps:get(sha, Commit))),
            ?assert(byte_size(maps:get(short_sha, Commit)) >= 7),
            ?assert(byte_size(maps:get(ts, Commit)) > 0)
        end)
    end).

%% git_stage/1 then git_unstage/1 exercise the mutate/3 helper through the full
%% stack. After staging the modified file appears in the index column; after
%% unstaging the file returns to unmodified index but the worktree change is
%% preserved (so the file is still present in status with worktree =/= unmodified).
git_stage_and_unstage_via_workspace_meta_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        with_workspace_meta(Top, <<"git_stage_test">>, fun() ->
            ?assertEqual({ok, nil}, beamtalk_git:git_stage(RelFile)),
            {ok, Status1} = beamtalk_git:git_status(),
            ?assert(
                lists:any(
                    fun(F) ->
                        maps:get(path, F) =:= RelFile andalso
                            maps:get(index, F) =/= unmodified
                    end,
                    maps:get(files, Status1)
                )
            ),
            ?assertEqual({ok, nil}, beamtalk_git:git_unstage(RelFile)),
            {ok, Status2} = beamtalk_git:git_status(),
            %% File must still be present (worktree change preserved) with an
            %% unmodified index (no longer staged). A vacuous lists:all on an
            %% empty list would give a false positive — use lists:any instead.
            ?assert(
                lists:any(
                    fun(F) ->
                        maps:get(path, F) =:= RelFile andalso
                            maps:get(index, F) =:= unmodified andalso
                            maps:get(worktree, F) =/= unmodified
                    end,
                    maps:get(files, Status2)
                )
            )
        end)
    end).

%% git_commit/1 stages a change then commits it; the working tree is clean
%% afterwards.
git_commit_commits_staged_change_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        with_workspace_meta(Top, <<"git_commit_test">>, fun() ->
            ?assertEqual({ok, nil}, beamtalk_git:git_stage(RelFile)),
            ?assertEqual({ok, nil}, beamtalk_git:git_commit(<<"add test file">>)),
            {ok, Status} = beamtalk_git:git_status(),
            ?assertEqual([], maps:get(files, Status))
        end)
    end).

%% git_revert_file/1 discards an unstaged worktree change; the file no longer
%% appears in status afterwards.
git_revert_file_discards_change_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        with_workspace_meta(Top, <<"git_revert_test">>, fun() ->
            ?assertEqual({ok, nil}, beamtalk_git:git_revert_file(RelFile)),
            {ok, Status} = beamtalk_git:git_status(),
            Paths = [maps:get(path, F) || F <- maps:get(files, Status)],
            ?assertNot(lists:member(RelFile, Paths))
        end)
    end).

%% With the version of the diff that was shown, only that change is discarded.
git_revert_file_discards_only_what_was_shown_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        with_workspace_meta(Top, <<"git_revert_shown_test">>, fun() ->
            File = filename:join(Top, RelFile),
            {ok, #{version := Shown}} = beamtalk_git:git_diff(RelFile),
            ok = file:write_file(File, <<"written after the diff was read\n">>),
            ?assertMatch(
                {error, #beamtalk_error{kind = stale_diff}},
                beamtalk_git:git_revert_file(RelFile, Shown)
            ),
            ?assertEqual({ok, <<"written after the diff was read\n">>}, file:read_file(File)),
            {ok, #{version := Now}} = beamtalk_git:git_diff(RelFile),
            ?assertEqual({ok, nil}, beamtalk_git:git_revert_file(RelFile, Now)),
            {ok, #{files := Files}} = beamtalk_git:git_status(),
            ?assertNot(lists:member(RelFile, [P || #{path := P} <- Files]))
        end)
    end).

%% A diff that was cut has no version: not all that would be lost was shown.
git_diff_that_was_cut_has_no_version_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        with_workspace_meta(Top, <<"git_cut_version_test">>, fun() ->
            Long = binary:copy(<<"a line of text\n">>, 100000),
            ok = file:write_file(filename:join(Top, RelFile), Long),
            ?assertMatch(
                {ok, #{truncated := true, version := undefined}}, beamtalk_git:git_diff(RelFile)
            )
        end)
    end).

%% A project names no program that starts when it is looked at or a change in it is
%% discarded. `git restore` would run `post-checkout`.
git_revert_file_runs_no_hook_test() ->
    with_repo_root_project(fun(Top, RelFile) ->
        with_workspace_meta(Top, <<"git_revert_hook_test">>, fun() ->
            Hook = filename:join([Top, ".git", "hooks", "post-checkout"]),
            ok = filelib:ensure_dir(Hook),
            ok = file:write_file(Hook, <<"#!/bin/sh\necho ran > hook-ran\n">>),
            ok = file:change_mode(Hook, 8#755),
            ?assertEqual({ok, nil}, beamtalk_git:git_revert_file(RelFile)),
            ?assertNot(filelib:is_file(filename:join(Top, "hook-ran")))
        end)
    end).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

%% Create a throwaway git repo with a committed file inside a *subdirectory*
%% project, modify that file, run Fun(Toplevel, ProjectDir, RepoRelFile), then
%% clean up. RepoRelFile is the path as `git status` reports it (repo-root
%% relative, e.g. <<"sub/proj/src/counter.bt">>).
with_subdir_repo(Fun) ->
    Top = make_temp_repo(),
    try
        ProjectRel = "sub/proj",
        FileRel = ProjectRel ++ "/src/counter.bt",
        ok = filelib:ensure_dir(filename:join(Top, FileRel)),
        ok = file:write_file(filename:join(Top, FileRel), <<"original\n">>),
        git_in(Top, ["add", "-A"]),
        commit(Top),
        ok = file:write_file(filename:join(Top, FileRel), <<"modified\n">>),
        Fun(
            list_to_binary(Top),
            list_to_binary(filename:join(Top, ProjectRel)),
            list_to_binary(FileRel)
        )
    after
        beamtalk_test_fs:rm_rf(Top)
    end.

%% A repo with a project at `sub/proj` and a tree outside it at `other/`, each
%% with a committed file that is now modified, plus an untracked project file
%% and an unchanged one, and the workspace's project root set to `sub/proj`.
%% Runs Fun(Toplevel, ProjectDir).
with_subdir_project(Fun) ->
    Top = make_temp_repo(),
    try
        Write = fun(Rel, Bin) ->
            ok = filelib:ensure_dir(filename:join(Top, Rel)),
            ok = file:write_file(filename:join(Top, Rel), Bin)
        end,
        Write("sub/proj/src/counter.bt", <<"original\n">>),
        Write("sub/proj/src/unchanged.bt", <<"same\n">>),
        Write("other/outside.bt", <<"original\n">>),
        git_in(Top, ["add", "-A"]),
        commit(Top),
        Write("sub/proj/src/counter.bt", <<"modified\n">>),
        Write("sub/proj/src/fresh.bt", <<"new\n">>),
        Write("other/outside.bt", <<"modified\n">>),
        Write("other/untracked.bt", <<"new\n">>),
        ProjectDir = list_to_binary(filename:join(Top, "sub/proj")),
        with_workspace_meta(ProjectDir, <<"git_subdir_project">>, fun() ->
            Fun(list_to_binary(Top), ProjectDir)
        end)
    after
        beamtalk_test_fs:rm_rf(Top)
    end.

%% Repository-relative paths staged in the index (setup-side check, not the
%% code under test).
staged_paths(Top) ->
    {ok, Out, 0} = beamtalk_git:run_git_in(
        git_status, [<<"diff">>, <<"--cached">>, <<"--name-only">>, <<"-z">>], Top
    ),
    {ok, [P || P <- binary:split(Out, <<0>>, [global]), P =/= <<>>]}.

%% Repository-relative paths of tracked files with a working-tree change.
changed_paths(Top) ->
    {ok, Out, 0} = beamtalk_git:run_git_in(
        git_status, [<<"diff">>, <<"--name-only">>, <<"-z">>], Top
    ),
    {ok, [P || P <- binary:split(Out, <<0>>, [global]), P =/= <<>>]}.

%% Start beamtalk_workspace_meta with ProjectPath as the project path, run Fun(),
%% then stop the gen_server regardless of outcome. WorkspaceId distinguishes
%% concurrent test setups in diagnostic output.
with_workspace_meta(ProjectPath, WorkspaceId, Fun) ->
    stop_meta_if_running(),
    case
        beamtalk_workspace_meta:start_link(#{
            workspace_id => WorkspaceId,
            project_path => ProjectPath,
            created_at => erlang:system_time(second),
            mode => run
        })
    of
        {ok, Pid} ->
            try
                Fun()
            after
                gen_server:stop(Pid)
            end;
        {error, Reason} ->
            error({workspace_meta_start_failed, Reason})
    end.

%% As above but the project root *is* the repo toplevel (no subdir).
with_repo_root_project(Fun) ->
    Top = make_temp_repo(),
    try
        FileRel = "src/counter.bt",
        ok = filelib:ensure_dir(filename:join(Top, FileRel)),
        ok = file:write_file(filename:join(Top, FileRel), <<"original\n">>),
        git_in(Top, ["add", "-A"]),
        commit(Top),
        ok = file:write_file(filename:join(Top, FileRel), <<"modified\n">>),
        Fun(list_to_binary(Top), list_to_binary(FileRel))
    after
        beamtalk_test_fs:rm_rf(Top)
    end.

%% Create a unique empty temp dir (not a git repo).
make_temp_dir() ->
    %% os:getpid/0 returns a string; ~p renders strings as quoted literals
    %% (embedding literal `"` characters), which is a legal POSIX filename
    %% byte but a forbidden Windows filename character -- use ~s instead.
    Unique = lists:flatten(
        io_lib:format("repo_~s", [beamtalk_test_unique:id()])
    ),
    Dir = filename:join(binary_to_list(element(2, beamtalk_file:'tempDirectory'())), Unique),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    Dir.

%% Create a unique temp dir and `git init` it with a deterministic identity.
make_temp_repo() ->
    Dir = make_temp_dir(),
    git_in(Dir, ["init", "-q"]),
    git_in(Dir, ["config", "user.email", "test@example.com"]),
    git_in(Dir, ["config", "user.name", "Test"]),
    git_in(Dir, ["config", "commit.gpgsign", "false"]),
    %% Git for Windows' system config sets core.autocrlf=true, which checks text
    %% out with CRLF; pin LF so every platform writes the bytes a test committed
    %% (BT-5746). `revert_follows_the_repos_line_ending_policy_test` covers
    %% autocrlf=true.
    git_in(Dir, ["config", "core.autocrlf", "false"]),
    Dir.

commit(Dir) ->
    git_in(Dir, ["commit", "-q", "-m", "init"]).

%% Run git synchronously in Dir via os:cmd, asserting it does not blow up. Used
%% only for test *setup* (the code under test is beamtalk_git's own runner).
git_in(Dir, Args) ->
    Cmd =
        "git -C " ++ shell_quote(Dir) ++ " " ++
            string:join([shell_quote(A) || A <- Args], " "),
    _ = os:cmd(Cmd),
    ok.

%% os:cmd/1 never runs a POSIX shell on Windows (it shells out via `cmd /c`,
%% which does not strip single quotes), so quoting must be platform-aware.
shell_quote(S) ->
    case os:type() of
        {win32, _} ->
            "\"" ++ lists:flatten(string:replace(S, "\"", "\\\"", all)) ++ "\"";
        _ ->
            "'" ++ lists:flatten(string:replace(S, "'", "'\\''", all)) ++ "'"
    end.

%% Join records with a trailing NUL after each, matching `-z` output.
nul_join(Records) ->
    iolist_to_binary([[R, 0] || R <- Records]).

%% A `2` (rename) entry followed by its original-path NUL record, plus a header.
nul_join_with_orig(Header, Entry, Orig) ->
    iolist_to_binary([Header, 0, Entry, 0, Orig, 0]).

%% Build one log record terminated by RS, mirroring the custom --format. Field
%% order matches git_log/1: %H, %h, %an, %aI, %s (subject LAST).
log_record(Sha, Short, Author, Ts, Subject) ->
    FS = 16#1f,
    RS = 16#1e,
    <<Sha/binary, FS, Short/binary, FS, Author/binary, FS, Ts/binary, FS, Subject/binary, RS>>.

%% A helper that is gone before the spawn command is a structured error, not a
%% `badarg` (Unix only: the stand-in is a shell script).
run_git_in_helper_gone_before_the_command_test_() ->
    case os:type() of
        {unix, _} -> [fun run_git_in_helper_gone_before_the_command/0];
        {win32, _} -> []
    end.

run_git_in_helper_gone_before_the_command() ->
    %% Holds the command back until the port has closed.
    meck:new(beamtalk_exec_port, [passthrough]),
    meck:expect(beamtalk_exec_port, spawn_child, fun(Port, Id, Exe, Args, Options) ->
        beamtalk_test_wait:until(fun() -> erlang:port_info(Port) =:= undefined end),
        meck:passthrough([Port, Id, Exe, Args, Options])
    end),
    try
        Result = beamtalk_subprocess_test_helpers:with_exec_binary(
            beamtalk_subprocess_test_helpers:script("exit 3"),
            fun() -> beamtalk_git:run_git_in(git_status, [<<"status">>], <<".">>) end
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = runtime_error, selector = git_status}},
            Result
        ),
        receive
            {Port, _} = Stray when is_port(Port) -> error({stray_message, Stray})
        after 0 -> ok
        end
    after
        meck:unload(beamtalk_exec_port)
    end.

%% Each side is made text by itself, so Latin-1 on one leaves the other's UTF-8 alone.
with_stderr_of_two_encodings_test() ->
    ?assertEqual(
        <<"é: é"/utf8>>,
        beamtalk_git:with_stderr(<<16#e9>>, <<" é\n"/utf8>>)
    ).
