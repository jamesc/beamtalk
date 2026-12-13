%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_test_runner_paths_tests).
-beamtalk_path_sensitive(true).

-moduledoc """
EUnit tests for how `beamtalk_test_runner:path_suffix_match/2` matches a
file-scoped `test` path against a class's recorded source path when the two
spell the same Windows path differently (BT-5664).

`load-project` records `filename:join(filename:absname(Dir), ...)`, which on
win32 lower-cases the drive letter (`c:/...`), while the MCP `test` tool sends
the Rust-canonical spelling (`C:\...`). Run in the Windows platform check
(`just test-runtime-paths`).
""".
-include_lib("eunit/include/eunit.hrl").

drive_letter_case_differs_test() ->
    Match = fun(Stored, Suffix) -> beamtalk_test_runner:path_suffix_match(Stored, Suffix) end,
    Lower = <<"c:/Users/project/test/foo_test.bt">>,
    Upper = <<"C:\\Users\\project\\test\\foo_test.bt">>,
    case os:type() of
        {win32, _} ->
            ?assert(Match(Lower, Upper)),
            ?assert(Match(Upper, Lower));
        _ ->
            %% Off Windows, `C:` and `c:` are two directory names.
            ?assertNot(Match(Lower, Upper)),
            ?assertNot(Match(Upper, Lower))
    end.

different_drive_still_differs_test() ->
    ?assertNot(
        beamtalk_test_runner:path_suffix_match(
            <<"c:/Users/project/test/foo_test.bt">>,
            <<"D:\\Users\\project\\test\\foo_test.bt">>
        )
    ).

relative_suffix_unaffected_test() ->
    ?assert(
        beamtalk_test_runner:path_suffix_match(
            <<"c:/Users/project/test/foo_test.bt">>,
            <<"test/foo_test.bt">>
        )
    ).

%% load-project's real spelling on this host (`filename:absname/1`) against a
%% synthesised native one: an upper-case drive letter and backslashes, the
%% shape of the Rust-canonical path the MCP `test` tool sends. Only Windows
%% spells the two differently; elsewhere they are the same string.
load_project_spelling_matches_native_spelling_test() ->
    {ok, Cwd} = file:get_cwd(),
    Native = native_spelling(filename:join(Cwd, "test/foo_test.bt")),
    Stored = filename:absname(Native),
    ?assert(
        beamtalk_test_runner:path_suffix_match(
            unicode:characters_to_binary(Stored),
            unicode:characters_to_binary(Native)
        )
    ).

%% `Path` as a native tool spells it: on Windows an upper-case drive letter
%% and backslashes; elsewhere unchanged.
native_spelling(Path) ->
    case os:type() of
        {win32, _} ->
            [D, $: | Rest] = filename:nativename(Path),
            [string:to_upper(D), $: | Rest];
        _ ->
            Path
    end.
