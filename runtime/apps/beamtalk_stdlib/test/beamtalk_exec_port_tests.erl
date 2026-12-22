%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_exec_port_tests).

%%% **DDD Context:** stdlib

-moduledoc """
EUnit tests for beamtalk_exec_port binary-finder helpers.

This file lives in beamtalk_stdlib/test/ so that the coverage recipe
(`rebar3 eunit --dir=apps/beamtalk_stdlib/test`) instruments and records
coverage for beamtalk_exec_port.erl (in beamtalk_stdlib/src/).

The --app discovery gotcha means tests in beamtalk_runtime/test/ do not
contribute to the beamtalk_stdlib coverage badge even though the module
lives there (see docs/development/testing-strategy.md).

Covers: find_exec_binary/0 env-var paths (lines 149, 151-153),
        find_in_project/1 release path (lines 194-197) and error arm (line 201),
        find_project_root/0 happy path and filesystem-root error (line 213).

Port I/O tests (open/spawn_child/write_stdin/kill_child) are integration-
shaped and kept in runtime/apps/beamtalk_runtime/test/beamtalk_exec_port_io_tests.erl
(a distinct module name: BT-4671).
""".

-include_lib("eunit/include/eunit.hrl").

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

%% Returns the OS temp directory as a list string (cross-platform, no /tmp hardcode).
-spec tmp_dir() -> string().
tmp_dir() ->
    binary_to_list(element(2, beamtalk_file:'tempDirectory'())).

%% Save the current value of an env var so it can be restored after a test.
-spec save_env(string()) -> string() | false.
save_env(Var) ->
    os:getenv(Var).

%% Restore an env var to the saved value (false means unset it).
-spec restore_env(string(), string() | false) -> ok.
restore_env(Var, false) ->
    os:unsetenv(Var),
    ok;
restore_env(Var, Val) ->
    os:putenv(Var, Val),
    ok.

%%% ============================================================================
%%% find_project_root/0 — happy path
%%% ============================================================================

find_project_root_finds_cargo_toml_test() ->
    Root = beamtalk_exec_port:find_project_root(),
    ?assert(filelib:is_regular(filename:join(Root, "Cargo.toml"))).

%%% ============================================================================
%%% find_project_root/0 — filesystem-root error (line 213)
%%% ============================================================================

find_project_root_no_cargo_toml_raises_test() ->
    %% Change CWD to a fresh temp directory that has no Cargo.toml ancestor.
    %% Walking up to the filesystem root triggers line 213:
    %%   error({exec_not_found, "could not locate project root..."}).
    {ok, Cwd} = file:get_cwd(),
    Unique = beamtalk_test_unique:id(),
    TmpDir = filename:join(tmp_dir(), io_lib:format("bt_no_cargo_~s", [Unique])),
    ok = file:make_dir(TmpDir),
    try
        ok = file:set_cwd(TmpDir),
        ?assertError({exec_not_found, _}, beamtalk_exec_port:find_project_root())
    after
        ok = file:set_cwd(Cwd),
        file:del_dir(TmpDir)
    end.

%%% ============================================================================
%%% find_in_project/1 — nonexistent binary (line 201)
%%% ============================================================================

find_in_project_nonexistent_returns_error_test() ->
    %% A name that will never exist in either debug or release build dirs.
    %% find_in_project/1 finds the project root, tries both paths (false for each),
    %% and returns 'error' from the false->error arm (line 201).
    ?assertEqual(error, beamtalk_exec_port:find_in_project("no-such-binary-bt2521")).

%%% ============================================================================
%%% find_in_project/1 — release-only binary (lines 194–197)
%%% ============================================================================

find_in_project_release_path_test() ->
    %% Build a minimal fake project root in a temp directory:
    %%   {FakeRoot}/Cargo.toml               — marks the project root
    %%   {FakeRoot}/target/release/bt-fake   — the "release build"
    %% No target/debug/bt-fake exists, so find_in_project/1 steps through the
    %% debug check (false) and picks up the release binary (lines 194-197).
    {ok, Cwd} = file:get_cwd(),
    Unique = beamtalk_test_unique:id(),
    FakeRoot = filename:join(tmp_dir(), io_lib:format("bt_fake_proj_~s", [Unique])),
    ReleaseDir = filename:join([FakeRoot, "target", "release"]),
    FakeBin = filename:join(ReleaseDir, "bt-fake-exec"),
    ok = filelib:ensure_dir(FakeBin),
    ok = file:write_file(FakeBin, <<>>),
    ok = file:write_file(filename:join(FakeRoot, "Cargo.toml"), <<>>),
    try
        ok = file:set_cwd(FakeRoot),
        {ok, RelPath} = beamtalk_exec_port:find_in_project("bt-fake-exec"),
        ?assert(filelib:is_regular(RelPath))
    after
        ok = file:set_cwd(Cwd),
        file:del_dir_r(FakeRoot)
    end.

%%% ============================================================================
%%% find_exec_binary/0 — BEAMTALK_EXEC_PORT_BIN env-var paths
%%% ============================================================================

find_exec_binary_env_var_empty_string_test() ->
    %% BEAMTALK_EXEC_PORT_BIN="" → empty-string arm (line 149) → falls back to dev binary.
    Prev = save_env("BEAMTALK_EXEC_PORT_BIN"),
    os:putenv("BEAMTALK_EXEC_PORT_BIN", ""),
    try
        Result = beamtalk_exec_port:find_exec_binary(),
        ?assert(filelib:is_regular(Result))
    after
        restore_env("BEAMTALK_EXEC_PORT_BIN", Prev)
    end.

find_exec_binary_env_var_valid_path_test() ->
    %% BEAMTALK_EXEC_PORT_BIN = existing file → returned directly (lines 151-152).
    %% eunit.beam is always present when running EUnit tests.
    RealPath = code:which(eunit),
    Prev = save_env("BEAMTALK_EXEC_PORT_BIN"),
    os:putenv("BEAMTALK_EXEC_PORT_BIN", RealPath),
    try
        ?assertEqual(RealPath, beamtalk_exec_port:find_exec_binary())
    after
        restore_env("BEAMTALK_EXEC_PORT_BIN", Prev)
    end.

find_exec_binary_env_var_invalid_path_test() ->
    %% BEAMTALK_EXEC_PORT_BIN = non-existent path → invalid-path arm (line 153) → falls back.
    Prev = save_env("BEAMTALK_EXEC_PORT_BIN"),
    os:putenv("BEAMTALK_EXEC_PORT_BIN", "/does/not/exist/beamtalk-exec-bt2521"),
    try
        Result = beamtalk_exec_port:find_exec_binary(),
        ?assert(filelib:is_regular(Result))
    after
        restore_env("BEAMTALK_EXEC_PORT_BIN", Prev)
    end.

%%% ============================================================================
%%% open/1: connected, not linked (BT-6883)
%%% ============================================================================

%% The stand-in reads until its port closes.
the_owner_is_not_linked_to_the_port_test() ->
    case os:type() of
        {win32, _} ->
            ok;
        _ ->
            Helper = beamtalk_subprocess_test_helpers:script("exec cat >/dev/null"),
            beamtalk_subprocess_test_helpers:with_exec_binary(Helper, fun() ->
                Port = beamtalk_exec_port:open(),
                ?assertEqual({connected, self()}, erlang:port_info(Port, connected)),
                {links, Links} = erlang:process_info(self(), links),
                ?assertNot(lists:member(Port, Links)),
                true = beamtalk_exec_port:close(Port)
            end)
    end.

a_stray_message_does_not_stay_in_the_guards_mailbox_test() ->
    case os:type() of
        {win32, _} ->
            ok;
        _ ->
            Helper = beamtalk_subprocess_test_helpers:script("exec cat >/dev/null"),
            beamtalk_subprocess_test_helpers:with_exec_binary(Helper, fun() ->
                Port = beamtalk_exec_port:open(),
                {links, [Guard]} = erlang:port_info(Port, links),
                Guard ! stray,
                beamtalk_test_wait:until(fun() ->
                    erlang:process_info(Guard, message_queue_len) =:= {message_queue_len, 0}
                end),
                true = beamtalk_exec_port:close(Port)
            end)
    end.

the_port_closes_when_its_owner_dies_test() ->
    case os:type() of
        {win32, _} ->
            ok;
        _ ->
            Helper = beamtalk_subprocess_test_helpers:script("exec cat >/dev/null"),
            beamtalk_subprocess_test_helpers:with_exec_binary(Helper, fun() ->
                Self = self(),
                {Owner, MRef} = spawn_monitor(fun() ->
                    Self ! {port, beamtalk_exec_port:open()},
                    receive
                        stop -> ok
                    end
                end),
                Port =
                    receive
                        {port, Opened} -> Opened
                    end,
                exit(Owner, kill),
                receive
                    {'DOWN', MRef, process, Owner, killed} -> ok
                end,
                beamtalk_test_wait:until(fun() -> erlang:port_info(Port) =:= undefined end)
            end)
    end.

%%% ============================================================================
%%% read_link/1 (BT-6821)
%%% ============================================================================

%% The helper runs in a port linked to the caller. One that traps exits (most
%% supervising actors) must not be left with the port's `'EXIT'`.
read_link_leaves_no_message_in_a_caller_that_traps_exits_test() ->
    Missing = filename:join(beamtalk_test_fs:base_dir(), "bt6821_no_such_link"),
    Old = process_flag(trap_exit, true),
    try
        ?assertEqual({error, eio}, beamtalk_exec_port:read_link(list_to_binary(Missing))),
        assert_no_port_message()
    after
        process_flag(trap_exit, Old)
    end.

%% The stand-in answers nothing and ends when its port closes.
read_link_gives_up_on_a_helper_that_does_not_answer_test() ->
    case os:type() of
        {win32, _} ->
            ok;
        _ ->
            Helper = beamtalk_subprocess_test_helpers:script("exec cat >/dev/null"),
            Old = process_flag(trap_exit, true),
            try
                beamtalk_subprocess_test_helpers:with_exec_binary(Helper, fun() ->
                    ?assertEqual({error, eio}, beamtalk_exec_port:read_link(<<"link">>, 100))
                end),
                assert_no_port_message()
            after
                process_flag(trap_exit, Old)
            end
    end.

assert_no_port_message() ->
    %% sleep: asserts absence; the port's exit would follow its exit status.
    receive
        {'EXIT', Port, _} = Stray when is_port(Port) -> error({stray_message, Stray});
        {Port, _} = Stray when is_port(Port) -> error({stray_message, Stray})
    after 200 -> ok
    end.
