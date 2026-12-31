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

%% Called in a node of its own.
-export([upgrade_in_this_node/1]).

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
%%% The helper of a release (BT-7278)
%%% ============================================================================

platform_matches_the_shared_fixture_test() ->
    Path = filename:join([
        beamtalk_exec_port:find_project_root(),
        "runtime/apps/beamtalk_runtime/test/fixtures/exec_platform_conformance.json"
    ]),
    {ok, Json} = file:read_file(Path),
    #{<<"cases">> := [_ | _] = Cases} = json:decode(Json),
    lists:foreach(
        fun(#{<<"dir">> := Dir, <<"os_type">> := [Family, Name], <<"architecture">> := Arch}) ->
            Host = beamtalk_exec_port:platform(
                {binary_to_atom(Family), binary_to_atom(Name)}, binary_to_list(Arch)
            ),
            ?assert(beamtalk_exec_port:runs_on(binary_to_list(Dir), Host), {Dir, Host}),
            %% The exact name too, except where Erlang cannot know the processor.
            ?assert(Host =:= binary_to_list(Dir) orelse Host =:= "windows")
        end,
        Cases
    ).

runs_on_only_a_platform_that_can_test() ->
    RunsOn = fun beamtalk_exec_port:runs_on/2,
    ?assert(RunsOn("macos-x86_64", "macos-aarch64")),
    %% So that an override or an installed Beamtalk is used there.
    ?assertNot(RunsOn("linux-x86_64-musl", "linux-x86_64")),
    ?assertNot(RunsOn("linux-x86_64", "linux-x86_64-musl")),
    ?assertNot(RunsOn("macos-aarch64", "macos-x86_64")),
    ?assertNot(RunsOn("linux-x86_64", "linux-aarch64")),
    ?assertNot(RunsOn("linux-x86_64", "macos-x86_64")),
    ?assertNot(RunsOn("windows-x86_64", "linux-x86_64")).

bundled_exec_test_() ->
    {setup, fun() -> beamtalk_test_fs:tmp_dir("bt7278") end, fun beamtalk_test_fs:rm_rf/1, fun(
        Priv
    ) ->
        Bundled = fun(Host) -> beamtalk_exec_port:bundled_exec(Priv, Host) end,
        [
            ?_test(begin
                ?assertEqual(none, Bundled("macos-aarch64")),
                Intel = bundle(Priv, "macos-x86_64"),
                ?assertEqual({ok, Intel}, Bundled("macos-aarch64")),
                Arm = bundle(Priv, "macos-aarch64"),
                ?assertEqual({ok, Arm}, Bundled("macos-aarch64")),
                ?assertEqual({ok, Intel}, Bundled("macos-x86_64")),
                ?assertEqual(
                    {other_platform, ["macos-aarch64", "macos-x86_64"]},
                    Bundled("linux-x86_64")
                )
            end)
        ]
    end}.

%% An empty file where a release has its helper for `Platform`.
bundle(Priv, Platform) ->
    Name =
        case os:type() of
            {win32, _} -> "beamtalk-exec.exe";
            _ -> "beamtalk-exec"
        end,
    File = filename:join([Priv, "exec", Platform, Name]),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, <<>>),
    File.

%% `release_handler` unpacks the new version of the application beside the old
%% one, points the code path at it and may remove the old one later. In a node
%% of its own, since it changes the code path.
an_upgrade_replaces_the_helper_and_keeps_programs_test_() ->
    case os:type() of
        {unix, _} -> {timeout, 60, fun an_upgrade_replaces_the_helper/0};
        %% No `cat`. A running file cannot be removed there, but stays beside.
        {win32, _} -> []
    end.

an_upgrade_replaces_the_helper() ->
    Dir = beamtalk_test_fs:tmp_dir("bt7278_upgrade"),
    {ok, Peer, _Node} = peer:start(#{
        name => peer:random_name("bt7278"),
        connection => standard_io,
        args => lists:append([["-pa", P] || P <- code:get_path()]),
        wait_boot => 60000
    }),
    try
        ?assertEqual(ok, peer:call(Peer, ?MODULE, upgrade_in_this_node, [Dir], 30000))
    after
        peer:stop(Peer),
        beamtalk_test_fs:rm_rf(Dir)
    end.

upgrade_in_this_node(Dir) ->
    Helper = beamtalk_exec_port:find_exec_binary(),
    Versions = [Old, New] = [filename:join(Dir, "beamtalk_stdlib-" ++ V) || V <- ["1", "2"]],
    %% The whole application, so that modules load from either version.
    Ebin = filename:dirname(code:which(beamtalk_exec_port)),
    {ok, Beams} = file:list_dir(Ebin),
    [File1, File2] = [
        begin
            [copy(filename:join(Ebin, B), filename:join([V, "ebin", B])) || B <- Beams],
            File = bundle(
                filename:join(V, "priv"),
                beamtalk_exec_port:platform(
                    os:type(), erlang:system_info(system_architecture)
                )
            ),
            copy(Helper, File),
            ok = file:change_mode(File, 8#755),
            File
        end
     || V <- Versions
    ],
    true = code:replace_path(beamtalk_stdlib, filename:join(Old, "ebin")),
    ?assertEqual(File1, beamtalk_exec_port:find_exec_binary()),
    Port = beamtalk_exec_port:open(),
    ok = beamtalk_exec_port:start_child(Port, 1, <<"cat">>, [], #{}),
    ?assertEqual({started, 1}, event(Port)),

    true = code:replace_path(beamtalk_stdlib, filename:join(New, "ebin")),
    ok = file:del_dir_r(Old),
    ?assertEqual(File2, beamtalk_exec_port:find_exec_binary()),
    ?assertMatch({ok, 0, <<"new\n">>, _}, beamtalk_exec_port:run(<<"echo">>, [<<"new">>], #{})),
    true = beamtalk_exec_port:write_stdin(Port, 1, <<"still here">>),
    ?assertEqual({stdout, 1, <<"still here">>}, stdout_event(Port)),
    true = beamtalk_exec_port:close(Port),
    ok.

copy(From, To) ->
    ok = filelib:ensure_dir(To),
    {ok, _} = file:copy(From, To).

event(Port) ->
    receive
        {Port, {data, Packet}} -> binary_to_term(Packet);
        {Port, Other} -> Other
    after 10000 -> timeout
    end.

%% The next event that is no report about the write.
stdout_event(Port) ->
    case event(Port) of
        {Report, 1} when Report =:= stdin_queued; Report =:= stdin_written -> stdout_event(Port);
        Event -> Event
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

%% On Windows such a port can end before its output has been read (BT-7118).
read_link_asks_no_port_for_an_exit_status_test() ->
    ?assertEqual(
        {{error, eio}, []},
        beamtalk_test_open_port:lossy(fun() -> beamtalk_exec_port:read_link(<<"no_such_link">>) end)
    ).

read_link_believes_only_a_target_and_a_success_test_() ->
    on_unix(fun() ->
        [
            ?assertEqual({Mode, Expected}, {
                Mode,
                with_read_link_mode(Mode, fun() -> beamtalk_exec_port:read_link(<<"link">>) end)
            })
         || {Mode, Expected} <- [
                {"printf file.txt; exit 0", {ok, <<"file.txt">>}},
                {"printf file; printf .txt; exit 0", {ok, <<"file.txt">>}},
                {"exit 0", {error, eio}},
                {"printf file.txt; exit 1", {error, eio}}
            ]
        ],
        assert_no_port_message()
    end).

%% The real helper, but with `Script` as its `--read-link` mode.
with_read_link_mode(Script, Fun) ->
    Real = beamtalk_exec_port:find_exec_binary(),
    with_helper(
        ["case \"$1\" in --read-link=*) ", Script, " ;; esac; exec '", Real, "' \"$@\""], Fun
    ).

on_unix(Fun) ->
    case os:type() of
        {unix, _} -> [Fun];
        _ -> []
    end.

with_helper(Script, Fun) ->
    beamtalk_subprocess_test_helpers:with_exec_binary(
        beamtalk_subprocess_test_helpers:script(Script), Fun
    ).

%%% ============================================================================
%%% run/3 (BT-7118)
%%% ============================================================================

%% On every platform, with a program that ends right after its output.
run_answers_the_output_and_the_exit_status_test() ->
    Eval =
        "Line = io:get_line(\"\"), io:put_chars(Line), "
        "io:put_chars(standard_error, \"wrong\"), halt(3).",
    ?assertEqual(
        {ok, 3, <<"in">>, <<"wrong">>},
        trimmed(
            beamtalk_exec_port:run(erl(), [<<"-noshell">>, <<"-eval">>, list_to_binary(Eval)], #{
                input => <<"in\n">>
            })
        )
    ),
    assert_no_port_message().

trimmed({ok, Status, Stdout, Stderr}) ->
    {ok, Status, string:trim(Stdout), string:trim(Stderr)}.

erl() ->
    unicode:characters_to_binary(os:find_executable("erl")).

run_in_a_shell_test_() ->
    Run = fun(Script, Options) ->
        beamtalk_exec_port:run(<<"/bin/sh">>, [<<"-c">>, Script], Options)
    end,
    on_unix(fun() ->
        ?assertEqual(
            {ok, 0, <<"value">>, <<>>},
            Run(<<"printf %s \"$BT7118\"">>, #{env => #{<<"BT7118">> => <<"value">>}})
        ),
        ?assertEqual(
            {ok, 1, <<"cd">>, <<"yz">>},
            Run(<<"printf abcd; printf xyz >&2; exit 1">>, #{max_output => 2})
        ),
        ?assertEqual({error, timeout}, Run(<<"exec sleep 60">>, #{timeout => 50})),
        %% One that never stops writing.
        ?assertEqual(
            {error, timeout}, Run(<<"exec yes">>, #{timeout => 50, max_output => 10})
        ),
        assert_no_port_message()
    end).

run_tells_of_the_output_as_it_comes_test() ->
    Self = self(),
    %% The program goes on only when its first line was heard.
    Dir = beamtalk_test_fs:tmp_dir("bt7485"),
    File = filename:join(Dir, "go"),
    Eval =
        "io:put_chars(\"one\"), [Go] = init:get_plain_arguments(), "
        "Wait = fun W() -> filelib:is_regular(Go) orelse (timer:sleep(5) =:= ok andalso W()) end, "
        "Wait(), io:put_chars(standard_error, \"two\"), halt(0).",
    Args = [<<"-noinput">>, <<"-eval">>, list_to_binary(Eval), <<"-extra">>],
    try
        {ok, 0, Stdout, _} = beamtalk_exec_port:run(
            erl(), Args ++ [unicode:characters_to_binary(File)], #{
                on_output => fun
                    (stdout, Data) ->
                        Self ! {out, Data},
                        ok = file:write_file(File, <<>>);
                    (stderr, Data) ->
                        Self ! {err, Data}
                end
            }
        ),
        ?assertEqual(<<"one">>, Stdout),
        ?assertEqual(<<"one">>, heard(out)),
        ?assertEqual(<<"two">>, heard(err))
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

heard(Stream) ->
    receive
        {Stream, Data} -> <<Data/binary, (heard(Stream))/binary>>
    after 0 -> <<>>
    end.

run_answers_why_a_program_did_not_start_test() ->
    {error, Reason} = beamtalk_exec_port:run(<<"no_such_program_bt7118">>, [], #{}),
    ?assert(is_binary(Reason)).

run_answers_that_the_helper_ended_test_() ->
    on_unix(fun() ->
        with_helper("exit 0", fun() ->
            ?assertEqual(
                {error, <<"beamtalk-exec ended before the program did">>},
                beamtalk_exec_port:run(<<"program">>, [], #{input => <<"in">>})
            )
        end)
    end).

assert_no_port_message() ->
    %% sleep: asserts absence; the port's exit would follow its exit status.
    receive
        {'EXIT', Port, _} = Stray when is_port(Port) -> error({stray_message, Stray});
        {Port, _} = Stray when is_port(Port) -> error({stray_message, Stray})
    after 200 -> ok
    end.
