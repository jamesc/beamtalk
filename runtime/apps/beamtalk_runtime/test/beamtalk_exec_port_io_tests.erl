%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_exec_port_io_tests).

%%% **DDD Context:** runtime

-moduledoc """
EUnit tests for beamtalk_exec_port module.

Tests cover:
- find_exec_binary/0 (finds the dev build)
- open/close lifecycle (opens the port and closes cleanly)
- spawn_child: sends spawn command, receives exit event
- write_stdin: sends data to a subprocess
- kill_child: terminates a running subprocess
""".

-include_lib("eunit/include/eunit.hrl").

%%% ============================================================================
%%% Cross-platform command helpers
%%% ============================================================================

-doc "Return {Executable, Args} for a process that exits immediately with 0.".
true_cmd() ->
    case os:type() of
        {unix, _} -> {<<"/usr/bin/env">>, [<<"true">>]};
        {win32, _} -> {<<"cmd">>, [<<"/c">>, <<"exit 0">>]}
    end.

-doc "Return {Executable, Args} for a process that exits with non-zero.".
false_cmd() ->
    case os:type() of
        {unix, _} -> {<<"/usr/bin/env">>, [<<"false">>]};
        {win32, _} -> {<<"cmd">>, [<<"/c">>, <<"exit 1">>]}
    end.

-doc "Return {Executable, Args} for a long-running process.".
sleep_cmd() ->
    case os:type() of
        {unix, _} -> {<<"/bin/sleep">>, [<<"60">>]};
        {win32, _} -> {<<"cmd">>, [<<"/c">>, <<"ping -n 60 127.0.0.1 >nul">>]}
    end.

-doc """
Return {Executable, Args} for a process that echoes stdin to stdout.
On Unix uses /bin/cat; on Windows uses beamtalk-exec --cat (a built-in cat
mode that explicitly flushes stdout, bypassing pipe buffering).
""".
cat_cmd() ->
    case os:type() of
        {unix, _} ->
            {<<"/bin/cat">>, []};
        {win32, _} ->
            ExecBin = beamtalk_exec_port:find_exec_binary(),
            {list_to_binary(ExecBin), [<<"--cat">>]}
    end.

%%% ============================================================================
%%% find_exec_binary/0
%%% ============================================================================

find_exec_binary_returns_existing_file_test() ->
    Binary = beamtalk_exec_port:find_exec_binary(),
    ?assert(filelib:is_regular(Binary)).

%%% ============================================================================
%%% find_in_project/1
%%% ============================================================================

find_in_project_finds_dev_binary_test() ->
    %% In environments where the binary is only available via PATH or
    %% BEAMTALK_EXEC_PORT_BIN, this test is skipped.
    ExeName =
        case os:type() of
            {win32, _} -> "beamtalk-exec.exe";
            _ -> "beamtalk-exec"
        end,
    case beamtalk_exec_port:find_in_project(ExeName) of
        error ->
            throw(
                {skip,
                    "beamtalk-exec not found under project root; available only via PATH/BEAMTALK_EXEC_PORT_BIN"}
            );
        {ok, Path} ->
            ?assert(filelib:is_regular(Path))
    end.

find_in_project_nonexistent_name_returns_error_test() ->
    %% A name that will never exist on disk returns error, not a crash.
    ?assertEqual(error, beamtalk_exec_port:find_in_project("nonexistent-binary-bt-1221")).

find_in_project_no_cargo_toml_returns_error_test() ->
    %% When there is no Cargo.toml ancestor, find_in_project/1 should not crash.
    %% We temporarily cd into a fresh temp dir with no Cargo.toml and expect error.
    %% Use the system temp dir (outside the project tree) so that walking up from
    %% TmpDirStr never reaches the repo's Cargo.toml.
    {ok, Cwd} = file:get_cwd(),
    Unique = beamtalk_test_unique:id(),
    SysTmp = binary_to_list(element(2, beamtalk_file:'tempDirectory'())),
    TmpDirStr = lists:flatten(filename:join(SysTmp, io_lib:format("bt_no_cargo_~s", [Unique]))),
    ok = file:make_dir(TmpDirStr),
    ExeName =
        case os:type() of
            {win32, _} -> "beamtalk-exec.exe";
            _ -> "beamtalk-exec"
        end,
    try
        ok = file:set_cwd(TmpDirStr),
        ?assertEqual(error, beamtalk_exec_port:find_in_project(ExeName))
    after
        ok = file:set_cwd(Cwd),
        ok = file:del_dir(TmpDirStr)
    end.

%%% ============================================================================
%%% open/close
%%% ============================================================================

open_close_test() ->
    Port = beamtalk_exec_port:open(),
    ?assert(is_port(Port)),
    beamtalk_exec_port:close(Port).

%%% ============================================================================
%%% spawn_child — exit event received
%%% ============================================================================

spawn_child_true_exits_with_zero_test() ->
    {TrueExe, TrueArgs} = true_cmd(),
    Port = beamtalk_exec_port:open(),
    beamtalk_exec_port:spawn_child(Port, 1, TrueExe, TrueArgs),
    ExitCode = receive_exit(Port, 1, 5000),
    beamtalk_exec_port:close(Port),
    ?assertEqual(0, ExitCode).

spawn_child_false_exits_nonzero_test() ->
    {FalseExe, FalseArgs} = false_cmd(),
    Port = beamtalk_exec_port:open(),
    beamtalk_exec_port:spawn_child(Port, 2, FalseExe, FalseArgs),
    ExitCode = receive_exit(Port, 2, 5000),
    beamtalk_exec_port:close(Port),
    ?assertNotEqual(0, ExitCode).

%%% ============================================================================
%%% kill_child — process is terminated
%%% ============================================================================

kill_child_sleep_test() ->
    {SleepExe, SleepArgs} = sleep_cmd(),
    Port = beamtalk_exec_port:open(),
    beamtalk_exec_port:spawn_child(Port, 4, SleepExe, SleepArgs),
    beamtalk_exec_port:kill_child(Port, 4),
    %% Should receive exit event (SIGTERM on Unix, TerminateJobObject on Windows).
    ExitCode = receive_exit(Port, 4, 5000),
    beamtalk_exec_port:close(Port),
    %% Exit codes are system-dependent; just assert we got an exit event.
    ?assert(is_integer(ExitCode)).

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

%% Decode one port event and classify it for ChildId.
%%
%% `binary_to_term(_, [safe])` rejects atoms the node has not seen yet, so
%% every event tag the port can send is spelled out as its own clause with a
%% distinct result: the atoms then live in this module's atom table even in a
%% fresh node where no stdlib module has been loaded (BT-5262). Do not merge
%% these clauses into the catch-all, or erlc drops the atoms again.
%% Events: see beamtalk_exec_port's moduledoc.
decode_event(Bin, ChildId) ->
    case binary_to_term(Bin, [safe]) of
        {stdout, ChildId, Data} -> {stdout, Data};
        {exit, ChildId, Code} -> {exit, Code};
        {stderr, ChildId, _} -> ignore;
        {stdin_queued, ChildId} -> queued;
        {stdin_written, ChildId} -> written;
        {stdin_failed, ChildId, Reason} -> error({exec_port_stdin_failed, ChildId, Reason});
        {error, ChildId, Command, Reason} -> error({exec_port_error, ChildId, Command, Reason});
        _ -> ignore
    end.

%% Collect all stdout data for ChildId until the process exits.
receive_stdout(Port, ChildId, Timeout) ->
    receive_stdout(Port, ChildId, Timeout, <<>>).

receive_stdout(Port, ChildId, Timeout, Acc) ->
    receive
        {Port, {data, Bin}} ->
            case decode_event(Bin, ChildId) of
                {stdout, Data} ->
                    receive_stdout(Port, ChildId, Timeout, <<Acc/binary, Data/binary>>);
                {exit, _Code} ->
                    Acc;
                _ ->
                    receive_stdout(Port, ChildId, Timeout, Acc)
            end;
        {Port, {exit_status, _}} ->
            Acc
    after Timeout ->
        error({timeout_waiting_for_stdout, ChildId})
    end.

%% Wait for the exit event for ChildId and return the exit code.
receive_exit(Port, ChildId, Timeout) ->
    receive
        {Port, {data, Bin}} ->
            case decode_event(Bin, ChildId) of
                {exit, Code} ->
                    Code;
                _ ->
                    receive_exit(Port, ChildId, Timeout)
            end;
        {Port, {exit_status, _}} ->
            error({port_exited_before_child, ChildId})
    after Timeout ->
        error({timeout_waiting_for_exit, ChildId})
    end.

%%% ============================================================================
%%% replace_file/3 (BT-6379)
%%% ============================================================================

%% One helper replaces file after file; a file that fails does not end it.
one_helper_replaces_several_files_test() ->
    Dir = beamtalk_test_fs:tmp_dir("bt6379_replace"),
    try
        Path = fun(Name) -> unicode:characters_to_binary(filename:join(Dir, Name)) end,
        Names = ["a", "b", "c"],
        [ok = file:write_file(Path(N), <<"old">>) || N <- Names],
        [ok = file:write_file(Path("new-" ++ N), N) || N <- Names],
        Answers = beamtalk_exec_port:with_replacer(fun(Replacer) ->
            [
                beamtalk_exec_port:replace_file(Replacer, Path(From), Path(To))
             || {From, To} <- [{"new-a", "a"}, {"missing", "b"}, {"new-c", "c"}]
            ]
        end),
        ?assertEqual([ok, {error, enoent}, ok], Answers),
        ?assertEqual(
            [{ok, <<"a">>}, {ok, <<"old">>}, {ok, <<"c">>}],
            [file:read_file(Path(N)) || N <- Names]
        )
    after
        beamtalk_test_fs:rm_rf(Dir)
    end.

%% A helper from before the command refuses it. That, and no helper at all, means
%% that nothing was tried; a helper that ended early may have replaced the file.
replace_answers_tell_not_tried_from_unknown_test() ->
    NoHelper = {no_helper, <<"gone">>},
    ?assertEqual({error, NoHelper}, beamtalk_exec_port:replace_file(NoHelper, <<"a">>, <<"b">>)),
    Port = make_ref(),
    Await = fun(Messages, Timeout) ->
        [self() ! {Port, M} || M <- Messages],
        Deadline = erlang:monotonic_time(millisecond) + Timeout,
        beamtalk_exec_port:await_replaced(Port, 2, Deadline)
    end,
    Data = fun(Event) -> {data, term_to_binary(Event)} end,
    ?assertEqual(
        {error, {no_helper, <<"unknown command: replace">>}},
        Await([Data({error, 2, replace, <<"unknown command: replace">>})], 1000)
    ),
    %% The late answer of an earlier file is not this one's.
    ?assertEqual(
        {error, exdev}, Await([Data({replaced, 1}), Data({replace_failed, 2, exdev})], 1000)
    ),
    ?assertEqual({error, eio}, Await([{exit_status, 1}], 1000)),
    ?assertEqual({error, etimedout}, Await([], 0)).
