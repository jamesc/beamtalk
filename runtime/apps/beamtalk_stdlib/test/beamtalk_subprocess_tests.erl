%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_subprocess_tests).

%%% **DDD Context:** runtime

-moduledoc """
EUnit tests for beamtalk_subprocess gen_server (ADR 0051, Phase 4a+4b).

Tests cover:
- writeLine: writes data to subprocess stdin and returns nil
- readLine: blocks until data arrives and returns the line
- readLine: returns nil at EOF (subprocess exited, buffer drained)
- readLine: timeout returns nil when no data arrives within the deadline
- exitCode: returns nil while the subprocess is running
- exitCode: returns the exit code integer after the subprocess exits
- close: ends the program and the server, and what a send answers afterwards
- readStderrLine: blocks until stderr data arrives, returns nil at EOF
- readStderrLine: stdout and stderr buffers are independent
- lines: Stream yields correct sequence of stdout lines
""".

-include_lib("eunit/include/eunit.hrl").

%% The supervisor callback of `supervisor_reports_hide_the_environment_test_/0`.
-export([init/1]).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% Cross-platform command helpers
%%% ============================================================================

-doc "Return {Executable, Args} for echo that outputs Text and exits.".
echo_cmd(Text) ->
    case os:type() of
        {unix, _} -> {<<"/bin/echo">>, [Text]};
        {win32, _} -> {<<"cmd">>, [<<"/c">>, <<"echo ", Text/binary>>]}
    end.

-doc "Return {Executable, Args} for a shell command.".
shell_cmd(Script) ->
    case os:type() of
        {unix, _} -> {<<"/bin/sh">>, [<<"-c">>, Script]};
        {win32, _} -> {<<"cmd">>, [<<"/c">>, Script]}
    end.

-doc "Return {Executable, Args} for a long-running process with no stdout.".
sleep_cmd() ->
    case os:type() of
        {unix, _} -> {<<"/bin/sleep">>, [<<"60">>]};
        {win32, _} -> {<<"cmd">>, [<<"/c">>, <<"ping -n 60 127.0.0.1 >nul">>]}
    end.

-doc "Return {Executable, Args} for a process that exits immediately with 0.".
true_cmd() ->
    case os:type() of
        {unix, _} -> {<<"/usr/bin/env">>, [<<"true">>]};
        {win32, _} -> {<<"cmd">>, [<<"/c">>, <<"exit 0">>]}
    end.

-doc "Return platform-appropriate shell script for stderr output.".
stderr_echo_script() ->
    case os:type() of
        {unix, _} -> <<"echo err >&2">>;
        {win32, _} -> <<"echo err>&2">>
    end.

-doc "Return platform-appropriate shell script for combined stdout+stderr.".
stdout_stderr_script() ->
    case os:type() of
        {unix, _} -> <<"echo out; echo err >&2">>;
        {win32, _} -> <<"echo out& echo err>&2">>
    end.

-doc "Return platform-appropriate shell script for multi-line stdout.".
multiline_script() ->
    case os:type() of
        {unix, _} -> <<"printf 'alpha\\nbeta\\ngamma\\n'">>;
        {win32, _} -> <<"(echo alpha& echo beta& echo gamma)">>
    end.

-doc "Return platform-appropriate shell script for partial line (no newline).".
partial_line_script() ->
    case os:type() of
        {unix, _} -> <<"printf hello">>;
        {win32, _} -> <<"<nul set /p =hello">>
    end.

-doc "Return platform-appropriate shell script for multi-line stderr.".
multiline_stderr_script() ->
    case os:type() of
        {unix, _} -> <<"printf 'a\\nb\\nc\\n' >&2">>;
        {win32, _} -> <<"(echo a& echo b& echo c)>&2">>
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
%%% writeLine — success
%%% ============================================================================

writeLine_writes_line_and_returns_nil_test() ->
    {CatExe, CatArgs} = cat_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => CatExe,
        args => CatArgs
    }),
    %% writeLine should succeed and return nil
    Result = gen_server:call(Pid, {'writeLine:', [<<"hello">>]}),
    ?assertEqual(nil, Result),
    %% Verify data reached the subprocess by reading it back
    Line = gen_server:call(Pid, {readLine, []}, 5000),
    ?assertEqual({beamtalk_string, <<"hello">>}, Line),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

%%% ============================================================================
%%% writeLine — a child that never reads (BT-5195)
%%% ============================================================================

%% The exec port queues at most 8 MiB for a child; past that it drops the
%% write and says so. The writeLine: whose line is dropped raises (BT-5248:
%% it used to return nil, and only the next one raised), and so does every
%% later one. A writeLine: answers only once its line is in the pipe
%% (BT-5269), which a child that never reads leaves full, so ten callers
%% write at once: eight 1 MiB lines fill the queue, the other two raise. The
%% eight are never written, so none of them is told nil: close answers them.
writeLine_raises_for_the_line_the_port_drops_test_() ->
    {timeout, 60, fun() ->
        {SleepExe, SleepArgs} = sleep_cmd(),
        {ok, Pid} = beamtalk_subprocess:start(#{
            executable => SleepExe,
            args => SleepArgs
        }),
        %% 1 MiB less the newline writeLine: appends: each line is exactly 1 MiB.
        Chunk = binary:copy(<<"x">>, (1 bsl 20) - 1),
        beamtalk_subprocess_test_helpers:start_writers(Pid, Chunk, 10),
        Refused = [beamtalk_subprocess_test_helpers:await_write_reply() || _ <- [1, 2]],
        lists:foreach(
            fun(R) ->
                ?assertMatch(
                    {error, #beamtalk_error{kind = runtime_error, selector = 'writeLine:'}}, R
                )
            end,
            Refused
        ),
        ?assert(
            lists:any(
                fun({error, E}) ->
                    E#beamtalk_error.message =:=
                        {beamtalk_string, <<"writeLine: failed: the line was not written">>}
                end,
                Refused
            )
        ),
        %% Sticky: the next write raises too.
        ?assertMatch({error, #beamtalk_error{}}, gen_server:call(Pid, {'writeLine:', [<<"x">>]})),
        ok = beamtalk_subprocess_test_helpers:close(Pid),
        Queued = [beamtalk_subprocess_test_helpers:await_write_reply() || _ <- lists:seq(1, 8)],
        ?assertEqual(
            lists:duplicate(8, port_closed),
            [K || {error, #beamtalk_error{kind = K}} <- Queued]
        )
    end}.

%%% BT-5259: a write to an exec port that has already died must answer a
%%% structured error and leave the gen_server running (it used to crash on
%%% the badarg raised by port_command).
%% White-box: reads the subprocess server's gen_server state for its port, to kill the port under the server; the port is private.
writeLine_to_dead_port_returns_error_and_keeps_server_up_test() ->
    {CatExe, CatArgs} = cat_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{executable => CatExe, args => CatArgs}),
    #{port := Port} = sys:get_state(Pid),
    true = port_close(Port),
    ?assertMatch(
        {error, #beamtalk_error{kind = port_closed, selector = 'writeLine:'}},
        gen_server:call(Pid, {'writeLine:', [<<"x">>]})
    ),
    ?assert(is_process_alive(Pid)),
    %% Later writes keep answering the same error; close stays safe.
    ?assertMatch(
        {error, #beamtalk_error{kind = port_closed}},
        gen_server:call(Pid, {'writeLine:', [<<"y">>]})
    ),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

%% BT-5259: a reader parked on the dead port is answered (EOF), not left to hang.
%% White-box: reads the subprocess server's gen_server state for its port, to kill the port under the server; the port is private.
writeLine_to_dead_port_releases_parked_reader_test() ->
    {CatExe, CatArgs} = cat_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{executable => CatExe, args => CatArgs}),
    Self = self(),
    Reader = spawn(fun() -> Self ! {read, gen_server:call(Pid, {readLine, []}, 5000)} end),
    ok = beamtalk_test_wait:idle(Reader),
    ok = beamtalk_test_wait:sync(Pid),
    #{port := Port} = sys:get_state(Pid),
    true = port_close(Port),
    ?assertMatch(
        {error, #beamtalk_error{kind = port_closed}},
        gen_server:call(Pid, {'writeLine:', [<<"x">>]})
    ),
    ?awaitMessage({read, ReadResult}),
    ?assertEqual(nil, ReadResult),
    gen_server:stop(Pid).

%% BT-5259: a non-iodata argument is a type_error reply, not a crash.
writeLine_non_iodata_returns_type_error_test() ->
    {CatExe, CatArgs} = cat_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{executable => CatExe, args => CatArgs}),
    ?assertMatch(
        {error, #beamtalk_error{kind = type_error}},
        gen_server:call(Pid, {'writeLine:', [42]})
    ),
    ?assert(is_process_alive(Pid)),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

%%% BT-5269: a writeLine: whose child closed its stdin before taking the line
%%% raises (it used to return nil: the line was queued, then lost silently).
writeLine_raises_when_the_child_closed_stdin_test_() ->
    case os:type() of
        %% Unix only: no stock Windows command closes its stdin and stays up.
        %% The exec-level test covers the writer thread on every platform.
        {unix, _} -> [fun writeLine_raises_when_the_child_closed_stdin/0];
        _ -> []
    end.

writeLine_raises_when_the_child_closed_stdin() ->
    {Exe, Args} = beamtalk_subprocess_test_helpers:closed_stdin_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{executable => Exe, args => Args}),
    %% The child prints once its stdin is closed.
    ?assertEqual({beamtalk_string, <<"closed">>}, gen_server:call(Pid, {readLine, []}, 5000)),
    {error, Err} = gen_server:call(Pid, {'writeLine:', [<<"lost">>]}),
    ?assertMatch(#beamtalk_error{kind = runtime_error, selector = 'writeLine:'}, Err),
    ?assertEqual(
        {beamtalk_string, <<"writeLine: failed: the line was not written">>},
        Err#beamtalk_error.message
    ),
    %% Sticky: every later write raises too.
    ?assertMatch(
        {error, #beamtalk_error{kind = runtime_error}},
        gen_server:call(Pid, {'writeLine:', [<<"later">>]})
    ),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

%%% ============================================================================
%%% readLine — blocks until data arrives
%%% ============================================================================

readLine_blocks_until_data_arrives_test() ->
    {CatExe, CatArgs} = cat_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => CatExe,
        args => CatArgs
    }),
    Self = self(),
    %% Spawn a process that will block on readLine
    Caller = spawn(fun() ->
        Result = gen_server:call(Pid, {readLine, []}, 5000),
        Self ! {readLine_result, Result}
    end),
    %% Wait until the caller is blocked in gen_server:call (its request is
    %% already queued), then until the subprocess has handled that request.
    ok = beamtalk_test_wait:idle(Caller),
    ok = beamtalk_test_wait:sync(Pid),
    %% Write a line — the blocked readLine should now resolve
    gen_server:call(Pid, {'writeLine:', [<<"world">>]}),
    Line =
        begin
            ?awaitMessage({readLine_result, V}),
            V
        end,
    ?assertEqual({beamtalk_string, <<"world">>}, Line),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

%%% ============================================================================
%%% readLine — returns nil at EOF
%%% ============================================================================

readLine_returns_nil_at_eof_test() ->
    {EchoExe, EchoArgs} = echo_cmd(<<"goodbye">>),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => EchoExe,
        args => EchoArgs
    }),
    %% First readLine should deliver the line from echo
    Line = gen_server:call(Pid, {readLine, []}, 5000),
    ?assertEqual({beamtalk_string, <<"goodbye">>}, Line),
    %% Second readLine: subprocess exited, buffer drained — must return nil
    Eof = gen_server:call(Pid, {readLine, []}, 5000),
    ?assertEqual(nil, Eof),
    gen_server:stop(Pid).

%%% ============================================================================
%%% readLine — flushes partial line (no trailing newline) on exit
%%% ============================================================================

readLine_flushes_partial_line_on_exit_test() ->
    {ShExe, ShArgs} = shell_cmd(partial_line_script()),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => ShExe,
        args => ShArgs
    }),
    %% readLine should return the partial line, not nil
    Line = gen_server:call(Pid, {readLine, []}, 5000),
    ?assertEqual({beamtalk_string, <<"hello">>}, Line),
    %% Second readLine: EOF
    Eof = gen_server:call(Pid, {readLine, []}, 5000),
    ?assertEqual(nil, Eof),
    gen_server:stop(Pid).

%%% ============================================================================
%%% readLine: — timeout returns nil
%%% ============================================================================

readLine_timeout_returns_nil_test() ->
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs
    }),
    Result = gen_server:call(Pid, {'readLine:', [100]}, 5000),
    ?assertEqual(nil, Result),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

%%% ============================================================================
%%% exitCode — nil while running
%%% ============================================================================

exitCode_nil_while_running_test() ->
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs
    }),
    ?assertEqual(nil, gen_server:call(Pid, {exitCode, []})),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

%%% ============================================================================
%%% exitCode — integer after exit
%%% ============================================================================

exitCode_integer_after_exit_test() ->
    {TrueExe, TrueArgs} = true_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => TrueExe,
        args => TrueArgs
    }),
    %% readLine blocks until EOF (process exit), then returns nil
    Eof = gen_server:call(Pid, {readLine, []}, 5000),
    ?assertEqual(nil, Eof),
    %% Exit event has been processed by now
    ?assertEqual(0, gen_server:call(Pid, {exitCode, []})),
    gen_server:stop(Pid).

%%% ============================================================================
%%% close — ends the program and the server (BT-7379)
%%% ============================================================================

%% Its server stays for the output and the exit code, until `close`. The port is
%% closed by then, as in a server that the code before BT-7379 closed.
close_ends_the_server_of_a_program_that_has_ended_test() ->
    {EchoExe, EchoArgs} = echo_cmd(<<"bye">>),
    {ok, Pid} = beamtalk_subprocess:start(#{executable => EchoExe, args => EchoArgs}),
    ?assertEqual({beamtalk_string, <<"bye">>}, gen_server:call(Pid, {readLine, []}, 5000)),
    ?assertEqual(nil, gen_server:call(Pid, {readLine, []}, 5000)),
    ?assertEqual(0, gen_server:call(Pid, {exitCode, []})),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

close_answers_the_waiting_readers_test() ->
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs
    }),
    %% Sent in order from one process, so both wait when `close` comes.
    Out = gen_server:send_request(Pid, {readLine, []}),
    Err = gen_server:send_request(Pid, {'readStderrLine:', [60000]}),
    ok = beamtalk_subprocess_test_helpers:close(Pid),
    ?assertEqual({reply, nil}, gen_server:receive_response(Out, 1000)),
    ?assertEqual({reply, nil}, gen_server:receive_response(Err, 1000)).

%% A stream that somebody still reads ends when the server is gone.
close_ends_a_stream_that_is_being_read_test() ->
    {ShExe, ShArgs} = shell_cmd(multiline_script()),
    {ok, Pid} = beamtalk_subprocess:start(#{executable => ShExe, args => ShArgs}),
    #{generator := Next} = gen_server:call(Pid, {lines, []}),
    {{beamtalk_string, <<"alpha">>}, Rest} = Next(),
    ok = beamtalk_subprocess_test_helpers:close(Pid),
    ?assertEqual(done, Rest()).

%% What a send answers after the end, in the sender.
after_end_answers_test() ->
    Reads = [readLine, 'readLine:', readStderrLine, 'readStderrLine:'],
    [?assertEqual({ok, nil}, beamtalk_subprocess:'__beamtalk_after_end'(S)) || S <- Reads],
    [
        begin
            {ok, #{generator := Next}} = beamtalk_subprocess:'__beamtalk_after_end'(S),
            ?assertEqual(done, Next())
        end
     || S <- [lines, stderrLines]
    ],
    [
        begin
            ?assertEqual({ok, nil}, Mod:'__beamtalk_after_end'(close)),
            ?assertMatch(
                {error, #beamtalk_error{kind = port_closed, class = Class}},
                Mod:'__beamtalk_after_end'('writeLine:')
            ),
            ?assertMatch(
                {error, #beamtalk_error{kind = actor_dead, class = Class}},
                Mod:'__beamtalk_after_end'(exitCode)
            ),
            ?assertEqual(none, Mod:'__beamtalk_after_end'(printString))
        end
     || {Mod, Class} <- [
            {beamtalk_subprocess, 'Subprocess'},
            {beamtalk_reactive_subprocess, 'ReactiveSubprocess'}
        ]
    ].

%% Many programs, half of them still running, leave no process behind.
closed_programs_leave_no_processes_test_() ->
    [
        {atom_to_list(Mod), fun() -> closed_programs_leave_no_processes(Mod) end}
     || Mod <- [beamtalk_subprocess, beamtalk_reactive_subprocess]
    ].

closed_programs_leave_no_processes(Mod) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Nobody = #beamtalk_object{
        class = 'Nobody', class_mod = nobody, pid = spawn(fun() -> ok end)
    },
    Programs = 20,
    Run = fun(N) ->
        {Exe, Args} =
            case N rem 2 of
                0 -> sleep_cmd();
                1 -> true_cmd()
            end,
        {ok, Pid} = Mod:start((base_config(Mod, Exe, Nobody))#{args => Args}),
        N rem 2 =:= 1 andalso
            beamtalk_test_wait:until(fun() -> gen_server:call(Pid, {exitCode, []}) =:= 0 end),
        nil = gen_server:call(Pid, {close, []})
    end,
    %% Whatever the first one starts for good is not counted.
    Run(0),
    Before = erlang:system_info(process_count),
    lists:foreach(Run, lists:seq(1, Programs)),
    %% Others on the node come and go, but not as many as there were programs.
    beamtalk_test_wait:until(fun() ->
        erlang:system_info(process_count) - Before < Programs div 4
    end).

%%% ============================================================================
%%% readStderrLine — blocks until data, returns nil at EOF
%%% ============================================================================

readStderrLine_returns_nil_at_eof_test() ->
    {ShExe, ShArgs} = shell_cmd(stderr_echo_script()),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => ShExe,
        args => ShArgs
    }),
    Line = gen_server:call(Pid, {readStderrLine, []}, 5000),
    ?assertEqual({beamtalk_string, <<"err">>}, Line),
    %% Second call: process exited, buffer drained — must return nil
    Eof = gen_server:call(Pid, {readStderrLine, []}, 5000),
    ?assertEqual(nil, Eof),
    gen_server:stop(Pid).

%%% ============================================================================
%%% readStderrLine — timeout returns nil
%%% ============================================================================

readStderrLine_timeout_returns_nil_test() ->
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs
    }),
    Result = gen_server:call(Pid, {'readStderrLine:', [100]}, 5000),
    ?assertEqual(nil, Result),
    ok = beamtalk_subprocess_test_helpers:close(Pid).

%%% ============================================================================
%%% readStderrLine — stdout and stderr are independent
%%% ============================================================================

stdout_and_stderr_are_independent_test() ->
    {ShExe, ShArgs} = shell_cmd(stdout_stderr_script()),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => ShExe,
        args => ShArgs
    }),
    %% Read from stdout — should get "out", not "err"
    StdoutLine = gen_server:call(Pid, {readLine, []}, 5000),
    ?assertEqual({beamtalk_string, <<"out">>}, StdoutLine),
    %% Read from stderr — should get "err", not "out"
    StderrLine = gen_server:call(Pid, {readStderrLine, []}, 5000),
    ?assertEqual({beamtalk_string, <<"err">>}, StderrLine),
    %% Both channels now at EOF
    ?assertEqual(nil, gen_server:call(Pid, {readLine, []}, 5000)),
    ?assertEqual(nil, gen_server:call(Pid, {readStderrLine, []}, 5000)),
    gen_server:stop(Pid).

%%% ============================================================================
%%% lines — Stream yields correct sequence
%%% ============================================================================

lines_stream_yields_correct_sequence_test() ->
    {ShExe, ShArgs} = shell_cmd(multiline_script()),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => ShExe,
        args => ShArgs
    }),
    Stream = gen_server:call(Pid, {lines, []}),
    Lines = beamtalk_stream:asList(Stream),
    ?assertEqual(
        [
            {beamtalk_string, <<"alpha">>},
            {beamtalk_string, <<"beta">>},
            {beamtalk_string, <<"gamma">>}
        ],
        Lines
    ),
    gen_server:stop(Pid).

%%% ============================================================================
%%% fast-exit stderr race regression
%%% ============================================================================

%% Regression test for the port closure race: a fast-exiting process that writes
%% only to stderr must not lose data. Without this guard the reaper can send
%% the exit event before the reader thread has finished flushing stderr data.
fast_exit_stderr_data_not_lost_test_() ->
    %% Run 50 times: pre-fix failure rate was ~20%, giving (0.8)^50 < 0.001% false-pass chance.
    [
        begin
            {ShExe, ShArgs} = shell_cmd(stderr_echo_script()),
            {ok, Pid} = beamtalk_subprocess:start(#{executable => ShExe, args => ShArgs}),
            Line = gen_server:call(Pid, {readStderrLine, []}, 5000),
            gen_server:stop(Pid),
            ?_assertEqual({beamtalk_string, <<"err">>}, Line)
        end
     || _ <- lists:seq(1, 50)
    ].

%%% ============================================================================
%%% stderrLines — Stream yields correct sequence
%%% ============================================================================

stderrLines_stream_yields_correct_sequence_test() ->
    {ShExe, ShArgs} = shell_cmd(multiline_stderr_script()),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => ShExe,
        args => ShArgs
    }),
    Stream = gen_server:call(Pid, {stderrLines, []}),
    Lines = beamtalk_stream:asList(Stream),
    ?assertEqual(
        [{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}, {beamtalk_string, <<"c">>}], Lines
    ),
    gen_server:stop(Pid).

%%% ============================================================================
%%% dispatch — open returns Result ok (ADR 0060)
%%% No dispatch/3 FFI shim: Result wrapping is handled by the Beamtalk class
%%% method. Equivalent coverage: SubprocessTest>>testSpawnAndReadLine in BUnit.
%%% ============================================================================

%%% ============================================================================
%%% validate_config — error paths
%%% ============================================================================

validate_config_missing_executable_test() ->
    {error, #beamtalk_error{
        kind = type_error,
        class = 'Subprocess',
        selector = 'spawnWith:',
        hint = {beamtalk_string, <<"Missing required config key: executable">>}
    }} =
        beamtalk_subprocess:start(#{}).

validate_config_non_binary_executable_test() ->
    {error, #beamtalk_error{
        kind = type_error,
        class = 'Subprocess',
        selector = 'spawnWith:',
        hint = {beamtalk_string, <<"Config key executable must be a String">>}
    }} =
        beamtalk_subprocess:start(#{executable => 42}).

validate_config_non_binary_args_test() ->
    {EchoExe, _} = echo_cmd(<<"test">>),
    {error, #beamtalk_error{
        kind = type_error,
        class = 'Subprocess',
        selector = 'spawnWith:',
        hint = {beamtalk_string, <<"Config key args must be a List of Strings">>}
    }} =
        beamtalk_subprocess:start(#{executable => EchoExe, args => [123]}).

validate_config_non_map_env_test() ->
    {EchoExe, _} = echo_cmd(<<"test">>),
    {error, #beamtalk_error{
        kind = type_error,
        class = 'Subprocess',
        selector = 'spawnWith:',
        hint = {beamtalk_string, <<"Config key env must be a Dictionary">>}
    }} =
        beamtalk_subprocess:start(#{executable => EchoExe, args => [], env => 42}).

validate_config_non_binary_dir_test() ->
    {EchoExe, _} = echo_cmd(<<"test">>),
    {error, #beamtalk_error{
        kind = type_error,
        class = 'Subprocess',
        selector = 'spawnWith:',
        hint = {beamtalk_string, <<"Config key dir must be a String">>}
    }} =
        beamtalk_subprocess:start(#{executable => EchoExe, args => [], dir => 42}).

%%% ============================================================================
%%% dir — sets working directory
%%% ============================================================================

dir_sets_working_directory_test() ->
    case os:type() of
        {unix, _} ->
            {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
            {ShExe, ShArgs} = shell_cmd(<<"pwd">>),
            {ok, Pid} = beamtalk_subprocess:start(#{
                executable => ShExe,
                args => ShArgs,
                dir => TmpDir
            }),
            Line = gen_server:call(Pid, {readLine, []}, 5000),
            ?assertNotEqual(nil, Line),
            {beamtalk_string, RawLine} = Line,
            ?assert(binary:match(RawLine, TmpDir) =/= nomatch),
            gen_server:stop(Pid);
        {win32, _} ->
            ok
    end.

dir_with_env_sets_both_test() ->
    case os:type() of
        {unix, _} ->
            {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
            {ShExe, ShArgs} = shell_cmd(<<"echo $BT_TEST_DIR; pwd">>),
            {ok, Pid} = beamtalk_subprocess:start(#{
                executable => ShExe,
                args => ShArgs,
                env => #{<<"BT_TEST_DIR">> => <<"hello_dir">>},
                dir => TmpDir
            }),
            EnvLine = gen_server:call(Pid, {readLine, []}, 5000),
            ?assertEqual({beamtalk_string, <<"hello_dir">>}, EnvLine),
            DirLine = gen_server:call(Pid, {readLine, []}, 5000),
            ?assertNotEqual(nil, DirLine),
            {beamtalk_string, RawDirLine} = DirLine,
            ?assert(binary:match(RawDirLine, TmpDir) =/= nomatch),
            gen_server:stop(Pid);
        {win32, _} ->
            ok
    end.

%%% ============================================================================
%%% validate_config — Beamtalk Array coercion
%%% ============================================================================

validate_config_beamtalk_array_coercion_test() ->
    {EchoExe, EchoArgs} = echo_cmd(<<"hello">>),
    %% Beamtalk Array tagged map should be coerced to a plain list
    BtArray = beamtalk_array:from_list(EchoArgs),
    {ok, Pid} = beamtalk_subprocess:start(#{
        executable => EchoExe,
        args => BtArray
    }),
    Line = gen_server:call(Pid, {readLine, []}, 5000),
    ?assertEqual({beamtalk_string, <<"hello">>}, Line),
    gen_server:stop(Pid).

%% BT-5860: a bare 2-tuple call and a port/timeout message after an authored
%% 3-tuple call run with no author. Fail without the clears in handle_call/3
%% and handle_info/2.
call_without_context_drops_session_author_test() ->
    State = #{exit_code => 3},
    try
        {reply, 3, _} =
            beamtalk_subprocess:handle_call(
                {exitCode, [], #{author => <<"alice">>}}, self(), State
            ),
        ?assertEqual(
            {<<"alice">>, human}, beamtalk_refactor_support:current_author_context()
        ),
        {reply, 3, _} = beamtalk_subprocess:handle_call({exitCode, []}, self(), State),
        ?assertEqual({<<"repl">>, human}, beamtalk_refactor_support:current_author_context())
    after
        ok = beamtalk_actor:clear_propagated_author()
    end.

info_drops_session_author_test() ->
    State = #{},
    try
        beamtalk_actor:restore_propagated_ctx(#{author => <<"alice">>}),
        ?assertEqual(
            {<<"alice">>, human}, beamtalk_refactor_support:current_author_context()
        ),
        {noreply, _} = beamtalk_subprocess:handle_info(some_unexpected_message, State),
        ?assertEqual({<<"repl">>, human}, beamtalk_refactor_support:current_author_context())
    after
        ok = beamtalk_actor:clear_propagated_author()
    end.

%%% ============================================================================
%%% BT-6788: the caller of `open` dies while it waits
%%% ============================================================================

%% `Subprocess` starts its server linked to the caller, so killing the caller
%% ends the server and with it the program. The stand-in holds the helper's
%% answer back, so the caller is still waiting when it is killed.
caller_killed_while_waiting_leaves_no_program_test_() ->
    case os:type() of
        {unix, _} -> fun caller_killed_while_waiting_leaves_no_program/0;
        {win32, _} -> []
    end.

caller_killed_while_waiting_leaves_no_program() ->
    Dir = beamtalk_test_fs:tmp_dir("bt6788"),
    Gate = filename:join(Dir, "gate"),
    PidFile = filename:join(Dir, "pids"),
    Helper = beamtalk_subprocess_test_helpers:gated_helper(Gate),
    try
        beamtalk_subprocess_test_helpers:with_exec_binary(Helper, fun() ->
            {Exe, Args} = shell_cmd(
                beamtalk_subprocess_test_helpers:program_recording_pids(PidFile)
            ),
            {Caller, CallerRef} = spawn_monitor(fun() ->
                beamtalk_subprocess:openClean(Exe, Args, #{}, <<"/">>)
            end),
            Programs = beamtalk_test_wait:value(
                fun() -> beamtalk_subprocess_test_helpers:recorded_pids(PidFile) end, 5000
            ),
            exit(Caller, kill),
            ?awaitMessage({'DOWN', CallerRef, process, Caller, killed}),
            ok = file:write_file(Gate, <<>>),
            beamtalk_test_wait:until(fun() ->
                not lists:any(fun beamtalk_subprocess_test_helpers:os_alive/1, Programs)
            end)
        end)
    after
        _ = file:write_file(Gate, <<>>),
        file:del_dir_r(Dir)
    end.

%%% ============================================================================
%%% BT-6882, BT-6730: the answer to a start
%%% ============================================================================

confirm(Answer) ->
    Port = make_ref(),
    self() ! {Port, {data, term_to_binary(Answer)}},
    beamtalk_subprocess_port:confirm_start('Subprocess', Port, 0, #{executable => <<"prog">>}).

message_of({error, #beamtalk_error{kind = runtime_error, message = Message}}) ->
    beamtalk_text:unwrap_or_raise(Message, t, t, t).

contains(Text, Part) ->
    binary:match(Text, Part) =/= nomatch.

confirm_start_started_test() ->
    ?assertEqual(ok, confirm({started, 0})).

confirm_start_failed_names_program_and_reason_test() ->
    Result = confirm({start_failed, 0, not_found, <<"program not found">>}),
    ?assert(contains(message_of(Result), <<"cannot start 'prog': program not found">>)),
    ?assertMatch(
        {error, #beamtalk_error{details = #{program := <<"prog">>, reason := not_found}}},
        Result
    ).

%% A binary too old to know `start` refuses it: that is an error, and the
%% caller never carries on as if the child had started.
confirm_start_refused_by_an_old_binary_test() ->
    Result = confirm({error, 0, start, <<"unknown command: start">>}),
    ?assert(contains(message_of(Result), <<"out of date">>)).

confirm_start_unexpected_answer_test() ->
    ?assert(contains(message_of(confirm({stdout, 0, <<>>})), <<"unexpected answer">>)).

confirm_start_unanswered_test() ->
    Result = beamtalk_subprocess_port:confirm_start(
        'Subprocess', make_ref(), 0, #{executable => <<"prog">>}, 0
    ),
    ?assert(contains(message_of(Result), <<"did not answer">>)).

%%% ============================================================================
%%% BT-6883: the helper dies, or stops reading, around a command
%%% ============================================================================

%% Each way a write to a dead helper can go (Unix only: the stand-ins are shell
%% scripts). `gone`: the port has closed, so `port_command` raises `badarg`.
%% `deaf`: the helper has closed its input, so the write ends the port with
%% `epipe` and no exit status. `reads`: the helper takes the command and exits.
helper_dies_before_starting_test_() ->
    case os:type() of
        {unix, _} ->
            [
                {atom_to_list(Mod) ++ ", " ++ atom_to_list(How), fun() ->
                    helper_dies_before_starting(Mod, How)
                end}
             || Mod <- [beamtalk_subprocess, beamtalk_reactive_subprocess],
                How <- [gone, deaf, reads]
            ];
        {win32, _} ->
            []
    end.

helper_dies_before_starting(Mod, How) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Flag = filename:join(beamtalk_test_fs:tmp_dir("bt6883"), "deaf"),
    Nobody = #beamtalk_object{class = 'Nobody', class_mod = nobody, pid = self()},
    Config = base_config(Mod, <<"/bin/cat">>, Nobody),
    {Body, AwaitReady} =
        case How of
            gone ->
                {"exit 3", fun(Port) ->
                    beamtalk_test_wait:until(fun() -> erlang:port_info(Port) =:= undefined end)
                end};
            deaf ->
                {
                    ["exec 0<&-; : > '", Flag, "'; exec sleep 5"],
                    fun(_Port) -> beamtalk_subprocess_test_helpers:await_deaf(Flag) end
                };
            reads ->
                {"head -c 4 >/dev/null; exit 3", fun(_Port) -> ok end}
        end,
    %% Holds the command back until the helper is in the state under test.
    meck:new(beamtalk_exec_port, [passthrough]),
    meck:expect(beamtalk_exec_port, start_child, fun(Port, Id, Exe, Args, Options) ->
        ok = AwaitReady(Port),
        meck:passthrough([Port, Id, Exe, Args, Options])
    end),
    Old = process_flag(trap_exit, true),
    try
        Result = beamtalk_subprocess_test_helpers:with_exec_binary(
            beamtalk_subprocess_test_helpers:script(Body), fun() -> Mod:start_link(Config) end
        ),
        ?assert(
            contains(message_of(Result), <<"beamtalk-exec exited before starting the process">>)
        ),
        assert_no_port_message()
    after
        process_flag(trap_exit, Old),
        meck:unload(beamtalk_exec_port),
        file:del_dir_r(filename:dirname(Flag))
    end.

%% The server's own exit reaches a caller that traps exits; nothing from the
%% port does.
assert_no_port_message() ->
    receive
        {'EXIT', Server, _} when is_pid(Server) -> assert_no_port_message();
        {'EXIT', Port, _} = Stray when is_port(Port) -> error({stray_message, Stray});
        {Port, _} = Stray when is_port(Port) -> error({stray_message, Stray})
    after 0 -> ok
    end.

%% A helper that stops reading once the program has started: the `writeLine:`
%% that finds out is answered `port_closed`, and the actor lives.
helper_dies_before_a_write_test_() ->
    case os:type() of
        {unix, _} ->
            [
                {atom_to_list(Mod), fun() -> helper_dies_before_a_write(Mod) end}
             || Mod <- [beamtalk_subprocess, beamtalk_reactive_subprocess]
            ];
        {win32, _} ->
            []
    end.

helper_dies_before_a_write(Mod) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Dir = beamtalk_test_fs:tmp_dir("bt6883"),
    Flag = filename:join(Dir, "deaf"),
    Answer = filename:join(Dir, "answer"),
    Started = term_to_binary({started, 0}),
    ok = file:write_file(Answer, [<<(byte_size(Started)):32>>, Started]),
    Nobody = #beamtalk_object{
        class = 'Nobody', class_mod = nobody, pid = spawn(fun() -> ok end)
    },
    Helper = beamtalk_subprocess_test_helpers:script(
        ["head -c 4 >/dev/null; cat '", Answer, "'; exec 0<&-; : > '", Flag, "'; exec sleep 5"]
    ),
    try
        beamtalk_subprocess_test_helpers:with_exec_binary(Helper, fun() ->
            {ok, Pid} = Mod:start(base_config(Mod, <<"/bin/cat">>, Nobody)),
            ok = beamtalk_subprocess_test_helpers:await_deaf(Flag),
            ?assertMatch(
                {error, #beamtalk_error{kind = port_closed}},
                gen_server:call(Pid, {'writeLine:', [<<"x">>]})
            ),
            ?assert(is_process_alive(Pid)),
            beamtalk_test_proc:stop(Pid)
        end)
    after
        file:del_dir_r(Dir)
    end.

%% `spawnWith:` hands both servers Beamtalk values as they are.
spawn_with_config_is_validated_test_() ->
    case os:type() of
        {unix, _} ->
            [
                {atom_to_list(Mod), fun() -> spawn_with_config_is_validated(Mod) end}
             || Mod <- [beamtalk_subprocess, beamtalk_reactive_subprocess]
            ];
        {win32, _} ->
            []
    end.

spawn_with_config_is_validated(Mod) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Nobody = #beamtalk_object{class = 'Nobody', class_mod = nobody, pid = self()},
    String = beamtalk_primitive:string_from_binary(<<"/bin/cat">>),
    Base = base_config(Mod, String, Nobody),
    {ok, Pid} = Mod:start(Base),
    beamtalk_test_proc:stop(Pid),
    [
        ?assertMatch({error, #beamtalk_error{kind = type_error}}, Mod:start(Config))
     || Config <- [
            maps:remove(executable, Base),
            Base#{executable => 42},
            Base#{args => 42},
            Base#{dir => 42},
            Base#{env => 42},
            Base#{cleanEnv => 42},
            Base#{env => #{}, cleanEnv => #{}}
        ]
    ].

clean_env_with_env_is_refused_test() ->
    Config = #{executable => <<"env">>, env => #{}, cleanEnv => #{}},
    ?assertMatch(
        {error, #beamtalk_error{kind = type_error}}, beamtalk_subprocess:start(Config)
    ).

base_config(beamtalk_subprocess, Executable, _Notify) ->
    #{executable => Executable};
base_config(beamtalk_reactive_subprocess, Executable, Notify) ->
    #{executable => Executable, notify => Notify}.

%% BT-6933: an ignored key leaves its option off, and `clean_env` ignored is a
%% child with the whole environment.
spawn_with_unknown_key_is_refused_test_() ->
    [
        {atom_to_list(Mod) ++ ", " ++ Name, fun() -> unknown_key_refused(Mod, Extra, Key, Near) end}
     || Mod <- [beamtalk_subprocess, beamtalk_reactive_subprocess],
        {Name, Extra, Key, Near} <- [
            {"clean_env", #{clean_env => #{}}, "#clean_env", "#cleanEnv"},
            {"misspelt cleanEnv", #{cleanEnvv => #{}}, "#cleanEnvv", "#cleanEnv"},
            {"misspelt dir", #{dri => <<"/">>}, "#dri", "#dir"},
            {"String key", #{<<"cleanEnv">> => #{}}, "\"cleanEnv\"", "#cleanEnv"}
        ]
    ].

unknown_key_refused(Mod, Extra, Key, Near) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Nobody = #beamtalk_object{class = 'Nobody', class_mod = nobody, pid = self()},
    Config = maps:merge(base_config(Mod, <<"/bin/cat">>, Nobody), Extra),
    {error, Err} = Mod:start(Config),
    ?assertMatch(#beamtalk_error{kind = argument_error, selector = 'spawnWith:'}, Err),
    {beamtalk_string, Message} = Err#beamtalk_error.message,
    ?assertNotEqual(nomatch, string:find(Message, "`" ++ Key ++ "`")),
    ?assertNotEqual(nomatch, string:find(Message, "mean `" ++ Near ++ "`?")).

%% `notify` is `ReactiveSubprocess`'s alone, and a misspelt `executable` is
%% named rather than reported as missing.
spawn_with_key_of_neither_class_is_named_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    Nobody = #beamtalk_object{class = 'Nobody', class_mod = nobody, pid = self()},
    ?assertMatch(
        {error, #beamtalk_error{kind = argument_error}},
        beamtalk_subprocess:start(#{executable => <<"/bin/cat">>, notify => Nobody})
    ),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} =
        beamtalk_subprocess:start(#{executble => <<"/bin/cat">>}),
    ?assertNotEqual(nomatch, string:find(Message, "mean `#executable`?")).

%% BT-6933: a server that crashes while starting names why in the message.
open_names_why_the_server_did_not_start_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% `with_exec_binary/2` removes the directory.
    Missing = filename:join(beamtalk_test_fs:tmp_dir("bt6933"), "beamtalk-exec"),
    %% No execute bit: `open_port/2` raises `eacces` in `init/1`.
    ok = file:write_file(Missing, <<>>),
    #{'isOk' := false, 'errReason' := Error} =
        beamtalk_subprocess_test_helpers:with_exec_binary(Missing, fun() ->
            beamtalk_subprocess:open(<<"cat">>, [])
        end),
    #{error := #beamtalk_error{kind = runtime_error, message = {beamtalk_string, Message}}} =
        Error,
    ?assertNotEqual(nomatch, string:find(Message, "Failed to start subprocess: eacces")),
    %% The reason is the error alone, without the stack trace (BT-6835).
    ?assertEqual(eacces, beamtalk_exception_handler:dispatch('reason', [], Error)).

%%% ============================================================================
%%% BT-6770: what `writeLine:` writes is not in the caller's failure
%%% ============================================================================

-define(PLANTED, "zqxv-planted-line").

write_line_failure_hides_the_data_test_() ->
    [
        {atom_to_list(Class) ++ ", " ++ atom_to_list(How), fun() ->
            failed_write(Class, Mod, How)
        end}
     || {Class, Mod} <- [
            {'Subprocess', beamtalk_subprocess},
            {'ReactiveSubprocess', beamtalk_reactive_subprocess}
        ],
        How <- [dead, dying, stuck]
    ].

failed_write(Class, Mod, How) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {Exe, Args} = cat_cmd(),
    Nobody = #beamtalk_object{class = 'Nobody', class_mod = nobody, pid = spawn(fun() -> ok end)},
    {ok, Pid} = Mod:start((base_config(Mod, Exe, Nobody))#{args => Args}),
    ok = beamtalk_test_wait:sync(Pid),
    case How of
        dead -> gen_server:stop(Pid);
        _ -> sys:suspend(Pid)
    end,
    {Reason, Logged} = beamtalk_test_log:with_capture(fun() ->
        {Caller, MRef} = proc_lib:spawn_opt(
            fun() ->
                Line = {beamtalk_string, <<?PLANTED>>},
                beamtalk_actor:sync_send_known(Pid, Class, 'writeLine:', [Line], timeout_for(How))
            end,
            [monitor]
        ),
        case How of
            dying ->
                beamtalk_test_wait:until(fun() ->
                    process_info(Pid, message_queue_len) =:= {message_queue_len, 1}
                end),
                exit(Pid, kill);
            _ ->
                ok
        end,
        receive
            {'DOWN', MRef, process, Caller, Why} -> {Why, beamtalk_test_log:drain()}
        after 4000 -> error(caller_did_not_exit)
        end
    end),
    exit(Pid, kill),
    ?assertMatch({#{error := #beamtalk_error{selector = 'writeLine:'}}, _}, Reason),
    ?assertNotEqual([], Logged),
    assert_not_planted({Reason, Logged}).

timeout_for(stuck) -> 50;
timeout_for(_) -> infinity.

%% `perform:withArguments:` reaches a native server as a call it does not know;
%% the warning about it must not print the line.
unknown_call_log_hides_the_arguments_test() ->
    Msg = {'perform:withArguments:', ['writeLine:', [<<?PLANTED>>]]},
    lists:foreach(
        fun(Mod) ->
            Logged = beamtalk_test_log:with_capture(fun() ->
                {reply, {error, _}, _} = Mod:handle_call(Msg, self(), #{}),
                beamtalk_test_log:drain()
            end),
            ?assertMatch([_ | _], Logged),
            assert_not_planted(Logged)
        end,
        [beamtalk_subprocess, beamtalk_reactive_subprocess]
    ).

assert_not_planted(Term) ->
    Text = lists:flatten(io_lib:format("~p", [Term])),
    ?assertEqual(nomatch, string:find(Text, ?PLANTED)).

%%% ============================================================================
%%% BT-6768: a supervisor's reports do not hold the environment's values
%%% ============================================================================

init(empty_supervisor) -> {ok, {#{strategy => one_for_one, intensity => 3}, []}}.

supervisor_reports_hide_the_environment_test_() ->
    [
        {atom_to_list(Key), fun() -> supervisor_reports_hide_the_environment(Key) end}
     || Key <- [env, cleanEnv]
    ].

%% Start, crash and restart of a supervised `Subprocess`.
supervisor_reports_hide_the_environment(Key) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {module, _} = code:ensure_loaded('bt@stdlib@subprocess'),
    {Exe, Args} = sleep_cmd(),
    Config = #{executable => Exe, args => Args, Key => #{<<"TOKEN">> => <<"zqxv-planted-env">>}},
    {ok, Sup} = supervisor:start_link(?MODULE, empty_supervisor),
    Spec = #{
        id => child,
        start => {beamtalk_supervisor, start_actor_child, ['bt@stdlib@subprocess', Config]}
    },
    Events = beamtalk_test_log:with_capture(debug, fun() ->
        {ok, Child} = supervisor:start_child(Sup, Spec),
        exit(Child, deliberate_crash),
        beamtalk_test_wait:until(fun() ->
            [{child, New, _, _}] = supervisor:which_children(Sup),
            is_pid(New) andalso New =/= Child
        end),
        beamtalk_test_log:collect(50)
    end),
    ok = beamtalk_test_proc:stop(Sup),
    Labels = [L || #{msg := {report, #{label := {supervisor, L}}}} <- Events],
    ?assertEqual([], [progress, child_terminated] -- Labels),
    Text = fun(Term) -> lists:flatten(io_lib:format("~p", [Term])) end,
    Leaks = [M || #{msg := M} <- Events, string:find(Text(M), "zqxv-planted-env") =/= nomatch],
    ?assertEqual([], [L || {report, #{label := L}} <- Leaks]),
    ?assertEqual([], Leaks).
