%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_reactive_subprocess_tests).

%%% **DDD Context:** runtime

-moduledoc """
EUnit tests for beamtalk_reactive_subprocess gen_server.

Tests cover:
- stdout lines are pushed to the notify actor via cast
- stderr lines are pushed to the notify actor via cast
- exit notification is cast to notify actor after stdout/stderr are flushed
- partial line (no trailing newline) is flushed and pushed on exit
- writeLine: writes data to subprocess stdin and returns nil
- close: terminates the subprocess and marks the port closed
- exitCode: returns nil while running, integer after exit
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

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

-doc "Return platform-appropriate shell script for multi-line stdout.".
multiline_script() ->
    case os:type() of
        {unix, _} -> <<"printf 'alpha\\nbeta\\ngamma\\n'">>;
        {win32, _} -> <<"(echo alpha& echo beta& echo gamma)">>
    end.

-doc "Return platform-appropriate shell script for multi-line stderr.".
multiline_stderr_script() ->
    case os:type() of
        {unix, _} -> <<"printf 'x\\ny\\nz\\n' >&2">>;
        {win32, _} -> <<"(echo x& echo y& echo z)>&2">>
    end.

-doc "Return platform-appropriate shell script for partial line (no newline).".
partial_line_script() ->
    case os:type() of
        {unix, _} -> <<"printf hello">>;
        {win32, _} -> <<"<nul set /p =hello">>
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

-doc "Return platform-appropriate shell script for combined stdout+stderr.".
stdout_stderr_script() ->
    case os:type() of
        {unix, _} -> <<"echo out; echo err >&2">>;
        {win32, _} -> <<"echo out& echo err>&2">>
    end.

%%% ============================================================================
%%% Helper: build a mock notify beamtalk_object backed by a collector process
%%% ============================================================================

%% Start a simple collector process that receives cast messages and stores them.
%% Returns {NotifyObject, CollectorPid}.
make_collector() ->
    Self = self(),
    Pid = spawn_link(fun() -> collector_loop(Self, []) end),
    Obj = #beamtalk_object{
        class = 'MockDelegate',
        class_mod = 'mock_delegate',
        pid = Pid
    },
    {Obj, Pid}.

collector_loop(Owner, Acc) ->
    receive
        %% gen_server:cast/2 sends {'$gen_cast', Msg} to the target process
        %% cast_send sends {cast, Selector, Args, PropCtx} with propagated context
        {'$gen_cast', {cast, Selector, Args, _PropCtx}} ->
            collector_loop(Owner, [{Selector, Args} | Acc]);
        {'$gen_cast', {cast, Selector, Args}} ->
            collector_loop(Owner, [{Selector, Args} | Acc]);
        {get_events, Ref} ->
            Owner ! {events, Ref, lists:reverse(Acc)},
            collector_loop(Owner, Acc);
        stop ->
            ok
    end.

get_events(CollectorPid) ->
    Ref = make_ref(),
    CollectorPid ! {get_events, Ref},
    ?awaitMessage({events, Ref, Events}),
    Events.

wait_for_exit(CollectorPid) ->
    IsExit = fun
        ({'subprocessExit:from:', _}) -> true;
        (_) -> false
    end,
    try
        beamtalk_test_wait:until(
            fun() -> lists:any(IsExit, get_events(CollectorPid)) end, 5000, 20
        )
    catch
        error:{wait_timeout, _} ->
            error({timeout_waiting_for_exit, get_events(CollectorPid)})
    end,
    get_events(CollectorPid).

-doc "Poll until a subprocessLine event with the expected text arrives.".
wait_for_line(CollectorPid, Expected) ->
    IsLine = fun
        ({'subprocessLine:from:', [Line | _]}) -> Line =:= Expected;
        (_) -> false
    end,
    try
        beamtalk_test_wait:until(
            fun() -> lists:any(IsLine, get_events(CollectorPid)) end, 5000, 20
        )
    catch
        error:{wait_timeout, _} ->
            error({timeout_waiting_for_line, Expected, get_events(CollectorPid)})
    end,
    get_events(CollectorPid).

%%% ============================================================================
%%% stdout lines pushed to notify actor
%%% ============================================================================

stdout_lines_pushed_to_notify_test() ->
    {Notify, Collector} = make_collector(),
    {ShExe, ShArgs} = shell_cmd(multiline_script()),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => ShExe,
        args => ShArgs,
        notify => Notify
    }),
    Events = wait_for_exit(Collector),
    Collector ! stop,
    gen_server:stop(Pid),
    LineEvents = [E || {'subprocessLine:from:', _} = E <- Events],
    Lines = [hd(Args) || {'subprocessLine:from:', Args} <- LineEvents],
    ?assertEqual(
        [
            {beamtalk_string, <<"alpha">>},
            {beamtalk_string, <<"beta">>},
            {beamtalk_string, <<"gamma">>}
        ],
        Lines
    ).

%%% ============================================================================
%%% stderr lines pushed to notify actor
%%% ============================================================================

stderr_lines_pushed_to_notify_test() ->
    {Notify, Collector} = make_collector(),
    {ShExe, ShArgs} = shell_cmd(multiline_stderr_script()),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => ShExe,
        args => ShArgs,
        notify => Notify
    }),
    Events = wait_for_exit(Collector),
    Collector ! stop,
    gen_server:stop(Pid),
    StderrEvents = [E || {'subprocessStderrLine:from:', _} = E <- Events],
    Lines = [hd(Args) || {'subprocessStderrLine:from:', Args} <- StderrEvents],
    ?assertEqual(
        [{beamtalk_string, <<"x">>}, {beamtalk_string, <<"y">>}, {beamtalk_string, <<"z">>}], Lines
    ).

%%% ============================================================================
%%% exit notification is cast after data
%%% ============================================================================

exit_notification_cast_after_data_test() ->
    {Notify, Collector} = make_collector(),
    {EchoExe, EchoArgs} = echo_cmd(<<"done">>),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => EchoExe,
        args => EchoArgs,
        notify => Notify
    }),
    Events = wait_for_exit(Collector),
    Collector ! stop,
    gen_server:stop(Pid),
    %% Exit event must appear after stdout line event
    LinePos = first_position('subprocessLine:from:', Events),
    ExitPos = first_position('subprocessExit:from:', Events),
    ?assert(is_integer(LinePos)),
    ?assert(is_integer(ExitPos)),
    ?assert(LinePos < ExitPos),
    %% Exit code should be 0
    [{_, ExitArgs} | _] = [E || {'subprocessExit:from:', _} = E <- Events],
    ?assertEqual(0, hd(ExitArgs)).

first_position(Selector, Events) ->
    first_position(Selector, Events, 0).

first_position(_Selector, [], _N) ->
    not_found;
first_position(Selector, [{Selector, _} | _], N) ->
    N;
first_position(Selector, [_ | Rest], N) ->
    first_position(Selector, Rest, N + 1).

%%% ============================================================================
%%% partial line flushed on exit
%%% ============================================================================

partial_line_flushed_on_exit_test() ->
    {Notify, Collector} = make_collector(),
    {ShExe, ShArgs} = shell_cmd(partial_line_script()),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => ShExe,
        args => ShArgs,
        notify => Notify
    }),
    Events = wait_for_exit(Collector),
    Collector ! stop,
    gen_server:stop(Pid),
    LineEvents = [E || {'subprocessLine:from:', _} = E <- Events],
    Lines = [hd(Args) || {'subprocessLine:from:', Args} <- LineEvents],
    ?assertEqual([{beamtalk_string, <<"hello">>}], Lines).

%%% ============================================================================
%%% writeLine: writes data to stdin and returns nil
%%% ============================================================================

writeLine_writes_and_returns_nil_test() ->
    {CatExe, CatArgs} = cat_cmd(),
    {Notify, Collector} = make_collector(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => CatExe,
        args => CatArgs,
        notify => Notify
    }),
    Result = gen_server:call(Pid, {'writeLine:', [<<"ping">>]}),
    ?assertEqual(nil, Result),
    %% cat echoes back; poll until the line arrives
    Events = wait_for_line(Collector, {beamtalk_string, <<"ping">>}),
    Collector ! stop,
    gen_server:call(Pid, {close, []}),
    gen_server:stop(Pid),
    LineEvents = [E || {'subprocessLine:from:', _} = E <- Events],
    Lines = [hd(Args) || {'subprocessLine:from:', Args} <- LineEvents],
    ?assert(lists:member({beamtalk_string, <<"ping">>}, Lines)).

%%% BT-5259: a write to a dead exec port answers an error; the server stays up.
%% White-box: reads the subprocess server's gen_server state for its port, to kill the port under the server; the port is private.
writeLine_to_dead_port_returns_error_and_keeps_server_up_test() ->
    {CatExe, CatArgs} = cat_cmd(),
    {Notify, Collector} = make_collector(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => CatExe,
        args => CatArgs,
        notify => Notify
    }),
    #{port := Port} = sys:get_state(Pid),
    true = port_close(Port),
    ?assertMatch(
        {error, #beamtalk_error{kind = port_closed, selector = 'writeLine:'}},
        gen_server:call(Pid, {'writeLine:', [<<"x">>]})
    ),
    ?assert(is_process_alive(Pid)),
    ?assertMatch(
        {error, #beamtalk_error{kind = port_closed}},
        gen_server:call(Pid, {'writeLine:', [<<"y">>]})
    ),
    Collector ! stop,
    gen_server:call(Pid, {close, []}),
    gen_server:stop(Pid).

%%% ============================================================================
%%% writeLine: after close returns port_closed error
%%% ============================================================================

writeLine_after_close_returns_error_test() ->
    {Notify, Collector} = make_collector(),
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs,
        notify => Notify
    }),
    ?assertEqual(nil, gen_server:call(Pid, {close, []})),
    %% After close, writeLine: should return {error, #beamtalk_error{}} with kind port_closed
    Reply = gen_server:call(Pid, {'writeLine:', [<<"hello">>]}),
    ?assertMatch({error, #beamtalk_error{kind = port_closed}}, Reply),
    Collector ! stop,
    gen_server:stop(Pid).

%%% ============================================================================
%%% writeLine: raises for the line the exec port drops (BT-5248)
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
        {Notify, Collector} = make_collector(),
        {SleepExe, SleepArgs} = sleep_cmd(),
        {ok, Pid} = beamtalk_reactive_subprocess:start(#{
            executable => SleepExe,
            args => SleepArgs,
            notify => Notify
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
        ?assertEqual(nil, gen_server:call(Pid, {close, []})),
        Queued = [beamtalk_subprocess_test_helpers:await_write_reply() || _ <- lists:seq(1, 8)],
        ?assertEqual(
            lists:duplicate(8, port_closed),
            [K || {error, #beamtalk_error{kind = K}} <- Queued]
        ),
        Collector ! stop,
        gen_server:stop(Pid)
    end}.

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
    {Notify, Collector} = make_collector(),
    {Exe, Args} = beamtalk_subprocess_test_helpers:closed_stdin_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => Exe, args => Args, notify => Notify
    }),
    %% The child prints once its stdin is closed.
    wait_for_line(Collector, {beamtalk_string, <<"closed">>}),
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
    ?assertEqual(nil, gen_server:call(Pid, {close, []})),
    Collector ! stop,
    gen_server:stop(Pid).

%% A writeLine: whose write_stdin raises (the exec port is gone) marks the port
%% closed; callers already parked for an answer must be failed then, or nothing
%% would ever reply to them (BT-5248).
writeLine_failing_write_fails_parked_callers_test() ->
    {Notify, Collector} = make_collector(),
    Port = beamtalk_exec_port:open(),
    beamtalk_exec_port:close(Port),
    Parked = {self(), make_ref()},
    State = beamtalk_subprocess_port:await_write(Parked, #{
        port => Port,
        child_id => 0,
        port_closed => false,
        stdout_pending => <<>>,
        stderr_pending => <<>>,
        notify => Notify,
        self_ref => nil
    }),
    {reply, {error, #beamtalk_error{kind = port_closed}}, NewState} =
        beamtalk_reactive_subprocess:handle_call(
            {'writeLine:', [<<"x">>]}, {self(), make_ref()}, State
        ),
    {_, Ref} = Parked,
    receive
        {Ref, {error, #beamtalk_error{kind = port_closed}}} -> ok
    after 1000 -> error(parked_caller_not_answered)
    end,
    ?assertEqual(true, maps:get(port_closed, NewState)),
    ?assertEqual(0, queue:len(maps:get(stdin_waiters, NewState))),
    Collector ! stop.

%%% ============================================================================
%%% close: terminates subprocess interaction
%%% ============================================================================

close_terminates_subprocess_test() ->
    {Notify, Collector} = make_collector(),
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs,
        notify => Notify
    }),
    ?assertEqual(nil, gen_server:call(Pid, {exitCode, []})),
    ?assertEqual(nil, gen_server:call(Pid, {close, []})),
    %% Second close is idempotent
    ?assertEqual(nil, gen_server:call(Pid, {close, []})),
    Collector ! stop,
    gen_server:stop(Pid).

%%% ============================================================================
%%% exitCode: nil while running, integer after exit
%%% ============================================================================

exitCode_nil_while_running_test() ->
    {Notify, Collector} = make_collector(),
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs,
        notify => Notify
    }),
    ?assertEqual(nil, gen_server:call(Pid, {exitCode, []})),
    gen_server:call(Pid, {close, []}),
    Collector ! stop,
    gen_server:stop(Pid).

exitCode_integer_after_exit_test() ->
    {Notify, Collector} = make_collector(),
    {TrueExe, TrueArgs} = true_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => TrueExe,
        args => TrueArgs,
        notify => Notify
    }),
    _Events = wait_for_exit(Collector),
    ExitCode = gen_server:call(Pid, {exitCode, []}),
    Collector ! stop,
    gen_server:stop(Pid),
    ?assertEqual(0, ExitCode).

%%% ============================================================================
%%% stdout and stderr are delivered independently
%%% ============================================================================

stdout_and_stderr_independent_test() ->
    {Notify, Collector} = make_collector(),
    {ShExe, ShArgs} = shell_cmd(stdout_stderr_script()),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => ShExe,
        args => ShArgs,
        notify => Notify
    }),
    Events = wait_for_exit(Collector),
    Collector ! stop,
    gen_server:stop(Pid),
    StdoutLines = [hd(A) || {'subprocessLine:from:', A} <- Events],
    StderrLines = [hd(A) || {'subprocessStderrLine:from:', A} <- Events],
    ?assertEqual([{beamtalk_string, <<"out">>}], StdoutLines),
    ?assertEqual([{beamtalk_string, <<"err">>}], StderrLines).

%%% ============================================================================
%%% beamtalk_subprocess_port: split_lines
%%% ============================================================================

split_lines_partial_remainder_test() ->
    ?assertEqual(
        {[<<"a">>, <<"b">>], <<"c">>},
        beamtalk_subprocess_port:split_lines(<<"a\nb\nc">>)
    ).

split_lines_strips_cr_test() ->
    ?assertEqual(
        {[<<"hello">>], <<>>},
        beamtalk_subprocess_port:split_lines(<<"hello\r\n">>)
    ).

split_lines_strips_cr_multiple_test() ->
    ?assertEqual(
        {[<<"a">>, <<"b">>, <<"c">>], <<>>},
        beamtalk_subprocess_port:split_lines(<<"a\r\nb\r\nc\r\n">>)
    ).

%%% ============================================================================
%%% beamtalk_subprocess_port: flush_and_collect
%%% ============================================================================

flush_and_collect_combines_pending_and_data_test() ->
    ?assertEqual(
        {[<<"helloworld">>], <<>>},
        beamtalk_subprocess_port:flush_and_collect(<<"hello">>, <<"world\n">>)
    ).

flush_and_collect_partial_result_test() ->
    ?assertEqual(
        {[<<"hello">>], <<"world">>},
        beamtalk_subprocess_port:flush_and_collect(<<"hel">>, <<"lo\nworld">>)
    ).

%%% ============================================================================
%%% Additional coverage — class-side constructor type errors (ADR 0101)
%%% ============================================================================

open_args_notify_type_error_test() ->
    %% open/3 guard requires is_binary(Command); passing an atom fails it and
    %% raises a structured type_error (called via FFI from the native: facade).
    ?assertBtError(
        type_error,
        beamtalk_reactive_subprocess:open(
            not_a_binary,
            [],
            #beamtalk_object{class = 'MockNotify', class_mod = 'mock', pid = self()}
        )
    ).

open_args_env_dir_notify_type_error_test() ->
    %% open/5 guard requires is_binary(Command); passing an atom fails it.
    ?assertBtError(
        type_error,
        beamtalk_reactive_subprocess:open(
            not_a_binary,
            [],
            #{},
            <<"/dir">>,
            #beamtalk_object{class = 'MockNotify', class_mod = 'mock', pid = self()}
        )
    ).

%% BT-4236: a spawn failure keeps the supervisor's term as `details.reason`.
open_start_failure_keeps_reason_test() ->
    meck:new(beamtalk_reactive_subprocess_sup, [passthrough]),
    meck:expect(beamtalk_reactive_subprocess_sup, start_child, fun(_Config) ->
        {error, {spawn_failed, enoent}}
    end),
    try
        R = beamtalk_reactive_subprocess:open(
            <<"echo">>,
            [],
            #beamtalk_object{class = 'MockNotify', class_mod = 'mock', pid = self()}
        ),
        ?assertMatch(
            #{
                'isOk' := false,
                'errReason' := #{
                    error := #beamtalk_error{
                        kind = runtime_error, details = #{reason := {spawn_failed, enoent}}
                    }
                }
            },
            R
        )
    after
        meck:unload(beamtalk_reactive_subprocess_sup)
    end.

%% Before the runtime has started the supervisor, or once it is stopping, the
%% start is a structured error, not a bare `noproc`.
open_without_its_supervisor_is_an_error_result_test() ->
    meck:new(beamtalk_reactive_subprocess_sup, [passthrough]),
    %% The real `noproc` of a supervisor that is not there.
    meck:expect(beamtalk_reactive_subprocess_sup, start_child, fun(Config) ->
        supervisor:start_child(bt6882_no_such_supervisor, [Config])
    end),
    try
        R = beamtalk_reactive_subprocess:open(
            <<"echo">>,
            [],
            #beamtalk_object{class = 'MockNotify', class_mod = 'mock', pid = self()}
        ),
        ?assertMatch(
            #{
                'isOk' := false,
                'errReason' := #{
                    error := #beamtalk_error{
                        kind = runtime_error,
                        selector = 'open:args:notify:',
                        details = #{reason := supervisor_not_running}
                    }
                }
            },
            R
        )
    after
        meck:unload(beamtalk_reactive_subprocess_sup)
    end.

%%% ============================================================================
%%% Additional coverage — handle_call/3 DNU path
%%% ============================================================================

unknown_tuple_call_returns_dnu_error_test() ->
    %% Covers handle_call's DNU path for a well-formed {Selector, Args} tuple
    %% (lines 233, 236, 241–242, 244–246, 249): selector branch of the Meta case
    %% and selector branch of the Err1 case both fire.
    {Notify, Collector} = make_collector(),
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs,
        notify => Notify
    }),
    Reply = gen_server:call(Pid, {unknown_selector, []}),
    ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Reply),
    gen_server:call(Pid, {close, []}),
    Collector ! stop,
    gen_server:stop(Pid).

unknown_plain_call_returns_dnu_error_test() ->
    %% Covers the _ branches of both case expressions in handle_call's DNU path
    %% (lines 238 and 247): a non-{atom, list} message exercises the fallback
    %% #{message_kind => unknown_call} and bare Err0 arms.
    {Notify, Collector} = make_collector(),
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs,
        notify => Notify
    }),
    Reply = gen_server:call(Pid, plain_unknown_atom),
    ?assertMatch({error, #beamtalk_error{kind = does_not_understand}}, Reply),
    gen_server:call(Pid, {close, []}),
    Collector ! stop,
    gen_server:stop(Pid).

%%% ============================================================================
%%% Additional coverage — handle_cast/2 and handle_info/2 catch-alls
%%% ============================================================================

handle_cast_ignored_test() ->
    %% Covers handle_cast/2 (line 254): casts are silently ignored and the
    %% gen_server stays alive.
    {Notify, Collector} = make_collector(),
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs,
        notify => Notify
    }),
    gen_server:cast(Pid, ignored_cast_message),
    %% Follow up with a synchronous call to ensure the cast was processed.
    ?assertEqual(nil, gen_server:call(Pid, {exitCode, []})),
    ?assert(is_process_alive(Pid)),
    gen_server:call(Pid, {close, []}),
    Collector ! stop,
    gen_server:stop(Pid).

unknown_info_message_ignored_test() ->
    %% Covers handle_info/2's catch-all clause (line 295): unexpected messages
    %% are discarded without crashing the gen_server.
    {Notify, Collector} = make_collector(),
    {SleepExe, SleepArgs} = sleep_cmd(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => SleepExe,
        args => SleepArgs,
        notify => Notify
    }),
    Pid ! {unexpected_info, some_message},
    %% A synchronous call ensures the info message has been processed first.
    ?assertEqual(nil, gen_server:call(Pid, {exitCode, []})),
    ?assert(is_process_alive(Pid)),
    gen_server:call(Pid, {close, []}),
    Collector ! stop,
    gen_server:stop(Pid).

%%% ============================================================================
%%% Additional coverage — handle_writeLine/2 type-error path
%%% ============================================================================

writeLine_type_error_test() ->
    %% Covers handle_writeLine's error:badarg catch (lines 351–354): a raw integer
    %% at the top level is not valid iodata, so iolist_to_binary/1 raises badarg.
    {CatExe, CatArgs} = cat_cmd(),
    {Notify, Collector} = make_collector(),
    {ok, Pid} = beamtalk_reactive_subprocess:start(#{
        executable => CatExe,
        args => CatArgs,
        notify => Notify
    }),
    %% 42 is an integer — not valid as a top-level iodata argument.
    Reply = gen_server:call(Pid, {'writeLine:', [42]}),
    ?assertMatch({error, #beamtalk_error{kind = type_error}}, Reply),
    gen_server:call(Pid, {close, []}),
    Collector ! stop,
    gen_server:stop(Pid).

%% BT-5857: a bare 2-tuple call after an authored 3-tuple call runs with no
%% author. Fails without the clear at the top of handle_call/3.
call_without_context_drops_session_author_test() ->
    State = #{exit_code => 3},
    try
        {reply, 3, _} =
            beamtalk_reactive_subprocess:handle_call(
                {exitCode, [], #{author => <<"alice">>}}, self(), State
            ),
        ?assertEqual(
            {<<"alice">>, human}, beamtalk_refactor_support:current_author_context()
        ),
        {reply, 3, _} =
            beamtalk_reactive_subprocess:handle_call({exitCode, []}, self(), State),
        ?assertEqual({<<"repl">>, human}, beamtalk_refactor_support:current_author_context())
    after
        ok = beamtalk_actor:clear_propagated_author()
    end.

%% BT-5860: a port message after an authored call runs with no author. Fails
%% without the clear at the top of handle_info/2.
info_drops_session_author_test() ->
    try
        beamtalk_actor:restore_propagated_ctx(#{author => <<"alice">>}),
        ?assertEqual(
            {<<"alice">>, human}, beamtalk_refactor_support:current_author_context()
        ),
        {noreply, _} = beamtalk_reactive_subprocess:handle_info(some_unexpected_message, #{}),
        ?assertEqual({<<"repl">>, human}, beamtalk_refactor_support:current_author_context())
    after
        ok = beamtalk_actor:clear_propagated_author()
    end.

%%% ============================================================================
%%% BT-6770: a helper that does not answer
%%% ============================================================================

%% The stand-in helper reads its commands and answers none of them, so its
%% `open` waits for the spawn to be accepted. Another `open` must return while
%% that one still waits: the supervisor both go through is not blocked.
stalled_helper_does_not_block_another_open_test_() ->
    case os:type() of
        {unix, _} -> fun stalled_helper_does_not_block_another_open/0;
        %% The stand-in is a shell script.
        {win32, _} -> []
    end.

stalled_helper_does_not_block_another_open() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {Notify, Collector} = make_collector(),
    Before = children(),
    Helper = stalled_helper(),
    try
        {Stalled, Opener, OpenerRef} = beamtalk_subprocess_test_helpers:with_exec_binary(
            Helper, fun() ->
                {Pid, Ref} = spawn_monitor(fun() -> exit({opened, open_clean(Notify)}) end),
                %% A server owning a port does not mean the stand-in runs yet:
                %% the shell must have read the script before it is deleted
                %% (BT-6838).
                Server = beamtalk_test_wait:value(
                    fun() ->
                        case {filelib:is_regular(Helper ++ ".running"), stalled_server(Before)} of
                            {true, Found} when is_pid(Found) -> {ok, Found};
                            _ -> retry
                        end
                    end,
                    5000
                ),
                {Server, Pid, Ref}
            end
        ),
        ?assertMatch(#{'okValue' := #beamtalk_object{}}, open_clean(Notify)),
        ?assert(is_process_alive(Stalled)),
        ?assert(is_process_alive(Opener)),
        %% The stalled `open` answers an error `Result` when its server goes away.
        exit(Stalled, kill),
        ?awaitMessage({'DOWN', OpenerRef, process, Opener, {opened, Answer}}),
        ?assertMatch(#{'isOk' := false}, Answer)
    after
        [exit(Child, kill) || Child <- children() -- Before],
        Collector ! stop
    end.

%% A refused spawn reaches the caller as the same structured error as before,
%% and leaves no server behind.
refused_spawn_is_an_error_result_test_() ->
    case os:type() of
        {unix, _} -> fun refused_spawn_is_an_error_result/0;
        {win32, _} -> []
    end.

refused_spawn_is_an_error_result() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {Notify, Collector} = make_collector(),
    Before = children(),
    Answer = beamtalk_subprocess_test_helpers:with_exec_binary(
        beamtalk_subprocess_test_helpers:script("exit 3"), fun() -> open_clean(Notify) end
    ),
    ?assertMatch(
        #{
            'isOk' := false,
            'errReason' := #{
                error := #beamtalk_error{
                    kind = runtime_error,
                    class = 'ReactiveSubprocess',
                    selector = 'open:args:cleanEnv:dir:notify:'
                }
            }
        },
        Answer
    ),
    beamtalk_test_wait:until(fun() -> children() -- Before =:= [] end),
    Collector ! stop.

%% Nobody waits for an answer after a plain start, so the start itself fails.
refused_spawn_without_an_opener_fails_the_start_test_() ->
    case os:type() of
        {unix, _} -> fun refused_spawn_without_an_opener_fails_the_start/0;
        {win32, _} -> []
    end.

refused_spawn_without_an_opener_fails_the_start() ->
    {Notify, Collector} = make_collector(),
    {Exe, Args} = sleep_cmd(),
    Config = #{executable => Exe, args => Args, clean_env => #{}, notify => Notify},
    ?assertMatch(
        {error, #beamtalk_error{kind = runtime_error, class = 'ReactiveSubprocess'}},
        beamtalk_subprocess_test_helpers:with_exec_binary(
            beamtalk_subprocess_test_helpers:script("exit 3"), fun() ->
                beamtalk_reactive_subprocess:start(Config)
            end
        )
    ),
    Collector ! stop.

%% `init/1` hands the wait on in a term that a crash report would print.
clean_environment_values_are_not_kept_test() ->
    {Notify, Collector} = make_collector(),
    {Exe, Args} = sleep_cmd(),
    Env = #{<<"TOKEN">> => <<"zqxv-planted-value">>},
    Ref = make_ref(),
    {ok, State, Continue} = beamtalk_reactive_subprocess:init(#{
        executable => Exe,
        args => Args,
        clean_env => Env,
        notify => Notify,
        opener => {self(), Ref}
    }),
    try
        {noreply, State} = beamtalk_reactive_subprocess:handle_continue(
            element(2, Continue), State
        ),
        %% This process is the opener, so the answer is its own to take: left in
        %% the mailbox it reaches the next test run by the same process.
        ?awaitMessage({Ref, ok}),
        Text = lists:flatten(io_lib:format("~p", [{State, Continue}])),
        ?assertEqual(nomatch, string:find(Text, "zqxv-planted-value"))
    after
        beamtalk_reactive_subprocess:terminate(normal, State),
        Collector ! stop
    end.

%%% ============================================================================
%%% BT-6788: the caller of `open` dies while it waits
%%% ============================================================================

%% The stand-in runs the real helper, which starts the program, but holds the
%% helper's answers back until the gate file exists. The opener is killed while
%% it waits, and only then is the gate opened.
opener_killed_while_waiting_leaves_nothing_test_() ->
    case os:type() of
        {unix, _} -> fun opener_killed_while_waiting_leaves_nothing/0;
        {win32, _} -> []
    end.

opener_killed_while_waiting_leaves_nothing() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {Notify, Collector} = make_collector(),
    Before = children(),
    Dir = beamtalk_test_fs:tmp_dir("bt6788"),
    Gate = filename:join(Dir, "gate"),
    PidFile = filename:join(Dir, "pids"),
    try
        beamtalk_subprocess_test_helpers:with_exec_binary(
            beamtalk_subprocess_test_helpers:gated_helper(Gate), fun() ->
                {Exe, Args} = shell_cmd(
                    beamtalk_subprocess_test_helpers:program_recording_pids(PidFile)
                ),
                {Opener, OpenerRef} = spawn_monitor(fun() ->
                    beamtalk_reactive_subprocess:openClean(Exe, Args, #{}, <<"/">>, Notify)
                end),
                Programs = beamtalk_test_wait:value(
                    fun() -> beamtalk_subprocess_test_helpers:recorded_pids(PidFile) end, 5000
                ),
                Server = stalled_server(Before),
                ServerRef = erlang:monitor(process, Server),
                exit(Opener, kill),
                ?awaitMessage({'DOWN', OpenerRef, process, Opener, killed}),
                ok = file:write_file(Gate, <<>>),
                ?awaitMessage({'DOWN', ServerRef, process, Server, _}, 3000),
                beamtalk_test_wait:until(fun() ->
                    not lists:any(fun beamtalk_subprocess_test_helpers:os_alive/1, Programs)
                end)
            end
        )
    after
        %% Ends the stand-in's wait if the test failed before opening the gate.
        _ = file:write_file(Gate, <<>>),
        [exit(Pid, kill) || Pid <- children() -- Before],
        _ = file:del_dir_r(Dir),
        Collector ! stop
    end.

%% The same when the caller dies after the server has answered it but before it
%% has taken the answer.
opener_gone_before_it_takes_the_answer_stops_the_server_test() ->
    {Notify, Collector} = make_collector(),
    {Exe, Args} = sleep_cmd(),
    Ref = make_ref(),
    %% Ends on the server's answer, without claiming it.
    Opener = spawn(fun() ->
        receive
            {Ref, ok} -> ok
        end
    end),
    {ok, State0, {continue, Continue}} = beamtalk_reactive_subprocess:init(#{
        executable => Exe, args => Args, notify => Notify, opener => {Opener, Ref}
    }),
    {noreply, State} = beamtalk_reactive_subprocess:handle_continue(Continue, State0),
    try
        receive
            {'DOWN', _, process, Opener, _} = Down ->
                ?assertMatch(
                    {stop, {shutdown, _}, _},
                    beamtalk_reactive_subprocess:handle_info(Down, State)
                )
        after 3000 ->
            error(opener_not_watched)
        end
    after
        beamtalk_reactive_subprocess:terminate(normal, State),
        Collector ! stop
    end.

%% Once `open` has answered, the subprocess does not depend on its opener.
opener_death_after_the_answer_leaves_the_subprocess_running_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {Notify, Collector} = make_collector(),
    {Exe, Args} = sleep_cmd(),
    Self = self(),
    {Opener, OpenerRef} = spawn_monitor(fun() ->
        Self ! {opened, beamtalk_reactive_subprocess:open(Exe, Args, Notify)}
    end),
    ?awaitMessage({opened, #{'okValue' := #beamtalk_object{pid = Server}}}),
    ?awaitMessage({'DOWN', OpenerRef, process, Opener, _}),
    %% A call is answered after everything already in the server's mailbox.
    ?assertEqual(nil, gen_server:call(Server, {exitCode, []})),
    ?assertEqual(nil, gen_server:call(Server, {close, []})),
    ok = beamtalk_test_proc:stop(Server),
    Collector ! stop.

open_clean(Notify) ->
    {Exe, Args} = sleep_cmd(),
    beamtalk_reactive_subprocess:openClean(Exe, Args, #{}, <<"/">>, Notify).

%% The supervisor's children, read from its links: asking the supervisor would
%% wait behind the start this test is about.
children() ->
    {links, Links} = process_info(whereis(beamtalk_reactive_subprocess_sup), links),
    [Pid || Pid <- Links, is_pid(Pid), Pid =/= whereis(beamtalk_runtime_sup)].

stalled_server(Before) ->
    HasPort = fun(Pid) ->
        lists:any(
            fun(Port) -> erlang:port_info(Port, connected) =:= {connected, Pid} end,
            erlang:ports()
        )
    end,
    case lists:filter(HasPort, children() -- Before) of
        [Pid] -> Pid;
        [] -> none
    end.

%% Creates `<script>.running` once it runs, then reads and answers nothing.
stalled_helper() ->
    beamtalk_subprocess_test_helpers:script(": > \"$0.running\"; exec cat >/dev/null").

%%% ============================================================================
%%% BT-6768: the supervisor's reports do not hold the environment's values
%%% ============================================================================

supervisor_reports_hide_the_environment_test_() ->
    [
        {atom_to_list(Open), fun() -> supervisor_reports_hide_the_environment(Open, Key) end}
     || {Open, Key} <- [{open, env}, {openClean, clean_env}]
    ].

supervisor_reports_hide_the_environment(Open, Key) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {Notify, Collector} = make_collector(),
    {Exe, Args} = sleep_cmd(),
    Env = #{<<"TOKEN">> => <<"zqxv-planted-env">>},
    {Events, Failed} = beamtalk_test_log:with_capture(debug, fun() ->
        #{'okValue' := #beamtalk_object{pid = Child}} =
            beamtalk_reactive_subprocess:Open(Exe, Args, Env, <<"/">>, Notify),
        exit(Child, deliberate_crash),
        {error, Reason} = with_crashing_start(fun() ->
            beamtalk_reactive_subprocess_sup:start_child(#{
                executable => Exe, args => Args, notify => Notify, Key => Env
            })
        end),
        {beamtalk_test_log:collect(50), Reason}
    end),
    Collector ! stop,
    ?assertMatch({deliberate_start_crash, _}, Failed),
    Labels = [L || #{msg := {report, #{label := {supervisor, L}}}} <- Events],
    ?assertEqual([], [child_terminated] -- Labels),
    Text = fun(Term) -> lists:flatten(io_lib:format("~p", [Term])) end,
    Leaks = [M || #{msg := M} <- Events, string:find(Text(M), "zqxv-planted-env") =/= nomatch],
    ?assertEqual([], [L || {report, #{label := L}} <- Leaks]),
    ?assertEqual([], Leaks).

%% Runs `Fun` while a start raises inside `init/1`, with the child's options,
%% which hold the environment, in the stack frame.
with_crashing_start(Fun) ->
    ok = meck:new(beamtalk_exec_port, [passthrough]),
    try
        ok = meck:expect(beamtalk_exec_port, start_child, fun(Port, Id, Exe, Args, Options) ->
            Frame = {beamtalk_exec_port, start_child, [Port, Id, Exe, Args, Options], []},
            erlang:raise(error, deliberate_start_crash, [Frame])
        end),
        Fun()
    after
        meck:unload(beamtalk_exec_port)
    end.

%% BT-6798: the error of a start that crashes in `init/1` does not show the
%% environment.
failed_start_error_hides_the_environment_test_() ->
    [
        {atom_to_list(Key), fun() ->
            {ok, _} = application:ensure_all_started(beamtalk_runtime),
            Config = #{
                executable => <<"/bin/true">>,
                args => [],
                notify => self(),
                Key => #{<<"TOKEN">> => <<"zqxv-env-marker">>}
            },
            Result = beamtalk_test_log:quietly(fun() ->
                with_crashing_start(fun() ->
                    beamtalk_reactive_subprocess:start_subprocess(Config, 'open:args:notify:')
                end)
            end),
            Text = lists:flatten(io_lib:format("~p", [Result])),
            ?assertNotEqual(nomatch, string:find(Text, "Failed to start reactive subprocess")),
            ?assertNotEqual(nomatch, string:find(Text, "[redacted]")),
            ?assertEqual(nomatch, string:find(Text, "zqxv-env-marker"))
        end}
     || Key <- [env, clean_env]
    ].
