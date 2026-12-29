%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_os).

%%% **DDD Context:** Object System Context

-moduledoc """
OS class implementation — shell command execution.

OS provides class-side methods for executing shell commands
and capturing their output as a String.

## Methods

| Selector          | Description                                      |
|-------------------|--------------------------------------------------|
| `run:`            | Execute shell command, return trimmed stdout     |
| `run:timeout:`    | Same, with an explicit wall-clock timeout (ms)   |
""".

-export([run/1, run/2]).

-ifdef(TEST).
-export([collect/4, end_option/1]).
-endif.

%% Default wall-clock timeout for OS run: (30 seconds).
-define(DEFAULT_TIMEOUT_MS, 30000).

%% Maximum output bytes collected from a shell command.
%% Guards against memory exhaustion from commands with unbounded output.
-define(MAX_OUTPUT_BYTES, 10485760).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Execute a shell command and return its trimmed stdout as a String.

BT-4170: this is Os's native text boundary — stdout is only text when
valid UTF-8, anything else raises `parse_error` (use `Subprocess` for
byte-oriented output).

Runs the command through the platform shell (`/bin/sh -c` on Unix,
`cmd.exe /d /s /c` on Windows) via an Erlang port.
Blocks until the command's stdout is closed (on Unix, until it has exited too), or
the default 30-second timeout fires. A process that the command leaves running and
that still has its stdout is waited for too.
The exit status is not reported: a failing command answers what it wrote to
stdout.
Raises `#beamtalk_error{kind = timeout}` on timeout,
`output_too_large` if stdout exceeds 10 MB.
""".
-spec run(beamtalk_string:t() | binary()) -> beamtalk_string:t().
run(Arg) ->
    Cmd = beamtalk_text:unwrap_or_raise(Arg, 'OS', 'run:', <<"Argument must be a String">>),
    run_cmd(Cmd, ?DEFAULT_TIMEOUT_MS, 'run:').

-doc """
Execute a shell command with an explicit timeout in milliseconds.

Behaves like `run:` but the caller controls the wall-clock deadline.
Raises `#beamtalk_error{kind = timeout}` if the command has not exited
within `TimeoutMs` milliseconds.
""".
-spec run(beamtalk_string:t() | binary(), Timeout :: pos_integer()) ->
    beamtalk_string:t().
run(Arg, TimeoutMs) ->
    Cmd = beamtalk_text:unwrap_or_raise(
        Arg, 'OS', 'run:timeout:', <<"Argument must be a String">>
    ),
    (is_integer(TimeoutMs) andalso TimeoutMs > 0) orelse
        beamtalk_error:raise_type_error(
            'OS', 'run:timeout:', <<"Timeout must be a positive Integer">>, #{got => TimeoutMs}
        ),
    run_cmd(Cmd, TimeoutMs, 'run:timeout:').

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

-doc """
Open a shell port and collect all stdout until its end or the timeout.

The shell is named explicitly on both platforms, so that shell builtins and
chaining operators work. On Unix `{spawn, Cmd}` is not enough: it runs
`sh -c "exec Cmd"`, which replaces the shell with the first command and
silently drops everything after a `;`, `&&` or `||` (BT-6771).

On Windows the command line goes through `{spawn, Line}`, which hands it over
as written. `{args, _}` writes each `"` as `\\"`, the C runtime's convention,
which `cmd.exe` does not know (BT-6840). `/s` makes `cmd.exe` remove exactly
the outer pair of quotes added here, whatever `Cmd` contains; `/d` skips the
user's AutoRun commands, whose output would be mixed into the answer.
""".
-spec run_cmd(binary(), pos_integer(), atom()) -> beamtalk_string:t().
run_cmd(Cmd, TimeoutMs, Selector) ->
    Port = open_shell_port(Cmd),
    Timer = erlang:start_timer(TimeoutMs, self(), os_run_timeout),
    collect(Port, <<>>, Timer, Selector).

-doc "Open a port through the platform shell.".
-spec open_shell_port(binary()) -> port().
open_shell_port(Cmd) ->
    CmdStr = beamtalk_native_text:to_native(Cmd),
    OsType = os:type(),
    case OsType of
        {win32, _} ->
            ComSpec = os:getenv("COMSPEC", "cmd.exe"),
            open_port(
                {spawn, "\"" ++ ComSpec ++ "\" /d /s /c \"" ++ CmdStr ++ "\""},
                [hide, end_option(OsType), binary]
            );
        _ ->
            open_port(
                {spawn_executable, "/bin/sh"},
                [{args, ["-c", "--", CmdStr]}, end_option(OsType), binary]
            )
    end.

-doc """
The port option whose message says that all output has been read.

On Unix that is `exit_status`, which is sent once the output has ended and the
shell has exited. On Windows it is sent at the exit, and output not yet read is
lost; `eof` without `exit_status` is the end of the output there (BT-7118; see
`beamtalk_exec_port`, "Why not a plain port").
""".
-spec end_option({atom(), atom()}) -> eof | exit_status.
end_option({win32, _}) -> eof;
end_option(_) -> exit_status.

-doc """
Give up on a command that has not finished: kill it and close its port.

Closing the port alone leaves the processes running. On Unix the port's
shell leads its own process group, so killing the group takes the commands it
started with it (all but one that moved to a group or session of its own).
On Windows only the port is closed.
If the whole group exited just before this and its id was already reused,
the kill would reach the new holder; that window is accepted.
""".
-spec abandon(port()) -> ok.
abandon(Port) ->
    kill_process_group(os:type(), erlang:port_info(Port, os_pid)),
    %% The port closes itself once the killed command's exit reaches it.
    close(Port).

%% Close the port if it still is open, and drop what it sent.
-spec close(port()) -> ok.
close(Port) ->
    try
        port_close(Port)
    catch
        error:badarg -> true
    end,
    flush_port(Port).

-spec kill_process_group({atom(), atom()}, {os_pid, non_neg_integer() | undefined} | undefined) ->
    ok.
kill_process_group({unix, _}, {os_pid, Pid}) when is_integer(Pid), Pid > 1 ->
    _ = os:cmd("kill -KILL -" ++ integer_to_list(Pid) ++ " 2>/dev/null"),
    ok;
kill_process_group(_, _) ->
    ok.

-doc "Accumulate port output, then trim trailing whitespace at its end.".
-spec collect(port(), binary(), reference(), atom()) -> beamtalk_string:t().
collect(Port, Acc, Timer, Selector) ->
    receive
        {Port, {data, Data}} ->
            case byte_size(Acc) + byte_size(Data) > ?MAX_OUTPUT_BYTES of
                true ->
                    erlang:cancel_timer(Timer),
                    flush_timer(Timer),
                    abandon(Port),
                    raise_output_too_large(Selector);
                false ->
                    collect(Port, <<Acc/binary, Data/binary>>, Timer, Selector)
            end;
        {Port, {exit_status, _}} ->
            finish(Acc, Timer, Selector);
        {Port, eof} ->
            %% The port stays open at an `eof` it was asked to report.
            close(Port),
            finish(Acc, Timer, Selector);
        {timeout, Timer, os_run_timeout} ->
            abandon(Port),
            raise_timeout(Selector)
    end.

-spec finish(binary(), reference(), atom()) -> beamtalk_string:t().
finish(Output, Timer, Selector) ->
    %% Cancel the timer and flush any timer message that may have
    %% already been enqueued before cancel_timer/1 ran.
    erlang:cancel_timer(Timer),
    flush_timer(Timer),
    %% BT-4170: validate the text boundary — see run:/1.
    Trimmed = string:trim(Output, trailing),
    case beamtalk_binary:check_utf8(Trimmed) of
        {ok, Valid} ->
            beamtalk_primitive:string_from_binary(Valid);
        {error, Offset} ->
            Error = beamtalk_error:new(
                parse_error,
                'OS',
                Selector,
                <<"Command output is not valid UTF-8; use Subprocess for byte output">>
            ),
            beamtalk_error:raise(beamtalk_error:with_details(Error, #{offset => Offset}))
    end.

-doc """
Drain any residual port messages left in the mailbox after
port_close/1 so they do not accumulate in long-lived callers.
""".
-spec flush_port(port()) -> ok.
flush_port(Port) ->
    receive
        {Port, _} -> flush_port(Port)
    after 0 -> ok
    end.

-doc """
Drain a stale timer message that may have been enqueued before
erlang:cancel_timer/1 ran. Safe to call even when cancel_timer succeeded.
""".
-spec flush_timer(reference()) -> ok.
flush_timer(Timer) ->
    receive
        {timeout, Timer, os_run_timeout} -> ok
    after 0 -> ok
    end.

-spec raise_timeout(atom()) -> no_return().
raise_timeout(Selector) ->
    beamtalk_error:raise(
        beamtalk_error:new(timeout, 'OS', Selector, <<"Command exceeded time limit">>)
    ).

-spec raise_output_too_large(atom()) -> no_return().
raise_output_too_large(Selector) ->
    beamtalk_error:raise(
        beamtalk_error:new(
            output_too_large, 'OS', Selector, <<"Command output exceeded 10 MB limit">>
        )
    ).
