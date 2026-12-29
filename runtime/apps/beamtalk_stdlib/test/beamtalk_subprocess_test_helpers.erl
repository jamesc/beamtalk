%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_subprocess_test_helpers).

%%% **DDD Context:** Actor System Context

-moduledoc """
Helpers shared by the `Subprocess` and `ReactiveSubprocess` EUnit suites:
`writeLine:` callers (BT-5269) and stand-ins for the `beamtalk-exec` helper.
""".

-export([close/1, start_writers/3, await_write_reply/0, closed_stdin_cmd/0]).
-export([script/1, with_exec_binary/2, gated_helper/1, await_deaf/1]).
-export([program_recording_pids/1, recorded_pids/1, os_alive/1]).

-doc "Send `close`, and wait until the server has ended with it (BT-7379).".
-spec close(pid()) -> ok.
close(Pid) ->
    Ref = erlang:monitor(process, Pid),
    nil = gen_server:call(Pid, {close, []}),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok
    after 5000 -> error(still_alive_after_close)
    end.

-doc """
Start `N` callers that each send `writeLine: Chunk` to `Pid` once and send
the reply to this process as `{write_reply, Reply}`.
""".
-spec start_writers(pid(), binary(), pos_integer()) -> [pid()].
start_writers(Pid, Chunk, N) ->
    Self = self(),
    [
        spawn(fun() ->
            Self ! {write_reply, gen_server:call(Pid, {'writeLine:', [Chunk]}, 30000)}
        end)
     || _ <- lists:seq(1, N)
    ].

-doc "Receive the next reply sent by a `start_writers/3` caller.".
-spec await_write_reply() -> term().
await_write_reply() ->
    receive
        {write_reply, Reply} -> Reply
    after 20000 -> error(no_write_reply)
    end.

-doc """
`{Executable, Args}` for a child that closes its stdin, prints `closed`, and
stays up until killed (Unix only).
""".
-spec closed_stdin_cmd() -> {binary(), [binary()]}.
closed_stdin_cmd() ->
    {<<"/bin/sh">>, [<<"-c">>, <<"exec 0<&-; echo closed; exec sleep 60">>]}.

-doc """
Wait until a program that closes its stdin and then creates the file `Flag` has
done so, and nobody else holds the read end of that pipe: from then on a write to
its port fails with `epipe`.

`Flag` alone is not enough. OTP's `erl_child_setup` lets the program run before it
closes its own copy of the pipe, and a write in between is lost without an error.
It starts one program at a time, so once a later one has run, the copy is closed.
""".
-spec await_deaf(file:filename()) -> ok.
await_deaf(Flag) ->
    beamtalk_test_wait:until(fun() -> filelib:is_regular(Flag) end),
    Later = open_port({spawn_executable, "/bin/sh"}, [{args, ["-c", ":"]}, exit_status]),
    receive
        {Later, {exit_status, 0}} -> ok
    end.

-doc "Write an executable shell script with `Body` to a new temporary directory.".
-spec script(iodata()) -> file:filename().
script(Body) ->
    Path = filename:join(beamtalk_test_fs:tmp_dir("bt6770"), "helper"),
    ok = file:write_file(Path, ["#!/bin/sh\n", Body, "\n"]),
    ok = file:change_mode(Path, 8#755),
    Path.

-doc """
Run `Fun` with `Path` as the `beamtalk-exec` helper, then delete the directory
`Path` is in.
""".
-spec with_exec_binary(file:filename(), fun(() -> T)) -> T.
with_exec_binary(Path, Fun) ->
    Var = "BEAMTALK_EXEC_PORT_BIN",
    Old = os:getenv(Var),
    true = os:putenv(Var, Path),
    try
        Fun()
    after
        case Old of
            false -> os:unsetenv(Var);
            _ -> os:putenv(Var, Old)
        end,
        file:del_dir_r(filename:dirname(Path))
    end.

-doc """
A stand-in that runs the real helper, which starts the program, but holds the
helper's answers back until the file `Gate` exists (Unix only). Call it before
`with_exec_binary/2` replaces the helper.

The wait also ends when `Gate`'s directory is removed. A test creates the gate
and then removes the directory, which the loop can miss; a stand-in left
waiting holds the test run's output open.
""".
-spec gated_helper(file:filename()) -> file:filename().
gated_helper(Gate) ->
    Real = beamtalk_exec_port:find_exec_binary(),
    Dir = filename:dirname(Gate),
    script([
        "'",
        Real,
        "' \"$@\" | { while [ ! -e '",
        Gate,
        "' ] && [ -d '",
        Dir,
        "' ]; do sleep 0.02; done; exec cat; }"
    ]).

-doc """
A shell script that records its own pid and that of a process it starts in
`PidFile`, so a test sees that the whole process group ends (Unix only).
""".
-spec program_recording_pids(file:filename()) -> binary().
program_recording_pids(PidFile) ->
    iolist_to_binary([
        "/bin/sleep 60 & echo $$ $! > '",
        PidFile,
        ".tmp'; mv '",
        PidFile,
        ".tmp' '",
        PidFile,
        "'; wait"
    ]).

-doc "The pids in `PidFile`, as `{ok, Pids}`, or `retry` until it is written.".
-spec recorded_pids(file:filename()) -> {ok, [string()]} | retry.
recorded_pids(PidFile) ->
    case file:read_file(PidFile) of
        {ok, Text} -> {ok, string:lexemes(binary_to_list(Text), " \n")};
        {error, enoent} -> retry
    end.

-doc "Whether the OS process `OsPid` exists (Unix only).".
-spec os_alive(string()) -> boolean().
os_alive(OsPid) ->
    os:cmd("kill -0 " ++ OsPid ++ " 2>/dev/null && echo alive") =/= "".
