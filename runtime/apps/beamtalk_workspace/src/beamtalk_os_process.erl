%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_os_process).

%%% **DDD Context:** Workspace Context — Release Launcher

-moduledoc """
Watch an operating-system process this VM did not start, until it has exited.

A node's distribution closes well before its process ends, so only the process
itself tells when a stopped node is gone (BT-6907). A pid can be given to
another process once its owner has exited, so `await_exit/3` waits for a pid
*and* the identity `identify/1` gave for it. The Rust side has the same for the
CLI (`beamtalk_workspace::pid_liveness`), which a release does not ship; both
read a Linux `stat` line by the rule in
`tests/conformance/proc_stat_conformance.json`.
""".

-export([identify/1, await_exit/3]).
-ifdef(TEST).
-export([proc_stat/1]).
-endif.

-export_type([identity/0]).

%% Equal for two looks at one process, different for a later process with the
%% same pid: its start time or, on Windows, the name of its program.
-type identity() :: binary() | string().

-define(POLL_MS, 100).

-doc """
The running process with this pid, or `not_found`. An exited process that its
parent has not collected yet (a zombie) is `not_found`: it holds no port or
file any more, and in a container it may never be collected. So is a process
this one is not allowed to see, or one in another PID namespace.
""".
-spec identify(pos_integer()) -> {running, identity()} | not_found.
identify(Pid) ->
    identify(os:type(), integer_to_list(Pid)).

identify({unix, linux}, Pid) ->
    case file:read_file("/proc/" ++ Pid ++ "/stat") of
        {ok, Stat} ->
            case proc_stat(Stat) of
                {State, _} when State =:= <<"Z">>; State =:= <<"X">> -> not_found;
                {_, StartTime} -> {running, StartTime};
                malformed -> not_found
            end;
        {error, _} ->
            not_found
    end;
identify({unix, _}, Pid) ->
    %% The start time is printed as local time; a fixed zone and locale make
    %% it the same for every caller.
    Out = os:cmd("LC_ALL=C TZ=UTC0 ps -o stat=,lstart= -p " ++ Pid ++ " 2>/dev/null"),
    case string:lexemes(Out, " \n") of
        [] -> not_found;
        [[$Z | _] | _] -> not_found;
        [_State | StartTime] -> {running, lists:flatten(lists:join(" ", StartTime))}
    end;
identify({win32, _}, Pid) ->
    %% One line, `"erl.exe","1234",...`, or a message in the system's language.
    Out = os:cmd("tasklist /FI \"PID eq " ++ Pid ++ "\" /FO CSV /NH 2>nul"),
    case string:split(Out, "\",\"" ++ Pid ++ "\",") of
        [Program, _] -> {running, string:trim(Program)};
        _ -> not_found
    end.

-doc "Wait until the process `identify/1` found has exited, at most `TimeoutMs`.".
-spec await_exit(pos_integer(), identity(), non_neg_integer()) -> ok | timeout.
await_exit(Pid, Identity, TimeoutMs) ->
    await_exit_until(Pid, Identity, erlang:monotonic_time(millisecond) + TimeoutMs).

await_exit_until(Pid, Identity, Deadline) ->
    case identify(Pid) of
        {running, Identity} ->
            case Deadline - erlang:monotonic_time(millisecond) of
                Left when Left > 0 ->
                    timer:sleep(min(Left, ?POLL_MS)),
                    await_exit_until(Pid, Identity, Deadline);
                _ ->
                    timeout
            end;
        _ ->
            ok
    end.

%% State and start time (fields 3 and 22 in proc(5)) of a `/proc/<pid>/stat`
%% line. Field 2, the program's name, is in parentheses and may itself hold
%% spaces and `)`, so the fields are counted from the last `)`.
-spec proc_stat(binary()) -> {State :: binary(), StartTime :: binary()} | malformed.
proc_stat(Stat) ->
    case string:split(Stat, <<")">>, trailing) of
        [_, AfterName] ->
            case string:lexemes(AfterName, " \n") of
                [State | _] = Fields when length(Fields) >= 20 ->
                    {State, lists:nth(20, Fields)};
                _ ->
                    malformed
            end;
        _ ->
            malformed
    end.
