%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_os_process).

%%% **DDD Context:** Workspace Context — Release Launcher

-moduledoc """
Watch an operating-system process this VM did not start, until it has exited.

A node's distribution closes well before its process ends, so only the process
itself tells when a stopped node is gone (BT-6907). A pid can be given to
another process once its owner has exited, so `await_exit/3` waits for a pid
*and* the identity `identify/1` gave for it. The CLI's `pid_liveness` (Rust),
which a release does not ship, asks another question: whether a node is dead,
which it is before its ports are free. Both read a Linux `stat` line by the rule
in `tests/conformance/proc_stat_conformance.json`.
""".

-export([identify/1, await_exit/3]).
-ifdef(TEST).
-export([proc_stat/1, proc_look/1, ps_look/1, tasklist_look/2, await_exit_look/3]).
-endif.

-export_type([identity/0, look/0]).

%% Equal for two looks at one process, different for a later process with the
%% same pid: its start time or, on Windows, the name of its program.
-type identity() :: binary() | string().

-define(POLL_MS, 100).

%% What one look at a pid tells. `unknown`: the look itself failed.
-type look() :: {running, identity()} | not_found | unknown.

-doc """
The running process with this pid, `not_found`, or `unknown` when it could not
be looked up. An exited process that its parent has not collected yet (a
zombie) is `not_found`: it holds no port or file any more, and in a container
it may never be collected. So is a process in another PID namespace, or one
that the system hides from this one.
""".
-spec identify(pos_integer()) -> look().
identify(Pid) ->
    identify(os:type(), integer_to_list(Pid)).

identify({unix, linux}, Pid) ->
    proc_look(file:read_file("/proc/" ++ Pid ++ "/stat"));
identify({unix, _}, Pid) ->
    %% The start time is printed as local time; a fixed zone and locale make
    %% it the same for every caller.
    ps_look(os:cmd("LC_ALL=C TZ=UTC0 ps -o stat=,lstart= -p " ++ Pid ++ " 2>&1; echo \"exit $?\""));
identify({win32, _}, Pid) ->
    tasklist_look(
        Pid, os:cmd("tasklist /FI \"PID eq " ++ Pid ++ "\" /FO CSV /NH 2>nul && echo listed")
    ).

-spec proc_look({ok, binary()} | {error, term()}) -> look().
proc_look({ok, Stat}) ->
    case proc_stat(Stat) of
        {<<"X">>, _, _} -> not_found;
        %% Linux shows `Z` once the first thread has ended. The others may still
        %% be ending, and until the last one has, the ports stay open.
        {<<"Z">>, Threads, _} when Threads =< 1 -> not_found;
        {_, _, StartTime} -> {running, StartTime};
        malformed -> unknown
    end;
%% `esrch`: it exited between the open and the read.
proc_look({error, Gone}) when Gone =:= enoent; Gone =:= esrch ->
    not_found;
proc_look({error, _}) ->
    unknown.

%% `ps` prints nothing and exits with 1 when there is no such process.
-spec ps_look(string()) -> look().
ps_look(Out) ->
    case string:lexemes(Out, " \n") of
        ["exit", "1"] ->
            not_found;
        Words ->
            case lists:split(max(0, length(Words) - 2), Words) of
                {[[$Z | _] | _], ["exit", "0"]} ->
                    not_found;
                {[_State | [_ | _] = Start], ["exit", "0"]} ->
                    {running, lists:append(lists:join(" ", Start))};
                _ ->
                    unknown
            end
    end.

%% One line, `"erl.exe","1234",...`, or a message in the system's language,
%% then `listed` if `tasklist` succeeded.
-spec tasklist_look(string(), string()) -> look().
tasklist_look(Pid, Out) ->
    case string:split(Out, "\",\"" ++ Pid ++ "\",") of
        [Program, _] ->
            {running, string:trim(Program)};
        [_] ->
            case lists:suffix("listed", string:trim(Out)) of
                true -> not_found;
                false -> unknown
            end
    end.

-doc """
Wait until the process `identify/1` found has exited, at most `TimeoutMs`. A
look that fails does not count as an exit.
""".
-spec await_exit(pos_integer(), identity(), non_neg_integer()) -> ok | timeout.
await_exit(Pid, Identity, TimeoutMs) ->
    await_exit_look(fun() -> identify(Pid) end, Identity, TimeoutMs).

-spec await_exit_look(fun(() -> look()), identity(), non_neg_integer()) -> ok | timeout.
await_exit_look(Look, Identity, TimeoutMs) ->
    await_exit_until(Look, Identity, erlang:monotonic_time(millisecond) + TimeoutMs).

await_exit_until(Look, Identity, Deadline) ->
    case Look() of
        Seen when Seen =:= {running, Identity}; Seen =:= unknown ->
            case Deadline - erlang:monotonic_time(millisecond) of
                Left when Left > 0 ->
                    timer:sleep(min(Left, ?POLL_MS)),
                    await_exit_until(Look, Identity, Deadline);
                _ ->
                    timeout
            end;
        _ ->
            ok
    end.

%% State, number of threads and start time (fields 3, 20 and 22 in proc(5)) of a `/proc/<pid>/stat`
%% line. Field 2, the program's name, is in parentheses and may itself hold
%% spaces and `)`, so the fields are counted from the last `)`.
-spec proc_stat(binary()) ->
    {State :: binary(), Threads :: integer(), StartTime :: binary()} | malformed.
proc_stat(Stat) ->
    case string:split(Stat, <<")">>, trailing) of
        [_, AfterName] ->
            case string:lexemes(AfterName, " \n") of
                [State | _] = Fields when length(Fields) >= 20 ->
                    {State, binary_to_integer(lists:nth(18, Fields)), lists:nth(20, Fields)};
                _ ->
                    malformed
            end;
        _ ->
            malformed
    end.
