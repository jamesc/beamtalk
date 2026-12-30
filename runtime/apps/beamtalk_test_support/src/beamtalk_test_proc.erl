%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_proc).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit process helpers (BT-4677): dummy processes and deterministic
stop/kill. Every stop waits on a monitor `'DOWN'` (5 s budget), never a
`timer:sleep`, and none waits without a timeout.

## Which stop function

| Need | Use |
|---|---|
| A process the test linked to or spawned and does not care how it dies (marker processes, idle helpers) | `kill_and_wait/1` (unlinks, `kill`) |
| An OTP process that should run `terminate/2` (gen_server, supervisor) | `stop/1` (`gen_server:stop`; plain processes get a `stop` message) |
| A process linked to the test process, where `stop/1` would race the link | `shutdown/1` (unlinks, `shutdown`; gives up silently after 5 s) |
| A singleton registered under a name | `stop_registered/1`, or `restart/1` to get a fresh one |
| A singleton the test may have started bare (cleanup half of "start it if not running") | `stop_if_bare/1` |
| A class (`beamtalk_class_registry`) | `beamtalk_test_class:stop/1` |
| Wait for an existing monitor, or for a pid to be gone | `await_down/2`, `beamtalk_test_wait:dead/1,2` |
""".

-export([
    spawn_idle/0,
    dead_pid/0,
    kill_and_wait/1,
    stop/1,
    shutdown/1,
    await_down/2,
    stop_registered/1,
    stop_if_bare/1,
    restart/1,
    in_fresh_process/1,
    table_owner/1
]).

-doc "Spawn an unlinked process that idles until it is killed or sent `stop`.".
-spec spawn_idle() -> pid().
spawn_idle() ->
    spawn(fun() ->
        receive
            stop -> ok
        end
    end).

-doc "Return the pid of a process that has already exited.".
-spec dead_pid() -> pid().
dead_pid() ->
    {Pid, MRef} = spawn_monitor(fun() -> ok end),
    ok = await_down(MRef, Pid),
    Pid.

-doc """
Unlink `Pid`, kill it (`kill` reason) and block until it is dead (5 s budget,
then `error({wait_timeout, {alive, [Pid]}})`). Unlinking first means a linked
process's death never takes the test process with it. No-op on a dead pid.
""".
-spec kill_and_wait(pid()) -> ok.
kill_and_wait(Pid) ->
    unlink(Pid),
    MRef = monitor(process, Pid),
    exit(Pid, kill),
    await_down(MRef, Pid).

-doc """
Stop `Pid` gracefully: `gen_server:stop/1` for an OTP process, falling back
to a `stop` message for a plain process (see `spawn_idle/0`). Blocks until
dead; ignores non-pids and dead pids.
""".
-spec stop(term()) -> ok.
stop(Pid) when is_pid(Pid) ->
    case is_process_alive(Pid) of
        false ->
            ok;
        true ->
            MRef = monitor(process, Pid),
            case is_otp_process(Pid) of
                true ->
                    try
                        gen_server:stop(Pid, normal, 5000)
                    catch
                        _:_ -> ok
                    end;
                false ->
                    Pid ! stop
            end,
            await_down(MRef, Pid)
    end;
stop(_) ->
    ok.

-doc """
Unlink `Pid`, exit it with `shutdown`, and wait (5 s budget; raises
`wait_timeout` if it does not) for it to die. Ignores non-pids and dead pids. For test processes
linked to the test process, where `stop/1`'s `gen_server:stop/3` would race
the link.
""".
-spec shutdown(term()) -> ok.
shutdown(Pid) when is_pid(Pid) ->
    case is_process_alive(Pid) of
        true ->
            unlink(Pid),
            exit(Pid, shutdown),
            beamtalk_test_wait:dead(Pid, 5000);
        false ->
            ok
    end;
shutdown(_) ->
    ok.

-doc """
Stop the process registered as `Name` (via `stop/1`), if any. A no-op when
nothing is registered under `Name`. Replaces the hand-written
`case whereis(Name) of undefined -> ok; Pid -> gen_server:stop(Pid) end`.
""".
-spec stop_registered(atom()) -> ok.
stop_registered(Name) ->
    stop(whereis(Name)).

-doc """
Stop the process registered as `Name` only when a test started it bare: its
`$ancestors` start with a pid (a bare `start_link/0` from a test or fixture
process), not with a supervisor's registered name. A supervised child of the
runtime is left alone. For a fixture's cleanup half of "start it if it is not
running": a bare-started singleton outlives the test (a normal exit signal does not
kill a process that is not trapping exits) and makes the next module's
`ensure_all_started(beamtalk_runtime)` fail with `already_started` (BT-4962).
""".
-spec stop_if_bare(atom()) -> ok.
%% White-box: reads the process dictionary for `'$ancestors'` to tell an OTP process (left to its supervisor) from a bare one; no public reader.
stop_if_bare(Name) ->
    case whereis(Name) of
        undefined ->
            ok;
        Pid ->
            case process_info(Pid, {dictionary, '$ancestors'}) of
                {_, [Starter | _]} when is_pid(Starter) -> stop(Pid);
                _ -> ok
            end
    end.

-doc """
Stop the singleton registered as `Name` (if any), then start a fresh one with
`Name:start_link/0` — the module is assumed to share its registered name, as
every Beamtalk workspace singleton does. Returns what `start_link/0` returns.
""".
-spec restart(module()) -> {ok, pid()} | {error, term()} | ignore.
restart(Name) ->
    ok = stop_registered(Name),
    Name:start_link().

%% proc_lib-started processes (gen_server, supervisor, ...) record `$ancestors`.
%% White-box: reads the process dictionary for `'$ancestors'`, the marker proc_lib-started processes carry; no public reader.
is_otp_process(Pid) ->
    case process_info(Pid, {dictionary, '$ancestors'}) of
        {_, Ancestors} -> Ancestors =/= undefined;
        undefined -> false
    end.

-doc """
Wait for the `'DOWN'` of an existing monitor `MRef` on `Pid` (5 s budget);
raises `error({wait_timeout, {alive, [Pid]}})` otherwise.
""".
-spec await_down(reference(), pid()) -> ok.
await_down(MRef, Pid) ->
    receive
        {'DOWN', MRef, process, Pid, _} -> ok
    after 5000 ->
        demonitor(MRef, [flush]),
        error({wait_timeout, {alive, [Pid]}})
    end.

-doc """
Run `Fun()` in a short-lived process and return its result (a crash is
re-raised in the caller). For a test that calls an actor's `init/1` inline:
`init/1` writes the `'$beamtalk_actor'` marker into the calling process's
dictionary, and a marker left on a shared test process makes that process an
"actor" to every later scan (ADR 0150), listing it in actor lists.
""".
-spec in_fresh_process(fun(() -> T)) -> T when T :: term().
in_fresh_process(Fun) ->
    Parent = self(),
    Ref = make_ref(),
    {Pid, MonRef} = spawn_monitor(fun() ->
        Parent !
            {Ref,
                try
                    {ok, Fun()}
                catch
                    Class:Reason:Stack -> {raised, Class, Reason, Stack}
                end}
    end),
    receive
        {Ref, {ok, Result}} ->
            erlang:demonitor(MonRef, [flush]),
            Result;
        {Ref, {raised, Class, Reason, Stack}} ->
            erlang:demonitor(MonRef, [flush]),
            erlang:raise(Class, Reason, Stack);
        {'DOWN', MonRef, process, Pid, Why} ->
            erlang:error({in_fresh_process_died, Why})
    end.

-doc """
A process that runs `Create`, which makes an ETS table, and keeps the table until it is ended
(`kill_and_wait/1`): the owner that a supervisor is in a workspace.
""".
-spec table_owner(fun(() -> ok)) -> pid().
table_owner(Create) ->
    Test = self(),
    Owner = spawn(fun() ->
        ok = Create(),
        Test ! {table_ready, self()},
        receive
            stop -> ok
        end
    end),
    receive
        {table_ready, Owner} -> Owner
    end.
