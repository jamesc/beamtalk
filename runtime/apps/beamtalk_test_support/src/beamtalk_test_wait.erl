%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_wait).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit waiters (BT-4677): poll for a condition, wait for a process to
die by monitor, wait for a class to register, or sync with a gen_server.

Replaces the ~70 per-file `wait_until/1,2` / `wait_for_class/2` copies, each
with different tries and sleeps. Budgets are expressed in **milliseconds**,
not retries, so the worst case of a wait is explicit and a test's EUnit
timeout can be checked against it directly.

Every waiter returns `ok` (`value/2`: the value it found) or raises
`error({wait_timeout, Reason})`; none returns an atom like `timeout` for the
caller to forget to check.
""".

-export([
    idle/1,
    until/1,
    until/2,
    until/3,
    value/2,
    dead/1,
    dead/2,
    monitored_by/2,
    monitored_by/3,
    class/1,
    class/2,
    caching/0,
    sync/1
]).

-define(DEFAULT_TIMEOUT_MS, 6000).
-define(DEFAULT_INTERVAL_MS, 5).

-doc "`until/2` with the default budget (6 s).".
-spec until(fun(() -> boolean())) -> ok.
until(Pred) ->
    until(Pred, ?DEFAULT_TIMEOUT_MS).

-doc "Poll `Pred` every 5 ms until it returns `true` or `TimeoutMs` elapses.".
-spec until(fun(() -> boolean()), non_neg_integer()) -> ok.
until(Pred, TimeoutMs) ->
    until(Pred, TimeoutMs, ?DEFAULT_INTERVAL_MS).

-doc """
Poll `Pred` every `IntervalMs` until it returns `true`. Raises
`error({wait_timeout, {predicate, LastResult}})` after `TimeoutMs`. The
predicate is evaluated one final time at the deadline, so a condition that
becomes true just as the budget ends still passes.
""".
-spec until(fun(() -> boolean()), non_neg_integer(), pos_integer()) -> ok.
until(Pred, TimeoutMs, IntervalMs) when is_function(Pred, 0) ->
    Step = fun() ->
        case Pred() of
            true -> {done, ok};
            Other -> {pending, Other}
        end
    end,
    poll(Step, erlang:monotonic_time(millisecond) + TimeoutMs, IntervalMs).

-doc """
Poll `Probe` every 5 ms until it returns `{ok, Value}`, and return `Value`
(for a wait whose condition also finds what the test needs next). Raises
`error({wait_timeout, {predicate, LastResult}})` after `TimeoutMs`.
""".
-spec value(fun(() -> {ok, T} | term()), non_neg_integer()) -> T.
value(Probe, TimeoutMs) when is_function(Probe, 0) ->
    Step = fun() ->
        case Probe() of
            {ok, Value} -> {done, Value};
            Other -> {pending, Other}
        end
    end,
    poll(Step, erlang:monotonic_time(millisecond) + TimeoutMs, ?DEFAULT_INTERVAL_MS).

poll(Step, Deadline, IntervalMs) ->
    case Step() of
        {done, Value} ->
            Value;
        {pending, Last} ->
            Now = erlang:monotonic_time(millisecond),
            case Now >= Deadline of
                true ->
                    error({wait_timeout, {predicate, Last}});
                false ->
                    %% sleep: the poll interval of the one waiter; every other test polls through here
                    timer:sleep(min(IntervalMs, Deadline - Now)),
                    poll(Step, Deadline, IntervalMs)
            end
    end.

-doc """
Block until `Pid` itself lists the process registered as `Name` in its
`monitored_by` set (polls `process_info/2`; raises
`error({wait_timeout, {predicate, false}})` if it never does, or `Pid` is dead).

Use it before killing a process that a watcher (e.g. `beamtalk_class_monitor`)
must see die with reason `killed`. A watcher's `watch/2` reply only means it
*requested* the monitor; that request reaches `Pid` as a signal, and the BEAM
orders signals only per sender pair, so a test's own `exit(Pid, kill)` can
overtake it. The watcher then gets `'DOWN'` with `noproc` -- which the class
monitor treats as a deliberate stop and does not restart (BT-5102, BT-5106).
""".
-spec monitored_by(pid(), atom()) -> ok.
monitored_by(Pid, Name) ->
    monitored_by(Pid, Name, ?DEFAULT_TIMEOUT_MS).

-doc "`monitored_by/2` with an explicit budget in milliseconds.".
-spec monitored_by(pid(), atom(), non_neg_integer()) -> ok.
monitored_by(Pid, Name, TimeoutMs) when is_pid(Pid), is_atom(Name) ->
    until(
        fun() ->
            case {whereis(Name), process_info(Pid, monitored_by)} of
                {undefined, _} -> false;
                {_, undefined} -> false;
                {Watcher, {monitored_by, By}} -> lists:member(Watcher, By)
            end
        end,
        TimeoutMs
    ).

-doc "`dead/2` with the default budget.".
-spec dead(pid() | [pid()]) -> ok.
dead(PidOrPids) -> dead(PidOrPids, ?DEFAULT_TIMEOUT_MS).

-doc """
Block until every pid is dead, using a monitor and its `'DOWN'` message (no
sleep, no polling). An already-dead pid returns immediately. Raises
`error({wait_timeout, {alive, Pids}})` on timeout.
""".
-spec dead(pid() | [pid()], non_neg_integer()) -> ok.
dead(Pid, TimeoutMs) when is_pid(Pid) ->
    dead([Pid], TimeoutMs);
dead(Pids, TimeoutMs) when is_list(Pids) ->
    Refs = [{monitor(process, P), P} || P <- Pids],
    Deadline = erlang:monotonic_time(millisecond) + TimeoutMs,
    await_down(Refs, Deadline).

await_down([], _Deadline) ->
    ok;
await_down([{Ref, Pid} | Rest] = All, Deadline) ->
    Left = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {'DOWN', Ref, process, Pid, _} -> await_down(Rest, Deadline)
    after Left ->
        [demonitor(R, [flush]) || {R, _} <- All],
        error({wait_timeout, {alive, [P || {_, P} <- All]}})
    end.

-doc "`class/2` with the default budget.".
-spec class(atom()) -> ok.
class(ClassName) -> class(ClassName, ?DEFAULT_TIMEOUT_MS).

-doc "Block until `ClassName` is registered as a live class process.".
-spec class(atom(), non_neg_integer()) -> ok.
class(ClassName, TimeoutMs) ->
    try
        until(
            fun() -> beamtalk_class_registry:whereis_class(ClassName) =/= undefined end,
            TimeoutMs
        )
    catch
        error:{wait_timeout, _} -> error({class_not_registered, ClassName})
    end.

-doc """
Synchronise with a process: return once it has handled every message sent to
it before this call. OTP processes (pid or registered name) are synced with
`sys:get_state/2`, which crashes the test if the process is dead or
unresponsive; plain processes (no `$ancestors`) fall back to `idle/1`.
Returns `ok`.
""".
-spec sync(pid() | atom()) -> ok.
sync(Name) when is_atom(Name) ->
    case whereis(Name) of
        undefined -> error({noproc, Name});
        Pid -> sync(Pid)
    end;
sync(Pid) when is_pid(Pid) ->
    case process_info(Pid, {dictionary, '$ancestors'}) of
        undefined ->
            error({noproc, Pid});
        {_, undefined} ->
            idle(Pid);
        {_, _Ancestors} ->
            _ = sys:get_state(Pid, ?DEFAULT_TIMEOUT_MS),
            ok
    end.

-doc """
Synchronise with a plain (non-OTP) process, where `sync/1` cannot work:
return once `Pid` is blocked in a `receive` with an empty message queue, i.e.
it has consumed everything sent to it so far. Returns `ok` immediately if the
process is dead. Only meaningful for messages already sent by the caller.
A list of pids is synchronised one after another.
""".
-spec idle(pid() | [pid()]) -> ok.
idle(Pids) when is_list(Pids) ->
    lists:foreach(fun idle/1, Pids);
idle(Pid) ->
    until(
        fun() ->
            case process_info(Pid, [status, message_queue_len]) of
                undefined -> true;
                [{status, waiting}, {message_queue_len, 0}] -> true;
                _ -> false
            end
        end
    ).

-doc """
Wait until the runtime caches answers again after a load. Loading a class module pauses the
caches, and they resume just after the load has returned (`beamtalk_code_switch`).
""".
-spec caching() -> ok.
caching() ->
    %% The last resume lowers the count first, and puts the generation then.
    until(fun() ->
        not beamtalk_class_derived_cache:is_paused() andalso
            beamtalk_class_derived_cache:generation() =/= undefined
    end).
