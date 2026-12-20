%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_removal).

%%% **DDD Context:** Runtime Context

-moduledoc """
The removal marker of a class (BT-6427).

`removeFromSystem` marks the class before it unwatches it. A lazy restart
(`beamtalk_class_registry:restart_class/1`) does not take the class edit lock,
so it can be part-way through (past its metadata check, name not yet registered)
while the removal runs; the removal's scan for a replacement cannot see it, and
when its `start/2` returns the removed class is live again, with a fresh
metadata row, so the row cannot say that a removal happened.

Each mark bumps a per-class generation that is never reset. A restart reads
`generation/1` before its metadata check and calls `changed_since/2` after
`start/2` returns: a removal that began, or finished, in between is seen, and the
restart stops what it started. A restart that registers its name before the
mark is set is found by the removal's own scan instead.

The two reads alone let a removal return while a restart that read the
generation before the mark is still in `start/2` (BT-6485): the removal's scan
finds no name, the removal returns, and the restart registers the class a
moment before `changed_since/2` makes it stop itself, so a lookup just after the
removal answers a live class. A lazy restart therefore runs its
`changed_since/2` check and its `start/2` under a per-class restart lock
(`with_restart_lock/2`), and the removal waits for that lock once its mark is
set (`await_restarts/1`). A restart that held the lock has registered its name
(or failed) before the removal goes on, so the removal's scan finds it; one that
takes the lock later sees the mark and starts nothing. The class monitor's eager
restart takes no lock: the removal's synchronous `unwatch` already waits for it,
and the lock holder itself calls the monitor (`watch/2` from `start/2`).

`in_progress/1` is true while a live process holds the mark; a mark whose
process died is ignored, so a removal that crashed cannot block recovery for
good. The marks live in a shared ETS table (the callers are arbitrary
processes); the row is `{ClassName, Generation, Remover | none}`. A removal that drops
the class's row records its generation under `{row_dropped, ClassName}` (`row_dropped/1`),
so a read can tell a removal that removed the class from one that raised after its mark
(`removed_since/2`, BT-6518).

`await_mark/3` is the one wait for a marked operation on a class (BT-6497), a removal
(`await/1,2`) or a rename (`beamtalk_class_registry:mark_renaming/2`).
""".

-include_lib("kernel/include/logger.hrl").

-export([
    mark/1,
    unmark/1,
    in_progress/1,
    generation/1,
    changed_since/2,
    removed_since/2,
    row_dropped/1,
    await/1,
    await/2,
    await_mark/3,
    wake/1,
    wait_ms/0,
    ensure_table/0
]).
-export([with_restart_lock/2, await_restarts/1]).

-define(TABLE, beamtalk_class_removals).
-define(WAITERS, beamtalk_class_removal_waiters).
%% The key of a class's row-dropped generation in `?TABLE` (`row_dropped/1`, BT-6518).
-define(DROPPED(ClassName), {row_dropped, ClassName}).
%% A removal waits this long for a restart in flight; a restart whose `init/1`
%% hangs longer is left to stop itself (`changed_since/2` after `start/2`). The
%% `class_restart_await` entry of `fifo_lock_timeout_ms` overrides it (tests).
-define(AWAIT_RESTARTS_MS, 5000).

%% A marked operation on a class: the key of its waiters (`await_mark/3`, `wake/1`).
-type mark() :: {removal | rename, atom()}.
-export_type([mark/0]).

-doc """
Mark `ClassName` as being removed by the calling process and bump its generation. The
remover is recorded before the generation moves, so a reader that sees the new generation
also sees the removal running.
""".
-spec mark(atom()) -> ok.
mark(ClassName) ->
    ensure_table(),
    _ = ets:insert_new(?TABLE, {ClassName, 0, none}),
    true = ets:update_element(?TABLE, ClassName, {3, self()}),
    _ = ets:update_counter(?TABLE, ClassName, {2, 1}),
    ok.

-doc "Clear the calling process's mark on `ClassName`. The generation stays.".
-spec unmark(atom()) -> ok.
unmark(ClassName) ->
    try
        ets:select_replace(?TABLE, [
            {{ClassName, '$1', self()}, [], [{{{element, 1, '$_'}, '$1', none}}]}
        ])
    of
        %% Only a caller that held the mark clears it; a no-op unmark (another removal
        %% re-marked the class) wakes nobody.
        1 ->
            wake({removal, ClassName});
        0 ->
            ok
    catch
        error:badarg -> ok
    end.

-doc "Tell every `await_mark/3` caller on `Key` that its mark was cleared.".
-spec wake(mark()) -> ok.
wake(Key) ->
    %% The waiters table can be gone (its creator exited): nobody is waiting.
    try ets:take(?WAITERS, Key) of
        Waiters ->
            lists:foreach(
                fun({_, _Pid, Alias}) -> Alias ! {class_mark_cleared, Alias} end, Waiters
            )
    catch
        error:badarg -> ok
    end.

-doc "The bound of a wait for a removal: `class_removal_wait_ms` of `beamtalk_runtime`, 5000 by default.".
-spec wait_ms() -> pos_integer().
wait_ms() ->
    application:get_env(beamtalk_runtime, class_removal_wait_ms, 5000).

-doc "`await/2` bounded by `wait_ms/0`.".
-spec await(atom()) -> ok | {error, timeout}.
await(ClassName) ->
    await(ClassName, wait_ms()).

-doc "Wait until no live process removes `ClassName`, for at most `TimeoutMs` (`await_mark/3`).".
-spec await(atom(), timeout()) -> ok | {error, timeout}.
await(ClassName, TimeoutMs) ->
    Self = self(),
    case remover(ClassName) of
        Self ->
            %% The removal's own process cannot wait for its own unmark (BT-6499).
            ok;
        _ ->
            Deadline = erlang:monotonic_time(millisecond) + TimeoutMs,
            await_mark({removal, ClassName}, fun() -> remover(ClassName) end, Deadline)
    end.

-doc """
Wait until `Holder()` answers `none` (no live process holds the mark `Key`) or the monotonic
`Deadline` (ms) passes: `ok`, or `{error, timeout}`. No polling: a waiter registers before
it reads the mark again, `wake/1` wakes it, and a monitor sees the holder die.
""".
-spec await_mark(mark(), fun(() -> pid() | none), integer()) -> ok | {error, timeout}.
await_mark(Key, Holder, Deadline) ->
    case Holder() of
        none ->
            ok;
        _ ->
            %% An alias, so a wake that arrives after `unalias/1` is dropped by the runtime
            %% and never reaches the caller's mailbox.
            Tag = erlang:alias(),
            ok = register_waiter(Key, Tag),
            Result = wait_for_mark(Key, Holder, Tag, Deadline),
            forget_waiter(Key, Tag),
            true = erlang:unalias(Tag),
            receive
                {class_mark_cleared, Tag} -> ok
            after 0 -> ok
            end,
            Result
    end.

%% Wait until no live process holds the mark. A wake or the death of the process that
%% was watched is re-checked: another operation may hold the mark by then, and the wait
%% goes on against the same deadline.
-spec wait_for_mark(mark(), fun(() -> pid() | none), reference(), integer()) ->
    ok | {error, timeout}.
wait_for_mark(Key, Holder, Tag, Deadline) ->
    case Holder() of
        none ->
            ok;
        Pid ->
            Ref = erlang:monitor(process, Pid),
            Left = max(0, Deadline - erlang:monotonic_time(millisecond)),
            receive
                {class_mark_cleared, Tag} ->
                    erlang:demonitor(Ref, [flush]),
                    %% The registration is spent: the next wait registers again.
                    ok = register_waiter(Key, Tag),
                    wait_for_mark(Key, Holder, Tag, Deadline);
                {'DOWN', Ref, process, _, _} ->
                    wait_for_mark(Key, Holder, Tag, Deadline)
            after Left ->
                erlang:demonitor(Ref, [flush]),
                {error, timeout}
            end
    end.

%% Register as a waiter, creating the table when its owner is gone (a runtime started
%% without the app, as in tests, owns it by whichever process made it first).
-spec register_waiter(mark(), reference()) -> ok.
register_waiter(Key, Tag) ->
    ok = ensure_table(),
    true = ets:insert(?WAITERS, {Key, self(), Tag}),
    ok.

%% The waiters table can be gone by now when the remover that created it (a runtime
%% started without the app, as in tests) has exited: nothing is left to forget then.
-spec forget_waiter(mark(), reference()) -> ok.
forget_waiter(Key, Tag) ->
    try
        true = ets:delete_object(?WAITERS, {Key, self(), Tag}),
        ok
    catch
        error:badarg -> ok
    end.

-spec remover(atom()) -> pid() | none.
remover(ClassName) ->
    try ets:lookup(?TABLE, ClassName) of
        [{_, _, Pid}] when is_pid(Pid) ->
            case is_process_alive(Pid) of
                true -> Pid;
                false -> none
            end;
        _ ->
            none
    catch
        error:badarg -> none
    end.

-doc "Whether a live process is removing `ClassName`.".
-spec in_progress(atom()) -> boolean().
in_progress(ClassName) ->
    remover(ClassName) =/= none.

-doc "How many removals of `ClassName` have started (0 when none).".
-spec generation(atom()) -> non_neg_integer().
generation(ClassName) ->
    try ets:lookup(?TABLE, ClassName) of
        [{_, Gen, _}] -> Gen;
        [] -> 0
    catch
        error:badarg -> 0
    end.

-doc "Whether a removal of `ClassName` began after `Generation` was read, or is running.".
-spec changed_since(atom(), non_neg_integer()) -> boolean().
changed_since(ClassName, Generation) ->
    generation(ClassName) =/= Generation orelse in_progress(ClassName).

-doc """
Whether a removal of `ClassName` has dropped the class's row since `Generation` was read
(BT-6513): a removal marked after that read whose remover has called `row_dropped/1`. A
removal that is still running and has not dropped the row is not counted: a removal takes
effect when it drops the row (BT-6499), so a read that overlaps it answers from the row while
the row is there. A removal that ended without dropping the row (it raised after its mark, or
its process died before the drop) removed nothing and is not counted either (BT-6518).

The drop is recorded after the row goes, by the next call of the remover. A remover whose
process dies between the two is accepted: its drop is not recorded, so a read that began
before its mark and meets a class defined under the name since answers that class, not
`class_not_found`.
""".
-spec removed_since(atom(), non_neg_integer()) -> boolean().
removed_since(ClassName, Generation) ->
    dropped_generation(ClassName) > Generation.

-doc """
Record that the calling process's removal of `ClassName` has dropped the class's row: from
now on `removed_since/2` answers `true` for a read that began before this removal's mark. A
no-op for a caller that does not hold the mark. The row is dropped before this is recorded.
A read in between finds no row, which is gone already, or the row of a class a define put
under the name meanwhile (BT-6493), which it answers from while the removal is running, as
before the drop.
""".
-spec row_dropped(atom()) -> ok.
row_dropped(ClassName) ->
    Self = self(),
    try ets:lookup(?TABLE, ClassName) of
        [{_, Gen, Self}] ->
            true = ets:insert(?TABLE, {?DROPPED(ClassName), Gen, none}),
            ok;
        _ ->
            ok
    catch
        error:badarg -> ok
    end.

%% The generation of the last removal of `ClassName` that dropped its row (0 when none).
-spec dropped_generation(atom()) -> non_neg_integer().
dropped_generation(ClassName) ->
    try ets:lookup(?TABLE, ?DROPPED(ClassName)) of
        [{_, Gen, _}] -> Gen;
        [] -> 0
    catch
        error:badarg -> 0
    end.

-doc """
Run a lazy restart's check and start of `ClassName` (`Fun`) under the class's
restart lock, so that `await_restarts/1` waits for it. The class monitor's own
process runs `Fun` without the lock (see the moduledoc). The wait for the lock is
unbounded, like the start itself, which `beamtalk_class_sup` already serialises;
`{error, {restart_lock_unavailable, ClassName, lost}}` only if the lock table is
lost.
""".
-spec with_restart_lock(atom(), fun(() -> T)) ->
    T | {error, {restart_lock_unavailable, atom(), term()}}.
with_restart_lock(ClassName, Fun) ->
    case whereis(beamtalk_class_monitor) =:= self() of
        true ->
            Fun();
        false ->
            case beamtalk_fifo_lock:with_lock(restart_lock(ClassName), infinity, Fun) of
                {ok, Answer} -> Answer;
                {error, Reason} -> {error, {restart_lock_unavailable, ClassName, Reason}}
            end
    end.

-doc """
Wait until no lazy restart of `ClassName` is between its check and the end of its
`start/2`. Called by a removal after `mark/1`: every restart that checked before
the mark has then registered its name or failed, and every later one sees the
mark. Bounded (5 s, or the `class_restart_await` entry of the `beamtalk_runtime`
application variable `fifo_lock_timeout_ms`, `beamtalk_fifo_lock:configured_timeout/2`);
on timeout the removal goes on and the late restart stops itself when it sees the
mark.
""".
-spec await_restarts(atom()) -> ok.
await_restarts(ClassName) ->
    case
        beamtalk_fifo_lock:with_lock(
            restart_lock(ClassName),
            beamtalk_fifo_lock:configured_timeout(class_restart_await, ?AWAIT_RESTARTS_MS),
            fun() -> ok end
        )
    of
        {ok, ok} ->
            ok;
        {error, Reason} ->
            ?LOG_WARNING(
                "removeFromSystem: a restart of '~p' still in flight (~p); it stops itself",
                [ClassName, Reason],
                #{class => ClassName, domain => [beamtalk, runtime]}
            ),
            ok
    end.

-spec restart_lock(atom()) -> {atom(), restart, atom()}.
restart_lock(ClassName) ->
    {?MODULE, restart, ClassName}.

-doc """
Create the marks table. `beamtalk_runtime_app` calls it at start so the app
master owns the table and `beamtalk_ets_heir` adopts it: created lazily by the
first remover, a short-lived eval process would own it and its death would reset
every generation to 0. `mark/1` still calls it as a fallback for a runtime
started without the app (tests).
""".
-spec ensure_table() -> ok.
ensure_table() ->
    ok = ensure_shared(?TABLE, [set, public, named_table]),
    ensure_shared(?WAITERS, [bag, public, named_table]).

-spec ensure_shared(atom(), list()) -> ok.
ensure_shared(Table, Opts) ->
    case ets:whereis(Table) of
        undefined -> beamtalk_ets_heir:ensure_shared_table(Table, Opts);
        _ -> ok
    end.
