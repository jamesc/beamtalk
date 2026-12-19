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
processes); the row is `{ClassName, Generation, Remover | none}`.
""".

-include_lib("kernel/include/logger.hrl").

-export([mark/1, unmark/1, in_progress/1, generation/1, changed_since/2, ensure_table/0]).
-export([with_restart_lock/2, await_restarts/1]).

-define(TABLE, beamtalk_class_removals).
%% A removal waits this long for a restart in flight; a restart whose `init/1`
%% hangs longer is left to stop itself (`changed_since/2` after `start/2`).
-define(AWAIT_RESTARTS_MS, 5000).

-doc "Mark `ClassName` as being removed by the calling process and bump its generation.".
-spec mark(atom()) -> ok.
mark(ClassName) ->
    ensure_table(),
    _ = ets:update_counter(?TABLE, ClassName, {2, 1}, {ClassName, 0, none}),
    true = ets:update_element(?TABLE, ClassName, {3, self()}),
    ok.

-doc "Clear the calling process's mark on `ClassName`. The generation stays.".
-spec unmark(atom()) -> ok.
unmark(ClassName) ->
    try
        _ = ets:select_replace(?TABLE, [
            {{ClassName, '$1', self()}, [], [{{{element, 1, '$_'}, '$1', none}}]}
        ]),
        ok
    catch
        error:badarg -> ok
    end.

-doc "Whether a live process is removing `ClassName`.".
-spec in_progress(atom()) -> boolean().
in_progress(ClassName) ->
    try ets:lookup(?TABLE, ClassName) of
        [{_, _, Pid}] when is_pid(Pid) -> is_process_alive(Pid);
        _ -> false
    catch
        error:badarg -> false
    end.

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
mark. Bounded (5 s); on timeout the removal goes on and the late restart stops
itself when it sees the mark.
""".
-spec await_restarts(atom()) -> ok.
await_restarts(ClassName) ->
    case
        beamtalk_fifo_lock:with_lock(restart_lock(ClassName), ?AWAIT_RESTARTS_MS, fun() -> ok end)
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
    case ets:whereis(?TABLE) of
        undefined ->
            beamtalk_ets_heir:ensure_shared_table(?TABLE, [set, public, named_table]);
        _ ->
            ok
    end.
