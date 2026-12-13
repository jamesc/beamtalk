%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_ws_conn_cap).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Caps on live WebSocket connections (BT-5127, BT-5185).

Ranch's `max_connections` counts a socket only until it is upgraded:
`cowboy_websocket:takeover/7` calls `ranch:remove_connection/1`, so an
upgraded WebSocket no longer counts and the listener-level cap does not bound
WebSockets at all. This module counts them itself, in two budgets:

* **pre-auth** (`ws_max_preauth_connections`, default 32): sockets that have
  not authenticated yet. When it is full, a new socket evicts the *oldest*
  unauthenticated one instead of being refused. The evicted handler gets
  `{beamtalk_ws_conn_cap, evicted}` and closes when it next reads its mailbox.
* **authenticated** (`ws_max_connections`, default 256): a socket moves here
  on successful auth (`promote/0`). Authenticated sockets are never evicted;
  over this cap the socket is refused.

Eviction only takes a pre-auth *slot*; it never refuses a correct auth
(BT-5744). A handler processes its frames and the eviction notice in arrival
order, so an auth frame it has already received is checked before the notice
is read, and `promote/0` admits it even if its pre-auth row was taken in the
meantime (the authenticated budget is the only limit it is held to); the late
notice is then ignored. What eviction does bound is a socket that has sent
nothing yet: a flood of more than `ws_max_preauth_connections` new sockets
inside one client's round trip still closes that client before its auth
frame arrives. Idle unauthenticated sockets therefore cannot lock out a client
that opens its connection and authenticates; only a sustained flood faster
than that round trip can, which is what the budget trades for not refusing
new sockets outright.

The handler takes a pre-auth slot in `websocket_init/1` and gives back
whatever it holds in `terminate/3` (both run in the process that owns the
socket). A pre-auth slot *is* its row (keyed by pid), and the pre-auth count
is the number of those rows, so the count and the rows cannot disagree: a
socket is counted from the instant its row is in, and a handler killed without
running `terminate/3` leaves a dead row; it is dropped when a newcomer finds
the budget over (`prune_dead/0`). A socket inserts its row first and only then
checks the budget; if it is over, it evicts the oldest *other* unauthenticated
rows, recounting after each, until the budget holds again. Concurrent
newcomers share the excess between them and each recount sees the others'
work, so no newcomer is left with a victim list a rival has already emptied: a
socket is never refused for want of a victim (BT-6133). Evictors take turns,
so the excess is evicted exactly once. The authenticated budget is a counter
reserved by an atomic compare-and-set (`ets:select_replace/2`), so two sockets
racing for the last slot cannot both lose (or both win), and a refusal never
overshoots the limit.

The table is owned by `beamtalk_repl_server` (`new/0`). If that process
restarts, the table is recreated empty while old handlers may live on, so a
handler monitors the owner (`monitor_owner/0`) and closes when it goes: the
new table then starts consistent.
""".

-export([
    new/0,
    acquire/0,
    promote/0,
    release/0,
    limit/0,
    preauth_limit/0,
    count/0,
    count/1,
    monitor_owner/0
]).

-define(TABLE, beamtalk_ws_conn_cap).
-define(DEFAULT_LIMIT, 256).
-define(DEFAULT_PREAUTH_LIMIT, 32).

-type class() :: pre_auth | authenticated.

-doc "Create the slot table. Call from the process that should own it.".
-spec new() -> ok.
new() ->
    case ets:whereis(?TABLE) of
        undefined ->
            ?TABLE = ets:new(?TABLE, [named_table, public, set, {write_concurrency, true}]),
            true = ets:insert(?TABLE, {{count, authenticated}, 0}),
            ok;
        _ ->
            ok
    end.

-doc "Authenticated-connection cap (`beamtalk_workspace` env `ws_max_connections`).".
-spec limit() -> pos_integer().
limit() ->
    env_limit(ws_max_connections, ?DEFAULT_LIMIT).

-doc "Unauthenticated-connection cap (env `ws_max_preauth_connections`).".
-spec preauth_limit() -> pos_integer().
preauth_limit() ->
    env_limit(ws_max_preauth_connections, ?DEFAULT_PREAUTH_LIMIT).

env_limit(Key, Default) ->
    case application:get_env(beamtalk_workspace, Key, Default) of
        N when is_integer(N), N > 0 -> N;
        _ -> Default
    end.

-doc "Live WebSocket connections holding a slot, both budgets.".
-spec count() -> non_neg_integer().
count() ->
    count(pre_auth) + count(authenticated).

-doc "Live WebSocket connections holding a slot in one budget.".
-spec count(class()) -> non_neg_integer().
count(pre_auth) ->
    case ets:whereis(?TABLE) of
        undefined -> 0;
        _ -> ets:select_count(?TABLE, [{{'$1', pre_auth, '_'}, [{is_pid, '$1'}], [true]}])
    end;
count(authenticated) ->
    case ets:whereis(?TABLE) of
        undefined -> 0;
        _ -> ets:lookup_element(?TABLE, {count, authenticated}, 2, 0)
    end.

-doc """
Take a pre-auth slot for the calling process. When the pre-auth budget is
full this evicts the oldest other unauthenticated holder, so it always
succeeds (`{error, at_capacity}` stays in the type for callers, but a
pre-auth socket is never refused, BT-6133).
""".
-spec acquire() -> ok | {error, at_capacity}.
acquire() ->
    case ets:whereis(?TABLE) of
        undefined ->
            %% No listener owns the table (handler used outside the server):
            %% nothing to count against.
            ok;
        _ ->
            true = ets:insert(?TABLE, {self(), pre_auth, stamp()}),
            Limit = preauth_limit(),
            case count(pre_auth) > Limit of
                true -> trim_preauth(Limit);
                false -> ok
            end
    end.

-doc """
Move the calling process from the pre-auth budget to the authenticated one,
after a successful auth. `{error, at_capacity}` when the authenticated budget
is full; the caller then keeps nothing it must release beyond `release/0`.
A caller whose pre-auth slot was taken by an eviction while its auth was in
flight is still admitted (BT-5744): the caller gets an authenticated row of
its own.
""".
-spec promote() -> ok | {error, at_capacity}.
promote() ->
    case ets:whereis(?TABLE) of
        undefined ->
            ok;
        _ ->
            case reserve(authenticated, limit()) of
                {error, at_capacity} ->
                    {error, at_capacity};
                ok ->
                    %% Only a pre-auth row moves. An evictor may have taken it
                    %% while this auth was in flight: the
                    %% socket authenticated all the same, so it gets a fresh
                    %% authenticated row for the count just reserved.
                    Self = self(),
                    case
                        ets:select_replace(?TABLE, [
                            {{Self, pre_auth, '$1'}, [], [{{Self, authenticated, '$1'}}]}
                        ])
                    of
                        1 ->
                            ok;
                        0 ->
                            Row = {Self, authenticated, stamp()},
                            case ets:insert_new(?TABLE, Row) of
                                true ->
                                    ok;
                                false ->
                                    %% Already authenticated (a repeat call):
                                    %% it holds its slot, so give this one back.
                                    _ = ets:update_counter(
                                        ?TABLE, {count, authenticated}, -1
                                    ),
                                    ok
                            end
                    end
            end
    end.

-doc "Give the calling process's slot back, whichever budget (idempotent).".
-spec release() -> ok.
release() ->
    case ets:whereis(?TABLE) of
        undefined -> ok;
        _ -> drop_row(self())
    end.

-doc """
Monitor the table's owner, so a handler can close when the owner (and with
it the table) goes away. `undefined` when there is no table.
""".
-spec monitor_owner() -> reference() | undefined.
monitor_owner() ->
    case ets:whereis(?TABLE) of
        undefined ->
            undefined;
        Tid ->
            case ets:info(Tid, owner) of
                Owner when is_pid(Owner) -> erlang:monitor(process, Owner);
                _ -> undefined
            end
    end.

%%% Internal

%% Authenticated budget only. Atomic: the counter is the only arbiter, so two callers racing for the
%% last slot get exactly one `ok`. Over the limit, prune dead holders once
%% and try again.
reserve(Class, Limit) ->
    case try_reserve(Class, Limit) of
        ok ->
            ok;
        full ->
            prune_dead(),
            case try_reserve(Class, Limit) of
                ok -> ok;
                full -> {error, at_capacity}
            end
    end.

%% Compare-and-set: the counter only moves while it is below the limit, so a
%% refused caller never holds a transient +1 that could make a concurrent
%% caller see "full".
try_reserve(Class, Limit) ->
    Key = {count, Class},
    Spec = [{{Key, '$1'}, [{'<', '$1', Limit}], [{{{const, Key}, {'+', '$1', 1}}}]}],
    case ets:select_replace(?TABLE, Spec) of
        1 -> ok;
        0 -> full
    end.

%% Remove `Pid`'s row and give its authenticated count back (a pre-auth slot
%% is only its row). `ets:take/2` is atomic, so a
%% row is counted down exactly once whoever removes it.
drop_row(Pid) ->
    case ets:take(?TABLE, Pid) of
        [{Pid, authenticated, _Stamp}] ->
            _ = ets:update_counter(?TABLE, {count, authenticated}, -1),
            ok;
        [{Pid, pre_auth, _Stamp}] ->
            ok;
        [] ->
            ok
    end.

prune_dead() ->
    Holders = ets:select(?TABLE, [{{'$1', '_', '_'}, [{is_pid, '$1'}], ['$1']}]),
    lists:foreach(
        fun(Pid) ->
            case is_process_alive(Pid) of
                true -> ok;
                false -> drop_row(Pid)
            end
        end,
        Holders
    ).

%% A row's age stamp: strictly increasing across the node, so sorting by it
%% is acquisition order. `erlang:monotonic_time/0` is not: on Windows its
%% clock is coarse, back-to-back acquisitions got the same value, and the
%% `{Stamp, Pid}` sort then fell back to pid order, evicting a newer socket
%% than the oldest (BT-5869).
-spec stamp() -> integer().
stamp() ->
    erlang:unique_integer([monotonic]).

%% The pre-auth budget is over: evict the oldest *other* unauthenticated row,
%% and recount, until it holds. Evictors take turns (`lock_evictions/0`) and
%% the count is taken afresh after every eviction, so the excess is evicted
%% exactly once and no victim list goes stale. The
%% delete only matches a row still in `pre_auth`, so a holder that has just
%% authenticated is never evicted, and two evictors never take the same row.
%% The caller's own row is never a victim, and an over-budget table holds at
%% least `limit` rows besides it, so there is always one to take.
trim_preauth(Limit) ->
    lock_evictions(),
    try
        prune_dead(),
        evict_until(Limit)
    after
        ets:delete_object(?TABLE, {evict_lock, self()})
    end.

%% One evictor at a time. Without this, two evictors that both saw the same
%% excess each took a victim and the budget ended one short (found by running
%% the flood test 50 times under load). The section holds a few ETS calls and
%% never blocks, so a waiter only yields until the holder is done; a holder
%% that died inside it is dropped by the next waiter.
lock_evictions() ->
    case ets:insert_new(?TABLE, {evict_lock, self()}) of
        true ->
            ok;
        false ->
            case ets:lookup(?TABLE, evict_lock) of
                [{evict_lock, Holder}] ->
                    case is_process_alive(Holder) of
                        true -> erlang:yield();
                        false -> ets:delete_object(?TABLE, {evict_lock, Holder})
                    end;
                [] ->
                    ok
            end,
            lock_evictions()
    end.

evict_until(Limit) ->
    case count(pre_auth) > Limit of
        false ->
            ok;
        true ->
            _ = evict_oldest_other(),
            evict_until(Limit)
    end.

evict_oldest_other() ->
    Self = self(),
    Candidates = lists:sort(
        ets:select(?TABLE, [
            {{'$1', pre_auth, '$2'}, [{is_pid, '$1'}, {'=/=', '$1', Self}], [{{'$2', '$1'}}]}
        ])
    ),
    evict_first(Candidates).

evict_first([]) ->
    none;
evict_first([{_Stamp, Victim} | Rest]) ->
    case ets:select_delete(?TABLE, [{{Victim, pre_auth, '_'}, [], [true]}]) of
        1 ->
            Victim ! {?MODULE, evicted},
            Victim;
        0 ->
            evict_first(Rest)
    end.
