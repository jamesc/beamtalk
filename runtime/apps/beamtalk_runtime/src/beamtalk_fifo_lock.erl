%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_fifo_lock).

%%% **DDD Context:** Actor System Context

-moduledoc """
Node-local FIFO mutex keyed by any term, with a bounded wait (BT-3994).

Built for `beamtalk_supervisor:supervise/2`, which must serialise racing
starts of one supervisor class. It replaces `global:trans/4`, which retries a
held lock with randomised back-off (so a caller can wait seconds past the
release) and waits forever behind a holder whose critical section hangs.

## Mechanism

No server process: a public `ordered_set` ETS table holds one queue row per
caller, `{{Key, Seq}, Pid, Ref}`, where `Seq` is a monotonic unique integer
taken on arrival, and at most one holder row per key, `{{Key, holder}, Row}`.
Callers queue in `Seq` order; the head of the queue enters by creating the
holder row with `ets:insert_new/2`.

  * **Acquire** inserts the caller's queue row, waits until it is the head,
    then claims the holder row.
  * **Mutual exclusion** rests on that one atomic `insert_new`, not on the
    queue order (BT-5745). Taking `Seq` and inserting the queue row are two
    steps, so a caller descheduled between them can queue ahead of a later
    arrival that has already entered. It is then the head, but finds the
    holder row taken and waits on the holder, as any waiter does.
  * **Release** deletes the holder's two rows and sends `{Ref, lock_released}`
    to the new head, which wakes at once (no back-off).
  * **Holder death**: every waiter monitors the row it waits behind (the
    head, or the holder when it is the head itself). A `'DOWN'` deletes
    exactly that caller's rows (`ets:delete_object/2`, so a row the holder
    already released is untouched) and the queue moves on.
  * **Bounded wait**: a waiter that reaches its deadline removes its own row,
    passes the turn on to whoever is now the head (it may have become the
    head in the meantime) and returns `{error, timeout}`.

Waiters also re-check the head every `?POLL_MS`, so a head that changed
without notifying them (it was released to another waiter, who then died) is
re-monitored. The row of a waiter that died while queued is dropped the same
way once it reaches the head. The critical section runs in the caller's own
process.

## Contract

  * **Not re-entrant.** A process that already holds or waits for `Key` and
    calls `with_lock/3` on it again would queue behind itself, so this raises
    `{recursive_lock, Key}` instead (unlike `global:trans/4`, which nests).
  * **Keys compare exactly.** Use atoms, tuples of atoms and the like: the
    table's `==` ordering would treat `1` and `1.0` as one key.
  * **Table.** `ensure_table/0` is called at runtime start
    (`beamtalk_runtime_app`), so the app master owns the table and
    `beamtalk_ets_heir` adopts it. If the table is nonetheless lost while a
    caller waits, that caller answers `{error, lost}` rather than continue
    without mutual exclusion.
  * **Late notices.** When a waiter gives up at its deadline at the same time
    as a release, a `{Ref, lock_released}` notice (a reference the receiver
    has stopped matching on) can arrive after `with_lock/3` returned. It is
    harmless; a `gen_server` caller sees it as an unknown `handle_info`.
""".

-export([
    with_lock/3,
    with_lock_or_raise/4, with_lock_or_raise/5,
    configured_timeout/2,
    queue/1,
    ensure_table/0
]).

-define(TABLE, beamtalk_fifo_locks).
-define(POLL_MS, 200).

%% BT-5745: EUnit parks a caller between taking its sequence number and
%% queueing, to replay the interleaving that once admitted two holders.
%% Compiled out of production builds.
-ifdef(TEST).
-define(AFTER_SEQ_HOOK(Key), after_seq_hook(Key)).
-else.
-define(AFTER_SEQ_HOOK(Key), ok).
-endif.

-type entry() :: {{term(), integer()}, pid(), reference()}.
-type deadline() :: integer() | infinity.
-type watch() :: {entry(), reference()} | undefined.

-doc """
Run `Fun` while holding the node-local lock `Key`.

Callers are served in queue order (see the moduledoc for the one case where
a caller enters ahead of a smaller sequence number). Returns `{ok, Fun()}`, or
`{error, timeout}` when the lock could not be taken within `TimeoutMs`
(`Fun` is then not run), or `{error, lost}` when the lock table disappeared
while waiting. The lock is released when `Fun` returns or raises; if the
caller dies while holding it, the next waiter takes over. Raises
`{recursive_lock, Key}` when the caller is already queued on `Key`.
""".
-spec with_lock(term(), timeout(), fun(() -> T)) -> {ok, T} | {error, timeout | lost}.
with_lock(Key, TimeoutMs, Fun) ->
    case acquire(Key, TimeoutMs) of
        {ok, Entry} ->
            try
                {ok, Fun()}
            after
                release(Entry)
            end;
        {error, _} = Error ->
            Error
    end.

-doc """
Like `with_lock/3`, but returns `Fun()` itself and raises a structured
`#beamtalk_error{kind = runtime_error}` (BT-4004) when the lock could not be
taken (`{error, timeout}`, or `{error, lost}` if the table disappeared), so a
call site that cannot return an error tuple (a `T`-returning critical
section) still answers a bounded wait with a user-facing error. `Class` and
`Selector` name the caller in the error; `details` carries the lock `Key`,
the `reason` and the `timeout_ms`. `Fun` is not run on error.
""".
-spec with_lock_or_raise(term(), timeout(), {atom(), atom()}, fun(() -> T)) -> T.
with_lock_or_raise(Key, TimeoutMs, ClassSelector, Fun) ->
    with_lock_or_raise(Key, Key, TimeoutMs, ClassSelector, Fun).

-doc """
`with_lock_or_raise/4`, naming `DisplayKey` instead of the lock `Key` in the
error's message and `lock_key` detail. For a caller whose lock key is an
encoding of the user's key (BT-5191: `PersistentTerm` locks on
`term_to_binary/2` of it), so the error shows what the user passed.
""".
-spec with_lock_or_raise(term(), term(), timeout(), {atom(), atom()}, fun(() -> T)) -> T.
with_lock_or_raise(Key, DisplayKey, TimeoutMs, {Class, Selector}, Fun) ->
    case with_lock(Key, TimeoutMs, Fun) of
        {ok, Result} ->
            Result;
        {error, Reason} ->
            Msg = beamtalk_error:chars_to_binary(
                case TimeoutMs of
                    infinity ->
                        io_lib:format("could not take lock ~0tp: ~ts", [DisplayKey, Reason]);
                    _ ->
                        io_lib:format(
                            "could not take lock ~0tp: ~ts after ~p ms", [
                                DisplayKey, Reason, TimeoutMs
                            ]
                        )
                end
            ),
            Err0 = beamtalk_error:new(runtime_error, Class, Selector),
            Err1 = beamtalk_error:with_message(Err0, Msg),
            beamtalk_error:raise(
                beamtalk_error:with_details(Err1, #{
                    lock_key => DisplayKey, reason => Reason, timeout_ms => TimeoutMs
                })
            )
    end.

-doc """
The bounded wait for lock group `Name`: the `beamtalk_runtime` application
env `{fifo_lock_timeout_ms, #{Name => Ms}}` entry when set (tests shrink it),
else `Default`.
""".
-spec configured_timeout(atom(), pos_integer()) -> pos_integer().
configured_timeout(Name, Default) ->
    case application:get_env(beamtalk_runtime, fifo_lock_timeout_ms, #{}) of
        #{Name := Ms} when is_integer(Ms), Ms > 0 -> Ms;
        _ -> Default
    end.

-doc """
The pids queued on `Key` in sequence order (for diagnostics and tests). The
holder is normally first; a caller that queued after the holder entered but
with a smaller sequence number (see the moduledoc) sits ahead of it.
""".
-spec queue(term()) -> [pid()].
queue(Key) ->
    ensure_table(),
    [Pid || {_, Pid, _} <- lists:sort(ets:match_object(?TABLE, {{Key, '_'}, '_', '_'}))].

%%% ============================================================================
%%% Internal
%%% ============================================================================

-spec acquire(term(), timeout()) -> {ok, entry()} | {error, timeout | lost}.
acquire(Key, TimeoutMs) ->
    ensure_table(),
    case ets:match(?TABLE, {{Key, '_'}, self(), '_'}) of
        [] -> ok;
        _ -> erlang:error({recursive_lock, Key})
    end,
    Entry = {{Key, erlang:unique_integer([monotonic, positive])}, self(), make_ref()},
    ?AFTER_SEQ_HOOK(Key),
    true = ets:insert(?TABLE, Entry),
    Deadline =
        case TimeoutMs of
            infinity -> infinity;
            _ -> now_ms() + TimeoutMs
        end,
    wait(Entry, undefined, Deadline).

-spec wait(entry(), watch(), deadline()) -> {ok, entry()} | {error, timeout | lost}.
wait({_, _, Ref} = Entry, Watch0, Deadline) ->
    case turn(Entry) of
        acquired ->
            unwatch(Watch0),
            flush(Ref),
            {ok, Entry};
        lost ->
            %% Our own row is gone with the table. Re-queueing could run us
            %% alongside a holder whose row went with it: give up instead.
            unwatch(Watch0),
            flush(Ref),
            {error, lost};
        {behind, Blocker} ->
            {Watched, MRef} = Watch = watch(Blocker, Watch0),
            receive
                {Ref, lock_released} ->
                    wait(Entry, Watch, Deadline);
                {'DOWN', MRef, process, _, _} ->
                    %% The row we watched belongs to a dead process: drop it.
                    ok = delete_row(Watched),
                    wait(Entry, undefined, Deadline)
            after poll_ms(Deadline) ->
                case expired(Deadline) of
                    false ->
                        wait(Entry, Watch, Deadline);
                    true ->
                        unwatch(Watch),
                        give_up(Entry)
                end
            end
    end.

%% Whether `Entry` may enter now. Only the head of the queue may try, and it
%% enters only by creating the key's single holder row (BT-5745): a caller
%% whose smaller sequence number reached the table after a later arrival took
%% the lock is the head, but finds the holder row taken and waits for it.
-spec turn(entry()) -> acquired | lost | {behind, entry()}.
turn({{Key, _}, _, _} = Entry) ->
    case head(Key) of
        Entry -> claim(Entry);
        Gone when Gone =:= none; Gone =:= lost -> lost;
        Head -> {behind, Head}
    end.

-spec claim(entry()) -> acquired | lost | {behind, entry()}.
claim(Entry) ->
    try
        claim_or_find_holder(Entry)
    catch
        error:badarg -> lost
    end.

-spec claim_or_find_holder(entry()) -> acquired | {behind, entry()}.
claim_or_find_holder({{Key, _}, _, _} = Entry) ->
    case ets:insert_new(?TABLE, {holder_slot(Key), Entry}) of
        true ->
            acquired;
        false ->
            case ets:lookup(?TABLE, holder_slot(Key)) of
                [{_, Holder}] -> {behind, Holder};
                %% Released between the two calls: try again.
                [] -> claim_or_find_holder(Entry)
            end
    end.

%% The key's holder row is `{{Key, holder}, Entry}`. It sorts after every
%% `{Key, Seq}` queue row (integers sort before atoms), and its arity keeps it
%% out of the three-element queue-row patterns.
-spec holder_slot(term()) -> {term(), holder}.
holder_slot(Key) ->
    {Key, holder}.

%% Leave the queue at the deadline. If we became the head after the last
%% check, pass the turn on so the next waiter is not left behind a gap.
-spec give_up(entry()) -> {error, timeout}.
give_up({{Key, _}, _, Ref} = Entry) ->
    ok = delete_row(Entry),
    notify_head(Key),
    flush(Ref),
    {error, timeout}.

-spec release(entry()) -> ok.
release({{Key, _}, _, Ref} = Entry) ->
    ok = delete_row(Entry),
    notify_head(Key),
    flush(Ref).

-spec notify_head(term()) -> ok.
notify_head(Key) ->
    case head(Key) of
        {_, Pid, Ref} ->
            Pid ! {Ref, lock_released},
            ok;
        _NoneOrLost ->
            ok
    end.

%% Delete exactly this caller's queue row and, if it holds the lock, its
%% holder row; a missing table is not an error here (release runs in an
%% `after`, where a `badarg` would replace the caller's result).
-spec delete_row(entry()) -> ok.
delete_row({{Key, _}, _, _} = Entry) ->
    ok = delete_object({holder_slot(Key), Entry}),
    delete_object(Entry).

-spec delete_object(tuple()) -> ok.
delete_object(Object) ->
    try ets:delete_object(?TABLE, Object) of
        true -> ok
    catch
        error:badarg -> ok
    end.

%% The queue row with the smallest sequence number for `Key`, `none` when
%% there is none, or `lost` when the table itself is gone.
-spec head(term()) -> entry() | none | lost.
head(Key) ->
    try
        head_row(Key)
    catch
        error:badarg -> lost
    end.

-spec head_row(term()) -> entry() | none.
head_row(Key) ->
    case ets:next(?TABLE, {Key, 0}) of
        {Key, Seq} = Slot when is_integer(Seq) ->
            case ets:lookup(?TABLE, Slot) of
                [Entry] -> Entry;
                %% Deleted between `next` and `lookup`: look again.
                [] -> head_row(Key)
            end;
        _ ->
            none
    end.

%% Monitor the head's process, keeping the existing monitor when the head has
%% not changed.
-spec watch(entry(), watch()) -> {entry(), reference()}.
watch(Head, {Head, _} = Watch) ->
    Watch;
watch({_, Pid, _} = Head, Watch0) ->
    unwatch(Watch0),
    {Head, erlang:monitor(process, Pid)}.

-spec unwatch(watch()) -> ok.
unwatch(undefined) ->
    ok;
unwatch({_, MRef}) ->
    erlang:demonitor(MRef, [flush]),
    ok.

-spec flush(reference()) -> ok.
flush(Ref) ->
    receive
        {Ref, lock_released} -> flush(Ref)
    after 0 -> ok
    end.

-spec poll_ms(deadline()) -> non_neg_integer().
poll_ms(infinity) ->
    ?POLL_MS;
poll_ms(Deadline) ->
    max(0, min(?POLL_MS, Deadline - now_ms())).

-spec expired(deadline()) -> boolean().
expired(infinity) -> false;
expired(Deadline) -> now_ms() >= Deadline.

-spec now_ms() -> integer().
now_ms() ->
    erlang:monotonic_time(millisecond).

-doc """
Create the lock table if needed: public, so any caller can queue and any
waiter can drop a dead holder's row. Called at runtime start so the long-lived
app master owns it (heir'd to `beamtalk_ets_heir`); a caller that finds it
missing creates it, owned by that caller.
""".
-spec ensure_table() -> ok.
ensure_table() ->
    case ets:whereis(?TABLE) of
        undefined ->
            try
                _ = ets:new(
                    ?TABLE,
                    [named_table, public, ordered_set | beamtalk_ets_heir:heir_option()]
                ),
                ok
            catch
                %% Another caller created it first.
                error:badarg -> ok
            end;
        _ ->
            ok
    end.

-ifdef(TEST).
%% Runs the caller's `beamtalk_fifo_lock_after_seq` process-dictionary fun,
%% if any (BT-5745 tests).
-spec after_seq_hook(term()) -> ok.
after_seq_hook(Key) ->
    case get(beamtalk_fifo_lock_after_seq) of
        Fun when is_function(Fun, 1) ->
            _ = Fun(Key),
            ok;
        _ ->
            ok
    end.
-endif.
