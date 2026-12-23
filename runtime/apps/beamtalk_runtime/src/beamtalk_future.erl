%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_future).

%%% **DDD Context:** Concurrency Context

-moduledoc """
Beamtalk Future/Promise Runtime (FFI-only library)

Implements futures (promises) as lightweight BEAM processes.

**This is an FFI-only library (BT-5909).** Ordinary Beamtalk code never
produces a future: message sends are synchronous (ADR 0043), the compiler emits
no `async_send` and no `await` intrinsic, and no dispatcher
(`beamtalk_message_dispatch`, `beamtalk_primitive`) has a future clause or
answers a Future protocol on a bare pid. xref shows no in-tree caller of
`new/0`, `beamtalk_actor:async_send/4` or `async_send_known/5`.

The only producers are Erlang code and Beamtalk code that reaches this module
through FFI, for example `(Erlang beamtalk_future) new` in
`examples/cluster/src/demo.bt`, the ADR 0126 probe that a remote async send
raises `unsupported_operation`. A holder of a future drives it through this
module's API (`resolve/2`, `await/1,2`, `when_resolved/2`, ...), not through
message sends. The REPL still auto-awaits a `{beamtalk_future, _}` value it is
handed (`beamtalk_repl_eval`).

Each future is a BEAM process (~2KB) that can be in one of three states:
- pending: waiting for a value
- resolved: has a successful value
- rejected: has an error

Completed futures (resolved or rejected) will automatically terminate after
5 minutes of inactivity to prevent memory leaks.

## Protocol

Messages sent to a future process:
- `{resolve, Value}` - Transition to resolved state with Value
- `{reject, Reason}` - Transition to rejected state with Reason
- `{await, Pid}` - Register Pid to be notified when future completes
- `{await, Pid, Timeout}` - Register Pid with timeout (milliseconds)
- `{add_callback, resolved, Fun}` - Register callback for resolved state
- `{add_callback, rejected, Fun}` - Register callback for rejected state

Messages received from a future process:
- `{future_resolved, FuturePid, Value}` - Future was resolved
- `{future_rejected, FuturePid, Reason}` - Future was rejected
- `{future_timeout, FuturePid}` - Await timed out

## Example

```erlang
%% Create a new future
Future = beamtalk_future:new(),

%% Spawn a task that will resolve the future
spawn(fun() ->
    Result = expensive_computation(),
    beamtalk_future:resolve(Future, Result)
end),

%% Await the result (blocks until resolved)
Value = beamtalk_future:await(Future),

%% Or use a timeout (throws on timeout)
try beamtalk_future:await(Future, 5000) of
    Value -> Value
catch
    throw:#beamtalk_error{type = timeout_error} -> default_value
end.
```

## Callbacks

```erlang
Future = beamtalk_future:new(),
beamtalk_future:when_resolved(Future, fun(Value) ->
    io:format("Got value: ~p~n", [Value])
end),
beamtalk_future:resolve(Future, 42).
```
""".
-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").
-export([
    new/0,
    new_with_cap/1,
    resolve/2,
    reject/2,
    await/1, await/2,
    await_forever/1,
    when_resolved/2,
    when_rejected/2,
    is_future/1,
    maybe_await/1,
    pid/1
]).

-export_type([future/0]).

%% Orphan deadline for a pending future: an orphan (nobody will ever settle it) is
%% rejected after this long. Far above the 30 s default await timeout.
-define(PENDING_CAP_MS, 3600000).

-doc """
Opaque tagged tuple wrapping a future process.
Only FFI code holds one; no message send produces or accepts it (BT-5909).
""".
-type future() :: {beamtalk_future, pid()}.

-doc """
Create a new future in the pending state.
Returns a tagged tuple `{beamtalk_future, Pid}' that can be detected
by the dispatch layer for auto-awaiting in chained message sends.
""".
-spec new() -> future().
new() ->
    new_with_cap(?PENDING_CAP_MS).

-doc """
Create a pending future that is rejected `CapMs` after creation (an absolute deadline that
awaits and callbacks do not extend), unless a producer registers
(`{producer, Pid}`), which lifts the cap. If that producer dies without
settling the future, a fresh `CapMs` window starts.

A pending future with no watcher (its producer died without settling it) would
otherwise live forever. `new/0` uses ?PENDING_CAP_MS (1 hour, far above the
30 s `await` default); this variant lets tests inject a short window.
""".
-spec new_with_cap(pos_integer()) -> future().
new_with_cap(CapMs) ->
    {beamtalk_future, spawn(fun() -> pending([], CapMs, undefined, start_cap_timer(CapMs)) end)}.

-doc "Check if a value is a future.".
-spec is_future(term()) -> boolean().
is_future({beamtalk_future, Pid}) when is_pid(Pid) -> true;
is_future(_) -> false.

-doc """
Extract the raw pid from a tagged future.
Used by the codegen layer to obtain the underlying process pid before
passing it to beamtalk_actor:async_send/4, and by tests for direct
process inspection.
""".
-spec pid(future()) -> pid().
pid({beamtalk_future, Pid}) -> Pid.

-doc """
Resolve a future with a value.
If the future is already resolved or rejected, this is a no-op.
Notifies all waiting processes and executes all resolved callbacks.
Accepts both tagged futures and raw pids (for internal actor use).
""".
-spec resolve(future() | pid(), term()) -> ok.
resolve({beamtalk_future, Pid}, Value) ->
    Pid ! {resolve, Value},
    ok;
resolve(Pid, Value) when is_pid(Pid) ->
    Pid ! {resolve, Value},
    ok.

-doc """
Reject a future with an error reason.
If the future is already resolved or rejected, this is a no-op.
Notifies all waiting processes and executes all rejected callbacks.
Accepts both tagged futures and raw pids (for internal actor use).
""".
-spec reject(future() | pid(), term()) -> ok.
reject({beamtalk_future, Pid}, Reason) ->
    Pid ! {reject, Reason},
    ok;
reject(Pid, Reason) when is_pid(Pid) ->
    Pid ! {reject, Reason},
    ok.

-doc """
Block the calling process until the future is resolved or rejected.
Uses a default timeout of 30 seconds to prevent indefinite blocking.
Returns the value if resolved, or throws {future_rejected, Reason} if rejected.
Throws #beamtalk_error{kind = timeout} if the future doesn't complete in time.
""".
-spec await(future() | pid()) -> term().
await(Future) ->
    await(Future, 30000).

-doc """
Block the calling process until the future is resolved, rejected, or times out.
Returns the value if resolved, throws {future_rejected, Reason} if rejected,
or throws #beamtalk_error{kind = timeout} if the timeout expires.
Accepts both tagged futures and raw pids (for internal actor use).

ADR 0043: With sync-by-default, actor sends return values directly
(not futures). To preserve backward compat during the migration period, any
non-future, non-pid value is returned as-is rather than crashing.
""".
-spec await(future() | pid() | term(), timeout()) -> term().
await({beamtalk_future, Pid}, Timeout) ->
    await_pid(Pid, Timeout);
await(Pid, Timeout) when is_pid(Pid) ->
    await_pid(Pid, Timeout);
await(Value, _Timeout) ->
    %% Non-future value — already resolved, return as-is.
    Value.

-doc """
Block the calling process until the future is resolved or rejected.
Waits indefinitely with no timeout. Use this for operations that may take
an arbitrarily long time to complete.
Returns the value if resolved, or throws {future_rejected, Reason} if rejected.
""".
-spec await_forever(future() | pid()) -> term().
await_forever(Future) ->
    await(Future, infinity).

-doc """
Register a callback to be executed when the future is resolved.
If the future is already resolved, the callback is executed immediately.
If the future is rejected, the callback is never executed.
""".
-spec when_resolved(future() | pid(), fun((term()) -> term())) -> ok.
when_resolved({beamtalk_future, Pid}, Callback) ->
    Pid ! {add_callback, resolved, Callback},
    ok;
when_resolved(Pid, Callback) when is_pid(Pid) ->
    Pid ! {add_callback, resolved, Callback},
    ok.

-doc """
Register a callback to be executed when the future is rejected.
If the future is already rejected, the callback is executed immediately.
If the future is resolved, the callback is never executed.
""".
-spec when_rejected(future() | pid(), fun((term()) -> term())) -> ok.
when_rejected({beamtalk_future, Pid}, Callback) ->
    Pid ! {add_callback, rejected, Callback},
    ok;
when_rejected(Pid, Callback) when is_pid(Pid) ->
    Pid ! {add_callback, rejected, Callback},
    ok.

-doc """
If the value is a future, await it; otherwise return as-is.
Used by codegen to auto-await binary op operands.
""".
-spec maybe_await(term()) -> term().
maybe_await({beamtalk_future, _} = Future) -> await(Future);
maybe_await(Value) -> Value.

%%% Internal helpers

-doc """
Core await implementation operating on a raw pid.

Monitors the future process for the duration of the wait, so a future that
has already exited (settled and idled out after 5 minutes, or never settled
and was killed) fails at once with a structured error instead of waiting out
the timeout — or forever with `infinity`.
""".
-spec await_pid(pid(), timeout()) -> term().
await_pid(Pid, Timeout) ->
    Mon = erlang:monitor(process, Pid),
    Pid ! {await, self(), Timeout},
    receive
        {future_resolved, Pid, Value} ->
            erlang:demonitor(Mon, [flush]),
            Value;
        {future_rejected, Pid, Reason} ->
            erlang:demonitor(Mon, [flush]),
            throw({future_rejected, Reason});
        {future_timeout, Pid} ->
            erlang:demonitor(Mon, [flush]),
            throw(make_timeout_error());
        {'DOWN', Mon, process, Pid, _} ->
            %% The future may have answered just before exiting.
            receive
                {future_resolved, Pid, Value} -> Value;
                {future_rejected, Pid, Reason} -> throw({future_rejected, Reason})
            after 0 ->
                throw({future_rejected, make_expired_error()})
            end
    after Timeout ->
        erlang:demonitor(Mon, [flush]),
        %% Flush any stale {future_timeout, Pid} that may arrive just after
        %% the `after` clause fires (the future process timer fires slightly later).
        receive
            {future_timeout, Pid} -> ok
        after 0 -> ok
        end,
        throw(make_timeout_error())
    end.

%%% Internal state machine

producer_mon(undefined) -> none;
producer_mon({_Watcher, Mon}) -> Mon.

start_cap_timer(Cap) ->
    Tag = make_ref(),
    {Tag, erlang:send_after(Cap, self(), {orphan_cap, Tag})}.

stop_cap_timer(undefined) ->
    ok;
stop_cap_timer({_Tag, TRef}) ->
    _ = erlang:cancel_timer(TRef),
    ok.

release_producer(undefined) ->
    ok;
release_producer({Watcher, Mon}) ->
    erlang:demonitor(Mon, [flush]),
    Watcher ! {future_settled, self()},
    ok.

-doc """
Pending state: waiting for resolve or reject.

`Prod` is `undefined` or `{Watcher, MonRef}` once a producer registered; while
one is alive the orphan `Cap` is lifted. On settle the producer is told
(`{future_settled, self()}`) so the watcher exits at once instead of
lingering until this process idles out.
""".
pending(Waiters, Cap, Prod, Timer) ->
    ProdMon = producer_mon(Prod),
    receive
        {resolve, Value} ->
            release_producer(Prod),
            stop_cap_timer(Timer),
            %% ADR 0126 §5.1: a cross-node resolve arrives wire-encoded and
            %% tagged (`beamtalk_actor:maybe_resolve_future/2`) — decode it
            %% here, on the future's own (the original caller's) node, before
            %% any waiter sees it. A reply-direction decode failure (§5.2)
            %% surfaces as a rejection instead, with `direction => reply` —
            %% the method already ran on the callee. A plain, never-tagged
            %% local resolve costs one tuple-tag pattern match.
            case decode_wire_reply(Value) of
                {ok, Decoded} ->
                    notify_waiters(Waiters, resolved, Decoded),
                    resolved(Decoded);
                {error, Err} ->
                    notify_waiters(Waiters, rejected, Err),
                    rejected(Err)
            end;
        {reject, Reason} ->
            release_producer(Prod),
            stop_cap_timer(Timer),
            %% See the {resolve, Value} clause above for the decode note.
            case decode_wire_reply(Reason) of
                {ok, Decoded} ->
                    notify_waiters(Waiters, rejected, Decoded),
                    rejected(Decoded);
                {error, Err} ->
                    notify_waiters(Waiters, rejected, Err),
                    rejected(Err)
            end;
        {await, Pid} ->
            %% Add to waiters list (no timeout)
            pending([{await, Pid, infinity} | Waiters], Cap, Prod, Timer);
        {await, Pid, Timeout} ->
            %% Add to waiters list with timeout
            TRef =
                case Timeout of
                    infinity -> infinity;
                    _ -> erlang:send_after(Timeout, self(), {timeout, Pid})
                end,
            pending([{await, Pid, TRef} | Waiters], Cap, Prod, Timer);
        {timeout, Pid} ->
            %% Send timeout message to the waiter
            Pid ! {future_timeout, self()},
            %% Remove this waiter from the list
            NewWaiters = lists:filter(
                fun
                    ({await, P, _}) -> P =/= Pid;
                    (_) -> true
                end,
                Waiters
            ),
            pending(NewWaiters, Cap, Prod, Timer);
        {add_callback, resolved, Callback} ->
            pending([{callback, resolved, Callback} | Waiters], Cap, Prod, Timer);
        {add_callback, rejected, Callback} ->
            pending([{callback, rejected, Callback} | Waiters], Cap, Prod, Timer);
        {producer, Watcher} when Prod =:= undefined ->
            %% A live producer (the actor's watcher) guarantees settlement:
            %% it rejects this future if the actor dies. The orphan cap only
            %% guards futures nobody is working on, so a slow producer is
            %% never cut off. If the watcher itself dies the cap resumes.
            stop_cap_timer(Timer),
            pending(Waiters, Cap, {Watcher, erlang:monitor(process, Watcher)}, undefined);
        {producer, _Other} ->
            pending(Waiters, Cap, Prod, Timer);
        {'DOWN', ProdMon, process, _, _} ->
            pending(Waiters, Cap, undefined, start_cap_timer(Cap));
        {orphan_cap, Tag} when is_reference(Tag), element(1, Timer) =:= Tag ->
            %% Orphaned: no producer settled this future within the cap. The
            %% deadline is absolute (not reset by awaits or callbacks), so a
            %% caller polling an orphan cannot keep it alive.
            Err = make_orphaned_error(),
            notify_waiters(Waiters, rejected, Err),
            rejected(Err);
        {orphan_cap, _Stale} ->
            %% A cancelled timer's message that was already in the mailbox.
            pending(Waiters, Cap, Prod, Timer)
    end.

-doc """
Resolved state: has a value
Terminates after 5 minutes of inactivity to prevent memory leaks.
""".
resolved(Value) ->
    receive
        {resolve, _} ->
            %% Already resolved, ignore
            resolved(Value);
        {reject, _} ->
            %% Already resolved, ignore
            resolved(Value);
        {await, Pid} ->
            %% Immediately notify the waiter
            Pid ! {future_resolved, self(), Value},
            resolved(Value);
        {await, Pid, _Timeout} ->
            %% Immediately notify the waiter (ignore timeout)
            Pid ! {future_resolved, self(), Value},
            resolved(Value);
        {timeout, _Pid} ->
            %% Ignore timeouts in resolved state
            resolved(Value);
        {orphan_cap, _} ->
            resolved(Value);
        {producer, Watcher} ->
            %% Registered after settling: let the watcher exit.
            Watcher ! {future_settled, self()},
            resolved(Value);
        {add_callback, resolved, Callback} ->
            %% Execute callback immediately
            execute_callback(first, Callback, Value),
            resolved(Value);
        {run_callback, Callback, Value} ->
            execute_callback(again, Callback, Value),
            resolved(Value);
        {add_callback, rejected, _Callback} ->
            %% Ignore rejected callback
            resolved(Value)
    after 300000 ->
        %% Terminate after 5 minutes of inactivity
        ok
    end.

-doc """
Rejected state: has an error reason
Terminates after 5 minutes of inactivity to prevent memory leaks.
""".
rejected(Reason) ->
    receive
        {resolve, _} ->
            %% Already rejected, ignore
            rejected(Reason);
        {reject, _} ->
            %% Already rejected, ignore
            rejected(Reason);
        {await, Pid} ->
            %% Immediately notify the waiter
            Pid ! {future_rejected, self(), Reason},
            rejected(Reason);
        {await, Pid, _Timeout} ->
            %% Immediately notify the waiter (ignore timeout)
            Pid ! {future_rejected, self(), Reason},
            rejected(Reason);
        {timeout, _Pid} ->
            %% Ignore timeouts in rejected state
            rejected(Reason);
        {orphan_cap, _} ->
            rejected(Reason);
        {producer, Watcher} ->
            %% Registered after settling: let the watcher exit.
            Watcher ! {future_settled, self()},
            rejected(Reason);
        {add_callback, rejected, Callback} ->
            %% Execute callback immediately
            execute_callback(first, Callback, Reason),
            rejected(Reason);
        {run_callback, Callback, Reason} ->
            execute_callback(again, Callback, Reason),
            rejected(Reason);
        {add_callback, resolved, _Callback} ->
            %% Ignore resolved callback
            rejected(Reason)
    after 300000 ->
        %% Terminate after 5 minutes of inactivity
        ok
    end.

-doc "Notify all waiters when future completes".
notify_waiters(Waiters, State, ValueOrReason) ->
    lists:foreach(
        fun
            ({await, Pid, TRef}) ->
                %% Cancel timeout timer if it exists
                case TRef of
                    infinity -> ok;
                    _ -> erlang:cancel_timer(TRef)
                end,
                %% Send notification
                case State of
                    resolved -> Pid ! {future_resolved, self(), ValueOrReason};
                    rejected -> Pid ! {future_rejected, self(), ValueOrReason}
                end;
            ({callback, CallbackState, Callback}) when CallbackState =:= State ->
                execute_callback(first, Callback, ValueOrReason);
            ({callback, _OtherState, _Callback}) ->
                %% Don't execute callbacks for wrong state
                ok
        end,
        Waiters
    ).

-doc """
Execute a callback in a separate process to avoid blocking. With no room for
one (BT-6917) the settled future gets `{run_callback, Callback, Value}` later
and tries again; the other waiters are notified meanwhile.
""".
-spec execute_callback(beamtalk_late_spawn:turn(), fun((term()) -> term()), term()) -> ok.
execute_callback(Try, Callback, Value) ->
    Run = fun() ->
        try
            Callback(Value)
        catch
            Class:Reason:Stacktrace ->
                ?LOG_ERROR("Error in future callback", #{
                    class => Class,
                    reason => Reason,
                    stacktrace => Stacktrace,
                    domain => [beamtalk, runtime]
                })
        end
    end,
    _ = beamtalk_late_spawn:attempt_or_later(
        Try, fun() -> spawn(Run) end, {run_callback, Callback, Value}
    ),
    ok.

-doc "Error for a future whose process has exited before it could answer.".
make_expired_error() ->
    beamtalk_error:with_message(
        beamtalk_error:new(future_expired, 'Future'),
        <<"The future's process has exited: it was already settled and discarded, or was killed">>
    ).

-doc "Error for a pending future with no producer that hit its orphan deadline.".
make_orphaned_error() ->
    beamtalk_error:with_message(
        beamtalk_error:new(future_expired, 'Future'),
        <<"Nothing settled this future within its orphan deadline; it was discarded">>
    ).

-doc "Create a timeout error record with consistent message and hint".
make_timeout_error() ->
    #beamtalk_error{
        kind = timeout,
        class = 'Future',
        selector = undefined,
        %% BT-4173: error message/hint are tagged Strings (see beamtalk.hrl).
        message = beamtalk_primitive:string_from_binary(<<"Await timed out">>),
        hint = beamtalk_primitive:string_from_binary(
            <<"Use 'await: duration' for longer timeout, or 'awaitForever' for no timeout">>
        ),
        details = #{}
    }.

-doc """
Decode a resolve/reject value that may have crossed a node boundary (ADR
0126 §5.1) — `beamtalk_actor:maybe_resolve_future/2` and
`maybe_reject_future/2` tag an encoded cross-node value as
`{'\$beamtalk_wire_reply', Version, Encoded}` before sending it here; any
other value (the common, local-resolve case) passes through untouched, at
the cost of one tuple-tag pattern match. An unrecognised wire version, or a
decode failure on a recognised one, becomes a `{error, #beamtalk_error{}}`
so the caller rejects the future instead of resolving it with an
undecodable value — the reply-direction skew case (§5.2), `direction =>
reply` merged into the error's `details`.
""".
-spec decode_wire_reply(term()) -> {ok, term()} | {error, #beamtalk_error{}}.
decode_wire_reply({'$beamtalk_wire_reply', Version, Encoded}) when is_integer(Version) ->
    case Version of
        ?BT_WIRE_VERSION ->
            case beamtalk_wire:decode(Encoded) of
                {ok, Decoded} ->
                    {ok, Decoded};
                {error, #beamtalk_error{details = Details} = Err} ->
                    {error, Err#beamtalk_error{details = Details#{direction => reply}}}
            end;
        _Other ->
            {error,
                beamtalk_wire:wire_version_unsupported_error(
                    'Future', undefined, Version, #{direction => reply}
                )}
    end;
decode_wire_reply(Value) ->
    {ok, Value}.
