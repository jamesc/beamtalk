%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_send).

%%% **DDD Context:** Actor System Context

-moduledoc """
The body of the actor send paths, split out of `beamtalk_actor` (BT-5047).

Owns what sits behind the `beamtalk_actor:sync_send/3,4`,
`cast_send/3` and `*_known` entry points: lifecycle selectors answered
locally, the pid clauses, the `gen_server:call` wrapper (`sync_call/5`),
self-send dispatch, name-resolving proxy refs (ADR 0079), remote-node errors
(ADR 0126). The entry points themselves stay in
`beamtalk_actor`, where generated code and `beamtalk_message_dispatch` call
them, so the send path costs the same number of calls as before the split.
""".

-include("beamtalk.hrl").
-include("beamtalk_max_timeout.hrl").
-include_lib("kernel/include/logger.hrl").
-export([
    lifecycle_exit_error/3,
    cast_send_pid/4,
    get_otel_ctx/0,
    get_propagated_ctx/0,
    node_down_error_record/2,
    receiver_process/1,
    resolve_proxy/1,
    resolve_proxy_or_error/2,
    check_not_waiting/3,
    sync_send_pid/4,
    sync_send_pid/5,
    sync_send_proxy/5,
    cast_send_registered/3,
    waiting_chain/0,
    self_dispatch_cell/3,
    sealed_self_reply/2
]).

%% ADR 0168: the request and the answer of a sync send, for a caller that does
%% not wait in between (`beamtalk_pending_call`). The format stays in this module.
-export([call_request/4, read_reply/4, receiver_down/5, needs_resolved_pid/1]).

-export_type([after_end/0]).

%% What a native actor's `'__beamtalk_after_end'/1` answers for a selector.
-type after_end() :: {ok, term()} | {error, #beamtalk_error{}} | none.

%% Driven directly on a `$bt_nlr` result by the unit tests.
-ifdef(TEST).
-export([
    unwrap_dispatch_result/2,
    cast_needs_resolved_pid/1
]).
-endif.

%% BT-4265: the helpers an actor send runs every time are inlined, so a send
%% pays for the work, not for a chain of local calls to reach it. They live in
%% this module, with `sync_call/5` and `cast_send_pid/4`, so they stay inlined.
-compile(
    {inline, [
        self_send_kind/1,
        sync_send_remote/4,
        resolve_class/2,
        get_sync_propagated_ctx/0,
        waiting_chain/0,
        get_propagated_ctx/0,
        get_otel_ctx/0,
        check_call_stack/2,
        wire_sync_call/5,
        local_request/3,
        unwrap_call_reply/3,
        local_call/3
    ]}
).

%% Lifecycle selectors answered locally with a plain value or error by
%% sync_send_pid/4. Each selector is matched with its
%% exact arity so a wrong-arity send falls through to normal dispatch.
-define(IS_LOCAL_LIFECYCLE(S, A),
    ((A =:= [] andalso
        (S =:= isAlive orelse S =:= kill orelse S =:= delegate orelse S =:= pid orelse
            S =:= monitor)) orelse
        (S =:= 'onExit:' andalso length(A) =:= 1))
).

-spec local_lifecycle(pid(), atom(), list()) -> {value, term()} | {error, #beamtalk_error{}}.

local_lifecycle(ActorPid, isAlive, []) ->
    %% BT-5192: a remote pid's node is asked (bounded); see beamtalk_pid:ask_alive/3.
    case beamtalk_pid:ask_alive(ActorPid, unknown, isAlive) of
        {ok, Alive} -> {value, Alive};
        {error, _} = Err -> Err
    end;
local_lifecycle(ActorPid, kill, []) ->
    %% Telemetry, monitor-before-kill, and DOWN-wait are in kill_and_wait/1.
    %% If no DOWN is observed within 5 s we cannot claim success.
    case kill_and_wait(ActorPid) of
        ok -> {value, ok};
        {error, _} = Err -> Err
    end;
local_lifecycle(_ActorPid, delegate, []) ->
    %% Non-native Actors do not have a backing Erlang module.
    {error, beamtalk_actor:delegate_error(unknown)};
local_lifecycle(ActorPid, pid, []) ->
    {value, ActorPid};
local_lifecycle(ActorPid, monitor, []) ->
    {value, beamtalk_pid:monitor_established(ActorPid)};
local_lifecycle(ActorPid, 'onExit:', [Block]) ->
    case start_exit_watcher(ActorPid, Block) of
        ok ->
            {value, ok};
        timeout ->
            {error,
                beamtalk_error:new(
                    timeout,
                    unknown,
                    'onExit:',
                    <<"onExit: watcher did not start within 5000ms">>
                )}
    end.

%% Spawn a watcher that monitors ActorPid and runs Block(Reason) on exit.
%% Waits (max 5 s) for the watcher's monitor to be established before returning,
%% correlated by a unique token so stale/parallel watchers cannot confuse it.
-spec start_exit_watcher(pid(), fun((term()) -> term())) -> ok | timeout.

start_exit_watcher(ActorPid, Block) ->
    Caller = self(),
    Token = make_ref(),
    WatcherPid = spawn(fun() ->
        logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
        Ref = beamtalk_pid:monitor_established(ActorPid),
        Caller ! {onExit_ready, Token},
        receive
            {'DOWN', Ref, process, ActorPid, Reason} ->
                try
                    Block(Reason)
                catch
                    Class:Err:Stack ->
                        ?LOG_WARNING("Error in onExit: callback", #{
                            domain => [beamtalk, runtime],
                            actor_pid => ActorPid,
                            exit_reason => Reason,
                            error_class => Class,
                            error => Err,
                            stacktrace => Stack
                        })
                end
        end
    end),
    receive
        {onExit_ready, Token} -> ok
    after 5000 ->
        %% Kill the watcher to prevent ghost callbacks and flush stale token.
        exit(WatcherPid, kill),
        receive
            {onExit_ready, Token} -> ok
        after 0 -> ok
        end,
        timeout
    end.

%% The class an error names for a send whose class hint may be absent.
-spec class_label(atom() | undefined) -> atom().
class_label(undefined) -> unknown;
class_label(Class) -> Class.

-spec cast_send_pid(pid(), atom(), list(), atom() | undefined) -> ok.

cast_send_pid(ActorPid, 'continueWith:' = Selector, [ContSelector], _Class) ->
    %% BT-3968: `actor continueWith: #x!` from another process is caller
    %% misuse, not a remote request — raise in the caller rather than cast.
    beamtalk_actor:request_continuation(ActorPid, Selector, ContSelector, none);
cast_send_pid(ActorPid, 'continueWith:withArguments:' = Selector, [ContSelector, ContArgs], _Class) ->
    beamtalk_actor:request_continuation(ActorPid, Selector, ContSelector, {args, ContArgs});
cast_send_pid(ActorPid, Selector, Args, ClassHint) ->
    %% Instrumented dispatch span (ADR 0069 Phase 2a; BT-4113: events opt-in).
    %% Measures dispatch-to-mailbox time for cast sends. No liveness
    %% pre-check: `gen_server:cast/2` to a dead pid is already a silent no-op,
    %% which is exactly the fire-and-forget contract.
    Class = resolve_class(ActorPid, ClassHint),
    beamtalk_telemetry:dispatch_span(ActorPid, Class, Selector, cast, fun() ->
        PropCtx = get_propagated_ctx(),
        case node(ActorPid) =/= node() of
            true ->
                ok = remote_cast(ActorPid, Selector, Args, PropCtx),
                {ok, cast};
            false ->
                gen_server:cast(ActorPid, {cast, Selector, Args, PropCtx}),
                {ok, cast}
        end
    end),
    ok.

-doc """
A cast to an actor on another node (ADR 0126 §5.1), addressed by remote pid
or by `{Name, Node}`: the wire-encoded envelope, sent with
`gen_server:cast/2`. An argument that cannot be encoded has no caller to
tell (mirrors the receiver-side cast-skew handling, ADR 0126 §5.2), so it is
logged and the cast dropped, matching Erlang's fire-and-forget semantics.
""".
-spec remote_cast(pid() | {atom(), node()}, atom(), list(), map()) -> ok.
remote_cast(Dest, Selector, Args, PropCtx) ->
    case beamtalk_wire:encode(Args) of
        {ok, WireArgs} ->
            gen_server:cast(
                Dest, {?BT_WIRE_TAG, ?BT_WIRE_VERSION, cast, Selector, WireArgs, PropCtx}
            );
        {error, Error} ->
            ?LOG_WARNING("Cast argument not serialisable for remote send", #{
                selector => Selector,
                dest => Dest,
                error => Error,
                domain => [beamtalk, runtime, dist]
            }),
            ok
    end.

-doc """
The class to report for a send to `Pid`: the caller's `ClassHint` when it
has one (BT-4113, from the `#beamtalk_object{}` record — also the only way a
remote pid's class is known, ADR 0126 §7.3), else `lookup_class/1`.
""".
-spec resolve_class(pid(), atom() | undefined) -> atom().
resolve_class(Pid, undefined) -> beamtalk_actor:lookup_class(Pid);
resolve_class(_Pid, Class) -> Class.

-doc """
The pid clauses of `sync_send/3`: lifecycle selectors answered locally, and
every other message through the Layer 1 self-send check. `ClassHint` is the
caller's class, or `undefined` to look it up (see `resolve_class/2`).
""".
-spec sync_send_pid(pid(), atom(), list(), atom() | undefined) -> term().
sync_send_pid(ActorPid, isAlive, [], Class) ->
    %% The class labels a remote isAlive error.
    case beamtalk_pid:ask_alive(ActorPid, class_label(Class), isAlive) of
        {ok, Alive} -> Alive;
        {error, Error} -> beamtalk_exception_handler:reraise(Error)
    end;
sync_send_pid(ActorPid, Selector, Args, _Class) when ?IS_LOCAL_LIFECYCLE(Selector, Args) ->
    case local_lifecycle(ActorPid, Selector, Args) of
        {value, Value} -> Value;
        {error, Error} -> beamtalk_exception_handler:reraise(Error)
    end;
sync_send_pid(ActorPid, isRemote, [], _Class) ->
    is_remote(ActorPid, fun() -> beamtalk_actor:sync_send(ActorPid, node, []) end);
sync_send_pid(ActorPid, stop, [], _Class) ->
    %% stop is handled locally - gracefully stops the actor process
    %% No send-site telemetry for stop — terminate/2 handles it
    %% to avoid double-counting (request + termination).
    beamtalk_actor:sync_stop(ActorPid, normal, ?STOP_TIMEOUT, stop);
sync_send_pid(ActorPid, 'stopWith:', [Reason], _Class) ->
    %% BT-3967: stop with a caller-chosen exit reason.
    beamtalk_actor:sync_stop(ActorPid, Reason, ?STOP_TIMEOUT, 'stopWith:');
sync_send_pid(ActorPid, 'stopWith:timeout:', [Reason, Timeout], _Class) ->
    case beamtalk_actor:is_wait_timeout(Timeout) of
        true ->
            beamtalk_actor:sync_stop(ActorPid, Reason, Timeout, 'stopWith:timeout:');
        false ->
            beamtalk_exception_handler:reraise(
                beamtalk_actor:wait_timeout_type_error(unknown, 'stopWith:timeout:', Timeout)
            )
    end;
sync_send_pid(ActorPid, 'continueWith:' = Selector, [ContSelector], _Class) ->
    %% BT-3968: record a follow-up step for the current callback (self only).
    beamtalk_actor:request_continuation(ActorPid, Selector, ContSelector, none);
sync_send_pid(ActorPid, 'continueWith:withArguments:' = Selector, [ContSelector, ContArgs], _Class) ->
    beamtalk_actor:request_continuation(ActorPid, Selector, ContSelector, {args, ContArgs});
sync_send_pid(ActorPid, Selector, Args, ClassHint) ->
    %% Layer 1: Fast-path for self-sends.
    %% If ActorPid is our own process AND the installed cell holds our own
    %% state (meaning we're inside a handle_call/handle_cast dispatch),
    %% dispatch directly to avoid gen_server:call deadlock. This catches
    %% aliased self-sends like:
    %%   other := self. other fieldNames
    case self_send_kind(ActorPid) of
        self ->
            self_dispatch(Selector, Args);
        remote ->
            sync_send_remote(ActorPid, Selector, Args, ClassHint);
        foreign ->
            raise_self_send_during_away_super(ActorPid, Selector)
    end.

-doc """
Remote sync-send via gen_server:call (the normal path).
Factored out of sync_send/3 for Layer 1 self-send fast-path.

TimeoutProxy manages its own timeout on the inner (proxy→target) hop, so
the outer (caller→proxy) hop uses `infinity` so it doesn't time out before
the proxy's configured timeout expires. Every other actor uses
`gen_server:call/2`'s 5000ms default.
""".
-spec sync_send_remote(pid(), atom(), list(), atom() | undefined) -> term().
sync_send_remote(ActorPid, Selector, Args, ClassHint) ->
    Class = resolve_class(ActorPid, ClassHint),
    CallTimeout =
        case Class of
            'TimeoutProxy' -> infinity;
            _ -> default
        end,
    sync_call(ActorPid, Selector, Args, CallTimeout, Class).

-doc """
The instrumented `gen_server:call` shared by `sync_send/3` (via
`sync_send_remote/4`) and `sync_send/4`.

The dispatch span (ADR 0069 Phase 2a) measures caller-perspective round-trip
time and records the class aggregate while stats are on; it emits telemetry events only
when dispatch events are enabled (BT-4113). A raise inside the span is
re-raised with its original class and reason, so the outer try/catch can
convert exits into structured errors.

No liveness pre-check (BT-4113): `gen_server:call` to a dead actor exits
`noproc` (or `normal`/`shutdown` if it dies mid-call), which the catch
clauses below already map to `actor_dead` — without the snapshot race a
pre-check had.

The reply is unwrapped by `unwrap_call_reply/3`, so callers receive the
value directly, and a failed call's exit is mapped by `raise_call_exit/6`.
""".
-spec sync_call(pid(), atom(), list(), default | timeout(), atom()) -> term().
sync_call(ActorPid, Selector, Args, CallTimeout, Class) ->
    try
        beamtalk_telemetry:dispatch_span(ActorPid, Class, Selector, sync, fun() ->
            PropCtx = get_sync_propagated_ctx(),
            %% Layer 2: Check for transitive cycles before gen_server:call.
            %% If ActorPid is already in the call stack, this send would deadlock.
            check_call_stack(ActorPid, Selector),
            Reply = wire_sync_call(ActorPid, Selector, Args, PropCtx, CallTimeout),
            {unwrap_call_reply(Reply, Selector, Class), ok}
        end)
    catch
        exit:Reason:Stack ->
            %% ADR 0126 §7.1: a partitioned or never-connected node is
            %% `node_down` (the actor may be alive on the far side), not
            %% `actor_dead`; a `noproc` from a pid is `actor_dead`, unless the
            %% class says what the send answers then.
            case after_end(Reason, Selector, Class) of
                {ok, Value} -> Value;
                {error, Error} -> beamtalk_exception_handler:reraise(Error);
                none -> raise_call_exit(Reason, Stack, Selector, ActorPid, Class, actor_dead)
            end
    end.

-doc """
What a send of `Selector` answers when its call failed with `Reason` because the
actor of `Class` has ended (BT-7379).

An ended process can't answer, but some sends still have an answer: a second
`close` is done, and nothing is left to read. So the backing module of a
`native:` actor may export `'__beamtalk_after_end'/1`, which is asked here, in
the sender. `none`, also for a class without it, means `actor_dead`. Only
the path of a failed call gets here. The sender can't tell why a process is
gone, so the answer has to hold after `stop`, `kill` and a crash too.
""".
-spec after_end(term(), atom(), atom()) -> after_end().
after_end(Reason, Selector, Class) ->
    case beamtalk_call_failure:callee_ended(Reason) andalso ending_module(Class) of
        false -> none;
        none -> none;
        Backing -> Backing:'__beamtalk_after_end'(Selector)
    end.

%% The backing module of `Class` if it has `'__beamtalk_after_end'/1`, else `none`.
-spec ending_module(atom()) -> module() | none.
ending_module(Class) ->
    case beamtalk_class_registry:backing_module(Class) of
        undefined ->
            none;
        Module ->
            case beamtalk_actor_start:native_backing_module(Module) of
                none ->
                    none;
                Backing ->
                    %% An actor on another node need not have it loaded here.
                    _ = code:ensure_loaded(Backing),
                    case erlang:function_exported(Backing, '__beamtalk_after_end', 1) of
                        true -> Backing;
                        false -> none
                    end
            end
    end.

-doc """
BT-5271 / ADR 0126 §3: a sync send to a `{registered, Name, Node}` ref on
another node, addressed to `{Name, Node}` directly — one network round trip,
the native `gen_server` form. The name is not resolved first, so the call's
own exit answers what the resolve used to: `noproc` (nothing registered as
`Name` on a live `Node`) is `no_such_process`, an unreachable `Node` is
`node_down`, and an actor that dies mid-call is `actor_dead` (ADR 0126 §7.1).

The class of a remote ref is not known on this node (ADR 0126 §7.3), so the
send is recorded and its reply unwrapped as `unknown`, as the resolved remote
pid's was. The dispatch span is given `{Name, Node}`: with no pid, it records
the class aggregate and emits no dispatch events (`beamtalk_telemetry:dispatch_span/5`).

A node that has gone silent without dropping the connection (a partition
the net tick has not noticed yet) is a `timeout` once the call's timeout
runs out, as for a sync send to a remote pid; the send is `node_down` once
the connection is gone.
""".
-spec sync_call_registered(atom(), node(), atom(), list(), default | timeout()) -> term().
sync_call_registered(Name, Node, Selector, Args, CallTimeout) ->
    Dest = {Name, Node},
    try
        beamtalk_telemetry:dispatch_span(Dest, unknown, Selector, sync, fun() ->
            PropCtx = get_sync_propagated_ctx(),
            Reply = remote_wire_call(Dest, Selector, Args, PropCtx, CallTimeout),
            {unwrap_call_reply(Reply, Selector, unknown), ok}
        end)
    catch
        exit:Reason:Stack ->
            raise_call_exit(
                Reason, Stack, Selector, Dest, unknown, {no_such_process, Name}
            )
    end.

-doc """
Unwrap a `gen_server:call` reply from a compiled actor's `handle_call/3`.

Generated handle_call/3 wraps replies as {ok, Result} or {error, Error}, and
the reply is unwrapped here so callers receive the value directly. The
{error, Error} case has three sub-forms due to the safe_dispatch layer:
  1. Error = {ErlType, Value, Stacktrace} — with captured stacktrace
  2. Error = {ErlType, Value} — backward compat: without stacktrace
  3. Error = other term — e.g. #beamtalk_error{} from dispatch_user_method
All forms are re-raised as Erlang exceptions so the caller sees them.
""".
-spec unwrap_call_reply(term(), atom(), atom()) -> term().
unwrap_call_reply({ok, Result}, _Selector, _Class) ->
    Result;
unwrap_call_reply({error, {ErlType, ErrorValue, Stacktrace}}, Selector, Class) ->
    %% safe_dispatch caught an Erlang exception with stacktrace; re-raise with
    %% full type/stacktrace context, attaching the active selector/class
    %% breadcrumb so a raw error escaping the method is classified *and* located.
    beamtalk_exception_handler:reraise(ErlType, ErrorValue, Stacktrace, #{
        selector => Selector, class => Class
    });
unwrap_call_reply({error, {ErlType, ErrorValue}}, _Selector, _Class) ->
    %% Backward compat: safe_dispatch without stacktrace — still pass
    %% exception class to preserve error kind
    beamtalk_exception_handler:reraise(ErlType, ErrorValue, []);
unwrap_call_reply({error, Nlr}, _Selector, _Class) when ?IS_NLR(Nlr) ->
    %% A `^` inside a block invoked on the actor on our behalf (BT-3582). The
    %% matching catch frame is in *our* process — the actor had no frame
    %% holding that token, so its reply is the only way the signal gets back
    %% here. Re-throw so the enclosing method unwinds as it would have
    %% without the process hop — same relay shape as
    %% beamtalk_class_dispatch.erl's class-method hops.
    erlang:throw(Nlr);
unwrap_call_reply({error, Error}, _Selector, _Class) ->
    beamtalk_exception_handler:reraise(Error);
unwrap_call_reply(DirectValue, _Selector, _Class) ->
    %% Backward compat: a hand-written gen_server that answers with an
    %% unwrapped value.
    DirectValue.

-doc """
Map the exit of a failed `gen_server:call` to its structured error (BT-4676:
classification lives in `beamtalk_call_failure`). `Dest` is the target; its
node is named by `node_down` when the exit reason carries none, and `actor_dead`
names it with `Class`, the actor's class or `unknown`. `NoProc` is
what a `noproc` means for this target: `actor_dead` for a pid,
`{no_such_process, Name}` for a registered name.
""".
-spec raise_call_exit(
    term(),
    list(),
    atom(),
    pid() | {atom(), node()} | undefined,
    atom(),
    actor_dead | {no_such_process, atom()}
) ->
    no_return().
raise_call_exit(Reason, Stack, Selector, Dest, Class, NoProc) ->
    case beamtalk_call_failure:classify(exit, Reason) of
        dead when NoProc =:= actor_dead ->
            raise_actor_dead(Class, Selector, Dest);
        dead ->
            {no_such_process, Name} = NoProc,
            beamtalk_exception_handler:reraise(no_such_process_error_record(Name, Selector));
        timeout ->
            raise_timeout(Dest, Selector, Class);
        {unreachable, _Why} ->
            raise_node_down(
                beamtalk_call_failure:unreachable_node(Reason, dest_node(Dest)), Selector
            );
        other when is_tuple(Reason), tuple_size(Reason) =:= 2 ->
            %% `{normal, _}`, `{shutdown, _}`, `{killed, _}`, custom stop
            %% reasons: the actor died mid-call, so it is unavailable.
            raise_actor_dead(Class, Selector, Dest);
        other ->
            erlang:raise(exit, Reason, Stack)
    end.

-doc """
Sync `gen_server:call` for both the local and remote (ADR 0126 §5.1) paths,
called from `sync_call/5` (shared by `sync_send/3` and `sync_send/4`). `CallTimeout` is `default`
(use `gen_server:call/2`'s own 5000ms default), `infinity`, or a
non-negative integer millisecond timeout — mirroring the two call shapes the
two callers already had before this helper existed.

Remote is decided by `node(ActorPid) =/= node()` — one comparison, the only
added cost for a local call (ADR 0126 §5.1 constraint 2); a remote call goes
through `remote_wire_call/5`.
""".
-spec wire_sync_call(pid(), atom(), list(), map(), default | timeout()) -> term().
wire_sync_call(ActorPid, Selector, Args, PropCtx, CallTimeout) ->
    case node(ActorPid) =/= node() of
        true ->
            remote_wire_call(ActorPid, Selector, Args, PropCtx, CallTimeout);
        false ->
            local_call(ActorPid, local_request(Selector, Args, PropCtx), CallTimeout)
    end.

-doc """
The request a sync send of `Selector` puts to `Dest`, without sending it (ADR
0168). For a `Dest` on another node it is wire-encoded, and an argument that
can't be encoded raises here, as for the sync send.
""".
-spec call_request(pid() | {atom(), node()}, atom(), list(), map()) -> term().
call_request(Dest, Selector, Args, PropCtx) ->
    case dest_node(Dest) =:= node() of
        true -> local_request(Selector, Args, PropCtx);
        false -> remote_request(Selector, Args, PropCtx)
    end.

-spec local_request(atom(), list(), map()) -> term().
local_request(Selector, Args, PropCtx) ->
    {Selector, Args, PropCtx}.

-spec remote_request(atom(), list(), map()) -> term().
remote_request(Selector, Args, PropCtx) ->
    case beamtalk_wire:encode(Args) of
        {ok, WireArgs} ->
            {?BT_WIRE_TAG, ?BT_WIRE_VERSION, call, Selector, WireArgs, PropCtx};
        {error, EncErr} ->
            beamtalk_exception_handler:reraise(EncErr#beamtalk_error{selector = Selector})
    end.

-doc """
The value in the reply `Reply` to a `call_request/4` made to `Dest`, or the
raise a sync send would end in (ADR 0168).
""".
-spec read_reply(pid() | {atom(), node()}, term(), atom(), atom()) -> term().
read_reply(Dest, Reply, Selector, Class) ->
    Decoded =
        case dest_node(Dest) =:= node() of
            true -> Reply;
            false -> decode_call_result(Reply, Selector)
        end,
    unwrap_call_reply(Decoded, Selector, Class).

-doc """
What a sync send to `Dest`, an actor of `Class`, ends in when the receiver ends
with `Reason` before it has answered (ADR 0168): mostly a raise, else the answer
of `after_end/3`. `NoProc` is as in `raise_call_exit/6`.

A receiver whose own exit reason is `timeout` is dead. In a sync send that reason
can't be told from the call's own timeout, but a pending call has none.
""".
-spec receiver_down(
    term(),
    pid() | {atom(), node()} | undefined,
    atom(),
    atom(),
    actor_dead | {no_such_process, atom()}
) -> term().
receiver_down(timeout, Dest, Selector, Class, _NoProc) ->
    raise_actor_dead(Class, Selector, Dest);
receiver_down(Reason, Dest, Selector, Class, NoProc) ->
    %% The shape `gen_server:call` exits with.
    Exit = {Reason, {gen_server, call, [Dest]}},
    Answer =
        case NoProc of
            actor_dead -> after_end(Exit, Selector, Class);
            {no_such_process, _Name} -> none
        end,
    case Answer of
        {ok, Value} -> Value;
        {error, Error} -> beamtalk_exception_handler:reraise(Error);
        none -> raise_call_exit(Exit, [], Selector, Dest, Class, NoProc)
    end.

-spec dest_node(pid() | {atom(), node()} | undefined) -> node().
dest_node(undefined) -> node();
dest_node({_Name, Node}) -> Node;
dest_node(Pid) -> node(Pid).

-doc """
A `gen_server:call` to an actor on another node (ADR 0126 §5.1), addressed
by remote pid or by `{Name, Node}`. Wire-encodes `Args` and tags the message
so the receiver's `handle_call` prelude recognises it, then decodes the raw
reply that comes back through the ordinary `gen_server:call` reply path —
`decode_call_result/2` reraises on a reply-direction decode failure (§5.2)
rather than returning a half-decoded term. An encode failure on `Args` is a
request-direction failure (§5.2): it never reaches the network, and is
raised here in the caller, exactly as `beamtalk_wire:encode/1`'s own doc
promises.
""".
-spec remote_wire_call(
    pid() | {atom(), node()}, atom(), list(), map(), default | timeout()
) -> term().
remote_wire_call(Dest, Selector, Args, PropCtx, CallTimeout) ->
    Msg = remote_request(Selector, Args, PropCtx),
    decode_call_result(local_call(Dest, Msg, CallTimeout), Selector).

-spec local_call(pid() | {atom(), node()}, term(), default | timeout()) -> term().

local_call(ActorPid, Msg, default) ->
    gen_server:call(ActorPid, Msg);
local_call(ActorPid, Msg, Timeout) ->
    gen_server:call(ActorPid, Msg, Timeout).

-doc """
Decode a raw reply that came back from a remote `gen_server:call` (ADR 0126
§5.1's "Result path" table). A decode failure here is reply-direction skew
(§5.2): the method has already run on the callee and its state has changed,
so this raises — `direction => reply` is merged into the error's `details`
so it reads distinctly from the identically-kinded request-direction
failure, which never reaches a method body at all.
""".
-spec decode_call_result(term(), atom()) -> term().
decode_call_result(RawResult, Selector) ->
    case beamtalk_wire:decode(RawResult) of
        {ok, Decoded} ->
            Decoded;
        {error, #beamtalk_error{details = Details} = Err} ->
            beamtalk_exception_handler:reraise(Err#beamtalk_error{
                selector = Selector, details = Details#{direction => reply}
            })
    end.

-doc """
The pid clauses of `sync_send/4`; `ClassHint` as in `sync_send_pid/4`.
""".
-spec sync_send_pid(pid(), atom(), list(), timeout(), atom() | undefined) -> term().
sync_send_pid(ActorPid, isRemote, [], Timeout, _ClassHint) ->
    is_remote(ActorPid, fun() -> beamtalk_actor:sync_send(ActorPid, node, [], Timeout) end);
sync_send_pid(ActorPid, Selector, Args, _Timeout, _ClassHint) when
    Selector =:= 'continueWith:'; Selector =:= 'continueWith:withArguments:'
->
    %% BT-3968: never forwarded to the actor — a continuation can only be
    %% requested by the actor's own callback (see sync_send/3).
    beamtalk_actor:sync_send(ActorPid, Selector, Args);
sync_send_pid(ActorPid, Selector, Args, Timeout, ClassHint) when
    is_integer(Timeout), Timeout >= 0, Timeout =< ?MAX_TIMEOUT_MS;
    Timeout =:= infinity
->
    %% Layer 1: Fast-path for self-sends (same as sync_send/3).
    case self_send_kind(ActorPid) of
        self ->
            self_dispatch(Selector, Args);
        remote ->
            sync_call(ActorPid, Selector, Args, Timeout, resolve_class(ActorPid, ClassHint));
        foreign ->
            raise_self_send_during_away_super(ActorPid, Selector)
    end;
sync_send_pid(_ActorPid, Selector, _Args, InvalidTimeout, _ClassHint) ->
    beamtalk_exception_handler:reraise(
        beamtalk_actor:wait_timeout_type_error(unknown, Selector, InvalidTimeout)
    ).

-doc """
How a sync send to `ActorPid` from this process should go (Layer 1).

`self` (our own pid with our own state installed) dispatches directly.
`remote` is the normal `gen_server:call` path — including our own pid with
no cell installed, exactly as before. `foreign` is our own pid while the
cell holds another actor's state (stored by a nested away `super_send/5`):
the remote path could never serve our own pid (`gen_server:call` to self
exits `calling_self`, which the catch-all would misreport as `actor_dead`),
so the send sites raise `deadlock_detected` instead.
""".
-spec self_send_kind(pid() | tuple()) -> self | remote | foreign.
self_send_kind(ActorPid) ->
    case ActorPid =:= self() of
        true ->
            case beamtalk_actor_state:cell_owner() of
                ActorPid -> self;
                undefined -> remote;
                _Foreign -> foreign
            end;
        false ->
            remote
    end.

-doc """
Raise a structured `deadlock_detected` error for a self-send issued while
another actor's state is installed in this process's cell (a nested away
`super_send/5`): our own callback is blocked in that call, so the send could
never be served.
""".
-spec raise_self_send_during_away_super(pid(), atom()) -> no_return().
raise_self_send_during_away_super(ActorPid, Selector) ->
    Class = beamtalk_actor:lookup_class(ActorPid),
    Error = beamtalk_error:new(
        deadlock_detected,
        Class,
        Selector,
        <<
            "Sync send to own actor while another actor's state is installed: ",
            "the actor is blocked in the call that carried the block away"
        >>
    ),
    Error1 = beamtalk_error:with_details(Error, #{
        target_pid => ActorPid,
        cell_owner => beamtalk_actor_state:cell_owner()
    }),
    beamtalk_exception_handler:reraise(Error1).

-doc """
Direct self-dispatch for re-entrant self-sends (Layer 1).

When sync_send detects ActorPid == self(), we dispatch directly using
the State stashed in the process dictionary by handle_call/handle_cast.
This avoids the gen_server:call deadlock for aliased self-sends like
`other := self. other fieldNames`.

Returns the unwrapped result (same as sync_send would return), or
raises an error exception on dispatch failure.
""".
-spec self_dispatch(atom(), list()) -> term().
self_dispatch(Selector, Args) ->
    State = beamtalk_actor_state:take(),
    %% Compiled actors have their own safe_dispatch/3 in the generated module;
    %% `'__class_mod__'` names it.
    ClassMod = maps:get(?BT_CLASS_MOD_KEY, State),
    DispatchResult = ClassMod:safe_dispatch(Selector, Args, State),
    unwrap_dispatch_result(Selector, DispatchResult).

-doc """
ADR 0156 Phase 1: a `self` send from a cell-mode method body (`Self` is the
sender's own object). The cell is the one home of the actor's fields, so the
callee runs against the cell as it stands (`take/0`) and is answered into it.

As in `self_dispatch/2`, an error does not rewind the cell: the callee's
writes before it raised stay in the cell, so an `ensure:` cleanup sees every
write the code made whatever the callee's shape (ADR 0156 owner decision 3), and
`on:do:` restores the cell to its own snapshot. A callback's wrapper still
discards every write of a call an error escapes. `dispatch/4` raises rather than
answers for a compiled callee, so the error arm below is only a
`does_not_understand`-style answer.

Answers `{ok, Value}`, or `{error, Type, Reason, RawStacktrace}` for a caught
exception. The raw trace is opaque here: only `primop 'build_stacktrace'` in the
sending method can turn it into frames, and `reraise/4` reads a raw trace as
empty, so the generated code builds it and re-raises at the send's own line,
which keeps the sending method's frame (`Class>>selector (file.bt:N)`, BT-4850).
An unwinding `^` is thrown, and any other error answer is raised here.
""".
-spec self_dispatch_cell(#beamtalk_object{}, atom(), list()) ->
    {ok, term()} | {error, atom(), term(), term()}.
self_dispatch_cell(#beamtalk_object{pid = Pid} = Self, Selector, Args) ->
    case self_send_kind(Pid) of
        self ->
            State = beamtalk_actor_state:take(),
            ClassMod = maps:get(?BT_CLASS_MOD_KEY, State),
            case ClassMod:safe_dispatch(Selector, Args, State) of
                {error, Nlr, _} when ?IS_NLR(Nlr) ->
                    throw(Nlr);
                {error, {ErlType, ErrorValue, RawStacktrace}, _EntryState} ->
                    {error, ErlType, ErrorValue, RawStacktrace};
                Answered ->
                    {ok, unwrap_dispatch_result(Selector, Answered)}
            end;
        _AwayOrForeign ->
            %% A closure run away from home: `self` is an ordinary message.
            {ok, beamtalk_message_dispatch:send(Self, Selector, Args)}
    end.

-doc """
BT-5994: the answer of a sealed actor's statically bound self-send in cell mode
(`__sealed_<selector>/N` or `dispatch/4` called directly, bypassing
`self_dispatch_cell/3`). Stores the callee's answered state back into the cell
and answers the value, with the same rules as `self_dispatch_cell/3`: an error
answer re-raises with the `selector`/`class` breadcrumb and the cell keeps the
callee's writes; a `^` unwinding the callee is re-thrown unchanged.
""".
-spec sealed_self_reply(atom(), {reply, term(), map()} | {noreply, map()} | {error, term(), map()}) ->
    term().
sealed_self_reply(Selector, Answered) ->
    unwrap_dispatch_result(Selector, Answered).

-doc """
Unwrap a `safe_dispatch/3` answer of a self-send at home: answer the value, or
raise the error. The cell is the one home of the actor's fields (ADR 0156), so
an error answer never stores its entry state back: the cell keeps what the
callee wrote before it raised, `on:do:` restores its own snapshot and a
callback's wrapper discards the writes of a call an error escapes.

A `^` that unwound the callee (`safe_dispatch` answers `{error, Nlr,
EntryState}`) is re-thrown unchanged (ADR 0146 R3, BT-4525): turning the throw
into an error would stop the owner's method boundary from catching it. Every
other error answer is re-raised with `Selector` as the breadcrumb.
""".
-spec unwrap_dispatch_result(
    atom(), {reply, term(), map()} | {noreply, map()} | {error, term(), map()}
) -> term().
unwrap_dispatch_result(_Selector, {error, Nlr, _EntryState}) when ?IS_NLR(Nlr) ->
    throw(Nlr);
unwrap_dispatch_result(Selector, {error, {ErlType, ErrorValue, Stacktrace}, _EntryState}) ->
    %% The send's selector is the breadcrumb, as in the threaded self-send's error clause.
    Class = beamtalk_actor:lookup_class(self()),
    beamtalk_exception_handler:reraise(
        ErlType, ErrorValue, Stacktrace, #{selector => Selector, class => Class}
    );
unwrap_dispatch_result(_Selector, {error, {ErlType, ErrorValue}, _EntryState}) ->
    beamtalk_exception_handler:reraise(ErlType, ErrorValue, []);
unwrap_dispatch_result(_Selector, {error, Reason, _EntryState}) ->
    beamtalk_exception_handler:reraise(Reason);
unwrap_dispatch_result(_Selector, {reply, _, _} = Reply) ->
    reply_value(beamtalk_actor_state:adapt(Reply));
unwrap_dispatch_result(_Selector, {noreply, _} = Noreply) ->
    reply_value(beamtalk_actor_state:adapt(Noreply)).

-spec reply_value({reply, term()} | noreply) -> term().
reply_value({reply, Result}) -> Result;
reply_value(noreply) -> nil.

-doc """
Check call stack for transitive cycles (Layer 2).

Before gen_server:call, verify that the target ActorPid is not already
in the call chain. If it is, a sync send would deadlock (A->B->C->A).
Raises a structured deadlock_detected error with the cycle path.
""".
-spec check_call_stack(pid(), atom()) -> ok.
check_call_stack(ActorPid, Selector) ->
    case get(?BT_CALL_STACK_KEY) of
        undefined ->
            ok;
        CallStack ->
            case lists:member(ActorPid, CallStack) of
                false ->
                    ok;
                true ->
                    raise_call_cycle(ActorPid, Selector, CallStack)
            end
    end.

-doc """
`check_call_stack/2` for a call to a supervisor of class `Class` (BT-7442). It waits for
this process if this is the start of a child of it.
""".
-spec check_not_waiting(pid(), atom(), atom()) -> ok.
check_not_waiting(SupPid, Class, Selector) ->
    [_Self | CallStack] = waiting_chain(),
    case lists:member(SupPid, CallStack) of
        false ->
            ok;
        true ->
            Error = beamtalk_error:with_message_fmt(
                beamtalk_error:new(deadlock_detected, Class, Selector),
                "`~ts` can't answer `~ts` now: it waits until its child has started. "
                "Call it in a `continueWith:` step.",
                [Class, Selector]
            ),
            beamtalk_exception_handler:reraise(
                beamtalk_error:with_details(Error, #{call_stack => CallStack, target_pid => SupPid})
            )
    end.

-spec raise_call_cycle(pid(), atom(), [pid()]) -> no_return().

raise_call_cycle(ActorPid, Selector, CallStack) ->
    Class = beamtalk_actor:lookup_class(ActorPid),
    Error = beamtalk_error:new(
        deadlock_detected,
        Class,
        Selector,
        <<"Sync send would deadlock: target actor is already in the call chain">>
    ),
    Error1 = beamtalk_error:with_details(Error, #{
        call_stack => CallStack,
        target_pid => ActorPid
    }),
    beamtalk_exception_handler:reraise(Error1).

-doc """
Raise a structured actor_dead error as an Erlang exception.

Used by sync_send/3 to signal that the actor process is not available.
The caller will see a beamtalk_error{kind = actor_dead} exception.
""".
-spec raise_actor_dead(atom(), atom(), pid() | {atom(), node()} | undefined) -> no_return().
raise_actor_dead(Class, Selector, Receiver) ->
    beamtalk_exception_handler:reraise(beamtalk_error:actor_dead(Class, Selector, Receiver)).

-doc """
Raise a structured timeout error as an Erlang exception.

Used by sync_send/3 when gen_server:call exceeds the timeout (default 5000ms).
A timeout means the actor didn't respond in time, NOT that it's dead —
it may be slow, overloaded, or deadlocked, or a reload may have left it suspended,
which the error then says (`beamtalk_migration_status:timeout_error/3`).
""".
-spec raise_timeout(pid() | {atom(), node()}, atom(), atom()) -> no_return().
raise_timeout(Dest, Selector, Class) ->
    Error = beamtalk_migration_status:timeout_error(Dest, Selector, Class),
    beamtalk_exception_handler:reraise(Error).

-doc """
Raise a structured node_down error as an Erlang exception (ADR 0126 §7.1).

Used by sync_call/5 (sync_send/3,4) when gen_server:call exits with
`{nodedown, Node}` (partitioned or never-connected node). Distinct
from actor_dead: the node is unreachable, but the actor may be alive and
well on the far side once the partition heals — retry logic needs to be
able to tell the two apart.
""".
-spec raise_node_down(node(), atom()) -> no_return().
raise_node_down(Node, Selector) ->
    beamtalk_exception_handler:reraise(node_down_error_record(Node, Selector)).

-doc """
Answer an actor's `isRemote` (ADR 0126 §2) from the `Node` its `node` send
returned: `true` iff that node is not the *caller's*. This is why `isRemote`
is intercepted in `sync_send/3,4` rather than dispatched to
the actor — inside the actor, `node()` is always the actor's own node. Going
through the `node` send (not `node(ActorPid)`) lets a `TimeoutProxy` report
its target's node (§6).

Falls back to the pid's own node when the actor cannot answer `node` with a
`Node` — a user class that overrides `node` for its own meaning (a graph
walker's current node, say), or a `native:` actor whose backing module does
not implement it — so `isRemote` never crashes on a well-formed actor.
""".
-spec is_remote(pid(), fun(() -> term())) -> boolean().
is_remote(ActorPid, AskNode) ->
    NodeName =
        try AskNode() of
            #{?BT_CLASS_TAG_KEY := 'Node', name := Name} when is_atom(Name) -> Name;
            _NotANode -> node(ActorPid)
        catch
            error:#beamtalk_error{kind = does_not_understand} ->
                node(ActorPid);
            error:#{error := #beamtalk_error{kind = does_not_understand}} ->
                node(ActorPid)
        end,
    NodeName =/= node().

-doc """
The error for a stop of `ActorPid` (`stop`, `stopWith:`, `stopWith:timeout:`)
that exited with `Reason` (BT-5192). Uses `beamtalk_call_failure:classify/2`,
the classification `sync_call/5` applies to a send:

- unreachable node (`nodedown`, `noconnection`) of a **remote** actor →
  `node_down`: the stop request or its `'DOWN'` was lost, and the actor may
  still be running;
- the stop's own `timeout` → `timeout`: the actor has not finished stopping in
  time (the terminate request was sent, so it may still stop in the
  background);
- anything else (the actor exited with another reason first) → `actor_dead`,
  with the exit reason in `details`.

`noproc` never reaches here: an already-dead actor counts as stopped. A
remote actor that itself exits with `noconnection` mid-stop (linked to a
process on a third node that dropped) cannot be told apart from a lost stop,
so it reads as `node_down`: the conservative answer, since the caller retries.
""".
-spec lifecycle_exit_error(pid(), atom(), term()) -> #beamtalk_error{}.
lifecycle_exit_error(ActorPid, Selector, Reason) ->
    case stop_failure(ActorPid, Reason) of
        unreachable ->
            node_down_error_record(
                beamtalk_call_failure:unreachable_node(Reason, node(ActorPid)), Selector
            );
        timeout ->
            beamtalk_error:timeout(
                unknown,
                Selector,
                <<
                    "The actor did not finish stopping within the timeout; "
                    "it may still stop in the background"
                >>
            );
        exited ->
            beamtalk_error:with_details(
                beamtalk_error:actor_dead(unknown, Selector, ActorPid), #{exit_reason => Reason}
            )
    end.

%% What a failed stop's exit `Reason` says, via `beamtalk_call_failure:classify/2`.
%% Only a remote actor's node can be unreachable: a local actor that itself
%% exited with `noconnection` (say, linked to a process on a lost node) is
%% simply dead. And only a bare `timeout` is read as the stop's wait running
%% out; an actor that exited with `{timeout, _}` is dead. (`beamtalk_stop:stop/3`
%% re-raises an actor's own exit reason unchanged, so an actor that itself
%% exits with the bare atom `timeout` mid-stop also reads as a timed-out stop.)
-spec stop_failure(pid(), term()) -> unreachable | timeout | exited.
stop_failure(ActorPid, Reason) ->
    case beamtalk_call_failure:classify(exit, Reason) of
        {unreachable, _} when node(ActorPid) =/= node() -> unreachable;
        timeout when Reason =:= timeout -> timeout;
        _ -> exited
    end.

-doc "Construct a structured node_down error record for the given node and selector.".
-spec node_down_error_record(node(), atom()) -> #beamtalk_error{}.

node_down_error_record(Node, Selector) ->
    beamtalk_error:node_down(unknown, Selector, Node).

-doc """
ADR 0126 §3: resolve a `{registered, Name, Node}` proxy's live pid.

`Node =:= node()` degrades to the ordinary local `erlang:whereis/1` the
two-tuple `{registered, Name}` clauses already use — a node-qualified ref
that happens to name the caller's own node (e.g. `named:on:` targeting the
caller's node) needs no network hop. Otherwise resolves via `erpc:call/5`,
so a `Node` that cannot answer is `{failed, Failure}` rather than being
misreported as `no_such_process` (the name may well be registered there — the
node just cannot be asked).

BT-5729: the failure is kept as `beamtalk_call_failure:erpc/5` classified it
(`{node_down, Node}`, `timeout` or `{other, Reason}`), and mapped to its error
by `beamtalk_actor_remote:remote_failure_error/4`, the mapping the other
origin-side lookups (`named:on:`, `allRegisteredOn:`) use, which gives the
classes a remote pid's `isAlive` gives. A node gone silent is therefore `timeout` here as it is for a
direct send to `{Name, Node}` (`sync_call_registered/5`), so turning dispatch
events on (which makes that send resolve first) does not change the class.
""".
-spec resolve_remote_registered(atom(), node()) ->
    pid() | port() | undefined | {failed, beamtalk_call_failure:erpc_error()}.
resolve_remote_registered(Name, Node) when Node =:= node() ->
    erlang:whereis(Name);
resolve_remote_registered(Name, Node) ->
    case beamtalk_call_failure:erpc(Node, erlang, whereis, [Name], ?BT_REMOTE_CALL_TIMEOUT) of
        {ok, Pid} when is_pid(Pid) -> Pid;
        {ok, undefined} -> undefined;
        %% BT-5192: a name registered to a port names no actor.
        {ok, _NotAPid} -> undefined;
        {error, Failure} -> {failed, Failure}
    end.

-doc """
BT-4676: the one resolver for name-resolving proxy refs (ADR 0079, 0126).
Answers the live pid, `undefined` when the name is not registered, or
`{unreachable, Node, Failure}` when a node-qualified ref cannot be resolved
because `Node` did not answer (`Failure` as `beamtalk_call_failure:erpc/5`
classified it; `remote_lookup_error/3` builds its error). Used by every send path (`cast_send/3`,
`sync_send/3,4`) so the three ref shapes are handled in exactly one place.
""".
-spec resolve_proxy(proxy_ref()) ->
    {ok, pid()} | undefined | {unreachable, node(), beamtalk_call_failure:erpc_error()}.
resolve_proxy({registered, Name}) ->
    wrap_resolved(erlang:whereis(Name), undefined);
resolve_proxy({registered, Name, Node}) ->
    wrap_resolved(resolve_remote_registered(Name, Node), Node);
resolve_proxy({global, Name}) ->
    wrap_resolved(global:whereis_name(Name), undefined).

-doc """
The process that the actor reference `Actor` names now, for a request or a
monitor that does not wait: `{ok, Process, Class, Name}`, or `{nobody, Class,
Name}` if it names none. `Name` is the name it was looked up by, which a `noproc`
from there is about, or `undefined`.

A name on another node is not looked up, so this never waits for that node: the
answer is `{Name, Node}`, which OTP takes for a request and a monitor alike.
""".
-spec receiver_process(term()) ->
    {ok, pid() | {atom(), node()}, Class :: atom(), Name :: atom() | undefined}
    | {nobody, Class :: atom(), Name :: atom() | undefined}
    | not_an_actor.
receiver_process(Actor) ->
    case beamtalk_message_dispatch:classify_receiver(Actor) of
        {actor, Pid, Class} when is_pid(Pid) ->
            {ok, Pid, Class, undefined};
        {actor, {registered, Name, Node}, Class} when Node =/= node() ->
            {ok, {Name, Node}, Class, Name};
        {actor, Ref, Class} ->
            case resolve_proxy(Ref) of
                {ok, Pid} -> {ok, Pid, Class, undefined};
                _NobodyHoldsIt -> {nobody, Class, element(2, Ref)}
            end;
        {dead, Class} ->
            {nobody, Class, undefined};
        _ ->
            not_an_actor
    end.

-spec wrap_resolved(
    pid() | port() | undefined | {failed, beamtalk_call_failure:erpc_error()},
    node() | undefined
) ->
    {ok, pid()} | undefined | {unreachable, node(), beamtalk_call_failure:erpc_error()}.

wrap_resolved(Pid, _Node) when is_pid(Pid) -> {ok, Pid};
wrap_resolved({failed, Failure}, Node) -> {unreachable, Node, Failure};
%% `undefined`, or a name registered to a port (BT-5192): no actor.
wrap_resolved(_NotAnActor, _Node) -> undefined.

%% The error for a `{registered, Name, Node}` ref whose `Node` did not answer
%% the lookup (BT-5729): one mapping for every selector.
-spec remote_lookup_error(node(), beamtalk_call_failure:erpc_error(), atom()) ->
    #beamtalk_error{}.
remote_lookup_error(Node, Failure, Selector) ->
    beamtalk_actor_remote:remote_failure_error(Failure, Node, unknown, Selector).

-doc """
BT-4676: route a send through a proxy ref. Name-only selectors (`isAlive`,
`isRegistered`, `registeredName`) are answered by the proxy itself; every
other selector resolves to a pid or a structured error.

A name that nobody holds has nothing to stop, so `stop`, `stopWith:`,
`stopWith:timeout:` and `kill` answer `ok` then, as for a pid that has ended
(BT-7405). A node that can't answer is still an error: the actor may run there.
""".
-spec proxy_route(proxy_ref(), atom(), list()) ->
    {answer, term()} | {pid, pid()} | {error, #beamtalk_error{}}.
proxy_route(Ref, isAlive, []) ->
    %% BT-5192: a node that cannot answer cannot tell whether the name is
    %% registered, so it is an error (`node_down` or `timeout`), never
    %% `false`, as for a remote pid's isAlive.
    case resolve_proxy(Ref) of
        {ok, _Pid} -> {answer, true};
        undefined -> {answer, false};
        {unreachable, Node, Failure} -> {error, remote_lookup_error(Node, Failure, isAlive)}
    end;
proxy_route(_Ref, isRegistered, []) ->
    {answer, true};
proxy_route({_Kind, Name}, registeredName, []) ->
    {answer, Name};
proxy_route({registered, Name, _Node}, registeredName, []) ->
    {answer, Name};
proxy_route(Ref, Selector, Args) ->
    case resolve_proxy(Ref) of
        {ok, Pid} ->
            {pid, Pid};
        undefined ->
            case ends_the_actor(Selector, Args) of
                true -> {answer, ok};
                {error, _} = Error -> Error;
                false -> {error, no_such_process_error(Ref, Selector)}
            end;
        {unreachable, Node, Failure} ->
            {error, remote_lookup_error(Node, Failure, Selector)}
    end.

%% Whether the send ends the actor. A timeout that the send to a pid would refuse is
%% refused here too.
-spec ends_the_actor(atom(), list()) -> boolean() | {error, #beamtalk_error{}}.
ends_the_actor(stop, []) ->
    true;
ends_the_actor(kill, []) ->
    true;
ends_the_actor('stopWith:', [_Reason]) ->
    true;
ends_the_actor('stopWith:timeout:' = Selector, [_Reason, Timeout]) ->
    beamtalk_actor:is_wait_timeout(Timeout) orelse
        {error, beamtalk_actor:wait_timeout_type_error(unknown, Selector, Timeout)};
ends_the_actor(_Selector, _Args) ->
    false.

-doc "The pid a proxy ref currently resolves to, or the structured error (for the FFI's `proxy_pid/2`).".
-spec resolve_proxy_or_error(proxy_ref(), atom()) -> {ok, pid()} | {error, #beamtalk_error{}}.

resolve_proxy_or_error(Ref, Selector) ->
    resolve_or_error(Ref, Selector).

%% The one resolve -> structured-error mapping; selector-independent.
-spec resolve_or_error(proxy_ref(), atom()) -> {ok, pid()} | {error, #beamtalk_error{}}.

resolve_or_error(Ref, Selector) ->
    case resolve_proxy(Ref) of
        {ok, Pid} -> {ok, Pid};
        undefined -> {error, no_such_process_error(Ref, Selector)};
        {unreachable, Node, Failure} -> {error, remote_lookup_error(Node, Failure, Selector)}
    end.

-doc """
Sync half of `proxy_route/3`: answer, raise, or continue with the resolved
pid. `SendTimeout` is `default` for `sync_send/3`, or `{timeout, Timeout}`
with `sync_send/4`'s caller-given (still unchecked) timeout.

A `{registered, Name, Node}` ref on another node skips the resolve when the
send can go to `{Name, Node}` directly (`direct_registered_send/3`, BT-5271):
one round trip instead of an `erpc` `whereis` and then the call.
""".
-spec sync_send_proxy(
    proxy_ref(), atom(), list(), default | {timeout, term()}, fun((pid()) -> term())
) ->
    term().

sync_send_proxy(Ref, Selector, Args, SendTimeout, WithPid) ->
    case direct_registered_send(Ref, Selector, SendTimeout) of
        {true, Name, Node, CallTimeout} ->
            sync_call_registered(Name, Node, Selector, Args, CallTimeout);
        false ->
            case proxy_route(Ref, Selector, Args) of
                {answer, Value} -> Value;
                {pid, Pid} -> WithPid(Pid);
                {error, Error} -> beamtalk_exception_handler:reraise(Error)
            end
    end.

-doc """
Whether a sync send to `Ref` goes to `{Name, Node}` directly (BT-5271, ADR
0126 §3) rather than resolving the name to a pid first. It does when `Ref`
is a `{registered, Name, Node}` ref on another node (the caller's own node
resolves with a local `whereis`, no network hop) and nothing about the send
needs the pid:

- the proxy's own answers (`isAlive`, `isRegistered`, `registeredName`) and
  the selectors answered from the pid in the caller (`kill`, `pid`,
  `monitor`, `onExit:`, `delegate`, `isRemote`, `stop`, `stopWith:`,
  `stopWith:timeout:`, `continueWith:`, `continueWith:withArguments:`) keep
  the `proxy_route/3` path, so their answers are unchanged;
- a timeout that is not a valid `gen_server:call` timeout keeps the pid
  path's `type_error`;
- a send made inside a sync call chain that already holds a pid on `Node`
  resolves, so the Layer 2 call-stack check (`check_call_stack/2`) still sees
  the target and raises `deadlock_detected` instead of waiting out the call;
- while dispatch events are on (`beamtalk_telemetry:dispatch_events_enabled/0`,
  which `Tracing enable` also turns on) the send resolves, so it is observed
  like any other send: its events carry the actor's pid, and trace capture
  gets its span and trace event. Only the default (events off) pays one
  round trip.
""".
-spec direct_registered_send(proxy_ref(), atom(), default | {timeout, term()}) ->
    {true, atom(), node(), default | timeout()} | false.
direct_registered_send({registered, Name, Node}, Selector, SendTimeout) when
    Node =/= node()
->
    case call_timeout(SendTimeout) of
        {ok, CallTimeout} ->
            case
                needs_resolved_pid(Selector) orelse call_stack_has_node(Node) orelse
                    beamtalk_telemetry:dispatch_events_enabled()
            of
                false -> {true, Name, Node, CallTimeout};
                true -> false
            end;
        error ->
            false
    end;
direct_registered_send(_Ref, _Selector, _SendTimeout) ->
    false.

%% Selectors a proxy ref answers itself or answers from the resolved pid in
%% the caller (see direct_registered_send/3). Matched by name only, whatever
%% the arity, so a wrong-arity send also keeps today's path.
%% beamtalk_actor_send_selector_tests checks that every selector the sync pid
%% send paths (`sync_send_pid/4,5`) special-case is listed here. A pending call
%% refuses these selectors, since no message would be sent (ADR 0168 §2).
-spec needs_resolved_pid(atom()) -> boolean().
needs_resolved_pid(isAlive) -> true;
needs_resolved_pid(isRegistered) -> true;
needs_resolved_pid(registeredName) -> true;
needs_resolved_pid(kill) -> true;
needs_resolved_pid(delegate) -> true;
needs_resolved_pid(pid) -> true;
needs_resolved_pid(monitor) -> true;
needs_resolved_pid('onExit:') -> true;
needs_resolved_pid(isRemote) -> true;
needs_resolved_pid(stop) -> true;
needs_resolved_pid('stopWith:') -> true;
needs_resolved_pid('stopWith:timeout:') -> true;
needs_resolved_pid('continueWith:') -> true;
needs_resolved_pid('continueWith:withArguments:') -> true;
needs_resolved_pid(_Selector) -> false.

%% The `gen_server:call` timeout a send's timeout asks for, or `error` for one
%% the pid path rejects with `type_error` (see sync_send_pid/5).
-spec call_timeout(default | {timeout, term()}) -> {ok, default | timeout()} | error.
call_timeout(default) ->
    {ok, default};
call_timeout({timeout, Timeout}) ->
    case beamtalk_actor:is_wait_timeout(Timeout) of
        true -> {ok, Timeout};
        false -> error
    end.

%% Whether this process's sync call chain holds a pid on `Node`.
-spec call_stack_has_node(node()) -> boolean().
call_stack_has_node(Node) ->
    case get(?BT_CALL_STACK_KEY) of
        undefined -> false;
        CallStack -> lists:any(fun(P) -> is_pid(P) andalso node(P) =:= Node end, CallStack)
    end.

-doc """
BT-5271: a cast to a `{registered, Name, Node}` ref on another node, sent to
`{Name, Node}` directly — no `erpc` `whereis` first. `gen_server:cast/2` to
a name that is not registered, or to an unreachable node, never raises,
which is the cast's fire-and-forget contract (`beamtalk_actor:cast_send/3`).
As for a cast to a remote pid, distribution may buffer a cast sent while the
connection is still being set up and deliver it if the node comes back.
Returns `false` for any other ref, or for a selector a cast answers from the
resolved pid (`continueWith:`, `continueWith:withArguments:`), which keeps the
resolving path, as does any cast while dispatch events are on (see
`direct_registered_send/3`). The dispatch span is given `{Name, Node}`, as in
`sync_call_registered/5`.
""".
-spec cast_send_registered(proxy_ref(), atom(), list()) -> ok | false.
cast_send_registered({registered, Name, Node}, Selector, Args) when Node =/= node() ->
    case cast_needs_resolved_pid(Selector) orelse beamtalk_telemetry:dispatch_events_enabled() of
        true ->
            false;
        false ->
            Dest = {Name, Node},
            beamtalk_telemetry:dispatch_span(Dest, unknown, Selector, cast, fun() ->
                ok = remote_cast(Dest, Selector, Args, get_propagated_ctx()),
                {ok, cast}
            end)
    end;
cast_send_registered(_Ref, _Selector, _Args) ->
    false.

%% Selectors a cast answers from the resolved pid in the caller (see
%% cast_send_registered/3). beamtalk_actor_send_selector_tests checks that
%% every selector `cast_send_pid/4` special-cases is listed here.
-spec cast_needs_resolved_pid(atom()) -> boolean().
cast_needs_resolved_pid('continueWith:') -> true;
cast_needs_resolved_pid('continueWith:withArguments:') -> true;
cast_needs_resolved_pid(_Selector) -> false.

-doc "Construct a structured `no_such_process` error for the given proxy ref.".
-spec no_such_process_error(
    {registered, atom()} | {registered, atom(), node()} | {global, atom()}, atom()
) -> #beamtalk_error{}.

no_such_process_error({registered, Name}, Selector) ->
    no_such_process_error_record(Name, Selector);
no_such_process_error({registered, Name, _Node}, Selector) ->
    no_such_process_error_record(Name, Selector);
no_such_process_error({global, Name}, Selector) ->
    no_such_process_error_record(Name, Selector).

-spec no_such_process_error_record(atom(), atom()) -> #beamtalk_error{}.

no_such_process_error_record(Name, Selector) ->
    Error = beamtalk_error:new(
        no_such_process,
        unknown,
        Selector,
        beamtalk_error:format_text(
            "No process is currently registered under name '~tp'", [
                Name
            ]
        )
    ),
    beamtalk_error:with_details(Error, #{name => Name}).

-doc """
Emit lifecycle telemetry, monitor `ActorPid`, send `exit(kill)`, then wait
for the `'DOWN'` message with a 5 s timeout.

Monitoring before sending the kill signal closes the TOCTOU window: if we
returned immediately after `exit/2` (which is asynchronous), a racing
`isAlive` check could still return `true` because the BEAM scheduler had
not yet processed the signal.  Waiting for `'DOWN'` guarantees the process
is gone before this function returns.  If the process is already dead, the
`'DOWN'` message arrives instantly.

A `'DOWN'` whose reason says the actor's node could not be reached
(`noconnection`, classified by `beamtalk_call_failure:classify/2` exactly as
`sync_call/5` classifies a failed send) is not a kill: the signal was lost
and the actor may still be running on the far side, so it answers
`{error, node_down}` (BT-5192). Every other `'DOWN'` reason (`killed`, an
earlier exit, `noproc` for an already-dead actor) means the actor is gone.

Returns `ok` on success, or `{error, Error}` if the node was unreachable or
the `'DOWN'` message is not received within 5 000 ms.  The error is a structured `#beamtalk_error{}` with
kind `timeout` and the message `"Actor kill timed out: did not receive DOWN
within 5000ms"`.

Called by `sync_send/3` for the `kill` selector.
""".
-spec kill_and_wait(pid()) -> ok | {error, #beamtalk_error{}}.
kill_and_wait(ActorPid) ->
    Ref = erlang:monitor(process, ActorPid),
    Class = beamtalk_actor:lookup_class(ActorPid),
    beamtalk_telemetry:emit(
        [beamtalk, actor, lifecycle, kill],
        #{},
        #{pid => ActorPid, class => Class}
    ),
    exit(ActorPid, kill),
    receive
        {'DOWN', Ref, process, ActorPid, Reason} ->
            %% Only a remote actor's kill signal can be lost; a local actor
            %% that exited with `noconnection` is gone.
            case beamtalk_call_failure:classify(exit, Reason) of
                {unreachable, _} when node(ActorPid) =/= node() ->
                    {error,
                        node_down_error_record(
                            beamtalk_call_failure:unreachable_node(Reason, node(ActorPid)), kill
                        )};
                _Gone ->
                    ok
            end
    after 5000 ->
        erlang:demonitor(Ref, [flush]),
        {error,
            beamtalk_error:timeout(
                unknown,
                kill,
                <<"Actor kill timed out: did not receive DOWN within 5000ms">>
            )}
    end.

-doc """
Build a propagated context map for cross-actor message sends (ADR 0069 Phase 2b).

Returns an extensible map holding only the context that is actually present
(BT-4113), so a send from a process with no context carries `#{}`:
- `otel`: the OTel trace context, when `otel_ctx` is loaded and the current
  context is non-empty
- `trace_ctx`: the application-level trace context (set via
  set_trace_context/1), when non-empty
- `causal`: causal trace IDs, when tracing has set them
- `author`: the session author the sender acts for (BT-5842), when it has one
The receiver (restore_propagated_ctx/1) treats a missing key as "none" and
clears what it has, so omitting an empty key loses nothing.
""".
-spec get_propagated_ctx() -> map().
get_propagated_ctx() ->
    WithOtel =
        case get_otel_ctx() of
            undefined -> #{};
            Otel when Otel =:= #{} -> #{};
            Otel -> #{otel => Otel}
        end,
    WithTrace =
        case get('$beamtalk_trace_ctx') of
            TraceCtx when is_map(TraceCtx), map_size(TraceCtx) > 0 ->
                WithOtel#{trace_ctx => TraceCtx};
            _ ->
                WithOtel
        end,
    %% Include causal trace IDs for cross-actor linking.
    %% Only present when tracing is enabled and dispatch_span has run.
    WithCausal =
        case get('$beamtalk_trace_id') of
            undefined ->
                WithTrace;
            TraceId ->
                SpanId = get('$beamtalk_span_id'),
                WithTrace#{causal => #{trace_id => TraceId, span_id => SpanId}}
        end,
    %% BT-5842: the session author this send is made for, so an edit the
    %% receiver makes records the session's user.
    case beamtalk_refactor_support:session_author() of
        undefined -> WithCausal;
        Author -> WithCausal#{author => Author}
    end.

-doc """
Like get_propagated_ctx/0 but includes call_stack for cycle detection.
Only used by sync_send/3,4 — async/cast sends must NOT carry call_stack
because the sender is not blocked, so B calling A back is not a deadlock.
""".
-spec get_sync_propagated_ctx() -> map().
get_sync_propagated_ctx() ->
    (get_propagated_ctx())#{call_stack => waiting_chain()}.

-doc """
The processes that wait while this one waits for an answer: itself and those of the
sync call chain that it serves. A sync send back to any of them would deadlock. A
spawn that waits for `initialize` hands it to the new actor
(`beamtalk_actor_start:with_init_ack/1`, BT-7405).
""".
-spec waiting_chain() -> [pid(), ...].
waiting_chain() ->
    case get(?BT_CALL_STACK_KEY) of
        undefined -> [self()];
        CallStack -> [self() | CallStack]
    end.

-doc """
Get current OTel trace context if otel_ctx module is available.
Returns 'undefined' when OpenTelemetry is not loaded — no compile-time dependency.
""".
-spec get_otel_ctx() -> term().
get_otel_ctx() ->
    case erlang:function_exported(otel_ctx, get_current, 0) of
        true -> erlang:apply(otel_ctx, get_current, []);
        false -> undefined
    end.
