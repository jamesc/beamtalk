%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_ctx).

%%% **DDD Context:** Actor System Context

-moduledoc """
Application-level trace context and causal trace IDs, split out of `beamtalk_actor` (BT-5047).

The set/get/clear API for the `'$beamtalk_trace_ctx'` process-dictionary
entry and the causal-ID reader used by `beamtalk_trace_store`. Building the
*propagated* context on every send (`get_propagated_ctx/0`) lives in
`beamtalk_actor_send`, where it is inlined into the send bodies; restoring it
(`restore_propagated_ctx/1`) stays in `beamtalk_actor`, because generated code
calls it on the hot path. `clear_stale_otel_ctx/0` reads the OTel context via
`beamtalk_actor_send:get_otel_ctx/0`.
""".

-include("beamtalk.hrl").
-export([
    call_from/0,
    call_stack/0,
    clear_call/0,
    clear_stale_otel_ctx/0,
    clear_trace_context/0,
    defer_call/0,
    install_call/2,
    set_call_stack/1,
    take_call_deferred/0,
    get_causal_ctx/0,
    get_trace_context/0,
    set_trace_context/1
]).

%%====================================================================
%% Per-call frame (BT-5983)
%%====================================================================

%% The sync call an actor is dispatching, in one process-dictionary entry
%% (`?BT_CALL_CTX_KEY`): `{From, CallStack}`. `From` is the caller's reply token
%% (`{deferred, From}` once `self deferReply` took it), `CallStack` the sync call
%% chain (a list of pids) or `undefined`. One put when the call starts and one
%% erase when it ends, instead of a put and an erase per field. Absent outside a
%% sync call.

-doc "The sync call chain of the call being dispatched, or `undefined`.".
-spec call_stack() -> [pid()] | undefined.
call_stack() ->
    case erlang:get(?BT_CALL_CTX_KEY) of
        {_From, CallStack} -> CallStack;
        undefined -> undefined
    end.

-doc """
The reply token of the call being dispatched (`{deferred, From}` once taken),
or `undefined` when no sync call is in flight.
""".
-spec call_from() -> term().
call_from() ->
    case erlang:get(?BT_CALL_CTX_KEY) of
        {From, _CallStack} -> From;
        undefined -> undefined
    end.

-doc "Start a call frame: the one put of a sync call's context.".
-spec install_call(term(), [pid()] | undefined) -> ok.
install_call(From, CallStack) ->
    erlang:put(?BT_CALL_CTX_KEY, {From, CallStack}),
    ok.

-doc """
Set (or, with `undefined`, drop) the sync call chain without a `From`, for a
callback that gets the chain from its message but is not dispatched through
`install_call/2` (`beamtalk_actor:restore_propagated_ctx/1`). Keeps a `From`
already in the frame.
""".
-spec set_call_stack([pid()] | undefined) -> ok.
set_call_stack(CallStack) ->
    case {erlang:get(?BT_CALL_CTX_KEY), CallStack} of
        {undefined, undefined} -> ok;
        {{undefined, _}, undefined} -> clear_call();
        {{From, _}, _} -> install_call(From, CallStack);
        {undefined, _} -> install_call(undefined, CallStack)
    end.

-doc """
`self deferReply`: mark the call's `From` deferred. Answers the `From`, or
`undefined` when no sync call is in flight (a second take answers the same token).
""".
-spec defer_call() -> term().
defer_call() ->
    case erlang:get(?BT_CALL_CTX_KEY) of
        {{deferred, From}, _CallStack} ->
            From;
        {undefined, _CallStack} ->
            undefined;
        {From, CallStack} ->
            install_call({deferred, From}, CallStack),
            From;
        undefined ->
            undefined
    end.

-doc """
End a call frame: the one erase of a sync call's context. `true` when the
dispatched method deferred its reply.
""".
-spec take_call_deferred() -> boolean().
take_call_deferred() ->
    case erlang:erase(?BT_CALL_CTX_KEY) of
        {{deferred, _From}, _CallStack} -> true;
        _ -> false
    end.

-doc "Drop a frame a callback with no `take_call_deferred/0` left behind; no erase when there is none.".
-spec clear_call() -> ok.
clear_call() ->
    case erlang:get(?BT_CALL_CTX_KEY) of
        undefined ->
            ok;
        _ ->
            _ = erlang:erase(?BT_CALL_CTX_KEY),
            ok
    end.

-doc """
Set application-level trace context key-value pairs.

Stores the provided map in the process dictionary under '$beamtalk_trace_ctx'.
Also merges the keys into OTP logger process metadata so that ?LOG_ERROR,
?LOG_INFO etc. automatically include fields like workflowId without extra work.

Example: set_trace_context(#{workflowId => <<"wf-123">>, activityId => <<"a-1">>})

Cost: ~20-30ns (one put/2 + one logger:update_process_metadata/1).
""".
-spec set_trace_context(map()) -> ok.
set_trace_context(Ctx) when is_map(Ctx) ->
    OldCtx = get_trace_context(),
    Merged = maps:merge(OldCtx, Ctx),
    put('$beamtalk_trace_ctx', Merged),
    logger:update_process_metadata(Merged),
    ok.

-doc """
Get the current application-level trace context.

Returns the map stored by set_trace_context/1, or #{} if none set.
Cost: ~10ns (one get/1).
""".
-spec get_trace_context() -> map().
get_trace_context() ->
    case get('$beamtalk_trace_ctx') of
        undefined -> #{};
        Ctx when is_map(Ctx) -> Ctx;
        _Other -> #{}
    end.

-doc """
Clear the application-level trace context and remove its keys from logger metadata.

Used when restoring an empty propagated trace context to prevent stale metadata
from leaking across unrelated messages in the same actor process.
""".
-spec clear_trace_context() -> ok.
clear_trace_context() ->
    OldCtx = get_trace_context(),
    erase('$beamtalk_trace_ctx'),
    %% Remove the trace context keys from logger metadata
    case logger:get_process_metadata() of
        undefined ->
            ok;
        LogMeta ->
            Cleaned = maps:without(maps:keys(OldCtx), LogMeta),
            logger:set_process_metadata(Cleaned)
    end,
    ok.

-doc """
Get the current causal trace context from the process dictionary.

Returns a map with trace_id, span_id, and parent_span_id keys when
causal tracing is active. Returns #{} when no causal context exists.
Called by beamtalk_trace_store:record_dispatch_stop/2 to merge causal IDs into trace event metadata.
""".
-spec get_causal_ctx() -> map().
get_causal_ctx() ->
    case get('$beamtalk_trace_id') of
        undefined ->
            #{};
        TraceId ->
            Base = #{trace_id => TraceId},
            WithSpan =
                case get('$beamtalk_span_id') of
                    undefined -> Base;
                    SpanId -> Base#{span_id => SpanId}
                end,
            case get('$beamtalk_parent_span_id') of
                undefined -> WithSpan;
                ParentSpanId -> WithSpan#{parent_span_id => ParentSpanId}
            end
    end.

-doc """
Detach a non-empty OTel context left by a previous message when the
incoming one carries none. Older senders always sent `otel => #{}` (which
attached the empty context); BT-4113 senders omit an empty context, so the
receiver clears instead. A no-op when OpenTelemetry is not loaded.
""".
-spec clear_stale_otel_ctx() -> ok.
clear_stale_otel_ctx() ->
    case beamtalk_actor_send:get_otel_ctx() of
        undefined ->
            ok;
        Ctx when Ctx =:= #{} ->
            ok;
        _Stale ->
            erlang:apply(otel_ctx, attach, [#{}]),
            ok
    end.
