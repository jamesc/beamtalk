%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_eval).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handler for the `eval` operation.

Extracted from beamtalk_repl_server. The `clear` and `bindings`
ops have been removed (ADR 0081 Phase 6) — session state is now read
and mutated through the Beamtalk-native `Session` API
(`Session current bindings`, `Session current clear`) via `eval`.

`eval` is the canonical term-returning core path (ADR 0017 Phase 3):
`handle_term/4` returns a structured `beamtalk_repl_ops:op_result()` term and
never produces JSON. `handle/4` encodes that term to the protocol JSON binary
via `beamtalk_repl_ops:encode/2`.

`handle_async/5` is the streaming variant the WebSocket handler uses (via
`beamtalk_repl_ops:dispatch_async/5`, BT-5728): the same parameter validation
(`validate/1`) and the same `trace` handling as `handle_term/4`, but the result
arrives at a subscriber as streaming messages instead of a return value (see
`beamtalk_repl_shell:eval_async/4`).
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, handle_async/5, send/3]).

-doc """
`handle_term/4` with its term result encoded to protocol JSON
(`beamtalk_repl_ops:encode/2`). The WebSocket transport streams instead,
through `handle_async/5`.
""".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(<<"eval">>, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(<<"eval">>, Params, Msg, SessionPid), Msg).

-doc """
Term-returning eval handler. Returns `{ok, Value, Output, Warnings}` on success,
`{trace, Steps, Output, Warnings}` in trace mode,
`{script_exit, Code, Output, Warnings}` when the expression called
`Program exit: Code` in this connected session, or
`{error, #beamtalk_error{}}` / `{error, #beamtalk_error{}, Output, Warnings}` on
failure. No JSON in this path — dist-attached clients consume the term directly.
""".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"eval">>, Params, _Msg, SessionPid) ->
    case validate(Params) of
        {error, Err} ->
            {error, Err};
        {ok, Code, true} ->
            case beamtalk_repl_shell:eval_trace(SessionPid, Code) of
                {ok, Steps, Output, Warnings} ->
                    {trace, Steps, Output, Warnings};
                {script_exit, Code2, Output, Warnings} ->
                    %% `Program exit: Code2` inside a traced eval — same
                    %% connected-exit handling as the non-trace branch.
                    {script_exit, Code2, Output, Warnings};
                {error, ErrorReason, Output, Warnings} ->
                    WrappedReason = beamtalk_repl_errors:ensure_structured_error(ErrorReason),
                    {error, WrappedReason, Output, Warnings}
            end;
        {ok, Code, false} ->
            evaluated(beamtalk_repl_shell:eval(SessionPid, Code))
    end.

-doc """
Send the message `Message` to `Receiver` in the session. The result is that of `eval`
(`beamtalk_repl_ops:session_send/3`).
""".
-spec send(pid(), term(), binary()) -> beamtalk_repl_ops:op_result().
send(SessionPid, Receiver, Message) ->
    %% The bytes of the UTF-8 text, as `validate/1` hands them on for `eval`.
    evaluated(beamtalk_repl_shell:send(SessionPid, Receiver, binary_to_list(Message))).

%% BT-4167 Character tagging happens inside `beamtalk_repl_eval:do_eval/3` (shared by this
%% sync path and the streaming `handle_async/5` path), so a result is already tagged here
%% when appropriate. `script_exit`: `Program exit: Code` ended this connected session.
-spec evaluated(Result) -> beamtalk_repl_ops:op_result() when
    Result ::
        {ok, term(), binary(), [binary()]}
        | {error, term(), binary(), [binary()]}
        | {script_exit, non_neg_integer(), binary(), [binary()]}.
evaluated({error, Reason, Output, Warnings}) ->
    {error, beamtalk_repl_errors:ensure_structured_error(Reason), Output, Warnings};
evaluated(Result) ->
    Result.

-doc """
Streaming eval handler: validate `Params` exactly as `handle_term/4` does, then
start the eval on `SessionPid` with `Subscriber` receiving the streamed output
and one terminal message (`beamtalk_repl_shell:eval_async/4`). `trace => true`
runs the eval in trace mode, ending in `{eval_trace_done, Steps, Output,
Warnings}`.

Returns `ok` once the eval has started, or `{error, #beamtalk_error{}}` when
the parameters are invalid or the session process is not running — in which
case nothing is sent to `Subscriber`.
""".
-spec handle_async(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid(), pid()) ->
    ok | {error, #beamtalk_error{}}.
handle_async(<<"eval">>, Params, Msg, SessionPid, Subscriber) ->
    case validate(Params) of
        {error, Err} ->
            {error, Err};
        {ok, Code, Trace} ->
            %% eval_async is a cast: on a dead session it would vanish and the
            %% subscriber would wait forever, so refuse up front.
            case shell_running(SessionPid) of
                true ->
                    beamtalk_repl_shell:eval_async(SessionPid, Code, Subscriber, #{
                        trace => Trace, msg_id => beamtalk_repl_protocol:get_id(Msg)
                    });
                false ->
                    {error,
                        beamtalk_repl_errors:session_down(
                            <<"Reconnect and retry the evaluation.">>
                        )}
            end
    end.

%% `is_process_alive/1` raises `badarg` for a pid on another node, and a
%% dist-attached caller may hold one; such a pid is taken as running (a cast to
%% a dead remote pid is the caller's distribution concern, not a crash here).
-spec shell_running(pid()) -> boolean().
shell_running(SessionPid) when node(SessionPid) =/= node() -> true;
shell_running(SessionPid) -> is_process_alive(SessionPid).

-doc """
The one validation of `eval` params, shared by the sync and streaming paths:
`code` must be a non-empty String; `trace` is on only when it is `true`.
""".
-spec validate(map()) -> {ok, string(), boolean()} | {error, #beamtalk_error{}}.
validate(Params) ->
    Trace = maps:get(<<"trace">>, Params, false) =:= true,
    case maps:get(<<"code">>, Params, <<>>) of
        <<>> ->
            {error, beamtalk_repl_errors:empty_expression(<<"Enter an expression to evaluate.">>)};
        CodeBin when is_binary(CodeBin) ->
            {ok, binary_to_list(CodeBin), Trace};
        _ ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_code, 'REPL', <<"Invalid code type">>, <<"Code must be a string.">>
                )}
    end.
