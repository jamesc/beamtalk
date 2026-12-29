%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Runtime Context

-module(beamtalk_call_failure).
-moduledoc """
The one classifier for "a call to another process failed" (BT-4676).

`classify/2` recognises the exit/error shapes an OTP `gen_server:call` (or an
`erpc` call) can fail with and answers one of:

- `dead` — the process does not exist (`noproc`).
- `{unreachable, Why}` — its node could not be reached (`nodedown`,
  `noconnection`, or an `erpc` equivalent). `Why` is `nodedown | noconnection`.
- `timeout` — the call ran out of time.
- `other` — anything else.

**Explicit policy for `shutdown` / `killed` / `normal`.** A callee that exits
*during* a call (`{shutdown, _}`, `{killed, _}`, `{normal, _}`, a custom stop
reason) classifies as `other`: whether that means "the callee is gone" depends
on who the callee is. Each caller maps `other` to its own error:

- An actor send (`beamtalk_actor:sync_call/5`) has only the actor to talk to,
  so any `exit:{_, _}` from the call means the actor is unavailable and
  becomes `actor_dead`.
- A supervisor call (`beamtalk_supervisor:with_live_supervisor/3`) maps such
  an exit to `stale_handle` only when the failed call names the supervisor
  itself; one from a call to another process is re-raised unchanged.
""".

-include("beamtalk.hrl").

-export([
    classify/2, callee_ended/1, unreachable_node/2, erpc/5, erpc/6, tolerate_gone/2, tolerate_gone/3
]).
-export([when_room/2, no_room/1, no_room_error/3]).
-export([remote_call_timeout/0, without_arguments/1, callee_reason/1]).

%% The pause between two calls to a peer that is at its process limit.
-define(ROOM_POLL_MS, 100).

%% Stands in for the request in a failed call's exit reason.
-define(REQUEST_REMOVED, '...').

-export_type([classification/0, erpc_error/0, gone_opts/0]).

-type classification() ::
    dead | {unreachable, nodedown | noconnection} | timeout | other.

-doc "Classify an exception `Class:Reason` raised by a call to another process.".
-spec classify(error | exit | throw, term()) -> classification().
classify(exit, noproc) -> dead;
classify(exit, {noproc, _}) -> dead;
classify(exit, {{nodedown, _Node}, _}) -> {unreachable, nodedown};
classify(exit, {nodedown, _Node}) -> {unreachable, nodedown};
classify(exit, noconnection) -> {unreachable, noconnection};
classify(exit, {noconnection, _}) -> {unreachable, noconnection};
classify(exit, timeout) -> timeout;
classify(exit, {timeout, _}) -> timeout;
classify(error, {erpc, noconnection}) -> {unreachable, noconnection};
classify(error, {erpc, timeout}) -> timeout;
classify(_Class, _Reason) -> other.

-doc """
Whether a call's exit `Reason` says that the callee is gone and did not crash
during the call: it was gone before (whatever ended it), or it stopped cleanly
before it had answered.
""".
-spec callee_ended(term()) -> boolean().
callee_ended({normal, _}) -> true;
callee_ended({shutdown, _}) -> true;
callee_ended({{shutdown, _}, _}) -> true;
callee_ended(Reason) -> classify(exit, Reason) =:= dead.

-doc """
The node a `{unreachable, _}` failure names (`{{nodedown, Node}, _}` /
`{nodedown, Node}`), or `Default` when the reason carries none.
""".
-spec unreachable_node(term(), node()) -> node().
unreachable_node({{nodedown, Node}, _}, _Default) when is_atom(Node) -> Node;
unreachable_node({nodedown, Node}, _Default) when is_atom(Node) -> Node;
unreachable_node(_Reason, Default) -> Default.

-doc """
The exit reason of a failed `gen_server:call`, without the arguments of the
request (BT-6770).

OTP puts the whole request in the reason: `{Why, {gen_server, call, [Dest,
Request | _]}}`. Whoever shows that reason (a telemetry handler, a trace, a
crash report) would show the arguments, and the caller cannot tell which
are secret: the actor's `class secretSelectors` belongs to a class it may not
know (a dead or remote actor). So the request becomes `'...'` for every send;
the selector is known at the call site. The rest of the shape is kept, so
`classify/2` and `unreachable_node/2` read the result as they read the original.

`Why` is cleaned too: it is itself such a reason when the callee died of a
failed call of its own, and `{Error, Stacktrace}` when it crashed, where a
`function_clause` frame holds the arguments of the failing function. Any
non-empty list in that second place is taken for a stacktrace. Other values in
the callee's own reason stay, so `{badmatch, Value}` still shows `Value`. A
reason that is not a failed `gen_server:call`'s is left as it is.
""".
-spec without_arguments(term()) -> term().
without_arguments({Why, {gen_server, call, [Dest, _Request | Timeout]}}) ->
    {callee_reason(Why), {gen_server, call, [Dest, ?REQUEST_REMOVED | Timeout]}};
without_arguments(Reason) ->
    Reason.

-doc "The callee's own exit reason, cleaned as `without_arguments/1` cleans it.".
-spec callee_reason(term()) -> term().
callee_reason({Why, Stacktrace}) when length(Stacktrace) > 0 ->
    {callee_reason(Why), beamtalk_exception_handler:capture_stacktrace(Stacktrace)};
callee_reason(Why) ->
    without_arguments(Why).

-type erpc_error() :: {node_down, node()} | timeout | {no_room, node()} | {other, term()}.

-doc """
The timeout (ms) of a bounded call to a peer node (`?BT_REMOTE_CALL_TIMEOUT`):
5000 unless the `beamtalk_runtime` application variable `remote_call_timeout_ms`
says otherwise. A test of a timeout path sets it to a few hundred milliseconds
rather than waiting out the default (BT-6081).
""".
-spec remote_call_timeout() -> pos_integer().
remote_call_timeout() ->
    application:get_env(beamtalk_runtime, remote_call_timeout_ms, ?BT_REMOTE_CALL_TIMEOUT_DEFAULT).

-doc """
`erpc:call/5` with its failure modes folded into one tagged result, so the
remote-call sites supply only their own error builder.

- `{ok, Value}` — the remote call returned `Value`.
- `{error, {node_down, Node}}` — `{erpc, noconnection}`.
- `{error, timeout}` — `{erpc, timeout}`.
- `{error, {no_room, Node}}` — `Node` is at its process limit (BT-6969): it refused the
  call (`{erpc, system_limit}`), or the called function failed for want of a process.
  `no_room_error/3` is the error for a user.
- `{error, {other, Reason}}` — every other `erpc` failure: `{erpc, R}` becomes
  `{other, {erpc, R}}`; a remote error or exit (`{exception, R, _}` /
  `exit:{exception, R}`) becomes `{other, R}`, and an exit signal that killed
  the remote process running the call (`exit:{signal, R}`) becomes
  `{other, {signal, R}}`.

A remote `throw` is not caught: it propagates, as it did from the inlined
`try`/`catch` blocks this replaces. The caller handles `{ok, Value}` *outside*
this call, so an exception raised while using the value is never mistaken for
a remote failure.
""".
-spec erpc(node(), module(), atom(), [term()], timeout()) ->
    {ok, term()} | {error, erpc_error()}.
erpc(Node, M, F, A, Timeout) ->
    try erpc:call(Node, M, F, A, Timeout) of
        Value -> {ok, Value}
    catch
        error:{erpc, system_limit} ->
            {error, {no_room, Node}};
        error:{exception, system_limit, _Stack} ->
            {error, {no_room, Node}};
        error:{erpc, _} = Erpc ->
            case classify(error, Erpc) of
                {unreachable, noconnection} -> {error, {node_down, Node}};
                timeout -> {error, timeout};
                _ -> {error, {other, Erpc}}
            end;
        error:{exception, Reason, _Stack} ->
            {error, {other, Reason}};
        exit:{exception, system_limit} ->
            {error, {no_room, Node}};
        exit:{exception, Reason} ->
            {error, {other, Reason}};
        exit:{signal, Reason} ->
            %% BT-5192: the remote process running the call was killed by an
            %% exit signal before it answered.
            {error, {other, {signal, Reason}}}
    end.

-doc """
`erpc/5`, plus the target's answer contract (BT-5192): an answer for which
`IsValid` is false becomes `{error, {other, {unexpected_result, Value}}}`, so a
call site's `{ok, _}` clauses never meet an answer outside the contract and
its `{other, _}` error builder reports one. A remote-call site whose target
has a fixed answer shape uses this rather than an `{ok, Other}` arm of its
own; `erpc/5` stays for targets whose answer is passed on as it is (remote
introspection) or matched with a catch-all.
""".
-spec erpc(node(), module(), atom(), [term()], timeout(), fun((term()) -> boolean())) ->
    {ok, term()} | {error, erpc_error()}.
erpc(Node, M, F, A, Timeout, IsValid) ->
    case erpc(Node, M, F, A, Timeout) of
        {ok, Value} = Ok ->
            case IsValid(Value) of
                true -> Ok;
                false -> {error, {other, {unexpected_result, Value}}}
            end;
        {error, _} = Error ->
            Error
    end.

-doc """
Make `Call`, an `erpc` to the connected peer `Node`, until the peer has room for the
process that runs it (BT-6962). A peer at its process limit refuses a call at once, and
that can pass within milliseconds. So it is treated as a peer that is slow to answer: it
is asked again, every `?ROOM_POLL_MS`, for as long as one call may take
(`remote_call_timeout/0`). Any other answer is final, as is the refusal of a peer that
stays full or that is no longer connected.

It blocks the calling process: for a check that runs in a process of its own.
""".
-spec when_room(node(), fun(() -> {ok, T} | {error, E})) -> {ok, T} | {error, E}.
when_room(Node, Call) ->
    when_room(Node, Call, erlang:monotonic_time(millisecond) + remote_call_timeout()).

when_room(Node, Call, Deadline) ->
    Answer = Call(),
    case Answer of
        {error, Error} ->
            Again =
                no_room(Error) andalso
                    erlang:monotonic_time(millisecond) + ?ROOM_POLL_MS < Deadline,
            case Again of
                true ->
                    timer:sleep(?ROOM_POLL_MS),
                    %% `erpc` would connect again to a peer that has gone.
                    case lists:member(Node, [node() | nodes(connected)]) of
                        true -> when_room(Node, Call, Deadline);
                        false -> Answer
                    end;
                false ->
                    Answer
            end;
        _ ->
            Answer
    end.

-doc """
Whether a failed remote call says that the peer had no room for a process: an
`erpc_error()`, or the `#beamtalk_error{}` made of one. It can pass, unlike `undef`.
""".
-spec no_room(term()) -> boolean().
no_room({no_room, _Node}) -> true;
no_room(#beamtalk_error{kind = resource_error, details = #{reason := system_limit}}) -> true;
no_room(_) -> false.

-doc "The error for a request that `Node`, a peer at its process limit, had no room for.".
-spec no_room_error(atom(), atom(), node()) -> #beamtalk_error{}.
no_room_error(Class, Selector, Node) ->
    Error = beamtalk_error:with_message(
        beamtalk_late_spawn:no_room_error(Class, Selector),
        <<"the peer node is at its process limit">>
    ),
    beamtalk_error:with_details(Error, #{node => Node, reason => system_limit}).

-type gone_opts() :: #{
    stopping => boolean(),
    timeout => boolean()
}.

-doc "`tolerate_gone/3` with the default policy: only a dead or unreachable callee.".
-spec tolerate_gone(fun(() -> T), D) -> T | D when T :: term(), D :: term().
tolerate_gone(Fun, Default) ->
    tolerate_gone(Fun, Default, #{}).

-doc """
Run `Fun` (a call to another process); if the callee is gone, return `Default`.

The base policy is `classify/2`: `exit` reasons classified `dead` (`noproc`)
or `{unreachable, _}` (`nodedown`, `noconnection`) are tolerated. Everything
else propagates, including every `error:` and `throw:`.

**Contract:** `Fun` must be a call into another process (e.g. `gen_server:call/2,3`,
`gen_server:stop/3`, or a module API that wraps one), never code that runs a
Beamtalk block.

Options keep deliberate differences explicit:

- `stopping => true` also tolerates the callee exiting normally or shutting
  down during the call (`normal`, `shutdown`, `{normal, _}`, `{shutdown, _}`,
  `{{normal, _}, _}`, `{{shutdown, _}, _}`).
- `timeout => true` also tolerates the call timing out (`classify/2` →
  `timeout`).
""".
-spec tolerate_gone(fun(() -> T), D, gone_opts()) -> T | D when T :: term(), D :: term().
tolerate_gone(Fun, Default, Opts) ->
    try
        Fun()
    catch
        exit:Reason:Stack ->
            case is_gone(Reason, Opts) of
                true -> Default;
                false -> erlang:raise(exit, Reason, Stack)
            end
    end.

-spec is_gone(term(), gone_opts()) -> boolean().
is_gone(Reason, Opts) ->
    case classify(exit, Reason) of
        dead -> true;
        {unreachable, _} -> true;
        timeout -> maps:get(timeout, Opts, false);
        other -> maps:get(stopping, Opts, false) andalso is_stopping(Reason)
    end.

-spec is_stopping(term()) -> boolean().
is_stopping(normal) -> true;
is_stopping(shutdown) -> true;
is_stopping({normal, _}) -> true;
is_stopping({shutdown, _}) -> true;
is_stopping({{normal, _}, _}) -> true;
is_stopping({{shutdown, _}, _}) -> true;
is_stopping(_) -> false.
