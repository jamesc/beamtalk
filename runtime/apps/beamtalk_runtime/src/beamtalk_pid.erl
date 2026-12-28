%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_pid).

%%% **DDD Context:** Runtime Context

-moduledoc """
Remote-safe pid liveness (ADR 0126 §7.3, Phase 0).

`erlang:is_process_alive/1` is local-only: it raises `badarg` for a pid on
another node. Every liveness guard in the runtime needs the same
remote-safe answer, and before this module that guard was duplicated —
`beamtalk_announcements:subscriber_alive/1` grew a `node(Pid) =:= node()`
clause for BT-2530, and `beamtalk_actor.erl` carried six raw
`is_process_alive/1` call sites that still crashed on a remote pid. This is
the single leaf module both route through (AGENTS.md "No duplicate
implementations"): `beamtalk_announcements:subscriber_alive/1` delegates
here, and every `is_process_alive/1` guard in `beamtalk_actor.erl` calls
`is_alive/1` instead.
""".

-export([
    is_alive/1,
    isAlive/1,
    mailbox_size/1,
    memory/1,
    stack_trace/1,
    probe_alive/1,
    monitor_established/1,
    monitor_established/2,
    ask_alive/3,
    unexpected_answer_error/4,
    qualify_registered_ref/1
]).

-include("beamtalk.hrl").

%% How long `ask_alive/3` waits for a remote pid's node to answer (BT-5192):
%% the same bound as a remote lookup (ADR 0126 §3).
-define(REMOTE_ALIVE_TIMEOUT, ?BT_REMOTE_CALL_TIMEOUT).

-doc """
Is `Pid` alive?

A local pid delegates to `erlang:is_process_alive/1`. A remote pid answers
`true` optimistically: Erlang has no cheap, race-free way to ask another
node "is this pid alive" without a network round trip, and a caller about
to send to it finds out the real answer for free — a dead remote actor's
cast harmlessly lands in the void, and a partitioned or never-connected
node surfaces as `node_down`/`noconnection` from the send itself (mapped to
a structured error by the call sites that use this guard), not from this
check. This mirrors the fix BT-2530 made for
`beamtalk_announcements:subscriber_alive/1`.

This is the runtime's internal guard, for deciding whether to attempt a send.
The user-facing `isAlive` selector uses `ask_alive/3`, which asks a remote
pid's node instead (BT-5192).
""".
-spec is_alive(pid()) -> boolean().
is_alive(Pid) when is_pid(Pid) ->
    case node(Pid) =:= node() of
        true -> is_process_alive(Pid);
        false -> true
    end.

-doc """
`Pid>>isAlive` (BT-6868), called from the compiled `Pid` class. A local pid is
`erlang:is_process_alive/1` after a guard; a pid of another node answers or
raises as `anActor isAlive` does (`ask_alive/3`).
""".
-spec isAlive(pid()) -> boolean().
isAlive(Pid) when node(Pid) =:= node() ->
    is_process_alive(Pid);
isAlive(Pid) ->
    case ask_alive(Pid, 'Pid', isAlive) of
        {ok, Alive} -> Alive;
        {error, Error} -> beamtalk_error:raise(Error)
    end.

-doc """
The user-facing `isAlive` answer for `Pid` (pids, actors, supervisors; BT-5192,
ADR 0126 §7.3). `Class` and `Selector` label the error.

A local pid is `erlang:is_process_alive/1`. A remote pid's node is asked
(`erlang:is_process_alive/1` over `erpc`), waiting at most
`?REMOTE_ALIVE_TIMEOUT` ms, so a dead remote actor answers `false`. When the
node cannot tell, the failure is classified by `beamtalk_call_failure`, the
classification a failed send uses: an unreachable node is `node_down` and no
answer in time is `timeout`, never "alive" nor "dead" (across a partition the
actor may well be alive). A node at its process limit is a `resource_error`. Any other `erpc` failure, or an answer that is not a
boolean, is a `runtime_error` whose details name the node and what came back.
""".
-spec ask_alive(pid(), atom(), atom()) -> {ok, boolean()} | {error, #beamtalk_error{}}.
ask_alive(Pid, Class, Selector) ->
    case probe_alive(Pid) of
        {ok, Alive} -> {ok, Alive};
        {error, Failure} -> {error, probe_error(Class, Selector, Pid, Failure)}
    end.

-doc "The error for a user when the node of the remote `Pid` could not answer a question about it.".
-spec probe_error(atom(), atom(), pid(), beamtalk_call_failure:erpc_error()) -> #beamtalk_error{}.
probe_error(Class, Selector, _Pid, {node_down, DownNode}) ->
    beamtalk_error:node_down(Class, Selector, DownNode);
probe_error(Class, Selector, _Pid, timeout) ->
    beamtalk_error:timeout(
        Class,
        Selector,
        <<"The actor's node did not answer in time; it may be partitioned or overloaded">>
    );
probe_error(Class, Selector, _Pid, {no_room, FullNode}) ->
    beamtalk_call_failure:no_room_error(Class, Selector, FullNode);
probe_error(Class, Selector, Pid, {other, Reason}) ->
    unexpected_answer_error(Class, Selector, node(Pid), Reason).

-doc """
`Pid>>mailboxSize` (BT-7267): how many messages wait in the mailbox of `Pid`, or
`nil` if it has ended. Another node's pid: see `process_item/3`.
""".
-spec mailbox_size(pid()) -> non_neg_integer() | nil.
mailbox_size(Pid) ->
    process_item(Pid, message_queue_len, mailboxSize).

-doc "`Pid>>memory` (BT-7267): the bytes that `Pid` uses, or `nil` if it has ended.".
-spec memory(pid()) -> non_neg_integer() | nil.
memory(Pid) ->
    process_item(Pid, memory, memory).

-doc """
`Pid>>stackTrace` (BT-7267): where `Pid` is now, as the `StackFrame`s that
`Exception>>stackTrace` would list, or `nil` if it has ended.

A process that asks about itself is in this module at that moment; those frames
are left out, so the first one is the code that asked.
""".
-spec stack_trace(pid()) -> [beamtalk_stack_frame:t()] | nil.
stack_trace(Pid) ->
    case process_item(Pid, current_stacktrace, stackTrace) of
        nil ->
            nil;
        Stack ->
            Asked =
                case Pid =:= self() of
                    true -> lists:dropwhile(fun is_asking_frame/1, Stack);
                    false -> Stack
                end,
            beamtalk_stack_frame:visible_frames(beamtalk_stack_frame:wrap(Asked))
    end.

%% The way from `aPid stackTrace` to `process_item/3`.
-spec is_asking_frame(tuple()) -> boolean().
is_asking_frame({Module, _, _, _}) ->
    lists:member(Module, [?MODULE, beamtalk_process_ops, 'bt@stdlib@pid']).

-doc """
One item of `erlang:process_info/2` for a `Pid` method, or `nil` if the process has
ended. That function is local-only, so the node of a remote pid is asked; a node
that cannot tell raises as `isAlive/1` does.
""".
-spec process_item(pid(), message_queue_len | memory | current_stacktrace, atom()) -> term().
process_item(Pid, Item, _Selector) when node(Pid) =:= node() ->
    item_value(erlang:process_info(Pid, Item));
process_item(Pid, Item, Selector) ->
    IsAnswer = fun
        (undefined) -> true;
        ({Tag, _}) -> Tag =:= Item;
        (_) -> false
    end,
    Asked = beamtalk_call_failure:erpc(
        node(Pid), erlang, process_info, [Pid, Item], ?REMOTE_ALIVE_TIMEOUT, IsAnswer
    ),
    case Asked of
        {ok, Info} -> item_value(Info);
        {error, Failure} -> beamtalk_error:raise(probe_error('Pid', Selector, Pid, Failure))
    end.

-spec item_value(undefined | {atom(), term()}) -> term().
item_value(undefined) -> nil;
item_value({_Item, Value}) -> Value.

-doc """
The raw liveness answer behind `ask_alive/3`, for a caller that builds its own
errors (a supervisor handle reports an unreachable node with its own
`node_down` shape): `{ok, Alive}`, or the `beamtalk_call_failure:erpc/6`
failure. A local pid never fails.
""".
-spec probe_alive(pid()) -> {ok, boolean()} | {error, beamtalk_call_failure:erpc_error()}.
probe_alive(Pid) when node(Pid) =:= node() ->
    {ok, is_process_alive(Pid)};
probe_alive(Pid) ->
    beamtalk_call_failure:erpc(
        node(Pid), erlang, is_process_alive, [Pid], ?REMOTE_ALIVE_TIMEOUT, fun is_boolean/1
    ).

-doc """
`erlang:monitor(process, Pid)` for a caller that promises the real exit reason
from the moment it returns (`monitor`, `onExit:`).

`monitor/2` only sends the request. A third process told afterwards to kill
`Pid` can overtake it, and the `'DOWN'` then says `noproc` (BT-7067). Asking
`Pid` for its `links` makes it handle the monitor first; it does not wait for
`Pid`'s mailbox.

The item matters. The test in `beamtalk_process_ops_tests` still sees `noproc`
with `is_process_alive/1` and with the `status`, `message_queue_len` and
`registered_name` items, and never with `links` or `monitored_by` (OTP 28).
`links` is the cheaper of the two: it does not grow with the number of
watchers.

Local pids only: the BIF has no remote form, and across nodes the monitor
travels the same connection as anything this process sends next.
""".
-spec monitor_established(pid()) -> reference().
monitor_established(Pid) ->
    monitor_established(Pid, []).

-doc """
As monitor_established/1, with the options of `erlang:monitor/3`. `Process` can
be a name on another node.
""".
-spec monitor_established(pid() | {atom(), node()}, [erlang:monitor_option()]) -> reference().
monitor_established(Process, Options) ->
    Ref = erlang:monitor(process, Process, Options),
    _ =
        is_pid(Process) andalso node(Process) =:= node() andalso
            erlang:process_info(Process, links),
    Ref.

-doc "The `runtime_error` for a liveness probe that failed for any reason but an unreachable node or a timeout.".
-spec unexpected_answer_error(atom(), atom(), node(), term()) -> #beamtalk_error{}.
unexpected_answer_error(Class, Selector, Node, Reason) ->
    beamtalk_error:with_details(
        beamtalk_error:new(runtime_error, Class, Selector),
        #{node => Node, reason => Reason}
    ).

-doc """
Node-qualify an actor reference for a cross-node hop (ADR 0126 §3, §5.1).

A local `{registered, Name}` ref (ADR 0079) resolves via `whereis/1` on
every send, so shipping it unqualified to another node would silently
re-resolve it against *that* node's registry instead of the sender's. This
stamps it with the sender's own node so it keeps resolving against its
origin. A ref already node-qualified (relayed from elsewhere), a
cluster-unique `{global, Name}` ref (ADR 0126 §4 — already node-independent
by construction, `global:whereis_name/1` resolves it the same way from
every connected node, so there is no "origin" to stamp), and an ordinary
pid (already node-qualified natively by BEAM) all pass through unchanged.

The single leaf both cross-node actor-ref paths route through (AGENTS.md
"No duplicate implementations"): `beamtalk_wire`'s generic term walk
(`encode_beamtalk_object/1`, for an actor ref the walk meets directly) and
`beamtalk_shape_migration`'s `sendable_ref`-tier field packing (for an
Actor-typed field inside a `Value` instance) both call this instead of
each carrying their own copy of the rewrite.
""".
-spec qualify_registered_ref(
    pid() | {registered, atom()} | {registered, atom(), node()} | {global, atom()}
) ->
    pid() | {registered, atom(), node()} | {global, atom()}.
qualify_registered_ref({registered, Name}) when is_atom(Name) ->
    {registered, Name, node()};
qualify_registered_ref(Pid) ->
    Pid.
