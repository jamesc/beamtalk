%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_remote).

%%% **DDD Context:** Actor System Context

-moduledoc """
Remote actor spawn and lookup (ADR 0126 §3, Phase 2, BT-3599).

Split out of `beamtalk_actor` (BT-4701). Backs `spawnOn:`, `spawnAs:on:`,
`spawnWith:on:`, `spawnWith:as:on:`, `named:on:` and `allRegisteredOn:`.
Every entry point is a pair: an origin-side function (`remote_*`) that applies
`beamtalk_node:connect_policy/2`, makes the `erpc:call/5` and maps `erpc` /
connection failures to `#beamtalk_error{}`; and, for spawn/lookup, a
`*_target` function that runs ON the target node.

## Wire compatibility

The `*_target` functions are `erpc` targets, so their module name is part of
the wire contract between nodes. `beamtalk_actor` keeps one-line delegates
for `remote_spawn_target/2,3,4`, `remote_spawn_with_target/3,4,5` and
`remote_named_target/2` (BT-5861 added the trailing author argument, BT-7442
after it the processes that wait for the start; the old arities spawn without
them, so an older origin can still drive this node), and every `erpc:call/5` made from this module names
`beamtalk_actor` (`?BT_ACTOR_WIRE_MODULE`), so a node running this release
can drive a peer that predates the split and vice versa. The delegates stay
for at least one release. A new origin retries at the next older arity only when a peer
answers `undef` for the newer one and a probe confirms the peer does not export it (an `undef`
raised inside a peer that has it is not retried; remote spawn is not idempotent).
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    node_arg_to_atom/1,
    remote_all_registered/1,
    remote_named/3,
    remote_named_target/2,
    remote_spawn/4,
    remote_spawn_target/2,
    remote_spawn_target/3,
    remote_spawn_target/4,
    remote_spawn_with/5,
    remote_spawn_with_target/3,
    remote_spawn_with_target/4,
    remote_spawn_with_target/5,
    remote_failure_error/4,
    remote_timeout_error_record/3
]).

-doc """
Origin-side entry point for `spawnOn:`/`spawnAs:on:` (ADR 0126 §3).

`ClassName` is resolved **on the target node** by `remote_spawn_target/3` —
the caller's own compiled module is never shipped (ADR 0126 §3
"Implementation shape"), only the class name, so a class loaded under a
different module name (or a different version) on the target node still
resolves there. `NameOrUndefined` is `undefined` for an anonymous `spawnOn:`
or the requested name (already reserved-name-checked, on the target node,
by `'spawnAs'/3`) for `spawnAs:on:`.

**Not idempotent.** A `timeout` here does not mean the spawn failed — the
`erpc` call may have completed on the target node after the local timeout
fired. Retrying an anonymous `spawnOn:` risks a duplicate actor; a named
`spawnAs:on:` retried after `name_registered` can be resolved with
`named:on:` instead of retried blindly (ADR 0126 §3).
""".
-spec remote_spawn(node(), atom(), atom() | undefined, atom()) ->
    {ok, pid()} | {error, #beamtalk_error{}}.
remote_spawn(Node, ClassName, NameOrUndefined, Selector) ->
    remote_spawn_erpc(
        Node, ClassName, NameOrUndefined, Selector, remote_spawn_target, fun() -> {ok, []} end
    ).

-doc """
Runs ON the target node, in the `erpc` worker process `remote_spawn/4`'s
call spawns there (ADR 0126 §3).

Resolves `ClassName` to its module via `class_mod_for/1` — the *target*
node's own class metadata, matching "the class is resolved by name on the
target node" — answering `class_not_found` (an existing kind, now reachable
remotely) when it is not loaded there, exactly as the local instantiation
path already does before ever reaching a spawn primitive.

An anonymous spawn (`NameOrUndefined =:= undefined`) delegates to
`safe_spawn/2`, which (outside a supervisor context, never the case for an
`erpc` worker) answers an unlinked actor, so no unlink-after-start dance is
needed there; a `native:` class's backing module is started the way its local
`spawn` starts it (BT-6753). A named spawn delegates to the
public `'spawnAs'/3` wrapper (reserved-name check + `safe_spawn_named/5`,
BT-3579's Phase 0.5 correction to this ADR — `safe_spawn_named/5` itself is
not `-export`ed) and **unlinks immediately** after a successful start: the
calling `erpc` worker process exits with a non-`normal` reason once this
function returns, and a still-linked actor would die right along with it
(mirrors `beamtalk_class_instantiation:do_class_self_named_spawn/6`'s own
unlink for the local class-method `self spawnAs:` path).
""".
-spec remote_spawn_target(atom(), atom() | undefined) ->
    {ok, pid()} | {error, term()}.
remote_spawn_target(ClassName, NameOrUndefined) ->
    remote_spawn_target(ClassName, NameOrUndefined, undefined).

-spec remote_spawn_target(atom(), atom() | undefined, term()) ->
    {ok, pid()} | {error, term()}.
remote_spawn_target(ClassName, NameOrUndefined, Author) ->
    remote_spawn_target(ClassName, NameOrUndefined, Author, []).

-spec remote_spawn_target(atom(), atom() | undefined, term(), [pid()]) ->
    {ok, pid()} | {error, term()}.
remote_spawn_target(ClassName, NameOrUndefined, Author, Waiting) ->
    for_origin(Author, Waiting, fun() -> do_remote_spawn_target(ClassName, NameOrUndefined) end).

do_remote_spawn_target(ClassName, NameOrUndefined) ->
    case beamtalk_actor_ffi:class_mod_for(ClassName) of
        not_found ->
            {error, beamtalk_error:new(class_not_found, ClassName)};
        {ok, Module} ->
            case NameOrUndefined of
                undefined ->
                    beamtalk_error:tag_start_failure(beamtalk_actor:safe_spawn(Module, #{}));
                Name when is_atom(Name) ->
                    %% BT-3992: unlinked inside the start.
                    beamtalk_actor_registry:spawn_named_unlinked(Name, Module, #{})
            end
    end.

-doc """
Origin-side entry point for `spawnWith:on:`/`spawnWith:as:on:` (ADR 0126
§5.1, Phase 3b, BT-3601) — `remote_spawn/4`'s sibling for the Value-carrying
spawn selectors deferred at Phase 2 (BT-3599) until the wire encoder landed.

`InitArgs` is wire-encoded before the `erpc` call — a remote spawn never
ships raw, unversioned args, exactly like every other cross-node send
(§5.1). An encode failure (e.g. `initArgs` holds a node-scoped `Ets`) is a
request-direction failure: it never reaches the network, and is returned
here in the caller, matching `wire_sync_call/5`'s send-side behaviour for
ordinary sends. Otherwise shares `remote_spawn/4`'s connect-policy check and
`erpc`/connection failure mapping verbatim, via `remote_spawn_erpc/6`.
""".
-spec remote_spawn_with(node(), atom(), atom() | undefined, term(), atom()) ->
    {ok, pid()} | {error, #beamtalk_error{}}.
remote_spawn_with(Node, ClassName, NameOrUndefined, InitArgs, Selector) ->
    remote_spawn_erpc(
        Node,
        ClassName,
        NameOrUndefined,
        Selector,
        remote_spawn_with_target,
        fun() ->
            case beamtalk_wire:encode(InitArgs) of
                {ok, WireInitArgs} -> {ok, [WireInitArgs]};
                {error, #beamtalk_error{}} = EncErr -> EncErr
            end
        end
    ).

-doc """
Runs ON the target node, in the `erpc` worker process `remote_spawn_with/5`'s
call spawns there (ADR 0126 §5.1) — decodes `WireInitArgs` (this node's own
class registry resolves any Value envelope or class ref it carries), then
otherwise mirrors `remote_spawn_target/3` exactly, including the named-spawn
unlink.
""".
-spec remote_spawn_with_target(atom(), atom() | undefined, term()) ->
    {ok, pid()} | {error, term()}.
remote_spawn_with_target(ClassName, NameOrUndefined, WireInitArgs) ->
    remote_spawn_with_target(ClassName, NameOrUndefined, WireInitArgs, undefined).

-spec remote_spawn_with_target(atom(), atom() | undefined, term(), term()) ->
    {ok, pid()} | {error, term()}.
remote_spawn_with_target(ClassName, NameOrUndefined, WireInitArgs, Author) ->
    remote_spawn_with_target(ClassName, NameOrUndefined, WireInitArgs, Author, []).

-spec remote_spawn_with_target(atom(), atom() | undefined, term(), term(), [pid()]) ->
    {ok, pid()} | {error, term()}.
remote_spawn_with_target(ClassName, NameOrUndefined, WireInitArgs, Author, Waiting) ->
    for_origin(Author, Waiting, fun() ->
        do_remote_spawn_with_target(ClassName, NameOrUndefined, WireInitArgs)
    end).

%% BT-5861: hold the origin's session author (bounded by
%% `set_propagated_author/1`) for the spawn's `initialize`. BT-5863: afterwards
%% restore whatever author the caller held before (a throwaway erpc worker held
%% none), so a caller's own propagated author survives the scoped set.
%% BT-7442: `Waiting` are the processes on the origin that wait for the start.
for_origin(Author, Waiting, Fun) ->
    Prior = beamtalk_refactor_support:propagated_author(),
    ok = beamtalk_refactor_support:set_propagated_author(Author),
    try
        beamtalk_start_waiters:while_waited_for(Waiting, Fun)
    after
        ok = beamtalk_refactor_support:set_propagated_author(Prior)
    end.

do_remote_spawn_with_target(ClassName, NameOrUndefined, WireInitArgs) ->
    case beamtalk_wire:decode(WireInitArgs) of
        {ok, InitArgs} ->
            case beamtalk_actor_ffi:class_mod_for(ClassName) of
                not_found ->
                    {error, beamtalk_error:new(class_not_found, ClassName)};
                {ok, Module} ->
                    case NameOrUndefined of
                        undefined ->
                            beamtalk_error:tag_start_failure(
                                beamtalk_actor:safe_spawn(Module, InitArgs)
                            );
                        Name when is_atom(Name) ->
                            %% BT-3992: unlinked inside the start.
                            beamtalk_actor_registry:spawn_named_unlinked(Name, Module, InitArgs)
                    end
            end;
        {error, #beamtalk_error{}} = Err ->
            Err
    end.

-doc """
Shared connect-policy-check + `erpc:call/5` + catch-mapping for
`remote_spawn/4` and `remote_spawn_with/5` (AGENTS.md "No duplicate
implementations") — the two differ only in which target function `erpc`
invokes on the remote node and what, if anything, is computed (and may
itself fail, e.g. `remote_spawn_with/5`'s wire-encode) as that target
function's extra arguments beyond `[ClassName, NameOrUndefined]`.

`BuildExtraArgs` is invoked only after `connect_policy/2` allows the
connection — never before, matching both callers' original ordering (a
refused connection is reported without ever running `remote_spawn_with/5`'s
wire-encode) — and its own `{error, #beamtalk_error{}}` is `class`/`selector`
tagged exactly like a `connect_policy/2` refusal or an `erpc` failure below.
""".
-spec remote_spawn_erpc(
    node(),
    atom(),
    atom() | undefined,
    atom(),
    atom(),
    fun(() -> {ok, [term()]} | {error, #beamtalk_error{}})
) -> {ok, pid()} | {error, #beamtalk_error{}}.
remote_spawn_erpc(Node, ClassName, NameOrUndefined, Selector, TargetFun, BuildExtraArgs) ->
    case beamtalk_node:connect_policy(Node, beamtalk_node:tls_distribution()) of
        {error, #beamtalk_error{} = Refused} ->
            {error, Refused#beamtalk_error{class = ClassName, selector = Selector}};
        ok ->
            case BuildExtraArgs() of
                {ok, ExtraArgs} ->
                    remote_spawn_erpc_call(
                        Node, ClassName, NameOrUndefined, Selector, TargetFun, ExtraArgs
                    );
                {error, #beamtalk_error{} = Err} ->
                    {error, Err#beamtalk_error{class = ClassName, selector = Selector}}
            end
    end.

%% BT-5192: the answer contracts of the spawn and `named:on:` erpc targets
%% (`beamtalk_call_failure:erpc/6`).
-spec is_spawn_answer(term()) -> boolean().
is_spawn_answer({ok, Pid}) -> is_pid(Pid);
is_spawn_answer({error, _}) -> true;
is_spawn_answer(_) -> false.

-spec is_named_answer(term()) -> boolean().
is_named_answer({ok, #beamtalk_object{}}) -> true;
is_named_answer({error, #beamtalk_error{}}) -> true;
is_named_answer(_) -> false.

-spec remote_spawn_erpc_call(
    node(), atom(), atom() | undefined, atom(), atom(), [term()]
) -> {ok, pid()} | {error, #beamtalk_error{}}.
remote_spawn_erpc_call(Node, ClassName, NameOrUndefined, Selector, TargetFun, ExtraArgs) ->
    Base = [ClassName, NameOrUndefined | ExtraArgs],
    WithAuthor = Base ++ [beamtalk_refactor_support:session_author()],
    WithWaiting = WithAuthor ++ [beamtalk_actor_send:waiting_chain()],
    Result = erpc_spawn_newest(Node, TargetFun, [WithWaiting, WithAuthor, Base]),
    case Result of
        {ok, {ok, Pid}} ->
            {ok, Pid};
        {ok, {error, #beamtalk_error{} = Err}} ->
            {error, Err#beamtalk_error{class = ClassName, selector = Selector}};
        {ok, {error, Reason}} ->
            {error, beamtalk_actor_ffi:generic_spawn_error(ClassName, Selector, Reason)};
        {error, {node_down, _}} ->
            {error, beamtalk_actor_send:node_down_error_record(Node, Selector)};
        {error, timeout} ->
            {error, remote_timeout_error_record(ClassName, Selector, false)};
        {error, {no_room, _}} ->
            %% As for a spawn on a full node without `on:`.
            {error, beamtalk_actor_ffi:generic_spawn_error(ClassName, Selector, system_limit)};
        {error, {other, Reason}} ->
            {error, beamtalk_actor_ffi:generic_spawn_error(ClassName, Selector, Reason)}
    end.

-doc """
Origin-side entry point for `named:on:` (ADR 0126 §3).

Runs the actual lookup (`named_lookup/3`) on the target node via `erpc` —
the `'$beamtalk_actor'` class-marker read it needs is local-only
(`process_info/2`) — then node-qualifies the returned proxy's identity slot
to `{registered, Name, Node}` (`qualify_registered_ref/2`) so it keeps
resolving against `Node`, its origin, rather than whichever node next reads
it (ADR 0126 §3 "Registered refs are node-qualified on the wire").
""".
-spec remote_named(node(), atom(), atom()) ->
    {ok, #beamtalk_object{}} | {error, #beamtalk_error{}}.
remote_named(Node, ReceiverClass, Name) ->
    Selector = 'named:on:',
    case beamtalk_node:connect_policy(Node, beamtalk_node:tls_distribution()) of
        {error, #beamtalk_error{} = Refused} ->
            {error, Refused#beamtalk_error{class = ReceiverClass, selector = Selector}};
        ok ->
            case
                beamtalk_call_failure:erpc(
                    Node,
                    ?BT_ACTOR_WIRE_MODULE,
                    remote_named_target,
                    [ReceiverClass, Name],
                    ?BT_REMOTE_CALL_TIMEOUT,
                    fun is_named_answer/1
                )
            of
                {ok, {ok, Obj}} ->
                    {ok, qualify_registered_ref(Obj, Node)};
                {ok, {error, #beamtalk_error{}} = Err} ->
                    Err;
                {error, Failure} ->
                    {error, remote_failure_error(Failure, Node, ReceiverClass, Selector)}
            end
    end.

-doc """
Runs ON the target node via `erpc` (`named:on:`, ADR 0126 §3) — thin wrapper
around `named_lookup/3` (shared with the local `named/2`) so the class check
(`'$beamtalk_actor'` marker via `process_info/2`) runs where the actor
actually lives.
""".
-spec remote_named_target(atom(), atom()) ->
    {ok, #beamtalk_object{}} | {error, #beamtalk_error{}}.
remote_named_target(ReceiverClass, Name) ->
    beamtalk_actor_ffi:named_lookup(ReceiverClass, Name, 'named:on:').

-doc """
Origin-side entry point for `allRegisteredOn:` (ADR 0126 §3).

Reuses the public `allRegistered/1` FFI shim as the `erpc` target directly
(its `Self` argument is already ignored — `allRegistered(_Self) -> ...` —
so any placeholder value works), then node-qualifies every returned proxy
the same way `remote_named/3` does, for the same reason.
""".
-spec remote_all_registered(node()) -> {ok, [#beamtalk_object{}]} | {error, #beamtalk_error{}}.
remote_all_registered(Node) ->
    Selector = 'allRegisteredOn:',
    case beamtalk_node:connect_policy(Node, beamtalk_node:tls_distribution()) of
        {error, #beamtalk_error{} = Refused} ->
            {error, Refused#beamtalk_error{class = 'Actor', selector = Selector}};
        ok ->
            case
                beamtalk_call_failure:erpc(
                    Node,
                    ?BT_ACTOR_WIRE_MODULE,
                    allRegistered,
                    [undefined],
                    ?BT_REMOTE_CALL_TIMEOUT,
                    fun is_list/1
                )
            of
                {ok, List} when is_list(List) ->
                    {ok, [qualify_registered_ref(Obj, Node) || Obj <- List]};
                {error, Failure} ->
                    {error, remote_failure_error(Failure, Node, 'Actor', Selector)}
            end
    end.

-doc """
The `#beamtalk_error{}` for a failed `beamtalk_call_failure:erpc/5` call made by
`Selector` against `Class` on `Node`: node-down, timeout, no room for a
process, or the generic remote error. The origin-side lookups share it: the two here and the `erlang:whereis/1`
behind a `{registered, Name, Node}` ref (`beamtalk_actor_send`, BT-5729);
`remote_spawn_erpc_call/6` builds spawn-specific errors for the generic case
instead.
""".
-spec remote_failure_error(
    beamtalk_call_failure:erpc_error(), node(), atom(), atom()
) -> #beamtalk_error{}.
remote_failure_error({node_down, _}, Node, _Class, Selector) ->
    beamtalk_actor_send:node_down_error_record(Node, Selector);
remote_failure_error(timeout, _Node, Class, Selector) ->
    remote_timeout_error_record(Class, Selector, true);
remote_failure_error({no_room, _}, Node, Class, Selector) ->
    beamtalk_call_failure:no_room_error(Class, Selector, Node);
remote_failure_error({other, Reason}, _Node, Class, Selector) ->
    beamtalk_actor_ffi:generic_remote_error(Class, Selector, Reason).

-doc """
Node-qualify a `#beamtalk_object{}` proxy returned by a remote lookup
(`remote_named/3`, `remote_all_registered/1`): rewrites a local
`{registered, Name}` identity slot to `{registered, Name, Node}` so it keeps
resolving against `Node` — its origin — wherever it is read next (ADR 0126
§3). A pid identity (never produced by `named/2`/`allRegistered/1` today,
but harmless if it ever were) passes through unchanged — a pid already
carries its node.
""".
-spec qualify_registered_ref(#beamtalk_object{}, node()) -> #beamtalk_object{}.
qualify_registered_ref(#beamtalk_object{pid = {registered, Name}} = Obj, Node) when is_atom(Name) ->
    Obj#beamtalk_object{pid = {registered, Name, Node}};
qualify_registered_ref(Obj, _Node) ->
    Obj.

-doc """
Construct a structured `timeout` error for a remote spawn/lookup/list/
unregister op (ADR 0126 §3). `Idempotent` picks the hint: `spawnOn:`/
`spawnAs:on:` are genuinely non-idempotent (a timeout may mean the far side
already spawned), while `named:on:`/`allRegisteredOn:` (read-only lookups)
and `unregister` (already idempotent locally) are always safe to retry —
the generic "not guaranteed to be safe" wording would be actively
misleading for those.
""".
-spec remote_timeout_error_record(atom(), atom(), boolean()) -> #beamtalk_error{}.
remote_timeout_error_record(ClassName, Selector, false) ->
    beamtalk_error:timeout(
        ClassName,
        Selector,
        <<
            "Remote operation did not complete within the timeout; the target node may or "
            "may not have applied it; a retry is not guaranteed to be safe (see the ADR "
            "0126 idempotency note)"
        >>
    );
remote_timeout_error_record(ClassName, Selector, true) ->
    beamtalk_error:timeout(
        ClassName,
        Selector,
        <<"Remote operation did not complete within the timeout; safe to retry">>
    ).

-doc "Resolve a `node :: Node` FFI argument to its underlying node atom.".
-spec node_arg_to_atom(term()) -> {ok, node()} | {error, #beamtalk_error{}}.
node_arg_to_atom(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}) when is_atom(Name) ->
    {ok, Name};
node_arg_to_atom(Other) ->
    {error,
        beamtalk_error:with_hint(
            beamtalk_error:new(type_error, 'Actor'),
            beamtalk_error:format_text("Expected a Node value, got ~tp", [
                Other
            ])
        )}.

%% Whether the peer exports `?BT_ACTOR_WIRE_MODULE:TargetFun/Arity` (BT-5863).
%% The module is already loaded there: the `undef` we are probing for came from
%% calling it, which autoloads it.
-spec peer_exports_target(node(), atom(), non_neg_integer()) ->
    {ok, boolean()} | {error, term()}.
peer_exports_target(Node, TargetFun, Arity) ->
    beamtalk_call_failure:erpc(
        Node,
        erlang,
        function_exported,
        [?BT_ACTOR_WIRE_MODULE, TargetFun, Arity],
        ?BT_REMOTE_CALL_TIMEOUT
    ).

%% Spawn with the first of these argument lists that the peer has a function for, newest
%% first. A peer that predates an argument answers `undef`; losing the author (BT-5861)
%% or the processes that wait (BT-7442) is acceptable, losing the spawn is not. The next
%% list is tried only when the peer lacks the function itself, never for an `undef`
%% raised inside it: remote spawn is not idempotent (BT-5863).
-spec erpc_spawn_newest(node(), atom(), [[term()], ...]) -> term().
erpc_spawn_newest(Node, TargetFun, [Oldest]) ->
    erpc_spawn(Node, TargetFun, Oldest);
erpc_spawn_newest(Node, TargetFun, [Args | Older]) ->
    case erpc_spawn(Node, TargetFun, Args) of
        {error, {other, undef}} = Undef ->
            case peer_exports_target(Node, TargetFun, length(Args)) of
                {ok, false} -> erpc_spawn_newest(Node, TargetFun, Older);
                {ok, true} -> Undef;
                %% Probe could not reach the peer: report that, not `undef`.
                {error, {node_down, _}} = Down -> Down;
                {error, timeout} = Timeout -> Timeout;
                {error, {no_room, _}} = Full -> Full;
                {error, {other, _}} -> Undef
            end;
        Answered ->
            Answered
    end.

-spec erpc_spawn(node(), atom(), [term()]) -> term().
erpc_spawn(Node, TargetFun, Args) ->
    beamtalk_call_failure:erpc(
        Node, ?BT_ACTOR_WIRE_MODULE, TargetFun, Args, ?BT_REMOTE_CALL_TIMEOUT, fun is_spawn_answer/1
    ).
