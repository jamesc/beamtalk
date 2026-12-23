%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_process_navigation).
-compile(nowarn_export_var_subexpr).

%%% **DDD Context:** Actor System Context

-moduledoc """
Runtime shim for supervision-tree introspection (ADR 0092).

A thin, read-only wrapper over OTP's `supervisor:which_children/1` and
`erlang:process_info/2` that walks the live workspace supervision tree and
returns a flat list of immutable `SupervisionNode` value records (tagged
maps). It adds **no** new bookkeeping process — no gen_server, no ETS, no
maintained index — it queries OTP at snapshot time and freezes the result.

## Snapshot semantics (ADR 0092 §4)

Construction walks `which_children` top-down once and freezes the structure
(pids, names, kinds, child counts, adjacency) into immutable records. The walk
is *best-effort point-in-time*: it is assembled from many separate
`which_children` calls and the tree can mutate between them, so a child can
appear or vanish during construction. A supervisor that dies mid-walk yields a
*partial* tree, never a raise (every `which_children` is guarded).

## Node shape

Each node is a `SupervisionNode` value (a tagged map, minted here so the
stdlib class needs no wrapping layer):

```
#{
  '$beamtalk_class'  => 'SupervisionNode',
  pid              => pid() | nil,        % nil for a child mid-restart
  registeredName   => atom() | nil,
  kind             => beamtalkSupervisor | beamtalkActor
                    | otpSupervisor | otpProcess | restarting,
  behaviourClass   => beamtalk_object() | nil,  % the Beamtalk class object, nil for foreign
  childCount       => non_neg_integer(),  % live children (supervisors only)
  strategy         => atom() | nil,       % #oneForOne … ; Beamtalk supervisors only
  restartIntensity => #{maxRestarts, window} | nil,  % configured budget; supervisors only
  truncated        => boolean(),          % true when children exceeded the cap
  parent_pid       => pid() | nil         % adjacency for tree reconstruction
}
```

## Scope (ADR 0092 §6)

The `default` scope roots the walk at the workspace application tree (the OTP
application root supervisor, supervisors attached via `Workspace
startSupervisor:`, and standalone Beamtalk supervisors started via `supervise`)
and filters runtime plumbing via the centralised infra deny-list
(`infra_deny_list/0`). The `system` scope additionally roots at the runtime and
workspace top supervisors and applies no deny-list, so it spans every process
kind including runtime internals — a privileged view (ADR 0091).

## Foreign processes, cap, `from:`, lazy status (ADR 0092 §1, §3, §5)

Non-Beamtalk pids are first-class nodes: an OTP supervisor (recognised by its
`'$initial_call'`) is `#otpSupervisor`, anything else `#otpProcess`, both with
`behaviourClass => nil`. A supervisor with more live children than the cap is
not materialised child-by-child — it reports `childCount` + `truncated => true`.
`from/1,2` roots a walk at a user-supplied `Supervisor` handle or raw `Pid`,
returning a structured error for a dead root. `status/1` is the lazy,
timeout-guarded `sys:get_status/1` fetch — never called during snapshotting.

## References

- ADR 0092: Supervision Tree Introspection API (§3 "Children mid-restart", §6, §7)
- `beamtalk_supervisor` (`get_root/0`, `is_supervisor/1`)
- `beamtalk_actor` (`is_beamtalk_actor/1`)
""".

-export([
    default_snapshot/0,
    default_snapshot/1,
    system_snapshot/0,
    system_snapshot/1,
    snapshot_from_pids/2,
    snapshot_from_pids/3,
    from/1,
    from/2,
    on/1,
    on/2,
    %% `erpc`-reachable only — see its own doc.
    remote_snapshot_target/1,
    status/1,
    guarded_state/1,
    guarded_state/2,
    infra_deny_list/0,
    %% Node / tree accessors consumed by the SupervisionNode & SupervisionTree
    %% stdlib classes.
    enrich/1,
    child_handles/1,
    child_handles/2,
    supervision/1,
    rootOf/1,
    children/1,
    parent/1,
    parentPid/1,
    strategy/1,
    restartIntensity/1,
    truncated/1
]).

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% Bounded timeout (ms) for the guarded `which_children` / `count_children`
%% calls. The standard `supervisor:*` calls block with `infinity`; the snapshot
%% must never wedge on a busy or stuck supervisor, so the walk uses bounded calls
%% and treats a timeout as "no children" (best-effort, ADR 0092 §4).
-define(WHICH_CHILDREN_TIMEOUT, 5000).

%% Bounded timeout (ms) for the outer `erpc:call` a remote `on/1,2` snapshot
%% makes (ADR 0126 §8, Phase 7). Deliberately larger than
%% `?WHICH_CHILDREN_TIMEOUT`/`?BT_REMOTE_CALL_TIMEOUT`, not equal to either:
%% `default_snapshot/1` on the target node can itself issue several
%% `?WHICH_CHILDREN_TIMEOUT`-bounded guarded calls (one per supervisor found
%% in the walk), so an outer bound sized to only *one* of those inner calls
%% can time out a walk that is behaving correctly but simply has more than
%% one slow-to-answer supervisor — this gives the walk genuine headroom to
%% finish rather than raising a spurious `timeout`.
-define(REMOTE_SNAPSHOT_TIMEOUT, 20000).

%% Bounded timeout (ms) for the lazy `sys:get_status/1` fetch. A busy, wedged, or
%% non-`sys`-compliant process must yield `nil`, never block the caller
%% (ADR 0092 §5).
-define(STATUS_TIMEOUT, 2000).

%% Bounded timeout (ms) for the guarded `sys:get_state/1` fetch shared with the
%% Inspector (ADR 0095 §4). Same discipline as `status/1`: a busy, wedged, dead,
%% or non-`sys`-compliant process yields `unavailable`, never blocks the caller.
-define(GET_STATE_TIMEOUT, 2000).

%% Per-supervisor child-expansion cap (ADR 0092 §Constraints 1). A supervisor
%% with more than this many live children — typically a `simple_one_for_one`
%% `DynamicSupervisor` (connection pool, per-request worker farm) — is NOT
%% materialised child-by-child (which would copy the whole child list out of the
%% supervisor and `process_info` every pid, a real performance cliff). Instead
%% the node reports `childCount` (from the cheap `count_children`) plus a
%% `truncated => true` marker. Full expansion is opt-in via a higher `Limit`.
-define(DEFAULT_CHILD_LIMIT, 200).

%% A scope selector: `default` filters runtime plumbing via the infra deny-list;
%% `system` shows everything, including runtime infrastructure (ADR 0092 §6).
-type scope() :: default | system.
%% A `SupervisionNode` value record (tagged map). The exact `'$beamtalk_class'`
%% field lets the Beamtalk type checker infer FFI results as `SupervisionNode`
%% (the same mechanism `beamtalk_workspace_changelog_views:changeLog/0` uses for
%% `ChangeLog`), so `Node processes` types as `List(SupervisionNode)`.
-type node_map() :: #{
    ?BT_CLASS_TAG_KEY := 'SupervisionNode',
    pid := pid() | nil,
    registeredName := atom() | nil,
    kind := atom(),
    behaviourClass := beamtalk_object() | nil,
    childCount := non_neg_integer(),
    strategy := atom() | nil,
    restartIntensity := #{maxRestarts := term(), window := term()} | nil,
    truncated := boolean(),
    parent_pid := pid() | nil,
    %% The node this snapshot node was captured on (ADR 0126 §8, Phase 7):
    %% always the node the walk actually ran on, so a snapshot taken remotely
    %% via `on/1,2` (which runs the *same* walk on the target node via `erpc`,
    %% never re-derived) carries that node correctly with no threading needed
    %% — `node()` inside `leaf_node/4`/`supervisor_node/8`/
    %% `build_restarting_node/2` is evaluated wherever the walk executes.
    node := beamtalk_node:t(),
    %% Optional: the shared sibling set attached by `enrich/1` so a node can
    %% navigate to its parent/children. Absent on the lite nodes the shim mints.
    siblings => [node_map()]
}.

-export_type([scope/0, node_map/0]).

-ifdef(TEST).
-export([supervisor_config/2, is_infra/1]).
-endif.

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Return the flat `default`-scope supervision snapshot.

Roots the walk at the workspace application tree — the OTP application root
supervisor (`beamtalk_supervisor:get_root/0`) plus any supervisors attached
via `Workspace startSupervisor:` — and filters runtime plumbing via the infra
deny-list. Returns a flat `[node_map()]` (pre-order: parents precede children);
the parent/child adjacency is carried in each node's `parent_pid` for tree
reconstruction.

Best-effort and crash-free: a supervisor that dies mid-walk contributes a
partial subtree rather than raising.
""".
-spec default_snapshot() -> [node_map()].
default_snapshot() ->
    default_snapshot(?DEFAULT_CHILD_LIMIT).

-doc """
Return the flat `default`-scope snapshot with an explicit per-supervisor child
cap (`Limit`). See `default_snapshot/0`.
""".
-spec default_snapshot(non_neg_integer()) -> [node_map()].
default_snapshot(Limit) ->
    snapshot_from_pids(default_root_pids(), default, Limit).

-doc """
Return the flat `system`-scope supervision snapshot — everything, including
runtime infrastructure (ADR 0092 §6).

Roots at the runtime top supervisor, the workspace supervisor, the application
root, and every registered supervisor, applying no deny-list. This is the
privileged view (ADR 0091): it exposes the whole-node process map (runtime
internals, foreign processes). `default`'s node set is a subset of `system`'s.
""".
-spec system_snapshot() -> [node_map()].
system_snapshot() ->
    system_snapshot(?DEFAULT_CHILD_LIMIT).

-doc """
Return the flat `system`-scope snapshot with an explicit per-supervisor child
cap (`Limit`). See `system_snapshot/0`.
""".
-spec system_snapshot(non_neg_integer()) -> [node_map()].
system_snapshot(Limit) ->
    snapshot_from_pids(system_root_pids(), system, Limit).

-doc """
Root a snapshot at a user-supplied `Root` — a Beamtalk `Supervisor` handle
(`{beamtalk_supervisor, _, _, Pid}`, pid in tuple position 4) or a raw `Pid`
(ADR 0092 §1).

Returns `{ok, [node_map()]}` rooted at `Root` (walked with `system` semantics —
no deny-list, since the root is explicit). A `Root` that is the right type but a
dead process yields `{error, #beamtalk_error{kind = stale_handle}}`; a wrong-type
`Root` (defensive runtime fallback for untyped/FFI input — the type checker
rejects it statically) yields `{error, #beamtalk_error{kind = type_error}}`. A
`Root` on another node, alive or not, yields `{error, #beamtalk_error{kind =
unsupported_operation}}` naming that node, without contacting it (BT-6868). A
pid that is simply not a supervisor (a plain worker, or one that errors on
`which_children`) is **not** an error — it returns `{ok, [SingleNode]}`.
""".
-spec from(term()) -> {ok, [node_map()]} | {error, #beamtalk_error{}}.
from(Root) ->
    from(Root, ?DEFAULT_CHILD_LIMIT).

-doc """
Root a snapshot at `Root` with an explicit per-supervisor child cap (`Limit`).
The opt-in full expansion of a large dynamic supervisor: `from(aSup, N)` with a
high `N`. See `from/1`.
""".
-spec from(term(), non_neg_integer()) -> {ok, [node_map()]} | {error, #beamtalk_error{}}.
from(Root, Limit) ->
    case root_pid(Root) of
        {ok, Pid} when node(Pid) =/= node() ->
            {error, remote_root_error(node(Pid))};
        {ok, Pid} ->
            case erlang:is_process_alive(Pid) of
                true ->
                    {ok, snapshot_from_pids([Pid], system, Limit)};
                false ->
                    {error, from_error(stale_handle, <<"the root process is not alive">>)}
            end;
        error ->
            {error,
                from_error(
                    type_error,
                    <<"from: expects a Supervisor handle or a Pid">>
                )}
    end.

-doc """
A `default`-scope snapshot of `Node` (ADR 0126 §8, Phase 7), taken **on**
that node via `erpc` and never re-derived from this node's own view: the
walk this module already runs locally for `default_snapshot/0` is the exact
same `supervisor:which_children` walk this dispatches remotely
(`erpc:call(Node, ?MODULE, default_snapshot, [], _)`), so a `SupervisionNode`
built this way has `node => Node` for free — `leaf_node/4`/`supervisor_node/8`/
`build_restarting_node/2` stamp `node()` wherever they actually run, and here
that is the target node itself.

Applies the same ADR 0126 §9 host policy `Node>>connect`/`Node>>shapeManifest`
apply (`beamtalk_node:connect_policy/2`, never re-derived): an off-host `Node`
without TLS distribution is refused with `kind = insecure_distribution`
before any network attempt. The current node is special-cased to a direct
local call, matching `beamtalk_node:shapeManifest/1`'s own reasoning (always
allowed, and `erpc:call/5` against `node()` on a non-distributed VM is not
guaranteed to behave like an ordinary local call).

Returns `{ok, [node_map()]}`, or `{error, #beamtalk_error{}}` with
`kind = node_down` (unreachable), `kind = timeout` (no answer within
`?REMOTE_SNAPSHOT_TIMEOUT`), `kind = resource_error` (the node is at its process
limit), or `kind = insecure_distribution` (refused by policy).
""".
-spec on(beamtalk_node:t()) -> {ok, [node_map()]} | {error, #beamtalk_error{}}.
on(Node) ->
    on(Node, ?DEFAULT_CHILD_LIMIT).

-doc "Like `on/1`, with an explicit per-supervisor child cap `Limit`. See `default_snapshot/1`.".
-spec on(beamtalk_node:t(), non_neg_integer()) -> {ok, [node_map()]} | {error, #beamtalk_error{}}.
on(#{?BT_CLASS_TAG_KEY := 'Node', name := Name}, Limit) ->
    case Name =:= node() of
        true ->
            {ok, default_snapshot(Limit)};
        false ->
            case beamtalk_node:connect_policy(Name, beamtalk_node:tls_distribution()) of
                {error, #beamtalk_error{} = Refused} ->
                    {error, Refused#beamtalk_error{class = 'ProcessNavigation', selector = 'on:'}};
                ok ->
                    remote_default_snapshot(Name, Limit)
            end
    end.

%% `erpc:call/5` fetch of `Name`'s `default_snapshot/1`, with `erpc`/connection
%% failures mapped to `#beamtalk_error{}` — mirrors
%% `beamtalk_node:remote_shape_manifest/1`'s own erpc-and-catch shape (same
%% failure taxonomy: `noconnection` -> `node_down`, `timeout` -> `timeout`,
%% anything else -> a generic `runtime_error` naming the reason).
%%
%% Unlike `remote_shape_manifest/1` (a plain map of primitives), a
%% `SupervisionNode`'s `behaviourClass` field is a live class object
%% (`#beamtalk_object{}`, the target node's own `Counter` class gen_server) —
%% `erpc:call/5` alone would copy that raw record across as plain Erlang term
%% data, so a `behaviourClass` compared against *this* node's own `Counter`
%% (e.g. `tree findClass: Counter`) would never match (wrong node, wrong
%% pid). ADR 0126 §5.1's generic class-object-to-by-name rewrite does not
%% reach it either: that rewrite lives in `beamtalk_wire`'s *outer* term walk,
%% and a `SupervisionNode` (a `Value`) is handed to `pack_wire/1`'s *inner*
%% recursion once met, which — per ADR 0123 — only descends into fields
%% *declared* as `Value` types; `behaviourClass :: Class | Nil` is
%% `Object`-kind, not `Value`-kind, so it is untouched (the wire ADR's own
%% documented "Known, inherited scope gap": a nested Object-kind field is not
%% composed generically). Rather than special-case the whole `Class` tier
%% inside the shared wire codec for the sake of one tooling op,
%% `remote_snapshot_target/1` rewrites just this one field to a by-name
%% reference on the target node before it crosses, and `class_ref_in/1`
%% below resolves it back against *this* node's own class registry after —
%% the same by-name-rewrite *idea* ADR 0126 §5.1 already establishes for
%% every other class-object crossing, applied narrowly where the generic
%% walk's own documented gap leaves it undone.
-spec remote_default_snapshot(node(), non_neg_integer()) ->
    {ok, [node_map()]} | {error, #beamtalk_error{}}.
remote_default_snapshot(Name, Limit) ->
    case
        beamtalk_call_failure:erpc(
            Name, ?MODULE, remote_snapshot_target, [Limit], ?REMOTE_SNAPSHOT_TIMEOUT, fun is_list/1
        )
    of
        {ok, Snapshot} when is_list(Snapshot) ->
            {ok, [class_ref_in(N) || N <- Snapshot]};
        {error, {node_down, _}} ->
            {error, on_node_down_error(Name)};
        {error, timeout} ->
            {error, on_timeout_error(Name)};
        {error, {no_room, _}} ->
            {error, beamtalk_call_failure:no_room_error('ProcessNavigation', 'on:', Name)};
        {error, {other, Reason}} ->
            {error, on_error(Name, Reason)}
    end.

-doc """
Runs **on the target node** (the `erpc` worker `remote_default_snapshot/2`
dispatches to): take the `default`-scope snapshot there, then rewrite each
node's `behaviourClass` to a by-name reference (`class_ref_out/1`) — see
`remote_default_snapshot/2`'s doc for why. Exported so `erpc:call/5` can
reach it by name; not part of the public API surface (the doc for `on/1,2`
is the one users read).
""".
-spec remote_snapshot_target(non_neg_integer()) -> [node_map()].
remote_snapshot_target(Limit) ->
    [class_ref_out(N) || N <- default_snapshot(Limit)].

%% Rewrite `Node`'s `behaviourClass` (a live class object) to a
%% `{'$beamtalk_class_ref', ClassName}` by-name reference, or leave it as-is
%% (`nil`, or already resolved) — the target-node half of the rewrite
%% `remote_default_snapshot/2`'s doc explains.
-spec class_ref_out(node_map()) -> node_map().
class_ref_out(#{behaviourClass := BClass} = Node) when is_tuple(BClass) ->
    Node#{behaviourClass => {'$beamtalk_class_ref', class_name_of(BClass)}};
class_ref_out(Node) ->
    Node.

%% The inverse: resolve a `{'$beamtalk_class_ref', ClassName}` against
%% *this* (the calling/receiving) node's own class registry, or `nil` when
%% the class isn't loaded here — the receiving-node half of the rewrite
%% `remote_default_snapshot/2`'s doc explains.
-spec class_ref_in(node_map()) -> node_map().
class_ref_in(#{behaviourClass := {'$beamtalk_class_ref', ClassName}} = Node) ->
    case beamtalk_class_registry:resolve_class_object(ClassName) of
        undefined -> Node#{behaviourClass => nil};
        ClassObject -> Node#{behaviourClass => ClassObject}
    end;
class_ref_in(Node) ->
    Node.

-spec on_node_down_error(node()) -> #beamtalk_error{}.
on_node_down_error(Name) ->
    beamtalk_error:node_down('ProcessNavigation', 'on:', Name).

-spec on_timeout_error(node()) -> #beamtalk_error{}.
on_timeout_error(Name) ->
    Error0 = beamtalk_error:new(
        timeout,
        'ProcessNavigation',
        'on:',
        <<"Remote supervision-tree snapshot did not complete within the timeout">>
    ),
    beamtalk_error:with_details(Error0, #{node => Name}).

-spec on_error(node(), term()) -> #beamtalk_error{}.
on_error(Name, Reason) ->
    Error0 = beamtalk_error:with_hint(
        beamtalk_error:new(runtime_error, 'ProcessNavigation', 'on:'),
        beamtalk_error:format_text("remote snapshot fetch failed: ~tp", [
            Reason
        ])
    ),
    beamtalk_error:with_details(Error0, #{node => Name}).

-doc """
Lazily fetch the OTP status report for a node's pid (ADR 0092 §5).

Issues a timeout-guarded `sys:get_status/1` *at call time* (never during
snapshotting). Returns a `Dictionary` (`#{module, sysState}`) for an alive,
`sys`-compliant process; returns `nil` — logged at debug, never raised — for a
process that is dead, timed out, or not `sys`-compliant.
""".
-spec status(term()) -> map() | nil.
status(Pid) when is_pid(Pid) ->
    try sys:get_status(Pid, ?STATUS_TIMEOUT) of
        {status, _Pid, {module, Mod}, Data} ->
            #{module => Mod, sysState => sys_state(Data)}
    catch
        Class:Reason ->
            ?LOG_DEBUG("process navigation: status fetch failed", #{
                pid => Pid,
                error_class => Class,
                reason => Reason,
                domain => [beamtalk, runtime]
            }),
            nil
    end;
status(_) ->
    nil.

%% The OTP sys state (`running` | `suspended`) from `sys:get_status/1`'s status
%% data — `[ProcDict, SysState, Parent, Dbg, Misc]`. Defaults to `running` if the
%% report has an unexpected shape (defensive — never crash a status fetch).
-spec sys_state([term()]) -> atom().
sys_state([_ProcDict, SysState | _]) when is_atom(SysState) -> SysState;
sys_state(_) -> running.

-doc """
Timeout-guarded `sys:get_state/1` — the shared safe live-state read (ADR 0095 §4).

Returns `{ok, State}` for an alive, `sys`-compliant process; `unavailable` —
logged at debug, never raised — for a process that is dead, busy past the
timeout, or not `sys`-compliant. This is the one place that knows how to safely
read a live process's state; the Inspector (`beamtalk_inspector`) shares it so
there is a single guarded-read discipline across the runtime (the same intent
`status/1` serves for `sys:get_status/1`).
""".
-spec guarded_state(term()) -> {ok, term()} | unavailable.
guarded_state(Pid) ->
    guarded_state(Pid, ?GET_STATE_TIMEOUT).

-spec guarded_state(term(), timeout()) -> {ok, term()} | unavailable.
guarded_state(Pid, Timeout) when is_pid(Pid) ->
    try sys:get_state(Pid, Timeout) of
        State ->
            {ok, State}
    catch
        Class:Reason ->
            ?LOG_DEBUG("guarded state fetch failed", #{
                pid => Pid,
                error_class => Class,
                reason => Reason,
                domain => [beamtalk, runtime]
            }),
            unavailable
    end;
guarded_state(_, _) ->
    unavailable.

%%% ============================================================================
%%% Node / tree accessors
%%%
%%% The flat snapshot is a list of immutable node maps carrying parent linkage
%%% (`parent_pid`). Parent/child navigation from a *bare* node needs the sibling
%%% set, so the tree accessors embed the shared flat list under a `siblings` key
%%% (a single shared term — no per-node copy, no cycle: the embedded list holds
%%% lite nodes, the returned nodes are transient enriched copies). `Supervision
%%% Tree` and `SupervisionNode` (stdlib) call these.
%%% ============================================================================

-doc """
Enrich each node in `FlatList` with the shared sibling set, so parent/child
navigation works on any node returned by the tree. Backs `SupervisionTree
nodes`.
""".
-spec enrich([node_map()]) -> [node_map()].
enrich(FlatList) ->
    [attach_siblings(N, FlatList) || N <- FlatList].

-doc """
Return the snapshot root — the first node with no parent — enriched, or `nil`
for an empty snapshot. Backs `SupervisionTree root`.
""".
-spec rootOf([node_map()]) -> node_map() | nil.
rootOf(FlatList) ->
    case lists:search(fun(N) -> maps:get(parent_pid, N, nil) =:= nil end, FlatList) of
        {value, Root} -> attach_siblings(Root, FlatList);
        false -> nil
    end.

-doc """
Return the (enriched) snapshot children of `Node` — the sibling nodes whose
`parent_pid` is `Node`'s pid. Backs `SupervisionNode children`.
""".
-spec children(node_map()) -> [node_map()].
children(Node) ->
    Siblings = maps:get(siblings, Node, []),
    case maps:get(pid, Node, nil) of
        nil ->
            [];
        SelfPid ->
            [
                attach_siblings(Child, Siblings)
             || Child <- Siblings, maps:get(parent_pid, Child, nil) =:= SelfPid
            ]
    end.

-doc """
Return the (enriched) snapshot parent of `Node`, or `nil` for a root node or a
node mid-restart. Backs `SupervisionNode parent`.
""".
-spec parent(node_map()) -> node_map() | nil.
parent(Node) ->
    Siblings = maps:get(siblings, Node, []),
    case maps:get(parent_pid, Node, nil) of
        nil ->
            nil;
        ParentPid ->
            case lists:search(fun(N) -> maps:get(pid, N, nil) =:= ParentPid end, Siblings) of
                {value, Parent} -> attach_siblings(Parent, Siblings);
                false -> nil
            end
    end.

-doc """
Return a node's parent pid directly (`pid() | nil`), without resolving the full
parent node. The O(1) adjacency key for serialisation — avoids the O(n) sibling
search `parent/1` does when only the parent's identity is needed.
""".
-spec parentPid(node_map()) -> pid() | nil.
parentPid(Node) ->
    maps:get(parent_pid, Node, nil).

-doc "Return a node's configured supervisor `strategy` (supervisors only; else `nil`).".
-spec strategy(node_map()) -> atom() | nil.
strategy(Node) ->
    maps:get(strategy, Node, nil).

-doc "Return a node's configured `restartIntensity` budget (supervisors only; else `nil`).".
-spec restartIntensity(node_map()) -> map() | nil.
restartIntensity(Node) ->
    maps:get(restartIntensity, Node, nil).

-doc "Return whether a node's children were truncated by the child cap.".
-spec truncated(node_map()) -> boolean().
truncated(Node) ->
    maps:get(truncated, Node, false).

%% Attach the shared sibling set to a node so its parent/child accessors resolve.
-spec attach_siblings(node_map(), [node_map()]) -> node_map().
attach_siblings(Node, Siblings) ->
    Node#{siblings => Siblings}.

-doc """
Walk the given root pids under `Scope`, returning the flat node list (default
child cap). See `snapshot_from_pids/3`.
""".
-spec snapshot_from_pids([pid()], scope()) -> [node_map()].
snapshot_from_pids(RootPids, Scope) ->
    snapshot_from_pids(RootPids, Scope, ?DEFAULT_CHILD_LIMIT).

-doc """
Walk the given root pids under `Scope` with per-supervisor child cap `Limit`,
returning the flat node list.

The shared snapshot engine behind `default_snapshot/0` and `system_snapshot/0`;
also the seam reused by `from/2` and by tests that root the walk at a specific
supervisor. Each root is classified and walked recursively. Under `default`,
nodes whose registered name is in the infra deny-list are excluded along with
their subtree; under `system` nothing is filtered. A supervisor with more than
`Limit` live children is reported truncated (its children are not materialised).

Cycles and shared children are visited once (pids are de-duplicated).
""".
-spec snapshot_from_pids([pid()], scope(), non_neg_integer()) -> [node_map()].
snapshot_from_pids(RootPids, Scope, Limit) ->
    {AccRev, _Visited} = lists:foldl(
        fun(Pid, {Acc, Visited}) ->
            walk(Pid, nil, Scope, Limit, Acc, Visited)
        end,
        {[], sets:new([{version, 2}])},
        RootPids
    ),
    lists:reverse(AccRev).

-doc """
Return the infra deny-list — the registered names of runtime plumbing that the
`default` scope filters out (ADR 0092 §6).

Centralised here because this module owns the definition of "infrastructure".
The deny-list parity test pins this set: a new runtime supervisor
that should be hidden from `default` but is missing here fails CI rather than
leaking into the user-facing snapshot.
""".
-spec infra_deny_list() -> sets:set(atom()).
infra_deny_list() ->
    sets:from_list(
        [
            %% Runtime top supervisor and its workers (ADR 0092 §6).
            beamtalk_runtime_sup,
            beamtalk_ets_heir,
            beamtalk_xref,
            beamtalk_bootstrap,
            beamtalk_stdlib,
            beamtalk_trace_store,
            beamtalk_reactive_subprocess_sup,
            %% Class gen_servers moved under a supervisor; keep them
            %% (and their recovery monitor) out of the default snapshot, as
            %% class processes always were before supervision.
            beamtalk_class_sup,
            beamtalk_class_monitor,
            beamtalk_constructor_owner_sup,
            %% Workspace plumbing: the workspace supervisor itself, the
            %% ChangeLog, the compiler server/port, the REPL compiler.
            beamtalk_workspace_sup,
            beamtalk_workspace_meta,
            beamtalk_workspace_changelog,
            beamtalk_compiler_server,
            beamtalk_compiler_port,
            beamtalk_repl_compiler
        ],
        [{version, 2}]
    ).

-doc """
Return `true` if `Pid` is runtime infrastructure — i.e. it is registered under
a name in the infra deny-list (`infra_deny_list/0`). A pid with no registered
name, or one registered under a name not in the deny-list, is not infra.
""".
%% The non-pid clause is only reachable from tests now that `is_infra/1` is
%% exported under TEST; the one production caller always passes a pid.
-dialyzer({nowarn_function, is_infra/1}).
-spec is_infra(term()) -> boolean().
is_infra(Pid) when is_pid(Pid) ->
    case registered_name(Pid) of
        nil -> false;
        Name -> sets:is_element(Name, infra_deny_list())
    end;
is_infra(_) ->
    false.

%%% ============================================================================
%%% Roots
%%% ============================================================================

-doc """
The `default`-scope root pids: the supervision-tree roots reachable in the
workspace.

Four sources, in walk order:
  1. the OTP application root supervisor (`beamtalk_supervisor:get_root/0`),
  2. the supervisors attached to the workspace via `Workspace startSupervisor:`
     (the `{user_supervisor, _}` children of `beamtalk_workspace_sup`),
  3. any standalone Beamtalk supervisor started via `SupClass supervise` (or
     a named spawn), found by scanning `erlang:registered/0` (Beamtalk
     supervisors register under `{local, ?MODULE}`),
  4. every anonymous top-level instance from the spawn family (ADR 0135 §1),
     from the `pg` group `beamtalk_supervisor:instance_pids/0` reads.

Order matters: (1) and (2) are walked first, so a *nested* supervisor — which is
both reachable as a child and registered under its module — is captured under
its real parent (correct `parent_pid`) before the registered scan reaches it;
the visited-set then skips the duplicate. Only genuinely top-level standalone
supervisors survive (3) as roots. The workspace supervisor is referenced by
registered name only (no code dependency on the workspace app), so this degrades
gracefully when the workspace layer is not running.
""".
-spec default_root_pids() -> [pid()].
default_root_pids() ->
    RootSup =
        case beamtalk_supervisor:get_root() of
            Tuple when is_tuple(Tuple), is_pid(element(4, Tuple)) ->
                [element(4, Tuple)];
            _ ->
                []
        end,
    RootSup ++ workspace_user_supervisor_pids() ++ registered_beamtalk_supervisor_pids() ++
        beamtalk_supervisor:instance_pids().

%% Pids of standalone Beamtalk supervisors found in the global name registry —
%% those started via `SupClass supervise` (registered under `{local, ?MODULE}`).
%% Foreign supervisors and non-supervisor registered processes are excluded; the
%% `default` walk additionally drops any that are infra via the deny-list.
-spec registered_beamtalk_supervisor_pids() -> [pid()].
registered_beamtalk_supervisor_pids() ->
    lists:filtermap(
        fun(Name) ->
            case erlang:whereis(Name) of
                Pid when is_pid(Pid) ->
                    IsBtSup =
                        looks_like_supervisor(Pid) andalso
                            beamtalk_supervisor_class(Pid, undefined) =/= error,
                    case IsBtSup of
                        true -> {true, Pid};
                        false -> false
                    end;
                _ ->
                    false
            end
        end,
        erlang:registered()
    ).

-doc """
The `system`-scope root pids: the runtime and workspace top supervisors, the
application root, and every registered supervisor (foreign or Beamtalk).

The infra top supervisors are walked first so their whole subtrees (runtime
internals) are captured; registered standalone supervisors then add anything not
already reached. No deny-list is applied at root selection — filtering is a
`default`-only concern handled during the walk.
""".
-spec system_root_pids() -> [pid()].
system_root_pids() ->
    NamedTops = lists:filtermap(
        fun(Name) ->
            case erlang:whereis(Name) of
                Pid when is_pid(Pid) -> {true, Pid};
                _ -> false
            end
        end,
        [beamtalk_runtime_sup, beamtalk_workspace_sup]
    ),
    RootSup =
        case beamtalk_supervisor:get_root() of
            Tuple when is_tuple(Tuple), is_pid(element(4, Tuple)) ->
                [element(4, Tuple)];
            _ ->
                []
        end,
    NamedTops ++ RootSup ++ registered_supervisor_pids().

%% Pids of all registered supervisors (foreign or Beamtalk) — used as `system`
%% roots so standalone supervisors not under a tracked top supervisor are still
%% reached. The visited-set dedups any already captured under a top supervisor.
-spec registered_supervisor_pids() -> [pid()].
registered_supervisor_pids() ->
    lists:filtermap(
        fun(Name) ->
            case erlang:whereis(Name) of
                Pid when is_pid(Pid) ->
                    case looks_like_supervisor(Pid) of
                        true -> {true, Pid};
                        false -> false
                    end;
                _ ->
                    false
            end
        end,
        erlang:registered()
    ).

-spec workspace_user_supervisor_pids() -> [pid()].
workspace_user_supervisor_pids() ->
    case erlang:whereis(beamtalk_workspace_sup) of
        undefined ->
            [];
        _ ->
            safe_children_pids(beamtalk_workspace_sup, fun
                ({{user_supervisor, _Class}, Pid, supervisor, _Mods}) when is_pid(Pid) ->
                    {true, Pid};
                (_) ->
                    false
            end)
    end.

-spec safe_children_pids(pid() | atom(), fun((tuple()) -> {true, pid()} | false)) -> [pid()].
safe_children_pids(SupRef, Filter) ->
    try
        lists:filtermap(Filter, supervisor:which_children(SupRef))
    catch
        Class:Reason ->
            ?LOG_DEBUG("process navigation: which_children failed for root", #{
                supervisor => SupRef,
                error_class => Class,
                reason => Reason,
                domain => [beamtalk, runtime]
            }),
            []
    end.

%%% ============================================================================
%%% The walk
%%% ============================================================================

-spec walk(pid(), pid() | nil, scope(), non_neg_integer(), [node_map()], sets:set(pid())) ->
    {[node_map()], sets:set(pid())}.
walk(Pid, ParentPid, Scope, Limit, Acc, Visited) when is_pid(Pid) ->
    case skip_pid(Pid, Scope, Visited) of
        true ->
            {Acc, Visited};
        false ->
            Visited1 = sets:add_element(Pid, Visited),
            {Kind, BClass} = classify(Pid, undefined, undefined),
            emit_node(Pid, ParentPid, Kind, BClass, Scope, Limit, Acc, Visited1)
    end.

%% A pid is skipped when already visited, or — under `default` — when it is
%% deny-listed infra (which prunes its whole subtree).
-spec skip_pid(pid(), scope(), sets:set(pid())) -> boolean().
skip_pid(Pid, Scope, Visited) ->
    sets:is_element(Pid, Visited) orelse (Scope =:= default andalso is_infra(Pid)).

-spec walk_children([tuple()], pid(), scope(), non_neg_integer(), [node_map()], sets:set(pid())) ->
    {[node_map()], sets:set(pid())}.
walk_children(Children, ParentPid, Scope, Limit, Acc, Visited) ->
    lists:foldl(
        fun(ChildTuple, {A, V}) ->
            walk_child(ChildTuple, ParentPid, Scope, Limit, A, V)
        end,
        {Acc, Visited},
        Children
    ).

-spec walk_child(tuple(), pid(), scope(), non_neg_integer(), [node_map()], sets:set(pid())) ->
    {[node_map()], sets:set(pid())}.
%% A child OTP is currently restarting (ADR 0092 §3): the pid slot is the literal
%% atom `restarting`, NOT a pid. Produce a first-class `#restarting` node with
%% `pid => nil` — never call process_info on the atom.
walk_child({Id, restarting, _Type, _Mods}, ParentPid, _Scope, _Limit, Acc, Visited) ->
    Node = build_restarting_node(Id, ParentPid),
    {[Node | Acc], Visited};
%% A child whose spec exists but is not currently running (pid `undefined`):
%% there is no process to introspect, so it is omitted from the snapshot.
walk_child({_Id, undefined, _Type, _Mods}, _ParentPid, _Scope, _Limit, Acc, Visited) ->
    {Acc, Visited};
walk_child({Id, ChildPid, Type, _Mods}, ParentPid, Scope, Limit, Acc, Visited) when
    is_pid(ChildPid)
->
    case skip_pid(ChildPid, Scope, Visited) of
        true ->
            {Acc, Visited};
        false ->
            Visited1 = sets:add_element(ChildPid, Visited),
            {Kind, BClass} = classify(ChildPid, Id, Type),
            emit_node(ChildPid, ParentPid, Kind, BClass, Scope, Limit, Acc, Visited1)
    end;
walk_child(_Other, _ParentPid, _Scope, _Limit, Acc, Visited) ->
    {Acc, Visited}.

%% Emit a node for `Pid` and recurse into its children when it is a supervisor.
%% Non-supervisor leaves emit a single node. A supervisor reports `childCount`
%% from the cheap `count_children` and, for a Beamtalk supervisor, its `strategy`
%% and `restartIntensity`; if its live child count exceeds `Limit` it is reported
%% truncated (children are NOT materialised — ADR 0092 §Constraints 1), otherwise
%% its children are walked.
-spec emit_node(
    pid(),
    pid() | nil,
    atom(),
    beamtalk_object() | nil,
    scope(),
    non_neg_integer(),
    [node_map()],
    sets:set(pid())
) ->
    {[node_map()], sets:set(pid())}.
emit_node(Pid, ParentPid, Kind, BClass, Scope, Limit, Acc, Visited) ->
    case is_supervisor_kind(Kind) of
        false ->
            {[leaf_node(Pid, ParentPid, Kind, BClass) | Acc], Visited};
        true ->
            {Active, Total} = safe_child_counts(Pid),
            {Strategy, RestartIntensity} = supervisor_config(Kind, Pid),
            %% Cap on the TOTAL child count, not just the active count: a
            %% `which_children` call copies *every* child (incl. `restarting` /
            %% `undefined`) out of the supervisor, so a flapping pool with a low
            %% active count but a huge child-spec count must still truncate (the
            %% perf cliff the cap exists to prevent — ADR 0092 §Constraints 1).
            %% `childCount` still reports the live (active) count.
            case Total > Limit of
                true ->
                    Node = supervisor_node(
                        Pid, ParentPid, Kind, BClass, Active, Strategy, RestartIntensity, true
                    ),
                    {[Node | Acc], Visited};
                false ->
                    Children = safe_which_children(Pid),
                    Node = supervisor_node(
                        Pid, ParentPid, Kind, BClass, Active, Strategy, RestartIntensity, false
                    ),
                    walk_children(Children, Pid, Scope, Limit, [Node | Acc], Visited)
            end
    end.

-spec is_supervisor_kind(atom()) -> boolean().
is_supervisor_kind(beamtalkSupervisor) -> true;
is_supervisor_kind(otpSupervisor) -> true;
is_supervisor_kind(_) -> false.

%%% ============================================================================
%%% Classification (ADR 0092 §7)
%%% ============================================================================

-doc false.
%% Classify a pid into `{Kind, BehaviourClassObject | nil}`.
%%
%% `Id` and `Type` are the `which_children` hints for a child (the child id and
%% the OTP child type), or `undefined` for a root pid with no parent context.
%% A child id may be any term: a class atom, a `withId:` Symbol, or an Integer
%% (ADR 0135 §3), so a non-class id falls back to the supervisor's callback
%% module. A Beamtalk actor is identified by the `'$beamtalk_actor'` process-dictionary
%% marker (its value IS the behaviour class). A Beamtalk supervisor is an OTP
%% supervisor whose child id is a registered Beamtalk Supervisor/DynamicSupervisor
%% subclass. Everything else is foreign — minimally tagged here in Phase 1
%% (`otpSupervisor`/`otpProcess`); behaviour-based foreign detection is future work.
-spec classify(pid(), term(), atom() | undefined) ->
    {atom(), beamtalk_object() | nil}.
classify(Pid, Id, Type) ->
    case beamtalk_actor_registry:is_beamtalk_actor(Pid) of
        true ->
            {beamtalkActor, class_object(actor_class_name(Pid))};
        false ->
            classify_non_actor(Pid, Id, Type)
    end.

-spec classify_non_actor(pid(), term(), atom() | undefined) ->
    {atom(), beamtalk_object() | nil}.
classify_non_actor(Pid, Id, Type) ->
    case is_supervisor_pid(Pid, Type) of
        true ->
            case beamtalk_supervisor_class(Pid, Id) of
                {ok, ClassName} -> {beamtalkSupervisor, class_object(ClassName)};
                error -> {otpSupervisor, nil}
            end;
        false ->
            {otpProcess, nil}
    end.

%% Resolve the Beamtalk Supervisor/DynamicSupervisor class for a supervisor pid,
%% or `error` for a foreign OTP supervisor. Prefers the `which_children` child-id
%% hint (a class atom for a nested static supervisor); for a root pid with no
%% hint, maps the supervisor's callback module (from its `'$initial_call'`) to
%% the class via the live class registry — a reliable lookup, not a lossy
%% snake_case→CamelCase name heuristic (which mangles e.g. `E2EAppSupervisor`).
-spec beamtalk_supervisor_class(pid(), term()) -> {ok, atom()} | error.
beamtalk_supervisor_class(Pid, Id) ->
    case is_atom(Id) andalso Id =/= undefined andalso beamtalk_supervisor:is_supervisor(Id) of
        true ->
            {ok, Id};
        false ->
            case class_name_for_module(supervisor_callback_module(Pid)) of
                nil ->
                    error;
                ClassName ->
                    case beamtalk_supervisor:is_supervisor(ClassName) of
                        true -> {ok, ClassName};
                        false -> error
                    end
            end
    end.

%% The OTP supervisor's callback module, read from its `'$initial_call'`
%% (`{supervisor, Module, 1}`). For a Beamtalk supervisor this is the class's
%% generated module; `nil` if the process is not a marked supervisor.
-spec supervisor_callback_module(pid()) -> module() | nil.
supervisor_callback_module(Pid) ->
    case beamtalk_process_dictionary:read(Pid, '$initial_call') of
        {ok, {supervisor, Module, _Arity}} -> Module;
        _ -> nil
    end.

%% Map a compiled module atom to its Beamtalk class name via the class
%% registry's metadata rows, or `nil` for a non-Beamtalk (foreign) module. A
%% class whose process is down but whose row remains still resolves (the old
%% live-class-entries read skipped it). Reliable: it matches
%% the registry's recorded module, never reconstructs the name from text.
%%
%% `beamtalk_class_registry:class_name_for_module/1` reads one module's own
%% cached row (one small ETS read, independent of the class count): no
%% `gen_server:call` to a class process (this
%% can run inside one, where such calls deadlock two classes against each
%% other, BT-3820) and no per-call scan of every loaded class, however many
%% supervisor-looking pids a snapshot walk meets (the fan-out BT-3605 hit
%% inside a remote `erpc` worker).
-spec class_name_for_module(module() | nil) -> atom() | nil.
class_name_for_module(nil) ->
    nil;
class_name_for_module(Module) ->
    case beamtalk_class_registry:class_name_for_module(Module) of
        {ok, Name} -> Name;
        not_found -> nil
    end.

%% A pid is a supervisor when the `which_children` hint says so, or — for a root
%% with no hint — when its `'$initial_call'` marks it as an OTP supervisor.
-spec is_supervisor_pid(pid(), atom() | undefined) -> boolean().
is_supervisor_pid(_Pid, supervisor) ->
    true;
is_supervisor_pid(_Pid, worker) ->
    false;
is_supervisor_pid(Pid, _Unknown) ->
    looks_like_supervisor(Pid).

%% Cheap, message-free supervisor probe: an OTP supervisor stores
%% `'$initial_call' => {supervisor, Module, 1}` in its process dictionary
%% (planted by `proc_lib`). This avoids sending `which_children` to a plain
%% worker pid, which — not being a gen_server — would never reply and block the
%% walk. Foreign supervisors with an exotic start path are caught by a
%% future behaviour-based probe; Phase 1 relies on the standard marker.
-spec looks_like_supervisor(pid()) -> boolean().
looks_like_supervisor(Pid) when is_pid(Pid) ->
    supervisor_callback_module(Pid) =/= nil.

%%% ============================================================================
%%% Inspector child handles (ADR 0095 supervisor-aware inspection)
%%% ============================================================================

-doc """
Return the direct children of a supervisor as **drillable inspection rows**.

`SupPidStr` is the textual pid of the supervisor (the `<0.X.Y>` form the
Inspector op contract uses, the same as the actor `inspect` op). Resolves it to
a live pid, lists its direct children via the guarded `which_children`, and
classifies each (reusing the snapshot machinery) into a row map carrying a
**live handle** so the Inspector can drill into a child as its own
`{beamtalk_supervisor, ...}` / `{beamtalk_object, ...}` reference (ADR 0095
reference-following) — the data the flat `asDictionaries` wire form discards.

Each row is a map with binary keys (wire-shaped, like `pid-stats`):

```
#{
  <<"label">>          => binary,    % child class name, registered name, or "process"
  <<"className">>      => binary | null,
  <<"kind">>           => binary,    % beamtalkSupervisor | beamtalkActor
                                     % | otpSupervisor | otpProcess | restarting
  <<"pid">>            => binary | null,   % textual pid; null mid-restart
  <<"registeredName">> => binary | null,
  <<"childCount">>     => integer,   % live children (supervisors only)
  <<"isSupervisor">>   => boolean,
  <<"handle">>         => {beamtalk_supervisor | beamtalk_object, atom(), module(), pid()} | null
}
```

`handle` is `null` for a foreign OTP process, a restarting child, or a child
whose Beamtalk class is not resolvable — such a row is shown but not drillable.

Returns `{ok, [Row]}` for a live supervisor (the empty list for a supervisor
with no running children), or `{error, Reason}` (a structured `#beamtalk_error{}`)
for a malformed pid string, a pid of another node or a dead/unreachable supervisor — so a dead
supervisor degrades to a clear error, never a crash. (A supervisor that
crashes mid-call, after the liveness check but before `which_children`, may
degrade to `{ok, []}` rather than `{error, stale_handle}` — accepted
best-effort per ADR 0092 §4; the difference is display-only.)
""".
-spec child_handles(string() | binary() | beamtalk_string:t()) ->
    {ok, [#{binary() => term()}]} | {error, #beamtalk_error{}}.
child_handles(SupPidStr) ->
    case child_handles(SupPidStr, infinity) of
        {ok, Rows, _Truncated} -> {ok, Rows};
        {error, _} = Err -> Err
    end.

-doc """
`child_handles/1` building at most `Limit` rows (BT-5728).

Returns `{ok, Rows, Truncated}`: the first `Limit` rows in `which_children`
order, and whether a further child would have had a row. A row is built only
for a child that is kept, so a supervisor with many children costs `Limit`
classifications, not one per child. `Limit` `infinity` builds every row.
""".
-spec child_handles(string() | binary() | beamtalk_string:t(), non_neg_integer() | infinity) ->
    {ok, [#{binary() => term()}], boolean()} | {error, #beamtalk_error{}}.
child_handles(SupPidStr, Limit) ->
    case parse_pid(SupPidStr) of
        {ok, SupPid} ->
            %% A pid of another node is not ours to ask: `is_process_alive/1`
            %% raises `badarg` for it (BT-5205).
            case node(SupPid) =:= node() andalso erlang:is_process_alive(SupPid) of
                true ->
                    {Rows, Truncated} = child_handle_rows(SupPid, Limit),
                    {ok, Rows, Truncated};
                false ->
                    {error, child_handles_dead_error(SupPidStr)}
            end;
        error ->
            {error, child_handles_bad_pid_error(SupPidStr)}
    end.

-doc """
What stopping the process `Pid` would do beyond ending it: the name others may
reach it by, the supervisor it is a child of, and whether that supervisor starts
it again after a kill.

`supervisor` is the supervisor's class or registered name (`<<"process">>` when it
has neither), or `null` for a process that no supervisor holds. `startsAgain` is
`true` for a `permanent` or `transient` child, `false` for a `temporary` one or
without a supervisor, and `null` when the supervisor did not say in time. A
supervisor past its restart limit stops instead; that is not foreseen here.
""".
-spec supervision(pid()) -> #{binary() => binary() | boolean() | null}.
supervision(Pid) when is_pid(Pid), node(Pid) =:= node() ->
    Name = maybe_binary(registered_name(Pid)),
    case holding_supervisor(Pid) of
        {Sup, Id} ->
            {_Kind, BClass} = classify(Sup, undefined, supervisor),
            #{
                <<"registeredName">> => Name,
                <<"supervisor">> => child_label(BClass, registered_name(Sup)),
                <<"startsAgain">> => starts_again(Sup, Id, Pid)
            };
        none ->
            #{
                <<"registeredName">> => Name,
                <<"supervisor">> => null,
                <<"startsAgain">> => false
            }
    end.

%% The nearest supervisor among the ancestors `proc_lib` recorded that lists `Pid`
%% as a child, and the id it has there. A supervisor that does not answer in time
%% is not taken for one that does not hold it: its id is `undefined`.
-spec holding_supervisor(pid()) -> {pid(), term()} | none.
holding_supervisor(Pid) ->
    Ancestors =
        case beamtalk_process_dictionary:read(Pid, '$ancestors') of
            {ok, List} when is_list(List) -> List;
            _ -> []
        end,
    first_holding([S || S <- lists:map(fun ancestor_pid/1, Ancestors), S =/= Pid], Pid).

-spec first_holding([pid() | undefined], pid()) -> {pid(), term()} | none.
first_holding([], _Pid) ->
    none;
first_holding([Sup | Rest], Pid) when is_pid(Sup), node(Sup) =:= node() ->
    case looks_like_supervisor(Sup) andalso ask_supervisor(Sup, which_children) of
        false ->
            first_holding(Rest, Pid);
        {ok, Children} ->
            case [Id || {Id, Child, _Type, _Mods} <- Children, Child =:= Pid] of
                [Id | _] -> {Sup, Id};
                [] -> first_holding(Rest, Pid)
            end;
        error ->
            {Sup, undefined}
    end;
first_holding([_ | Rest], Pid) ->
    first_holding(Rest, Pid).

-spec ancestor_pid(term()) -> pid() | undefined.
ancestor_pid(Pid) when is_pid(Pid) -> Pid;
ancestor_pid(Name) when is_atom(Name) -> whereis(Name);
ancestor_pid(_) -> undefined.

%% A `simple_one_for_one` child has no id: it is asked about by its pid.
-spec starts_again(pid(), term(), pid()) -> boolean() | null.
starts_again(Sup, Id, Pid) ->
    Key =
        case Id of
            undefined -> Pid;
            _ -> Id
        end,
    case ask_supervisor(Sup, {get_childspec, Key}) of
        {ok, {ok, #{restart := Restart}}} -> Restart =/= temporary;
        _ -> null
    end.

%% Resolve a textual `<0.X.Y>` pid (binary or string) to a live pid, or `error`
%% for a malformed string. `list_to_pid/1` raises `badarg` on a bad string, so
%% it is guarded.
-spec parse_pid(string() | binary() | beamtalk_string:t()) -> {ok, pid()} | error.
parse_pid({beamtalk_string, PidStr}) when is_binary(PidStr) ->
    %% BT-4173: pid strings from Beamtalk arrive tagged.
    parse_pid(binary_to_list(PidStr));
parse_pid(PidStr) when is_binary(PidStr) ->
    parse_pid(binary_to_list(PidStr));
parse_pid(PidStr) when is_list(PidStr) ->
    try
        {ok, list_to_pid(PidStr)}
    catch
        _:_ -> error
    end;
parse_pid(_) ->
    error.

%% Build the per-child inspection rows for a live supervisor pid. A worker pid
%% (no children) yields `[]`. Classification reuses the snapshot machinery so a
%% child supervisor is tagged `#beamtalkSupervisor`/`#otpSupervisor`, an actor
%% `#beamtalkActor`, and a foreign process `#otpProcess` — uniformly for static
%% and DynamicSupervisor children (which both come back through `which_children`).
%% Only the first `Limit` children that have a row are classified: the rest
%% are counted as a cut, never built (BT-5728).
-spec child_handle_rows(pid(), non_neg_integer() | infinity) ->
    {[#{binary() => term()}], boolean()}.
child_handle_rows(SupPid, Limit) ->
    Shown = [C || C <- safe_which_children(SupPid), has_child_row(C)],
    {Kept, Rest} =
        case Limit of
            infinity -> {Shown, []};
            _ when length(Shown) > Limit -> lists:split(Limit, Shown);
            _ -> {Shown, []}
        end,
    {[child_handle_row(C) || C <- Kept], Rest =/= []}.

%% Whether a child tuple is shown as a row: a running or restarting child is;
%% an `undefined` (not started) child or a malformed tuple is not.
-spec has_child_row(term()) -> boolean().
has_child_row({_Id, restarting, _Type, _Mods}) -> true;
has_child_row({_Id, Pid, _Type, _Mods}) when is_pid(Pid) -> true;
has_child_row(_Other) -> false.

%% One shown child tuple → its row. A `restarting` child has no pid; a running
%% child pid is classified and given a live handle.
-spec child_handle_row(tuple()) -> #{binary() => term()}.
child_handle_row({Id, restarting, _Type, _Mods}) ->
    Label = restarting_label(Id),
    #{
        <<"label">> => Label,
        <<"className">> => maybe_binary(restarting_class_name(Id)),
        <<"kind">> => <<"restarting">>,
        <<"pid">> => null,
        <<"registeredName">> => null,
        <<"childCount">> => 0,
        <<"isSupervisor">> => false,
        <<"handle">> => null
    };
child_handle_row({Id, ChildPid, Type, _Mods}) when is_pid(ChildPid) ->
    {Kind, BClass} = classify(ChildPid, Id, Type),
    IsSup = is_supervisor_kind(Kind),
    {Active, _Total} =
        case IsSup of
            true -> safe_child_counts(ChildPid);
            false -> {0, 0}
        end,
    RegName = registered_name(ChildPid),
    #{
        <<"label">> => child_label(BClass, RegName),
        <<"className">> => maybe_binary(class_name_of(BClass)),
        <<"kind">> => atom_to_binary(Kind, utf8),
        <<"pid">> => list_to_binary(pid_to_list(ChildPid)),
        <<"registeredName">> => maybe_binary(RegName),
        <<"childCount">> => Active,
        <<"isSupervisor">> => IsSup,
        <<"handle">> => child_handle(Kind, BClass, ChildPid)
    }.

%% A live, drillable handle for a child whose Beamtalk class is resolvable; `null`
%% for a foreign OTP process (no Beamtalk wrapper) so the row renders but is not
%% drillable. The handle tag mirrors `beamtalk_supervisor_announce:wrap_child/3`: a
%% supervisor child becomes `{beamtalk_supervisor, ...}`, anything else
%% `{beamtalk_object, ...}` — the exact shapes the Inspector already follows.
-spec child_handle(atom(), beamtalk_object() | nil, pid()) -> tuple() | null.
child_handle(_Kind, nil, _ChildPid) ->
    null;
child_handle(Kind, BClass, ChildPid) ->
    ClassName = class_name_of(BClass),
    Module = beamtalk_class_object:module(BClass),
    case is_supervisor_kind(Kind) of
        true -> {beamtalk_supervisor, ClassName, Module, ChildPid};
        false -> {beamtalk_object, ClassName, Module, ChildPid}
    end.

%% Display label: the Beamtalk class name, else the registered name, else a
%% generic "process" tag for an anonymous foreign child.
-spec child_label(beamtalk_object() | nil, atom() | nil) -> binary().
child_label(BClass, RegName) ->
    case class_name_of(BClass) of
        nil ->
            case RegName of
                nil -> <<"process">>;
                Name -> atom_to_binary(Name, utf8)
            end;
        ClassName ->
            atom_to_binary(ClassName, utf8)
    end.

%% The class-name atom of a Beamtalk class object, or `nil` for a foreign child.
-spec class_name_of(beamtalk_class_object:class_object() | nil) -> atom() | nil.
class_name_of(nil) ->
    nil;
class_name_of(Class) when ?IS_CLASS_OBJECT(Class) ->
    beamtalk_class_object:name(Class).

%% Best-effort behaviour-class atom for a restarting child id (a class atom when
%% the id names a Beamtalk class), or `nil`.
-spec restarting_class_name(atom() | term()) -> atom() | nil.
restarting_class_name(Id) when is_atom(Id) ->
    class_name_of(class_object(Id));
restarting_class_name(_) ->
    nil.

-spec restarting_label(atom() | term()) -> binary().
restarting_label(Id) when is_atom(Id) ->
    atom_to_binary(Id, utf8);
restarting_label(Id) when is_integer(Id) ->
    %% ADR 0135 §3: integer child ids (`withId: 3`).
    integer_to_binary(Id);
restarting_label(_) ->
    <<"restarting">>.

-spec maybe_binary(atom() | nil) -> binary() | null.
maybe_binary(nil) -> null;
maybe_binary(Atom) when is_atom(Atom) -> atom_to_binary(Atom, utf8).

-spec child_handles_dead_error(string() | binary() | beamtalk_string:t()) -> #beamtalk_error{}.
child_handles_dead_error(SupPidStr) ->
    beamtalk_error:new(
        stale_handle,
        'Inspector',
        children,
        beamtalk_error:chars_to_binary(
            io_lib:format("supervisor ~ts is not alive", [to_text(SupPidStr)])
        )
    ).

-spec child_handles_bad_pid_error(string() | binary() | beamtalk_string:t()) -> #beamtalk_error{}.
child_handles_bad_pid_error(SupPidStr) ->
    beamtalk_error:new(
        type_error,
        'Inspector',
        children,
        beamtalk_error:chars_to_binary(
            io_lib:format("not a valid pid: ~ts", [to_text(SupPidStr)])
        )
    ).

-spec to_text(string() | binary() | beamtalk_string:t()) -> binary().
to_text({beamtalk_string, Str}) when is_binary(Str) -> Str;
to_text(Str) when is_binary(Str) -> Str;
to_text(Str) when is_list(Str) -> list_to_binary(Str).

%%% ============================================================================
%%% Node construction
%%% ============================================================================

%% A non-supervisor node (worker / foreign process): no children, no strategy.
-spec leaf_node(pid(), pid() | nil, atom(), beamtalk_object() | nil) -> node_map().
leaf_node(Pid, ParentPid, Kind, BClass) ->
    #{
        ?BT_CLASS_TAG_KEY => 'SupervisionNode',
        pid => Pid,
        registeredName => registered_name(Pid),
        kind => Kind,
        behaviourClass => BClass,
        childCount => 0,
        strategy => nil,
        restartIntensity => nil,
        truncated => false,
        parent_pid => ParentPid,
        node => beamtalk_node:from_atom(node())
    }.

%% A supervisor node, carrying its live child count, configured strategy /
%% restart budget (Beamtalk supervisors only; `nil` for foreign), and the
%% truncation marker.
-spec supervisor_node(
    pid(),
    pid() | nil,
    atom(),
    beamtalk_object() | nil,
    non_neg_integer(),
    atom() | nil,
    map() | nil,
    boolean()
) ->
    node_map().
supervisor_node(Pid, ParentPid, Kind, BClass, ChildCount, Strategy, RestartIntensity, Truncated) ->
    #{
        ?BT_CLASS_TAG_KEY => 'SupervisionNode',
        pid => Pid,
        registeredName => registered_name(Pid),
        kind => Kind,
        behaviourClass => BClass,
        childCount => ChildCount,
        strategy => Strategy,
        restartIntensity => RestartIntensity,
        truncated => Truncated,
        parent_pid => ParentPid,
        node => beamtalk_node:from_atom(node())
    }.

%% Build the node for a child mid-restart (ADR 0092 §3): `pid => nil`, the
%% behaviour class derived from the child id where it names a Beamtalk class.
-spec build_restarting_node(atom() | term(), pid() | nil) -> node_map().
build_restarting_node(Id, ParentPid) ->
    BClass =
        case is_atom(Id) of
            true -> class_object(Id);
            false -> nil
        end,
    #{
        ?BT_CLASS_TAG_KEY => 'SupervisionNode',
        pid => nil,
        registeredName => nil,
        kind => restarting,
        behaviourClass => BClass,
        childCount => 0,
        strategy => nil,
        restartIntensity => nil,
        truncated => false,
        parent_pid => ParentPid,
        node => beamtalk_node:from_atom(node())
    }.

%% Resolve a supervisor's configured `{Strategy, RestartIntensity}` (public,
%% stable: ADR 0092 §3). Configuration is per instance (ADR 0135 §2): the
%% values are the ones this supervisor's `init/1` read from the instance and
%% recorded in its process dictionary (`beamtalk_supervisor:configured_flags/1`),
%% so the snapshot never runs user code or messages a class process. A
%% `DynamicSupervisor` reports `simpleOneForOne`. `restartIntensity` is the
%% configured `#{maxRestarts, window}` budget — never a per-child restart
%% *count* (deliberately out of scope, ADR §3). Foreign supervisors (no
%% Beamtalk class), and Beamtalk supervisors started before ADR 0135, report
%% `{nil, nil}`.
-spec supervisor_config(atom(), pid()) -> {atom() | nil, map() | nil}.
supervisor_config(beamtalkSupervisor, Pid) when is_pid(Pid) ->
    case beamtalk_supervisor:configured_flags(Pid) of
        {ok, #{strategy := Strategy, maxRestarts := Max, restartWindow := Window}} ->
            {Strategy, #{maxRestarts => Max, window => Window}};
        undefined ->
            {nil, nil}
    end;
supervisor_config(_Kind, _Pid) ->
    {nil, nil}.

%%% ============================================================================
%%% Roots / `from:` helpers
%%% ============================================================================

%% Extract the root pid from a `from:` argument — a raw pid or a Beamtalk
%% `Supervisor` handle (`{beamtalk_supervisor, _, _, Pid}`). Anything else is a
%% type error (the type checker rejects it statically; this is the runtime
%% defence for untyped/FFI input).
-spec root_pid(term()) -> {ok, pid()} | error.
root_pid(Pid) when is_pid(Pid) ->
    {ok, Pid};
root_pid({beamtalk_supervisor, _Class, _Module, Pid}) when is_pid(Pid) ->
    {ok, Pid};
root_pid(_) ->
    error.

%% Build the structured `#beamtalk_error{}` returned by `from/1,2` for a dead
%% root (`stale_handle`) or a wrong-type root (`type_error`).
-spec from_error(atom(), binary()) -> #beamtalk_error{}.
from_error(Kind, Hint) ->
    beamtalk_error:new(Kind, 'ProcessNavigation', 'from:', Hint).

%% `from/1,2` walks this node's processes only: a root on `Node` is refused.
-spec remote_root_error(node()) -> #beamtalk_error{}.
remote_root_error(Node) ->
    Hint = beamtalk_error:format_text(
        "from: works on the local node only, and the root process is on ~ts; "
        "use ProcessNavigation on: for that node's own tree",
        [Node]
    ),
    beamtalk_error:with_details(from_error(unsupported_operation, Hint), #{node => Node}).

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

%% Guarded `count_children`: the cheap child counts (does not copy the child
%% list out of the supervisor). Returns `{Active, Total}` — `Active` is the live
%% child count (`childCount`), `Total` is the full child-spec count that bounds
%% the `which_children` copy cost (the cap metric). `{0, 0}` on any failure or a
%% non-supervisor. Probes the process dictionary first so a non-supervisor is
%% never sent the call.
-spec safe_child_counts(pid()) -> {non_neg_integer(), non_neg_integer()}.
safe_child_counts(Pid) ->
    case looks_like_supervisor(Pid) of
        false ->
            {0, 0};
        true ->
            try gen_server:call(Pid, count_children, ?WHICH_CHILDREN_TIMEOUT) of
                Counts when is_list(Counts) ->
                    Active = proplists:get_value(active, Counts, 0),
                    Specs = proplists:get_value(specs, Counts, Active),
                    {Active, max(Active, Specs)};
                _ ->
                    {0, 0}
            catch
                _:_ -> {0, 0}
            end
    end.

%% Guarded `which_children`: returns the child list for a supervisor, or `[]`
%% for a worker pid, a dead/wedged supervisor, or any other failure
%% (best-effort walk). Probes the process dictionary first so a non-supervisor
%% is never sent the `which_children` call (which it would never answer), then
%% issues the documented supervisor request with a bounded timeout so a busy
%% supervisor cannot wedge the snapshot.
-spec safe_which_children(pid()) -> [tuple()].
safe_which_children(Pid) ->
    case looks_like_supervisor(Pid) of
        false ->
            [];
        true ->
            case ask_supervisor(Pid, which_children) of
                {ok, Children} -> Children;
                error -> []
            end
    end.

%% One documented supervisor request with a bounded timeout, to a process known
%% to be a supervisor.
-spec ask_supervisor(pid(), which_children | {get_childspec, term()}) -> {ok, term()} | error.
ask_supervisor(Sup, Request) ->
    try
        {ok, gen_server:call(Sup, Request, ?WHICH_CHILDREN_TIMEOUT)}
    catch
        Class:Reason ->
            ?LOG_DEBUG("process navigation: a supervisor did not answer", #{
                pid => Sup,
                request => Request,
                error_class => Class,
                reason => Reason,
                domain => [beamtalk, runtime]
            }),
            error
    end.

%% The Beamtalk class object for a class name atom, or `nil` when the class is
%% not loaded (foreign processes, or a child id that is not a Beamtalk class).
-spec class_object(atom() | nil) -> beamtalk_object() | nil.
class_object(nil) ->
    nil;
class_object(ClassName) when is_atom(ClassName) ->
    case beamtalk_class_registry:ensure_class(ClassName) of
        undefined -> nil;
        Pid when is_pid(Pid) -> beamtalk_class_object:new(ClassName)
    end;
class_object(_) ->
    nil.

%% The Beamtalk class name for an actor pid, read from the `'$beamtalk_actor'`
%% process-dictionary marker planted by every actor's `init/1`.
%% Delegates to the canonical `beamtalk_actor_registry:pid_class_name/1`.
-spec actor_class_name(pid()) -> atom() | nil.
actor_class_name(Pid) ->
    beamtalk_actor_registry:pid_class_name(Pid).

%% The registered name of a pid, or the Beamtalk `nil` atom when unregistered
%% or dead.
%% Delegates to the canonical `beamtalk_actor_registry:registered_name_for_pid/1`.
-spec registered_name(pid()) -> atom() | nil.
registered_name(Pid) when is_pid(Pid) ->
    beamtalk_actor_registry:registered_name_for_pid(Pid).
