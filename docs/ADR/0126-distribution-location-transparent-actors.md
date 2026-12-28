# ADR 0126: Distribution and Location-Transparent Actors

## Status
Implemented (2026-09-24) — accepted 2026-09-22; Phases 0–7 shipped under Epic BT-3577 (all done); the BT-3633 `Node` introspection amendment landed 2026-09-29; the BT-5193 amendment (heal conflicts, version skew, cross-host releases) was accepted 2026-11-25; the BT-5729 amendment (no cross-host clock comparison, a held name is announced) 2026-12-04.

The Phase 0.5 wire-check spike (BT-3579; see
Implementation and the Amendment section) confirmed four of this ADR's five
load-bearing runtime assumptions (with API corrections) and found one
(non-local return across a remote block invocation, §5.5) did not hold at
the time. That gap was fixed as BT-3582 (done), and Phases 1–7 were then
implemented against the corrected ADR as BT-3598–BT-3605 under Epic BT-3577.

> **Amended by [ADR 0150](0150-actor-registry-off-the-start-path.md) (2026-11-16, BT-4953).** `local_actors/0` and `local_actor_at/1` are scans of actor markers, not reads of the deleted actor list. The class of a bare local pid is its marker (`lookup_class/1`), and a missing marker gives `unknown`; there is no registry row to be missing. `actor_started_at/1` returns a value for compiled actors, because every generated `init/1` writes `'$beamtalk_actor_started_at'`, so the `global` tie-break of §4 no longer falls back to a random exit name.

## Implementation Tracking

**Epic:** BT-3577
**Issues:** BT-3578 (Phase 0, done), BT-3579 (Phase 0.5 spike, done — see
Amendment), BT-3582 (the NLR-relay bug the spike found, done), BT-3598
(Phase 1, done), BT-3599 (Phase 2, done), BT-3600 (Phase 3a — wire codec,
done), BT-3601 (Phase 3b — wire integration, done), BT-3613 (Phase 3c —
codegen wire-tag decode, done), BT-3602 (Phase 4, done; BT-3575's
`Beamtalk shapeManifest` landed first), BT-3603 (Phase 5, done), BT-3604
(Phase 6, done), BT-3605 (Phase 7 — tooling, docs, e2e, done).
**Status:** Implemented (2026-09-24) — Epic BT-3577 done

## Context

### Problem statement

Distribution is BEAM's defining capability, and no Smalltalk has ever had it
natively. Beamtalk actors are already `gen_server` processes, so a remote
actor is *physically* one `gen_server:call` away — but the language has no
notion of a node, of spawning or finding an actor on another node, or of what
happens when two nodes disagree about a class. Today the only way in is FFI:

```beamtalk
Erlang erlang node                        // => the current node atom
(Erlang net_adm) ping: #'worker@host'     // => #pong — and now what?
```

Every prerequisite this ADR needs has landed, and each one explicitly left the
cross-node question open for this ADR (BT-3527):

| ADR | What it gives | What it deferred to BT-3527 |
|-----|---------------|-----------------------------|
| 0103 Sendability | Static tiers: `Sendable`, `SendableRef`, `HandleScoped(#process \| #node)`, `Unknown` | "remote-node grading of `#node` scopes (blocked on a future cluster-registration ADR)" (0103 L20, L170-173) |
| 0104 Typed actor protocols | Sends type like method calls | Nothing — "Cross-node calls type the same as local (location transparency preserved)" (0104 L168) |
| 0079 Named registration | `spawnAs:`, `named:`, reserved names — **local** `erlang:register` only | "must leave room for future cluster-wide (`global`) and pluggable (`{via, Mod, Term}`) registration" (0079 L47) |
| 0123 Versioned state | `shapeVersion:`, `migrateFromVN:`, the `{beamtalk_shape, Class, Vsn, Fields}` envelope, `pack/1`/`unpack/1` | "Whether cross-node *messages* are wrapped, or versions negotiated per class at connect time, is BT-3527's decision" (0123 L515-539) |
| 0125 OTP releases | Always-on loopback distribution; `unpack_strict/1` → `shape_version_ahead`; `shapes.json` / `Beamtalk shapeManifest` | "this ADR *defines* `unpack_strict/1`; BT-3527 implements it" and "BT-3527 uses [the manifest] to negotiate per class at connect time" (0125 §3.4) |
| 0124 Slots | `late` slots are absent map keys until assigned | "an unassigned `late` slot travels as absent" (0124 §8) |
| 0093 Announcements | `SystemAnnouncer`, typed `Announcement` subclasses | netsplits and multi-node clusters deferred (0093 L161-185) |
| 0069 Observability | Propagated context rides in every sync message | — |

This ADR closes those loops for a deliberately small v1: **what Erlang `dist`
plus `global` give for free, made safe and typed.**

### Current state

**Actor references.** An actor is `#beamtalk_object{class, class_mod, pid}`
where `pid :: pid() | {registered, atom()}` (`runtime/apps/beamtalk_runtime/include/beamtalk.hrl:35-42`).
A raw pid already works across nodes. A `{registered, Name}` ref resolves via
local `whereis/1` on every send, so a registered ref shipped to another node
silently resolves against *that* node's registry.

**Sends are not remote-safe.** Every send path in `beamtalk_actor.erl` guards
with `is_process_alive(ActorPid)` (lines 599, 712, 749, 793, 899, 1003), which
raises `badarg` for a remote pid. `lookup_class/1` read the local
`beamtalk_instance_registry` ETS table (line 1339; since replaced by the actor marker, ADR 0150) and returned `unknown` for a
remote pid. The exit mapping (lines 952-965) has no `nodedown`/`noconnection`
case: a partition falls into the catch-all and is reported as `actor_dead`,
which is false — the actor may be alive on the far side. BT-2530 already fixed
the same `is_process_alive` bug in announcements with a
`node(Pid) =:= node()` guard (`beamtalk_announcements.erl:621`
`subscriber_alive/1`); the inspector has its own `node(Pid) =/= node()` clause
(`beamtalk_inspector.erl:261`).

**Spawn.** Unnamed `spawn`/`spawnWith:` use `gen_server:start` — **unlinked**
in the common case (`safe_spawn/2`, `beamtalk_actor.erl:437`). Named spawn
stays linked (`safe_spawn_named/3`). Supervisor children use `start_link`.

**Blocks** compile to local Core Erlang `fun`s (`crates/beamtalk-codegen/src/core_erlang/blocks.rs:307`).
A local fun is callable on another node only if the defining module is loaded
there **at the same version** (Erlang checks the module's MD5/unique id);
otherwise the call raises `badfun` (or `undef` if the module is absent).

**Handles.** Native objects are maps tagged `'$beamtalk_class'`. `Ets` is
`#{'$beamtalk_class' => 'Ets', table => Name}` — a named table that exists on
one node only. `Ets`, `AtomicCounter` and `Timer` are ADR 0103's `#node`
*candidates* but carry no `handleScope:` declaration, so their tier is
`Unknown` and they are silent everywhere. `Subscription` is `#node` via the
builtin table (`sendability.rs:153-170`).

**Distribution is on, loopback-only.** ADR 0125 §1.6: releases run
`-sname` with `inet_dist_use_interface {127,0,0,1}`; workspaces start with
`-sname`/`-name` and a per-workspace cookie passed via `-args_file`
(`startup_command.rs:70-94`). ADR 0058 L83: the workspace cookie is **both**
the WebSocket auth token and the distribution cookie — "a valid cookie = full
RCE". ADR 0091/0125: remote attach **must** use TLS distribution or a tunnel,
"never a `-name` on a routable interface". The ADR 0097 attach front connects
as a *hidden* node (`:net_kernel.start/2` with `hidden: true`, BT-3616; see
§9 item 5) via `:rpc.call`, with short names over plain TCP, so it cannot
attach to a `RELEASE_DISTRIBUTION=tls` node and refuses one with a clear error
(BT-5729).

**Propagated context** (ADR 0069) travels inside every sync message as
`{Selector, Args, PropCtx}`; `restore_propagated_ctx/1` ignores unknown keys,
and the deadlock-detection `call_stack` is a list of pids — both already
node-agnostic.

### Constraints

1. **Location transparency is already promised** by ADR 0104 — a remote send
   must type-check identically to a local one.
2. **Local sends must not get slower.** Anything wire-related is paid only
   when the peer is on another node.
3. **Version skew is real**: ADR 0125 makes rolling upgrades a supported
   deployment, so a cluster routinely contains two releases.
4. **Security posture must not regress**: loopback-only by default, cookie =
   RCE, TLS required off-host (ADR 0020, 0058, 0091, 0125).
5. **No duplicate implementations**: the remote-pid liveness check, the
   envelope, and the reserved-name list each already exist once; this ADR
   routes through them.
6. **Out of scope for v1**: actor migration between nodes, distributed
   persistence, consensus, sharding, virtual actors, cross-node supervision.

## Decision

### 1. Scope of v1

| In v1 | Out of v1 (future ADRs) |
|-------|-------------------------|
| `Node` value object: identity, connect, list, ping | Actor migration (move a live actor to another node) |
| Remote spawn (`spawnOn:`, `spawnWith:on:`, `spawnAs:on:`) | Distributed persistence / replicated state |
| Remote named lookup (`named:on:`) | Consensus, leader election beyond `global` |
| Opt-in cluster-unique names (`scope: #global`, OTP `global`) | Process groups / cluster pub-sub (`pg`) |
| Remote sync send, cast, async send — unchanged syntax | Sharding, virtual actors (Orleans-style) |
| Wire versioning (ADR 0123 envelope + ADR 0125 strict unpack) | Rename-aware envelope resolution (ADR 0123 known issue) |
| Cluster events: `NodeUp`, `NodeDown`, `NodeShapeSkew` | Cross-node supervision trees |
| Failure mapping: `node_down`, `remote_code_mismatch` | Cluster formation/discovery (libcluster-style strategies) |
| Remote supervision-tree introspection | Separate cookie vs. WebSocket secret (ADR 0058 hardening) |
| | Owner-monitored remote spawn (stop the actor when its spawner dies) |

The rule of thumb: **if Erlang `dist` + `global` does it for free, v1 exposes
it; if it needs new distributed state, it is out.**

### 2. `Node` — a first-class value object

`Node` is a `sealed typed Value subclass:` wrapping the node atom. It is a
**value, not a proxy**: two `Node`s are equal iff their names are equal, a
`Node` is `Sendable` (an atom), and creating one never touches the network.
All effectful operations route to `net_kernel`/`erlang` from the calling
process; there is no per-node process to crash or leak.

```beamtalk
sealed typed Value subclass: Node
  field: name :: Symbol

  /// The node this code is running on.
  class current -> Node => ...

  /// A Node value for `aName`. Pure: validates the `name@host` shape only.
  class named: aName :: Symbol -> Result(Node, Error) => ...

  /// Visible nodes this node is connected to (hidden nodes excluded).
  class connected -> List(Node) => ...

  /// Establish a connection. Applies the §9 host policy.
  connect -> Result(Node, Error) => ...

  disconnect -> Boolean => ...
  isConnected -> Boolean => ...
  isCurrent -> Boolean => ...

  /// `net_adm:ping/1` — true iff the node answered (and is now connected).
  ping -> Boolean => ...

  /// The remote node's shape manifest (ADR 0125 §3.4), fetched via erpc.
  shapeManifest -> Result(Dictionary, Error) => ...
```

`Pid` and `Actor` gain a `node` accessor, and `Actor` gains `isRemote`:

```beamtalk
counter node            // => a Node
counter isRemote        // => false
counter pid node        // => a Node  (Pid>>node, erlang:node/1)
```

**REPL session:**

```beamtalk
> Node current
// => Node(dev@localhost)
> worker := (Node named: #'worker@localhost') unwrap
// => Node(worker@localhost)
> worker connect
// => Result ok: Node(worker@localhost)
> Node connected
// => #(Node(worker@localhost))
> (Node named: #nohost) unwrap
// => raises: #beamtalk_error{kind = invalid_node_name, hint = "expected name@host"}
```

`Node named:` returns a `Result` because a malformed name is an expected
failure (ADR 0060); `connect` returns a `Result` because an unreachable node is
an expected failure. `ping` returns `Boolean` to match `net_adm:ping/1`'s
common use as a probe.

Node monitoring is **not** a method: it is `SystemAnnouncer` subscription
(§8). A per-caller `monitor_node/2` would duplicate what the announcement
substrate already does with better lifecycle management.

### 3. Remote spawn and lookup

Every local spawn/lookup selector gains an `on:` variant. Syntax, return types
and error kinds mirror the local forms exactly; the only additions are the
network failures.

| Local (today) | Remote (this ADR) | Returns |
|---------------|-------------------|---------|
| `Counter spawn` | `Counter spawnOn: node` | `Result(Self, Error)` |
| `Counter spawnWith: args` | `Counter spawnWith: args on: node` | `Result(Self, Error)` |
| `Counter spawnAs: #c` | `Counter spawnAs: #c on: node` | `Result(Self, Error)` |
| `Counter spawnWith: args as: #c` | `Counter spawnWith: args as: #c on: node` | `Result(Self, Error)` |
| `Counter named: #c` | `Counter named: #c on: node` | `Result(Self, Error)` |
| `Actor allRegistered` | `Actor allRegisteredOn: node` | `Result(List(Actor), Error)` |

Remote spawn returns `Result` even where local `spawn` returns `Self`, because
"the node is down" or "the class is not loaded there" are expected failures,
not programming errors (ADR 0060 rule). Error kinds added:

- `node_down` — node unreachable (connect failed or `noconnection`)
- `class_not_found` (existing kind) — the class is not loaded on the target node
- `shape_version_ahead` (ADR 0125) — the `spawnWith:` args carry a Value newer
  than the target node understands

```beamtalk
worker := (Node named: #'worker@localhost') unwrap
c := (Counter spawnOn: worker) unwrap
c increment              // => 1   — gen_server:call to a remote pid
c node                   // => Node(worker@localhost)
c isRemote               // => true

(Counter spawnAs: #hits on: worker) unwrap
hits := (Counter named: #hits on: worker) unwrap
hits increment           // => 1
```

**Implementation shape.** `spawnOn:` is an `erpc:call(Node,
beamtalk_actor, remote_spawn, [Class, WireArgs, NameOrUndefined], Timeout)`.
The spawn runs on the target node through the *existing* `safe_spawn/2` /
`safe_spawn_named/3` entry points — which is why initialisation,
`initialize`, reserved-name checks (ADR 0079 `reserved_name/1`) and
`ActorSpawned` announcements behave identically; they fire on the node where
the actor lives. The class is resolved **by name on the target node**; the
caller's module is never shipped. `spawnWith:on:` arguments are encoded by the
wire encoder (§5.1) — remote spawn never ships raw, unversioned args.

`safe_spawn_named/3` links the new actor to its caller (`start_link_and_await`),
and under `erpc` the caller is erpc's short-lived worker process, which exits
with a non-`normal` reason carrying the result — a linked, non-trapping actor
would die the moment `remote_spawn` returned. `remote_spawn` therefore
**unlinks immediately after a successful start**, exactly as the class-method
path `do_class_self_named_spawn/6` already does for named class-side spawns.
The Phase 0 spike (see Implementation) pins this with a two-node test before
anything else is built on it.

**Confirmed by the Phase 0.5 spike (BT-3579)**, both directions: with the
unlink, the actor survives the erpc worker's exit; without it, the actor
reliably dies — so the non-`normal`-exit-reason claim above holds. One
correction: `safe_spawn_named/3` itself is not `-export`ed, so `remote_spawn`
(like `do_class_self_named_spawn/6` today) must go through the public
`beamtalk_actor:'spawnAs'/3` wrapper, not the private function this section
names. See the Amendment (Phase 0.5 findings) section.

`named:on:` runs its class check on the target node (an `erpc` call to the
existing `named/2` lookup there, which reads the `'$beamtalk_actor'` marker
via the local-only `process_info/2`), then returns a
`{registered, Name, Node}` ref.

**Remote spawn is not idempotent.** If the `erpc` call times out *after* the
spawn succeeded on the far side, the caller sees `timeout` and the actor is
running unowned. Callers that must not duplicate should use a named spawn
(`spawnAs:on:`), whose retry fails with `name_registered` and can then be
resolved with `named:on:`.

**Linking and supervision.** A remotely spawned actor is **never linked to the
caller**, named or not. A link across a node boundary turns every partition
into a crash of the caller (`noconnection` exit), which is the opposite of
what a v1 user expects. The actor is exactly as supervised as a local
`spawn`: not at all — and, unlike a local REPL spawn, the caller's workspace
does not track it (its `ActorSpawned` fires on the remote node), so a remote
actor outlives the session that created it until something stops it. That is
the honest cost of "unlinked"; an opt-in owner monitor (the remote side
monitors the spawner and stops the actor on `DOWN`, reason `noconnection`
excluded) is listed as future work rather than guessed at here. Supervised actors on node B are started by node B's own
supervision tree — its release's `[application] supervisor` (ADR 0125) or a
class method invoked remotely — and then *found* with `named:on:` or
`scope: #global`. Cross-node supervision (a supervisor on A owning a child on
B) is rejected; see Alternatives.

**Registered refs are node-qualified on the wire.** A ref created by
`named:on:` carries `pid = {registered, Name, Node}` and sends to it address
`{Name, Node}` (the native `gen_server` form). A local `{registered, Name}` ref
that is sent to another node is rewritten to `{registered, Name, node()}` by
the wire encoder (§5), so it keeps resolving against **its origin node**
rather than silently re-resolving against the receiver's registry. The
`pid` field type widens to
`pid() | {registered, atom()} | {registered, atom(), node()} | {global, atom()}`.

A sync send to a `{registered, Name, Node}` ref on another node is one
network round trip, a `gen_server:call({Name, Node}, …)` with the wire
envelope, and a cast is a single one-way message to `{Name, Node}`
(BT-5271). The call's own exit gives the §7.1 errors: `noproc` is
`no_such_process` and a lost connection is `node_down`. A node that has gone
silent without dropping the connection is a `timeout` once the call's
timeout runs out, as for a remote pid. `isRegistered` and `registeredName`
are answered by the ref alone. `isAlive` and the selectors answered from the
pid in the caller (`kill`, `pid`, `monitor`, `onExit:`, `stop`, `stopWith:`,
`isRemote`, …) still resolve the name on `Node` first, as does a sync send
made inside a call chain that already holds a pid on `Node`, so the
call-stack deadlock check still sees its target, and any send while actor
dispatch events are on (ADR 0069; `Tracing enable` turns them on), so it is
observed with the actor's pid like any other send.

### 4. Cluster-unique names (opt-in `global`)

Node-local names are the default and stay the default. A cluster-unique name
is requested explicitly with a `scope:` keyword:

```beamtalk
leader := (Scheduler spawnAs: #scheduler scope: #global) unwrap
// on any node in the cluster:
s := (Scheduler named: #scheduler scope: #global) unwrap
s tick
```

| Selector | Backing | Returns |
|----------|---------|---------|
| `spawnAs: name scope: #global` | `gen_server:start({global, Name}, …)` | `Result(Self, Error)` |
| `spawnWith: args as: name scope: #global` | same | `Result(Self, Error)` |
| `named: name scope: #global` | `global:whereis_name/1`, class check | `Result(Self, Error)` |
| `spec withName: name scope: #global` | `SupervisionSpec` child registered `{global, Name}` | `SupervisionSpec` |
| `scope: #local` | identical to the existing selectors | — |

The scope symbols are the ones ADR 0079 reserved for exactly this ("Future:
`Counter spawnAs: #counter scope: #global` / `Actor named: #counter scope:
#global` / `spec withName: #counter scope: #global`", 0079 § Scope), and they
match OTP's own `{local, Name}` / `{global, Name}` vocabulary. The
`SupervisionSpec` form matters: it is how a **supervised** actor on node B
becomes findable cluster-wide (§3). Any other scope symbol is
`#beamtalk_error{kind = type_error}`; `{via, Mod, Term}` stays reserved for a
future pluggable-registry scope.

`global` names go through the **same** `reserved_name/1` check as local names
(ADR 0079; the blocklist already contains `global_name_server`,
`global_group`, `net_kernel`, `rex`). Refs carry `{global, Name}` and resolve
via `global:whereis_name/1` per send, like registered refs.

**Registration is bounded (BT-5192).** `global:register_name/3` waits for
`global`'s cluster-wide lock for as long as another holder keeps it (another
registration, a `global:trans/2`, a partition-heal name sync). The start
waits at most 5000 ms for it (application env `global_register_timeout_ms`).
On timeout the just-started actor is stopped (gracefully for up to 5000 ms,
then killed) and `spawnAs:scope: #global` answers
`#beamtalk_error{kind = timeout}` with the name in `details`; a registration
`global` completes after that is dropped, since its process has exited, and a
new start of the same name that meets that dead holder waits for `global` to
drop it and retries once. A supervised `withName:scope: #global` child whose
registration times out is `ignore`d with a logged warning, like one whose name
is held on another node, so it does not spend restart intensity.

**Partition heal.** When a netsplit heals with the same global name on both
sides, `global` calls the registration's resolve function. OTP's default
(`random_exit_name/3`) kills the loser with `exit(Pid, kill)` — `terminate/2`
never runs and the only observable reason is `killed`. Beamtalk registers
with its own resolver, `beamtalk_actor:resolve_global_conflict/3`: it keeps one
registrant (the older, by start time, falling back to `random_exit_name`'s
choice) and **stops** the other with `gen_server:stop(Loser,
{shutdown, global_name_conflict}, Timeout)`, so the losing actor's
`ActorStopped` announcement carries `reason: #globalNameConflict` and its
`terminate` runs. User-supplied resolvers are future work. The fallback and
the supervised loser are amended by the Amendment (BT-5193) section. **The
start-time comparison is withdrawn by the Amendment (BT-5729):** the resolver
no longer compares start times across hosts; it keeps the pid on the
lower-named node. The start-time paragraphs below describe the marker, which
is still written, and the behaviour before BT-5729.

**The start time (BT-4937).** The age is the `'$beamtalk_actor_started_at'`
process-dictionary key (`erlang:system_time(microsecond)`), read with
`actor_started_at/1`, over `erpc` when the candidate is on the other node. It
is written by the **generated** `init/1` of the leaf class, once, in the same
`__skip_initialize__`-guarded branch as the `'$beamtalk_actor'` marker (so a
parent's `init/1`, called as a state-building helper, never overwrites it). It
is written for every compiled actor, whatever its scope, because scope is a
spawn-time choice made after `init/1` has run. Every start path goes through
that `init/1`: plain `spawn`, `spawnMonitored`, `spawnMonitoredAsync`,
supervised children and named children (local and global).

`native:` actors (ADR 0056) have no generated `init/1`: their process is the
backing module's own, and a key can only be written from inside the process.
They can be registered `#global`, so the runtime writes the key for them
(BT-4956), on the path it owns: `beamtalk_actor:register_native_started/2`, the
one place a started native actor is registered under a global name (plain
`spawnAsGlobal`, named supervised children and `spawn_named_*` all reach it
through `safe_start_native`). Just before `global:register_name/3` it runs a
`sys:replace_state/3` whose fun, executing inside the backing `gen_server`,
puts `'$beamtalk_actor_started_at'` (and leaves the state unchanged). So the key
exists before the name can conflict, and no backing-module author writes any
code. The write is skipped if the backing module already wrote the key, and only
`global` pays for it: anonymous and `local` native starts, which the resolver
never reads, do not. The cost is one system-message round trip, about 4 us
against about 210 us for a whole global native start (single scheduler, measured
in the PR). A backing process that does not answer the system message within a
second stays untimed until it drains its queue; until then it behaves as before
BT-4956. It is written at registration, not at `init/1`, so it is a few
microseconds later than the process's true start; that is far below the
resolution at which two registrants of one name are ordered.

OTP's `random_exit_name/3`, the fallback, is not random: it keeps the pid on
the node with the lower name, and on the same node its second argument. Before
BT-4937 it decided every compiled-actor conflict, so the "older registrant"
rule above did not hold.

**One side has no start time.** This happens in a rolling upgrade (ADR 0125),
when a node still on a runtime older than BT-4937 or BT-4956 started one of the
candidates (that node can still answer the read, it just finds no key). A peer too old to answer the read at all is a different
case, covered below. The side that has a start time is kept
and the other is stopped. The alternative, falling back to `random_exit_name/3`
whenever either time is missing, would decide by node name for the whole
upgrade window; keeping the side with a time is the only choice that is
decided by a fact about the actors. A side that is older but untimed can lose
to a younger timed one, which is accepted: it is bounded by the upgrade window,
and the loser is stopped gracefully, not killed. If neither side has a time,
`random_exit_name/3` decides, as before.

"Has no start time" means the read succeeded and found no key. A read that
*failed* (an `erpc` timeout, `noconnection`, or a peer too old to export the
read function) is reported as `unreachable`, not `undefined`, and always takes
the `random_exit_name/3` fallback: it is a fact about the network, not about the
actor, and it is most likely during the very partition heal this resolver runs
in. Treating it as "no start time" would make the local candidate win every
time the remote read failed, even when the remote actor is the older one.

**Mesh side effects.** `global` keeps a fully connected mesh, and OTP 25+
enables `prevent_overlapping_partitions` by default: on partial connectivity
`global` actively disconnects nodes to restore a consistent view. Users of
`scope: #global` will observe `NodeDown` events caused by `global` itself, not
by the network; the language docs say so.

`pg` process groups are **not** in v1 — they are a pub/sub/membership feature,
not a lookup feature, and belong with a future "cluster announcements" ADR.

The runtime's own internal groups (`beamtalk_classes` for class enumeration,
`beamtalk_repl_shells` for class-removed notices, the spawn-family supervisor
instances) are **node-local** (BT-5192). `pg` synchronises a scope with the
scope of the same name on every connected node, sending the whole membership
at connect and every later join and leave, so a group in the default scope
costs O(members × peers) memory and connect-time sync even when nothing reads
another node's members. The class and supervisor-instance groups therefore
live in a scope whose name is unique to the VM (`beamtalk_local_pg`, BT-5729),
which no peer runs and so nothing replicates. `beamtalk_repl_shells` stays in
the default scope (a workspace has a handful of shells, not one member per
class) and is read with `pg:get_local_members/1`. Every read is node-local:
class enumeration (`all_classes`, `live_class_entries`,
`user_classes` and what is built on them — browse, the shape manifest,
`project_class_names`) lists only this node's classes and makes no remote call,
and a class removed on one node is not announced to another node's REPL shells,
where that class is still loaded. A class object that crosses a node is
resolved by name on the receiving node (§5), never through a peer's class
process.

### 5. The wire: what crosses a node boundary, and how

#### 5.1 Wrap on remote send only

When the target of a send is on another node, the sender encodes the payload
through a single new module, `beamtalk_wire`, and sends a **tagged wire
message** instead of the local form. Sync and cast sends are covered; a remote
async send is **not supported** (see the Amendment (BT-4989) section):

| Send kind | Local message (unchanged) | Remote message |
|-----------|---------------------------|----------------|
| sync (`.`) | `{Selector, Args, PropCtx}` via `gen_server:call` | `{'$beamtalk_wire', 1, call, Selector, WireArgs, PropCtx}` |
| async (Future) | `{Selector, Args, FuturePid, PropCtx}` via `gen_server:cast` | none: `beamtalk_actor:async_send/4,5` raises `unsupported_operation` for a remote target (BT-4989) |
| cast (`!`) | `{cast, Selector, Args, PropCtx}` via `gen_server:cast` | `{'$beamtalk_wire', 1, cast, Selector, WireArgs, PropCtx}` |

| Result path | Encoded when |
|-------------|--------------|
| sync reply (`{ok, R}` / `{error, E}`) | callee side, `node(FromPid) =/= node()` |
| future resolution (`beamtalk_future:resolve/2`) | callee side, `node(FuturePid) =/= node()` (only a future the callee was handed some other way; see the Amendment (BT-4989) section) |

"Remote" is decided by `node(Pid) =/= node()` at send time (for
`{registered, N, Node}` / `{global, N}` refs, by the resolved node). This is
one comparison on the local path — constraint 2 holds.

**`beamtalk_wire:encode/1` / `decode/1` are a full term walk**, not a call to
`pack/1` (which accepts one tagged instance and recurses only into fields
*declared* as Value types). The walk descends lists, tuples and maps —
including the `'data'` of `Array` and `Dictionary` entries, so `c addAll:
{money1. money2}` ships two envelopes, not two raw maps — and dispatches on
each tagged map's **runtime class** (`beamtalk_tagged_map:class_of/1` → class
kind, via the class registry):

| Term the walk meets | Encoded as |
|---------------------|------------|
| `Value`-kind instance | ADR 0123 envelope via `pack_wire/1` (§5.4), recursively |
| builtin tagged map (`Array`, `Dictionary`, `String`, `Set`, …) | same builtin shape, contents walked |
| `Object`-kind instance with `handleScope:` (or builtin `HandleScoped`) | **rejected**: `not_serialisable` naming the path |
| `Object`-kind instance without `handleScope:` (`Unknown`) | passed as a raw term |
| Exception / `#beamtalk_error{}` | passed as a raw term (records of runtime-owned shape, BT-3528) |
| actor `#beamtalk_object{}` | kept; `{registered, Name}` rewritten to `{registered, Name, node()}` (§3) |
| **class object** `#beamtalk_object{}` (a class gen_server pid) | rewritten to a by-name class reference `{'$beamtalk_class_ref', ClassName}`, resolved on the **receiving** node's class registry on decode — so a class object that crosses a node is that node's class of the same name, never a remote class process |
| NLR tuple (`?IS_NLR`, `{'$bt_nlr', Token, Value, State}`) | `Value` walked; `State` passed as a raw term — it is the *defining method's* actor state and returns to the node that owns it |
| fun (block), pid, port, ref, other | raw term |

`decode/1` is the inverse walk, calling
`beamtalk_shape_migration:unpack_strict/1` at each envelope (which is
per-envelope, as ADR 0125 §3.4 requires) and resolving class refs. The walk
is bounded by the same depth cap as `pack/1` (`MAX_PACK_DEPTH`) and is the
cost the remote path pays (see Consequences).

**Encode failures on the callee side** never crash the callee. If a reply
cannot be encoded (the method returned an `Ets`, say), the callee replies
`{error, #beamtalk_error{kind = not_serialisable, selector = S}}` instead; the
method's state change stands, exactly as if it had raised after mutating.

The receiving actor's `handle_call`/`handle_cast` prelude recognises the
`'$beamtalk_wire'` tag, decodes, and dispatches through the normal path. The
envelope's leading version (`1`) is the wire-format version, distinct from any
class's `shapeVersion`; a receiver that does not know the wire version refuses
with `wire_version_unsupported`.

#### 5.2 Version skew (consumes ADR 0123 + ADR 0125 §3.4)

| Receiver sees | Outcome |
|---------------|---------|
| Envelope at the receiver's current version | unpacked as-is |
| Envelope at an **older** version | migrated forward through the `migrateFromVN:` chain (missing steps are structural no-ops, ADR 0123) |
| Envelope at a **newer** version | refused **before** the chain runs: `#beamtalk_error{kind = shape_version_ahead, class, details = #{sent => V, known => K, node}}` |
| Envelope whose class is not loaded | `#beamtalk_error{kind = class_not_found}` |
| Migration step raises | `#beamtalk_error{kind = shape_migration_failed}` (ADR 0123) |

**Request direction.** For a **sync** send, the error is raised in the
*sender* (the reply is an error) — the receiving actor's state is untouched, it
never saw the message.

**Reply direction.** If the *caller* cannot decode a reply (a Value in the
result is newer than the caller knows), the method **has already run** and
the callee's state has changed. The caller raises `shape_version_ahead` with
`details = #{direction => reply}`; semantically this is "executed, result
undecodable" — the same possibly-executed situation as a timeout (§7.2), and
documented alongside it. The ADR 0125 deployment rule (upgrade the receiving
side of a class first) avoids it for request payloads; for reply payloads it
means *callers* of a method returning a bumped Value should be upgraded
first.
For a **cast**, there is no one to tell: the receiver logs it (`?LOG_WARNING`,
domain `[beamtalk, runtime, dist]`) and emits a telemetry event
`[beamtalk, dist, wire_rejected]`; the cast is dropped, matching Erlang's
fire-and-forget semantics.

Method-set skew needs no new mechanism: a selector the older node lacks is a
normal `does_not_understand`.

Renamed classes (ADR 0114) are **not** resolved across nodes in v1 — the
envelope keys on the class atom, so a peer that knows the class only under
its old name reports `class_not_found`. This is ADR 0123's documented known
issue; the alias table it proposes is deferred.

#### 5.3 Connect-time negotiation (early warning, not a gate)

When a node connects (§8), `beamtalk_node_monitor` fetches the peer's
`Beamtalk shapeManifest` (ADR 0125) and compares it with its own. For each
shared class whose `shapeVersion` differs, it announces one `NodeShapeSkew`:

```beamtalk
SystemAnnouncer current when: NodeShapeSkew do: [:e |
  Transcript showCr: e node name asString, ": ", e className asString,
    " local v", e localVersion printString, " remote v", e remoteVersion printString
]
```

The comparison is re-run when a class is (re)loaded while peers are
connected — `beamtalk_node_monitor` subscribes to `ClassLoaded` and, for a
class whose `shapeVersion` changed, re-queries each connected peer's version of
that class — so a hot reload on one node after connect still announces skew.

Negotiation **informs; it does not refuse the connection**. Refusing would
make every rolling upgrade (ADR 0125: "one shape-version bump per deploy,
upgrade the receiving side first") impossible. The per-envelope strict check
in §5.2 is the safety net; the handshake makes the skew visible before the
first failure. Wire and Beamtalk version skew is announced the same way
(`NodeVersionSkew`); see the Amendment (BT-5193) section.

#### 5.4 Sendability across nodes — per tier

ADR 0123's `pack/1` rejects any field whose **declared type** is
`SendableRef` or `HandleScoped` (`pack_fields/6` → `field_tier/1`,
`beamtalk_shape_migration.erl:~555`), because it serves persistence — a pid on
disk is meaningless. The wire needs a different policy on two axes:

1. **Pids are fine on the wire.** A new exported `pack_wire/1` shares
   `pack/1`'s internal walk, threaded with a policy parameter (`persist` |
   `wire`; the existing internal `pack/2` is the depth-carrying recursion, so
   the policy is a new parameter on it, not a new arity of the public API).
   Under `wire`, `sendable_ref` fields pass.
2. **Runtime values, not declared types.** Message arguments are arbitrary
   terms, and an untyped field (`Unknown`) can hold an `Ets`. `beamtalk_wire`
   therefore walks the actual term (lists, tuples, maps), classifies every
   tagged map by its **runtime class** (`beamtalk_tagged_map:class_of/1` → class
   kind + declared `handleScope:`), packs `Value` instances via `pack_wire/1`,
   and rejects `HandleScoped` instances wherever they appear. The runtime
   class→tier classification routes through the same `field_tier/1` table that
   BT-3542's Rust↔Erlang conformance test already pins against
   `sendability.rs` — no second tier table.

| Tier (ADR 0103) | Examples | Cross-node, `wire` policy |
|-----------------|----------|---------------------------|
| `Sendable` | Integer, String, Symbol, Value classes, `Node`, `Reference` | **Allowed, copied**; Values enveloped (§5.1) |
| `SendableRef` | actors, `Pid` | **Allowed**; pids are node-qualified natively; registered refs rewritten (§3) |
| `HandleScoped(#process)` | `Port`, `FileHandle` | **Rejected**: `#beamtalk_error{kind = not_serialisable}` at encode time, in the sender |
| `HandleScoped(#node)` | `Ets`, `AtomicCounter`, `Timer`, `Subscription` | **Rejected**: `not_serialisable` at encode time, in the sender |
| `Unknown` | `Dynamic`, untyped FFI results, blocks | **Allowed as raw terms** (Erlang semantics); failures mapped at use (§5.5) |

Rejecting `#node` handles at encode time is a deliberate change from local
behaviour (where they pass freely): an `Ets` value that arrives on node B names
a table that does not exist there, and the failure would surface far from the
cause. Failing in the sender, naming the field, is the fail-loudly choice ADR
0124 §8 made for `late` slots.

This requires **declaring** the ADR 0103 candidates. `Ets`, `AtomicCounter`
and `Timer` gain `handleScope: #node`; `Subscription` keeps its builtin-table
entry. Since `#node` stays silent for local sends (ADR 0103), the declarations
change no existing diagnostic.

`late` slots (ADR 0124 §8): an unassigned `late` slot is an absent map key and
**travels as absent**; the receiver's first read raises
`UninitializedStateError`. No sentinel crosses the wire.

#### 5.5 Blocks

Blocks are **allowed** across nodes, exactly as Erlang funs are. A block that
is invoked on a node where its defining module is missing or at a different
version raises `badfun`/`undef` there; the runtime maps both — when the fun's
module is the culprit — to:

```
#beamtalk_error{kind = remote_code_mismatch, class = 'Block',
                details = #{module => ..., node => ...},
                hint = "the block's defining class is not loaded at the same version on this node"}
```

The error surfaces **where the block runs**. For a block passed as an argument
to a sync send and invoked during that call, that is the callee — and the
error is relayed back to the sender like any other callee error. For a block
stored and invoked later (e.g. a remote actor that keeps a callback block and
later hands it to `Timer every:do:` on its own node), it surfaces in the
remote actor, like any other runtime error there.

Non-local return (`^`) from a block invoked on another node during a sync call
behaves as it does across a local process hop: the escape travels back in the
reply message as the `{'$bt_nlr', Token, Value, State}` tuple (the mechanism
ADR 0110 hardens for class-method hops). The wire encoder treats that tuple
specially (§5.1: `Value` walked, `State` passed raw). This is the claim most
likely to be wrong in practice, so it is tested in the Phase 0.5 spike, not
deferred to Phase 3. A `^` from a block that outlives
its defining method raises as it does locally.

**This does not hold today.** The Phase 0.5 spike (BT-3579) found that
`beamtalk_actor:dispatch_user_method/4` — the dispatch path every instance
actor method runs through, compiled or runtime-`__methods__`, local or
remote — has no `?IS_NLR` relay clause the way `beamtalk_class_dispatch.erl`'s
class-method dispatch does. It catches the NLR throw as an ordinary error and
reports `runtime_error` instead of relaying it. See the Amendment (Phase 0.5
findings) section for the full finding and the fix this implies.

Blocks through class methods (§ Passing Blocks Through Class Methods) need no
special rule, **because a class object never crosses a node as a remote
reference**: the wire encoder rewrites class objects to by-name refs resolved on
the receiving node (§5.1). So `remoteCounter class` evaluated on node A — where
the reply comes back from B — is A's `Counter` class, and `Driver run: aBlock
over: xs` always runs in the class process of the node that evaluates it.
Without this rewrite a class object returned from B would carry B's class
gen_server pid, and a class-side send to it would silently ship `aBlock` to B;
Phase 0.5 includes a test pinning the rewrite.

**Confirmed by the Phase 0.5 spike (BT-3579).** Unpatched, a class object
obtained from a remote actor does carry the remote node's class gen_server
pid, exactly as described. The by-name rewrite/resolve prototype fixes it: a
class-side send through the resolved object runs on the receiving node. One
gap: the runtime's own equivalent of the resolve step,
`beamtalk_behaviour_intrinsics:atom_to_class_object/1`, is not exported —
see the Amendment (Phase 0.5 findings) section.

### 6. Typing: transparent, with "known-remote" provenance

There is **no `Remote(T)` type**. `Counter spawnOn: node` has type
`Result(Counter, Error)`; `unwrap` gives `Counter`; every send types exactly as
ADR 0104 specifies. This keeps location transparency: code that takes a
`Counter` parameter works identically whether the caller passed a local or a
remote actor.

The checker does, however, track a **flow fact** — not a type — marking a
local variable as *known-remote* when it is bound from `spawnOn:`,
`spawnWith:on:`, `spawnAs:on:`, `named:on:`, or any `scope: #global`
selector (through `unwrap`, `value`, `ifOk:ifError:` ok-branches). Known-remote
receivers upgrade ADR 0103's boundary checks:

| Argument / capture | Receiver not known-remote | Receiver known-remote |
|--------------------|---------------------------|------------------------|
| `HandleScoped(#process)` | Warning (ADR 0103, unchanged) | Warning |
| `HandleScoped(#node)` | silent (ADR 0103, unchanged) | **Warning** — "`cache` (Ets — node-bound handle) sent to a remote actor; it will be rejected at runtime" |
| Block | silent | **Hint** — "block sent to a remote actor runs only if its class is loaded at the same version on `worker@host`" |

All are `DiagnosticCategory::Sendability`, adjustable via
`[diagnostics] sendability = "hint"`. Provenance does not flow through fields,
collections or method returns; the runtime check (§5.1/§5.4, which inspects
runtime classes, not declared types) is authoritative.

**Divergence from ADR 0103.** ADR 0103 anticipated an *info-level* note for
`#node` handles sent to known-remote receivers (0103 L170-173, L254). This ADR
raises it to **Warning** because it also changes the runtime: 0103 assumed the
handle would cross silently and merely misbehave; under §5.4 it is
deterministically rejected, so the diagnostic predicts a certain runtime error,
which is Warning territory by ADR 0103's own severity rule for `#process`.

**Why blocks get a Hint, not a Warning.** A block sent to a remote actor
fails only under version skew, and remote callbacks (`remote onEvent: [:e |
...]`) are a normal, legitimate pattern. A Warning on every such send would
train users to lower the whole `Sendability` category to `hint`, which would
also hide the handle warnings that predict certain failures. The Hint shows in
the editor; the runtime `remote_code_mismatch` stays the real safety net.

**`withTimeout:` hides remoteness.** `remote withTimeout: 30000` returns a
*local* `TimeoutProxy`; its `node`/`isRemote` report the local node, and the
provenance fact does not flow through `withTimeout:`. `TimeoutProxy` forwards
`node` and `isRemote` to its target (Phase 2), and the checker propagates
known-remote through `withTimeout:` (Phase 6).

```beamtalk
cache := Ets new: #sessions type: #set
c := (SessionStore spawnOn: worker) unwrap
c remember: cache
// Warning: `cache` (Ets — node-bound handle) sent to a remote actor;
//          it will be rejected at runtime (not_serialisable)
```

### 7. Failure semantics

#### 7.1 Error mapping

| Erlang condition | Today | This ADR |
|------------------|-------|----------|
| `exit:{{nodedown, N}, _}` / `noconnection` during call | catch-all → `actor_dead` (wrong) | **`node_down`**, `details = #{node => N}` |
| `exit:{noproc, _}` on remote pid | `actor_dead` | `actor_dead` (unchanged — the node answered, the actor is gone) |
| remote `kill`/`stop`/`isAlive` on an unreachable node (BT-5192) | `ok` / `actor_dead` / `true` | **`node_down`** (§7.3) |
| an `erpc` target answering outside its contract, or killed mid-call (`exit:{signal, _}`) (BT-5192) | `case_clause` / raw exit | the call site's generic remote error (`runtime_error`), naming the answer |
| `exit:{timeout, _}` | `timeout` | `timeout` (unchanged) |
| `exit:{noproc, _}` on a `{registered, N, Node}` / `{global, N}` ref | — | `no_such_process` (the ref-shaped branch is checked before the pid branch, matching the local `whereis` path) |
| `badfun`/`undef` for a block's module | `erlang_error` | **`remote_code_mismatch`** |
| envelope newer than receiver (request or reply) | — | `shape_version_ahead` |
| envelope class not loaded on receiver | — | `class_not_found` (existing) |
| migration step raises | — | `shape_migration_failed` (ADR 0123) |
| `Port`/`Ets`/… in remote args or reply | silently shipped | **`not_serialisable`** |
| unknown `'$beamtalk_wire'` version | — | `wire_version_unsupported` |
| `Node named:` on a malformed name | — | `invalid_node_name` |
| `Node connect` off-host without TLS dist | — | `insecure_distribution` |

This is the canonical list of kinds the ADR adds or newly routes. Every kind in
it that `kind_to_class/1` does not already map (`node_down`,
`remote_code_mismatch`, `not_serialisable`, `shape_version_ahead`,
`shape_migration_failed`, `wire_version_unsupported`, `invalid_node_name`,
`insecure_distribution`) maps to `RuntimeError` — except `invalid_node_name`,
a caller mistake, which maps like `type_error` — and is added to the `.hrl`
kind list in Phase 0. `node_down` is distinct from
`actor_dead` on purpose: after a partition the actor may be perfectly alive,
and retry logic must be able to tell "try again later" from "it's gone".

> **Note (2026-12-28, BT-7308):** `node_down` and `actor_dead` are now both `ConcurrencyError`s, a subclass of
> `RuntimeError`. The kind still tells them apart.

**Result vs raise** follows ADR 0060 unchanged: connect, spawn and lookup
(`Node connect`, `spawnOn:`, `named:on:`) are expected-failure operations and
return `Result`; **sends raise**, exactly like local sends. A caller that wants
a Result from a send uses `Result tryDo:` as it would locally.

#### 7.2 Timeouts across a partition

The 5000 ms default sync timeout (ADR 0043) and `withTimeout:` apply
unchanged. Erlang detects a silent partition only after `net_ticktime`
(default 60 s), so during a partition a sync send will normally raise
`timeout` **before** anything raises `node_down`. This is documented, not
papered over: `timeout` means "no answer in time", `node_down` means "the
runtime knows the node is gone". Operators who want faster detection tune
`net_ticktime` in `vm.args` (ADR 0125).

A timed-out remote call can still execute on the far side. This is standard
at-most-once-*reply* / possibly-executed semantics, identical to a local
`gen_server:call` timeout, and is called out in the language docs.

#### 7.3 Liveness checks

All six `is_process_alive/1` guards in `beamtalk_actor.erl` route through one
shared helper, extracted from the existing ad-hoc copy
(`beamtalk_announcements.erl:621` `subscriber_alive/1`; the inspector's
`beamtalk_inspector.erl:261` clause routes through it too) into a leaf module
(`beamtalk_pid:is_alive/1`):
local pids use `is_process_alive/1`; remote pids return `true`
optimistically and let the send fail with its real reason. `lookup_class/1`
for a remote pid uses the `class` already in the `#beamtalk_object{}` record
instead of the local ETS registry.

That optimistic answer is for the runtime's internal guards only (BT-5192).
The user-facing lifecycle selectors on a remote pid classify failures as a
send does (`beamtalk_call_failure:classify/2`, §7.1), so "the node cannot be
reached" is never reported as "dead" or "alive":

- `isAlive` asks the pid's node (`beamtalk_pid:ask_alive/3`, `erpc`, bounded
  by the 5000 ms remote-call timeout) and answers its `true`/`false`; an
  unreachable node raises `node_down` and no answer in time raises `timeout`.
  Sent async, the node is asked from a separate process, so the send still
  hands back its future at once. On a remote supervisor handle both failures
  raise the `node_down` every other handle call raises (`details` `reason`
  `#noconnection` or `#timeout`). On a node-qualified `{registered, Name,
  Node}` ref whose node cannot answer, `isAlive` raises the same error a
  remote pid's would (`node_down` or `timeout`) instead of answering `false`.
- **One classification (BT-5729).** The lookup a `{registered, Name, Node}`
  ref makes on `Node` maps its failure as the other origin-side lookups do
  (`beamtalk_actor_remote:remote_failure_error/4`), which gives the classes a
  remote pid's `isAlive` gives: a lost connection is `node_down` and no
  answer in time is `timeout`. So the class does not
  depend on the selector, on sync versus async, or on whether dispatch
  events are on (which make a direct send resolve the name first).
- `kill` answers `ok` only once a `'DOWN'` says the actor is gone; a
  `noconnection` `'DOWN'` (the kill signal was lost) raises `node_down`, and
  no `'DOWN'` within 5000 ms raises `timeout`. Sent async to a remote actor,
  `kill` and the stops below wait from a separate process, as `isAlive`
  does, so the sender is never blocked on the remote wait (BT-5729). A
  remote pid's kill signal is still sent before the send returns, so it is
  ordered before the sender's next message; a stop, and a kill through a
  `{registered, Name, Node}` ref (resolved off the sender), are sent from the
  helper, so they are not.
- `stop`, `stopWith:` and `stopWith:timeout:` raise (or, sent async, reject
  with) `node_down` when the node is unreachable and `timeout` when the actor
  has not finished stopping in time; any other failed stop stays
  `actor_dead`. An already-dead actor still counts as stopped.

#### 7.4 Monitors and links

`anActor monitor` already works on a remote pid (`erlang:monitor/2` is
node-transparent); the `DOWN` reason is `noconnection` on partition. v1 does
not add links across nodes (§3) and adds no link API.

### 8. Cluster events

A new `beamtalk_node_monitor` gen_server under `beamtalk_runtime_sup` calls
`net_kernel:monitor_nodes(true, [nodedown_reason])` and announces on
`SystemAnnouncer current`:

```beamtalk
sealed typed Announcement subclass: NodeUp
  field: node :: Node

sealed typed Announcement subclass: NodeDown
  field: node :: Node
  field: reason :: Symbol = #unknown

sealed typed Announcement subclass: NodeShapeSkew
  field: node :: Node
  field: className :: Symbol
  field: localVersion :: Integer
  field: remoteVersion :: Integer
```

```beamtalk
SystemAnnouncer current when: NodeDown do: [:e |
  Transcript showCr: "lost ", e node name asString, " (", e reason asString, ")"
]
```

Only **visible** nodes produce events; hidden nodes (tooling, §9) do not.
Announcements stay node-local (ADR 0093): each node announces its own view of
membership. Cluster-wide announcement delivery is out of v1.

**Supervision-tree introspection across nodes** (ADR 0092):
`ProcessNavigation on: node` returns `Result(ProcessNavigation, Error)` whose
snapshot is taken on the target node via `erpc` (the existing
`supervisor:which_children` walk, run remotely) and returned as
`SupervisionNode` Values — which are `Sendable` and cross the wire through §5.
`SupervisionNode` gains a `node` field.

```beamtalk
tree := (ProcessNavigation on: worker) unwrap tree
tree nodesOfKind: #beamtalkActor
```

### 9. Security model

v1 does **not** change the trust model of ADR 0020/0058: a cookie is full
code execution, and the distribution boundary is single-user.

1. **Loopback by default.** Workspaces and releases keep ADR 0125 §1.6's
   loopback-only distribution. v1 clusters are same-host out of the box
   (useful for development, testing, and multi-release deployments on one
   box).
2. **Off-host requires TLS.** `Node connect` to a host that does not resolve to
   loopback succeeds only if this node runs TLS distribution (`-proto_dist
   inet_tls`); otherwise it returns
   `#beamtalk_error{kind = insecure_distribution, hint = "configure TLS distribution (ADR 0126 §9) or use a tunnel"}`.
   The configuration is ADR 0020 Layer 3 Option B; ADR 0091 is the remote-attach
   rule, not a TLS recipe. Releases reach off-host only through the TLS opt-in of
   the Amendment (BT-5193) section, which also updates the runtime's hint string.
   This is a guard on the Beamtalk API, not a firewall — FFI and raw
   `net_kernel` remain available to operators who configure distribution
   themselves.
   The host lookup behind the guard is bounded per address family
   (BT-5192): 2000 ms each by default (application env
   `node_resolve_timeout_ms`), whichever resolver is configured. A family that
   has not answered by then contributes no addresses, and a host left with
   none cannot be proven local, so it is treated like one that does not
   resolve: refused without TLS. The connection attempt itself is bounded by
   OTP's `net_setuptime`.
3. **No cookie API.** `Node` exposes no cookie getter or setter. Cookies come
   from `RELEASE_COOKIE`/`vm.args` (releases) or the workspace cookie file
   (workspaces), never from Beamtalk code. Per-peer cookies remain an FFI
   escape hatch (`erlang:set_cookie/2`).
4. **Workspaces are not cluster members by accident — mostly.** The Beamtalk
   API connects only through `Node connect`, `spawnOn:` and `named:on:`, which
   apply the item-2 policy. But Erlang auto-connects on *any* send to a remote
   pid, so a pid received from elsewhere can open a connection the policy never
   saw. The item-2 guard is therefore **advisory for the language surface**,
   not an enforcement boundary; operators who need enforcement set
   `-kernel dist_auto_connect never` (the API then connects explicitly) and,
   off-host, TLS distribution. With ADR 0125's `inet_dist_use_interface
   {127,0,0,1}`, off-host connections already fail at the socket layer; the
   item-2 guard exists to turn that into an actionable error message.
5. **Tooling nodes are hidden.** The ADR 0097 attach front should start as a
   hidden node (`-hidden`) so it does not appear in `Node connected`, does not
   raise `NodeUp`, and does not join the `global` mesh. This is a follow-up
   change to ADR 0097's front, filed from this ADR (implemented in BT-3616:
   the front's lazy `:net_kernel.start/2` passes `hidden: true`).

### 10. Tooling and observability

- **Tracing (ADR 0069):** `PropCtx` crosses nodes inside the wire message
  unchanged; `trace_id`/`span_id` join traces across nodes. The OTel context
  term is dropped (not failed) when the receiving node lacks the OTel
  application. Cross-node deadlock detection works as-is (pid call stacks).
- **Inspector (ADR 0095):** `sys:get_state/2` already works on remote pids and
  is timeout-guarded; an unreachable node yields the existing
  `#status: #unavailable`. `#actor` inspector entries gain a `node` field.
- **Display:** `printString` of an actor is **unchanged**
  (`Actor(Counter, <12345.123.0>)` — the pid already encodes a non-local node).
  Any change to REPL display forms needs separate confirmation per CLAUDE.md.
- **Surface parity** (`docs/development/surface-parity.md`): a new `nodes`
  operation (list connected visible nodes with name and shape-skew count) on
  REPL, MCP and LiveView; `Workspace actors` / `list_actors` stay local-node.
  Remote actor listing uses `Actor allRegisteredOn:` from any surface's eval.

## Prior Art

**Erlang/OTP.** Location transparency is native: a pid is a pid, `{Name,
Node}` addresses a remote registered process, `global` gives cluster-unique
names, `pg` gives groups, `net_kernel:monitor_nodes/2` gives membership events.
What Erlang does *not* give: any notion of message schema versioning (records
across mixed-version nodes silently mismatch), or any static check that a
message is meaningful on the receiving node (ETS table ids, ports and funs are
shipped and fail later). **Adopted:** addressing, `global`, monitor_nodes,
unlinked-by-default remote spawn. **Added:** versioned envelopes and
encode-time handle rejection.

**Elixir.** `Node.self/0`, `Node.list/0`, `Node.connect/1`, `Node.spawn/2`,
`:global` via `{:global, name}` in GenServer names; Horde and Swarm for
distributed registries and supervisors; libcluster for discovery. **Adopted:**
the `Node` module shape (`Node current` ≈ `Node.self`, `Node connected` ≈
`Node.list`). **Deferred:** Horde-style distributed supervisors and
libcluster-style discovery — both require CRDT/consensus machinery outside v1.

**Gleam.** `gleam_erlang`'s typed `Subject(msg)` makes local messaging
type-safe, but a Subject's reply channel is tied to the owning process, and
Gleam offers no typed story for distribution. Beamtalk's advantage: a typed
send is a method call on an actor ref (ADR 0104), and actor refs are
node-transparent.

**Akka Cluster (Scala).** Location-transparent `ActorRef`s, cluster membership
events (`MemberUp`, `MemberRemoved`, `UnreachableMember`), and an explicit rule
that **all remote messages must be serialisable** with a configured
serializer; schema evolution is the user's problem (Jackson/protobuf).
**Adopted:** membership events as first-class objects; reachability ≠ death
(`node_down` ≠ `actor_dead`). **Improved on:** versioning is built in via ADR
0123 instead of left to the serializer.

**Swift distributed actors (SE-0336/SE-0344).** The closest mainstream
design: a `distributed actor` declares `distributed func`s; every
cross-actor call is `try await` because it may fail with a transport error;
arguments and results must be `Codable` (checked at compile time); the
transport is a pluggable `ActorSystem`. Swift chose **explicit** remoteness at
the declaration site. **Adopted:** the compile-time "can this argument cross?"
check (our tiers + known-remote warnings) and a pluggable-backend seam
(`scope:` leaves room for `{via, Mod, Term}`). **Rejected:** marking actors
`distributed` at declaration — on BEAM every actor is already remotely
addressable, so the marker would describe nothing the VM does not already do,
and Beamtalk sends are synchronous by default (ADR 0043), so there is no
`await` to hang the fallibility on; errors raise like local ones.

**Orleans (virtual actors).** Grains are addressed by identity, activated on
demand, placed and moved by the runtime. Elegant for elastic services, but
requires a distributed directory and a placement service. Rejected for v1; see
Alternatives.

**Pony.** No distribution in the released language (distributed Pony was a
research effort that was not merged). Its reference capabilities are the model
for ADR 0103's tiers; this ADR extends those tiers to a node boundary the way
Pony's `iso`/`val` would have had to.

**E / Newspeak / Smalltalk.** E distinguishes *near* and *far* references
statically and makes far sends eventual — the strongest argument for
`Remote(T)` (see Steelman). Newspeak's actor design (inspired by E) was never
distributed in practice. Classic Smalltalk distribution (Distributed Smalltalk,
GemStone, Pharo's Seamless/TelePharo) uses transparent **proxies** that forward
every message over a socket, with well-known problems: object identity,
garbage collection of remote refs, and chatty fine-grained traffic. Beamtalk
avoids all three because only *actors* are remote-addressable and everything
else is copied — the BEAM model, not the proxy model.

## User Impact

**Newcomer.** Distribution becomes discoverable: `Node current`, `Node
connected`, `Counter spawnOn: node` are guessable from the local forms, and
every new selector is an `on:`/`scope:` suffix on one they already know.
Errors name the problem (`node_down`, `shape_version_ahead`,
`not_serialisable` naming the field) rather than surfacing raw `badarg` or
`{nodedown, …}` tuples. The risk: location transparency hides latency and
partial failure; the docs lead with the "timeout does not mean it didn't run"
caveat.

**Smalltalk developer.** Remote actors are sent messages exactly like local
ones — message-passing purity is preserved, and there are no proxies with
broken identity. `Node` is a plain value with a class-side API, as a Pharo
user would expect. The departure — only actors are remotely addressable,
values are copied — is justified by the BEAM model and avoids the known
failure modes of Smalltalk remote proxies.

**Erlang/Elixir developer.** Everything maps to something they know:
`spawnOn:` is `erpc` + `gen_server:start`, `named:on:` is `{Name, Node}`,
`scope: #global` is `global`, events are `monitor_nodes`. Messages to remote
Beamtalk actors from Erlang must use the wire form or go through
`beamtalk_actor:sync_send/3` (which encodes); a raw `gen_server:call` with a
local-form message still works when no Values are involved. They gain what OTP
never gave them: versioned payloads and encode-time rejection of ETS/port
handles.

**Production operator.** Rolling upgrades across a cluster are supported and
observable (`NodeShapeSkew` at connect, `shape_version_ahead` per message,
`[beamtalk, dist, wire_rejected]` telemetry). Standard tools work: remote pids
in observer, `recon`, `dbg`. The security default (loopback-only; TLS required
off-host) is conservative. Partition behaviour is standard Erlang, tunable via
`net_ticktime`.

**Tooling developer.** No new type constructor to render or complete. The
known-remote provenance fact is local to a method body and cheap. The LSP can
show `node` in hover for actor-typed variables when the value is live (REPL).
Inspector, supervision navigation and `nodes` work through existing
Dictionary/Value wire forms.

## Steelman Analysis

### Alternative: Distinct `Remote(T)` type

- 🧑‍💻 **Newcomer**: "I *want* to know when a call might go over the network —
  hiding it is how people write chatty, fragile code."
- 🎩 **Smalltalk purist**: "E's near/far distinction is the most rigorous
  object-capability model ever built; it's the natural heir to Smalltalk
  message passing."
- ⚙️ **BEAM veteran**: "Erlang itself hides it, and it's the #1 source of
  surprise in production distribution."
- 🏭 **Operator**: "Every cross-node send is visible in the source, so code
  review can catch them."
- 🎨 **Language designer**: "With `Remote(T)` the checker knows exactly where
  node-scoped handles and blocks are illegal — no provenance heuristics."

*Response:* ADR 0104 already committed to location transparency, and a
`Remote(T)` would infect every signature that accepts an actor (does
`process: aCounter` take `Counter` or `Remote(Counter)` or both?). Registered
and global refs can move between nodes across restarts, so "remote" is often
not a static property at all. The known-remote provenance fact captures most
of the checking value at none of the signature cost, and the runtime encoder
is authoritative.

### Alternative: Handshake-only skew handling (refuse on mismatch)

- 🏭 **Operator**: "Fail fast at connect time; never run a mixed cluster I
  didn't vet."
- 🎨 **Language designer**: "No per-message encoding at all — cheaper, simpler."

*Response:* It makes ADR 0125's rolling-upgrade procedure impossible, and a
single shared class at a different version would partition the cluster. We
keep the handshake as an early warning and put the safety at the envelope.

### Alternative: Always wrap every message (local and remote)

- 🎨 **Language designer**: "One code path — no local/remote bifurcation to
  test."
- 🏭 **Operator**: "Messages on disk, in traces, or forwarded via Erlang
  intermediaries are always self-describing."

*Response:* It taxes every local send (the overwhelming majority) with a deep
term walk. The bifurcation is one `node/1` comparison, and a two-node test
suite exercises the remote path.

### Alternative: Reject blocks at encode time

- 🏭 **Operator**: "Funs across nodes are a hot-reload time bomb — ban them."
- 🎩 **Smalltalk purist**: "A block is a closure over *this* image; shipping it
  is a category error."

*Response:* It would rule out remote actors that accept callbacks, remote
`select:`/`collect:`-style query APIs and every Erlang library that takes a fun. Erlang allows
it and the failure is well-defined; we map it to a clear
`remote_code_mismatch` and hint when the receiver is known-remote.

### Alternative: Pure FFI (status quo)

- ⚙️ **BEAM veteran**: "`Erlang net_kernel`, `Erlang global` and `Erlang erpc`
  already work. Don't wrap OTP — document it."

*Response:* FFI gives addressing but none of the safety: sends to remote pids
currently crash with `badarg` in `is_process_alive`, partitions are misreported
as `actor_dead`, Values cross without version checks, and ETS handles cross
silently. The runtime fixes are needed regardless; the language surface is thin
on top.

### Tension points

- Operators and language designers pull toward explicitness (`Remote(T)`,
  handshake refusal); newcomers and BEAM veterans pull toward transparency.
  This ADR chooses transparency in *syntax and types* and explicitness in
  *diagnostics, errors and events*.
- Smalltalk purists would ban blocks across nodes; BEAM veterans would allow
  them. We allow them with a mapped error and an editor hint.

## Alternatives Considered

### `Remote(T)` / far-reference type
Rejected — see Steelman. Breaks ADR 0104 location transparency and every
actor-accepting signature.

### Registry: `pg` groups in v1
`pg` is the right tool for "all members of group X" (pub/sub, worker pools),
not for "the one actor named X". Adding it in v1 widens scope into cluster
announcements. Deferred.

### Registry: `syn` / Horde-style distributed registries
Better partition handling and conflict resolution than `global`, but a new
dependency with its own consistency model. `global` ships with OTP, is what
`{global, Name}` names already mean to every BEAM developer, and is sufficient
for singletons. A future `{via, Mod, Term}` pluggable scope (anticipated by ADR
0079) can add them without changing the `scope:` syntax.

### Virtual actors (Orleans)
Actors addressed by identity, activated on demand, placed by the runtime.
Requires a distributed directory, placement, and deactivation/persistence — at
least three ADRs of machinery (including actor migration and persistence,
both out of scope). Revisit after persistence lands.

### `Node` as a proxy actor
A per-node gen_server that forwards operations and tracks connection state.
Rejected: it adds a process per known node that can crash, leak or be
partitioned itself, and `Node` identity would stop being value equality.
`net_kernel` already holds the connection state.

### Cross-node supervision (supervisor on A, child on B)
OTP supervisors require linked children; a link across a partition makes the
supervisor restart a child that is still running on the other side
(split-brain duplicates). Horde exists precisely because this is hard.
Rejected for v1; supervised remote actors come from the remote node's own tree.

### Link remote spawns to the caller
Matches `spawn_link` intuition, but every partition would kill the caller with
`noconnection`. Remote spawn is unlinked; users who want failure propagation
use `monitor`.

### Handshake-only / always-wrap wire policies
Rejected — see Steelman.

### Per-message version header instead of per-Value envelopes
Send `term_to_binary(Args)` untouched plus one header mapping each class that
appears to its `shapeVersion`, negotiated once per connection; migrate on the
receiver by walking only if the header shows skew. Cheaper in the common
no-skew case. Rejected for v1 because the receiver still needs the full walk
whenever any class is skewed, the header must itself be computed by a walk on
the sender (to know which classes appear), and ADR 0123/0125 already fixed the
per-envelope shape as the shared contract with persistence. Worth revisiting
as an optimisation behind the same `beamtalk_wire` interface.

### Remote evaluation only (`node evaluate: [ ... ]`)
An `erpc`-backed primitive that runs a block on another node and returns the
result, with no remote actor references at all. Much smaller, and covers
tooling and scripting cases. Rejected as the *whole* v1 because long-lived
remote actors (the stated goal) still need spawn, lookup and a wire; and
because shipping blocks is the hardest part of distribution (§5.5), making it
the primary interface would put the weakest guarantee at the centre.

## Consequences

### Positive
- Distribution becomes a language feature with a small, guessable surface:
  one `Node` class, `on:`/`scope:` variants of existing selectors, three
  announcements.
- Existing runtime bugs are fixed on the way: remote-pid `badarg` in
  `is_process_alive`, partitions misreported as `actor_dead`, `lookup_class`
  returning `unknown`.
- ADR 0123's envelope and ADR 0125's `unpack_strict/1` get their promised
  consumer; rolling cluster upgrades are safe by construction.
- ADR 0103's `#node` tier finally does something: node-bound handles are
  rejected at the boundary where they would break.
- Location transparency (ADR 0104) is kept; no new type constructor.
- The ad-hoc remote-pid liveness checks collapse into one shared helper.

### Negative
- Remote sends pay a full term walk on encode and decode (every list, tuple
  and map, a class-kind lookup per tagged map), on both the request and reply
  paths; large payloads are measurably slower remotely than a raw Erlang
  message. The walk is linear and depth-capped, and local sends pay nothing.
- Remote spawns are not tracked by the spawning workspace and are not linked:
  an actor spawned on B outlives A's session, and an `erpc` timeout after a
  successful spawn leaks an unowned actor. Named spawns make retries safe;
  owner-monitoring is future work.
- A reply that fails to decode (`shape_version_ahead`, reply direction) means
  the method ran but the caller cannot see the result — a second
  possibly-executed failure mode besides timeout.
- `scope: #global` inherits `global`'s full-mesh locking cost and OTP 25+'s
  `prevent_overlapping_partitions` disconnects.
- Local and remote paths diverge in the runtime (tagged wire message vs local
  form); both need tests, and a multi-node test harness (`peer`) becomes a CI
  requirement.
- Erlang code sending raw local-form messages containing Values to a remote
  Beamtalk actor bypasses version checks.
- `timeout` vs `node_down` during a partition is subtle and must be documented.
- Blocks across nodes can still fail at runtime (mapped, not prevented).
- Known-remote provenance is shallow (method-local), so some remote sends of
  node handles are only caught at runtime.
- `global` has known scaling limits (full-mesh locking) and arbitrary conflict
  resolution on heal.

### Neutral
- `Node named:`, remote spawn and lookup return `Result`; sends raise — same
  split as local code (ADR 0060).
- `printString` and existing REPL outputs are unchanged.
- Cast rejections on skew are dropped and logged, matching Erlang cast
  semantics.
- The attach front becoming a hidden node is a follow-up change to ADR 0097's
  implementation, not a decision here.

## Implementation

Phases are ordered so that nothing ships an unversioned or unchecked cross-node
path: any selector that carries arguments to another node lands together with
the wire (Phase 3), never before it. Sizes are rough.

**Phase 0 — Remote-safe runtime and multi-node test harness (M).**
Extract `beamtalk_pid:is_alive/1` from `subscriber_alive/1` and route all
`beamtalk_actor` guards through it; `lookup_class/1` uses the object record for
remote pids; map `{nodedown, N}`/`noconnection` to `node_down`, remote
ref-shaped `noproc` to `no_such_process`, and add every §7.1 kind to
`kind_to_class/1` and the `.hrl` kind list. Add a `peer`-based (OTP 25+)
two-node EUnit/CT fixture. Raw remote pids (via FFI) work end-to-end at the end
of this phase.
*Files:* `beamtalk_actor.erl`, `beamtalk_announcements.erl`,
`beamtalk_inspector.erl`, `beamtalk_exception_handler.erl`, `beamtalk.hrl`,
new `beamtalk_pid.erl`.

**Phase 0.5 — Wire-check spike (S, throwaway code, kept tests).**
Before building the language surface, prove the assumptions most likely to be
wrong, on two `peer` nodes: (a) `erpc` + `safe_spawn_named/3` + immediate
unlink leaves a live actor (§3); (b) a block defined on A and invoked on B at a
different module version raises `badfun`, and the mapping to
`remote_code_mismatch` can identify the module; (c) an NLR `^` from a block run
on B during a sync call returns correctly to A; (d) an async send's future
resolves across nodes; (e) a class object returned from B, re-sent to, resolves
to A's class once rewritten. Findings feed back into this ADR before Phase 2.
**Findings (BT-3579): see the Amendment (Phase 0.5 findings) section below —
(a), (b), (d) and (e) hold (with API corrections); (c) does not hold today and
blocks Phase 3 until fixed.**

**Phase 1 — `Node` class and cluster events (M).**
`stdlib/src/node.bt` (`native:` backing `beamtalk_node.erl`), `Pid>>node`,
`Actor>>node`/`isRemote` (forwarded by `TimeoutProxy`); `beamtalk_node_monitor`
under `beamtalk_runtime_sup`; `NodeUp`/`NodeDown` announcement classes; the §9
`insecure_distribution` connect policy. BUnit tests in
`stdlib/test/node_test.bt` plus two-node runtime tests.

**Phase 2 — Argument-free remote spawn and lookup (S/M).**
`spawnOn:`, `spawnAs:on:`, `named:on:`, `allRegisteredOn:` in `actor.bt`;
`beamtalk_actor:remote_spawn/3` via `erpc` (with the unlink from §3);
`{registered, Name, Node}` ref form and `?IS_REGISTERED_REF` update. Sends to
these actors still carry raw arguments until Phase 3, so this phase ships
behind the same release as Phase 3 or is documented as "no Value arguments"
until then. Depends on Phases 0 and 0.5.

**Phase 3 — The wire (L).**
New `beamtalk_wire.erl` (full term walk encode/decode per §5.1, all three send
kinds, sync reply and future-resolution paths, class-object and NLR handling,
callee-side encode-failure replies); `pack_wire/1` (policy parameter on the
internal walk) and `unpack_strict/1` in `beamtalk_shape_migration.erl` (ADR
0125 §3.4, including the private recursions at lines 507-517 and 684-690);
registered-ref rewriting; `handleScope: #node` on `Ets`, `AtomicCounter`,
`Timer`; `badfun`/`undef` → `remote_code_mismatch`; handle_call/handle_cast
prelude recognising the wire tag; `spawnWith:on:` and `spawnWith:as:on:`.
Two-node tests: version-ahead (request and reply), migrate-forward, Values
inside `Array`/`Dictionary`, `Ets` inside an `Array` rejected, `late` slot
absence, NLR relay, future resolution. Depends on Phases 0 and 2.

**— v1 safety line —** Phases 0–3 deliver the safe core: nodes, remote
spawn/lookup, and a versioned, handle-checked wire. Phases 4–7 add visibility
and convenience and can be scheduled independently.

**Phase 4 — Connect-time and reload-time shape negotiation (S/M).**
`NodeShapeSkew`, manifest exchange in `beamtalk_node_monitor`, re-check on
`ClassLoaded`, `Node>>shapeManifest`. Depends on Phase 1 and ADR 0125's
`Beamtalk shapeManifest`.

**Phase 5 — Global scope (M).**
`scope: #global` selectors via `global`, including
`SupervisionSpec withName:scope:`; `{global, Name}` refs; `reserved_name/1`
applied; `resolve_global_conflict/3` and the `#globalNameConflict` stop
reason. Depends on Phase 3.

**Phase 6 — Known-remote diagnostics (M).**
Provenance fact in `crates/beamtalk-core/src/semantic_analysis/type_checker/`
(flow-local, propagated through `withTimeout:`); extend `validation.rs`
actor-message checks and `sendability_validators.rs::check_block_captures` with
the known-remote rows of §6. Tests in the type-checker suite.

**Phase 7 — Tooling and docs (M).**
`ProcessNavigation on:`, `SupervisionNode node`, inspector `node` field,
`nodes` surface op (REPL/MCP/LiveView) and `surface-parity.md`;
`docs/beamtalk-language-features.md` § Distribution (including the timeout /
undecodable-reply / non-idempotent-spawn caveats and `global` mesh side
effects); ADR 0097 hidden-node follow-up issue.

**Conformance.** The wire tag and envelope are Erlang-only
(`beamtalk_wire`, `beamtalk_shape_chain`, `beamtalk_shape_migration`); the
compiler's only contribution is `__beamtalk_meta` `shape_migrations`, which
ADR 0123 already covers. The runtime class→tier classification the wire uses
goes through `field_tier/1`, already pinned against `sendability.rs` by the
BT-3542 conformance test; the `handleScope: #node` declarations are read from
class metadata, so compile-time and runtime tiers come from the same source.
The new error kinds follow the existing `.hrl` ↔ `kind_to_class/1` pattern. No
new cross-language table is introduced.

## Amendment (Phase 0.5 findings)

BT-3579 ran all five assumptions below on two real `peer` nodes (the BT-3578
harness, `beamtalk_dist_test_helper`), keeping the tests as
`runtime/apps/beamtalk_runtime/test/beamtalk_dist_wirecheck_tests.erl` — the
Phase 2/3 regression suite this section promised. Per-item verdicts, using
the issue's own scale (holds / fails / holds-with-caveat):

**(a) Remote named spawn survives — holds, with a naming correction (§3).**
Both directions confirmed on two nodes: `erpc:call` + spawn + immediate
`unlink/1` leaves the actor alive and registered after the erpc worker
exits; without the unlink, the actor reliably dies once the erpc worker
exits (the worker's own exit reason is indeed non-`normal`, as §3 claims).
Correction: `beamtalk_actor:safe_spawn_named/3`, the function §3 and the
Implementation phase name, is **not exported** — only
`beamtalk_actor:'spawnAs'/2,3` is public, and that is what
`do_class_self_named_spawn/6` already calls. A real `remote_spawn` must go
through `'spawnAs'/3`, exactly like the existing class-side path; this ADR's
references to `safe_spawn_named/3` should be read as "via `'spawnAs'/3`."

**(b) Block code-version mismatch is identifiable — holds, with an
asymmetry (§5.5).** A block whose defining module has no copy on the
invoking node raises `error:undef`; a block whose module is loaded at a
*different* version (a different compiled identity for the same module
name — the deployment-skew case) raises `error:{badfun, Fun}`. The two
reasons are not symmetric: `{badfun, Fun}` carries the fun value itself, so
`erlang:fun_info(Fun, module)` on the *reason* identifies the module
directly. The bare atom `undef` carries nothing — identification there can
only come from `erlang:fun_info/2` on the block value the dispatch layer
was about to invoke (which it always still holds, being the block argument
itself), not from the exception or its stacktrace. The Phase 3
`remote_code_mismatch` mapping needs both paths: extract the fun from the
reason when it's `{badfun, Fun}`, fall back to the caller's own held block
value for `undef`.

**(c) Non-local return across nodes — does NOT hold today (§5.1, §5.5).**
This is the negative result the spike was designed to catch. A block
containing `^`, invoked on a remote actor B during a sync call from A, does
not relay the NLR back to the defining method. `beamtalk_actor:dispatch_
user_method/4` — the dispatch path every instance-actor method runs
through (compiled `.bt` classes included: they register the same
`__methods__` map `test_counter.erl`/`test_wirecheck_actor.erl` mirror) —
wraps the block invocation in
`try Fun(...) catch Class:Reason:Stacktrace -> wrap_method_error(...) end`
with no `?IS_NLR(Reason)` exclusion, unlike `beamtalk_class_dispatch.erl`'s
`class_send_dispatch/3` / `metaclass_send_dispatch/4`, which both special-case
`throw:Nlr:_ when ?IS_NLR(Nlr) -> throw(Nlr)` specifically so ADR 0110's
relay works across that hop. The thrown `{'$bt_nlr', Token, Value, State}`
is caught, classified `runtime_error`, and reported to the sync caller as
`error:#{'$beamtalk_class' => 'RuntimeError', error := #beamtalk_error{kind
= runtime_error, details = #{original_class => throw, original_reason =>
{'$bt_nlr', Token, Value, State}}}}` — the original tuple survives only as
opaque debug detail. Two things this is **not**: it is not
distribution-specific (the identical miscategorisation reproduces on a
purely local cross-actor block invocation — this is a pre-existing ADR
0110 coverage gap, not a new wire concern), and it is not a stability bug
(the callee actor does not crash; it stays alive and keeps answering
further sends after the miscategorised reply). **This blocks Phase 3.**
Before any block may legitimately cross a node boundary and be invoked
there, `dispatch_user_method/4` needs the same `?IS_NLR` relay
`beamtalk_class_dispatch.erl` already has — filed as BT-3582, a
prerequisite tracked against this ADR's epic (BT-3577).

**(d) Async futures resolve across nodes — held for the spike's fixture,
later withdrawn (BT-4989; see the Amendment (BT-4989) section). The finding
below describes what the hand-written fixture did, not a supported path.** An async send from A to an actor on B resolves A's future with
the correct value via `beamtalk_future:resolve/2`, and rejects it on error.
Two things a Phase 3 implementer should not assume: `beamtalk_future:
await/2` signals rejection as a **`throw`** of `{future_rejected, Reason}`,
not an `error/1` (matching its own doc, easy to get wrong from the "error
handling" framing elsewhere in this ADR); and `Reason` is the bare
`#beamtalk_error{}` record only when the failing method raises it directly
(`error(beamtalk_error:new(...))`, matching `dispatch_user_method/4`'s
first catch clause) — a method that instead calls `beamtalk_error:raise/1`
on itself gets **double-wrapped**, because `raise/1`'s
`beamtalk_exception_handler:wrap/1` step is meant for the top-level
API/REPL boundary, not for an error a dispatch layer is about to wrap
again itself.

**(e) Class objects crossing nodes — holds, with an export gap (§5.1,
§5.5).** Confirmed unpatched: a class object obtained from a remote actor
instance carries the *remote* node's class gen_server pid, transparently —
a class-side send through it would silently run on the wrong node, exactly
as this ADR warns. The prototyped fix — rewrite to `{'$beamtalk_class_ref',
ClassName}` when `node(Pid) =/= node()`, resolve via
`beamtalk_class_registry:whereis_class/1` + `class_object_tag/1` on the
*receiving* node — works: a class-side send through the resolved object
runs on the receiving node. Gap: the runtime's own existing equivalent of
the resolve step, `beamtalk_behaviour_intrinsics:atom_to_class_object/1`,
is not exported (same shape as (a)'s finding) — Phase 3's real resolver
needs either that function exported or its four-line body promoted to
`beamtalk_class_registry` (which already owns both `whereis_class/1` and
`class_object_tag/1`, making it the more DDD-appropriate home than
exporting an intrinsics-module internal).

**Simplifications, for the record.** (b), (c) and (d) used raw
`__methods__`-map actor fixtures (`test_wirecheck_actor.erl`, mirroring
`test_counter.erl`) rather than compiled `.bt` classes: blocks are already
plain Erlang funs and NLR is already the raw `{'$bt_nlr', ...}` tuple at
this layer, so a compiled class would add toolchain weight without
changing what was being proven. (e) used a minimal stand-in "class"
gen_server (`test_wirecheck_fakeclass.erl`) registered the same way a real
class is, rather than booting the full compiled stdlib `Counter` class on
both peers. Neither simplification is expected to change any verdict above
— all five mechanisms tested are below the compiled/runtime-class line —
but Phase 2/3 should re-run at least (c) against a real compiled `.bt`
actor once the wire lands, since that is the one open bug.

## Amendment (BT-3633): `Node` introspection

`Node` gains per-node introspection queries, moved from `WorkspaceInterface`
(ADR 0129 amendment): `actors`, `actorsOf:`, `actorAt:`, `processes`,
`supervisors` and `shapeSkew`. Each answers a `Result(…, Error)` on every
receiver, `Node current` included, so one selector has one return type (ADR
0060). A peer is queried via `erpc` after the §9 host policy; returned actors
cross the wire per §5.1. Failures are `Error` values tagged `node_down`,
`timeout`, `insecure_distribution` or `remote_code_mismatch` (§7), never raised.

- `aNode actors` lists every live actor (a scan of actor markers; ADR 0150. It was the runtime-owned
  `beamtalk_actor_registry` process). `Actor allRegisteredOn:` (§3) still lists only
  name-registered actors, and the two doc comments say so.
- `aNode shapeSkew` is the per-node form of the §8 tally. `Workspace nodes` and
  `connectedWithSkew` are removed; the `nodes` surface operation (§10) maps
  `shapeSkew` over `Node connected`.
- `Node` stays a stateless `Value` with no class state.

## Amendment (BT-4989): remote async sends are not supported

> **Note (2026-12-24, BT-6994).** Async sends are deleted, local ones too, so
> nothing raises this error any more. The rows and passages of this ADR about
> futures and `async_send` are history.

Phase 0.5 scenario (d) showed a remote async send resolving its future. That
only worked against `test_actor_host`, a test-only receiver. No compiled actor
ever decoded the 7-element `async` envelope: the generated `handle_cast/2`
matches only the 6-element `cast` envelope, so a remote `async_send/4` to a
compiled actor fell through the callback's catch-all and its future never
resolved. No generated code or stdlib code calls `async_send/4` or
`async_send_known/5`, so nothing in the language reached the path.

**Decision (owner, 17 Nov 2026): remove the remote async path rather than
implement the receiver.** The `'$beamtalk_wire', 1, async, ...` envelope no
longer exists. `beamtalk_actor:async_send/4` and `async_send_known/5` to a
pid on another node raise `unsupported_operation` (selector = the sent
selector) immediately, for any selector not answered locally (`isAlive`,
`stop`, `kill`, `monitor`, `onExit:`, …, which behave as before). The future
is rejected first, and nothing is sent and no future watcher starts, so a
caller can never be left waiting. Local async sends are
unchanged. Sync sends (`.`) and casts (`!`) are the cross-node send kinds.

Removed with it: the remote branch of `async_send_impl/5`, the `async` clauses
of `decode_wire_cast/1`, the `async` clause of `beamtalk_actor_redaction`'s
request redaction, `test_actor_host`'s `async` routing clause, and Phase 0.5
scenario (d). A new `beamtalk_dist_wire_tests` case sends a remote
`async_send` to a compiled actor on a second node and asserts the error.

If remote async sends are wanted later, that is a new decision: the receiver
must be generated code (`handle_cast/2` decoding the envelope and resolving the
future), which changes the Core Erlang of every actor.

## Amendment (BT-5193): heal conflicts, version skew, cross-host releases

**Status:** Accepted (2026-11-25). Parts of D1 are superseded by the
Amendment (BT-5729) below: the held name is now announced, `restartChild:`
answers an error while it is held, and the resolver no longer compares start
times. Owner decisions D1–D3 on BT-5193 (epic
BT-5180), with the instruction to keep it simple. Implementation: BT-5193's
child issues.

### D1. A supervised `#global` child that loses a heal conflict stays down (§4)

A losing child is stopped with `{shutdown, global_name_conflict}`. A
`permanent` child then restart-looped, because `global:register_name/3`
answers `no` while the winner lives. The supervisor reached its maximum
restart intensity and died with its siblings, and the same failure spread up
the tree. A `transient` child stayed down; the loser's `ActorStopped` was the
only signal.

**Decision.** A **supervised** `{global, Name}` child start
(`beamtalk_supervisor:start_actor_child/3`, since BT-5729 `start_global_child/4`,
compiled and `native:` paths alike)
that finds `Name` held by a pid **on another node** answers `ignore`, not
`{error, already_started}`. An unsupervised `spawnAs:scope: #global` keeps its
`name_registered` error. If the holder is gone by the time the start looks
(`whereis_name` answers `undefined`), the start tries `register_name` once more
and otherwise keeps the error. The rule also applies to a supervisor's
*initial* start: the supervisor comes up without that child, with the warning
below. Under `one_for_one` the supervisor keeps the child spec with no pid and
siblings are unaffected; under `one_for_all` or `rest_for_one` the loser's exit
still restarts its siblings as that strategy says, and a `simple_one_for_one`
child that answers `ignore` is dropped. The start logs a warning naming the
child and the holder's node. The announcement
is the loser's existing `ActorStopped` with `reason: #globalNameConflict`; no
new announcement class is added. A later `restartChild:` retries; while the
name is still held it answers `Ok(nil)` (the child ignored the start), not an
error. (Superseded by the Amendment (BT-5729): the start announces
`SupervisionChildNameHeld`, and `restartChild:` answers `#name_registered`
while the name is held.) A holder on
the **same** node stays an error, because that is a programming mistake.

**Resolver fallback (a correction, not a new decision).** OTP runs the resolve
function once per name, on one node, in a resolver process, so it does not
block `global_name_server`; only the name exchange for that node pair waits.
Every case that cannot compare start times (an `unreachable` read, or neither
side timed) no longer calls `random_exit_name/3`, which kills with
`exit(Pid, kill)`. It keeps the pid on the lower-named node (on one node, the
lower pid) and stops the other with `stop_global_conflict_loser/1`. Equal start
times use the same rule, so every tie-break agrees. (The Amendment (BT-5729)
makes this rule the whole resolver, apart from the mixed case.) The start-time read times
out after about 1 s through a new constant, not the shared 5 s
`?BT_REMOTE_CALL_TIMEOUT`. That bounds the sync delay per conflicting name;
several conflicting names still add up. The §4 paragraphs above that name
`random_exit_name/3` as the fallback describe the behaviour before this
amendment.

*Rejected:* a standby that takes the name over when the holder dies. That is a
cluster-singleton feature and needs its own ADR.

### D2. Cross-host releases: an explicit, TLS-only opt-in (§9)

Release nodes are pinned to one host three times: `-sname X@localhost`,
`ERL_EPMD_ADDRESS=127.0.0.1` and `inet_dist_use_interface {127,0,0,1}`. There
was no opt-out, and `tls_distribution/0` checked only the `-proto_dist`
suffix, not peer verification.

**Decision.** The loopback pins stay the default. An operator can opt in with
`RELEASE_DISTRIBUTION=tls`, `RELEASE_DIST_INTERFACE=<ip>` and
`RELEASE_HOST=<fqdn>`. The launcher then starts `-name X@<fqdn>` with
`-proto_dist inet_tls` and `-ssl_dist_optfile`. It refuses to start unless the
optfile sets `verify_peer` on both the server and client sides. It never binds
`0.0.0.0` unless the operator names it. The optfile must also set
`{fail_if_no_peer_cert, true}` on the server side; without it a server with
`verify_peer` still accepts a client that sends no certificate.
`tls_distribution/0` checks the same two settings. The whole launcher follows
the mode: `ERL_EPMD_ADDRESS` follows `RELEASE_DIST_INTERFACE`, the client verbs
(`stop`, `ping`, `remote_console`, `rpc`) use `-name` and the same TLS optfile,
and `launcher.cmd` matches `launcher.sh`. Plain TCP off-host is not offered.
The launcher sets `-sname` and `ERL_EPMD_ADDRESS` itself, so hand-editing
`vm.args` does not lift the pins; operators who want another setup start
`erl` themselves (§9.2). The opt-in waits for BT-5185: the
placeholder cookie is live during boot, which is local-only today but remote
once distribution leaves loopback. It reuses BT-5185's shared loopback parser.

*Rejected:* declaring releases same-host only and removing the
`insecure_distribution` route. It is cheaper, but leaves `tls_distribution/0`
as dead code and no supported multi-host path.

### D3. Version skew at connect is announced, never refused (§5.3)

Only class-shape skew was reported at connect. A wire-format or Beamtalk
version mismatch was silent until the first envelope failed.

**Decision.** At connect, `beamtalk_node_monitor` reads the peer's
`{wireVersion, beamtalkVersion}` alongside the shape manifest. On a mismatch it
announces one `NodeVersionSkew`. A peer too old to answer the read is announced
too, with `nil` remote fields, because that is the rolling-upgrade case this is
for. A read that **times out** is different (amended by BT-5240): it is logged
as a warning and not announced. A slow peer is not evidence of skew, so only a
real version mismatch, or a peer that answers with an error, is announced. The
same holds for a peer that drops during the read, and for one at its process
limit (amended by BT-6962): it refuses the read whatever its version. The check is tagged with the
connection it was started for, so a read that outlives a reconnect does not
announce a second event for the same peer:

```beamtalk
sealed typed Announcement subclass: NodeVersionSkew
  field: node :: Node
  field: localWireVersion :: Integer
  field: remoteWireVersion :: Integer | Nil = nil
  field: localBeamtalkVersion :: String
  field: remoteBeamtalkVersion :: String | Nil = nil
```

The connection is not refused, which keeps rolling upgrades (ADR 0125)
possible. The per-envelope `wire_version_unsupported` check (§5.2) stays the
safety net. Method-body skew (same shape, different code) and classes present
on one side only are out of scope.

*Rejected:* refusing the connection on a version mismatch. A Beamtalk version
bump is the normal state of a rolling upgrade, so refusing would forbid
rolling upgrades. (A wire-format bump cannot roll out today either way: the
envelope check accepts exactly one `?BT_WIRE_VERSION`. Accepting N-1 is a
separate decision.)

## Amendment (BT-5729): no cross-host clock comparison; a held name is announced

**Status:** Accepted (2026-12-04). Corrects §4 and D1.

### The resolver keeps the pid on the lower-named node (§4)

The start-time rule compared two `erlang:system_time(microsecond)` readings
taken on two different hosts. Wall clocks on different hosts need not agree:
clock skew or an NTP step between the two starts can make the younger actor
look older, and the resolver then kept the younger one. The earlier text
argued the rule was safe because every node computes the same answer. That
premise does not apply: OTP evaluates the resolve function **once** per
conflicting name, on one node, and its answer is the cluster's answer. The
result was always consistent; it was the *rule* that rested on clocks.

**Decision.** `resolve_global_conflict/3` keeps the pid on the lower-named node
(on one node, the lower pid) and stops the other with
`stop_global_conflict_loser/1`. It needs no clock agreement. The values of the
`'$beamtalk_actor_started_at'` markers are never compared. The marker is still
written (actor listings show it), and its **presence** still decides the
BT-4937 mixed case: when exactly one side is a Beamtalk actor with a marker
and the other reads `undefined`, the marked side is kept. That reads one fact
about each process, not two clocks. An `unreachable` read falls to the
node-name rule, as before.

The cost: the surviving actor is no longer the older one, so a long-running
actor on a higher-named node can lose to one started seconds before the heal.
Both sides kept taking traffic during the split, so neither has the "true"
state; the loser is stopped gracefully and its `ActorStopped` says why.
Choosing which side survives is a user-supplied resolver, still future work.

During a rolling upgrade (ADR 0125) a node still on a runtime older than
BT-5729 resolves by start time, and OTP runs the resolver on one node of the
pair, whichever it picks. So the clock-free rule holds for a conflict only
once both nodes of the pair run it; until then a conflict between an old and
a new node may still be decided by clocks.

*Rejected:* keeping start times and documenting the limitation. Bounding the
error needs an assumption about clock skew that Beamtalk cannot check, and a
silent wrong answer is worse than a stable, documented one.

*Rejected:* a logical clock (a cluster-wide counter or Lamport stamp). Two
partitions advance it independently, so it orders nothing across a netsplit,
which is the only time the resolver runs.

### A supervised `#global` child that does not start is announced (D1)

D1 kept a losing child down and announced only the loser's `ActorStopped`.
That leaves two cases silent: a node that boots while another node already
holds the name (no heal, no `ActorStopped`), and every later restart attempt.
The only trace was a logged warning, and `restartChild:` answered `Ok(nil)`,
which reads as success.

**Decision.** Whenever a supervised `{global, Name}` child start answers
`ignore` because the name is held on another node, the runtime announces
`SupervisionChildNameHeld` on `SystemAnnouncer current`, on the node whose child
did not start, with `supervisor`, `childId`, `childClass`, `name` and
`holderNode`. It fires on the supervisor's own start, on each OTP restart and
on `restartChild:`. The start the supervisor records carries the child id
(`beamtalk_supervisor:start_global_child/4`). While the name is held,
`restartChild:` answers `Result error:` with kind `#name_registered`, the same
kind an unsupervised `spawnAs:scope: #global` answers, with `details` `id`,
`name` and `node` (the holder's, a `Node` value like the announcement's
`holderNode`). The answer is the reason that very start recorded in the
supervisor process, not a second look at `global`, so the error and the
announcement always agree. A registration timeout (BT-5192) is still `ignore`
with only a logged warning, and `restartChild:` answers `Ok(nil)` for it: no
node is known to hold the name. A DynamicSupervisor whose child class names
its child (`withName:`, with or without `scope: #global`) starts it with the
no-arg `startChild` as before, now through
`beamtalk_supervisor:start_dynamic_named_child/3`; `startChild:` and
`startChild:name:`, which would give every child that one name, answer
`#child_start_failed` with a `type_error` cause instead of an `undef` crash.

The child still stays down: nothing watches the name. A standby that takes the
name over when the holder's node dies stays rejected here, as in D1; it is a
cluster-singleton feature with its own design questions (which standby wins,
split-brain on the next partition, the state it starts from).

## Migration Path

No existing Beamtalk code changes behaviour for local sends. Two observable
changes for code already using distribution via FFI:

1. A partition during a sync send now raises `node_down` instead of
   `actor_dead`. Code matching `#actor_dead` to detect unreachability should
   also match `#node_down`.
2. `Ets`, `AtomicCounter` and `Timer` values sent to a remote actor now raise
   `not_serialisable` in the sender instead of arriving as dangling handles.
3. Class objects sent to another node arrive as the receiving node's class of
   the same name (by-name rewrite, §5.1), not as a reference to the sender's
   class process.

## References
- Related issues: BT-3527 (this ADR), BT-3524 (versioned state), BT-3525
  (slots), BT-3528 (OTP releases), BT-2530 (announcements remote-pid fix),
  BT-3536 (shape chain/migration modules), BT-3574 (release shape preflight),
  BT-3578 (Phase 0 harness), BT-3579 (Phase 0.5 spike), BT-3582 (NLR-relay
  bug the spike found, blocks Phase 3), BT-3605 (Phase 7 — tooling, docs,
  e2e), BT-3616 (follow-up: the attach front starting as a hidden node,
  filed from BT-3605 — see Consequences § Neutral above)
- Related ADRs: 0020 (connection security), 0043 (sync-by-default
  messaging), 0058 (platform security), 0059 / 0092 (supervision + introspection),
  0060 (Result), 0069 (observability), 0079 (named registration), 0091
  (attach), 0093 (announcements), 0095 (inspector), 0097 (desktop attach),
  0101 (native objects), 0103 (sendability), 0104 (typed actor protocols),
  0110 (NLR relay), 0114 (rename), 0123 (versioned state), 0124 (slots),
  0125 (OTP releases)
- Documentation: `docs/beamtalk-language-features.md` § Actor Message Passing,
  § Named Actor Registration, § Passing Blocks Through Class Methods, § Erlang FFI;
  `docs/development/surface-parity.md`
- External: Erlang `global`, `pg`, `net_kernel:monitor_nodes/2`, `erpc`,
  `peer`; Akka Cluster membership and serialization docs; Orleans virtual
  actors; E language near/far references
