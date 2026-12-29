# Several Nodes

Part of the [language guide](beamtalk-language-features.md): `Node`, remote actors, cluster names and the security model.

## Distribution — Location-Transparent Actors (ADR 0126)

Beamtalk actors are **location-transparent**: the same `.` (sync) and `!`
(cast) sends that work between local actors work identically against an actor
running on another BEAM node in the cluster. There is no special "remote actor" type — an `Actor`
reference is an `Actor` reference, whether the process behind it lives here or
across the network.

A runnable three-node example, with a CI end-to-end run, is
[`examples/cluster`](../examples/cluster/README.md): a coordinator farms jobs
out to two worker nodes, loses one mid-call, and reassigns the work.

Distribution builds directly on the supervision, announcement, and
value-object machinery described earlier in this document; see
[ADR 0126](ADR/0126-distribution-location-transparent-actors.md) for the full
design, including the failure-mode analysis and security model this section
summarizes.

### `Node` — a first-class value

`Node` wraps a BEAM node identity (`name@host`). It is a **value, not a
proxy**: two `Node`s are equal iff their names are equal, and constructing
one never touches the network.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Node(nonode@nohost)` vs `Node(btdocs_8175@localhost)`) -->
```beamtalk
Node current                                    // => Node(nonode@nohost)
worker := (Node named: #'worker@localhost') unwrap
worker name                                     // => #'worker@localhost'
Node connected                                  // => #()  // visible connected nodes
worker connect                                  // => Result ok: Node(worker@localhost)
worker isConnected                              // => true
worker disconnect                               // => true
```

> **`disconnect` does not keep the node away.** The next send to an actor on
> that node (or `connect`/`ping`) reconnects it automatically (ADR 0126 §9, item 4;
> not when the node runs with `-kernel dist_auto_connect never`), and `NodeUp`
> fires again. Use it to drop a connection, not to fence a node
> off.

`connect` (and `ping`, which auto-connects) apply a security policy (see
Security, below): a same-host connection always succeeds; an off-host
connection is refused with `kind = insecure_distribution` unless this node
runs TLS distribution. Deciding whether a host is this host takes a name
lookup, which is bounded at 2 seconds per address family: a host that has not
resolved by then is treated as off-host. `Node named:` only validates the `name@host` shape and
never touches the network, so it always succeeds for a well-formed name —
reachability is only proven by `connect`/`ping`.

### Remote spawn and lookup

Every actor spawn/lookup class-side selector gains an `on:` variant that
targets a specific `Node`. Syntax, return types, and error kinds mirror the
local form exactly — remote spawn always answers a `Result`, because
reaching another node is an expected failure (ADR 0060), not a programming
error:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
worker := (Node named: #'worker@localhost') unwrap
c := (Counter spawnOn: worker) unwrap
c node                                          // => Node(worker@localhost)
c isRemote                                      // => true
c increment                                     // an ordinary sync send — works identically to a local actor
```

| Selector | Local form | Remote form |
|----------|-----------|-------------|
| Anonymous spawn | `spawn` | `spawnOn: node` |
| Anonymous spawn with state args | `spawnWith: args` | `spawnWith: args on: node` |
| Named + registered spawn | `spawnAs: name` | `spawnAs: name on: node` |
| Lookup by registered name | `named: name` | `named: name on: node` |
| List every registered actor | `allRegistered` | `allRegisteredOn: node` |

**Remote spawn is not idempotent.** A timeout after the far-side spawn
actually succeeded leaves an unowned actor running on the target node — the
spawning session has no way to tell "it never happened" from "it happened,
but the reply was lost". A named spawn (`spawnAs:on:`) retried after
`name_registered` can be recovered with `named:on:`; an anonymous `spawnOn:`
has no such recovery — retry only when idempotency doesn't matter, or use a
named spawn.

**Remote spawn creates no link and no local tracking.** The spawned actor is
never linked back to the spawning process (a link across a node boundary
would turn every partition into a local crash), and the spawning workspace
does not track it — `ActorSpawned` fires on the *target* node, not the
caller's. The actor outlives the spawning session until something else stops
it.

### Cluster-unique names — `scope: #global`

A node-local registered name (`spawnAs:`, ADR 0079) is only visible on the
node that registered it. Requesting `scope: #global` instead registers the
name **cluster-wide**, backed by OTP's `global` module:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
leader := (Scheduler spawnAs: #scheduler scope: #global) unwrap
// from any node in the cluster:
s := (Scheduler named: #scheduler scope: #global) unwrap
s tick
```

`scope: #global` is opt-in — the default stays node-local — and comes with
real operational cost, not just a lookup convenience:

> **Mesh side effects.** `global` keeps a fully connected mesh between every
> node that uses it, and OTP 25+ enables `prevent_overlapping_partitions` by
> default: on partial connectivity, `global` actively **disconnects** nodes to
> restore a consistent view. A program using `scope: #global` will observe
> `NodeDown` events **caused by `global` itself**, not by an actual network
> failure — don't assume every `NodeDown` means a real partition. `global`
> also inherits the full-mesh registry's known scaling limits (every node
> locks the global name table during a registration) — reach for it
> deliberately, not as the default choice for cluster-wide lookup.

> **Connect waits for `global`.** `Node connect` waits up to 5 s for OTP's
> `global` to sync names with the new peer, so a `scope: #global` name
> registered right after `connect` is normally visible from the peer at once.
> If the sync times out, `connect` logs it and answers `ok` anyway.

> **Registration is bounded.** Registering a global name waits for `global`'s
> cluster-wide lock, which another node may be holding. `spawnAs:scope: #global`
> waits at most 5 seconds for it; if the lock is not free by then the new
> actor is stopped and the result is an `Error` tagged `timeout`, whose
> `details` name the requested name. A supervised `withName:scope: #global`
> child in that situation is not started (a warning is logged), like one
> whose name is held on another node.

When a netsplit heals and the same global name was registered on both sides,
Beamtalk's own resolver keeps the registrant on the node whose name sorts
lower (it does not compare start times: they come from different hosts'
clocks, which need not agree) and stops the other with a `#globalNameConflict`
reason — never OTP's default `exit(Pid, kill)`, so the losing actor's
`terminate` still runs and its `ActorStopped` announcement carries the reason.
The one exception: a Beamtalk actor beats a process that is not one (an
actor started by an older runtime during a rolling upgrade, say).

A supervised `scope: #global` child whose name is held on another node — it
lost a heal conflict, or another node's supervisor started first — stays down
rather than restart-looping: its start is ignored, a warning is logged, and
`SupervisionChildNameHeld` is announced with the child's id and the holder's
node. Under `one_for_one` its siblings are unaffected. Nothing watches the
name: the child stays down until a later `restartChild:` finds it free. While
the name is still held, `restartChild:` answers `Result error:` with kind
`#name_registered`, whose `details` `node` is the holder's `Node` (the
announcement's `holderNode`). A start that is ignored because `global`'s
registration lock timed out is only logged, and `restartChild:` answers
`Result ok: nil` for it. A DynamicSupervisor whose child class names its
child (`withName:`, with or without `scope: #global`) starts it only with
the no-arg `startChild`; `startChild:` and `startChild:name:` answer
`#child_start_failed`, whose hint says the child takes no args. When a
`#global` pool child's name is held on another node, `startChild` answers the
same `#name_registered` error and adds no child (no `SupervisionChildAdded`,
no `maxChildren` slot used).

```beamtalk
SystemAnnouncer current when: SupervisionChildNameHeld do: [:e |
  e holderNode ifNotNil: [:holder |
    Transcript showCr: e name asString ++ " is held on "
      ++ holder name asString
  ]
]
```

### The wire — what crosses a node boundary, and what doesn't

A send to a remote actor is encoded before it leaves the sender and decoded
on arrival — transparently, with no change to the sending code. Every
argument and result is walked and classified:

| What you send | Crosses the wire as |
|----------------|---------------------|
| Numbers, Strings, Symbols, `Value` subclasses, `Node` | Copied, `Value` instances enveloped (version-tagged, ADR 0123/0125) |
| Actors, `Pid` | Allowed — pids are node-qualified natively; a registered-name reference is rewritten to carry its origin node |
| A class object (e.g. `Counter`) | Rewritten to a by-name reference, resolved against the **receiving** node's own class registry — a class object never crosses as a remote process reference. One that skips the wire (an FFI or `rpc`/`erpc` result, a raw Erlang message) is its name too, so it is `==` to this node's class of that name and a message to it runs here; if this node has no such class, the message raises `class_not_found` (ADR 0167). From a peer on an earlier release, an object nested deeper than the result itself or an `{ok, _}` payload is not `==` to this node's class, but messages work. Decoding a wire reference to a class not registered on the receiving node raises `class_not_found` |
| A metaclass object (e.g. `Counter class`) | Rewritten to a by-name metaclass reference (`{'$beamtalk_metaclass_ref', Name}`) and resolved to the **receiving** node's own metaclass of that name, exactly as a class object is (BT-5939); the same holds for one that skips the wire. A class not registered on the receiving node raises `class_not_found`. Nodes from before BT-5939 are not supported: they cannot exchange class or metaclass objects with this release (ADR 0158 D2 amendment) |
| Blocks (closures) | Allowed, like Erlang funs — see the caveat below |
| `IoDevice`, `ZlibStream` (`handleScope: #process`) | **Rejected** at encode time: `kind = not_serialisable` |
| `Ets`, `AtomicCounter`, `Timer` (`handleScope: #node`) | **Rejected** at encode time: `kind = not_serialisable` — a handle that names a resource on *this* node is meaningless on another |
| `Port`, `FileHandle`, `Subscription` | Flagged by the compile-time sendability check only. The wire passes them as raw terms, and they do not work on the far node |
| An unassigned `late` slot | Travels as absent; the receiver's first read raises `UninitializedStateError` (kind `#uninitialized_state_error`) |

**A block whose defining class isn't loaded (at the same version) on the node
where it runs raises `kind = remote_code_mismatch`** there — for a block
invoked during the call that received it, that's the callee, relayed back to
the sender like any other callee error; for a block stored and invoked
later, it surfaces wherever it's eventually invoked.

**Version skew is handled per message, not per connection.** An older
envelope is migrated forward through the receiving class's `migrateFromVN:`
chain; a **newer** envelope than the receiver knows is refused *before* any
migration runs, with `kind = shape_version_ahead`. Two directions of that
refusal have distinct consequences:

- **Request direction:** the sync send's reply is the error — the receiving
  actor's state is untouched, it never saw the message.
- **Reply direction — the undecodable-reply caveat:** if the *caller* can't
  decode the reply (a returned Value is newer than the caller knows), **the
  method has already run and the callee's state has already changed** — the
  caller raises `shape_version_ahead` (`details = #{direction => reply}`),
  but the actor it called is not rolled back. This is a second
  possibly-executed failure mode alongside the timeout caveat below; the ADR
  0125 rule (upgrade the *receiving* side of a class first) avoids it for
  requests, and for replies means upgrading a Value's *callers* first.

> **The timeout-vs-`node_down` caveat.** The ordinary 5000 ms sync-send
> timeout (ADR 0043) applies unchanged across the network. Erlang only
> detects a silent partition after `net_ticktime` (default 60 s) — so during
> a real partition, a sync send will normally raise `timeout` **before**
> anything raises `node_down`. These mean different things: `timeout` says
> "no answer arrived in time" (the call may still be running, or may already
> have completed on the far side — a timed-out call is at-most-once-*reply*,
> not at-most-once-*execution*, identical to a local `gen_server:call`
> timeout); `node_down` says "the runtime has confirmed the node is gone".
> Don't treat a `timeout` as proof the remote actor never ran.

**Lifecycle selectors on a remote actor (BT-5192).** `isAlive`, `kill` and
`stop` follow the same rule: when the actor's node cannot be reached they raise
`node_down` (or `timeout` when it does not answer in time), never an answer
that guesses. `isAlive` asks the actor's node (up to 5 seconds) and answers
`true` or `false` from there (an actor found with `named:on:` whose node cannot
be reached raises `node_down` too, rather than answering `false`), and
`aPid isAlive` does the same for a pid of another node; `kill`
raises `node_down` when the kill signal is
lost; `stop` raises `node_down` instead of `actor_dead`. Across a partition
the actor may well still be running.

The class depends only on what happened, never on the selector or on whether
tracing is on (BT-5729): a node
whose connection is gone is `node_down`, a node that does not answer in time
(a partition the net tick has not noticed yet, or an overloaded node) is
`timeout`, and a name not registered on a live node is `no_such_process`.
A node at its process limit has no room for the process that answers a query
(`isAlive` of a pid, looking up a name, the queries on `Node`): that is a
`resource_error`, whose `details` name the `node`, and it can pass.
That holds for a remote pid and for an actor found with `named:on:`, whose
name is looked up on its node first.

### Cluster events

Node membership and shape-version skew are observed through the ordinary
[Announcements](guide-observability.md#announcements--typed-events-adr-0093) substrate, not a
polling API — subscribe to the event class you care about:

```beamtalk
SystemAnnouncer current when: NodeUp do: [:e |
  Transcript showCr: "joined: " ++ e node name asString
]
SystemAnnouncer current when: NodeDown do: [:e |
  Transcript showCr: "lost " ++ e node name asString ++ " (" ++ e reason asString ++ ")"
]
SystemAnnouncer current when: NodeShapeSkew do: [:e |
  Transcript showCr: e node name asString ++ ": " ++ e className asString
    ++ " local v" ++ e localVersion printString ++ " remote v" ++ e remoteVersion printString
]
SystemAnnouncer current when: NodeVersionSkew do: [:e |
  Transcript showCr: e node name asString ++ " runs Beamtalk "
    ++ e remoteBeamtalkVersion printString ++ " wire v" ++ e remoteWireVersion printString
]
```

- **`NodeUp`** / **`NodeDown`** fire for every visible node join/leave
  (`NodeDown` carries a `reason` Symbol). Only *visible* nodes announce —
  hidden (tooling) nodes never produce an event. Announcements stay
  node-local (ADR 0093): each node announces its own view of membership,
  never a cluster-wide broadcast.
- **`NodeShapeSkew`** is an early-warning announcement, not a per-message
  guard: when a node connects, and again whenever a class reloads while
  peers stay connected, this node compares its own `Beamtalk shapeManifest`
  against each connected peer's and announces one event per class whose
  version differs. A peer too slow to answer, or at its process limit, is
  asked again a few times while it stays connected. Only handlers already subscribed get an event,
  so subscribe before connecting; `aNode shapeSkew` answers the count at any
  time. A skew is announced once per connection: again only if
  the class matches and then skews again, its versions change, or the peer
  reconnects. It **never refuses the connection** — doing so would make
  ADR 0125's rolling-upgrade procedure impossible — it only makes skew
  visible before the first send actually fails on it (the per-message check
  above is the real safety net). `aNode shapeSkew` (below) surfaces the same
  information as a point-in-time, queryable snapshot rather than only a
  live event stream. The count is kept on both sides: when one node reloads
  a class, both it and the peer update their counts, and each announces
  `NodeShapeSkew` if the class's skew is new to it. A class removed on
  either node (`removeFromSystem`) is no longer shared, so it drops out of
  both counts. A peer on an earlier Beamtalk release does not learn of such
  a removal: its count, and this node's count of a class it removes, keep
  the class until the nodes reconnect. Classes that change together, as in
  a bulk load, are re-checked together: one round trip per peer, not one
  per class. A re-check starts after a short window (at most half a second
  from the first change) unless one is still running against that peer;
  changes made meanwhile wait for it to finish, which can take as long as
  the remote-call timeout for a slow peer. A peer that disconnects drops
  out of the count.
- **`NodeVersionSkew`** is announced once per connect (best-effort) when
  the peer runs a different wire-format version (`localWireVersion` /
  `remoteWireVersion`) or Beamtalk version (`localBeamtalkVersion` /
  `remoteBeamtalkVersion`). A peer too old to report its versions is
  announced too, with `nil` remote fields. A peer too slow to answer, or at
  its process limit, is not: the failure is logged as a warning, because
  neither is evidence of skew.
  Like `NodeShapeSkew`, it **never refuses the connection**: a Beamtalk
  version mismatch is the normal state of a rolling upgrade. The
  per-message `wire_version_unsupported` check stays the safety net.

**Supervision-tree introspection reaches across nodes too:**
`ProcessNavigation on: aNode` snapshots the *target* node's `default`-scope
supervision tree via `erpc` (the same walk `ProcessNavigation default` runs
locally, executed remotely) and returns `Result(ProcessNavigation, Error)` —
every `SupervisionNode` in the result carries a `node` field naming which
node it came from:

<!-- btskip: does not run as written: Cannot send 'on:' to ProcessNavigation (node is unreachable) -->
```beamtalk
(ProcessNavigation on: worker) unwrap tree nodesOfKind: #beamtalkActor
```

`aNode shapeSkew` answers a node's current shape-skew count (how many classes
differ in version from this node's own); mapping it over `Node connected`
gives the cross-surface `nodes` operation reached identically from the REPL,
MCP, and LiveView surfaces (see
[`docs/development/surface-parity.md`](development/surface-parity.md)).
The per-node queries `aNode actors`, `actorsOf:`, `actorAt:`, `processes` and
`supervisors` reach a peer via `erpc` and answer `Result` values; a down peer
yields an `Error` tagged `node_down`, never a raise.

### Security model

`connect` (and anything that connects as a side effect: `ping`, a remote
spawn, `shapeManifest`) applies a host policy: a same-host connection is
always allowed; an off-host connection is refused with `kind =
insecure_distribution` unless this node runs TLS distribution
(`-proto_dist inet_tls`). This guard is advisory for the *language* surface,
not an enforcement boundary — raw `net_kernel` calls via `Erlang` FFI, and
Erlang's own auto-connect on a send to a remote pid, bypass it. There is no
cookie API at the language level (the cookie is a VM-level `-setcookie`
concern, ADR 0020/0058).

Only *visible* nodes participate in distribution transparency (spawn,
lookup, cluster events); a **hidden** node (`-hidden`) never appears in
`Node connected`, never fires `NodeUp`/`NodeDown`, and is excluded from
shape-skew checks — hidden nodes are for tooling that observes or attaches
to a cluster without joining it as a peer. Beamtalk's own attach front (ADR
0097) starts as a hidden node (BT-3616), so attaching to a cluster never fires
`NodeUp` on its members.
