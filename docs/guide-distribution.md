# Several Nodes

Part of the [language guide](beamtalk-language-features.md): `Node`, remote actors, cluster names and the security model.

An actor on another BEAM node is used like a local one: the same reference, the same sends, the same casts.

| You want | Use |
|---|---|
| a node | `(Node named: #'worker@localhost') unwrap`, `Node current` |
| to connect to it | `worker connect`, or just send something to it |
| to start an actor there | `Counter spawnOn: worker` |
| to find a named actor there | `Counter named: #counter on: worker` |
| one name for the whole cluster | `Scheduler spawnAs: #scheduler scope: #global` |
| to hear of nodes that come and go | the events `NodeUp` and `NodeDown` |

[`examples/cluster`](../examples/cluster/README.md) is a complete program with three nodes: a coordinator gives jobs to two workers, loses one during a call, and assigns the work again.

## Nodes

```beamtalk
worker := (Node named: #'worker@localhost') unwrap
worker name                               // => #'worker@localhost'
worker isConnected                        // => false
(Node named: #worker) error kind          // => #invalid_node_name
```

| Message | Answers |
|---|---|
| `Node named: #'name@host'` | a `Result` with the node. It checks the form of the name only, and asks nobody |
| `Node current` | this node |
| `Node connected` | a List of the visible nodes that are connected |
| `connect` | a `Result` with the node |
| `ping` | a Boolean; connects too |
| `isConnected`, `isCurrent` | a Boolean |
| `disconnect` | a Boolean |

- A `Node` is a value. Two are equal if their names are equal.
- **`disconnect` doesn't keep a node away.** The next send to an actor there connects again, and `NodeUp` is announced again. (Not if the node runs with `-kernel dist_auto_connect never`.)
- **Another host needs TLS:** see [Security](#security).

## Actors on Another Node

```beamtalk
Actor subclass: Counter
  state: value = 0
  increment => self.value := self.value + 1
```

```beamtalk
here := Node current                      // the same with any other node
c := (Counter spawnOn: here) unwrap
c increment                               // => 1
c node =:= here                           // => true
c isRemote                                // => false
(Counter spawnOn: worker) error kind      // => #node_down
```

| | Here | On a node |
|----------|-----------|-------------|
| Start | `spawn` | `spawnOn: node` |
| Start with state | `spawnWith: args` | `spawnWith: args on: node` |
| Start with a name | `spawnAs: name` | `spawnAs: name on: node` |
| Find by name | `named: name` | `named: name on: node` |
| All named actors | `allRegistered` | `allRegisteredOn: node` |

- **The forms with a node always answer a `Result`.** The other error kinds are those of the local form.
- **A start that times out may have worked.** Then an actor runs there that nobody knows. With `spawnAs:on:` you can find it: a second try gives `name_registered`, and `named:on:` answers the actor. With `spawnOn:` you can't.
- **The new actor isn't linked** to the process that started it, and the workspace that started it doesn't track it. `ActorSpawned` is announced on the node where it runs. It lives until something stops it.

### timeout and node_down

| Error kind | Meaning |
|---|---|
| `timeout` | no answer in time. The method may still run, or have run |
| `node_down` | the connection to the node is gone. The actor may still run |
| `no_such_process` | the node is there, but no actor has the name |
| `resource_error` | the node is at its process limit and can't answer a question such as `isAlive` or a name lookup. `details` has the `node`. It can pass |

- An ordinary send waits 5000 ms, as for a local actor. Erlang notices a silent network failure only after `net_ticktime`, 60 s by default. So you usually get `timeout` first. **Never take a `timeout` as proof that the actor didn't do it.**
- **`isAlive`** asks the actor's node, for up to 5 seconds, and raises `node_down` or `timeout` if it can't answer. It never guesses. The same holds for `aPid isAlive`.
- **`kill`** raises `node_down` if the signal is lost, and **`stop`** raises `node_down` and not `actor_dead`.

## Cluster-Unique Names

A name from `spawnAs:` is known on its own node. With `scope: #global` the whole cluster knows it, and only one actor can have it:

```beamtalk
leader := (Counter spawnAs: #leader scope: #global) unwrap
same := (Counter named: #leader scope: #global) unwrap    // from any node
same increment                                            // => 1
```

Use it on purpose, not as the default, since it has a price:

- **It connects every node to every other.** If some can't reach each other, OTP disconnects nodes to get a consistent view. So a `NodeDown` may come from this and not from the network. Each registration locks the name table on all nodes, which limits how far a cluster can grow.
- **A registration waits at most 5 seconds** for that lock. Then the new actor is stopped, and the `Result` has the error `timeout`, with the name in its `details`.
- **`connect` waits up to 5 s** until the names are exchanged. If that takes longer, it logs it and answers `ok` all the same. A name registered right after may then not be visible on the other node yet.
- **After a network split** the same name may exist twice. The actor on the node whose name sorts lower keeps it. The other is stopped with the reason `#globalNameConflict`: its `terminate:` runs, and `ActorStopped` has the reason. An actor always wins against a process that is no Beamtalk actor.

### Supervised Children with a Global Name

`Scheduler supervisionSpec withName: #scheduler scope: #global` starts the child only if no other node has the name. Otherwise it stays down, and the other children start all the same. The same happens to a child that loses its name after a network split. A warning is logged, and `SupervisionChildNameHeld` is announced:

```beamtalk
SystemAnnouncer current when: SupervisionChildNameHeld do: [:e |
  e holderNode ifNotNil: [:holder |
    Transcript showCr: "{e name} is held on {holder name}"
  ]
]
```

- **Nobody watches the name.** The child stays down until a `restartChild:` finds the name free. While it is taken, `restartChild:` answers the error `name_registered`, with the other node as `node` in `details`.
- If the lock wasn't free within 5 seconds, the child isn't started either. That is only logged, and `restartChild:` then answers `Result ok: nil`.
- **In a pool** whose child class gives its child a name (`withName:`, global or not), only `startChild` works. `startChild:` gives `child_start_failed`, and `startChild:name:` gives `type_error`. If another node has the global name, `startChild` gives `name_registered` and adds no child.

## What Crosses a Node Boundary

| What you send | On the other node |
|----------------|---------------------|
| numbers, strings, Symbols, `Value` objects, `Node` | a copy |
| actors, `Pid` | the same process. A reference by name keeps the node that it came from |
| a class, such as `Counter`, or its metaclass | that node's own class of the same name. If it has none, `class_not_found` |
| a block | works only if the class that wrote it is loaded there in the same version. Otherwise running it raises `remote_code_mismatch` |
| an unassigned `late` slot | still unassigned: reading it raises `UninitializedStateError` |
| `Ets`, `AtomicCounter`, `Timer`, `Subscription`, `FileHandle`, `IoDevice`, `ZlibStream`, and classes with [`handleScope:`](guide-actors.md#what-may-be-sent) | **refused** with `not_serialisable`: they are resources of this node. The compiler warns if it sees that the actor is on another node |
| `Port` | sent, but it doesn't work there. The compiler warns |

- The error for a block comes to the sender if the block runs during the call, and otherwise wherever it runs later.
- A class that arrives in another way, in an Erlang `rpc` result or a raw message, is this node's class too. Without one, a message to it raises `class_not_found`.

### Different Versions of a Class

Two nodes may have different [shape versions](guide-live-code.md#shape-versioning-adr-0123) of a `Value` class, for example during an upgrade. An older object is migrated on arrival with the `migrateFromVN:` methods. A newer one is refused with `shape_version_ahead`:

- **In a message,** the actor never sees it, and the sender gets the error.
- **In an answer, the method has already run,** and the actor's state has changed. Only the caller can't read the answer. `details` has `#direction => #reply`.

So upgrade the receiving side first: the actors for what you send, the callers for what they get back.

## Cluster Events

Nodes that come and go are [announcements](guide-observability.md#announcements). Each node announces what it sees itself.

```beamtalk
SystemAnnouncer current when: NodeUp do: [:e |
  Transcript showCr: "joined: {e node name}"
]
SystemAnnouncer current when: NodeDown do: [:e |
  Transcript showCr: "lost {e node name} ({e reason})"
]
SystemAnnouncer current when: NodeShapeSkew do: [:e |
  Transcript showCr: "{e node name}: {e className} here v{e localVersion}, there v{e remoteVersion}"
]
SystemAnnouncer current when: NodeVersionSkew do: [:e |
  Transcript showCr: "{e node name} runs Beamtalk {e remoteBeamtalkVersion}, wire v{e remoteWireVersion}"
]
```

| Event | When |
|---|---|
| `NodeUp`, `NodeDown` | a visible node joins or leaves. `NodeDown` has a `reason`, a Symbol |
| `NodeShapeSkew` | a class has another shape version on a connected node; one event for each class |
| `NodeVersionSkew` | at the connect, if the other node has another version of Beamtalk (`localBeamtalkVersion`, `remoteBeamtalkVersion`) or of the wire format (`localWireVersion`, `remoteWireVersion`). For a node too old to tell, the remote ones are `nil` |

- **Neither skew event refuses a connection,** since different versions are normal during an upgrade. A message that can't be read fails by itself, with `shape_version_ahead` or `wire_version_unsupported`.
- **Subscribe before you connect:** earlier events don't come again.
- **`NodeShapeSkew` is checked** at the connect and when a class is reloaded, on both nodes, shortly after the change. It comes once per connection, and again only if the versions change, or match and then differ again.
- A node that is too slow or at its process limit is asked again a few times for `NodeShapeSkew`. For `NodeVersionSkew` a warning is logged.
- A class that is removed on one node no longer counts. If the other node runs an earlier release, it counts until the nodes connect again.

### Asking a Node

| Message | Answers a `Result` with |
|---|---|
| `aNode shapeSkew` | how many classes have another shape version there, also without a subscription. Needs a connection: it doesn't connect by itself |
| `aNode shapeManifest` | the shape versions of its classes |
| `aNode actors`, `actorsOf: aClass`, `actorAt: pidString` | its actors |
| `aNode processes`, `aNode supervisors` | its [supervision tree](guide-supervision.md#looking-at-the-live-tree); the supervisor of its application and those started with `spawn` and the like, or with `Workspace startSupervisor:` |
| `ProcessNavigation on: aNode` | the same tree; each `SupervisionNode` has the `node` that it is on |

```beamtalk
here actors isOk                                        // => true
(ProcessNavigation on: here) isOk                       // => true
worker actors error kind                                // => #node_down
```

A node that can't be reached gives an error in the `Result`, `node_down`, and nothing is raised.

## Security

- **`connect` refuses a node on another host** with `insecure_distribution`, unless this node uses TLS (`-proto_dist inet_tls`). So do a remote spawn, `shapeManifest` and the other questions to a node, and `ping` answers `false`. A node on this host is always allowed. If the host's name can't be resolved within 2 seconds (for IPv4 and IPv6 each), it counts as another host.
- **That check is a help, not a wall.** Erlang calls to `net_kernel`, and a send to a pid on another node, connect without it.
- **Hidden nodes** (`-hidden`) are for tools that look at a cluster without joining it. They aren't in `Node connected`, and cause no events and no skew checks. Beamtalk's own way to attach to a running node uses one, so its nodes don't announce `NodeUp`.
- **The cookie** is set for the VM, with `-setcookie`. Beamtalk has no message for it.

(ADR [0126](ADR/0126-distribution-location-transparent-actors.md))
