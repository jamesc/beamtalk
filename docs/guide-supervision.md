# Supervision

Part of the [language guide](beamtalk-language-features.md): supervisors, restart policy, child specs and the live tree.

## Supervision Trees (ADR 0059)

Beamtalk provides declarative OTP supervision trees via `Supervisor subclass:` and `DynamicSupervisor subclass:`. This is the Beamtalk idiom for "let it crash" fault tolerance — define which actors should be restarted automatically, and how.

### Static Supervisor

Subclass `Supervisor` and override `childSpecs` to return a list of actor classes (or `SupervisionSpec` values for per-child configuration). The supervisor starts all children at startup using OTP `one_for_one` strategy by default.

> **Important:** supervisor configuration (`childSpecs`, `strategy`, `maxRestarts`, `restartWindow`; `childClass`, `maxChildren`, `childShutdown` on `DynamicSupervisor`) is **instance-side** ([ADR 0135](ADR/0135-supervisor-instances-and-start-arguments.md)). The runtime sends each setting to the supervisor being started, from inside its own OTP `init/1`: `self` is that supervisor and `self args` its start args. Reading `self args` and passing `self` as a value are fine; **sending a message to `self`** (`self count`, `self which: X`) fails the start with `#supervisor_start_failed` and a hint, because the supervisor is still starting. See [Instance configuration and start args](#instance-configuration-and-start-args-adr-0135).

```beamtalk
Supervisor subclass: WebApp
  childSpecs => #(DatabasePool, HTTPRouter, MetricsCollector)
```

Start the supervisor with `supervise`. It registers under its class name so it can be found from anywhere. `supervise` and `terminate:` both return `Result` values ([ADR 0080](ADR/0080-supervisor-lifecycle-result.md)) — use `unwrap` at boot / in the REPL, or `ifOk:ifError:` / `andThen:` for recoverable flows:

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
// Boot-style: crash on failure (application boot, test setup, REPL exploration)
app := (WebApp supervise) unwrap
// => Supervisor(WebApp, _)

// Idempotent — second call also returns a successful Result wrapping the
// already-running supervisor, without restarting
(WebApp supervise) isOk
// => true

// Recoverable form — branch on the Result explicitly
(WebApp supervise)
  ifOk:    [:sup | sup count]
  ifError: [:e | Logger error: e message]

// Find the running instance by class name (no reference needed — returns the
// bare supervisor or nil, unchanged from pre-ADR-0080 semantics)
WebApp current
// => Supervisor(WebApp, _)
```

Inspect and manage children:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
app count                                 // => 3  (number of running children)
app children                              // => the 3 running child objects, in declaration order
(app which: DatabasePool) unwrap           // => Actor(DatabasePool, _)  (running child instance)
(app terminate: HTTPRouter) unwrap        // gracefully stop a single child; Result(Nil, Error)
app stop                                  // stop the supervisor and all children (unchanged — Nil)

// After stop:
WebApp current                            // => nil
```

`terminate:` is **idempotent** — terminating a child that is already gone returns `Result ok: nil`, not an error (see [idempotent-startup convention](#idempotent-startup-convention) below).

`which:` and `terminate:` find a child by its class, including one declared `withId:`. When several children share the class, both return `Result error:` with kind `#ambiguous_child` (and `terminate:` terminates nothing); use the by-id API below then.

**By id (BT-3966).** Every child spec has an OTP id: the class name by default, or the `withId:` value (a Symbol or an Integer). These methods work on any supervisor instance — the `supervise` singleton, a `spawn`/`spawnWith:` instance, or a nested supervisor reached through `childWithId:` or `children`:

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
Supervisor subclass: ServerSupervisor
  strategy => #restForOne
  childSpecs => #(
    (Listener supervisionSpec withId: #listener withRestart: #permanent),
    (AcceptorPoolSupervisor supervisionSpec withId: #acceptorPool withRestart: #permanent))

server := ServerSupervisor spawn
server whichChildren collect: [:c | c id]       // => #(#listener, #acceptorPool)
listener := (server childWithId: #listener) unwrap
(server terminateChild: #acceptorPool) unwrap   // suspend
(server restartChild: #acceptorPool) unwrap     // resume => the new AcceptorPoolSupervisor
(server terminateChild: #acceptorPool) unwrap
(server deleteChild: #acceptorPool) unwrap      // drop the spec for good
```

| Method | Returns | Errors |
|--------|---------|--------|
| `children` | `List(Object)`: the running children, in declaration order | raises `#stale_handle` |
| `whichChildren` | `List(SupervisorChild)`: one per spec, in declaration order, incl. restarting/stopped | raises `#stale_handle` |
| `childWithId: id` | `Result`: the running child, or `ok: nil` if the spec's child is restarting/stopped | `#child_not_found`, `#type_error`, `#stale_handle` |
| `terminateChild: id` | `Result ok: nil`; idempotent for an unknown or already-gone id | `#terminate_failed`, `#type_error`, `#stale_handle` |
| `restartChild: id` | `Result`: the newly started child | `#child_not_found`, `#child_running`, `#child_start_failed`, `#type_error`, `#stale_handle` |
| `deleteChild: id` | `Result ok: nil` | `#child_not_found`, `#child_running`, `#type_error`, `#stale_handle` |

A `SupervisorChild` is a value with `id`, `child` (nil unless running), `status` (`#running`, `#restarting` or `#stopped`), `type` (`#worker` or `#supervisor`) and `childClass` (nil for a non-Beamtalk module), plus `isRunning` and `isSupervisor`.

> **`restartChild:` needs a `#permanent` or `#transient` child.** The default restart policy is `#temporary`, and OTP removes a temporary child's spec as soon as it terminates, so `restartChild:` on it returns `#child_not_found` (and `terminateChild:` on it again returns `ok: nil`). Declare `withRestart: #permanent` on children you suspend and resume.

**Breaking (BT-3966):** `Supervisor>>children` used to return the child ids as Symbols. It now returns the running child objects, the same as `DynamicSupervisor>>children`; use `whichChildren collect: [:c | c id]` for the ids.

`DynamicSupervisor` has `children -> List(C)`: its live children (restarting ones left out, order unspecified). It copies the whole child list out of the supervisor in one message, O(n) in the number of children, so use it for bulk operations (drain, broadcast) and `startChild:name:` + `ChildClass named:` to find one child. `simple_one_for_one` children have no ids, so `DynamicSupervisor` has no `whichChildren`/`childWithId:`/`restartChild:`/`deleteChild:`; its `terminateChild:` takes the child object.

### Configuration Defaults

Override these instance methods in your subclass to customise restart behaviour:

| Method | Default | Description |
|--------|---------|-------------|
| `childSpecs` | (required) | The children of a static `Supervisor` |
| `strategy` | `#oneForOne` | OTP restart strategy (`#oneForOne`, `#oneForAll`, `#restForOne`) |
| `maxRestarts` | `10` | Max restarts before supervisor gives up |
| `restartWindow` | `60` | Time window (seconds) for `maxRestarts` |
| `childClass` | (required) | The child class of a `DynamicSupervisor` |
| `maxChildren` | `#infinity` | `DynamicSupervisor` child limit |
| `childShutdown` | `nil` | `DynamicSupervisor` child shutdown timeout |
| `initialize` | no-op | Hook run once after a top-level start, in the caller |
| `args` | — | The start args (`nil` for `supervise`); not overridden |

```beamtalk
Supervisor subclass: CriticalApp
  childSpecs => #(Database, Cache)
  strategy => #oneForAll       // restart all if any child crashes
  maxRestarts => 3             // give up after 3 crashes in 60 seconds
```

<a id="instance-configuration-and-start-args-adr-0135"></a>

### Instance configuration and start args (ADR 0135)

Configuration is a property of a running supervisor, so it lives on the instance side and is read **from the supervisor being started**, inside its OTP `init/1`. `self` is that supervisor's handle and `self args` its start args, so the same class can be configured differently per instance. `supervise` starts with `nil` args; a supervisor started as a `DynamicSupervisor` child with `startChild: args` gets `args`. OTP restarts replay the same args, so a restarted supervisor recomputes the same configuration. `sup args` also works from outside (it raises `#stale_handle` for a stopped supervisor).

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
DynamicSupervisor(Handler) subclass: ConnectionSupervisor
  childClass => self args at: #handler
  maxChildren => self args at: #numConnections
  childShutdown => self args at: #shutdownTimeout

DynamicSupervisor(ConnectionSupervisor) subclass: ServerPools
  childClass => ConnectionSupervisor

pools := ServerPools supervise unwrap
small := (pools startChild: #{#handler => Echo, #numConnections => 10, #shutdownTimeout => 5000}) unwrap
small maxChildren        // => 10
(small args at: #handler) // => Echo
```

Rules for configuration methods:

- **Do not send messages to `self`.** They run inside the supervisor's own `init/1`; a message to the supervisor is a call to itself, which OTP rejects (`calling_self`). The start fails with `#supervisor_start_failed` and the hint "configuration methods run inside the supervisor's init; use `self args` and return specs, do not send messages to `self`". Passing `self` *as a value* (for example in a child's args, so the child can reach its parent) is the intended use.
- **Never synchronously call a supervisor from code it is waiting on**: its configuration methods, those of its nested supervisor children, or the `initialize` of any actor child. The supervisor is blocked in that child's start function during the initial start, every OTP restart and every `startChild:`, so a call to it or an ancestor hangs (from a child's `initialize`, until the 5 s start timeout, which fails the start). The compiler cannot check this.
- **Each setting is a separate send**, so expensive work (reading files, say) belongs in `childSpecs` only.
- **Arg lifetime:** args are replayed on every restart, so any pid or handle in them must outlive the child (an ancestor's handle does; a caller's pid or a socket does not).
- A configuration method that raises, or returns an invalid value (`maxChildren`, `childShutdown`), fails the start once with `#supervisor_start_failed` (or fails the parent's start for a nested supervisor), carrying the error's hint.

The post-start hook is the instance-side `initialize` (it was `class initialize: sup`). It runs once per top-level start, in the caller's process after the supervisor has started, so `self` is the supervisor and messages to it work. If it raises, the supervisor is stopped and the start fails: `spawn` and `spawnWith:` re-raise the error, while `supervise`, `spawnAs:` and `spawnWith:as:` answer `Result error:` with kind `#supervisor_start_failed` (as `Actor spawnAs:` does). Concurrent `supervise` calls on one class are served in arrival order; one that waits too long behind a start that does not finish also answers `#supervisor_start_failed`. Only `class supervisionPolicy` stays class-side. The old class-side forms (`class children`, `class strategy`, …, `class initialize:`) are compile errors with a fix-it: drop `class`, rename `class children` to `childSpecs`, and use `self` for `sup` in `initialize`.

**For Erlang/Elixir developers.** Every OTP concept has a direct counterpart (rows marked † arrive with BT-3966):

| OTP / Elixir | Beamtalk |
|---|---|
| `supervisor:start_link(Mod, Args)` | `MySup spawnWith: args` (`spawn` passes `nil`) |
| `supervisor:start_link({local, N}, Mod, Args)` | `MySup spawnWith: args as: #n` |
| `whereis(N)` | `MySup named: #n` |
| `Mod:init(Args)` | the configuration methods, reading `self args` |
| `{ok, {#{strategy, intensity, period}, Children}}` | `strategy`, `maxRestarts`, `restartWindow`, `childSpecs` |
| `self()` inside `init/1` | `self` inside those methods |
| child spec map; Elixir `{Mod, Arg}` | `Mod supervisionSpec withId: … withArgs: …` |
| `simple_one_for_one` + template | `DynamicSupervisor` + `childClass` |
| Elixir `max_children`; child `shutdown` | `maxChildren`; `childShutdown`, `withShutdown:` |
| `which_children`, `terminate_child`, `restart_child`, `delete_child` | `whichChildren`, `terminateChild:`, `restartChild:`, `deleteChild:` † |
| "never call yourself from `init`" | the same rule; OTP's `calling_self` becomes `#supervisor_start_failed` with a hint |

Three deliberate differences:

1. `init/1` is split into one method per setting, so a subclass overrides `strategy` alone and inherits the rest. Each method is a separate send, so expensive work belongs in `childSpecs` only, not repeated in several settings.
2. `supervise` (idempotent "ensure it is running") has no OTP counterpart; it serves REPL re-evaluation and the `[application]` boot path.
3. `initialize` runs after start in the caller, where an Erlang programmer would put code after `start_link` returns.

<a id="instances-and-arguments-adr-0135"></a>

### Instances and arguments (ADR 0135)

**`supervise` ensures, `spawn` creates.** `supervise` makes sure the one class-named instance is running (registered under the class's module, found by `current`, idempotent). The spawn family makes a new instance per call, so one class can run any number of trees — one per server, per tenant, per test:

| Message (class side) | Registration | Returns |
|---|---|---|
| `supervise` | the class name, idempotent | `Result(Self, Error)` |
| `spawn` / `spawnWith: args` | none (anonymous) | `Self`; raises `#supervisor_start_failed` |
| `spawnAs: name` / `spawnWith: args as: name` | `name` | `Result(Self, Error)`; a taken name is `#name_registered` |
| `named: name` | lookup + class check | `Result(Self, Error)`: `#name_not_registered`, `#wrong_class`, `#type_error` |
| `current` | lookup by class name | `Self` or `nil` (the `supervise` instance only) |

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
a := AcceptorSupervisor spawnWith: cfg1
b := AcceptorSupervisor spawnWith: cfg2
a == b                                    // => false
AcceptorSupervisor current                // => nil   (spawned instances are not "current")
(a args at: #port)                        // => cfg1's port
a stop                                    // b keeps running

http := (ServerSupervisor spawnWith: cfg as: #http_server) unwrap
(ServerSupervisor named: #http_server) unwrap == http   // => true
```

Names are atoms: take them from a bounded, statically known set ([ADR 0079](ADR/0079-named-actor-registration.md)), never from runtime data.

- **Starts run in the caller and are unlinked.** All of these start the tree in the calling process and then unlink it, like `Actor spawn`: a supervisor that exhausts its restart intensity dies alone, without taking its caller down. Configuration may therefore send to its own class while the tree starts, also when one of that class's own class methods makes the start (`class make => self spawnWith: …`). To tie a supervisor's lifetime to something, nest it (below) or `stop` it.
- **`initialize` runs once per top-level start** (each `supervise` that started the instance, each spawn), in the caller; never for a nested instance or an OTP restart.
- **Discoverable.** `Node current supervisors` and `Node current processes` list an anonymous top-level instance while it runs and drop it after `stop`.

**Nesting with `supervisionSpec`.** A supervisor class answers `supervisionSpec` like an actor class: type `#supervisor`, shutdown `#infinity`, restart from `class supervisionPolicy` (default `#permanent`). `withId:`, `withArgs:` (the child's `self args`), `withRestart:`, `withShutdown:` and `withName:` (registers the child under a bounded name) apply; `withClassMethod:` and `scope: #global` fail the parent's start with a `#type_error`. Child ids may be Symbols or **Integers**, which suit generated pools and mint no atoms:

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
Supervisor subclass: AcceptorPoolSupervisor
  childSpecs =>
    ((1 to: (self args at: #numAcceptors)) collect: [:i |
      AcceptorSupervisor supervisionSpec withId: i withArgs: #{#id => i, #parent => self}]) asList

pool := AcceptorPoolSupervisor spawnWith: #{#numAcceptors => 3}
pool count       // => 3
(pool whichChildren collect: [:c | c id])    // => #(1, 2, 3)
```

A bare supervisor class in `childSpecs` means `X supervisionSpec`, so it is an **anonymous** child: two parents that nest the same bare class run side by side, and `InnerSup current` does not find a nested instance (use `parent which: InnerSup`). A `DynamicSupervisor` whose child class is a supervisor starts a new anonymous child per `startChild` / `startChild: args`, and `startChild: args name: n` registers it.

**The parent handle and the hang rule.** Passing `self` in a child's args (`#parent => self` above) is how a child reaches its parent; replaying it on restart is safe because a child never outlives its parent. **Never synchronously call a supervisor from code it is waiting on**: its configuration methods and those of its nested supervisor children (a call to an ancestor there hangs; a call to `self` fails fast), and the `initialize` of any actor child (a call back stalls 5 s, then fails the start with a hint naming this rule). The same goes for a call from that `initialize` to whoever is starting the supervisor or calling `startChild:` (an owner actor that passed `#owner => self`), which is blocked in that start too. This holds during the initial start, every OTP restart and every `DynamicSupervisor startChild:`. A continuation the child requests in `initialize` (`self continueWith:`) runs after its start has returned, so that is the place for a child's first call to its parent.

**A child's `initialize` completes before its start returns.** Every supervised actor child starts like `spawnWith:`: the supervisor waits for the child's `initialize` before starting the next child (children start in order, as in OTP) and before its own start returns. An `initialize` that raises fails the start: `spawn` raises, and `supervise`/`spawnAs:` answer `Result error:`, with kind `#supervisor_start_failed` and the child's error in the hint (for `startChild`, `#child_start_failed`), instead of the child crash-looping after the start reported success. This is OTP's `init/1` returning `{stop, Reason}`. On an OTP restart a failing `initialize` fails that restart, which counts against `maxRestarts`. A slow `initialize` delays the whole tree's start, and one that takes over 5 s fails it, so put slow or parent-dependent setup in a `continueWith:` step:

```beamtalk
Actor subclass: Listener
  state: port = 0
  state: parent = nil

  initialize =>
    self bind: self.port          // a raise here fails the supervisor's start
    self continueWith: #register  // runs after the start has returned

  register => self.parent count   // safe: the parent is no longer waiting
```

### Actor Supervision Policy

Each actor class declares its OTP restart policy via `class supervisionPolicy`:

```beamtalk
Actor subclass: DatabasePool
  class supervisionPolicy => #permanent   // always restart on crash

Actor subclass: RequestHandler
  class supervisionPolicy => #transient   // restart only on abnormal exit

Actor subclass: BackgroundJob
  class supervisionPolicy => #temporary   // never restart (default)
```

A subclass inherits the policy: a subclass of `DatabasePool` is restarted too, unless it declares its own. An overridden `class supervisionSpec` is inherited in the same way.

### SupervisionSpec — Per-Child Overrides

Use `SupervisionSpec` when you need to override a child's restart policy, provide startup arguments, or set a custom shutdown timeout:

```beamtalk
Supervisor subclass: WebApp
  childSpecs =>
    #(DatabasePool,
      (HTTPRouter supervisionSpec withRestart: #transient),
      (MetricsCollector supervisionSpec withId: #metrics withArgs: #{#port => 9090}))
```

Use `withShutdown:` to set how long a child gets to stop when its supervisor shuts it down — for children that need time to drain connections or flush state. The value is a `ShutdownTimeout`: an Integer (milliseconds, at most 4294967295), `#infinity` (wait as long as it takes) or `#brutalKill` (kill at once; `terminate:` does not run). The default is 5000ms for workers and `#infinity` for nested supervisors. On shutdown the supervisor sends the child `exit(Pid, shutdown)`; a child that has not exited within the timeout is killed, and `onExit:` observers see the reason `#killed`. Only an actor that overrides `terminate:` traps exits, so only such an actor uses the time — any other actor exits as soon as it is told to. `stop` waits for the shutdown to finish, so a long timeout (or `#infinity`) can block the caller of `stop` that long. Any other value makes `supervise` return `Result error:` with kind `#supervisor_start_failed`.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
HttpServer supervisionSpec withShutdown: 30000        // 30s graceful shutdown
SessionCache supervisionSpec withShutdown: #brutalKill // no cleanup needed
```

Use `withName:` (and the `withName:withRestart:` / `withName:withArgs:` / `withName:withRestart:withArgs:` combinators) to have the supervisor register the child atomically under a Symbol name on each restart. Named specs emit a `#spawnAs:` / `#spawnWith:as:` startFn so re-registration happens in the same OTP call that starts the process — held `Actor named:` references survive restarts (see [ADR 0079](ADR/0079-named-actor-registration.md) and the Actor Named Registration section below). `name` and `classMethod` cannot be combined on the same spec.

```beamtalk
Supervisor subclass: WebApp
  childSpecs =>
    #((Counter supervisionSpec withName: #counter withRestart: #permanent))
```

### Dynamic Supervisor

Subclass `DynamicSupervisor` to manage pools of actors started at runtime. Override `childClass` to declare which actor class the pool manages.

```beamtalk
DynamicSupervisor(Worker) subclass: WorkerPool
  childClass => Worker
```

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
pool := (WorkerPool supervise) unwrap
// => DynamicSupervisor(WorkerPool, _)

// Start children dynamically — startChild returns Result(C, Error) where C is
// the DynamicSupervisor's child class parameter (Worker here)
w1 := pool startChild unwrap        // => Actor(Worker, _)
w2 := pool startChild unwrap        // => Actor(Worker, _)
pool count                          // => 2

// Start a child with custom init args — args is passed to the child's init/1
// the same way ActorClass spawnWith: args would
w3 := (pool startChild: #{#label => "y"}) unwrap   // => Actor(Worker, _)

// Recoverable variant — useful when a failing init should not abort the caller
pool startChild
  ifOk:    [:w | w process: 21]
  ifError: [:e | Logger warning: e message]
pool count                          // => 4

// Terminate a specific child — idempotent (Ok(nil) even if already gone)
(pool terminateChild: w1) unwrap    // => nil
pool count                          // => 3

// Stop the whole pool (unchanged — Nil, let-it-crash teardown)
pool stop
WorkerPool current                  // => nil
```

**Capping the pool with `maxChildren`.** Override `maxChildren` (default `#infinity`) to bound the number of live children — the Beamtalk equivalent of Elixir `DynamicSupervisor`'s `max_children`. Once the pool holds that many children (`count`, plus any child whose automatic restart is pending), `startChild`, `startChild:` and `startChild:name:` return `Result error:` with kind `#max_children` (the error's details carry the limit) instead of starting a child; terminating a child frees a slot. Automatic restarts of existing children are never refused. The value must be a non-negative Integer or `#infinity` — anything else makes `supervise` return `Result error:` with kind `#supervisor_start_failed` (or, for a pool nested under a static `Supervisor`, fails the parent's start) — and is read from the instance each time the supervisor (re)starts, so it may depend on `self args`.

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
DynamicSupervisor(Worker) subclass: ConnectionPool
  childClass => Worker
  maxChildren -> Integer => 2

pool := (ConnectionPool supervise) unwrap
w := pool startChild unwrap        // => Actor(Worker, _)
pool startChild unwrap             // => Actor(Worker, _)
pool startChild error kind         // => #max_children
(pool terminateChild: w) unwrap    // => nil
pool startChild isOk               // => true
```

The limit is checked by the calling process just before the start, so it is exact when a single process starts children (e.g. one acceptor per pool) — concurrent starters racing past the check can briefly overshoot it by up to the number of racers.

**Graceful child shutdown with `childShutdown`.** Override `childShutdown` to set how long each child gets to stop when the pool is stopped (by `stop`, or by a parent supervisor) — a pool-wide analogue of the `shutdown:` option Elixir `DynamicSupervisor` takes per child. It takes the same `ShutdownTimeout` values as `SupervisionSpec withShutdown:` (an Integer in milliseconds, `#infinity` or `#brutalKill`). The default, `nil`, keeps the child class's own `supervisionSpec` value: 5000ms (the OTP default) for an actor, or `#infinity` for a supervisor. A child that overrides `terminate:` gets the full time to finish; one that overruns is killed (`onExit:` reason `#killed`). All children are told to stop at once and share one deadline. Keep `#infinity` for a supervisor child class: a finite value can kill it while it is still stopping its own children (the runtime logs a warning). The value applies to every child of the pool — OTP's `simple_one_for_one` keeps a single child spec for all dynamic children, so there is no per-`startChild:` override; the value is per pool instance, so compute it from `self args` (or use a separate pool class) for children that need a different timeout. An invalid value makes `supervise` return `Result error:` with kind `#supervisor_start_failed`.

```beamtalk
DynamicSupervisor(Connection) subclass: ConnectionPool
  childClass => Connection
  childShutdown -> Integer => 15000   // let in-flight requests finish
```

**Automatic restart replays per-child args.** OTP tracks the exact args each dynamically-started child was started with. A child started via `startChild: args` that later crashes under a `#permanent` or `#transient` restart policy comes back with those same args, not blank defaults. A child started via the no-arg `startChild` restarts the same way. Restart re-runs `init/1` from scratch — it does not resume the child's prior runtime state.

**Named dynamic children — identity that survives restart.** `startChild:` alone gives you a pid, and a `simple_one_for_one`-restarted child comes back as a *different*, unlabelled pid — there is no `which:` on `DynamicSupervisor` to rediscover it, and `children` answers unlabelled handles in unspecified order (see below). `startChild: args name: aSymbol` closes that gap by combining args-replay with [named actor registration](ADR/0079-named-actor-registration.md): the child starts under `{local, aSymbol}` registration, and because OTP replays each dynamic child's own start args (including the name) on automatic restart, a crashed named child re-registers under the same name every time.

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
DynamicSupervisor(Monitor) subclass: CheckRegistry
  childClass => Monitor

pool := (CheckRegistry supervise) unwrap
m := (pool startChild: #{#check => "db"} name: #dbCheck) unwrap
// => Actor(Monitor, _)

// ... time passes; #dbCheck's process crashes and OTP restarts it ...

current := (Monitor named: #dbCheck) unwrap   // re-resolves to the NEW pid
current isAlive                                // => true
```

`aSymbol` should come from a bounded, statically-known namespace (e.g. a fixed set of configured checks/workers) — the same atom-exhaustion guidance that applies to `Actor>>spawnAs:` applies here, since names are Erlang atoms.

**Why no `which: id` method on `DynamicSupervisor`.** Static `Supervisor>>which:` (below) works because OTP's plain `one_for_one` gives every statically-declared child a stable childspec id. `DynamicSupervisor`'s `simple_one_for_one` children are anonymous — matched only by pid — and `supervisor:which_children/1` is a documented performance cliff at scale (it copies the whole child list out of the supervisor process in one message). `startChild:name:` + `Actor named:` gives "find this dynamic child again by a stable identity, surviving restart" without either limitation: a `whereis/1`-backed point lookup, not a full-list scan. This differs from `DynamicSupervisor>>count`, which only reports an aggregate number with no per-child identity at all.

### Nested Supervisors

Supervisors can be nested — include another supervisor class in `childSpecs`:

```beamtalk
Supervisor subclass: AppRoot
  childSpecs => #(DatabaseSupervisor, WebTierSupervisor, MetricsSupervisor)
```

A nested supervisor class goes through its `supervisionSpec` like any child (type `#supervisor`, shutdown `#infinity`, restart `#permanent` by default), so it is an anonymous child linked into the tree; use `X supervisionSpec withId: … withArgs: …` to give it an id or start args, and nest several of one class (see [Instances and arguments](#instances-and-arguments-adr-0135)). The outer supervisor shuts down inner supervisors (and all their children) gracefully on `stop`.

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
root := (AppRoot supervise) unwrap
root count                          // => 3
(root which: DatabaseSupervisor) unwrap  // => Supervisor(DatabaseSupervisor, _)
```

### Lifecycle API returns Result (ADR 0080)

Supervisor lifecycle methods that can fail at a startup / registry boundary return a `Result`:

| Method | Signature | Error `kind`s |
|--------|-----------|---------------|
| `Supervisor class>>supervise` | `-> Result(Self, Error)` | `#supervisor_start_failed`, `#stale_handle` |
| `Supervisor class>>spawnAs: n` / `spawnWith: args as: n` (both bases) | `-> Result(Self, Error)` | `#name_registered`, `#reserved_name`, `#type_error`, `#supervisor_start_failed` |
| `Supervisor class>>named: n` (both bases) | `-> Result(Self, Error)` | `#name_not_registered`, `#wrong_class`, `#type_error` |
| `Supervisor>>terminate: aClass` | `-> Result(Nil, Error)` | `#terminate_failed`, `#stale_handle` |
| `Supervisor>>which: aClass` | `-> Result(Object, Error)` | `#ambiguous_child`, `#stale_handle` |
| `DynamicSupervisor class>>supervise` | `-> Result(Self, Error)` | `#supervisor_start_failed`, `#stale_handle` |
| `DynamicSupervisor>>startChild` / `startChild: args` | `-> Result(C, Error)` | `#child_start_failed`, `#max_children`, `#stale_handle` |
| `DynamicSupervisor>>startChild: args name: aSymbol` | `-> Result(C, Error)` | `#child_start_failed`, `#max_children`, `#name_registered`, `#reserved_name`, `#stale_handle` |
| `DynamicSupervisor>>terminateChild: child` | `-> Result(Nil, Error)` | `#terminate_failed`, `#stale_handle` |

`stop`, `current`, `children`, and `count` do not return a `Result` — they are teardown / lookup / inspection operations over an already-valid handle and follow let-it-crash semantics (teardown) or nil-on-miss (lookup), matching the rules established in [ADR 0079](ADR/0079-named-actor-registration.md) for the parallel `Actor` surface.

This mirrors `Actor spawnAs:` / `Class named:` from the [Actor Named Registration](#actor-named-registration-adr-0079) section — both APIs speak `Result` at registry / lifecycle boundaries so call sites that chain actor spawns and supervisor operations stay on a single error idiom.

Errors carry structured `beamtalk_error` values (ADR 0015) with a Symbol `kind` and a human-readable `message`. REPL display shows them as `Result error: <kind> error in '<selector>' on <Class>` followed by a `Hint:` line, so they are greppable in logs and aggregatable in metrics.

<a id="supervisor-idempotent-startup-convention-adr-0080"></a>

### Idempotent-startup convention

Across every supervisor lifecycle method, **an operation returns a successful `Result` when the caller's target end state is already in effect**, regardless of whether this call or a prior one established it. The rule is "does the target state hold *now*?" — not "did this call change the input?"

| Method | Target state | Idempotent case |
|--------|--------------|-----------------|
| `supervise` | "this supervisor is running" | OTP `{already_started, Pid}` → `Result ok: sup` |
| `startChild` / `startChild:` | "a child of the configured class is running" | fresh start → `Result ok: child` |
| `terminate:` / `terminateChild:` | "this child is not running" | OTP `{error, not_found}` → `Result ok: nil` |

This matters in practice: you can call `WebApp supervise` at every entry point of your application without branching on "is this the first call?" — the second caller gets the already-running supervisor back in the `ok` branch. Similarly, a cleanup path that calls `app terminate: StaleChild` succeeds whether the child was still alive or already gone, so you never have to swallow a raise to express "stop it if it's running."

`Error` is reserved for outcomes the caller cannot trivially ignore:
- `#supervisor_start_failed` — `start_link` returned a non-`already_started` reason (init crash, config error, resource exhaustion).
- `#child_start_failed` — child's `init/1` raised, or the supervisor rejected the spec. As for `#supervisor_start_failed`, `details` carries the child's own error as `cause`, or, when there is none, the `reason`: `#system_limit` when the node is at its process limit.
- `#terminate_failed` — `supervisor:terminate_child/2` returned a reason other than `not_found`.
- `#stale_handle` — the supervisor is not running, or exited while the call was under way (killed, stopped, or out of restarts). `details` carries `reason` (`#noproc` for one already gone). No handle call leaks the raw exit.
- `#node_down` — the handle names a supervisor on another node that cannot be reached (down, partitioned, or too slow to answer). The supervisor may still be running, so this is not a stale handle; `details` carries `node` and `reason` (`#nodedown`, `#noconnection` or `#timeout`). Every supervisor handle call (`args`, `count`, `stop`, the child calls above) reports it the same way, where a local handle would report `#stale_handle`.
- `#resource_error` — the handle names a supervisor on a node that is at its process limit, so that it could not be asked; `details` carries `node` and `reason` (`#system_limit`).

`isAlive` and `stop` are sealed on `Supervisor` and `DynamicSupervisor`: the runtime answers them on a handle without a method lookup, so overriding either is a compile error. `isAlive` on a remote supervisor asks its node, as it does for an actor, and raises `#node_down` (as above, `reason` `#noconnection` or `#timeout`) when that node cannot answer.

### Call-site patterns

**Boot-style: crash on failure.** Use `unwrap` at application boot, test setup, and in the REPL — the resulting exception carries the structured error payload.

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
app  := (WebApp supervise) unwrap
pool := (WorkerPool supervise) unwrap
w    := pool startChild unwrap
```

**Recoverable: branch on the Result.** Use `ifOk:ifError:` (or `andThen:` / `mapError:`) when a failure should be logged or retried rather than crashing the caller.

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
(WebApp supervise)
  ifOk:    [:sup | Logger info: "app started with " ++ sup count asString ++ " children"]
  ifError: [:e   | Logger error: e message]

pool startChild
  ifOk:    [:worker | worker process: job]
  ifError: [:e      | Logger warning: "worker start failed: " ++ e message]
```

**Idempotent terminate.** `terminate:` / `terminateChild:` naturally express "make sure this child is gone" — no special-casing required.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Before ADR 0080 — had to swallow Error because not_found raised
[app terminate: Counter] on: Error do: [:_e | nil]

// After — idempotent: returns Result ok: nil whether fresh terminate or already gone
(app terminate: Counter) unwrap
// real failures still surface as Result error: terminate_failed error
(app terminate: Counter) ifError: [:e | Logger warning: e message]
```

See [ADR 0080](ADR/0080-supervisor-lifecycle-result.md) §Migration Path for the full mechanical rewrite guide and common gotchas (chained sends on the return value, type-narrowing in tests, REPL display changes).

### BEAM Mapping

| Beamtalk | BEAM |
|----------|------|
| `Supervisor subclass:` | `-behaviour(supervisor)` with `one_for_one` |
| `DynamicSupervisor(C) subclass:` | `-behaviour(supervisor)` with `simple_one_for_one` |
| `supervise` | `supervisor:start_link({local, Module}, Module, nil)`, in the caller, then `unlink` |
| `spawn` / `spawnWith: args` | `supervisor:start_link(Module, Args)`, in the caller, then `unlink` |
| `spawnAs: n` / `spawnWith: args as: n` | `supervisor:start_link({local, N}, Module, Args)`, then `unlink` |
| `named: n` | `whereis(N)` plus a class check |
| `current` | `whereis(Module)` |
| nested `X supervisionSpec` | child spec `{beamtalk_supervisor, start_supervisor_child, [Module, Args]}` → `Module:start_link(Args)` |
| `count` | `supervisor:count_children/1` (active count) |
| `children` | `supervisor:which_children/1` (running child objects; ids via `whichChildren`) |
| `which: Class` | find child by module in `which_children` result |
| `withShutdown:` | `shutdown` field in child spec (default 5000ms workers, infinity supervisors; `#brutalKill` → `brutal_kill`) |
| `childShutdown` | `shutdown` field of the `simple_one_for_one` child spec |
| configuration methods | `Module:init(Args)`, run in the supervisor process |
| `args` | the `Args` passed to `init/1` |
| `stop` | `gen_server:stop/1` |

### Actor Named Registration (ADR 0079)

Actors can be registered under a Symbol name so they can be looked up without passing a reference around, and so supervised restarts stay addressable. Named lookups are **class-checked** — `Counter named: #counter` only returns the registered process if it is a `Counter` (or subclass).

<!-- btskip: does not run as written: name_registered error in 'spawnAs' on Actor -->
```beamtalk
// Atomic spawn + register — prefer this when the name is known up front
c := (Counter spawnAs: #counter) unwrap
c := (Counter spawnWith: #{#count => 10} as: #counter) unwrap

// Register an already-spawned actor (not atomic w.r.t. spawn)
(c registerAs: #counter) map: [:a | a increment]

// Typed lookup — Result(Self, Error), so `Counter named:` narrows to Counter
engine := (WorkflowEngine named: #engine) unwrap
(HTTPRouter named: #counter)
// => Result error: wrong_class error in 'named:' on HTTPRouter
//    Hint: Name 'counter' is registered to a Counter, not a HTTPRouter

// Instance queries
c registeredName    // => #counter  (or nil if unnamed)
c isRegistered      // => true

// Idempotent release
c unregister        // => ok

// Discover all currently-registered Beamtalk actors
Actor allRegistered       // => #(Actor(TranscriptStream, registered, Transcript), Actor(Counter, registered, counter))
```

**Restart survival.** When a named actor is started under a supervisor (via `SupervisionSpec withName:`), the runtime dispatches sends through the registered name, not the snapshot pid. Held `Counter named: #counter` references continue to work after a supervisor restart because the name is re-registered atomically in the restarted process's `gen_server:start_link({local, Name}, ...)` call.

Errors are surfaced as `Result` values (or raised as `#beamtalk_error{}` on direct send):

| Kind | When |
|------|------|
| `name_registered` | another process is already registered under the name |
| `name_not_registered` | `named:` lookup found nothing, or a process that ended during the lookup |
| `wrong_class` | `named:` lookup found a process of a different class |
| `reserved_name` | name is in the OTP kernel / stdlib blocklist |
| `no_such_process` | send through a `{registered, Name}` proxy whose name has vanished |

See [ADR 0079](ADR/0079-named-actor-registration.md) for the full design and exposure table.

### Introspecting the Live Supervision Tree (ADR 0092)

Where supervision *syntax* declares a tree, **`Node current processes`** lets you
walk the *live* one — the dynamic counterpart to `Node current actors`, and the
process-structure twin of `SystemNavigation`. It returns a navigable
`SupervisionTree` snapshot of the running OTP supervision tree, built as a thin
wrapper over `supervisor:which_children` (no new bookkeeping process).

<!-- btskip: example output is illustrative and differs from a live run (e.g. `the snapshot root SupervisionN` vs `#SupervisionNode<#beamtalkSupe`) -->
```beamtalk
tree := Node current processes unwrap   // == ProcessNavigation default tree
tree root                          // => the snapshot root SupervisionNode
tree size                          // => total node count
tree do: [:node | Transcript showCr: node printString]
tree select: [:node | node isSupervisor]
tree findClass: Counter            // => every running Counter as SupervisionNodes
tree nodesOfKind: #beamtalkActor   // => List(SupervisionNode)
```

Each `SupervisionNode` is an immutable record:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
node pid               // => a Pid | nil   (nil for a child mid-restart)
node registeredName    // => Symbol | nil
node kind              // => #beamtalkSupervisor | #beamtalkActor
                       //    | #otpSupervisor | #otpProcess | #restarting
node behaviourClass    // => Class | nil   (nil for foreign OTP processes)
node childCount        // => Integer       (live children; supervisors only)
node strategy          // => Symbol | nil  (#oneForOne … ; supervisors only)
node restartIntensity  // => Dictionary | nil  (configured #{#maxRestarts, #window})
node children          // => List(SupervisionNode)
node parent            // => SupervisionNode | nil
node isSupervisor      // => Boolean
node isBeamtalk        // => Boolean
node status            // => Dictionary | nil   (LAZY — see below)
```

The `kind` field drives rendering: a Beamtalk class badge for `#beamtalkActor` /
`#beamtalkSupervisor` (with `behaviourClass` populated), a foreign-process badge
for `#otpSupervisor` / `#otpProcess`. A child OTP is currently restarting carries
`kind => #restarting` and `pid => nil` — the snapshot never crashes on a process
caught mid-restart.

**Snapshot semantics.** Construction freezes the tree once; iterating it never
re-enters OTP, so a walk is internally consistent and can never deadlock or block
on a busy process. Construction itself is *not* atomic, so the snapshot is a
best-effort point-in-time view — re-call `Node current processes` to refresh. A node
whose pid has since died is detected lazily: `node status` returns `nil` rather
than raising.

**Lazy state.** `node status` is *not* captured at snapshot time. Calling it
issues a timeout-guarded `sys:get_status` against the node's pid *then* —
returning a `Dictionary` for an alive, `sys`-compliant process, or `nil` for one
that is dead, timed out, or not `sys`-compliant.

**Scopes and scale.** `ProcessNavigation default` (what `Node current processes`
wraps) filters runtime plumbing; `ProcessNavigation system` shows everything,
including runtime internals — a privileged view (ADR 0091). A `from:` constructor
roots a walk at a `Supervisor` handle or a `Pid`, returning a `Result` (the root
may be dead, `stale_handle`, or on another node, `unsupported_operation`: the
walk covers the local node only). A `simple_one_for_one` `DynamicSupervisor` with more children than
the cap is reported `truncated` with its `childCount` instead of materialising
every child; full expansion is not exposed in Beamtalk yet (Erlang: `beamtalk_process_navigation:from(Root, Limit)`).

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
ProcessNavigation system tree size                 // everything, incl. infra
(ProcessNavigation from: aSup) unwrap tree         // a rooted subtree
(ProcessNavigation from: aStoppedSup)              // => Result error: stale_handle error in 'from:' on ProcessNavigation
```

See [ADR 0092](ADR/0092-supervision-tree-introspection.md) for the full design.
