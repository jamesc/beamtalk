# Watching a Running System

Part of the [language guide](beamtalk-language-features.md): tracing, telemetry events and announcements.

**On this page:** [Actor Observability and Tracing (ADR 0069)](#actor-observability-and-tracing-adr-0069) · [Application Telemetry Events (ADR 0069 amendment)](#application-telemetry-events-adr-0069-amendment) · [Announcements — Typed Events (ADR 0093)](#announcements--typed-events-adr-0093)

## Actor Observability and Tracing (ADR 0069)

The `Tracing` class provides actor observability and performance telemetry. It is a sealed, class-only facade (like `System` and `Logger`) — all methods are class-side, there are no instances. See [ADR 0069](ADR/0069-actor-observability-and-tracing.md) for the full design. To emit your own application events, use `Telemetry` ([Application Telemetry Events](#application-telemetry-events-adr-0069-amendment)).

Tracing is opt-in, at two levels. While both are off (the default) an actor send does no tracing work beyond reading one flag ([ADR 0069 amendment, BT-5984](ADR/0069-actor-observability-and-tracing.md#amendment-2026-12-12-aggregates-are-opt-in-bt-5984)):

- **Aggregate stats** — per-class, per-method exact call counts and durations. Turned on with `Tracing enableStats` (or the app env `{beamtalk_runtime, tracing_stats, true}` at boot). They are recorded directly on the send path and do not depend on the opt-in actor-dispatch telemetry events ([below](#application-telemetry-events-adr-0069-amendment)). While they are off `stats`, `statsFor:`, `slowMethods:`, `hotMethods:` and `errorMethods:` answer empty (`#{}` or `[]`, never an error).
- **Detailed trace events** — individual call/return/error records captured to a ring buffer, plus per-actor aggregates. Requires explicit `Tracing enable`, which implies `enableStats`.

`bottlenecks:`, `healthFor:` and `systemHealth` read live process state, so they work with both levels off.

### Finding What Is Slow: `Tracing profile:`

Start here. `Tracing profile: [ ... ]` turns the per-class stats on for one block, runs it, puts the stats back as they were (also when the block raises), and answers a `TracingProfile`: the block's value, its wall time and the methods that cost the most.

<!-- btskip: does not run as written: Undefined function: bt@counter>>spawn -->
```beamtalk
c := Counter spawn
profile := Tracing profile: [10 timesRepeat: [c increment]. c getValue]
profile value
// => 10
profile
// => Profile: 0.412 ms wall, value 10
//      method                            calls    total us     mean us  errors
//      Counter>>increment                   10         212      21.200       0
//      Counter>>getValue                     1          18      18.000       0
profile methods first
// => #{#class => "Counter", #selector => #increment, #calls => 10, #total_us => 212, #mean_us => 21.2, #errors => 0}

// The 3 most expensive methods instead of 10
Tracing profile: [workload run] top: 3
```

- `methods` is a list of dictionaries, ordered by total time then call count, at most `top` (default 10). `errors` counts calls that raised or timed out. `profile asDictionary` is `#{#value, #wall_ms, #methods}`, the shape the MCP `profile` tool returns.
- Only what ran during the block is counted. Earlier activity is excluded, and stats that were already on stay on with their numbers untouched. A block that raises restores the stats, then re-raises.
- Profiles may overlap (nested, or from several processes). Each one reports everything that ran on the node in its own window.
- Only actor sends are counted. A block passed to `profile:` can read variables of the surrounding code but not assign them (ADR 0133): return the value from the block instead.
- A non-Block argument raises `type_error`; `top:` must be a positive Integer.
- The same report is available from MCP (`profile`, and `profile: true` on the `test` tool) and the CLI (`beamtalk test --profile`, in `--format json` as `profile`). See [surface parity](development/surface-parity.md).

### Tracing Lifecycle

```beamtalk
// Record only the per-class aggregates (cheap; no per-actor rows or events)
Tracing enableStats
// => nil

// Check if stats are recorded
Tracing isStatsEnabled
// => true

// Stop recording them (stats, hotMethods: etc. then answer empty)
Tracing disableStats
// => nil

// Enable detailed trace capture (implies enableStats)
Tracing enable
// => nil

// Check if tracing is active
Tracing isEnabled
// => true

// Disable trace capture (class aggregates continue if stats are on;
// per-actor detail is dropped)
Tracing disable
// => nil

// Clear all trace events and aggregate stats
Tracing clear
// => nil
```

### Aggregate Stats (Opt-In)

Aggregate stats are collected for every actor dispatch while stats are on (`Tracing enableStats`, or `Tracing enable`), even when trace capture is disabled. They are off by default. They include call counts, total duration, min/max/average times, and error counts. Stats are keyed by class: one `"class:<Class>"` entry per class with per-method figures. While tracing is enabled, `stats` additionally holds one entry per pid with live actors' per-actor detail.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#{...}  (Dictionary keyed by "` vs `#{}`) -->
```beamtalk
// All stats: class entries while stats are on, plus per-actor entries while tracing is enabled
Tracing stats
// => #{...}  (Dictionary keyed by "class:<Class>", and by pid while enabled)

// Stats for a specific actor (only collected while tracing is enabled;
// answers #{} when tracing or stats are off)
Tracing statsFor: myCounter
// => #{...}
```

### Trace Event Queries

When trace capture is enabled, individual call events are recorded to a ring buffer. These are available for querying even after the actor has stopped.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#(...)` vs `#()`) -->
```beamtalk
// All captured events (newest first)
Tracing traces
// => #(...)

// Events for a specific actor
Tracing tracesFor: myCounter
// => #(...)

// Events for a specific actor + method
Tracing tracesFor: myCounter selector: #increment
// => #(...)
```

### Analysis Methods

Analysis methods compute rankings from aggregate stats. Each takes a limit parameter for the number of results.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#(...)` vs `#()`) -->
```beamtalk
// Top N methods by average duration (slowest first)
Tracing slowMethods: 10
// => #(...)

// Top N methods by call count (most called first)
Tracing hotMethods: 10
// => #(...)

// Top N methods by error + timeout rate
Tracing errorMethods: 5
// => #(...)

// Top N actors by message queue length (live snapshot over every
// registered actor, whether or not tracing is enabled)
Tracing bottlenecks: 5
// => #(...)
```

### Live Health

Health methods provide point-in-time snapshots of actor and VM state.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Per-actor health: queue depth, memory, reductions, status
Tracing healthFor: myCounter
// => #{"queue_depth" => 0, "memory_kb" => 10, "status" => #waiting, ...}

// VM overview: schedulers, memory, process count, run queues
Tracing systemHealth
// => #{"scheduler_count" => 8, "process_count" => 42, ...}
```

For a single answer, or for a process that is not an actor, ask the `Pid` or `System`. The `Pid` methods answer a snapshot, or `nil` for a process that has ended. For a pid on another node they ask that node, and raise `node_down` or `timeout` if it cannot answer.

| Method | Returns | Description |
|--------|---------|-------------|
| `actor pid mailboxSize` | `Integer \| Nil` | Messages that wait |
| `actor pid memory` | `Integer \| Nil` | Bytes the process uses, without large binaries |
| `actor pid stackTrace` | `List(StackFrame) \| Nil` | Where the process is now, as `Exception>>stackTrace` lists it |
| `System memory` | `Integer` | Bytes Beamtalk uses in total |
| `System processCount` | `Integer` | Processes on this node |
| `System processorCount` | `Integer` | Processors Beamtalk can use |

```beamtalk
Pid current mailboxSize       // => _
System processCount > 1       // => true
```

### Configuration

The trace event ring buffer has a configurable capacity (default 100,000 events). When full, the oldest events are evicted.

```beamtalk
// Query current buffer capacity
Tracing maxEvents
// => 100000

// Set buffer capacity
Tracing maxEvents: 50000
// => nil
```

### Typical Workflow

<!-- btskip: does not run as written: Undefined function: bt@counter>>spawn -->
```beamtalk
// 1. Create an actor
c := Counter spawn

// 2. Turn on the per-class aggregates (off by default; `Tracing enable` implies this)
Tracing enableStats
10 timesRepeat: [c increment]
(Tracing stats at: "class:Counter") at: "methods"
// => #{"increment" => #{"calls" => 10, ...}, ...}

// 3. Enable trace capture for detailed events
Tracing enable

// 4. Exercise the actor some more
5 timesRepeat: [c increment]

// 5. Query detailed traces
Tracing tracesFor: c selector: #increment
// => #(#{"selector" => "increment", "duration_us" => 38, ...}, ...)

// 6. Find bottlenecks
Tracing slowMethods: 5
// => #(...)

// 7. Clean up
Tracing disable
Tracing clear
```

### Propagated Context (Advanced)

Actor messages automatically carry a propagated context map across boundaries. This is invisible to Beamtalk code — no user action is required. The context enables distributed tracing when OpenTelemetry is added as a project dependency: parent/child span correlation across actor calls works immediately with no Beamtalk changes. See [ADR 0069](ADR/0069-actor-observability-and-tracing.md) for details.

### Relationship to Logging (ADR 0064)

`Tracing` and `Logger` address complementary observability concerns:

| Concern | API | ADR |
|---------|-----|-----|
| **What is happening** — log messages, debug output | `Logger info:`, `Logger enableDebug:` | [ADR 0064](ADR/0064-runtime-logging-control-and-observability-api.md) |
| **How fast is it happening** — timing, call counts, bottlenecks | `Tracing stats`, `Tracing slowMethods:` | [ADR 0069](ADR/0069-actor-observability-and-tracing.md) |

Log output goes to `workspace.log` in a workspace and to stderr in a program (`beamtalk run Class selector`, an escript); `beamtalk test` shows the log of the tests that fail. See [Where log output goes](beamtalk-tooling.md).

Runtime logging configuration lives on class-side `Logger` (BT-3653, [ADR 0129](ADR/0129-class-side-system-facades.md)): `Logger logLevel:`, `Logger logFormat:`, `Logger enableDebug:` / `disableDebug:`, `Logger debugTargets`, `Logger activeDebugTargets`, `Logger disableAllDebug` and `Logger loggerInfo`. These moved from `Beamtalk` with no shim.

## Application Telemetry Events (ADR 0069 amendment)

`Telemetry` lets Beamtalk code emit, and attach to, ordinary events on the BEAM [`telemetry`](https://hexdocs.pm/telemetry) bus, the library Phoenix, Ecto and Thousand Island use. Erlang and Elixir handlers, LiveDashboard, StatsD exporters and `opentelemetry_telemetry` see a Beamtalk event exactly as they would one emitted from Erlang. Like `Tracing`, it is a sealed class-side facade with no instances. `Tracing` observes actor dispatch; `Telemetry` is the event bus for your own application events. See the [ADR 0069 amendment](ADR/0069-actor-observability-and-tracing.md#amendment-2026-10-21-application-events-bt-4025).

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Emit one event
Telemetry execute: #(#myapp, #cache, #miss)
  measurements: #{#count => 1}
  metadata: #{#key => "user:1"}
// => nil

// Time a block: emits [myapp, query, start] and [myapp, query, stop]
Telemetry span: #(#myapp, #query) metadata: #{#table => #users} do: [3 + 4]
// => 7
```

- **Event names** are a non-empty List of Symbols (`#(#myapp, #cache, #miss)`), passed to `telemetry` as the atom list `[myapp, cache, miss]`. There is no dotted shorthand. Any other value raises a `TypeError` (`#type_error`).
- **Measurements** are a Dictionary with Symbol keys; **metadata** is any Dictionary. Both are passed through unchanged.
- **`span:metadata:do:`** answers the block's value. The `start` event carries `#monotonic_time` and `#system_time`; `stop` carries `#monotonic_time` and `#duration` (native time units) and the same metadata. If the block raises, the span emits `exception`, whose metadata adds `#kind`, `#reason` and `#stacktrace`, and re-raises the original error unchanged (in a cast or `handleInfo:` the actor still crashes, ADR 0134). A `^` out of the block is a normal return: the span emits `stop`. All three events share one `#telemetry_span_context` reference. The block is passed to another method, so it cannot assign the method's locals ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)); use its value instead.

### Attaching handlers

```beamtalk
seen := Ets new: #seen type: #set
(Telemetry attach: #auditMisses to: #(#myapp, #cache, #miss) do: [:event :measurements :metadata |
  seen at: #last put: metadata]) unwrap
Telemetry execute: #(#myapp, #cache, #miss) measurements: #{#count => 1} metadata: #{#key => "k"}
(seen at: #last) at: #key
// => "k"
Telemetry detach: #auditMisses
// => nil
```

- `attach:to:do:` answers `Result ok: nil`, or `Result error:` with kind `#handler_exists` when the id is already attached. `attach:toAll:do:` takes a List of event names. Handler ids are Symbols or Strings. `detach:` is idempotent.
- The handler runs **synchronously in the emitting process**, so keep it short (hand work to an actor if it is slow).
- If a handler raises, `telemetry` logs the error and **detaches** it; the emitter is not affected.
- A handler is not re-entered by an emit it causes itself (for example a handler on `#(#beamtalk, #actor, #dispatch, #stop)` that sends to an actor), so it cannot recurse without bound.
- The runtime's actor-dispatch events (`#(#beamtalk, #actor, #dispatch, #start)`, `#stop`, `#exception`) are **opt-in** ([ADR 0069 amendment, BT-4113](ADR/0069-actor-observability-and-tracing.md#amendment-2026-10-28-dispatch-events-are-opt-in-bt-4113)): every actor send would pay for them otherwise. Attaching a handler to one of them through `Telemetry` turns them on, and detaching the last such handler turns them off again; `Tracing enable` also turns them on. Erlang or Elixir code that attaches with `telemetry:attach/4` must set the app env `{beamtalk_runtime, dispatch_telemetry, true}` or call `beamtalk_telemetry:enable_dispatch_events/0`. The `Tracing` aggregates do not depend on them. The actor start and stop events (`#(#beamtalk, #actor, #lifecycle, #start)` and `#stop`) are opt-in in the same way ([ADR 0069 amendment, BT-4997](ADR/0069-actor-observability-and-tracing.md#amendment-2026-11-17-lifecycle-startstop-events-are-opt-in-bt-4997)): a `Telemetry` handler on one of them turns them on; Erlang or Elixir code sets the app env `{beamtalk_runtime, lifecycle_telemetry, true}` or calls `beamtalk_telemetry:enable_lifecycle_events/0`. `Tracing`, its aggregates and the `ActorSpawned` / `ActorStopped` announcements do not depend on them; the `#kill` event is always emitted.
- The handler block belongs to the code that created it: after redefining that class, attach the handler again.
- The runtime's own handler ids (the ones `Tracing` relies on) are reserved: `attach:` and `detach:` refuse them with `#reserved_name`.
- Exporters (StatsD, Prometheus, OpenTelemetry) are still attached in Erlang. Attaching from Beamtalk is mainly for tests and in-image consumers.

### Skipping work nobody listens to

`Telemetry hasHandlers: eventPrefix` answers whether any handler (Beamtalk, Erlang or Elixir) is attached to an event whose name starts with `eventPrefix`, like Elixir libraries' `:telemetry.list_handlers/1` check. An emitter can use it to skip a span's timestamps and metadata when nobody listens. `eventPrefix` is a non-empty List of Symbols, as for `span:`.

```beamtalk
Telemetry hasHandlers: #(#myapp, #nobodyListens)
// => false
```

`Telemetry` is `native: beamtalk_telemetry`: each method is a `self delegate` pass-through to the runtime module ([`native:` for stateless Objects](beamtalk-native-erlang.md#native-stateless-objects--native-for-object)), so a wrapped error names `Telemetry` and the selector. An emit costs about 0.2–0.4 µs more than a raw `telemetry:execute/3` (`docs/development/benchmarks.md`).

## Announcements — Typed Events (ADR 0093)

Announcements are Beamtalk's **typed publish/subscribe substrate** — a first-class
Observer pattern. One part of a program (or the runtime itself) says *"X
happened"* by announcing a typed event; other parts react by subscribing to that
event's class. It is Pharo's `Announcements` + `SystemAnnouncer`, adapted to the
BEAM: subscriptions are process-rooted and cleaned up by `monitor`, dispatch runs
caller-side off concurrent ETS reads (no central bottleneck), and crashing
handlers are isolated. See [ADR 0093](ADR/0093-announcements-event-substrate.md)
for the full design.

The substrate lives in the **core image** (stdlib + runtime), not an optional
package, because the *system* publishes through it — so it is always available,
no dependency to add.

### Events — subclass `Announcement`

An **announcement** is an immutable, typed payload describing a fact. Subclass
`Announcement` and add `field:` slots for the event's data. Because
`Announcement` is a `Value`, you get keyword-constructor ergonomics and `field:`
accessors for free:

```beamtalk
Announcement subclass: PriceChanged
  field: newPrice :: Number = 0

event := PriceChanged newPrice: 42
event newPrice    // => 42
event class       // => PriceChanged
```

### Announcer — a per-instance dispatcher

`Announcer new` mints a fresh dispatcher handle (an opaque identity handle, like
`Pid`). Subscribe with `when:do:`, publish with `announce:`:

Run the block below inside one method, one test or one REPL input: a subscription lives only as long as the process that made it (see the Liveness note under *Announcements vs `telemetry`*).

<!-- btskip: example output is illustrative and differs from a live run (e.g. `true` vs `false`) -->
```beamtalk
a := Announcer new

// Subscribe: returns a Subscription token. The handler block receives the event.
sub := a when: PriceChanged do: [:e | Transcript showCr: "now " ++ e newPrice printString]
sub class       // => Subscription
sub isActive    // => true

// Publish asynchronously (fire-and-forget). Every matching subscriber runs.
a announce: (PriceChanged newPrice: 42)    // prints "now 42"

// Stop listening.
sub unsubscribe
sub isActive    // => false
```

### Subscription protocol

| Message | Meaning |
|---|---|
| `when: aClass do: aBlock` | Evaluate `aBlock` with the event on each announcement of `aClass` (or a subclass). |
| `when: aClass send: sel to: receiver` | Send `sel` to `receiver` with the event as the sole argument. |
| `when: aClass doOnce: aBlock` | Deliver exactly once, then auto-unsubscribe. Consumed atomically under concurrent announcers. |
| `announce: anEvent` | Publish asynchronously — returns immediately. Each subscription's handler runs one announcement at a time, in the order one sender announced them; a slow handler delays only its own subscription (ADR 0093, BT-6007). |
| `announceAndWait: anEvent` | Publish synchronously — block until every handler completes (default 5 s timeout). |
| `announceAndWait: anEvent timeout: ms` | Synchronous publish with a custom per-handler timeout (Integer milliseconds or a `Duration`). |
| `unsubscribe: receiver` | Remove every subscription `receiver` holds on this announcer. |

Each `when:…` returns a **distinct** `Subscription` — a process may hold several
to the same class, and re-subscribing never silently replaces an earlier one.

### Synchronous vs asynchronous

`announce:` is asynchronous: it returns immediately. Each subscription's handler
runs in that subscription's own delivery process, one announcement at a time and
in the order one sender announced them, so a slow or crashing handler never
blocks the publisher or other subscriptions (ADR 0093, BT-6007).
`announceAndWait:` is synchronous — it waits for every handler,
with per-handler fault isolation and a timeout, so a wedged handler can never
hang the caller:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
a announceAndWait: (PriceChanged newPrice: 99)
// returns only after all handlers have run (or timed out)
```

A subscription made **inside** a block handler belongs to the outer
subscription, not to the single event: it survives after the handler returns,
keeps receiving later announcements, and ends when the outer subscription ends
(`unsubscribe:`, the outer subscriber's death, or a `doOnce` outer's one event).
A handler that subscribes on every event therefore adds one subscription per
event for the life of the outer one (ADR 0093, BT-6021).

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
a when: Login do: [:e |
  a when: Click do: [:c | Transcript show: "click after login"]]
// each Login adds a Click subscription that lives until the Login
// subscription ends — subscribe once, or unsubscribe, to avoid piling up
```

A crashing handler is logged and isolated — other subscribers still run, and the
announcer is unaffected:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
a when: PriceChanged do: [:e | e boom]   // this handler will crash
a announce: (PriceChanged newPrice: 1)
// other subscribers still run; the crash is logged, not propagated
```

### MRO matching — subscribe to a superclass

Dispatch walks the event's superclass chain at announce time, so subscribing to a
**superclass** receives every subclass event. Delivery is de-duplicated per
subscription:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Announcement subclass: UIEvent
UIEvent subclass: ButtonClicked
  field: buttonId :: String = ""

a when: UIEvent do: [:e | Transcript showCr: "ui event"]
a announce: (ButtonClicked buttonId: "submit")   // matches — "ui event"
```

### SystemAnnouncer — watch the runtime live

`SystemAnnouncer current` is the singleton bus the **runtime itself** publishes
onto. System facilities announce well-known discrete events; a tool subscribes
once and filters by event class instead of wiring bespoke notification channels:

As with any subscription, it lives only as long as the process that made it: at the REPL, subscribe and trigger the event in one input (see the Liveness note under *Announcements vs `telemetry`*).

<!-- btskip: does not run as written: Undefined function: bt@counter>>spawn -->
```beamtalk
SystemAnnouncer current when: ActorSpawned do: [:e |
  Transcript showCr: e actorClass asString
]
Counter spawn    // the subscription fires: prints "Counter"
```

The system event classes (all `Announcement` subclasses):

| Event | Fields | Announced when |
|---|---|---|
| `ActorSpawned` | `actorClass`, `pid` | a Beamtalk actor starts |
| `ActorStopped` | `actorClass`, `pid`, `reason` | an actor stops |
| `ClassLoaded` | `className` | a class is loaded into the image |
| `ClassRemoved` | `className` | a class is removed |
| `BindingChanged` | `name`, `value`, `sessionId` | a workspace variable is assigned |
| `FlushCompleted` | `files` | `Workspace flush` finishes writing source files |
| `ObjectStateChanged` | `pid`, `actorClass`, `changedSlots` | a *watched* actor commits a state write (opt-in via `beamtalk_object_watch`) |
| `SupervisionChildAdded` | (see ADR 0092) | a supervised child is added |
| `SupervisionChildCrashed` | (see ADR 0092) | a supervised child crashes |
| `SupervisionChildNameHeld` | `supervisor`, `childId`, `childClass`, `name`, `holderNode` | a supervised `scope: #global` child is not started because another node holds its name (ADR 0126, BT-5729) |
| `NodeUp` | `node` | a visible node connects (ADR 0126 §8; hidden nodes never announce) |
| `NodeDown` | `node`, `reason` | a visible node's connection is lost (`reason` is OTP's `nodedown_reason`, or `#unknown`) |

`SystemAnnouncer` is **async-only**: `announceAndWait:` raises
an `Error` of kind `#unsupported_operation`, because the shared system bus can have many subscribers
and a synchronous gather would be an unbounded process storm under rapid system
events. Use `announce:` for the system bus, or a per-instance `Announcer` when
you need synchronous dispatch.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
[SystemAnnouncer current announceAndWait: anEvent] on: Error do: [:e | e kind]
// => unsupported_operation
```

### Introspection — the third navigation sibling

The bus is **navigable**, alongside `SystemNavigation` (static classes) and
`ProcessNavigation` (the live supervision tree). There are two levels.

**Object-knows-itself** — a live `Announcer` inspects its own subscriptions:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `a List of SubscriptionNode sna` vs `#()`) -->
```beamtalk
a subscriptions          // => a List of SubscriptionNode snapshots
a subscribersOf: PriceChanged   // => subscriptions to exactly PriceChanged
a subscriptionCount      // => total live subscriptions on the bus
```

**Navigator-discovers-system** — `AnnouncementNavigation` queries the graph:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `distinct event types in use` vs `#(ActorSpawned, ActorStopped, `) -->
```beamtalk
AnnouncementNavigation default subscribersOf: ActorSpawned
AnnouncementNavigation default announcedClasses    // => distinct event types in use
AnnouncementNavigation of: anAnnouncer             // scope to one announcer
```

Each query returns a read-only snapshot of immutable `SubscriptionNode` value
records (`announcementClass`, `announcer`, `subscriber`, `handlerKind`, `once`).
To *act* on a subscription you cross back to the live `Subscription` token or the
`Announcer` — the read-vs-mutate rule shared by all three navigators:

<!-- btskip: does not run as written: 'first': List is empty -->
```beamtalk
node := (a subscribersOf: PriceChanged) first
node announcementClass   // => PriceChanged
node subscriber          // => a Pid
node handlerKind         // => #do      (one of #do | #send | #doOnce)
node once                // => false
```

### Announcements vs `telemetry` (ADR 0069)

Beamtalk has two event buses; reach for the right one. **Measure** with
`telemetry` (spans, counters, durations — [Actor Observability and
Tracing](#actor-observability-and-tracing-adr-0069)); **react** with
Announcements (typed domain events you subscribe to in app logic):

| | `telemetry` (ADR 0069) | Announcements (ADR 0093) |
|---|---|---|
| Purpose | Measurement — spans, counters | Typed domain events you react to |
| Event identity | string list `[beamtalk, actor, dispatch]` | `Announcement` subclass (typed, MRO) |
| Delivery | sync, fire-and-forget | async or sync; isolated; monitored |
| Liveness | none (module-fun handlers) | `monitor`-based per subscriber |

> **Liveness note.** A subscription is bound to the *subscribing* process and
> auto-removed when that process dies — no manual cleanup leaks. In the REPL each
> turn evaluates in a fresh worker process, so a subscription made at one prompt
> is gone by the next; subscribe, announce, and observe within a single
> expression (or from a long-lived actor) when you need a subscription to persist.
>
> **Per-instance isolation.** Each `Announcer new` mints an independent
> dispatcher — subscriptions on announcer A are never matched by an `announce:`
> on announcer B, even for the same event class. `SystemAnnouncer` is the
> canonical multi-subscriber bus for system-wide events. Cross-node delivery to
> a *connected* node works. The optional
> [`beamtalk-announcements`](https://github.com/jamesc/beamtalk-announcements)
> package adds `RecordingAnnouncer` (a test double that records instead of
> dispatching) and `AnnouncementTelemetry` (re-emits announcements as
> `telemetry` events). Partition tolerance and replay are planned for that
> package (BT-4600).
