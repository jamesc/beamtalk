<!-- btfixture: learning/fixtures/counter.bt -->

# Watching a Running System

Part of the [language guide](beamtalk-language-features.md): tracing, telemetry events and announcements.

| You want | Use |
|---|---|
| to find out what is slow | `Tracing profile: [ ... ]` |
| call counts and times per method, over a longer time | `Tracing enableStats`, then `Tracing hotMethods: 10` |
| every single call, with its time and outcome | `Tracing enable`, then `Tracing traces` |
| the state of an actor or of the whole system now | `Tracing healthFor: actor`, `Tracing systemHealth` |
| messages in a log | `Logger info:` and the like |
| to measure events of your own, for StatsD, Prometheus or LiveDashboard | `Telemetry` |
| one part of the program to react to what happens in another | `Announcer` |
| to hear of started actors, loaded classes or lost nodes | `SystemAnnouncer current` |

**On this page:** [Finding What Is Slow](#finding-what-is-slow) · [Tracing](#tracing) · [Logging](#logging) · [Telemetry Events](#telemetry-events) · [Announcements](#announcements)

## Finding What Is Slow

`Tracing profile:` runs a block and answers a `TracingProfile`: the block's value, its wall time and the methods that cost the most.

```beamtalk
c := Counter spawn
profile := Tracing profile: [10 timesRepeat: [c increment]. c getValue]
profile value
// => 10
(profile methods first) at: #selector
// => #increment
```

The profile prints as a table:

```text
Profile: 0.412 ms wall, value 10
  method                           calls    total us     mean us  errors
  Counter>>increment                  10         212      21.200       0
  Counter>>getValue                    1          18      18.000       0
```

- `profile methods` is a List of Dictionaries with the keys `#class`, `#selector`, `#calls`, `#total_us`, `#mean_us` and `#errors`, ordered by total time, then by calls. There are at most 10; `Tracing profile: [ ... ] top: 3` changes that. `#errors` counts calls that raised or timed out.
- `profile wallMs` is the time in milliseconds. `profile asDictionary` is `#{#value, #wall_ms, #methods}`.
- Only actor sends are counted, and only those made while the block runs. Profiles may overlap: each one reports everything that ran on the node in its time.
- Stats that were on before stay on, with their numbers untouched. If the block raises, everything is put back and the error is raised again.
- The block can read the variables around it but not assign them. Return the value from the block instead.
- `type_error` is raised for an argument that is no Block. `top:` must be a positive Integer.
- The same report comes from `beamtalk test --profile` (with `--format json` as `profile`) and from the MCP tools `profile` and `test` (`profile: true`).

## Tracing

Tracing watches actor sends. It has two levels, both off at first. While they are off, an actor send does no tracing work beyond reading one flag.

| Level | On, off, ask | Records |
|---|---|---|
| Stats | `enableStats`, `disableStats`, `isStatsEnabled` | exact call counts and times per class and method |
| Trace | `enable`, `disable`, `isEnabled` | also every single call, and stats per actor. `enable` turns the stats on too |

```beamtalk
Tracing enable
5 timesRepeat: [c increment]
(Tracing tracesFor: c selector: #increment) size
// => 5
((Tracing stats at: "class:Counter") at: "methods") at: "increment"
// => #{_"calls" => 5,_}
(Tracing hotMethods: 1) first at: "selector"
// => #increment
Tracing disable
Tracing disableStats
Tracing clear
// => nil
```

- `disable` ends the trace and drops the stats per actor. The stats per class go on until `disableStats`.
- `clear` deletes all recorded calls and stats.
- To have stats from the start of the node, set the application variable `{beamtalk_runtime, tracing_stats, true}`.
- `Tracing` has class-side methods only, like `System` and `Logger`.

### What You Can Ask

| Message to `Tracing` | Answer | Needs |
|---|---|---|
| `stats` | all stats: an entry `"class:<Class>"` for each class, and with trace on one per live actor, under its pid | stats |
| `statsFor: actor` | the stats of one actor | trace |
| `slowMethods: 10` | the methods with the longest average time | stats |
| `hotMethods: 10` | the methods called most often | stats |
| `errorMethods: 5` | the methods with the highest share of errors and timeouts | stats |
| `traces` | all recorded calls, newest first | trace |
| `tracesFor: actor`, `tracesFor: actor selector: #sel` | the calls of one actor, also after it has stopped | trace |
| `bottlenecks: 5` | the actors with the most waiting messages now | nothing |
| `healthFor: actor` | waiting messages, memory, reductions and status of an actor now; the status is `#dead` if it has ended | nothing |
| `systemHealth` | schedulers, memory, processes and run queues now | nothing |

- If the level is off, the answer is empty (`#{}` or `#()`), never an error.
- The keys are Strings here: `"calls"`, `"avg_duration_ns"`, `"errors"`, `"timeouts"` in stats; `"selector"`, `"duration_us"`, `"outcome"` in a recorded call.
- Recorded calls go to a buffer of 100,000. When it is full, the oldest are dropped. `Tracing maxEvents` answers the size and `Tracing maxEvents: 50000` sets it.

### One Process or the System

For a single number, or for a process that is no actor, ask its `Pid`, or `System`:

| Message | Answer |
|---|---|
| `actor pid mailboxSize` | how many messages wait |
| `actor pid memory` | the bytes it uses, without large binaries |
| `actor pid stackTrace` | where it is now, as a `List(StackFrame)` like `Exception>>stackTrace` |
| `System memory` | the bytes Beamtalk uses in total |
| `System processCount` | the processes on this node |
| `System processorCount` | the processors Beamtalk can use |

```beamtalk
Pid current mailboxSize       // => _
System processCount > 1       // => true
```

The three `Pid` messages answer `nil` for a process that has ended. For a pid on another node they ask that node, and raise `node_down` or `timeout` if it can't answer.

### Context That Travels with Messages

Actor messages carry a trace context from sender to receiver. If you add OpenTelemetry to the project, the spans of nested actor calls are linked as parent and child, with no change to your Beamtalk code. `Tracing setContext: #{#requestId => "r-17"}` adds values of your own, `Tracing context` reads them and `Tracing clearContext` removes them.

See [ADR 0069](ADR/0069-actor-observability-and-tracing.md) for the design of tracing and telemetry.

## Logging

`Logger` says what happens, `Tracing` how long it takes.

- The class-side methods of `Logger` configure the log: `logLevel:`, `logFormat:`, `enableDebug:`, `disableDebug:`, `disableAllDebug`, `debugTargets`, `activeDebugTargets` and `loggerInfo`.
- The log goes to `workspace.log` in a workspace, and to stderr in a program (`beamtalk run Class selector`, an escript). `beamtalk test` shows the log of the tests that fail. See [Tooling](beamtalk-tooling.md).
- What a program logs can't change the line around it. A key of the metadata that the log uses itself, such as `#level`, `#time`, `#pid` or `#class`, gets the prefix `meta_`: `metadata: #{#level => 3}` is `"meta_level":"3"` in JSON. A control character is written as an escape, in text (`\r`, `\e`) and in JSON (`\r`, `\u001B`). On stderr and in the output of a release in the foreground every further line of a message is indented.

### Log Files of Your Own

A service can write log files beside `workspace.log`. This one has two: one with a line for each request, and one with everything else.

```beamtalk
Actor subclass: ShopLogs
  initialize =>
    dir := File tempDirectory ++ "/shop_logs"
    Logger addFile: #service path: dir ++ "/service.log" options: #{#lines => #all, #olderFiles => 9}
    Logger addFile: #requests path: dir ++ "/requests.log" options: #{#olderFiles => 2, #format => #text}

  terminate: _reason =>
    Logger removeFile: #requests
    Logger removeFile: #service
// => _

logs := ShopLogs spawn
// => _

Logger info: "GET /orders 200" metadata: #{#log => #requests}   // only in requests.log
// => nil

Logger warning: "The queue is long"   // in workspace.log and service.log
// => nil

logs stop
// => _

(File readAll: File tempDirectory ++ "/shop_logs/requests.log") unwrap includesSubstring: "GET /orders 200"
// => true

File deleteAll: File tempDirectory ++ "/shop_logs"
// => Result ok: nil
```

- **`#log => #requests`** in the metadata names the file. Such a line isn't in `workspace.log`, nor on the stderr of a program or the stdout of a release, so many requests can't push out the warnings there, and `workspace.log` keeps at most 500 lines a second, which an added file doesn't. Class, selector and level are kept.
- **No line is lost for lack of a file.** If no file has that name, or the line's level is below the file's `#level`, the line goes where any other line goes.
- **`#lines => #all`** gives a file every line except those that went to another file. They are in `workspace.log` too.

| Option | Default | |
|---|---|---|
| `#lines` | `#named` | `#named` or `#all` |
| `#level` | `#info` | the lowest level in the file |
| `#format` | `#json` | `#json` has the whole metadata; `#text` has time, level, class and selector, message |
| `#maxBytes` | 10485760 (10 MB) | the size at which a new file is begun |
| `#olderFiles` | 5 | how many full files are kept, at most 1000: `requests.log.0` is the newest of them |

- **The level is the file's own.** In a program and a release `Logger logLevel` is `#notice`, but a file at `#info` gets the `Logger info:` lines all the same, and stderr and stdout show no more than before. Lines of the runtime and of Erlang code need `logLevel` as well. `Logger logLevel: #none` turns the files off too.
- **If the file can't be written,** `addFile:` answers a `Result error:` and logs a warning. The service runs on, and the lines stay in `workspace.log`. If the file is lost later, because its directory is gone and can't be made again, there is a warning and the lines go to `workspace.log` from then on; a few that were being written at that moment can be lost. A full disk isn't noticed: the lines are lost, as they are in `workspace.log`. If the disk is slow, the processes that log wait for it.
- **A file stays open until `removeFile:`,** also when the actor that added it was killed. A restarted actor just adds it again, which changes nothing if path and options are the same. With another path or option it replaces the file; `Logger info:` lines of that moment can be missing. Reloading a class changes nothing.
- **Secrets** are redacted as in `workspace.log`; see [Secrets in Logs](guide-actors.md#secrets-in-logs) and [Secret Fields](guide-classes-and-values.md#secret-fields). `workspace.log` is in a directory that only you can read. An added file gets the usual rights of a new file (the umask), so choose its directory with that in mind, and not one where other users can create files.
- `Logger logFiles` answers the open files, a Dictionary from the name to the path.

## Telemetry Events

`Telemetry` sends events of your application to the BEAM's [`telemetry`](https://hexdocs.pm/telemetry) library, which Phoenix and Ecto use too. Erlang and Elixir handlers, LiveDashboard, StatsD exporters and `opentelemetry_telemetry` see them like any other event.

```beamtalk
// One event
Telemetry execute: #(#myapp, #cache, #miss) measurements: #{#count => 1} metadata: #{#key => "user:1"}
// => nil

// Time a block
Telemetry span: #(#myapp, #query) metadata: #{#table => #users} do: [3 + 4]
// => 7
```

- **The name** of an event is a non-empty List of Symbols; there is no short form with dots. **Measurements** are a Dictionary with Symbol keys, **metadata** any Dictionary. Anything else raises `type_error`.
- **`span:metadata:do:`** answers the block's value. The block can't assign the variables around it.

A span sends two events, with your name and one more Symbol at its end. All carry your metadata and the same `#telemetry_span_context`:

| Event | When | Carries |
|---|---|---|
| `#start` | before the block | measurements `#monotonic_time`, `#system_time` |
| `#stop` | after it, also after a `^` out of the block | measurements `#monotonic_time`, `#duration`, in native time units |
| `#exception` | instead of `#stop`, if the block raises. The error is then raised again unchanged | metadata also `#kind`, `#reason`, `#stacktrace` |

### Attaching Handlers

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

- The handler runs in the process that sends the event, and that process waits for it. Keep it short, or hand the work to an actor.
- If a handler raises, the error is logged and the handler is **detached**. The sender isn't affected.
- A handler isn't called for an event that it causes itself.
- `attach:to:do:` answers `Result ok: nil`, or a `Result error:` of kind `#handler_exists` if the id is in use. The id is a Symbol or a String. `attach:toAll:do:` takes a List of event names. `detach:` answers `nil` also for an unknown id.
- The ids of the runtime's own handlers are refused with `#reserved_name`.
- The block belongs to the code that made it: attach the handler again after you redefine that class.
- Exporters (StatsD, Prometheus, OpenTelemetry) are attached in Erlang. Handlers in Beamtalk are mainly for tests and for use inside the program.

`Telemetry hasHandlers:` tells whether anybody listens to events whose names start with the given Symbols, so that you can skip expensive metadata:

```beamtalk
Telemetry hasHandlers: #(#myapp, #nobodyListens)
// => false
```

### Events of the Runtime

The runtime can send events about actors too. Most are sent only on demand, because every actor pays for them:

| Event | On demand? | Erlang or Elixir code turns it on with |
|---|---|---|
| `#(#beamtalk, #actor, #dispatch, #start)`, also `#stop`, `#exception` | yes | `{beamtalk_runtime, dispatch_telemetry, true}` or `beamtalk_telemetry:enable_dispatch_events/0` |
| `#(#beamtalk, #actor, #lifecycle, #start)`, also `#stop` | yes | `{beamtalk_runtime, lifecycle_telemetry, true}` or `beamtalk_telemetry:enable_lifecycle_events/0` |
| `#(#beamtalk, #actor, #lifecycle, #kill)` | no, always sent | |

- A handler attached with `Telemetry` turns the events it needs on, and detaching the last one turns them off. `Tracing enable` turns the dispatch events on as well. Only code that attaches with `telemetry:attach/4` has to do it itself.
- The stats of `Tracing` and the announcements `ActorSpawned` and `ActorStopped` don't need any of them.

## Announcements

An `Announcer` tells every subscriber about an event. An event is an object: subclass `Announcement`, a `Value`, and give it fields.

```beamtalk
Announcement subclass: PriceChanged
  field: newPrice :: Number = 0

PriceChanged subclass: PriceCut
  field: reason :: String = ""

Actor subclass: Till
  state: price = 0

  watch: prices => prices when: PriceChanged send: #priceChanged: to: self

  priceChanged: event => self.price := event newPrice

  price => self.price
```

```beamtalk
prices := Announcer new
till := Till spawn
(till watch: prices) class
// => Subscription

prices announceAndWait: (PriceCut newPrice: 42)
till price
// => 42
```

A subscription to a class also gets the events of its subclasses, once each: the till hears of a `PriceCut`. Every `Announcer new` is separate; an event goes only to the subscribers of the announcer that announces it.

### Subscribing

| Message to an announcer | Effect |
|---|---|
| `when: aClass do: [:event | ...]` | runs the block for each event |
| `when: aClass send: #sel: to: receiver` | sends the receiver the message, with the event as its argument |
| `when: aClass doOnce: [:event | ...]` | runs the block for exactly one event, also if several are announced at once, and ends the subscription |
| `unsubscribe: receiver` | ends all subscriptions that this process or actor has made on this announcer |

Each `when:` answers a new `Subscription`, also for the same class again. `unsubscribe` ends it and `isActive` tells whether it is alive.

**A subscription ends with the process that made it,** also one with `when:send:to:` whose receiver lives on. In the REPL every input runs in a process of its own, so subscribe and announce in one input, or subscribe from an actor as above:

```beamtalk
[
  sub := prices when: PriceChanged do: [:e | Transcript showCr: "now {e newPrice}"]
  prices announceAndWait: (PriceChanged newPrice: 43)
  sub unsubscribe
  sub isActive
] value
// => false
```

### Announcing

| Message | The sender | The handlers |
|---|---|---|
| `announce: event` | goes on at once | each subscription handles its events one at a time, in the order in which one sender announced them |
| `announceAndWait: event` | waits until all handlers have finished, for up to 5 seconds in total | run side by side, each in a process of its own |
| `announceAndWait: event timeout: limit` | the same, with a limit in milliseconds or a `Duration` | |

- A slow handler delays neither other subscriptions nor, with `announce:`, the sender. When the limit of `announceAndWait:` is reached, the handlers that still run are killed, a warning is logged, and the sender goes on without an error.
- A handler that raises is logged. The other handlers still run, and the sender doesn't notice.
- **Don't subscribe inside a block handler** for an event that comes often. With `announce:`, each event adds one more subscription, which lives until the outer one ends (`unsubscribe`, the end of its subscriber, or the one event of a `doOnce:`). With `announceAndWait:` it ends as soon as the handler returns.

### Events of the System

The runtime announces what happens in it on `SystemAnnouncer current`:

```beamtalk
started := Ets new: #startedClasses type: #set
[
  SystemAnnouncer current when: ActorSpawned do: [:e | started at: #last put: e actorClass]
  Counter spawn
  Timer sleep: 100
  started at: #last
] value
// => #Counter
```

| Event | Fields | When |
|---|---|---|
| `ActorSpawned` | `actorClass`, `pid` | an actor starts |
| `ActorStopped` | `actorClass`, `pid`, `reason` | an actor stops or crashes. An actor ended with `kill` is not announced |
| `ClassLoaded`, `ClassRemoved` | `className` | a class is loaded or removed |
| `BindingChanged` | `name`, `value`, `sessionId` | a workspace variable is assigned |
| `FlushCompleted` | `files` | `Workspace flush` has written the source files |
| `ObjectStateChanged` | `pid`, `actorClass`, `changedSlots` | the state of a *watched* actor changes. Tools ask for it through `beamtalk_object_watch` |
| `SupervisionChildAdded` | `supervisor`, `childClass`, `childPid` | `startChild` of a `DynamicSupervisor` has started a child |
| `SupervisionChildCrashed` | `supervisor`, `childClass`, `childPid`, `reason` | `startChild` of a `DynamicSupervisor` failed, so `childPid` is `nil`. For a child that ends later, use `ActorStopped` |
| `SupervisionChildNameHeld` | `supervisor`, `childId`, `childClass`, `name`, `holderNode` | a supervised `scope: #global` child isn't started, because another node holds its name |
| `NodeUp` | `node` | a node connects. Hidden nodes are never announced |
| `NodeDown` | `node`, `reason` | the connection to a node is lost. `reason` is Erlang's `nodedown_reason`, or `#unknown` |
| `NodeShapeSkew`, `NodeVersionSkew` | see [Cluster events](guide-distribution.md#cluster-events) | a connected node has another version of a class, or of Beamtalk |

`SystemAnnouncer` has no synchronous form: `announceAndWait:` raises `unsupported_operation`. You can `announce:` your own events on it.

### On Several Nodes

An event reaches only the subscriptions that were made on the node where it is announced, also on `SystemAnnouncer`. To tell an actor on another node, subscribe on the announcing node, with that actor as the receiver of `when:send:to:`.

If the other node is lost, the subscription stays, and each event for it is logged as a failed handler. Events are not kept for later: subscribe again with a new actor when the node is back (`NodeUp`).

### Looking at Subscriptions

```beamtalk
prices subscriptionCount
// => 1
node := (prices subscribersOf: PriceChanged) first
node announcementClass
// => PriceChanged
node handlerKind
// => #send
node once
// => false
(AnnouncementNavigation of: prices) announcedClasses
// => #(PriceChanged)
```

- `subscriptions` answers all of an announcer's subscriptions; `subscribersOf: aClass` those to exactly this class, not to its superclasses.
- Each is a `SubscriptionNode`, a snapshot with `announcementClass`, `announcer`, `subscriber` (a `Pid`), `handlerKind` (`#do`, `#send` or `#doOnce`) and `once`. To end a subscription, use the `Subscription` or the announcer.
- `AnnouncementNavigation default` asks the whole system with `subscriptions`, `subscribersOf:` and `announcedClasses`; `AnnouncementNavigation of: anAnnouncer` asks one announcer.

### Announcements or Telemetry

Measure with `Telemetry`, react with announcements:

| | `Telemetry` | Announcements |
|---|---|---|
| An event is | a List of Symbols with two Dictionaries | an object of a class of yours |
| A handler runs | in the sender's process | outside the sender's process |
| If it raises | it is detached | it stays subscribed |
| It ends | with `detach:` | with `unsubscribe`, or with the process that subscribed |

The package [`beamtalk-announcements`](https://github.com/jamesc/beamtalk-announcements) adds `RecordingAnnouncer`, which records events for a test instead of delivering them, and `AnnouncementTelemetry`, which passes announcements on as telemetry events. See [ADR 0093](ADR/0093-announcements-event-substrate.md) for the design.
