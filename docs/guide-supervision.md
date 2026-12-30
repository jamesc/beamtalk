# Supervision

Part of the [language guide](beamtalk-language-features.md): supervisors, restart policy, child specs and the live tree.

A supervisor starts actors, restarts them after a crash, and stops them together.

| You want | Use |
|---|---|
| a fixed set of actors that belong together | `Supervisor subclass:` with `childSpecs` |
| a pool of actors of one class, started when needed | `DynamicSupervisor subclass:` with `childClass` |
| an actor restarted after a crash | `class supervisionPolicy => #permanent`, or `withRestart: #permanent` |
| the one supervisor of its class, running | `App supervise` |
| many supervisors of one class | `App spawnWith: args` |
| to reach a child by name, also after a restart | `withName:`, `startChild:name:` |
| to see what is running | `Node current processes` |

**On this page:** [A Supervisor and Its Children](#a-supervisor-and-its-children) · [Restart Policy](#restart-policy) · [Settings for One Child](#settings-for-one-child) · [Settings of the Supervisor](#settings-of-the-supervisor) · [Starting a Supervisor](#starting-a-supervisor) · [What Must Not Wait for What](#what-must-not-wait-for-what) · [Finding and Restarting Children](#finding-and-restarting-children) · [Pools](#pools) · [Supervisors in Supervisors](#supervisors-in-supervisors) · [Errors](#errors) · [Looking at the Live Tree](#looking-at-the-live-tree) · [What It Is in OTP](#what-it-is-in-otp)

## A Supervisor and Its Children

```beamtalk
Actor subclass: Store
  class supervisionPolicy => #permanent
  state: items = #()
  add: item => self.items := self.items add: item
  items => self.items

Actor subclass: Mailer
  class supervisionPolicy => #transient
  state: port = 25
  port => self.port

Supervisor subclass: Shop
  childSpecs => #(Store, Mailer)
```

```beamtalk
shop := Shop supervise unwrap
shop count                          // => 2
store := (shop which: Store) unwrap
store add: "tea"
store items                         // => #("tea")
Shop current == shop                // => true
Shop supervise unwrap == shop       // => true
(shop terminate: Mailer) unwrap     // => nil
shop count                          // => 1
shop stop
Shop current                        // => nil
```

- `childSpecs` answers a List of actor classes, supervisor classes and [`SupervisionSpec`s](#settings-for-one-child).
- Children start in the order of the list. The supervisor waits for the `initialize` of each before it starts the next.
- `supervise` starts the supervisor, or answers the one that runs already. `current` finds it, or answers `nil`.
- `supervise` answers a `Result`. Use `unwrap` where a failure should crash, as at the start of an application, in tests and in the REPL. Otherwise use `ifOk:ifError:` or `andThen:`.
- `stop` ends the supervisor and all its children.

## Restart Policy

**An actor isn't restarted by default.** The class says when it should be:

| `class supervisionPolicy` | Restarted |
|---|---|
| `#temporary` (default for actors) | never |
| `#transient` | after a crash, not after a [clean stop](guide-actors.md#stopping-an-actor) |
| `#permanent` (default for supervisors) | always |

Subclasses inherit the policy, and also an overridden `class supervisionSpec`. If a class that stands alone in `childSpecs` declares no policy, the compiler warns: write `#temporary` if that is what you want.

A restarted actor begins again with the arguments that it was first started with. Its state is lost, and it is a new process. An older reference from `which:` doesn't reach it: ask `which:` again, or use a [name](guide-actors.md#named-actors).

`strategy` says which children are restarted together:

| `strategy` | When one child has to be restarted |
|---|---|
| `#oneForOne` (default) | only that one |
| `#oneForAll` | all children |
| `#restForOne` | that one, and those after it in `childSpecs` |

After more than `maxRestarts` (10) restarts in `restartWindow` (60) seconds, the supervisor gives up and ends with its children.

```beamtalk
Supervisor subclass: CriticalApp
  childSpecs => #(Store, Mailer)
  strategy => #oneForAll
  maxRestarts => 3
```

## Settings for One Child

`X supervisionSpec` answers a `SupervisionSpec`, and each message below answers a changed copy:

```beamtalk
Supervisor subclass: Shop2
  childSpecs => #(
    Store supervisionSpec withName: #store withRestart: #permanent,
    (Mailer supervisionSpec withId: #mailer withArgs: #{#port => 2525}) withShutdown: 30000
  )
```

```beamtalk
shop2 := Shop2 spawn
(Store named: #store) unwrap items                  // => #()
(shop2 childWithId: #mailer) unwrap port            // => 2525
```

| Message | Sets |
|---|---|
| `withRestart:` | the restart policy |
| `withArgs:` | the start arguments, as for `spawnWith:` |
| `withId:` | the id, a Symbol or an Integer. By default the name of the class. Needed for two children of one class |
| `withName:` | the [name](guide-actors.md#named-actors) under which the child is registered, again after each restart |
| `withShutdown:` | how long the child has to end when the supervisor stops it |
| `withClassMethod:` | a class method that starts the child; `withArgs:` is then the List of its arguments. Not together with a name |

These can be written as one message: `withId:withRestart:`, `withId:withArgs:`, `withId:withRestart:withArgs:`, `withName:withRestart:`, `withName:withArgs:`, `withName:withRestart:withArgs:`. For `withName:scope: #global` see [Cluster-Unique Names](guide-distribution.md#cluster-unique-names).

**`withShutdown:`** takes milliseconds (at most 4294967295), `#infinity`, or `#brutalKill`, which kills the child at once without its `terminate:`. The default is 5000 for actors and `#infinity` for supervisors.

- Only an actor with a `terminate:` uses the time. Any other ends as soon as it is told to.
- A child that takes longer is killed. `onExit:` observers get the reason `#killed`.
- `stop` waits for the children, so a long time can block the caller of `stop` that long.
- Any other value makes the start fail.

## Settings of the Supervisor

Override these instance methods:

| Method | Default | |
|--------|---------|---|
| `childSpecs` | required | the children of a `Supervisor` |
| `strategy` | `#oneForOne` | [which children restart together](#restart-policy); `Supervisor` only |
| `maxRestarts` | `10` | restarts before the supervisor gives up |
| `restartWindow` | `60` | the seconds in which they are counted |
| `childClass` | required | the class of a `DynamicSupervisor`'s children |
| `maxChildren` | `#infinity` | the most children of a `DynamicSupervisor` |
| `childShutdown` | `nil` | [how long](#pools) a `DynamicSupervisor`'s children have to end |
| `initialize` | does nothing | [runs once](#initialize-of-a-supervisor) after the start |

The arguments of `spawnWith:` are in `self args`, so one class can be set up in different ways. `supervise` and `spawn` give `nil`.

```beamtalk
Supervisor subclass: MailRoom
  childSpecs => ((1 to: (self args at: #mailers)) collect: [:i |
    Mailer supervisionSpec withId: i withArgs: #{#port => 2500 + i}]) asList
```

```beamtalk
room := MailRoom spawnWith: #{#mailers => 3}
room whichChildren collect: [:each | each id]    // => #(1, 2, 3)
(room childWithId: 2) unwrap port                // => 2502
room args at: #mailers                           // => 3
```

- **Don't send messages to `self` in a setting,** except `self args`. The supervisor is still starting, and the start fails with `supervisor_start_failed`. You may pass `self` on as a value, for example as the parent in a child's arguments.
- **Each setting is asked for separately,** so do expensive work, such as reading a file, in `childSpecs` only.
- **The arguments are used again** at every restart. A pid or handle in them must live longer than the child: a parent does, the caller's pid or a socket doesn't.
- **A setting that raises or answers an invalid value** makes the start fail with `supervisor_start_failed`.
- Integer ids suit generated children, since they make no new Symbols.
- A setting may send messages to a class, its own class too: `maxRestarts => App limit`.
- These methods are on the instance side. Only `class supervisionPolicy` and `class supervisionSpec` are on the class side; `class strategy` and the like are a compile error.

### `initialize` of a Supervisor

`initialize` runs when the supervisor and its children are running, so here messages to `self` work. Use it to connect children to each other. It runs once for each supervisor that you start with one of the messages below, in the process of the caller, and once for the root supervisor that `beamtalk.toml` names under [`[application]`](beamtalk-packages.md#application-section), each time the application starts.

It does not run for a supervisor inside another one, after a restart of a child, or when new code is loaded. So what it told a child is gone when that child restarts: a child that needs another one for as long as it runs should find it by its `withName:`.

If it raises, the supervisor and its children are stopped and the start fails. `spawn` and `spawnWith:` raise the same error, `supervise`, `spawnAs:` and `spawnWith:as:` answer `supervisor_start_failed`, and an application doesn't start: `beamtalk run .` prints the error and ends with status 1, as a release does.

## Starting a Supervisor

| Message | Registered under | Answers |
|---|---|---|
| `App supervise` | the name of the class | `Result(App, Error)`; the running one, if there is one |
| `App spawn`, `App spawnWith: args` | nothing | a new `App`; raises `supervisor_start_failed` |
| `App spawnAs: name`, `App spawnWith: args as: name` | `name` | `Result(App, Error)` |
| `App named: name` | | `Result(App, Error)`: the one with that name |
| `App current` | | the one from `supervise`, or `nil` |

- **The supervisor isn't linked to its caller.** If it gives up, it ends alone. To tie it to something, put it in another supervisor, or `stop` it.
- `current` doesn't find supervisors that were started with `spawn`. `Node current supervisors` and `Node current processes` list them while they run.
- Several processes that send `supervise` at once are served in turn. One that waits too long gets `supervisor_start_failed`.
- Take names from a fixed set, never from data that comes in: a Symbol is never freed.

## What Must Not Wait for What

**A child's `initialize` runs while the supervisor waits.** That is so at the first start, at every restart and at every `startChild:`.

- **If it raises,** the start fails, and the error is the child's: see [Errors](#errors). At a restart, the failure counts as one of the `maxRestarts`.
- **If it takes over 5 s,** the start fails too.
- **It must not call its supervisor,** or whoever is starting the supervisor or the child. They are waiting, so the call raises `deadlock_detected` and the start fails.
- **The settings of a supervisor inside another** must not call the outer one: that raises `deadlock_detected` too. The compiler can't find these mistakes.

Put slow setup, and the first call to a parent, in a [`continueWith:` step](guide-servers-and-timers.md#a-step-before-the-next-message). It runs when the start is done:

```beamtalk
Actor subclass: Listener
  state: parent = nil
  state: siblings = 0

  initialize => self continueWith: #register
  register => self.siblings := self.parent count   // the parent no longer waits
  siblings => self.siblings

Supervisor subclass: Doorway
  childSpecs => #(Listener supervisionSpec withArgs: #{#parent => self})
```

```beamtalk
doorway := Doorway spawn
(doorway which: Listener) unwrap siblings    // => 1
```

## Finding and Restarting Children

Every child of a `Supervisor` has an id. These messages work on any running `Supervisor`:

```beamtalk
Supervisor subclass: Gate
  strategy => #restForOne
  childSpecs => #(
    Store supervisionSpec withId: #log withRestart: #permanent,
    Mailer supervisionSpec withId: #mail withRestart: #permanent
  )
```

```beamtalk
gate := Gate spawn
gate whichChildren collect: [:each | each id]    // => #(#log, #mail)
(gate terminateChild: #mail) unwrap              // => nil
(gate childWithId: #mail) unwrap                 // => nil
(gate restartChild: #mail) unwrap port           // => 25
(gate deleteChild: #mail) error kind             // => #child_running
```

| Message | Answers | Error kinds |
|--------|---------|--------|
| `count` | the number of running children | |
| `children` | a List of the running children, in the order of `childSpecs` | |
| `whichChildren` | a List of `SupervisorChild`, one for each spec, running or not | |
| `which: aClass` | `Result`: the child of that class, or `nil` | `ambiguous_child` if several children have the class |
| `terminate: aClass` | `Result ok: nil`: stops it | `ambiguous_child` (and stops none), `terminate_failed` |
| `childWithId: id` | `Result`: the child, or `nil` while it isn't running | `child_not_found`, `type_error` |
| `terminateChild: id` | `Result ok: nil`: stops it | `terminate_failed`, `type_error` |
| `restartChild: id` | `Result`: the new child | `child_not_found`, `child_running`, `child_start_failed`, `type_error`; `name_registered` if its [global name](guide-distribution.md#cluster-unique-names) is held on another node |
| `deleteChild: id` | `Result ok: nil`: forgets the spec of a stopped child | `child_not_found`, `child_running`, `type_error` |

- **To stop what is gone already is no error:** `terminate:` and `terminateChild:` answer `Result ok: nil` also for a child that isn't there. In the same way `supervise` answers the supervisor that is running.
- **`restartChild:` needs a `#permanent` or `#transient` child.** The spec of a `#temporary` child, the default, is gone as soon as the child ends, so it answers `child_not_found`.
- A `SupervisorChild` has `id`, `child` (`nil` unless running), `status` (`#running`, `#restarting`, `#stopped`), `type` (`#worker`, `#supervisor`), `childClass` (`nil` if it is no Beamtalk class), `isRunning` and `isSupervisor`.

On every supervisor, pools too:

- `stop` answers `nil`, and raises `stale_handle` if the supervisor isn't running. `stopWithin: ms` waits at most that long and answers a `Result`, with `timeout` if the supervisor is still busy stopping.
- `isAlive` answers a Boolean. You can't override `stop` or `isAlive`.
- `args` answers the start arguments.

## Pools

A `DynamicSupervisor` starts children of one class when you ask for them:

```beamtalk
DynamicSupervisor(Mailer) subclass: MailerPool
  childClass => Mailer
  maxChildren -> Integer => 2
```

```beamtalk
pool := MailerPool supervise unwrap
first := pool startChild unwrap
(pool startChild: #{#port => 2525}) unwrap port    // => 2525
pool startChild error kind                         // => #max_children
(pool terminateChild: first) unwrap                // => nil
(pool startChild: #{#port => 26} name: #backup) unwrap port    // => 26
(Mailer named: #backup) unwrap port                // => 26
pool count                                         // => 2
pool stop
```

| Message | Answers | Error kinds |
|---|---|---|
| `startChild`, `startChild: args` | `Result`: the new child | `child_start_failed`, `max_children` |
| `startChild: args name: name` | `Result`: the new child, registered under `name` | the same, and `name_registered`, `reserved_name`, `type_error` |
| `terminateChild: child` | `Result ok: nil`; takes the child itself | `terminate_failed` |
| `children` | a List of the running children, in no fixed order | |
| `count` | their number | |

- **To find a child again, give it a name.** The children have no ids, so a pool has no `whichChildren`, `childWithId:`, `restartChild:` or `deleteChild:`. A named child that is restarted has its name again.
- `children` copies the whole list out of the supervisor. Use it to reach all of them, not to find one.
- **`maxChildren`** is an Integer from 0, or `#infinity`. The error `max_children` has the limit in its `details`. A child that waits for its restart counts too, and restarts are never refused. The limit is checked just before the start, so several processes that start children at the same moment can go over it for a short time.
- **`childShutdown`** says how long each child has when the pool is stopped. It takes the values of [`withShutdown:`](#settings-for-one-child). The default `nil` keeps what the child's class says: 5000 ms for an actor, `#infinity` for a supervisor. It holds for all children of the pool, and they are all told to stop at once. Keep `#infinity` if the children are supervisors: a limit can kill one that is still stopping its own children, and the runtime logs a warning.
- Both may depend on `self args`. An invalid value makes the start fail.

## Supervisors in Supervisors

A supervisor class can be a child like an actor class:

```beamtalk
Supervisor subclass: AppRoot
  childSpecs => #(
    Gate,
    MailRoom supervisionSpec withArgs: #{#mailers => 2},
    MailerPool
  )
```

```beamtalk
root := AppRoot supervise unwrap
root count                                  // => 3
(root which: MailRoom) unwrap count         // => 2
Gate current                                // => nil
root stop
```

- The outer supervisor starts, restarts and stops the inner ones with all their children. The defaults are `#permanent` and a shutdown time of `#infinity`.
- An inner supervisor isn't registered under its class: use `root which: Gate`, not `Gate current`. So two parents can each have a `Gate`.
- `withId:`, `withArgs:`, `withRestart:`, `withShutdown:` and `withName:` work. `withClassMethod:` and `scope: #global` make the parent's start fail.
- A `DynamicSupervisor` can have a supervisor as its `childClass`. Each `startChild: args` then starts one with `args` as its `self args`.

## Errors

What can fail for reasons outside the program answers a `Result`. `stop`, `count`, `children`, `whichChildren` and `args` raise instead.

| Kind | Meaning |
|---|---|
| `supervisor_start_failed` | a setting, or the `initialize` of a child or of the supervisor, raised or gave something invalid |
| `child_start_failed` | the child's `initialize` raised, or the supervisor refused it |
| `terminate_failed` | the child couldn't be stopped |
| `name_registered`, `reserved_name`, `name_not_registered`, `wrong_class`, `type_error` | as for [named actors](guide-actors.md#named-actors) |
| `stale_handle` | the supervisor isn't running, or ended during the call. Any message to a supervisor can give this |
| `node_down` | the supervisor is on another node that can't be reached. It may still run. `isAlive` raises this too |
| `resource_error` | the supervisor's node is at its process limit and couldn't be asked |

- For the two start errors, `error reason` is the child's own error, and the hint shows its text. If there is no such error, `details` has a `reason`, such as `#system_limit` when the node is at its process limit.
- For `stale_handle`, `details` has the `reason`, `#noproc` if the supervisor had ended before. For `node_down` and `resource_error` it has the `node` and the `reason`: `#nodedown`, `#noconnection` or `#timeout`, and `#system_limit`.

```beamtalk
Actor subclass: Broken
  class supervisionPolicy => #temporary
  initialize => Error signal: "no disk"

Supervisor subclass: BrokenApp
  childSpecs => #(Broken)
```

```beamtalk
failure := BrokenApp supervise error
failure kind              // => #supervisor_start_failed
failure reason message    // => "no disk"
```

## Looking at the Live Tree

`Node current processes` answers a snapshot of the supervisors that are running and of everything below them. An actor without a supervisor isn't in it; `Node current actors` lists those too.

```beamtalk
tree := Node current processes unwrap
(tree findClass: Listener) size                                         // => 1
(tree nodesOfKind: #beamtalkSupervisor) isEmpty                         // => false
listener := (tree findClass: Listener) first
listener parent behaviourClass                                          // => Doorway
(tree select: [:node | node isSupervisor]) size =:= tree size           // => false
```

| From | You get |
|---|---|
| `Node current processes` | a `Result` with the tree of this node, without the runtime's own processes |
| `ProcessNavigation default tree` | the same tree, without the `Result` |
| `ProcessNavigation system tree` | everything, the runtime's own processes too |
| `(ProcessNavigation from: aSupervisorOrPid) unwrap tree` | the part below one process of this node. The errors are `stale_handle`, and `unsupported_operation` for another node |
| `(ProcessNavigation on: aNode) unwrap tree` | the tree of [another node](guide-distribution.md#cluster-events) |

A tree has `root`, `size`, `do:`, `select:` and the other messages of a collection, `findClass:` and `nodesOfKind:`. Each `SupervisionNode` in it answers:

| Message | Answers |
|---|---|
| `pid` | a `Pid`, or `nil` for a child that is being restarted |
| `registeredName` | a Symbol or `nil` |
| `kind` | `#beamtalkSupervisor`, `#beamtalkActor`, `#otpSupervisor`, `#otpProcess` or `#restarting` |
| `behaviourClass` | the class, or `nil` for a process that isn't Beamtalk's |
| `parent`, `children` | the nodes above and below |
| `childCount` | the number of running children, for a supervisor |
| `strategy`, `restartIntensity` | a supervisor's strategy, and a Dictionary with `#maxRestarts` and `#window`; otherwise `nil` |
| `isSupervisor`, `isBeamtalk` | a Boolean |
| `truncated` | whether children were left out: a pool with very many shows only its `childCount` |
| `status` | a Dictionary with the state of the process **now**, or `nil` if it has ended, is too busy or can't be asked |

- The snapshot doesn't change, and walking it asks no process anything. Only `status` does. Ask for a new snapshot to see changes.
- It isn't taken at one single moment, so it may mix states that were a little apart.

(ADR [0092](ADR/0092-supervision-tree-introspection.md))

## What It Is in OTP

| OTP or Elixir | Beamtalk |
|---|---|
| `supervisor:start_link(Mod, Args)` | `App spawnWith: args`, then unlinked |
| `supervisor:start_link({local, N}, Mod, Args)` | `App spawnWith: args as: #n`, then unlinked |
| `whereis(N)` | `App named: #n` |
| `Mod:init(Args)`, and `self()` in it | the settings methods, `self args`, and `self` in them |
| `{ok, {#{strategy, intensity, period}, Children}}` | `strategy`, `maxRestarts`, `restartWindow`, `childSpecs` |
| a child spec; Elixir's `{Mod, Arg}` | `Mod supervisionSpec withId: … withArgs: …` |
| `shutdown`, `brutal_kill` | `withShutdown:`, `#brutalKill` |
| `one_for_one`, `one_for_all`, `rest_for_one` | `#oneForOne`, `#oneForAll`, `#restForOne` |
| `simple_one_for_one` | `DynamicSupervisor` and `childClass` |
| Elixir's `max_children` | `maxChildren` |
| `which_children`, `count_children` | `whichChildren` and `children`, `count` |
| `terminate_child`, `restart_child`, `delete_child` | `terminateChild:`, `restartChild:`, `deleteChild:` |
| code after `start_link` | `initialize` |
| no counterpart | `supervise`: start it unless it runs |
