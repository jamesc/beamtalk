# Upgrading from 0.11 to 0.12

This guide takes a project written for Beamtalk 0.11 to 0.12, which is in development. It grows with each change that needs something from you.

The [changelog](https://github.com/jamesc/beamtalk/blob/main/CHANGELOG.md) has the full list of changes with the reasons. This page has what you need to do.

**Coming from 0.10?** Follow [Upgrading from 0.10 to 0.11](https://github.com/jamesc/beamtalk/blob/v0.11.0/docs/beamtalk-upgrading.md) first. It also says how to save the edits in your workspaces before you install.

## The short version

1. **With 0.11, run `beamtalk lint`** and look for `class-method-process-resource` at a constructor. See [Constructors run in their caller](#constructors-run-in-their-caller).
2. **Save your live edits and stop every workspace:** `Workspace flush` in each project's REPL, then `beamtalk workspace list` and `beamtalk workspace stop <id>`.
3. **Install 0.12** ([Installation](beamtalk-installation.md)).
4. **Run `beamtalk check` and `beamtalk test`.** They find most of what [Messages between actors](#messages-between-actors), [Internal methods of another package](#internal-methods-of-another-package), [Classes written with their package](#classes-written-with-their-package) and [`nil`, `true` and `false` in patterns and names](#nil-true-and-false-in-patterns-and-names) describe.

## Constructors run in their caller

A class-side `new`, `new:`, `startLink` or `startLink:` that you wrote now runs in the process that sends it, as every other class method does. Until 0.11 most of them ran in a process that belonged to the class. That process is gone.

### Who needs to change something

You do if a constructor creates an ETS table, a port, a socket, a link, a monitor or a timer, itself or through a helper. These belong to the process that creates them. They used to live as long as the class. Now they **end with the process that sent the constructor**: an actor, a test, a request's process, or one input at the prompt.

Nothing changes for a constructor that only computes a value, for `spawn` and its relatives, or for a `startLink` that is meant to link a process to its caller.

### What you see

- From `beamtalk lint`, with 0.11 too: "constructor `…` calls `…`, which creates a resource tied to the process that runs it" (`class-method-process-resource`). The lint can't see everything: [What the lint can't see](guide-classes-and-values.md#resources-made-by-mistake) has the list.
- In the log, when a class that `beamtalk build`, `test`, `run` or the prompt compiled makes one (not in a release, an escript or an `--optimize` build): "`Cache class >> new ran in the calling process <0.123.0> and left there: the ETS table app_cache (…). It ends with that process. Create it in an Actor, which then owns it`". It sees what the lint can't, but only for a constructor that ran, and not a timer. The process that a `startLink` or `startLink:` answers may be linked, so that is not reported.
- At run time, without the change: a table that is gone when the next process reads it, a port or socket that is closed, a timer that never fires, or a linked process that ends together with a caller that failed.

### What to do

Create the resource in an Actor's `initialize`. The actor owns it for as long as it runs, and a supervisor can start it again.

Before:

```erlang
%% native/app_cache.erl, called by `class new` of Cache
open() -> ets:new(app_cache, [public, named_table]).
```

After, without the constructor:

```beamtalk
Actor subclass: UpgradeCache
  state: table :: Ets

  initialize -> Nil =>
    self.table := Ets private: #set
    nil

  remember: key as: value => self.table at: key put: value
  recall: key => self.table at: key

cache := UpgradeCache spawn
cache remember: #a as: 1
cache recall: #a      // => 1
```

If ending with the caller is what you want, put `@expect class_method_process_resource "why"` on the line before the call.

### What else is different in a constructor

- **Its wait is no longer limited.** A caller got a `timeout` error after 7 seconds for `new` and `new:`, and after 60 seconds for `startLink` and `startLink:`. Now it waits until the constructor is done. If you relied on the limit, set one where the time goes, for example on the message to an actor.
- **Constructors of one class run at the same time** if several processes send them. If two must not overlap, do that work in an actor, which handles one message after the other.
- **`self()`, the process dictionary and the mailbox are the caller's.** A constructor that waits with `receive` in your own Erlang code reads the caller's messages.
- **A killed constructor kills its caller,** because they are one process. The error `class_unavailable` for a constructor that was cut off no longer exists.
- **A class can remove itself from its constructor.** That was a `dispatch_error`. The class is gone then, but the send usually raises a `runtime_error`, because code that still runs can't be unloaded.

### Loading new code

Loading a class again works while one of its constructors runs, also in a release. The BEAM keeps two versions of a module. A process that waits in a constructor goes on in the old one, and ends when the class is loaded a **second** time meanwhile, as in every other method. Other processes that used the class before, and what they own, are not touched.

## Messages between actors

- **Rename your own `after:`, `watch:then:`, `ask:then:` and `ask:then:withArguments:` in actor classes.** `Actor` has sealed methods with these names now, so a method of your own with one of them is a compile error.
- **A cast that the actor has no method for no longer crashes it.** `worker news: x!` is logged as an error, and the actor carries on. An error raised inside a method still ends the actor. If the sender should hear of the mistake, leave out the `!`: the send then raises `does_not_understand`. See [Explicit Async Cast](guide-actors.md#sending-without-waiting).
- **`beamtalk test` fails a test during which such a cast is logged.** Correct the name, or write `self allowUnknownCast: #news:` in the test if it means it.
- **The compiler checks casts, and literal names in `perform:` and `continueWith:`.** Where an unknown name is meant, write `@expect dnu` before the statement.

`PendingCall send:to:` and `answerIn:` go on working but are deprecated. [When the Answer Comes Later](guide-servers-and-timers.md#when-the-answer-comes-later) describes what takes their place.

## Internal methods of another package

**A send to a union is refused if one of its classes has the method as an `internal` one of another package.** `client buildHeaders: r` was already an error for a `client :: HttpClient`. Now it is one for `client :: HttpClient | Nil`, too. Use a public method of the package, or ask its author for one. `beamtalk check` finds every such send. See [Visibility](guide-names-and-visibility.md#visibility).

## Classes written with their package

**`json@Nope new` is a compile error if the package `json` has no public class or protocol `Nope`.** It was a warning, and an error when the code ran. The same goes for `json@Nope subclass: Mine`. `beamtalk check` finds every place, and a workspace gives the error when it loads such a file of your project:

- If the name is a slip, correct it. The error suggests a near one.
- If your program makes the class when it runs, write the name without the package, with `@expect unresolved_class` before it.

An `@expect unresolved_class` before a name with a package has no effect any more. See [Qualifier Validation](beamtalk-packages.md#qualifier-validation).

## `nil`, `true` and `false` in patterns and names

- **As the value of a map pattern in a `match:` arm, `nil` matches only `nil`.** It used to match anything. Write `_` where you meant that. `beamtalk check` doesn't report these arms, because they are still valid: search your `match:` arms for `=> nil`.
- **A bare `true` or `false` in a pattern is a compile error.** Write `#{"open" => _ :: True}` instead of `#{"open" => true}`.
- **In a destructuring assignment and in a binary pattern, all three are a compile error.** Use `_` to ignore the value, or bind a variable and compare it. Only in a list pattern with a tail, `#(nil | t) := xs`, does `nil` still test for `nil`.
- **`nil`, `true`, `false`, `self` and `super` can't be the name of a variable.** Choose another name. `[:self | …]` and fields with these names still work.

## The IDE has new screens

`/` leads to the new screens at `/next`, and those of 0.11 are gone. Change a script that uses them. [The IDE guide](deployment/remote-liveview-ide.md#the-screens) says what is where now, and what the new ones don't have: Erlang source, a class's definition and its sections are changed in the file, or a definition by evaluating it in the Workspace panel.

## Handlers for missing actors

An actor that is gone or doesn't answer raises a `ConcurrencyError`, a subclass of `RuntimeError`. Handlers with `on: RuntimeError do:` and `on: Error do:` keep working. Code that compares `e class` with `RuntimeError` or `Error` should use `e isKindOf: RuntimeError`. A timeout and a missing name used to be a plain `Error`, so `on: RuntimeError do:` catches them now, too.

## A workspace that goes on running

From 0.12 on, `beamtalk repl` connects to a running workspace of another version, older or newer, as long as both speak the same protocol. It says which version the workspace runs. What you enter and what `:sync` loads is compiled and run with the workspace's version. The project in `_build` stays as it is. `beamtalk run .` in a project whose workspace is of another version builds nothing and says so. `beamtalk build`, `beamtalk test` and the like work too: they write to `_build/separate/` until that workspace has stopped, and say so. The first of them compiles the whole project and its dependencies again. The editor and `beamtalk-mcp` connect as well. What they check on their own, they check with their own version, and they say so.

Both sides need this change: a workspace that 0.11 started still refuses a 0.12 command ("Version mismatch"), so stop it before you install, as above. The reasons are in [the REPL protocol](repl-protocol.md#version-lock-bt-4327-bt-7416).

## Releases

An upgrade is a restart. Build with 0.12, and compare with the release that runs now:

```bash
beamtalk release --upgrade-from /path/to/orders-1.3.0
```

Then stop the old release with its `bin/<name> stop`, and start the new one. See [Deploying](development/deploying.md) for the rest.
