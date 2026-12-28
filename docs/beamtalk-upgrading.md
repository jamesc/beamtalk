# Upgrading from 0.11 to 0.12

This guide takes a project written for Beamtalk 0.11 to 0.12, which is in development. It grows with each change that needs something from you.

The [changelog](https://github.com/jamesc/beamtalk/blob/main/CHANGELOG.md) has the full list of changes with the reasons. This page has what you need to do.

**Coming from 0.10?** Follow [Upgrading from 0.10 to 0.11](https://github.com/jamesc/beamtalk/blob/v0.11.0/docs/beamtalk-upgrading.md) first. It also says how to save the edits in your workspaces before you install.

## The short version

1. **With 0.11, run `beamtalk lint`** and look for `class-method-process-resource` at a constructor. See [Constructors run in their caller](#constructors-run-in-their-caller).
2. **Save your live edits and stop every workspace:** `Workspace flush` in each project's REPL, then `beamtalk workspace list` and `beamtalk workspace stop <id>`.
3. **Install 0.12** ([Installation](beamtalk-installation.md)).
4. **Run `beamtalk check` and `beamtalk test`.**

## Constructors run in their caller

A class-side `new`, `new:`, `startLink` or `startLink:` that you wrote now runs in the process that sends it, as every other class method does. Until 0.11 most of them ran in a process that belonged to the class. That process is gone.

### Who needs to change something

You do if a constructor creates an ETS table, a port, a socket, a link, a monitor or a timer, itself or through a helper. These belong to the process that creates them. They used to live as long as the class. Now they **end with the process that sent the constructor**: an actor, a test, a request's process, or one input at the prompt.

Nothing changes for a constructor that only computes a value, for `spawn` and its relatives, or for a `startLink` that is meant to link a process to its caller.

### What you see

- From `beamtalk lint`, with 0.11 too: "constructor `…` calls `…`, which creates a resource tied to the process that runs it" (`class-method-process-resource`). The lint can't see everything: [What the lint can't see](beamtalk-language-features.md#class-side-methods-adr-0048) has the list.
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

## Releases

An upgrade is a restart. Build with 0.12, and compare with the release that runs now:

```bash
beamtalk release --upgrade-from /path/to/orders-1.3.0
```

Then stop the old release with its `bin/<name> stop`, and start the new one. See [Deploying](development/deploying.md) for the rest.
