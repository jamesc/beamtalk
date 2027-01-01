# Upgrading from 0.11 to 0.12

This guide takes a project written for Beamtalk 0.11 to 0.12, which is in development. It grows with each change that needs something from you.

The [changelog](https://github.com/jamesc/beamtalk/blob/main/CHANGELOG.md) has the full list of changes with the reasons. This page has what you need to do.

**Coming from 0.10?** Follow [Upgrading from 0.10 to 0.11](https://github.com/jamesc/beamtalk/blob/v0.11.0/docs/beamtalk-upgrading.md) first. It also says how to save the edits in your workspaces before you install.

## The short version

1. **With 0.11, run `beamtalk lint`** and look for `class-method-process-resource` at a constructor. See [Constructors run in their caller](#constructors-run-in-their-caller).
2. **Save your live edits and stop every workspace:** `Workspace flush` in each project's REPL, then `beamtalk workspace list` and `beamtalk workspace stop <id>`.
3. **Install 0.12** ([Installation](beamtalk-installation.md)). There is no 0.12 for Windows, and 0.11.2 is the last release with a Windows build: install it [in WSL](beamtalk-installation.md#windows).
4. **Run `beamtalk check` and `beamtalk test`.** They find most of what [Messages between actors](#messages-between-actors), [Internal classes and methods of another package](#internal-classes-and-methods-of-another-package), [Classes written with their package](#classes-written-with-their-package) and [`nil`, `true` and `false` in patterns and names](#nil-true-and-false-in-patterns-and-names) describe, and methods named [`error:`](#smaller-changes-in-the-language). Your tests also show where they compare the [text of an error](#texts-of-errors). Search your `match:` arms by hand for what [Patterns for classes and maps](#patterns-for-classes-and-maps) says.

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
- **A timer ends with the actor that made it.** An `after:do:` or `every:do:` went on after `stop`; now it ends then, too. If a block has to run after the actor has ended, for example one set in `terminate:`, let an actor that stays alive set the timer. Timers of scripts, tests and the REPL are as before. See [Servers and Timers](guide-servers-and-timers.md).
- **`stop`, `stopWith:`, `stopWith:timeout:` and `kill` through a name that no actor holds answer `#ok`.** They raised `no_such_process`. To find out whether the actor is there, ask `Counter named: #c`: its error is `name_not_registered`. After `unregister`, stop the actor through a direct reference.
- **`withTimeout:` and `TimeoutProxy setTimeoutMs:` raise a `type_error` at once for a value that is no timeout,** such as `-5`. The first send through the proxy used to fail. Pass 0 to 4294967295 milliseconds, a `Duration` or `#infinity`.

`PendingCall send:to:` and `answerIn:` go on working but are deprecated. [When the Answer Comes Later](guide-servers-and-timers.md#when-the-answer-comes-later) describes what takes their place.

## Internal classes and methods of another package

**A send to a union is refused if one of its classes has the method as an `internal` one of another package.** `client buildHeaders: r` was already an error for a `client :: HttpClient`. Now it is one for `client :: HttpClient | Nil`, too. Use a public method of the package, or ask its author for one. `beamtalk check` finds every such send. See [Visibility](guide-names-and-visibility.md#visibility).

**An `internal` class of another package is refused in every type.** Method parameters, return types and fields were checked already. Now a local variable, a block parameter, a `match:` arm, a protocol's signature, a type alias and the type arguments of a superclass or a `uses:` line are, too. Use a public class of that package.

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

## Patterns for classes and maps

`beamtalk check` doesn't report these. See [Pattern Matching](guide-pattern-matching.md).

- **A class as the value matches `_ :: Class`, `_ :: Behaviour` and `_ :: Object`.** It used to match no type pattern. If a `match:` relies on a class falling through `_ :: Object`, put an arm `_ :: Class` before it.
- **`#{}` matches a `Dictionary` only, and no map pattern matches an `Array`, a `Set` or a `Bag`.** Write a type pattern for these, such as `_ :: Array`.
- **`#{#a => _} := v` raises `#key_error` if `v` has no `#a`.** It wasn't checked. Leave out a key that may be missing. If `v` is no map, or is an `Array`, a `Set` or a `Bag`, the error is `#type_error`. `#{} := v` raises `#type_error` unless `v` is a `Dictionary`.
- **A map pattern reads only the fields that a class declares.** `#{#year => y}` no longer matches a `DateTime`, nor `#{#error => e}` an exception: the arm is skipped, and with `:=` it raises `#key_error`. Send a message instead, such as `aDate year`, or match the class with `x :: DateTime`.

## Smaller changes in the language

- **An instance-side method `error:` is a compile error.** `x error: "a"` always raises and never ran such a method; only `perform:` did. Give it another name. A class-side `error:` and a field `error` are still allowed. See [Names That a Class Can't Define](guide-messages.md#names-that-a-class-cant-define).
- **`"{$a}"` is `"a"`, and `$a displayString` answers `"a"`.** Both gave `"97"`. Write `{$a asInteger}` for the number. A character in a variable still shows as a number.
- **A `^` in a block whose method has ended raises a `RuntimeError`.** A test that expects the kind `#erlang_throw` there has to expect `#runtime_error`.
- **`beamtalk check` also reports what only code generation refuses,** such as a field that a `TestCase` assigns in a stored block. `beamtalk build` or `beamtalk test` refused it already.
- **The compiler knows the type of more values,** such as `b value` for a `b :: Block(T) | Nil`, or the elements of a `List(A) | List(B)`. So it can report a send that it let pass before. That fails a build with `--warnings-as-errors`, and every build if the send calls an `internal` method of another package. It also checks what you write to a field inherited from a generic class: with `state: item :: T` in `Slot(T)`, `self.item := 42` in `Slot(Template) subclass: Box` is a warning now. Correct the send or the value, or declare the type you mean.

## Texts of errors

Many errors have new words: ``Account has no `depositt:`.`` instead of `Account does not understand 'depositt:'`, and ``No class is called `Acount`.`` instead of `Class 'Acount' not found`. `1 / 0` says "division by zero" and no longer "bad arithmetic operation". Classes, kinds and codes are the same. A test or a program that compares the old texts should compare the error's class or `kind` instead.

## The IDE has new screens

`/` leads to the new screens at `/next`, and those of 0.11 are gone. Change a script that uses them. [The IDE guide](deployment/remote-liveview-ide.md#the-screens) says what is where now, and what the new ones don't have: Erlang source, a class's definition and its sections are changed in the file, or a definition by evaluating it in the Workspace panel. Also gone are tabs for several classes, running only a selection, floating inspector windows, freezing a live value, the processes of other nodes, and the settings for theme, font and density.

**`ide.toml` is read more strictly.** The IDE doesn't start, and names the line, for a key with a dot (`oidc.issuer = "..."`), a key or a table name in quotes (`["oidc"]`) or with other characters than letters, digits, `_` and `-`, a key or a table that is there twice, an escape that TOML doesn't have, and control characters, also in a comment. Write `[oidc]` and `issuer = "..."` below it, each key once.

## Handlers for missing actors

An actor that is gone or doesn't answer raises a `ConcurrencyError`, a subclass of `RuntimeError`. Handlers with `on: RuntimeError do:` and `on: Error do:` keep working. Code that compares `e class` with `RuntimeError` or `Error` should use `e isKindOf: RuntimeError`. A timeout and a missing name used to be a plain `Error`, so `on: RuntimeError do:` catches them now, too.

## `Subprocess close`

**`close` ends the actor of a `Subprocess` or `ReactiveSubprocess`, not only its program.**

- Ask for `exitCode` before `close`. Afterwards it raises `actor_dead`.
- Read the output you still need before `close`. Buffered lines go with the actor.
- Through a name (`Subprocess named:`), a second `close` raises `no_such_process`, because the name goes with the actor. `stop` answers `#ok`.
- A supervisor starts a `#permanent` one again after `close`, as it already did after `stop`.

## `Package`

- **`Package classes:` and `Package dependencies:` raise `package_not_found` for a package that is not loaded.** They answered an empty list. If it may be missing, ask `Package all includes: "name"` first.
- **Code that builds a `Package` by hand** with `Package name:version:classes:dependencies:source:` must add `description:licenses:repository:documentation:`.

## A workspace that goes on running

From 0.12 on, `beamtalk repl` connects to a running workspace of another version, older or newer, as long as both speak the same protocol. It says which version the workspace runs. What you enter and what `:sync` loads is compiled and run with the workspace's version. The project in `_build` stays as it is. `beamtalk run .` in a project whose workspace is of another version builds nothing and says so. `beamtalk build`, `beamtalk test` and the like work too: they write to `_build/separate/` until that workspace has stopped, and say so. The first of them compiles the whole project and its dependencies again. The editor and `beamtalk-mcp` connect as well. What they check on their own, they check with their own version, and they say so.

Both sides need this change: a workspace that 0.11 started still refuses a 0.12 command ("Version mismatch"), so stop it before you install, as above. The reasons are in [the REPL protocol](repl-protocol.md#version-lock-bt-4327-bt-7416).

## The root supervisor's `initialize`

The supervisor that `beamtalk.toml` names under `[application]` now runs its `initialize`, once, when its children are running. Until 0.11 it was skipped, without a word, under `beamtalk run .` and in a release. It ran only if you started the supervisor yourself with `supervise` or `spawn`.

Look at the root supervisor of each project. If it has an `initialize`:

- **Remove what you wrote to make up for it,** such as a child that does the same work, or it is done twice.
- **Mind an error in it.** It stops the service: `beamtalk run .` and the release end with status 1.

`Program exit: N` while a service starts now always ends the program with `N`. A release ended with 1 if it came from `childSpecs`, and `beamtalk run .` if it came from an actor's `initialize`. A script that starts the service and looks for 1 needs the new status. See [Ending the Program](guide-workspace-and-reflection.md#ending-the-program).

All this takes effect once you build the project with 0.12.

## Links in `_build`

A command that builds or changes the project fails if a directory in `_build` that Beamtalk writes to is a link, such as `_build/dev/ebin`. Before, it wrote where the link leads. Remove the link that the error names and try again. `_build` itself may still be a link, for example to another disk. See [Build Artifact Layout](beamtalk-tooling.md#build-artifact-layout-buildlayout).

## Releases

An upgrade is a restart. Build with 0.12, and compare with the release that runs now:

```bash
beamtalk release --upgrade-from /path/to/orders-1.3.0
```

Then stop the old release with its `bin/<name> stop`, and start the new one. See [Deploying](development/deploying.md) for the rest.
