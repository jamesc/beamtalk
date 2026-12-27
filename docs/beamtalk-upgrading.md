# Upgrading from 0.10 to 0.11

This guide takes a project written for Beamtalk 0.10.0 to 0.11. Most projects need no edit: the first build compiles everything again, and the compiler may report a few more mistakes.

The [changelog](https://github.com/jamesc/beamtalk/blob/main/CHANGELOG.md) has the full list of changes with the reasons. This page has what you need to do.

**Coming from 0.9?** Follow [Upgrading from 0.9 to 0.10](https://github.com/jamesc/beamtalk/blob/v0.10.0/docs/beamtalk-upgrading.md) too. Most of the edits you need are described there.

## On Windows, look for a lost source file first

This is only about Windows, and only about a project whose workspace was killed while it saved, for example by a crash or a shutdown. **Do it before you start 0.9.0 or 0.10.0 again in that project, also for the steps below.**

These versions could leave a file such as `erl-15c8-1.tmp` in `src/` or `test/` when a `Workspace flush` was cut off, or in `native/` when saving a native module from the IDE was. In rare cases the source file itself is then missing, and that file can be its only copy. The next start of 0.9.0 or 0.10.0 deletes it once it is 2 minutes old.

1. Look for such files, in PowerShell in the project's folder:

   ```powershell
   Get-ChildItem src, test, native -Recurse -Filter erl-*.tmp -ErrorAction SilentlyContinue
   ```

2. If there are none, there is nothing to do. Otherwise copy them to a folder outside the project. Also copy everything in `_build\flush-staging\`, and any file beside an `erl-*.tmp` whose name contains `.bt-staging.`. Do this before you start a workspace of any version or run `beamtalk clean --all`: a start, also of 0.11, deletes old staging files, and `clean --all` deletes `_build`.
3. Find out which source file is missing. A staging file has its name in front: `Counter.bt.bt-staging.<number>….tmp` holds the newer text that was being saved to `Counter.bt`, and the `erl-*.tmp` holds the text from before that. Restore the file into the folder where the `erl-*.tmp` was: from the staging file, or from the `erl-*.tmp` if there is none.

   A staging file's name doesn't include the folder, and older interruptions may have left more of them. So look at the class inside, and take the newest file that has the right class. The class in the `erl-*.tmp` also tells you the file's name if there is no staging file.
4. If no source file is missing, compare the texts before you delete a copy. A file that you restored from git can be older than the copy.

0.11 replaces a file in one step. It keeps an `erl-*.tmp` that may be the only copy, and names it in the workspace's log.

## The short version

1. **Save your live edits, still with 0.10.0.** On Windows, [look for a lost source file](#on-windows-look-for-a-lost-source-file-first) before that. In each project's REPL send `Workspace flush`, then commit. See [Before you install](#before-you-install).
2. **Stop every workspace:** `beamtalk workspace list`, then `beamtalk workspace stop <id>` for each running one.
3. **Install 0.11** ([Installation](beamtalk-installation.md)). If you unpack an archive yourself, as on Windows, delete the old folder first.
4. **See everything that needs an edit:** `beamtalk check`. It goes through all files. `beamtalk build` stops at the first file with an error.
5. **Fix what it names.** See [Messages you may see](#messages-you-may-see).
6. **Run your tests:** `beamtalk test`. It also compiles them, and a field write that was lost in a test is now an error.
7. **Read [Changes without a message](#changes-without-a-message),** above all if scripts read the output of `beamtalk test` or `bin/<name> rpc`.
8. **Look at the new lint findings:** `beamtalk lint`. Then update the generated part of your project's agent files: `beamtalk agents refresh`.

You need not delete `_build/`. The first build with 0.11 compiles the project and its dependencies again (`module_abi` 9). `beamtalk.lock` stays valid, and a project that builds with 0.10 gets the same versions of its dependencies.

## Before you install

**Edits you made in a running workspace and have not flushed are not loaded again after a restart.** 0.11 cannot attach to a workspace that 0.10.0 started ("Version mismatch"), and asks you to stop it. So save first, with 0.10.0:

```text
> Workspace changes
> Workspace flush
```

If you renamed or removed classes or methods, use `Workspace flushIncludingDestructive`. Look at the result with `git diff` before you commit it.

**Look closely if you renamed a class and then made a new one with its old name.** 0.10.0 has bugs there that 0.11 fixes:

- If you edited the same method in both classes, the file of the renamed class can have that method from before your edit.
- The next edit of a subclass can make it a subclass of the new class. Check the superclass in its file.

Do not install over 0.10.0 while a workspace runs. `install.sh` checks this: it lists the running workspaces and changes nothing. If you unpack a release archive yourself, nothing checks it for you.

**If you have already stopped the workspace,** the text of your edits is still on disk, one file for each edit: `~/.beamtalk/workspaces/<id>/changes/sources/*-source.bt`. `beamtalk workspace list` shows the `<id>`. Copy what you need into your source files. `beamtalk workspace prune` keeps a workspace with such edits unless you give `--discard-edits`.

## Messages you may see

New warnings stop a build that treats them as errors: one with `--warnings-as-errors`, or, for type warnings, a package with `type = "error"` under `[diagnostics]` in its `beamtalk.toml`. The setting of a dependency does not count when you build your own package.

### "Return type of 'strategy' in … is Symbol, incompatible with parent's SupervisionStrategy"

The parent allows only certain symbols, and `Symbol` is any of them. Declare the type that the parent names. `beamtalk new --app` of 0.10.0 and earlier wrote this line, so most applications have it. The same goes for `class supervisionPolicy` of an actor, where the type is `RestartStrategy`:

```beamtalk
Actor subclass: UpgradeWorker
  class supervisionPolicy -> RestartStrategy => #permanent

Supervisor subclass: UpgradeSup
  strategy -> SupervisionStrategy => #oneForOne
  childSpecs => #(UpgradeWorker)

UpgradeWorker supervisionPolicy      // => #permanent
```

### "Missing required method(s) of …", "`…` does not conform to protocol `…`"

A value without a protocol's methods is now reported in more places:

- the parameter or return type of a method that overrides another: "Return type of 'best' in KidShop is Plain, incompatible with parent's Pricey", "Parameter 1 of 'sell:' in …";
- a value under a key of a map shape;
- the value of a method declared `-> P1 & P2`;
- an argument of an Erlang call whose parameter is a union. There a class that fits no member of the union is reported too.

Add the methods the message names, or correct the declared type.

### "Cannot assign to field '…' inside this block"

In a method of a `TestCase`, some field writes in a block were lost without a word. They no longer compile. These are a block inside an argument, such as `self take: (x ifNotNil: [:e | self.m := 7])`, and a block of `eachWithIndex:` or `do:separatedBy:` that also assigns a local variable. **Your test may have passed without testing what you meant,** so look at what it asserts. Move the assignment to a statement of its own or to a method, or use `do:`.

### "Symbol does not understand '…' (in union …)"

A guard or a `match:` arm that takes one symbol away leaves the others. After `value =:= #none ifTrue: [^0]`, with `value :: Integer | Symbol`, `value` can still be another symbol. Declare the one symbol you use, and the guard removes it:

```beamtalk
typed Object subclass: UpgradeGuard
  class next: value :: Integer | #none -> Integer =>
    value =:= #none ifTrue: [^0]
    value + 1

UpgradeGuard next: 4                 // => 5
UpgradeGuard next: #none             // => 0
```

### "Cons tail of a list literal is #a, not a List"

`#(1 | #a)` and `#(1 | #{#a => 2})` build a list that does not end in a list, and most messages to it fail. For a list of both, write `#(1, #a)`.

### "constructor `…` calls `…`, which creates a resource tied to the process that runs it" (`class-method-process-resource`)

A class-side `new`, `new:`, `startLink` or `startLink:` creates an ETS table, a port, a link, a monitor or a timer, itself or through a helper of the same package. **Nothing changes at run time yet.** In a later release constructors run in the process that calls them, and what they create ends with that caller.

Create the resource in an Actor's `initialize`, which then owns it. If ending with the caller is what you want, put `@expect class_method_process_resource "why"` on the line before the call.

### "stale @expect …"

- An `@expect` above a `uses:` line now applies to that line. Before, it was ignored there.
- One above a class, protocol, type alias or method definition applies to that definition, and no longer to the next top-level statement.
- The compiler now knows more, and the problem you silenced may no longer be reported.

Delete the line, or move it to the line before the code it is about.

### "This project needs a newer Beamtalk than the one running"

`beamtalk new` now writes `min-beamtalk`, so Beamtalk 0.10 refuses to build a package that 0.11 made. If the package works with an older version, run its tests there and lower the value. The packages you already have are not changed; adding the line is a good idea, and `beamtalk publish` warns if it is missing.

### "abi_mismatch"

A compiled file from an earlier version was loaded. It happens only with `.beam` files that you copied by hand, or when new code is loaded into a node that still runs the old version. Compile them again. If the error names a file in your project, run `beamtalk clean --all` and then `beamtalk build`.

## Changes without a message

The compiler can't see these.

### What `beamtalk test` prints

- **The log of a test is shown only when that test fails,** below the failure. Of the passing tests you see only a count. `--show-logs` shows everything as it is written, as 0.10 did. CI that searches the log for a text needs that option.
- Classes that run in parallel are listed as they finish, so their order changes from run to run.
- The hint or the `Reason:` of an error can stand between the `FAIL` line and the first stack frame, and an empty line stands between two failures.
- In `--format json`, `frames[].function` of a method of a value, `Object` or `TestCase` class starts with `__method_`: `__method_assert:equals:`, where it was `assert:equals:`. `--raw-mfa` shows the same names. Drop the prefix in a script that reads them.

### `x class new` on an abstract class

Sent to an abstract `Value` class, `new` and `new:` by way of its metaclass made an instance. They now raise the error that `x new` raises. Send `new` to a concrete subclass.

```beamtalk
abstract Value subclass: UpgradeShape
  area -> Integer => self subclassResponsibility

UpgradeShape class new   // => ERROR: Cannot call 'new' on UpgradeShape
```

### Versions in `[dependencies]`

A registry version now means "at least this version, within the same series". A series is `0.4.x` before 1.0 and `1.x` after. If two packages name different versions of one series, the highest one named is used, where 0.10 gave an error. A project that resolves today gets the same versions, and nothing newer than what somebody names is ever taken. See [Which Version Is Used](beamtalk-packages.md#which-version-is-used).

- If a raised version breaks your project, name the one you want in [`[overrides]`](beamtalk-packages.md#overriding-a-version). Beamtalk 0.10 and older refuse a project with this table.
- If your project relies on any of this, set `min-beamtalk = "0.11.0"`.
- **If you publish packages,** a user of your 0.4.0 can now get 0.4.1 without asking for it. A release that can break code needs a new series.

### `beamtalk publish` needs the registry

It stops when it can't refresh the registry index. It used the cached copy before.

### A package without `src/` that has git clones below it

The `.bt` files of a git clone or worktree below such a package were compiled as part of it. They no longer are. To keep them in the package, move them to `src/` with the package's other sources, or add the clone as a submodule. In every package, `beamtalk lint .` now leaves out clones that have no `beamtalk.toml` of their own.

### `Result tryDo:` in an actor

When the block fails, its writes to fields are undone, now also if the block assigns a local variable. In 0.10 such writes stayed.

### A program that is not found

`Subprocess` and `ReactiveSubprocess` gave the reason `#not_executable` on Linux when a directory in `PATH` could not be entered. It is now `#not_found`, as for any other missing program.

### Building the IDE image yourself

`docker build` of the LiveView IDE needs `--build-arg VERSION=<version>`.

## Releases

An upgrade is a restart. A running node refuses modules of another version, so don't load new code into it.

1. Build with 0.11, and compare with the release that runs now:

   ```bash
   beamtalk release --upgrade-from /path/to/orders-1.3.0
   ```

   The report has a warning for every class that its `module_abi` changed from 7 to 9. That is expected here. Look for errors.
2. Stop the old release with its `bin/<name> stop`, and start the new one.

See [Deploying](development/deploying.md) for the rest.

**The output of `bin/<name> rpc` has more lines.** It now prints the `Transcript` lines of the entry and of the processes it starts, before the result. A script that reads the result from it has to skip them.

**`Transcript` output is no longer dropped** in a node whose log level is above `notice`, for example with `logger_level` `warning` in `sys.config`. Expect more output there.

**Stored data** needs nothing: 0.10 and 0.11 read what the other wrote with `Binary serialize:`.

## Your own Erlang code

**Don't call the functions of a compiled module for a method.** In the module of a value or `Object` class, the function for the method `x` was called `x`, so `'bt@app@point':x(P)` worked. It has another name now. Send the message instead:

```erlang
beamtalk_native_api:send(P, x, [])
```

`new` and `spawn` of a module are unchanged. Search your `.erl` files for `'bt@`.

## Changes that need nothing from you

- `new`, `has_method` and `has_method_local` are allowed again as names of an instance method or a field. 0.10 refused them.
- An `x := x + 1` with no earlier `x` is reported as `Undefined variable` by `beamtalk check` too. The build failed before as well.
- `pkg@Name subclass: Kid` is refused when the class `Name` is not from `pkg`, also for a class that was defined only at the prompt.
