# Upgrading from 0.9 to 0.10

This guide takes a project written for Beamtalk 0.9.0 to 0.10. Most projects build and pass their tests without a change: of 15 packages written for 0.9.0 that we moved this way, one needed an edit to build.

The [changelog](https://github.com/jamesc/beamtalk/blob/main/CHANGELOG.md) has the full list of changes with the reasons. This page has what you need to do.

## The short version

1. **Save your live edits, still with 0.9.0.** In each project's REPL send `Workspace flush`, then commit. See [Before you install](#before-you-install).
2. **Stop every workspace:** `beamtalk workspace list`, then `beamtalk workspace stop <id>` for each running one.
3. **Install 0.10** ([Installation](beamtalk-installation.md)).
4. **See everything that needs an edit:** `beamtalk check`. It goes through all files. `beamtalk build` stops at the first file with an error.
5. **Fix what it names.** See [Messages you may see](#messages-you-may-see).
6. **Run your tests:** `beamtalk test`. They find most of what [changes without a message](#changes-without-a-message). Read that section too.
7. **Look at the new lint findings:** `beamtalk lint`. Then update the generated part of your project's agent files: `beamtalk agents refresh`.

You need not delete `_build/`. The first build with 0.10 compiles the project and its dependencies again. `beamtalk.lock` stays valid.

## Before you install

**Edits you made in a running workspace and have not flushed are not loaded again after a restart.** 0.10 cannot attach to a workspace that 0.9.0 started, and asks you to stop it. So save first, with 0.9.0:

```text
> Workspace changes
> Workspace flush
```

If you renamed or removed classes or methods, use `Workspace flushIncludingDestructive`. Look at the result with `git diff` before you commit it. **A flush deletes the `///` comment above each method you edited at the prompt:** put the removed lines back. 0.9.0 has bugs in this area that 0.10 fixes: a class-side method can lose its `class`, and an edit made after a rename can be missing.

Do not install over 0.9.0 while a workspace runs. The running workspace then loads parts of the new version, and `Workspace flush` can fail with `Undefined function`. `install.sh` checks this: it lists the running workspaces and changes nothing. If you unpack a release archive yourself, nothing checks it for you.

**If you have already stopped the workspace,** the text of your edits is still on disk, one file for each edit: `~/.beamtalk/workspaces/<id>/changes/sources/*-source.bt`. `beamtalk workspace list` shows the `<id>`. Copy what you need into your source files. Do not run the `beamtalk workspace prune` of 0.9.0 before that; it deletes these files. From 0.10 on, `prune` keeps a workspace with such edits unless you give `--discard-edits`.

## Messages you may see

The most common come first. New warnings stop a build that treats them as errors: one with `--warnings-as-errors`, or a package with `type = "error"` under `[diagnostics]` in its `beamtalk.toml`.

### Lint: "is a dynamic send" (`untyped-element-send`)

`beamtalk lint` reports a collection without an element type whose elements are sent messages. It is a new check and nothing is broken. Name the element type, such as `items :: List(String)`, or write `List(Dynamic)` if it is meant to be open.

### "`Result` takes 2 type arguments but was given 1"

Write the missing one: `Result(Integer, Error)`. The same holds for any class with type parameters.

### "unknown type `…`"

An annotation names a class that does not exist. In 0.9.0 this was accepted and checked nothing. Correct the name. For "any type", write `Dynamic`. ``Unknown superclass `…` `` is the same for the class after which yours is made: correct the name, or your class is compiled as an actor.

### "Class 'json@Ctr' not found"

A class name with a package now means that package's class. In 0.9.0 `json@Ctr` silently meant whatever class was called `Ctr`. The hint names the package the class is from: write that one, or leave the package out.

### "The types of some Erlang functions could not be read"

`beamtalk lint` and `beamtalk type-coverage` now stop when they cannot read these types, most often because `erl` does not start. In 0.9.0 they went on and gave wrong warnings. The message names the program and what it printed. Make `erl` run where you lint (with mise: `mise trust`).

### "Redundant type annotation: `:: Binary`" and "Binary does not understand …"

A binary that an Erlang call returns now has the type `Binary`, not `String | Binary`. Drop an annotation that only said so. To use it as text, decode it first:

```beamtalk
bytes := (Erlang base64) encode: "abc"
bytes class                  // => Binary
bytes asString unwrap        // => "YWJj"
```

### "constructor `…` calls `…`, which creates a resource tied to the process that runs it" (`class-method-process-resource`)

This check is new after 0.10. A class-side `new`, `new:`, `startLink` or `startLink:` creates an ETS table, a port, a link, a monitor or a timer. Nothing changes at run time yet. In a later release constructors run in the process that calls them, and what they create ends with that caller.

Create the resource in an Actor's `initialize`, which then owns it. If ending with the caller is what you want, put `@expect class_method_process_resource "why"` on the line before the call.

### "stale @expect …"

The compiler now knows more, and the problem you silenced is no longer reported. Delete the `@expect` line.

### "`hash` cannot be defined", "`isNil` cannot be defined", "`class` cannot be defined by a field"

The compiler answers these messages itself, so your method was never used: `hash`, `yourself`, `class`, `respondsTo:`, `isNil`, `notNil`, `ifNil:`, `ifNotNil:`, `ifNil:ifNotNil:` and `ifNotNil:ifNil:`. Give the method or field another name.

### "Cannot override sealed method …"

This is now checked across files and packages, not only within one file. So is making a subclass of a sealed class. Give your method a name of its own. The most likely case is a `class new` or `class new:` on a `Value`: write `class withDefaults => self new: #{…}` instead.

`isKindOf:` is newly sealed. If a class should answer for "behaves like a Foo", let callers ask `respondsTo:`, or use a protocol.

### "method `new` collides with the `new` function …"

An instance method (or a field) of a `Value` or `Object` class can't be named `new`, `has_method` or `has_method_local`. Rename it. A constructor of your own is a class method with its own name:

```beamtalk
Value subclass: UpgradePoint
  field: x :: Integer = 0

  class atOrigin -> UpgradePoint => self new: #{#x => 0}

UpgradePoint atOrigin x      // => 0
```

### "unknown field `…` on `…`"

`self.name` reads a field, and no class in the chain declares it. Declare the field, or write `self name` if you meant the message.

### "declares return type Self class, but body returns …"

`-> Self class` means the receiver's own class. If the method always answers another class, declare that one: `species -> List class => List`.

### "`…` does not conform to protocol `…`", "Missing required method(s) of …"

A value without a protocol's methods is now also reported where 0.9.0 said nothing: passed to `self` or `super` in a class method, returned from a method that declares the protocol, or passed for a parameter such as `Engine | Nil`. Add the methods the message names, or correct the declared type. It is a warning, but **it stops the build of a package with `type = "error"`** under `[diagnostics]`. The setting of a dependency does not count when you build your own package.

### "does not define `class withAll:`, which `Collection` declares abstract"

`collect:`, `select:` and `reject:` on your own `Collection` subclass now answer your class, and need to know how to build it. This is only a warning, but these messages fail at run time until you add it:

```beamtalk
Collection(E) subclass: UpgradeStack(E)
  field: items :: List(E) = #()

  class withAll: list :: List(E) -> UpgradeStack(E) => self new: #{#items => list}

  do: block :: Block(E, Object) -> Nil => self.items do: block
  size -> Integer => self.items size
  printString -> String => "UpgradeStack({self.items printString})"

stack := UpgradeStack withAll: #(1, 2)
(stack collect: [:x | x * 2]) printString   // => "UpgradeStack(#(2, 4))"
```

If the class only needs iteration, make it a `Value` that `uses: Enumerable` and defines `elements`.

### "JsonMappable provides `asJson`, which … would otherwise inherit from Collection"

Write `uses: JsonMappable overriding: #(#asJson)`. The JSON stays as it was.

### "Float does not understand 'isNaN'"

`isNaN`, `isInfinite` and `Float infinity` are removed, because a `Float` has neither value. Delete the call: `isNaN` and `isInfinite` always answered `false`. The build warns where it knows that the receiver is a `Float`; elsewhere the call is an error at run time. Both messages say what to do.

`classIncludesSelector:`, sent to a metaclass, is removed too. Send `includesSelector:` instead.

### "`x` is assigned in a block passed to `ifTrue:` …"

If the message says "where a block has a wrong number of parameters", look at the parameters of every block in that send. If both assign a variable, both are marked, also the correct one. `ifTrue:` passes none: write `[x := 1]`, not `[:p | x := 1]`. A literal block with more than one parameter given to `ifNotNil:` is always refused. In the other cases, where the variable belongs to the block itself, there is no message; the wrong block raises an error when it runs, `stateful_block_dispatch` or `arity_mismatch`.

### "Loop condition `c` never sees the new value of `x`"

A condition kept in a variable does not see what the loop body assigns. Write it directly in front of `whileTrue:`. The receiver is also evaluated only once now: for `(gen nextCondition) whileTrue: […]`, write `[(gen nextCondition) value] whileTrue: […]` to evaluate it on every turn.

### Type parameters and aliases

- "type parameter `t` … must start with an uppercase letter": rename it, `Box(T)`.
- "empty type parameter list": drop the `()`.
- "type alias `My_type` maps to the same Erlang type name …": rename one of the two aliases.
- "body returns Number" for `3 + n`: the type of arithmetic now comes from both operands. Declare `n :: Integer`, or the result `-> Number`.

### "expected end of statement, found …"

A method body has something left on a line after a complete statement, such as `a => 1 2`. In the last method of a class, and in a standalone method (`Foo >> a => 1 2`), this was accepted before, and what was left over was not part of the method. Remove what is left over, or put `.` or a new line between two statements.

### "This project needs a newer Beamtalk than the one running"

`min-beamtalk` in a `beamtalk.toml` is now checked, for dependencies too. The message names the package that asks for it. Update Beamtalk, or use an older version of that package.

### "abi_mismatch"

A compiled file from 0.9.0 was loaded. It happens only with `.beam` files that you copied by hand. Compile them again. If the error names a file in your project, run `beamtalk clean --all` and then `beamtalk build`.

## Changes without a message

The compiler can't see these. Search your code for them.

### JSON of a Set, Array, Bag or Interval

`Json generate:` now writes every collection as an array. Programs that read your JSON see a different shape.

| Value | 0.9 | 0.10 |
|-------|-----|------|
| `Set` | `{"elements":[1,2]}` | `[1,2]`, in no promised order |
| `Array` | `{"data":{"0":3,"1":1}}` | `[3,1]` |
| `Bag` | `{"counts":{"a":2}}` | `["a","a"]` |
| `Interval` | `{"from":1,"to":3,"step":1}` | `[1,2,3]` |

```beamtalk
Json generate: #[3, 1]                      // => "[3,1]"
Json generate: (1 to: 3)                    // => "[1,2,3]"
```

Code that parses this JSON gets a `List`: send it `asSet`, `asArray` or `asBag`. A `Collection` subclass of your own is written as an array too. To write something else, define `asJson`. A `Dictionary` is still an object.

### A Set has no order

A `Set` happened to answer its elements sorted. Sort where the order matters:

```beamtalk
#(3, 1, 2) asSet asList sort                // => #(1, 2, 3)
```

`Set elements:` and `aSet withElements:` are gone; use `Set withAll:`. `anArray fieldAt: #data` raises; use `asList`.

### `parallelCollect:` of a Dictionary, and `withAll:`

`parallelCollect:` of a `Dictionary` answered a `List` of the results. It now keeps the keys:

```beamtalk
#{#a => 1} parallelCollect: [:x | x + 1]    // => #{#a => 2}
```

Send `values` to the result if you want only the results. `Interval withAll:` and `Dictionary withAll:` answered their argument. Now `Interval withAll:` raises, and `Dictionary withAll:` takes a `Dictionary` or key-value pairs.

### An inherited keyword constructor answers the subclass

`Shape` has a field `a`, and `Square` is a subclass. `Square a: 1` answered a `Shape`; it now answers a `Square`. Write `Shape a: 1` where you want a `Shape`.

```beamtalk
Value subclass: UpgradeShape
  field: a = 0

UpgradeShape subclass: UpgradeSquare
  field: b = 2

(UpgradeSquare a: 1) class                  // => UpgradeSquare
(UpgradeSquare a: 1) b                      // => 2
```

A default of a field that the constructor is given no longer runs first. You can tell only if that default has a side effect.

### A condition must be `true` or `false`

`detect:`, `detect:ifNone:`, `Array select:` and `Arbitrary filter:` took any other answer for `false`. They now raise a `type_error`. Make the block answer a Boolean:

```beamtalk
#(nil, 2) detect: [:x | x notNil]           // => 2
```

### `>` and `<=` of a `Comparable` class

This is only about a class of your own that has `uses: Comparable` and compares with numbers through `lessThanFromNumber:`. If its `<` accepts only its own kind, `aMoney > 5` and `aMoney <= 5` now raise the error of that `<`; in 0.9 they answered. Let `<` accept a number too, or define `>` and `<=` in the class.

### A program that can't be started

`Subprocess open:…` and `ReactiveSubprocess open:…` answered `Result ok:` for a program that does not exist. They now answer a `Result error:`, so check the result:

```beamtalk
(Subprocess open: "/no/such/program" args: #()) isError   // => true
```

Sent to a subclass of `Subprocess` that has its own `native:` backing, `open:args:`, `open:args:dir:` and `open:args:env:dir:` now start a plain `Subprocess`. Use `spawnWith:` on such a subclass.

`spawnWith:` of both classes refuses an option it does not know. For `ReactiveSubprocess`, write `#cleanEnv` instead of `#clean_env`.

### `spawn` does not link a `native:` actor

If the process that sent `spawn` or `spawnWith:` ends, a `native:` actor it started now lives on. In 0.9.0 it ended too when the class was named in the send. Put both under a supervisor, or send `close` when you are done. A `Subprocess` started with `open:…` still ends when its opener crashes.

### An actor needs a running runtime

This is only about Erlang or Elixir code that starts a compiled actor itself. If the `beamtalk_runtime` application is not running, the start now fails, with `class_not_found` as the cause in the error; in 0.9.0 the actor ran. Start the runtime first, for example with `application:ensure_all_started(beamtalk_stdlib)`.

### An actor inherits its `supervisionPolicy`

A supervised actor whose superclass declares `class supervisionPolicy => #permanent` or `#transient` is now restarted as that says. In 0.9.0 such an actor stayed down after a crash, because only a policy in the class itself counted. To keep that, declare it in the subclass:

```beamtalk
Actor subclass: MyPool
  class supervisionPolicy => #permanent

MyPool subclass: MyScratchPool
  class supervisionPolicy => #temporary
```

### Error kinds in your handlers

An `on:do:` handler for the old class or kind no longer catches these:

| What happens | 0.9 | 0.10 |
|--------------|-----|------|
| `nil ++ "a"`, `nil % 2`, `2.5 % 2`, `nil ** 2`, `42 >> #foo` | `type_error` (a `TypeError`) | `does_not_understand` (a `RuntimeError`) |
| `"12a" asInteger`, `asFloat` or `asIntegerRadix:`: the text is no number | `argument_error` (a `RuntimeError`) | `parse_error` (an `Error`) |
| `asIntegerRadix:` with a radix outside 2 to 36 | `argument_error` (a `RuntimeError`) | `invalid_argument` (an `Error`) |
| A block with too few parameters given to `sort:`, `detect:`, `groupBy:` and others | `type_error` | `arity_mismatch` |
| A block that assigns an outer variable, sent with `keysAndValuesDo:`, `doWithKey:`, `at:ifAbsent:`, `at:ifPresent:` or `at:ifPresent:ifAbsent:` to something that isn't a `Dictionary` | `type_error` | `stateful_block_dispatch` or `does_not_understand` |
| A `throw` or an exit in a class method, sent to a class held in a variable or with `perform:` | `RuntimeError` | `ThrowError`, `ExitError` |
| Bad options for `Subprocess spawnWith:` or `open:…` | `instantiation_error` | `argument_error` or `type_error` |
| An unknown field in something that an actor's own `initialize` creates, such as `aClass new: #{…}` | `unknown_field` | `InstantiationError`, with the first error as its `reason` |
| A `native:` actor whose `init/1` stops with a Beamtalk error, started with `spawnAs:` or `spawnWith:as:` | the child's own error | `InstantiationError`, with that error as its `reason` |
| The same, or a `native:` child that refuses its options, such as a `Subprocess` without a program, started with `DynamicSupervisor startChild:name:` | the child's own error | `child_start_failed`, with that error as its `reason` |
| A pool child that fails in one of these two ways, as the `reason` of the `SupervisionChildCrashed` announcement | the kind of the child's error | `initialize_failed` |

`5 % 2.5` still raises a `type_error`, with a text that names the argument. Convert it first:

```beamtalk
5 % 2.5                                     // => ERROR: expects Integer, got Float
5 % 2.5 truncated                           // => 1
```

`JsonMapping` refuses an entry with a key other than `#field`, `#key` and `#using`, with an `argument_error`. `File listDirectory:` answers a `Result error:` if a name in the directory is not valid UTF-8; it left such names out before.

### `Future` is gone

Sends to actors are not affected; they already waited for the answer in 0.9. This is only about code that used futures through Erlang. Search for `beamtalk_future`, `async_send`, `future_not_awaited` and `future_expired`.

- To run work side by side and wait for all of it, use `Parallel`. Each block gives a `Result`:

  ```beamtalk
  (Parallel all: #([1 + 1], [2 + 2])) collect: [:r | r value]   // => #(2, 4)
  ```

- To send a request, go on working and get the answer later, use a [`PendingCall`](beamtalk-language-features.md#pending-calls-pendingcall) in a `Server`.
- To send without wanting an answer, use a cast: `worker refresh!`.
- Remove `on:do:` handlers for `#future_not_awaited` and `#future_expired`. Nothing raises them now.

### Class names and `renameTo:`

In a source file, `x class == Foo` answers `false` where no class `Foo` exists, with no error. (The prompt still raises one.) Messages to `Foo` still raise `class_not_found`. Look for the warning ``Unresolved class `Foo` ``. After `Foo renameTo: #Bar`, a variable that holds the class as `Foo` raises `class_not_found` too; `Foo liveName` answers `nil`.

### Output and text

- Output to a pipe or a file is UTF-8. Remove any conversion from Latin-1.
- `beamtalk run Class selector`, escripts and a release's `eval` write log events of `warning` and above to stderr. `beamtalk test` shows those of a test that fails, and all of them with `--show-logs`.
- `"1,5" asFloat` raises an error; it answered `1.5`. Write `"1.5"`.
- `DateTime now asString` has milliseconds: `…T10:15:30.123Z`.
- `OS run:` runs the whole command line. It ran only the first command.
- `File deleteAll: "link/"` is refused for a symbolic link. Write `"link"`.

### At the prompt

An expression in front of a class or method definition in the same text is an error, and nothing runs. Evaluate the two one after the other.

### A package without `src/`

Its `test/` folder is no longer source. Move helper classes that your tests use to `test/fixtures/`.

## Releases

An upgrade is a restart. A running node refuses modules of another version, so don't load new code into it.

1. Build with 0.10, and compare with the release that runs now:

   ```bash
   beamtalk release --upgrade-from /path/to/orders-1.3.0
   ```

   The report has a warning for every class that its `module_abi` changed. That is expected here. Look for errors.
2. Stop the old release and start the new one. **Stop it with the `bin/<name> stop` of the new release,** as the same user and with the same cookie. The `stop` of a 0.9.0 release can return before the node has ended, and the new one then fails to start with `the name … seems to be in use by another Erlang node`.
3. systemd and containers wait for the process themselves, so nothing changes there.

See [Deploying](development/deploying.md) for the rest.

**Stored data.** `Binary deserialize:` reads what 0.9.0 wrote with `Binary serialize:`, and Beamtalk messages between nodes are converted too. A `Set` needs care if you read it with Erlang's `binary_to_term`, or if your own Erlang code receives it from a node that still runs 0.9.0. If it has more than 32 elements, or both `1` and `1.0`, it answers every message correctly, but it may not be the same (`=:=`) as that `Set` built new. A `Dictionary` with it as a key then does not find it. Convert it with `Set withAll: old asList`.

The other way round does not work for files. 0.9.0 cannot use a `Set` with more than 32 elements that 0.10 wrote with `Binary serialize:`: `includes:` answers `false` and `size` raises an error. Keep a copy of your data files if you may have to go back.

If you kept the output of `bin/<name> rpc` or `remote_console` calls, look through it: up to 0.9.0 a crash report there could show values of `class secretState`.

## Your own Erlang code

- **A class object is `{'$beamtalk_class', Name}`,** and a metaclass `{'$beamtalk_metaclass', Name}`. Both had a pid as a third element. A clause that matches the old tuple is skipped silently, so search your `.erl` files for `$beamtalk_class`. `beamtalk build` and `beamtalk check` warn about such tuples in the package's `native/*.erl`.
- **A class has no process.** You can't `link` or monitor one. Subscribe to `ClassLoaded` and `ClassRemoved` on `SystemAnnouncer current`, and send to a class with `beamtalk_native_api`.
- **`binary_to_term` of data that holds a `Set` with more than 32 elements, or with both `1` and `1.0`:** call `beamtalk_set:upgrade/1` on the result.
- **Rejecting options in the `init/1` of a `native:` actor:** mark the error with `beamtalk_error:as_config_rejection/1`. Otherwise the caller gets an `InstantiationError`.
- `beamtalk_actor_sup` and `beamtalk_subprocess_sup` are gone. They never had children.

## Changes that need nothing from you

These are listed as breaking in the changelog, but source code is not affected:

- `perform:` on an actor answers the same as the direct send for `class`, `isNil`, `=:=` and the like.
- The error of a failed `spawnWith:` of a `native:` actor says why in its hint.
