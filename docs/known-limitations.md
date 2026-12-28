# Known Limitations

Beamtalk is under active development. This page documents features that are **not yet supported** along with workarounds where available.

## Language Features

### Flat Namespace Within a Package

Beamtalk has a package namespace and dependency system ([ADR 0070](ADR/0070-package-namespaces-and-dependencies.md)): declare dependencies in `beamtalk.toml` (registry, `path` or `git`), reference a dependency's classes by their short name, and disambiguate with qualified `package@Class` names when needed. Class-name collisions between dependencies are a **compile error** (not silent shadowing) — resolve them with the qualified name. There are no per-file `import`/`export` statements: within a package (and the REPL workspace) all classes share a flat namespace by design.

A registry dependency names one `major.minor.patch` version, the lowest that is accepted; the highest version that a package in the graph names is used, within one [compatible series](beamtalk-packages.md#which-version-is-used). Version ranges are not supported (use a `git` dependency for a moving target).

**References:** [ADR 0070](ADR/0070-package-namespaces-and-dependencies.md) (package namespaces + dependencies), [ADR 0031](ADR/0031-flat-namespace-for-v01.md) (superseded — the original v0.1 flat-namespace decision), [Package Management guide](beamtalk-packages.md)

### No `try`/`catch` Keywords

Beamtalk uses Smalltalk-style block-based exception handling instead of `try`/`catch` keywords. The `on:do:` and `ensure:` messages are the idiomatic way to handle exceptions — this is a deliberate design choice, not a missing feature.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
[riskyOperation] on: Error do: [:e | e message]
[riskyOperation] ensure: [cleanup]
```

### No Macros or Compile-Time Metaprogramming

There is no macro system. All code runs at runtime.

### No `become:` or `thisContext`

These Smalltalk reflection features cannot be implemented on the BEAM VM ([ADR 0074](ADR/0074-deferred-metaprogramming.md)):
- **`become:`** — BEAM processes have separate heaps; object identity cannot be swapped. Use the proxy pattern (`doesNotUnderstand:` delegation) or registry pattern instead.
- **`thisContext`** — BEAM does not expose stack frames as first-class objects. Post-exception stack traces are available via `e stackTrace` on caught exception objects, returning `StackFrame` values.

### A Character Is an Integer Once Its Type Is Out of Sight

At run time a `Character` is its Integer code point, with no tag. Only statically Character-typed forms (a literal such as `$a`, `Character value: 97`, and the other forms listed in [Character Methods](beamtalk-language-features.md#character-methods)) dispatch as `Character`. A Character stored in a local or REPL binding, read from a collection or `Dictionary`, or passed through a `:: Character` parameter, field or `-> Character` result dispatches as an `Integer`: `class` answers `Integer` and `printString` shows `97`, not `$a`. Use `Character value: x` to get the Character view back. This is a documented limit, not a bug; tagging Characters at run time is not planned.

### `on:do:`, `ensure:`, `whileTrue:` and `whileFalse:` on a Class of Your Own

These four selectors are Block intrinsics, but a class may define a method with the same name (`Registry>>on:do:`), and a send to an instance calls that method, whether or not the receiver has a type annotation. When the compiler can't tell whether the receiver is a `Block` (it is untyped, or typed `Object`), the generated code tests it at run time.

Two limits remain, because the compiler must accept the send for a `Block` too:

- A loop body that assigns a variable of the enclosing method (`r whileTrue: [x := x + 1]`) works when `r` is a `Block`. Your own `whileTrue:` receives the body as a block value, which cannot hand the assignment back, so the send raises `stateful_block_dispatch`. With an annotated receiver (`r :: Registry`) the same code is a compile error.
- A literal block argument must take the number of arguments the `Block` method allows: `r on: key do: [:a :b | ...]` with an untyped `r` is a compile error. Annotate the receiver.

### Classes Are First-Class Values, Not Actors

Classes are first-class objects — you can store them in variables, send messages to them, and introspect them via the full metaclass tower (ADR 0036). However, class objects are not actors: they are not supervised, have no `state:` declarations, and do not participate in OTP lifecycle. A class has no process of its own: it is a row in a runtime table, and its class methods, constructors included, run in the caller ([ADR 0167](ADR/0167-remove-the-per-class-process.md)). See [ADR 0074](ADR/0074-deferred-metaprogramming.md) for rationale.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
cls := Beamtalk classNamed: #Counter
cls spawn           // send messages to class objects
cls methods         // introspect via metaclass protocol
cls superclass      // => Actor
cls class           // => Counter class  // metaclass object
```

### A Send That Overlaps a Rename

A send to a class is answered from the class's table row. A send that overlaps a rename of its class can raise `class_not_found` for the old name.

### A Block of an Old REPL Input Stops Working in the End

The code of every input of a workspace (REPL, MCP `evaluate`, the IDE, an Inspector's `evaluate:`) is a module of its own. The VM can't tell whether a variable, an actor or a `Timer` still holds a block of it, and module names can't be made without end. So the workspace keeps 10,000 of them, for all its sessions together. After that it replaces the oldest one. Inputs without a block are replaced first, so what counts for a block is only how many inputs with blocks came after it.

A block kept for longer than about 10,000 such inputs then raises "this block comes from an old evaluation, whose code is no longer loaded". Evaluate the block again. To keep it for good, put its code in a method of a class. A running evaluation, or a process that it forked and that still runs the block, is never stopped for this.

### `new:` to an `Object` Class That Defines None

When no class in the chain of an `Object` class defines `new:`, `cls new: #{}` through a variable still answers an instance. Any other argument is refused. If the class has a compiled `class new` of its own that answers something without fields (an array, say), `#{}` is refused too. Don't rely on the instance: send `new`, or define `class new:`.

### `isKindOf:` While a Superclass Is Not Loaded

A class can be loaded while its superclass is not (both were removed and only the subclass was loaded again). Compiled code then answers `true` for `x isKindOf: TheSubclass`, although such an instance does not understand `isKindOf:` when it is sent dynamically. Load the superclass, and both agree.

### A Superclass That Becomes Another Kind of Class

A class is compiled as a value or as an actor, and its superclass decides which. When you load a superclass as another kind (from `Actor` to `Value`, say), with a field that is `late` now, or for the first time after its subclasses, the workspace compiles the loaded subclasses again. Two things to know:

- A subclass that doesn't compile with the new superclass keeps its old code, and the reply says so. An actor class with `state:` fields does this when its superclass becomes a `Value`, because a value has `field:` fields. Its running instances go on, but you can't start new ones. Fix the subclass and load it again; `:sync` tries it again by itself.
- A subclass that does compile, but is no actor any more, has no code for its running instances. As those of the superclass, they stay suspended with their state: a call to one times out, and the error says why. The reply to the change says how many there are. They go on when the class is an actor again; `kill` ends one.

A release that loads a new superclass without a workspace compiles nothing. It logs which subclasses to compile and load again. The same goes for a superclass that `ClassBuilder` makes. So does a class of `ClassBuilder` that is renamed to the name of a missing superclass. In a workspace, the next `:sync` compiles them, or the next load of the superclass or of a class below it. Classes of a dependency are compiled by the dependency's own build: when one was built for another superclass than the one that is loaded, `:sync` warns once for each build of it.

### A Live Change of a Dependency's Class Does Not Reach Its Other Classes

A class of a dependency can be [changed in a running workspace](beamtalk-packages.md#changing-a-class-of-a-dependency). Its subclasses and the users of its protocols are compiled again only in your project. Those inside the dependency go on as its build made them: a changed method is found by them as always, but a changed class header or protocol method is not compiled into them. Make such a change in the dependency itself, then `:sync`.

## Concurrency

### Supervision Trees Are Declared by Subclassing

`Supervisor` and `DynamicSupervisor` give programmatic access to OTP supervision trees. A static tree is a `Supervisor` subclass whose `childSpecs` (and optionally `strategy`, `maxRestarts`, `restartWindow`) are instance-side methods; there is no separate declarative DSL or inline restart-strategy syntax on actor classes (ADR 0059, ADR 0135).

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
Supervisor subclass: WebApp
  childSpecs => #(DatabasePool, HTTPRouter, MetricsCollector)

app := (WebApp supervise) unwrap
```

## Type System

### Type Errors Are Warnings

Gradual typing (ADR 0025, ADR 0068) checks annotations, `typed` classes, unions, generics and narrowing, but a type problem is a **warning**, never a compile error. To make a build fail on warnings, pass `--warnings-as-errors` (`beamtalk build`, `check`, `test`); to accept a known one, use `@expect`.

This is by design — types are documentation-first in Beamtalk.

## Standard Library Gaps

Most common utilities are now in the stdlib: `Regex`, `DateTime`, `Duration`, `Json`, `Integer`/`Float` math (sqrt, trig, log), `Digest` (hashing/HMAC), `System` (environment variables), `Supervisor`, `DynamicSupervisor`, `RetryPolicy`, `Parallel`. HTTP is **not** in stdlib — `HTTPClient`/`HTTPServer` live in the separate [`beamtalk-http`](https://github.com/jamesc/beamtalk-http) package (add it as a dependency; see the [Package Management guide](beamtalk-packages.md)).
