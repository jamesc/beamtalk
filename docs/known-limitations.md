# Known Limitations

Beamtalk is under active development. This page documents features that are **not yet supported** along with workarounds where available.

## Language Features

### Flat Namespace Within a Package

Beamtalk has a package namespace and dependency system ([ADR 0070](ADR/0070-package-namespaces-and-dependencies.md)): declare dependencies in `beamtalk.toml` (registry, `path` or `git`), reference a dependency's classes by their short name, and disambiguate with qualified `package@Class` names when needed. Class-name collisions between dependencies are a **compile error** (not silent shadowing) — resolve them with the qualified name. There are no per-file `import`/`export` statements: within a package (and the REPL workspace) all classes share a flat namespace by design.

Registry dependencies pin an exact `major.minor.patch` version; version ranges are not supported (use a `git` dependency for a moving target).

`json@Late subclass: X` is accepted while no class `Late` is loaded. If a `Late` that is not from `json` arrives after `X`, `X` is a subclass of it until `X` is loaded again or one of its methods is saved, which is refused then. BT-7127 tracks compiling `X` again when its superclass arrives.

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

Classes are first-class objects — you can store them in variables, send messages to them, and introspect them via the full metaclass tower (ADR 0036). However, class objects are not actors: they are not supervised, have no `state:` declarations, and do not participate in OTP lifecycle. A class has no process of its own: it is a row in a runtime table, and its class methods run in the caller, except some constructors, which run in the class's constructor owner ([ADR 0167](ADR/0167-remove-the-per-class-process.md)). See [ADR 0074](ADR/0074-deferred-metaprogramming.md) for rationale.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
cls := Beamtalk classNamed: #Counter
cls spawn           // send messages to class objects
cls methods         // introspect via metaclass protocol
cls superclass      // => Actor
cls class           // => Counter class  // metaclass object
```

### A Constructor Owner Killed Mid-Send

A constructor whose constructor owner is killed while it runs raises `class_unavailable` and is not run again (it may have done part of its work).

A send to a class is answered from the class's table row. A send that overlaps a rename of its class can raise `class_not_found` for the old name.

### `isKindOf:` While a Superclass Is Not Loaded

A class can be loaded while its superclass is not (both were removed and only the subclass was loaded again). Compiled code then answers `true` for `x isKindOf: TheSubclass`, although such an instance does not understand `isKindOf:` when it is sent dynamically. Load the superclass, and both agree.

### A Superclass That Becomes Another Kind of Class

Changing a class in a running system reaches its subclasses without recompiling them, with two exceptions. Reload the subclasses too when you change a superclass in one of these ways:

- **from one kind to another**: from `Actor` to `Server` (the `handleInfo:` it gains is not called in subclasses), or from `Actor` to `Value` or back (a subclass can't be started or built);
- **an inherited field becomes `late`**: a read of it in a subclass before it is assigned fails with a `badkey` error instead of `UninitializedStateError`.

BT-7128 tracks both.

### A Class Loaded Before Its Superclass Is an Actor

A class is compiled as a value or as an actor, and its superclass decides which. If the superclass isn't loaded, the class is compiled as an actor, with a warning. It stays one when the superclass arrives, so `new` still raises "Use spawn instead". Load the superclass, then load the class again. A project load and `:sync` put superclasses first, so you see this when you load files one by one in the wrong order, or when the superclass's file doesn't compile.

### Many Stored Blocks in One Prompt Session

At the prompt, a block stored in a variable that reads a session variable (`f := [x]`) keeps all of the session's variables, earlier stored blocks included. Each such block can double the memory the session needs, and about two dozen of them can use up all memory and end the workspace.
Store fewer blocks, set those you no longer need to `nil`, or put the code in a class. BT-7153 tracks this.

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
