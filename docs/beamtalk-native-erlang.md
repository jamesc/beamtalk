# Native Erlang Integration

Beamtalk compiles to BEAM via Core Erlang, which means it runs on the same virtual machine as Erlang and Elixir. While most Beamtalk code is written in `.bt` files, some use cases require hand-written Erlang — OTP gen_server lifecycle management, port handling, NIF wrappers, or direct access to hex.pm packages. Beamtalk provides a structured integration path for these cases.

This guide covers the complete native Erlang workflow: project layout, FFI calls, native-backed actors, hex dependencies, the stub generator, and practical examples.

## Overview

There are three mechanisms for integrating Erlang code with Beamtalk, each suited to different scenarios:

| Mechanism | Use case | Declared in |
|-----------|----------|-------------|
| `(Erlang module)` FFI | Call any Erlang function from a method body | Per-method |
| `native:` + `self delegate` | A class wholesale-backed by a hand-written Erlang module (a stateless `Object` *or* an `Actor` gen_server) | Class declaration |
| `[native.dependencies]` | Use hex.pm packages from native Erlang code | `beamtalk.toml` |

These mechanisms are complementary. A single package might use all three — FFI for simple utility calls, `native:` for classes that delegate wholesale to one Erlang module, and hex dependencies for ecosystem libraries like `gun` or `cowboy`.

> **Unified model (ADR 0101).** `native:` is the universal "this class is backed by a named Erlang module" declaration; the **class kind selects the lowering** — a `native:` `Object` delegates with an in-process synchronous call, while a `native:` `Actor` delegates across a process boundary via `gen_server:call`. Both share the same boundary, so all FFI is **safe by default**: `error:*` exceptions become structured `#beamtalk_error{}` values (a user never sees a raw Erlang tuple at the REPL), while `exit:*`/`throw:*` still propagate. See [Native Stateless Objects](#native-stateless-objects--native-for-object) and [Wrap-by-Default Error Handling](#wrap-by-default-error-handling).

## Directory Layout

Native Erlang source files live in a `native/` directory, separate from `src/`:

```text
my_package/
  beamtalk.toml                     # Package manifest
  src/                              # Beamtalk sources
    MyClass.bt
    MyActor.bt
  native/                           # Erlang sources
    my_backing_module.erl
  native/include/                   # Erlang headers (optional)
    my_records.hrl
  native/test/                      # Erlang tests (EUnit/Common Test)
    my_backing_module_tests.erl
  test/                             # Beamtalk tests (BUnit)
    MyClassTest.bt
    MyActorTest.bt
```

The `native/` directory name is deliberate — it matches the `native:` keyword on actor classes and signals that the contents are a "native escape hatch" rather than primary Beamtalk source.

**Convention:** Prefix native Erlang module names with the package name to avoid collisions (e.g., `my_package_pool.erl` for a package named `my_package`). BEAM has a flat module namespace — only one version of any module can be loaded at a time.

## Erlang FFI — `(Erlang module)` Calls

The simplest integration mechanism. Any Beamtalk method can call an Erlang function using the `(Erlang module)` syntax:

```beamtalk
// Call a function on the native module
Object subclass: NativeCalc

  class add: a with: b =>
    (Erlang native_calc) add: a with: b

  class multiply: a with: b =>
    (Erlang native_calc) multiply: a with: b

  class version =>
    (Erlang native_calc) version
```

The corresponding Erlang module in `native/`:

```erlang
%% native/native_calc.erl
-module(native_calc).
-export([add/2, multiply/2, version/0]).

add(A, B) -> A + B.
multiply(A, B) -> A * B.
version() -> 1.
```

**Keyword mapping:** In Erlang FFI calls, the function name is taken from the **first keyword** (with the colon removed), and all arguments are passed positionally. `(Erlang my_mod) do: x with: y` calls `my_mod:do(X, Y)`. Unary selectors map directly: `(Erlang my_mod) status` calls `my_mod:status()`.

**Instance methods** pass `self` explicitly when delegating to Erlang:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
sealed retryWith: opts :: Dictionary -> HTTPResponse =>
  (Erlang beamtalk_http) retry: self options: opts
```

**Class-side utility objects** (no instances, just namespace wrappers) delegate each class method:

```beamtalk
sealed Object subclass: SystemInfo

  class getEnv: name :: String -> String | Nil =>
    (Erlang beamtalk_system) getEnv: name

  class osPlatform -> String =>
    (Erlang beamtalk_system) osPlatform
```

(This is a sketch of the inline-FFI style. The real `System` class is `sealed typed Object subclass: System native: beamtalk_system` with `self delegate` methods, the other mechanism described below.)

### Strings at the FFI boundary

A Beamtalk `String` is a tagged term, `{beamtalk_string, <<"…">>}` (BT-4173), not a bare binary. When you call a stock OTP or third-party module, the boundary unwraps each **top-level** `String` argument to its raw UTF-8 binary, so `Erlang string length: "héllo"` and `Erlang binary split: "a,b" with: ","` work as they would in Erlang. Calls to Beamtalk-owned modules (`beamtalk_*`, `bt@*`) receive their arguments untouched.

`String`s **nested** inside a list, tuple or map argument stay tagged. The unwrap is shallow on purpose: a stock function that only stores or reshuffles its data (`lists:reverse/1`, `lists:sort/1`, `maps:merge/2`, `ets:insert/2`) hands the same terms back, so the `String`s come back as `String`s. A deep unwrap would turn them into `Binary` values, and it would rewrite every nested term (including Beamtalk objects with `String` fields) on every call.

If a nested `String` makes the callee raise `badarg`, the call is retried once with every nested `String` unwrapped and binaries converted to charlists. Code that pattern-matches on binaries raises `function_clause` instead (`Erlang erlang apply: #'Elixir.String' with: #upcase with: #("hello")` hands `String.upcase/1` a list holding a tagged `String`), so a `function_clause` gets the same retry when an argument holds a nested `String`: once, with every nested `String` unwrapped, and without the charlist conversion. The retry re-runs the callee, so anything it did before the failing match (an `ets:insert`, a message send, a file write) happens twice, for a `function_clause` raised below the called function as for `badarg`. The unwrap also rewrites `String` fields of Beamtalk objects held in an argument, so a value object with a `String` field triggers the retry too. Neither retry runs for a Beamtalk-owned module, or when a direct argument is a block. A `function_clause` that is still raised after that is reported by where it came from, never as `arity_mismatch` (a wrong arity is a missing function, reported as `arity_mismatch` before the call runs): `type_error` ("No clause of `m:f/N` matched the arguments") when the called function's own head matched no clause, `runtime_error` when the callee raised it further down. A callee that **compares** a top-level argument against nested elements doesn't raise. It just answers as if nothing matched, because a raw binary never equals a tagged `String`:

```beamtalk
Erlang lists member: "a" with: #("a")                  // => false  // raw <<"a">> vs a tagged "a"
Erlang lists keyfind: "a" with: 1 with: #({"a", 1})    // => false
Erlang maps get: "k" with: #{"k" => 1}                 // => ERROR: key not found
```

For lookups like these, use the Beamtalk-side operations (`includes:`, `detect:`, `at:`), which compare `String`s by value. If an Erlang API must see raw binaries throughout, convert them in a native module you write.

In the other direction, a binary that Erlang returns stays a raw `Binary`, at the top level or inside a list, tuple or map; use `asString` or `asStringUnchecked` to get text. The compiler types it that way: `binary()` in a result's `-spec` is `Binary`, while in a parameter's it is `String | Binary`, because the boundary unwraps a `String` you pass. A returned charlist (`string()`) becomes a `String` only when it is the whole result or the payload of a `Result`; one inside a list, tuple or map stays a `List`.

The compiler points out calls that pass a nested `String`. When an argument's static type nests a `String` inside a `List`, `Dictionary` (keys or values) or `Tuple`, at any depth, the call gets an `ffi-nested-string` hint at that argument:

```text
hint[ffi-nested-string]: Strings nested in this argument reach lists:member/2 as tagged Beamtalk Strings; an Erlang comparison against raw binaries won't match
  help: use the Beamtalk-side operation (`includes:`, `at:`, `detect:`), or pass Symbols/raw binaries
```

A `self delegate` method on a `native:` `Object` gets the same hint at each such declared parameter, since its arguments cross the same boundary. The hint is silent for a top-level `String` (the boundary unwraps it), for `Dynamic` or unknown element types (no warning without evidence, ADR 0100), and for Beamtalk-owned modules. A call that only stores or reshuffles its data (`lists:reverse/1`) is harmless; suppress the hint there with `@expect ffi_nested_string`, or package-wide with `ffi-nested-string = "off"` under `[diagnostics]` in `beamtalk.toml`.

### Sets in native code

A `Set` is a tagged map whose content is private to the runtime module
`beamtalk_set`. Do not read or build that map yourself; use
`beamtalk_set:from_list/1`, `as_list/1`, `includes/2`, `add/2` and the others.

### Calls compiled without the proxy

Most FFI calls run through `beamtalk_erlang_proxy`, which unwraps `String` arguments, coerces the result (charlists, `ok`/`error` → `Result`) and turns Erlang errors into structured ones. When the function's `-spec` in the FFI type table proves none of that changes anything, the compiler emits a plain remote call instead (BT-4485). That needs both of these:

- **The result** is made only of types the proxy returns unchanged: `Integer`, `Float`, `Number`, `Boolean`, `nil`, `Pid`, `Dictionary`, `Block`, `String`, `Binary` (so a `binary()` result qualifies), or a literal atom other than `ok`/`error`. A result of `atom()`, `string()` (a charlist), a list, a tuple, `term()` or `ok | {error, _}` keeps the proxy.
- **Every argument's static type** is a scalar, binary or plain map: `Integer`, `Float`, `Number`, `Boolean`, `nil`, `Pid`, `Symbol`, `String`, `Binary` or `Dictionary`. A list, tuple, block or untyped argument keeps the proxy.

A `beamtalk_*` module of Beamtalk itself that exports `beamtalk_ffi_raw_results/0` with the spec `-> true` needs neither: its results are never converted and it gets its arguments untouched, so every call of a function with a `-spec` is direct, except one with a block argument (BT-7108). Such a call doesn't check the types of its arguments; only a fun passed at run time sends it through the proxy. The checks below are for calls that a spec proves.

Static types aren't checked at run time, so the direct call also checks each argument (`is_number`, `is_atom`, `is_pid`, plus `is_binary` for a `String`/`Binary` argument and `is_map` for a `Dictionary`) and goes through the proxy when one fails. The `is_binary` check passes a raw binary: a `Binary`, or a `binary()` result of another FFI call. A Beamtalk `String` is the tagged `{beamtalk_string, Bin}` form at run time, so it (like a charlist or a block) fails the check and the proxy still unwraps it. A `Dictionary` is a plain map, which the proxy's unwrap leaves alone, so `is_map` passes it as is. It raises the same structured errors: its error path hands the exception to the proxy's classifier, so the `badarg` retry with a charlist-coerced binary argument still happens.

The spec is the one of the module that the caller was compiled with, and a hot load can replace that module alone. So the direct call also looks at what comes back: a tuple, a list, `ok` or `error` goes through the proxy's coercion. When a function whose spec said `integer()` answers `{ok, integer()}` after a `:sync`, its callers get a `Result` without being compiled again.

Only a `-spec` extracted from a `.beam` proves a call; a hand-written stub signature never removes a coercion. Only first-party specs prove a result: OTP, the runtime's `beamtalk_*` modules, and the package's own `native/` modules. Specs from path/git Beamtalk dependencies and hex/rebar3 dependencies never do, because Dialyzer specs are not enforced: a wrong third-party `-spec` (say `integer()` on a function that returns `{ok, X}`) would otherwise change what the call returns. Calls into dependency modules stay on the proxy. A project build reads OTP, `native/` and dependency specs (dependencies for type checking only), while `beamtalk build-stdlib` and `beamtalk test` on `stdlib/` read only the runtime's own modules. When a spec change adds or removes a proof, `beamtalk build` recompiles the callers. A call the table can't prove behaves exactly as before.

FFI is the right choice when:
- You need to call a handful of Erlang functions
- The Erlang module is stateless or manages its own state externally
- You want explicit control over which Erlang function each method calls

## Wrap-by-Default Error Handling

All Erlang calls — inline `(Erlang …)` FFI, `native:` `Object` delegation, and `native:` `Actor` delegation — share one error boundary (ADR 0101 Part 2). The boundary handles the two channels a BEAM function can use independently:

| Outcome of the Erlang call | Channel | Beamtalk result | How you handle it |
|----------------------------|---------|-----------------|-------------------|
| *returns* `{ok, V}` / `{error, R}` | return value | a `Result(V, R)` **value** (ADR 0076) | `isOk` / `value` / `andThen:` |
| *raises* `error:Reason` | exception | a **raised** `#beamtalk_error{}` | `on:do:` / `ensure:`, or it bubbles to the REPL |
| *raises* `exit:Reason` | exception | **propagates** unwrapped (caught by an enclosing `on:do:` as `erlang_exit`, else process death) | supervision / let-it-crash |
| *raises* `throw:Term` | exception | **passes through** unchanged | `^` and Beamtalk exceptions are throw/catch |

The key guarantee: **a user never sees a raw Erlang error tuple at the REPL.** A `badarg`, `{badkey, K}`, `function_clause`, etc. is converted to a structured `#beamtalk_error{}` with a `kind`, a hint, and a `Class`/`selector` breadcrumb — not a bare `{badarg, [...]}`.

`exit:`/`throw:` are deliberately **not** wrapped: process exit and foreign throws are semantically meaningful (intentional `erlang:exit/1`, `{noproc, _}` from a dead actor, control-flow throws) and must not be flattened into `#beamtalk_error{}`. So `(Erlang erlang) exit: #killed` still terminates the process with reason `killed`.

**Errors from your own blocks are not the call's.** When the Erlang function runs a Beamtalk block you passed in (`Telemetry span:metadata:do:`, `File open:do:`, a fun handed to `lists:map/2`) and the block raises, the boundary leaves that error alone: it propagates with the kind it would have had outside the call (`1 / 0` is still `#badarith`, not a `type_error` on the native method), and a `badarg` from the block never triggers the charlist retry, which would run the block a second time (BT-4055). The boundary tells them apart by the stacktrace: an error raised in compiled Beamtalk code (a `bt@…` class module, or a REPL or inspector evaluation module) before the stack reaches the called module is the block's. That check is best effort (a tail call or a very deep stack can hide the block's frame), so the retry rule does not depend on it: a call that was passed a block as a direct argument is never retried with charlist-coerced arguments (a block nested inside a list, map or tuple argument is not detected).

### Same function, both channels

The return channel (`Result`) and the exception channel (`#beamtalk_error{}`) are orthogonal and mutually exclusive *per call* — a function either returns or raises — so the **same** function can use both:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Result error: File 'readAll:':` vs `Result error: File 'readAll:':`) -->
```beamtalk
// File readAll: -> Result(String, Error)

// Modeled, recoverable failure → a RETURNED Result error: value
File readAll: "missing.txt"        // => Result error: File 'readAll:': file not found

// Misuse / fault (a non-String path) → a RAISED #beamtalk_error{}
File readAll: 12345                 // raises: `readAll:` got 12345. Path must be a String.
```

The split is principled: **`Result` for expected/recoverable outcomes the API models, exceptions for misuse/faults.** Wrap-by-default changes no return type — a raised `#beamtalk_error{}` is invisible to the type system, so `Result` remains the only type-visible error channel.

### Error context: `Class` + selector vs Erlang MFA

A wrapped `native:` error carries the Beamtalk `Class` and selector in its `class` and `selector` fields, not the backing `beamtalk_stream:take`. When the message says what value came, it names only the method:

<!-- btskip: raises, as the comment says -->
```beamtalk
(Stream from: 1) take: -1          // raises: `take:` got -1. Expected a non-negative Integer.
```

Inline `(Erlang …)` FFI has a documented limitation: the proxy knows the Erlang MFA, not the Beamtalk class, so an inline-FFI error carries the `ErlangModule` context (e.g. `Type error in 'atom_to_list' on ErlangModule`). It is still structured — just less specific than a `native:` method's breadcrumb. Prefer `native:` for whole-class delegation precisely so that the error's `class` field holds your class.

## Native Stateless Objects — `native:` for `Object`

`native:` is not limited to actors. A stateless `Object` that delegates wholesale to a single Erlang module declares the module on `subclass:` and uses `=> self delegate` bodies — **identical surface** to a native Actor, but the lowering is an in-process synchronous call rather than a gen_server round-trip (the class kind selects the lowering). `Stream` is the worked example:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
sealed typed Object subclass: Stream(E) native: beamtalk_stream

  class from: start :: Integer -> Stream(Integer)        => self delegate   // ⇒ beamtalk_stream:from(Start)
  select: predicate :: Block(E, Boolean) -> Stream(E)    => self delegate   // ⇒ beamtalk_stream:select(Self, Predicate)
  take: count :: Integer -> List(E)                      => self delegate   // ⇒ beamtalk_stream:take(Self, Count)
  asList -> List(E)                                       => self delegate   // ⇒ beamtalk_stream:asList(Self)
```

A `native:` `Object` or `Value` class may freely mix `self delegate` methods with full-bodied Beamtalk methods. A `native:` actor may not: its instance methods must all be `self delegate` (see [Object vs Actor delegation](#object-vs-actor-delegation)).

### Object vs Actor delegation

| | `native:` `Object` | `native:` `Actor` |
|---|---|---|
| `self delegate` lowers to | guarded direct call when the spec proves no coercion is needed (BT-4765) or the module returns raw results (BT-7108); otherwise `beamtalk_erlang_proxy:native_call(Mod, Fn, [Self\|Args], {Class, Sel})` | `beamtalk_actor:sync_send(Pid, Sel, Args)` |
| Receiver (`self`) | first positional arg | the actor pid |
| Call shape | in-process, synchronous — cannot block, time out, or raise `noproc` | crosses a process boundary — can block, time out, raise `noproc`, cross nodes |
| State | none (`state:` is for Actors) | lives in the gen_server |

> **Caution (leaky abstraction).** Because both kinds read `self delegate`, switching a delegation class between `Object subclass:` and `Actor subclass:` silently flips the lowering (in-process call ⇄ cross-process `sync_send`) with no type error. The class kind one line above is the only signal of the failure/performance profile.

### The naming rule (normative)

The Erlang function name is the **first keyword with its colon removed**; the remaining keyword *values* follow as positional args. Self-threading is inferred from the declaration side:

- **Instance methods prepend `self`**: `take: count` → `mod:take(Self, Count)`; `inject: i into: b` → `mod:inject(Self, I, B)`; unary `asList` → `mod:asList(Self)`.
- **Class methods omit `self`**: `class from: start` → `mod:from(Start)`.

This is the same first-keyword convention as inline FFI (`(Erlang mod) do: x with: y` → `mod:do(X, Y)`).

### The `delegate` sentinel

`self delegate` typechecks because the `Object`/`Value` base (and `Object class`, for class-side constructors) defines a `delegate` sentinel — exactly mirroring the `delegate` sentinel ADR 0056 added to `Actor`. On a `native:` class, codegen rewrites `self delegate` to the real call before the sentinel runs; on a non-`native:` class the sentinel raises, catching the misuse. `delegate` is therefore a **reserved selector** on the Object protocol.

### Inheritance

`native:` delegation follows the class declaration, **not** inheritance. A subclass that does not redeclare `native:` inherits no backing module and cannot add `self delegate` methods of its own; a subclass that redeclares `native: other_mod` uses `other_mod` only for the `self delegate` methods it declares.

**A concrete actor under a `native:` actor must redeclare `native:` (BT-4961).** A `native:` actor compiles to a facade module with no `init/1`, while a subclass without `native:` compiles to a full `gen_server` whose `init/1` calls its superclass's. So `Counter subclass: Sub` (with `Counter` a `native:` actor and no `native:` on `Sub`) used to compile and then fail at `Sub spawn` with an undefined `init/1`. It is now a compile error at the subclass: "Actor `Sub` subclasses the `native:` actor `Counter` and must declare its own `native:` backing module". It applies to a grandchild too, and to a parent from a compiled dependency (when that dependency was built with the `native` metadata flag; an older `.beam` is not checked). Write `Counter subclass: Sub native: sub_backing`, or derive from `Actor`.

**A concrete `Value` / `Object` class under a `native:` class must redeclare `native:` too (BT-4964).** The inherited `class new` is a `self delegate` that builds the backing module's term, and that term carries the parent's class tag. So `Queue subclass: MyQ` used to compile, but `MyQ new` answered a plain `Queue` and `MyQ`'s own methods were unreachable. It is now a compile error at the subclass: "Class `MyQ` subclasses the `native:` class `Queue` and must declare its own `native:` backing module", with a hint to hold the native class in a field instead. This is the same check, and the same edges, as the actor rule above: a subclass that redeclares `native:` is allowed; an `abstract` subclass is allowed and the error fires on a concrete child of it that still has no `native:`; it covers a grandchild and a parent from a compiled dependency (built with the `native` metadata flag). Decision: compile error, not "make it work" (that would change the backing-module contract of every native value class and needs a rule for term shapes with no room for a class tag). If someone needs subclassable native values later, that is a new issue.

**One exemption: built-in classes identified by term shape (BT-4964).** The compiler's own list of such classes (`TERM_SHAPE_BUILTIN_CLASSES` in `class_hierarchy/builtins.rs`; today `String` alone) is exempt, and only while the stdlib itself is being compiled. `String` is the tagged term `{beamtalk_string, Bin}`: `class_of` recognises it from the term shape, not from a class tag a constructor wrote, so `"abc" size` and `"abc" class` reach `String`'s own methods even though its parent `Binary` is `native: beamtalk_binary`. The bug this rule targets does not apply to it. The exemption is not `sealed` (a user can write `sealed Queue subclass: MyQ`, which is still broken the same way and still an error), and a user class that merely reuses the name `String` in a package is not exempt. Add a class to the list only if it is identified by term shape.

Not an error, and left as it was: an `abstract` subclass of a native actor (it is never spawned; its concrete descendants are checked).

### `self delegate` must be in the class's own file (BT-4930)

`self delegate` reaches the backing module only for a method written in the class body or as a `Foo >> sel` extension in the same file as `Foo` (for a native `Actor`, class side only: an instance-side same-file extension on a native actor is its own compile error). A `Foo >> sel` in any other file is a compile error for every class, native or not (ADR 0152), so a `self delegate` method must be defined in the file that declares the class. No `@expect` directive suppresses either error (BT-5184).

### Reserved-word constraint

If a method's first keyword is an Erlang reserved word (`after and andalso band begin bnot bor bsl bsr bxor case catch cond div end fun if let not of or orelse receive rem try when xor`), codegen emits a compile error rather than producing invalid output like `mod:receive(Self, X)`. Use inline FFI with an explicitly-named function for those (rare) cases.

## Instantiating a `native:` Class (BT-2998)

A `native:` class keeps its instances in whatever shape its backing module defines — `beamtalk_datetime`'s calendar tuple, `beamtalk_uuid`'s 16 raw bytes, `beamtalk_stream`'s generator closure — and normally declares no fields of its own. The inherited `Value class>>new` builds an instance out of `$beamtalk_class` plus the declared field defaults, so on such a class it can only produce a correctly-tagged but *empty* map: dispatch accepts it, and the first real message then fails deep inside the Erlang module.

So `new`/`new:` on a `native:` class with no declared fields is a **compile error**, and the compiled `new/0` raises `instantiation_error` for the dynamic paths (REPL, `perform:`) where no static receiver class is known. Both messages name the class's actual constructors:

<!-- btskip: does not run as written: 'native:' class 'DateTime' cannot be instantiated with 'new' — its ins -->
```beamtalk
DateTime new
// error: `native:` class `DateTime` cannot be instantiated with `new` — its
//        instances live in its backing Erlang module, not in declared fields
// help:  Use one of: DateTime now, DateTime year:month:day:, DateTime year:month:day:hour:minute:second:, DateTime year:month:day:hour:minute:second:offsetMinutes:, DateTime fromTimestamp:, DateTime fromString:
```

Two escapes, both of which say "this class really can build an instance":

- **Declare your own class-side `new`.** `Random` and `Queue` do — `class new -> Random => self delegate` and `class sealed new -> Queue(E) => self delegate` — and it is a real constructor, so nothing is refused.
- **Declare fields.** A `native:` class carrying `field:` declarations (`Package`, `SupervisionNode`) has a genuine default instance, so `new` keeps building it.

## Native Actors — `native:` and `self delegate`

When an Actor needs a hand-written gen_server (for port management, deferred replies, `handle_info/2`, or complex OTP patterns), declare it with `native:`:

```beamtalk
Actor subclass: DatabasePool native: my_db_pool

  class connect: config => self spawnWith: config

  query: sql -> List => self delegate
  query: sql params: params -> List => self delegate
  transaction: block -> Object => self delegate
  close -> Nil => self delegate
```

### How It Works

The `native:` keyword on `subclass:` tells the compiler to generate a **facade module** instead of a full gen_server. Methods with `=> self delegate` bodies are compiled into dispatch calls that forward through `beamtalk_actor:sync_send/3` to the backing gen_server.

The two sides of a native actor follow different rules:

- **Instance methods must be `=> self delegate`.** The facade forwards every instance message to the backing gen_server, so a Beamtalk body would never run. Declaring one is a compile error:

  <!-- btskip: sketch with `...` placeholders instead of method bodies -->
  ```beamtalk
  doubled => self count * 2
  // error: Instance method `doubled` of native actor `DatabasePool` must be `self delegate`
  // help:  ... Make the body `self delegate`, or move the Beamtalk logic into a class method.
  ```

- **Class methods compile normally.** A class method with a Beamtalk body (like `connect:` above) runs on the class side as for any other class, so put Beamtalk logic there.

Every start path reaches the backing module's `start_link/1`, or its `start_link/2` for a class that asks to [hibernate](#key-rules). That covers `spawn`, `spawnWith:`, `spawnAs:`, `spawnWith:as:`, and supervisor children declared with `supervisionSpec` (plain, `withArgs:`, `withName:`, or a `DynamicSupervisor` pool). The runtime looks the backing module up from the facade's class metadata. A named start registers the process just after `start_link/1` returns, because the backing `start_link/1` takes no name. A name that is already taken is refused before `start_link/1` runs. The backing `start_link/1` must link the new process to its caller, as `gen_server:start_link/3` does: that link is what a supervisor restarts on.

The result is that callers interact with `DatabasePool` using standard Beamtalk message sends — they never see the Erlang gen_server behind it:

<!-- btskip: does not run as written: Cannot call 'spawnWith:' on DatabasePool -->
```beamtalk
pool := DatabasePool connect: #{"host" => "localhost", "port" => 5432}
rows := pool query: "SELECT * FROM users"
pool close
```

### Writing the Backing Gen_Server

The hand-written Erlang module must implement the standard gen_server protocol. Messages arrive in the wire format `{Selector, Args, PropCtx}` where `PropCtx` is a propagated context map (ADR 0069). Add a guard clause to strip it, then match on `{Selector, Args}`:

```erlang
%% native/my_db_pool.erl
-module(my_db_pool).
-behaviour(gen_server).
-export([start_link/1, init/1, handle_call/3, handle_cast/2,
         handle_info/2, terminate/2]).

start_link(Config) ->
    gen_server:start_link(?MODULE, Config, []).

init(Config) ->
    {ok, Conn} = connect_db(Config),
    {ok, #{conn => Conn}}.

%% Strip propagated context (ADR 0069 Phase 2b) — required boilerplate
handle_call({Selector, Args, PropCtx}, From, State) when is_map(PropCtx) ->
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    handle_call({Selector, Args}, From, State);
handle_call({'query:', [SQL]}, _From, #{conn := Conn} = State) ->
    {reply, {ok, execute(Conn, SQL, [])}, State};
handle_call({'query:params:', [SQL, Params]}, _From, #{conn := Conn} = State) ->
    {reply, {ok, execute(Conn, SQL, Params)}, State};
handle_call({'transaction:', [Block]}, _From, #{conn := Conn} = State) ->
    Result = run_transaction(Conn, Block),
    {reply, {ok, Result}, State};
handle_call({close, []}, _From, #{conn := Conn} = State) ->
    close_db(Conn),
    {reply, {ok, nil}, State};
handle_call(_Request, _From, State) ->
    {reply, {error, not_implemented}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, #{conn := Conn}) ->
    close_db(Conn),
    ok.
```

### Key Rules

**Refusing options.** An `init/1` that refuses the Config (a key it does not read, a value of the wrong type) stops with `{stop, beamtalk_error:as_config_rejection(Error)}`. `spawn` and `spawnWith:` then raise `Error` itself. Any other failed start, whatever `init/1` raised, is an `InstantiationError` whose `reason` is the original error. `beamtalk_option_keys:check/4` raises the `argument_error` for an unknown key.

**`start_link/1` is required.** The facade calls `BackingModule:start_link(Config)` where Config is the map passed to `spawnWith:`. When `spawn` is called without arguments, Config is `#{}` (empty map).

**The link goes to a supervisor only.** `start_link` must link the new process to its caller, as `gen_server:start_link` does, because a supervisor restarts on that link. `spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` remove it before they answer, so the actor neither ends with the process that started it nor takes that process down. If the actor has to end with another process, make both children of a supervisor, or have the backing module monitor that process and stop on its `'DOWN'`.

**Export `start_link/2` to support `hibernateAfter`.** Only the backing module calls `gen_server:start_link`, so only it can pass start options. When the class (or a superclass) declares [`class hibernateAfter`](guide-actors.md#hibernating-idle-actors) with a number, the runtime calls `BackingModule:start_link(Config, Options)` instead of `start_link/1`. `Options` is a `gen_server` start option list, `[{hibernate_after, Milliseconds}]`:

```erlang
start_link(Config) ->
    start_link(Config, []).

start_link(Config, Options) ->
    gen_server:start_link(?MODULE, Config, Options).
```

Without a `start_link/2`, starting such a class raises an `unsupported_operation` error that names the backing module and the class the option comes from, and the compiler warns when it knows the backing module. Either export `start_link/2`, or turn hibernation off in the class with `class hibernateAfter -> Timeout => #infinity`. Every other class is started with `start_link/1`.

The runtime recognises `start_link/2` by its name and arity only. If your backing module already has a `start_link/2` that takes something else, it is called with the wrong arguments. With `start_link(Name, Config)`, for example, the start fails with an error that does not mention `hibernateAfter`. A function that accepts any second argument can instead start an actor that never hibernates and holds the option list in place of the value it expected, with no error. Rename that function, or set `#infinity` in the class.

**A reload can add the option.** Running actors are not affected, but the next start is, a restart by a supervisor included: if the backing module has no `start_link/2`, each restart fails with the same error. The supervisor logs it and gives up once it reaches its restart limit. Before you add `hibernateAfter` to a class that has `native:` subclasses, export `start_link/2` from their backing modules.

**Use `{ok, Result}` reply wrapping.** Replies must be `{ok, Value}` or `{error, Reason}`. The `DirectValue` fallback exists for legacy modules but new native actors must use wrapped replies to avoid ambiguity with error tuples.

**No `state:` declarations.** Native actors cannot declare `state:` fields — all instance state lives in the gen_server. A class has no state of its own either (ADR 0153): keep a singleton reference in a named Actor, not in the class.

<!-- btskip: does not run as written: Native actor 'Broken' cannot declare state fields — state is owned by  -->
```beamtalk
// This is a compile error:
Actor subclass: Broken native: some_module
  state: count = 0   // => error: native actor cannot declare state fields
```

**Type annotations are recommended.** Since `self delegate` method bodies are opaque, the type annotation is the only type information available to the compiler and LSP:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
query: sql :: String -> List => self delegate
```

The compiler emits a warning if a `self delegate` method has no return type annotation.

**Secrets are declared in the backing module.** `class secretState` and `class secretSelectors` have no effect on a native actor. Export `'__beamtalk_secrets'/0`, answering `{Slots, Selectors}`, and a `format_status/1` that uses it:

```erlang
-export([format_status/1, '__beamtalk_secrets'/0]).

'__beamtalk_secrets'() -> {[password], ['login:']}.

format_status(Status) ->
    beamtalk_actor_redaction:format_status(?MODULE, Status).
```

`Slots` are keys of the state map. They are also the keys of the `spawnWith:` Config whose values the runtime redacts in a supervisor's reports about the child and in the reason of a failed start.

The Inspector and the `inspect` op of the REPL, MCP and workspace redact the same keys in the live state, in every map in it (so also in the data of a `gen_statem`). A state kept in a record has no keys to find, so its fields are shown: keep a secret in a map.

**A send after the end can have an answer.** Once the process of an actor has ended, every sync send to it raises `actor_dead`. A native actor with a message that ends it, such as `Subprocess close`, can say otherwise. Export `'__beamtalk_after_end'/1` from the backing module. It gets the selector and answers `{ok, Value}`, `{error, #beamtalk_error{}}`, or `none` for `actor_dead`:

```erlang
-export(['__beamtalk_after_end'/1]).

'__beamtalk_after_end'(close) -> {ok, nil};
'__beamtalk_after_end'(_Selector) -> none.

handle_call({close, []}, _From, State) ->
    {stop, normal, {ok, nil}, State}.
```

It runs in the sender, and only when a call has failed. The sender doesn't know why the process is gone, so the answer has to be right after `stop`, `kill` and an earlier crash too. An actor that crashes while it handles the call always raises.

### Sync and Async Dispatch

The call site determines the dispatch mode — no annotation needed in the `.bt` file:

- `pool query: sql` -- sync via `gen_server:call` (`handle_call/3`)
- `pool query: sql!` -- async cast via `gen_server:cast` (`handle_cast/2`)

Backing gen_servers that support fire-and-forget should implement both `handle_call` and `handle_cast` clauses for the relevant selectors.

### gen_statem Support

`native:` also works with `gen_statem` backing modules. Both `gen_server` and `gen_statem` expose the same `gen:call/4` API internally. Synchronous calls arrive as `{call, From}` events in state callbacks:

```erlang
%% gen_statem handle_event_function mode
%% Strip propagated context (ADR 0069 Phase 2b)
handle_event({call, From}, {Selector, Args, PropCtx}, State, Data) when is_map(PropCtx) ->
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    handle_event({call, From}, {Selector, Args}, State, Data);
handle_event({call, From}, {'readLine', []}, _State, Data) ->
    {keep_state, Data, [{reply, From, {ok, read_line(Data)}}]}.
```

## Calling Beamtalk from native code

Native code sometimes has to call back into Beamtalk: an Erlang library takes a callback module, and that module must use a Beamtalk class to do its work. `beamtalk_native_api` is the supported Erlang API for this direction (BT-4556). Every other runtime module, and calling a compiled `bt@...` module's `class_*` functions directly, is internal and may change without notice.

| Function | Does |
|---|---|
| `send(Receiver, Selector, Args)` | Send a message to any Beamtalk object (an instance, an actor or a class object) and return the result. Raises what the method raises. |
| `send(Receiver, Selector, Args, Timeout)` | The same, with a bound on the wait for another process (see below). |
| `class_named(Name)` | `{ok, Class}` for a loaded class, or `{error, #beamtalk_error{kind = class_not_found}}`. |
| `string_from_binary(Bin)` / `string_to_binary(Str)` | Convert between UTF-8 binaries and Beamtalk `String`s. |
| `result_from_tuple(Tuple)` / `result_to_tuple(Result)` | Convert between `{ok, V} \| {error, R}` and Beamtalk `Result`s. |

Selectors are atoms spelled as in Beamtalk (`size`, `'at:put:'`, `'request:url:options:'`), and `Args` has one element per keyword part.

Start the `beamtalk_runtime` application before your code loads or changes a class. A process that does so earlier owns the runtime's class tables, and they are lost when it ends, even if the runtime has started since.

### Example: an adapter handed a class object

Pass the class from Beamtalk rather than looking it up by name. The Beamtalk side then decides exactly which class the native code uses, and a test can hand in a stub:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
Object subclass: OAuthClient

  /// Configure the Erlang OIDC library to make its HTTP requests through `HTTPClient`.
  class configure -> Object =>
    (Erlang oauth_http_adapter) start: HTTPClient
```

The FFI passes the class object to Erlang unchanged. The adapter keeps it and sends to it:

```erlang
-module(oauth_http_adapter).
-export([start/1, request/4]).

start(HttpClient) ->
    persistent_term:put({?MODULE, http_client}, HttpClient),
    ok.

%% Called by the Erlang library for every HTTP request.
request(Method, Url, Headers, TimeoutMs) ->
    HttpClient = persistent_term:get({?MODULE, http_client}),
    Options = #{
        headers => [[beamtalk_native_api:string_from_binary(K),
                     beamtalk_native_api:string_from_binary(V)] || {K, V} <- Headers],
        timeout => TimeoutMs
    },
    Result = beamtalk_native_api:send(
        HttpClient,
        'request:url:options:',
        [Method, beamtalk_native_api:string_from_binary(Url), Options],
        TimeoutMs + 5000
    ),
    case beamtalk_native_api:result_to_tuple(Result) of
        {ok, Response} ->
            Status = beamtalk_native_api:send(Response, status, []),
            Body = beamtalk_native_api:string_to_binary(
                beamtalk_native_api:send(Response, body, [])
            ),
            {ok, {Status, Body}};
        {error, Reason} ->
            {error, Reason}
    end.
```

`class_named('HTTPClient')` works too, when nothing on the Beamtalk side can pass the class in.

### Where a class-side send runs

A class-side send from Erlang follows the same rule as one from Beamtalk (ADR 0142, [ADR 0167](ADR/0167-remove-the-per-class-process.md)). It runs **in the caller**, the native code's own process, constructors (`new`, `new:`, `startLink`, `startLink:`) included. There is no hop to another process and no timeout: a 30 s HTTP request takes 30 s.

The same holds the other way round. When a class method calls your Erlang function, `self()` is the process that sent the class method. An ETS table, a port, a link, a monitor or a timer that the function creates belongs to that process and ends with it. If it must live longer, create it in a process of your own, or call the function from an Actor's `initialize`.

`send/4` takes a `Timeout` (milliseconds or `infinity`). It bounds the wait for an actor's answer, for the start of an actor (`spawn` and its relatives), for a `TestCase` run and for a class that is still loading. It does not limit any other class method, or a send to a value. Running out of it raises a structured `timeout` error (`#beamtalk_error{kind = timeout}`). `send/3` uses the default of each wait.

### Values at the boundary

Most Beamtalk values are the Erlang terms you would expect: integers, floats, atoms (Symbols), `true`, `false`, `nil`, lists, maps and tuples cross unchanged. Two need the helpers:

- **`String`** is `{beamtalk_string, Binary}`. Wrap every text argument with `string_from_binary/1`, which rejects bytes that are not UTF-8, and unwrap text results with `string_to_binary/1`, which rejects a bare binary (a Beamtalk `Binary`, not a `String`). This applies at every depth: Strings nested in a map's values or a list's elements are tagged too. Nothing unwraps them for you in this direction. [Strings at the FFI boundary](#strings-at-the-ffi-boundary) describes the opposite direction, where Beamtalk calls Erlang. A native module named `beamtalk_*` gets no unwrapping there either, so its String arguments arrive tagged.
- **`Result`** is a tagged map. `result_to_tuple/1` answers `{ok, Value}` or `{error, Reason}`, where `Reason` is the Result's Exception object (`#{error := #beamtalk_error{}}` for a structured error). `result_from_tuple/1` builds one for Beamtalk; pass a `#beamtalk_error{}` as the error reason, so `unwrap` re-raises something meaningful.

Other Beamtalk objects (value-class instances, actors, class objects) are opaque: read them by sending messages (`send(Response, status, [])`), not by matching their representation.

## The `generate native` Stub Generator

Rather than writing the gen_server boilerplate by hand, use the `generate native` CLI command to generate a skeleton from the `.bt` file:

```bash
beamtalk generate native DatabasePool
```

This reads `database_pool.bt` in the current directory, or `src/database_pool.bt` (a file named `DatabasePool.bt` is also found; see the search order below), extracts the `native:` module name and all `self delegate` methods, and generates a skeleton Erlang file:

```erlang
%% Generated from DatabasePool.bt — fill in implementations

-module(my_db_pool).
-behaviour(gen_server).

-moduledoc "Backing gen_server for the DatabasePool native Actor.".

-export([start_link/1, start_link/2]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-doc "Start and link the DatabasePool gen_server.".
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(Config) ->
    start_link(Config, []).

-doc "Start with gen_server start options; used when DatabasePool sets hibernateAfter.".
-spec start_link(map(), [gen_server:start_opt()]) -> {ok, pid()} | {error, term()}.
start_link(Config, Options) ->
    gen_server:start_link(?MODULE, Config, Options).

-doc "Initialise the server state from Config.".
-spec init(map()) -> {ok, map()}.
init(_Config) ->
    %% TODO: initialise state from Config
    {ok, #{}}.

-doc "Handle synchronous calls delegated from DatabasePool.".
%% Strip propagated context (ADR 0069 Phase 2b) — required boilerplate
handle_call({Selector, Args, PropCtx}, From, State) when is_map(PropCtx) ->
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    handle_call({Selector, Args}, From, State);

%% --- Delegate methods from DatabasePool.bt ---

%% query: -> List
handle_call({'query:', [Sql]}, _From, State) ->
    %% TODO: implement query:
    {reply, {ok, todo}, State};
%% query:params: -> List
handle_call({'query:params:', [Sql, Params]}, _From, State) ->
    %% TODO: implement query:params:
    {reply, {ok, todo}, State};
%% transaction: -> Object
handle_call({'transaction:', [Block]}, _From, State) ->
    %% TODO: implement transaction:
    {reply, {ok, todo}, State};
%% close -> Nil
handle_call({'close', []}, _From, State) ->
    %% TODO: implement close
    {reply, {ok, todo}, State};

handle_call(_Request, _From, State) ->
    {reply, {error, not_implemented}, State}.

-doc "Handle asynchronous casts.".
handle_cast(_Msg, State) ->
    {noreply, State}.

-doc "Handle out-of-band messages.".
handle_info(_Info, State) ->
    {noreply, State}.

-doc "Clean up on server termination.".
terminate(_Reason, _State) ->
    ok.
```

The generated file is a starting point — fill in the `TODO` implementations, then move the file to `native/`. The generator produces `{ok, todo}` reply wrapping by default, matching the required `{ok, Result}` protocol.

The runtime sends every delegate call as `{Selector, Args, PropCtx}` (propagated context, ADR 0069 Phase 2b), so the generated skeleton starts with a clause that restores the context and re-dispatches to the `{Selector, Args}` clauses below it. Keep that clause first; without it every call reaches the `not_implemented` catch-all. The listing above is the generator's unedited output (the compiler's unused-variable warnings on the placeholder bodies go away once you use the arguments).

**File search order:** `./{snake}.bt`, `./{ClassName}.bt`, `src/{snake}.bt`, `src/{ClassName}.bt`, `lib/{snake}.bt`, `lib/{ClassName}.bt` (`{snake}` is the snake_case form of the class name).

**Error cases:**
- Class without `native:` declaration: error with guidance to add `native:` to the `subclass:` declaration
- Missing `.bt` file: error listing the searched paths
- Class with no `self delegate` methods: warning (generates a skeleton with only the catch-all clause)

## Hex Dependencies

Packages that need hex.pm libraries (e.g., `gun` for HTTP, `cowboy` for servers) declare them in `beamtalk.toml`:

```toml
[package]
name = "http"
version = "0.1.0"
description = "HTTP client and server for Beamtalk"

[dependencies]
# Beamtalk package dependencies (if any)

[native.dependencies]
# Hex dependencies for native Erlang code
gun = "~> 2.1"
cowboy = "~> 2.12"
```

### Version Constraint Syntax

Constraints follow hex.pm conventions:

| Constraint | Meaning |
|-----------|---------|
| `"~> 2.1"` | `>= 2.1.0 and < 3.0.0` |
| `"~> 2.1.0"` | `>= 2.1.0 and < 2.2.0` |
| `">= 1.0.0 and < 2.0.0"` | Explicit range |
| `"2.12.0"` | Exact version |

### Git Sources

A native dependency can come from a git repository instead of hex.pm — for example, to build against a fork branch before a fix is released:

```toml
[native.dependencies]
oidcc = { git = "https://github.com/jamesc/oidcc", branch = "rfc7009-revocation" }
jose = "~> 1.11"
```

Give exactly one of `branch`, `tag` or `rev` (a commit SHA), the same keys a git entry in `[dependencies]` takes. The generated `rebar.config` gets `{oidcc, {git, Url, {branch, B}}}` (or `{tag, T}` / `{ref, Sha}`). The first build records the resolved commit SHA in `beamtalk.lock`, and later builds use that commit until `beamtalk deps update` clears the native locks — a branch that moves on is not followed until then. Changing the URL or the `branch`/`tag`/`rev` in `beamtalk.toml` re-resolves on the next build.

### rebar3 Overrides

Some Erlang dependencies need their compile options replaced to build — for example, `jose` sets `warnings_as_errors`, which fails on OTP 27+. `[native.overrides]` maps to rebar3's `{overrides, [{override, Dep, Opts}]}`:

```toml
[native.overrides]
jose = { erl_opts = [] }
```

Only `erl_opts` is supported, as a list of plain atom names (`["debug_info", "nowarn_export_all"]`). An override replaces the dependency's own `erl_opts`. The target can be a direct or transitive native dependency.

### How the Build Works

`beamtalk build` handles native Erlang compilation automatically using one of two paths, selected by whether `[native.dependencies]` is present:

**Without native dependencies** — `.erl` files in `native/` are compiled with `erlc`. This needs no external tooling.

**With native dependencies** — a `rebar.config` is generated from `beamtalk.toml`, and rebar3 fetches and compiles the dependencies (`get-deps`, then `compile`). `native/*.erl` is then compiled with `erlc` against them. Beamtalk bundles a pinned copy of rebar3, so no separate installation is needed.

The compilation order is always:
1. Hex dependencies (if any)
2. Native Erlang files in `native/`
3. Beamtalk `.bt` files in `src/`

This ensures that native modules are available when `.bt` files reference them via FFI or `native:`.

### Packages Without Native Erlang

A package can declare `[native.dependencies]` without a `native/` directory — for example, to call a hex package directly via `(Erlang module)` FFI without any hand-written Erlang glue:

```toml
[native.dependencies]
jiffy = "~> 1.1"
```

```beamtalk
Object subclass: FastJson
  class parse: str => (Erlang jiffy) decode: str
  class stringify: obj => (Erlang jiffy) encode: obj
```

### Dependency Resolution

All native dependencies across the entire Beamtalk dependency graph are resolved together. `beamtalk build` collects `[native.dependencies]` from every transitive package and passes them to a single rebar3 invocation. Resolved versions — including transitive dependencies — are pinned in `beamtalk.lock` for reproducible builds, also on a fresh clone. Changing a dependency's constraint (so the locked version no longer satisfies it) or git source in `beamtalk.toml` re-resolves that dependency on the next build; other direct dependencies stay pinned, while transitive ones re-resolve. `beamtalk deps update` re-resolves everything, and `beamtalk deps update <name>` re-resolves one native package.

This top-level resolution is required by BEAM's flat module namespace — only one version of any module can be loaded at a time. Each native dependency name goes into `rebar.config` once: the root package's declaration wins, then the first dependency that declares it. If another package declares the same name differently (a different hex constraint, or git in one package and hex in another), `beamtalk build` keeps the first declaration and prints a warning naming both packages. `[native.overrides]` aggregate the same way, so a library's overrides also apply when an application depends on it.

## Compilation and Build Integration

### Build Pipeline

```text
beamtalk build
  |
  +-- Phase 1: Native Erlang
  |     Path A (no native deps): erlc for each native/*.erl
  |     Path B (with native deps): rebar3 get-deps + compile (deps), then erlc for native/*.erl
  |
  +-- Phase 2: Beamtalk .bt files
        Compile .bt -> .core -> .beam
        Code path includes Phase 1 output
```

### Testing Native Code

Native Erlang tests live in `native/test/` and follow standard Erlang conventions:

```text
beamtalk test
  -> BUnit  (test/*.bt)
  -> EUnit  (native/test/*_test.erl and *_tests.erl, compiled with erlc, run with eunit:test/2)
```

EUnit modules must be named `*_test.erl` or `*_tests.erl`. There is no Common Test support: a `*_SUITE.erl` in `native/test/` is compiled as a helper but never run. BUnit tests exercise the Beamtalk-facing API, while native tests cover the Erlang implementation directly.

### REPL Hot-Loading

Native Erlang modules participate in workspace hot-loading:

- **`:sync`** (`Workspace sync`) scans `native/` alongside `src/`, recompiling changed `.erl` files before `.bt` files
- **`ClassName reload`** demand-compiles the referenced native `.erl` file if it is newer than its `.beam`

Both paths use `compile:file/2` directly — no rebar3 invocation for interactive reloading.

### Runtime Dependencies

All native Erlang modules in a Beamtalk package have an implicit dependency on `beamtalk_runtime`. Runtime modules native code may use:

| Module | Purpose |
|--------|---------|
| `beamtalk_native_api` | The supported API: `send/3,4`, `class_named/1`, `string_from_binary/1` / `string_to_binary/1`, `result_from_tuple/1` / `result_to_tuple/1` (see [Calling Beamtalk from native code](#calling-beamtalk-from-native-code)) |
| `beamtalk_error` | Structured error creation (`#beamtalk_error{}`) |
| `beamtalk_actor` | `restore_propagated_ctx/1`, for the documented `handle_call/3` boilerplate |

Every other runtime module is internal (see above).

This dependency does not need to be declared in `beamtalk.toml` — the build tool ensures the runtime is on the code path.

The Erlang modules behind the standard library (`beamtalk_file`, `beamtalk_datetime`, `beamtalk_json`, and the other `beamtalk_*` modules in `runtime/apps/beamtalk_stdlib`) are internal, like the runtime modules. They are not public API and may change without notice. Each exports one function per entry point, named by the function the class's FFI call names (normally the first keyword with the colon stripped, per the naming rule above; a class may rename one to avoid a collision, as `Timer` does with `sendAfter/3` and `sendEvery/3`): `File exists:` calls `beamtalk_file:exists/1`, with no `'exists:'/1` twin. Call the standard-library classes from Beamtalk instead of reaching into these modules.

## Practical Example: Creating a Native-Backed Class

This walkthrough creates a key-value store backed by an ETS table. ETS tables require Erlang for lifecycle management, and the actor owns the table (ETS tables die with their owner process), so Actor supervision gives table durability for free.

### Step 1: Define the Beamtalk API

Create `src/key_value_store.bt`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

/// A persistent key-value store backed by an ETS table.
///
/// ## Examples
///
/// ```beamtalk
/// store := KeyValueStore create
/// store put: #name value: "Alice"
/// store get: #name            // => "Alice"
/// store keys                  // => #(#name)
/// store size                  // => 1
/// ```
Actor subclass: KeyValueStore native: kv_store

  class create => self spawn
  class create: name => self spawnWith: #{#name => name}

  get: key -> Object => self delegate
  put: key value: value -> Nil => self delegate
  delete: key -> Nil => self delegate
  keys -> List => self delegate
  size -> Integer => self delegate
```

### Step 2: Generate the Erlang Skeleton

```bash
beamtalk generate native KeyValueStore
```

This produces `kv_store.erl` with `handle_call/3` clauses for each delegate method. Move it to the `native/` directory:

```bash
mkdir -p native
mv kv_store.erl native/
```

### Step 3: Implement the Gen_Server

Edit `native/kv_store.erl`:

```erlang
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% @doc Backing gen_server for the KeyValueStore native Actor.
-module(kv_store).
-behaviour(gen_server).

-export([start_link/1, start_link/2]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

start_link(Config) ->
    start_link(Config, []).

start_link(Config, Options) ->
    gen_server:start_link(?MODULE, Config, Options).

init(Config) ->
    Name = maps:get(name, Config, undefined),
    Tid = case Name of
        undefined -> ets:new(?MODULE, [set, private]);
        _         -> ets:new(Name, [set, private, named_table])
    end,
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    {ok, #{tid => Tid}}.

%% Strip propagated context (ADR 0069 Phase 2b) — required boilerplate
handle_call({Selector, Args, PropCtx}, From, State) when is_map(PropCtx) ->
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    handle_call({Selector, Args}, From, State);
handle_call({'get:', [Key]}, _From, #{tid := Tid} = State) ->
    Result = case ets:lookup(Tid, Key) of
        [{_, Value}] -> Value;
        []           -> nil
    end,
    {reply, {ok, Result}, State};
handle_call({'put:value:', [Key, Value]}, _From, #{tid := Tid} = State) ->
    true = ets:insert(Tid, {Key, Value}),
    {reply, {ok, nil}, State};
handle_call({'delete:', [Key]}, _From, #{tid := Tid} = State) ->
    true = ets:delete(Tid, Key),
    {reply, {ok, nil}, State};
handle_call({keys, []}, _From, #{tid := Tid} = State) ->
    Keys = [K || {K, _V} <- ets:tab2list(Tid)],
    {reply, {ok, Keys}, State};
handle_call({size, []}, _From, #{tid := Tid} = State) ->
    {reply, {ok, ets:info(Tid, size)}, State};
handle_call(_Request, _From, State) ->
    {reply, {error, not_implemented}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, #{tid := Tid}) ->
    ets:delete(Tid),
    ok.
```

### Step 4: Write Tests

Create `native/test/kv_store_tests.erl` for EUnit tests of the Erlang implementation:

```erlang
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(kv_store_tests).
-include_lib("eunit/include/eunit.hrl").

basic_test() ->
    {ok, Pid} = kv_store:start_link(#{}),
    {ok, nil} = gen_server:call(Pid, {'put:value:', [key, <<"hello">>]}),
    {ok, <<"hello">>} = gen_server:call(Pid, {'get:', [key]}),
    gen_server:stop(Pid).
```

Create `test/key_value_store_test.bt` for BUnit tests of the Beamtalk API:

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

TestCase subclass: KeyValueStoreTest

  testPutAndGet =>
    store := KeyValueStore create
    store put: #name value: "Alice"
    self assert: (store get: #name) equals: "Alice"

  testSize =>
    store := KeyValueStore create
    self assert: (store size) equals: 0
    store put: #a value: 1
    self assert: (store size) equals: 1
```

### Step 5: Build and Run

```bash
beamtalk build
beamtalk test
```

## Quick Reference

### When to Use Each Mechanism

| Need | Use |
|------|-----|
| Call a stateless Erlang function | `(Erlang module)` FFI in method body |
| Stateless `Object` delegating wholesale to one module | `Object subclass: … native: module` + `self delegate` |
| Wrap a few utility functions as class methods | `Object subclass:` with inline FFI calls |
| Actor with OTP gen_server control | `Actor subclass: … native: module` + `self delegate` |
| Actor with Beamtalk-only logic | Standard `Actor subclass:` (no `native:`) |
| Hex.pm or git Erlang dependency | `[native.dependencies]` in `beamtalk.toml` |
| Port, NIF, or raw process | Per-method `(Erlang module)` FFI |
| Native Erlang code calling a Beamtalk object | `beamtalk_native_api:send/3,4` (see [Calling Beamtalk from native code](#calling-beamtalk-from-native-code)) |

### `self delegate` vs FFI in Native Actors

Every instance method of a `native:` actor must be `self delegate` (the compiler rejects anything else: "Instance method 'cachedValue' of native actor 'MyActor' must be 'self delegate'"). Direct FFI calls that bypass the gen_server go in **class methods**:

```beamtalk
Actor subclass: MyActor native: my_backing_module

  // Delegates through gen_server — lifecycle-aware, timeout-aware
  getData -> Object => self delegate

  // Direct FFI call — bypasses the gen_server for concurrent reads
  class cachedValue: key -> Object =>
    (Erlang my_backing_module) directLookup: key
```

Use `self delegate` for operations that modify state or need gen_server guarantees. Use a class-method FFI call for read-only operations that can safely bypass the gen_server mailbox (e.g., concurrent ETS reads).

### Related Documentation

- [Erlang FFI](guide-erlang.md#calls) -- FFI syntax reference
- [ADR 0055](ADR/0055-erlang-backed-class-authoring-protocol.md) -- Erlang-backed class authoring protocol
- [ADR 0056](ADR/0056-native-erlang-backed-actors.md) -- Native actors design decisions
- [ADR 0072](ADR/0072-user-erlang-sources-in-packages.md) -- User Erlang sources in packages
- [ADR 0101](ADR/0101-unified-erlang-interop-native-objects.md) -- Unified interop: `native:` for stateless Objects, wrap-by-default FFI
