# Calling Erlang

Part of the [language guide](beamtalk-language-features.md): the FFI, its type stubs and collection element types.

**On this page:** [Erlang FFI](#erlang-ffi) · [Type Specs for Native Modules](#type-specs-for-native-modules) · [FFI Collection Element Types](#ffi-collection-element-types) · [FFI Type Stub Files (ADR 0075 Phase 2)](#ffi-type-stub-files-adr-0075-phase-2)

## Erlang FFI

Beamtalk provides direct access to all Erlang modules via the `Erlang` gateway object (ADR 0028). Send a unary message with the module name to get a proxy, then send messages as normal:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `current node atom` vs `btdocs_8175@localhost`) -->
```beamtalk
// Call any Erlang module function
Erlang lists reverse: #(3, 2, 1)      // => #(1, 2, 3)
Erlang erlang node                     // => current node atom
Erlang maps merge: #{#a => 1} with: #{#b => 2}

// Store a module proxy for repeated use
proxy := Erlang crypto
proxy strong_rand_bytes: 16            // => random binary
```

The `(Erlang module)` pattern is used throughout the stdlib to wrap Erlang functions as Beamtalk class methods:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
// How File.readAll: is implemented — a thin wrapper.
// The `{ok, _} | {error, _}` tuples beamtalk_file returns become a Result
// at the FFI boundary (see "Result conversion" below), so the return type
// is Result(String, Error), not a bare String.
Object subclass: File
  class readAll: path :: String -> Result(String, Error) =>
    (Erlang beamtalk_file) readAll: path
```

> A class that delegates *wholesale* to one Erlang module can declare the module on `subclass:` and replace each body with `=> self delegate` instead of hand-writing the FFI call — see [`native:` for stateless Objects](beamtalk-native-erlang.md#native-stateless-objects--native-for-object). `Stream` (`native: beamtalk_stream`) is the worked example.

**Keyword mapping:** The Erlang function name is taken from the **first keyword** (with its colon removed); the remaining keyword *values* follow as positional arguments. `Erlang maps merge: a with: b` calls `maps:merge(A, B)` (not `maps:merge_with` — only the first keyword names the function). Unary selectors map directly: `Erlang erlang node` calls `erlang:node()`.

**Result conversion (ADR 0076):** Erlang functions that return `{ok, Value}` or `{error, Reason}` tuples are automatically converted to `Result` objects at the FFI boundary. This means FFI calls use the same error-handling idiom as native Beamtalk code:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Result ok: "Hello, world!\n"` vs `Result error: enoent`) -->
```beamtalk
// FFI calls returning ok/error tuples become Result objects
result := Erlang file read_file: "/tmp/hello.txt"
result              // => Result ok: "Hello, world!\n"
result value        // => "Hello, world!\n"

// Use Result combinators directly on FFI returns
result map: [:content | content size]
// => Result ok: 14

// Error path
result := Erlang file read_file: "/nonexistent"
result              // => Result error: enoent
result isError      // => true

// Chain FFI calls with andThen:
(Erlang file read_file: "/tmp/config.json")
  andThen: [:content | Erlang json decode: content]
  |> mapError: [:e | "Config load failed: " ++ e message]

// Bare ok atoms (e.g. file:write_file/2) become Result ok: nil
Erlang file write_file: "/tmp/out.txt" with: "data"
// => Result ok: nil
```

**Conversion rules:**
- `{ok, Value}` becomes `Result ok: Value`
- `{error, Reason}` becomes a `Result error:` holding an Exception that wraps `Reason` (read the raw term back with `error reason`, see "The raw error term" below)
- Bare `ok` atom becomes `Result ok: nil`
- Bare `error` atom becomes a `Result error:` holding an Exception whose `reason` is `nil`
- Tuples with 3+ elements, non-ok/error tuples, and non-tuple values pass through unchanged

**Inferred type of an FFI Result (BT-4023):** because the boundary always wraps the error reason, the spec reader types the error side as an Exception, never as the spec's reason type. `{ok, T} | {error, R}` and `ok | {error, R}` infer `Result(T, Exception)` and `Result(Nil, Exception)` whatever `R` is (an atom, a `posix()` enumeration, `term()`). The one refinement is a `#beamtalk_error{}` reason, which always wraps to an `Error` subclass and so infers `Result(T, Error)`. The rule lives in one place, `beamtalk_spec_reader:format_result_type/2`.

**Lone `ok`/`error` return specs (ADR 0121, type inference):** A non-union Erlang return spec of `-> ok.` or `-> error.` — including annotated forms like `-> Result :: ok.` — is now recognized as `Result(Nil, Exception)` or `Result(Dynamic, Exception)` respectively, matching the runtime coercion that `coerce_result/1` already applies. Previously these lone atoms fell through to `Symbol` in the type inference, creating a static/dynamic type mismatch.

**Opting out of Result conversion (BT-3836):** Result conversion is unconditional for FFI returns, which is wrong for a Beamtalk-owned module whose functions return *user data* (`Ets` hands back whatever value was stored, so a stored `#ok` must stay `#ok`). Such a module exports `beamtalk_ffi_raw_results/0` returning `true`, and `beamtalk_erlang_proxy` then passes its results through unchanged. Only opt out when none of the module's functions signal success or failure with `ok` / `{ok, _}` / `{error, _}` returns, since the opt-out removes the conversion for those too. Give the marker the spec `-> true`: the compiler reads it and calls the module without the proxy (BT-7108). The opt-out does not change inferred types: the spec reader (ADR 0121) still infers `Result` for an `-> ok` or `ok | error` spec, so an opted-out module must not give its exported functions such return specs, or the inferred type and the runtime value will disagree.

**Atom-enum precedence (type inference):** When the spec reader maps a pure-atom union type containing atoms beyond `ok`/`error`, it infers a singleton union rather than applying ADR-0076 Result recognition. Unions whose atoms are a subset of `{ok, error}` and lone `ok`/`error` atoms infer as `Result`. For example, a spec of `text | json | xml` infers `#text | #json | #xml`, while `ok | error` or a bare `ok` infers `Result`.

> **⚠️ Type/runtime mismatch for enums containing `ok`/`error`.** Type inference and runtime coercion use different rules. A spec like `ok | error | pending` infers the singleton union `#ok | #error | #pending` at the type level, but runtime `ok`/`error` coercion (`coerce_result/1`) is unconditional and spec-unaware: at runtime a bare `ok` still arrives as `Result ok: nil` and a bare `error` as `Result error: nil`. So code that matches the inferred `#ok`/`#error` singletons passes the type checker but **never matches at runtime** for those branches. When a spec uses `ok` or `error` as semantic enum members, handle those call-site branches as `Result`, not as the inferred singleton (only the non-`ok`/`error` members — here `#pending` — arrive as singletons).

**`undefined` stays `#undefined`:** Erlang `undefined` in an FFI return type spec maps to the singleton `#undefined` (a `Symbol`), not `Nil`. The FFI boundary does not coerce `undefined` → `nil` — callsites that want nil semantics must convert explicitly.

**Scope:** Conversion applies only to FFI calls via `Erlang module method: args`. Messages received from Erlang processes via `receive` or actor mailboxes remain raw Tuples. Use `Result fromTuple:` to explicitly convert those:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Converting a Tuple received from a message
tuple := receiveMessage  // raw {ok, data} Tuple from Erlang process
result := Result fromTuple: tuple
result value  // => data
```

**Migration from Tuple-based FFI code:**

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Before (Tuple-based, pre-ADR-0076 — FFI returned raw Tuples):
result := Erlang file read_file: path
result isOk ifTrue: [result unwrap] ifFalse: ["error"]  // Tuple methods

// After (Result-based):
result := Erlang file read_file: path
result ifOk: [:content | content] ifError: [:e | "error"]
// Or simply:
result value  // => ERROR: on  // error
```

**Error handling — wrap by default (ADR 0101):** every FFI call is *safe by default*. The boundary treats the two channels a BEAM function can use independently, and they are mutually exclusive per call (a function either returns or raises):

| Outcome of the call | Channel | Beamtalk result | Handle with |
|---------------------|---------|-----------------|-------------|
| *returns* `{ok, V}` / `{error, R}` | return value | a `Result(V, R)` **value** | `isOk` / `value` / `andThen:` |
| *raises* `error:Reason` (`badarg`, `{badkey,_}`, `function_clause`, …) | exception | a **raised** `#beamtalk_error{}` | `on:do:` / `ensure:`, or bubbles to the REPL |
| *raises* `exit:Reason` | exception | **propagates** unwrapped (an enclosing `on:do:` catches it as `erlang_exit`) | supervision / let-it-crash |
| *raises* `throw:Term` | exception | **passes through** unchanged | `^` / Beamtalk exceptions |

The guarantee: **a user never sees a raw Erlang error tuple.** A `badarg` becomes a structured `#beamtalk_error{}` (kind `type_error`) with a hint, not a bare `{badarg, [...]}` — most visible at the REPL, where the abstraction is most exposed. `exit:`/`throw:` are deliberately *not* wrapped, so `(Erlang erlang) exit: #killed` still terminates the process with reason `killed`.

**Same function, both channels.** Because the channels are orthogonal, one function can use both: `File readAll:` *returns* a `Result error:` for the modeled missing-file case, but *raises* a `#beamtalk_error{}` if called with a non-String path. The rule is **`Result` for expected/recoverable outcomes the API models, exceptions for misuse/faults.** Wrapping changes no return type — a raised `#beamtalk_error{}` is invisible to the type system, so `Result` stays the only type-visible error channel.

A raised FFI `error:` is catchable as `Error`: `TypeError` for `badarg`, `RuntimeError` otherwise. Raised `exit:` and `throw:` are catchable as `ExitError` and `ThrowError` (both subclasses of `BEAMError`). The handler block parameter is typed from the exception class argument, so `e` in `on: TypeError do: [:e | ...]` is inferred as `TypeError` (not `Dynamic`):

```beamtalk
[Erlang erlang error: #badarg] on: TypeError do: [:e | e message]
// => "Type error in 'error' on ErlangModule"
// e is typed as TypeError — `e message` type-checks without warnings
```

**The raw error term (`Exception>>reason`, BT-3954).** `message` is a rendered string. To match on the underlying Erlang term, ask for `reason`. It returns the `R` of an FFI `{error, R}` (the exception that `Result error:` wraps) or the reason of a raw `error:`/`exit:`/`throw:` caught via `on:do:`, as an atom or tuple. FFI values pass through the usual boundary coercions first, so a charlist reason arrives as a `String`. When no underlying term was recorded, as for `Error signal:` and `self error:`, `reason` returns `nil`. Stdlib natives follow the same rule (BT-3970, BT-4236): a failure that comes from Erlang/OTP keeps its term after it is classified into a `kind`, so `(File readAll: "missing.txt") error` is a `#file_not_found` whose `reason` is `#enoent`, a failed `Json parse:` keeps the parser's term (e.g. `#unexpected_end`), and an invalid `Regex from:` pattern keeps `re:compile`'s `{ErrCharlist, Position}`, the same term `Erlang re compile:` answers (element 1 is OTP's charlist, a `List`, not a `String`). The one non-OTP case is `Result unwrap` on a plain error value, whose `reason` is that value. Only a `Result error:` produced at the FFI boundary holds an Exception. A `Result error: #sym` built in Beamtalk holds the value itself, so read it with `error`, not `error reason`:

```beamtalk
(Erlang string to_integer: "abc") ifError: [:e | e reason]
// => #no_integer
[Erlang erlang error: #econnreset] on: Exception do: [:e | e reason]
// => #econnreset
[#(1, "x") sum] on: TypeError do: [:e | e reason]
// => #badarith  // classified as type_error, original term still available
[Error signal: "boom"] on: Error do: [:e | e reason]
// => nil
(File readAll: "missing.txt") error reason
// => #enoent  // classified as file_not_found, posix term still available
```

**Carrying a reason: `signal:reason:` (BT-4159).** Beamtalk exceptions have no instance fields, so to attach machine-readable data when signalling, use the class-side `signal: message reason: term`. The term can be any value; `reason` answers it in `on:do:` (type `Object | Nil`, so narrow with `isKindOf:` or match), it survives propagation across processes, and uncaught reports print it as a `Reason:` line. There is no separate `error:reason:`; `Error signal: msg reason: term` is the equivalent.

```beamtalk
[Error signal: "closed" reason: #econnreset] on: Error do: [:e | e reason]
// => #econnreset
```

**Structured details (`Exception>>details`, BT-4174).** Natives that know more than the message says record it as structured details: `details` answers a `Dictionary` keyed by Symbol (empty when nothing was recorded), so read the value with `at:` instead of parsing the English `message`. For example, `Binary asString` on invalid UTF-8 answers `Result error:` holding a `parse_error` whose `#offset` is the byte offset of the first invalid sequence. A nested Beamtalk error stored in the details answers as an Exception and an absent (Erlang `undefined`) value as `nil`. Other values are the recorded terms as-is, without the FFI boundary coercions `reason` gets. Natives record text details (a File error's `#path`, `rename:to:`'s `#from`/`#to`) as `String`s, so `(File readAll: "missing.txt") error details at: #path` equals `"missing.txt"` (BT-4229).

```beamtalk
(Binary fromBytes: #(104, 101, 255)) asString error details at: #offset
// => 2
[Error signal: "boom"] on: Error do: [:e | e details]
// => #{}
```

**Re-raising unchanged: `pass` vs `signal` (BT-4057).** `e signal` on a caught exception raises a fresh `error` with a new stacktrace, so a caught `ExitError` or `ThrowError` comes back out as an error. `e pass` re-raises with the original Erlang class (`error`, `exit` or `throw`), reason and call sites, so an outer handler (or the process) sees the original failure: `exit: #normal` still ends the process normally. It re-raises the stacktrace captured when the exception was caught, with each frame's argument values reduced to its arity, as `e stackTrace` shows them. On an exception that was never caught (`Exception new pass`), `pass` behaves like `signal`.

**Where a class-side signal raises (BT-4115, BT-4270).** `Error signal: m`, `MyError signal`, `Error signal: m reason: r` and `Exception signalKind:class:selector:hint:` sent to a class *literal* raise in the calling process: when the compiler sees that the class method resolves to one of `Exception`'s class-side signal primitives, which need nothing from the class but its name, the call site raises through the primitive directly, without a class send. The exception is the same as a dynamic send (`cls signal: m`) raises. The shortcut is checked at run time, with the same static call key as other static class sends ([ADR 0142](ADR/0142-class-process-owns-only-class-state.md) §2, BT-4316): it is taken only while the send still resolves to `Exception`'s compiled primitive. A `class signal:` override (in a subclass, or added later by hot reload) or a runtime class-method fun that replaces it takes the ordinary class send instead, so the override runs, also from call sites compiled before it. An override on an *ancestor* of the receiving class counts as that ancestor's method, so it takes the ordinary class send too, and runs with the receiving class as `self` (BT-4307). `e stackTrace` builds its `StackFrame` objects each time it is read, not when the exception is caught, so class names are resolved at read time.

<!-- btskip: does not run as written: shutdown -->
```beamtalk
[(Erlang erlang) exit: #shutdown] on: Exception do: [:e | e pass]  // exits with #shutdown
```

In an actor's `!` cast, `handleInfo:` or `continueWith:` step, an `exit` with reason `#normal` or `#shutdown` stops the actor with that raw reason (so `onExit:` receives `#normal`, not an `{Exception, Stacktrace}` tuple); every other failure crashes with `{Exception, Stacktrace}` as described in ADR 0134. `{shutdown, Term}` is deliberately excluded and still crashes the actor. Known limitation: hand-written Erlang (runtime-path) actors still normalise every failure to an error.

For an FFI Result `r`, `r error` is an Exception (the type checker infers `Result(T, Exception)`, see "Inferred type of an FFI Result" above) and `r error reason` is the raw Erlang term. Comparing the Exception itself to a Symbol, as in `r error =:= #closed`, is always false, so the compiler warns: ``comparing an Exception to a Symbol with `=:=` is always false; use `r error reason` ``, with the hint ``did you mean `r error reason =:= #closed`?``. The warning covers `=:=`, `==`, `=/=` and `/=` (the negated forms are always true) in either operand order, for any `Exception`-typed expression compared with a Symbol literal. For an `Error`-typed value the hint also suggests `kind`, since a structured Beamtalk error usually records no raw `reason`. Silence a deliberate comparison with `@expect type`.

A `native:` method's wrapped error carries the Beamtalk `Class`/selector (e.g. `Type error in 'take:' on Stream`), whereas inline `(Erlang …)` FFI carries the Erlang-facing `ErlangModule` context (e.g. `Type error in 'atom_to_list' on ErlangModule`) — a documented limitation, since the proxy knows the MFA but not the calling class.

## Type Specs for Native Modules

When writing native Erlang modules that implement Beamtalk class methods, prefer the exported Dialyzer-facing types for `Result` and wrapped error values instead of bare `map()`. These types are primarily useful for Erlang `-spec` annotations and Dialyzer; Beamtalk's spec importer may resolve them to `Dictionary` in generated Beamtalk signatures rather than `Result(...)` / `Exception`.

| Type | Description |
|------|-------------|
| `beamtalk_result:t()` | Any Result (unparameterized) |
| `beamtalk_result:t(OkType, ErrType)` | Result with known ok/error types |
| `beamtalk_error:t()` | Exception tagged map (the wrapped error visible to Beamtalk) |

**Example specs:**

```erlang
-module(beamtalk_mylib).
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Unparameterized — any Result
-spec 'readConfig:'(binary()) -> beamtalk_result:t().
'readConfig:'(Path) ->
    case file:read_file(Path) of
        {ok, Bin} ->
            beamtalk_result:from_tagged_tuple({ok, Bin});
        {error, Reason} ->
            Err0 = beamtalk_error:new(io_error, 'MyLib', 'readConfig:'),
            Err1 = beamtalk_error:with_details(Err0, #{path => Path, reason => Reason}),
            beamtalk_result:from_tagged_tuple({error, Err1})
    end.

%% Parameterized — precise ok/error types for Dialyzer
-spec 'parse:'(binary()) -> beamtalk_result:t(map(), beamtalk_error:t()).
'parse:'(Data) -> ...
```

These types are defined in:
- `runtime/apps/beamtalk_stdlib/src/beamtalk_result.erl` — `t/0` and `t/2`
- `runtime/apps/beamtalk_runtime/src/beamtalk_error.erl` — `t/0` and `error/0`

## FFI Collection Element Types

The spec importer carries **collection element types** from Erlang `-spec`
attributes (ADR 0075 amendment), so iterating an FFI-typed list binds block
parameters to the element type instead of `Dynamic`:

| Erlang spec | Imported Beamtalk type |
|-------------|------------------------|
| `[integer()]` | `List(Integer)` |
| `[{atom(), pos_integer(), atom()}]` | `List(Tuple(Symbol, Integer, Symbol))` |
| `{atom(), binary()}` | `Tuple(Symbol, Binary)` |
| `[term()]` / `tuple()` | `List` / `Tuple` (uninformative elements collapse to the bare type) |

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// allSendsIn/1 is specced [{atom(), pos_integer(), atom()}]:
sends := (Erlang beamtalk_method_source_scan) allSendsIn: source
sends do: [:s |
  // s is Tuple(Symbol, Integer, Symbol) — no annotation needed
  selector := s at: 1   // inferred Symbol
  arity := s at: 2       // inferred Integer
]
```

**Literal-index tuple access:** Sending `at:` with a *literal* integer index to
a value of a known `Tuple(T1, …, Tn)` type infers the element type at that
1-based index:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
pair := someTupleTyped     // Tuple(Symbol, Integer)
pair at: 1                  // inferred Symbol
pair at: 2                  // inferred Integer
```

A non-literal index (`pair at: i`) or an out-of-range literal falls back to
`Dynamic` — no false-positive warning. An untyped `tuple()` spec (unknown
arity) stays bare `Tuple`, so `at:` on it remains `Dynamic` as before.

## FFI Type Stub Files (ADR 0075 Phase 2)

When the auto-extracted Erlang `-spec` types are missing or imprecise for a module, you can provide hand-written type stubs in a project's `stubs/` directory. Each `.bt` file there uses `declare native:` to declare type signatures for Erlang module functions:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
/// Type declarations for Erlang module `lists`.
declare native: lists
  reverse: list :: List(T) -> List(T)
  seq: from :: Integer to: to :: Integer -> List(Integer)
  member: elem :: T in: list :: List(T) -> Boolean
```

Stub signatures use the same syntax as Protocol method signatures — parameter names with optional `:: Type` annotations and an optional `-> ReturnType` — but never have a `=>` body. Unary functions use a bare name:

<!-- btskip: does not run as written: 'declare native:' is only valid in stubs/ directory -->
```beamtalk
declare native: erlang
  node -> Symbol
  self -> Pid
```

The types may name your protocols and type aliases, `Engine & Named` or `Conf` for `type Conf = #{#engine => Engine}`, and an argument is checked against them as in a send to a method.

`declare` is a contextual keyword — it remains a legal identifier everywhere else.

**Build integration:** `beamtalk build` and `beamtalk lint` automatically scan the project's `stubs/` directory (no `beamtalk.toml` config needed). Stub declarations merge into the FFI type registry at **function/arity granularity**: a stub for `lists:reverse/1` overrides only that entry; `lists:nth/2`, not declared in the stub, still uses the auto-extracted type from the `.beam` file.

**Version-drift detection:** A stub function/arity that doesn't exist in the corresponding `.beam` module's real exports produces a warning anchored to the stub file, so stubs stay in sync with the Erlang modules they describe.

**Restrictions:**
- `declare native:` is only valid in `stubs/` — using it in `src/` is a hard compile error.
- Stubs resolve in three layers: the project's own `stubs/`, the bundled stubs of its dependencies, then the distribution stubs.

**Generating stubs:** Use `beamtalk generate stubs` to bootstrap stub files from `.beam` abstract code:

```bash
beamtalk generate stubs lists maps string
# Output: stubs/lists.bt, stubs/maps.bt, stubs/string.bt
```
