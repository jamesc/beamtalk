## BEAM Interop

Beamtalk is a first-class BEAM citizen. You can call any Erlang module from
Beamtalk using the `Erlang` global object. Going the other way, Erlang (or
Elixir, or Gleam) code calls Beamtalk objects through one supported module,
`beamtalk_native_api`.

This chapter covers:

1. Calling Erlang functions via the Erlang proxy
2. Erlang type mapping (how BEAM values cross the boundary)
3. How Beamtalk values appear to Erlang callers
4. When to use Erlang interop vs pure Beamtalk

## 1. Calling Erlang functions

Pattern: `Erlang moduleName functionName: arg with: arg ...`

- `Erlang moduleName` — returns an `ErlangModule` proxy for that module
- `proxy msg` — calls `moduleName:msg()` or `moduleName:msg(arg)` etc.

Selector mapping:

```
No arguments (unary):   Erlang erlang node           → erlang:node()
One argument:           Erlang lists reverse: xs     → lists:reverse(xs)
Two arguments:          Erlang lists seq: 1 with: 5  → lists:seq(1, 5)
Two arguments:          Erlang math pow: 2 with: 3   → math:pow(2, 3)
```

```beamtalk
TestCase subclass: Ch16ErlangCalls

  testListsReverse =>
    result := Erlang lists reverse: #(3, 2, 1)
    self assert: result equals: #(1, 2, 3)

  testListsSeq =>
    result := Erlang lists seq: 1 with: 5
    self assert: result equals: #(1, 2, 3, 4, 5)

  testListsNth =>
    result := Erlang lists nth: 2 with: #(10, 20, 30)
    self assert: result equals: 20

  testMapsMerge =>
    result := Erlang maps merge: #{#a => 1} with: #{#b => 2}
    self assert: (result at: #a) equals: 1
    self assert: (result at: #b) equals: 2

  testErlangNode =>
    // erlang:node/0 — returns current node name as an atom:
    node := (Erlang erlang) node
    self assert: node notNil

  testCachedProxy =>
    // You can store a module proxy in a variable:
    lists := Erlang lists
    self assert: lists class equals: ErlangModule
    self assert: (lists reverse: #(1, 2, 3)) equals: #(3, 2, 1)
```

## 2. Erlang type mapping

Most Beamtalk values are plain BEAM terms and cross the boundary unchanged.

| Beamtalk value | Erlang representation |
|----------------|-----------------------|
| Integer        | integer               |
| Float          | float                 |
| Symbol         | atom                  |
| Boolean        | atom (true/false)     |
| Nil            | atom (nil)            |
| List `#(...)`  | list                  |
| Dictionary `#{}` | map                 |
| Tuple `{...}`  | tuple                 |
| String         | `{beamtalk_string, Binary}`; see below |
| Array `#[...]`, `Set`, `Result`, a `Value` instance | a tagged map |
| Actor          | a `#beamtalk_object{}` record holding its pid |

So when you call an Erlang function that expects a list, pass a Beamtalk List.
When it returns an Erlang atom, you get a Beamtalk Symbol.

A `String` is a tagged term, not a bare binary. When you call an Erlang
function, the boundary unwraps each **top-level** `String` argument to its
UTF-8 binary, so `Erlang string length: "héllo"` works as it would in Erlang.
A `String` nested inside a list, tuple or map argument stays tagged, and a
binary an Erlang function returns is a Beamtalk `Binary`, not a `String`.
See `docs/beamtalk-native-erlang.md` § Strings at the FFI boundary.

```beamtalk
TestCase subclass: Ch16TypeMapping

  testSymbolsAreAtoms =>
    // Symbols become atoms at the Erlang boundary:
    result := Erlang erlang is_atom: #hello
    self assert: result

  testStringsAreBinaries =>
    // Strings are UTF-8 binaries at the Erlang boundary:
    result := Erlang erlang is_binary: "hello"
    self assert: result

  testIntegersAreIntegers =>
    result := Erlang erlang is_integer: 42
    self assert: result

  testBooleansAreAtoms =>
    // true/false are atoms in Erlang:
    result := Erlang erlang is_atom: true
    self assert: result

  testListsAreLists =>
    // Beamtalk Lists become Erlang lists:
    result := Erlang erlang is_list: #(1, 2, 3)
    self assert: result

  testDictsAreMaps =>
    result := Erlang erlang is_map: #{#a => 1}
    self assert: result
```

## 3. Calling Beamtalk from Erlang

Erlang code calls Beamtalk through `beamtalk_native_api`. It is the only
supported entry point for this direction. A typical caller is a callback
module you hand to an Erlang library (an HTTP adapter, a telemetry handler)
that needs a Beamtalk class to do its work.

| Function | Does |
|---|---|
| `send(Receiver, Selector, Args)` | Send a message to any Beamtalk object (an instance, an actor or a class) and return the result |
| `send(Receiver, Selector, Args, Timeout)` | The same, with a bound on the wait for another process |
| `class_named(Name)` | `{ok, Class}` for a loaded class, or a `class_not_found` error |
| `string_from_binary/1`, `string_to_binary/1` | Convert between UTF-8 binaries and Beamtalk `String`s |
| `result_from_tuple/1`, `result_to_tuple/1` | Convert between `{ok, V} \| {error, R}` and Beamtalk `Result`s |

Selectors are atoms spelled as in Beamtalk (`increment`, `'at:put:'`), and
`Args` has one element per keyword part. For a `Counter` actor with an
`increment` method:

```erlang
{ok, Counter} = beamtalk_native_api:class_named('Counter'),
C = beamtalk_native_api:send(Counter, spawn, []),
1 = beamtalk_native_api:send(C, increment, []),
2 = beamtalk_native_api:send(C, increment, []).
```

A send raises what the Beamtalk method raises. Build `String` arguments with
`string_from_binary/1`, since a bare binary is a Beamtalk `Binary`.

Do not call a compiled module's functions (`bt@<package>@<class>`, its
`class_*` functions) or build Beamtalk values such as class objects by hand.
Their names and shapes are runtime internals and change between releases.
Where you can, pass the class in from the Beamtalk side instead of looking it
up by name: the Beamtalk code then decides which class the Erlang code uses,
and a test can hand in a stub. `docs/beamtalk-native-erlang.md` § Calling
Beamtalk from native code has a worked example.

## 4. Practical patterns

```beamtalk
TestCase subclass: Ch16PracticalPatterns

  testCallingStringModule =>
    // Erlang's string module for operations not yet in Beamtalk stdlib.
    // It returns a raw binary, which Beamtalk sees as a Binary, not a
    // String; `asString` validates it as UTF-8 and answers a Result:
    result := (Erlang string uppercase: "hello") asString unwrap
    self assert: result equals: "HELLO"

  testCallingMathModule =>
    // math:pow/2 — floating-point power:
    result := Erlang math pow: 2.0 with: 10.0
    self assert: result equals: 1024.0

  testCallingCryptoHash =>
    // crypto:hash/2 — SHA-256 (returns binary):
    hash := Erlang crypto hash: #sha256 with: "hello"
    self assert: hash class equals: Binary    // raw binary from Erlang → Binary

  testListsFlattening =>
    nested := #(#(1, 2), #(3, 4), #(5))
    flat := Erlang lists flatten: nested
    self assert: flat equals: #(1, 2, 3, 4, 5)

  testMapsToList =>
    // maps:to_list/1 — convert a map to a list of {K, V} tuples:
    d := #{#a => 1, #b => 2}
    pairs := Erlang maps to_list: d
    self assert: pairs size equals: 2
```

## 5. Error handling at the Erlang boundary

Erlang exceptions (error, exit, throw) are caught with `on:do:`. A call that
fails because the function does not exist raises `RuntimeError`; a call whose
arguments are the wrong type (a `badarg`, or no clause matching) raises
`TypeError`. Both are an `Error`, so `on: Error do:` catches either:

```beamtalk
TestCase subclass: Ch16ErrorHandling

  testErlangErrorCaught =>
    // Calling a non-existent function raises RuntimeError:
    result := [
      Erlang lists nonexistent_function: 42
    ] on: RuntimeError do: [:e | #caught]
    self assert: result equals: #caught

  testErlangWrongTypeCaught =>
    // No clause of lists:reverse/1 matches 42 (not a list): TypeError
    result := [
      Erlang lists reverse: 42    // 42 is not a list
    ] on: TypeError do: [:e | #caught]
    self assert: result equals: #caught

  testErlangBadargCaught =>
    // A BIF rejecting its argument (badarg) is also a TypeError:
    result := [
      Erlang erlang atom_to_list: 42    // 42 is not an atom
    ] on: TypeError do: [:e | #caught]
    self assert: result equals: #caught
```

## 6. When to use Erlang interop

**USE** Erlang interop for:

- Battle-tested OTP libraries (crypto, ssl, mnesia, etc.)
- Erlang standard library functions not yet wrapped in Beamtalk stdlib
- Low-level system calls (`erlang:system_info`, `erlang:process_info`, etc.)
- Hex packages written in Erlang

**AVOID** Erlang interop for:

- Things already in Beamtalk stdlib (Array, String, Dictionary methods)
- New code that should be written in Beamtalk style
- Core business logic — keep it in idiomatic Beamtalk

The Erlang boundary is zero-cost (no serialization), so performance is never
a reason to avoid it — but clarity is. Prefer Beamtalk APIs where they exist.

## Summary

Call Erlang:

```
Erlang lists reverse: #(3, 2, 1)
Erlang maps merge: d1 with: d2
proxy := Erlang moduleName   -- cached proxy
```

Most values cross the boundary unchanged. A top-level `String` argument is
unwrapped to a binary, and a returned binary is a `Binary`.

Call Beamtalk from Erlang with `beamtalk_native_api:send(Receiver, Selector,
Args)`, getting a class with `beamtalk_native_api:class_named/1`.

Erlang exceptions → Beamtalk `Error` subclasses (catchable with `on:do:`): `TypeError` for wrong-type arguments, `RuntimeError` for a missing function.

## Exercises

**1. Erlang list operations.** Use `Erlang lists reverse:` to reverse `#(5, 4, 3, 2, 1)`
and verify the result is `#(1, 2, 3, 4, 5)`.

<details>
<summary>Hint</summary>

```text
result := Erlang lists reverse: #(5, 4, 3, 2, 1)
// result => #(1, 2, 3, 4, 5)
```
</details>

**2. Maps merge.** Use `Erlang maps merge:with:` to combine
`#{#a => 1}` and `#{#b => 2, #c => 3}` into a single dictionary with all
three keys.

<details>
<summary>Hint</summary>

```text
merged := Erlang maps merge: #{#a => 1} with: #{#b => 2, #c => 3}
merged at: #a    // => 1
merged at: #b    // => 2
merged at: #c    // => 3
```
</details>

**3. Catching Erlang errors.** Call a non-existent Erlang function and catch
the error with `on:do:`. What exception class catches Erlang errors?

<details>
<summary>Hint</summary>

```text
result := [Erlang lists bogus_function: 42] on: RuntimeError do: [:e | #caught]
// result => #caught
```

A missing function raises `RuntimeError`; wrong-type arguments raise `TypeError`. Both are caught by `on: Error do:`.
</details>

Next: Chapter 17 — OTP Supervisors
