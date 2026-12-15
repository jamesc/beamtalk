<!-- btfixture: fixtures/ch15typed_point.bt -->
<!-- btfixture: fixtures/ch15typed_counter.bt -->

## Type Annotations

Beamtalk uses **gradual typing**: annotations are optional. Unannotated code
runs without type errors. Adding annotations lets the compiler check them and
drives tooling (IDE hints, docs), but never breaks existing code.

Syntax:

```
param :: Type          — annotate a method parameter
-> ReturnType          — annotate the return type
field: slot :: Type    — annotate a Value slot (or state: for Actor)
```

The `::` delimiter was chosen because `:` alone is ambiguous in Smalltalk
keyword syntax (it's the selector delimiter). Double-colon is borrowed from
Haskell where it means "has type".

> Note: The compiler type-checks annotations and reports a mismatch as a
> **warning**, never an error (chapter 27 covers the checker). Annotations
> have no effect at runtime.

## Method parameter annotations

Annotate a parameter by adding `:: Type` after the parameter name.
The return type goes after all parameters, as `-> Type` before `=>`.

These all run as normal, they're just self-documenting:

```beamtalk
// Unary with return type:
// getValue -> Integer => self.value

// Keyword with typed parameter:
// deposit: amount :: Integer => ...

// Keyword with typed parameter and return type:
// deposit: amount :: Integer -> Integer => ...

// Multiple parameters, all typed:
// transfer: amount :: Integer to: target :: BankAccount => ...

// Mixed: some typed, some untyped:
// inject: initial into: block :: Block => ...
```

## Data slot annotations

Annotate instance variable slots with the keyword for your class kind:

```beamtalk
// Value subclass — use field:
// field: x :: Integer = 0
// field: name :: String = ""

// Actor subclass — use state:
// state: balance :: Integer = 0
// state: owner :: String = ""
```

## Union types and special types

Return `Integer` or `String`:

```beamtalk
// -> Integer | String
```

Return `Self` (the same class as the receiver):

```beamtalk
// collect: block :: Block -> Self => ...
```

Nil (no meaningful return):

```beamtalk
// do: block :: Block -> Nil => ...
```

## Built-in type names

Common types recognised by the type system:

```
Integer   Float   Number (Integer | Float)
String    Symbol  Character
Boolean   Nil
Block     Object  Self
Array     Dictionary  Collection
```

User-defined class names are also valid types: `Point`, `BankAccount`, `Counter`.
Any user class name works — these are resolved at class load time.

## Typed classes — the `typed` keyword

Prefix your class declaration with `typed` to declare it as a typed class.
This opts the class into thorough checking: the compiler also warns about
missing parameter, return and slot annotations, and about expressions it can
only infer as `Dynamic`.

### A typed value class

```beamtalk
typed Value subclass: Ch15TypedPoint
  field: x :: Integer = 0
  field: y :: Integer = 0

  getX -> Integer => self.x
  getY -> Integer => self.y

  distanceSquared -> Integer =>
    (self.x * self.x) + (self.y * self.y)
```

```beamtalk
TestCase subclass: Ch15TypedClasses

  testTypedValueClass =>
    p := Ch15TypedPoint new: #{#x => 3, #y => 4}
    self assert: p getX equals: 3
    self assert: p getY equals: 4
    self assert: p distanceSquared equals: 25
```

### A typed actor

```beamtalk
typed Actor subclass: Ch15TypedCounter
  state: value :: Integer = 0

  increment -> Integer =>
    self.value := self.value + 1
    self.value

  add: amount :: Integer -> Integer =>
    self.value := self.value + amount
    self.value

  current -> Integer => self.value
```

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
  testTypedActor =>
    c := Ch15TypedCounter spawn
    self assert: c increment equals: 1
    self assert: (c add: 5) equals: 6
    self assert: c current equals: 6
```

### Typed vs untyped

| Aspect | `Object subclass:` | `typed Object subclass:` |
|--------|---------------------|--------------------------|
| Annotations | Optional; checked, mismatches warn | Expected; checked, mismatches warn |
| Missing annotations | Fine | Warning |
| Runtime behavior | Identical | Identical |

## Practical examples (runnable)

Since annotations are ignored at runtime, these examples run identically to
unannotated versions.
We assert on behaviour, not on the annotations themselves.

```beamtalk
3 + 4           // => 7
"hello" size    // => 5
```

## Why bother with annotations?

Annotations never stop code from compiling or running, and they give you:

1. **Documentation** — readers know what types are expected
2. **IDE tooling** — hover types, autocomplete (when LSP supports it)
3. **Generated docs** — `beamtalk doc` includes types in HTML output
4. **Checking** — the compiler warns where a call does not fit the annotation

The philosophy: "Annotate what you know, leave unknown things unannotated."
Don't annotate everything for the sake of it — annotate public APIs and
complex internal methods first.

## Canonical formatting

`beamtalk fmt` normalises annotation spacing:

```
Canonical:     deposit: amount :: Integer -> Integer =>
Also accepted: deposit: amount::Integer -> Integer =>
```

Always put a space on both sides of `::`.

## Summary

```
param :: Type                  — parameter annotation
methodName -> ReturnType =>    — return type
field: slot :: Type = default  — Value slot annotation
state: slot :: Type = default  — Actor slot annotation
typed Value subclass: ...      — typed value class
typed Actor subclass: ...      — typed actor
```

- Union: `-> Integer | String`
- Special: `-> Self`, `-> Nil`

Annotations are optional. The compiler checks them and reports mismatches as
warnings; at runtime they have no effect.

## Exercises

**1. Annotate a method.** Write a method signature for `add: a :: Integer to: b :: Integer -> Integer`
and explain what each `::` and `->` means.

<details>
<summary>Hint</summary>

```text
add: a :: Integer to: b :: Integer -> Integer =>
  a + b
```

- `a :: Integer` — parameter `a` has type `Integer`
- `b :: Integer` — parameter `b` has type `Integer`
- `-> Integer` — the return type is `Integer`
- `::` means "has type", `->` means "returns"
</details>

**2. Typed class.** Write a `typed Value subclass: Temperature` with a
`degrees :: Float` slot and a `isFreezing -> Boolean` method that checks if
degrees is below 0.

<details>
<summary>Hint</summary>

```text
typed Value subclass: Temperature
  field: degrees :: Float = 0.0
  isFreezing -> Boolean => self.degrees < 0
```

The `typed` keyword asks for every slot and method to be annotated. A
mismatch is a compile-time warning; nothing is enforced at runtime.
</details>

**3. When to annotate.** What's the practical difference between
`typed Object subclass:` and plain `Object subclass:` today? When would you
choose one over the other?

<details>
<summary>Hint</summary>

Both behave identically at runtime, and the annotations you write are checked
in both. `typed` adds warnings for missing annotations and for expressions the
checker can only infer as `Dynamic`, so the whole class stays checked.
Choose `typed` for public APIs and libraries. Plain classes are fine for
scripts, tests, and internal code where documentation overhead isn't worth it.
</details>

Next: Chapter 16 — BEAM Interop
