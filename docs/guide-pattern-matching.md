# Patterns and Destructuring

Part of the [language guide](beamtalk-language-features.md): `match:`, destructuring, optional keys and values by path.

## Pattern Matching

Smalltalk lacks pattern matching - this is a major ergonomic addition.

### Match Expression

The `match:` keyword message takes a block of pattern arms separated by `;`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Basic match with literals
x match: [1 -> "one"; 2 -> "two"; _ -> "other"]

// Variable binding in patterns
42 match: [n -> n + 1]
// => 43

// Symbol matching
status match: [#ok -> "success"; #error -> "failure"; _ -> "unknown"]

// String matching
greeting match: ["hello" -> "hi"; _ -> "huh?"]

// Guard clauses with when:
x match: [
  n when: [n > 100] -> "big";
  n when: [n > 10] -> "medium";
  _ -> "small"
]

// Negative number patterns
temp match: [-1 -> "minus one"; 0 -> "zero"; _ -> "other"]

// Match on computed expression
(3 + 4) match: [7 -> "correct"; _ -> "wrong"]

// Array destructuring in match arms (BT-1296)
#[10, 20] match: [
  #[h, t] -> h + t;
  _ -> 0
]
// => 30

// Dict/map destructuring in match arms (BT-1296)
#{#event => "click", #x => 5} match: [
  #{#event => evName} -> evName;
  _ -> "unknown"
]
// => "click"

// `nil` as a map value matches only nil; test for a boolean with `_ :: True`
#{#name => "Ada", #left => nil, #admin => true} match: [
  #{#left => nil, #admin => _ :: True} -> "active admin";
  #{#left => nil} -> "active";
  _ -> "left"
]
// => "active admin"

// Nested array patterns
#[#[1, 2], 3] match: [
  #[#[a, b], c] -> a + b + c;
  _ -> 0
]
// => 6

// Literals inside an array pattern
#["add", 2, #ok] match: [
  #["sub", n, _] -> 0 - n;
  #["add", n, #ok] -> n;
  _ -> 0
]
// => 2

// Constructor patterns (Result ok:/error: only in this release)
(Result ok: 42) match: [
  Result ok: v    -> v;
  Result error: _ -> 0
]
// => 42

// The sub-pattern after `ok:` / `error:` may be a variable, `_`, a literal,
// or a nested tuple `{a, b}` / map `#{#k => v}` pattern (BT-5277). Array
// (`#[...]`) and binary sub-patterns are not supported there. Such a
// sub-pattern does not cover the variant on its own: add `Result ok: _`
// (or `_`) for the values it does not match (BT-5725).
(Result ok: {3, 4}) match: [
  Result ok: {a, b} -> a + b;
  Result ok: _      -> -1;
  Result error: _   -> 0
]
// => 7

// Binary patterns (BT-663; BT-4096, BT-4097, BT-4143)
(Binary fromBytes: #(3, 104, 105, 33, 99)) match: [
  <<n:8, payload:n/binary, rest/binary>> -> payload toBytes;
  _ -> #()
]
// => #(104, 105, 33): a size may be a literal, a variable bound by an
// earlier segment, a parameter/local, or a parenthesized arithmetic
// expression over them (no message sends: bind `p size` to a local first).
(Binary fromBytes: #(10, 9)) match: [
  <<0:1, v:7, rest/binary>> -> v;
  _ -> -1
]
// => 10  // integer literal values match exactly.
(Binary fromBytes: #(234, 7)) match: [
  <<_:3, v:5, rest/bits>> -> v;
  _ -> -1
]
// => 10  // bits/bitstring match possibly-unaligned bits.
(Binary fromBytes: #(234)) match: [
  <<_:3, rest/bits>> -> rest class;
  _ -> nil
]
// => Bitstring  // an unaligned tail is a Bitstring (ADR 0141); use
// bitSize/toBits on it, not the byte protocol. An aligned tail is a Binary.
(Binary fromBytes: #(0, 65)) match: [
  <<c/utf16, rest/binary>> -> c;
  _ -> -1
]
// => 65  // utf16/utf32 decode 2-/4-byte big-endian code units.
(Binary fromBytes: #(18, 52, 7)) match: [
  <<v:2/unit:8, rest/binary>> -> v;
  _ -> -1
]
// => 4660  // unit: multiplies the size — 2 units of 8 bits read 16 bits.
(Binary fromBytes: #(63, 248, 0, 0, 0, 0, 0, 0)) match: [
  <<1.5/float, rest/binary>> -> rest size;
  _ -> -1
]
// => 0  // float literal values match exactly, like integers.
"hi" match: [
  <<"hi", rest/binary>> -> rest size;
  _ -> -1
]
// => 0  // string literal values match exact bytes (UTF-8 for non-ASCII);
// <<$A>> matches byte 65. With a utf type a string matches per
// character instead: <<"hi"/utf16>> matches bytes #(0, 104, 0, 105).

// Binary construction (ADR 0143): the same <<...>> in expression position
// builds a binary, so a built value matches back with the same segments.
payload := Binary fromBytes: #(104, 105)
len := payload size
frame := <<16:8, len:24, payload/binary>>
frame toBytes
// => #(16, 0, 0, 2, 104, 105)
frame match: [
  <<16:8, n:24, rest:n/binary>> -> rest toBytes;
  _ -> #()
]
// => #(104, 105)

// Nil pattern — matches nil exactly (BT-2854, ADR 0107)
value := nil
value match: [
  nil -> "was nil";
  s :: String -> s;
  _ -> "other"
]
// => "was nil"

// Type patterns — bind and test runtime class (BT-2855, ADR 0107)
x := "hello"
x match: [
  nil -> "nil";
  s :: String -> s size;
  n :: Integer -> n + 1;
  _ -> "other"
]
// => 5

// Guard scoped over the type-pattern binding
x := 42
x match: [
  n :: Integer when: [n > 100] -> "big";
  n :: Integer -> "small";
  _ -> "other"
]
// => "small"

// Mixing type patterns with literal and wildcard patterns
x := "hi"
x match: [
  nil -> 0;
  s :: String -> s size;
  _ -> -1
]
// => 2
```

**Binary patterns** match bytes and bits: `<<first:8, _/binary>>` binds the first byte, `<<_:8, rest/binary>>` the tail. A segment is `value`, `value:size`, `value/specifiers`, or `value:size/specifiers`. The specifiers are joined with `-` and name a type, `integer` (the default), `float`, `binary`/`bytes`, `bits`/`bitstring`, `utf8`, `utf16`, or `utf32`, plus `signed`/`unsigned`, `big`/`little`/`native`, and `unit:N` (1 to 256). A size is an integer literal, a variable, or a parenthesized expression. In a pattern, a size must be a guard expression, because the BEAM evaluates it during the match: literals, variables and `+`, `-`, `*` over them. A message send (`body:(p size - 1)/binary`), a field read, or any other operator (`/`, which always answers a float; a comparison; `%`) in a pattern size is a compile error at that expression (BT-5285). The hint says to bind the value to a variable before the match (or, when the size uses a variable bound by the same pattern, to split the match in two): `room := p size - 1`, then `<<pad:8, body:(room - pad)/binary, _tail:pad/binary>>`. A construction size has no such limit (see below). It counts units: the unit is 1 bit for `integer`, `float` and `bits`, and 8 bits for `binary`, so `v:2/unit:8` reads 16 bits and `p:3/binary` reads 3 bytes. Without a size, an integer is 8 bits, a float is 64, and a `binary`/`bits` segment takes the rest. A size may name a variable bound by an earlier segment of the same pattern (`<<n:8, payload:n/binary>>`), a parameter, or a local. A size that names an earlier segment of the *same* binary, or a size expression, is only supported when the binary pattern is the whole arm pattern — match the enclosing value first, then the binary. A binary nested inside a tuple in a `match:` arm is matched after the tuple, so its sizes may name a variable the tuple or an earlier nested binary binds (`{n, <<head:n/binary, _/binary>>}`). Destructuring assignment does not accept nested patterns (an annotated element `x :: T` is not nested). A binary pattern matches a `String` subject by its UTF-8 bytes, whether it is the whole arm pattern or nested inside a tuple (`{#ok, <<71, 69, 84, 32, rest/binary>>}` matches `{#ok, "GET /x"}`); `/binary` segments always bind a `Binary` (BT-4173, BT-4223). A `/bitstring` (`/bits`) segment binds whatever the bits are: a `Binary` when they are a whole number of bytes, otherwise a [`Bitstring`](guide-text-and-numbers.md#bitstring--unaligned-bits) (ADR 0141), which understands only bit-level messages (`bitSize`, `toBits`, `concat:`, `asBinary`). A type pattern `b :: Bitstring` matches exactly the unaligned values; `b :: Binary` never matches one. Every `_` in a pattern is a fresh anonymous variable, so `{#a, _, x, _}` compiles.

**Binary segment values and checks** (BT-4097, BT-4143, BT-4376). Besides a variable or `_`, a segment value may be a literal, which must match exactly:

- An **integer** literal, optionally negative (`<<0:1, v:7>>`, `<<-1:8/signed>>`). An integer literal of any size is accepted (BT-5239): `<<100000000000000000000:72>>` matches a 72-bit bignum, and it warns when it does not fit its segment, as a small value does. In a `float` segment, a bignum a float equals exactly (`100000000000000000000/float`) is folded to that float. A bignum no float equals exactly (`1180591620717411303425/float`, 2^70 + 1) stays an integer: a construction converts it at run time with the BEAM's `float/1` (the result need not be the nearest float, and differs between OTP versions), while a pattern arm never matches and warns, so write the float you mean in a pattern. A size or `unit:` beyond `i64` is a compile error ("binary segment size … is too large").
- A **float** literal (`<<1.5/float>>`). An integer or character literal in a `float` segment is read as a float, as `erlc` does: `<<1/float>>` matches `1.0`.
- A **character** literal, which is its code point (`<<$A>>` matches byte 65; `<<c/utf8>>` binds a code point).
- A **string** literal. With no specifiers it stands for its UTF-8 bytes (`<<"hi", rest/binary>>`; `<<"é">>` matches the two bytes `#(195, 169)`). Here Beamtalk differs from `erlc`, which turns each character into one byte, so in Erlang `<<"é">>` is the single byte 233. With `utf8`, `utf16` or `utf32` the string matches one encoded character at a time (`<<"hi"/utf16>>` matches `#(0, 104, 0, 105)`). Any other type, size, signedness, endianness or unit on a string literal is a compile error, as in `erlc` ("a literal string in a binary pattern must not have a type or a size").

These segment rules are compile errors, with `erlc`'s wording: a negative literal size; a size or `unit:` on a `utf8`/`utf16`/`utf32` segment; a `unit:` without a size on an `integer` or `float` segment (a sizeless `binary` or `bits` segment may take one: `rest/binary-unit:16` matches a tail whose bit length is a multiple of 16); and a `unit:` that conflicts with the one the type implies. `bits`/`bitstring` imply unit 1 and `bytes` implies unit 8, so `x:2/bits-unit:8` is "conflict in unit specification for bit field: '8' and '1'", while `bytes-unit:8` and `binary-unit:N` are accepted.

An arm that can never match is a **warning**, as it is in `erlc`. Examples: a literal that does not fit its segment (`<<300>>` in the default 8 bits, or `<<-1:8>>` in an unsigned segment); an integer literal in a `binary`/`bits` segment; a float literal in a non-`float` segment; and a float size other than 16, 32 or 64 bits (size × unit). A non-ASCII character literal (U+0080 to U+00FF) in an 8-bit integer segment (the default size, or an explicit size × unit of 8 such as `$é:8`) also warns: `<<$é>>` matches the single byte 233 (its code point), not the UTF-8 bytes that `<<"é">>` matches, so write `"é"` or `$é/utf8` instead. To silence one of these warnings, use `@expect`. `--warnings-as-errors` turns them into errors.

**Binary construction** (ADR 0143, BT-4346/4347/4348). `<<...>>` where an expression is expected builds a binary, with the same segment grammar as a binary pattern: `<<v:4, p/binary>>`, `<<s:8/unit:2>>`, `<<1.5/float>>`, `<<$A>>`, `<<"hi">>`, `<<h:16/big-unsigned-integer>>`. A leading `<<` opens a construction; `<<` is not a binary operator, so an infix `a << b` is a parse error. Every pattern example above reads as construction, so build-then-match round-trips:

```beamtalk
v := 4660
<<v:16/little>> toBytes                       // => #(52, 18)
<<-2:16/signed>> toBytes                      // => #(255, 254)
<<1.5:32/float>> toBytes                      // => #(63, 192, 0, 0)
<<"é">> toBytes                               // => #(195, 169)   // UTF-8 bytes
<<"hi"/utf16>> toBytes                        // => #(0, 104, 0, 105)
name := "hé"
<<name/binary>> toBytes                       // => #(104, 195, 169)
<<(name size):8, name/binary>> toBytes        // => #(2, 104, 195, 169)
<<1:3>> class                                 // => Bitstring
(<<7:3, 10:5>> match: [<<f:3, w:5>> -> {f, w}; _ -> nil])   // => {7, 10}
```

- **Segment values.** A segment value is a variable, a literal (integer, optionally negative; float; character; string), or a **parenthesised expression** for anything else: `<<(payload size):16>>`, `<<(a + b):4>>`. A field access or send must be parenthesised too: `<<(self.len):8>>`, since `<<self.len:8>>` is a parse error with a "parenthesize" hint (`name:` lexes as a keyword, so `<<x size:8>>` would read as the send `x size: 8`). Sizes follow the pattern syntax (an integer literal, a variable, or a parenthesised expression), but unlike a pattern size, a construction size may be any expression, sends included: `<<p:(p size - 1)/binary>>` (BT-5285). It is evaluated before the binary is built.
- **Evaluation order.** Segment values and sizes are evaluated left to right, each value before its own size, before the binary is built. An assignment or a send with side effects in one segment is seen by the segments after it: with `t := 0`, `<<t:8, (t := t + 1):8, t:8>>` builds `#(0, 1, 1)`. This holds in actor methods and loops too (`<<(self next):8, (self next):8>>`).
- **String values.** A string literal with no specifiers is its UTF-8 bytes, as in patterns (`<<"é">>` is `#(195, 169)`; in Erlang it would be the single byte 233); with `utf8`/`utf16`/`utf32` it is encoded one character at a time. A `String` held in a variable contributes its UTF-8 bytes in a `binary`/`bytes`/`bits` segment. A type or size on a string *literal* (`<<"hi"/binary>>`) is a **compile error**, "a literal string in a binary construction must not have a type or a size", because it can never build (`erlc` only warns and raises `badarg` at run time). Write `<<"hi">>`, or bind the string to a variable first.
- **Literal checks.** The same checks as patterns, worded for construction. A literal that does not fit its segment warns and is truncated to its low bits, exactly as a variable holding that value would be (`<<(-1):4>>` warns "...is truncated to 15"). A float literal in a non-float segment, an integer literal in a `binary` segment, and a float size other than 16, 32 or 64 bits warn ("binary construction will fail"). The error rows (negative literal size, size or unit on `utf*`, `unit:` without a size on `integer`/`float`, conflicting `unit:`) are errors in both directions.
- **Result type.** Construction always builds bytes, never text: the result is a `Binary` when the total bit size is a multiple of 8 and a [`Bitstring`](guide-text-and-numbers.md#bitstring--unaligned-bits) otherwise (`<<1:3>>`), never a `String` (use `asString` to decode). Statically the type checker answers `Binary` when every segment's size is known and the sum is a multiple of 8 (a `float` segment always counts as whole bytes: it is 16, 32 or 64 bits or fails), `Bitstring` when the known sum is not, and `Bitstring | Binary` when a variable size or a `bits` value leaves alignment unknown. Narrow a union with a `:: Binary` arm: `bin match: [b :: Binary -> b toBytes; _ -> nil]`.
- **Run-time failures.** A value of the wrong kind for its segment (a non-integer in an `integer` segment, a non-binary in a `binary` segment), a negative or non-integer variable size, or a `binary` size larger than the value raises the BEAM's `badarg`, which surfaces as an `argument_error` `#beamtalk_error{}` whose message names the segment's 1-based position in the source, its type and the offending value (`<<16:8, v/binary>>` with `v := 1`: `binary construction: segment 2 of type 'binary': expected a binary but got: 1`). A string literal counts as one segment, however many bytes it builds. A scalar value (number, Symbol, `nil`/`true`/`false`, String, Binary) shows as its `printString`, cut to its first 32 bytes; a collection, Value Object or other compound value shows as its depth-limited Erlang term (`[1,2]`), so the error path never runs a user `printString`; a value whose class overrides `printString` shows none of its fields, as `Tok(...)` or, inside another value, `{'Tok','...'}`. `details` records `segment`, `segment_type`, `failure` (`#type` for a value of the wrong kind, `#size` for a bad size, or OTP's other reasons such as `#short` and `#unit`) and `value` (the offending size for a `#size` failure, the segment value otherwise). A construction the BEAM compiler can already see will fail (e.g. a size bound to `0 - 1` or to `#(-1) first`) raises the plain "invalid argument" instead.

**An arm body is an expression, not a block.** `pattern -> [ ... ]` answers the block as a value and does **not** run its statements: `1 match: [1 -> [2 + 3]; _ -> [0]]` answers a `Block`, not `5`. A zero-parameter block body alongside non-block arms warns (`MatchArmBlock`: "this `match:` arm answers a Block without running it"); a match whose every arm is a block literal is read as an intentional dispatch table and stays silent. In an actor or `Server` method, such a block that writes a field or sends to `self` (`#tick -> [self.count := self.count + 1]`) is additionally a compile error. For an arm that needs several statements, call a method (`#tick -> self tick`), or evaluate the block in place (`#tick -> [ ... ] value`). A single field write can be the arm itself (`{#tick, n} -> self.count := self.count + n`). Suppress a deliberate block-valued arm with `@expect match_arm_block`, or the whole package with `match-arm-block = "off"` under `[diagnostics]`.

**A name first assigned in an arm is local to the match.** An arm body is not a
block, so a name that was not bound before the `match:` and is assigned inside
an arm does not exist after it: `x match: [#a -> zz := 1; _ -> 0]` warns
(`Assignment to `zz` inside a match arm has no effect`) and `--warnings-as-errors`
rejects it. An arm that assigns a local bound before the match threads the write
back (see What Works and What Doesn't). Bind the match's answer instead:
`timeout := value match: [...]`.

**Type patterns** test the runtime class of the scrutinee and bind the value to the named variable, narrowed to that class. Subsequent arms see the scrutinee type narrowed by difference (e.g. after a `s :: String` arm, the remaining arms see the type minus `String`). The same holds for `nil`, a symbol or a type pattern inside a tuple pattern, where the other elements match anything: with `pair :: Tuple(Symbol, String | Nil)`, an arm `{e, path}` after `{_, nil}` binds `path` as a `String`. An arm with a `when:` guard narrows nothing, and neither does one where two elements decide (`{#a, nil}` lets `{#b, nil}` through).

**Supported classes (ADR 0107):** a class without subclasses is tested for its exact class. Supported classes: `String`, `Integer`, `Float`, `List`, `Dictionary`, `Boolean` (uses the `is_boolean/1` BIF; `True`/`False` use exact atom guards — all three are stdlib primitives tested by a BIF/atom guard rather than a user-class hierarchy check), `True`, `False`, `Symbol`, `Nil`, `UndefinedObject`, `Block`, `Pid`, `Reference`, `Port`, `Bitstring` (ADR 0141: `is_bitstring` and not `is_binary`, so it never matches a `Binary`), user-defined `Value` subclasses, `Actor` subclasses, and `Supervisor`/`DynamicSupervisor` subclasses (BT-2870).

**Classes with subclasses (ADR 0107 Phase B, BT-4319):** `binding :: Shape` where `Shape` has subclasses `Circle`/`Square` matches per `isKindOf:` — instances of `Shape` and of every subclass match, and the binding is narrowed to `Shape`. The arm looks the value's class up in the live class table at run time, so subclasses declared in other files or added by hot reload are matched too. Abstract classes work the same way. Put the most specific arm first; an arm for a subclass after its base class's arm is unreachable. This is how to dispatch over an exception hierarchy:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
ex match: [
  h :: HTTPError -> self protocolError: h;       // also HTTPError414, …
  t :: TransportError -> self protocolError: t;
  _ -> self internalError: ex
]
```

Two things to know. A class with no visible subclass tests its exact class first and, only for an instance of a different user class, falls back to the same runtime lookup — so a subclass declared in another package or loaded later by hot reload still matches, without changing the arm. And `when:` guards stay comparison/arithmetic-only (they compile to BEAM guards): a guard may hold only literals, variables, parentheses and the operators `>`, `<`, `>=`, `<=`, `=:=`, `/=`, `=/=`, `+`, `-`, `*`, `/`. A guard that sends any other message, such as `_ when: [e isKindOf: HTTPError] -> …` or `m when: [m type =:= "broadcast"] -> …`, is a compile error that points at the send; use the type pattern, test inside the arm body, or bind the value before `match:`. An `abstract` class with no subclass visible to the compiling package is still rejected ("is abstract; type patterns require a concrete subclass"), even if its concrete subclasses live in a downstream package.

**`Binary` was the first subclass-aware pattern (BT-4228).** `Binary` is `sealed` and `String` is its only subclass, so `b :: Binary` is accepted and compiles to a closed, constant-time *subclass-aware* test: it matches a bare binary (valid UTF-8 or not) **or** a `String`, agreeing with `isKindOf: Binary`. To tell bytes from text, put the `String` arm first:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
value match: [
  s :: String -> #text;
  b :: Binary -> #bytes;   // only bare binaries reach here
  _ -> #other
]
```

For exhaustiveness checking, a `b :: Binary` arm covers a `String` member of the scrutinee type, but a `Binary` member is not treated as a closed leaf (so `matchExhaustive:` over a `Binary | Nil` scrutinee cannot be proven; use `match:`).

**Type patterns nest, and `_ :: T` binds nothing (BT-5294).** `x :: T` is a sub-pattern of a tuple, map, `Result ok:`/`error:` constructor, or array pattern, so "a pair whose second element is an `Integer`" is one arm: `info match: [{_, port :: Integer} -> port; _ -> 0]`, `r match: [Result ok: n :: Integer -> n; _ -> 0]`, `#[h :: Integer, t]`. `_ :: T` tests the class without naming the value: `error match: [_ :: ExitError -> #exit; _ -> #error]`. In a `match:` arm a nested test is the same runtime class test as a top-level `x :: T` (in a `:=` destructuring, `x :: T` stays an unchecked annotation, BT-5284). The shape (tuple size, constructor tag, map keys) matches first; then each type test runs in source order, left to right; then the arm's `when:` guard runs with every binding in scope (the type checker narrows each nested `x :: T` to `T` inside the arm, like a top-level `x :: T` arm, BT-5332), so a guard such as `n > 5` never sees a value the type test rejected. Where the scrutinee's type at a nested position is known (tuple element, map-shape value, `Result ok:`/`error:` payload), the binding is the intersection of that type and `T`, so `{#ok, l :: List}` over a `Tuple(Symbol, List(Integer))` binds `List(Integer)` (BT-5336); an unknown or `Object` position, or one disjoint from `T`, binds the bare `T` (an `Object` pattern stays unchecked). A miss at any step falls through to the next arm. It nests in a `#( ... )` list pattern too, element or tail: `#(n :: Integer | rest)` (BT-5301). Not supported: a type pattern in a pattern that also nests a binary pattern, or as a `nil`/`true`/`false` annotation.

Four runtime-representation nuances (see ADR 0107 Implementation for the full codegen rationale):
- **`Supervisor`/`DynamicSupervisor` subclasses use a distinct runtime shape.** A live supervisor reference is a 4-tuple tagged `'beamtalk_supervisor'` (not `'beamtalk_object'` like Actor subclasses, and not a tagged map like Value subclasses). `x :: MySupervisorSubclass` compiles to a tuple-tag check accepting `'beamtalk_supervisor'` at `element(1)` before comparing `element(2)` against the class name (BT-2870).
- **`Character` is not a supported type pattern.** It compiles to a plain Erlang integer with no runtime tag distinguishing it from `Integer`, so `x :: Character` could never be told apart from `x :: Integer` at runtime — use `x :: Integer` instead.
- **Static-only handle classes warn in type patterns (BT-4797).** `EtsTid`, `IoDevice` and `ZlibStream` exist only statically (BT-4717, BT-4774): no run-time value is ever tagged with them, so `x :: EtsTid` can never match. A type-pattern arm naming one of these classes draws an advisory warning. Use `_` or match the underlying representation instead. `isKindOf:` sends are not flagged.
- **`Dictionary` has no `'$beamtalk_class'` tag** — it's a bare Erlang map, unlike tagged `Value`/sealed-class instances (which are also maps, but with a class tag). `x :: Dictionary` is fully supported, but compiles to a different check shape under the hood (a nested map-key test) so it doesn't false-positive on every other map-backed value.
- **A `Symbol` type pattern excludes `nil` and booleans.** `nil`, `true`/`false`, and symbols are all plain Erlang atoms with no distinguishing runtime tag, so `nil match: [s :: Symbol -> ...]` does **not** match, and a `Symbol` arm can never accidentally shadow a `nil ->` or `b :: Boolean` arm regardless of arm order.
- **Bare `true`/`false` are not valid patterns.** Unlike `nil`, `true`/`false` are not reserved pattern keywords — a bare `true ->` arm would otherwise silently parse as a variable binding (`Pattern::Variable`) that matches *any* value, not a boolean-literal test, and — tried first in arm order — would always win. This is rejected with a compile-time diagnostic (BT-2883); use `x :: True` / `x :: False` (exact literal) or `x :: Boolean` (either) instead.
- **Constructor pattern keyword bindings (`Result ok: v`) apply the same `nil`/`true`/`false` rules, but the `true`/`false` fix-it differs.** `Result ok: nil` tests the wrapped value is nil (`Pattern::Nil`), same as top-level `nil`. `Result ok: true`/`Result ok: false` are rejected with a compile-time diagnostic (BT-2884), same as top-level bare `true`/`false` — and the diagnostic points at binding a variable and testing it in a guard clause: `Result ok: v when: [v =:= true]` / `Result ok: v when: [v =:= false]` (the type pattern `Result ok: b :: True` works too, BT-5294).
- **The same rules hold inside a pattern (BT-7319).** As the value of a map pattern, or as an element of a tuple, array or list pattern, `nil` matches only `nil`, and a bare `true`/`false` is the same compile error as for a whole arm: write `#{#open => _ :: True}` or `#{#open => x :: True}`. A binary segment is never `nil` or a boolean, so all three are an error there.
- **A destructuring assignment does not test for `nil` or a boolean.** `nil`, `true` or `false` as a map value, an element or a `...rest` name on the left of `:=` is a compile error (`'nil' cannot be a variable in a destructuring assignment`), and `x :: True` there is a trusted annotation, not a test (BT-5284). Bind a variable and compare it, or use a `match:` arm. The one exception is `nil` anywhere in a list pattern with a tail, such as `#(nil | t) := xs` or `#({nil, x} | t) := xs`, which matches as an arm does.

**Supported pattern types:**

| Pattern | Example | Description |
|---------|---------|-------------|
| Wildcard | `_` | Matches anything |
| Literal integer | `42` | Exact integer match |
| Literal float | `3.14` | Exact float match |
| Literal string | `"hello"` | Exact string match |
| Literal symbol | `#ok` | Exact symbol match |
| Literal character | `$a` | Exact character match |
| Negative number | `-1` | Negative integer/float match |
| Variable | `x` | Binds matched value to name |
| Tuple | `{a, b}` | Destructure tuple in assignment and match arms (`{a, b}` is also a tuple literal expression — see Tuple Literals). A whole-arm or destructure tuple pattern does not match an actor reference, `String` or supervisor handle of its size, like `x :: Tuple` |
| Array | `#[a, b]` | Match and destructure an Array by exact size (in `:=`, a List of that size too, BT-5831); nested arrays supported; in a `match:` arm an element is a variable, `_`, a literal or `nil`, a type pattern (`x :: T`; `_ :: True` for a boolean) or an array pattern, and a tuple, list, map, binary or constructor pattern there is a compile error (bind the element and match it in the arm's body); element names must be distinct in destructuring (BT-5052) |
| List | `#()`, `#(a, b)`, `#(h \| t)`, `#(a, b \| rest)` | Match a List: without `\|`, exactly that many elements; with it, at least that many, the tail binding the rest. Elements and tail are full patterns, so lists nest (`#(a \| #(b \| t))`). See [List Patterns](#list-patterns-bt-5301) (BT-5301) |
| Array rest | `#[a, ...rest]`, `#(a, ..._)` | Destructure at least the first elements, bind remaining to a sub-sequence of the source's kind: an Array source gives an Array, a List source a List (destructuring assignment only); the rest name must not repeat an element name (BT-5050) |
| Dict/Map | `#{#k => v}`, `#{?#k => v}`, `#{?"k" => v = 0}` | Match a Dictionary containing key `#k`, bind value to `v`; partial match (other keys ignored). A value is a variable, `_`, `x :: T`, or in an arm a literal, `nil` or, for a required key, [another map pattern](#maps-inside-maps-adr-0173) (ADR 0173). A `?` key is optional: absent binds `nil` or the `= literal` default. See [Optional Map Keys](#optional-map-keys-adr-0155) (ADR 0155) |
| Constructor | `Result ok: v` | Match sealed type by constructor (Phase 1: Result only) |
| Binary | `<<n:8, payload:n/binary>>` | Match bytes/bits; sizes may name earlier segments, params/locals, or parenthesized exprs; `bits` for unaligned tails; `utf8`/`utf16`/`utf32` and `unit:N`; integer, float, character and string literal values; a misfit literal warns (BT-663, BT-4096, BT-4097, BT-4143, BT-4376) |
| Nil | `nil` | Matches `nil` exactly; narrows subsequent arms to exclude `Nil` (BT-2854, ADR 0107) |
| Type | `x :: String` | Bind `x` and test runtime class; `x` is narrowed to the named class in the arm body and guard. A class with subclasses matches its subclasses' instances too (`isKindOf:` semantics, BT-4319); a class without subclasses matches exactly that class; sealed `Binary` is subclass-aware — see restrictions below (BT-2855, ADR 0107) |

**Exhaustiveness checking (BT-1299):** `match:` on a sealed type with constructor patterns must cover all known variants or include a wildcard `_` arm, or the compiler emits an error:

<!-- btskip: does not run as written: Non-exhaustive match: on sealed type 'Result' — missing arm: error:. -->
```beamtalk
// Compile error: missing error: arm
r match: [Result ok: v -> v + 1]

// Fine: all variants covered
r match: [Result ok: v -> v + 1; Result error: _ -> 0]

// Fine: wildcard suppresses the check
r match: [Result ok: v -> v + 1; _ -> 0]

// Compile error: `ok: 0` leaves every other `ok:` value unmatched
r match: [Result ok: 0 -> #zero; Result error: _ -> #failed]
```

An arm covers a variant only when its nested pattern matches every value of that variant (BT-5725): a variable or `_` does; a literal, tuple, map or nested constructor (`Result ok: 0`, `Result ok: {a, b}`) does not, so the variant still needs an arm such as `Result ok: v`. A type pattern (`Result ok: n :: Integer`) covers the variant only when the scrutinee's type already guarantees it — `r :: Result(Integer, Error)`, or a payload type that is a subclass (or a union of subclasses) of the pattern's class. Over an untyped scrutinee it is the same compile error, naming the variant and the type pattern.

**Advisory singleton-union exhaustiveness (BT-2745, ADR 0102):** when the type checker knows a `match:` scrutinee is a closed union of `#symbol` singletons, it emits a **warning** (never an error) for any uncovered members:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// direction :: #north | #south | #east | #west
direction match: [
  #north -> 0;
  #south -> 180;
  #east  -> 90
]
// ⚠ Warning: non-exhaustive match: `#west` is not handled (residual type: `#west`)
```

This check is advisory — it fires only when the scrutinee type is a union of pure `#symbol` singletons (not `Dynamic`, open `Symbol`, or mixed unions). An unguarded `_ ->` wildcard silences the warning; guarded arms do not count as coverage.

**Asserted exhaustiveness — `matchExhaustive:` (BT-2763, ADR 0106):** `matchExhaustive:` is an opt-in, stricter variant of `match:` that *asserts* exhaustiveness. It parses identically to `match:` (same patterns, guards, and destructuring), but the check runs at **error** severity instead of warning:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// direction :: #north | #south | #east | #west

// Compile error: matchExhaustive: proves this is NOT exhaustive
direction matchExhaustive: [
  #north -> 0;
  #south -> 180;
  #east  -> 90
]
// ⛔ Error: non-exhaustive matchExhaustive: `#west` is not handled (residual type: `#west`)

// Fine: all four members covered — silent, no diagnostic
direction matchExhaustive: [
  #north -> 0;
  #south -> 180;
  #east  -> 90;
  #west  -> 270
]

// Fine: an unguarded wildcard is still full coverage
direction matchExhaustive: [
  #north -> 0;
  _      -> -1
]
```

If the scrutinee's type is **not** a closed union of `#symbol` singletons (`Dynamic`, a bare/open `Symbol`, or a mixed union), nor a closed `Known | Nil` union (or small closed union of concrete leaf classes; when every arm is a `nil`, `Type`, `_` or variable pattern, whatever their type arguments: an `l :: List` arm covers `List(Integer)`) covered by `nil`/`Type` patterns (ADR 0107), `matchExhaustive:` cannot verify the assertion and fails loudly rather than staying silent:

<!-- btskip: does not run as written: cannot verify 'matchExhaustive:' is exhaustive — scrutinee type 'Dynam -->
```beamtalk
x matchExhaustive: [#ok -> 1; _ -> 0]
// ⛔ Error: cannot verify `matchExhaustive:` is exhaustive — scrutinee type
//    `Dynamic` is not a closed union of symbol singletons, `nil`, or
//    concrete leaf classes, nor a `List` or `Result`
```

**`Result` is a closed pair (BT-5278).** A `Result(T, E)` scrutinee is accepted when the arms are `Result ok:` / `Result error:` constructor patterns: `ok:` and `error:` are the two variants, exactly as for plain `match:`. A missing variant is the usual compile error (`Non-exhaustive match: on sealed type \`Result\``), an arm after both variants are covered is flagged as unreachable, and a variant matched only by a refutable nested pattern (`Result ok: {a, b}`, or a type pattern that `T`/`E` does not guarantee) is an error because the checker cannot prove it total — add `Result ok: v` or a `_` arm. The same rule applies to plain `match:` (see Exhaustiveness checking above):

<!-- btskip: does not run as written: cannot verify 'matchExhaustive:' is exhaustive — scrutinee type 'Dynam -->
```beamtalk
r matchExhaustive: [
  Result ok: v    -> v;
  Result error: _ -> 0
]
```

Plain `match:`'s advisory warning behaviour is unchanged by `matchExhaustive:` — the two checks are independent, and only the keyword you write selects between them.

**Guard expressions** support: `>`, `<`, `>=`, `<=`, `=:=`, `=/=`, `/=`, `+`, `-`, `*`, `/`

A guard cannot send a message, and a guard that cannot be evaluated is false: the arm falls through to the next one, as when `n + 1` meets a non-number. An ordering guard (`<`, `>`, `<=`, `>=`) answers only where the same comparison outside a guard answers. It compares two numbers (a `Character` is a codepoint, so `$a < 98` holds), two `String`s, or two `Symbol`s. Any other pair raises outside a guard (`nil > 5`, `"a" < 5`, `#a < "a"`, a list or a tuple), so the arm falls through instead of ordering by the BEAM's term order (BT-5355). A guard never sends a message, so it differs from a body in two places, just as `+` does: a value type's own `<` (`Duration`, `DateTime`, a user `Value`) is not sent, and a number on the left does not send the argument its reflected hook (`lessThanFromNumber:` …). Such a guard falls through; compare those values in the arm body.

The type checker warns "this guard never matches" (BT-5362) when an operand's static type can never be a number, `String` or `Symbol` (for example a `Duration` or a `Boolean`), or when the two operands are of different orderable kinds (`Integer < String`). `Dynamic` and wider types such as `Object` stay silent.

```beamtalk
nil match: [n when: [n > 5] -> #big; _ -> #other]        // => #other
{"b", "a"} match: [{a, b} when: [a > b] -> #desc; _ -> #other]   // => #desc
{1, #x} match: [{a, b} when: [a < b] -> #asc; _ -> #other]       // => #other
```

### Destructuring in Match Arms

Pattern matching can bind variables in match arms:

```beamtalk
// Variable captures the matched value
42 match: [x -> x + 1]
// => 43

// Variable binding with guard
10 match: [x when: [x > 100] -> "big"; x when: [x > 5] -> "medium"; _ -> "small"]
// => "medium"

// Tuple destructuring in match arms
t := {#ok, 42}
t match: [{#ok, v} -> v; {#error, _} -> 0]
// => 42
```

**Destructured locals are typed (BT-4487):** in a destructuring assignment, a plain-variable element of a tuple pattern takes the type of the matching position of a `Tuple(A, B)` right-hand side, the same as `t at: i` with a literal index. An `Object`, `Dynamic` or unresolved-generic position stays `Dynamic`. A right-hand side that is not a same-arity tuple (a bare `Tuple`, a different arity, a mixed union) binds `Dynamic`. A narrower declared type than the position can prove draws the usual type-mismatch warning, so narrow first with `isKindOf:`.

**Annotated elements (BT-5284):** a tuple, array or map destructuring element may carry `name :: Type`, the same `::` form as the match-arm type pattern: `{_, sid :: Integer, es :: Boolean} := frame`, `#[a :: Integer, b] := xs`, `#{#id => i :: Integer} := m`. Here the annotation is the declared type of the local, trusted exactly like `x :: T := expr`: it is not a runtime class test (a match arm's `x :: T` is), so a value of another class still binds. A tuple position whose type is known and clashes with the annotation draws the usual assignment type-mismatch warning. A `#( ... )` list destructure takes them too (`#(n :: Integer | t) := xs`, `#(a :: Integer, b) := xs`, BT-5301). Annotations on a `...rest` element are not supported.

**One length rule for `:=` and `match:` (BT-5831):** a tuple, array or list pattern needs exactly as many elements as it names, in a destructuring assignment exactly as in a `match:` arm. `{a, b} := t`, `#[a, b] := xs` and `#(a, b) := xs` each need exactly two elements. To keep a prefix, end the pattern with a rest element: `#(a, b, ...rest) := xs` binds the remainder, and `#(a, b, ..._) := xs` discards it; either needs at least two elements. When the right-hand side's length is known at compile time (a tuple, list or array literal without a spread, or a `Tuple(A, B, C)` type), a mismatch is a compile error (`Destructuring pattern needs exactly 2 elements, but the value has 3`). Otherwise it raises `#pattern_mismatch` at runtime, before any element is bound. The kind of value is checked the same way (BT-5843): a tuple pattern reads a Tuple, a positional `#[...]`/`#(...)` pattern a List or an Array, and a cons or empty `#(...)` pattern a List. A literal of another kind is a compile error (`#(a, b) := {1, 2}` reports `Destructuring pattern reads a List or an Array, but the value is a Tuple`). A value whose type is `Tuple`, `List` or `Array` (or a union of one of those with `Nil`) of another kind draws a warning in category `type` instead, because a declared type is trusted, not tested: a caller may still pass a value of the kind the pattern reads. A value of unknown type is checked at runtime.

**Pattern failures (BT-3943):** a destructuring assignment whose tuple size, literal slot, array or list length does not match, and a `match:` with no matching arm, raise a structured `#pattern_mismatch` error (class `RuntimeError`, the offending value in the error details). A map destructure with a missing key raises `#key_error` instead.

```beamtalk
[{#ok, _v} := {#error, 42}] on: Error do: [:e | e kind]
// => #pattern_mismatch
```

### Maps Inside Maps (ADR 0173)

In a `match:` arm, the value of a required key may itself be a map pattern, to
any depth. The arm matches only if every level does, and a value on the way that
is `nil`, or not a map, is a miss like any other:

```beamtalk
pull := #{"head" => #{"sha" => "c1", "repo" => nil}}
pull match: [#{"head" => #{"sha" => sha :: String}} -> sha; _ -> "none"]
// => "c1"
pull match: [#{"head" => #{"repo" => #{"full_name" => name}}} -> name; _ -> "none"]
// => "none"
```

What has to be there together goes into one pattern. What may be missing by
itself gets a `match:` of its own, as above, where the missing `repo` doesn't
cost the `sha`.

- **Other keys are ignored** at every level, so `#{"head" => #{}}` matches any map
  under `"head"`, not only an empty one.
- **Type tests run after the whole shape has matched**, in source order, and then
  the `when:` guard, which sees the variables of every level.
- **Only a map may stand there.** For a list, tuple, array or `Result ok:` as the
  value, bind the value and match it in the arm's body.
- **Not in `:=`.** Take the inner map apart in a second statement:
  `#{"head" => head} := pull`, then `#{"sha" => sha} := head`.
- **An optional key** may stand beside a nested map, but not inside one, and its
  own value can't be a map pattern. See the next section.

### Optional Map Keys (ADR 0155)

A map-pattern key marked with a leading `?` is optional. When the key is absent,
the pattern still matches and binds `nil`, or the default written after the
value as `= literal`. This works for symbol and string keys alike, in `match:`
arms and in destructuring, and uses the same `?` that marks an optional key in a
[shape type](ADR/0147-map-shape-types.md):

```beamtalk
#{#host => host, ?#port => port = 80, ?#path => path} := #{#host => "a"}
port
// => 80
path
// => nil

#{"id" => 1} match: [
  #{"id" => id, ?"priority" => p :: Integer} -> {id, p};
  _ -> #nomatch
]
// => {1, nil}
```

- **Optional means absent, not nil.** A key that is present binds its value,
  even `nil`. The default replaces only a missing key, as `at:ifAbsent:` does.
- **A type test runs only on a present value.** In a `match:` arm,
  `?"n" => n :: Integer` matches when the key is absent (`n` is `nil`, or the
  default) or holds an `Integer`. A present value of another class, `nil`
  included, falls through to the next arm. In a destructure, `x :: T` stays a
  trusted annotation (BT-5284), as for a required key.
- **Destructuring never raises on an optional key.** A missing *required* key
  still raises `#key_error`.
- **The value must be a `Dictionary`.** A pattern with an optional key does not
  match a value object, an array, or any other tagged map. A destructure of one
  raises `#pattern_mismatch`.
- **A default is a scalar constant:** a number (negative too), string, symbol,
  character, `nil`, `true`, `false`, `#()` or `#{}`. For a computed default,
  bind the key without one and use `ifNil:`.
- **The value of an optional key** is a variable, `x :: T` or `_ :: T`. A literal,
  `nil` or a map pattern as its value is a compile error, and `?#k => _` warns that it has no effect.
- **Top level only.** An optional key may appear only in a map pattern that is
  the whole arm pattern or the whole destructuring target. In a map nested
  inside a map, tuple, list or `Result ok:` pattern it is a compile error.
- A key cannot be both required and optional in one pattern.

A whole-arm map pattern with only required keys, and a destructure, also accept
a `Value` that has those fields. A field added by a
[hot reload](beamtalk-tooling.md#values-built-before-a-reload) after the
instance was built has its default.

**Types.** An optional binding has the type a required binding would have,
joined with `Nil`, or with the default's type when there is one. Over
`#{?#port => Integer}`, `?#port => p` binds `Integer | Nil` and
`?#port => p = 80` binds `Integer`. Over an untyped `Dictionary` the binding
stays `Dynamic`, but `?"n" => n :: Integer` binds `Integer | Nil` (or `Integer`
with a fitting default). A default that does not fit the `:: T` warns. An
optional key that no closed shape names is always absent, and warns.

**Lowering.** Required keys stay in the native Erlang map pattern. An optional
key is one `maps:get/3` with its constant default, or one `maps:find/2` when it
carries a type test. No closure is built and nothing is dispatched, so a pattern
costs less than the equivalent `at:ifAbsent:` lookups.

### One Value by Its Path (BT-7323)

To read one value out of nested data, send `atPath:ifAbsent:` instead of matching.
The path is a list of keys, one below the other:

```beamtalk
pull := #{"head" => #{"sha" => "4a81", "repo" => nil}, "labels" => #("bug", "ui")}
pull atPath: #("head", "sha") ifAbsent: [""]
// => "4a81"
pull atPath: #("base", "sha") ifAbsent: [""]
// => ""
pull atPath: #("head", "repo", "full_name") ifAbsent: [""]
// => ""
pull atPath: #("head", "repo") ifAbsent: [""]
// => nil
pull atPath: #("labels", 2) ifAbsent: [""]
// => "ui"
```

- `Dictionary` and `List` understand it, and the path goes through both. In a
  `List` an Integer is an index from 1, as for `at:`.
- **Absent** is a key or index that isn't there, and any value on the way that is
  neither a `Dictionary` nor a `List`: `nil`, a String, an `Array`, a value object.
- **The last value is answered as it is**, also when it is `nil`, as
  `at:ifAbsent:` does.
- An empty path answers the receiver. For the value or `nil`, write `ifAbsent: [nil]`.
- The block can't assign a local of the enclosing method, unlike the one of
  `at:ifAbsent:`: assign what the send answers.
- **Type:** along a path written as a list literal, the checker follows the
  receiver's type (a [shape](ADR/0147-map-shape-types.md), `Dictionary(K, V)`,
  `List(E)`, `JsonValue`) and adds the type of the block. Any other path, or a
  receiver whose type doesn't say what it holds, answers `Dynamic`. A Symbol key
  that a closed shape doesn't have draws the same warning as in `at:ifAbsent:`; a
  key of another kind, such as a String, is absent without a warning. A receiver
  that is itself a union (`Dictionary(K, V) | Nil`) isn't followed and answers
  `Dynamic`: test it for `nil` first. A union further down the path is followed.

Use a path for one value. Use a map pattern for parts that belong together, or when
what is inside chooses the arm.

### List Patterns (BT-5301)

`#( ... )` is a pattern as well as a literal: the pattern form of the list literal and of its
cons form `#(head | tail)` ([List Cons Literal](guide-collections.md#list-cons-literal), ADR 0012). It matches a
`List` (an Erlang list) and nothing else: not an Array, a Tuple, a String or `nil`.

| Pattern | Matches |
|---------|---------|
| `#()` | the empty list |
| `#(a)`, `#(a, b)` | a list of exactly one, two, ... elements |
| `#(h \| t)` | a list of at least one element; `t` is the rest (possibly `#()`) |
| `#(a, b \| rest)` | a list of at least two elements |

Elements and the tail are full patterns: literals, tuples, maps, nested lists
(`#(a | #(b | t))`, `#(#(x, y) | _)`) and `x :: T`.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
pairUp: xs acc: acc =>
  xs match: [
    #() -> acc reversed;
    #(a) -> (acc addFirst: {a}) reversed;
    #(a, b | rest) -> self pairUp: rest acc: (acc addFirst: {a, b})
  ]

sum: xs :: List(Integer) -> Integer =>
  xs matchExhaustive: [
    #() -> 0;
    #(h | t) -> h + (self sum: t)
  ]
```

Over a `List(T)` scrutinee an element binds `T` and a tail binds `List(T)`. In a `match:` arm a
nested `x :: T` is a runtime class test, like any nested type pattern (BT-5294).

**Exhaustiveness.** `matchExhaustive:` over a `List` scrutinee proves the arms cover every
length: `#()` plus `#(h | t)` is exhaustive, and so is `#()`, `#(a)`, `#(a, b | rest)`. Only an
unguarded arm whose elements are all variables or `_` counts; a missing shape is a compile
error that names it (`` `#()` ``, `` `#(_)` ``, `` `#(_, _ | _)` ``), and an arm after full
coverage warns as unreachable.

**Destructuring.** A cons or empty pattern on the left of `:=` matches the same way and raises
`#pattern_mismatch` when the value is not a list of that shape:

```beamtalk
#(h | t) := #(10, 20, 30)      // h = 10, t = #(20, 30)
#(a | #(b | t)) := #(4, 5, 6)  // a = 4, b = 5, t = #(6)
xs := #()
#(h | t) := xs  // => ERROR: pattern_mismatch
```

A fixed-length `#(a, b) := xs` needs exactly two elements, annotated or not, the same as a
`match:` arm (BT-5831). Unlike a cons pattern it reads a List or an Array (`#(a, b) := #[1, 2]`
binds both); any other value raises `#pattern_mismatch`. To keep a prefix, end it in `...rest` or
`..._` (`#(a :: Integer, ...rest) := xs`). As elsewhere in destructuring, `x :: T` is a trusted
annotation, not a runtime test (BT-5284). A cons or empty destructure may nest tuple, list and map
patterns; an array, binary or constructor pattern inside one is a compile error (match the
value with `match:` instead). The positional form takes no nested patterns, like `#[a, b] :=`.
In a `match:` arm a list pattern takes its tail with `|`; `...rest` there is rejected.

### Rest Patterns in Destructuring (BT-1251)

The `...identifier` syntax in array destructuring captures remaining elements:

```beamtalk
#[first, ...rest] := #[1, 2, 3, 4, 5]
// first = 1, rest = #[2, 3, 4, 5]

#[a, b, ...tail] := #[10, 20, 30, 40]
// a = 10, b = 20, tail = #[30, 40]

#[...all] := #[1, 2, 3]
// all = #[1, 2, 3]

#[head, ..._] := #[1, 2, 3]
// head = 1 (rest discarded)
```

The rest element must be the last in the pattern. Rest patterns are supported in destructuring assignment only — they are not yet supported in `match:` arms.

**Rest over a List (BT-5346).** `...rest` slices the value it destructures and keeps its kind: an Array gives an Array, a List gives a List. This holds for both `#[...]` and `#(...)` patterns, so the pattern brackets do not decide the result.

```beamtalk
#(a, ...rest) := #(1, 2, 3)    // a = 1, rest = #(2, 3)
#(a, ...rest) := #[1, 2, 3]    // a = 1, rest = #[2, 3]
#[a, ...rest] := #(1, 2, 3)    // a = 1, rest = #(2, 3)
#(a, b, ...rest) := #(1, 2)    // rest = #()
```

A rest pattern needs at least as many elements as the slots before `...`; a shorter source raises `#pattern_mismatch` (a literal one is a compile error). A source that is neither a List nor an Array (`#(...rest) := 42`) raises `#pattern_mismatch` too (BT-5831). Without a rest element the pattern needs an exact length, see [Destructuring in Match Arms](#destructuring-in-match-arms) (BT-5831).

**Duplicate names in destructuring patterns (BT-5052, BT-5050).** Every element and rest name in a destructuring array pattern must be distinct. `#[a, a] := #[1, 2]` and `#[a, ...a] := #[1, 2, 3]` are compile errors ("Variable 'a' is bound multiple times in pattern"). Nested arrays are covered: `#[a, #[b, a]] := ...` is also an error. `match:` arms are unaffected — `#[a, a] -> ...` still matches only when both elements are equal.

> **Note:** Tuple destructuring works in both assignment (`{x, y} := expr`) and `match:` arms. A tuple pattern may end with a trailing comma (`{x, y,} := expr`), like the tuple literal it mirrors. `collect:` with pattern blocks is not yet supported.

### Value of a Destructuring Assignment (BT-3889)

A destructuring assignment evaluates to its right-hand side, as `x := expr` evaluates to `expr`. Destructuring is a statement, so this is the value of a body whose last statement it is: a method (class, value-type and actor methods alike), a block, a conditional arm, a protected block (`on:do:`, `ensure:`), and the element, accumulator or key a `collect:`, `inject:into:` or `groupBy:` body answers:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
swap => {a, b} := self pair       // answers the pair, not nil

#(1, 3) collect: [:x | #(_a, _b) := #(x, 2)]
// => #(#(1, 2), #(3, 2))
```

A destructure that ends a predicate block (`select:`, `detect:`, `allSatisfy:` and the like) passes its right-hand side, a list, tuple or map, as the predicate, so it raises like any other non-boolean predicate. A `groupBy:` is a fold like `collect:` ([BT-3897](https://linear.app/beamtalk/issue/BT-3897), lowered by BT-3912): in an actor method or at the REPL its block may bind a local, write a field or send to `self`, and the grouped dictionary is the value wherever the `groupBy:` sits.

In an actor method, an evaluated block literal (`[...] value`, `[:k | ...] value: x`, `value:value:`) that binds a local, writes a field or sends to `self` answers its value wherever it sits, and its writes are visible to the operands and statements after it: `{[:y | self.count := y] value: 5, self.count}` is `{5, 5}` ([BT-3982](https://linear.app/beamtalk/issue/BT-3982)). Its arguments are evaluated first, in order. One that assigns a local of its own answers its value inside a `to:do:`, `timesRepeat:`, `whileTrue:` or `whileFalse:` body or condition too ([BT-3947](https://linear.app/beamtalk/issue/BT-3947); BT-3948 had made it a compile error in an actor method), and one whose block writes an outer local is a local-threading producer like a conditional (see [Capturing Variables](guide-blocks-and-control-flow.md#what-works-and-what-doesnt); [BT-4263](https://linear.app/beamtalk/issue/BT-4263) for the `value:` family). Class and value-type methods answer the value everywhere.

The REPL displays the same value. Destructuring is not an expression, so it cannot appear as an operand (`r := ({a, b} := pair)` is a compile error).

### Patterns in Real Code

These sites come from the downstream adoption of the pattern features
(BT-5221; verdicts in `docs/research/feature-adoption-2026.md`). Each is
quoted from a public package so the forms shown are ones that compile and run.

**A closed set, asserted.** exdura declares the lifecycle states once as a
`type` alias, and each wait loop uses `matchExhaustive:`, so adding a state
breaks every loop at compile time. This is the form the package documents in
`src/workflow/workflow_status.bt`; its loops in `workflow_handle.bt` have the
same arms with the bodies adapted to the loop:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
type WorkflowStatus = #running | #completed | #failed | #cancelled | #continued_as_new

exec status matchExhaustive: [
  #running -> nil;
  #completed -> exec result;
  #failed -> self error: "failed";
  #cancelled -> self error: "cancelled";
  #continued_as_new -> nil
]
```

**`Result` constructor patterns** replace an `isOk ifTrue:` ladder when both
branches use the value or the error (`jamesc/beamtalk-catalina`, `src/socket.bt`):

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
send: data :: Object -> Result(Nil, Object) =>
  result := self.transport send: self.socket data: data
  self isTraced
    ifTrue: [
      result match: [
        Result ok: _ -> self untimed: #send measurements: #{#data => data};
        Result error: reason -> self event: #send_error measurements: #{
          #data => data,
          #error => reason
        }
      ]
    ]
  result
```

**Type, `nil` and wildcard arms** replace an `isKindOf:` ladder
(`jamesc/beamtalk-liquid`, `src/liquid/renderer.bt`):

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
class stringify: value :: Object | Nil -> String =>
  value match: [
    nil -> "";
    s :: String -> s;
    items :: List -> items inject: "" into: [:acc :: String :each :: Object |
      acc ++ (self stringify: each)
    ];
    _ -> value displayString
  ]
```

**A binary pattern whose size is computed from an earlier segment** parses a
padded HTTP/2 DATA frame. The size expression `room - padLength` uses only
locals and segments, as the size rules above require; the `_` arm is the only
place a malformed frame can be reported, because a failed binary match carries
no position or reason (`jamesc/beamtalk-mint`, `src/mint_h2frame.bt`):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
room := payload size - 1
payload match: [
  <<padLength:8, body:(room - padLength)/binary, _padding:padLength/binary>> -> {#ok, {#data, sid, (self flagSet: flags bit: 0), body}};
  _ -> {#error, "DATA frame with invalid padding length"}
]
```

**Map destructuring of an always-complete map, typed by a shape.** The shim's
token map has every key, with `nil` for a part the provider did not send, so a
map pattern fits and the shape type checks literals at call sites. It does not
check the map the shim returns, which arrives as `Dynamic`
(`jamesc/beamtalk-oauth`, `src/oauth_flows.bt`):

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
type TokenResponse = #{
  #access_token => String | Nil,
  #token_type => String | Nil,
  #expires_in => Integer | Nil,
  #refresh_token => String | Nil,
  #scope => String | Nil,
  #id_token_claims => Dictionary | Nil,
  #id_token => String | Nil
}

class tokenSetFrom: toks :: TokenResponse obtainedAt: sentAt :: Integer -> TokenSet =>
  #{#access_token => accessToken, #token_type => tokenType, #expires_in => expiresIn, #refresh_token => refreshToken, #scope => scope, #id_token_claims => claims, #id_token => idToken} := toks
  // ... builds the TokenSet from the bound names
```

Where the forms did not fit, the adopters kept the older code: a map pattern
required every listed key, so API nodes with optional keys kept `at:ifAbsent:`
(now covered by [optional keys](#optional-map-keys-adr-0155), ADR 0155); a
`match:` arm is a single expression, so a multi-statement
arm becomes a helper method; and an `isError ifTrue: [^x]` guard stays when
matching would nest the happy path.
