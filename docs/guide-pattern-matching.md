# Patterns and Destructuring

Part of the [language guide](beamtalk-language-features.md): `match:`, destructuring, optional keys, values by path, and binaries.

| You want | Use |
|---|---|
| to choose by what a value looks like, and name its parts | [`value match: [pattern -> answer; ...]`](#match) |
| to choose by class | [`x :: String` as a pattern](#type-patterns) |
| the compiler to check that you handle every case | [`matchExhaustive:`](#are-all-cases-covered) |
| to take a value apart whose form you know | [`{a, b} := pair`](#destructuring) |
| parts of a map, some of which may be missing | [`#{#host => h, ?#port => p = 80}`](#optional-keys) |
| one value deep inside nested data | [`atPath:ifAbsent:`](#one-value-by-its-path) |
| to go through a list recursively | [`#(head \| tail)`](#list-patterns) |
| to read or build bytes and bits | [`<<n:8, rest/binary>>`](#binaries) |

## match:

`match:` takes arms, separated by `;`. The first arm whose pattern fits gives the answer:

```beamtalk
reply := {#ok, 42}
reply match: [
  {#ok, v} -> v;
  {#error, _} -> 0
]
// => 42

n := 12
n match: [
  0 -> "zero";
  k when: [k > 100] -> "big";
  k when: [k > 10] -> "medium";
  _ -> "small"
]
// => "medium"

#{#event => "click", #x => 5} match: [#{#event => name} -> name; _ -> "unknown"]  // => "click"
#["add", 2, #ok] match: [#["sub", k, _] -> 0 - k; #["add", k, #ok] -> k; _ -> 0]  // => 2
(Result ok: 42) match: [Result ok: v -> v; Result error: _ -> 0]                  // => 42
```

- If no arm fits, `match:` raises `#pattern_mismatch`, a `RuntimeError`, with the value in its details.
- Every `_` is on its own, so `{#a, _, x, _}` is fine.

### All Patterns

| Pattern | Example | Matches |
|---------|---------|---------|
| Wildcard | `_` | anything |
| Variable | `x` | anything, and names it |
| Literal | `42`, `-1`, `3.14`, `"hello"`, `#ok`, `$a` | exactly this value |
| Nil | `nil` | only `nil` |
| Type | `x :: String`, `_ :: String` | an instance of the class. See [Type Patterns](#type-patterns) |
| Tuple | `{a, b}` | a tuple of exactly this size, but not an actor reference, a `String` or a supervisor. A trailing comma is allowed |
| Array | `#[a, b]` | an `Array` of exactly this size |
| List | `#()`, `#(a, b)`, `#(h \| t)` | a `List`. See [List Patterns](#list-patterns) |
| Map | `#{#k => v}`, `#{"k" => v}` | a `Dictionary`, or a `Value` with such fields, that has these keys; others are ignored. `#{}` matches any `Dictionary` and nothing else. See [Map Patterns](#map-patterns) |
| Result | `Result ok: v`, `Result error: e` | a `Result`. There are no such patterns for other classes |
| Binary | `<<n:8, rest/binary>>` | bytes and bits. See [Binaries](#binaries) |

What may stand inside another pattern:

- **Tuple and list:** any pattern but an array. Name the array and match it in the arm.
- **Array:** a variable, `_`, a literal, `nil`, a type pattern or another array. For anything else, name the element and match it in the arm. `#[a, a]` matches only two equal elements. In every other pattern, using a name twice is a compile error.
- **Map:** a variable, `_`, a literal, `nil`, a type pattern or another map.
- **`Result ok:` and `error:`:** a variable, `_`, a literal, `nil`, a type pattern, a tuple or a map.

### nil, true and false

`nil` is a pattern, at every depth. `true` and `false` are not, and are a compile error: write `_ :: True`, `_ :: False`, or `_ :: Boolean` for either.

```beamtalk
#{#name => "Ada", #left => nil, #admin => true} match: [
  #{#left => nil, #admin => _ :: True} -> "active admin";
  #{#left => nil} -> "active";
  _ -> "left"
]
// => "active admin"
```

For a `Result` you can also write `Result ok: v when: [v =:= true]`. A segment of a binary is never `nil` or a boolean, so all three are an error there.

### An Arm Is One Expression

- **`pattern -> [ ... ]` answers the block and doesn't run it.** For several statements call a method (`#tick -> self tick`), or run the block: `#tick -> [ ... ] value`. An assignment can be the arm: `{#tick, n} -> self.count := self.count + n`.
- The compiler warns about a block without parameters beside arms that are no blocks. If every arm is a block, it takes them for a table of blocks and is silent. If you mean it, use `@expect match_arm_block`, or `match-arm-block = "off"` under `[diagnostics]` for the package. In an actor such a block that writes a field or sends to `self` is an error.
- **A name first assigned in an arm is gone after the `match:`.** The compiler warns. Use the answer instead: `timeout := value match: [...]`. An arm can assign a local that existed before: see [What Works and What Doesn't](guide-blocks-and-control-flow.md#changing-variables-in-a-block).

### Guards

A guard, `when: [ ... ]`, is tested after the pattern has matched, and sees its variables:

```beamtalk
{"b", "a"} match: [{a, b} when: [a > b] -> #desc; _ -> #other]   // => #desc
nil match: [n when: [n > 5] -> #big; _ -> #other]                // => #other
{1, #x} match: [{a, b} when: [a < b] -> #asc; _ -> #other]       // => #other
```

- **Allowed** are literals, variables, parentheses and `>`, `<`, `>=`, `<=`, `=:=`, `=/=`, `/=`, `+`, `-`, `*`, `/`. Any other message, and a tuple or list literal, is a compile error. Use a type pattern, compute the value before the `match:`, or test it in the arm.
- **A guard that can't be evaluated is false,** and the next arm is tried. So it is when `n + 1` meets something that is no number.
- `<`, `>`, `<=` and `>=` compare two numbers (a `Character` is its code point), two `String`s or two `Symbol`s. Any other pair, which would raise outside a guard, is false.
- A class's own `<` or `+` isn't used in a guard, so one on a `Duration`, a `DateTime` or your own `Value` is false. Compare those in the arm. The same holds for a number on the left that would [ask the other side](guide-messages.md#a-number-on-the-left).
- The compiler warns "this guard never matches" if the types say so: an operand that is never a number, `String` or `Symbol`, or two of different kinds. It is silent for `Dynamic` and wide types such as `Object`.

## Type Patterns

`x :: T` matches an instance of `T` and names it. In the arm and its guard, `x` has the type `T`. `_ :: T` only tests:

```beamtalk
Object subclass: Show
  class it: value =>
    value match: [
      nil -> "nothing";
      s :: String -> s;
      n :: Integer when: [n > 100] -> "many";
      n :: Integer -> "{n}";
      {_, port :: Integer} -> "port {port}";
      items :: List -> items inject: "" into: [:acc :each | acc ++ (self it: each)];
      _ -> "something else"
    ]
```

```beamtalk
Show it: #("a", 7, nil, 101, {#ip, 80})  // => "a7nothingmanyport 80"
```

**Instances of subclasses match too,** as for `isKindOf:`, also of subclasses in other packages or loaded later. Put the special class first: after its superclass an arm is never reached, and the compiler doesn't warn. That is how to choose by exception:

```beamtalk
caught := [nil foo] on: Error do: [:e | e]
caught match: [
  _ :: TypeError -> #type;
  _ :: RuntimeError -> #runtime;
  _ -> #other
]
// => #runtime
```

It works for every class, built-in or your own, also for actors, supervisors and abstract classes, with these exceptions:

| Class | |
|---|---|
| `Character` | is a compile error: at run time a character is an `Integer`. Use `x :: Integer` |
| an abstract class with no subclass that your package can see | is a compile error, even if a package that uses yours has one |
| `EtsTid`, `IoDevice`, `ZlibStream` | never match, and the compiler warns: at run time these are plain Erlang values |
| `List(Integer)` and the like | type arguments are a compile error. Write `List` |
| `Symbol` | doesn't match `nil`, `true` or `false` |
| `Binary` | matches a `String` too. To tell them apart, put `s :: String` first |
| `Bitstring` | matches only bits that are no whole number of bytes, never a `Binary` |

- **A class as the value,** such as `Integer` itself, matches `_ :: Class`, `_ :: Behaviour` and `_ :: Object`, but not `_ :: Integer`.
- **Inside another pattern** the form is matched first (size, keys, `ok:` or `error:`), then the types from left to right, then the guard. The next arm is tried if any of them fails. So the guard `n > 5` after `n :: Integer` never sees anything else.
- **Not together with a binary:** a pattern that has both a binary and a type pattern inside it is a compile error. Split the match in two.
- **Later arms know what is left.** After `s :: String` the value's type no longer includes `String`, and after `nil` no `Nil`. With `pair :: Tuple(Symbol, String | Nil)`, the arm `{e, path}` after `{_, nil}` has `path` as a `String`. An arm with a guard, or one where two elements decide (`{#a, nil}`), rules out nothing.
- If the type is known already, the name gets the more exact one: `{#ok, l :: List}` over a `Tuple(Symbol, List(Integer))` makes `l` a `List(Integer)`.

## Are All Cases Covered

`matchExhaustive:` is `match:` with a promise: it is a compile error if a case is missing, or if the compiler can't tell. Use it for a closed set, so that a new member breaks every place that has to change:

```beamtalk
typed Object subclass: Compass
  class degrees: d :: #north | #south | #west -> Integer =>
    d matchExhaustive: [
      #north -> 0;
      #south -> 180;
      #west  -> 270
    ]
```

| Type of the value | Cases | `match:`, if one is missing | `matchExhaustive:` |
|---|---|---|---|
| a union of symbols, also a [`type` alias](guide-unions-and-shapes.md#type-aliases) | each symbol | a warning | an error |
| `T \| Nil`, or a small union of concrete classes without subclasses | `nil`, type patterns | a warning, if there is at least one such arm | an error |
| `List` | [`#()` and `#(h \| t)`](#list-patterns) | silent | an error |
| `Result` | `Result ok:`, `Result error:` | an error | an error |
| any other: `Dynamic`, `Symbol`, `Integer` alone, a mixed union such as `#a \| Nil` | | silent | an error, "cannot verify" |

- **An arm `_` covers all that is left,** also with `matchExhaustive:`, but the type must still be one of the first four. Except for symbols, there must also be an arm of the kind in the table. An arm with a guard covers nothing.
- Over a `List` or a `Result`, `matchExhaustive:` also warns about an arm that can't be reached because those before it cover everything. `match:` doesn't.
- For type patterns the type arguments don't matter: `l :: List` covers a `List(Integer)`. A union with such a member is checked only if every arm is `nil`, a type pattern, a name or `_`. `b :: Binary` covers a `String`, but no `Binary`: use `match:` for a `Binary | Nil`.
- **For a `Result`, an arm covers its side only if it takes every value.** `Result ok: 0` or `Result ok: {a, b}` needs a `Result ok: _` after it. `Result ok: n :: Integer` is enough only if the type says so, as for a `Result(Integer, Error)`.

```beamtalk
r := Result ok: {3, 4}
r match: [Result ok: {a, b} -> a + b; Result ok: _ -> -1; Result error: _ -> 0]  // => 7
r match: [Result ok: v -> v]                             // => ERROR: missing arm
r match: [Result ok: 0 -> #zero; Result error: _ -> 1]   // => ERROR: nested pattern
```

## Destructuring

A pattern on the left of `:=` takes a value apart:

```beamtalk
{host, port} := {"a", 80}
#[x, y] := #[1, 2]
#{#id => id} := #{#id => 7, #more => 1}
{#ok, answer} := {#ok, 42}     // a literal is checked
answer                         // => 42
[{#ok, _v} := {#error, 42}] on: Error do: [:e | e kind]  // => #pattern_mismatch
#{#nope => z} := #{#id => 7}   // => ERROR: key_error
```

- **The length must be exact,** for tuples, arrays and lists, as in an arm. End the pattern with `...rest` if there may be [more elements](#the-rest-of-the-elements).
- **The kind must fit:** `{a, b}` reads a `Tuple`, `#[a, b]` and `#(a, b)` read an `Array` or a `List`, and `#(h | t)` and `#()` read a `List` only.
- **When it doesn't fit,** it is a compile error if the length or the kind of a literal is known, or the length of a `Tuple(A, B, C)`. If only the declared type has another kind, it is a warning in the category `type`. Otherwise `#pattern_mismatch` is raised, before any name is bound.
- **Maps:** a missing key raises `#key_error`, also if its value is `_`. A value that is no map, which includes an `Array`, a `Set` and a `Bag`, raises `#type_error`. `#{} := v` checks that `v` is a `Dictionary`.
- **Every name may occur only once.**

### What Differs from an Arm

- **`x :: T` is a declaration and no test,** as in `x :: T := value`: a value of another class is bound all the same. If the type at that place is known and doesn't fit, the compiler warns. `...rest` can't have one.
- **`nil`, `true` and `false` aren't allowed.** Name the part and compare it, or use an arm. Only a list pattern with a tail may contain `nil`: `#(nil | t) := xs`.
- **No patterns inside patterns,** except in a list pattern with a tail, `#({k, v} | t) := xs`, which may hold tuples, lists and maps. Otherwise use a second statement or an arm.
- The value for a key of a map is a name, `_` or `x :: T`, no literal.
- A binary pattern, `Result ok:` and a pattern as the parameter of a block aren't possible.

**Types.** A name in a tuple pattern gets the type of its place in a `Tuple(A, B)`, as `t at: 1` does. If that is `Object` or unknown, or the value isn't known to be a tuple of that size, the name is `Dynamic`. A name in an array or list pattern gets the `T` of a `List(T)` or an `Array(T)`, but is `Dynamic` if `T` is a union, and `...rest` the type of the value itself.

### The Rest of the Elements

`...name` at the end takes what is left, `..._` drops it:

```beamtalk
#[first, ...rest] := #[1, 2, 3]
rest                           // => #[2, 3]
#(a, b, ...none) := #(1, 2)
none                           // => #()
#[head, ..._] := #(1, 2, 3)
#[c, ...others] := #(1, 2, 3)
others                         // => #(2, 3)
#[...all] := #[1, 2, 3]        // all = #[1, 2, 3]
xs := #[1]
#[d, e, ...f] := xs            // => ERROR: pattern_mismatch
```

The rest is of the same kind as the value, a `List` or an `Array`, whichever brackets the pattern has. It works only with `:=`. In an arm use `#(a | rest)`.

### The Value of a Destructuring

It is the right-hand side, so a method or block that ends with one answers that:

```beamtalk
#(1, 3) collect: [:n | #(_a, _b) := #(n, 2)]
// => #(#(1, 2), #(3, 2))
```

- It is a statement, not an expression: `r := ({a, b} := pair)` is a compile error.
- At the end of a block for `select:`, `detect:` and the like it raises, as its value is no boolean.

## Map Patterns

In an arm, the value of a key may be a map pattern again, to any depth:

```beamtalk
pull := #{"head" => #{"sha" => "c1", "repo" => nil}}
pull match: [#{"head" => #{"sha" => sha :: String}} -> sha; _ -> "none"]
// => "c1"
pull match: [#{"head" => #{"repo" => #{"full_name" => name}}} -> name; _ -> "none"]
// => "none"
```

- The arm matches only if every level does. A `nil` on the way, or anything that is no map, is a miss.
- Put into one pattern what must be there together. Give a part that may be missing a `match:` of its own, as above.
- Other keys are ignored at every level, so `#{"head" => #{}}` matches any `Dictionary` under `"head"`, but no `Value`.
- A value of a class matches by the fields that its class declares, and by nothing else.
- So an `Array`, a `Queue`, a `DateTime` or an exception matches no map pattern: how it keeps its parts is private. Send it a message instead, such as `year`, or match its class with `x :: DateTime`.
- With `:=` take two steps: `#{"head" => head} := pull`, then `#{"sha" => sha} := head`.
- A `Value` that was built before a [hot reload](beamtalk-tooling.md#values-built-before-a-reload) added a field has the default of that field.

A [shape type](guide-unions-and-shapes.md#shape-types) on the map gives the names their types. It doesn't check a map that comes from Erlang, which is `Dynamic`.

### Optional Keys

A key with `?` in front may be missing. Its name is then `nil`, or the default after `=`. It works in arms and with `:=`, for symbols and strings:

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

- **Optional means absent, not `nil`.** A key that is there gives its value, also `nil`. The default is only for a missing key, as with `at:ifAbsent:`.
- **In an arm, `?"n" => n :: Integer`** matches if the key is absent or holds an `Integer`. Any other value, also `nil`, is a miss. With `:=` the `:: T` tests nothing, as always.
- **The default** is a number, string, symbol, character, `nil`, `true`, `false`, `#()` or `#{}`. To compute one, leave it out and use `ifNil:`.
- **The value** is a name, `x :: T` or `_ :: T`. A literal, `nil` or a map is a compile error, and `?#k => _` warns, as it has no effect.
- **Only at the top:** the map must be the whole pattern. It may contain a nested map beside the optional key, but an optional key inside another pattern is a compile error. So is a key that is both required and optional.
- **Only for a `Dictionary`.** With an optional key the pattern matches no `Value`, array or other object; with `:=` those raise `#pattern_mismatch`.
- **Types:** over the shape `#{?#port => Integer}`, `?#port => p` is an `Integer | Nil`, and `?#port => p = 80` an `Integer`. Over an untyped `Dictionary` the name is `Dynamic`, or `Integer | Nil` with `:: Integer`. The compiler warns about a default that doesn't fit the `:: T`, and about an optional key that a closed shape doesn't have.

### One Value by Its Path

`atPath:ifAbsent:` reads one value out of nested data. The path is a list of keys, one below the other:

```beamtalk
pull := #{"head" => #{"sha" => "4a81", "repo" => nil}, "labels" => #("bug", "ui")}
pull atPath: #("head", "sha") ifAbsent: [""]                // => "4a81"
pull atPath: #("base", "sha") ifAbsent: [""]                // => ""
pull atPath: #("head", "repo", "full_name") ifAbsent: [""]  // => ""
pull atPath: #("head", "repo") ifAbsent: [""]               // => nil
pull atPath: #("labels", 2) ifAbsent: [""]                  // => "ui"
```

Use it for one value. Use a pattern for parts that belong together, or if what is inside chooses the arm.

- `Dictionary` and `List` understand it, and the path goes through both. In a `List` an Integer is an index from 1.
- **Absent** is a key or index that isn't there, and anything on the way that is neither a `Dictionary` nor a `List`: `nil`, a `String`, an `Array`, a value object.
- The last value is answered as it is, also `nil`. An empty path answers the receiver. For the value or `nil` write `ifAbsent: [nil]`.
- The block can't assign a local of the method, unlike that of `at:ifAbsent:`. Assign the answer.
- **Type:** if the path is a list literal, the checker follows the receiver's type (a shape, `Dictionary(K, V)`, `List(E)`, `JsonValue`) and adds the type of the block. Otherwise the answer is `Dynamic`, also if the receiver itself is a union such as `Dictionary(K, V) | Nil`: test it for `nil` first. A union further down is followed. A Symbol key that a closed shape doesn't have draws a warning; a key of another kind, such as a String, doesn't.

## List Patterns

| Pattern | Matches |
|---------|---------|
| `#()` | the empty list |
| `#(a)`, `#(a, b)` | a list of exactly one, two, ... elements |
| `#(h \| t)` | a list of at least one element; `t` is the rest, maybe `#()` |
| `#(a, b \| rest)` | a list of at least two elements |

```beamtalk
typed Object subclass: Lists
  class sum: xs :: List(Integer) -> Integer =>
    xs matchExhaustive: [
      #() -> 0;
      #(h | t) -> h + (self sum: t)
    ]

  class pairs: xs :: List acc: acc :: List -> List =>
    xs match: [
      #() -> acc reversed;
      #(a) -> (acc addFirst: {a}) reversed;
      #(a, b | rest) -> self pairs: rest acc: (acc addFirst: {a, b})
    ]
```

```beamtalk
Lists sum: #(1, 2, 3)              // => 6
Lists pairs: #(1, 2, 3) acc: #()   // => #({1, 2}, {3})
#(h | t) := #(10, 20, 30)
t                                  // => #(20, 30)
#(a | #(b | c)) := #(4, 5, 6)
c                                  // => #(6)
xs := #()
#(h | t) := xs                     // => ERROR: pattern_mismatch
```

- In an arm it matches a `List` and nothing else, no `Array`, `Tuple`, `String` or `nil`.
- Elements and the tail may be [any pattern but an array](#all-patterns): `#(#(x, y) | _)`, `#(n :: Integer | rest)`. [With `:=`](#what-differs-from-an-arm) there are limits.
- Over a `List(T)` an element is a `T` and the tail a `List(T)`.
- **`matchExhaustive:`** wants every length covered: `#()` and `#(h | t)`, or `#()`, `#(a)` and `#(a, b | rest)`. Only arms without a guard whose elements are names or `_` count. The error names the missing form.

## Binaries

`<<...>>` describes bytes and bits. As a pattern it reads them, as an expression it builds them, with the same segments:

```beamtalk
payload := Binary fromBytes: #(104, 105)
frame := <<16:8, (payload size):24, payload/binary>>
frame toBytes
// => #(16, 0, 0, 2, 104, 105)
frame match: [
  <<16:8, len:24, body:len/binary>> -> body toBytes;
  _ -> #()
]
// => #(104, 105)
```

### Segments

A segment is `value`, `value:size`, `value/type` or `value:size/type`. Join several specifiers with `-`: `h:16/big-unsigned-integer`.

| Type | Without a size | Unit of the size |
|---|---|---|
| `integer` (the default) | 8 bits | 1 bit |
| `float` | 64 bits; 16 and 32 are possible | 1 bit |
| `binary`, `bytes` | the rest | 8 bits |
| `bits`, `bitstring` | the rest, also if it is no whole number of bytes | 1 bit |
| `utf8`, `utf16`, `utf32` | one character; no size or unit allowed | |

- The other specifiers are `signed`/`unsigned`, `big`/`little`/`native` and `unit:N` with N from 1 to 256. The size counts units: `v:2/unit:8` reads 16 bits, `p:3/binary` 3 bytes.
- `integer` and `float` need a size to have a `unit:`. `binary` and `bits` may do without: `rest/binary-unit:16` matches a rest whose number of bits is a multiple of 16. `bits` always has unit 1 and `bytes` unit 8; another `unit:` there is an error.
- **A size** is an integer literal that isn't negative, a variable, or an expression in parentheses.

```beamtalk
(Binary fromBytes: #(10, 9)) match: [<<0:1, v:7, _/binary>> -> v; _ -> -1]        // => 10
(Binary fromBytes: #(18, 52, 7)) match: [<<v:2/unit:8, _/binary>> -> v; _ -> -1]  // => 4660
(Binary fromBytes: #(0, 65)) match: [<<c/utf16, _/binary>> -> c; _ -> -1]         // => 65
(Binary fromBytes: #(234)) match: [<<_:3, rest/bits>> -> rest class; _ -> nil]    // => Bitstring
```

### Literals in Segments

| Literal | |
|---|---|
| Integer, `0:1`, `-1:8/signed` | of any size |
| Float, `1.5/float` | an integer or character with `/float` is read as a float |
| Character, `$A` | its code point, here one byte 65 |
| String, `"hi"` | its UTF-8 bytes. **Erlang differs:** `<<"é">>` is the bytes 195, 169 here, and the single byte 233 there |
| String with `utf8`, `utf16` or `utf32` | each character in that encoding. Any other type or a size on a string literal is an error |

- **The compiler warns** about a literal that doesn't fit: `<<300>>` in 8 bits, `<<-1:8>>` without `signed`, an integer with `/binary` or `/bits`, a float without `/float`, and a float size other than 16, 32 or 64 bits. In a pattern such an arm never matches. In a construction an integer loses its high bits, and the others fail. Silence the warning with `@expect`.
- It also warns about `<<$é>>`, a character from U+0080 to U+00FF in 8 bits: that is the single byte 233. Write `"é"` or `$é/utf8` for UTF-8.
- An integer beyond 64 bits with `/float` must be one that a float can hold exactly. Otherwise a pattern never matches and warns, and a construction converts it at run time, not always to the nearest float.

### Binary Patterns

Frames with padding show how a size can come from a segment before it:

```beamtalk
data := <<2:8, "body", 0:16>>
room := data size - 1
data match: [
  <<pad:8, body:(room - pad)/binary, _:pad/binary>> -> body asString unwrap;
  _ -> "invalid padding"
]
// => "body"
```

- **In a size only variables, literals, `+`, `-` and `*` are allowed.** The variables may come from segments before it, or from the method. For anything else compute the size first, as `room` above. If it depends on a variable of the same pattern, split the match in two.
- **A binary inside a tuple** is matched after the tuple. Its sizes may use variables of the tuple and of a binary before it, `{n, <<head:n/binary, _/binary>>}`, but no segment of the same binary and no expression. For those, match the binary by itself.
- **A `String` is matched by its UTF-8 bytes,** also inside a tuple: `<<"GET ", rest/binary>>` matches `"GET /x"`.
- `/binary` gives a `Binary`, never a `String`. `/bits` gives a `Binary` for whole bytes, otherwise a [`Bitstring`](guide-text-and-numbers.md#bitstrings), which only understands messages about bits.
- A failed match doesn't say where or why. The `_` arm is the place to report it.

### Building Binaries

```beamtalk
v := 4660
<<v:16/little>> toBytes                       // => #(52, 18)
<<-2:16/signed>> toBytes                      // => #(255, 254)
<<1.5:32/float>> toBytes                      // => #(63, 192, 0, 0)
<<"é">> toBytes                               // => #(195, 169)
<<"hi"/utf16>> toBytes                        // => #(0, 104, 0, 105)
name := "hé"
<<(name size):8, name/binary>> toBytes        // => #(2, 104, 195, 169)
<<1:3>> class                                 // => Bitstring
v := 1
<<16:8, v/binary>>                            // => ERROR: segment 2 of type 'binary': expected a binary but got: 1
```

- **A value is a variable, a literal, or anything in parentheses:** `<<(self.len):8>>`, `<<(a + b):4>>`. A size in parentheses may be any expression, unlike in a pattern: `<<p:(p size - 1)/binary>>`.
- A `String` in a variable gives its UTF-8 bytes with `/binary`, `/bytes` or `/bits`.
- **Values and sizes are evaluated from left to right,** each value before its size. A later segment sees what an earlier one assigned.
- **The answer is a `Binary`,** or a `Bitstring` if it is no whole number of bytes. It is never a `String`: send `asString`. The type checker says `Bitstring | Binary` if it can't know: use an arm `b :: Binary`.
- **Failures raise `argument_error`:** a value of the wrong kind, a size that is negative or no integer, or one larger than the binary. The message names the segment, counted from 1, its type and the value. If the compiler can see that a construction must fail, the message may be just "invalid argument".
- The error's `details` have `segment`, `segment_type`, `failure` (`#type`, `#size`, or another reason of Erlang's such as `#short` or `#unit`) and `value` (for `#size` the size). The message shows only the start of a long value, and no fields of an object with its own `printString`.
- `<<` is no operator: `a << b` is a syntax error.
