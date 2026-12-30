# Unions, Aliases and Shapes

Part of the [language guide](beamtalk-language-features.md): union types, narrowing, named aliases and shape types.

| You want to say | Write |
|---|---|
| a value may be `nil` | `String \| Nil` |
| one of several types | `Integer \| String` |
| one of a few symbols | `#north \| #south \| #east \| #west` |
| a name for a type that you use often | `type Direction = #north \| #south` |
| a dictionary with these keys | `#{#x => Integer, ?#label => String}` |
| a class **and** a protocol | `Integer & Printable` |
| every symbol but this one | `Symbol \ #north` |

**On this page:** [Union Types](#union-types) · [Control Flow Narrowing](#control-flow-narrowing) · [The Type of a Conditional](#the-type-of-a-conditional) · [Type Aliases](#type-aliases) · [Shape Types](#shape-types) · [Difference and Intersection Types](#difference-and-intersection-types)

## Union Types

```beamtalk
ages := #{"Ada" => 36}
age :: Integer | Nil := ages at: "Bob" ifAbsent: [nil]
age isNil ifTrue: ["unknown"] ifFalse: [age + 1]          // => "unknown"
```

- **Every member must understand a message.** On `x :: Integer | String`, `x asString` is fine, `x size` and `x + 1` get a hint that names the member that doesn't. Test the value first and the checker knows more: see [Control Flow Narrowing](#control-flow-narrowing).
- **`Nil` is the exception.** On `name :: String | Nil`, `name size` gets no hint, although it fails for `nil`. You do get one where you pass `name` to a parameter of type `String`.
- `nil` and `false` may be written for `Nil` and `False`: `String | nil`, or `Tuple | false` for an Erlang function that answers a tuple or `false`.
- **A symbol is a type:** `ms :: Integer | #infinity`, `policy :: #temporary | #transient | #permanent`. It understands what a `Symbol` does. A misspelt symbol warns where a value goes into such a type.

## Control Flow Narrowing

After a test the checker knows more about a variable:

```beamtalk
typed Value subclass: Sizes
  sizeOf: name :: String | Nil -> Integer =>
    name isNil ifTrue: [^0]
    name size                                  // a String from here on

  weightOf: x :: Object -> Integer =>
    (x isKindOf: Integer) ifTrue: [^x + 1]     // an Integer in the block
    (x isKindOf: List) ifFalse: [^0]
    x size                                     // a List from here on

Sizes new sizeOf: nil                 // => 0
Sizes new weightOf: #(7, 8, 9)        // => 3
```

### Tests

| Test | If true, `x` is | If false, `x` is |
|---|---|---|
| `x isNil`, `x =:= nil`, `x == nil` | `nil` | not `nil` |
| `x notNil`, `x =/= nil`, `x /= nil` | not `nil` | `nil` |
| `x isKindOf: Foo` | a `Foo` | the type without `Foo` (`T \ Foo`) |
| `x class =:= Foo`, only in this form | exactly a `Foo`, no subclass | as before |
| `x =:= #sym`, `x == #sym` | `#sym` | the type without `#sym` |
| `x =:= false`, `x == false`, and the same with `true` | `False` | the type without `False` |
| `x respondsTo: #sel` | as before, if the class of `x` has `sel` (a `nil` in the type goes away when `nil` has no `sel`). Otherwise the protocol that requires `sel`, if there is exactly one. Otherwise unchecked: no message to `x` gets a hint | as before |
| `x isError`, `x isOk` of a local `x :: Result(T, E)` | see below | |

- The operands of a test with `nil`, a symbol or a boolean may be in either order. With a symbol, `/=` and `=/=` are the opposite test, as with `nil`; with `true` or `false` they tell nothing.
- **`not` swaps the two columns.** It works in every position: `x isNil not ifTrue: […]`.
- **A test can assign:** `(x := self next) notNil` is a test of `x`.
- **A local can hold a test:** after `c := x notNil`, `c ifTrue: […]` narrows `x`, until `c` or `x` is assigned again, or if a block assigns either. This doesn't work for a test of a field.
- **A field** (`self.name isNil`) narrows like a local, until it is written. In an actor also until any message goes to `self` or `super`, since the method may change it. Copy it to a local if you need it for longer.
- **A parameter with a protocol type** gets the class: with `x :: Printable`, `(x isKindOf: List) ifFalse: [^""]` leaves a `List`.
- **`Result`:** in `x isError ifTrue: […]`, `x isOk ifFalse: […]`, `x ifError: […]` and the error block of `ifOk:ifError:`, `x` is known to be the error. There `^x` fits every return type `Result(U, E)`, whatever `U` is. This holds in these blocks only, not for the rest of the method.
- A test that can never be true gets a hint: `n =:= false` after `n := 3`, or `p =:= #c` with `p :: #a | #b`. For a class or a boolean there is none if the type comes from an annotation, since the annotation may be wrong. A test for `nil` never gets one.

### Where a Test Holds

| Code | What the checker uses |
|---|---|
| `test ifTrue: [A] ifFalse: [B]` | true in `A`, false in `B` |
| `test ifTrue: [^…]`, also with `ifFalse:` | false for the rest of the method. So also for a block that always raises: `self error:`, `notImplemented`, or any method declared `-> Never` |
| `test ifFalse: [^…]` | true for the rest of the method |
| `test and: [B]`, `test or: [B]` | true in `B`, or false in `B` |
| `[test] whileTrue: [A]` | true at the start of `A`, false after the loop |
| `[test] whileFalse: [A]` | false at the start of `A`, true after the loop |
| `x ifNotNil: [:v \| …]`, also with `ifNil:` | `v` is not `nil` |

### Assigning in a Block

After a conditional, a variable that a block assigned has the type from each way through it: the assigned type where the block ran, and what the test says of the old value where it didn't. So a default replaces the `nil`:

```beamtalk
names := #{"a" => "Ann"}
name := names at: "b" ifAbsent: [nil]          // String | Nil
(name isNil or: [name isEmpty]) ifTrue: [name := "nobody"]
name size                                      // => 6
```

`name` is a `String` in the last line. The same holds for `name ifNil: [name := "nobody"]`. If the test says nothing about the variable, its old type stays part of the new one. That is also so for a block that isn't an arm of a conditional, such as the one of `do:`.

After a `match:` whose arms cover every value, the old type stays only through the arms that don't assign the variable:

```beamtalk
level := 2
label := nil
level match: [1 -> label := "low"; _ -> label := "high"]
label size                                     // => 4
```

If no arm may match, because none is a `_` arm or its like, or only one with a `when:` guard, the old type stays.

### Tests with and: and or:

- **`a and: [b]` is true:** both tests hold. `(a notNil and: [k isKindOf: Foo]) ifTrue: […]` narrows `a` and `k`.
- **`a or: [b]` is false:** neither holds. `(a isNil or: [b isNil]) ifTrue: [^nil]` leaves both not `nil`.
- **The other way round it isn't known which side decided.** Nothing is narrowed after `(p or: [x notNil]) ifTrue:`. Only a variable that both sides test gets the union of the two types.
- A part that the checker can't read, such as a call or a plain `Boolean`, tells nothing and doesn't disturb the rest.

### Loops

The condition runs again before each round, so its test holds at the start of the body:

```beamtalk
parents := #{"leaf" => "branch", "branch" => "root"}
size := 0
node := parents at: "leaf" ifAbsent: [nil]     // String | Nil
[node notNil] whileTrue: [
  size := size + node size                     // node is a String here
  node := parents at: node ifAbsent: [nil]     // String | Nil again, from here on
]
size                                           // => 10
node                                           // => nil
```

- An assignment in the body ends the narrowing for what follows it, also one in a nested block or a `match:` arm. An inner block that runs more than once and assigns the variable never sees the narrowed type.
- The last expression of the condition block counts. Both blocks must be written in place, not held in a variable.
- After the loop the opposite holds only if the loop is a statement of its own.
- In `[(a := self next) notNil and: [(b := self next) notNil]] whileTrue: […]` only `a` is narrowed: an assignment inside the block of `and:` or `or:` drops what is known of that variable.

### What the Checker Misses

- **A field that changes unseen:** by a send through another name for `self` (`me := self. me reset`), by a block that is stored and run later, by a send to `self` late in a block that runs more than once, or by a block that ends in an error, if the method that runs it catches the error. The narrowed type may then be wrong. Use a local.
- **`^` in a method without a declared return type:** callers get the type of the last statement only. With `x isNil ifTrue: [^"none"]. 3` that is `Integer`. If the return type is declared, each `^` is checked against it.

## The Type of a Conditional

| Expression | Type |
|---|---|
| `flag ifTrue: [42] ifFalse: [0]` | what the blocks answer: `Integer`, or a union if they differ |
| `flag ifTrue: [1]` | `Boolean \| Integer`: if `flag` is false, the answer is `flag` itself |
| `name ifNil: ["unknown"] ifNotNil: [:n \| n size]` | `String \| Integer` |
| `count ifNil: ["none"]`, with `count :: Integer \| Nil` | `Integer \| String` |
| `name ifNotNil: [:n \| n size]` | `Integer \| Nil` |

A block that leaves the method with `^` adds nothing: `name ifNil: [^nil] ifNotNil: [:n | n]` is a `String`.

## Type Aliases

`type` gives a type a name:

```beamtalk
/// Where to go.
type Direction = #north | #south | #east | #west
// => "Direction"

Value subclass: Compass
  heading: h :: Direction -> Integer =>
    h matchExhaustive: [
      #north -> 0;
      #south -> 180;
      #east  -> 90;
      #west  -> 270
    ]

Compass new heading: #east            // => 90
wrong :: Direction := #nroth          // => #nroth  // warning: declared as Direction (#north | #south | #east | #west)
```

- **An alias is only another way to write the type.** Two aliases for the same type are interchangeable, and nothing of it exists at run time.
- **Add a member, and the compiler shows you what to change:** each `matchExhaustive:` that misses it is an error, and a `match:` without a `_` arm warns: ``non-exhaustive match: `#west` is not handled``. See [Match Expression](guide-pattern-matching.md#match).
- The right side can be any type: `Integer | #infinity`, `List(Integer)`, `Integer & Printable`, `Symbol \ #reserved`, a [shape](#shape-types), another alias. A long union may start each line with `|`, as `beamtalk fmt` writes it.
- A name has at least two letters (single letters are type parameters) and can't be that of a class or protocol. Two aliases that differ only in capitals and underscores (`MyType`, `My_type`) can't be declared in one file, used in one class or loaded in one workspace.
- An alias stands at the top level of a file. A file may contain nothing else. `type` stays an ordinary name elsewhere (`type := 5`).
- Aliases of the standard library, such as `Timeout` and `RestartStrategy`, are available everywhere.

### Aliases with Parameters

```beamtalk
type Option(T) = T | Nil
type Table(V) = Dictionary(String, V)

stock :: Table(Integer) := #{"apple" => 3}
found :: Option(Integer) := stock at: "pear" ifAbsent: [nil]      // => nil
```

- Parameters start with an uppercase letter. An empty list, a parameter that is declared twice, has the name of a class, protocol or alias, or takes arguments itself (`F(T)`) is an error. One that the right side doesn't use warns.
- A missing argument is `Dynamic`, an extra one is ignored; both warn. A bare `Option` doesn't warn, and means `Dynamic | Nil`.

### Recursive Aliases

```beamtalk
type Nested = Integer | String | List(Nested)
// => "Nested"
n :: Nested := #(1, #("two"))
// => #(1, #("two"))
```

- The alias must refer to itself inside a type such as `List(…)`, `Block(…)` or a field of a shape. `type Loop = Loop | Integer` is an error, also through other aliases or files. So is a recursive reference on the right of `\`, and `Self` in a recursive alias.
- **A recursive alias can't have parameters yet:** `type Tree(T) = T | List(Tree(T))` is an error.
- It is checked like the union it stands for: `n size` gets a hint, because an `Integer` doesn't understand it. `isNil`, `isKindOf:` and `match:` narrow it: in an arm `l :: List`, `l first` is a `Nested`.
- If all arms of a `match:` are `nil`, `x :: C`, `_` or variable patterns, an arm `x :: C` covers the member `C(…)` whatever its type arguments. With an arm that takes the value apart (`#(h | t)`, `Result ok: v`), `matchExhaustive:` over such a union can't be verified, which is an error.

### Visibility

Aliases are visible to packages that depend on yours. `internal type ParserState = Integer | String` is for the own package only.

- An internal alias in a public signature or in a public alias is an error, as for [internal classes](guide-names-and-visibility.md#visibility).
- A recursive internal alias can't stand in any signature of an exported package, not even in an internal class or method. Make it public.

### Aliases in the REPL

- `type …` at the prompt answers the name and holds for the session. It hides an alias of the standard library with the same name.
- `:help Direction` and `Beamtalk help: Direction` show the declaration, what it stands for and the doc comment (`///`).
- The prompt also knows the aliases of the project and the public ones of its dependencies, once their files are loaded.
- **Declaring it again** replaces it. Loaded classes that use it are checked again, and new warnings appear with the workspace's other findings. A new declaration that isn't valid is rejected, and the old one stays. Code that was checked before may show the type as `Dynamic` ("type alias redefined") until it is compiled again.

In Erlang specs an alias becomes a named type: see [Dialyzer Spec Generation](guide-generics-protocols-traits.md#dialyzer-spec-generation).

## Shape Types

A shape is the type of a dictionary with known symbol keys, each with a type of its own. It is written like the literal:

```beamtalk
type Spot = #{#x => Integer, #y => Integer, ?#label => String}

spot :: Spot := #{#x => 1, #y => 2}
spot at: #x                          // => 1    // an Integer
spot at: #z ifAbsent: [0]            // => 0    // warning: `#z` is not a key of Spot
half :: Spot := #{#x => 1}           // => _    // warning: missing required key `#y`
```

- **`#k => T` is required, `?#k => T` may be missing.** `#k => T | Nil` is something else: the key is there and may hold `nil`.
- **A shape is closed:** a key that it doesn't name warns, with a suggestion for a misspelt one. With `...` at the end it is open: `#{#kind => Symbol, ...}` allows other keys. Use that for maps to which other layers add keys.
- **A literal needs no annotation.** `#{#body => "ok", #timeout => 5000}` has the type `#{#body => String, #timeout => Integer}`, so it is checked key by key when you pass it on. A literal with a key that is not a symbol literal is a `Dictionary(K, V)`.
- **Nothing is checked at run time.** The value is an ordinary `Dictionary`.
- The editor completes the keys after `at: #`, and shows the type of a key on hover.

### When to Use a Shape

- **Good for** option sets and other maps that the program builds itself: `#{?#maxFrameSize => Integer, ?#compress => Boolean}`.
- **Not for** maps whose keys are added at run time, or option bags that many callers share. Use `Dictionary(Symbol, Object)`.
- **Not for JSON or YAML.** Their keys are strings, and a shape would promise what nobody checked. Turn such data into a [Value class](guide-classes-and-values.md#values) where it comes in.
- Values that need a certain range, and maps that callers build dynamically, still need a check at run time.

### Reading and Writing Keys

The key must be a literal, or a local that holds one:

| Operation | Required key | Optional key | Key not in the shape |
|---|---|---|---|
| `at: #k` | `T` | `T`, raises if it is missing | closed: warning, open: `Object` |
| `at: #k ifAbsent: [b]` | `T` | `T \| B` | closed: warning, open: `Object \| B` |
| `at: #k ifPresent: [:v \| …]` | `v` is a `T` | `v` is a `T` | closed: warning, open: `v` is an `Object` |
| pattern `#{#k => v}` | `v` is a `T` | `v` is a `T` | closed: warning, open: `v` is an `Object` |
| `at: #k put: v` | the shape with the type of `v` for `#k` | the same, now required | the shape with `#k`, required |

For all other messages (`keys`, `do:`, `collect:`, `removeKey:`, `merge:`, …) a shape is a `Dictionary(K, V)`. On `Spot | Nil` the answer is the union of what each member gives.

### Shapes and Dictionaries

| From | To | Fits if |
|---|---|---|
| shape | shape | every required key of the target is required in the source and its type fits. Keys that the target doesn't name are allowed only if it is open |
| closed shape | `Dictionary(Symbol, V)` | every value type fits `V`. So `Dictionary(Symbol, Object)` takes every closed shape: use that for a general helper |
| open shape | `Dictionary(K, V)` | `K` and `V` are `Object` or `Dynamic`. `Dictionary(Symbol, Object)` doesn't take it; plain `Dictionary` does |
| `Dictionary`, `Dictionary new`, one with a `Dynamic` argument | shape | always, without a warning |
| `Dictionary(Symbol, Object)` | shape | never as an argument. Give it to an annotated local first, which is an [unchecked cast](guide-types.md#local-variable-type-annotations) |

- **Erlang specs:** a map type with atom keys becomes a shape: `k := T` is required, `k => T` optional, and a general entry such as `atom() => term()` adds `...`. So `(Erlang uri_string) parse: url` answers a shape with seven optional keys, or the error tuple. Other map types are `Dictionary`.
- **At the REPL** a shape that is written out in a field or signature of a loaded class counts as a plain `Dictionary`, so its keys aren't checked there. Give the shape a name with `type`: that one is checked everywhere.

## Difference and Intersection Types

You rarely write these. The checker uses them itself, so you meet them in messages: after `signal =:= #stop ifTrue: [^nil]`, `signal` is a `Symbol \ #stop`.

```beamtalk
typed Value subclass: Demo
  // a collection that can also be ordered
  countOrdered: items :: Collection(Object) & Comparable -> Integer => items size

  // every symbol but #north
  describe: heading :: Symbol \ #north -> String => heading asString

  go: signal :: Symbol -> String =>
    signal =:= #north ifTrue: [^"home"]
    self describe: signal             // fits: #north is ruled out here

Demo new countOrdered: "abc"          // => 3
Demo new go: #south                   // => "south"
```

**`A & B`: both.** An argument must fit each side: `42` is no collection, and `#(1, 2)` isn't `Comparable`, so both warn above. Inside the method the value understands the messages of either side. Use it for a class and a protocol together, or for two protocols. If one side is enough, write only that. `Integer & String` has no values.

**`Base \ Excluded`: without.** Only symbols can be taken out, and only of `Symbol` or of a type that is made this way. A plain `Symbol` doesn't fit `Symbol \ #north`, since it could be `#north`; test it first, as above. An untyped value fits. For a closed set prefer a union with a name; use `\` to reserve a few: `type PublicTag = Symbol \ (#reserved | #internal)`.

**Precedence:** `&` and `\` bind tighter than `|`, so `Integer | Symbol \ #foo` is `Integer | (Symbol \ #foo)`. Chains go from left to right: `Symbol \ #a \ #b` is `Symbol \ (#a | #b)`. Any type may stand in parentheses. `&` and `\` in one chain need them: `A & B \ #c` is a compile error. The operators exist in types only.

Design records: [set-theoretic type operators](ADR/0102-set-theoretic-type-operators.md).
