# Types

Part of the [language guide](beamtalk-language-features.md): annotations, typed classes, `late` slots and what the checker reports.

| You want | Use |
|---|---|
| to say what a method takes and answers | `deposit: amount :: Integer -> Integer` |
| the compiler to ask for types in a whole class | `typed` before the class header |
| a field that may be `nil` | `state: owner :: String \| Nil = nil` |
| a slot that a later call fills, without `nil` checks | `late state: file :: String` |
| to tell the checker a type that it can't know | `count :: Integer := opts at: #count` |
| to pass a class around | `Counter class` |
| to silence a type warning | `@expect type` |

Types are optional. They are checked when the code is compiled, have no effect at run time, and a type that doesn't fit is a warning, not an error. A few mistakes [are errors](#what-is-an-error).

## Annotations

```beamtalk
typed Actor subclass: TypedAccount
  state: balance :: Integer = 0
  state: owner :: String = ""

  deposit: amount :: Integer -> Integer =>
    self.balance := self.balance + amount
    self.balance

  balance -> Integer => self.balance
```

An annotation is `::` and a type after a name, and `->` and a type before the `=>` of a method:

```beamtalk
typed Value subclass: Percent
  field: n :: Integer = 0

  // several parameters, and a class-side method that may fail
  class from: part :: Integer of: whole :: Integer -> Result(Self, Symbol) =>
    whole =:= 0
      ifTrue: [Result error: #empty]
      ifFalse: [Result ok: (self new: #{#n => part * 100 div: whole})]

  // a binary method
  + other :: Percent -> Self => self withN: self.n + other n

  // a union: one type or the other
  label: long :: Boolean -> Integer | String =>
    long ifTrue: ["{self.n} percent"] ifFalse: [self.n]

((Percent from: 1 of: 4) unwrap + (Percent from: 1 of: 2) unwrap) label: true   // => "75 percent"
```

- **Fields:** the default and every assignment are checked against the type. With a type, the default may be left out: see [Fields Without a Default](#fields-without-a-default).
- **Overrides:** a parameter may be wider than the parent's and the return type narrower, never the other way round. Methods that a class gets through `uses:` are compared with the protocol in the same way. A class fits a protocol if it conforms: a parent's `-> Drawable` may become `-> Circle`.

### Forms of a Type

| Type | Means |
|---|---|
| `Integer`, `Printable`, `Timeout` | a class, a [protocol](guide-generics-protocols-traits.md#using-protocols-as-types) or an [alias](guide-unions-and-shapes.md#type-aliases) |
| `List(Integer)`, `Result(String, Error)` | a [generic class](guide-generics-protocols-traits.md#using-generic-types) with its type arguments |
| `Block(Integer, String)` | a block: the types of its arguments, and last that of its result |
| `Integer \| Nil`, `Tuple \| false` | a [union](guide-unions-and-shapes.md#union-types). `nil` and `false` may be written for `Nil` and `False` |
| `#north`, `Symbol \ #north`, `A & B` | a [symbol](guide-unions-and-shapes.md#union-types), a [difference, an intersection](guide-unions-and-shapes.md#difference-and-intersection-types) |
| `#{#x => Integer}` | a [shape](guide-unions-and-shapes.md#shape-types): a dictionary with known keys |
| `E`, `R` | a [type parameter](guide-generics-protocols-traits.md#generic-classes) of the class or the method |
| `Self`, `Self(R)`, `Self class` | [the receiver's class](#self) |
| `Counter class`, `Transport class` | [a class object](#class-objects) |
| `Protocol` | a protocol itself, as an object |

### Self

`Self` is the class of the receiver at the place of the send. `aList select: [...]` answers a `List(Integer)` if `aList` is one, and `aSet select: [...]` a `Set(Integer)`.

- It is allowed in return types only, also inside another type: `-> Result(Self, Error)`. As a parameter type it is an error.
- The type arguments of the receiver are kept: on a `Box(Integer)`, `-> Result(Self, Error)` is `Result(Box(Integer), Error)`.
- **`-> Self class`** is the class of the receiver, as `class` and `species` answer it. The method must answer the receiver's own class or a subclass of it. `species -> Self class => List` in a class that is no `List` is an error: declare `-> List class`.

**`-> Self(R)`** is the receiver's class with new type arguments. `Collection(E)` declares `collect: block :: Block(E, R) -> Self(R)`, so collecting changes the type of the elements and keeps the class:

| Receiver | `collect:` to a `String` answers |
|---|---|
| `List(Integer)`, `Set(Integer)` | `List(String)`, `Set(String)` |
| `Dictionary(K, V)`, which extends `Collection(V)` | `Dictionary(K, String)` |
| a class that fixes the parameter (`Collection(Integer) subclass: …`) | `Collection(String)`, unless it overrides the method, as `Interval` does with `-> List(R)` |
| a class without parameters (`Tuple`, `String`) | its own class |

- The arguments of `Self(…)` stand for the type parameters of the class that declares the method, in order, one for each.
- It must be the whole return type of an instance method of a generic class. Anywhere else (a parameter, field, local, protocol, class-side method, or `Self(R) | Nil`) it is an error.
- An untyped block gives `Dynamic` for `R`. An override's return type must fit what `Self(…)` means for its class.

### Class Objects

`Counter class` is the type of the class `Counter` itself, as opposed to one of its instances. You can use it wherever a type goes, for example `field: actorClass :: Actor class | Nil = nil`.

```beamtalk
klass := Percent                       // Percent class
(klass new: #{#n => 5}) n              // => 5
```

- A class name in an expression has this type without an annotation, so class-side messages are checked, also through variables and collections.
- `C class` fits `Class`, `Behaviour` and `Object`. The other way, a value typed `Class`, `Behaviour` or `Object` is accepted where `C class` is expected, as an argument, as a return value and for a local with a type, since it may hold that class. A field with a type warns.
- `new` on a `C class` answers a `C`; on an abstract class such as `Collection` the type is `Dynamic`, since the send is an error.
- There are no type arguments: `List class`, not `List(E) class`.
- For a protocol `P`, `P class` is any class that conforms to `P`: see [Class Method Requirements](guide-generics-protocols-traits.md#class-method-requirements).

### Block Parameters

```beamtalk
#(1, 2, 3) collect: [:x :: Integer | x + 1]            // => #(2, 3, 4)
[:x :: (Integer | String) | x] value: "a"              // => "a"
```

- A union, `&` or `\` type needs parentheses, because the first `|` ends the parameters. Without them it is a compile error.
- **Mostly you need no annotation.** The type comes from the message that the block is an argument of, from the method's `-> Block(P, R)` if the block is what the method answers, or from a local `f :: Block(P, R) := [:x | …]`. Blocks inside a `#(…)` or `#{…}` literal get no type: annotate them.
- An annotation wins over the inferred type. One that is unrelated to the expected type warns.
- In a method of a generic class, `[:y :: E | …]` means the same `E` as in the method's own signature. The checker accepts a value of type `E` wherever another type is expected.

### What Is an Error

Everything else that the type checker finds is a warning or a hint. These stop the compilation:

- a form that isn't allowed where it stands, such as `Self` for a parameter
- a `-> Self class` method that answers a class outside its own hierarchy
- a destructuring pattern that is certain to fail: the wrong number of elements, or a literal of the wrong kind
- a `matchExhaustive:` that isn't proven exhaustive, and a `match:` with constructor arms (`Result ok:`) that leaves out a variant: see [Match Expression](guide-pattern-matching.md#match)

## Typed Classes

`typed` makes the compiler ask for the types that are missing. Annotations are checked in every class, with or without it.

```beamtalk
typed Actor subclass: BankAccount
  state: balance = 0           // warning: Missing type annotation for state field `balance`
  state: owner :: String = ""

  process: handler =>          // warning: no type for `handler`, and no return type
    handler doWork             // warning: expression inferred as Dynamic in typed class
```

- Every method needs types for its parameters and its result.
- An expression whose type is `Dynamic` warns where the type gets lost. What follows from it isn't warned about again.

### Dynamic

`Dynamic` is the type of an expression that the checker knows nothing about. Everything is allowed on it. A hover in the editor shows the reason, for example ``Identifier: `handler` — Type: Dynamic (unannotated return)``:

| Reason | What happened | What to do |
|--------|-------------|-------------|
| unannotated parameter | the parameter has no type | add `:: Type` |
| unannotated return | the method has no return type, and its body doesn't tell | add `-> Type` |
| dynamic receiver | the receiver is `Dynamic`, so the answer is too | fix the type of the receiver first |
| ambiguous control flow | the branches have incompatible types | annotate the branches |
| untyped FFI | the Erlang function has no spec, or one that says nothing | add a `-spec` to the Erlang module |
| unresolved selector | no visible method answers the message, but the checker doesn't see the whole class: it has a `doesNotUnderstand:args:`, or an unknown ancestor. If it does see the whole class, it reports does-not-understand instead | check the spelling; use `@expect type` if the class answers it dynamically |
| *(none)* | no specific reason | |

## Local Variable Type Annotations

`name :: Type := expr` gives a local a type. Use it where the checker can't know: answers of Erlang functions, deserialized data, untyped code.

```beamtalk
opts := #{#max => 10, #name => "job"}
max :: Integer := opts at: #max
content := Binary serialize: #{"a" => 1}
dict :: Dictionary(String, Integer) := Binary deserialize: content
dict at: "a"                                  // => 1
```

- The declared type replaces the type of the right-hand side. A type that is unrelated to it (`x :: Integer := "hello"`) warns.
- **A narrower type is an unchecked cast.** If the right-hand side is `Dynamic`, `Object` or wider than the declared type, the checker believes you. If you are wrong, the failure comes later and somewhere else.
- `beamtalk type-coverage` counts these casts per class and in total, and lists them with `--detail`. They don't lower the coverage percentage.
- The lint `narrowing-cast` flags each one. It is off by default: set `narrowing-cast = "lint"` (or `"hint"`, `"warn"`, `"error"`) under `[diagnostics]` in `beamtalk.toml`. Of the `@expect` categories only `@expect all` suppresses it.
- An annotation that only repeats the known type gets the lint "Redundant type annotation". A wider one (`status :: Integer | Nil := nil`) is fine. Neither counts as a cast. An alias is judged by what it stands for.

## Fields Without a Default

```beamtalk
Value subclass: Snapshot
  field: count :: Integer             // must be set
  field: label :: String | Nil        // may be nil
  field: width :: Integer = 0         // has a default
  field: note                         // no type: nil until it is set

Snapshot new: #{#count => 3}          // => _
Snapshot new                          // warning: `Snapshot new` supplies no `count`
// => Snapshot(count: nil, label: nil, note: nil, width: 0)
```

A slot has to be set if it has a type, no default, a type that doesn't admit `nil`, and isn't `late`. The compiler warns where an object is made without it: at `new` and `spawn`, and at `new:` and `spawnWith:` with a literal map that omits it. A map that isn't a literal is not looked at. For an actor it is enough that an `initialize` of the class or an ancestor assigns the slot.

To fix it, supply the slot there, give it a default, widen the type with `| Nil`, or declare it [`late`](#late-slots) (actors only).

- **An actor is checked again at run time:** `spawn` raises `UninitializedStateError`. **A Value is not.** `Snapshot new` answers an object with `nil` in `count`, so in a project with many Values it pays to make the warning an error: `definite-assignment = "error"` under [`[diagnostics]`](beamtalk-packages.md#diagnostics-section).
- **Deserialized Values aren't checked:** `Binary deserialize:` makes an object without `new`. For a class that is stored and read back, give such a field a default or `| Nil`.
- It is a hint, not a warning, if the checker doesn't see everything: an unknown or `native:` ancestor, or, in an actor, a `fieldAt:put:` or `perform:` that may set the slot.
- It has no `@expect` category of its own. A test that leaves a slot out on purpose uses `@expect all`.

## Late Slots

A `late` slot has no value after `initialize`; a later call sets it. Its type stays free of `nil`, so reads need no `nil` check:

```beamtalk
typed Actor subclass: LogWriter
  late state: file :: String          // not `file :: String | Nil = nil`
  state: lines :: Integer = 0

  open: name :: String -> Nil =>
    self.file := name
    nil

  close -> Nil =>
    (self hasField: #file) ifTrue: [self clearField: #file]
    nil

  isOpen -> Boolean => self hasField: #file
  file -> String => self.file

w := LogWriter spawn
w isOpen                 // => false
w file                   // => ERROR: UninitializedStateError
w open: "a.log"          // => nil
w file                   // => "a.log"
w close                  // => nil
w isOpen                 // => false
```

- Reading an unset slot raises `UninitializedStateError`, with `self.file` and with `fieldAt: #file`.
- `hasField: #file` tells whether it is set, `clearField: #file` unsets it.
- A value in `spawnWith:` sets it too, which is handy to inject a substitute in a test: see [Types of Actor Messages](guide-actors.md#types-of-actor-messages).
- Set means that something was stored, not that it fits: a `nil` that arrives by `fieldAt:put:`, `perform:` or a non-literal `spawnWith:` map counts, and the read answers `nil`.
- Changing a slot to or from `late` changes the shape of the state: bump `shapeVersion:`, see [Chain and reconcile semantics](guide-live-code.md#what-happens-to-the-fields).

**When to use it.** For something that is acquired once by a call and stays right until it is released: a subprocess, a listener, an open file. Ask whether an old value could be wrong. A reference to another actor becomes stale when a supervisor restarts that actor, so look the actor up by name in a method each time instead. If `nil` has a meaning of its own, keep `| Nil`.

**Where it is allowed.** On a `state:` of an actor, before the keyword. These are errors:

| Declaration | Why |
|---|---|
| `late state: x` | needs a type |
| `late state: x :: T \| Nil` | the type admits `nil`. So do `Object`, `ProtoObject`, `Dynamic`, and an alias or protocol that `nil` fits |
| `late state: x :: T = v` | a slot with a default is never unset |
| `late field: x :: T` in a Value | a Value is complete when it is made. Use `\| Nil = nil`, or keep the resource in an actor |
| `late` in a `native:` actor or an `Object` class | these have no slots at all |

Elsewhere `late` is an ordinary name (`late := 1`).

**Guard reads in `terminate:` and `handleInfo:`.** A direct read of a `late` slot there, or in a method that they call on `self`, warns unless it is inside `(self hasField: #file) ifTrue: […]`. In `terminate:` the error would be swallowed and the rest of the cleanup skipped; in `handleInfo:` it would crash the server. No `@expect` category names this warning; its key under `[diagnostics]` is `unguarded-late-read`.

### Asking for Slots

```beamtalk
LogWriter fieldKinds     // => #{#file => #late, #lines => #eager}
```

- `fieldKinds` lists the slots that the class declares, `allFieldKinds` also the inherited ones. A `late` slot is always listed.
- An instance's `fieldNames` lists the slots that have a value, so an unset `late` slot is missing there.
- `hasField:` and `clearField:` are methods of `Object`. On a Value, `hasField:` tells whether the field is declared, and `clearField:` raises the same "Cannot modify slot on value type" error as `fieldAt:put:`. On a primitive such as `3`, `hasField:` answers `false`.
- A class has no slots: `SomeClass fieldAt: #x`, `fieldAt:put:`, `hasField:` and `clearField:` raise `does_not_understand`, also on `self` in a class method, unless the class defines a class method of that name. Read a class's constant with its class method.

## Unknown Type Names

```beamtalk
Value subclass: Tag
  label: s :: Strng -> String => s   // warning: unknown type `Strng` (did you mean `String`?)
```

A name in a type must be a class, protocol, alias or type parameter. Any other name warns, in every class, typed or not, and at every place: also inside `List(Strng)`, in an alias, a superclass argument, a `uses:` line, a block parameter or a local. The checker accepts an unknown type almost anywhere, so a typo would switch most checks off.

- Classes in other files of the package and in dependencies are known. A file that is compiled without its project isn't checked if it sees no other class.
- For a class that exists only at run time, use `@expect unresolved_class`.
- An unknown superclass is reported in the same category; the class is then compiled as an actor.

## Suppressing Type Warnings with @expect type

```beamtalk
typed Actor subclass: Dispatcher
  process: handler :: Object -> Object =>
    @expect type
    handler doWork    // no warning
```

`@expect type` silences all type warnings of the next expression: mismatches, does-not-understand hints and `Dynamic` in a typed class. `@expect all` silences more. Other categories and the rules for all of them are in [Diagnostic Suppression](guide-tests-and-warnings.md#silencing-a-warning-with-expect).

- **Write it on a line of its own,** before the expression. `@expect type nil`, `x := @expect type`, a method that consists of a directive only, and a directive with nothing below it at the prompt are compile errors.
- **A directive that matches nothing is reported as stale.** Two exceptions: in a `.bt` file outside any package, a directive that rests on inferred types (`type`, `dnu`, `all` and the like) is never called stale, because the types of Erlang functions are missing there. And a directive with several categories is stale only if every one of them was checked: `build` doesn't judge `@expect dead_assignment, dnu` around a block, since only `lint` looks for that dead assignment.

## Names a Variable Cannot Have

`nil`, `true`, `false`, `self` and `super` can't be the name of a local variable, a method or block parameter, or a variable in a pattern:

```beamtalk
nil := 5
// => ERROR: `nil` cannot be the name of a local variable
[:true | true] value: 5
// => ERROR: `true` cannot be the name of a block parameter
```

- `nil` in a `match:` arm tests for `nil`.
- A block parameter may be `self`, for a method that is given to a [`ClassBuilder`](guide-classes-and-values.md#building-a-class-at-run-time) as a block: `[:self | self name]`. In any other block use another name: there `self name` goes to the parameter, but `self.name` still reads a field of the method's receiver.
- A field may have any of these names, since it is read through its receiver (`self.nil`).
