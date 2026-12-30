# Generics, Protocols and Traits

Part of the [language guide](beamtalk-language-features.md): type parameters, structural protocols, shared behaviour.

| You want | Use |
|---|---|
| a class that works for any type of element | [a type parameter](#generic-classes): `Value subclass: Box(T)` |
| to accept every object that answers certain messages | [a protocol as a type](#protocols): `thing :: Printable` |
| to share methods between unrelated classes | [a trait](#traits): `uses: Comparable` |
| to share state and a place in the hierarchy | a superclass |
| to choose how an object looks when it is printed | [`printString` and `displayString`](#how-an-object-prints) |
| to look into an object, field by field | [`anObject inspect`](#inspector) |

## Generic Classes

```beamtalk
Value subclass: Box(T)
  field: item :: T

  item -> T => self.item
  map: block :: Block(T, R) -> Box(R) =>
    Box new: #{#item => (block value: self.item)}

box :: Box(Integer) := Box item: 3
(box map: [:n | n asString]) item     // => "3"  // a String
```

- **Type parameters** stand in parentheses after the class name, start with an uppercase letter and are by convention one letter. An empty list (`Foo()`) is an error. Protocols take parameters in the same way.
- They can stand in the types of fields, parameters and return types, also nested: `Block(T, Result(R, E))`. `R` above belongs to the method only: it is what the block answers.
- Types have no effect at run time, and a type that doesn't fit is a warning.

### Using Generic Types

In an annotation, put types in place of the parameters: `r :: Result(Integer, Error)`, `state: store :: Dictionary(K, V) = Dictionary new`. The checker puts them into the signatures of the class: `r unwrap` is an `Integer`, `r error` an `Error`, and `r map: [:v | v asString]` a `Result(String, Error)`.

- **Often you need no annotation.** The named constructors take the types from their arguments: `Result ok: 42` is a `Result(Integer, Dynamic)`, `Result error: #file_not_found` a `Result(Dynamic, Symbol)`.
- A bare `Result` leaves the parameters `Dynamic`, so what `unwrap` answers isn't checked.
- Type arguments for a class or protocol without parameters (`Integer(String)`) and the wrong number of them (`Result(Integer)`) warn, also after `subclass:` and in `uses:`. `Tuple` and `Block` take any number.
- `:help Result unwrap` in the REPL shows the signature as declared, with `T`.

### Block Types

The last type is what the block answers: `Block(R)` takes no argument, `Block(A, R)` one, `Block(A, B, R)` two.

### Subclasses of Generic Classes

Say what the parameters of the superclass are:

| Header | Elements |
|---|---|
| `Collection(E) subclass: Bag(E)` | of type `E` |
| `Collection(Integer) subclass: IntArray` | of type `Integer` |
| `Collection subclass: Bag(E)` | `Dynamic`: the same name links nothing. The compiler gives a hint |

### Which Types Fit

- A `List(Integer)` fits where a `List(Number)` is expected, and so for all type arguments and for what a block answers.
- The arguments of a block fit in both directions: a `Block(Object, Boolean)` for a `Block(Integer, Boolean)`, and the other way round. So `[:i :: Integer | …]` is accepted by `to:by:do:`, which declares `Block(Number, Object)`. If you are wrong, nothing warns. A block argument that is a [shape](guide-unions-and-shapes.md#shape-types) fits only if the block takes what it is given.
- **The handler of `on:do:`** gets the type of the exception class: in `[…] on: TypeError do: [:e | …]`, `e` is a `TypeError`. You may declare a superclass or a subclass of it; an unrelated class (`[:e :: Integer | …]`) warns, since the handler never receives one. The same holds for a handler in a variable of type `Block(P, R)`. If the class isn't known at compile time (a variable, a kind symbol), `e` is `Dynamic`; you may declare it as `Exception` or a class below it. A class of your own with an `on:do:` method is checked against your signature. The handler gets an `Exception` for raw Erlang errors too: see [Erlang FFI](guide-erlang.md#calls).

## Protocols

A protocol is a named set of messages. A class conforms if it answers all of them. It doesn't declare that anywhere.

```beamtalk
Protocol define: Sized
  /// The number of elements.
  size -> Integer

typed Value subclass: Report
  // any object that answers `size`
  line: thing :: Sized -> String => "{thing size} elements"

Report new line: #(1, 2, 3)         // => "3 elements"
Report new line: "four"             // => "4 elements"
Integer conformsTo: #Sized          // => false
```

- The body lists signatures without `=>`. Doc comments (`///`) are allowed on each. A signature with `=>` and a body makes the protocol a [trait](#traits).
- A protocol may have type parameters: `Protocol define: Source(E)` with `next -> E`.
- The names `Printable`, `Comparable`, `Enumerable`, `JsonRepresentable` and `JsonMappable` are taken by the standard library: a protocol of your own with such a name is an error. So is a protocol with the name of a class.

### Using Protocols as Types

- **What you can send:** the messages of the protocol, required and provided, and those that every object answers, such as `printString` and `respondsTo:`. Anything else is a does-not-understand hint. Arguments and answers have the declared types: `thing size` is an `Integer`, `xs elements` on an `Enumerable(Integer)` a `List(Integer)`, and `Self` is the protocol.
- **Where conformance is checked:** wherever a value goes to a place with a protocol type, also `Printable | Nil`: arguments of methods and of typed Erlang calls, return values, slots and their defaults, typed locals, and keys of a shape. The warning names the missing methods.
- A class that overrides `doesNotUnderstand:args:` conforms to every protocol. A value whose class the checker doesn't know completely (`Dynamic`, or an unknown ancestor) is not reported.
- **Two protocols at once:** `items :: Collection(Object) & Comparable`, see [Difference and Intersection Types](guide-unions-and-shapes.md#difference-and-intersection-types). There is no `extending:` for protocols.
- **A type parameter takes no bound:** `Logger(T :: Printable)` is a parse error. Put the protocol on the parameter of the method: `log: item :: Printable`.

### Class Method Requirements

A signature with `class` in front requires a class-side method. With `P class` as a type you can then pass a *class* around, as a strategy:

```beamtalk
Protocol define: Transport
  class send: data :: String -> Result(Integer, Symbol)

Object subclass: Loopback
  class send: data :: String -> Result(Integer, Symbol) => Result ok: data size

Value subclass: Link
  field: transport :: Transport class = Loopback      // any class that conforms

  send: data :: String -> Integer => (self.transport send: data) valueOr: 0

Link new send: "abc"                 // => 3
```

- A class that doesn't conform warns, with the missing selectors: `Integer class does not conform to Transport class`. As above, a class that the checker can't see completely isn't reported.
- A `P class` value understands the `class` messages of `P` and those that every class answers. `new` on it answers a `P`, unless `P` declares its own `class new`.
- `P class` fits `Class`, `Behaviour` and `Object`. A value typed `Class`, `Behaviour` or `Object` is accepted where `P class` is expected, without a warning, since it may hold such a class: as an argument, as a return value and for a local with a type. Only a field with a type warns.
- `P class | Nil` narrows after an `isNil` check, `P class & Q class` requires both, and `P class` fits `Q class` if `P` has every selector of `Q`.
- There are no type arguments: `Collection class`, not `Collection(E) class`.

### Asking at Run Time

```beamtalk
Integer conformsTo: #Printable                 // => true
Integer conformsTo: #NoSuchProtocol            // => false
Integer protocols                              // => #(#Comparable, #Printable)
Protocol requiredMethods: #Printable           // => #(#asString, #printString)
Protocol conformingClasses: #Printable         // => _  // the classes, as a list
```

## Traits

A trait is a protocol that also provides methods. A class gets them with `uses:`. Of the standard library's `Comparable` you write `<`, and get `>`, `<=`, `>=`, `between:and:`, `min:` and `max:`:

```beamtalk
Value subclass: Version
  uses: Comparable
  field: major :: Integer = 0
  field: minor :: Integer = 0

  < other :: Version -> Boolean =>
    self.major =:= other major
      ifTrue: [self.minor < other minor]
      ifFalse: [self.major < other major]

old := Version major: 1 minor: 2
new := Version major: 1 minor: 10
(old max: new) minor             // => 10
new between: old and: old        // => false
```

To write one, give a method in a `Protocol define:` a body:

<!-- btskip: a protocol entered at the prompt can't be named in a `uses:` line, it must be loaded from a file -->
```beamtalk
Protocol define: Describable
  name -> String                                  // required
  summary -> String => "This is {self name}."     // provided

Value subclass: City
  uses: Describable
  field: name :: String = "Oslo"
```

- `uses:` lines come first in the class body, before fields and methods, one trait per line. An actor and a Value can use the same trait.
- Each required method must come from the class, another trait or a superclass. A missing one is a compile error that names it.
- `Self` in a signature becomes the class: `max: other :: Self -> Self` is `max: other :: Version -> Version` in `Version`.
- **Which method wins:** that of the class body, then that of a trait, then the inherited one. Afterwards a provided method is an ordinary method of the class, also for `super`.
- `uses:` with a protocol that provides nothing only checks its requirements here. The compiler gives a hint.
- Only instance methods can be provided, not `class` methods. `hash`, `isNil` and the like [can't be defined](guide-messages.md#names-that-a-class-cant-define) by a trait either. A trait is of no use to an `Object subclass:` without instances.
- A plain name is looked up in the file, then in the package, its dependencies and the standard library. `uses: pkg@Name` means the one of that package. At the REPL prompt, `uses:` finds only protocols that were loaded from a file.

### Conflicts: excluding: and overriding:

`uses: [package@]Name[(Types)] [excluding: #(#sel, …)] [overriding: #(#sel, …)]`

A trait never replaces an inherited method silently, and two traits can't provide the same method. Both are compile errors that show the possible fixes:

```beamtalk
Value subclass: Ranked
  field: rank = 0
  max: _other => self

Ranked subclass: Level
  uses: Comparable overriding: #(#max:)       // take the method of Comparable
  < other :: Level -> Boolean => self.rank < other rank

Ranked subclass: Tier
  uses: Comparable excluding: #(#max:)        // keep the method of Ranked
  < other :: Tier -> Boolean => self.rank < other rank

((Level rank: 1) max: (Level rank: 4)) rank     // => 4
((Tier rank: 1) max: (Tier rank: 4)) rank       // => 1
```

- If two traits provide the same selector, define it in the class or exclude it from one of them.
- `printString` and `displayString` inherited from `Object` or `Value` need no `overriding:`.

### Enumerable

`Enumerable(E)` gives iteration to a class that holds elements. It requires `elements`, a list, and provides `size`, `isEmpty`, `isNotEmpty`, `do:`, `inject:into:`, `select:`, `collect:`, `reject:`, `detect:`, `detect:ifNone:`, `anySatisfy:`, `allSatisfy:`, `noneSatisfy:`, `includes:`, `count:` and `flatMap:`.

```beamtalk
typed Actor subclass: Shelf
  uses: Enumerable(String)
  state: books :: List(String) = #()

  add: book :: String -> Nil =>
    self.books := self.books add: book
    nil

  elements -> List(String) => self.books

shelf := Shelf spawn
shelf add: "Emma"                    // => nil
shelf collect: [:b | b size]         // => #(4)
```

- It works on a snapshot of the elements, and the blocks run in the caller's process. So `^` and writes to outer variables work, also if the receiver is an actor.
- `select:`, `collect:` and `reject:` answer a plain `List`.
- `flatMap:` answers a `List` for every collection: `(1 to: 2) flatMap: [:i | #(i, i)]` is `#(1, 1, 2, 2)`.
- Every `List`, `Set`, `Array` and so on conforms to `Enumerable`.

**If you want `collect:` to answer your own class,** subclass `Collection` instead. Define `size`, `do:`, `printString` and `class withAll:`, which makes an instance from a list:

```beamtalk
Collection subclass: Basket
  field: items :: List = #()
  class withAll: list :: List -> Basket => self new: #{#items => list}
  size -> Integer => self.items size
  do: block :: Block -> Nil => self.items do: block
  printString -> String => "Basket"

((Basket withAll: #(1, 2, 3)) collect: [:x | x * 2]) class  // => Basket
```

A class that can't be built from a list must override `collect:`, `select:`, `reject:` and `parallelCollect:`, as `Interval` and `Dictionary` do. If `class withAll:` is missing, the compiler warns, and `collect:` raises the error "`withAll:` is abstract in Collection class".

### Trait or Superclass

| | Answers the question | Example |
|---|---|---|
| Superclass | What *is* this? It shares state, methods and a place in the hierarchy, and a class has only one | `Integer` and `Float` are `Number`s |
| Trait | What *can* this do? Methods derived from a few others, for classes of every kind | `DateTime`, `Duration`, `Uuid` and `String` use `Comparable` |

You can't add a method to a class that isn't yours. Write the operation in a class of your own that takes the value: `Shout of: aString`.

### Asking for Traits

```beamtalk
Version usedProtocols                         // => #(#Comparable)
Version usesProtocol: #Printable              // => false
Protocol providedMethods: #Comparable         // => #(#>, #<=, #>=, #between:and:, #min:, #max:)
Protocol usersOf: #Comparable                 // => _  // the classes, as a list
(Version >> #between:and:) origin             // => #Comparable
(Version >> #<) origin                        // => nil  // a method of the class itself
```

`usedProtocols` has only what the class names in `uses:`; `allUsedProtocols` includes the superclasses. `protocols` has everything that the class conforms to.

### Changing a Trait in a Running System

- `Describable reload` compiles every loaded class that uses it again. If one fails, nothing changes, and the error names it.
- `:sync` loads the protocol and then each class that uses it. A class that no longer compiles keeps its old methods, is reported, and is tried again at the next sync.
- `Describable >> summary => …` at the REPL adds or replaces a provided method, `Describable removeSelector: #summary` removes one. Both work as `reload` does, for all users or none, and are recorded in the ChangeLog, so `Workspace flush` writes the protocol's file. They need a protocol that was loaded from a file, and are refused for those of the standard library. In a `.bt` file, write the method inside `Protocol define:`.

## How an Object Prints

```beamtalk
Value subclass: Money
  field: cents = 0
  displayString -> String => "{self.cents} cents"

Money cents: 1050                    // => Money(cents: 1050)
"I owe {Money cents: 1050}"          // => "I owe 1050 cents"
"hi" printString size                // => 4  // with the quotes
"hi" displayString                   // => "hi"
```

| Message | Meaning |
|--------|-----------|
| `printString` | for developers: what the REPL, logs and an enclosing object's `printString` show. The default is good enough for most classes |
| `displayString` | for people: what `{…}` in a string uses. The default is `printString`; override it for a value with a natural human form |
| `asString` | conversion to a string; a class defines it if it makes sense |
| `inspect` | not a string: opens an [Inspector](#inspector) |
| `show: value`, `showCr: value` | write `value` to the `Transcript`, `showCr:` with a line end, and answer the receiver |

The protocol `Printable` requires `asString` and `printString`. Every object has a `printString`, so a class of yours conforms once it defines `asString`. `Transcript show:` takes any `Printable`.

### Default printString Forms

| Kind | Form | Example |
|------------|-----------------------|---------|
| Value | the class with labelled fields, sorted by name | `Point(x: 3, y: 4)`, without fields `Point()` |
| Actor | `Actor(ClassName, pid)` | `Actor(Counter, 0.123.0)` |
| Supervisor | `Supervisor(ClassName, pid)`, `DynamicSupervisor(ClassName, pid)` | `Supervisor(WebApp, 0.200.0)` |
| Object | the class name, or a form of its own | `FileHandle` |
| `Pid`, `Port`, `Reference` | as in Erlang | `#Pid<0.123.0>` |

A Value class can't be called `Actor`, `Supervisor` or `DynamicSupervisor`.

- **Nested values** print through their own `printString`, in a process of its own, up to a depth of 5 and a limit on width and length. `...` stands for the rest. A `Dictionary` renders all its keys before the limit applies, so dictionaries nested as keys can be slow to print.
- **An overridden `printString`** is used at any depth, and also for an actor by the REPL, MCP `evaluate` and `bin/<name> rpc`. If it raises, takes too long or answers no string, an actor is shown as `Actor(ClassName, pid)`. A nested value is shown as `ClassName(...)` if its override raises, takes too long or prints its own holder.
- **An override hides a field from printed text only.** The Inspector and crash logs still show it. Name the field in `class secretFields` instead: see [Secret Fields of a Value](guide-classes-and-values.md#secret-fields).

### Writing to the Transcript

```beamtalk
Transcript show: "Hello"; cr; show: "World"
42 showCr: "hello world"             // => 42
```

In a workspace the output goes to the REPL's transcript. In `beamtalk run`, `beamtalk test` and a release, each call writes one `Logger` notice in the domain `[beamtalk, user, transcript]`; the node's log level doesn't drop it. Programs should prefer `Logger` or `Console`. `Transcript recent` and `Transcript clear` raise `no_workspace` outside a workspace.

## Inspector

`anObject inspect`, or `Inspector on: anObject`, answers an `Inspector`, a cursor that you move through the fields of an object:

```beamtalk
Value subclass: Pair
  field: x = 0
  field: y = 0

i := (Pair x: 3 y: 4) inspect
i printString                             // => "Inspector(Pair)\n  x: 3\n  y: 4"
(i at: #x) unwrap subject                 // => 3
(i evaluate: "self x * 10") unwrap        // => 30
(i evaluate: "self nonesuch") isError     // => true
```

| Message | Answers |
|---------|---------|
| `kind`, `subject` | what kind of object it is (below), and the object |
| `fields` | a list of `InspectorField`, each with `name` (the key for `at:`), `label`, `value`, `kind`, `drillable` and its opposite `isLeaf` |
| `at: key` | a `Result` with the cursor on that field's value, or the error `no_such_field` |
| `parent`, `root`, `path` | the cursor before (`nil` at the top), the first one, and the keys on the way |
| `refresh` | a cursor on a new snapshot. An actor's changes appear only this way |
| `size` | the number of fields, or of all elements of a collection |
| `page: n` | a `Result` with the cursor on the `n`th page of a collection, from 1, or the error `not_a_collection` or `invalid_page` |
| `printString`, `printStringExpanded: depth` | the fields as an indented tree; the first shows depth 1 |
| `asDictionaries`, `asDictionary` | the data for MCP and the browser: one dictionary per field, or one for the cursor |
| `evaluate: source` | a `Result` with the value of the code, `self` being the object |

Every message answers a new cursor; the old one stays as it was.

| `kind` | Object | Fields |
|--------|---------|-------------|
| `#value` | a Value or a simple object | its slots, sorted |
| `#actor` | a live actor | a snapshot of its state |
| `#collection` | `List`, `Array`, `Set`, `Dictionary`, `Bag` | its elements, 50 to a page |
| `#foreign` | another OTP process | process info, and its state if it answers |

- An actor that is dead or doesn't answer shows one field, `#status: #unavailable`. For a dead one use `Inspector on:`, since sending it `inspect` raises an error.
- `evaluate:` works on a `#value` only; on an `#actor` it is the error `actor_eval_unsupported`. A mistake in the code is an error `Result`, not a raise. The exception is a `^` in a block from elsewhere that the code runs: it returns from the block's own method.

## Dialyzer Spec Generation

The compiler writes your annotations into the compiled module as Erlang specs, for Dialyzer and for Erlang and Elixir code that calls yours:

| Beamtalk | Erlang |
|---|---|
| `List(E)` | `[E]` |
| `Block(A, R)` | `fun((A) -> R)` |
| `Dictionary`, `Set`, a shape | `map()` |
| `Tuple` | `tuple()` |
| another generic class (`Result(T, E)`, `Array(E)`), an unresolved type parameter, an alias of the standard library | `any()` |
| `type RestartStrategy = #temporary \| #transient` | `-type restart_strategy() :: 'temporary' \| 'transient'.` |
| `type Table(V) = Dictionary(String, V)` | `-type table(_V) :: map().` |
| `type Nested = Integer \| String \| List(Nested)` | `-type nested() :: integer() \| binary() \| [nested()].` |

An alias gets its name in snake_case, with `bt__` in front if Erlang has a built-in type of that name (an alias `Map` is `bt__map()`). Only aliases that a spec of the module uses are written.
