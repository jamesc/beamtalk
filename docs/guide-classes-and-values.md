# Classes and Values

Part of the [language guide](beamtalk-language-features.md): the kinds of class, fields, class-side methods, extensions and doc comments.

| You want | Use |
|---|---|
| data that doesn't change: a point, an amount, a request | `Value subclass:` with `field:` |
| something that keeps state, or runs at the same time as others | `Actor subclass:` with `state:` |
| a group of functions, a wrapper around Erlang modules, an abstract base | `Object subclass:` with class methods |
| a function without an instance | a [class method](#class-side-methods), `class name => ...` |
| a constant | a class method: `class limit => 100` |
| a counter, cache or singleton that all share | [not the class](#a-class-has-no-state): an Actor, `AtomicCounter` or `Ets` |
| a class whose form is computed | [`ClassBuilder`](#building-a-class-at-run-time) |

**On this page:** [Kinds of Class](#kinds-of-class) · [Values](#values) · [Fields](#fields) · [Class-Side Methods](#class-side-methods) · [Class Modifiers](#class-modifiers) · [self, super and Overrides](#self-super-and-overrides) · [Methods Outside the Class Body](#methods-outside-the-class-body) · [Reflection](#reflection) · [Doc Comments](#doc-comments) · [Building a Class at Run Time](#building-a-class-at-run-time)

**One class per file.** A `.bt` file declares exactly one class, and the file has the name of the class (`counter.bt` declares `Counter`). `beamtalk check` and `Workspace load:` reject anything else. The examples in this guide often show several classes in one block to save space.

## Kinds of Class

```beamtalk
// Value: data that doesn't change, no process
Value subclass: Point
  field: x = 0
  field: y = 0

  plus: other => Point x: self.x + other x y: self.y + other y
  printString => "Point({self.x}, {self.y})"

// Actor: a process with its own state
Actor subclass: Counter
  state: count = 0

  increment => self.count := self.count + 1
  getCount => self.count

// Object: no data, here a group of functions
Object subclass: MathHelper
  class factorial: n =>
    n <= 1
      ifTrue: [1]
      ifFalse: [n * (self factorial: n - 1)]
```

| | Value | Actor | Object |
|---|---|---|---|
| Data | `field:` | `state:`, optional | none |
| Make one with | `Point new`, `Point x: 3 y: 4` | `Counter spawn`, `Counter spawnWith: #{#count => 0}` | no `new`; only a constructor of its own, for something that the runtime holds (a table, a file handle) |
| Change | never: a method answers a new value | `self.count := ...` in its own methods | |
| Runs in | the caller | its own process, one message after the other | the caller |
| Equal when | same class and same field values | same process | |
| For | data, coordinates, money | services, things with state, concurrent work | functions, Erlang wrappers, abstract bases |

- The wrong keyword is a compile error: `state:` in a Value, `field:` in an Actor, and either of them in an Object.
- An `Object subclass:` is one of three things: a group of class methods, often around Erlang modules (`Json`, `System`, `File`), a contract for subclasses that hold no data (`Supervisor`, `DynamicSupervisor`), or, as `Object` itself, the methods that every class inherits: `isNil`, `respondsTo:`, `printString`, `hash`, `error:`, `yourself`, `show:`, `showCr:` and others.

More about actors is in [Actors](guide-actors.md).

```text
ProtoObject (identity, unknown messages)
  └─ Object (reflection, equality, errors)
       ├─ Symbol, Pid, Exception, Supervisor
       ├─ Value
       │    ├─ Point (your value classes)
       │    ├─ Number: Integer, Float
       │    ├─ Collection(E): List, Array, Dictionary, Set, Bag, Queue, Interval, Tuple
       │    │    └─ Binary: String
       │    ├─ Boolean
       │    └─ TestCase
       └─ Actor
            ├─ Counter (your actors)
            └─ Server
```

## Values

### Making a Value

```beamtalk
p := Point new                       // => Point(0, 0)  // the defaults
p := Point x: 3 y: 4                 // => Point(3, 4)  // the usual form
p := Point new: #{#x => 3, #y => 4}  // => Point(3, 4)  // missing keys keep the default
```

- The keywords of `x:y:` come in the order in which the fields are declared.
- The compiler checks the keyword form and a literal map after `new:`. It reports a field without a default that is missing, a value that doesn't fit the declared type, and a key that names no field. The last one only if the class is written by name (`Mouse new: ...`, not `self new: ...`) and has fields.
- A map that comes in a variable isn't checked.

```beamtalk
Value subclass: Mouse
  field: name :: String

Mouse new: #{#name => "Tilly"}       // => _
// Mouse new: #{#name => 5}          // warning: Field 'name' ... expects String, got Integer
```

### Changed Copies: with*:

Each field has a method `with<Field>:` that answers a new value with that field changed:

```beamtalk
p  := Point x: 1 y: 2
p2 := p withX: 10
p  x                                  // => 1  // the original is as it was
p2                                    // => Point(10, 2)
(Point new withX: 5) withY: 7         // => Point(5, 7)
Point new withX: 5 |> withY: 7        // => Point(5, 7)  // the same, as a pipeline
```

- Chain them by nesting or with a [pipeline](guide-messages.md#pipelines). In a cascade, `p withX: 5; withY: 7`, both messages go to `p` and [only the last copy is kept](guide-messages.md#cascades).
- Only the first letter of the field name is made upper case. Two fields that differ only in the case of that letter (`x` and `X`) are a compile error.

### Values Don't Change

- `self.x := newX` in a method of a Value is a compile error, also inside a block and in parentheses. Answer `self withX: newX`. Only a `TestCase` may assign its fields.
- `fieldAt:put:` raises `immutable_value`:

```beamtalk
Object subclass: Mover
  class move: aPoint => aPoint fieldAt: #x put: 99

Mover move: (Point x: 1 y: 2)   // => ERROR: immutable value
```

- **No `-> Nil` methods.** A value method that is declared `-> Nil` could only have a side effect, so it is a compile error. If it may have no answer, declare `-> String | Nil`; if it works through effects, put it on an `Object subclass:`. Exempt are class methods, `subclassResponsibility` placeholders, methods that take a `Block`, and `TestCase` subclasses.

### Equality

Two values are equal if they have the same class and the same field values:

```beamtalk
p1 := Point x: 3 y: 4
p1 == (Point x: 3 y: 4)                       // => true
p1 == (Point x: 9 y: 9)                       // => false
(p1 withX: 10) == (Point x: 10 y: 4)          // => true

points := #((Point x: 1 y: 1), (Point x: 2 y: 2), (Point x: 3 y: 3))
points collect: [:p | p x]                    // => #(1, 2, 3)
points select: [:p | p x > 1]                 // => #(Point(2, 2), Point(3, 3))
points inject: 0 into: [:sum :p | sum + p x]  // => 6
```

- You [can't override the equality operators](guide-messages.md#equality-operators-cannot-be-overridden). If equal things can have different field values, because the data has no normal form or a field isn't part of the identity, override `equals:` and say so in the doc comment of the class.
- A value that was built before a [hot reload](beamtalk-tooling.md#values-built-before-a-reload) changed the fields is read in the new form, but compares and hashes by the fields it was built with.

### Secret Fields

A Value that carries a secret names the field in `class secretFields`. Wherever the value is shown, the field shows as `"[redacted]"`:

```beamtalk
typed Value subclass: ApiKey
  field: owner :: String
  field: key :: String

  class secretFields -> List(Symbol) => #(#key)

apiKey := ApiKey owner: "ann" key: "s3cret"
apiKey printString
// => "ApiKey(key: ""[redacted]"", owner: ""ann"")"
apiKey key
// => "s3cret"
```

| Where | What is redacted |
|-------|------------------|
| the default `printString`, and with it `displayString`, string interpolation, `Transcript show:` and what the REPL, MCP and the workspace display | the secret fields, also of a value inside another value or a collection |
| error messages that quote a value: a type error, a failed match or binary construction, an unknown key, the reason of a failed spawn | the same |
| every log event, crash reports included | the secret fields of each value in the message, its arguments and its metadata, at any depth, and as a dictionary key too |
| `sys:get_status` of an actor | the same in its state, its last messages and its log, also if the actor declares no secrets |
| the Inspector, and `inspect` in the REPL, MCP and the workspace | the field is listed, with `"[redacted]"` as its value |

- **It protects logs and views, and is no access control.** Reading the field, `fieldAt:`, equality, `hash`, `match:`, `with*:`, `asJson` and what is sent to another node all use the real value.
- **Not redacted:** a secret that your code puts into a String (`"key is {k key}"`) or passes on by itself; Erlang's raw views (`sys:get_state`, `sys:log(Pid, get)`, `sys:trace`, and the process dictionary and debug terms in `sys:get_status`); and the `sys:get_status` of a hand-written gen_server or an OTP supervisor. The crash reports of those two are redacted.
- **A `printString` of your own decides for itself.** If it includes the field, the secret shows in the REPL, in interpolated strings and in what logs that text. Crash logs and the Inspector don't use `printString` and stay redacted.
- **The method body is a literal list of symbols,** each a field of the class or a superclass; anything else is a compile error. A subclass adds to the list of its superclass.
- Only a Value can have it. An Actor uses [`class secretState`](guide-actors.md#secrets-in-logs); on any other class it is a compile error.
- **What the runtime can't know, it hides.** The class is looked up when the value is shown, so a reload that changes the list also applies to older values. Every field is redacted if the class was removed, isn't loaded or exists only on another node, or if `ClassBuilder` gave it the `secretFields` method. So is a field that the class no longer declares, and, in a log, everything past one million terms.

## Fields

In the class's own methods, `self.name` reads a field and `self.name := value` writes one. Everybody else sends messages.

```beamtalk
Actor subclass: Account
  state: balance = 0
  state: changes = 0

  deposit: amount =>
    self.changes := self.changes + 1
    self.balance := self.balance + amount

  // An assignment inside an expression needs parentheses, and answers the value.
  reset => (self.balance := 0) + self.changes

  depositAll: amounts => amounts do: [:each | self deposit: each]
  balance => self.balance

account := Account spawn
account deposit: 5                // => 5
account depositAll: #(1, 2)       // => nil
account balance                   // => 8
account reset                     // => 3
```

- **A field that isn't declared is a compile error,** for reading and writing. The hint names a similar field, or says "did you mean `self x`?" if the class has a method of that name. It isn't checked where the compiler can't know all fields: with a superclass it can't see, in `native:` classes and `TestCase` subclasses, and in a class that sends `fieldAt:put:` or `perform:` itself or in a superclass.
- **Parentheses** are needed around a field assignment that is the receiver or argument of a send, an element of a literal or an assigned value. Around a whole statement they change nothing.
- **In a block of an actor method,** fields are read and written live, [wherever the block runs](guide-blocks-and-control-flow.md#blocks-in-an-actor).
- **Local variables follow other rules:** a block may assign a captured local only [where it is written directly as the argument of a loop, a conditional or another construct that the compiler knows](guide-blocks-and-control-flow.md#changing-variables-in-a-block).

## Class-Side Methods

A method with `class` in front belongs to the class. Send it to the class name:

```beamtalk
MathHelper factorial: 10    // => 3628800
```

Typical uses: constructors (`class withDefaults => self new: #{...}`; `new`, `x:y:` and `spawn` exist already), functions around Erlang modules (`Json parse: str`), finding a singleton (`class current`), and `class supervise` for a supervisor.

### Where a Class Method Runs

A class method runs in the process that sends it, like a function in an Erlang module. That holds for constructors (`new`, `startLink`) too, for methods installed at run time with `ClassBuilder classMethods:`, and however the method is reached: by name, through a variable, `Counter class make`, `perform:`, `Beamtalk classNamed:`, or from Erlang.

- `self()`, the process dictionary and the mailbox are the caller's. Two callers can run the same method at the same time, and there is no timeout.
- **What the method creates belongs to the caller and ends with it:** an ETS table, a port, a socket, a link, a monitor, a timer. To keep one, create it in the `initialize` of an Actor, as `SessionStore` in [Creating a Table](guide-collections.md#ets-tables) does.
- `spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` start the actor from the caller, and don't link it.
- `runAll`, `run:` and `run:replay:` of a `TestCase` run the tests in another process. The caller waits up to 5 minutes by default, then gets a `timeout` error.

What this means for blocks is in [Passing Blocks Through Class Methods](guide-actors.md#passing-blocks-through-class-methods).

### A Class Has No State

There is no `classState:`, and `self.x` in a class method is a compile error. Choose by what the state is for:

| For | Use |
|---|---|
| state that changes and is shared, a singleton | a named Actor |
| a counter | `AtomicCounter` |
| a cache | `Ets`, or the `state:` of an Actor |
| a constant | a class method: `class limit => 100` |
| a value that is expensive to build | [`PersistentTerm at: key ifAbsentPut: [...]`](guide-actors.md#constants-that-are-expensive-to-build) |

**A singleton is a named Actor,** and `current` asks for it each time:

```beamtalk
Actor subclass: Registry
  state: entries = #{}

  class current -> Registry => (self named: #registry) unwrap

  register: key as: value => self.entries := self.entries at: key put: value
  lookup: key => self.entries at: key ifAbsent: [nil]

Registry spawnAs: #registry              // => _
Registry current register: #a as: 1      // => _
Registry current lookup: #a              // => 1
```

In an application the supervisor starts it, with a `SupervisionSpec` that has a `name`, so it is restarted if it ends. `spawnAs:` is for scripts and the REPL.

**A shared counter** is made once, and found by name from any process:

```beamtalk
AtomicCounter new: #ordersCreated    // once, when the application starts
(AtomicCounter named: #ordersCreated) increment
```

### Resources Made by Mistake

Two checks find a class method that makes a resource which ends with the caller.

**The lint `class-method-process-resource`** reports a call that

- creates such a resource: `ets:new`, `erlang:open_port`, `spawn_link`, `link`, `monitor`, `register`, `erlang:send_after`, `erlang:start_timer`, and `send_after`, `send_interval`, `apply_interval` and `apply_repeatedly` of `timer`;
- or acts on the calling process: `self()`, the process dictionary, `process_flag`, `unlink`, `demonitor`.

Suppress it with `@expect class_method_process_resource`, or for the package with `class-method-process-resource = "off"` under `[diagnostics]`.

In an ordinary class method it sees direct calls only, and doesn't report the `Ets` constructors. In a constructor it also reports `Ets new:type:`, `private:`, `protected:` and `newOrExisting:type:`, and follows helpers of the same package: class methods, methods of a non-actor object whose type is known, and functions in `native/*.erl`. `startLink` and `startLink:` may link a process to their caller.

No warning is no proof. The lint stays silent for:

- a receiver of unknown type, and a method that a subclass overrides (or that sends such a method to `self`);
- a block that is stored or passed to a method of your own;
- a helper that reaches the resource only through another class, or, in another file, through a native function or a method defined with `>>`, or that also sends `delete` to another object;
- other packages, OTP modules (`gen_tcp`, `file`, `digraph`) and Erlang `fun`s;
- in the REPL, helpers of a class that was compiled earlier;
- `ClassBuilder classMethods:` blocks;
- a method or native function that also gives such a resource up (`ets:delete/1`, `port_close`, `cancel_timer`, `Ets delete`).

**The development check** looks at each `new`, `new:`, `startLink` and `startLink:` when it runs, and at the generated `new` of a Value, or its generated constructor with the public fields, if a default that it fills in runs code. If it leaves a link, a port, a monitor or an ETS table with the caller, a warning is logged with the class, the selector and what was left. The process that `startLink` answers may be linked.

- It is in builds without `--optimize` and in the REPL's workspace, where the warning is in `workspace.log`. A `beamtalk release`, an escript and an `--optimize` build don't have it.
- It can't see a constructor that didn't run or that raised, nor a timer.
- It can blame a constructor for a link that another process made at the same moment, and a `new` or `new:` for a table that the caller already had, if another process makes one at that moment.

### error: on a Class

`Integer error: "x"` and, in a class method, `self error: "x"` raise a `user_error` (its `errorClass` is `#'Integer class'`), unless the class defines a class-side `error:` of its own. `Result error: #x` builds a `Result`, and `Logger error:` logs. Inside such a method `self error: m` calls itself again: to raise there, write `super error: m` or `Error signal: m`.

## Class Modifiers

| Modifier | Meaning | Example |
|----------|---------|---------|
| `sealed` | can't be subclassed | `sealed Object subclass: Stream` |
| `abstract` | is there to be subclassed; making an instance raises an error | `abstract Object subclass: Supervisor` |
| `typed` | all fields and methods need [type annotations](guide-types.md#annotations) | `typed Actor subclass: TypedAccount` |
| `internal` | [only for its own package](guide-names-and-visibility.md#visibility) | `internal Actor subclass: Pool` |

They can be combined: `sealed typed Collection subclass: Array`. Most classes of the standard library are sealed, `Integer`, `String`, `Array`, `Result` and `Stream` among them. Wrap such a value in a class of your own instead of subclassing.

### Sealed Methods

`sealed area => ...` or `class sealed make => ...` protects one method of a class that can be subclassed.

- Overriding it is a compile error, also from another file or package. The error names the class that seals the method. A `ClassBuilder` refuses it at `register`.
- If a reload seals a method that a loaded subclass overrides, the reload succeeds, the override goes on answering, and a warning names the subclass. The subclass doesn't compile again until its method is renamed or removed.
- In a `sealed` class all methods count as sealed, and `beamtalk lint` reports the keyword as ``redundant `sealed` `` (suppress with `@expect lint`). An `abstract sealed` class such as `Boolean` is exempt: only its methods with the keyword are sealed.

### Abstract and Stub Methods

A method can't have an empty body. Write one of these two:

```beamtalk
abstract Value subclass: Shape
  // Subclasses must define it.
  area => self subclassResponsibility

Shape subclass: Square
  field: side = 1

  area => self.side * self.side
  // Not written yet.
  rotate => self notImplemented

(Square side: 3) area      // => 9
Square new rotate          // => ERROR: Method not yet implemented
```

- A method whose **whole body** is `self subclassResponsibility` is abstract. A class that isn't marked `abstract` and inherits such a method without defining it gets a warning (category `inheritance`, an error with `--warnings-as-errors`): "`Basket` does not define `class withAll:`, which `Collection` declares abstract". It holds for class methods too.
- Calling it raises "`area` is abstract in Shape: Blob must define it".
- A method that sends `subclassResponsibility` only on some paths has a real default, and isn't abstract. The error is then "This method is abstract and must be overridden by a subclass".

## self, super and Overrides

`self foo` looks up `foo` in the class of the receiver, so an inherited method reaches the override of a subclass:

```beamtalk
Actor subclass: Report
  title -> String => "Report"
  render -> String => "== " ++ self title ++ " =="

Report subclass: SalesReport
  title -> String => "Sales"

SalesReport spawn render      // => "== Sales =="
```

- This holds for actors and values, for class methods, and for methods that come from a [trait](guide-generics-protocols-traits.md#traits).
- **`super foo`** starts the lookup above the class that contains the method, and runs what it finds with the same `self`. In a class method it looks at the class methods of the superclasses only.
- **A selector that no class method answers** goes to the class object itself, for `self` and `super` as for a send from outside: `self name` and `super superclass` in a class method answer what `C name` and `C superclass` do.
- **A class name always means that class.** In a class method of `Base` that a subclass `C` inherits, `Base foo` runs the `foo` of `Base` with `Base` as `self`, and `Base new` makes a `Base`. Write `self foo` and `self new` to reach `C`.

What you can and can't do with `super` is in [Parentheses and super](guide-messages.md#parentheses-and-super).

## Methods Outside the Class Body

`Class >> selector => ...` defines a method outside the body, in the file that defines the class:

```beamtalk
Value subclass: Pt
  field: x :: Integer = 0

  getX => self.x

Pt >> isZero => self.x =:= 0
Pt class >> make => Pt x: 9
Pt >> extra: n :: Integer => self.x + n
Pt >> + other :: Pt => Pt x: self.x + other getX

// With a return type, as in the class body. Before it, `::` may stand as a separator.
Pt >> doubled -> Pt => Pt x: self.x * 2
Pt >> negated :: -> Pt => Pt x: 0 - self.x
Pt >> shiftBy: n :: Integer :: -> Pt => Pt x: self.x + n

(Pt make shiftBy: 1) getX     // => 10
```

- Such a method is an ordinary method of the class. The same selector in the body and outside is a duplicate definition, a compile error.
- On a `native:` actor only class-side ones are allowed.
- **In a file that doesn't define the class it is a compile error,** also within the package. So loading a package can't change which method answers a message to an existing class. Instead:
  - If the class is yours, put the method in its file. Otherwise write a method of your own class that takes the value: `Shout of: aString`.
  - To change what a class does, subclass it if it isn't sealed, or wrap it.
  - For the JSON of a class that isn't yours, use a `using:` converter in the [`JsonMapping`](guide-collections.md#objects-as-json) (`mapField:to:using:`).
- **In a running workspace** `Foo >> sel => ...`, `Class compile:source:` and `save_method` of the IDE and MCP edit a loaded class: see [Live Patching](guide-live-code.md#live-patching).
- `Foo >> #sel`, with a symbol, defines nothing: it answers the `CompiledMethod`.

**What a method body sees:** `self`, its parameters, its own locals, and `true`, `false`, `nil`. It doesn't see top-level or REPL variables; pass them as arguments.

**Unknown messages.** If no class in the chain has a method for a message, `doesNotUnderstand:args:` gets it, for values, actors and supervisors alike and also with `perform:`. An inherited one counts. A `super` send that finds nothing raises `does_not_understand` without asking it.

## Reflection

```beamtalk
p := Point x: 3 y: 4
p fieldAt: #x                  // => 3
p fieldNames size              // => 2  // #x and #y, in no fixed order
p class                        // => Point
Point superclass               // => Value

Counter superclassChain        // => #(Counter, Actor, Object)
Counter class superclassChain  // => #(Counter class, Actor class, Object class)

Integer liveName               // => #Integer
Integer class liveName         // => #Integer
Integer < String               // => true
```

- `liveName` is the registered name of the class, or `nil` if it has been removed or renamed. `name` raises `class_not_found` then.
- `<`, `<=`, `>` and `>=` compare classes by name, so `Beamtalk allClasses sort` is in name order. A metaclass comes just after its class.

More is in [Workspace and Reflection](guide-workspace-and-reflection.md).

## Doc Comments

`///` before a class or a method is its documentation, in Markdown. It is kept in the compiled class, and tools and `Beamtalk help:` show it.

```beamtalk
/// Counts the visits of a page.
///
/// ## Examples
/// ```beamtalk
/// Visits spawn increment   // => 1
/// ```
Actor subclass: Visits
  state: value = 0

  /// Add one visit and return the new count.
  increment => self.value := self.value + 1

Beamtalk help: Visits
// => "== Visits < Actor ==_"
Beamtalk help: Visits selector: #increment
// => "== Visits >> increment ==_"
```

`beamtalk test-docs --doc-comments` runs the examples.

### Documenting Parameters

The signature has the names and types, so there are no `@param` or `@returns` tags. Use these headings:

- `## Arguments`: one bullet per parameter, with its name in backticks, its type in parentheses and what it means.
- `## Options`: for a parameter that takes a list of options or flags, one bullet per key or flag. For a keyed option, add its type and default.

```beamtalk
/// A single fetch option: a key tuple of name plus value.
type FetchOption = Tuple(Symbol, String | Integer | Boolean)
```

```beamtalk
Object subclass: Fetcher
  /// Fetch a URL with options.
  ///
  /// ## Arguments
  /// - `url` (String): the URL to fetch.
  /// - `opts` (List(FetchOption)): request options; pass `#()` for none.
  ///
  /// ## Options
  /// - `#timeout` (Integer, default `5000`): request timeout in milliseconds.
  /// - `#retries` (Integer, default `3`): times to retry on failure.
  class fetch: url :: String options: opts :: List(FetchOption) -> String =>
    opts isEmpty ifTrue: [url] ifFalse: ["{url} {opts size}"]

Fetcher fetch: "a.org" options: #({#timeout, 1000})   // => "a.org 1"
```

- **Give the option type a name** with `type`, so the signature stays short. For flags, use a union of symbols: `type RegexOption = #caseless | #multiline`, and `opts :: List(RegexOption)`.
- **The parameter is required.** Write "pass `#()` for none", not a default. Offer a shorter selector without it if callers often pass nothing.
- **Document the flags once** and refer to that method from the others: "See `Regex class>>from:options:` for the option list".
- **Check the list at run time too.** The compiler checks each element of a list that is written in the call: `options: #(#bogus)` gives a warning. A list from a variable or built at run time isn't checked by element. If Erlang code reads the flags, test that it accepts the same set as the type.

### See Also

A line of a doc comment that starts with `@see` names a class, a method or any other text to look at. `beamtalk doc`, the IDE and `:help` show these lines as one list, *See also*, at the end of the comment:

```beamtalk
/// @see Value (for immutable data)
/// @see Actor#withTimeout: (for a slow answer)
/// @see Actor class#spawn
Actor subclass: Mailer
```

- `Class#selector` is a method, and `Class class#selector` one on the class side. An inherited method can be named too.
- In `beamtalk doc` and the IDE the class or method is a link. If there is none with this name, it is text. `beamtalk doc` has no entry for a method that comes from a `field:` or `state:` declaration, so there it is text too.
- Text in brackets after it is shown without the brackets: *Value: for immutable data*.

### Method Categories

A line `// === Name ===` between methods starts a category. The outline, breadcrumbs and folding of the editor, `:help` in the REPL and the MCP `docs` show methods in these groups.

```beamtalk
Value subclass: Spot
  field: x :: Integer = 0
  field: y :: Integer = 0

  // === Accessing ===

  /// The X coordinate.
  x -> Integer => self.x

  // === Arithmetic ===

  /// Add two spots.
  + other :: Spot -> Spot =>
    Spot x: self.x + other x y: self.y + other y
```

- It is a `//` comment with the same number of `=`, at least three, on both sides of the name. `beamtalk lint` reports one that is almost right: different numbers, too few, or `///`.
- A category goes on until the next divider or the end of the class. Instance and class methods stay together in source order.
- The REPL lists the methods alphabetically if the class has no dividers, no `.bt` file on disk, or live edits that aren't saved yet.

## Building a Class at Run Time

A `ClassBuilder` makes a class whose form is computed, for tools and metaprogramming. In source files, write `Object subclass: ...`.

```beamtalk
account := (Object classBuilder
  name: #Account;
  superclass: Object;
  fields: #{ #balance => 0 };
  methods: #{ #balance => [:inst | inst fieldAt: #balance] };
  classMethods: #{ #open => [:self | 1] };
  register)

account new balance                      // => 0
(account new: #{#balance => 7}) balance  // => 7
Account open                             // => 1  // it has its name everywhere

// One piece at a time
(Object classBuilder
  name: #Tally;
  superclass: Object;
  addField: #count default: 0;
  addMethod: #answer body: [:inst | 42];
  addClassMethod: #tally body: [:self | 15];
  register)

Tally new answer           // => 42
Tally tally                // => 15
```

- **`register` answers the class and ends the builder,** also when it refuses the class. To try again, make a new builder.
- The first parameter of each block is the receiver.
- `removeMethod:` and `removeClassMethod:` take a piece out before `register`.
- **Documentation and types:** `methodSignatures:`, `methodDocs:`, `methodReturnTypes:` and the same with `classMethod` in front (`classMethodDocs:`), `classDoc:`, `meta:` and `isConstructible:`. With them, `:help` shows the class like one from a file. `SystemNavigation` searches the text of its class methods too.
- **`super`** in a method block starts above the class that is built. It works in a `classBuilder … register` cascade inside a method, not at the top level of the REPL, and in an instance-method block the cascade needs a literal `name:` symbol. A block from a variable, or one given to a builder outside such a cascade, is an ordinary closure: its `super` belongs to the method that wrote it.
- **Inheritance** works as for a class in a file, also when the superclass is reloaded. A `printString` or `displayString` of a superclass wins over the one of `Object`.
- **An existing name is replaced,** also for compiled code: subclasses and callers use the new methods from then on. `superclass:` may name another superclass. One that is missing, or is the class itself or below it, is refused, and nothing changes. Loading the class from source takes it back.
- **No actors:** a built class below `Actor` or `Supervisor` can't be started, `spawn` raises an error. Define a subclass of it in source and spawn that.
- **A class method over a compiled one:** `classMethods:` may name a selector that the compiled class has. A warning is logged, and all sends run the new method, `self` sends too, until the class is reloaded. `X class removeSelector: #sel` takes it back earlier. See [Removing methods](guide-live-code.md#removing-methods).
- To change a method of a running class, use a [live edit](guide-live-code.md#live-patching), `Counter class >> limit => 100`, or from Erlang send `compile:source:`.

## What It Is in OTP

| Beamtalk | BEAM |
|---|---|
| a value | a map; its methods are functions that run in the caller |
| an actor | a `gen_server` process; a message is a `gen_server:call`, and `state:` is its state |
| `self.x` | a read of the map or of the state, not a message |
| a class method | a function of the class's module |
