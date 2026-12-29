# Classes and Values

Part of the [language guide](beamtalk-language-features.md): the kinds of class, fields, class-side methods, extensions and doc comments.

**On this page:** [Core Syntax](#core-syntax) · [Same-File Extension Methods (`>>`)](#same-file-extension-methods-)

## Core Syntax

**One class per file.** A `.bt` file declares exactly one class, and the file name must match the class (`counter.bt` declares `Counter`); `beamtalk check` and `Workspace load:` reject a file with several classes or a mismatched name. Examples in this document often show several classes in one block to save space; put each in its own file.

### Secret Fields of a Value (BT-6812)

A `Value` that carries a secret names the field in `class secretFields`. The field's value then shows as `"[redacted]"` wherever an instance is shown:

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
| the default `printString`, and with it `displayString`, string interpolation, `Transcript show:` and the REPL, MCP and workspace display | the secret fields, also of a value inside another value or a collection |
| error messages that quote a value (a type error, a failed match or binary construction, an unknown key, the reason of a failed spawn) | the same |
| every log event: crash reports of actors, supervisors and plain processes, and whatever else is logged | the secret fields of each value in the message, its arguments and its metadata, at any depth and as a dictionary key too |
| `sys:get_status` of an actor | the same, in its state, its last messages and its log, also when the actor declares no secrets itself |
| the Inspector, and the `inspect` op of the REPL, MCP and workspace | the field is listed, with `"[redacted]"` as its value |

- **Nothing else changes.** Reading the field, `fieldAt:`, `==`, `=:=`, `hash`, `match:`, `withKey:`, `asJson` and what is sent to another node all use the real value. Building a value, reading a field and sending a message cost what they did before: the list is read only when a value is shown.
- The body must be a **literal list of symbols**, since the compiler reads it. Anything else is a compile error, and so is a name that is not a field of the class or a superclass. A subclass's list **adds to** its superclass's. On an Actor it is a compile error that points to `class secretState`, and on any other class that is not a `Value` it is an error too.
- **What cannot be known is hidden.** The class is looked up when the value is shown, so a hot reload that changes the list applies at once, also to values built before it. If the class was removed, its code is not loaded, or it exists only on another node, every field shows as `"[redacted]"`. So does a field the class no longer declares: it may be the secret one under its old name. A class that `ClassBuilder` gives a `secretFields` method hides all its fields, because the compiler never read that list. Past one million terms the rest of a logged term is replaced as well.
- **A class that overrides `printString` decides its own text.** The override can read the real field, so a `printString` that includes it shows the secret in the REPL, in interpolated strings and in anything that logs that text. The declaration still protects crash logs and the Inspector, which do not use `printString`.
- **This protects logs and views; it is not an access control.** Any code that holds the value can read the field. A secret that code puts into a String of its own (`"key is {k key}"`), or passes to a function by itself, is an ordinary String and is not redacted. OTP's raw views (`sys:get_state`, `sys:log(Pid, get)`, `sys:trace`, and the process dictionary and debug terms that `sys:get_status` answers beside the formatted status) show raw values, as for an actor's secrets, and so does the `sys:get_status` of a hand-written gen_server or an OTP supervisor. Their crash reports are redacted.

### Three Class Kinds (ADR 0067)

Beamtalk has three class kinds with distinct data keywords and construction protocols:

| Class Kind | Data Keyword | Semantics | Construction | Instance Process |
|------------|-------------|-----------|--------------|-----------------|
| **Value** | `field:` | Immutable data slots, `self.slot :=` is compile error | `new` / `new:` / keyword ctor | No |
| **Actor** | `state:` (permitted, not required) | Mutable process state, `self.slot :=` persists via gen_server | `spawn` / `spawnWith:` | Yes |
| **Object** | *(none)* | No Beamtalk-managed data; often class-methods-only, but can have instances with runtime-backed state (ETS, handles) | Custom constructors | No |

```beamtalk
// Value — immutable data, no process (ADR 0042)
Value subclass: Point
  field: x = 0
  field: y = 0

  // Methods return new instances (immutable)
  plus: other => Point new: #{#x => (self.x + other x), #y => (self.y + other y)}
  printString => "Point({self.x}, {self.y})"

// Actor — process with mailbox
Actor subclass: Counter
  state: count = 0

  // Methods mutate state via message passing
  increment => self.count := self.count + 1
  getCount => self.count

// Object — no Beamtalk-managed data; commonly class-methods-only
Object subclass: MathHelper
  class factorial: n =>
    n <= 1
      ifTrue: [1]
      ifFalse: [n * (self factorial: n - 1)]
```

**Key differences:**

| Aspect | Value (`Value subclass:`) | Actor (`Actor subclass:`) | Object (`Object subclass:`) |
|--------|--------------------------|---------------------------|----------------------------|
| Data keyword | `field:` | `state:` | *(none — compile error)* |
| Instantiation | `Point new` or `Point x: 3 y: 4` | `Counter spawn` or `Counter spawnWith: #{count => 0}` | Not instantiable with `new` (instances only from a `native:`/runtime constructor) |
| Runtime | Plain Erlang map | BEAM process (gen_server) | Class methods; instance methods only for runtime-backed instances |
| Mutation | Immutable — methods return new instances | Mutable — methods modify state | N/A |
| Message passing | N/A (direct function calls) | Sync messages (gen_server:call) | N/A |
| Equality | Structural (by value) | Identity (by process) | N/A |
| Use cases | Data structures, coordinates, money | Services, stateful entities, concurrent tasks | FFI namespaces, protocol providers, abstract bases |

**Class hierarchy:**
```text
ProtoObject (minimal — identity, DNU)
  └─ Object (protocol provider — reflection, equality, error handling)
       ├─ Symbol, Pid, Exception (primitives and runtime types)
       ├─ Value (immutable value objects — field:)
       │    ├─ Point, Color (value types)
       │    ├─ Number (abstract)
       │    │    └─ Integer, Float
       │    ├─ Collection(E) (abstract)
       │    │    ├─ Binary
       │    │    │    └─ String
       │    │    └─ Set(E), Bag(E), Queue(E), Interval
       │    └─ TestCase (BUnit test base)
       └─ Actor (process-based — state: + spawn)
            └─ Counter, Server (actors)
```

**Why this matters:**
- **Clarity**: The data keyword tells you the mutability contract — `field:` = fixed, `state:` = changeable — without looking up the class hierarchy
- **Safety**: Using the wrong keyword is a compile error, not a silent runtime footgun
- **Performance**: Value types avoid process overhead for simple data
- **BEAM alignment**: `field:` maps to Erlang maps, `state:` maps to gen_server state

### Object's Three Roles

`Object subclass:` cannot have instance data (`field:` or `state:` is a compile error). Object serves three purposes:

1. **Protocol provider** — common methods inherited by all Value and Actor subclasses: `isNil`, `respondsTo:`, `printString`, `hash`, `error:`, `yourself`, `show:`, `showCr:` (debug output to Transcript)
2. **FFI namespace** — zero-overhead class-method wrappers around Erlang modules and OTP primitives (e.g., `Json`, `System`, `File`). No instances, no process
3. **Abstract extension point** — framework contracts designed for subclassing, where subclasses define methods but hold no data (e.g., `Supervisor`, `DynamicSupervisor`)

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// FFI namespace — wraps Erlang modules as class methods
Object subclass: Json
  class parse: str => // ... Erlang FFI
  class stringify: obj => // ... Erlang FFI

// Abstract extension point — designed for subclassing
abstract Object subclass: Supervisor
  childSpecs => self subclassResponsibility
```

### Wrong Keyword Errors

The compiler enforces keyword/class-kind rules with clear error messages:

<!-- retired-syntax: shows compile errors for invalid class bodies on purpose -->
<!-- btskip: does not run as written: Use 'field:' for Value subclass 'BadValue' data declarations, not 'sta -->
```beamtalk
// state: on a Value — compile error
Value subclass: BadValue
  state: x = 0
// error: use 'field:' for Value subclass data declarations, not 'state:'

// field: on an Actor — compile error
Actor subclass: BadActor
  field: x = 0
// error: use 'state:' for Actor subclass data declarations, not 'field:'

// Any data declaration on an Object — compile error
Object subclass: BadObject
  state: x = 0
// error: Object subclass cannot have instance data declarations;
//   use 'Value subclass:' for immutable data or 'Actor subclass:' for mutable state
```

### Class Modifiers

Class definitions support optional modifier keywords before the superclass:

| Modifier | Meaning | Example |
|----------|---------|---------|
| `sealed` | Cannot be subclassed by user code | `sealed Object subclass: Stream` |
| `abstract` | Must be subclassed; cannot be instantiated directly | `abstract Object subclass: Supervisor` |
| `typed` | All fields and methods require type annotations (ADR 0025) | `typed Actor subclass: TypedAccount` |

Modifiers can be combined: `sealed typed Collection subclass: Array`.

Most stdlib classes are `sealed` — this prevents user code from subclassing built-in types like `Integer`, `String`, `Array`, `Result`, and `Stream`. If you need custom behaviour, compose with these types rather than subclassing them.

**Method-level `sealed`.** A `sealed` method cannot be overridden in a subclass. Write it only in a class that can be subclassed (an open or `abstract` class), where it protects one method of an otherwise extensible class: `sealed area => ...` or `class sealed make => ...`. Overriding one is a compile error wherever the superclass is defined: the same file, another file, or a package you depend on. The error names the class that seals the method. A `ClassBuilder` refuses it when the class is registered. If you reload a superclass with a newly sealed method while a loaded subclass overrides it, the reload succeeds, the running override keeps answering, and a warning names the subclass; the subclass does not compile again until the method is renamed or removed. In a `sealed` class that is not `abstract` it is redundant: the class cannot be subclassed, so none of its methods can be overridden. Every method of such a class counts as sealed whether or not it carries the keyword (class metadata, `beamtalk doc` and hover report it as sealed), and `beamtalk lint` reports the keyword as ``redundant `sealed` `` (suppress with `@expect lint`). An `abstract sealed` class (the stdlib's `Boolean`, which has the internal subclasses `True` and `False`) is exempt from both rules: only the methods that carry the keyword are sealed, and the lint stays quiet.

**Performance:** Sealed actor classes benefit from a direct-call optimization — self-sends within the class emit direct function calls instead of dynamic dispatch, since the compiler knows no subclass can override the method. This is automatic and requires no user intervention.

### Self-Sends and Overrides (BT-3666)

A `self` send is late-bound on the *receiver*, as in every Smalltalk: an inherited (or trait-flattened, ADR 0127) method that does `self foo` runs the `foo` of the receiver's class, so a subclass override is reached. This is what makes the template-method pattern work.

```beamtalk
Actor subclass: Report
  title -> String => "Report"
  render -> String => "== " ++ self title ++ " =="

Report subclass: SalesReport
  title -> String => "Sales"

// SalesReport spawn render  => "== Sales =="
```

This holds for instance-side sends on actors and value classes, for class-side sends (`class foo` / `self foo` inside a class method), and for a protocol's provided methods flattened into a class whose subclass overrides a required selector.

`super` is the exception by design — it is always bound to the superclass of the class that *contains* the method. A `sealed` class cannot be subclassed, so its instance-side self-sends are compiled as direct calls (no lookup); class-side self-sends take the guarded direct call described below, sealed or not. Inside a class method, `super foo` resolves against the superclass's *class* methods (the metaclass chain), not its instance methods, and the compiler checks it there: a selector only the superclass's instances understand is reported as not understood (BT-4001). The lookup starts at the superclass and never consults the sending class, so `super peek: x` reaches the superclass's `peek:`, never the sending class's own; a same-file `>>` method counts as one of its class's methods, so `super` finds a superclass method whether its class body or a same-file `>>` defined it. The superclass method runs with the live receiver. When no class method on the chain answers the selector, `self` and `super` sends from a class method fall through to the class object's own protocol (`Class` → `Behaviour` → …), exactly as an outside send to the class does: `self name`, `super name` and `super superclass` answer what `C name` and `C superclass` answer, for the receiving class (BT-4252).

Implementation notes: an actor self-send dispatches through the module named by the instance's own `'__class_mod__'` state key (a per-send map lookup); a class-side self-send to a selector the class defines, sealed or not, calls the compiled method directly when the receiver is the defining class and nothing shadows it (`beamtalk_class_dispatch:class_self_direct_ok/4`), and otherwise walks the class hierarchy from the receiving class (`beamtalk_class_dispatch:class_self_send/3`). A class-side self-send runs where its calling method runs: in the caller ([ADR 0142](ADR/0142-class-process-owns-only-class-state.md), [ADR 0153](ADR/0153-remove-class-variables.md)). Every path passes the real class reference as `self` (BT-4037 retired the old `nil`). Only `self foo` late-binds. A class literal always denotes that class: naming the class explicitly (`Base foo`) runs `Base`'s `foo` with `self` bound to `Base`, even inside a class method that a subclass `C` inherits and is running, exactly as the same send does from anywhere else and as in Smalltalk. So inside `foo`, `self name` answers `#Base`, and `Base new` builds a `Base`; `self` sends nested inside it late-bind from `Base`, not `C` ([BT-4317](https://linear.app/beamtalk/issue/BT-4317)). When the running receiver is `Base` itself, the send calls the method directly in the current process, behind the same guard; otherwise it is the ordinary class send to `Base`, in the same process. Nothing is threaded through class-side self-sends. A selector declared `class sealed` cannot be overridden; its sends compile to the same guarded direct call as any other own selector.

**Cost:** every non-sealed actor self-send does a `maps:get('__class_mod__', State, Module)` lookup (tens of nanoseconds). A class-side `self foo` is a guarded direct call, sealed or not: when the receiver is the defining class itself and no runtime-installed method (ADR 0084) shadows `foo`, it calls the compiled `class_foo` directly after one `persistent_term` read of the shadow flag (`class_self_direct_ok/4`); when the receiver is a subclass it walks the class hierarchy (microseconds). Sealing the class or the selector no longer changes this (ADR 0142).

### Value subclass: in Depth

`Value subclass:` defines an immutable value object. All slots are set at construction time; there is no mutation.

#### Construction forms

Three forms create instances — all produce equivalent results:

```beamtalk
// 1. new — all slots get their declared defaults
p := Point new                       // => Point(0, 0)

// 2. new: — provide a map of slot values; missing keys keep defaults
p := Point new: #{#x => 3, #y => 4}  // => Point(3, 4)

// 3. Keyword constructor — auto-generated from slot names
p := Point x: 3 y: 4                 // => Point(3, 4)
```

The keyword constructor form (`Point x: 3 y: 4`) is preferred for readability. The argument order follows the order the slots were declared.

The compiler checks a literal map given to `new:` like the keyword form: a key that names no field, a missing field without a default, and a value that doesn't fit the field's declared type are reported. A map that comes in through a variable is not checked. A key that names no field is reported only when the class is written by name (`Mouse new: ...`, not `self new: ...`) and has fields.

```beamtalk
Value subclass: Mouse
  field: name :: String

Mouse new: #{#name => "Tilly"}       // => _
// Mouse new: #{#name => 5}          // ⚠️ Field 'name' of 'new:' on Mouse expects String, got Integer
```

#### with*: functional setters

Each slot automatically gets a `with<SlotName>:` method that returns a **new instance** with that slot changed. The original object is unchanged.

```beamtalk
p  := Point x: 1 y: 2
p2 := p withX: 10       // new object: x=10, y=2
p  x                     // => 1  // original unchanged
p2 x                     // => 10
p2 y                     // => 2

// Chaining
p3 := (Point new withX: 5) withY: 7   // x=5, y=7
p4 := Point new withX: 5 |> withY: 7  // the same, as a pipeline
```

Chain `with*:` setters by nesting or with a [pipeline](guide-messages.md#pipelines--adr-0145)
(`|>`), not with a cascade: `p withX: 5; withY: 7` sends both messages to `p`
and keeps only the last update (see [Cascades](guide-messages.md#cascades)).

The `with<SlotName>:` selector is built by uppercasing only the *first* letter of the slot name. Two slots whose names differ only by the case of their first letter (e.g. `x` and `X`) would generate the same setter selector — this is a compile error:

```beamtalk
// Compile error — rejected before the code runs:
// Value subclass: Weird
//   field: x = 0
//   field: X = 0   ← error: both `x` and `X` produce the setter `withX:`
```

#### Immutability enforcement

Direct slot mutation is illegal in value types:

- **Compile-time:** `self.x := newX` inside a `Value subclass:` method is a compile error (`Cannot assign to slot`).
- **Runtime:** `fieldAt:put:` raises `immutable_value` (use `with*:` instead).

<!-- btskip: does not run as written: Cannot call 'fieldAt:put:' on Point (immutable value) -->
```beamtalk
// Compile error — rejected before the code runs:
// Value subclass: BadPoint
//   field: x = 0
//   badSetX: v => self.x := v   ← error: Cannot assign to slot

// Runtime error:
p := Point x: 1 y: 2
p fieldAt: #x put: 99   // raises: immutable_value
```

#### No `-> Nil` methods

A value method answers something: it cannot change its receiver, so one declared
`-> Nil` could only be there for a side effect, and is a compile error:

```text
method `log:` returns Nil on a Value type — Value types should not have
side-effecting void methods; consider `Object subclass:` instead
```

A method that may have no answer declares a union (`-> String | Nil`), and one
that works through effects belongs on an `Object subclass:`. Exempt are
class-side methods, `subclassResponsibility` placeholders, methods taking a
`Block` (the block has the effects) and `TestCase` subclasses
([ADR 0042](ADR/0042-immutable-value-objects-actor-mutable-state.md)).

#### Value equality

Value objects compare by **structural equality**: two objects with the same class and the same slot values are equal (`==`).

```beamtalk
p1 := Point x: 3 y: 4
p2 := Point x: 3 y: 4
p1 == p2    // => true

p3 := Point x: 9 y: 9
p1 == p3    // => false

// with*: result equals a freshly constructed object
(p1 withX: 10) == (Point x: 10 y: 4)   // => true
```

This compares the **representation**, and cannot be changed: the equality operators are not overridable (see [Equality operators cannot be overridden](guide-messages.md#equality-operators-cannot-be-overridden)). A value type whose logical value differs from its stored form — one that is not canonicalised, or that carries a field outside its identity — should override `equals:` and say so in its class documentation.

A `Value` built before a [hot reload](beamtalk-tooling.md#values-built-before-a-reload) changed its class's fields is read in the new shape, but compares and hashes by the fields it was built with.

#### Value objects in collections

Value objects work seamlessly with all collection methods:

```beamtalk
points := #((Point x: 1 y: 1), (Point x: 2 y: 2), (Point x: 3 y: 3))

// collect: transforms elements
points collect: [:p | p x]           // => #(1, 2, 3)

// select: filters elements
points select: [:p | p x > 1]        // => #(Point(2, 2), Point(3, 3))

// inject:into: folds
points inject: 0 into: [:sum :p | sum + p x]   // => 6
```

#### Reflection

```beamtalk
p := Point x: 3 y: 4
p fieldAt: #x          // => 3
p fieldAt: #y          // => 4
p fieldNames size      // => 2  // contains #x and #y; order is not guaranteed
p class                // => Point
Point superclass       // => Value

// Full chain from self up to (and including) Object (or Object class for metaclass receivers)
Counter superclassChain        // => #(Counter, Actor, Object)
Object superclassChain         // => #(Object)
Counter class superclassChain  // => #(Counter class, Actor class, Object class)
```

`liveName` answers a class's registered name, or `nil` once the class has been removed or renamed (BT-6291). Unlike `name`, it does not raise `class_not_found` for such a class. A metaclass answers its class's name, without ` class`.

```beamtalk
Integer liveName        // => #Integer
Integer class liveName  // => #Integer
```

Class objects order by name (BT-6521). `<`, `<=`, `>` and `>=` on a class or metaclass compare `name`, so `Beamtalk allClasses sort` answers the classes in name order. A metaclass sorts by its own name (`Integer class`), just after its class. For live classes the operators agree with `==` and `hash`: two class objects have equal names only when they are the same class. `sort`, `max` and `min` on elements that do not understand their ordering selector (`<` for `sort` and `min`, `>` for `max`) raise `does_not_understand` with a hint that names the operation and the fix: use `sort:` with a comparison block.

```beamtalk
Integer < String          // => true
Integer <= Integer        // => true
String > Integer          // => true
```

### Field Access and Assignment

Direct field access within actors using dot notation:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Read field
current := self.value

// Write field
self.value := 10

// Explicit assignment
self.value := self.value + 1
self.count := self.count - delta
self.total := self.total * factor
```

**Note:** `self.field` compiles to direct map access, not a message send. For external access to another actor's state, use message sends.

**Undeclared fields are a compile error.** `self.x`, read or written, must name a field (`field:` or `state:`) declared on the class or an ancestor; otherwise the compiler reports ``unknown field `x` on `Helper` `` rather than failing at run time with "key not found". When the class has a unary method `x` the hint says "did you mean `self x`?" (a common slip: `self.msgId` for `self msgId`), otherwise it suggests a close field name. Classes whose fields are not fully known stay exempt: a superclass whose definition the compiler cannot see, `native:` classes, `TestCase` subclasses (fixture fields are set in `setUp`), and a class whose own superclass chain sends `fieldAt:put:` or `perform:` (it can add a field at run time; a sender elsewhere does not count).

**Parenthesized assignment:** A field assignment used as an operand (the receiver or argument of a send, an element of a literal, an assigned value) must be wrapped in parentheses. There, `(self.x := 5)` answers the assigned value:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Assignment as expression (returns 6)
(self.x := 5) + 1

// Field assignments as sequential statements
self.x := 5
self.y := self.x + 1
self.y
```

Parentheses only matter in operand position. Around a whole statement they change nothing. (In a `Value subclass:` method a field assignment `self.x := …` is a compile error, parenthesised or not; use `self withX: newValue` to build a new instance.)

**Limitation:** In an actor instance method a block reads and writes the actor's fields live, wherever it is made and run (see [Actor Blocks See Live State](guide-blocks-and-control-flow.md#actor-blocks-see-live-state)). In a value-type method, field assignments (`self.x :=`) in stored closures are still a compile error — they require control-flow context for state threading. A closure that assigns an outer local may not be stored at all: a block may assign a captured variable only where it is written directly as the argument of a control-flow construct or a compiler-known collection message (`do:`, `inject:into:`, `on:do:`, ...), and a block that is stored, returned, placed in a collection literal or passed to any other method is rejected at the assignment ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), see [What Works and What Doesn't](guide-blocks-and-control-flow.md#what-works-and-what-doesnt)). Have the block answer the new value and assign it where the block is called.

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// ❌ ERROR in a value-type method; works in an actor instance method (ADR 0137)
nestedBlock := [:m | self.x := m]

// ✅ Field mutation in control flow blocks
true ifTrue: [self.x := 5]

// ✅ Local variable mutation in a control-flow block
count := 0
10 timesRepeat: [count := count + 1]   // count => 10
```

### Abstract and Stub Methods

Empty method bodies are a **compile-time error**. Use one of these two explicit forms instead:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Abstract interface contract — must be overridden by subclasses
area => self subclassResponsibility

// Work-in-progress stub — not yet implemented
processPayment => self notImplemented
```

| Method | Purpose | Error message |
|--------|---------|---------------|
| `subclassResponsibility` | Abstract method; subclass must override | ``"`area` is abstract in Shape: Blob must define it"`` when it is the method's whole body; otherwise `"This method is abstract and must be overridden by a subclass"` |
| `notImplemented` | Work-in-progress stub | `"Method not yet implemented"` |

Both methods raise a runtime error with a clear message. The distinction is intent: `subclassResponsibility` signals an interface contract, while `notImplemented` marks incomplete work.

**Abstract methods are checked at compile time (BT-6635).** A method whose whole body is `self subclassResponsibility` (or `^ self subclassResponsibility`) is abstract. A class that is not marked `abstract` and inherits an abstract method, instance or class side, without defining it gets a warning naming the method and the class that declared it, for a `Basket` with no builder: "`Basket` does not define `class withAll:`, which `Collection` declares abstract". Define the method, or mark the class `abstract` if it is only a base for others. The warning is in the `inheritance` category, so `--warnings-as-errors` (and the stdlib build) makes it an error. A method that raises `subclassResponsibility` only on some paths has a real default and is not abstract.

### Class-Side Methods (ADR 0048)

Methods prefixed with `class` belong to the class itself, not to instances. They are called on the class name directly.

```beamtalk
Object subclass: MathUtils
  class factorial: n =>
    n <= 1
      ifTrue: [1]
      ifFalse: [n * (self factorial: n - 1)]

  class fibonacci: n =>
    n <= 1
      ifTrue: [n]
      ifFalse: [(self fibonacci: n - 1) + (self fibonacci: n - 2)]

MathUtils factorial: 10    // => 3628800
MathUtils fibonacci: 10    // => 55
```

Common uses:
- **Factory methods:** `Counter spawn`, `Point x: 3 y: 4` (auto-generated from `field:` declarations)
- **FFI namespaces:** `File readAll: path`, `Json parse: str` — class methods wrapping Erlang modules
  **Where a class method runs (ADR 0142, ADR 0153, ADR 0167).** In the process that sends it, like a function in an Erlang module. A class has no process and no state of its own. The constructors `new`, `new:`, `startLink` and `startLink:` are no exception, and neither is a class method installed as a runtime fun (ADR 0084, such as one from `ClassBuilder classMethods:`). It makes no difference how the method is reached: a literal send, a class in a variable, a send to the metaclass (`Counter class make`), `perform:`, `Beamtalk classNamed:`, a class passed as an argument, or an Erlang caller of `class_send`. `sealed` and `class sealed` play no part.

  So `self()`, the process dictionary and the mailbox are the caller's, two callers run the same method at the same time, and there is no timeout. What the method creates belongs to the caller and **ends with it**: an ETS table, a port, a socket, a link, a monitor or a timer.

  (`spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` start the actor from the caller, not linked to it. The `TestCase` run selectors `runAll`, `run:` and `run:replay:` run the tests in a process of their own, which the caller waits for: up to 5 minutes by default, then a `timeout` error.)

  **To keep a table, a port or a link**, create it in an Actor's `initialize`. The actor owns it for as long as it runs, does one thing after the other, and can be supervised. `SessionStore` in [Creating a Table](guide-collections.md#creating-a-table) is an example. A class that needs state or a queue delegates to an Actor in the same way.

  Two tools find a class method that creates such a resource by mistake: a lint, and for constructors also a check while the program runs.

  - **`class-method-process-resource`** — the method runs in the caller, and the call creates a resource tied to the calling process (`ets:new`, `erlang:open_port`, `spawn_link`, `link`, `monitor`, `register`, `erlang:send_after`/`start_timer`, `timer:send_after`/`send_interval`/`apply_interval`/`apply_repeatedly`) or acts on the calling process itself (`self()`, the process dictionary, `process_flag`, `unlink`, `demonitor`). The resource is the caller's, and dies with it. The fix is to move ownership to an Actor (create the resource in its `initialize`). Suppress with `@expect class_method_process_resource`, or package-wide with `class-method-process-resource = "off"`.

  For an ordinary class method the lint sees direct calls only: a helper that does the FFI is not followed, and the `Ets` constructors are not flagged, because a table that the caller owns is what they are for.

  **In a constructor the lint looks further (BT-7199).** There it also reports `Ets new:type:`, `private:`, `protected:` and `newOrExisting:type:`, and it follows helpers of the same package: class methods, methods of a non-actor object whose type the compiler knows, and functions in your `native/*.erl`. `startLink` and `startLink:` may link a process to their caller, which is what they are for.

  **What the lint can't see.** It stays silent when it cannot decide, so no warning is no proof:
    - a receiver whose type the compiler doesn't know, or a method, or one that it sends to `self`, that a subclass overrides;
    - a block that is stored or passed to a method of your own. It may run in another process;
    - a helper of one class that reaches the resource only through another class, or, in another file, through a native function or a method defined outside its class body (`Helper >> open => …`), or that also sends `delete` to some other object;
    - calls to other packages and to OTP modules (`gen_tcp`, `file`, `digraph`), and an Erlang `fun`;
    - in the REPL, helpers of a class that was compiled earlier;
    - `ClassBuilder classMethods:` blocks.

  It also stays silent when the same method, or the same native function, gives such a resource up again (`ets:delete/1`, `port_close`, `cancel_timer`, `Ets delete`). The development check finds some of the rest.

  **The development check.** A build without `--optimize`, and a class compiled in the REPL's workspace, checks each `new`, `new:`, `startLink` and `startLink:` when it runs, and a `Value`'s generated `new`, or its generated constructor over the public fields, when a field default that it fills in runs code. When one leaves a link, a port, a monitor or an ETS table with the calling process, a warning is logged with the class, the selector and what was left; in a workspace it is in `workspace.log`. The process that a `startLink` or `startLink:` answers may be linked. `beamtalk release`, an escript and `--optimize` builds contain no check. What it can't see:
    - a constructor that nobody ran, or one that raised;
    - a timer;
    - who made a link: one that another process makes to the caller at the same moment is reported as the constructor's;
    - whose table it is, if another process makes one while a `new` or `new:` runs: the count of tables is of the whole node, so the check can then name a table that the caller already owned. A `startLink` or `startLink:` is never blamed for such a table.
- **Supervisor lifecycle:** `class supervise`, `class current` (configuration such as `childSpecs` and `strategy` is instance-side, ADR 0135)
- **Singleton access:** `class current` — ask the runtime for the named Actor that is the singleton (see [A class has no state](#a-class-has-no-state-adr-0153) below)

**`error:` on a class object.** A class object is an `Object`, so a class with no class-side `error:` answers `error:` with `Object>>error:`: `Integer error: "x"` raises a `user_error` (its `errorClass` is `#'Integer class'`), whether the class is written literally, held in a variable or reached with `perform:`, and so does `self error: "x"` in its class methods. A class that defines a class-side `error:` (`Result class>>error:`, `Logger class>>error:`) receives the send instead, by every route: `Result error: #x` builds a `Result`. Inside such a method, `self error: m` sends to that same class-side `error:` again, so `class error: m => self error: m` recurses instead of raising. To raise from it, use `super error: m` (which reaches `Object>>error:`) or `Error signal: m`.

#### A class has no state (ADR 0153)

A class holds no state. There is no `classState:`, no `late classState:` and no `self.x` in a class method; each is a compile error ("a class has no slots"), with no deprecation period. `state:` (per-instance actor state) and `field:` (per-instance immutable data) are the only slots. Pick the replacement by what the state was for:

| Use | Replacement |
|---|---|
| Mutable shared state, a singleton | A named Actor |
| A counter | `AtomicCounter` |
| A cache | `Ets`, or an Actor's `state:` |
| A literal constant | A class method: `class limit => 100` |
| A value that is expensive to build | `PersistentTerm at: key ifAbsentPut: [...]` |

The full old-to-new table is in the [CHANGELOG](../CHANGELOG.md) entry for ADR 0153.

**A singleton is a named Actor**, and `current` asks the runtime each time it is called:

```beamtalk
Actor subclass: Registry
  state: entries = #{}

  class current -> Registry => (self named: #registry) unwrap

  register: key as: value => self.entries := self.entries at: key put: value
  lookup: key => self.entries at: key ifAbsent: [nil]
```

The application's supervisor starts the actor under that name (a `SupervisionSpec` with a `name`), so it is restarted if it dies. In a script or at the REPL, start it once with `Registry spawnAs: #registry`.

**A shared counter** is an `AtomicCounter`, created once and looked up by name from any process:

```beamtalk
AtomicCounter new: #ordersCreated    // once, at application start
(AtomicCounter named: #ordersCreated) increment
```

### Programmatic Class Creation (ClassBuilder) (ADR 0038 / ADR 0084)

`Object subclass: Counter …` is the grammar form, but a class can also be built
**programmatically** by cascading messages to a `ClassBuilder` and ending with
`register`. This is a first-class user API (the same protocol the compiler emits
for the grammar form): `register` returns the new, dispatchable class object.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Build a class in one cascade. register returns the canonical class object.
account := Object classBuilder
  name: #Account;
  superclass: Object;
  fields: #{ #balance => 0 };
  methods: #{ #balance => [:inst | inst fieldAt: #balance] };
  classMethods: #{ #open => [:self | 1] };
  register

account new balance        // => 0
Account open               // => 1  (also reachable by name — the name IS the class)
```

`register` is the last message to a builder, whether the class is registered or
refused: the builder is an actor, and it stops. To try again after a refusal,
make a new one with `classBuilder`.

Each block value is **compiler-lowered** into the same dispatchable fun a
file-defined method produces, so `super` /
`self` resolve — it is not a naive runtime closure. Class methods built this way
are callable and reflectable (ADR 0084).

**`super` in a method block.** In a `methods:`, `addMethod:body:`,
`classMethods:` or `addClassMethod:body:` block of a `classBuilder … register`
cascade, `super` starts above the class being built, not above the class the
block is written in. The block's first parameter is the receiver. As with any
`super`, the cascade must be inside a method (the REPL's top level rejects it).
It needs a literal `name:` symbol in the same cascade: a `super` in an instance-method block
of a cascade with a computed name is a compile error. A block stored in a
variable first, or given to a builder outside such a cascade, is an ordinary
closure, and its `super` belongs to the method that wrote it.

**Inherited methods.** A built class inherits its superclass's methods, following
a reload of the superclass. A `printString` or `displayString` a
superclass writes wins over `Object`'s, as in a file-defined subclass.

**Incremental piece API.** A class can be assembled one piece at a time before
`register` — the "browser" use case. The `add*` setters write the same maps the
bulk setters do, and `removeMethod:` / `removeClassMethod:` drop a piece:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
Object classBuilder
  name: #Tally;
  superclass: Object;
  addField: #count default: 0;
  addMethod: #answer body: [:inst | 42];
  addClassMethod: #tally body: [:self | 15];
  register

Tally new answer           // => 42
Tally tally                // => 15
```

**Instantiation.** A purely programmatic (module-less) builder class instantiates
with `new` / `new:`, exactly like a compiled value type:

```beamtalk
point := Object classBuilder name: #P; superclass: Object; fields: #{ #x => 0, #y => 0 }; register
point new: #{ #x => 3, #y => 4 }     // => P  // fields seeded from the map
```

**Redefining a class.** `register` with the name of an existing class replaces it, also for
code that is compiled already: its subclasses, and callers that name the class or have a parameter
of its type, run the new methods from then on. `superclass:` can name another superclass than the
class had; its subclasses then inherit from there. A superclass that is missing, or that is the class
itself or below it, is refused and nothing changes. Loading the class from source takes it back.

**Actors.** A `ClassBuilder` class below `Actor` or `Supervisor` can't be started, since it has no
code to run a process: `spawn` raises an error. Define a class in source below it and spawn that one.

**Metadata parity.** Optional setters bring a builder-defined class to `:help`
parity with a file-defined one — `methodSignatures:` / `classMethodSignatures:`,
`methodDocs:` / `classMethodDocs:`, `methodReturnTypes:` / `classMethodReturnTypes:`,
`classDoc:`, `meta:`, and `isConstructible:`. The class-side method bodies are
also auto-indexed for `SystemNavigation` source-text queries.

**Class-side live edit.** A registered class's class method can be live-edited
with the same `>>` patcher used for instance methods (see *Live Patching* and
*Same-File Extension Methods* below), e.g. `Counter class >> limit => 100`.
The class-side dispatch path picks up the new class method immediately (ADR 0084).
Installing a runtime `classMethods:` fun over a selector the class's current compiled
module already exports is accepted, with a warning in the log (naming the class, the
selector and the module): from then on every send runs the fun, the `self` sends of the
class's own compiled methods included, until a reload of the class brings the compiled
method back (ADR 0166).
Separately, a runtime class-method fun (a builder `classMethods:` fun) is
removable: `X class removeSelector: #sel` takes it back (BT-4438; see
*Removing methods* below). To add or replace a method on a running class from
Erlang, send `compile:source:` through the executor; there is no Erlang
call that installs a bare fun as a class method (BT-6239).
This does not apply to a `>>` live edit like the one above: that recompiles the
class, so `removeSelector:` removes the edited method outright.

> The grammar form (`Object subclass: …`) remains the idiomatic way to define a
> class in source. The programmatic builder is for tooling, REPL exploration, and
> metaprogramming where the class shape is computed rather than written out.

### Doc Comments (`///`)

Triple-slash comments (`///`) are structured documentation parsed into the AST and queryable at runtime via `Beamtalk help:`. They support Markdown formatting and a `## Examples` convention with fenced code blocks.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
/// Counter — A simple incrementing actor.
///
/// Demonstrates actor state and message passing.
///
/// ## Examples
/// ```beamtalk
/// c := Counter spawn
/// c increment   // => 1
/// ```
Actor subclass: Counter
  state: value = 0

  /// Increment the counter by 1 and return the new value.
  ///
  /// ## Examples
  /// ```beamtalk
  /// Counter spawn increment   // => 1
  /// ```
  increment => self.value := self.value + 1
```

Query documentation at runtime:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `"== Counter < Actor ==\n  incr` vs `"== Counter < Actor ==\nInstan`) -->
```beamtalk
Beamtalk help: Counter
// => "== Counter < Actor ==\n  increment\n  ..."

Beamtalk help: Counter selector: #increment
// => "== Counter >> increment ==\n  increment\n\nIncrement the counter by 1..."
```

Doc comments flow from source → AST → compiled BEAM module → runtime. They are not stripped at compilation. The `## Examples` blocks are the source for `Beamtalk help:` output and can be verified by the test framework.

#### Documenting Parameters (`## Arguments` / `## Options`)

The signature carries the declared shape; the `///` comment carries the human-readable meaning. Parameter names are inferred from the signature — never repeat them with `@param`/`@returns` tags ([ADR 0008](ADR/0008-doc-comments-and-api-documentation.md), Resolved Question 3). Document parameters with conventional Markdown headings:

- `## Arguments` — one bullet per parameter: name in backticks, type in parentheses, then what it means.
- `## Options` — for a parameter that takes an option list (a `List` of tuples, in the Erlang style) or a flag list (a `List` of symbols): one bullet per key or flag, each with what it means (and, for a keyed option, its type and default).

The recipe for an option list:

1. Declare a named `type` alias for the option shape so the signature stays readable.
2. Type each parameter as `name :: Type` and give the method a `-> ReturnType`.
3. Under `## Options`, list one bullet per key with its type and default value.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
/// A single fetch option: a key tuple of name plus value.
type FetchOption = Tuple(Symbol, String | Integer | Boolean)

Object subclass: Fetcher
  /// Fetch a URL with options.
  ///
  /// ## Arguments
  /// - `url` (String) — the URL to fetch.
  ///
  /// ## Options
  /// - `#timeout` (Integer, default `5000`) — request timeout in milliseconds.
  /// - `#retries` (Integer, default `3`) — times to retry on failure.
  /// - `#agent` (String, default `"beamtalk"`) — User-Agent header value.
  ///
  /// ## Examples
  /// ```beamtalk
  /// Fetcher fetch: "https://example.com" options: #({#timeout, 1000})
  /// ```
  class fetch: url :: String options: opts :: List(FetchOption) -> String =>
    opts isEmpty ifTrue: [url] ifFalse: [url]
```

**Flag lists.** When every option is a bare on/off flag, declare the alias as a union of symbol literals and type the parameter `List(Alias)`. Each bullet under `## Options` names one flag; there is no per-flag type or default. The parameter itself is still required — describe the empty case as "pass `#()` for none", never as a default, and offer a shorter selector without the list when callers commonly pass no flags. `Regex class>>from:options:` is the stdlib example:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
/// A single PCRE compile flag.
type RegexOption = #caseless | #multiline | #dotall | #extended | #ungreedy

sealed typed Value subclass: Regex native: beamtalk_regex
  /// Compile a regex pattern with PCRE options (class method).
  ///
  /// ## Arguments
  /// - `pattern` (String) — the PCRE pattern to compile.
  /// - `opts` (List(RegexOption)) — compile flags; pass `#()` for none.
  ///
  /// ## Options
  /// - `#caseless` — case-insensitive matching.
  /// - `#multiline` — `^` and `$` match at line breaks.
  class from: pattern :: String options: opts :: List(RegexOption) -> Result(Regex, Error) =>
    self delegate
```

Document the flags once, on the canonical method, and point other methods that take the same alias at it in prose (for example `String>>matchesRegex:options:` says "See `Regex class>>from:options:` for the option list") rather than copying the bullets. (Method-level `@see Class>>selector` is not parsed by the help/LSP/MCP surfaces, so don't use it for this.) When the flags are interpreted by native Erlang code, the runtime's accepted set must be tested against the alias members — `beamtalk_regex_tests` does this for `RegexOption` by reading the alias from the stdlib app's `type_aliases` metadata.

This mirrors the Erlang (`-type` + `-doc`), Gleam (`///`), and Elixir (`## Options`) idiom: the type alias is the machine-checked shape, the bullet list is the prose. A list literal passed to a `List(E)` parameter has each element checked against `E`: `options: #(#bogus)` warns `Element 1 of argument 2 of 'from:options:' on Regex expects RegexOption (…), got #bogus`, as does a non-symbol element or a tuple of the wrong shape. Only a list literal written at the call site is checked element by element — a list built at runtime, or held in a variable typed plain `List(Symbol)`, reaches the method unchecked — so the native implementation must still validate what it receives.

### Method Category Dividers (`// === Name ===`)

A `// === Name ===` comment placed between methods introduces a **method category** — a named group used across all surfaces: the LSP outline (`documentSymbol`), VS Code breadcrumbs/sticky-scroll, LSP folding ranges (`textDocument/foldingRange`), REPL `:help` grouped method listing, and MCP `docs` structured output.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Value subclass: Point
  field: x :: Integer
  field: y :: Integer

  // === Accessing ===

  /// The X coordinate.
  x -> Integer => self.x

  /// The Y coordinate.
  y -> Integer => self.y

  // === Arithmetic ===

  /// Add two points.
  + other :: Point -> Point =>
    Point x: self.x + other x y: self.y + other y
```

**Format:** a leading `//` line comment whose trimmed text is `=+ <name> =+`, where the leading and trailing `=` runs are the same length (3 or more) and `<name>` is non-empty. Triple-slash (`///`) comments are not recognized as dividers. A `=`-bordered comment that looks like a divider but doesn't parse as one (mismatched `=` run lengths, too-short runs, `///` instead of `//`) is flagged by `beamtalk lint` as a near-miss (BT-3240). A class with no dividers keeps the existing flat outline — no behavior change.

Methods following a divider belong to that category until the next divider or end of class. Instance-side and class-side methods are merged in true source order (not grouped by side). The REPL falls back to the flat alphabetical listing when grouping can't be trusted (no on-disk `.bt` file, no dividers, or unflushed `>>` patches). The stdlib uses this convention throughout (BT-2601, BT-2626, BT-3237, BT-3239, BT-3240).

## Same-File Extension Methods (`>>`)

The `>>` syntax defines a method on a class from outside its body (ADR 0066, narrowed by [ADR 0152](ADR/0152-remove-cross-file-extension-methods.md)). It is valid only where the class's source is at hand: in the file that defines the class, or as a live edit at the REPL or from the IDE / MCP (`save_method`, `Class compile:source:`). A `>>` definition in a file that does not define its target class is a compile error; see *Cross-file extensions were removed* below.

A method body, in a class or an extension, sees only `self`, its parameters, its own locals and `true`/`false`/`nil`. Top-level bindings and REPL variables are not visible inside it: pass them as arguments or store them in a field (BT-4665).

```beamtalk
// pt.bt — Pt is defined in this file
Value subclass: Pt
  field: x :: Integer = 0

  getX => self.x

// Instance method
Pt >> isZero => self.x =:= 0

// Class-side method
Pt class >> make => Pt x: 9

// Keyword method with typed parameter
Pt >> extra: n :: Integer => self.x + n

// Binary method
Pt >> + other :: Pt => Pt x: self.x + other getX
```

### Type annotations on extensions

Same-file extensions support the same `-> ReturnType` annotation as regular methods.
Additionally, extensions accept `:: -> ReturnType` as a visual separator between
the selector and return type — especially useful on unary methods where there
are no parameters to carry `::` annotations.

```beamtalk
// Standard return type syntax (same as inside a class)
Pt >> doubled -> Pt => Pt x: self.x * 2

// Extension-style: `:: ->` separates selector from return type
Pt >> negated :: -> Pt => Pt x: 0 - self.x

// Typed parameters with :: -> return type
Pt >> shiftBy: n :: Integer :: -> Pt => Pt x: self.x + n
```

Both forms are equivalent — the return type flows to the type checker identically.
The `:: ->` form is preferred for unary extensions; the `->` form is preferred
when parameters already have `::` annotations (to avoid consecutive `::` tokens).

### One file is one compilation unit for its class

An extension written in the target class's own file (`Pt >> extra: n => ...`
or `Pt class >> make => ...` next to `Value subclass: Pt`) is part of `Pt`.
The compiler folds it into the class before analysis and codegen, in `beamtalk
build`, `run`, `test` and the REPL alike. A folded method is an ordinary method
of the class: it gets a dispatch arm, static and direct calls, type checking and
reflection, and it is not treated as an extension by browse or LSP grouping.

- Defining the same selector in the class body and in a same-file extension
  (instance or class side) is a duplicate method definition, the same error as
  defining it twice in the body. There is no last-one-wins.
- On a `native:` actor, an instance-side same-file extension is a compile error
  (instance sends go to the backing `gen_server`). A class-side one folds into
  the facade module.
- Reloading the file replaces the whole class, folded methods included, so no
  stale row survives a reload.

### Cross-file extensions were removed (ADR 0152)

A `Class >> selector => ...` or `Class class >> selector => ...` in a file that does not define `Class` (including another file of the same package, and `pkg@Class >> ...`) is a compile error:

```text
error: `String >> shout` adds a method to String, which is not defined in this file; cross-file extension methods were removed (ADR 0152)
```

There is no deprecation period. What stays: a `>>` in the file that defines the class (above), a live `Foo >> sel => ...` / `Foo class >> sel => ...` at the REPL, IDE / MCP `save_method` and `Class compile:source:`, and the `Foo >> #sel` reflection operator, which answers a `CompiledMethod` and is not a definition.

Lookup is therefore closed: the receiver's compiled method, then each ancestor's compiled method (on the class side, the class methods; ADR 0084 runtime class-method funs count as the class's own methods), then `doesNotUnderstand:args:`. There is no extension step on either side, so loading a package cannot change which method answers a send to an existing class. The `doesNotUnderstand:args:` step is the same for a `Value`, an `Actor` and a supervisor handle, for a direct send and for `perform:`, and an inherited override counts. A `super` send of a selector no superclass defines raises `does_not_understand` without consulting the override.

Migration:

- **You own the class:** put the method in the class's file, in the body or as a same-file `>>`.
- **You do not own the class:** write the operation on a class of your own that takes the value (`Shout of: aString` instead of `aString shout`). To override behaviour, subclass (if the class is not sealed) or wrap.
- **JSON for a foreign class:** convert at the boundary with a `using:` converter in the holder's `JsonMapping` (`mapField:to:using:`) instead of giving the foreign class an `asJson`.

See [ADR 0152](ADR/0152-remove-cross-file-extension-methods.md) for the full design and migration table.
