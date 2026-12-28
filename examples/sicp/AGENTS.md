# sicp — Agent Guide

This workspace contains a minimal Scheme interpreter written in Beamtalk, inspired by SICP.

## Workspace Structure

```text
sicp/
├── beamtalk.toml        # Package manifest
├── src/
│   ├── main.bt             # Main — a Scheme session (an actor): `Main start eval: "(+ 1 2)"`
│   └── scheme/
│       ├── scheme_reader.bt    # SchemeReader — tokeniser and parser
│       ├── scheme_printer.bt   # SchemePrinter — values back to Scheme notation
│       ├── scheme_eval.bt      # SchemeEval — the evaluator: eval, apply and the special forms
│       ├── scheme_primitives.bt # SchemePrimitives — the built-in procedures
│       ├── scheme_symbol.bt    # SchemeSymbol — symbol value type
│       ├── scheme_pair.bt      # SchemePair — a pair: a literal one, or a heap object a SchemeRef points to
│       ├── scheme_lambda.bt    # SchemeLambda — a closure (a heap object)
│       ├── scheme_promise.bt   # SchemePromise — memoized `delay`, for streams (a heap object)
│       ├── scheme_ref.bt       # SchemeRef — the address of a heap object: a value with identity
│       ├── scheme_scope.bt     # SchemeScope — protocol for where names are looked up and changed
│       ├── scheme_env.bt       # SchemeEnv — the global environment and the heap, with its collector
│       ├── scheme_frame.bt     # SchemeFrame — one call's bindings (an immutable value)
│       ├── scheme_cell.bt      # SchemeCell — a mutable variable (`set!`, internal `define`)
│       └── scheme_box.bt       # SchemeBox — a cell's contents in the heap
├── scheme/
│   └── book/            # The book's own code, unmodified (CC BY-SA 4.0; see its README.md)
├── test/
│   ├── main_test.bt     # BUnit tests for a Main session
│   └── scheme_test.bt   # BUnit tests for the reader, evaluator and printer
├── AGENTS.md            # This file
├── .mcp.json            # MCP server config
├── .github/
│   └── copilot-instructions.md
└── .gitignore
```

## Scheme Interpreter

The interpreter supports:
- **Data types**: integers, floats, booleans (`#t`/`#f`), strings, symbols, lists and pairs that `set-car!`/`set-cdr!` can change (quoted ones are constants), procedures, promises
- **Reader**: `'x`, `` `x ``, `,x` and `,@x`, `;` comments, dotted lists, several expressions per source (`evalAll:`, `load:`)
- **Special forms**: `quote`, `quasiquote`, `define` (including `(define (f x) ...)` and internal defines), `set!`, `lambda`, `if`, `cond` (with `else` and multi-expression clauses), `begin`, `let`, `let*`, `and`, `or`, `delay`, `cons-stream`
- **Procedures**: bodies of several expressions; rest parameters (`(lambda (a . more) …)`, `(lambda args …)`, `(define (f . xs) …)`); proper tail calls (a loop runs in constant space)
- **Primitives**:
  - numbers: `+ - *` (any number of arguments), `/` (exact when it divides evenly, else a float), `quotient`, `remainder`, `abs`, `min`, `max`, `= < > <= >=`, `even?`, `odd?`, `zero?`, `square`, `sqrt`, `expt`, `exp`, `log`, `sin`, `cos`, `floor`, `ceiling`, `round`, `truncate`, `exact->inexact`, `inexact->exact`, `gcd`, `lcm`, `random`, `runtime`
  - lists: `cons`, `car`, `cdr`, `set-car!`, `set-cdr!`, every `c[ad]r` of two to four letters (`caar`…`cddddr`), `list`, `length`, `append`, `reverse`, `list-ref`, `map`, `for-each`, `apply`, `memq`, `memv`, `member`, `assq`, `assv`, `assoc`
  - predicates: `not`, `null?`, `pair?`, `list?`, `eq?` (identity), `eqv?`, `equal?` (structure), `symbol?`, `number?`, `integer?`, `string?`, `boolean?`, `procedure?`
  - strings: `string-append`, `string=?`, `string<?`, `string-length`, `substring`, `number->string`, `symbol->string`, `string->symbol`
  - streams: `force`, `stream-car`, `stream-cdr`, `stream-null?`, `list->stream`, `the-empty-stream`
  - input, output and files: `read` (from the session's `input:`), `eof-object?`, `display`, `newline`, `load` (relative to the loading file), `eval` (in `user-initial-environment`, the global one), `error`
  - SICP's names `true`, `false` and `nil`
- **Error handling**: clear errors ("Not a procedure: 1", "Bad syntax: (if)", "Arity mismatch: expected 1, got 2", "Unbound variable: x") instead of raw BEAM crashes

A pair made at run time lives in the session's heap and Scheme holds a
`SchemeRef` to it, so `set-car!` changes it for every holder. The heap has
a mark-and-sweep collector that runs between top-level expressions, once
the heap has doubled; garbage made inside one long expression stays until
that expression returns. Call frames stay immutable values outside the heap,
so a tail-recursive loop runs in constant space.

`scheme/book/` holds the book's own code, unmodified, and it all runs: the
chapter 4 evaluators (metacircular, analyzing, lazy, `amb`), the query
system, and chapter 5's register-machine simulator, explicit-control
evaluator and compiler. Its `README.md` shows how to start each one.

### Usage

`Main` is a session: definitions persist between `eval:` calls, and
results come back in Scheme notation. `display` output is collected and
read with `output`.

```beamtalk
scheme := Main start
scheme eval: "(define (square x) (* x x))"   // => "()"
scheme eval: "(square 7)"                    // => "49"
scheme eval: "(begin (display (square 3)) (newline))"   // => "()"
scheme output                                // => "9\n"
scheme eval: "(define p (list 1 2))"         // => "()"
scheme eval: "(begin (set-car! p 10) p)"     // => "(10 2)"
```

A session is an actor whose process holds its environment, so an
evaluation is a call with the usual 5 second timeout. For a long
computation, send through `scheme withTimeout: 60000`.

The pieces can also be used directly, within one process (the environment
lives in the process dictionary of the process that made it):

```beamtalk
SchemeEval eval: (SchemeReader read: "(* 3 (+ 1 2))") in: SchemeEval defaultEnv    // => 9
```

### Running Tests

```bash
cd examples/sicp
beamtalk test
```

## Starting the REPL

```bash
cd examples/sicp
beamtalk repl
```

<!-- beamtalk:template begin -->
<!-- Generated by `beamtalk agents refresh`. Add project notes outside these markers. -->

Each `.bt` file holds exactly one class, named in snake_case after it:
`Counter` lives in `src/counter.bt`, `CheckRegistry` in
`src/check_registry.bt`, `CounterTest` in `test/counter_test.bt`. Putting two
classes in one file is a compile error, and so is a file name that doesn't
match its class.

## Build & Run

```bash
beamtalk build       # Compile to BEAM bytecode
beamtalk test        # Run BUnit tests
beamtalk fmt         # Format sources in place (fmt-check to verify)
beamtalk lint        # Style and redundancy checks
beamtalk repl        # Interactive development (auto-loads the package)
beamtalk run         # Run an application (projects created with --app)
just ci              # fmt + lint + build + test (CI runs the same steps; lint is non-blocking there)
```

Dependencies: `beamtalk deps add <name>` (registry), `--git <url>` or
`--path <dir>`. For example, `HTTPClient`/`HTTPServer` come from the `http`
package and `Yaml` from `yaml`; they are not in the standard library.

## Beamtalk Syntax Basics

```beamtalk
// Variables: no declarations, just assign
x := 42
name := "world"
greeting := "hello {name}"      // string interpolation
both := "hello " ++ name        // concatenation

// Message sends
x factorial                     // unary
3 + 4                           // binary
x between: 1 and: 100           // keyword
#(1, 2, 3) inject: 0 into: [:sum :each | sum + each]

// Blocks (closures)
square := [:n | n * n]
square value: 5                 // => 25

// Equality: =:= strict, == loose (1 == 1.0). There is no bare `=`.
x =:= 42
```

Type annotations use `::` (double colon): `field: x :: Integer = 0`,
`add: n :: Integer -> Integer => ...`. A `typed` class
(`typed Value subclass: Point`) asks the checker to warn on missing annotations.

## Class Kinds

The data keyword states the mutability contract, and using the wrong one is a
compile error.

```beamtalk
// Value: immutable data, no process. field: slots; you get getters,
// withX: copies, a keyword constructor (Point x: 3 y: 4) and structural equality.
Value subclass: Point
  field: x :: Integer = 0
  field: y :: Integer = 0

  + other :: Point -> Point => Point x: self.x + other x y: self.y + other y
```

```beamtalk
// Actor: a BEAM process (gen_server). state: slots are mutable.
Actor subclass: Counter
  state: count :: Integer = 0

  increment -> Integer => self.count := self.count + 1
  count -> Integer => self.count
```

```beamtalk
// Object: no instance data at all (state:/field: are compile errors).
// Use it for class-method namespaces and FFI wrappers.
Object subclass: MathUtil
  class square: n :: Integer -> Integer => n * n
```

```beamtalk
// Supervisor: an OTP supervision tree; children start in order.
Supervisor subclass: AppSup
  childSpecs => #(Counter)
```

Choosing:
- Plain data → `Value`
- Mutable state or concurrency → `Actor` (`Counter spawn`, `Counter spawnWith: #{#count => 5}`)
- Stateless helpers / FFI namespace → `Object` with class methods
- A long-running service → `Supervisor`, started with `beamtalk run` (see `[application]` in `beamtalk.toml`)

A class holds no state of its own (there is no `classState:`). Use an Actor (or `AtomicCounter`, `Ets`) for shared mutable state, a class method for a constant, and `PersistentTerm` for a value that is expensive to build.

## Development Workflow

The `.mcp.json` MCP server gives you a live REPL session; Claude Code starts
it automatically via `beamtalk-mcp --start`. Use it as your primary
environment, and check behaviour by evaluating code rather than inferring
it from source.

**Session startup:**

1. Call `describe` to discover the available tools and protocol version
2. Call `load_project` with `include_tests: true` to load all source and tests
3. On a new codebase, read the language guide at https://www.beamtalk.dev/docs/language-features

**Edit → reload → test loop:**

1. Edit a `.bt` file
2. `reload_class` (or `load_file`; `load_project` again after multi-file edits)
3. `test` with a class name or file path: fast, no full rebuild
4. `evaluate` to debug: bindings persist between calls
5. Run `beamtalk test` from the CLI as the final full-suite check before committing

**MCP tools:**

| Tools | Use for |
|-------|---------|
| `describe`, `load_project`, `load_file`, `reload_class` | Start a session; load and reload code |
| `evaluate`, `test`, `complete` | Run expressions and tests; completion |
| `docs`, `search_examples`, `search_classes`, `list_classes` | Class and method docs; idiomatic examples (offline) |
| `lint`, `diagnostic_summary` | Diagnostics without a full build |
| `read_method`, `try_method`, `precheck_method`, `save_method`, `save_class` | Read a method, live-patch it, then write it back to source. Pass the version `read_method` answers to `save_method` as `base_version` |
| `inspect`, `list_actors`, `supervision_tree`, `actor_stats` | Look at running actors |
| `show_codegen` | Inspect the generated Core Erlang |

`describe` lists the rest (tracing, refactoring renames, packages, nodes).

Useful `evaluate` expressions: `Beamtalk help: Counter` (class docs),
`Workspace load: "src/counter.bt"`, `Counter reload`, `Workspace classes`.

## Essential Patterns

### Errors and Results

```beamtalk
// Erlang FFI returns {ok, V} / {error, R} as a Result
(Erlang file read_file: "config.json")
  ifOk: [:content | content size]
  ifError: [:reason | 0]

// Chain fallible steps; unwrap raises on an error
size := ((Erlang file read_file: "config.json") andThen: [:c | Result ok: c size]) unwrap

// Exceptions: raise with error:, catch with on:do: or capture with tryDo:
[1 / 0] on: Error do: [:e | 0]
outcome := Result tryDo: [1 / 0]
outcome isError
```

An unknown message raises a `does_not_understand` error; use `respondsTo:` to
check first.

### Destructuring and match:

Name the parts of a value where you receive it; do not index into it.

```beamtalk
// tuple (tuples come from Erlang; {ok, _}/{error, _} arrive as a Result instead)
{front, back} := Erlang lists split: 2 with: #(1, 2, 3)
#[first, second] := #[10, 20]       // array, exact size
#{#x => px} := #{#x => 1, #y => 2}  // dictionary, partial match
count := front size

count match: [
  0 -> "none";
  1 -> "one";
  _ -> "many"
]
```

`match:` also takes constructor, tuple, array, map, type and guarded arms. Reach
for it before an `isKindOf:` ladder or an `isOk`/`unwrap` pair:

```beamtalk
Object subclass: Describer
  class result: r :: Result(Integer, String) -> String =>
    r match: [
      Result ok: n when: [n > 100] -> "big {n}";
      Result ok: n -> "got {n}";
      Result error: reason -> "failed: {reason}"
    ]

  class shape: v -> String =>
    v match: [
      {#point, x, y} -> "point {x},{y}";
      #[a, b] -> "pair {a},{b}";
      #{#kind => kind} -> "tagged {kind}";
      s :: String -> s;
      nil -> "nothing";
      _ -> "other"
    ]
```

Limits: a constructor pattern exists for `Result ok:` / `Result error:` only,
and its sub-pattern is a variable, `_`, a literal, a tuple or a map (not an
array or binary).

### Exhaustive matches: `matchExhaustive:`

Over a closed set (a symbol union, `Result`, `T | Nil`) write
`matchExhaustive:` instead of `match:` with a `_ -> "should not happen"` arm.
Adding a member to the `type` then fails the build at every match that forgot it:

```beamtalk
type Mode = #idle | #running | #stopped

Object subclass: ModeLabel
  class for: mode :: Mode -> String =>
    mode matchExhaustive: [
      #idle -> "idle";
      #running -> "running";
      #stopped -> "stopped"
    ]

  class unwrap: r :: Result(Integer, String) -> Integer =>
    r matchExhaustive: [
      Result ok: n -> n;
      Result error: _ -> 0
    ]
```

There is a closed set whenever you can name the cases, classes included: a
`type` alias over leaf classes, matched with `x :: Class ->` arms. The same
holds for your own `Value` classes (`type Node = TextNode | VarNode | TagNode`).
Adding a member to the alias makes every match that does not handle it a
compile error:

```beamtalk
type Scalar = Integer | String | Symbol

Object subclass: Describe
  class scalar: v :: Scalar -> String =>
    v matchExhaustive: [
      n :: Integer -> "number {n}";
      s :: String -> "text {s}";
      y :: Symbol -> "symbol {y}"
    ]
```

The scrutinee must have a known closed type: a `Dynamic` value (a bare tuple
element, an untyped parameter) is an error, so annotate it first or use `match:`
with a `_` arm.

### Block Mutations

Blocks given to control-flow and collection messages (`do:`, `collect:`,
`inject:into:`, `ifTrue:`/`ifNotNil:`, `and:`/`or:`, `whileTrue:`, `on:do:`,
`Result tryDo:`, `at:ifAbsent:`, ...) write the enclosing method's locals, in
Value, Actor and Object methods alike. No accumulator dict, tuple fold or
recursive helper is needed:

```beamtalk
count := 0
#(1, -2, 3) do: [:n | n > 0 ifTrue: [count := count + 1]]
count
```

Where a write cannot be handed back, the compiler rejects it rather than
dropping it silently: a block that writes a local and is passed to a
user-defined method (such as `Result andThen:`), stored, or returned is a
compile error. Return the value from the block instead.

### Types for data, generics and slots

Describe decoded JSON and option dictionaries with a map-shape type, not a bare
`Dictionary`. The checker then flags a misspelt or missing key:

```beamtalk
type ClientOptions = #{#host => String, ?#port => Integer, ?#tls => Boolean}

Value subclass: Client
  field: host :: String = "localhost"
  field: port :: Integer = 80

  class fromOptions: opts :: ClientOptions -> Client =>
    Client host: (opts at: #host) port: (opts at: #port ifAbsent: [80])
```

`?#k` marks an optional key; a trailing `...` (`#{#kind => Symbol, ...}`) makes
the shape open. A type parameter takes no bound: annotate the parameter or
method argument with the protocol where the body needs it (`item :: Printable`),
and compose protocols with an intersection type (`P & Q`).

```beamtalk
Protocol define: Sortable
  /// The key used for ordering.
  sortKey -> Object
```

To require several protocols at once, intersect them in a type annotation
(`x :: Sortable & Comparable`). Protocols cannot extend one another.

A slot that is assigned once, by an explicit lifecycle call, is `late state:`.
Do not model it as `T | Nil = nil` and check it on every read. Leave a slot
nilable when a stale value would be wrong:

```beamtalk
Actor subclass: Connection
  late state: socket :: Integer
  state: host :: String = "localhost"

  open: handle :: Integer -> Integer => self.socket := handle
```

### Pipelines

`|>` sends each message to the previous result: `a m1 |> m2` is `(a m1) m2`.
Use it for a chain of functional updates or collection steps instead of nested
parentheses:

```beamtalk
Value subclass: Req
  field: method :: Symbol = #get
  field: path :: String = "/"

  class demo -> Req => Req new withMethod: #post |> withPath: "/items"

#(1, 2, 3, 4) select: [:x | x isEven] |> collect: [:x | x * 10]
```

### Wire formats (binary)

Build and take apart frames with `<<...>>` segments, the same syntax in both
positions. A size can be a literal or a variable bound earlier in the pattern:

```beamtalk
Object subclass: Frame
  class encode: payload :: Binary -> Binary =>
    len := payload size
    <<16:8, len:24, payload/binary>>

  class decode: frame :: Binary -> Binary | Nil =>
    frame match: [
      <<16:8, n:24, body:n/binary>> -> body;
      _ -> nil
    ]
```

Sizes take variables and arithmetic, not message sends: bind `payload size` to
a local first. An unaligned `rest/bits` tail is a `Bitstring`, not a `Binary`.

### Changing an actor's state layout

When a `state:` slot is renamed, retyped or derived, bump `shapeVersion:` and
add `class migrateFromVN: old :: Dictionary -> Dictionary` (one per step).
Adding a defaulted slot needs neither. Details: the language reference,
"Shape Versioning".

### Actors

A message send to an actor is a synchronous `gen_server:call` (5s default
timeout). Postfix `!` sends an async cast and returns `nil`:
`counter increment!`. Two actors calling each other synchronously deadlock
until the timeout, so use `!` for notifications.

### Tests (BUnit)

```beamtalk
TestCase subclass: PointTest
  field: origin :: Point = Point new

  // TestCase is a Value: setUp returns the updated test. End it with a
  // field assignment or an explicit `self`, or the field stays nil.
  setUp =>
    self.origin := Point x: 0 y: 0
    self

  testAdd =>
    sum := self.origin + (Point x: 1 y: 2)
    self assert: sum x equals: 1
    self deny: sum y =:= 0

  testDivideByZero => self should: [1 / 0] raise: #badarith
```

Assert with `self assert:equals:` and friends. A `// =>` comment in a `TestCase`
method is not checked (the compiler warns); `// =>` asserts only in `.btscript`
expression tests and doc examples.

## Not Smalltalk: Common Pitfalls

Beamtalk looks like Smalltalk but has important differences. The compiler
catches most of these, but they waste time:

| Smalltalk habit | Beamtalk equivalent | Notes |
|---|---|---|
| `\| temp \|` temp declarations | Just use `:=` | No declaration syntax, in methods or blocks |
| Trailing `.` on every statement | Newline separates statements | `.` is optional |
| `"a comment"` | `// a comment` | Double-quoted text is a string; `///` is a doc comment |
| `'single quotes'` | `"double quotes"` | `""` inside a string is a literal `"` |
| `a = b` | `a =:= b` (or loose `==`) | Bare `=` is not an operator |
| `^value` on the last line | Just `value` | `^` is only for early returns |
| Left-to-right binary (`2+3*4 = 20`) | Math precedence (`2+3*4 = 14`) | `*` binds tighter than `+` |
| `'hello', name` | `"hello {name}"` or `++` | |
| `:` type annotations | `::` | `field: x :: Integer = 0` |
| `instanceVariableNames:` | `field:` (Value) / `state:` (Actor) | `Object` subclasses hold no data |
| `x isKindOf: Result` / `isOk` ladder, `at: 1` | `x match: [Result ok: v -> ...; Result error: e -> ...]` | Constructor, tuple, array and map patterns |
| `_ -> "should not happen"` arm | `matchExhaustive:` | Over a closed union or `Result`; a missing case is a compile error |
| `state: x :: T \| Nil = nil`, set once | `late state: x :: T` | Only if a stale value is never wrong |
| `Dictionary` for known keys | `type Opts = #{#k => T, ?#o => U}` | Typo'd keys become warnings |
| Nested parentheses around `with...:` updates | `\|>` pipeline | `a withX: 1 \|> withY: 2` |

`^` inside a block is a non-local return: it exits the enclosing *method*.

```beamtalk
Object subclass: Search
  class firstPositive: items :: List(Integer) -> Integer | Nil =>
    items do: [:n | n > 0 ifTrue: [^n]]
    nil
```

## Style

- Never write `x at: 1` / `x at: 2` on a tuple, array or `Result` to pick fields
  apart. Destructure it (`{a, b} := x`, `#[a, b] := x`) or `match:` on it, so each
  part has a name at the use site: `{method, target, headers, t} := ...`.
- Use `match:` with constructor patterns on a `Result` before an `isOk`/`unwrap`
  pair, and `matchExhaustive:` over a closed set so adding a case breaks the build.
- Construct a `Value` with its keyword constructor by default
  (`Point x: 3 y: 4`), as the language reference recommends. Use the `new:`
  map form, one entry per line, when there are many slots or you want some
  slots to keep their defaults: missing keys keep defaults, while the keyword
  constructor requires every slot. Either reads better than a long `withX:`
  chain.

## Language Documentation

- Full language reference: https://www.beamtalk.dev/docs/language-features (read it when starting work on a new Beamtalk codebase)
- Syntax rationale: https://www.beamtalk.dev/docs/syntax-rationale
- The MCP `search_examples` tool finds idiomatic, working code offline

<!-- beamtalk:template end -->
