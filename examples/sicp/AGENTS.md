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

Beamtalk looks like Smalltalk and runs on the BEAM. This page holds what is easily got wrong; look up the rest (last section) instead of guessing from Smalltalk, Erlang or Elixir. A whole program, an actor and its tests are on one short page: https://www.beamtalk.dev/docs/guide-start

## Commands

```bash
beamtalk build | test | lint | fmt | repl | run    # run: a project made with --app
beamtalk check                                      # every error in every file; build stops at the first file
just ci                                             # before you commit. If it stops at the format: beamtalk fmt
beamtalk deps add <name>                            # or --git <url>, --path <dir>
```

- Code is in `src/`, tests in `test/`. One class per file, and the file has its name: `CheckRegistry` in `check_registry.bt`. Anything else doesn't compile.
- `beamtalk.toml` is the manifest with the dependencies. `_build/` is generated: don't edit it.
- `beamtalk run Main main: a b` sends `main:` with a **list** of texts, `#("a", "b")`; `beamtalk run Main run` needs no arguments.
- HTTP is in the package `http` and YAML in `yaml`, not in the standard library.

## Not Smalltalk

| Not | But |
|---|---|
| `\| temp \|`, a `.` after each statement | nothing: `x := 1` declares, a new line ends the statement |
| `'text'`, `"comment"` | `"text"`, `// comment`; `///` documents the class or method below it |
| `'hello ', name` | `"hello {name}"`, or `++`. Inside a string a quote is `""` and a brace `\{` |
| `a = b` | `a =:= b`; `==` also holds for `1 == 1.0` |
| `^` on the last line | only for an early return. In a block it leaves the whole method |
| `2 + 3 * 4` is 20 | it is 14 |
| `x : Integer` | `x :: Integer`, and `add: n :: Integer -> Integer => ...` |
| `a withX: 1; withY: 2` on a value | `a withX: 1 \|> withY: 2`. A cascade drops the first copy |

## Four kinds of class

```beamtalk
// Immutable data: getters, withX: copies, equality, and a constructor (Point x: 3 y: 4)
typed Value subclass: Point
  field: x :: Integer = 0
  field: y :: Integer = 0

  + other :: Point -> Point => Point x: self.x + other x y: self.y + other y
```

```beamtalk
// A process with state. Counter spawn, or Counter spawnWith: #{#count => 5}.
// Unlike a Value it has no getters: write the ones that others need
typed Actor subclass: Counter
  state: count :: Integer = 0

  increment -> Integer => self.count := self.count + 1

  count -> Integer => self.count
```

- `Object subclass:` holds no data at all: class methods (`class square: n => n * n`) and calls into Erlang.
- `Supervisor subclass:` starts actors: `childSpecs => #(Counter)`. By default it restarts none of them. An actor asks for it with `class supervisionPolicy -> RestartStrategy => #permanent` (always) or `#transient` (after a crash only).
- `typed` makes the checker warn about a missing annotation.
- A class has no variables of its own. Shared state is in an actor, an `AtomicCounter` or an `Ets`.
- The keyword constructor wants every field; `Point new: #{#x => 3}` keeps the defaults of the others.
- When a `state:` slot is renamed or changes its type, running actors need `shapeVersion:` and `class migrateFromV1:`.

## You would write this, Beamtalk has that

| Instead of | Write |
|---|---|
| `x isNil ifTrue: [nil] ifFalse: [x size]` | `x ifNotNil: [:v \| v size]`, `x ifNil: [0]`, `ifNil:ifNotNil:` |
| reading JSON key by key | `d atPath: #("head", "sha") ifAbsent: [nil]`, or a map pattern: `#{"id" => id :: Integer, ?"title" => t} -> ...` |
| `Dictionary` for keys you know | `type Options = #{#host => String, ?#port => Integer}`: a misspelt key is a warning |
| `r isError ifTrue: [^...]`, then `unwrap` | `v := r valueOrDo: [:e \| ^Result error: e]`, or `match:` with `Result ok: v ->` |
| `[...] on: Error do: [:_ \| nil]` | `on: ConcurrencyError do:` when the other actor may be gone; else log the error |
| `Symbol` with `_ -> ...` for a few fixed names | `type Mode = #idle \| #running` and `matchExhaustive:`: a missing case doesn't compile |
| `isKindOf:` in a row, `pair at: 1` | `match: [n :: Integer -> ...; s :: String -> ...]`, `{a, b} := pair` |
| `Timer every:do:`, `handleInfo:` | in an actor: `(self after: 500) look`, `self watch: job then: #ended:reason:`, `(self ask: agent then: #answered:) run: x` |
| `state: x :: T \| Nil = nil`, set once | `late state: x :: T` |
| `Timer sleep:` or a loop in a test | `self waitUntil: [store isLoaded]` |

More of them, with examples that run: https://www.beamtalk.dev/docs/guide-has-that

## What surprises

- **A block may assign a local of its method only where it is written directly in one of the common control-flow and collection messages** (`do:`, `collect:`, `inject:into:`, `ifTrue:`, `whileTrue:`, `on:do:`): `n := 0`, then `list do: [:x | n := n + x]`. Stored, returned or given to any other method, such as `andThen:` or `sort:`, it doesn't compile: answer the value from the block.
- **A send to an actor waits for the answer,** for 5 seconds. Two actors that ask each other wait for each other: tell with `actor note: x!`, a statement of its own that has no answer.
- **An error in an actor's method goes to the caller.** The actor goes on, with its state as before the message. But if the message was sent with `!` or `self after:`, nobody gets the error, and the actor crashes.
- **`spawnAs: #name` and `named: #name` answer a `Result`.** So does `File readAll:`. `"4x" asInteger` raises; `Integer parse: text radix: 10` answers a `Result`.
- **Calls into Erlang** that answer `{ok, V}` or `{error, R}` arrive as a `Result`: `(Erlang file read_file: path) ifOk: [...] ifError: [...]`.
- **Errors:** raise one with `self error: "no such order"`. `Result tryDo: [...]` turns an exception into a `Result(T, Exception)`; after `Result error: "text"` the type is `Result(T, String)`.
- **An unknown message** is a `does_not_understand` error at run time. Where the type is known, `build` and `check` only give a hint and still succeed, so read the hints. Give parameters, slots and answers a type, and don't silence the hint with `@expect`.
- **`matchExhaustive:` needs a known type:** annotate an untyped value first.

## Tests

```beamtalk
TestCase subclass: PointTest
  field: origin :: Point = Point new

  // a TestCase is a value: end setUp with `self`, or the tests may not see the field
  setUp =>
    self.origin := Point x: 1 y: 1
    self

  testAdd =>
    self assert: (self.origin + (Point x: 1 y: 2)) y equals: 3

  testDivideByZero => self should: [1 / 0] raise: #badarith
```

A `// =>` checks nothing in a `TestCase`; it does in documentation examples and `.btscript` files.

## Work with the running system

The MCP server `beamtalk` gives you a live workspace. Try things in it instead of concluding from the source.

1. `load_project` with `path: "."` and `include_tests: true`, then `evaluate` whatever you want to know.
2. After an edit in a file `reload_class`; for a new file `load_file`; after edits in several files `load_project` again.
3. `test` with the name of the test class, `CounterTest`. The name of any other class runs nothing and looks like success. `beamtalk test` before you commit.
4. For a fault in something that runs: `list_actors`, `inspect`, `supervision_tree`, and `beamtalk workspace logs`.
5. `try_method` and `save_method` change one method of the running system, not the file. `flush` writes what you saved to the files; until then `reload_class` puts the version in the file back, and `beamtalk test` doesn't see it. Give `save_method` the version that `read_method` answers as `base_version`, or you overwrite somebody else's edit.

## Look it up

- A class or method: `docs` with `class` and `selector`, or `:help List join:` in the REPL.
- Which class does it: `search_classes` with two or three key words ("remove duplicates", not a sentence).
- How something is written: `search_examples`, with `limit: 2`, since its answers can be very long.
- The language guide: https://www.beamtalk.dev/docs/language-features lists its pages, one per subject. Read the page you need. Patterns, binary data (`<<...>>`), protocols and `late` are there in full.

<!-- beamtalk:template end -->
