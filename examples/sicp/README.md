# SICP in Beamtalk

A Scheme interpreter written in Beamtalk that runs the code of
*Structure and Interpretation of Computer Programs* (Abelson and Sussman)
unmodified, chapter 5's evaluators and compiler included.

The interpreter is about 1,100 lines of Beamtalk code in 15 classes, with no Erlang
code of its own. The book's code in [`scheme/book/`](scheme/book/) is about
3,400 lines of Scheme, written for MIT Scheme in the 1990s and copied here
byte for byte.

```beamtalk
scheme := Main start
scheme eval: "(define (square x) (* x x))"   // => "()"
scheme eval: "(square 12)"                   // => "144"
scheme eval: "(define p (list 1 2))"         // => "()"
scheme eval: "(begin (set-car! p 10) p)"     // => "(10 2)"
```

## What runs

Each of these is the book's own file, loaded and run by a test in
[`test/main_test.bt`](test/main_test.bt):

| Book section | File | What the test checks |
|---|---|---|
| 4.1 The metacircular evaluator | `ch4-mceval.scm` | `(fact 10)`, and a session through its driver loop |
| 4.1.7 Separating analysis from execution | `ch4-analyzingmceval.scm` | evaluating a lambda call |
| 4.2 Lazy evaluation | `ch4-leval.scm` | `(try 0 (/ 1 0))` answers 1: the division is never evaluated |
| 4.3 Nondeterministic computing (`amb`) | `ch4-ambeval.scm` | every value of an `amb` that meets a `require` |
| 4.4 Logic programming | `ch4-query.scm` | a query against the book's company database |
| 5.4 The explicit-control evaluator | `load-eceval.scm` | `(fact 6)` = 720 in 208 stack pushes, the count the book gives |
| 5.5 Compilation | `load-eceval-compiler.scm`, `ch5-compiler.scm` | compiled `(fact 6)` = 720 in 43 pushes |

That is an interpreter (the book's chapter 5 register machine), running an
interpreter (the explicit-control evaluator), running on this one. The `amb`
evaluator finds the Pythagorean triples with sides up to 13 in about three
seconds.

[`scheme/book/README.md`](scheme/book/README.md) shows how to start each one,
and gives the book code's license (CC BY-SA 4.0, not the repository's
Apache-2.0).

## The interpreter

| Class | Kind | Role |
|---|---|---|
| [`Main`](src/main.bt) | Actor | A session: `eval:`, `evalAll:`, `load:`, `input:`, `output` |
| [`SchemeReader`](src/scheme/scheme_reader.bt) | Object | Text to expressions |
| [`SchemeEval`](src/scheme/scheme_eval.bt) | Object | `eval` and `apply` and the special forms: about 360 lines of code |
| [`SchemePrimitives`](src/scheme/scheme_primitives.bt) | Object | About 120 built-in procedures, as a table of blocks |
| [`SchemePrinter`](src/scheme/scheme_printer.bt) | Object | Values back to Scheme notation, circular lists included |
| [`SchemeEnv`](src/scheme/scheme_env.bt) | Object | The global environment, the heap and its collector |
| [`SchemeFrame`](src/scheme/scheme_frame.bt) | Value | One call's bindings |
| [`SchemeScope`](src/scheme/scheme_scope.bt) | Protocol | What `SchemeEnv` and `SchemeFrame` both answer |
| [`SchemeRef`](src/scheme/scheme_ref.bt) | Value | The address of a heap object |
| [`SchemePair`](src/scheme/scheme_pair.bt), [`SchemeLambda`](src/scheme/scheme_lambda.bt), [`SchemePromise`](src/scheme/scheme_promise.bt), [`SchemeBox`](src/scheme/scheme_box.bt) | Value | What the heap holds |
| [`SchemeCell`](src/scheme/scheme_cell.bt), [`SchemeSymbol`](src/scheme/scheme_symbol.bt) | Value | A `set!`-able variable; a symbol |

[`AGENTS.md`](AGENTS.md) lists every special form and built-in procedure.

### `eval` is a `match:`

SICP's `eval` is a case analysis on the shape of an expression. In Beamtalk
that is a `match:` with list patterns:

```beamtalk
class eval: expr :: SchemeExpr in: env :: SchemeScope -> SchemeValue =>
  expr match: [
    sym :: SchemeSymbol -> env lookup: sym name;
    #(head :: SchemeSymbol | args) -> self evalForm: head args: args in: env;
    #(head | args) -> self apply: (self eval: head in: env) args: (self evalAll: args in: env);
    pair :: SchemePair -> self error: "Bad syntax: " ++ (SchemePrinter print: pair);
    _ -> expr
  ]
```

The reader works the same way. One regular expression splits the source into
tokens (`allMatches:`), and the parser matches list patterns over them:
`#("(" | rest)` starts a list, `#("'" | rest)` is a quote,
`#("(", "." | _)` is a malformed dotted list.

### Proper tail calls

Applying a procedure ends in a call to `eval:` from a `match:` arm, and BEAM
makes every call in tail position a jump. So a Scheme loop runs in constant
space without a trampoline: `(loop 300000)` takes about 0.3 seconds.

That needs call frames that nothing else holds on to. A `SchemeFrame` is an
immutable `Value` (bindings and a parent scope), made per call and dropped
when the call returns, unless a closure keeps it.

### Mutable pairs and a garbage collector

Scheme pairs can be changed in place (`set-car!`, `set-cdr!`), and the book
depends on it: its evaluators keep their environments in mutable lists. BEAM
terms are immutable, so a pair made while a program runs lives in a heap and
Scheme holds a `SchemeRef` to it. Changing the pair changes it for every
holder, and `eq?` compares refs, which is identity. Quoted lists stay ordinary
immutable lists; Scheme calls them constants, and changing one is an error.

The heap is a table in the session's process. A table of that kind is not
seen by BEAM's garbage collector, so the interpreter has its own: a
mark-and-sweep over the heap, run between top-level expressions once the heap
has doubled since the last one. It marks from the global environment through
frames, closures, promises and pairs, keeps cycles alive and frees the rest.
Section 5.3 of the book describes this kind of collector.

It runs only between top-level expressions because, during one, some objects
are held only in the evaluator's own Beamtalk variables, where the collector
cannot see them. So garbage made inside one long expression stays until that
expression returns.

### Why the session is an actor

`Main` is an `Actor`, and its process owns the heap. Only source text and
printed results cross between processes. That matters on BEAM: a value sent to
another process is copied, and copying loses sharing. A stream is mostly
shared structure, so an early version that kept the environment in a separate
actor copied streams into it, and their size grew exponentially; the prime
sieve timed out. Keeping the whole evaluation in one process made it about 17
times faster.

An evaluation is therefore a call to an actor, with the usual 5 second timeout.
For a long one, use `scheme withTimeout: 60000`.

## What this exercises in Beamtalk

- `match:` with list, cons (`#(h | t)`), type (`x :: Class`) and literal
  patterns, as the main control structure.
- `typed` classes throughout. `beamtalk type-coverage` reports about 99%.
- Type aliases for Scheme's values
  (`type SchemeValue = SchemeExpr | SchemeRef | SchemePrimitive`).
- `Value`, `Actor` and `Object` classes, each where its contract fits, and a
  `Protocol` (`SchemeScope`) that two classes answer.
- Blocks as Scheme's built-in procedures, held in a dictionary
  (`SchemePrimitives for:`).
- `String allMatches:` with a regular expression as the reader's tokenizer.
- Non-local return (`^`) from blocks for early exits.
- `ProcessDictionary`, `Set`, `Random`, `Time` and `File` from the standard
  library.

What it ran into, all filed:

- [BT-6525](https://linear.app/beamtalk/issue/BT-6525): type aliases cannot be
  recursive, so the elements of a Scheme list are untyped. Most of the last 1%
  of type coverage is this.
- [BT-6526](https://linear.app/beamtalk/issue/BT-6526): a send to a value typed
  with a protocol infers no type, so `SchemeScope` costs coverage.
- [BT-6527](https://linear.app/beamtalk/issue/BT-6527): a `String` stored on
  its own in `ProcessDictionary` reads back as a `Binary`. The interpreter
  stores strings inside lists to avoid it.
- [BT-6523](https://linear.app/beamtalk/issue/BT-6523): a misspelled class name
  in a type annotation is not reported.

Also filed, [BT-6524](https://linear.app/beamtalk/issue/BT-6524) (a file holding
only `type` declarations would not load in the REPL), is fixed.

## Running it

```bash
cd examples/sicp
beamtalk test    # every test, the book's programs included
beamtalk repl    # then `scheme := Main start`
```

From the REPL, load and run one of the book's evaluators:

```beamtalk
scheme := Main start
scheme load: "scheme/book/ch4-mceval.scm"
scheme eval: "(define the-global-environment (setup-environment))"
scheme input: "(define (twice x) (cons x (cons x '()))) (twice 12)"
[scheme eval: "(driver-loop)"] on: Error do: [:e | e message]
scheme output   // ends with ";;; M-Eval value:\n(12 12)\n…"
```

The driver loop reads what `input:` gave it and stops with an error about
`#<eof>` when that runs out, since the book wrote it for a person typing.
