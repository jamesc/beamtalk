# MAL in Beamtalk

[MAL ("Make a Lisp")](https://github.com/kanaka/mal) is a Clojure-like Lisp
built in eleven steps, from a REPL that echoes its input (step 0) to one that
can run MAL written in MAL (step A). Each step has a test file, and the MAL
project runs every implementation against the same tests. This is the
Beamtalk implementation.

It is about 840 lines of Beamtalk code in 28 classes, with no Erlang code of
its own. Every step passes all of its upstream tests, including the
deferrable and optional ones, and so does MAL written in MAL running on
`StepAMal`.

```beamtalk
mal := MalSession of: StepAMal
mal rep: "(def! fib (fn* (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))"   // => "#<function>"
mal rep: "(fib 20)"                                    // => "6765"
mal rep: "(defmacro! unless (fn* (c a b) `(if ~c ~b ~a)))"   // => "#<macro>"
mal rep: "(unless false :yes :no)"                     // => ":yes"
mal rep: "(try* (throw \{:a 1}) (catch* e (get e :a)))" // => "1"
```

## What runs

Each step is a class, a subclass of the step before, named as upstream's
`impls/<language>/` layout names its entry points:

| Step | Class | Adds | Tests | Passing |
|---|---|---|---:|---:|
| `step0_repl` | `Step0Repl` | the REPL loop | 24 | 24 |
| `step1_read_print` | `Step1ReadPrint` | reader and printer | 121 | 121 |
| `step2_eval` | `Step2Eval` | evaluation, arithmetic | 15 | 15 |
| `step3_env` | `Step3Env` | `def!`, `let*`, `DEBUG-EVAL` | 38 | 38 |
| `step4_if_fn_do` | `Step4IfFnDo` | `if`, `fn*`, `do`, the core functions | 199 | 199 |
| `step5_tco` | `Step5Tco` | tail calls (nothing to add, see below) | 8 | 8 |
| `step6_file` | `Step6File` | `eval`, `load-file`, atoms, `*ARGV*` | 71 | 71 |
| `step7_quote` | `Step7Quote` | `quote`, `quasiquote` | 124 | 124 |
| `step8_macros` | `Step8Macros` | `defmacro!`, macro expansion | 61 | 61 |
| `step9_try` | `Step9Try` | `try*`/`catch*`, `throw`, hash-maps | 173 | 173 |
| `stepA_mal` | `StepAMal` | metadata, `*host-language*`, self-hosting | 113 | 113 |

The counts are those of upstream's `runtest.py` with `--deferrable
--optional`. MAL written in MAL (upstream's `impls/mal/`), run on
`StepAMal`, passes the same tests for its steps 0–4 and 6–A; upstream has no
step 5 for it. Upstream's `*ARGV*` test (`tests/run_argv_test.sh`) passes too.

[`test/mal_step_test.bt`](test/mal_step_test.bt) runs all of these in
`beamtalk test`: one test per step, one per self-hosted step, and checks
that its own reading of the test files finds the same cases `runtest.py`
does. It skips one optional case, `(> (time-ms) start-time)`, which only
passes if a millisecond has gone by since the line before; on a fast machine
it can fail under upstream's harness too.

The tests, and MAL in MAL, are upstream's own files, copied unmodified into
[`upstream/`](upstream/). They are licensed MPL-2.0, not Apache-2.0; see
[`upstream/README.md`](upstream/README.md).

## Running it

```bash
cd examples/mal
beamtalk test                        # every step's tests, and MAL in MAL
./run                                # a REPL of stepA_mal
STEP=step4_if_fn_do ./run            # a REPL of another step
./run file.mal arg1 arg2             # run a MAL program, with *ARGV* = ("arg1" "arg2")
```

`run` is the entry point upstream's harness calls (`STEP=<step> ../beamtalk/run`).
It runs `beamtalk run <Class> main:`, passing the caller's working directory
first so that `load-file` and `slurp` find files relative to it.

In the REPL, `MalSession of: Step3Env` gives a session to send `rep:` to, as
above.

## The interpreter

```text
MalSession (Actor) ──▶ StepAMal (Value) ──▶ MalReader / MalPrinter / MalCore
   the REPL loop        the evaluator         reading, printing, built-ins
```

### Values: one recursive type

Every MAL value is a `MalValue`, a recursive type alias (ADR 0164):

```text
type MalValue = Nil | Boolean | Integer | String | MalSymbol | MalKeyword
              | List(MalValue) | MalList | MalVector | MalMap | MalFn | MalAtom
```

A MAL list is a Beamtalk `List(MalValue)`, nil, booleans, integers and
strings are Beamtalk's own, and the rest are small `Value` classes. Every
class is `typed`, so the type checker follows `MalValue` through the reader,
the evaluator, the printer and the core functions.

### `eval` is a `match:`

`Step2Eval>>eval:in:` is one `match:` over the shape of a form: a symbol is
looked up, `#(head :: MalSymbol | args)` is a special form or a call, a
vector or map evaluates its elements, anything else evaluates to itself. The
printer is a `match:` over the value types, and the reader a `match:` over
tokens (`#("(" | rest)`, `#("~@" | rest)`, …).

### Special forms without `super`

Each step adds special forms, so the obvious design is for each step to
override `eval:in:`, handle its own forms and send the rest to `super`. A
`super` send costs about five times a self-send, though, and by step A every
evaluation would make nine of them. Instead `Step2Eval` names every special
form MAL will have, in one `match:` on the symbol's name, and sends each to a
method of its own (`evalIf:in:`, `evalTry:in:`, …). Until its step, a form's
method treats it as an ordinary call; the step that adds the form overrides
the method. Together with running the evaluator as a `Value` (below), that
made it about 2.6 times faster.

### Proper tail calls

Applying a function ends in a call to `eval:in:` from a `match:` arm, and BEAM
makes every call in tail position a jump. So MAL loops run in constant space
with no trampoline, and `Step5Tco` has nothing to add: it is an empty class,
and `(sum 100000 0)` runs on step 5 as it does on step A.

### Environments and atoms

An environment frame (`MalEnv`) is an immutable `Value`: `fn*` and `let*`
make a new one per call, and nothing holds it once the call returns unless a
closure does. But `def!` must change an environment so that a closure made
before it sees it; that is how a function calls itself. So what `def!` binds
is kept in the process dictionary of the evaluating process, under the
frame's own key, and every copy of the frame finds it there. Atoms work the
same way.

Atoms are not actors. MAL written in MAL keeps every environment in an atom,
so `deref` is as common as a variable lookup, and a message to an actor
would copy the environment's closures every time.

Nothing removes those entries: what `def!` bound in a frame, and every
atom, lasts as long as the session's process. For the step tests that is a
few thousand entries. A long-running MAL program that makes many closures
which `def!` inside their frames would grow without bound.

### Why the session is an actor

`MalSession` is an `Actor` and the evaluator runs in its process, so what
`def!` binds stays in one process from one line to the next. Only source
lines and printed results cross between processes. In the Beamtalk REPL each
input line runs in a process of its own, so a bare evaluator would forget
`def!` between lines; `MalSession of:` gives the REPL a session that keeps
them.

The evaluator itself is a `Value` with no state but its environment, and
writes output through a block the session gives it. Self-sends on a `Value`
are cheaper than on an `Actor`, and it never needs to be one.

### Errors

A MAL error is a `MalError` (an `Error` subclass) and MAL's `throw` raises a
`MalThrown` carrying the thrown value; `try*`/`catch*` is `on: Error do:`.
Errors from Beamtalk itself, such as a division by zero, are caught the same
way and their message becomes the caught value. The REPL prints any uncaught
error as `Error: <message>` and goes on.

## Performance

Upstream's `tests/perf3.mal` counts how many times a macro-heavy loop runs in
ten seconds: about 4,200 for this implementation, against about 5,800 for
upstream's Python one on the same machine. `perf1.mal` and `perf2.mal` take
2 ms and 7 ms. Starting a session takes about 2 seconds, most of it starting
the BEAM and the compiled package.

## Language issues found

Each of these was hit while writing this, and is filed:

- **Command-line arguments arrive as binaries, not `String`.** `main:` is
  declared to take `List(String)`, but `++` on an argument fails with
  "Type error in 'string_to_binary'". `Step0Repl class>>main:` converts each
  one with `asStringUnchecked`. Filed as BT-6569; the conversion can go once
  it is fixed.
- **`super` sends cost about five times a self-send**, in `Value` and
  `Actor` classes alike (about 0.75 µs against 0.13 µs on an actor and
  0.035 µs on a value). That shaped the special-form dispatch above. Filed
  as BT-6570; the dispatch is worth keeping either way, as it puts every
  special form in one place.
- **An `Error` subclass's instance methods are not understood by the
  exceptions it raises.** `MyErr signal: "x"` raises an exception whose
  class is `MyErr`, but `e respondsTo: #extra` is false for a method `extra`
  that `MyErr` defines. So `MalThrown` carries its value as the exception's
  `reason` (`signal:reason:`), not in a method of its own. Filed as
  BT-6571; once it is fixed, `MalThrown` can have a `value` method.

And some rules that shaped the code without being bugs:

- A `match:` arm holds one expression, and a `when:` guard may not send
  messages, so longer cases became methods of their own.
- A `Value` class's methods may not return `Nil` unless they take a block,
  which is why output goes through blocks the session supplies.
- `{` in a string literal starts interpolation, so the reader's patterns and
  the printer write `\{`.
- Classes in `test/` are not loaded by `beamtalk test`, so the step-test
  runner is part of `MalStepTest` itself.

## Submitting it upstream

The layout already matches `impls/<language>/`: one entry per step, named as
upstream expects, and a `run` script. To submit it, it would still need:

- a `Dockerfile` that installs Beamtalk, and a `Makefile` (with nothing to
  build, or a `beamtalk build`);
- an entry in upstream's `IMPLS.yml`;
- the step tests copied from `upstream/` dropped, since upstream has them;
- perhaps a longer start timeout: `runtest.py` waits 10 seconds for the
  first prompt and a session starts in about 2.
