# Test overlap report

Finds tests that cover the same runtime behaviour at more than one layer
(BT-6068). It measures a slice of the runtime: by default the `List` and
`Dictionary` primitives and the REPL `actors` op handler.

This is a research tool. `just ci` and the PR workflows do not run it, and it
changes no test. Findings and the recommendation are in
[`docs/internal/test-overlap-report.md`](../../docs/internal/test-overlap-report.md).

## Run it

```bash
just build
just test-overlap all
```

The report is written to `target/test-overlap/report.md`.
`just test-overlap <steps>` builds the stdlib and runs
`scripts/test-overlap/run.sh <steps>`.

Or one step at a time:

| Step | What it does | Time on a 4-core box |
|------|--------------|----------------------|
| `prepare` | Compiles the BUnit suite into `target/test-overlap/bunit-build` (kept with `BEAMTALK_CORE_SNAPSHOT_DIR`) and the EUnit test profile. Runs each suite once, uninstrumented. | about 16 min |
| `footprints` | Runs every BUnit test and every EUnit module once, recording what each executes in the slice. EUnit modules that touch the slice are run again one test at a time. | about 13 min |
| `layers` | Runs the bootstrap `.btscript` suite and the REPL-protocol suite with their existing `STDLIB_COVER` / `E2E_COVER` switches and extracts the slice lines. Suite level only. | about 8 min, plus the build of the `repl_protocol` test binary the first time |
| `mutate` | Breaks the slice one small change at a time and re-runs the tests that reach the change. | about 21 min for the default slice; 2 min without the REPL handler |
| `report` | Writes `report.md` from the files in the output directory. | seconds |

`report` can be re-run on its own; it only reads the output directory.

## Choosing the slice

```bash
OVERLAP_COVER_MODS=beamtalk_string,beamtalk_set \
OVERLAP_COUNT_MODS='bt@stdlib@string,bt@stdlib@set' \
scripts/test-overlap/run.sh footprints mutate report
```

* `OVERLAP_COVER_MODS`: Erlang modules. They are line-covered with `cover`
  and mutated from their abstract code. Only these modules are instrumented;
  the rest of the runtime runs at full speed.
* `OVERLAP_COUNT_MODS`: compiled class modules (`bt@stdlib@*`). They have no
  abstract code, so `cover` cannot instrument them. The driver uses
  `call_count` tracing instead, which records each method function a test
  calls. They are mutated from their Core Erlang, one mutant per method.
* `OVERLAP_OUT`: output directory, default `target/test-overlap`.

## What the output means

A test's **footprint** is the set of slice lines it executes plus the set of
slice methods it calls (the method functions of the compiled class modules). `footprints-*.jsonl` has one row per test.

A **candidate pair** is (a, b) in different layers where a's footprint is
inside b's. Containment alone shows that the two tests execute the same code.
It does not show that they check the same thing.

A **mutant** is the slice with one small change (an operator swapped, an
integer literal changed, `true`/`false` flipped, a clause body or a whole
method body replaced by `'$mutant'`). A test **kills** a mutant when it fails
on it. `mutants-*.jsonl` has one row per mutant per layer.

A pair is **confirmed** when every mutant that a kills, b also kills, and a
kills at least one. Only then does a add no detection over b on the slice.

## Files

| File | Purpose |
|------|---------|
| `run.sh` | Orchestration: builds the code paths `beamtalk test` and `rebar3 eunit` use and starts the driver |
| `overlap_driver.erl` | Runs inside the BEAM: per-test footprints and the mutation runs |
| `coverdata_lines.escript` | Slice lines from a suite's `.coverdata` file |
| `report.py` | Joins the JSON-lines files into the markdown report |

## Limits

* Per-test footprints exist for EUnit and BUnit only. The `.btscript` and
  REPL-protocol suites report at suite level, and Rust tests are not measured.
* Tests run serially in one node, in a fixed order. A test that depends on
  another test's leftovers can behave differently from the real run; the
  report lists tests that did not pass under the driver and leaves them out.
* A BUnit footprint includes the test's `setUp` and `tearDown`.
* A `_test_` generator is one unit.
* Sends the compiler inlines at the call site (`count:`, `detect:`, `++` and
  others on a list) never enter the class module, so they are missing from
  the method map.
* The `STDLIB_COVER` and `E2E_COVER` hooks do not instrument the
  `beamtalk_stdlib` app; the `layers` step reports its modules as
  "not instrumented" for those suites.
* The mutants cover the slice only. A test that is redundant on the slice can
  still be the only test of something outside it.
