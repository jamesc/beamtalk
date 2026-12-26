# ADR 0160 hot-path benchmark (`just arg-check-bench`)

[ADR 0160](../ADR/0160-generated-argument-type-checks-at-stdlib-method-entry.md) holds every
argument-check PR to a per-PR measurement: **a row more than 2 % slower is a finding**. This is
the command that measures the rows, so every PR measures the same ones. **Argument-check PRs
run it and paste its table into the PR body.** It is not run in CI (timings on shared runners
are too noisy to gate on) and needs a built stdlib.

```bash
just arg-check-bench --save /tmp/base.tsv      # on main's codegen (checkout main, build-stdlib)
# switch to the branch; the recipe runs `just build-stdlib` itself
just arg-check-bench --baseline /tmp/base.tsv  # before / after / delta table, rows over 2 % marked (!)
just arg-check-bench --rows 'Set,Result'       # only rows whose name contains one of these
```

With neither option it prints `ns/call` and a `median` and `noise` column. The script is
`scripts/arg-check-bench.escript`.

## Rows

| Class | Methods |
|---|---|
| `List` | `at:`, `take:`, `++`, `collect:`, `do:`, `inject:into:`, `withAll:`, `detect:ifNone:` (no match) |
| `Array` | `at:`, `detect:ifNone:` (no match, the `Collection` body) |
| `Interval` | `collect:` |
| `Set` | `union:` |
| `Dictionary` | `at:`, `at:put:`, `at:ifAbsent:`, `merge:`, `collect:` |
| `Boolean` | `true and:`, `false or:`, `true xor:` |
| `Result` | `valueOrDo:` (error), `map:` |

These are the rows of [#6522](https://github.com/jamesc/beamtalk/pull/6522) (ADR 0160 phase 5b)
and [#6528](https://github.com/jamesc/beamtalk/pull/6528), including the six #6528 could not
build receivers for (`Array at:`, `Set union:`, `Interval collect:`, `Result valueOrDo:`/`map:`,
`detect:ifNone:`, `Dictionary collect:`). `Integer +` is call-site lowered and is not a guard
benchmark. A PR that adds a guarded method to a hot class adds its row to `rows/0` in the script.

## Method

- Each row calls the generated function directly (`bt@stdlib@list:'__method_at:'/2`), the code
  `dispatch/3` reaches, from an exported loop.
- The receiver and every argument are read out of a tuple at a run-time index, and blocks are
  variables, so the BEAM type pass cannot prove an argument's type and delete the guard (the
  ADR's "Caveat found in review").
- A sample is a batch of calls (calibrated to about 40 ms) timed with the monotonic clock in a
  fresh high-priority process. 5 warm-up samples are dropped; 61 are kept. Samples are taken
  round-robin over the rows, and the VM is pinned to one CPU when `taskset` exists.
- The figure is the **fastest** sample. Noise on a shared machine only adds time, so the minimum
  is far more repeatable than the median here (best-of is also what #6522 and #6528 used). The
  `median` and `noise` (`median / best - 1`) columns show how quiet the machine was; a run with
  noise above about 10 % on a row deserves a rerun.
- `ns/call` includes the loop and the opaque-argument read (about 4 ns, printed under the
  table), identical before and after, so only a delta between two runs means anything.
- The stdlib is the optimised build that `just build-stdlib` produces.

## Repeatability

Two back-to-back runs on the same commit (4-core shared sandbox, BT-6277): 18 of the 22 rows
agree within 2 %; the other four differ by `List take:` +4.6 %, `List collect:` +2.8 %,
`false or:` +2.5 % and `Result map:` -3.1 %. So the noise floor is a little above the
2 % threshold: treat a flagged row as "rerun before calling it". A real regression repeats; noise
does not. Run the before and after measurements back to back on a quiet machine.
