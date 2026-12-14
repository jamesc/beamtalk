# stdlib bad-argument probe (BT-6065)

Calls every stdlib method that has a typed parameter with a wrong-typed value and records what the user sees. **The probe itself is not run in CI** (it needs an installed build); the ratchet below, generated from its signature data, is.

```bash
# needs python3, a `beamtalk` on PATH (or --beamtalk), and escript for the benchmark
python3 scripts/probes/stdlib_bad_args/probe.py --out /tmp/results.json   # ~1 min
python3 scripts/probes/stdlib_bad_args/report.py /tmp/results.json docs/development/stdlib-argument-checks-probe.md
escript scripts/probes/stdlib_bad_args/bench_guard.escript               # guard cost, ~1 min
```

* `signatures.py` parses `stdlib/src/*.bt` (the compiler erases types and has no metadata dump).
* `probe.py` generates a Beamtalk project, drops any case that does not compile, runs the rest with `beamtalk run`, and records kind, message, hint and `Exception>>reason` per call. Calls go through untyped variables so the static checker does not reject them.
* `report.py` rewrites only the part of the doc between its `GENERATED` markers.
* Skips (processes, I/O, workspace and VM state, no safe fixture) are tables in `probe.py` (`SKIP_CLASS`, `SKIP_SELECTOR`, `FIXTURES_INSTANCE`, `SAFE_CLASS_SIDE`) and are listed in the doc.
* Use `--limit N` or `--only-class List` for a quick run; `--workdir DIR` keeps the generated project.

## Ratchets (BT-6209, ADR 0160 decisions 6 and 10)

`ratchet.py` turns the probe's cases into two generated BUnit files that `just test-bunit` runs in CI:

* `stdlib/test/stdlib_arg_ratchet_wrong_value_test.bt`: every row that raises `type_error` today keeps doing so, and a row already in the decision 4 wording keeps it.
* `stdlib/test/stdlib_arg_ratchet_valid_value_test.bt`: a `Binary` for `String`, an `Array`/`Interval`/`Set` for `List`, a user numeric type with the ADR 0116 hooks for `Number`, a tagged map for `Dictionary` keep returning what they return today. A user object implementing `value` for `Block` is the one expected-to-change case: pinned to today's outcome until its class is on `argument_guard_classes.txt`, then pinned to `type_error`.

The committed case list is `ratchet-baseline.json`. It cannot go stale: `just lint-arg-ratchet` (CI) fails when it differs from the cases `signatures.py` derives from `stdlib/src`, or when the two test files differ from what `ratchet.py generate` writes.

```bash
just lint-arg-ratchet       # the CI check (python only)
just arg-ratchet-capture    # after `just build`: re-run every case, rewrite the baseline and the tests
just gen-arg-ratchet        # rewrite the tests from the baseline (after a class joins the allowlist)
```

`capture` refuses to write a baseline in which a `type_error` row moved away from `type_error`, or a valid value stopped being accepted (except the `Block` case), so the ratchet only tightens. A class PR runs `just arg-ratchet-capture` and commits the result.

`coverage.py` holds the coverage split (callee-reachable vs call-site lowered, ADR 0160 decision 2a) and the exemption rule that `report.py` renders as columns.
