# stdlib bad-argument probe (BT-6065)

Calls every stdlib method that has a typed parameter with a wrong-typed value and records what the user sees. **Not run in CI.**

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
