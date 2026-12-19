# ADR 0163 phase 0 throwaway (BT-6449) — DO NOT MERGE

The throwaway property engine and harness behind
`docs/ADR/0163-property-tests-evidence.md`. This branch exists for reference
only and is never merged.

- `hpack/` — files dropped into a local clone of `jamesc/beamtalk-hpack` at
  `be33f8b`: the engine (`native/bt_prop.erl`), the generators
  (`src/p0gen.bt`) and the properties (`test/p0test.bt`).
- `bugs/` — the three planted bugs as patches against hpack `be33f8b`.
- `run-phase0.sh`, `bugsweep.sh`, `replay-phase0.sh` — the runs, in the order
  they were made. They expect the hpack clone at `./hpack` beside them.
- `*.escript` — summarisers for the `results/*.terms` reports.
- `results/results.tar.gz` — every report and log from the runs.

Environment knobs read by the engine: `BT_PROP_OUT` (report file),
`BT_PROP_SPANS=1`, `BT_PROP_BASE=N`, `BT_PROP_BUDGET=N`,
`BT_PROP_REPLAY=c1,c2,...`.
