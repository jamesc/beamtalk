# Boot benchmark

Cold boot of the Beamtalk runtime, one fresh node per run (ADR 0167, stage 2 gate).

```bash
just bench-boot            # 9 runs
just bench-boot 5          # 5 runs
BOOT_BENCH_LOAD=examples/conduit/_build/dev/ebin:examples/conduit/_build/deps/catalina/ebin just bench-boot
```

Each run prints `start_ms` (wall time of `application:ensure_all_started(beamtalk_runtime)`, which registers every stdlib class), `classes`, `processes`, `init_sum_ms` (time inside the per-class `beamtalk_object_class:init/1`, `-1` once that process is gone), `load_ms` and `loaded_modules` (loading the `bt@*.beam` modules in `BOOT_BENCH_LOAD`, each running its `on_load` registration). The last line gives the medians.

`BEAMTALK` selects the build, as for `bench-vs-elixir`.

## Baseline

Main at `ad7388a88`, `dist/` build, OTP 28, Apple Silicon, 5 runs each:

| Measure | Median |
|---|--:|
| `start_ms` (136 stdlib classes, 217 processes) | 190 ms |
| `init_sum_ms` (136 class-process inits) | 24 ms |
| `load_ms`, Conduit and its five dependencies (132 class modules) | 279 ms |

The class-process inits are about 13% of boot: most of the start time is elsewhere (module loading and `on_load`), profiled under BT-6701.
