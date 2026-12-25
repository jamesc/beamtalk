# Where the time goes in Lox (BT-7120)

A working harness, not a gate. It takes the `.core` files that `beamtalk build --optimize` writes,
removes one mechanism at a time (`patch.py NAME switch,switch`), compiles them with the options of the
build, and times `fib` in both Lox interpreters next to `lox/comparison/lox_fib.erl` (`run.py base NAME…`).

`run.py` runs one process at a time, over several code layouts. Each repetition is kept only if a
calibration loop right before and after it was undisturbed; the figure is the median.

Expected next to the scripts' parent folder: a copy of beamtalk-examples' `lox` with `lox_bench.bt`
in `src/`, built with `--optimize`; `out/` with the compiled `.erl` files and `lox_fib`; `pads/` with
the padding modules of `benchmarks/layouts.sh`. `PKG=mal` or `PKG=benchmarks-game` times those
programs instead (`prog_h.erl`). `results/` holds the runs of 2026-12-24.
