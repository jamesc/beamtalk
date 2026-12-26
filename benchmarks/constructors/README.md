# Constructors and spawn

Measurements for [ADR 0170](../../docs/ADR/0170-constructors-by-ordinary-look-up.md) (BT-7018). Nothing here is product code. Part (a) of the ADR, the constructors, is measured with a prototype in the real compiler and runtime: branch `claude/bt-7018-step0-prototype`. Part (b), the thin spawn functions, is today's generated Core Erlang, rewritten, plus a few runtime functions in `harness/ctor_proto.erl`.

| Script | What it answers | Time |
|---|---|---|
| `run.sh --layouts 5 7 \| harness/summary.py` | Time and reductions of `new`, `new:` and `spawn`, literal class and class in a variable | ~45 s |
| `run.sh --layouts 3 7 new \| harness/summary.py` | The constructor rows alone; for the ADR, taking turns between main and the prototype, four times | ~30 s |
| `compat.sh` (after `run.sh`) | Which mixes of an actor with and without thin spawn functions work in one running node | ~10 s |
| `AFTER=…/beamtalk compat.sh` (after `run.sh` with the older toolchain) | The same for classes and callers compiled by two toolchains, on the runtime of each. The two need the same `module_abi`; the older one stands for the previous release | ~20 s |
| `size.sh` (after `just build`) | Compiled size and BEAM compile time of the standard library with thin spawn functions, and with no constructor function but `new/0` | ~70 s |

- `BEAMTALK` selects the toolchain, as in `benchmarks/dispatch-overhead`. Without it, `beamtalk` on `PATH` is used. To compare two, build both checkouts and run the script once with each.
- Rows marked "noise" run the same code a second time. A difference smaller than theirs means nothing. On a shared host a run can be twice as slow as the next, so let the toolchains take turns.
- `rewrite.py` fails when a substitution no longer applies, so a compiler change cannot make it measure today's code twice.
- The spawn times differ by several percent between runs of the same code. Use their reductions.
