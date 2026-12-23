# Constructors and spawn

Measurements and a prototype for [ADR 0170](../../docs/ADR/0170-constructors-by-ordinary-look-up.md) (BT-7018). Nothing here is product code: the prototype is today's generated Core Erlang, rewritten, plus a few runtime functions in `harness/ctor_proto.erl`.

| Script | What it answers | Time |
|---|---|---|
| `run.sh --layouts 5 7 \| harness/summary.py` | Time and reductions of `Foo new`, `Foo new: #{…}` and `spawn`, literal class and class in a variable, today and as proposed | ~45 s |
| `run.sh --layouts 4 20 "spawn + stop, literal" \| harness/summary.py` | The literal spawn rows alone, with more rounds | ~30 s |
| `compat.sh` (after `run.sh`) | Which mixes of modules from before and after the change work in one running node, and what `my_class:new()` costs from Erlang | ~10 s |
| `size.sh` (after `just build`) | Compiled size and BEAM compile time of the standard library with thin constructor functions, and size with none | ~70 s |

- `BEAMTALK` selects the compiler, as in `benchmarks/dispatch-overhead`. Without it, `beamtalk` on `PATH` is used.
- Rows marked "noise" run today's code a second time. A difference smaller than theirs means nothing.
- `rewrite.py` fails when a substitution no longer applies, so a compiler change cannot make it measure today's code twice.
- The prototype's literal `new:` is guarded by today's key for `new`; the ADR gives it a key of its own.
- The spawn times differ by several percent between runs of the same code. Use their reductions.
