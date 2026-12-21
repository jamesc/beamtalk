# Code and tests from MAL

These files come from [MAL (Make a Lisp)](https://github.com/kanaka/mal) by
Joel Martin and its contributors, at commit
[`2bbfaa5`](https://github.com/kanaka/mal/tree/2bbfaa54cca4908efc90b4173b1406e260788e8a)
(2025-10-22). They are **unmodified**.

| Here | Upstream | What it is |
|------|----------|------------|
| `tests/` | `impls/tests/` | The step tests (`step0_repl.mal` … `stepA_mal.mal`) and the files they load |
| `mal/` | `impls/mal/` | MAL's own implementation of MAL, which `stepA` runs |

They are licensed under the Mozilla Public License 2.0, the license of MAL
(see [`LICENSE`](LICENSE), copied from the MAL repository). They are **not**
covered by the Apache-2.0 license of the rest of this repository. The files
themselves carry no license notice; this one applies to all of them.

`test/mal_step_test.bt` runs every file in `tests/` against the step it is
for, and every step of `mal/` (running on `StepAMal`) against its tests.
`tests/` is laid out as upstream's `impls/tests` is, so a test that loads
`../tests/inc.mal` finds it.
