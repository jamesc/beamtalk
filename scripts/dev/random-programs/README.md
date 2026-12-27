# Random programs (BT-7135)

Generates programs that end and touch nothing outside themselves, runs each several ways and compares the results, or the kind of the error.

| Name | How it runs |
|---|---|
| `Vd` `Vo` | a method of a `Value` class: default build, `--optimize` |
| `Cd` `Co` | a class method |
| `Ad` `Ao` | an actor's method |
| `Fd` `Fo` | an actor's method whose locals are fields (`--kinds F` alone also writes fields from kept blocks) |
| `Td` `To` | a `TestCase`'s method whose locals are fields |
| `P` | one prompt input for each program |
| `S` | one prompt input for each statement |

`lang.py` holds a reference interpreter, so a bug that every way shares shows up too. Where it does not model something it says so, and the ways are compared only with each other.

```bash
CARGO_PROFILE_DEV_DEBUG_ASSERTIONS=false just build           # after every commit: the prompt needs the client and the workspace from one
python3 scripts/dev/random-programs/run.py --bt "$PWD"/target/debug/beamtalk --count 500 --seed 0
python3 scripts/dev/random-programs/run.py --no-prompt ...   # faster, and enough for codegen
python3 scripts/dev/random-programs/reduce.py SEED           # slow; the last line on stderr is the best so far
```

With debug assertions on, a failed check of the ThreadedIr verifier ends the compiler, and shows up as `verify found` or `Compiler port exited unexpectedly` even where a release gives the right answer.

The seed of a program is its number for one version of `gen.py`, so `--seed 558 --count 1` runs program 558 again. Programs 100–199, 300–399 and so on declare the types of their parameters.

## Checking the checker

Against the 0.9.0 release, `run.py --no-prompt` finds both of these known bugs. The program numbers hold for this version of `gen.py`; a change of the generator changes the programs.

* BT-7052: `--optimize` answers differently from the default build (program 242: `--seed 242 --count 1`).
* BT-7062: a conditional loses the write of its literal arm when the other arm is a block variable (program 6554: `--seed 6554 --count 1`).

## Reading the output

Each `DIFF` gives the program, the expected answer and the ways that answered something else. A wrong answer is a bug in the compiler, the runtime or `lang.py`: reduce it and run the few lines by hand. A `rejected` line with an internal text (`code generation error`, `verify found`) is a compiler bug that the user at least sees; `known.txt` lists those with an issue, one `issue<TAB>pattern` a line, and the summary counts them under `known` instead of showing them. A pattern matches only the text of a rejection: a wrong result always shows. `MISSING` means that results never came, because a program hung, ended the run or did not build: look in the directory it names. The summary counts the documented restrictions that programs hit.

400 programs, prompt included, take about a minute with `--jobs 3` on 4 cores.
