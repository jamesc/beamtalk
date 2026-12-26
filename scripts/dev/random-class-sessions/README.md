# Random class sessions (BT-7156)

Generates sessions at the prompt that change classes in the ways a user can, and compares what the classes answer, and what the files say, with a small model. Two kinds:

| Kind | A session |
|---|---|
| `edits.py` | saves, removes and renames methods; defines, renames, removes and creates classes; loads files again, after an edit in an editor too, and one from outside the project; flushes; undoes |
| `sends.py` | loads, patches, renames and removes four classes, or redefines them with `ClassBuilder`, while two compiled callers and a dynamic look-up send to old and new instances |

```bash
just build        # after every commit: the client and the workspace must be from one
python3 scripts/dev/random-class-sessions/run.py --bt target/debug/beamtalk             # today's 50 sessions of each kind
python3 scripts/dev/random-class-sessions/run.py --bt target/debug/beamtalk --kinds edits --seed 54 --count 1
```

The seed is today's date by default, so every day runs other sessions. 100 sessions take about 8 minutes with `--jobs 3` on 4 cores. No CI job runs this: use it for a change to loading, flushing, undo or renames, and before a release.

## What is compared

`edits.py`, after each step: the superclass of every class, and what its four selectors and its field answer on both sides (own value, `self`, `super`, another class). Then:

* A confirmed flush leaves nothing pending, and each file says what the model says: the class, its superclass and field, each method with its comment and side. So does a plain flush when no rename or removal is pending.
* The file outside the project never changes.
* The undo of the last edit gives back what was there before. The undo of all gives what the files say; if it leaves something, that is flushed and then compared.

`sends.py`, after each step: untyped sends, sends typed per class, the class side, `super`, `self`, typed fields without a default, and for actors the order of `initialize`, and what `terminate:` and `onLinkedExit:reason:` do when an actor starts, loses a linked process and stops. By the seed the classes are values, actors or servers, and are typed at the prompt or in a project with a dependency.

The model tests of ADR 0162 check the class registry through its API. This tool drives the real compiler, prompt and files instead, and shares no code with them.

## Checking the checker

Against commit b41a34a7f, the last one without the fix, `run.py --kinds edits --seed 1 --count 60` finds BT-7146: a class follows a new class that took the old name of its superclass (seeds 49 and 54). In the same run seeds 25 and 28 find a wrong conflict of a flush, which the same commit fixed.

## Reading a difference

`FOUND` says what differs, and the last changes. The folder of the session holds `log.txt` (each change and its answer), `in.txt` (the input, to pipe into `beamtalk repl`) and for `edits` in `start/` the files as they were. Reduce it by hand: the model can be wrong too, and what a refusal or an undo does is described in the comments of `ChangeLog`.

`known.txt` lists the differences that are known, each with a reason. `run.py` counts them at the end of the output.

## Not covered

More than one class in a file, protocols, extensions, `tryCompile:source:`, class variables, edits from two sessions at once, sends during a change, and more than one node.

A class that `sends.py` loads while its superclass is missing is compiled as an actor. It is compiled again when a superclass with a source is loaded, not when `ClassBuilder` makes it or another class takes its name; what it answers until then is not compared.
