# Random class sessions

Random REPL sessions that change classes in every way a user can, and compare what each send
answers with a small model. They found BT-7131, BT-7136, BT-7137 and BT-7141 before 0.10.0. Not part
of CI or the nightly.

## What a session does

`session.py SEED STEPS` works on four classes, `GzA` to `GzD`, below `GzRoot` (even seeds: `Value`
classes, odd seeds: actors). Each step does one of these:

- load a class again, with a random superclass, methods and layout
- change or remove a method; rename or remove a class
- redefine a class with `ClassBuilder`
- load one of the two compiled callers again, or make a new instance

After each step, both callers and a dynamic look-up send to old and new instances: untyped, typed per
class, class side, `super` and `self`.

## Running

    just build                       # again after every commit: CLI and node must be the same version
    mkdir -p /some/scratch/folder && cd /some/scratch/folder
    export INITBAD=1 ONELINE=1
    python3 REPO/scripts/dev/random-class-sessions/run.py 8001 8050
    PROJ=1 python3 REPO/scripts/dev/random-class-sessions/run.py 8051 8100

Don't build or commit while sessions run. 100 sessions of 25 steps take about 10 minutes. Each session
deletes and writes `t<SEED>` in the current folder, so use a folder of its own.

| Variable | Effect |
|---|---|
| `PROJ=1` | The session runs in a project with a dependency, with files in and outside `src/` |
| `INITBAD=1` | A wrong order of `initialize` counts (always set it) |
| `ONELINE=1` | Classes typed on one line, and files with several methods on a line |
| `BT` | Path of the `beamtalk` binary; default: this checkout's debug build |

`memwatch.sh`, started beside a round in the same folder, kills the node of a session above 1.5 GB and
notes it in `growth.log`: growth is a finding by itself.

## Reading a result

`BAD 0` is clean. Otherwise a session prints the prompt line, `(site, got, want)` and the change before
it. `show.py t<SEED> LINE` lists all changes up to that line with their answers; `t<SEED>/in.txt` can be
piped into `beamtalk repl` again. An answer that starts with `!` is the kind of the error raised.
Shrink the history by hand before blaming the runtime: the model can be wrong too.

Known, and not a bug of the runtime:

- A class loaded while its superclass is missing is compiled as an actor until it is loaded again
  (BT-7127). The model stops expecting this when the class is edited in between.
- After `SC renameTo: #SB` and a new class `SC`, an edit of a subclass whose text still says `SC` moves it
  to the new class.

## Not covered

`Workspace flush` and undo, sends during a change, typed fields without a default, `terminate:`,
`onLinkedExit:reason:`, and more than one node.
