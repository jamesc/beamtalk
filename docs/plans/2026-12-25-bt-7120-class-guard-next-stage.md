# Class guard: what the next stage needs (draft)

A draft for a decision after 0.10.0 (BT-7120, BT-7125). Nothing described here is in the code, and it is not an ADR.

**Where we are.** Compiled code checks facts about other classes at each send. Each check is a `persistent_term` read of 8 to 45 ns. The first stage puts a call to `beamtalk_class_guard:changed/0` (less than half of that) before one of the three kinds of read, the one for a class that moved to another module. It answers `false` until the first class of the node moves, and is then replaced once by a version that answers `true`. No module has to say what it assumed, because "no class moved" is one fact for the whole node.

**What is different now.** The two other reads compare with something that only the caller knows: the superclasses it was compiled against, or the function it expects behind a class-side send. Without the read, a caller compiled against another version of a class would run wrong code from the start, with no change on the node to notice. So a module must say what it assumed.

## What a module records

Its `-on_load` gives a list to the runtime after its classes are registered and before its code is current:

| Step | Fact | Replaces the read of |
|---|---|---|
| 1 | `{chain, Class, Chain}`: the superclasses of a class that a `match:` arm names | `{beamtalk_superclass_chain, Class}` |
| 2 | `{class_side, Class, Selector, Module, Fun}`: the function that a class-side send runs in the caller | `'<Class> class static calls'` |
| 3 | `{getter, Class, Selector, Field}`: the method only answers that field | the class test and the call of `dispatch/3` |

Code without a class registration (REPL input, scripts) records nothing and keeps today's reads. So do `new`, constant answers and signals behind a class-side key.

## What invalidates a fact

The runtime keeps the facts in a table. The class registrar compares them, because it alone writes classes: a module's facts are then recorded either before a change, which finds them, or after it, and are compared with its result. A fact that doesn't hold swaps the guard; there is no way back to the first version on that node.

| Event | Noticed at |
|---|---|
| A caller compiled against other classes loads | recording |
| A class loads with another superclass, or one above it does | before the chain is written or cleared |
| A reload adds, removes or overrides a class method, also in a subclass | where the class-side keys are erased today, for the class and all below it |
| A class method is installed at run time over a compiled one | the same place |
| A class moves, is renamed or removed | already swaps in the first stage |
| A method stops being a plain getter, or is overridden (step 3) | the write of the class's method records |
| The class isn't loaded yet | nothing is wrong yet; compared when it loads |

A reload that changes only method bodies breaks no fact of steps 1 and 2. Facts stay when a caller is loaded again, since old code can still run; at worst the guard swaps early. If the registrar can't answer, the guard swaps.

## Expected gain

Lox, ns per call. Steps 1 and 2 were built once on the first stage and timed (3 layouts), but not tested further; step 3 is from generated code patched by hand.

| | Bytecode VM | Tree-walker |
|---|--:|--:|
| First stage | 869 | 1227 |
| Steps 1 and 2 | 749 (-14 %) | 982 (-20 %) |
| Step 3, patched, relative to steps 1 and 2 | -9 % | -26 % |

Taken out one at a time, the chain read is 0 % of the VM and 12 % of the tree-walker, the class-side read 17 % and 9 %. In a workspace the gain ends at the first change that breaks a fact, so in practice early: such a node runs at today's speed. The gain is for programs and releases.

## What it costs, and what is open

- `module_abi`: one step. If it is decided together with the first stage, 8 covers both.
- A class-side send to a class whose module is missing would raise `undef` instead of `class_not_found`. That must be translated, or the site must keep its read.
- A release upgrade in a running node (ADR 0125 defers it) must not put the first version of the guard back. The guard's module refuses to load on such a node; what that does to an upgrade isn't tested.
- Proofs still to be made: the class registry and class-side model tests, random class sessions with short histories, a change racing with running callers, two connected nodes, and a node restart.
