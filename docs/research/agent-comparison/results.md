# The trial round: what it showed

Part of the [design of the comparison](README.md). **Date:** 2026-12-29. Tasks A, B and C, four arms, three runs each: 36 runs with one model.

## In short

- **All 24 runs of A and B solved their task.** The agents of C report success, but its check is still running: **C is pending.**
- **So the round can't say who solves more.** The three tasks are too easy for this model. Only effort differs.
- **Beamtalk cost 1.6 to 3.6 times as much as Elixir** with files only, in every task. Between half and three quarters of the extra cost is reading documentation.
- **In Beamtalk, the live system saved nothing** where it should help, on the running depot (B and C): $0.70 a run with it, $0.68 without. In Elixir it was $0.39 both ways.
- **Mistakes of language or library:** 12 of 18 Beamtalk runs had at least one failed build, test or first try. No Elixir run had one.
- **Cost:** $17.18 in all, not the $50 I had estimated.

These are three runs per arm on three small tasks. They are hints, and don't count for the result of the full round.

## The table

Mean of three runs. Cost is at list price.

| Task | Arm | Solved | Cost | (each run) | Minutes | Steps | Live calls |
|---|---|---|---|---|---|---|---|
| **A** new program | Beamtalk, files | 3 of 3 | **$0.58** | 0.60, 0.67, 0.49 | 1.3 | 10 | |
| | Beamtalk, live | 3 of 3 | **$0.51** | 0.33, 0.57, 0.62 | 1.0 | 10 | 4, 3, 5 |
| | Elixir, files | 3 of 3 | **$0.16** | 0.15, 0.15, 0.18 | 0.6 | 4 | |
| | Elixir, live | 3 of 3 | **$0.17** | 0.15, 0.19, 0.18 | 0.7 | 6 | 0, 1, 0 |
| **B** fault and damaged data | Beamtalk, files | 3 of 3 | **$0.72** | 0.70, 0.67, 0.78 | 2.2 | 12 | |
| | Beamtalk, live | 3 of 3 | **$0.69** | 0.88, 0.63, 0.55 | 1.9 | 19 | 8, 8, 7 |
| | Elixir, files | 3 of 3 | **$0.37** | 0.35, 0.40, 0.36 | 1.6 | 8 | |
| | Elixir, live | 3 of 3 | **$0.38** | 0.35, 0.41, 0.37 | 1.5 | 10 | 2, 3, 3 |
| **C** new shape of the state | Beamtalk, files | pending | **$0.65** | 0.64, 0.61, 0.69 | 2.1 | 12 | |
| | Beamtalk, live | pending | **$0.70** | 0.71, 0.70, 0.68 | 2.8 | 20 | 7, 9, 8 |
| | Elixir, files | pending | **$0.41** | 0.37, 0.44, 0.41 | 1.8 | 8 | |
| | Elixir, live | pending | **$0.40** | 0.43, 0.39, 0.37 | 1.5 | 11 | 2, 4, 2 |

## What a round with tasks that are too easy can show

**It can show** that the set-up works, what a run costs, which arm needs more effort on small tasks, and where agents stumble.

**It can't show** whether agents get *further* with the live system or in one of the languages. When everything is solved (for C this is still to be confirmed), a better tool has nothing to improve. It also says nothing about large programs: the depot has under 200 lines, and nearly every agent read all of it with its first command. That is exactly where a live system has least to offer. "The live system saved nothing" holds for such a depot, and not beyond it.

## Where Beamtalk's extra cost goes

Files only, mean per run, in tokens. The number for documentation is estimated from the length of the answers. An answer that mixes documentation and other things counts in full, so it is an upper limit.

| | A Beamtalk | A Elixir | B Beamtalk | B Elixir | C Beamtalk | C Elixir |
|---|---|---|---|---|---|---|
| Context at the start | 14,300 | 9,800 | 14,600 | 10,100 | 14,600 | 10,200 |
| Documentation read | about 27,000 | 0 | about 21,000 | about 500 | about 24,000 | about 200 |
| Written by the agent | 7,500 | 4,000 | 13,000 | 9,100 | 10,700 | 10,600 |

- **The work itself costs about the same in C.** In A and B, Beamtalk agents write more, partly to repair mistakes.
- **Elixir agents hardly opened their documentation.** They know the language.
- **With the live tool,** a Beamtalk run starts with 31,500 to 31,800 tokens instead of 14,300 to 14,600: the descriptions of the 43 tools cost about 17,000. Tidewave's cost about 2,000. In B the agents then read about a third less, so the two cancel out.

### What they looked for

Number of the six Beamtalk runs of each task that searched the guide or the library for it. "Used" is said only where the finished code shows it and the depot didn't already contain it.

| Looked for | A | B | C | Used afterwards |
|---|---|---|---|---|
| How a program is started, what `main:` gets | 6 | 0 | 0 | A: all |
| Reading a file, `lines` | 6 | 0 | 0 | A: all |
| Printing, `Console` | 6 | 0 | 0 | A: all |
| Splitting a line: `words`, `split:` | 5 | 0 | 0 | A: `words` in all |
| `asInteger`, and what it does with bad text | 5 | 5 | 4 | A: 5 |
| Changing the shape of a state: `shapeVersion:`, `migrateFromVN:` | 0 | 5 | 6 | C: all; B didn't need it |
| **What happens to an actor and its state after an error** | 0 | 6 | 2 | hard to say; many didn't find a clear answer and searched two or three times |
| Messages to itself later: `self after:` | 0 | 5 | 3 | read to understand the depot |
| Names for actors: `spawnAs:`, `named:` | 0 | 5 | 2 | in tests |
| `setUp`, `tearDown` | 0 | 4 | 3 | in tests |
| `Dictionary` and its methods | 0 | 2 | 5 | C |
| `min:`, `max:` | 4 | 1 | 3 | |
| Log level | 0 | 3 | 5 | |

**For a first page (BT-7393) that suggests:** a small program that reads a file, splits lines, turns text into numbers and prints; what an error does to an actor's state; `after:`; a test with actors; and a link to the section on shapes. The language guide is one file of 790 KB. Agents search it with `grep` and read pieces by line number, and one search often brings 10 to 30 KB. The section on shapes (about 300 lines) was read nearly whole by 9 runs.

## What the live tool was used for

| | Calls in 9 runs | For what |
|---|---|---|
| **Beamtalk** | 59 | looking at actors and their state (`list_actors`, `inspect`, `supervision_tree`): about half; `evaluate`: about a fifth; documentation and examples: only in A; `list_changes`: always "No changes" |
| **Elixir** | 17 | `project_eval`: state before and after, in one call |

- **It came on top more than it replaced something.** The state seen with `inspect` was mostly known already from `./ops`. All agents still built, tested and deployed with commands.
- **It did replace something in B:** some agents corrected the damaged amounts through the live tool, where the others added a command to `Ops` and deployed it.
- **Beamtalk needs more calls than Elixir** for the same look: list the actors, inspect one, inspect the other. In Elixir one `project_eval` gets both.
- **One answer of `search_examples` was 32 KB,** in two runs, and mostly tests that didn't matter.

## Mistakes in Beamtalk that Elixir's agents didn't make

| Mistake | Runs | What told them | Tries until right |
|---|---|---|---|
| `main:` gets a list, not a text | 3 of 6 in A | Only at run time: `Type error in 'readAll:' on File`. It doesn't say that a list came. The compiler said nothing. | 1 |
| `\s` in a text (for a pattern) needs two backslashes | 2 | compiler, with the solution | 1 |
| A `when:` guard can't send a message | 2 | compiler, with a good explanation | 1 |
| `7 // 2` for whole-number division: `//` starts a comment | 2, in `evaluate` | `Expected ',', '\|', or ')' in list literal, found the end of the code`. Nothing about the comment. | 1 |
| Declared result type doesn't fit | 2 | compiler | 1 |
| Type on a variable in a destructuring | 1 | compiler: "not yet supported"; the guide describes such types | 1 |
| `migrateFromV1: old :: Dictionary` as **our own guides show it** | 3 of 6 in C | `lint` complains about it, with the solution | 1 |
| Test class declared `typed`, but its methods without result types | 3 of 6 in C | `lint` | 1 |
| `should:raise:` with a class instead of a symbol | 1 | compiler and test | 1 |
| A test starts actors with names that are taken | 1 | test: `name_registered` | 1 |
| `Time sleep:`, which doesn't exist | 1 | compiler; no hint what to use | 1 |

Nearly every mistake was right at the next try, so the messages are mostly good. Three things are ours to correct: the message for `main:`, the hint for `//`, and the example in the guides that `lint` rejects.

## Were the runs valid?

- Every live tool was connected and answered before the agent began. All runs used the same model. No run reached a limit.
- I read the transcripts in outline and searched all commands and live calls for broken rules. There were two hits, both harmless: an agent stopped a scratch copy, and another a hanging command, that it had started itself.
- **Seven runs were started twice.** A fault of the program ended them before their agent began. They cost nothing.

**Three faults of mine during the round:**

1. **`./ops log` in Beamtalk** showed the end of the newest system's log. The first run (B, Beamtalk, live) saw its log at first and an empty one later. It was the dearest of its arm. I corrected this before the other runs.
2. **The running system was not sealed off in the first 16 runs.** Code run inside it could have read our solutions and the container's environment. The review of the pull request found this. No command or live call in these runs did so. The other 20 ran in a closed set-up.
3. **`git` failed at first in 19 of those 20 runs,** in both languages alike, because my filter for secrets removed a harmless setting. The agents went around it with one to three commands. It is corrected.

The last review of the pull request found more gaps in the closed set-up: a way out through `/proc`, files that an agent could have changed, and a script that several runs shared. No run used them, by a search of all transcripts, and they are closed for later runs.

So the 36 runs were not made under exactly the same conditions. The arms were hit alike by 2 and 3, and the costs of the first and the later runs don't differ visibly. For a trial round that is enough; for a result it would not be.

## What it means for the full round

**Cost.** A run cost $0.48 on average. 480 runs as easy as these would cost about $230. Harder tasks cost more. My guess is $1.10 to $1.60 for a running task and $1.50 to $3 for the large program, so **about $500 to $800**, plus about $145 for the blind review, which I haven't tried. The first estimate was $1,000.

**Fewer runs may do for effort.** Runs of one task and arm varied by 2 to 30%, mostly under 15%; I had assumed 50%. For "solved" the round gives no number.

**A, B and C shouldn't count for "solved".** They can stay as a small group for effort.

## How D to L could be made harder

Nothing of this is written or run before the owner says yes.

1. **Too large to read at once.** A running system of 2,000 to 4,000 lines and 20 or more kinds of actors, instead of 160 lines and two. This is the most important one.
2. **Only the symptom.** B's task names the command to correct and the log shows the cause. Instead: "since Tuesday some customers wait for ever".
3. **The cause isn't in the log.** It lies in the state of one actor among many, or in the order of two messages.
4. **Two faults, one behind the other.** The second shows only when the first is corrected.
5. **The system is busy.** Orders keep coming in while the agent works, and none may be lost or wait longer than a second.
6. **The check tries what the task implies but doesn't say,** such as the same fault on a second way in. The task's text must still make it fair.

**How to find the right difficulty:** write a task, run it three times in each arm, and look at all twelve runs together. Keep it if 4 to 10 of the 12 solve it, otherwise change it. **I advise against choosing by single arms.** If we kept the tasks in which a certain arm fails, we would choose the result with the tasks. These runs don't count later. For nine tasks one pass is 108 runs, about $130 to $200.

A smaller model would also show differences sooner, but the owner has chosen the one that works here.
