# Do agents really work well in Beamtalk? Design of a comparison

**Issue:** BT-7392. **Date:** 2026-12-29. **Status:** design. The trial round has been run; the full round has not.
**[What the trial round showed](results.md).** The tasks are in the [appendix](tasks.md), and three of them can be run from [`tasks/`](tasks).

## In short

- **Two questions.** (1) Does an agent get further with the live system than with files? (2) How does Beamtalk do beside Elixir, which models know well?
- **Four arms:** Beamtalk and Elixir, each with files only and with its live tool. Twelve tasks, eight of them on a system that runs and has state.
- **Three tasks are finished** in both languages, with checks. In the trial round agents solved all 36 runs, so the tasks are too easy.
- **Cost:** the trial round of 36 runs cost $17.18. A full round of 480 runs with harder tasks is about $500 to $800, plus about $145 for the blind review.
- **The trial round proves nothing about Beamtalk.** It showed that the set-up works, that the tasks must be harder, and what a run costs.
- **I expect Beamtalk to lose to Elixir with files only,** and I wouldn't be surprised if the live system gains little. What we do then is written [below](#what-we-do-with-the-result).
- **A reviewer who hadn't seen my reasoning** found serious faults in the first version. [They are corrected](#what-the-review-changed).

## The arms

| | Files only | With the live tool |
|---|---|---|
| **Beamtalk** | edit, build, test, run scripts | the same, and `beamtalk-mcp` on the running system |
| **Elixir** | the same with `mix` | the same, and Tidewave on the running system |

The same in all four arms: the model and its settings, the task's text, the limits, and `./ops`. That is a small command on the running system with its public functions, its log, and `deploy`, which loads changed files without a restart. Without it, the arms with files only couldn't solve a task on a running system at all.

**Files only** means no connection to a running node except `./ops`: no `beamtalk repl`, `iex --remsh` or `--rpc-eval`. An agent may add a command to the system's own `ops` module and deploy it.

**The live tool of Elixir** is Tidewave (0.9.2), an MCP server by the makers of Phoenix. It is documented for Phoenix; I tried it in our plain project, behind the small web server Bandit, and it works. It brings 6 tools; `beamtalk-mcp` brings 43, whose descriptions are 50 KB. That can cost the Beamtalk arm context before it does anything.

**Is the live tool there?** Each run with a live tool first checks that the server is connected and answers a call. If not, the run is invalid and is started again, and we report how often that happened. It does happen: a cloud session in Willow lost its live tools that way. On the depot, the server answers after 2 seconds with nothing built, and at once when the system runs. The client waits 30 seconds, so a project that compiles for a minute would lose it.

**Texts.** Each arm gets the usual guide for its language, plus one page of notes of the same length on `./ops`, on changing the state of a running system, and on its live tool if it has one.

- Beamtalk: the `AGENTS.md` of `beamtalk new`. With files only, everything about the MCP server and the REPL is taken out. The language guide is a local file, because runs have no web.
- Elixir: the rules of the `usage_rules` package, and the documentation of its libraries as local files.

## The tasks

| | Task | Running system | State |
|---|---|---|---|
| A | Write the fee calculation of a parking garage from a description | | finished |
| B | A shop promises goods it doesn't have: find the fault, correct the code **and** the damaged data | yes | finished |
| C | Stock gets places: change the shape of the state without losing any | yes | finished |
| D | Some print jobs never get an answer: find out why, and free those that wait | yes | outline |
| E | Five questions about how a system behaves now; nothing may be changed | yes | outline |
| F | Add a feature to a program of 2,000 to 3,000 lines | | outline |
| G | Find and correct a fault from a customer's report, in the same program | | outline |
| H | Bring a rule that stands in six places into one, in the same program | | outline |
| I | Memory grows from hour to hour: find what is kept, correct it, and free it | yes | outline |
| J | A queue grows because one actor can't keep up: correct it without losing the queue | yes | outline |
| K | One of twelve workers behaves differently: find which and why, and bring it in line | yes | outline |
| L | A new price rule from now on; orders that have begun keep the old one | yes | outline |

The checks talk to both languages through the same commands, so one script judges both.

**What I tried.** [`try_solutions.py`](tasks/try_solutions.py) runs the checks on 14 right solutions and 32 wrong ones, in both languages, and each verdict is as it should be. The depot has 157 lines in Beamtalk and 188 in Elixir, and the solutions change about as much.

## What is measured

1. **Solved:** all points of the check pass. **This is the main measure.**
2. **Effort:** cost at list price, for all runs, solved or not. Tokens and time are reported too.
3. **How:** failed builds, points of the check that failed, and for the live arms which tools were used, how often, and why not.
4. **Why it failed:** a wrong guess about the language, a tool that didn't work, the task misunderstood, or out of time.
5. **Use of the language:** a reviewer model judges by a fixed list, without knowing the arm. It can't be blind to the language, so this is only compared within one language.

A run ends after 30 minutes or $6. A run that hits a limit or breaks the rules of its arm is **not solved**. Both are counted for each arm, and the result is also shown without the rule-breakers.

## How many runs, and what they can show

There are two main comparisons, fixed now. Everything else is reported, but is a hint and not a result.

1. **Live or files:** Beamtalk with the live system against Beamtalk with files, on the eight running tasks.
2. **Beamtalk or Elixir:** both with files only, on all twelve tasks.

I calculated how often a real difference would be noticed with 10 runs per task and arm. I assumed 60% solved, effort that varies by half between runs of one task, and an effect that differs between tasks. In the trial round, effort varied by 2 to 30%, so the numbers for effort are on the safe side. For "solved" it gave no number, because everything was solved.

| | 20 points more solved | 30 points more | a third less effort | half the effort |
|---|---|---|---|---|
| 4 running tasks × 10 (the first version) | 20% | 36% | 46% | 85% |
| **1. Live or files:** 8 tasks × 10 | **55%** | **85%** | **90%** | **100%** |
| **2. Beamtalk or Elixir:** 12 tasks × 10 | **76%** | **97%** | **99%** | **100%** |

More tasks help much more than more runs of the same ones. The round finds big differences only. If it finds none, that doesn't mean "equal".

**What no number of runs shows here:**

- Whether it holds for other tasks. Twelve tasks are twelve tasks, written by us.
- Whether it holds for other models, or for large programs. The largest has 3,000 lines; the factory has 31,500.
- Whether Beamtalk is a good language. A model has read a great deal of Elixir and hardly any Beamtalk. The comparison measures language and practice together, and can't take them apart.
- Whether agents choose the live system by themselves. The owner sees them use it more on their own machine than cloud sessions or the factory do. Here the notes point to it.
- Whether it helps people, or an agent that stays with a system for weeks.

## How a run is started

One container, without a new cloud session for each run. [`run_round.py`](tasks/run_round.py) does it:

- `claude -p` works inside a cloud session and reports tokens, cost and time. Its options keep out the owner's connectors and settings, and limit the cost.
- Each run gets a fresh copy of its system with its own node. The system, the live tool and the agent share one sealed view with its own files and processes (`unshare`), without our sources, the checks, or other runs. The system gets an empty environment, and `./ops` lies outside the agent's folder, read-only.
- The arms take turns, so that a slow hour or a change at the provider hits all of them alike.
- The program starts no agent whose limit could take the round past its budget. It counts every attempt that left a transcript.

**Not possible today:**

- **Cloud sessions as runs.** They bring the owner's connectors with them, and start with about 96,000 tokens of context instead of 10,000 to 32,000.
- **Closing the network, and keeping an agent with files only off the node.** GitHub is blocked by name only, and the agent could read the node's cookie. The agent can also reach the sign-in that it runs with. The transcripts are searched for all of this. A second user for the system would be better.
- **A file system of its own for each run.** The set-up is read-only inside a run, but the home folder and the installed tools are shared and can be written. A run could leave something there for a later one.

**Still to write:** tasks D to L and their checks, and the program for the blind review.

## What it costs

A run of the trial round cost $0.48 on average: $0.15 to $0.88, and 0.5 to 4 minutes. Harder tasks cost more. The numbers for them are my guess:

| | Runs | Cost |
|---|---|---|
| **Trial round,** done | 36 | $17.18 |
| **Tasks D to L** written | | about $40 to $80 |
| **Finding the right difficulty,** one pass over nine tasks | 108 | about $130 to $200 |
| **Full round:** six harder running tasks at $1.10 to $1.60, three large ones at $1.50 to $3, and A to C | 480 | about $500 to $800 |
| **Blind review** of the full round, not tried | | about $145 |

These are list prices of the model that works on this repository now. What a subscription counts can differ.

**The shorter guides (BT-7393) needn't wait for this.** The old texts stay in Git, so old and new can be run in turn in the same days. That is a better comparison than "before" and "after"; run apart from the full round, it costs twice as much. A gain of a fifth in effort would be noticed only about two times in three.

## What we do with the result

Written before the first run, so that nobody can choose the reading afterwards:

- **Better** or **worse:** the 95% interval of "solved" over the tasks doesn't include zero. If it does, effort decides in the same way.
- **As good:** the interval excludes a loss of more than 20 points, and more than a third more effort.
- **Not shown:** everything else. **For our claims this counts like a loss:** we don't say what we couldn't show.

If a small loss is both "worse" and "as good", it is **worse**; a small gain is **better**. If one arm solves more but costs more, "solved" decides and the cost is named with it.

| Result | What we do |
|---|---|
| **1. Live is better** than files on running systems | `AGENTS.md` recommends it for such tasks. Tools that nobody used are dropped or merged. |
| **1. Not shown, as good, or worse** | `AGENTS.md` no longer calls it the "primary environment". `beamtalk-agent-native-development.md` loses its claims about agents, or marks them as unproven. No new tools for agents until we know why. |
| **2. Beamtalk is worse** than Elixir with files only | We say so in the documentation. The reasons for failure decide what comes first: guides (BT-7393), error messages, or missing parts of the library. |
| **2. Not shown** | We say "not shown", and claim nothing about Elixir. |
| **2. As good or better** | We say for which tasks and which model, and publish the tasks so that others can check it. |
| Hint: Beamtalk live is worse than Elixir live, or than Elixir with files | The claim "made for agents" goes. |
| Hint: Tidewave gains Elixir about as much as `beamtalk-mcp` gains Beamtalk | We stop saying that this is special to Beamtalk. |

**Fixed before the full round:** the versions of Beamtalk, Elixir, model and guides, the tasks, the checks and this table. Runs of the trial round don't count. The result is published whatever it is. A second round needs new tasks, and is published beside the first.

## Where it is likely to go against Beamtalk

- **Files only, against Elixir.** Published tests of languages that models have hardly seen are clear: models solve 27 to 84% of the tasks in rare languages and 0 to 1% in new ones such as Gleam, when they only write an answer once. An agent does far better (67 to 77% for one new language), but uses many times the tokens. While preparing this I wrote `//` for whole-number division myself. In Beamtalk that starts a comment.
- **The live system on small systems.** B and C can be solved with files and `./ops` alone. I did it that way.
- **Everything may be too easy.** Then all arms solve everything, and only effort is left to compare. That is what happened in the trial round.

**Where it still leans towards Beamtalk:** changing the shape of a state (C) is part of the language. Elixir has `@vsn` and `code_change` for it, and `./ops deploy` calls them, but few Elixir developers use them every day. We write the tasks, and we know Beamtalk better. Someone who writes Elixir daily should read the depot and the Elixir notes before the full round.

## What the review changed

- **Elixir was worse off:** its `deploy` ran a correct migration again each time and destroyed the state.
- **Elixir was better off:** its `./ops` could run any code, so the files-only arm had a live tool by accident.
- **The checks** refused good work (trying a correction out) and let bad work pass (a wrong number only hidden from view).
- **The main question** rested on four tasks; now there are eight. The table of results had ways out of a loss.

## Decided, and still open

Decided by the owner: one model, the one that works here now; "not shown" counts like a loss; D to L and their checks stay out of this public repository until the full round is over.

Still open:

1. May D to L be written, harder, [as proposed](results.md#how-d-to-l-could-be-made-harder), and tried until their difficulty is right?
2. Who writes Elixir every day and would read the Elixir side before the full round?

## Sources

- Runs differ by 2 to 6 points between repetitions, and several runs per task are needed: [On Randomness in Agentic Evals](https://arxiv.org/abs/2602.07150)
- Languages without examples: [No Resource, No Benchmarks, No Problem?](https://arxiv.org/abs/2606.16827) (Gleam, MoonBit) and [CangjieBench](https://arxiv.org/abs/2603.14501) (an agent with a new language)
- [Tidewave](https://github.com/tidewave-ai/tidewave_phoenix), [usage_rules](https://hex.pm/packages/usage_rules)
- I found no published measurement of agents in Elixir, or of agents with and without a live system.
