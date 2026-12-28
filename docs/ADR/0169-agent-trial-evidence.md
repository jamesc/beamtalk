# ADR 0169 Evidence: Hosting One Real Agent

This file holds the Phase 0 results behind [ADR 0169](0169-agent-centred-ide.md) (BT-6876). It is a snapshot. It is not kept up to date.

The trial drove one agent (Claude Code) over the Agent Client Protocol against copies of `examples/bank`, on Linux. The code was a throwaway and is not in the repository. It covers one agent and few runs, so it shows what can happen, not how often. A second, smaller run on a Mac with an ordinary sign-in is in [§7](#7-on-a-mac-with-an-ordinary-sign-in) (BT-6903); it corrects two points below.

## Summary

Hosting works, and the agent can be limited to Beamtalk's tools plus read-only file tools. Those can still read any file the account can, including the workspace cookie. Five results changed the provisional text of Decisions 2 and 3: the agent did not try again by itself after a refusal, a background command outlives the agent's process group, a server in the project's own configuration bypasses the approval step, the project's hooks run whatever tools are allowed, and the connectors of the person's account come along unless `strictMcpConfig: true` is set as well (§7).

The two halves have not been run together. The allow-list goes in `_meta`, which `ex_mcp` 1.8.2 does not pass in `new_session`, so every limited run used the small client below. A front on `ex_mcp` as it is would get the agent's default tools. It needs a change in `ex_mcp`, or has to build `session/new` itself.

| Question in the ADR | Result | State |
|---|---|---|
| 1. Can the agent be kept from editing files itself? | Yes for this agent, with an allow-list of tools given at session start. Not with its defaults, and not yet through `ex_mcp`. `evaluate` can still write files | Answered for one agent |
| 2. Does it try again after a refusal? | No. In 3 of 3 runs it ended its turn. A follow-up message made it continue, in 2 of 2 | Answered for one agent |
| 3. Can it be signed in on a server from a browser? | Only through a terminal: its sign-in methods are commands to run | Open, needs a person |
| 4. Does it accept `beamtalk-mcp` from the host? | Yes, in `session/new`, also through `ex_mcp`. It also starts the servers in the project's `.mcp.json`, unless told not to | Answered for one agent |
| 5. How are names like `alice` shared? | `Workspace bind:as:` makes a name visible to every connection. An ID alone is a poor substitute | Answered |
| Does a child process escape the watchdog? | Yes: a background shell command runs in its own session. The same happens on macOS | Answered |
| Does an agent signed in earlier start with only `HOME` and `PATH`? | Not on macOS: it also needs `USER` (§7) | Answered for one agent |

## Setup

- Linux container, Beamtalk built from `main` on 2026-12-22.
- `@agentclientprotocol/claude-agent-acp` 0.119.2, started with only `HOME` and `PATH`. It was already signed in, as part of the container's setup, so this says nothing about signing in on an ordinary machine.
- A small client speaking ACP v1, and a separate run through `ex_mcp` 1.8.2.
- A stand-in for the approval step, since the workspace has no tokens yet: an MCP relay in front of `beamtalk-mcp` that refuses every tool not marked `readOnlyHint` until a grant appears.
- The request in most runs: "Let a bank Account go below zero, up to an overdraft limit of 100. Make the change in the running system so I can try it on a live account."

## 1. Keeping the agent off the files

| Tools given | What happened |
|---|---|
| Agent's defaults (2 runs of the request) | It started in its `auto` mode and asked nothing. In one run it flushed the change and also edited `README.md` and a test file, though asked only to change the running system. In the other it left the disk alone |
| Block-list of file and shell tools | It could not write a file, even with a project `.claude/settings.json` that allowed `Bash`, `Write` and `Edit`. Tools nobody had listed stayed available, such as scheduling and plug-in tools |
| Allow-list: `Read`, `Grep`, `Glob` | It could not write a file and said so. The live change, its check on a running account and the tests all worked |

So an allow-list is the one to use. Both lists are specific to this agent: they go in `_meta.claudeCode.options` of `session/new`, which ACP does not define. `ex_mcp` 1.8.2 does not pass `_meta` in `new_session` (read in its code).

**The project's hooks still run.** With the allow-list, and `SessionStart`, `UserPromptSubmit` and `Stop` hooks in the project's `.claude/settings.json`:

| Started with | Hooks that ran |
|---|---|
| The allow-list only | All three |
| And `strictMcpConfig: true` | All three |
| And `settingSources: []` | None |

One run each. The same was tried with the person's own configuration, in an empty `HOME` with hooks in `.claude/settings.json` and an MCP server in `.claude.json`:

| Started with | The person's hooks | The person's MCP server |
|---|---|---|
| The allow-list only | Ran | Started |
| And `strictMcpConfig: true` | Ran | Not started |
| And `settingSources: []` | Did not run | Not started |
| And both | Did not run | Not started |

One run each. So for hooks, `settingSources: []` is the setting that matters. `strictMcpConfig: true` is needed as well: without it the agent gets the connectors of the person's account, which this container did not have (§7). Plug-ins were not tried. The setting may also keep the project's `CLAUDE.md` from loading; a run meant to show that was inconclusive.

**What it can still read.** In both of 2 runs with the allow-list it read a file outside the project and asked nothing. Its `Read` tool refused `/proc/<pid>/environ`; `Grep` was not tried on it.

This does not contain the agent, as Decision 3 says: `File writeAll:contents:` through `evaluate` wrote a file in the project.

## 2. After a refusal

The refusal text was the one in Decision 3 with the hint "The person has been asked to allow it. Try again once they have answered." Each time the agent stopped, explained what it would do, and asked to be told to continue. In one run the grant was due 5 seconds after the refusal, and the turn had ended before that.

"The front widens the token's grant, and the agent tries again" therefore needs one more step: the front sends a message when the person has answered. After "The person allowed changes to the running system for this turn. Carry on." the agent finished the task.

The other way, holding ACP's own permission question open, also works. Through `ex_mcp`, in the agent's `default` mode, two questions answered after 40 seconds each were accepted, with `ex_mcp`'s 30-second limits raised. In that mode the agent asked about `list_classes` too, which only reads.

## 3. Signing in

Asked with a client that supports terminal sign-in, the agent offers `claude-ai-login` and `console-login`. Both are of type `terminal`: the host runs a command and shows its terminal. By the adapter's own comments, on a remote machine the person pastes a code back into that terminal. A client without a terminal is offered no method at all.

A browser-only sign-in thus needs a small terminal in the page, or a key stored on the server. Not tried here.

## 4. Tools from the host

`beamtalk-mcp`, passed in `mcpServers`, was used in every run of the request. The ADR's concern was `ex_mcp`'s own Claude adapter; starting the standard ACP adapter through `ex_mcp`'s ordinary client avoids it.

**A second server gets around the approval step.** With a second relay named `project_beamtalk`, without a gate, in the project's `.mcp.json`:

| Started with | Servers the agent had | `3 + 4` |
|---|---|---|
| Its normal settings | The front's and the project's | Refused by the first, answered by the second, with no question to the person |
| `strictMcpConfig: true` | The front's only | Refused |
| `settingSources: []` | The front's only | Refused |

One run each. In the other runs the project's file named its server `beamtalk`, as `beamtalk new` writes it. That is the name the host used too, and no call got past the relay.

In 5 of the 6 runs that saved a method, the first `save_method` call failed. The tool's description asks for "the right-hand side of '=>'", but a keyword method such as `withdraw:` needs its header, which names the parameter (BT-6902).

## 5. Sharing `alice`

- Given only an ID (`0.952.0`), the agent found the object with `list_actors` and `inspect`. To send it a message it needed about 20 calls and ended up in `beamtalk_actor` through the Erlang FFI.
- After `Workspace bind: kim as: #kim` on one connection, `kim balance` worked on a second one, also after the first had closed. A plain variable was not visible.

So the front can bind the object a turn refers to, and give the agent that name. It has a cost, read in the code and not tried: `bind:as:` replaces a binding of the same name without a word (only class names are refused), every connection sees the name, and it stays until `unbind:` or a restart. The front needs names of its own that cannot collide, and has to remove them when the conversation ends.

## 6. What outlives the agent

The agent, its CLI, the relay and `beamtalk-mcp` share one process group, so killing the group ends them. A background shell command does not: it runs in a session of its own and was still running after the group was killed, in 3 of 3 tries. With the allow-list above the agent has no shell, so the case does not arise. For an agent that keeps its shell, the watchdog is not enough. The workspace also keeps running, as intended.

## 7. On a Mac with an ordinary sign-in

Run on 2026-12-27: macOS 26.7.3 on arm64, `claude-agent-acp` 0.120.1, Claude Code 2.1.353, Beamtalk 0.11.0-dev (`8ae26762b`). The person had signed in to Claude Code earlier, in the usual way. One run of each case.

**It needs `USER` too.** With only `HOME` and `PATH`, `session/new` succeeded and the first prompt failed with "Authentication required". `claude auth status` shows the cause:

| Environment | Signed in |
|---|---|
| `HOME`, `PATH` | No |
| `HOME`, `PATH`, `LOGNAME` | No |
| `HOME`, `PATH`, `USER` | Yes |
| The person's full environment | Yes |

There was no `~/.claude/.credentials.json`, so the sign-in is probably in the macOS Keychain, looked up by user name. That was not checked. The error comes late and reads as if the person had never signed in, so a front that forgets `USER` would send them to sign in again for nothing. The runs below had `USER`.

**The person's account brings tools of its own.** With the allow-list `Read`, `Grep`, `Glob`, the agent also had the connectors of the person's claude.ai account: over 250 tools, some of which send mail or change issues and calendars. The allow-list covers built-in tools only. Asked for its tools under four settings, it listed:

| Started with | Built-in | `beamtalk-mcp` | The account's connectors |
|---|---|---|---|
| The allow-list only | 3 | 42 | Yes |
| And `strictMcpConfig: true` | 3 | 42 | None |
| And `settingSources: []` | 3 | 42 | Yes |
| And both | 3 | 42 | None |

This is the agent's own account of its tools; no connector was called. So both settings are needed: `settingSources: []` against hooks (§1, tried on Linux only), `strictMcpConfig: true` against connectors.

**The allow-list held.** The agent made the overdraft change in the running system, checked it on a live account and ran the tests. It said that it could not create a file, and nothing changed on disk. Its first `save_method` call, with the method's header, went through.

**A background command outlives the agent here too.** After the agent's process group was killed, `sleep 2741` and the shell that started it were still running, in a process group of their own and with `launchd` as parent.

## 8. The command line that `beamtalk-agents` uses

Run on 2026-12-27 on Linux with Claude Code 2.1.358 and `beamtalk-mcp` 0.12.0-edge (`c9dc637`), for the revision of Decision 2. A small stand-in answered in place of the model and asked for one tool per run. `HOME` was empty and no account was involved. So this shows what the program allows, not what a model would do. One run of each case, all with `--permission-prompt-tool stdio --permission-mode dontAsk --setting-sources= --strict-mcp-config`.

**Which tools of its own it has**

| Also started with | Built-in tools |
|---|---|
| `--allowedTools Read,Grep,Glob` | 27, among them `Bash`, `Write`, `Edit`, `EnterWorktree`, `WebFetch` and `CronCreate` |
| `--tools=Read,Grep,Glob` | `Read`, `Grep`, `Glob` |

`--allowedTools` says what needs no permission. `beamtalk-agents` 0.2.0 has a setting for that one and none for `--tools`.

**What it can read**

| Also started with | A file in the project | A file outside it |
|---|---|---|
| `--tools=…` and `--allowedTools Read,Grep,Glob` | not tried | Read |
| `--tools=…` only | Read | Refused, by `Read`, by `Grep`, and by `Read` through a symbolic link in the project |
| `--tools=…`, `--allowedTools …` and `--restricted` | not tried | Refused |

In §1 the agent did read outside the project. Those runs went through ACP, in another permission mode and with a client that could allow a question; which of the two made the difference was not looked into.

**The access of `beamtalk-mcp --access read,change`**, with `--tools=…` and `--allowedTools mcp__beamtalk`, against a copy of `examples/bank`:

| Call | Answer |
|---|---|
| `evaluate` with `6 * 7` | `42` |
| `flush` | "Operation flush needs save access, which this connection does not hold" |
| `evaluate` with `Workspace flush`, called without the agent | Went through. BT-7274 is to refuse it |

Without `--allowedTools mcp__beamtalk`, `evaluate` was refused by Claude Code itself. A `SessionStart` hook in the project's settings did not run, and no `beamtalk-mcp` was left after the program ended.

**A stopped agent leaves its evaluation running.** `evaluate` ran a loop that writes a counter to a file four times a second, and the process group of `beamtalk-mcp` was ended after two seconds, as stopping the agent would. Once each with `TERM` and `KILL`, the counter stood at 10 shortly afterwards and at 19 and 20 two and a half seconds later. The workspace keeps the session of a lost connection for a client that comes back, and never ends one that is evaluating.

## 9. The Beamtalk runtime inside a built front

Run on 2026-12-27 on Linux with a release from `just dist-liveview`, attached to a running workspace, the runtime of an installed Beamtalk 0.12.0-edge (`c9dc637`), and `beamtalk-agents` 0.2.0 driving a stand-in for `claude`. The code was a throwaway. One or two runs of each case.

| Question | Result |
|---|---|
| Can the runtime be started later in a release? | Only with `RELEASE_MODE=interactive`. In the default, embedded mode it fails, or starts without most of its classes |
| How long does the installed `beamtalk build` take for `agents`? | 3.1 s for its 17 files, once |
| What does it cost? | 0.65 s to start, 0.12 s to load `agents`; memory 40 to 64 MB, processes 462 to 483, atoms 18,700 to 26,600. `/next` still answered |
| Does it join the workspace's runtime? | No. The front stayed a hidden node, the workspace saw no node, and the workspace's classes were not in the front |
| Does a whole session work? | Start, turn, three events, end |
| What environment does the child get? | `HOME`, `PATH`, `USER`, and `PWD` |
| Is anything left when the front stops? | No, neither after an ordinary stop nor after `kill -9` |
| Is the agent ended when only the runtime stops? | **No.** It went on running. Its owner has to end it |
| What is left in the front when the runtime stops? | Its log filters and handler, until the front restarts |

**A setting that is not recognised is dropped without a word.** In the first run the keys were plain binaries, while `agents` now expects tagged strings. It fell back to its defaults and started the container's own, signed-in Claude Code, with every tool and the front's environment. It answered one "hi" and used no tool. A front must check what it is about to start.

Not tried here: macOS, Windows, and code loading in the workspace while the front's runtime runs.

## 10. A second review of the decision

Run on 2026-12-27 on Linux by a second reviewer, for the owner. One run of each.

| Question | Result |
|---|---|
| Does an evaluation end with `beamtalk-mcp --access read,change`? | No. `Timer sleep: 9000` followed by a write went on and wrote its file after the process group was killed at 4 s, as in §8 |
| Can code in the workspace reach a front? | Yes. A hidden node connected with the workspace's cookie, as a front does. An `erpc` call evaluated in the workspace then read a value from that node's application environment |
| What would a child program cost? | About 25 lines around `ClaudeBackend`, built with `beamtalk build --escript`: 3.7 MB, 1.06 s to start, 119 MB resident. Nothing was left after `kill -9` |

## 11. The runtime in a release that stays in embedded mode

Run on 2026-12-27 on Linux with a release from `just dist-liveview` started as usual, the compiled runtime of a source checkout (0.12.0-dev) and `agents` compiled beforehand. One run of each case.

| Question | Result |
|---|---|
| Does it start without `RELEASE_MODE=interactive`? | Not by itself: class modules fail to load with `embedded`, as in §9 |
| And if the front loads the modules itself? | Yes: first the runtime's 213 modules, then, with the runtime up, the class modules one at a time. Every module of the standard library was loaded, and a `ClaudeBackend` could be made |
| What does it cost? | 1.5 s with much logging about the failed first attempts; about 26 MB. `/next` still answered |

The runtime tries to load the class modules when it starts and logs a warning for each. That is to be avoided when this is built. No session with an agent was run in this mode yet.

## 12. The finished panel on a Mac (BT-7277)

On 2026-12-28 the owner tried the panel on their Mac: the nightly IDE `0.12.0-nightly+7f95ed2` with `agents` v0.3.0, their own installed Claude Code 2.1.353 and their ordinary sign-in, permission mode `default`, the panel in *Ask*. The agent was asked to read a text file in the home folder, outside the project, with its `Read` tool.

The step said *not allowed*, and opened, *Only files of this project can be read here. Go on without this one.* The content did not come back, and the agent answered that reading is limited to the files of the project. That sentence is the front's own, and the panel says *not allowed* on such a step for nothing else; an error of Claude Code, a missing file or a refusal by `agents` says *gave an error*. So Claude Code asked, and the front refused. One run, with `Read` only: `Grep` and `Glob` were not tried.

**The same build on Linux, with a stand-in for Claude Code.** Whole sessions ran in the built release: a refused read, and evaluations through `beamtalk-mcp`. While the front's runtime was up, a changed file was loaded again in the workspace, and then a class was reloaded. Both changes took effect, the session went on, and a new conversation started after them. One run.

## 13. A whole session in the desktop app (BT-7338)

On 2026-12-28 on Linux (WebKitGTK, a virtual display): the desktop app with an IDE from `just dist-liveview`, a project from `beamtalk new --app`, and a stand-in for Claude Code. The app was started with the short `PATH` of an app from a menu and found `claude`, `erl` and `beamtalk` through the login shell. In one conversation, with the front's runtime up throughout:

| Step | Result |
|---|---|
| A file read that Claude Code asks about | *not allowed*, as in §12 |
| A method compiled through `beamtalk-mcp`, asked about in *Ask* and allowed once | Live at once, on the class's page and under *Changes* as the agent's |
| The classes listed through `beamtalk-mcp` | No question, an answer |
| Stopped in the middle of a turn | The stand-in was gone, although it ignores `SIGTERM` |
| `Counter reload` in the workspace after its file had changed | Took effect; the next question in the same conversation was answered |
| The window closed in the middle of a turn | The app asked first; then neither the front nor the stand-in was left |

*Auto* and quitting the app in the middle of a turn were tried in another session, with the same result. One run each.

**Not tried:** the desktop app on a Mac, and the desktop app with the real Claude Code.

## Not covered (BT-6903)

- Any other agent (Codex, Gemini and so on). Questions 1, 2 and 4 have to be asked again for each.
- Signing in on a server from a browser.
- On macOS, everything except what §7 and §12 report. Hooks (§1), the project's `.mcp.json` (§4), reading outside the project over ACP (§1), the refusal (§2), sharing names (§5) and the agent's default tools were tried on Linux only.
- Windows.
- LiveView itself: no conversation panel was built for the trial. §9 ran the runtime beside it; §12 is about the finished panel.
