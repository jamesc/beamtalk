# ADR 0169: An Agent-Centred LiveView IDE That Hosts the User's Own Agent

## Status
Accepted (2026-12-23), revised 2026-12-27 (Decision 2 and what follows from it) and 2026-12-28 (Decision 8); Amendment 1 accepted 2026-12-28 (the person's own MCP servers); Amendment 2 accepted 2026-12-28 (one stream and one box); Amendment 4 accepted 2026-12-29 (a live object goes along); Amendment 5 accepted 2026-12-29 (undo what one question changed); Amendment 6 proposed 2026-12-30 (files, saving, commits and pushes); Amendment 7 accepted 2026-12-31 (the Inspector is one list and an overview)

Epic: BT-6876. The owner accepted the ADR on 2026-12-23, except the parts that rested on things nobody had tried on an ordinary machine. After the trial on Linux and on a Mac ([evidence](0169-agent-trial-evidence.md)) the owner decided the first version of the hosted agent on 2026-12-27 (BT-7277):

- **Firm:** Decisions 1, 3, 4, 5, 7 and 8, except the parts marked *provisional*, and now Decision 2 and the first version in Decisions 3, 5 and 6.
- **Still provisional:** the runtime inside the front's own node, until it has passed the gate in Decision 2 (of that, the desktop app on a Mac is still open), the token (Decision 3), the person on a ChangeLog entry (Decision 4; the turn is there without the token, see Amendment 5), and an agent on a server (Decisions 5 and 6). The first version does without the token and what depends on it.

**What changed on 2026-12-27.** Decision 2 said that the front speaks the Agent Client Protocol (ACP) to any agent the person has. Now the front runs Claude Code through the Beamtalk package `beamtalk-agents`, and Codex is to follow. It works in one of two modes: in **Ask**, the normal one, the person is asked before anything is changed or run; in **Auto** nobody is. The owner decided both on that day, after a second review of this text ([evidence](0169-agent-trial-evidence.md) §10).

**What changed on 2026-12-28.** The new screens become the start page before the old ones are deleted, instead of both at once (Decision 8).

Builds on [ADR 0082](0082-method-level-edit-save-and-changelog.md) (live edits and the ChangeLog), [ADR 0091](0091-remote-workspace-access-phoenix-authenticated-front.md) (the Phoenix front), [ADR 0097](0097-desktop-attach-client-node-per-workspace.md) (one front node per workspace), [ADR 0125](0125-otp-releases-and-upgrade-compatibility.md) (releases) and [ADR 0157](0157-one-owner-for-live-image-edits-and-request-jobs.md) (one owner for live edits). It **revises ADR 0082 Amendment 1** for the new screen (Decision 4), which the owner's acceptance includes.

## Context

### Problem statement

Today's LiveView IDE (`editors/liveview`, "the cockpit") shows a system browser, editor, inspector, bindings, transcript, tests, changes and Git as framed panes of equal weight. It works, but it is a traditional IDE, and Beamtalk already has a good one of those in the VS Code extension.

Meanwhile more code is written by asking an agent. Most agents work on text files and then run something to find out whether the change was right. Beamtalk can offer something different: an agent that changes a **running** system, where the person can try the change on a live object before keeping it and can undo one method. The IDE does not support that today. An agent reaches the workspace through `beamtalk-mcp`, from another program, and the person sees its edits only as rows in the Changes pane.

### Words used here

- **Edit:** install code in the running system (`save-method` and friends, despite their names).
- **Save:** write edits to disk (`flush`).
- **Turn:** one message from the person to the agent and everything the agent does in answer. ADR 0157 already uses "request" for one protocol operation.
- **Front:** the LiveView server, a BEAM node of its own.

### Current state

- **The work happens in the workspace.** The browser talks to the front; the front calls the workspace over Erlang distribution (ADR 0091). `beamtalk-mcp` reaches the same operations over the loopback WebSocket. Both end in `beamtalk_repl_ops` and the same ChangeLog.
- **Operations have an access class.** `beamtalk_repl_op_table` marks each one `read`, `change`, `save` or `admin`. When this ADR was written, `change` and `save` were one class, `execute`; Decision 3 divided it, and that is built.
- **A connection chooses its own access.** It may ask for less in the `access` field of its `auth` message (BT-5727). Without the field it has everything, which is what `beamtalk-mcp` gets. `docs/repl-protocol.md` is plain that this does not contain anyone: whoever holds the cookie "could always reconnect with full access anyway".
- **Agent edits are marked, partly.** The structured MCP tools send `author_kind: agent` and a fixed name such as `mcp:save_method`. The client supplies both. An edit an agent makes by evaluating code was recorded as a person's when this was written; now it is recorded as an agent's.
- **Undo is per method.** `Workspace changes revert:` undoes the *most recent* active edit of that method, whoever made it, and removes a class if the edit created it. It does not work after a save (Git's job from then on) or in a release. Two gaps that stood here, undoing an added method (BT-6898) and undoing a redefined class (BT-6905), are closed, and several entries can be undone in one step (Decision 4).
- **LiveView sessions are private.** They are left out of the session table on purpose, so no other client can join one.
- **Git stops at the commit.** There is no push operation.

### Constraints

1. **Whoever can run code has the full rights of the workspace's OS account** (ADR 0058). Nothing here changes that.
2. **Surface parity** (`docs/development/surface-parity.md`): the agent uses the operations every other surface uses.
3. **The IDE must be a good tool with no agent**: no account, no network, or a preference for writing the code oneself.
4. **It must work with only a browser.** The person may have no access to the workspace's files.

## Decision

### 1. One screen, with the conversation beside the system

*The place of the conversation, and the input, are as [Amendment 2](#amendment-2-one-stream-and-one-box-2026-12-28-bt-7359) says.*

*Amended on 2026-12-30: there is a fourth view, **Tests**, which was a page that the class list of Code led to (BT-7473).*

The new IDE has a conversation on the left and the running system on the right, in three views: **Code**, **Objects** and **Changes**. The conversation can be hidden. There is no separate "classic IDE" to maintain: hiding the conversation *is* the IDE without an agent.

- **One input, two buttons.** *Ask* sends the text to the agent; *Print it* evaluates it as Beamtalk. The IDE never guesses which was meant. *Print it* is absent where nothing can be evaluated.
- **A turn carries a reference to what the person is looking at** (a class, a class and selector, or an object), shown above the input. It is a name the agent can look up with its tools, not a copy of the contents.
- **Navigation works like a web browser.** Class names and selectors in code are links, there is back and forward, and "Go to anything" (⌘K) finds classes, methods and objects. A selector that many classes implement appears once ("In 52 classes").
- **A class page** lists its methods under the section headings its source already has, with a filter, and opens a method in place with its senders and implementors.
- **Editing by hand and asking for a change lead to the same list of changes.**

The code view is built first and is useful on its own.

### 2. People bring their own agent, and the front runs it with `beamtalk-agents`

The IDE does not contain an agent and does not call a model API. It starts an agent the person already uses and is signed in to. The first is **Claude Code**. Codex is to follow, after a trial of its own: `beamtalk-agents` starts it with a shell in a sandbox, which the rules below do not allow. No other is planned. The front runs it with [`beamtalk-agents`](https://github.com/jamesc/beamtalk-agents), the Beamtalk package that already drives both for Beamtalk's software factory.

```
browser ──HTTPS──▶ front (LiveView + Beamtalk runtime) ──distribution──▶ workspace
                     │        ▲                                            ▲
                     │ stream │ messages, steps                            │ loopback
                     ▼  JSON  │                                            │ WebSocket
                   Claude Code ──MCP──▶ beamtalk-mcp --access read,change ─┘
```

- **Who runs it.** Each conversation is a supervised process in the front that owns a `ClaudeBackend` actor, and through it the agent's OS process. It never runs in the workspace node, so a crash in the person's program does not end the conversation and a crash in the agent does not touch the program.
- **The front's node starts the Beamtalk runtime.** It starts `beamtalk_runtime` and `beamtalk_stdlib` and registers the classes of `agents`. It starts neither `beamtalk_workspace` nor `beamtalk_compiler`, so the front never becomes a workspace. There is no second VM and nothing extra for the person to start.
  - **The front ships it.** The published archive and the desktop app hold the compiled runtime, the standard library and one pinned version of `agents`, about 8.5 MB unpacked. `just dist-liveview` puts in the same files when it is run in a checkout that has been built. ADR 0097 keeps the Rust toolchain out of the desktop app, and this does too: there is no compiler among them. A front built without these files says so when the agent is asked for.
  - **Why not from the Beamtalk installation on the machine.** That was the first plan. The installed `beamtalk` compiles with the machine's Erlang, and with OTP 29, which is supported, the result need not load in the front, which carries OTP 28. An upgrade under a running front could mix two versions of the runtime. The release's files are built on the oldest supported OTP, which is the front's, and once for all platforms, since BEAM files do not depend on one.
  - **Only two programs come from the machine:** `beamtalk-exec` and `beamtalk-mcp`. They must have the front's version number (`0.12.0`; what follows it, as in `0.12.0-dev+<commit>`, is not compared). Otherwise the panel names both versions and which one to update. So two builds from source with different commits work together, as long as their options and protocols do; if `beamtalk-mcp` then refuses the workspace or an option, that is the answer shown. `beamtalk-mcp` itself still compares its exact version with the workspace's, as for every agent. An upgrade under a running front changes these two programs only.
  - **Only when the agent is switched on, and on first use.** The virtual machine starts as always. A release runs in Erlang's embedded mode, which loads nothing on demand, so the front loads the modules itself, in order: those of the runtime, then, with the runtime up, the classes. This was tried in a built release ([evidence](0169-agent-trial-evidence.md) §11). While the agent is off, none of these files is read.
  - **A runtime that stops does not take the front with it, nor the agent.** The conversation's process watches the runtime and ends the agent itself; otherwise it would go on changing the workspace unseen.
  - **The link to the workspace stays as it is.** The front is a hidden node (ADR 0126 §9), and the runtime's cluster events and process groups look at visible nodes only. So the two runtimes do not join up, and hot code loading in the workspace does not reach the front. Phase 3a adds a test for both.
  - **This is provisional until it has passed a gate** at the start of Phase 3a: a built release on Linux and on macOS and the desktop app each run a whole session, and a reload in the workspace works while the front's runtime runs. If the runtime will not start in one of them, disturbs the link to the workspace, or takes the front down with it, the agent moves to a child program (Alternatives), and `agents` stays as it is.
  - **It changes the front's logging until the front restarts:** two filters that every log event passes, a handler for `Transcript`, and its own process for events from other nodes.
- **Why this and not ACP.** The package already does what the front would have to write in Elixir: the clean environment, the session's settings, telling a missing program, a missing sign-in and a failed turn apart, and keeping secrets out of logs. The Elixir ACP client the trial used drops the field that carries the tool list ([evidence](0169-agent-trial-evidence.md), Summary). The price is under Consequences.
- **How it is started.** Directly, not through a shell, by `beamtalk-exec`: `spawn_clean` gives the child only the environment it is handed, and its watchdog kills the whole process group if the front dies. The agent must not inherit the front's environment, which holds `SECRET_KEY_BASE`, the workspace cookie and the OIDC client secret. It is handed `HOME`, `PATH` and `USER`, and the few names a program needs for language and temporary files. An app opened from the Finder has a short `PATH`, so the front looks for programs where the desktop app already looks for `beamtalk`, and a message about a missing `claude` says where it looked. On macOS it reports that it is signed out without `USER` ([evidence](0169-agent-trial-evidence.md) §7). A child that starts its own session escapes the watchdog, and a shell command in the background does exactly that (§6 there). This agent has no shell, so the case does not arise; an agent that keeps its shell would need more.
- **Which command it runs is operator configuration**, never something a browser can send. On a shared front it would be code execution as the server's account.
- **Its own tools are `Read`, `Grep` and `Glob`,** the four that keep its to-do list (`TaskCreate`, `TaskGet`, `TaskList`, `TaskUpdate`; added on 2026-12-28, BT-7342), `ToolSearch` if the person named a server (Amendment 1), and the rest comes from `beamtalk-mcp`. It has no shell, file or network tool of its own. That is not the same as not being able to: `evaluate` runs any Beamtalk code, and through it any command, as the person (Decision 3, "consent, not a wall"). The settings below keep out accidents, and tools that arrive with somebody's configuration or a new version. They do not hold back an agent that has been misled.

  | Setting | Without it |
  |---|---|
  | `--tools=Read,Grep,Glob` and the four for the to-do list | `--allowedTools` only names what needs no permission: `Bash`, `Write`, `EnterWorktree` and some twenty others stay available (§8 there) |
  | Deny rules for files that hold keys (`--disallowedTools`, BT-7344) | Reading in the project needs no question, so the front never hears of it, and a `.env` there would go to the model's provider. The rules go by name, Claude Code enforces them, and evaluated code is not bound by them |
  | No settings files (`settingSources` empty) | Hooks of the project and the person run, whatever tools are allowed (§1). An agent that may change code can write them for its next session |
  | Only our MCP servers (`strictMcpConfig`), and those the person names (Amendment 1) | The project's `.mcp.json`, which `beamtalk new` writes, adds a second `beamtalk-mcp` with every access class (§4), and the person's account adds its connectors, some of which send mail (§7) |
  | Permission mode `default`, nothing approved in advance, and the front answers every question (Decision 3) | In `dontAsk` nobody could be asked. In both modes the front refuses `Read`, `Grep` and `Glob` whatever they ask for: reading in the project needs no question, so a question means a file outside it, the workspace's cookie included. That was tried in `dontAsk` for `Read` and `Grep` (§8), and in `default`, with the finished panel and a real account, for one `Read` (§12). `Glob` was not tried |
  | `CLAUDE_CODE_DISABLE_AUTO_MEMORY=1` | Claude Code's memory of the project, written by other sessions, is read without a word about it |
  | `CLAUDE_CODE_AUTO_COMPACT_WINDOW=400000` (BT-7342) | Claude Code sums a long conversation up by itself, but doesn't report from which size on, so the panel could not say how full the agent's memory is. The number is what Claude Code uses anyway for a model that holds more, and a model that holds less keeps its own limit |

  **The front checks this and does not assume it.** `agents` 0.2.0 ignored a setting it did not know, and its defaults are an agent with every tool. That happened in a first try (§9). From 0.3.0 on it refuses one, and the front still reads back the settings before it starts the agent. Claude Code reports its tools, servers and permission mode only with the first turn. The front compares them with this list before it acts on anything else of that turn or answers any question, and ends the agent if they differ. That report says nothing about hooks. So the stand-in for `claude` in the tests also checks the exact command line. One exception remains: a policy that an administrator has set on the machine applies whatever the front asks for.

  The cost is that the person's own settings for the agent, and the project's `CLAUDE.md`, do not apply here. An agent that cannot be started this way is not offered.
- **Which workspace.** The front passes `beamtalk-mcp` the id of the workspace it is attached to, and `BEAMTALK_HOME` if that is set. Without the id, `beamtalk-mcp` goes by its directory, which can belong to another workspace. The front never passes `--start`.
- **Its working directory** is the project directory.
- **Its sign-in is its own.** The IDE never reads or stores the agent's credentials. If the program or the sign-in is missing, or the account's limit is used up, the panel says so in a sentence that names what to do.
- **Lifetime.** Closing a browser tab does not stop it. Stopping the front does, and leaves no process behind on the machine (what goes on in the workspace is below); so does closing a desktop window, which ends that front (ADR 0097). One conversation runs at a time. The first version kept it in memory only; since BT-7342 it is written down as well (Decision 6). While a turn runs or a question waits, every page shows it, with a way there and a way to stop. Claude Code writes a transcript of its own under `~/.claude/projects`, as it does in a terminal, and the front leaves that alone.
- **A turn has a longest time,** 30 minutes unless the front's configuration says otherwise. The time a question waits for the person does not count. When it is up, the turn is stopped as if the person had done it.
- **Stopping a turn** ends the agent's process. The next question starts it again and resumes the same session. The process is kept between turns and ended after half an hour without one.
- **What the agent was evaluating has to end with it, and today it does not.** An evaluation belongs to a session in the workspace, not to the connection that asked for it, and it goes on when that connection is lost ([evidence](0169-agent-trial-evidence.md) §8). After a stop, code that nobody can see or interrupt would go on changing the program. So a connection can ask, when it starts, that the evaluation it has asked for is interrupted when the connection ends. The front has `beamtalk-mcp` ask for that. It is done in the workspace and not in the front, because then it also holds when the front crashes or is killed. The evaluation of someone else who has joined the same session goes on. Any other MCP client keeps today's behaviour: its session waits for it to come back, for example after a lost SSH connection, with the evaluation still running. The panel is not merged before a test shows it for all three: a stop, an ordinary end of the front, and `kill -9`. An interrupt reaches the evaluation itself and no further. A block it has forked goes on, and so does a method that is already running in an actor, as when a person interrupts an evaluation of their own. Actors that the agent started stay, like any other change it made to the running system. The guide says so, and that restarting the workspace ends all of it.
- **Where it runs, and how it is switched on.** On the workspace's host, in the development setup, the published archive and the desktop app. The switch is one setting of the front: `[agent]` with `provider = "claude"` in `ide.toml` under the Beamtalk home, or `BT_IDE_AGENT=claude` for one start; `BT_IDE_AGENT=off` wins over the file. The person writes it, and it is the same for the archive, for `beamtalk ide` and for the desktop app, which all start this front with that home. Nothing about how the virtual machine starts depends on it, so the setting cannot be on with the wrong mode. The Docker image offers no agent: it has no Beamtalk installation, and it is made for fronts with OIDC (Decision 6).

### 3. Permissions use the operation table, split more finely

`execute` is divided into two. The question that matters to a person is whether something stays in the running system or reaches the disk:

| Access class | Operations | Hosted agent |
|---|---|---|
| `read` | as today | Always, without a question |
| `change` | `eval`, `stdin`, `run-entry`, `interrupt`, `test`, `test-all`, `load-tests`, `cancel-tests`, `load-source`, `load-project`, `load-path`, `unload`, `reload-file`, `reload-class`, `save-method`, `try-method`, `save-class`, `revert-method`, `revert-entries`, `remove-method`, `remove-class`, `rename-class`, `rename-method`, `close`, `process-tree-system`, `enable-tracing`, `disable-tracing`, `enable-stats`, `disable-stats`, `profile` | In Ask after a question, in Auto without |
| `save` | `flush`, `save-native-source`, `save-section`, `export-traces`, `git-stage`, `git-unstage`, `git-commit`, `git-new-branch`, `git-push`, `git-revert-file` | Not given |
| `admin` | `kill`, `shutdown` | Not given |

- **Why not separate "edit code" and "run code"?** An edited method runs when the next message arrives, and `load-source` does both. A setting that allows one and not the other would promise a difference that does not exist. A *question* still says which it is: "change `Account withdraw:`?" or "run `alice withdraw: 50`?"
- **`execute` stays valid** in a grant and means `change` and `save`, so existing clients and ADR 0091's Owner role are unchanged. The facade in `BtAttach.Facade` adopts the new classes; `facade_parity_test.exs` already fails if it differs from the table.
- **Autoflush stops while an entry made without `save` is waiting.** Today it is one setting for the workspace and flushes *every* pending entry whenever any edit lands, so a person's edit would write the agent's unsaved ones. Instead, autoflush writes nothing for as long as any such entry that could be written is still pending. A save that writes only part (a scoped flush, one that skips renames and removals, or a conflict) therefore does not start it again. Undoing does, because an undo retires the entries it reverses; today `revert:` leaves some of them pending. The Changes view says that autoflush has stopped and why. Writing only the edits that do not depend on a waiting one was considered and dropped: a rename rewrites files of unrelated classes, and any class may use a field, selector or class that is not on disk yet, so working out the dependencies would be guesswork with broken files as the price. Holding entries back also makes mixtures common that a flush refuses today: a rename with an ordinary edit of the same file, or a removed class with an earlier edit of it. Phase 2a designs how one save writes those. A save stays all or nothing in its checks (ADR 0082): it is not split into several flushes that could stop halfway. The same class renamed twice stays refused, as ADR 0114 decided; the save names the two renames, and the person undoes the later one, saves, and repeats it. Some entries are left out without a word today (`flushable: false`). The common one is a fix to a class that is not on disk yet: the save writes the class's first version and the fix is lost on restart (BT-6912). That is fixed. An entry that still cannot be written does not stop autoflush, but the save lists it with the reason. This holds back a hosted agent, whose connection never has `save`. An agent in another program connects with everything unless its owner sets the new option of `beamtalk-mcp`, so with autoflush on its edits are written as they are today. *Built (BT-7274):* a ChangeLog entry records that it was made without `save` (`without_save`), also when code evaluated on the connection made it in a forked block, a timer, an actor, a class method, an announcement's handler, a test run or a value's `printString`, and it still counts after a restart. An edit that a later one of the same method replaced does not count, since the save writes the later one; so a person who edits the agent's method starts autoflush again. Nothing is written at the moment the last such entry is saved or undone: the next edit starts autoflush. What the mark does not follow: a process that evaluated code starts with Erlang's own `spawn`, a message such code sends with Erlang's `!`, a child that a supervisor starts, and a block the agent left behind (a handler, a method) when somebody else sets it off. Their edits count as a person's. In a cluster, a node of a release before this one does not know the mark: work it does for an agent's code has neither the mark nor the author. A try of the same method does not end the wait, since a save still writes the edit before it. Changes lists every unsaved edit that a try hides, whoever made it, to save or undo; `Workspace changes` still leaves it out as shadowed.
- **MCP tools that read or edit through `eval` move to structured operations** (`list_changes`, `dirty_methods`, `try_method`, the package and documentation tools, and others). *Built (BT-7274):* every read-only MCP tool sends operations with `read` access only, except `supervision_tree` with `scope: "system"`, which needs `change`. A test calls each of them, with one set of arguments, to keep it so. The one tool besides `evaluate` that still runs code is `remove_method` with `if_absent`, whose argument is code. Outside MCP, the language server's `beamtalk.precheckMethod` and `beamtalk.recheckImage` and the REPL's `:recheck image` still evaluate; those connections hold every class.

**Two modes: Ask and Auto.** The owner decided this on 2026-12-27. A new conversation starts in Ask. On the screen, Ask is called *Asks first* (*Confirm* until 2026-12-30, which beside an open question read as the answer to it); this text keeps the old name.

| | Ask | Auto |
|---|---|---|
| A tool that only reads, and the agent's own to-do list | No question | No question |
| Everything of class `change`: editing, evaluating, running tests, loading, undoing | A question first (*[Amendment 6](#amendment-6-files-saving-commits-and-pushes-2026-12-30-bt-7490): for class comments and files the person can set that*) | No question (*Amendment 6 names cases that ask here too*) |
| A tool the front does not know | A question first | No question |
| `save`, `admin` | Refused (*[Amendment 6](#amendment-6-files-saving-commits-and-pushes-2026-12-30-bt-7490), once built: a save, a commit and a push are a question of their own, or run without one if the person set that*) | Refused (*the same*) |
| A tool of a server that the person named ([Amendment 1](#amendment-1-the-persons-own-mcp-servers-2026-12-28-bt-7343)) | A question first | A question first, unless it only reads |
| Everything of class `change`, and a tool the front does not know, after such a tool was used in the conversation (Amendment 1) | A question first | A question first |
| A file outside the project, with the agent's own tools | Refused | Refused |
| A file in the project that holds keys, with the agent's own tools (added on 2026-12-28, BT-7344) | Refused | Refused |

- **The question shows what will happen:** the code to be evaluated, or the edit as a difference to the method that runs now. If it is too long for the panel, the panel says how much is hidden, and *allow* is offered only where all of it can be reached in the same place.
- **Three answers:** *allow once*, for that one call with exactly those arguments; *allow this kind for the rest of the turn*, for the same tool; or *don't*, with an optional sentence that goes back to the agent. For a tool that evaluates code the second answer amounts to Auto for that turn, so its button says so: *allow all code for this turn*. Only tools known to edit, load, test or undo get the milder wording, and their button says that what is edited or tested can run without another question. A tool the front does not know gets the other.
- **It is asked through Claude Code's own permission channel** (`--permission-prompt-tool stdio`), before the MCP call is made. `agents` hands the question to the front and takes the answer later. So nothing in the workspace waits for a person, neither `beamtalk-mcp`'s 30-second limit nor the workspace's one edit owner (ADR 0157), and the agent is not refused and then told to try again, which it did not do by itself in the trial ([evidence](0169-agent-trial-evidence.md) §2).
- **The two modes differ only in what the front answers.** The agent is started the same way in both, so the mode can change in the middle of a turn. A change counts from the next call on. It never answers a question that is open: the switch stands beside it and could be pressed as an answer (changed on 2026-12-30, BT-7490; before, a change to Auto allowed what was open).
- **Which tools only read is not a second list in the front.** Each tool of `beamtalk-mcp` already declares it. The front is to take the list from the `beamtalk-mcp` it is going to start. That list names a tool only if it also sends nothing but `read` operations, and a test there is to hold it to the classes in the operation table.
- **A question waits as long as it takes.** It survives a closed tab, shows on every page, and a stop ends it.
- **The switch is in the input box,** beside the button that sends. On a change to Auto one line says that the agent can now run any command as the person (another one after a server of the person was used, Amendment 1).

In both modes the front starts `beamtalk-mcp --access read,change`. It holds no `save` and no `admin`, so `flush` and the Git operations are refused. That stays so with [Amendment 6](#amendment-6-files-saving-commits-and-pushes-2026-12-30-bt-7490), which adds a permit for one operation.

**What the panel needs first.** The first four are built (Phase 2a, BT-7274), and the last comes with the agent's connection (BT-7277):

1. Autoflush waits while a hosted agent's edits are pending.
2. An evaluated `Workspace flush` is refused on a connection without `save`, and so are the other flush messages and `Workspace autoflush: true`, which would write other people's edits from then on. In the trial it saved ([evidence](0169-agent-trial-evidence.md) §8).
3. `beamtalk-mcp` can send the version an edit started from (Decision 4), and then its editing tools do not overwrite the person's newer method. An agent that leaves it out, or that evaluates code, still can. In Ask the question shows the difference to what runs now.
4. Everything an MCP connection does is recorded as an agent's, also a method it compiles by evaluating code. Otherwise undoing the agent's changes would miss it.
5. The list of tools that only read, with its test.

**What a token still has to do.** *(provisional)* In the first version `beamtalk-mcp` reads the workspace's cookie itself, as it does for any agent, and names its own access; the agent chooses neither. Three things are missing. An entry cannot say which person it belongs to (its turn is recorded without a token, Amendment 5). Between turns the connection still holds `change`. And on a front that several people use, nothing ties an agent to the one who started it. For these, the front registers a token with the workspace over distribution, bound to a grant, a person and the current turn. `beamtalk-mcp` presents it in place of the cookie, and the workspace takes author, person and turn from it, never from parameters. Between turns it allows `read` only. The workspace forgets tokens when it restarts, and the front registers them again. This is bookkeeping, not proof: evaluated code runs in the workspace and can reach what keeps the tokens. A front that more than one person uses, or that is not on the person's own machine, must not offer an agent before this exists.

**This is consent, not a wall, and Ask is not a sandbox.** ADR 0091 refused a role between Owner and Observer because it would be "a name that *sounds* like containment without providing any". The same is true here. The classes, and the questions in Ask, let a person decide with open eyes. They do not contain an agent whose code is allowed to run:

- **Evaluated code can do anything the person can.** It can run any command (`Erlang os cmd:`), write files, use the person's other credentials, send data out, leave processes behind, start another `claude` without any of these limits, or run `Workspace changes clear`, which erases the record of the agent's own edits. In Auto nobody sees it first. In Ask somebody does, once, and has to read it.
- **It can also reach the front.** The two nodes share a cookie, and distribution works both ways: code evaluated in the workspace called a function in a front and read a setting there ([evidence](0169-agent-trial-evidence.md) §10). Erlang has no switch that lets a node call another and not be called back, and the same OS account could read the front's memory and files anyway. So the front holds nothing that is safe from an agent on this machine, its signing secret included. The threat model says so.
- **Its own reading tools are refused outside the project**, but that is the agent's program and the front checking, not the operating system.

The screen says this in plain words and never presents "Only you save to disk" as a guarantee. ([Amendment 6](#amendment-6-files-saving-commits-and-pushes-2026-12-30-bt-7490) takes that sentence away where the agent may save.)

A refusal keeps today's shape:

```
Operation flush needs save access, which this connection does not hold
Hint: Reconnect with an access grant that includes it.
```

For a hosted agent, the hint says that only the person can do this. With [Amendment 6](#amendment-6-files-saving-commits-and-pushes-2026-12-30-bt-7490) it names the tool that asks for it.

### 4. Every edit belongs to someone and to a turn, and stays off disk until saved

**Edits stay in the running system until the person saves, whoever made them.** This revises ADR 0082 Amendment 1, which made the LiveView cockpit "git-first": a person's edit goes straight to the file, the list of changes shrinks to an indicator, and only agents work with unsaved edits. The amendment split the two by surface. In this design they share one, and one list in which some rows are already on disk and others are not would be hard to trust. The code never made git-first the default: autoflush is one workspace setting, off unless someone turns it on, and the cockpit has a Changes list with a save control. So this brings the record in line with the code more than it changes behaviour. `Workspace autoflush: true` remains; it then writes the person's edits as they are made, except while a hosted agent's edits are waiting. MCP from other programs is unchanged.

Three operations are not ChangeLog edits and write at once: `save-native-source`, `save-section` and `git-revert-file`. They are all `save`, so a hosted agent cannot use them, which also means it cannot change native Erlang. For the person, they appear under Git and not in Changes, and undoing a set does not touch them.

A ChangeLog entry gains the **turn** it was made in and the **person who asked** *(the person is provisional and comes from the token; the turn is recorded without it, see Amendment 5)*. An edit whose turn is not known is marked as an agent's and undone with all of the agent's or by itself, like those of an agent in another program. Undoing a **set of entries** in one step is built (`revertAll:`, the operation `revert-entries`), as a Beamtalk message first and a button second, since operations are Beamtalk messages (ADR 0040):

```beamtalk
Workspace changes select: [:e | e isAgent]
Workspace changes revert: anEntry
Workspace changes revertAll: (Workspace changes select: [:e | e isAgent])
```

 A turn is one way to name the set. "Every agent edit since this entry" is another, which works for an agent in another program and needs no token. It is not a loop over `revert:`, which would undo the wrong edit when someone has edited the method since. Its rules:

| Situation | Undoing the set |
|---|---|
| The agent edited a method several times | Restores the body from before the first of them |
| Someone edited the method after the agent | Leaves that method alone and says so |
| The set created, removed or renamed something | Reverses that too, unless someone has edited inside it since; then leaves it and says so |
| The set redefined an existing class, such as adding a field | Restores the earlier definition. BT-6905 settles what happens to later edits and to the values in live objects |
| The edits were saved, all or some | Refuses the whole set, names the saved ones and points to Git; the unsaved ones can still be undone one by one. A turn: undoes the unsaved ones and names the others (Amendment 5) |
| The turn is still running | Refuses until it is stopped |
| The workspace restarted | Unsaved edits are already gone; nothing to undo |
| The undo itself | Retires the entries it reverses and records no new one |

- **Undo restores code, not state.** Money moved between accounts stays moved, and the screen says so.
- **An edit made from an out-of-date copy is refused.** With two editors side by side this is routine. `save-method` takes an optional version of the method the edit started from (`base_version`), a value that every read and every save returns. The IDE always sends it. `beamtalk-mcp` answers it from `read_method` and takes it in `save_method`; an agent that leaves it out still replaces what runs, and is told so. Requiring it comes with the token (Phase 2c). A mismatch is refused, and the screen shows what changed. This holds for editing operations; code that compiles a method itself sends no version.
- **An agent working through MCP from another program** has no turns. Its edits are marked as an agent's and can be undone as a set by where they start in the ChangeLog. That includes what it changes by evaluating code, such as `Account compile:source:`.
- **A large change is sorted by how much thought it needs, not by file:** what to read first, identical edits shown once with a check that nothing else changed, and tests. Only what the IDE has verified is shown as "checked". What the agent says it looked at and left alone is shown as the agent's statement.

### 5. Three places to connect

| | This machine | A development server | A deployed system |
|---|---|---|---|
| Read code and senders, inspect objects | Yes | Yes | Yes |
| Change or run code, run tests | Yes | Yes | No |
| Save and commit | Yes | Yes | No |
| Open in VS Code | Yes, the whole project | No | No |
| Hosted agent | Yes | Not yet *(provisional: on the server, once there is a token)* | No |

- **A deployed system is look-only in this IDE**, enforced by the front with a `read` grant for everyone. A release could allow more (`run-entry` always works, and `include-compiler` allows edits), but not undo or saving, so the IDE does not offer it.
- **It is reachable only if it was built for it.** The front needs `[release] console = true`, which is off by default, and cannot attach to a node with a long name or TLS distribution.
- **Deployed systems carry their source.** A release holds no `.bt` files and no compiler, but its classes still answer their method source and comments, and the senders index works. This was checked by evaluating in a real release while drafting. It also means that whoever may connect can read the code.
- **No hosted agent there.** It would put a third-party program on a production host, reading live data that other people can influence. That needs real confinement first, such as a separate account.
- **Choosing a system opens that system's own front.** ADR 0097's rule of one front per workspace stands: the list holds fronts, and no front changes target. The desktop app already keeps such a list for local workspaces. A browser gets one only from a front's configuration.
- **VS Code owns files; the IDE owns the live system.** There is one top-level "Open in VS Code". Saving and committing also work in the IDE, because a remote person has nothing else.
- **Push is needed and decided separately.** A remote person's commits stay on the server without it. Whose Git credentials and whose name are used on a server deserves its own decision.

### 6. One person at first

The first version is for one person per workspace. ADR 0091's shared use keeps working for the IDE itself.

- **Hosting an agent is off by default**, and the operator turns it on in the front's configuration. The first version is for a front without OIDC that only its own machine can reach. With OIDC it stays off and cannot be turned on: any other Owner can run code as the same OS account and so could reach the agent's sign-in. An Observer never gets an agent.
- **Later, on a server** *(provisional)*: the operator turns it on for a front with OIDC and names who may use it. That needs the token (Decision 3) and a way to sign the agent in from a browser. A front reachable from outside the machine must use OIDC, so a remote person has no hosted agent until then; `beamtalk-mcp --remote` (ADR 0165) serves those with SSH access.
- **Conversations are kept on the front's host** *(after the first version, which keeps them in memory)*, with access for its OS account only, and outside the project so that they cannot be committed by accident. The person can delete one. The ChangeLog stores a turn's id and who asked, not the conversation. *Built (BT-7342):* one file for each conversation, in `ide-conversations` in the workspace's own directory under the Beamtalk home, the latest 50. They go with the workspace. A file has what the panel showed and the id of Claude Code's session. **Why not only Claude Code's transcript:** its form is not documented and can change with any version, and it holds no refused steps or errors in the words of the panel. It stays what the agent remembers by, so nothing of that is copied, and going on with a conversation needs it. Claude Code deletes it after 30 days unless told otherwise; then the conversation can still be read, the next question is answered with a sentence that says so, and the one after it starts with an empty memory. Deleting a conversation in the panel leaves Claude Code's transcript alone, and the panel says so. A conversation that is opened again starts in Ask, like a new one, and keeps the mark of Amendment 1. Only one is open at a time. A second front of the same account on the same workspace lists the same conversations. If both go on with the same one, it is two from then on, each in a file of its own. (Nothing locks a file, so if both write within the same few milliseconds, the turn of one can be missing.) Both can still have the same session of Claude Code, so the mark of Amendment 1 is also written down for the session, in a file that is only added to: a server that one of them uses counts for the other from its next call on, before or after they became two. That file stays when a conversation is deleted. It has the names of servers only.
- **A person can send pictures with a question** (BT-7342): up to 5, each of 3.75 MB at most, which is 5 MB as it is sent, the least that a provider takes. The front reads the kind from the first bytes, whatever the file is called, so a key named `key.png` doesn't go, nor does a file with a name that is closed to the agent (`deny_read`). No side has more than 8000 pixels, as the provider refuses such a picture and then every later question of the conversation. They are in the front's memory until the question is sent, never in a file or a log of it, and a kept conversation has only their number. The agent gets no tool for this: it can't choose a file to send. It needs `agents` 0.4.0.

### 7. Code is shown well everywhere

Reading code is most of what this IDE is for, so this is a requirement on every place that shows it: class pages, search, diffs, the conversation and the inspector.

- **One formatter.** Code is laid out by the compiler's formatter at the project's `[format] line-length`. An edited method, a new class and a changed definition are recorded as `beamtalk fmt` would write them (BT-7486), and a flush leaves a formatted file formatted. The IDE never lays out code itself; on a deployed system it shows the stored source, which was formatted before it was built.
- **Nothing is cut off.** A line too long for the screen wraps under its own indent, with no sideways scrolling, on a phone either. Wrapping is display only: copied code is the original text.
- **One authority for colour.** There are four sets of rules today: the TextMate grammar (VS Code and the GitHub extension), a regex list (`bt_highlight.js`), a scanner in the documentation generator (`commands/doc/highlighter.rs`), and the REPL, which uses the compiler's lexer. The lexer is the authority. The new screen adds no fifth: the browser uses `bt_highlight.js` for both editing and display, so it works on a deployed system without a compiler, and a shared fixture checks it and the TextMate grammar (`docs/development/architecture-principles.md`, Duplication). The fixture is source with the expected ranges and classes, generated from the lexer with one table from token kind to class. The tokenizer moves to a module without CodeMirror imports, so that the VS Code extension's test runner can check both. The documentation generator uses the lexer directly.
- **Links come from the compiler, not from colour.** A regular expression cannot tell that `at:put:` is one selector. Link ranges come with the source from the index that answers senders and implementors; on a deployed system only what the stored index resolves is a link, and the rest is plain code.
- **Diffs are code.** Their links work like those on a class page. Added and removed lines keep their colouring, and carry a `+` or `-` as well as a background colour.

### 8. Built inside the existing app; it replaces the old screens first, and they are deleted later

*Amended on 2026-12-28 by the owner (BT-7339). The first version wanted the switch and the deletion in one change, once six conditions held.*

The new screens live in `editors/liveview` at their own address (`/next`), with their own components and stylesheet. They share the connection, session, sign-in and facade code with the old ones. There is no `liveview-v2` directory.

**Step 1, now: the switch.** `/` leads to the new screens, and the old ones move to `/classic`, with a link each way. The old ones get bug fixes only. Waiting for the last of the six conditions kept the better screens from people who open the IDE without knowing about `/next`, and nothing is lost by switching while the old screens are one click away.

- **`/next` is the address that stays in the browser's bar; `/` is a redirect to it**, which carries a query along. Every place in the new screens has an address under `/next`, and these are in use: in links people copied, in bookmarks, in open tabs, and in what `beamtalk ide` and the desktop app open. Moving them all to `/` would need a redirect for each, in return for a shorter address, and would mix the names of places with `/classic`, `/oidc`, `/readiness` and the files of the page. One redirect in the other direction does the same for people.
- **The redirect is a temporary one (302).** Browsers keep a permanent one, and tomorrow an IDE of an older version may answer at the same `localhost:4000`, with the old screens at `/`.
- What `/next` still lacks and people need is added next. It is for browsing, trying and reviewing, with an agent for the edits, so it does not get every editing feature of the old screens.

**Step 2: the deletion.** *Amended on 2026-12-29: the owner decided it (BT-7459), with the dropped rows of the tables below. `/classic` leads to `/next`.* The first version of this decision wanted, before the old screens, their tests and their styles are deleted, that:

1. Every operation in the facade's `@ops` list is reachable from the new screens, or is listed as dropped with a reason.
2. An Observer can use them, and sees nothing they cannot do.
3. They work with no agent installed.
4. They work with only a browser, from edit to commit, and to push once that exists.
5. The behaviour the old screens' tests cover is covered for the new ones, or listed as dropped.
6. The owner no longer needs the old ones and says so.

The desktop app loads the same page; its only addition is the question when a window closes during a turn (Phase 3c).

#### What the old screens have, and where it is now

As of 2026-12-28 (BT-7339), for conditions 1 and 5. "Yes" means that the new screens do it and that a test covers it. The names in the first table are those of `@ops`.

| Operation | In the new screens |
|---|---|
| `send_message` | Yes, and only there: a message to the object on the page, which may have no name (BT-7578) |
| `lend` | Yes, and only there: an object that goes along with a question to the agent (BT-7371) |
| `eval`, `interrupt`, `statements`, `inspect`, `bindings`, `name_term`, `subscribe_bindings`, `subscribe_object`, `unsubscribe_object` | Yes: the Workspace panel and the pages of objects |
| `supervision`, `kill`, `subscribe_transcript` | Yes: Inspector |
| `running`, `running_system` | Yes, and only there: what runs, as a tree, in the Inspector ([Amendment 7](#amendment-7-the-inspector-is-one-list-and-an-overview-2026-12-31-bt-7572)). `running_system` took the place of `processes_system` |
| `actors` | Yes: Inspector, with a workspace that is too old for `running` |
| `processes` | Yes: Tests asks it which supervisors run |
| `pid_stats` | Yes: memory and reductions on an actor's page; its state and waiting messages were there from `actors` |
| `crashes`, `subscribe_crashes` | Yes, and only there: the actors that ended with an error, in the Inspector (BT-7386) |
| `nodes` | **Dropped:** the processes of other connected nodes. Decision 5 gives each system its own front |
| `browse_classes`, `browse_protocols`, `browse_categories`, `browse_class_definition`, `browse_method_source`, `browse_native_source`, `symbols`, `subscribe_classes` | Yes: Code and *Go to anything* |
| `browse_type_aliases`, `browse_alias_source` | Yes: in the list, in the package they are from, and a page for each |
| `packages` | Yes, and only there: the page of a package (BT-7367) |
| `browse_native_modules`, `browse_native_module_source`, `callers_of_native_module` | Yes: in the list, in the package they are from, and a page for each, with its callers |
| `conforming_classes` | Yes: on the protocol's page |
| `type_users` | Yes: on the page of a type alias, as the methods and fields whose types name it. Only the new screens have it (BT-7360) |
| `required_methods` | Not called, not missing: the protocol's page lists them as its methods |
| `senders`, `implementors`, `keyword_selector`, `hover`, `complete`, `diagnostics` | Yes: beside a method, and in every box that takes code |
| `save`, `new_class`, `remove_method`, `remove_class`, `rename_class`, `rename_method` | Yes: Code |
| `save_section` | **Dropped:** creating and renaming the sections of a class. An agent or an editor does it; the sections are shown |
| `save_native_source` | **Dropped:** editing Erlang source, for the same reason; the source is shown |
| `changes`, `revert`, `revert_entries`, `flush`, `project`, `reload`, `git_status`, `git_diff`, `git_log`, `git_stage`, `git_unstage`, `git_commit`, `git_revert_file`, and `git_branch`, `git_new_branch` and `git_push` (BT-7484) | Yes: Changes |
| `autoflush` | Yes: Changes says whether it is on. Setting it is `Workspace autoflush: true` on both screens |
| `reload_findings`, `subscribe_reload_check` | Yes: *Callers to check* under Changes, and on the method itself |
| `list_tests`, `run_tests`, `cancel_tests`, `load_tests` | Yes: Tests |

| What the tests of the old screens cover | In the new screens |
|---|---|
| Signing in and out, roles, what an Observer is refused | Yes, by the same code |
| A session for each tab, taken up again after a reload; a lost workspace and *Reconnect* | Yes |
| Class tree, filter by name, by origin and by category | Yes: by package, and in it by folder, as a tree or from A to Z, with one filter over all. **Dropped:** the view by category |
| Methods by protocol or by section, instance and class side | Yes: under the sections where the source has them, else under protocols, both sides on one page. **Dropped:** the switch between the two |
| Badges for `sealed`, `abstract`, `typed`, `native`, the package, and methods that are not on disk | The definition says the first three, the title names the Erlang module and the package, and Changes lists what is not on disk. **Dropped:** the badges |
| Methods that the compiler wrote; documentation of classes and methods | Yes |
| Editing a method: warnings, errors, a dirty mark, text kept when one leaves, a conflict with a newer version, Ctrl-S | Yes |
| Editor tabs, several classes open at once | **Dropped:** every place has an address, so the browser's tabs, back and bookmarks do this, and typed text is kept |
| Editing a class's definition in place | **Dropped:** no further editing features; it can be evaluated in the Workspace panel |
| New class, rename and remove, with the checks of names and the questions before | Yes |
| ⌘-click on names, senders and implementors, search over classes and selectors | Yes |
| *Do it*, *Print it*, *Inspect it* on a selection | One way to run: each statement has its result below it, and a result that is an object leads to its page. **Dropped:** running a selection, and results inside the text |
| The REPL tab: history, results in a list, Stop, statements that wait | Yes: the Workspace panel, and in it `:help`, `:test`, `:sync`, `:bindings` and `:clear` *(amended 2026-12-29, BT-7358: the first version dropped the commands because the pages do this. The pages stay, but the owner uses the box like the terminal and wants the same words to work in it. The workspace says what a command means, for the terminal too. The commands that ask before they change something are not in the box yet)* |
| Transcript, bindings, running actors, process tree | Yes: Inspector, in one list (Amendment 7). **Dropped:** the process tree as a page |
| Inspector: following references and back, sending a message, stopping an actor, children of a supervisor, live values | Yes. **Dropped:** freezing it, and the flash of a value that changed |
| Inspector windows that float, are dragged and stacked | **Dropped:** a second browser tab shows a second object |
| Changes: differences, undo, saving, conflicts, what deletes or renames a file is confirmed apart, a list that was cut | Yes |
| Git: status, differences, staging, commit, log, taking a file back with its questions | Yes. **Dropped:** how far the branch is ahead or behind; there is no push yet either |
| Tests: finding, running all or one class, Stop, loading, failures with links | Yes. **Dropped:** the filter by origin on the list of tests |
| Theme, accent, density, fonts, dragged and hidden panels | Light and dark follow the system, and the panel beside the page folds. **Dropped:** the rest |
| Replies with an unexpected shape, crafted events, lost messages | Yes, for the new screens' own events |

There is no push yet (condition 4); the old screens had none either.

### What the trial answered

The details are in [the evidence file](0169-agent-trial-evidence.md). All of it holds for Claude Code only; the questions have to be asked again for Codex.

1. **Can the agent be kept from editing files itself?** Yes, with an allow-list of its own tools. Evaluated code can still write files.
2. **Does it try again** after a refusal that says approval is needed? No, it needs a message. So Ask asks before the call instead of refusing it (Decision 3).
3. **Can it be signed in on a server from a browser?** Open: it signs in through a terminal (BT-6903). The first version uses the sign-in the person already has on their machine.
4. **Does it accept `beamtalk-mcp` from the host, and only that one?** Yes, with both settings in Decision 2.
5. **How should the agent and the person share names like `alice`?** `Workspace bind:as:` works, with names the front makes unique and removes afterwards. Not in the first version. *Built differently (BT-7371):* the front lends one object by a name of its own, see [Amendment 4](#amendment-4-a-live-object-goes-along-2026-12-29-bt-7371).

**When to stop.** If the restriction to `change` or the allow-list of tools stops holding for an agent, that agent is no longer offered. If that leaves none, Decision 2 is reconsidered against alternatives B and D.

## Prior Art

| System | What it does | What we take |
|---|---|---|
| **Pharo** | [PharoAgent](https://awesome.ecosyste.ms/projects/github.com%2Fpharo-llm%2Fpharo-agent) and [Evref-BL's MCP server](https://github.com/Evref-BL/mcp) let outside agents evaluate and compile in a live image; the latter works through Pharo's own tools, including the Epicea change log. | Agents should go through the system's own tools and change log. We found no undo for an agent's edits built on Epicea; Decision 4 is that step. |
| **Tidewave** (Elixir) | An [MCP server inside a running Phoenix app](https://readme.hex.pm/tidewave/0.8.3) that lets an agent evaluate code there. | Confirms the value of running-system tools. We found no per-method edits or list to undo. |
| **Zed** | [Hosts outside agents](https://zed.dev/docs/ai/external-agents) over ACP, each with its own sign-in. | The hosting model. Zed's agents edit files; ours edit a running system. |
| **Livebook** | Attaches to a running node from its own node. | Already our topology (ADR 0091). |
| **Smalltalk browsers** | Senders, implementors, inspectors, everything live. | Kept, as links instead of panes. |

For the Elixir side, [`ex_mcp`](https://hexdocs.pm/ex_mcp/acp_guide.html) starts and talks to several agents over ACP; the trial ran it once. [`managoat_acp`](https://hexdocs.pm/managoat_acp/readme.html) handles the protocol and leaves starting the agent to the application; we have only read its documentation. Neither is used (Alternatives, "ACP from Elixir").

## User Impact

- **Newcomer:** can ask in words and is shown real code and real objects in reply. The risk is learning to ask rather than learning the language, so answers link to the code they are about. "Live but not saved" is a new idea for someone used to files, so the unsaved count is always visible.
- **Smalltalk developer:** keeps browsing, inspecting and changing a live system, in fewer windows. They will miss several browsers side by side; back, forward and links are the replacement, and that is a real loss for some work.
- **Erlang/Elixir developer:** gets ordinary OTP pieces: a supervised process per conversation, no agent code in the workspace node, processes still visible in `observer`. They will find a second language runtime in a Phoenix application, which is unusual, and errors of the agent that start in Beamtalk code.
- **Operator:** decides whether an agent may run at all and which program it is. They need to know that people who can connect can read the source, and that a hosted agent is a third-party program running as that account.
- **Tooling developer:** one operation table with clearer classes, one formatter and one authority for colour.

## Steelman Analysis

### A: Restyle today's IDE and leave agents outside
- **Newcomer:** "I can see all the tools at once. A chat box tells me nothing about what is possible."
- **Smalltalk developer:** "Panes side by side are how you understand a live system. You are trading that for a chat window."
- **Operator:** "No third-party process on my server and no new permission model. That is the safest version."
- **Why not:** it improves a kind of tool VS Code already covers, and leaves the one thing only Beamtalk can offer unbuilt. Its best part, the calm code view, is this ADR's first step.

### B: Build our own agent on a model API
- **Newcomer:** "It works the moment I open it, with nothing to install."
- **Language designer:** "Only our own agent could be shaped around messages and live objects, with no file tools to get around the ChangeLog."
- **Operator:** "One program I can audit, instead of whichever agent each person prefers."
- **Why not:** we would own keys, costs and quality, and compete with products that improve monthly. The containment argument is the strongest one against this ADR, which is why the trial can reopen it.

### C: Leave the agent where it is and add only the review
- **BEAM veteran:** "The MCP server exists. Show me the agent's edits with undo and you have most of the value for a tenth of the work."
- **Smalltalk developer:** "The change list is the Smalltalk part. The chat is not."
- **Operator:** "Nothing new runs on my server."
- **Why not:** it does not serve someone with only a browser, and a turn cannot carry what the person is looking at. But it is a real product, and Phases 1, 2a and 2b deliver it without the trial.

### D: Run the agent on the person's own computer, connected to the front
- **Operator:** "The agent never holds the workspace's cookie and never runs on my server. This is the one arrangement where a grant is a real boundary."
- **BEAM veteran:** "The front already authenticates people and limits operations. Let it offer MCP and you need no agent hosting."
- **Why not first:** it needs something installed on the person's computer, and leaves the conversation in another program. It is the best answer for shared and deployed systems, and the first thing to look at if hosting disappoints.

### E: Speak ACP to any agent, from Elixir
This was Decision 2 until 2026-12-27.
- **Newcomer:** "I pay for another agent. An IDE that takes only Claude Code is not for me."
- **BEAM veteran:** "An open protocol and a small Elixir client, instead of a whole language runtime inside my web server and one more package to release first."
- **Tooling developer:** "Every agent that learns ACP works without a line from you. A backend for each agent is work without end."
- **Why not:** the protocol does not cover what matters most here. How to limit the tools, leave out settings and shut out other servers differs per agent, so each needs its own code and its own trial anyway. The trial covered one agent, Claude Code. Claude Code speaks ACP only through an adapter, one more program to install. The argument is still strong, and if more agents are wanted than the package has backends, this is reopened.

### Tension points
- E reaches more agents; the chosen way reaches one now and perhaps two, with code that is already in use. The person who uses neither loses.
- Operators prefer A or D; people who write code with agents prefer hosting. No agent on deployed systems and none on shared fronts by default are the compromise.
- B and D contain better, and C is cheaper. The phases are ordered so that stopping after Phase 2b still leaves C.

## Alternatives Considered

### Do nothing
Agents keep working through MCP from other programs, and the cockpit stays. Rejected because people already work this way and cannot easily see, try or undo what the agent did.

### A separate `editors/liveview-v2` app
Rejected. The connection, session, permission and sign-in code would be copied, and the Docker image, release, CI and desktop app all point at `editors/liveview`.

### Two products: an agent view and a classic view
Rejected. Two sets of screens to maintain, and the person would have to choose before knowing what they need. One screen with the conversation hidden does the same job.

### ACP from Elixir
The front speaks ACP with an Elixir library or a small client of its own. Rejected for now; see steelman E. It can come back beside `beamtalk-agents`: the panel sees messages, steps and an end, not which protocol they came through.

### Claude Code's stream-JSON straight from Elixir
No ACP and no second runtime: the front takes only the Erlang client of `beamtalk-exec` and reads the agent's messages itself. This is the strongest alternative for one agent. Rejected because it writes again, in another language, about a thousand lines that `beamtalk-agents` already has and that follow a program which changes every few weeks. The factory needs those lines either way.

### A Beamtalk VM of its own for the agent
The front starts `beamtalk-agents` as a child program and talks to it over standard input and output, or as a third node. As a child it needs no distribution and ends with the front, and a failing runtime could not hurt the front. The front would start it, so it is nothing extra for the person either. A try of about 25 lines around `ClaudeBackend`, built with `beamtalk build --escript`, was 3.7 MB, took 1.06 s to start and 119 MB of memory, against 0.65 s and 24 MB inside the front, and left nothing behind after `kill -9` ([evidence](0169-agent-trial-evidence.md) §10). What speaks against it is the memory, a protocol of its own between the two for messages, questions and answers, and one more process to watch on every platform. What speaks for it is that a failing runtime could not take the front down. The chosen way stands if it passes the gate in Decision 2. **If it does not, the child program is the way out**, and the code of the package stays the same.

### Run the agent in the workspace node
The runtime is already there. Rejected because the agent would share the node with the person's program: a crash or a restart there would end the conversation. It is not safer in the front: evaluated code can reach that too (Decision 3).

### A terminal in the page, running the agent's own command line
It needs no ACP and solves sign-in, and review and undo would still work. Rejected as the design because the conversation could not link to code or carry what the person is looking at. It remains a fallback for signing in.

### `beamtalk-mcp --remote` over SSH (ADR 0165)
Already available: a local agent with a remote workspace. It needs SSH access, which someone with only a browser does not have. Unaffected by this ADR.

### Keep `read` / `execute` and ask only in the IDE
Simpler, and as honest about containment. Rejected because withholding saving is the one distinction people care about, and it would then exist only on one screen.

## Consequences

### Positive
- The IDE does something VS Code and file-based agents do not: try, keep or undo a change on a running system.
- `save` as its own class helps every client, not only agents.
- Refusing an edit made from an out-of-date copy protects two people as much as a person and an agent.
- What is needed with only a browser also works locally.

### Negative
- **The questions in Ask can be mistaken for a sandbox.** They are not one: code that was allowed can do anything the person can. And someone who is asked often stops reading.
- **Code and live values go to the agent's model provider**, and so does any file the agent reads. Its own tools stay in the project; code it evaluates can read any. Only fields a class declares secret are redacted. On a shared server, the front should run under an account that holds nothing else of value.
- **A running system contains text other people wrote.** An agent that reads it can be misled by it (prompt injection). In Auto it can then run any command as the person, and in Ask any that the person allows.
- **The front is already the most sensitive program** (`docs/security/threat-model.md`), and now it starts third-party programs. The threat model must be updated before the panel of Phase 3a is merged.
- **Only Claude Code at first, then Codex.** Gemini, Copilot, OpenCode and others that speak ACP are not available in the IDE. They still work beside it, through `beamtalk-mcp`.
- **The front runs a second language runtime** once an agent is used: about 1 to 1.5 seconds, 26 MB and some twenty processes in the trials. A fault that brings down the VM now takes the front with it. The front and the installed Beamtalk must have the same version number, so both are updated together.
- We depend on Claude Code's own command-line protocol, which is only partly documented, and on settings that a new version may change. A change in `agents` means a release there before the front can use it.
- **In Auto nothing is asked.** A wrong change is live at once and undone afterwards, and what the changed code did to objects stays done.
- A hosted agent costs memory, tokens and test runs, and can loop. Limits are the operator's.
- The front's packages grow by the runtime, the standard library and `agents`, about 8.5 MB unpacked. In a release, the IDE's archives and the desktop app wait for the Linux build that compiles them, about 12 minutes.
- Two sets of screens exist until the old ones are deleted. If the list in Decision 8 is not kept to, both stay.
- Fewer things are visible at once than today.
- People who turned autoflush on will find that a hosted agent's edits wait for a save, and that their own wait too until those are saved or undone.

### Neutral
- ADR 0091's roles stay.
- The VS Code extension is unaffected.
- The agent's evaluations and test runs are not in the ChangeLog, which records edits. The conversation shows them.

## Implementation

| Phase | What | Components | Tests | Size |
|---|---|---|---|---|
| **0. Trial** | One agent, one conversation, `beamtalk-mcp`, the bank example. Answers the five questions. On a branch, never merged; findings go in the evidence file. | LiveView | None kept | M |
| **1. Code view** | `/next` with Code, Objects and Changes, no agent. Decision 7. Undo in Changes waits for BT-6898, and is not offered for a redefined class until BT-6905. | LiveView, colour fixture | LiveView suite, grammar tests | L |
| **2a. Access and edits** | Split `execute`; an access option in `beamtalk-mcp`, and its whole connection marked as an agent's; MCP tools off `eval`; refuse out-of-date edits; autoflush stops while entries made without `save` wait; BT-6912 fixed, and a save lists what it left out; one save can write a rename or a removal together with other edits of the same file; undo retires what it reverses. | Op table, workspace, MCP, facade, protocol and parity docs | EUnit, facade parity, MCP, REPL protocol | L |
| **2b. Undo a set** | Undo a set of ChangeLog entries by the rules in Decision 4. BT-6898 and BT-6905 are fixed first. | Workspace, stdlib, facade | EUnit, BUnit, MCP | M |
| **3a. First agent** | Claude Code on the person's own machine, off by default, with Ask and Auto. In order: `agents` can pass the tool list and hand over questions; the runtime in the front, and the gate in Decision 2; the agent's connection, with the end of its evaluation when it is stopped, the questions and the longest time of a turn; the threat model; the panel, to ask, watch the steps, answer and stop. | `beamtalk-agents`, LiveView, desktop, packaging, workspace, MCP | LiveView suite with a stand-in for `claude`; EUnit for the interrupted evaluation; MCP unit test for the tools that only read; end to end with a real workspace and `beamtalk-mcp`: a stop, an ordinary end of the front, `kill -9` | L |
| **2c. Turns** | Turn on ChangeLog entries, undo a turn (Amendment 5, BT-7372). Then token and person. | Workspace, MCP, facade, LiveView | EUnit, BUnit, MCP | L |
| **3c. More than the first version** | Conversations kept, limits, what the person is looking at goes along with a turn, the desktop app's question before a window closes during a turn, Codex. | LiveView, desktop | LiveView suite | L |
| **3b. Review** | A large change sorted by thought needed. | LiveView | LiveView suite | M |
| **4. Remote** | Agent sign-in from the browser, the list of systems, and push once decided. | LiveView, desktop, workspace | LiveView, desktop | M |
| **5. Switch** | `/` leads to `/next`, and so does `/classic` (BT-7339, BT-7459). The old screens are deleted. | LiveView | Whole suite | M |

**Where it stands** (2026-12-28): Phase 0 is done for Claude Code, and 1, 2a, 2b and 3a are built (BT-7274 was the last part of 2a, BT-7277 is 3a). Of the gate in Decision 2, whole sessions in a built release on Linux and on macOS and the reload in the workspace are done ([evidence](0169-agent-trial-evidence.md) §12), and a whole session in the desktop app is done on Linux with a stand-in for Claude Code (§13 there), not yet on a Mac. Of 3c, the desktop app's question before a window closes is built (BT-7338). Of 2c, the turn on an entry and its undo are built (BT-7372, Amendment 5); the token and what depends on it are not. The others have not begun. **Phase 3a now comes before 2c**, since the questions go through Claude Code and need no token; it needs the parts of 2a named in Decision 3 and nothing of 2c. 2c is needed before anyone but the owner of the machine gets an agent, so also before the agent parts of 4. Phase 3b needs 2b but not 3a.

## Migration Path

- **People using the IDE:** since the switch the IDE opens with the new screens, and every address under `/next` stays as it was. A bookmark of `/` or `/classic` leads to them too. Nothing changes for a workspace that never turned autoflush on, which is the default. Where it is on, a person's edits still go to disk, as do those of an agent in another program. A hosted agent's wait, and everything made after them waits too.
- **Protocol clients:** a grant of `execute` keeps its meaning. A client that reads access classes from the operation table must accept `change` and `save`; the protocol documentation and its generated table change in the same commit.
- **ChangeLogs on disk:** entries without a turn or person stay valid and show as "unknown".

## Amendment 1: The person's own MCP servers (2026-12-28, BT-7343)

**Status:** Accepted (2026-12-28). The owner decided the four rules in "What is decided"; the rest is how they are carried out. Rule 3 came after a review of the first draft, which had only a warning in its place.

### Why

Decision 2 gives the agent `beamtalk-mcp` and nothing else. So "look at BT-1234 and show me where that happens in the running system" cannot be asked in the IDE: the person has to open the issue elsewhere and paste it. Their own Claude Code in the terminal can already read it, through an MCP server they set up and signed in to.

### What is decided

1. **The person names each server**, by the name it has in their own Claude Code:

   ```toml
   [agent]
   provider = "claude"
   mcp = ["linear", "github"]
   ```

   Nothing is on by default, and nothing is taken from files of the project.
2. **Reading and writing are apart.** In Ask, both are a question. In Auto, a tool that only reads runs without one, and a tool that writes still asks. That is stricter than for the workspace's own tools: what the agent changes there can be undone, and an issue that was closed or a comment that was sent cannot. Whether a tool only reads is the server's own word (`readOnlyHint`); a tool that doesn't say so counts as writing.
3. **After such a server was used, Auto asks before it runs code or changes anything**, for the rest of the conversation, with *allow for this turn* as in Ask. Where no such server was used, Auto stays as it is.
4. **It is visible.** Each step names the server and shows what was sent and what came back. The panel says which servers are connected, and which are not and why.

### How

- **Remote servers only, at first** (`http` and `sse` in Claude Code's words). Linear and GitHub both offer one. A server that is a program on the machine would start in the project's directory, where a relative path or `npx` can pick up code of the project; it could read files with keys past the rules of BT-7344; it would miss the variables of the person's shell; and it could be `beamtalk-mcp` under another name, with `save`. Each needs an answer of its own, so such a server is refused with a sentence. The same goes for an address on this machine, behind which such a program can stand (a name that only resolves to it isn't caught), and for one that isn't `https`, which would send a key in the open. No files of the project come in through a remote one.
- **The front reads the definition itself, and hands over only that one.** Claude Code has no switch for "these servers of mine and no others": `--strict-mcp-config` leaves out all that are set up, and without it all of them come, the project's and the account's included (§1, §4 and §7 of the [evidence](0169-agent-trial-evidence.md)). So strict stays on, and the front adds the named definitions to `--mcp-config`. It looks where `claude mcp add` writes, in `.claude.json` in the person's home (or `CLAUDE_CONFIG_DIR`): first what they added for this project directory, then for the root of its git repository, then what they added for all. It never reads `.mcp.json`, so a project's server of the same name counts in the terminal and not here. That a server is switched off for the terminal doesn't matter either: naming it here is the choice. Because one name can stand for different definitions, the panel shows each server's address.
- **The name** has letters, digits, `-` and single `_`, with no `_` at either end, and is neither `beamtalk` nor one that Claude Code keeps for itself. A tool is called `mcp__<server>__<tool>`, so a server `beamtalk__x` would otherwise count as ours.
- **What else is refused, with a sentence in the panel:** a server that isn't in that file, a definition with `${` (Claude Code would fill it in from an environment that the front keeps short on purpose), and one with `headersHelper`, a command that fetches a key. The connectors of a claude.ai account are in no file; the server can be added with `claude mcp add` instead. A refused server doesn't stop the agent.
- **Sign-in stays with Claude Code.** Its documentation says to sign in on the same machine before a run like ours (`claude mcp login <name>`), and that sign-ins are kept for each endpoint. So one from the terminal should hold here. *To be seen with a real account.*
- **Connected or not.** At its start Claude Code gives each server's name and state. The panel shows *connected*, *not signed in* with that command, *still connecting* or *failed*. Only a failed `beamtalk` ends the agent; today any failed server does. Any server or tool that is neither ours nor of a named server still ends it.
- **Keys.** A key can be in a definition's `headers` or in its address. The front sends neither to the page, the log or the workspace: the panel shows the scheme and host of the address, and a failure by its kind, not in the server's words. The file holds more than the servers, so an error in reading it is never shown with its content. `beamtalk-agents` writes the definitions to a private file, deletes it afterwards, and leaves them out of its status and crash reports. It removes values of `headers` from error texts, but not keys in an address, so the front does that. A test looks for a made-up key in all of these places, also after a forced crash. Evaluated code can still read all of it, from the person's file or from the front, as Decision 3 says of every secret of this account.
- **Which tools only read** is not in the question that Claude Code asks the front, nor in what it says at the start. It lists each server's tools with that mark on request (`mcpServerStatus()` in its SDK). `beamtalk-agents` makes that request since 0.4.0. So there were two steps, both built:
  1. Without it, every tool of a named server asks, in Auto too. That needs no new version of `agents` and is stricter than decided, never looser.
  2. With a new version of `agents`, a tool marked as reading runs freely in Auto. `agents` passes on names, states and marks only, as the answer also holds the definitions. A tool without a mark, or one that appears later, counts as writing. The front asks at the start of each turn, and again while a server is still connecting.
- **A question about such a tool** shows the server, the tool and all of its input. *Allow for this turn* covers that one tool of that one server. **Switching to Auto answers no open question** (since 2026-12-30, Decision 3; it answered those that Auto would not ask).
- **When Auto starts to ask.** The conversation gets a mark when the front *allows* a call to a named server, not when the answer comes, so nothing can run in between. **Setting it also ends every *allow for this turn* given before, for whatever tool and in both modes,** and so does the first use of each further server: what was allowed was allowed without that server's texts. The person can allow it again, and the question then names the servers used so far. ([Amendment 6](#amendment-6-files-saving-commits-and-pushes-2026-12-30-bt-7490) has an exception for a server that the person trusts.) From then on, whatever needs a question in Ask needs one in Auto: evaluating, editing, loading, testing, undoing, and a tool that the front does not know. The workspace's reading tools stay free, and so do the server's own (rule 2). *Allow for this turn* counts for one turn, as in Ask.
  - **For the conversation, not for the turn,** because the text stays in the agent's memory, also after Claude Code has summed it up. The mark stays when the program is ended and resumed, when the model changes, and when the server is taken off the list. Only a new conversation is without it. A conversation that is kept has the mark in its file, written before the call is allowed, and has it again when it is opened (BT-7342). One whose mark is unknown counts as marked.
  - **The panel says why in one line,** once in a conversation, when the mark is set in Auto or Auto is chosen after it: "linear's texts can mislead, so Auto asks now." Each question names every server that was used. The usual sentence at Auto, that nobody asks first, would be wrong there and is left out.
- **A change of the list or of a definition counts from the next question on.** Both are read before each question, and if they differ, the idle program ends and the conversation goes on in a new one, as with another model (BT-7341). What a server said before stays in the conversation.
- **Their descriptions are loaded when they are needed** (added on 2026-12-30, BT-7489). With a named server the agent also has Claude Code's `ToolSearch`; without that, Claude Code loads the description of every tool at the start, and Linear's alone took 219,000 tokens. The search only reads descriptions, so the front allows it without a question. The workspace's own tools are marked `alwaysLoad` and stay loaded; Claude Code before 2.1.121 doesn't know the mark and looks them up, too. Claude Code also holds back the four tools of the to-do list then, and has no documented way to keep them, so the agent is told to look them up for a task of several steps. It can forget to, and then the panel shows no list.
- **Only tools.** A server can also offer prompts, which a person calls by typing `/mcp__linear__…` or `/linear:…`; the text then comes in with no question to the front, so with no mark. In the same way `@linear:…` can bring in one of its resources. The front refuses a question that begins like the first two, or that has the third with the name of such a server in it, with a sentence. What Claude Code offers for a server's resources and skills is not in `--tools`, so the agent has none of it, and a server that asks the person something in the middle of a call is declined. A result of more than 50,000 characters goes to a file outside the project, which the agent then can't read; it has to ask for less.

### What this does to the argument of Decision 3

Until now what the agent read came from the project and its own program. **With such a server it reads what others wrote:** anyone who can write an issue, a comment or a review can put instructions in front of an agent that can run code. The server itself speaks too: its instructions and the names and descriptions of its tools reach the model without any question, in Ask as well.

- **In Ask** a person sees every change and all code first, unless they allowed it for the turn, and every call to the server. They can still be misled, as before.
- **In Auto nobody would.** A text in an issue could get code to run as the person, with everything that means (Decision 3). No rule about the server's tools prevents that, because the code goes through `beamtalk`. That is what rule 3 is for: once such a text can be there, a person sees the code and the changes again.

What rule 3 leaves open:

- **It is consent, not a wall.** The code can look harmless. After *allow all code for this turn* nobody looks for the rest of that turn; the question names the server then, so that the person knows what they allow.
- **Reading can also send.** `readOnlyHint` says that a tool changes nothing, not that nothing leaves the machine. A search term can carry source or live values, and in Auto nobody sees it first, also after a stranger's text came in. Each step shows what was sent, afterwards.
- **Evaluated code can write to the same service** with the person's keys, so "writing asks" holds for the server's tools and not for the service.
- **What the server says of itself comes before the mark:** its instructions and the names and descriptions of its tools. They are the words of the service the person chose, not of a stranger who writes there.
- **A text can outlast the conversation** if code that the person allowed keeps it in the program, or in a file. A new conversation that reads it there has no mark, as for any other data of the program.

The guide and the threat model say the same. The guide recommends GitHub's own read-only mode and its lockdown mode, which leaves out public content by people without push access as well as it can. A new conversation still starts in Ask.

### Alternatives

**A. Auto stays Auto, with a warning.** The first draft: one more line when Auto is switched on together with such a server, and no further question.
- *For:* Auto means that nobody is asked, and the person chose it. Rule 3 makes the word mean two things, and the case this amendment is for, "look at the issue, then find it in the running system", is asked again at its first step. Who is asked often stops reading, or allows the whole turn at once.
- *Why not:* someone who writes an issue on a public repository is a stranger, and their text would run code unseen. A warning is read once and the text comes later. The price is small, one answer a turn for each kind of action, and only where such a server was used. The owner decided this on 2026-12-28.

**B. No servers, but a box to paste an issue into.**
- *For:* no new program, no keys, no text from strangers that a person hasn't looked at first.
- *Why not:* it is what people have today and asked to be rid of. And pasted text can mislead as well.

**C. Load the person's settings and block what isn't named.** Leave strict off and deny the rest by rule.
- *For:* Claude Code reads its own file, whose form can change. The connectors of the account would work.
- *Why not:* every server set up anywhere, the project's included, would be started before a rule could refuse its tools. The rules would have to be right each time; now a mistake leaves out a server.

**D. Our own servers for Linear and GitHub.**
- *For:* we would know which tools write.
- *Why not:* a sign-in and an interface to keep up for each service, for something that exists.

### Consequences

- The front depends on where Claude Code keeps its definitions. That is documented for people, not promised to programs. If it changes, the panel says that the server isn't found; nothing else breaks.
- Auto means less in a conversation that used such a server. The panel has to say so, or it looks like a fault.
- *Only reads* rests on the word of the server. The guide says so.
- A server costs start time, as Claude Code waits up to 30 seconds for one that doesn't answer. Its tools can also take room in the agent's memory.
- What the server returned is kept in Claude Code's transcript, as every result is.
- A person whose sign-ins are all connectors has to add the server once more in the terminal.

### Build

| Step | What | Size |
|---|---|---|
| 1a | `mcp` in `ide.toml`, reading and refusing definitions, the check at the start, no key anywhere, every tool asks, the mark (rule 3) with its line, what it ends, the servers' names in the question, the changed switch to Auto, no prompts or resources of a server through a question; a stand-in with a made-up server; guide and threat model | M |
| 1b | In the panel: servers and their states, steps with the server's name, what was sent and what came back | M |
| 2 | `beamtalk-agents`: ask for the servers' tools and pass the marks on (own repository, own release, the owner's yes) | S |
| 3 | Reading runs freely in Auto | S |

A short check with a real account by the owner belongs to steps 1b and 3: does the sign-in hold, under which directory does Claude Code file a server that was added in a folder below the repository's root, and do Linear and GitHub mark their tools.

## Amendment 2: One stream and one box (2026-12-28, BT-7359)

**Status:** Accepted (2026-12-28). The owner chose the arrangement and the box from drawn screens, and decided what is under "What is decided".

### Why

As built, the panel had two sides, *Workspace* and *Agent*, each with a list and a box of its own. That was two histories of one piece of work: what the person tried stood on one side and what the agent said about it on the other, and neither showed which came first. The panel was also too narrow for a long answer. Decision 1 had asked for one input from the start.

### What is decided

1. **One stream.** What the person ran, what they asked, and what the agent said and did stand in one list, in the order in which it happened. Steps that follow each other are folded into one line. An answer of the agent is always shown whole (*changed with BT-7482:* a long one was folded when the next question was sent). The output of a step stays folded until one opens it.
2. **One box with a mode, *Run* or *Ask*.** The mode shows in the box itself, by its font, colour and placeholder, and in a small switch. One key changes it (⌘. or Ctrl+.). It stays until the person changes it, and a text that is already written moves along.
3. **The box never guesses.** What Enter does is what the mode says. After an error, a text that reads like a question gets a link, *Ask the agent instead*; a question that reads like code gets *Run it instead*. The guess only shows the link.
4. **What the person ran goes to the agent only on purpose:** with *Ask about this* at an entry. It then stands above the box, where it can be taken out before the message is sent. A result can hold a secret, so nothing goes along by itself. The same button is at a class, a method, an unsaved change and a selected text (BT-7346). Of the first three only the name goes along. Live objects need a name lent to the agent's session first, and are left for later.
5. **The permission mode *Ask* is called *Confirm* on the screen,** and since 2026-12-30 *Asks first* (Decision 3), beside *Auto*, because *Ask* now says what the box does. What the mode does is unchanged.
6. **List, page, conversation.** Their order never changes. The line between the page and the conversation can be moved. Closing the page gives the conversation its room, and opening something brings the page back beside the list, as does the browser's Back. While no page is open, the list marks nothing as open.
7. **Without an agent it is the Workspace** as before, with no sign of a mode.

### Two sessions stay two

A name the person has defined (`b := Bank spawn`) is not known to code that the agent evaluates, nor the other way round: each has a session of its own in the workspace. Sharing one was considered and rejected for now. A session runs one evaluation at a time, so the person could not run anything while the agent's code runs, and a stop of the agent would end the person's evaluation. The person's session is private on purpose (*Current state*).

In one stream this is easier to miss than on two sides, so the stream says it: a step that ran code says, when it is opened, that this was in the agent's own session, and offers *Run it here*.

### Consequences

- What was tried and what was said about it are read together, and the box is in one place.
- A long turn of the agent pushes the person's own results up. Folded steps lessen that.
- The runs belong to a browser tab and the conversation to the front (Decision 2). So two tabs show the same conversation between different runs.
- *Clear the list* clears the runs and *New conversation* ends the conversation. They stay two actions, because the second one also makes the agent start without a memory.

### Alternatives

- **Two sides that change places with the page,** by one button. Rejected: the place where things open would depend on the arrangement.
- **One coloured sign in the box in place of the switch.** It saves a line on a narrow screen. Rejected: one has to know that it can be clicked.
- **Guess from the text what is meant.** Rejected, as in Decision 1: `Bank reset` can be both, and one of them changes the program.

## Amendment 3: The project's `AGENTS.md` (2026-12-29, BT-7346)

**Status:** Accepted (2026-12-28, with the issue). How it is sent was decided while building it.

Decision 3 starts Claude Code without settings files, so it doesn't read the project's `CLAUDE.md` or `AGENTS.md`. In the terminal people rely on that file. The front now reads it and sends it.

### What is decided

1. **`AGENTS.md` in the project's folder, else `CLAUDE.md`,** with the files it names with `@`, as in Claude Code. One that can't be used is said and not replaced by the other. Limits: 40 KB in all as it is sent, 20 files, 100 names, 1.5 seconds, inside the project after all links, none that is closed to the agent.
2. **With a question, as quoted lines, and not in the system prompt.** Claude Code writes the system prompt down once for a conversation and uses that again on every resume, whatever it is started with, until it sums the conversation up. This was tried with version 2.1.358 and a stand-in for the model. A changed file, or a switch to *Off*, would never have arrived. It is also the more careful place: it stays recognisable as the project's text, and not the person's or the front's.
3. **Only when it is needed:** with the first question, after a change, and when the front can't be sure that the agent has it (a turn that failed or was stopped, an older conversation, after summing up). When it is switched off or gone, one line says that it no longer applies.
4. **The person sees it.** A symbol in the box shows the text and switches it off, for this project. The front looks at the file when a page opens and when the person goes into the box. The question says that it went along.
5. **It decides nothing.** Mode, tools, questions, the person's servers and `save` stay with the front, which never reads them from a text.

### Consequences

- The same finding holds for `@instructions` in `BtAttach.Agent.Claude`, and for its sentence about the person's servers: a conversation that began before one was named, or before an update of the IDE, keeps the old ones. The questions before a use of a server don't depend on that sentence.
- The text takes room in the agent's memory, up to about 10,000 tokens, and again each time it is sent.
- On by default means that a stranger's text reaches the model before the person has read it. Reading the project's files does that, too, and asks nobody either.

### Alternatives

- **Let Claude Code load it** (`--setting-sources=project`): brings the project's settings, hooks and servers with it, which Decision 3 keeps out.
- **Off until switched on:** safer for a stranger's project, but the person would miss it in each of their own without knowing. The box shows that it is on instead.

## Amendment 4: A live object goes along (2026-12-29, BT-7371)

**Status:** Accepted (2026-12-29, with the issue). This answers open question 5 of "What the trial answered".

*Ask about this* took classes, methods, changes, runs and selected text. In the Inspector the person looks at a live object, and the agent's session is another one, where the person's names mean nothing.

### What is decided

1. **The front makes a name** for the object, `asked_` and 12 random letters and digits, and the question says it with the object's class and, for an actor, its pid. It also says what the person calls the object (the way to it in the Inspector), so that the agent can say that. The conversation shows only this, and not the name that was made.
2. **It is lent when the question is sent,** not when the person points. A mark that is taken away, a question that is taken back and a tab that is closed leave nothing to undo. If it can't be lent, the question is not sent.
3. **The names belong to one conversation.** The workspace (`beamtalk_workspace_lent_names`) monitors a process of the front that ends with the conversation. So the names go with *New conversation*, with another conversation, and after a crash of the front or a lost connection, without anything having to run then. A conversation keeps the last 20.
4. **They are in no list,** and can't be found without being known. Code that uses one that is gone gets an error that says so, also in an older conversation.
5. **Secret fields stay out.** The workspace replaces those of a value before it lends it, and refuses to lend one by itself, as the Inspector doesn't show them either. An actor is lent as it is.
6. **Nothing more is allowed than before.** To use the name is to evaluate code, which asks in Ask. `inspect` took the pid of any actor already.

### Alternatives

- **`Workspace bind:as:`,** as the trial had it: the names would stand among the person's own, in the Inspector, `:bindings` and completion, and a front that crashed would leave them there for good.
- **Send the object as text:** the agent would have what the page shows, and could neither ask the object anything nor see it change.
- **Bind it in the agent's session:** `beamtalk-mcp` makes that session, and the front doesn't know which one it is.

### Consequences

- Any session of the workspace can use a name that it knows. That is no new right: each of them can reach every actor already. A value that only one session held is new to the others.
- A value is copied, and the copy stays in the workspace's memory as long as the conversation.
- An older conversation may have begun without the sentence that explains such names (Amendment 3, first consequence). The line in the question has to do then.

## Amendment 5: Undo what one question changed (2026-12-29, BT-7372)

**Status:** Accepted (2026-12-29, with the issue). How the turn is known was decided while building it.

Decision 4 names the turn as the set to undo, and Decision 3 takes it from the token, "never from parameters". For one person on their own machine the turn is wanted before the token. A question and its answer are one turn.

### What is decided

1. **The front says which question is open; the agent's connection only says whose it is.** Each program the front starts for its agent gets a random key, which `beamtalk-mcp --turns` sends when it connects. Before the front sends a question it tells the workspace over distribution, with the operation `agent-turn`, which question is open under this key, and afterwards that none is. The operation is `admin`, which no agent has, and needs a process of the front: the question ends with it, so a front that is gone leaves none open. Two fronts, each with its agent, have different keys.
2. **An edit gets the question that was open when its tool call began.** `beamtalk-mcp` sends that time as a parameter. It can only take a question away: a call that began before the question was opened, or that names no time, has none. The question travels with the marks an edit has already, so also into a process, a timer, an actor or a test run that evaluated code starts, and it stays when that ends after the answer.
3. **Right or not at all.** These have no question: an edit through Erlang's own `spawn` or `!`, by a process under a supervisor, by a block that was left behind and is set off by somebody else, and what an answer's `printString` changes when it is shown later; also the rest of a turn in which the project was restarted. A new class that is defined by *evaluating* its definition is no entry of the ChangeLog at all, whoever does it, and so it is not undone. The workspace remembers for which question that was, in memory only, as the class is gone after a restart too, and the line under the answer names it. The others stay among the agent's edits, or count as the person's where that was so before. An agent's edit without a question that was made while this one was open is not undone with it, and the line under the answer says that there are more.
4. **The unsaved ones are undone, the saved ones named.** Decision 4 refuses a set in which something is saved. For a question that would mean that one saved method keeps the person from undoing the other nine. What is saved stays and is listed with the hint to Git. All other rules of Decision 4 hold, and the undo is still one `revertAll:`. What somebody edited since is said before the click, by the same rules in the IDE; the workspace has the last word. *Undo* is not offered when nothing is left that it could take back.
5. **Not while the agent works on it.** The workspace says which questions are open, so this holds for a second front, too. Nor from a list that was cut, since a part could be missing.
6. **The conversation keeps it.** What was undone stands in the conversation, and the agent is told with the next question, as quoted lines, once. An undo in Changes of a question from an older conversation waits there until that one is opened.

### Consequences

- An entry in the ChangeLog has a `turn` and a `loggedAt`. Older entries have no turn and stay valid; there is nothing to undo as a question for them.
- Edits that are gone after a restart of the project can't be told from undone ones for certain when they were made in an earlier run, so the line says that they are gone and not that they were undone.
- It is no protection. Code that the agent evaluates runs in the workspace and could open a question itself. The key keeps two agents apart, not a hostile one out; for that the token is still needed.
- **Still open from Phase 2c:** the token, the person on an entry, `read` only between turns, and requiring `base_version`.

### Alternatives

- **Everything since the question began.** Simple and nearly right. Rejected: it takes the edits of a second agent or front along.
- **The key names the question.** Rejected: one program answers many questions, and a new one for each would lose the time to start.
- **Refuse when something is saved,** as for any other set. Rejected, see 4.

## Amendment 6: Files, saving, commits and pushes (2026-12-30, BT-7490)

**Status:** Proposed (2026-12-30). The owner approved what the agent may do, with Ask, Allow or Off for each, and what stays off. How that is carried out is this text. It revises Decision 3, whose table says that `save` is refused in both modes, Decision 4, where only the person saves, and rule 3 of Amendment 1, which gets an exception for a server that the person trusts.

### Why

The agent had to answer "I can't edit the README or a class comment with the tools I have here", and could not commit to a new branch. The person then did by hand what they had asked for.

### What is decided

| The agent may | Key in `[agent.may]` | Asks first | Auto |
|---|---|---|---|
| Change files of the project and class comments | `files` | A question, with the difference | No question |
| Save | `save` | A question | A question |
| Make a branch, commit | `commit` | A question, with the message and the files | A question |
| Push, and prepare the pull request | `push` | A question, with the address, the branch and the commits | A question |

This table is for `"ask"`, which also counts where nothing is written in `ide.toml`. `"allow"` leaves the question out in both modes, except as below. With `"off"` the tools refuse. `read_file` still works, as Claude Code's own `Read` does.

1. **Special cases ask although the setting above is `"allow"`, and in Auto too. Each has a key of its own,** also in `[agent.may]` and with the same three words, since the owner decided that every one of these questions can be changed:

   | Key | The case | What can happen with `"allow"` |
   |---|---|---|
   | `beamtalk_toml` | A change to `beamtalk.toml` | A new dependency brings code that runs with the next build |
   | `running_files` | A file that can run something or steers an agent (below) | A script, a hook or a workflow runs what the agent wrote, or an `AGENTS.md` tells the next agent what to do |
   | `removals` | A save that removes or renames a class or a method | Code is gone from the files. Git has what was committed |
   | `others_changes` | A save, a commit or a push with something that isn't the agent's | Your unfinished work is saved, committed or published |
   | `main_branch` | A commit to the main branch | The commit is on the main branch and not on one for review |

   `"ask"` is the default of each. `"allow"` only makes the case like any other: the setting of the first table then decides, so `commit = "ask"` still asks. `"off"` refuses the case and leaves the rest. Where several cases meet, the strictest counts. So `files = "allow"` alone never switches a special case off.

   Two rules belong to no key. After a server of the person was used in the conversation, all of this asks, unless the person trusts that server (below). And a value or a key in `[agent.may]` that isn't understood, or a file that can't be read, makes it ask in both modes. A mistyped `"off"` so becomes a question and not a refusal: nothing happens without the person's yes. An `"off"` that is understood stays one.

   *Something that isn't the agent's* is, in a save, a change by somebody else, and also a change by the agent that was made on top of one that somebody else hasn't saved yet: a class comment is written with the whole head of the class, and a file with all of its text, so the save writes the other's part too. The ChangeLog still has the older entry, so the save can tell. In a commit it is a file that isn't the agent's alone; in a push, a commit that the agent didn't make in this conversation, or one that a hook changed (below). A file is the agent's alone if every save since the last commit, the first too, found it on disk just as that commit or the save before left it and wrote nothing into it that isn't the agent's, and if it is now as the last save left it. So an edit from outside, whenever it was made, makes it ask. In doubt it asks.
2. **These are refused, whatever is set:** a push to the main branch, force in any form, deleting a branch, changing a commit, switching to another existing branch, and a commit or a push that adds or changes a file which is closed because it can hold keys (the list of BT-7344, and `deny_read`). For a push this looks at each commit that it would send, against each of its parents, as a file that a later commit removes is still in the history; a commit without a parent adds all of its files. Which commits those are is asked of each address that it pushes to, by what that address has now, and not taken from what Git remembers of the remote. Where an address doesn't say, or says a commit that isn't here, the push is refused. A merge of the main branch that brings in a closed file which the address has already sends nothing new of it, so that file doesn't count: the same content under the same name, in a commit that the address has. The agent may not read a closed file, so it can't publish it either. The answer names the file, and the person can commit or push it.
3. **The question shows exactly what happens.** What the person allowed is then done, or nothing. The one exception is a hook at a commit (below).
4. **Nothing reaches the disk without a save.** A changed file waits in *Changes*, like a changed method.
5. **The person can do the same in the IDE:** change a class comment and a file, each in a plain editor.

**What stands behind a case is fixed in the code,** made for Beamtalk projects: which files are harmless, which run something, where `test` and `_build` are. There are no patterns for the person to write. A list that turns out wrong is changed in the code.

**Only the person sets these keys,** in `~/.beamtalk/ide.toml` or on the settings page (BT-7483), which shows each case with its present value and the last column of the table. A file in the project can't set them, and the agent's tools can't write to `~/.beamtalk`, also where that is inside the project.

**A server that the person trusts** is named in `mcp_trusted`, a second list beside `mcp` in `[agent]` of `ide.toml`. Only the person writes it, there or with the switch on the settings page (BT-7483). Rule 3 of Amendment 1 then doesn't count its use, for the tools it covers and for the four settings and their special cases: what comes after runs as if it had not been used. The use is recorded all the same, and the list is looked at when a question is decided. So with the trust taken away, Auto asks from the next call on, also in a conversation that was kept. Rule 2 there stays: its own tools ask as before.

*The main branch* is the default branch of the remote, not a name. If it isn't known, a commit asks as for the main branch, and a push is refused. A push goes by the default branch of each address that it pushes to, and is refused if the branch is the default of any of them, or if that of one isn't known.

### Class comments

`save-class-comment` (class `change`) gives a class another `///` comment. It goes the way of a changed definition: the text is put into the class's source, laid out by the formatter, compiled and installed, and recorded as a `class-def` entry. So it is in *Changes*, can be undone, belongs to its question, and is written with the save. It takes the version of the comment that the edit started from (`comment_version` in `browse-class-definition`), as `save-method` does. An empty comment is refused, and so are a protocol and a class that has no file. For the agent it is the tool `change_class_comment`, under `files`, with `read_class`, which only reads, to see the comment first.

### Files

- **A changed file is an entry of the ChangeLog,** of the new kind `file`, with the text before and after. The operations are `read-file` and `save-file`, both of class `change`, the agent's tools `read_file` and `change_file`. The entry shows its difference in *Changes*, is undone alone, with its question, or with all of the agent's, and makes autoflush wait. A save writes it in the same step as the code. After that, Git can bring the old text back.
- **Why not write at once?** Then `change` would reach the disk, and the line of Decision 3 would be gone: a person who allowed "change files" in Auto would find a changed work tree that they never saved. The price: what Claude Code's own `Read` and `Grep` see is the file on disk. So the agent is told to use `read_file` for a file it has changed.
- **`read-file` isn't of class `read`,** although it changes nothing. An Observer, or a client that may only read, would get the files of the project with it, and today they get `README.md` and `AGENTS.md`. In the IDE the agent's `read_file` runs without a question, like its own `Read`, and after the same check for closed files. This is an exception to Decision 3, by which the front takes the tools that run freely from `beamtalk-mcp`: that list has only tools which send `read` operations. The front names this one tool itself, beside `Read`, `Grep` and `Glob`, whose paths it checks.
- **The workspace itself closes files, to reading and to changing,** for every client and also for the person: what is outside the project once links are followed, `.git`, the names that hold keys (the fixed list of BT-7344: `.env`, private keys and the like, in whatever capitals), and everything that Git ignores. So there is never an entry for such a file, and *Changes*, which an Observer sees, has nothing of it. The front adds the person's own `deny_read`, for the agent only: the person's own editor opens such a file, and a change of it is in *Changes* like any other. The agent's `list_changes`, which the front lets run and whose answer it never sees, therefore gives an entry of the kind `file` by its name, without any text, whether the file is closed or not. The new text comes from `read_file` and the one on disk from Claude Code's `Read`, and both keep to `deny_read` as it is then. So a pattern that is added after the change counts, too. What it shows of other files is what `git-diff` shows an Observer today.
- **Nobody's later edit is overwritten.** `read-file` gives a version, a hash of the text, and `save-file` needs it for a file that exists. It takes the whole new text, or a passage that is in the file exactly once and what takes its place. If the text is another one by then, the edit is refused. The save compares the file on disk with the text before, byte for byte, and reports a conflict instead of writing.
- **What can't be read or changed this way:**
  - a path outside the project, and any file that is a link itself or is behind one, also where the link leads into the project;
  - anything in `.git`, in whatever capitals and in whatever folder, in `_build`, and in `~/.beamtalk`;
  - closed files, and what Git ignores (above);
  - `.bt` files, which go through the tools for code, so that the file and the running program don't part;
  - `.erl` and `.hrl`: written by a save, they would not be what runs. Native code stays with the person;
  - what isn't UTF-8 text, or is larger than 1 MB. Deleting and renaming files isn't offered.
- **What runs still sees the old text.** A program or a test that reads the file gets it from the disk, so a test stays red until somebody saves. `change_file` says so in its answer, and `test` does when changed files are waiting, with their names. Otherwise an agent looks for a mistake that isn't there.
- **Files that can run something or steer an agent are a special case** (`running_files`). It isn't possible to list all of them, so the list is of those that are not: files that end in `.md`, `.rst` or `.adoc`; `LICENSE`, `NOTICE`, `CHANGELOG`, `README` without an ending; and `.txt` files under `test/fixtures`, as lists that a test compares with. Any other `.txt` asks, because of `CMakeLists.txt` and `requirements.txt`, and so do these two names in `test/fixtures`. Not among them, in spite of the ending: `AGENTS.md`, `CLAUDE.md` and the like, every file that these bring in with `@`, also by way of another one (Amendment 3; this goes by those texts as they are on disk, in the top folder, in the folders above the file, and in `.claude` in each; what a text in some other folder brings in from outside its own folder isn't found, as that would take a look through the whole project at each question), and whatever is in a folder whose name begins with a dot. Names are compared without regard to capitals, since `agents.md` is `AGENTS.md` on a Mac. So a `Justfile`, a workflow, a hook, a script and every kind of file that nobody thought of asks. The question then says *This file can run commands, or tell an agent what to do*. One limit is known: a project can run the examples in its `.md` files as tests (`beamtalk test-docs`), and such a file is still taken for a text. In Auto the agent may change Beamtalk code without a question anyway; who sets `files = "allow"` should know it.
- **`beamtalk.toml` is a case of its own** (`beamtalk_toml`), as a dependency written there brings code that runs with the next build.

### Save, commit and push: a permit for one operation

The agent's connection still holds `read` and `change` only. With `save` in its grant, any evaluated `Workspace flush` would save, and the question would mean nothing. Instead:

1. The agent calls its tool, for example `commit`. Claude Code asks the front, as for each tool.
2. The front asks the workspace what would happen, and makes the whole operation from the answer: for a save the entries, for a commit the branch, the message and the files with a hash of each, for a push the remote's address, the branch and the newest commit. The address is the one that Git would push to (`git remote get-url --push --all`), which can differ from the one it fetches from; where there are several, each is shown. The workspace takes a name and a password out of the address first, as `https://user:TOKEN@host/…` can have them: the front, the question, the kept conversation, the agent, the logs and the link to the pull request only get the rest. The push itself uses the remote by its name. What Git and a hook print can have the address as well, so the workspace takes the same out of that before anybody gets it.
3. The person sees that. If they allow it, or the setting does, the front registers a **permit** with the workspace, by an operation of class `admin` like `agent-turn`.
4. The tool sends `use-permit`, an operation of class `change`, so the agent's connection may. All it says is which kind it means: save, commit or push. The workspace looks for the permit of this agent and carries out, itself, **the operation in the permit, not one in the request.** Without a permit `use-permit` does nothing and is refused. Nothing that the agent sends counts any more.
5. If the state is no longer what was shown (another entry, another branch, a changed file, a new commit, another address to push to), nothing happens, and the agent is told to ask again.

A permit is for one use, on the connections of one agent, and ends with the turn, with a stop, and after a minute. The operations themselves are those of the person (`flush`, and the ones for Git with BT-7484), so there is no second way to save or push. They keep their class.

- **A save writes all that waits,** as the person's does, because a part of the code can leave broken files (Decision 4). The question lists each change and says which ones aren't the agent's. **A changed file that isn't code can be saved alone,** by the agent and by the person, as that reason doesn't hold for it: `flush` takes a `file` already. What else waits then stays in *Changes*, and isn't part of the question.
- **A commit takes the files that the question lists and no others.** What somebody else has staged is not in it. A hook of the repository is the person's own code and can change a file on the way. So the question says that a hook runs, and afterwards the workspace compares the commit with the permit. If they differ, the commit stays, the panel and the agent's answer name the files, and it counts as something that isn't the agent's: a push of it is the case `others_changes`. The names in it are data: a name that begins with `-` is refused.
- **The pull request** is a link to the page of GitHub or GitLab where it is made, with the title and the text filled in. The person opens it there. So the IDE needs no token, and what is published under their name has their last click.
- **No *allow for this turn*** for save, commit and push. For files there is one, and it covers only those that may go without a question.

### What this does to the argument of Decision 3

- **It is still consent and no wall.** Code that the agent evaluates can write files and run `git push` as the person, today as well. The permit keeps the agent's own path honest: what it does with its tools is what was shown.
- **More can leave the machine.** A push publishes what is committed, and a text by a stranger can have led there. That is why all four ask after a server of the person was used, and why a push shows each commit. For a server in `mcp_trusted` this protection is gone: with all four on `"allow"`, a stranger's text in an issue can lead to a push that nobody sees. The settings page says so at the switch.
- **A saved file can act later:** a workflow with the next push, a hook with the next commit, an `AGENTS.md` with the next question. Those ask unless the person set `running_files` to `"allow"`.
- **`"allow"` for the four in Auto** means that the agent works up to a pushed branch with nobody looking, as long as it stays with its own changes and harmless files. With the special cases on `"allow"` too, only what rule 2 refuses still stops it. The settings page and the guide say so beside each.
- **Evaluated code can write `ide.toml`,** as it can write any file of the person. The keys bind the agent's tools, not such code.

### Alternatives

- **Give the connection `save`.** Simple, but then evaluated code saves without a question, and a setting per operation isn't possible.
- **Let the front do it, and give the agent no tool.** Then the agent can't be asked to save or commit, and doesn't learn how it ended.
- **Claude Code's own `Edit` and `Write`.** They write to disk at once, past *Changes*, the undo and the check for the version.
- **The agent makes the pull request itself,** with `gh` or a token. It would need a sign-in that the IDE doesn't have today. The person's own GitHub server can do it, under the rules of Amendment 1.

### Build

Each step has an independent security review before the merge.

| Step | What |
|---|---|
| 1a | Class comments: the operation, the tool, the editor for the person |
| 1b | Files: the entry, both operations, both tools, *Changes*, the editor for the person, `[agent.may]` |
| 2 | Permits, and save |
| 3 | Branch and commit, with the operations of BT-7484 |
| 4 | Push and the link to the pull request, with those of BT-7484 |

## Amendment 7: The Inspector is one list and an overview (2026-12-31, BT-7572)

**Status:** Accepted by the owner on 2026-12-31, from a drawing.

The Inspector showed the same actors three times: in the list on the left, in a long table on its first page, and in *Processes*. None of them said whose child an actor is and whether it needs a look at the same time, and with forty actors of a few classes all three were long.

### What people come for

1. See whether something is wrong.
2. Find one actor.
3. See what belongs to what.
4. Look inside one. That page was good, and stays.
5. Get back to a value they made.

### What is decided

- **One list, on the left:** *Overview*, *Transcript*, a search, the actors that ended with an error, *Your values*, and *Running*, the tree of the supervisors. The actors that no supervisor has started are below it. Brothers of the same class are one line with their number.
- **A mark only where something needs a look.** That is an actor that ended with an error, and one that has messages waiting on two looks, 50 ms apart, and one that has answered the same call for more than 5 seconds: a send that sets no limit of its own has given up by then. An actor that waits for a connection, a port or a timer works as it should, so nothing marks it. "Busy" and "Idle" are gone: the page of an actor says how many messages wait, if any, and the method that it is in, if it isn't waiting for a message.
- **The overview, in the middle,** has the numbers in one line, what needs a look, the five actors that worked the most since the last reading, each with its share of all the work of the node, and the five that use the most memory. It has no list of all actors, as that is on the left. If nothing needs a look, a line says so.
- **The tree doesn't move by itself.** Its order is by name and not by what an actor does. What was folded is kept by the names on the way to it and not by pid, so it stays when a supervisor starts an actor again.
- **How long a call takes, and who works the most, is measured only while somebody looks.** It takes two readings. The workspace keeps nothing in between: its answer has what the next reading needs, and the front hands that back. So a call that was there at the first reading takes *at least* so long.
- ***Processes* is no page any more.** Its address leads to the overview. What it had is in the list, with the switch for the system's own.
- **The workspace says what runs and what needs a look** (`beamtalk_workspace_running`), and the front only draws it. It reads the processes of its node and sends no message to any, so a supervisor that is stuck holds nothing up. A front that is newer than its workspace shows the actors in a list without the tree.

### Alternatives

- **Take the tree from `process-tree`.** It asks each supervisor for its children, which waits up to five seconds for one that is starting something, and it stops at 500 rows and 200 children.
- **Let the workspace keep the last reading, or note the time of each message.** The first needs a process that has to know who looks, and the second makes every message of every program slower.
- **Order the actors by what they do,** as the first page did. Then the list moves while somebody reads it.

## References

- Related issues: BT-6876 (this epic), BT-5727 (access grants), BT-5807 (private LiveView sessions), BT-6730 (`spawn_clean`), BT-6903 (the trial), BT-7274 (rest of Phase 2a), BT-7277 (the first agent)
- Related ADRs: 0040, 0058, 0082, 0091, 0095, 0096, 0097, 0113, 0114, 0125, 0126, 0157, 0165
- Documentation: `docs/development/surface-parity.md`, `docs/repl-protocol.md`, `docs/security/threat-model.md`, `docs/deployment/remote-liveview-ide.md`
- Agent: [`beamtalk-agents`](https://github.com/jamesc/beamtalk-agents), [Claude Code command-line reference](https://code.claude.com/docs/en/cli-reference)
- Protocol (alternative E): [ACP v1 tool calls and permission requests](https://agentclientprotocol.com/protocol/v1/tool-calls), [ACP v1 session setup](https://agentclientprotocol.com/protocol/v1/session-setup), [ACP v2 migration](https://agentclientprotocol.com/protocol/v2/migration)
- Mock-ups (private to the owner; the decisions above are meant to stand without them): https://claude.ai/artifact/1LHLArVz6amtrFqomaYTmT
