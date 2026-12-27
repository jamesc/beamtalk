# ADR 0169: An Agent-Centred LiveView IDE That Hosts the User's Own Agent

## Status
Accepted (2026-12-23)

Epic: BT-6876. The owner accepted it on 2026-12-23, except the parts marked *provisional*, which rest on things nobody has tried on an ordinary machine yet and need a second acceptance after the trial:

- **Firm:** Decisions 1, 3, 4, 5, 7 and 8, except the parts marked *provisional*.
- **Provisional until the trial (Phase 0) reports:** Decision 2, the marked parts of Decisions 3, 4 and 5, and Decision 6, which applies only if Decision 2 stands. The trial's findings go in an evidence file beside this ADR, as ADR 0165 did.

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
- **Operations have an access class.** `beamtalk_repl_op_table` marks each one `read`, `execute` or `admin`. 34 operations are `execute`, from `eval` to `git-commit`.
- **A connection chooses its own access.** It may ask for less in the `access` field of its `auth` message (BT-5727). Without the field it has everything, which is what `beamtalk-mcp` gets. `docs/repl-protocol.md` is plain that this does not contain anyone: whoever holds the cookie "could always reconnect with full access anyway".
- **Agent edits are marked, partly.** The structured MCP tools send `author_kind: agent` and a fixed name such as `mcp:save_method`. The client supplies both. An edit an agent makes through `evaluate` or `try_method` is recorded as `repl` / `human`.
- **Undo is per method.** `Workspace changes revert:` undoes the *most recent* active edit of that method, whoever made it, and removes a class if the edit created it. It does not work after a save (Git's job from then on) or in a release. Undoing an *added* method has a bug: the method goes, but its entry stays pending, so the next flush still writes it to disk (BT-6898). Redefining an existing class, for example to add a field, cannot be undone at all, and it blocks undoing the class's creation (BT-6905).
- **LiveView sessions are private.** They are left out of the session table on purpose, so no other client can join one.
- **Git stops at the commit.** There is no push operation.

### Constraints

1. **Whoever can run code has the full rights of the workspace's OS account** (ADR 0058). Nothing here changes that.
2. **Surface parity** (`docs/development/surface-parity.md`): the agent uses the operations every other surface uses.
3. **The IDE must be a good tool with no agent**: no account, no network, or a preference for writing the code oneself.
4. **It must work with only a browser.** The person may have no access to the workspace's files.

## Decision

### 1. One screen, with the conversation beside the system

The new IDE has a conversation on the left and the running system on the right, in three views: **Code**, **Objects** and **Changes**. The conversation can be hidden. There is no separate "classic IDE" to maintain: hiding the conversation *is* the IDE without an agent.

- **One input, two buttons.** *Ask* sends the text to the agent; *Print it* evaluates it as Beamtalk. The IDE never guesses which was meant. *Print it* is absent where nothing can be evaluated.
- **A turn carries a reference to what the person is looking at** (a class, a class and selector, or an object), shown above the input. It is a name the agent can look up with its tools, not a copy of the contents.
- **Navigation works like a web browser.** Class names and selectors in code are links, there is back and forward, and "Go to anything" (⌘K) finds classes, methods and objects. A selector that many classes implement appears once ("In 52 classes").
- **A class page** lists its methods under the section headings its source already has, with a filter, and opens a method in place with its senders and implementors.
- **Editing by hand and asking for a change lead to the same list of changes.**

The code view is built first and is useful on its own.

### 2. People bring their own agent, and the front hosts it *(provisional)*

The IDE does not contain an agent and does not call a model API. It starts an agent the person already uses and talks to it over the [Agent Client Protocol](https://agentclientprotocol.com/) (ACP), an open protocol editors use to host agents.

```
browser ──HTTPS──▶ front (LiveView) ──distribution──▶ workspace
                     │        ▲                         ▲
                     │ ACP    │ messages, questions     │ loopback WebSocket
                     ▼        │                         │
                   the person's agent ──MCP──▶ beamtalk-mcp
```

- **Who runs it.** Each conversation is a supervised process in the front that owns the agent's OS process. It never runs in the workspace node, so a crash in the person's program does not end the conversation and a crash in the agent does not touch the program.
- **How it is started.** Through `beamtalk-exec`, which already solves the two hard parts: `spawn_clean` gives the child only the environment it is handed, and its watchdog kills the whole process group if the front dies. The agent must not inherit the front's environment, which holds `SECRET_KEY_BASE`, the workspace cookie and the OIDC client secret. What it is handed is an operator's allow-list, `HOME`, `PATH` and `USER` by default, since the agent's own sign-in is usually found through them. On macOS the first agent reports that it is signed out without `USER` ([evidence](0169-agent-trial-evidence.md) §7). The front takes the existing Erlang port client as a dependency, not a second copy. A child that starts its own session escapes the watchdog. The trial showed that a shell command an agent runs in the background does exactly that ([evidence](0169-agent-trial-evidence.md) §6), so an agent that keeps its shell needs more than a process group to clean up after.
- **Which command it runs is operator configuration**, never something a browser can send. On a shared front it would be code execution as the server's account.
- **Its tools** are `beamtalk-mcp`, connected with a token the front registers with the workspace for that conversation (Decision 3). There is no second tool vocabulary. The front starts the agent with an allow-list of its own tools (reading files, no writing and no shell) and **without any configuration that adds tools or runs commands**: MCP servers, hooks and plug-ins, from the project or the person's own settings, and the connectors of the person's account with the agent's maker. Otherwise a project's `.mcp.json`, which `beamtalk new` writes, can give it a second `beamtalk-mcp` that uses the cookie, holds every class and never asks. Hooks are shell commands that run whatever tools are allowed, and an agent that may change code can write them into the project for its next session. The trial saw both happen ([evidence](0169-agent-trial-evidence.md) §1 and §4). The connectors can send mail or change issues, and an allow-list of the agent's own tools does not remove them (§7 there). How this is set differs per agent, so an agent that cannot be started this way is not offered. The cost is that the person's own settings for the agent do not apply here.
- **Its working directory** is the project directory. ACP requires an absolute path and treats it as the agent's file root.
- **Its sign-in is its own.** The IDE never reads or stores the agent's credentials.
- **Lifetime.** Closing a browser tab does not stop it. Restarting the front does, and so does closing a desktop window, which ends that front (ADR 0097); the desktop app asks first if a turn is running. The written conversation survives; whether the agent can resume it depends on the agent, because ACP makes that optional. An idle limit and a maximum number of conversations are set by the operator.
- **Where it runs.** On the workspace's host. A front on another host, or in a container without `beamtalk-mcp`, does not offer an agent.
- **No safeguard may depend on ACP's client file or terminal methods.** ACP v2 [removes both](https://agentclientprotocol.com/protocol/v2/migration).

### 3. Permissions use the operation table, split more finely

`execute` is divided into two. The question that matters to a person is whether something stays in the running system or reaches the disk:

| Access class | Operations | Hosted agent |
|---|---|---|
| `read` | as today | Always |
| `change` | `eval`, `stdin`, `run-entry`, `interrupt`, `test`, `test-all`, `load-tests`, `cancel-tests`, `load-source`, `load-project`, `unload`, `reload-file`, `save-method`, `save-class`, `revert-method`, `remove-method`, `remove-class`, `rename-class`, `rename-method`, `close`, `process-tree-system`, `enable-tracing`, `disable-tracing`, `enable-stats`, `disable-stats`, `profile` | Ask *(provisional)* |
| `save` | `flush`, `save-native-source`, `save-section`, `export-traces`, `git-stage`, `git-unstage`, `git-commit`, `git-revert-file` | Not given |
| `admin` | `kill`, `shutdown` | Not given |

- **Why not separate "edit code" and "run code"?** An edited method runs when the next message arrives, and `load-source` does both. A setting that allows one and not the other would promise a difference that does not exist. The *question* still says which it is: "change `Account withdraw:`?" or "run `alice withdraw: 50`?"
- **`execute` stays valid** in a grant and means `change` and `save`, so existing clients and ADR 0091's Owner role are unchanged. The facade in `BtAttach.Facade` adopts the new classes; `facade_parity_test.exs` already fails if it differs from the table.
- **Autoflush stops while an entry made without `save` is waiting.** Today it is one setting for the workspace and flushes *every* pending entry whenever any edit lands, so a person's edit would write the agent's unsaved ones. Instead, autoflush writes nothing for as long as any such entry that could be written is still pending. A save that writes only part (a scoped flush, one that skips renames and removals, or a conflict) therefore does not start it again. Undoing does, because an undo retires the entries it reverses; today `revert:` leaves some of them pending. The Changes view says that autoflush has stopped and why. Writing only the edits that do not depend on a waiting one was considered and dropped: a rename rewrites files of unrelated classes, and any class may use a field, selector or class that is not on disk yet, so working out the dependencies would be guesswork with broken files as the price. Holding entries back also makes mixtures common that a flush refuses today: a rename with an ordinary edit of the same file, or a removed class with an earlier edit of it. Phase 2a designs how one save writes those. A save stays all or nothing in its checks (ADR 0082): it is not split into several flushes that could stop halfway. The same class renamed twice stays refused, as ADR 0114 decided; the save names the two renames, and the person undoes the later one, saves, and repeats it. Some entries are left out without a word today (`flushable: false`). The common one is a fix to a class that is not on disk yet: the save writes the class's first version and the fix is lost on restart (BT-6912). That is fixed first. An entry that still cannot be written does not stop autoflush, but the save lists it with the reason. This holds back a hosted agent, whose token never has `save`. An agent in another program connects with everything unless its owner sets the new option of `beamtalk-mcp`, so with autoflush on its edits are written as they are today.
- **MCP tools that read or edit through `eval` move to structured operations** (`list_changes`, `dirty_methods`, `try_method`, the package and documentation tools, and others). Until they do, a read would raise a question and an edit would be recorded as a person's.

**The front fixes the agent's grant, not the agent.** *(provisional)* The front registers a token with the workspace over distribution, bound to a grant, a person and the current turn. `beamtalk-mcp` presents the token in place of the cookie. The workspace takes author, person and turn from the token, never from parameters. Between turns the token allows `read` only. The workspace forgets tokens when it restarts, and the front registers them again.

**Asking.** *(provisional)* An operation the token does not allow is refused at once with a structured error saying the person's approval is needed. The IDE shows the question; the person answers *allow for this turn*, *allow just this one* or *don't*; the front widens the token's grant and sends the agent a message saying so, and the agent tries again. The message is needed: in the trial the agent ended its turn after a refusal every time, and continued when told ([evidence](0169-agent-trial-evidence.md) §2). To the person it is still one turn. Nothing waits on a person, so neither `beamtalk-mcp`'s 30-second limit nor the agent's own matters, and an unanswered question never blocks the workspace's one edit owner (ADR 0157). ACP's own permission messages are shown as well, but not relied on: ACP says only that an agent *may* ask.

An approval for one operation is tied to that operation and its target, is used up by the first matching call, and ends with the turn. A retry that differs asks again. A person may also choose *always* for `change`. `Workspace flush` evaluated on a connection without `save` is refused too; this stops accidents, not intent, as the next paragraph says.

**This is consent, not a wall.** ADR 0091 refused a role between Owner and Observer because it would be "a name that *sounds* like containment without providing any". The same is true here, and the classes exist to ask useful questions, not to contain anyone:

- an agent allowed to `change` can evaluate code that writes files directly, or `Workspace changes clear`, which erases the record of its own edits;
- the agent runs under the same OS account. Its reading tools alone can open files outside the project without a question (the trial saw this), so the workspace's cookie file is in reach, and with a shell so is everything else the account can read, including the front's environment.

The screen says this in plain words and never presents "Only you save to disk" as a guarantee.

A refusal keeps today's shape:

```
Operation flush needs save access, which this connection does not hold
Hint: Reconnect with an access grant that includes it.
```

For a connection that uses a token, the hint says that the person has been asked, or that only the person can do this.

### 4. Every edit belongs to someone and to a turn, and stays off disk until saved

**Edits stay in the running system until the person saves, whoever made them.** This revises ADR 0082 Amendment 1, which made the LiveView cockpit "git-first": a person's edit goes straight to the file, the list of changes shrinks to an indicator, and only agents work with unsaved edits. The amendment split the two by surface. In this design they share one, and one list in which some rows are already on disk and others are not would be hard to trust. The code never made git-first the default: autoflush is one workspace setting, off unless someone turns it on, and the cockpit has a Changes list with a save control. So this brings the record in line with the code more than it changes behaviour. `Workspace autoflush: true` remains; it then writes the person's edits as they are made, except while a hosted agent's edits are waiting. MCP from other programs is unchanged.

Three operations are not ChangeLog edits and write at once: `save-native-source`, `save-section` and `git-revert-file`. They are all `save`, so a hosted agent cannot use them, which also means it cannot change native Erlang. For the person, they appear under Git and not in Changes, and undoing a set does not touch them.

A ChangeLog entry gains the **turn** it was made in and the **person who asked** *(provisional: both come from the token)*. What works today, from any surface:

```beamtalk
Workspace changes select: [:e | e isAgent]
Workspace changes revert: anEntry
```

What is added is undoing a **set of entries** in one step: a Beamtalk message first and a button second, since operations are Beamtalk messages (ADR 0040). A turn is one way to name the set. "Every agent edit since this entry" is another, which works for an agent in another program and needs no token. It is not a loop over `revert:`, which would undo the wrong edit when someone has edited the method since. Its rules:

| Situation | Undoing the set |
|---|---|
| The agent edited a method several times | Restores the body from before the first of them |
| Someone edited the method after the agent | Leaves that method alone and says so |
| The set created, removed or renamed something | Reverses that too, unless someone has edited inside it since; then leaves it and says so |
| The set redefined an existing class, such as adding a field | Restores the earlier definition. BT-6905 settles what happens to later edits and to the values in live objects |
| The edits were saved, all or some | Refuses the whole set, names the saved ones and points to Git; the unsaved ones can still be undone one by one |
| The turn is still running | Refuses until it is stopped |
| The workspace restarted | Unsaved edits are already gone; nothing to undo |
| The undo itself | Retires the entries it reverses and records no new one |

- **Undo restores code, not state.** Money moved between accounts stays moved, and the screen says so.
- **An edit made from an out-of-date copy is refused.** With two editors side by side this becomes routine, and `save-method` overwrites silently today. It gains an optional version of the method the edit started from, a value that every read and every save returns. The IDE always sends it, and a hosted agent's connection must. A mismatch is refused, and the screen shows what changed.
- **An agent working through MCP from another program** has no turns. Its edits are marked as an agent's and can be undone as a set by where they start in the ChangeLog. The exception is an edit it makes by evaluating code, such as `Account compile:source:`: that is recorded as a person's, and such a set misses it. Phase 2a lets `beamtalk-mcp` mark its whole connection as an agent's, which closes this.
- **A large change is sorted by how much thought it needs, not by file:** what to read first, identical edits shown once with a check that nothing else changed, and tests. Only what the IDE has verified is shown as "checked". What the agent says it looked at and left alone is shown as the agent's statement.

### 5. Three places to connect

| | This machine | A development server | A deployed system |
|---|---|---|---|
| Read code and senders, inspect objects | Yes | Yes | Yes |
| Change or run code, run tests | Yes | Yes | No |
| Save and commit | Yes | Yes | No |
| Open in VS Code | Yes, the whole project | No | No |
| Hosted agent *(provisional)* | Yes | Yes, on the server | No |

- **A deployed system is look-only in this IDE**, enforced by the front with a `read` grant for everyone. A release could allow more (`run-entry` always works, and `include-compiler` allows edits), but not undo or saving, so the IDE does not offer it.
- **It is reachable only if it was built for it.** The front needs `[release] console = true`, which is off by default, and cannot attach to a node with a long name or TLS distribution.
- **Deployed systems carry their source.** A release holds no `.bt` files and no compiler, but its classes still answer their method source and comments, and the senders index works. This was checked by evaluating in a real release while drafting. It also means that whoever may connect can read the code.
- **No hosted agent there.** It would put a third-party program with its own shell on a production host, reading live data that other people can influence. That needs real confinement first, such as a separate account.
- **Choosing a system opens that system's own front.** ADR 0097's rule of one front per workspace stands: the list holds fronts, and no front changes target. The desktop app already keeps such a list for local workspaces. A browser gets one only from a front's configuration.
- **VS Code owns files; the IDE owns the live system.** There is one top-level "Open in VS Code". Saving and committing also work in the IDE, because a remote person has nothing else.
- **Push is needed and decided separately.** A remote person's commits stay on the server without it. Whose Git credentials and whose name are used on a server deserves its own decision.

### 6. One person at first

The first version is for one person per workspace. ADR 0091's shared use keeps working for the IDE itself.

- **Hosting an agent is off on a front with OIDC enabled** unless the operator turns it on, naming who may use it. Any other Owner can run code as the same OS account and so could reach the agent's sign-in. An Observer never gets an agent. A front reachable from outside the machine must use OIDC, so **a remote person has to turn this on for themselves**; the deployment guide must say how.
- **Conversations are kept on the front's host**, in the front's own data directory with access for its OS account only, and outside the project so that they cannot be committed by accident. The person can delete one. The ChangeLog stores a turn's id and who asked, not the conversation. Another front on the same workspace shows the edits but not the conversation.

### 7. Code is shown well everywhere

Reading code is most of what this IDE is for, so this is a requirement on every place that shows it: class pages, search, diffs, the conversation and the inspector.

- **One formatter.** Code is laid out by the compiler's formatter at the project's `[format] line-length`. An edited method is recorded as `beamtalk fmt` would write it, which the compiler port already does. The IDE never lays out code itself; on a deployed system it shows the stored source, which was formatted before it was built.
- **Nothing is cut off.** A line too long for the screen wraps under its own indent, with no sideways scrolling, on a phone either. Wrapping is display only: copied code is the original text.
- **One authority for colour.** There are four sets of rules today: the TextMate grammar (VS Code and the GitHub extension), a regex list (`bt_highlight.js`), a scanner in the documentation generator (`commands/doc/highlighter.rs`), and the REPL, which uses the compiler's lexer. The lexer is the authority. The new screen adds no fifth: the browser uses `bt_highlight.js` for both editing and display, so it works on a deployed system without a compiler, and a shared fixture checks it and the TextMate grammar (`docs/development/architecture-principles.md`, Duplication). The fixture is source with the expected ranges and classes, generated from the lexer with one table from token kind to class. The tokenizer moves to a module without CodeMirror imports, so that the VS Code extension's test runner can check both. The documentation generator uses the lexer directly.
- **Links come from the compiler, not from colour.** A regular expression cannot tell that `at:put:` is one selector. Link ranges come with the source from the index that answers senders and implementors; on a deployed system only what the stored index resolves is a link, and the rest is plain code.
- **Diffs are code.** Their links work like those on a class page. Added and removed lines keep their colouring, and carry a `+` or `-` as well as a background colour.

### 8. Built inside the existing app, then the old screen is deleted

The new screen lives in `editors/liveview` at its own address (`/next`), with its own components and stylesheet. It shares the connection, session, sign-in and facade code. There is no `liveview-v2` directory. While both exist, the old screen gets bug fixes only.

The new screen replaces the old one when all of these hold:

1. Every operation in the facade's `@ops` list is reachable from the new screen, or is listed as dropped with a reason.
2. An Observer can use it, and sees nothing they cannot do.
3. It works with no agent installed.
4. It works with only a browser, from edit to commit, and to push once that exists.
5. The behaviour the old screen's tests cover is covered for the new one, or listed as dropped.
6. The owner has used it for daily work and says so.

Then it moves to `/`, and the old screens, their tests and their styles are deleted in the same change. The desktop app loads the same page; its only addition is the question in Decision 2 when a window closes during a turn.

### What the trial must answer

A first run with one agent is in [the evidence file](0169-agent-trial-evidence.md). Decisions 2 and 3 above include its results. They stay provisional, because the answers hold for that agent only and signing in on a server from a browser is untested (BT-6903).

1. **Can the agent be kept from editing files itself?** *(First agent: yes, with an allow-list.)* Most agents have file and shell tools of their own, which bypass the ChangeLog. ACP does not say how to turn them off. Candidates: the agent's own settings (`ex_mcp`'s Claude adapter accepts `disallowed_tools`), or a read-only view of the project. If neither holds up, the IDE must detect and show edits made outside it.
2. **Do agents try again** after a refusal that says approval is needed, or must the IDE send a follow-up message? *(First agent: it needs the message.)*
3. **Can an agent be signed in on a server from a browser?** *(Open. The first agent signs in through a terminal.)*
4. **Do agents accept `beamtalk-mcp` from the host, and only that one?** *(First agent: yes, if started without its own server configuration.)* ACP passes servers in `session/new`, but `ex_mcp`'s Claude adapter takes them only as launch options.
5. **How should the agent and the person share names like `alice`?** *(`Workspace bind:as:` works for this, with names the front makes unique and removes afterwards.)* The agent cannot join a LiveView session today. Either the workspace lets the token's owner share theirs, or a turn carries references to objects.

**When to stop.** If question 1 has no good answer for the agents people use, Decision 2 is reconsidered against alternatives B and D before Phase 3 starts.

## Prior Art

| System | What it does | What we take |
|---|---|---|
| **Pharo** | [PharoAgent](https://awesome.ecosyste.ms/projects/github.com%2Fpharo-llm%2Fpharo-agent) and [Evref-BL's MCP server](https://github.com/Evref-BL/mcp) let outside agents evaluate and compile in a live image; the latter works through Pharo's own tools, including the Epicea change log. | Agents should go through the system's own tools and change log. We found no undo for an agent's edits built on Epicea; Decision 4 is that step. |
| **Tidewave** (Elixir) | An [MCP server inside a running Phoenix app](https://readme.hex.pm/tidewave/0.8.3) that lets an agent evaluate code there. | Confirms the value of running-system tools. We found no per-method edits or list to undo. |
| **Zed** | [Hosts outside agents](https://zed.dev/docs/ai/external-agents) over ACP, each with its own sign-in. | The hosting model. Zed's agents edit files; ours edit a running system. |
| **Livebook** | Attaches to a running node from its own node. | Already our topology (ADR 0091). |
| **Smalltalk browsers** | Senders, implementors, inspectors, everything live. | Kept, as links instead of panes. |

For the Elixir side, [`ex_mcp`](https://hexdocs.pm/ex_mcp/acp_guide.html) starts and talks to several agents; [`managoat_acp`](https://hexdocs.pm/managoat_acp/readme.html) handles the protocol and leaves starting the agent to the application. We have read their documentation and not run them. The trial uses `ex_mcp` first; choosing it is not part of this decision.

## User Impact

- **Newcomer:** can ask in words and is shown real code and real objects in reply. The risk is learning to ask rather than learning the language, so answers link to the code they are about. "Live but not saved" is a new idea for someone used to files, so the unsaved count is always visible.
- **Smalltalk developer:** keeps browsing, inspecting and changing a live system, in fewer windows. They will miss several browsers side by side; back, forward and links are the replacement, and that is a real loss for some work.
- **Erlang/Elixir developer:** gets ordinary OTP pieces: a supervised process per conversation, no agent code in the workspace node, processes still visible in `observer`.
- **Operator:** decides whether an agent may run at all, which one, and for whom. They need to know that people who can connect can read the source, and that a hosted agent is a third-party program running as that account.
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

### Tension points
- Operators prefer A or D; people who write code with agents prefer hosting. No agent on deployed systems and none on shared fronts by default are the compromise.
- B and D contain better, and C is cheaper. The phases are ordered so that stopping after Phase 2b still leaves C.

## Alternatives Considered

### Do nothing
Agents keep working through MCP from other programs, and the cockpit stays. Rejected because people already work this way and cannot easily see, try or undo what the agent did.

### A separate `editors/liveview-v2` app
Rejected. The connection, session, permission and sign-in code would be copied, and the Docker image, release, CI and desktop app all point at `editors/liveview`.

### Two products: an agent view and a classic view
Rejected. Two sets of screens to maintain, and the person would have to choose before knowing what they need. One screen with the conversation hidden does the same job.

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
- **The permission questions can be mistaken for a sandbox.** They are not one.
- **Code and live values go to the agent's model provider**, and so does any file the agent reads, inside the project or not. Only fields a class declares secret are redacted. On a shared server, the front should run under an account that holds nothing else of value.
- **A running system contains text other people wrote.** An agent that reads it can be misled by it (prompt injection), and may hold `change` when it is.
- **The front is already the most sensitive program** (`docs/security/threat-model.md`), and now it starts third-party programs. The threat model must be updated before Phase 3 ships.
- We depend on a young protocol with a second version in preview, and on agents we do not control.
- A hosted agent costs memory, tokens and test runs, and can loop. Limits are the operator's.
- The front's packages grow: `beamtalk-exec` and `beamtalk-mcp` are not in its Docker image today, and neither is any agent.
- Two screens exist until the switch. If the list in Decision 8 is not kept to, both stay.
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
| **2c. Turns** | Token, asking, turn and person on ChangeLog entries, undo a turn. | Workspace, MCP, facade | EUnit, BUnit, MCP | L |
| **3a. Hosting** | The agent process, approval questions, conversation store, threat model. | LiveView, desktop, `beamtalk-exec`, packaging | LiveView suite with a fake agent | L |
| **3b. Review** | A large change sorted by thought needed. | LiveView | LiveView suite | M |
| **4. Remote** | Agent sign-in from the browser, the list of systems, and push once decided. | LiveView, desktop, workspace | LiveView, desktop | M |
| **5. Switch** | The checklist in Decision 8, then delete the old screens. | LiveView | Whole suite | M |

Phases 1, 2a and 2b do not depend on the trial. **Phase 2c does**, because the token and the asking are provisional, and so do 3a and the agent parts of 4. Phase 3b needs 2b but not 3a.

## Migration Path

- **People using the IDE:** nothing changes until the switch. `/next` is opt-in. Nothing changes for a workspace that never turned autoflush on, which is the default. Where it is on, a person's edits still go to disk, as do those of an agent in another program. A hosted agent's wait, and everything made after them waits too.
- **Protocol clients:** a grant of `execute` keeps its meaning. A client that reads access classes from the operation table must accept `change` and `save`; the protocol documentation and its generated table change in the same commit.
- **ChangeLogs on disk:** entries without a turn or person stay valid and show as "unknown".

## References

- Related issues: BT-6876 (this epic), BT-5727 (access grants), BT-5807 (private LiveView sessions), BT-6730 (`spawn_clean`)
- Related ADRs: 0040, 0058, 0082, 0091, 0095, 0096, 0097, 0113, 0114, 0125, 0157, 0165
- Documentation: `docs/development/surface-parity.md`, `docs/repl-protocol.md`, `docs/security/threat-model.md`, `docs/deployment/remote-liveview-ide.md`
- Protocol: [ACP v1 tool calls and permission requests](https://agentclientprotocol.com/protocol/v1/tool-calls), [ACP v1 session setup](https://agentclientprotocol.com/protocol/v1/session-setup), [ACP v2 migration](https://agentclientprotocol.com/protocol/v2/migration)
- Mock-ups (private to the owner; the decisions above are meant to stand without them): https://claude.ai/artifact/1LHLArVz6amtrFqomaYTmT
