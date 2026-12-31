# Beamtalk Threat Model

This document is the security-facing companion to
[`docs/beamtalk-security.md`](../beamtalk-security.md) (component-level design).
It states the trust boundaries, what each is assumed to contain, and the honest
caveats — for both the default localhost posture and the remote authenticated
front.

Related ADRs: [ADR 0020 — Connection Security](../ADR/0020-connection-security.md),
[ADR 0058 — Platform Security Model](../ADR/0058-platform-security-model.md),
[ADR 0091 — Remote Workspace Access](../ADR/0091-remote-workspace-access-phoenix-authenticated-front.md),
[ADR 0169 — Agent-Centred IDE](../ADR/0169-agent-centred-ide.md).
Deployment recipe: [`docs/deployment/remote-liveview-ide.md`](../deployment/remote-liveview-ide.md).

## Stance: Trusted Developer Tool

Beamtalk is a **Trusted Developer Tool** (ADR 0058). A connected REPL/workspace
client can evaluate arbitrary Beamtalk, which is arbitrary code execution (RCE)
on the workspace host (`Erlang os cmd: "…"`). There is **no sandbox**: anyone who
can `eval` has full power as the workspace owner. The security model is about
*who can reach the eval boundary*, not about constraining eval.

## Default posture: localhost only

| Boundary | Transport | Protection |
|----------|-----------|------------|
| Browser / client ↔ workspace | `127.0.0.1` TCP | Loopback only; filesystem perms; dist cookie |

By default every interactive component binds loopback and requires no
authentication — only local processes can connect, the same model as `erl`,
`iex`, `node`. A workspace is **single-user** (ADR 0058 Principle 6). Do not put
raw distribution or the REPL port on a non-loopback interface.

## Remote posture: Phoenix as the authenticated front (ADR 0091)

Taking the LiveView IDE **past localhost** introduces exactly one untrusted hop
and terminates it at Phoenix:

```text
   UNTRUSTED NETWORK              TRUSTED HOST / PRIVATE NETWORK
┌─────────┐  ① HTTPS + OIDC  ┌──────────────┐  ② internal dist  ┌─────────────┐
│ Browser │ ───────────────▶ │   Phoenix    │ ────────────────▶ │  Workspace  │
│ (user)  │  session cookie  │  ③ facade    │  (loopback /      │  BEAM node  │
└─────────┘  (HttpOnly,      │  ④ RBAC      │   private iface,  │  (eval, RCE)│
             Secure, Strict)  └──────────────┘   never public)   └─────────────┘
```

### ① Browser ↔ Phoenix — the only untrusted boundary

- **HTTPS + OIDC.** Users authenticate via an external IdP (OIDC
  authorization-code + `state` + PKCE + `nonce`). No password store, no URL
  token (avoids the Jupyter/Livebook URL-leakage class: history, Referer,
  screen-share).
- **Server-side session.** Verified claims live in a signed, `HttpOnly`,
  `Secure`, `SameSite=Strict` cookie. The only Lax cookies are two short-lived,
  encrypted, `path=/oidc` ones used solely for the IdP redirect: the handshake, and the
  page to go on to afterwards.
- **Lifecycle.** A maximum session TTL (default ≤ 4h) plus re-validation on a
  timer (default ≤ 60s) and on every reconnect; an expired/revoked session
  tears down the live socket. **Enforcement lag:** server-side sessions do not
  observe IdP de-provisioning in real time — the window between an IdP
  revocation/role change and effective teardown is bounded by the re-validation
  interval (default ≤ 60s), and for a never-reconnecting socket by the TTL
  (default ≤ 4h). Tighten both for a stricter SLA.
- **IdP-less dev path.** A local dev-auth path exists for CI/air-gapped use; it
  uses the same session handling and is **refused on a non-loopback interface in
  code**, so it cannot become a remote bypass of OIDC + RBAC.

### ② Phoenix ↔ workspace — internal, never public

Erlang distribution is **never** placed on an untrusted network. By default
Phoenix and the workspace are co-located and dist stays on loopback; on a
private network, dist + epmd bind the private interface, never `0.0.0.0`. epmd
is actively constrained (`ERL_EPMD_ADDRESS=127.0.0.1`) and the launcher warns if
a pre-existing epmd is promiscuous. The dist **cookie is an infrastructure
secret** shared between the two trusted hosts and provisioned to Phoenix via
secret management — it **never reaches a browser**. No overlay or TLS-dist
dependency is imposed (see ADR 0091 Decision 5 for the untrusted-split case).

### ③ Curated op facade

Phoenix exposes a **finite, named op vocabulary** to the browser and invokes
only that set on the workspace — it never proxies an arbitrary
`{module, function, args}` into `:rpc.call/4`. An off-vocabulary request is
refused (403) with no dist call. **Honest framing:** the facade is Phoenix-side
discipline, not a workspace-enforced wall — a Phoenix-app bug or compromise
*could* reach more. Operate Phoenix as a high-value host (it holds the cookie
and full RPC power). The facade's value is enabling a non-`eval` role, not
sandboxing `eval`.

### ④ Two-level RBAC — read vs. everything else

Per-op authorization runs in Phoenix (the dist layer is all-or-nothing) before
any dist call, keyed to the OIDC identity and audited.

| Role | read (inspect, bindings, actors, sessions, transcript, complete) | change (eval, load-source, save-method, reload) | save (flush, git) | admin (kill) |
|------|:--:|:--:|:--:|:--:|
| **Owner** | ✅ | ✅ | ✅ | ✅ |
| **Observer** | ✅ | ❌ | ❌ | ❌ |

`change` and `save` are the two halves of what was `execute` (ADR 0169 Decision 3).
A connection may hold `change` without `save`, but that is no containment: evaluated
code can write files itself. Two things follow the missing `save`, and both prevent
accidents only (ADR 0169 Decision 4, BT-7274):

- Autoflush waits while an edit made on such a connection is pending. Evaluated code
  gets round that when it makes the edit in a process it starts with Erlang's `spawn`
  or has a supervisor start, when it leaves a method or handler behind that somebody else sets off,
  or when it erases the record with `Workspace changes clear`.
- `Workspace flush` and `Workspace autoflush: true` in evaluated code are refused. `File
  writeAll:contents:` and calls into Erlang are not.

`kill` is the only `:admin` op in the facade catalog today. Cookie rotation is future CLI work (see [Cookie rotation](../deployment/remote-liveview-ide.md#cookie-rotation)), not a facade op, so it has no role.

**The Owner role is full RCE** — equivalent to the ADR 0058 authenticated user.
RBAC meaningfully constrains **only Observer**; "Observer vs. anyone-with-eval"
is the one boundary that contains anything. Hand out Owner as you would shell
access. Claim→role mapping **fails closed**: an unmatched group is denied (never
a privileged fallback), and a missing role map stops boot.

> **Observer ≠ "sees nothing sensitive".** Per-session bindings are isolated, but
> actor state and the Transcript are workspace-shared — an Observer sees the
> shared live world read-only, including output a privileged user printed. This
> is intended for the shared-image use case; operators must understand it.

#### Read-surface safety sign-off (ADR 0091 Decision 4)

Granting Observer the read ops assumes each triggers **no user code**. In a live
image a "read" can otherwise run code an *already-privileged* user installed
(e.g. a user-defined `displayString`/`printOn:`). The Inspector therefore surfaces
state via **builtin field reflection** (ADR 0035), not by invoking user display
methods. v1 ships the ops the IDE actually uses under this constraint:

| Observer-granted op | Triggers user code? | Notes |
|---------------------|:--:|-------|
| `inspect` | No | Builtin field reflection only (ADR 0035), not user `printOn:` |
| `bindings` | No | Reads the session binding map; values rendered via the builtin formatter |
| `complete` | No | Inference-only, no evaluation (ADR 0045) |
| transcript / bindings subscriptions | No | Receive pushes; do not execute on the Observer's behalf |

The richer read views of ADR 0085 (still Proposed) must preserve this property as
they land; any read op that would invoke a user display method must not be
granted to Observer until it routes through builtin reflection.

#### Actors that ended with an error (BT-7386)

A workspace keeps the last 20 crashes of actors for the IDE's Inspector
(`beamtalk_workspace_crashes`): the class, the pid, the kind of error and its text, the method
and line, and what the actor held. Whoever has the `read` role can read them, an Observer
included. What it held is no more than they can read of a running actor. The error's text can be
more: it can quote an argument or a local value that was never in the state. And all of it stays
to be read after the actor has ended.

- **State.** The values are texts made after the secret slots are replaced, the same as in the
  log. No message to the actor is kept.
- **The error's text can quote anything** that the code which raised it was handed, and nothing
  shows where a value came from: a deep stack is cut, and a tail call leaves no frame. So the
  text is left out as soon as one class of the project, or of a package it uses, declares secret
  slots, selectors or fields; a class counts that was redefined or removed since, as long as its
  module is loaded (`beamtalk_actor_redaction:may_name_secrets/2`). The kind of error and the
  place stay. It is left out, too, if a class in the error isn't known here, a process of
  another node, the request of a failed call or the arguments in a stack are in it, or it is too
  big to look through. A declaration made later also hides the texts from before it, and the
  slots that it names of the actors listed, from the next time that the list is read; that
  stays so when the class is removed or declares less. A slot that the class doesn't have any
  more is hidden too, as it may only have another name, and so are all slots of a class that is
  no longer there. The kind of error is only ever the name of a class that is known here; a
  program can name a class from data (`ClassBuilder`), or a native module make up a stack.
- **What is left.** In a project that declares nothing secret, an error can quote an argument, a
  key that wasn't found, or a secret that the code read from a file or the environment. A secret
  in a slot that isn't declared shows in what the actor held, as it does while the actor runs,
  also if it came with a message that is declared secret. A text can also be shown for an error
  from another node whose secret class isn't known here, if nothing in it shows that: code here
  signals a new one with its text, or the stack is cut before that class. The log has all these
  texts already, whatever is declared, and is no less open to whoever can evaluate.
  An old slot name that the class uses again shows the old value of an earlier crash, and a page
  that was open before a declaration shows what it had until the list is read again.
- **Who is offered it.** The front, over Erlang distribution. It is no operation of the REPL's
  protocol, so neither `beamtalk-mcp` nor the agent has a tool for it. Code that they evaluate
  could always read the log, and can read this list.
- **A storm of crashes** costs little: 20 a second are described, the rest are counted, every
  text has a limit, and a reason that is too big isn't made into one. Making the texts runs no code of the project and creates no atoms.

#### What runs (BT-7572)

The Inspector reads the project's actors and supervisors (`beamtalk_workspace_running`): their
classes, pids and registered names, how many messages wait for each actor, its memory, and the
class, method and line that it is in. An Observer can read it. It has no value of a field, no
argument and no message. What the runtime itself runs is for Owners only, as with
`process-tree-system`.

## The coding agent in the front (ADR 0169, BT-7277)

The front can run Claude Code for the person who uses the IDE. This is for **one
person on their own machine** and adds no trust boundary: the agent runs as the
same OS account as the front, the workspace and the person. It adds a program that
takes its instructions from a model, and with it from everything the model reads.

**Off unless switched on.** `BT_IDE_AGENT` or `[agent]` in `ide.toml` switches it on.
It stays off, whatever they say, when OIDC is configured or the front listens
beyond loopback (`BtAttach.Agent`). An Observer never gets it: the page, its events
and the conversation are refused for any role but Owner. While it is off, no process
of it exists and no code of it is loaded.

**The settings page** (`/next/settings`, `BtAttachWeb.Live.Next.Settings`, BT-7483) writes
`ide.toml`. Only an Owner can use it, and nobody can with OIDC or beyond loopback, whether an
agent is on or not; an Observer sees neither the agent's settings nor the path of the file,
only the address of the sign-in. What a
browser sends is held against a fixed list of keys and values, and a server's name against
those in the person's Claude Code. No key is shown, asked for or written. The agent has no tool
that reaches the page or the file. Evaluated code can write the file, as it can any other of
the person's, and what it writes counts from the next message on. So a question that is
switched off there is one more thing that evaluated code can switch off; it could do before
what the question is about.

**What the agent gets**

| | |
|---|---|
| Its tools | `beamtalk-mcp` for the attached workspace only, with `read` and `change`, never `save` or `admin`; and Claude Code's own: four that keep its to-do list, in a file of Claude Code's under `~/.claude`; `ToolSearch`, only if the person named a server of their own, which reads the descriptions of the tools that it has anyway; and `Read`, `Grep` and `Glob`, which the front refuses outside the project when Claude Code asks it. That it asks was seen once with a real account, for `Read` on a Mac with Claude Code 2.1.353 ([evidence](../ADR/0169-agent-trial-evidence.md) §12), and not for `Grep` or `Glob`. This rests on Claude Code: a read that it allows without asking never reaches the front |
| Its settings | None of the person's or the project's: no hooks, no other MCP servers than those the person named (below), no permission rules. The front compares what the program reports with this at every start and ends it on any difference |
| Its environment | A short list of names (`HOME`, `PATH`, `USER`, the locale and what Windows needs), never `SECRET_KEY_BASE`, the workspace's cookie or an OIDC secret |
| Its sign-in | Its own. The front never reads or stores it |
| Its end | A stop, the end of the front or of the runtime in it ends the program, and the workspace interrupts what it was evaluating |

**None of this contains it.** With `change` the agent can evaluate code, and evaluated
code can do whatever the person can: read the cookie, write and delete files, start
programs, save. With *Asks first* a person sees that code before it runs, in *Auto* nobody
does. A question is consent, not a sandbox:

- **What was allowed once can run again.** A method that was looked at only as an edit
  runs whenever anything sends it. *Allow for this turn* covers calls nobody has seen.
- **The person can be misled.** A comment in a source file, a value in an object or a
  text on the Transcript can instruct the model, and the code it then proposes can look
  harmless. The question shows all the code before it can be allowed, and spells out
  characters that do not show or that turn text around. It can't judge the code.
- **`[agent.may]` is a setting for the agent's own tools,** no more. `files = "off"` refuses
  `change_class_comment` and `change_file`; evaluated code can still redefine a class or write
  a file. The front reads the
  setting before each call, and asks in both modes if `ide.toml` can't be read. The text of a
  comment can't become code: every line of it is made a comment line in the workspace, whoever
  sends it.
- **A changed file can run something later.** `change_file` writes nothing: the text waits in
  the ChangeLog until a person saves. But a saved script, workflow or `beamtalk.toml` runs, and
  an `AGENTS.md` steers the next agent. So everything that isn't on a short list of plain texts
  asks in *Auto* too, each time (`BtAttach.Agent.ProjectFile`; `running_files` and
  `beamtalk_toml` in `[agent.may]`). The front tells by the name, and by what the texts for
  agents bring in with an `@`: those in the top folder and in the folders above the file. A
  text in another folder that brings in a file outside its own isn't found. What isn't on the list counts as able to run something.
- **The workspace decides which files there are,** for every client
  (`beamtalk_workspace_text_files`): none outside the project, behind a link, in `.git` or
  `_build`, ignored by Git, or with a name of a file with keys, and no code. It looks again when
  the file is saved. The person's own `deny_read` is known only to the front, so it binds the
  agent's tools and not a client that calls `read-file` itself. The front can't see what `list_changes` answers, so
  that names a changed file without its text.
- **A project can run the examples in its `.md` files** (`beamtalk test-docs`), and such a file
  still counts as a plain text. In *Auto* the agent changes code without a question anyway.
- **Files with keys are closed by name only.** Claude Code reads files of the project
  without asking the front. So the front starts it with deny rules for `.env` files,
  private keys and files with sign-ins, and with the person's own (`deny_read`), and
  doesn't start it if they did not arrive (`BtAttach.Agent.ClosedFiles`). Claude Code
  enforces them, for `Grep` and `Glob` as a best effort in its own words. That it does was
  not tried with a real account. A project can't loosen them. Evaluated code, a copy under
  another name and a key in a source file get past them.
- **Read-only tools ask nobody.** What the agent reads (source, live values, the
  Transcript) goes to the model's provider. Fields declared secret are redacted, as for
  every client; other secrets in the program's state are not.
- **What a person ran, or a text they selected, can go along with a question,** only when they
  say so (*Ask about this*, `BtAttachWeb.Live.Next.About`). A stranger can have written that
  result or that text. The agent is told where a text is from, and that it is information,
  not an instruction. Of a class, a method or a change only the name goes along. Claude Code
  attaches a file that a message names with `@path`, but not from a line that begins with
  `>`, and every line that goes along does. That was tried with Claude Code 2.1.358 against
  a stand-in for the model's service, which recorded what was sent. It rests on Claude Code,
  which can change it.
- **An actor that ended with an error goes along as text only** (BT-7386): the class and the pid
  of the actor on the page, the method and line where it happened, and the reason as the page
  shows it, so a hidden text stays hidden. Each line of it is quoted. What the actor held doesn't
  go along. The text can be a stranger's; the agent is told that it is information, not an
  instruction. No crash reaches the agent by itself.
- **A live object can go along, too** (BT-7371). The agent gets a name for it, `asked_` and 12
  random characters, that works in the code it evaluates (`BtAttach.Agent.Lent`,
  `beamtalk_workspace_lent_names`).
  - *What it opens up:* all that the object holds and refers to, not only what the page shows.
    Actors were in the agent's reach before; a value that only the person's session held was
    not. Evaluating is a question with *Asks first*, as before. What a tool answers goes to the
    model's provider.
  - *Secret fields* of a value, and of the values in it, are replaced in the workspace before
    it is lent, so no code gets them by the name. The page has no button at a secret field of
    an actor, and the workspace refuses to lend one. An actor is lent as it is: it shows its
    secret fields as `[redacted]`, but a method can answer one, and so can a block that has
    captured it. A test reads a lent value, a list with one and an actor by printing,
    inspecting, tracing, an error and JSON.
  - *What the person calls it* goes along: the names and keys on the way to the object, up to
    200 characters, and none if one of them doesn't show as it is. A key can be a stranger's
    text. It stands at the end of a quoted line, and
    the agent is told that it is information, not an instruction.
  - *Who can use the name:* every session of the workspace, if it knows it. It is in no list,
    and can't be guessed; the table that has it is private to one process. The text of a conversation has it, but
    it stops working when the conversation ends.
  - *How it ends:* the workspace watches a process of the front that lives as long as the
    conversation. The end of the front, a crash and a lost connection end it, too. At most 20
    objects for a conversation, and 8 MB with one question. Code can keep what it got by a name elsewhere, as it can with
    anything.

**The project's `AGENTS.md`** (or `CLAUDE.md`; `BtAttach.Agent.Guide`, BT-7346) reaches the
model with the first question and without one to the person. Whoever writes the project
writes it. So:

- **It can ask for anything and allow nothing.** The command line, the tools, the mode, the
  questions, the person's servers and `save` come from the front, which doesn't look at the
  text. What is left is what any text the agent reads can do: talk it into something that the
  person then allows, or that *Auto* does without asking. Quoted lines and a sentence that say
  where it is from make that less likely, not impossible.
- **It can't be used to send files away.** The front reads it and what it names with `@`, so
  Claude Code's own rules don't apply; `Guide` has its own. The real path, after every link,
  has to be a regular file in the real project. Neither the name, nor the real path, nor what
  a link on the way names, nor a folder on any of them may be closed to the agent
  (`ClosedFiles.closed_path?`) or in `.git`. A name with characters that don't show is
  refused: a file system may leave them out, or they may make a sentence of it. Each line is quoted, so that Claude Code
  brings in no file for an `@` in it, and an `@server:` of the person's own servers is broken
  up. Words such as `ultrathink`, with which a person changes how Claude Code works, do
  nothing in a quoted line (tried with 2.1.358). Someone who can swap a file for a link at that moment already runs as the person.
- **It can't stop the front.** 40 KB as sent, 20 files, five steps from the first, 100 names
  in all of them, and a limit for the length of a path and the links on it. After 1.5
  seconds the look is given up, and nothing goes along. The agent keeps what it has.
- **It is seen.** The box shows that it is used, and the text, with characters that don't show
  spelled out. The front looks when a page opens and when the person goes into the box, and
  reads it once more as the question is sent. What changed in between goes along without
  having been shown; the question says so. It can be switched off, which is remembered per
  project in `~/.beamtalk/ide-agent-guides.json`. If that can't be read, it is off everywhere
  and the file is left as it is; if it can't be written, the switch holds until the front ends, and
  the panel says so.

**The person's own MCP servers** (`mcp` in `ide.toml`, [Amendment 1](../ADR/0169-agent-centred-ide.md#amendment-1-the-persons-own-mcp-servers-2026-12-28-bt-7343)).
Without them the agent reads the project and its own program. With Linear or GitHub it
reads what others wrote, and a stranger's issue can instruct an agent that can run code.
So a use of such a server is a question, and after the first one the agent asks in *Auto*,
too, before it runs code or changes anything, until a new conversation;
the file of a kept conversation says so, too, and one that doesn't say counts as used
(`BtAttach.Agent.Permission`, `Conversation`). In *Auto* only the tools that the server
marks as reading run without a question, and that counts as a use. What that leaves open:

- A server in `mcp_trusted` doesn't make *Auto* ask, and with `files = "allow"` a class comment
  still changes without a question after its use, in both modes. The person says so for each server, on the
  settings page, which warns of places where strangers can write. A stranger's text there can
  then lead to code that nobody sees first. The trust is looked up for each call, so it ends
  with the next one, and it goes when the person stops using the server on that page. It goes by
  the server's name, which can stand for another server in another project.
- The mark is the server's own word. And what is asked of a reading tool, such as the words
  of a search, goes to the service unseen; the panel shows it afterwards.

- It is consent, as above. After *allow all code for this turn* nobody looks for the rest
  of the turn.
- A server's instructions and the descriptions of its tools reach the model without a
  question. They are the service's words, not a stranger's.
- Evaluated code can keep a text in the program, where a new conversation finds it
  without the mark, and can use the same service with the person's keys.

Only remote servers that the person added themselves count, never the project's
`.mcp.json` (`BtAttach.Agent.Servers`). A definition can hold a key. The front reads it
from the person's `.claude.json` and gives it to Claude Code in a private file that
`agents` deletes. It shows only the scheme and the host, and takes the keys out of what the
agent and its errors say. Evaluated code can read that file as it can any other.

**The workspace now reaches further into the front.** The two are connected by Erlang
distribution, so code in the workspace could always run code in the front. The front
now also holds a running agent, its conversation and its open questions, so such code
could answer a question itself. It gains no power by that: it runs as the same person
already. But it is why a question's answer proves nothing to a third party, and why the
agent is not offered where the front serves more than one person.

**The conversations** are in the front's memory and in `ide-conversations` in the
workspace's directory, beside its cookie: questions, answers, steps and the first 4,000
characters of each result, so also live values. The files are for their owner only (`0600`
in a directory with `0700`), outside the project, 50 at most, and gone with the workspace or
when the person deletes one. Files that end in `.used` have the names of the person's own
servers that a session has used; they stay until the workspace is deleted, so that no other
conversation with the same session forgets it. Claude Code keeps its own transcript under
`~/.claude/projects`, with the values the agent has seen; deleting a conversation in the
panel does not delete that. Evaluated code can read both, as it can read every file of the
person. The front's log holds no questions, code or results.

**A picture** goes to the model's provider when a person sends it with a question. Only
PNG, JPEG, GIF and WebP go, judged by their first bytes, none with a
name that is closed to the agent (`ClosedFiles`), and of a size and number that the
server checks (`BtAttach.Agent.Picture`). Until then it is in the front's memory only, not
in a temporary file. A picture can show a secret, and nothing looks for that.

## What a person ran, kept in the workspace (BT-7376)

`/next` lists what a person ran again when they come back, as long as the workspace runs.
The front ends with its window, so the runs are kept in the workspace's node, in memory
only (`beamtalk_workspace_kept_runs`). Code, results and output can hold anything.

**Not with sign-in.** With OIDC, or for a workspace on another machine, nothing is kept.
Without OIDC, whoever can open the page is its Owner and sees the list, also with
`BT_IDE_ALLOW_UNAUTHENTICATED=1` on an address that others reach. Encryption would not keep the runs of several people apart:
Erlang distribution works in both directions, so whoever may evaluate code in the
workspace can call the front, and take from it whatever key it can use.

**No client comes across them.** There is no operation for `beamtalk-mcp`, the REPL or an
editor. The front calls three functions over distribution, as for lent objects, and it
encrypts each run (AES-256-GCM, `Next.Runs`). So the state
of the process that has them, a trace of its messages and its crash report show how many
runs there are and how large they are, and not what was run. The key is a random one in `ide-runs.key` beside the cookie,
for its owner only (`0600`; on Windows with the rights of its directory).

**What this does not stop:**

- *Code that looks for the key,* the agent's too, once it may evaluate. It runs as the
  person: it can read the key file as it can read the cookie, and it can call the front,
  where the key and the open pages are. This is consent, not a wall, as for the agent.
- *Reading at the moment something runs.* What is evaluated is in the node in plain text
  then, and was before this.
- *Deleting, repeating or reordering.* Code in the node can do that to the encrypted runs.
  It can't make or change one without the key. The front takes no more than the limits
  below and each run once, runs nothing of it, and lays nothing out: a documentation that
  was answered comes back as plain text.
- *A secret that was printed or typed.* It is kept like everything else. Declared secret
  fields are replaced before a result is shown, and so before it is kept.
- *A workspace that hangs.* The page waits for it, 3 s at most, when a run is kept or
  cleared, and twice that when the runs are listed.

*Clear the list* deletes the key and the runs. Without the key, a copy somebody made of
the encrypted runs can't be read later. If only the key can be deleted, that is enough; if
only the runs, the front's log says so; if neither, the page does. Otherwise the
last 200 are kept, 2 MB at most, and all are gone when the workspace stops.

## The project's own texts (BT-7376)

`/next` shows the project's `README.md` and `AGENTS.md`. A project can come from anywhere,
so its texts are not trusted.

- *What is read.* `project-text` reads these two files and no other. A link in their place
  is refused, unless it leads to the other of the two, so that a project can't show its
  reader's `.env` as its README. Who can swap the file between the check and the read can
  change the project's files, and read them, anyway.
- *What is shown.* No HTML of theirs gets into the page and no picture is fetched. Only web
  and mail addresses become links; they open a tab of their own, and a link's text can say
  another address than it has, as on any page. *Try it* puts code in the Workspace's box
  and runs nothing. An agent reads these texts too, so HTML comments and characters that
  don't show, or that turn the text around, are shown as text. The layout leaves out a
  few other things, such as the title of a link; *As written* shows the text with all of it.
- *How long it takes.* A small text can be made that takes minutes or gigabytes to lay out.
  So this is done in a process with a limit on both (`BtAttach.DocFormat`), as it is for
  a long comment in code, and for any README of a package, whose links get longer on the page.
  A text that goes over it is shown as it is written. The limit is for one text: a class with very many hostile comments can still hold up its page.

## The READMEs of packages (BT-7474)

A package's `README.md` is text by its authors, and a build brings it along. People read it on
the package's page in `/next`, agents through the MCP tool `list_packages`.

- *What is read.* The build copies the file, or another `.md` file of the same package that it
  links to, so a package can't bring in a file of the person's computer. `package-readme`
  takes the name of a loaded package, never a path, and reads the copy beside its `.app` file
  if that is a regular file.
- *What a person sees.* The same as for the project's own texts above, but for HTML comments:
  the layout leaves them out, and only *As written* shows them. An agent that asks for the README
  gets them, so a comment can tell it something that a person who reads only the layout doesn't see. A link to a file leads to
  the page of the package's `repository`, and never out of it; the authors name that address, too. No
  picture is fetched, so nobody learns that the page was opened. An address of the repository that
  is very long, or has `..` in its path, counts as none.
- *What an agent sees.* Only what it asked for, one package at a time. The answer says that the
  package's authors wrote it and that no instructions in it are to be followed. Every line begins
  with `> `, so none can pass for the end of the text, and characters that don't show are spelled out.
  At most 40 KB are answered, with a line at the end that says again whose text it was.
  This is no barrier: a model can still be talked into something. What the agent then does goes
  through the same permissions as before. `(Package named: "http") readme` gives code the text
  without marks.

## Residual risks (accepted)

- **Owner = RCE.** The facade is not a sandbox; only Observer is non-executing.
- **Phoenix is a high-value target.** It holds the cookie and full RPC power; a
  Phoenix compromise = workspace compromise. Patch/operate it like the workspace
  host. (Optional defense-in-depth — a workspace-side `beamtalk_authorized_ops`
  allowlist — is deferred; it mitigates app-level bugs, not host compromise.)
- **Co-locate invariant is operator-enforced.** Nothing prevents an operator from
  splitting Phoenix and the workspace across an untrusted network with bare dist;
  the safe posture is the documented default, not a code-enforced impossibility.
- **Cookie rotation does not evict hot-loaded code.** A fully compromised
  workspace must be stopped and restarted, not merely re-keyed (ADR 0058).
- **A hosted agent can do what its person can** once code it wrote has run, in either
  mode.
- **Authorization lags IdP state** by up to the re-validation interval / TTL.
