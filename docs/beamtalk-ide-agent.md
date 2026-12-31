# The Agent in the IDE

The LiveView IDE can run a coding agent beside the Workspace, at `/next`. You ask it
something, it looks at the running program, changes methods and tries them, and you
watch, answer and stop it. The first one is Claude Code, with your own account.

It is new and off by default. It is for one person on their own machine.

## Switch it on

You need:

- **Claude Code**, installed and signed in. Run `claude` in a terminal once to check.
- **Beamtalk**, in the same version as the IDE. The IDE starts `beamtalk-mcp` and
  `beamtalk-exec` from it.

Then switch it on in the IDE's [settings](#settings) and start the IDE again. Or write it into
`~/.beamtalk/ide.toml` yourself:

```toml
[agent]
provider = "claude"
```

For one start, `BT_IDE_AGENT=claude` does the same, and `BT_IDE_AGENT=off` switches it
off. In `/next`, the box of the panel on the right now has a switch, *Run* and *Ask*.

It stays off if the IDE has a sign-in (OIDC) or listens beyond your own machine. The
IDE's log then says so when it starts.

## Settings

The gear at the top right, ⌘, or Ctrl+, opens the settings. They are in `~/.beamtalk/ide.toml`,
and the page shows what that file says. You can still write it by hand: the page changes only
the line you click, and your comments stay.

- **Agent:** on or off, the model and the effort that *Default* stands for, the longest turn, and
  whether a new conversation starts in Asks first or in Auto. An older conversation always opens in
  Asks first.
- **When the agent asks:** what it asks you before it does it, and *Ask*, *Allow* or *Off* for
  [files and comments](#files-and-comments), `beamtalk.toml`, files that can run something, and
  [saving](#saving) and [committing](#committing), with a removal, with changes that aren't the
  agent's, or to the main branch.
- **Connections:** [your own servers](#your-own-servers-linear-and-github).
- **Closed files:** [files that the agent may not read](#files-that-hold-keys).
- **Look:** light or dark, and the size of the text. That is kept in your browser, not in the file.

What you set counts from your next message on, only on and off with the next start of the IDE. A
running turn goes on as it was. If a variable such as `BT_IDE_AGENT_MODEL` sets a value, the page
names the variable, and you can't change it there.

If the file has a mistake, the agent keeps the model, the time limit and the closed files it had,
and begins no conversation in Auto until it is right again. If the file can't be read at all, the
page names the line and changes nothing, and the agent has no server of yours and trusts none.

The agent has no tool that changes these settings, and you are the only one who can click there.
[Code that it runs](#this-is-no-wall) can still write to your files, this one included. With a
sign-in, or if other machines can reach the IDE, the page only shows the settings.

## One box: Run or Ask

What you run, what you ask, and what the agent says and does stand in one list, in the
order in which it happened. The box below it does what its switch says:

- ***Run*** evaluates the text as Beamtalk, in your own session.
- ***Ask*** sends the text to the agent.

⌘. or Ctrl+. switches. The box stays as it is until you switch it, and what you have
written comes along. It never guesses. If you run a sentence and it fails, a link offers
*Ask the agent instead*, and at a question that looks like code one offers *Run it
instead*. Nothing happens until you click.

- **The agent doesn't get what you run**, unless you want that. Point at an entry and click
  *Ask about this*: its code and its result go along with your next question. A line above
  the box says so, and the cross there leaves it out.
- ***Ask about this* is also at a class, a method and a change** (the speech bubble). Only the
  name goes along, and the agent looks up the rest. If you select text on the page or in the
  list, a button comes up beside it, on a phone at the lower edge: that text goes along, 4,000 characters of it at most, with
  the place it is from. ⌘J or Ctrl+J does it from the keyboard, and takes what is open on
  the page if nothing is selected. Up to 5 things go along with a question. What you have
  written stays in the box.
- **In the Inspector it takes the object itself**, or one value that it holds: the speech
  bubble is beside the object's class, and on the row of a value when you point at it. When
  you send the question, the agent gets a name for the object, such as `asked_7fk2q9xw3mpt`,
  and can work with it in code, which asks you first as always. A few things to know:
  - **It can read all of the object**, not only what the page shows, and what it reads goes to
    the model's provider. In *Auto*, nobody asks you before code runs.
  - **Fields declared secret stay out.** One that is declared with `secretFields` reads
    `[redacted]` in what the agent gets, and one of an actor (`secretState`) has no speech bubble. A
    method of an actor can still answer it.
  - **You and the agent have a name each for it.** The conversation shows yours, which goes along
    so that the agent can say it. Code that the agent runs has the other one.
  - **An actor is live.** It can have changed or ended when the agent looks. A value is as it
    was when you clicked.
  - **The name lasts as long as the conversation.** With *New conversation*, another
    conversation, or the end of the IDE it is gone, and an older conversation says so: click
    the bubble again. A conversation keeps the last 20, and
    one that is very big can't go along. They are in none of your lists of
    names.
- **Of an actor that ended with an error it takes text only**: its class, the error, and the
  method and line where it happened. The Inspector lists the last of them under *Ended with an
  error*. The agent isn't told of one by itself.
- **You and the agent have sessions of your own.** A name you give a value is unknown to the
  agent, and the other way round. Open a step that ran code and click *Run it here* to
  run the same in yours. Classes, methods and actors are the same for both, and *Ask about
  this* gives the agent one object of yours.
- **The round button at the top clears what you ran** from the list. *New conversation* starts
  an empty one with the agent; what you ran stays.
- **You can run code while the agent works.**
- **The page beside it can go.** The cross at its top, or Esc on the page, closes it, and the
  conversation has the room. Open anything, or go back in the browser, and the page is there
  again. The line between the two can be moved; a double click puts it back.
- **On a phone** the conversation is below the page, and has more room while the agent asks for
  permission. Closing the page gives it the whole screen.

## Work with it

- **Enter sends**, Shift+Enter makes a new line. While the agent works, the
  square button stops it.
- **You can write on while it works.** The agent reads your message at its next step, when the
  command that runs now has ended. Until then it stands above the box as *Not read yet*.
  - **It answers no open question,** whatever it says. Answer that with its buttons. Until
    then your message is *Read after your answer*. The agent may ask for the same again when it has
    read a "yes" there, and that needs a button, too.
  - **To send it when the agent is done,** press Alt+Enter, or click the small arrow beside the
    round one. It is then *Next*, and the arrow in its line sends it at once after all. A command of
    Claude Code (`/compact`) always waits.
  - **The pencil puts it back into the box,** and the cross takes it back, as long as the agent hasn't
    read it.
  - **If you stop the agent, or a turn fails,** it is *Not sent*: send it with the arrow, change it,
    or take it back.
  - **After an error of the model's service**, such as "overloaded", *Try again* sends the same
    question once more.
  - **It belongs to the turn that runs.** What you allowed for the turn stays allowed. If you have
    chosen another model or effort in the meantime, or switched `AGENTS.md` on or off, messages
    wait for the end of the turn, so that your choice holds for them.
- **If you are elsewhere when it asks something,** the title of the page begins with *● Waiting
  for you*, so the browser's tab shows it. The desktop app also shows a sign on the Dock or
  the taskbar. It makes no sound, and goes when you come back or have answered.
- **Pictures go with a question:** paste one, drop it on the box, or choose it with the
  picture button. The cross takes it off again. Up to 5, each of 3.75 MB and 8000 pixels
  on a side at most, as PNG, JPEG, GIF or WebP. They leave the IDE when the question is
  sent, and the list then says how many there were. Claude Code keeps them in its own record.
- **Each step is one line,** and steps that follow each other become one line when the agent
  goes on. Click it to see them, and a step to see what came back. An answer is always
  shown whole.
- **A class the agent names as code is a link** that opens it on the page, if it is loaded.
- **For longer work the agent keeps a to-do list.** It is one line above the box, with what
  it does now and how many are done. Click it for all of them. The list is the agent's: it
  decides whether to keep one, and it goes when the turn is over and all is done.
- **A small ring beside the model shows how full its memory is,** once the first answer is
  there. It turns amber and says the number when it is nearly full. Claude Code then sums
  the conversation up by itself and goes on; the conversation says when it did, and details
  can get lost. For something new, start a new conversation: click the ring, or use
  *New conversation* above.
- **Closing the tab stops nothing.** Open `/next` again and the conversation is there,
  also with an open question. Stopping the IDE ends the agent; the conversation is
  then among the older ones. In the desktop app closing the window stops the IDE, so
  the app asks first if the agent is at work.
- **The clock at the top lists the older conversations** of this workspace, the latest 50.
  Click one to read it, and ask to go on with it; it starts with *Asks first* again. The cross
  deletes one. They are files in `ide-conversations` in the directory of the workspace,
  readable by you only, and go when the workspace is deleted. What the agent remembers is
  in Claude Code's own record, which it deletes after 30 days if you haven't set another
  time. An older conversation can then still be read, but the agent doesn't know it any
  more. Deleting one here doesn't delete that record.
  A file with the names of your own servers that the agent used stays, too.
- **Under an answer stands what it changed,** if anything: *3 changes in Cart and Receipt*,
  and *Undo*. One click takes back all that was changed for this question, and nothing of
  other questions, other agents or yours. What it would leave stands there before you click:
  *You have edited 1 of them since, it stays*. After it the reasons are listed; what is saved
  already stays too (then Git can bring back the file). Stop
  the agent first if it still works on the question. The conversation keeps what was undone,
  and the agent is told with your next question, not with a message that it reads while it works.
  What it changed after such a message belongs to the question it was working on, so *Undo* takes
  back both. This also works in an older conversation
  and after the IDE was restarted, as long as the changes are in the list. When the project
  is restarted, changes that aren't saved are gone, and the line says so.
- **An undo can be taken back** with *Put back*, beside what was undone, as long as you don't
  leave the page. The methods run again as the agent wrote them, not saved, as before. A
  method that was edited after the undo stays as it is.
- **"1 more change by an agent then"** means that a change was made in this time of which the
  IDE can't say for certain what it was for. It is not undone with the question. Look at it
  in *Changes*.
- **What it changed is also under *Changes***, marked *Agent*, with the question it was made
  for. Click the question to see only its changes, and to undo these. A change is live at
  once and not saved. Undo one change, or all of the agent's with *Undo the agent's changes*.
  What you edited or tried out afterwards stays, and the page lists what it left and why.
  Only a try of what the file says anyway is taken back too. While your try of something
  else runs, saving still writes the agent's edit under it. If you don't want that edit,
  undo your try first, then the agent's changes. If you switched autoflush on, it waits
  until the agent's changes are saved or undone.

## Asks first and Auto

This switch, in the box while it is on *Ask*, says what the agent may do on its own. Where
there is little room, one button names what is on; click it to switch.

| | Reads | Changes the program, runs code | [Saves](#saving) |
|---|---|---|---|
| **Asks first** (normal) | yes | you decide each time | you decide each time |
| **Auto** | yes | yes | you decide each time |

With *Asks first* the agent stops and shows what it wants to do: the code, or an edit as a
difference to the method that runs now. You can

- **allow it once**;
- **allow it for this turn**: the same tool, or for code *all* code, until the agent is
  done with your question;
- say **don't**, and tell it why or what to do instead.

If the code is long, you have to open all of it before you can allow it. A question
waits as long as you like. The switch never answers it: the other mode counts from the
next thing the agent wants to do.

A turn ends after 30 minutes of work; waiting for you doesn't count, and the time starts
over when the agent reads a message of yours. Set another limit
in the [settings](#settings), with `turn_minutes = "60"` under `[agent]`, or with `BT_IDE_AGENT_TURN_MINUTES`.

## Files and comments

The agent also changes comments of classes, and files that aren't code, such as `README.md`,
a script or `beamtalk.toml`. Like a changed method they wait in *Changes*, where you see the
difference, and save or undo them. Until you save, programs and tests read a file as it was.

You can do the same: *Edit comment* on the page of a class, and *Open a file* beside *New
class* for any text file of the project by its path, also a new one.

What the agent may do here you set on its own, in the [settings](#settings) or in `~/.beamtalk/ide.toml`:

```toml
[agent.may]
files = "ask"
```

| `files` | With *Asks first* | In *Auto* |
|---|---|---|
| `"ask"` (normal) | you decide each time | changed without a question |
| `"allow"` | changed without a question | changed without a question |
| `"off"` | refused | refused |

**Two kinds of files always ask, in *Auto* and with `files = "allow"` too,** and there is no
*allow for this turn* for them. Each has a line of its own under `[agent.may]`:

| | Which files | Why |
|---|---|---|
| `beamtalk_toml` | `beamtalk.toml` | another dependency brings code that runs with the next build |
| `running_files` | everything that isn't a plain text: scripts, `Makefile`, workflows, whatever is in a folder that begins with a dot; and `AGENTS.md`, `CLAUDE.md` and the like, with the files that they bring in with an `@` | it can run commands, or tell the next agent what to do |

`"allow"` makes such a file like any other, so `files` decides. `"off"` refuses only these.
Plain texts are `.md`, `.rst` and `.adoc`, files called `LICENSE`, `NOTICE`, `CHANGELOG` or
`README`, and `.txt` files under `test/fixtures`.

After [a server of yours](#your-own-servers-linear-and-github) was used, `"allow"` asks as well,
unless you trust that server. A value or a name that the IDE doesn't know, or a file that it can't read, asks in both modes. A
change of the setting counts from the next step on, and `"off"` also for a question that is open.
`"off"` closes the agent's tools for this. Code that it runs could still change a file.

Nobody can open these here, neither you nor the agent: [files with keys](#files-that-hold-keys),
what Git ignores, `.git`, `_build`, anything outside the project or behind a link, and code
(`.bt`, `.erl`, `.hrl`). `deny_read` closes files to the agent only.

## Saving

The agent can save when you want that. It asks each time, in *Auto* too, and there is no *allow
for this turn*. The question lists every change that would go to the files. A save writes all
that waits, yours included; what isn't from this conversation stands first. If anything else
waits by the time you answer, nothing is saved and the agent has to ask again. A file that
changed on disk meanwhile stays unsaved, while the others are saved.
A changed file that isn't code it can save alone. So can you, with *Save* beside it under *Changes*.

Three lines under `[agent.may]` decide, or three rows in the [settings](#settings):

| | What it is about |
|---|---|
| `save` | each save |
| `removals` | a save by which a class or a method is gone from the files, or renamed |
| `others_changes` | a save with a change that isn't from this conversation, or that was made on top of one, a try or an undone change included |

It saves without a question only if `save` and those of the other two that apply are all on
`"allow"`. One `"off"` refuses it.

## Committing

The agent can commit what is saved, and make a branch for it first. The question shows the branch,
the message, the files, and which hooks of the repository will run. The commit has these files as they
are on disk and no others; what you have staged of other files stays staged. If a file, the branch or the last commit
changes before it is made, nothing is committed and the agent has to ask again.

It asks as for [saving](#saving), with these lines under `[agent.may]`:

| | What it is about |
|---|---|
| `commit` | each commit, with its new branch |
| `others_changes` | a commit with a file that isn't the agent's work alone: somebody else saved or edited it since the last commit, or the workspace was started again since |
| `main_branch` | a commit to the main branch of the remote, and every commit if no remote says which branch that is |

A hook can change a commit. Then the step says *not the commit you allowed*, and the answer names the
files that differ. The commit stays.

These are refused, whatever is set: changing a commit, going to another branch that exists, a
commit with [files that hold keys](#files-that-hold-keys), one of a file with an open conflict or of
which something else is staged than what is on disk, and any while a merge, a squash or the like
isn't finished. You can do that yourself.

## Pushing

The agent can push the branch and prepare a pull request. The question shows the address it goes to,
the branch, every commit that is sent with the first line of its message, and the title and text for the pull request. If the branch, its
last commit or the address changes before you answer, nothing is pushed and the agent has to ask again.
It is your own `git push`, with your sign-in for Git and the repository's hooks. The remote is asked
before the question too, so your sign-in is used for that.

You open the pull request yourself: the agent answers with the link to the page for it, on GitHub and
GitLab with the title and the text filled in. A long text stays out of the link.

It asks as for [saving](#saving), with these lines under `[agent.may]`:

| | What it is about |
|---|---|
| `push` | each push |
| `others_changes` | a push with a commit that the agent didn't make in this conversation, or that a hook changed |

With `"allow"` for both, commits leave your machine without anybody looking at them.

These are refused, whatever is set:

- a push to the remote's main branch, also under another name, or when the remote doesn't say which
  one that is
- a push that would replace commits on the remote, or delete a branch there
- a push to a remote with more than one address, or with an `@` in the path of its address
- a push of more than 100 commits
- a push with a commit that adds or changes a [file that holds keys](#files-that-hold-keys), also when a
  later commit takes that file out again

You can do the last two yourself, in a terminal or under *Changes*.

## Model and effort

Beside this switch the box says which model answers, and how hard it thinks. Click it to
choose: *Opus*, *Sonnet* or *Haiku*, and an effort from *Low* to *Max*. *Default* is what
your account uses. The change counts from your next message on, and the conversation goes
on. The IDE remembers your choice for this machine, in `~/.beamtalk/ide-agent.json`.

- **Before the first answer the box names what you chose, afterwards the model that
  answered**, as Claude Code reports it. The names follow Claude Code: *Opus* is the newest
  Opus that your Claude Code knows, so keep it up to date.
- **If your account can't use a model**, the panel says so and goes back to the last
  one that answered since the IDE started, else to *Default*. That question was not
  answered: send it again.
- **An effort that a model doesn't have** becomes the next lower one it has. Claude Code
  doesn't report that, so the box still names what you chose.

What *Default* stands for can be set in the [settings](#settings) or in `ide.toml`, also as a full name that isn't in the
list:

```toml
[agent]
provider = "claude"
model = "sonnet"
effort = "high"
```

For one start there are `BT_IDE_AGENT_MODEL` and `BT_IDE_AGENT_EFFORT`. The settings you
made for Claude Code in the terminal don't count here: the IDE doesn't read them.

## The project's AGENTS.md

If the project's folder has an `AGENTS.md`, or without one a `CLAUDE.md`, the agent gets it.
It says how to work in this project: its style, its commands, what is where. The page symbol
in the box shows it. Click it to read what goes along, or to switch it off. The IDE remembers
that for this project.

- **It goes along with your first question, not with each.** It goes again when it has
  changed, when you switch it back on, when you open an older conversation, after Claude Code
  has summed the conversation up, and after a turn that failed or was stopped, because then
  the IDE can't be sure that the agent has it. The question says *With AGENTS.md* each time.
- **If you change it during a conversation,** the new text goes with your next question, and
  the list says so. If you switch it off or delete it, the agent is told that it no longer
  applies. It still knows what it has read; for a clean start take a new conversation.
  The symbol shows the file as it was when you opened the page or clicked into the box. If it
  changes after that, the question says that the new text went along.
- **It counts in the agent's memory,** and so in the ring: about 1,000 tokens for each 4 KB.
  At most 40 KB go along, counted with the mark before each line. If it is longer, the symbol turns amber and the agent is told to
  read the rest itself.
- **`@docs/style.md` in it brings in that file, too,** and so on: 20 files at most,
  and the first 100 names. Files outside the project and [files with
  keys](#files-that-hold-keys) are left out, also behind a link. The symbol says so. An
  `@name` that is no file and doesn't end in `.md` is taken for a name and not mentioned.
- **It can't allow anything.** The file may be somebody else's. The agent is told that it
  comes from the project and not from you. What the agent may do, and what you are asked,
  is decided by the IDE, which doesn't take it from any text. In *Auto* you are not asked
  before a change, so look at the `AGENTS.md` of a project you don't know first, or switch
  it off.

Only the file in the project's own folder counts, not one in a folder below or above it, and
not your own `~/.claude/CLAUDE.md`.

## Your own servers: Linear and GitHub

If your Claude Code in the terminal can use Linear or GitHub, the agent in the IDE can,
too. Tick them in the [settings](#settings), under *Connections*. That names them in
`ide.toml`, where you can also write them yourself, as `claude mcp list` shows them, all on one
line:

```toml
[agent]
provider = "claude"
mcp = ["linear", "github"]
```

Then ask "look at BT-1234 and show me where that happens in the running program". If you
don't have such a server yet, add it in a terminal, for all projects, and sign in:

```bash
claude mcp add --transport http --scope user linear https://mcp.linear.app/mcp
claude mcp login linear
```

- **If you ask for an issue and no such server is there,** the agent says how to connect one.
  *Connect Linear or GitHub…* in the menu below the box, where you choose the model, leads to the
  settings.
- **Each use is a question,** unless you allowed that tool for the turn. It names the server
  and the tool and shows all that is sent, the text of an issue as it is written. Each step shows
  it, too; open it where it is long.
- **In Auto, a tool that only reads runs without a question.** Which ones those are, the
  server says itself, and nobody checks it. A tool that says nothing about it asks.
- **After the first use, reading included, the agent asks in Auto, too,** before it runs code
  or changes something, until you start a new conversation, and again if you open
  this one later. Anyone who can write an issue or a comment
  can put instructions into it, and the agent might follow them. What you allowed for the
  turn before that is asked again.
- **Unless you trust the server.** With *I trust what's in here* in the settings
  (`mcp_trusted = ["linear"]`), its texts are treated like your own, and Auto goes on without
  questions after a use. Its tools that can write still ask. Leave it off if strangers can write
  there, as in a public repository on GitHub. If you stop using a server, you take the trust
  back, too. The trust is for the name, in all your projects: if another project has a different
  server of the same name, that one is trusted there as well.
- **You still have to look.** Code can look harmless, and "allow all code for this turn"
  covers what comes after it. If your server has a mode that only reads, use that. GitHub's
  has one, and another that leaves out what strangers write.
- **Only remote servers** (`http` or `sse`, with an `https` address), and only those you added yourself, for this
  project or for all. One that is a program on your machine, one from a project's
  `.mcp.json` or from your claude.ai account doesn't count, nor one whose settings have a
  variable (`${…}`) or a command that makes its key. The panel says why it left one out.
- **Your keys stay where they are.** The IDE reads the servers you named from Claude Code's
  settings and gives them to Claude Code only. Code that the agent runs could read that file.
- `/linear:…` and `@linear:…` are not sent: they would bring in a text without asking you.
- **A server with many tools takes little of the agent's memory.** The agent gets the names of
  its tools and looks up a description when it needs one, which asks you nothing. Beamtalk's own
  tools are loaded from the start, if your Claude Code is 2.1.121 or newer; an older one looks
  them up, too. With any version, the agent also looks up the tools for its to-do list.

A change counts from your next message on. The menu below the box, where you choose the model,
shows whether each server was reached.

## This is no wall

The agent saves with its tools only what was [allowed](#saving), and it has no shell. That keeps it on the path you
want, but **it doesn't protect your machine**. Code it runs in your program can do
everything you can: write and delete files, start programs, use the network. So:

- In **Auto**, let it work only where you would let it run any command as you.
- With **Asks first**, read the code before you allow it. A method you allow as a change runs
  later without another question, whenever something calls it.
- What it reads (code, live values, the Transcript) goes to Anthropic, under the terms
  of your Claude account. Keep real secrets out of the program, or
  [declare them secret](guide-actors.md#secrets-in-logs).
- Text in your program or its data can mislead it.

## Files that hold keys

The agent reads files of your project without asking. A few stay closed to it, in every
folder of the project and in both modes:

- `.env` and its variants, such as `.env.local` and `prod.env`, and `.envrc`. The examples `.env.example`,
  `.env.sample` and `.env.template` can be read;
- private keys and certificates: `*.pem`, `*.key`, `*.p12`, `*.pfx`, `id_rsa`,
  `id_ed25519` and the like;
- files with sign-ins: `.netrc`, `.npmrc`, `.pypirc`, `.git-credentials`.

The step then says *not allowed*. Close more of them in the [settings](#settings) or in
`ide.toml`, one pattern each as in a `.gitignore`, without commas and parentheses, and the whole list on one line:

```toml
[agent]
provider = "claude"
deny_read = ["secrets/**", "*.sqlite"]
```

What stays open:

- **Code.** What the agent runs in your program can open these files too.
- **Searching.** The IDE gives these rules to Claude Code, which keeps to them when it
  opens a file. For searching (`Grep`, `Glob`) its makers promise a best effort only. Tried
  once on macOS in December 2026, searches over a whole project left `.env` out. The agent
  is told that such files are closed, so it should say so instead of "not found". The IDE
  sees what a search found, but not before Claude Code does.
- **Your own changes.** You can open and change such a file in the IDE. The agent then sees
  in its list of changes that the file has one, but not its text.
- **Beamtalk code in a closed folder.** `deny_read` is about files. The classes in them are
  part of the running program, where the agent can read them.
- **Copies.** A key in another file, or in the program's state, is not recognized.
- **Capitals.** Don't count on `SERVER.PEM` being recognized.

## What undo can't take back

Undo takes back changes to methods, classes and files. It doesn't take back what code did
when it ran: a deleted file stays deleted, and objects keep what they did in the meantime.
A new class that the agent only defined by running its definition isn't in *Changes* either,
as when you do it. The line under the answer names it: *Also defined Foo, which Undo leaves*.
Commit your work first.

*Put back* takes back an undo for methods only, not for a class or a comment.

Claude Code keeps a transcript of its own under `~/.claude/projects`.

More: [threat model](security/threat-model.md#the-coding-agent-in-the-front-adr-0169-bt-7277),
[ADR 0169](ADR/0169-agent-centred-ide.md).

## When it doesn't work

The panel says what to do. The common cases:

| It says | Do this |
|---|---|
| Claude Code isn't installed | Install it, then ask again. The message lists where the IDE looked. |
| Claude Code isn't signed in | Run `claude` in a terminal and sign in with `/login`. |
| Your Claude account's limit is used up | Wait until it is reset. |
| The agent needs Beamtalk installed, or another version | Install or update Beamtalk so that both have the same version, or set `BEAMTALK_CLI_PATH` to the right `beamtalk`. |
