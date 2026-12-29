# Beamtalk's factory

[beamtalk-willow](https://github.com/jamesc/beamtalk-willow) is a service on your machine that gives
tasks to coding agents and takes each through the same stages. `factory/` is its definition for this
repository. Until 2026-12-28 it was called beamtalk-factory; a directory on your machine may keep that
name. In a permissions file or a definition of your own, `jamesc/beamtalk-factory` has to become
`jamesc/beamtalk-willow`, since the service follows no redirect. The stages:

| Stage | Who | What happens | Asks you |
|---|---|---|---|
| triage | triager, then the service | Is it one clear task, and still open? Then the issue in Linear is set to In Progress and gets missing labels, or is closed as a duplicate | if it looks like a duplicate, isn't clear, is too large, or a larger issue covers it |
| plan | planner | The cause or the design, the files, the tests | if only you can decide something |
| build | the service, coder, then the service | The plan becomes a comment on the issue. The service runs `just check-tools`, `just build` and `just lint` on the untouched code. Then code and tests, a commit. Then the service runs `just ci-changed`, and the coder mends what fails. Then the push, and the pull request if there is none yet | before a push that changes [certain files](#pushes-that-ask-you), or before each if you set it so |
| verify | reviewer, then the service | Looks for mistakes in the open pull request. Then the service waits until it is green; back to build if it isn't, or if there are mistakes | |
| ship | foreman, then the service | Says what the pull request changes and what was checked. Then the service waits for the merge | always: you merge it, or say what has to change |

What verify or you want changed becomes another commit on the same pull request. At `ship` it was green a
moment ago, and the service goes on looking every 15 minutes: if a check fails or `main` brings a conflict, the question
says so and has a button to send it back (needs a beamtalk-willow with
[#238](https://github.com/jamesc/beamtalk-willow/pull/238)). Merge it, and the task ends by itself within about a minute. Or say what has to change, and the task goes
back to build. If you close the pull request without merging it, the task says so and asks how it goes on.

**Green** means that the required checks have passed, no review thread is open, no review asks for changes,
and there is no conflict with `main`. The service looks at that itself after `verify`, with no agent running,
and waits for the end of CI also if the reviewer has found something. If
something is wrong, the coder gets it: the end of the failed logs, the comments with file and line, or the
commits of `main` to merge. The next push goes to the same pull
request.

- **You resolve the review threads** on GitHub, also those that the coder has dealt with: until then the task
  waits, and `factory status` says so. The coder can't answer there; what it says is in the output of `code`. If you
  add a comment to the thread, it goes to the coder once more. `resolve: true` in the permissions lets the
  service resolve them, in your name.
- **Whose comments count:** those of people who may write to the repository, and the review's in CI. Others reach
  no agent; `factory status` says how many there were.
- **After three times in a row** without green, or 72 hours without a result, the task is held. `factory retry <task>`
  looks again.
- **You can merge or close it at any time.** If you merge while the service waits, the task ends. If you close it, the
  task is held, or at `ship` it asks you how it goes on. The factory never merges.
- **You can commit to the branch.** The coder merges your commits before its next push. Don't rewrite the branch: then
  the task is held.

**The code is checked before the coder starts.** The service runs `just check-tools`, `just build` and `just lint`
once for each task, on code that nobody has changed yet. If one fails, this machine or `main` is the cause, not
the coder's work: the task is held at once, and no agent looks for a mistake that isn't its own. See
[what to do then](#if-a-task-is-held). Tasks that began before the definition had these checks go on without them.

**`just ci-changed` is run by the service**, not by an agent, before each push. If it fails, the coder gets
the end of the output and mends it, and it runs again. After three failures in a row the task is held, and so
it is at once if the check could not run, for example because it took more than two hours. `factory status` then
says what to do, and `factory retry <task>` runs the check again. If a push asks you, the question says whether it
passed on just the commit that is shown. Tasks that began before the definition had the check go on without it, but their coder already
gets the new instructions, which leave `just ci-changed` to the service, and their reviewer believes that it
ran. The same goes for the wait until the pull request is green: open tasks don't have it. So finish such
tasks before the `git pull` that brings the checks, and before you set `ask: false`: they would push without the check
and without a question. Or keep `ask: true`, run `just ci-changed` yourself before you agree to their push, and look at
CI yourself at `ship`.

A foreman decides after each stage how it goes on. Your answers go to the agents word for word.

**Duplicates:** triage shows you both issues and why it takes them for the same. Only if you say yes is
this one marked as a duplicate of the other, which moves it to Linear's status Duplicate, and the task
ends. You can undo that in Linear. If you say no, the work goes on with what you said. The factory closes
an issue for no other reason. Only `yes`, `approved` or the button counts as a yes; after something like "ok" it asks again.

**What is written to Linear, the service writes itself**, with no agent: the status, the labels, a duplicate, and one
comment with the plan word for word and what you decided about it. The comment changes if the task is planned again, and a new
pull request links to it. The triager only proposes the status and the labels, in a fixed form, and only for a
`BT` issue that the text of the task names. If the text just mentions one ("Follow-up to BT-5"), nothing is written to it, and
the plan isn't either. If you change the status or the labels after the triager looked, yours stay. The title, the
description, closed issues and other issues are never changed. If Linear
refuses or can't be reached, the task goes on. What was written and what was not is on the task's page and in `factory status`.
If you delete the comment, the task doesn't write it again.

## Before you start: what can go wrong

- **The permissions are not a sandbox.** They prevent accidents. The coder may run `just` and `cargo`,
  and can change what those run. So it can run anything as your user: read your keys and logins, use the
  network, answer the questions meant for you, and read the GitHub token and the Linear key that can
  write, which are in the service's environment. If that is too much, run the service as a user of its
  own or in a container, with only what it needs.
- **Triager, planner and reviewer only read** (`level: read`): they have no tools that write files, and
  a command that would write one is refused, also a listed `git log`, `git diff` or `git show` with
  `--output`. That too prevents accidents and is no sandbox, and such an agent can read whatever your
  user can. Triager and planner read issues: don't start a task on an issue with text you don't trust.
- **No agent is given the key that can write to Linear.** Only the service has it, and it can only do what is said
  above. But text in an issue can reach the triager and the planner, and with that the labels that are proposed and the
  plan in the comment. In the comment nobody is mentioned, and the secrets that the service knows are masked.
- **Workspaces compile as CI does**, without cargo's incremental compilation. `scripts/setup-workspace.sh`,
  which runs when a workspace is made, writes that into a `.cargo/config.toml` next to each clone, so your own checkouts keep yours. With incremental
  compilation, a build after a merge of `main` ended with a linker error on macOS (`Undefined symbols`, names like
  `_anon.….llvm.…`). The coder's builds and the service's checks have the same setting, or each would compile again
  what the other has built. The price: after a change in `beamtalk-core` or `beamtalk-codegen` a build takes about
  3 minutes longer (3.5 minutes instead of half a minute on 4 cores), and after one in `beamtalk-cli` 15 seconds longer. The first
  build takes no longer, and a workspace needs less than half the space. A
  workspace that was made before this still compiles incrementally. If a check fails there with that error, enter this in
  its `beamtalk`, which gives it the same setting, and then `factory retry <task>`:

  ```bash
  mkdir -p ../.cargo && printf '[build]\nincremental = false\n' > ../.cargo/config.toml && cargo clean
  ```

- **Workspaces are never deleted.** Each task has a full clone with a full build of its own. Delete
  those of finished tasks by hand, in `workspaces` in the data directory.
- **Two tasks at a time** are enough to begin with (`FACTORY_MAX_RUNS=2`): each may be running a build
  and the whole test suite.

## Start it

1. **Set up the factory** as "Try it" and "The command `factory`" in
   [its README](https://github.com/jamesc/beamtalk-willow#try-it) say, up to a finished task. It
   has to include [#177](https://github.com/jamesc/beamtalk-willow/pull/177), with which it knows the key `x-willow`
   of this definition. **An older one says nothing and runs without all the checks**, or refuses the definition. The machine
   also needs what `just ci-changed` needs here, see
   [CONTRIBUTING.md](../../CONTRIBUTING.md#without-devcontainer). **Before the first task, run
   `just check-tools`** in a checkout of this repository: it names each missing tool with the command
   that installs it. The service runs it in every task before the coder starts, and holds the task without them. If you use
   `mise`, each new workspace is trusted when it is made (`scripts/setup-workspace.sh`). One from
   before that needs `mise trust <workspace>/beamtalk/mise.toml` once, or its `just ci-changed` fails at once.

2. **Clone this repository once more**, only for the definition. The service follows the files, so a
   branch switch in the clone you work in would change the running factory.

   ```bash
   git clone https://github.com/jamesc/beamtalk.git ~/beamtalk-definition
   ```

3. **Copy the permissions** out of it. They say what the agents may do and where the service may push,
   and stay on your machine:

   ```bash
   mkdir -p ~/.config/factory && chmod 700 ~/.config/factory
   cp ~/beamtalk-definition/docs/development/factory-permissions.example.yaml ~/.config/factory/permissions.yaml
   chmod 600 ~/.config/factory/permissions.yaml
   ```

   The definition loads only if they let the service run `just check-tools`, `just build`, `just lint` and
   `just ci-changed` for the coder. In the example `just *` does. If you want to allow the coder less, keep an entry for
   each of the four. Once the service runs, `factory check` has a line such as `x-willow, 3 entry checks, 2 exit checks` below
   the one for the definition. Without it the factory is too old, and leaves out the checks, also the one for the pull
   request.

4. **Make three keys.** None goes in a file.
   - Linear, for reading: a personal API key with only the permission `Read`. Triager and planner get it.
   - Linear, for writing: a second one with `Read` and `Write`, limited to the team `BT`. Only the service gets it.
     It reads the issue before it changes anything. A key that can only create or update issues is too little, as there is
     the comment as well. Both are made in Linear under Settings, Account, Security & Access
     ([Linear's page](https://linear.app/docs/api-and-webhooks)). Without this key the task goes on and says
     that nothing was written.
   - GitHub: a fine-grained token for `jamesc/beamtalk` alone, with read and write access to `Contents`
     and `Pull requests`, and with read access to `Actions` and `Commit statuses`, that ends after some
     days. Only the service gets it.
     It acts as you, and code that the coder runs can read it. That code could merge a pull request,
     replace the files of a release, or push a tag `v*`, which starts a release. So let the token end
     soon, and add two rulesets in the repository's settings that nobody can bypass: one that requires
     checks for `main`, and one for the tags `v*` that restricts creations, updates and deletions. That one
     also refuses your own release tag ([releasing](releasing.md)): turn it off for that push. Neither
     keeps the token from replacing the files of a release, or from merging a pull request whose checks
     pass.

   Run each line alone, paste the key and press Enter. Nothing shows:

   ```bash
   read -rs LINEAR_API_KEY && export LINEAR_API_KEY
   read -rs LINEAR_WRITE_KEY && export LINEAR_WRITE_KEY
   read -rs GH_TOKEN && export GH_TOKEN
   ```

5. **Start the service** in the same terminal, in the directory of beamtalk-willow, and give it a task:

   ```bash
   export FACTORY_ROOT=~/beamtalk-definition/factory
   export FACTORY_PERMISSIONS=~/.config/factory/permissions.yaml
   export FACTORY_DATA=~/beamtalk-factory-data
   export FACTORY_MAX_RUNS=2
   beamtalk run .
   factory check
   factory start "BT-1234"
   factory watch
   ```

   `FACTORY_ROOT` is the directory `factory` in that clone, not the clone itself. Start a task only once
   `factory check` has the line with the checks (step 3) and names nothing as missing.

`factory status` shows the questions and which command answers them. The dashboard has buttons for some
answers. If the issue that triage calls a duplicate isn't one, say in words what is different. If you are asked about a push, look at
`factory diff <task>` first: a pushed branch runs in CI. `beamtalk workspace stop` stops the service.

### Pushes that ask you

The permissions of step 3 have `ask: false`, so most pushes go by themselves. A push that changes a path in the list
`askFor` waits for your yes, and the question names the files. The example file has the whole list, among them `factory/`, what steers the agents (`AGENTS.md`,
`docs/agents/`, `.claude/`), what CI runs (`Justfile`, `scripts/`, `.github/`) and what brings code of others (`Cargo.toml`, `package.json`,
`beamtalk.toml`, their lock files and more). The list is yours to change. With `ask: true` you are asked before every push.

Before each push, with or without a question, the service also looks for its own keys in the files, names and messages of
the commits, and doesn't push if it finds one. It can't recognise anything else that is private, and **this repository is public**.

Both need a beamtalk-willow with [#234](https://github.com/jamesc/beamtalk-willow/pull/234) and
[#240](https://github.com/jamesc/beamtalk-willow/pull/240). An older one doesn't start with `askFor`, so update the factory first,
then the file, and restart the service.

## If a task is held

`factory status` gives the reason and what to do. Some of them, and what to do if `main` has the fix:

- **`the entry check … failed`, `before any agent began there`:** `just check-tools`, `just build` or `just lint` failed
  on code that nobody has changed. The last lines it printed are on the task's page. If something on this machine is missing or
  broken, mend it. If `main` is broken, wait for its fix and merge it as below. Then `factory retry <task>`
  runs all three again, and the coder starts once they pass.
- **`the agent had not all its MCP servers`:** Linear can't be reached or refused the key, so the agent was
  stopped in its first turn. Triager and planner use `LINEAR_API_KEY`. If the key is right, `factory retry <task>` once Linear answers again. If it is wrong, stop the
  service and start it with the right one; the task then goes on by itself. This needs a beamtalk-willow with
  [#117](https://github.com/jamesc/beamtalk-willow/pull/117); an older one lets the agent go on without Linear.
- **`the agent says that it can't mend the cause`:** `just ci-changed` failed, and the coder wrote `CANNOT MEND:` with what
  you have to do, such as to install a tool. If it is right, do that, then `factory retry <task>`, which runs the
  check first. This needs [#119](https://github.com/jamesc/beamtalk-willow/pull/119); before, the coder tried
  twice more.
- **The fix is in `main`.** The workspace of a task stays at the `main` that it began with. Merge the new one
  before the retry, with the whole id that `factory status` shows:

  ```bash
  ws=~/beamtalk-factory-data/workspaces/<id>/beamtalk
  git -C "$ws" fetch origin main && git -C "$ws" merge --no-edit origin/main && factory retry <task>
  ```

  If there is a conflict, nothing is retried. Solve and commit it, or undo the merge with `git -C "$ws" merge --abort`.
  Merge and don't rebase: once the branch is pushed, a rewritten one holds the task. If you go into the workspace
  yourself, leave it again, since no agent starts while your shell is in there.

## Updating

In this order, as a new definition can need a newer factory:

1. **The factory.** In the directory of beamtalk-willow:

   ```bash
   git pull
   just install-cli
   beamtalk repl
   ```

   Enter `:sync` there, at a moment when no agent is about to finish, and then `:exit`. The service loads the new
   build and goes on, with its tasks. Restart it instead (below) if `:sync` says so, or if you change a key, a variable or
   the permissions. The factory's README has
   [the other cases](https://github.com/jamesc/beamtalk-willow#running) under "When a new build needs a restart".
2. **The definition.** If the one you have still says `x-beamtalk`, first do the check described below. Then
   `git -C ~/beamtalk-definition pull`. The service sees it by itself. New tasks use it, open
   ones keep their stages. If it is refused, `factory status` says why, and no new task starts until that is mended.
3. **Your permissions.** They don't change with the definition. See what differs, and take over what changed in the example, also
   lines that are gone:

   ```bash
   diff ~/.config/factory/permissions.yaml ~/beamtalk-definition/docs/development/factory-permissions.example.yaml
   ```

   The service reads that file only when it starts, so restart it if you changed something.

**From `x-beamtalk` to `x-willow`**, once: the key got the factory's name. Update the factory first, as above, and look that
`factory check` has a line with `x-beamtalk` and its numbers of checks. Only then pull the definition. The line then says
`x-willow`, with the same numbers. A factory without that line knows neither, and would go on without any check.

**From a definition whose clerk was an agent** to this one, once: update the factory first, as above. The old definition and
open tasks go on with it. Then stop the service. Pull the definition, and in your permissions take out `clerk` below `workers`
and take over `issues` from the example. Start the service with the new key as `LINEAR_WRITE_KEY`. Do both together: the new definition
is refused without `issues`, and the old one with it, as no agent may have that key. The message says which of the two files is older.
`factory check` then tries the key: it only reads, so whether the key may write shows with the first task. Open tasks keep
their stages. One that has yet to write to Linear writes nothing there and says so, and at `ship` it waits for your answer as before.

**To restart**, enter `beamtalk workspace stop` in the directory of beamtalk-willow, best while no agent is working, and
then `beamtalk run .` with the same variables and keys. In a new terminal that means the `read` lines of step 4
and the `export` lines of step 5 again. Open tasks go on.

## What it can't do yet

- **See everything on the pull request.** Plain comments below it don't count, only reviews and threads. A review
  that comes after CI is green can be missed: the one in CI is a required check, so it is waited for.
- **Change the title or text** of the open pull request, or add a label such as `ci:corpus`. A later push
  only adds commits.
- **Change `.github/workflows`.** Such a push is refused unless you allow it in the permissions.
- **Do more in Linear** than said above. Nothing sets the issue back if you drop the task after triage, and what could not be
  written isn't tried again later, but the comment is if the work comes back to build.
- **See open pull requests** that the issue doesn't link to.
- **Start by itself.** You start each task.

The whole way through the stages was only tried with a stand-in for the agents. Real agents have read an issue
in Linear, planned and coded, but not got to a pull request yet. The service has never written to the real Linear, and
no task has ended by a real merge: both were only tried with stand-ins. So stay close to the first tasks, and look in
`factory status` for what was refused or not written.

## Change it

`factory/` is changed by pull request, like code: `factory.yaml` has the stages, `workers/` what each
worker is told, with its skills, and `runners/checkout.yaml` how a workspace is made. Rules for work on
Beamtalk belong in [AGENTS.md](../../AGENTS.md), which every agent reads. The format is the
[Open Factory Spec](https://github.com/jamesc/beamtalk-ofs).

Your answer at a gate reaches the next stage and each later one that has `inputs` or is done by the
foreman, so keep the `inputs` of a stage that needs it. Two kinds don't get out of the stage they are
inside: those in `triage`, and what you say when asked about a push, which only reaches `code`. That is
why the outputs of `triage`, `code` and `build` repeat them.

**The definition knows none of Beamtalk's tools**, only commands of this repository: `scripts/setup-workspace.sh`
gets a fresh clone ready, and `just` recipes are the checks. Another project would do the same, with a script
of its own for the setup and commands of its own for the checks. To fix the tools themselves, the spec has an image, `dockerImage`
in `runners/checkout.yaml`: `none` here, as the tools are those of your machine, and for later, with containers.

No CI job checks the definition. Do it by hand, in a clone of beamtalk-ofs. It prints nothing if all is well:

```bash
beamtalk run OfsCheck main: /absolute/path/to/beamtalk/factory
```

After the merge, bring it to your service as [Updating](#updating) says. A worker with another name, another
command or another MCP server also needs a change in your permissions.
