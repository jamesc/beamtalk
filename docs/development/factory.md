# Beamtalk's factory

[beamtalk-willow](https://github.com/jamesc/beamtalk-willow) is a service on your machine that gives
tasks to coding agents and takes each through the same stages. `factory/` is its definition for this
repository. Until 2026-12-28 it was called beamtalk-factory; a directory on your machine may keep that
name. In a permissions file or a definition of your own, `jamesc/beamtalk-factory` has to become
`jamesc/beamtalk-willow`, since the service follows no redirect. The stages:

| Stage | Who | What happens | Asks you |
|---|---|---|---|
| triage | triager, then the service | Is it one clear task, and still open? Then the issue in Linear is set to In Progress and gets missing labels, or is closed as a duplicate | if it looks like a duplicate, isn't clear, is too large, or a larger issue covers it |
| plan | planner, then the service | The cause or the design, the files, the tests. After your yes the plan becomes a comment on the issue | always: you approve the plan, or say what has to change. [A small fix](#small-fixes) has no plan |
| build | the service, coder, then the service | The service runs `just check-tools`, `just build` and `just lint` on the untouched code. Then the coder writes code and tests, runs the tests of what it changed, and commits. The service runs `just build` and `just lint` on that. Then the push, and the pull request, a draft, if there is none yet | before a push that changes [certain files](#pushes-that-ask-you) that the plan didn't name, or before each if you set it so |
| verify | reviewer, then the service | Looks for mistakes in the open pull request. Then the service waits for the pipeline, marks the pull request as ready, and waits for the review on GitHub; back to build if one of them fails, or if there are mistakes. Then it merges | [if something about the merge isn't certain](#the-merge) |
| ship | the service, reviewer if `main` is red | The service waits for the pipeline of `main` with the merge in it. If it passes, the task ends. If it fails, the reviewer finds out whether this change is the cause | only if `main` is red: start a task that fixes it, one that reverts it, or neither |

**The plan is where you steer.** It begins with what you have to know or decide. *Yes*, *approved* or the button accepts it,
with what it suggests; "Yes, but call it X" does too, and the next stages get your words. Anything else sends it back to the
planner, and you are asked again. The files that an approved plan names aren't asked about at the push. If the work comes back
from `verify`, the yes still holds. A new plan is shown again.

<a id="small-fixes"></a>**A small fix goes without a plan,** and so without your yes to one. All of this has to be true:

- Triage says that there is one obvious way to do it, that nobody has to decide anything, and that nothing changes for users but
  that the mistake is gone.
- The issue has the size `S`, or triage proposes it.
- It changes at most 5 files and 100 lines, tests included. The service counts before each push. If it is more, nothing is pushed,
  and the task goes to `plan`. It counts once more before the merge, and asks you if it is more by then.
- Your permissions have `withoutApproval` for the repository. Without that line every task has a plan.

The task's page shows the stage as skipped, and why. Files of the list `askFor` still ask you before the push.

<a id="the-merge"></a>**The service merges the pull request itself,** with a squash, if your permissions let it. Nobody is asked if all of
this holds for the last commit: the reviewer found nothing to fix, all checks passed, no review thread is open, a review on GitHub is
there and good, you have said yes to its files on the list `askFor`, and `main` isn't red. If one of these isn't certain, it asks you and
says why (*You are asked because …*). Willow's
[merging.md](https://github.com/jamesc/beamtalk-willow/blob/main/docs/merging.md#without-a-yes) has all the rules.

**The review on GitHub** is the required check `Claude BeamTalk Review`, which your permissions name with `reviewCheck`. It fails if
the review finds a blocker or breaks off. It is skipped for a draft, and for a pull request by an account that the workflow doesn't list.
A skipped check is no review here, though GitHub would merge with it: then the service asks. The approval that the same workflow writes as `github-actions[bot]` doesn't count, since code
in a pull request could write one if a workflow ran it. Without `reviewCheck` the service asks before each merge and says that nobody has
reviewed the commit.

What verify or you want changed becomes another commit on the same pull request. While you are asked, the service goes on looking every
15 minutes: if a check fails or `main` brings a conflict, the question says so and has a button to send it back. If you merge on GitHub,
the task goes on by itself within about a minute. If you close the pull request without merging it, the task says so and asks how it goes on.

**Green** means that the required checks have passed, no review thread is open, no review asks for changes,
and there is no conflict with `main`. The service looks at that itself after `review`, with no agent running,
and waits for the end of CI also if the reviewer has found something. If
something is wrong, the coder gets it: the end of the failed logs, the comments with file and line, or the
commits of `main` to merge. The next push goes to the same pull
request.

- **The review threads:** with `resolve: true` in the permissions the service resolves those that the coder has dealt with, in your name,
  and writes there what the coder says about it. You resolve the others on GitHub: those in which a person has written, and those for which the coder
  changed nothing. Until then the task waits, and `willow status` says so. If you add a comment to a thread, it goes to the coder once more.
- **Whose comments count:** those of people who may write to the repository, and those of the accounts under `bots` in the permissions. The
  example has the review's in CI there. Others reach no agent; `willow status` says how many there were.
- **After three times in a row** without green, 24 hours without a result of the pipeline, or 48 more without one of the review, the task is held. `willow retry <task>`
  looks again.
- **You can merge or close it at any time.** If you merge while the service waits, the task goes on to `ship`, and mistakes
  that were found are not fixed. If you close it, the task is held, or asks you how it goes on if it has already asked for the merge.
- **You can commit to the branch.** The coder merges your commits before its next push. Don't rewrite the branch: then
  the task is held.

**After the merge** the service looks at the pipelines of `main`. The first run that finishes and has the merge in it decides,
also if a later merge started it. A cancelled one doesn't count. If none begins within 15 minutes, as after a change of the
docs only, the task ends. What counts are the checks that a merge needs, here `ci-ok`. The others on `main`, such as the corpus
or the edge build, are not looked at. A check that a merge needs and that `main` doesn't run, such as the review, is waited for
15 minutes, too. A task that you start from a red `main` goes through all stages on a branch of its own. As `main` may be
what is broken, its first checks may fail, and the coder gets what they printed. If `main` is green again before you answer, the question goes away.

**The code is checked before the coder starts.** The service runs `just check-tools`, `just build` and `just lint`
once for each task, on code that nobody has changed yet. If one fails, this machine or `main` is the cause, not
the coder's work: the task is held at once, and no agent looks for a mistake that isn't its own. See
[what to do then](#if-a-task-is-held).

**Who runs the tests:** the coder runs those of what it changed, while it works, and fixes what fails. Before each
push the service runs only `just build` and `just lint`, in the coder's working copy. The tests run in the pipeline of
the pull request, on a fresh checkout. If it fails, the coder gets the failed jobs. Until it has passed, the pull
request is a draft, and the review on GitHub leaves it alone.

**Five slow suites are not in that pipeline**, for no pull request here: `just test-corpus`, `test-cli-slow`,
`check-release-build`, `test-cluster` and `test-install`. They run on `main` after the merge, and `ship` looks only at
`check-release-build` there, as the others aren't part of `ci-ok`. For these you have the coder's word: it runs those
that `just slow-suites` names, and the reviewer looks that it names their results. To have the
first one run on GitHub before the merge, give the pull request the label `ci:corpus`, and `ci:uat` for the second. If the service
merges without asking, there may be no time for that: set `withoutApproval: false` below `merge` and restart the service before you start such a task.

**If a check of the service fails**, the coder gets the end of the output, and the check runs again after it. After three
failures in a row the task is held, and so it is at once if the check could not run, for example because it took more
than two hours. `willow status` then says what to do, and `willow retry <task>` runs the check again. If a push asks
you, the question says whether the checks passed on just the commit that is shown.

**If `main` has moved on** so that the pull request can't be merged as it is, the service merges `main` in itself, runs
`just build` and pushes, and the pipeline runs again. The coder is only needed if both changed the same lines, or if
the build fails. With `ask: true` the coder does it, as it would be a push without your yes.

**The foreman compares each result with the issue and the changes** before it counts, and the agent gets its objections. The
service checks first what needs no agent: that there is a commit, or that the files of the plan exist. Your answers go to
the agents word for word.

**Duplicates:** triage shows you both issues and why it takes them for the same. Only if you say yes is
this one marked as a duplicate of the other, which moves it to Linear's status Duplicate, and the task
ends. You can undo that in Linear. If you say no, the work goes on with what you said. The factory closes
an issue for no other reason. Only `yes`, `approved` or the button counts as a yes; after something like "ok" it asks again.

**What is written to Linear, the service writes itself**, with no agent: the status, the labels, a duplicate, and one
comment with the approved plan word for word and what you decided about it. The comment changes if the task is planned again, and a new
pull request links to it. The triager only proposes the status and the labels, in a fixed form, and only for a
`BT` issue that the text of the task names. If the text just mentions one ("Follow-up to BT-5"), nothing is written to it, and
the plan isn't either. If you change the status or the labels after the triager looked, yours stay. The title, the
description, closed issues and other issues are never changed. If Linear
refuses or can't be reached, the task goes on. What was written and what was not is on the task's page and in `willow status`.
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
- **Nobody looks at each change before it is in `main`.** Agents write it and agents review it, and one text can mislead all of them. What
  is left are the checks, the rules of GitHub, the list `askFor`, and your yes to the plan where there is one. If you want to look at each,
  set `withoutApproval: false` below `merge` in the permissions, or leave `merge` out.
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
  its `beamtalk`, which gives it the same setting, and then `willow retry <task>`:

  ```bash
  mkdir -p ../.cargo && printf '[build]\nincremental = false\n' > ../.cargo/config.toml && cargo clean
  ```

- **Workspaces are never deleted.** Each task has a full clone with a full build of its own. Delete
  those of finished tasks by hand, in `workspaces` in the data directory.
- **A task may use 5 million tokens** (`tokens` in `factory.yaml`). Then it stops and waits for you; `willow retry <task> --tokens 2M`
  gives it 2 million more. `FACTORY_TASK_TOKENS` can lower the limit for all tasks, and `--tokens`
  with `willow start` sets any other for that one.
- **Two tasks at a time** are enough to begin with (`FACTORY_MAX_RUNS=2`): each may be running a build
  and the whole test suite.

## Start it

1. **Set up the factory** as "Try it" and "The command `willow`" in
   [its README](https://github.com/jamesc/beamtalk-willow#try-it) say, up to a finished task. It
   has to include [#486](https://github.com/jamesc/beamtalk-willow/pull/486). An older one refuses this definition or these permissions. The machine
   also needs what the build and the tests need here, see
   [CONTRIBUTING.md](../../CONTRIBUTING.md#without-devcontainer). **Before the first task, run
   `just check-tools`** in a checkout of this repository: it names each missing tool with the command
   that installs it. The service runs it in every task before the coder starts, and holds the task without them. If you use
   `mise`, each new workspace is trusted when it is made (`scripts/setup-workspace.sh`). One from
   before that needs `mise trust <workspace>/beamtalk/mise.toml` once, or its `just build` fails at once.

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

   The definition loads only if they let the service run `just check-tools`, `just build` and `just lint` for the
   coder. In the example `just *` does. If you want to allow the coder less, keep an entry for each of the three, and
   those for the tests that it has to run.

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
   willow check
   willow start "BT-1234"
   willow watch
   ```

   `FACTORY_ROOT` is the directory `factory` in that clone, not the clone itself. Start a task only once
   `willow check` names nothing as missing.

`willow status` shows the questions and which command answers them. The dashboard has buttons for some
answers. If the issue that triage calls a duplicate isn't one, say in words what is different. If you are asked about a push, look at
`willow diff <task>` first: a pushed branch runs in CI. `beamtalk workspace stop` stops the service.

### Pushes that ask you

The permissions of step 3 have `ask: false`, so most pushes go by themselves. A push that changes a path in the list
`askFor` waits for your yes, and the question names the files. Those that the plan named and you approved are left out. The example file has the whole list, among them `factory/`, what steers the agents (`AGENTS.md`,
most of the guides in `docs/development/` that hold its rules, `.claude/`), what CI runs (`Justfile`, `scripts/`, `.github/`) and what brings code of others (`Cargo.toml`, `package.json`,
`beamtalk.toml`, their lock files and more). The list is yours to change. With `ask: true` you are asked before every push.

Before each push, with or without a question, the service also looks for its own keys in the files, names and messages of
the commits, and doesn't push if it finds one. It can't recognise anything else that is private, and **this repository is public**.

## If a task is held

`willow status` gives the reason and what to do. Some of them, and what to do if `main` has the fix:

- **`the entry check … failed`, `before any agent began there`:** `just check-tools`, `just build` or `just lint` failed
  on code that nobody has changed. The last lines it printed are on the task's page. If something on this machine is missing or
  broken, fix it. If `main` is broken, wait for its fix and merge it as below. Then `willow retry <task>`
  runs all three again, and the coder starts once they pass.
- **`the agent had not all its MCP servers`:** Linear can't be reached or refused the key, so the agent was
  stopped in its first turn. Triager and planner use `LINEAR_API_KEY`. If the key is right, `willow retry <task>` once Linear answers again. If it is wrong, stop the
  service and start it with the right one; the task then goes on by itself.
- **`the agent says that it can't mend the cause`:** `just build` or `just lint` failed, and the coder wrote `CANNOT MEND:` with what
  you have to do, such as to install a tool. If it is right, do that, then `willow retry <task>`, which runs the
  check first.
- **The fix is in `main`.** The workspace of a task stays at the `main` that it began with. Merge the new one
  before the retry, with the whole id that `willow status` shows:

  ```bash
  ws=~/beamtalk-factory-data/workspaces/<id>/beamtalk
  git -C "$ws" fetch origin main && git -C "$ws" merge --no-edit origin/main && willow retry <task>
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
2. **The definition.** `git -C ~/beamtalk-definition pull`. The service sees it by itself. New tasks use it, open
   ones keep their stages. If it is refused, `willow status` says why, and no new task starts until that is fixed.
3. **Your permissions.** They don't change with the definition. See what differs, and take over what changed in the example, also
   lines that are gone:

   ```bash
   diff ~/.config/factory/permissions.yaml ~/beamtalk-definition/docs/development/factory-permissions.example.yaml
   ```

   The service reads that file only when it starts, so restart it if you changed something.

**To the definition that merges by itself**, once, from the one whose `verify` asked you to merge:

- Update the factory first, then pull this one. An older factory doesn't start with `reviewCheck` in the permissions.
- Take over four things from the example of the permissions, all below `push:` and `jamesc/beamtalk:`, and restart the service: `withoutApproval`,
  the block `merge` with `reviewCheck`, `resolve: true`, and the entries of `askFor` for this guide, for the example itself and for `.claude-verdict`. Each key may be there only
  once, or the service doesn't start.
- **Without them** all goes on too: every task has a plan that you approve, and you merge on GitHub, as before.
- **Open tasks keep the stages that they began with.** They still ask you to merge.

**To the definition with approvals**, once, from the one whose last stage was a question at `ship`:

- Update the factory first. The old definition goes on with it.
- Then pull this one. Your permissions work as they are.
- **If you pull this one first,** Willow says in `willow status` what it can't read, and starts no new task. Open ones go on,
  until you restart it: then they wait. Update the factory, or check out the commit before in the clone, and all goes on.
- The example of the permissions has two new lists, `keys` and `reads`: the keys that the definition may name, and the repositories
  that it may have fetched. A file without them works as before, and the definition may name any. If you add them, restart the service.
- **Open tasks keep the stages that they began with**, also one that waits for your answer. They need the worker `clerk`, which
  no new task uses. If you take it away, such a task stops before it writes to Linear and says `the definition has no agent
  'clerk'`. It goes on by itself once the worker is back. So leave `workers/clerk/` until no task is open that began before.
- **Back to the old definition** works too: check out the commit before in the clone. New tasks take the old stages, and open
  ones keep theirs. One with the new stages goes on up to `ship`, which needs the worker `watcher`, and waits there.
- **Back to an older factory** is something else. It doesn't start while the full log of a task with the new stages is there. One
  from before [#298](https://github.com/jamesc/beamtalk-willow/pull/298) doesn't start with `keys` or `reads` in the permissions either: take them out first. The factory's
  README says what to do, under "Going back to an older build".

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

The new stages were only tried with stand-ins for the agents and for GitHub, and without Linear. So stay close to the first tasks, and look in
`willow status` for what was refused or not written.

## Change it

`factory/` is changed by pull request, like code: `factory.yaml` has the stages, `workers/` what each
worker is told, with its skills, and `runners/checkout.yaml` how a workspace is made. Rules for work on
Beamtalk belong in [AGENTS.md](../../AGENTS.md), which every agent reads. The format is the
[Open Factory Spec](https://github.com/jamesc/beamtalk-ofs).

The head of `factory.yaml` says how to read it. The words in it are explained in Willow's
[definition.md](https://github.com/jamesc/beamtalk-willow/blob/main/docs/definition.md).

Your answer reaches the next stage and each later one that has `inputs` or is done by the foreman, so keep the `inputs` of a stage
that needs it. What you say when asked about a push only reaches `code`. That is why the outputs of `code` and `build` repeat it.

**The definition knows none of Beamtalk's tools**, only commands of this repository: `scripts/setup-workspace.sh`
gets a fresh clone ready, and `just` recipes are the checks. Another project would do the same, with a script
of its own for the setup and commands of its own for the checks. To fix the tools themselves, the spec has an image, `dockerImage`
in `runners/checkout.yaml`: `none` here, as the tools are those of your machine, and for later, with containers.

No CI job checks the definition. Do it by hand, in a checkout of this repository. No service is needed:

```bash
willow check --definition factory
```

After the merge, bring it to your service as [Updating](#updating) says. A worker with another name, another
command or another MCP server also needs a change in your permissions.
