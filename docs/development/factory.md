# Beamtalk's factory

[beamtalk-factory](https://github.com/jamesc/beamtalk-factory) is a service on your machine that gives
tasks to coding agents and takes each through the same stages. `factory/` is its definition for this
repository:

| Stage | Who | What happens | Asks you |
|---|---|---|---|
| triage | triager, then clerk | Is it one clear task, and still open? Then the issue in Linear is set to In Progress and gets missing labels, or is closed as a duplicate | if it looks like a duplicate, isn't clear, is too large, or a larger issue covers it |
| plan | planner | The cause or the design, the files, the tests | if only you can decide something |
| build | coder, then the service | Code and tests, a commit. Then the service runs `just ci-changed`, and the coder mends what fails. Then the push, and the pull request if there is none yet | always, before each push |
| verify | reviewer, then the service | Looks for mistakes in the open pull request. Then the service waits until it is green; back to build if it isn't, or if there are mistakes | |
| ship | foreman | Says what the pull request changes and what was checked | always: you merge it, or say what has to change |

What verify or you want changed becomes another commit on the same pull request. At `ship` it was green a
moment ago: merge it and say so, and the task ends. Or say what has to change, and the task goes back to build.

**Green** means that the required checks have passed, no review thread is open, no review asks for changes,
and there is no conflict with `main`. The service looks at that itself after `verify`, with no agent running,
and waits for the end of CI also if the reviewer has found something. If
something is wrong, the coder gets it: the end of the failed logs, the comments with file and line, or the
commits of `main` to merge. The next push, which you are asked about as always, goes to the same pull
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
  task is held. The factory never merges.
- **You can commit to the branch.** The coder merges your commits before its next push. Don't rewrite the branch: then
  the task is held.

**`just ci-changed` is run by the service**, not by an agent, before each push. If it fails, the coder gets
the end of the output and mends it, and it runs again. After three failures in a row the task is held, and so
it is at once if the check could not run, for example because it took more than two hours. `factory status` then
says what to do, and `factory retry <task>` runs the check again. The question before a push says whether it
passed on just the commit that is shown. Tasks that began before the definition had the check go on without it, but their coder already
gets the new instructions, which leave `just ci-changed` to the service, and their reviewer believes that it
ran. The same goes for the wait until the pull request is green: open tasks don't have it. So finish such
tasks before the `git pull` that brings the checks. Or run `just ci-changed` yourself before you agree to
their push, and look at CI yourself at `ship`.

A foreman decides after each stage how it goes on. Your answers go to the agents word for word.

**Duplicates:** triage shows you both issues and why it takes them for the same. Only if you say yes is
this one marked as a duplicate of the other, which moves it to Linear's status Duplicate, and the task
ends. You can undo that in Linear. If you say no, the work goes on with what you said. The factory closes
an issue for no other reason. If Linear refuses a change or can't be reached, the task goes on, and
triage's output says what was not changed.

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
- **Only the clerk is given the key that can write to Linear**, and it runs after your answers. It gets
  the task, what triage proposed and what you said. It also looks up the issue to change it, so text in
  there can reach it, directly or through triage. That it changes only the status, the labels and the duplicate,
  and only on the task's issue, is an instruction and no guarantee: the tool can change other fields and
  other issues, too. The key sets the limit, so give it as little as step 4 says.
- **Workspaces are never deleted.** Each task has a full clone with a full build of its own. Delete
  those of finished tasks by hand, in `workspaces` in the data directory.
- **Two tasks at a time** are enough to begin with (`FACTORY_MAX_RUNS=2`): each may be running a build
  and the whole test suite.

## Start it

1. **Set up the factory** as "Try it" and "The command `factory`" in
   [its README](https://github.com/jamesc/beamtalk-factory#try-it) say, up to a finished task. It
   has to include [#107](https://github.com/jamesc/beamtalk-factory/pull/107): an older one refuses this
   definition, or if it is running, goes on with the one it had. The machine also needs what `just ci-changed` needs here, see
   [CONTRIBUTING.md](../../CONTRIBUTING.md#without-devcontainer). **Before the first task, run
   `just check-tools`** in a checkout of this repository: it names each missing tool with the command
   that installs it. Every task's `just ci-changed` starts with it and fails without them. If you use
   `mise`, each new workspace is trusted when it is made (`factory/runners/checkout.yaml`). One from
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

   The definition loads only if they let the service run `just ci-changed` for the coder. In the example
   `just *` does. If you want to allow the coder less, keep an entry `just ci-changed`. A factory from
   before there were such checks says nothing and leaves them out, also the one for the pull request, so
   update it first.

4. **Make three keys.** None goes in a file.
   - Linear, for reading: a personal API key with only the permission `Read`. Triager and planner get it.
   - Linear, for writing: a second one with only `Create and update issues`, limited to the team `BT`.
     Only the clerk gets it. Both are made in Linear under Settings, Account, Security & Access
     ([Linear's page](https://linear.app/docs/api-and-webhooks)). The clerk also has to look up the
     issue's internal number, and nobody has tried yet whether a key with that one permission may. If
     Linear refuses the clerk, make a key that has `Read` as well.
     Without this key a task fails as soon as triage has something to write.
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

5. **Start the service** in the same terminal, in the directory of beamtalk-factory, and give it a task:

   ```bash
   export FACTORY_ROOT=~/beamtalk-definition/factory
   export FACTORY_PERMISSIONS=~/.config/factory/permissions.yaml
   export FACTORY_DATA=~/beamtalk-factory-data
   export FACTORY_MAX_RUNS=2
   beamtalk run .
   factory start "BT-1234"
   factory watch
   ```

   `FACTORY_ROOT` is the directory `factory` in that clone, not the clone itself.

`factory status` shows the questions and which command answers them. The dashboard has buttons for some
answers. If triage's duplicate is none, say in words what is different. Before you agree to a push, look at
`factory diff <task>`: a pushed branch runs in CI. `beamtalk workspace stop` stops the service.

## What it can't do yet

- **See everything on the pull request.** Plain comments below it don't count, only reviews and threads. A review
  that comes after CI is green can be missed: the one in CI is a required check, so it is waited for.
- **Change the title or text** of the open pull request, or add a label such as `ci:corpus`. A later push
  only adds commits, and the question before it shows those.
- **Notice a conflict after `verify`.** At `ship` nobody looks any more. If there is one by then, answer that it has
  to be solved: the coder gets `main` after the next look at the pull request.
- **Change `.github/workflows`.** Such a push is refused unless you allow it in the permissions.
- **Do more in Linear** than triage does. An issue gets no comments, and nothing sets it back if you drop
  the task after triage.
- **See open pull requests** that the issue doesn't link to.
- **Start by itself.** You start each task.

The whole way through the stages was only tried with a stand-in for the agents. Real agents have read an issue
in Linear, planned and coded, but not got to a pull request yet, and the clerk hasn't changed an issue. So stay
close to the first tasks, and look in `factory status` for what was refused. Look there first if nothing changes
in Linear: its documentation doesn't name the tools of its MCP server, so they can get other names than those in
the permissions. Then put the refused name in your permissions, and restart the service.

## Change it

`factory/` is changed by pull request, like code: `factory.yaml` has the stages, `workers/` what each
worker is told, with its skills, and `runners/checkout.yaml` how a workspace is made. Rules for work on
Beamtalk belong in [AGENTS.md](../../AGENTS.md), which every agent reads. The format is the
[Open Factory Spec](https://github.com/jamesc/beamtalk-ofs).

Your answer at a gate reaches the next stage and each later one that has `inputs` or is done by the
foreman, so keep the `inputs` of a stage that needs it. Two kinds don't get out of the stage they are
inside: those in `triage`, and what you say when asked about a push, which only reaches `code`. That is
why the outputs of `triage`, `code` and `build` repeat them.

No CI job checks the definition. Do it by hand, in a clone of beamtalk-ofs. It prints nothing if all is well:

```bash
beamtalk run OfsCheck main: /absolute/path/to/beamtalk/factory
```

After the merge, `git pull` in `~/beamtalk-definition`. If step 1 names a newer beamtalk-factory by then,
update and restart that first. New tasks use the new definition, open ones keep
their stages. Your copy of the permissions doesn't change with it: if
`factory-permissions.example.yaml` changed, copy it again or take the changes over, and restart the
service, which only reads it when it starts. A worker with another name, another command or another MCP
server also needs a change there.
