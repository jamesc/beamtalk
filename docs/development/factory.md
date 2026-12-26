# Beamtalk's factory

[beamtalk-factory](https://github.com/jamesc/beamtalk-factory) is a service on your machine that gives
tasks to coding agents and takes each through the same stages. `factory/` is its definition for this
repository:

| Stage | Who | What happens | Asks you |
|---|---|---|---|
| triage | triager | Is it one clear task, and still open? | if it isn't clear, or too large |
| plan | planner | The cause or the design, the files, the tests | if only you can decide something |
| build | coder, then the service | Code and tests, a commit. Then the service runs `just ci-changed`, and the coder mends what fails. Then the push, and the pull request if there is none yet | always, before each push |
| verify | reviewer | Looks for mistakes in the open pull request; back to build if there are any | |
| ship | foreman | Says what the pull request changes and what was checked | always: you merge it, or say what has to change |

What verify or you want changed becomes another commit on the same pull request. At `ship`, look at CI and
the review on GitHub. If something is red, answer with the failing check or the comment, and the task
goes back to build. Once you have merged, say so, and the task ends.

**`just ci-changed` is run by the service**, not by an agent, before each push. If it fails, the coder gets
the end of the output and mends it, and it runs again. After three failures in a row the task is held, and so
it is at once if the check could not run, for example because it took more than two hours. `factory status` then
says what to do, and `factory retry <task>` runs the check again. The question before a push says whether it
passed on just the commit that is shown. Tasks that began before the definition had the check go on without it, but their coder already
gets the new instructions, which leave `just ci-changed` to the service. So finish such tasks before the
`git pull` that brings the check, or run `just ci-changed` yourself before you agree to their push.

A foreman decides after each stage how it goes on. Your answers go to the agents word for word.

## Before you start: what can go wrong

- **The permissions are not a sandbox.** They prevent accidents. The coder may run `just` and `cargo`,
  and can change what those run. So it can run anything as your user: read your keys and logins, use the
  network, answer the questions meant for you, and read the GitHub token in the service's environment.
  If that is too much, run the service as a user of its own or in a container, with only what it needs.
- **"Change nothing" is an instruction.** Triager, planner and reviewer can change files in the
  workspace, and the factory has no level that only reads. They can't commit, but the coder's `just` and
  `cargo` run what they changed, for example in the `Justfile` or a test, with all that the coder can do.
  Triager and planner read issues, so don't start a task on an issue with text you don't trust.
- **Workspaces are never deleted.** Each task has a full clone with a full build of its own. Delete
  those of finished tasks by hand, in `workspaces` in the data directory.
- **Two tasks at a time** are enough to begin with (`FACTORY_MAX_RUNS=2`): each may be running a build
  and the whole test suite.

## Start it

1. **Set up the factory** as "Try it" and "The command `factory`" in
   [its README](https://github.com/jamesc/beamtalk-factory#try-it) say, up to a finished task. The
   machine also needs what `just ci-changed` needs here, see
   [CONTRIBUTING.md](../../CONTRIBUTING.md#getting-started). With `mise`, trust the directory of the
   workspaces once, since each has a `mise.toml`:
   `mise settings add trusted_config_paths ~/beamtalk-factory-data/workspaces`.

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
   before there were such checks says nothing and leaves the check out, so update it first.

4. **Make two keys.** Neither goes in a file.
   - Linear: a personal API key with only the permission to read. Triager and planner get it.
   - GitHub: a fine-grained token for `jamesc/beamtalk` alone, with read and write access to `Contents`
     and `Pull requests`, that ends after some days. Only the service gets it.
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

`factory status` shows the questions and which command answers them. Before you agree to a push, look at
`factory diff <task>`: a pushed branch runs in CI. `beamtalk workspace stop` stops the service.

## What it can't do yet

- **Follow the pull request.** It doesn't see CI, review comments or conflicts. You do that at `ship`, and
  you merge: the factory never does.
- **Change the title or text** of the open pull request, or add a label such as `ci:corpus`.
- **Mend a conflict with `main`.** The coder may not run `git fetch` or `git merge`. Do that yourself on
  the pull request, best just before you merge: the task's clone doesn't get your commits, so a later push
  by the service would be refused.
- **Change `.github/workflows`.** Such a push is refused unless you allow it in the permissions.
- **Write to Linear.** An issue doesn't move to In Progress, and gets no comments.
- **See open pull requests** that the issue doesn't link to.
- **Start by itself.** You start each task.

The way through the stages was tried with a stand-in for the agents. No real agent has worked with this
definition yet, nor has it been connected to Linear. So stay close to the first tasks, and look in
`factory status` for what was refused.

## Change it

`factory/` is changed by pull request, like code: `factory.yaml` has the stages, `workers/` what each
worker is told, with its skills, and `runners/checkout.yaml` how a workspace is made. Rules for work on
Beamtalk belong in [AGENTS.md](../../AGENTS.md), which every agent reads. The format is the
[Open Factory Spec](https://github.com/jamesc/beamtalk-ofs).

An answer of yours only reaches the next stage. That is why plan and build repeat your answers in their
output; keep that when you change them.

No CI job checks the definition. Do it by hand, in a clone of beamtalk-ofs. It prints nothing if all is well:

```bash
beamtalk run OfsCheck main: /absolute/path/to/beamtalk/factory
```

After the merge, `git pull` in `~/beamtalk-definition`. New tasks use the new definition, open ones keep
their stages. A worker with another name, another command or another MCP server also needs a change in
your permissions, and those are only read when the service starts.
