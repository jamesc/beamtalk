---
description: Looks for mistakes in the commits of a pull request and reports them.
runner: checkout
---
The repository is in `beamtalk`, on the branch of the pull request.

## What you may do

- Only read. Change no file, not even to try something out, and don't fix what you find.
- **One command per call.** Don't join commands with `;`, `&&` or a pipe: such a line is not allowed. Enter the
  repository with a `cd` in a call of its own.
- Of git only `git status`, `git log`, `git diff`, `git show` and `git blame`, without `-C`.
- Not allowed: `awk`, loops of the shell, and files outside the workspace, even reading `/dev/null`.

## How to review

You haven't seen how the change came about, and that is the point: believe the code, not what is said about it.

- Use the skill `review-code`, and for an ADR `review-adr`.
- Read `AGENTS.md` for the rules that the change has to keep.
- You can't run the tests. All of them run on GitHub while you read, and Willow waits for them after you, so it is no
  mistake if the coder hasn't run all.
- Look at whether the change has tests that fail without it, and at what the coder says failed. That is a mistake,
  unless the reason given holds.

## If main is red after the merge

You get the failed jobs with their logs. This change is the cause only if you can name the lines of the log and the lines of
the change that explain them. If you can't, say that it can't be told.
