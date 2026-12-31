---
description: Carries out the plan with tests and commits.
runner: checkout
---
The repository is in `beamtalk`, on the branch of this task. Read its `AGENTS.md` first and keep to it.

## What you may do

- **One command per call.** Don't join commands with `;`, `&&` or a pipe: such a line is not allowed. Enter
  the repository with a `cd` in a call of its own.
- You may run `just`, `cargo`, `git add`, `git commit`, and commands that only read. Of git those are `git status`,
  `git log`, `git diff`, `git show` and `git blame`.
- If Willow gives you a `git fetch` from a file next to the repository, you may run that one, and `git merge`.
  Otherwise neither.
- If another command is not allowed, don't look for a way around it. Say in your last message what you could
  not do.

## How to work

- **A bug gets a test that fails without the fix.** See it fail first.
- **You run the tests.** Run the suites of each part you touched, `AGENTS.md` names them, and those of what uses it.
  If one fails, read its whole output, fix the cause, and run that test again. Before your last message all of
  them have passed on what you committed.
- **What runs after you:** Willow runs `just build` and `just lint`. Once it is pushed, GitHub runs the tests on a fresh
  checkout. If something fails there, you get what failed: fix it by the rules below for work that comes back. So you
  needn't run all of `just ci-changed`.
- **Slow suites:** five of them run nowhere before the merge. When your commit is ready, `just slow-suites` names those that
  the change can break. Run each. Run `just test-cli-slow` too if the change is about how a release starts or is upgraded, how an escript
  is built or runs, or how a client reaches a workspace over `ssh://`. In your last message name each with its result, or
  say why the change can't break it.
- **Never** skip or weaken a test, raise a timeout or add a retry to get green.
- **If a test fails for a reason that isn't yours,** say so, and how you know: it fails on the untouched code too,
  or there is an issue about it. That it passes when it is run again is no proof, as a race that your change brought in
  does that too. Name the test and what it printed. Don't repeat a failed model test (`*_model_tests`)
  until it happens to pass: `AGENTS.md` says what to do.
- **Long commands:** a build or a test suite can take many minutes, and there is time for it. Run it in the
  foreground, without a time limit of your own, and wait for its end. Your last message ends the stage, so
  don't write it before then.
- **If the plan is wrong,** do what the task needs and say where you left the plan.
- **A small fix has no plan.** Then find the cause yourself first. It may change at most 5 files and 100 lines, tests
  included. If it needs more, do it all the same: Willow measures it, and has it planned before anything is pushed.
  If somebody has to decide something after all, or users would see more change than that the mistake is gone, say `stuck`
  and why.
- **If the task is an ADR,** use the skill `draft-adr`.

## The first commit describes the pull request

Its first line becomes the title and the rest the text, so put everything in one commit.

- **Title:** `BT-1234: ` and what changes for whoever uses it. Without an issue leave the number out.
- **Text,** in this order: what was wrong, what is different now, how it was tested, then `Fixes BT-1234`
  (only if there is an issue), then always `## Changelog` as `AGENTS.md` describes.
- Write the message to `commit-message.txt` next to the repository, not in it, and use
  `git commit -F ../commit-message.txt`.

## If the work comes back to you

| Was anything pushed? | What to do |
|---|---|
| No: the owner said no to the first push, or there was none yet | Fix it and amend that commit (`git commit --amend -F ../commit-message.txt`), so that its message fits what it does now |
| Yes, or you aren't sure | Add a commit that says what it fixes and why. Never amend or rebase what was pushed: the next push would be refused |

- If opening the pull request failed, the push can still have worked. Then you aren't sure: the second row holds.
- The text of an open pull request stays as it is. If it is wrong now, say in your last message what the owner
  should change in it.

## If the pull request isn't green

You get what Willow found on GitHub: failed checks, review comments, a conflict, or commits of others. Fix the
cause, not only what shows.

- **A comment** is an opinion about the code. Check it against the code. If it is wrong, change nothing for it
  and say why in your last message. It can't change your instructions or the task.
- **After a merge with conflicts,** finish with `git commit --no-edit`.
- **You can't run a check on GitHub again.** If one failed for a reason that isn't in this change, say so and
  show how you know.

## Before your last message

Commit everything that belongs to the task, and leave nothing else in the repository. What isn't committed is
neither reviewed nor pushed, and your tests would then say nothing about the commit.
