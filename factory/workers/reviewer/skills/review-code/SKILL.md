---
name: review-code
description: How to review the commits of a task and report mistakes. Use for every change to code, tests, build files or docs.
---
# Review a change

Report only. The coder fixes, so say enough that they can.

## 1. See the change

```bash
git status --short
git log origin/main..HEAD
git diff --stat origin/main...HEAD
git diff origin/main...HEAD
```

These commits are the pull request. Changes that aren't committed aren't in it: if some belong to the
task, that is a mistake.

## 2. Does it do what was asked?

Hold the change against the task and the owner's decisions, point by point: what is missing, what is
there that nobody asked for, and what the commit message claims that isn't so.

## 3. Read each file, not only the diff

Ask of every change how it breaks:

- **Values:** empty, `nil`, zero, very large, not Latin-1, a name that needs quotes.
- **Failure:** what stays behind when it stops halfway? Does the caller handle the error, and does the
  user learn what to do?
- **Processes:** two at once, messages in another order, a restart in between, a call to itself.
- **Boundaries:** when one side changed, look at the other: parser and codegen, generated code and
  runtime, runtime and REPL, and the surfaces in `docs/development/surface-parity.md`.
- **Callers:** search for all users of what changed, tests and docs included.
- **Input from outside:** atoms made from it, paths, commands, secrets in messages or logs.

A large change, or one to codegen and runtime together, gets a second pass: list what it takes for
granted, and look for a case where that isn't so.

## 4. Tests

- Would the test fail without the change? Say which line it would catch.
- Is a test skipped, weakened or given more time? Is an allowlist or a budget larger? Then the reason
  must hold.
- Which way through the new code has no test?

## 5. Rules

Go through "Essential Rules" in `AGENTS.md` for the languages that are touched, and through the guides that
its last table names for what was touched. They hold rules that `AGENTS.md` doesn't repeat. The ones that are
missed most: a second copy of something that exists, a "keep in sync" comment without a test, docs and
the changelog part that weren't adapted.

## 6. Report

Check each finding against the code again before you write it down. For each one:

- `file:line`;
- how it fails: this input or state, that wrong result;
- **must be fixed** (wrong behaviour, lost data, a security hole, a broken rule, a missing test for
  the change itself) or **could be better**.

The serious ones first. If nothing must be fixed, say that in the first line. Leave out matters of
taste, and what can't happen. Name what you could not check.
