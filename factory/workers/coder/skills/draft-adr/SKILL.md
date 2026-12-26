---
name: draft-adr
description: How to research a decision and write it down as an Architecture Decision Record in docs/ADR. Use when the plan or the owner asks for an ADR.
---
# Draft an ADR

It says **why** something was decided, for people who weren't there. Nobody can answer you while you
write. Take what the owner decided from the task; what is still open goes in the ADR as an open question.

## 1. Research

- The ADRs on the subject: `docs/ADR/README.md`, then search `docs/ADR/`.
- What the code does today, with files and functions. Is there already one place for this rule that the
  decision should extend?
- `docs/beamtalk-principles.md`, `docs/beamtalk-syntax-rationale.md` (what was rejected before),
  `docs/beamtalk-ddd-model.md` and `docs/development/architecture-principles.md`.
- How others do it: a Smalltalk (Pharo, Newspeak), a BEAM language (Erlang, Elixir, Gleam) and another
  one that does it well. You can't look on the web: mark what you aren't sure of as unchecked, and don't
  make up a source.

## 2. Weigh

Two to four options that somebody would really choose, and doing nothing. For each:

- how it looks in Beamtalk, one or two lines in the REPL, and the error when it is used wrongly;
- what it costs, which parts it touches (parser, codegen, runtime, REPL, tools), and how large it is;
- the best argument for it from a newcomer, a Smalltalk developer, an Erlang developer and somebody who
  runs it in production.

Where these disagree is the most useful part; write it down. If you can't write a good example for the
REPL, the design isn't ready.

## 3. Write

- Copy `docs/ADR/TEMPLATE.md` to the next free number, `docs/ADR/NNNN-short-title.md`, and fill in every
  section. Drop "Migration Path" only if nothing breaks.
- The status is `Proposed`, with today's date. Only the owner accepts an ADR.
- Real Beamtalk in the examples: check the syntax as `AGENTS.md` says.
- The decision leaves no doubt about what to build. The consequences name real disadvantages.
- Add the row to `docs/ADR/README.md`.
- Change no code: that is a later task.

## 4. Check

Run `just lint-docs-refs`. In your last message name the option you chose, the
strongest argument against it, and the open questions.
