---
name: review-adr
description: How to review an Architecture Decision Record and report its weaknesses. Use when a change adds or edits a file in docs/ADR.
---
# Review an ADR

An ADR is what somebody reads in a year to learn why. Report only; the author fixes it.

## 1. Is it complete and true?

- Every section of `docs/ADR/TEMPLATE.md` is there and says something, or says why it doesn't apply.
- `docs/ADR/README.md` has its row, with the same number, title and status.
- **Look up every claim about the code:** files, functions, counts, how it behaves today.
- **Check each example** against `docs/guide-*.md` (index: `docs/beamtalk-language-features.md`) and code in `stdlib/` or
  `examples/`. A wrong example does more harm than none.
- The parts fit: what the decision says, the plan carries out, and the consequences follow from it.

## 2. Does the reasoning hold?

- **Problem:** is it real, and shown? Is it one decision, or several in one?
- **Alternatives:** would a sensible engineer argue for each of them? Is doing nothing among them? Is
  the reason against each one honest?
- **Steelman:** the best case for what was rejected, not a polite nod. If it convinces you more than the
  decision does, say so.
- **Consequences:** are there real disadvantages? Think of hot code loading, supervision, calls from
  Erlang, speed, and what users have to change.
- **Prior art:** which claims about other languages have no source? You can't look on the web, so name
  them as unchecked.
- **Plan:** does the first step prove the riskiest assumption? Are the tests named?

## 3. What did nobody ask?

- What does it take for granted that may not hold?
- Does it contradict another ADR, or build on one that is only proposed?
- Would something simpler give most of the use?
- What does the user see, in the REPL and when they get it wrong?

## 4. Report

For each finding: the section, what is wrong, and what would put it right. Say which **must be fixed**
(wrong facts, a missing section, reasoning that doesn't carry the decision) and which **could be better**.
List questions that only the owner can answer apart. If nothing must be fixed, say so first.
