# OTP report draft: `erlc +from_core` fails with "Internal consistency check failed" on a boolean-only `case`

## Outcome (BT-4824, BT-5902): not filed, not a bug

**Do not file this upstream.** The pre-filing checks (2026-12-08) found that the
repro is invalid Core Erlang, so the codegen fallback is a validity
requirement, not a workaround.

* **Reproduced** on every release tested: `erlc +from_core q1.core` fails with
  `Internal consistency check failed … Instruction: {jump,{f,0}} … Error:
  throws_exception:`, exit 1, no `.beam`. The `q1_fixed.core` control compiles
  on all three:
  * OTP 27.3.4.9
  * OTP 28.5
  * OTP 29.1.3 (latest)

  (27 and 29 builds came from builds.hex.pm, sha256 verified.)
* **Already reported upstream:** erlang/otp#9030, "Non-total case in core file
  results in cryptic error message" (Nov 2024), the same class of bug. The
  maintainer (jhogberg) answered: "You haven't defined what happens when `V`
  doesn't match those patterns, so that's not valid code." It was labelled
  *not a bug* and closed; the only defect acknowledged was the stray trailing
  `:` in the message.
* **Conclusion:** `q1.core` is non-total (the outer `case` has no catch-all),
  and `q1_fixed.core` differs only by adding one. A new report would be closed
  as a duplicate of #9030 or as not a bug.
* **Consequence:** `case_clause_fallback`
  (`crates/beamtalk-codegen/src/core_erlang/util.rs`) is required for valid
  Core. Every `case` codegen emits must be total. Do not drop it on a future
  OTP release.

The rest of this file is the original draft, kept as the reproduction record.
Where it says "A `case` without a catch-all is valid Core Erlang", "Workaround"
or "we are not blocked", read it in light of the outcome above.

---

**Original status:** drafted, not filed. Tracked in BT-4787; root cause found in
BT-4202 (PR #5087).

## Summary

Compiling Core Erlang with `erlc +from_core` crashes the compiler's back end
(reported as `Internal consistency check failed - please report this bug.`,
instruction `{jump,{f,0}}`) for a `case` that has no catch-all clause, when its
scrutinee is itself a `case` with one branch that provably matches neither of
the outer clauses. In larger programs the same family of crash surfaces as
`beam_clean ... undefined_label`.

Adding one catch-all clause to the outer `case` makes the module compile.

## Environment

* OTP 28.5 (`erlang:system_info(otp_release)` = `28`, erts 16.4), Linux x86_64.
* Only OTP 28 was tried. OTP 27 (the other version in `otp-support.toml`) has
  **not** been checked; the filer should try it before reporting.

## Steps to reproduce

```
cp q1.core.txt q1.core && erlc +from_core q1.core
```

`q1.core.txt` is in this directory (11 lines of Core Erlang, no Beamtalk involved; copy it to `q1.core` first, because the repo ignores `*.core`):

```erlang
module 'q1' ['run'/1]
  attributes []
'run'/1 = fun (Self) ->
  case case call 'foo':'bar'() of
         <'true'> when 'true' -> 'a'
         <N> when 'true' -> call 'foo':'send'(1)
       end of
    <'false'> when 'true' -> 'k'
    <'true'> when 'true' -> 'nil'
  end
end
```

## Expected

The module compiles. At worst, the compiler reports an ordinary error or warning
about the unmatched value `'a'`. A `case` without a catch-all is valid Core
Erlang, and failing to match is a runtime `case_clause` error.

## Actual

```
q1:1: function run/1+9:
  Internal consistency check failed - please report this bug.
  Instruction: {jump,{f,0}}
  Error:       throws_exception:
```

(exit status 1, no `.beam` written)

## Workaround and control

`q1_fixed.core.txt` is identical except for one extra clause on the outer `case`:

```erlang
<M> when 'true' -> call 'erlang':'error'({'case_clause', M})
```

after copying it to `q1_fixed.core`, `erlc +from_core q1_fixed.core` succeeds. Binding the inner value to a variable
first does not avoid the crash, and replacing the inner `case` with a constant,
or the scrutinee `call` with a constant, also compiles. That points at the
optimiser seeing that the `'a'` branch can only fail, then leaving a jump to a
label that no longer exists.

## Why it matters to us

Beamtalk emits this shape for `whileTrue:`/`whileFalse:` loops whose condition
tail is an inlined pure conditional. The repository's `case_clause_fallback`
helper (`crates/beamtalk-codegen/src/core_erlang/util.rs`) adds the explicit
catch-all for this reason, so we are not blocked.
