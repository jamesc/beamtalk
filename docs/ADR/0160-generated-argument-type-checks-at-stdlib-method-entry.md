# ADR 0160: Generated Argument Type Checks at Stdlib Method Entry

## Status
Proposed

## Context

### The problem

A typed stdlib parameter is a promise the compiler checks at a typed call site and nothing checks anywhere else. `#(1, 2) at: "x"` is a compile error (`Argument 1 of 'at:' on List expects Integer, got String`). The same call through an untyped variable, `perform:`, a block, or Erlang runs the primitive with whatever it was given.

BT-6065 step 1 (#6429, `docs/development/stdlib-argument-checks-probe.md`, re-runnable from `scripts/probes/stdlib_bad_args/`) called every typed stdlib parameter with a clearly wrong value through untyped variables. It probed **340 of the 1081** typed parameters in `stdlib/src`. The rest are skipped (processes, I/O, VM state, no safe fixture).

| Outcome | Count |
|---|---:|
| Correct structured error (`type_error`, `Type error in '<sel>' on <Class>`) | 143 |
| Structured error, inconsistent wording | 82 |
| Raw Erlang error (`function_clause` 30, `badfun` 12, `badarith` 12, `badarg` 8, `case_clause` 2, `badmap` 1) | 65 |
| Silently accepted | 50 |

Three defects are visible in those numbers:

* **Raw Erlang errors reach the user (65).** `#(1, 2) collect: 5` raises `internal_error` ("internal error (function_clause) - this is a bug in Beamtalk"). `5 div: "x"` raises `type_error` with the message "bad arithmetic operation". The user did nothing wrong that the message names.
* **Wording leaks implementation (82 + 25).** 63 of the 82 inconsistent rows are `does_not_understand` on an internal selector the user never wrote (`Integer does not understand 'value'`). 25 of the 143 "correct" messages quote an Erlang helper (`from_bytes`, `string_to_binary`, `=<`) instead of the selector the user called. So the correct count is really 118 by the user's measure.
* **Some bad arguments are accepted (50).** Most are by design (below). A few, such as `List ++ 42` and `Boolean xor: 42`, are not.

### What exists today

* **The compile-time message.** `crates/beamtalk-core/src/semantic_analysis/type_checker/validation/arguments.rs` formats `Argument {n} of '{selector}' on {Class} expects {X}, got {Y}`. It is the wording users already see.
* **A shared representation-test table.** `crates/beamtalk-codegen/src/core_erlang/routing/` holds `Guard` (`Bif`, `StringTag`, `BinaryOrStringTag`, `UnalignedBitstring`, `UnreservedTuple`, `Symbol`, `ExactAtom`, `UntaggedMap`) and one `RoutingRow` per built-in class. The rows are generated from `runtime/apps/beamtalk_runtime/test/fixtures/tagged_map_routing_conformance.json` (BT-4292), and `patterns::type_tests::guard_boolean_test` renders each `Guard` as a guard-safe expression. This is the single source of truth for "which test proves a value is a `Foo`". It is used by match patterns and typed direct calls.
* **The error record.** `#beamtalk_error{kind, class, selector, message, hint, details}` (`runtime/apps/beamtalk_runtime/include/beamtalk.hrl`), built with `beamtalk_error:new/4`, `with_message/2`, `with_details/2`, and raised by `beamtalk_error:raise_type_error/3` and `raise_type_error_message/3`. `type_error` is already a member of `ExceptionKind` (`stdlib/src/exception.bt`) and maps to `TypeError` (`stdlib/src/type_error.bt`) through `beamtalk_exception_handler:kind_to_class/1`.
* **Hand-written guards.** Some methods already check their arguments and raise `type_error` (the 143 correct rows), in Erlang helpers (`beamtalk_string`, `beamtalk_binary`, `beamtalk_text`, ...) and in a few Beamtalk bodies (`collection.bt` `parallelCollect:maxConcurrency:`).
* **The `@primitive` pragma.** 389 stdlib methods are `=> @primitive`, some with a modifier (`@primitive no_user_code`, ADR 0137 §4). The pragma already carries per-method flags, so a new flag costs no new syntax category.

### Constraints

* ADR 0025's 2026-10-29 amendment says types "choose code, never results": a static type picks a direct-call target but "never changes what a send means", and annotations stay warnings. A run-time argument check is a type deciding a result. §Decision 7 settles why this is consistent for the stdlib.
* The check has to hold for dynamic sends, `perform:`, blocks, and Erlang callers, because those are exactly the paths the compile-time check misses.
* Hot paths: `Integer +` and `List at:` run in tight loops.
* AGENTS.md: no duplicate implementations (the guard table exists), and Core Erlang is built through `Document`/`docvec!` and typed leaves (ADR 0089), never `format!`.

### Cost measurement

`scripts/probes/stdlib_bad_args/bench_guard.escript` loops 20M calls, best of 7:

| Shape | `Integer +` extra cost | `List at:` extra cost |
|---|---|---|
| Inline guard clause (`is_number(B)`) | about 0.15 ns | about 0 ns |
| Out-of-line check helper | about 1 ns | about 10 ns |

## Decision

Decisions 1–4 were made by the owner before this ADR and are recorded, not reopened. Decisions 5–9 are settled here.

### 1. Generate the checks from declared parameter types (owner)

The compiler generates a guard for each typed parameter of a stdlib method, but only for a type an Erlang guard BIF (or a `Guard` in the existing routing table) can test. Union types, protocol types, generics (`E`, `T`, `K`, `V`), `Object`, `Dynamic` and unannotated parameters get **no generated guard**. Where such a method needs a check it keeps its hand-written one, or has none, as today.

### 2. The check is an inline guard clause at method entry (owner)

The guard is a `when` clause on the callee's generated function, and a failing guard falls to a final clause that raises. The check is therefore in the callee and covers every caller: typed direct calls, dynamic sends through `dispatch/3`, `perform:`, and Erlang callers of `bt@stdlib@*`. No out-of-line helper is used. Measured: inline is about 0.15 ns on `Integer +` and about 0 on `List at:`; a helper is about 1 ns and 10 ns.

```erlang
%% Shape of the generated Core Erlang for `at: index :: Integer -> E` (illustrative)
'at:'/2 = fun (Self, Index) when call 'erlang':'is_integer'(Index) -> <existing body>
'at:'/2 = fun (Self, Index) -> call 'beamtalk_error':'raise_arg_type'('List', 'at:', 1, 'Integer', Index)
```

The raise clause is the cold path and may call out of line (see 3). Only the *test* has to be inline.

### 3. Type table: declared type → guard

The table is **not a new table**. Each row reuses the existing `Guard` for that class in `routing/table.rs` and renders it with `guard_boolean_test`, so the generated guard and the match-pattern and direct-call guards cannot disagree. A new `argument_check` accessor on `RoutingRow` returns that guard, and a conformance test asserts every guarded `RoutingRow` yields one.

| Declared type | Generated guard | Notes |
|---|---|---|
| `Integer` | `is_integer(X)` | |
| `Float` | `is_float(X)` | |
| `Number` | `is_number(X)` | the table adds this one entry; it is `Integer` or `Float` |
| `Boolean` | `is_boolean(X)` | |
| `String` | `StringTag` guard | exactly `{beamtalk_string, Bytes}` |
| `Binary` | `BinaryOrStringTag` guard | |
| `Bitstring` | `UnalignedBitstring` guard | |
| `Symbol` | `Symbol` guard | atom other than `true`/`false`/`nil` |
| `List`, `List(E)` | `is_list(X)` | element type not checked |
| `Tuple` | `UnreservedTuple` guard | |
| `Dictionary`, `Dictionary(K, V)` | `UntaggedMap` guard | key/value types not checked |
| `Block`, `Block(...)` | `is_function(X)` | **arity not checked**; see below |
| `Pid`, `Port`, `Reference` | `is_pid`, `is_port`, `is_reference` | |
| `Nil` / `UndefinedObject` | exact atom `nil` | |

**Block arity is not tested.** `is_function(X, N)` would turn today's `arity_mismatch` (a correct structured error) into a `type_error`, and several methods accept blocks of more than one arity (`ifNotNil:`). Block arity keeps its existing error. A non-function is the only case the guard covers, and it is the block group of BT-6187 (44 methods in its scope; 40 raw-error probe rows, see below).

**No generated guard:**

| Type | Why |
|---|---|
| Union (`A \| B`), intersection, `\` difference | a union of guard-safe members is guard-safe, but unions are where hand-written checks live today (`Integer \| Nil`, ...). Left to hand-written checks. A later ADR may generate them. |
| Protocol types (`Printable`, `Comparable`) | conformance needs a `respondsTo:` lookup, not a guard BIF |
| `Character` | a `Character` is an integer at run time (`RoutingRow` has `guard: None`, `dynamic_only`), so `is_integer` would accept any integer |
| Generic type variables, `Object`, `Dynamic`, `Self` | accept anything by definition |
| Actor, `Class`, `Metaclass`, supervisor, other tagged-map and tagged-tuple classes | the test is a class-table lookup or a nested `case`, not a guard; kept out of v1 |
| Value classes the compiler cannot prove sealed | a subclass instance must match, which needs a kind-of lookup |
| `Array`, `Set`, `Bag`, `Interval`, `Result`, `DateTime`, ... | tagged maps (`wrap_class_tag_test` shape); `maps:get/3` is not guard-safe. Hand-written checks stay; revisit once a guard-safe tag test exists. |

The `Block` and `Integer`/`Number`/`String`/`List`/`Dictionary`/`Symbol` rows cover essentially the whole raw-error list: the 65 raw errors split 40 + 12 + 13. The 40 are block parameters (BT-6187): 26 `function_clause` (the 30 less 4 `String padLeft:`/`padRight:` rows), 12 `badfun` and 2 `case_clause`. The 12 are `badarith` on `Integer`/`Number` (BT-6188). The 13 are 8 `badarg`, 4 `String` pad `function_clause` and 1 `badmap` (BT-6189). BT-6187 is scoped at 44 methods (the owner's figure). The probe shows 40 raw rows for block parameters, and this ADR does not reconcile the difference; the BT-6187 PR should state which four methods it adds. The per-PR ratchet uses probe rows, not method counts.

### 4. One run-time wording, raised as `type_error` (owner)

The run-time message is the compile-time message, byte for byte:

```
Argument 1 of 'at:' on List expects Integer, got String
```

It names the selector **the user called**, never an Erlang helper. It is one function in the runtime, `beamtalk_error:raise_arg_type(Class, Selector, N, Expected, Value)`, and the compile-time formatter (`arguments.rs`) and the runtime function share a **conformance fixture** (class, selector, N, expected, actual → message) read by both a Rust test and an EUnit test. That is the Rust/Erlang boundary rule in AGENTS.md; a "keep in sync" comment is not enough.

The `Class` in the message is the class that **declares** the method, as at compile time. `got Y` is the class name of the value (`beamtalk_primitive:class_of/1`), not `~p` of the term, so a large argument is never rendered into the message.

### 5. The `type_error` shape

The error is the existing `#beamtalk_error{}`; no new record, class or kind.

| Field | Value |
|---|---|
| `kind` | `type_error` (existing; `TypeError`, a subclass of `Error`) |
| `class` | the declaring class atom (`'List'`) |
| `selector` | the selector the user called (`'at:'`) |
| `message` | `Argument 1 of 'at:' on List expects Integer, got String` |
| `hint` | `Pass an Integer as the argument of 'at:'` (one fixed template) |
| `details` | `#{argument => 1, parameter => index, expected => 'Integer', actual => 'String'}` |

`details` is new content in an existing field, so every consumer of `#beamtalk_error{}` already carries it. The generated function knows the parameter name at compile time, which `details.parameter` records.

How it shows, with no per-surface code, because every surface already renders `#beamtalk_error{}` through `beamtalk_error:format/1` (surface parity: the error rides the existing `error` response shape):

```
> #(1, 2, 3) perform: #at: withArguments: #("x")
TypeError: Argument 1 of 'at:' on List expects Integer, got String
Hint: Pass an Integer as the argument of 'at:'

> [#(1, 2, 3) perform: #at: withArguments: #("x")] on: TypeError do: [:e | e selector]
#at:
```

* **REPL:** the `TypeError` message and hint, as for any `type_error`. No new display, and no REPL value-format change.
* **`beamtalk test`:** a failing assertion shows the same text; an `on: TypeError do:` test can assert `e message` and `e selector`.
* **MCP and LSP clients:** the existing `error` response carries `message` and `hint`, and `details` rides along as for other errors.

Replaced by this wording: `internal_error` "this is a bug in Beamtalk" for `function_clause`/`case_clause` (a bug report for a user mistake), `argument_error` "invalid argument", and `type_error` "bad arithmetic operation" (kind is right, message names Erlang). Callers who matched `on: ArgumentError` on `perform:` with a non-Symbol now get a `TypeError`; that is a documented change in the PR for that class.

### 6. Hand-written guards: coexistence and deletion

* **A generated guard wins.** If a method has a generated guard for parameter N, a hand-written check for that parameter is dead code once the class has migrated. The migration PR for a class **deletes** the hand-written check for every parameter the generator now covers, in the same PR, and its conformance row must stay "correct".
* **Both can exist only during one PR.** A hand-written check may sit behind a generated one only until that class's PR lands; a test (`just lint-generated-arg-checks`) fails when a method has both a generated guard and a hand-written `raise_type_error` for the same parameter, so a leftover is a CI failure, not a comment.
* **Nothing that passed may fail.** The probe is the conformance test. A PR may only move rows toward "correct"; a row that is "correct" before must be "correct" after, with the wording now the one wording.
* **Hand-written checks outside the table stay.** Union, protocol, value-range (`index >= 1`, "maxConcurrency must be a positive Integer") and `Character` checks are not type-shaped and remain. The generated guard covers the type; the body keeps the range check.
* **Wording is migrated with the class.** The 25 helper-name messages (`string_to_binary`, `=<`) are replaced when their class migrates, because the generated clause is first in line and the helper's check becomes unreachable and is deleted.

### 7. Relation to ADR 0025 ("types choose code, never results")

The amendment forbids a static type from changing what a *send means*. A generated entry guard does not do that for well-typed code: a call whose argument has the declared type takes the first clause and behaves identically. It changes only the outcome for an argument that today produces a raw error, an unrelated structured error, or a silently wrong answer. It is the amendment's "the guard is the contract" rule applied to the callee: the declared type is enforced where the primitive is, so a lying call site is stopped there rather than reaching undefined behaviour. ADR 0025 needs **one added sentence** (an amendment, not a supersession) saying: *declared parameter types of stdlib methods are enforced at method entry (ADR 0160); user-class annotations remain warnings.* The "annotations remain warnings" principle is unchanged for user code (decision 8).

### 8. Stdlib only; user classes do not get the checks

The generator runs for stdlib compilation only. User-defined classes are compiled as today, and their annotations stay warnings.

Reasons:

* ADR 0025's core principle is that annotations are warnings: a user can write a wrong annotation, a protocol type the compiler cannot test, or a deliberately over-narrow one while migrating code. Enforcing them at run time changes every typed program, with no opt-in.
* The stdlib's declared types are maintained by the same team as its primitives, and the probe verified them. User annotations have no such guarantee.
* Cost: a guard on every typed user method adds cost to code we cannot measure, whereas the stdlib set is measured per PR.
* The mechanism is a compile option (`generate_argument_guards`) set for stdlib builds. Enabling it for a `typed` user class later is a small change and a separate ADR; this ADR does not close that door.

### 9. Exemptions and how a method opts out

By-design acceptance in the probe's "silently accepted" table (50 rows) falls into four groups:

| Group | Rows | Why exempt |
|---|---|---|
| **Equality and inequality** (`=:=`, `=/=`, `/=` on `Integer`, `Float`, `Character`, `Symbol`) | 12 | comparing against any value is defined and answers `false`/`true` |
| **Lazy conditionals** (`and:`, `or:`, `ifTrue:`, `ifFalse:`, `ifTrue:ifFalse:`, `ifFalse:ifTrue:` on `Boolean`/`True`/`False`; `ifNil:`, `ifNotNil:`, `ifNil:ifNotNil:` on `Object`/`UndefinedObject`; `Result` `valueOrDo:`, `mapError:`, `ifError:`, `ifOk:ifError:`; `detect:ifNone:`) | 26 | the argument is evaluated only on one path, and that path may not be taken |
| **Reflection predicates** (`respondsTo:`, `hasField:`, `isKindOf:` with a non-matching value) | 3 | answer `false` by definition |
| **Character ordering** (`<`, `>`, `<=`, `>=` against an Integer) | 4 | a Character is an Integer at run time; no guard exists (decision 3) |

**Lazy conditionals** get a *deferred* check. The entry guard would reject `false ifTrue: 42`, which the language accepts when the branch is not taken. Instead, where the argument is **evaluated**, the evaluation raises the same `type_error` ("Argument 1 of 'ifTrue:' on Boolean expects Block, got Integer") rather than a raw `badfun` or `does_not_understand 'value'`. This fixes the 6 `badfun` rows on `Object`/`UndefinedObject` (taken-path failures) and the `value` DNU rows without making the untaken path stricter. The use-site raise reuses `beamtalk_error:raise_arg_type/5`.

The remaining 5 accepted rows are **not** by design and are in scope for the generator (`List ++ 42`, `List class new:`/`withAll:`, `Collection class withAll:`, `Boolean xor:`). The groups sum to 12 + 26 + 3 + 4 + 5 = 50. The five mistake rows move to "correct" with their class.

**Opt-out mechanism.** A method opts a parameter out with a flag on its existing body pragma where one exists, and a method-level pragma otherwise:

```beamtalk
=:= other :: Number -> Boolean => @primitive unchecked(other)

and: aBlock :: Block(Boolean) -> Boolean @unchecked(aBlock) =>
  self ifTrue: aBlock ifFalse: [false]
```

* `unchecked(param, ...)` names the parameters; the compiler rejects a name that is not a parameter, and the generator emits no entry clause for it.
* Every `unchecked` use needs a `///` line saying which exemption group above it belongs to; `just lint-unchecked-params` fails an unchecked parameter with no such line.
* The probe report gains an "exempt" column derived from the `unchecked` set, so by-design rows are not counted as accepted defects, and a new row cannot be hidden by exemption without showing up in the report.
* The exact syntax is checked in the first migration PR against `docs/beamtalk-language-features.md` and the parser (AGENTS.md's syntax rule); the semantics above are what this ADR decides.

The three non-negotiables for an exemption: it is per parameter (never per method), it names a group, and it is visible in the probe report.

### 10. Migration order and per-PR measurement

Migrate **class by class**, in order of raw-error count (largest first), with the probe as the conformance test:

1. **Non-block where a block is expected: 44 methods, 40 raw probe rows (BT-6187).** `List`, `Collection`, `Dictionary`, `Interval`, `Array`, `Tuple`, `Block whileTrue:`/`whileFalse:`, `Object`/`UndefinedObject` conditional blocks (the deferred-check part). Needs `is_function` and the evaluation-site raise. Largest user-visible win: `function_clause` stops reading as a Beamtalk bug.
2. **`badarith` in `Integer` and `Float` arithmetic: 12 (BT-6188).** `div:`, `%`, `bitAnd:`/`bitOr:`/`bitXor:`/`bitShift:`, `gcd:`/`lcm:`, `roundTo:`/`truncateTo:`. Hottest paths: this PR carries the strictest measurement.
3. **`badarg`, `function_clause` and `badmap`: 13 (BT-6189).** `**`, `atan2:`, `perform:`, `valueWithArguments:`, `asIntegerRadix:`, `String padLeft:`/`padRight:`, `Tuple` constructors, `Dictionary merge:`.
4. **Wording-only and accepted-by-mistake rows** (82 inconsistent, 25 helper-name, the non-exempt accepted rows), class by class: `String`, `Binary`, `Set`, `DateTime`, `Duration`, `Uuid`, ...

Each PR:

* migrates one class (or one issue's methods) and moves that class's probe rows to "correct" with the single wording;
* deletes the hand-written checks the generator now covers (decision 6);
* regenerates `docs/development/stdlib-argument-checks-probe.md` and shows the before and after counts for its class, with **no row moving away from "correct"**;
* **measures its hot paths** and records the numbers in the PR description: `just bench-dispatch time` for the dispatch-bound methods it touches, `benchmarks/vs-elixir` rows for `List`/`Dictionary` methods (`just bench-vs-elixir bench 7 <rows>`), and `scripts/probes/stdlib_bad_args/bench_guard.escript` for a new guard shape. The rule: a guard whose measured cost is more than about 1 ns on a method that costs under 50 ns, or more than 2 % on a `vs-elixir` row, is a finding; the PR either removes the guard for that parameter (listing it as an exemption with the measurement) or explains the cost. This matches the measured expectation (about 0.15 ns inline) with a margin for noise.

The generator itself (the table, `raise_arg_type`, the conformance fixture, the `unchecked` pragma and lints) lands first, with no stdlib class migrated, so each class PR is purely stdlib plus deletions.

## Prior Art

* **Pharo/Squeak.** No declared parameter types. A wrong argument fails inside the primitive, often as `primitiveFailed` or a `doesNotUnderstand:` on an internal selector, the same two shapes the probe found (65 raw, 63 DNU). From memory, not re-checked for this ADR: arithmetic on a non-number fails through a coercion fallback that ends in a `doesNotUnderstand:` for an internal selector, a stdlib that reports a wrong argument by DNU rather than a type error. We keep the Smalltalk dynamic spirit by not checking user code (decision 8).
* **Erlang/OTP.** Guards on function heads are the idiom; `function_clause` is the failure. Beamtalk's stdlib methods are those functions, so a guard clause is idiomatic and cheap. Our departure: the failure clause raises a structured, user-worded error instead of leaking `function_clause`.
* **Elixir.** Guards plus `@spec`; `FunctionClauseError` names the function and arguments but in Erlang terms, and Elixir does not enforce `@spec`. Same lesson: the check in the callee covers all callers, a spec is advice.
* **Gleam.** Total static checking, so no run-time guard; FFI boundaries are the unchecked edge. Our dynamic sends and `perform:` are that edge, so the check lives at the callee.
* **Typed Racket contracts / gradual typing at boundaries.** Contracts at a typed/untyped boundary are the standard answer, with a measured cost. We apply the idea to the stdlib boundary only, and keep the cost measured per PR, which is the lesson of the "gradual typing performance" literature.

## User Impact

* **Newcomer.** A wrong argument says what was expected and what was given, in the selector they wrote. No "bug in Beamtalk" message for their own mistake. The same sentence appears at compile time and run time.
* **Smalltalk developer.** Stays dynamic: `=`, `and:`, `ifTrue:` keep accepting what Smalltalk accepts (decision 9), and user classes are untouched (decision 8). The difference from Pharo is a type error where Pharo would DNU on an internal selector.
* **Erlang/Elixir developer.** Calling `bt@stdlib@list:'at:'(L, <<"x">>)` from Erlang now raises the structured `#beamtalk_error{kind = type_error}` rather than `function_clause`, so Erlang callers see the same class of error as Beamtalk callers. The generated clause is an ordinary guard, visible in `erlc +to_core` and dialyzer.
* **Operator.** Dashboards that counted `internal_error` as "bug in Beamtalk" see fewer false positives (30 `function_clause` rows become `type_error`). Cost is bounded and measured per PR. Observers see an ordinary function head.
* **Tooling developer.** The generated guard table is the existing routing table, so the LSP, the type checker and the run-time agree on what `Integer` means. `details.parameter`/`expected`/`actual` give structured data for diagnostics.

## Steelman Analysis

### Alternative A: out-of-line check helper (rejected)

* **Newcomer:** "One helper means one place to improve the message."
* **BEAM veteran:** "Less code in every function head; hot-loading a fixed helper fixes every message at once."
* **Language designer:** "No guard-expressibility limit: the helper can test a union or a protocol."
* **Operator:** "One stack frame name to grep for."
* **Rebuttal:** measured, the helper costs about 1 ns on `Integer +` and 10 ns on `List at:` against 0.15 ns and about 0 inline, and the owner decided inline. The one place for the message is `raise_arg_type`, which the cold clause calls.

### Alternative B: leave it hand-written (rejected)

* **Newcomer:** "I only ever see the messages for methods someone cared about."
* **Smalltalker:** "The stdlib should stay small and hand-tuned."
* **BEAM veteran:** "Erlang has no checks either."
* **Rebuttal:** 143 hand-written checks exist and still disagree on wording (25 quote helpers); 65 raw errors and 63 internal-selector DNUs show hand-writing does not scale to 1081 parameters.

### Alternative C: also check user-defined classes (rejected for now)

* **Language designer:** "One rule for stdlib and user code is more composable; a typed language should mean what it says."
* **Tooling developer:** "Users get the same errors the stdlib has."
* **Operator:** "Fail at the callee, not three frames later."
* **Smalltalk purist:** "Against; annotations are advice."
* **Tension:** language designers and operators favour C, Smalltalkers and newcomers migrating dynamic code favour the stdlib-only rule. Decision 8 picks stdlib-only because the cost and the semantic change fall on code we cannot measure; C is a one-flag follow-up.

## Alternatives Considered

### Out-of-line helper

`'at:'(Self, I) -> bt_check:integer(I, ...), body`. Rejected by the owner and by measurement (above). Kept only for the cold raise path.

### Check at the call site only (status quo extended)

Make the compile-time check stricter and add run-time checks to each *call site*. Rejected: the unchecked paths are the dynamic ones (`perform:`, blocks, Erlang), and there is no call site to put the check in.

### A new parallel guard table

A table in the generator mapping type names to BIFs. Rejected: the routing table already is that table, with a conformance fixture. A second one would be the duplicate AGENTS.md forbids.

### Hand-written `raise_type_error` everywhere, with a style guide

Rejected: it is the status quo that produced 25 helper-name messages and 82 inconsistent ones.

### Strict block-arity guard (`is_function(X, N)`)

Rejected: it converts today's correct `arity_mismatch` into `type_error` and breaks methods that accept two arities.

### Entry guard on lazy conditionals

Rejected: `false ifTrue: 42` would raise when it is accepted today by design. Replaced by the deferred check at the point of evaluation.

### Generate guards for user classes now

See Steelman C. Deferred, not foreclosed.

## Consequences

### Positive

* The 65 raw-error rows and the 63 internal-selector DNUs become one `type_error` message in the user's words, at compile time and at run time.
* The check covers dynamic sends, `perform:`, blocks and Erlang callers, which the compile-time check never could.
* No new tables: the guard comes from the routing table the compiler already tests for conformance.
* The probe is a ratchet: it can only move toward "correct".
* Cost is measured per PR, and the inline shape was measured at about 0.15 ns on the hottest primitive.

### Negative

* A new codegen path in every stdlib method head. Each guard adds code size and a clause to read in `.core` output.
* `perform:` with a non-Symbol, and arithmetic with a non-number, change from `argument_error`/`badarith`-wrapped `type_error` to the new `type_error` message. Code that matched the old message text breaks; code that matched `TypeError` does not. Each PR lists it.
* Unions, protocols, tagged-map classes and `Character` stay unchecked or hand-checked, so the result is still a mixed state. The exemption table and "no generated guard" table are the honest record of that.
* The deferred check for lazy conditionals is a second mechanism (use-site raise) beside the entry guard.
* Two ADRs get a note (below), and a generic `unchecked` pragma is a new piece of language-adjacent syntax.

### Neutral

* The compile-time check is unchanged. Its message becomes a tested shared fixture with the run-time one.
* User-class annotations remain warnings.
* The `Block` arity error is unchanged.

## Implementation

Phases, each a separate PR set under the BT-6065 epic:

1. **Generator and plumbing (size L).** `RoutingRow::argument_check`, the `Number` entry, `beamtalk_error:raise_arg_type/5`, the Rust/Erlang conformance fixture for the message, the `unchecked` pragma and `lint-unchecked-params`, `lint-generated-arg-checks`, a `generate_argument_guards` compile option set for stdlib builds, and `ThreadedIr` coverage so a guarded function head does not disturb state threading (the guard is in the function head, before any state is threaded; verify with `just verify-threaded-ir`). Generation goes through the `Document`/`form` API; no `format!`. No stdlib class migrates.
2. **BT-6187 (L).** Non-block where a block is expected, 44 methods (40 raw probe rows), and the deferred check for lazy conditionals.
3. **BT-6188 (M).** `badarith` in `Integer`/`Float`, 12 methods, hot-path measurement.
4. **BT-6189 (M).** `badarg`, `function_clause`, `badmap`, 13 methods.
5. **Wording and accepted-by-mistake rows (M each, per class).** String, Binary, Set, DateTime, Duration, Uuid, and the rest.

Affected components: codegen (`routing/`, `patterns/type_tests.rs`, method-head emission), runtime (`beamtalk_error`), stdlib sources (pragma and deletions), `docs/development/stdlib-argument-checks-probe.md` and the probe scripts, and the three docs below. No parser change beyond the `unchecked` pragma; no REPL display change.

**Surface parity (`docs/development/surface-parity.md`).** The error is the existing `#beamtalk_error{}` rendered by `beamtalk_error:format/1`, so CLI, REPL, MCP and LSP show the same text. Phase 1 adds a row stating that a stdlib argument type error is identical on every surface.

## Migration Path

No source migration for users. Behavioural changes, each stated in the migrating PR's description:

* Raw `internal_error`/`runtime_error`/`argument_error` become `TypeError` for wrong-typed stdlib arguments.
* Messages change to the one wording; the 25 helper-name messages are replaced.
* Previously accepted wrong arguments in the non-exempt rows (`List ++ 42`, ...) now raise.

## Related ADRs and Amendments

* **ADR 0025 (Gradual Typing and Protocols, Implemented).** Needs a one-sentence amendment (decision 7). Annotations remain warnings for user code.
* **ADR 0007 (Compilable Stdlib with Primitive Injection).** Cited: stdlib methods are `@primitive` bodies; the new `unchecked(...)` modifier extends the pragma. No amendment; a short addition to the pragma section when phase 1 lands.
* **ADR 0015 (Signal-Time Exception Objects and Error Class Hierarchy).** Cited: `type_error` maps to `TypeError`; fields reused unchanged. No amendment. `details` gains documented keys.
* **ADR 0137 §4 (`no_user_code`).** Cited as the precedent for a pragma modifier. No change.
* **ADR 0089 (Typed Document Leaves).** Cited: the generator must use `Document`/`form` constructors.
* **ADR 0111 (Lowered-IR verifier for state threading).** Cited: the guard clause sits before any threading; the verifier must pass over the stdlib corpus.
* **ADR 0075, 0076 (FFI types, Result at the FFI boundary).** Related: the Erlang boundary there uses declared types for completions only. Not changed.
* **ADR 0148 (Checked narrowing casts, Deferred).** Related: a future user-class check would build on it. Not changed.
* **ADR 0060 (Result type hybrid error handling).** Cited: argument errors are programmer errors and raise; they are not `Result` values.

## References

* Related issues: BT-6193 (this ADR), BT-6065 (probe, step 1: #6429), BT-6187, BT-6188, BT-6189
* Evidence: `docs/development/stdlib-argument-checks-probe.md`, `scripts/probes/stdlib_bad_args/` (including `bench_guard.escript`)
* Code: `crates/beamtalk-codegen/src/core_erlang/routing/`, `crates/beamtalk-codegen/src/core_erlang/patterns/type_tests.rs`, `crates/beamtalk-core/src/semantic_analysis/type_checker/validation/arguments.rs`, `runtime/apps/beamtalk_runtime/src/beamtalk_error.erl`, `stdlib/src/type_error.bt`, `stdlib/src/exception.bt`
* Related ADRs: 0007, 0015, 0025, 0060, 0075, 0076, 0089, 0111, 0137, 0148
* Documentation: `docs/development/surface-parity.md`, `docs/beamtalk-language-features.md`
