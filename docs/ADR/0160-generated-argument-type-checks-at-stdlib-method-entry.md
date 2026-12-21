# ADR 0160: Generated Argument Type Checks at Stdlib Method Entry

## Status
Accepted (2026-12-14). Amended 2026-12-21: the default `Collection class withAll:` is gone ([BT-6635](https://linear.app/beamtalk/issue/BT-6635), see the amendment at the end of "Declarations narrower than the contract").

## Context

### The problem

A typed stdlib parameter is a promise the compiler checks at a typed call site and nothing checks anywhere else. `#(1, 2) at: "x"` is rejected at compile time (a type warning, `Argument 1 of 'at:' on List expects Integer, got String`, plus a separate validator error). The same call through an untyped variable, `perform:`, a block, or Erlang runs the primitive with whatever it was given.

BT-6065 step 1 (#6429, `docs/development/stdlib-argument-checks-probe.md`, re-runnable from `scripts/probes/stdlib_bad_args/`) called every typed stdlib parameter with a clearly wrong value through untyped variables. It probed **340 of the 1081** typed parameters in `stdlib/src`. The rest are skipped (processes, I/O, VM state, no safe fixture).

| Outcome | Count |
|---|---:|
| Correct structured error (`type_error`, `Type error in '<sel>' on <Class>`) | 143 |
| Structured error, inconsistent wording | 82 |
| Raw Erlang error (`function_clause` 30, `badfun` 12, `badarith` 12, `badarg` 8, `case_clause` 2, `badmap` 1) | 65 |
| Silently accepted | 50 |

Three defects are visible in those numbers:

* **Raw Erlang errors reach the user (65).** `#(1, 2) collect: 5` raises `internal_error` ("internal error (function_clause) - this is a bug in Beamtalk"). `5 div: "x"` raises `type_error` with the message "bad arithmetic operation". The user did nothing wrong that the message names.
* **Wording leaks implementation (82 + 25).** 63 of the 82 inconsistent rows are `does_not_understand` on an internal selector the user never wrote (`Integer does not understand 'value'`); 28 of those 63 are the designed `*FromNumber:` hooks of ADR 0116 and are not defects, so 35 are. 25 of the 143 "correct" messages quote an Erlang helper (`from_bytes`, `string_to_binary`, `=<`) instead of the selector the user called. So the correct count is really 118 by the user's measure.
* **Some bad arguments are accepted (50).** Most are by design (below). A few, such as `List ++ 42` and `Boolean xor: 42`, are not.

### What exists today

* **The compile-time message.** `crates/beamtalk-core/src/semantic_analysis/type_checker/validation/arguments.rs` formats `Argument {n} of '{selector}' on {Class} expects {X}, got {Y}`. It is the wording users already see.
* **A shared representation-test table.** `crates/beamtalk-codegen/src/core_erlang/routing/` holds `Guard` (`Bif`, `StringTag`, `BinaryOrStringTag`, `UnalignedBitstring`, `UnreservedTuple`, `Symbol`, `ExactAtom`, `UntaggedMap`) and one `RoutingRow` per built-in class. The rows are generated from `runtime/apps/beamtalk_runtime/test/fixtures/tagged_map_routing_conformance.json` (BT-4292), and `patterns::type_tests::guard_boolean_test` renders each `Guard` as a guard-safe expression. This is the single source of truth for "which test proves a value is a `Foo`". It is used by match patterns and typed direct calls.
* **The error record.** `#beamtalk_error{kind, class, selector, message, hint, details}` (`runtime/apps/beamtalk_runtime/include/beamtalk.hrl`), built with `beamtalk_error:new/4`, `with_message/2`, `with_details/2`, and raised by `beamtalk_error:raise_type_error/3` and `raise_type_error_message/3`. `type_error` is already a member of `ExceptionKind` (`stdlib/src/exception.bt`) and maps to `TypeError` (`stdlib/src/type_error.bt`) through `beamtalk_exception_handler:kind_to_class/1`.
* **An existing constructor.** `beamtalk_error:bad_value/5` already builds "a `type_error` for a rejected argument" with the value in `details`; `raise_arg_type/6` below follows its shape (a `type_error` for a rejected argument) but does not call it: `bad_value/5` puts the text in the hint and the raw value in `details`, and this error wants the sentence in `message`, no hint and no raw value.
* **Hand-written guards.** Some methods already check their arguments and raise `type_error` (the 143 correct rows), in Erlang helpers (`beamtalk_string`, `beamtalk_binary`, `beamtalk_text`, ...) and in a few Beamtalk bodies (`collection.bt` `parallelCollect:maxConcurrency:`).
* **The `@primitive` pragma.** about 380 stdlib methods are `=> @primitive`, some with a modifier (`@primitive no_user_code`, ADR 0137 §4). The pragma already carries per-method flags; decision 9 adds one (`unchecked(...)`) in the same shape.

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

**Phase 1b re-measurement (BT-6207).** `bench_guard.escript` now has opaque variants (the argument is read out of a tuple at a run-time index, the loop functions are exported) and a `generated` mode that times a real generated function, `bt@stdlib@guard_probe:'at:'/2` compiled with and without the prologue, called directly and through `dispatch/3` with an opaque argument. On the 4-core shared sandbox the run-to-run noise is about ±0.5 ns, as large as the effect: the opaque inline guard on `Integer +` measured 0.35 and 0.55 ns over two runs (against about 0.15 ns above); the generated prologue measured between -0.7 and +0.3 ns, that is no measurable difference over a method that costs about 12 ns. The synthetic figure is above the cited one, so it is reported rather than rounded away; the per-PR measurement of decision 10 is what the class PRs are held to.

**Caveat found in review.** The benchmark's loop functions are module-local with constant arguments, so the BEAM type pass can prove the argument's type and delete the inline guard (the `erlc -S` output of `plus_bare` and `plus_guard` is reported identical). The "inline ≈ 0" figures are therefore a lower bound that may measure nothing, and the helper figures measure a non-inlined call. Phase 1 re-measures with exported functions and an opaque argument, ideally on a generated `bt@stdlib@*` function reached through `dispatch/3`, before any per-PR threshold in decision 10 is applied. The owner's decision 2 (inline, no helper) stands on the structural argument that a guard is a single type test on a path that already tests the receiver; the numbers above are not its only support.

## Decision

Decisions 1–4 were made by the owner before this ADR and are recorded, not reopened. Decisions 5–10 are settled here.

### 1. Generate the checks from declared parameter types (owner)

The compiler generates a guard for each typed parameter of a stdlib method, but only for a type an Erlang guard BIF (or a `Guard` in the existing routing table) can test. Union types, protocol types, generics (`E`, `T`, `K`, `V`), `Object`, `Dynamic` and unannotated parameters get **no generated guard**. Where such a method needs a check it keeps its hand-written one, or has none, as today.

### 2. The check is an inline guard at method entry (owner)

The check is a type test on the parameters, at the top of the callee's generated function, before the existing body; a failing test raises. It is therefore in the callee and covers callers that reach the callee: dynamic sends through `dispatch/3`, `perform:`, and Erlang callers of `bt@stdlib@*`. No out-of-line helper is used for the *test*. The cold raise path may call `raise_arg_type/6`.

Core Erlang funs have no head guards, so the generated shape is a `case` on the parameters inside the function body, ahead of the method frame and NLR wrapper (illustrative, `at: index :: Integer -> E`):

```erlang
'at:'/2 = fun (Self, Index) ->
    case call 'erlang':'is_integer'(Index) of
        'true' -> <existing body>
        'false' -> call 'beamtalk_error':'raise_arg_type'(ClassOfSelf, 'at:', 1, 'index', 'Integer', Index)
    end
```

It is emitted from the method-head emitter with `form::case_of` and the typed leaves (ADR 0089), not through `ThreadedIr`. `just verify-threaded-ir` therefore does not cover it; phase 1 adds a codegen test that every generated prologue is a single `case` over guard-safe tests, and that the body is unchanged when the test passes (compare `.core` with and without the option: `just core-diff`).

#### 2a. Coverage: which rows the callee guard can reach

The independent review found that most block rows, and several operator and intrinsic rows, never reach a callee function. Their call sites are lowered inline:

* **List operations with a non-literal callable.** `l collect: b` compiles to `is_list(L) -> lists:map(B, L)`; `bt@stdlib@list:'collect:'/2` is never called. `control_flow/list_ops/mod.rs` (`non_literal_callable_doc` at `mod.rs:333-431`; the receiver test in each footer at `mod.rs:470-486`) is the one lowering for every callable argument of `do:`, `select:`, `reject:`, `collect:`, `inject:into:`, `detect:`, `detect:ifNone:` (and its `ifNone:` handler), `count:`, `anySatisfy:`, `allSatisfy:`, `flatMap:`, `takeWhile:`, `dropWhile:`, `partition:`, `groupBy:`, `sort:` (the `Construct` table, `construct_descriptors.rs`). The probe's collection fixture is `#(1, 2, 3)`, a list, so about 28 of the 40 block rows are of this kind.
* **`ifNil:`/`ifNotNil:` family.** Compiled to a bare `apply`.
* **Arithmetic and comparison operators** (`+ - * / < > <= >=`): `operators.rs::generate_binary_op` emits an `is_number` test, the bare BIF, and a try/catch into `send_number_coercion` (ADR 0116). `Integer +` is therefore not a callee-guard path.
* **Other structural operators** (`%`, `**`, `++`, `=:=`, `/=`, `=/=`, `==`): `state_threading_selectors.rs::structural_binary`, then `generate_power_op` / `generate_concat_op`.
* **`@intrinsic` methods** (`perform:`, `perform:withArguments:`, `whileTrue:`/`whileFalse:`, `valueWithArguments:`, `respondsTo:`, `hasField:`, `fieldAt:`, `error:`): `intrinsic_bodies.rs` says they are intercepted at the call site and their compiled body is reached only via `perform:`.

Keyword `@primitive` methods are reached: `bt@stdlib@integer:dispatch/3` ends in `call_ext_only bt@stdlib@integer:'div:'/2`.

So the callee guard alone fixes keyword primitives and Beamtalk-bodied methods reached through `dispatch/3`, `perform:` or an Erlang caller. It is **not** "the largest user-visible win" for blocks: the common call (`list collect: aNonBlock` with a known list receiver) is lowered inline and unaffected.

**Decided (owner, 2026-12-14): call sites emit the same check, from the same table.** Every call-site lowering that bypasses the callee emits the type test itself, so decision 2 is extended from "a guard on the callee" to "the check at whichever point the call reaches the method": the callee prologue for dispatch, `perform:` and Erlang callers, and the call-site emitters for lowered sends. Review of the code shows the emitters cannot all be one function, and three rules follow.

**Rule 1: the check goes where the receiver class is proven, not where the callable is normalised.** `non_literal_callable_doc` (`mod.rs:333-431`) is the wrong place. It normalises the callable *before* the receiver is tested, and its last arm passes a non-fun through on purpose, which is why `aDictionary collect: thunk` reaches `Dictionary`'s own method today. A raise there would hit `Dictionary`, `Set`, `Interval` and user-class receivers, breaking decision 8 and the allowlist. Each list-op footer instead emits the check **in the `is_list`-true arm** (`mod.rs:470-486`), where the receiver is a `List` and `List` is on the allowlist; the `is_list`-false arm still sends dynamically and reaches the receiver's own callee guard. For the shapes that convert any receiver with `to_list` (`inject:into:`, `transform_ops.rs:274-290`) the class is not known statically; they are the Rule 1 exception below (BT-6187): the check keys on the declaring class `Collection`. The same arm rule applies to the `ifNil:`/`ifNotNil:` family (receiver proven `nil` or non-`nil` by its own test) and to `whileTrue:`/`whileFalse:`.

**Rule 2: the call site needs the parameter data, so phase 1 adds it to the class metadata.** `raise_arg_type/6` takes `ParamName`; Rule A (`_` prefix), `unchecked` and the `Number` exemption are per-parameter facts. `MethodInfo` carries only `param_types` (`class_hierarchy/class_info.rs:23-47`). Phase 1 adds `param_names` and the `unchecked` set to `MethodInfo` (the single source both emitters read), so the callee prologue and every call-site emitter see the same facts and cannot disagree. This resolves a concrete clash: the `detect:ifNone:` handler (`search_ops.rs:227`) is `unchecked` (decision 9), so its call-site emitter emits no check, and `#(1, 2) detect: [...] ifNone: 42` keeps answering `1` or `42`.

**Rule 3: wording and shape are identical on both paths.** Both call `raise_arg_type/6` with the same arguments and table entry, so a message cannot differ by path. A conformance test generates each guarded parameter's error through both paths and compares the `#beamtalk_error{}`.

The call-site emitters are:

* the list-op footers (`do:`, `select:`, `reject:`, `collect:`, `detect:`, `detect:ifNone:`, `count:`, `anySatisfy:`, `allSatisfy:`, `flatMap:`, `takeWhile:`, `dropWhile:`, `partition:`, `groupBy:`, `sort:`), each in its `is_list`-true arm, never in `non_literal_callable_doc`. `inject:into:` is the Rule 1 exception below (BT-6187): it converts any receiver with `to_list`, so its check keys on `Collection`;
* the `ifNil:`/`ifNotNil:` family;
* `ensure:` and `on:do:` (`Construct::Ensure`/`OnDo`, `construct_descriptors.rs:297,308`), which lower to a bare `apply` (`exception_handling.rs:22-47`); both are typed `Block` (`block.bt:104,112`) and today `[1] ensure: 42` shows `{badfun,42}`. The probe skipped them (`probe.py:59-61`), so phase 1 adds fixtures;
* the operators `%`, `**`, `++` (`generate_power_op`, `generate_concat_op`, the structural-operator path). `generate_binary_op`'s arithmetic arm needs none: every operator there already has the ADR 0116 reflected-hook path, and its `Number` parameters are exempt;
* the intrinsics `perform:`, `perform:withArguments:`, `valueWithArguments:`, `whileTrue:`/`whileFalse:`, and the typed intrinsics `fieldAt:`, `clearField:`, `error:` (`object.bt:290-462`), whose callee body is reached only through `perform:`. `respondsTo:` and `hasField:` answer `false` for any argument by design and are `unchecked` (decision 9).

Phase 1 adds the reachability column to the probe report (*callee-reachable*, *call-site-lowered*) so every row is attributed to the emitter that fixes it.

**Rule 1 exception: `inject:into:` (BT-6187).** The inlined fold converts any receiver with `to_list` (a `List`, `Array`, `Set`, `Stream`, a user collection), proves no class, and never reaches the callee. The call-site check therefore keys on the declaring class (`Collection`) and names `class_of(receiver)`. A non-literal block that is not a function raises `type_error` for every receiver the fold accepts, where it used to fail with `badfun` or, on an empty receiver, be accepted. This is the one call-site check not keyed on a proven class; it is deliberate, because the alternative (no check) leaves `List inject:into:` raw.

**Branch not taken (BT-6187).** A `Block` parameter is checked at entry whether or not the method would evaluate it. `Dictionary at:ifAbsent:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:` and `Tuple unwrapOrElse:` now reject a non-block in the branch that is not taken. `detect:ifNone:` is `@unchecked` for the opposite reason: ADR 0160 Rule 2 names it as the case that keeps answering.

**Settled (BT-6211).** Those four stay checked at entry. Decision 9 lists the conditionally evaluated parameters that are exempt: eight, and they are `and:`, `or:`, the four `Result` blocks and `detect:ifNone:` ×2. `Dictionary at:ifAbsent:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:` and `Tuple unwrapOrElse:` are not among them, Rule 2 names only `detect:ifNone:` as the case that keeps answering, and the paragraph above records that they now reject. A `Block` parameter that is not one of the eight is checked whether or not the branch evaluates it. (`Result map:`, `andThen:` and `ifOk:ifError:`'s `okBlock` are conditionally evaluated in the same way and are not among the eight either, so they are checked at entry too.)

### 3. Type table: declared type → guard

The table reuses the existing `Guard` for each class in `routing/table.rs`, so the generated guard, the match-pattern guard and the direct-call guard cannot disagree on what `Integer` means. It is **not entirely free**: `guard_boolean_test` returns `None` for `BinaryOrStringTag`, `UnalignedBitstring` and `UntaggedMap`, so `Binary`, `Bitstring` and `Dictionary` need new guard-expression renderers beside the existing ones (all three are guard-safe BIF compositions). `Number` is not a routing row (the fixture records how dynamic dispatch reaches instances); the argument-check accessor lives beside `RoutingRow` and defines `Number` once, with a test that it equals the union of the `Integer` and `Float` rows. A conformance test asserts every guarded row yields an argument check or is listed as having none.

| Declared type | Generated guard | Notes |
|---|---|---|
| `Integer` | `is_integer(X)` | |
| `Float` | `is_float(X)` | |
| `Number` | `is_number(X)` (that is, `is_integer(X) orelse is_float(X)`; one spelling in the generator, tested equal to the union of the `Integer` and `Float` rows) | defined beside `RoutingRow`; **subject to the ADR 0116 exemption below** |
| `Boolean` | `is_boolean(X)` | |
| `String` | `StringTag` guard | exactly `{beamtalk_string, Bytes}` |
| `Binary` | `BinaryOrStringTag` guard | |
| `Bitstring` | `UnalignedBitstring` guard | |
| `Symbol` | `Symbol` guard | atom other than `true`/`false`/`nil` |
| `List`, `List(E)` | `is_list(X)` | element type not checked |
| `Tuple` | `UnreservedTuple` guard | |
| `Dictionary`, `Dictionary(K, V)` | `UntaggedMap` guard | key/value types not checked |
| `Block`, `Block(...)` | `is_function(X)` | **decided (owner, 2026-12-14): real blocks only**; arity not checked; a non-block object that answers `value` is rejected (see Consequences) |
| `Pid`, `Port`, `Reference` | `is_pid`, `is_port`, `is_reference` | |
| `Nil` / `UndefinedObject` | exact atom `nil` | |

**Number is not guarded where reflected hooks apply.** `Integer + other :: Number` is the entry of ADR 0116: `5 + aMoney` reaches `Money>>plusFromNumber:` through `send_number_coercion`, and `Number max:`/`min:`/`between:and:` use the same hooks (`stdlib/test/arithmetic_operator_overload_test.bt`). An `is_number` entry guard would break user numeric types wherever the guard is reached (`perform:`, keyword methods such as `max:`). A `Number` parameter whose semantics include the reflected hooks is exempt (decision 9); a `Number` parameter that is only ever used as a primitive number (`roundTo:`, `truncateTo:`) is guarded. About 28 of the 63 `does_not_understand` rows are `*FromNumber:` DNUs, which are this designed behaviour, not defects; phase 1 recounts them out of the defect numbers.

**Declared types must be true before they are enforced.** The probe sends one clearly wrong value, so it cannot find a declaration that is narrower than what the method accepts. Review found today-accepted valid uses that the table's guards would start rejecting: `"abc" includesSubstring: aBinary`, `indexOf:`, `split:` and `Json parse: aBinary` (declared `String`); `Bag withAll: (1 to: 3)` and `Bag withAll: anArray`, `Binary withAll: "ab"` (declared `List`); `merge: aSet` (declared `Dictionary`); program arguments arrive as `Binary` where `List(String)` is declared. Each class PR therefore first widens or fixes the declaration, then guards it; decision 6 adds the probe pass that finds them.

**Block arity is not tested.** `is_function(X, N)` would turn today's `arity_mismatch` (a correct structured error) into a `type_error`, and several methods accept blocks of more than one arity (`ifNotNil:`). Block arity keeps its existing error. A non-function is the only case the guard covers, and it is the block group of BT-6187 (44 methods in its scope; 40 raw-error probe rows, see below).

**No generated guard:**

| Type | Why |
|---|---|
| Type aliases that expand to a union (`TimeUnit`, `Timeout`, `RestartStrategy`, ADR 0108) | a union of symbol literals or classes; no guard in v1 |
| Union (`A \| B`), intersection, `\` difference | a union of guard-safe members is guard-safe, but unions are where hand-written checks live today (`Integer \| Nil`, ...). Left to hand-written checks. A later ADR may generate them. |
| Protocol types (`Printable`, `Comparable`) | conformance needs a `respondsTo:` lookup, not a guard BIF |
| `Character` | a `Character` is an integer at run time (`RoutingRow` has `guard: None`, `dynamic_only`), so `is_integer` would accept any integer |
| Generic type variables, `Object`, `Dynamic`, `Self` | accept anything by definition |
| Actor, `Class`, `Metaclass`, supervisor, other tagged-map and tagged-tuple classes | the test is a class-table lookup or a nested `case`, not a guard; kept out of v1 |
| Value classes the compiler cannot prove sealed | a subclass instance must match, which needs a kind-of lookup |
| `Array`, `Set`, `Bag`, `Interval`, `Result`, `DateTime`, ... | sealed tagged maps. A guard-safe class-tag test exists (`is_map_key/2` with `map_get/2` are guard BIFs), but each class needs its own renderer and a sealed-ness proof; out of v1. Hand-written checks stay. |

The `Block` and `Integer`/`Number`/`String`/`List`/`Dictionary`/`Symbol` rows cover essentially the whole raw-error list: the 65 raw errors split 40 + 12 + 13. The 40 are block parameters (BT-6187): 26 `function_clause` (the 30 less 4 `String padLeft:`/`padRight:` rows), 12 `badfun` and 2 `case_clause`. The 12 are `badarith` on `Integer`/`Number` (BT-6188). The 13 are 8 `badarg`, 4 `String` pad `function_clause` and 1 `badmap` (BT-6189). BT-6187 is scoped at 44 methods (the owner's figure). The probe shows 40 raw rows for block parameters, and this ADR does not reconcile the difference; the BT-6187 PR should state which four methods it adds. The per-PR ratchet uses probe rows, not method counts.

### 4. One run-time wording, raised as `type_error` (owner)

The run-time message is the compile-time **argument** message:

```
Argument 1 of 'at:' on List expects Integer, got String
```

It names the selector **the user called**, never an Erlang helper. It is one function in the runtime, `beamtalk_error:raise_arg_type(Class, Selector, N, ParamName, Expected, Value)`, built on `new/3` (kind `type_error`, class, selector), `with_message_fmt/3` (the sentence goes in `message`; `new_fmt/5` is not used because it builds a hint) and `with_details/2`. It does not reuse `bad_value/5`: that constructor puts the text in the hint and the raw `value` in `details`, and this error keeps the raw value out of `details`. The compile-time formatter (`arguments.rs`) and the runtime function share a **conformance fixture** (class, selector, N, expected, actual → message) read by both a Rust test and an EUnit test. That is the Rust/Erlang boundary rule in AGENTS.md; a "keep in sync" comment is not enough.

**What "same wording" means exactly.** Review built the compile-time messages and found they are not one string today: the checker names the *receiver's static class* and renders substituted generics (`Argument 2 of 'do:separatedBy:' on List expects Block(Object)` for a method declared on `Collection`; `Argument 1 of 'collect:' on List expects Block(Integer, Dynamic)`), and other validators word the same mistake differently (`at: expects an integer argument, got a string` in `method_validators.rs`; "`+` on Integer expects a numeric argument" for operators). The run-time rule is: `Class` is the **receiver's class** (`class_of(Self)`, cheap on the cold path; the generated prologue passes it, since the declaring class differs from it for an inherited method). For a class-side method it reads "on List class", matching the existing wording ("Tuple class" in the probe report), and this is wanted, `Expected` is the declared type's **head only**, without generic arguments, and `got Y` is the class name of the value (`beamtalk_primitive:class_of/1`), never `~p` of the term. The fixture covers that form. Making the other compile-time wordings agree with it is a separate cleanup, tracked but not required by this ADR.

### 5. The `type_error` shape

The error is the existing `#beamtalk_error{}`; no new record, class or kind.

| Field | Value |
|---|---|
| `kind` | `type_error` (existing; `TypeError`, a subclass of `Error`) |
| `class` | the receiver's class atom (`'List'`; `'List class'` on the class side), as in decision 4 |
| `selector` | the selector the user called (`'at:'`) |
| `message` | `Argument 1 of 'at:' on List expects Integer, got String` |
| `hint` | none (a fixed template would only repeat the message) |
| `details` | `#{argument => 1, parameter => index, expected => 'Integer', actual => 'String'}`: class names only; the raw argument value is **not** stored |

`details` is new content in an existing field. The generated prologue knows the parameter name at compile time and passes it as `ParamName`. `details` is visible to Beamtalk code that handles the exception and to Erlang callers; it is **not** on the REPL/MCP/LSP wire, which carries the formatted text and `error_kind` only (`beamtalk_repl_json.erl`), so this ADR changes nothing on the wire.

How it shows, with no per-surface code, because every surface already renders `#beamtalk_error{}` through `beamtalk_error:format/1` (surface parity: the error rides the existing `error` response shape):

```
> #(1, 2, 3) perform: #at: withArguments: #("x")
Error: Argument 1 of 'at:' on List expects Integer, got String

> [#(1, 2, 3) perform: #at: withArguments: #("x")] on: TypeError do: [:e | e selector]
#at:
```

* **REPL:** the `Error: <message>` line every `type_error` already gets, with no hint line. The text above is the **intended** output, not captured: today's REPL prints `Error: Type error in 'at:' on List` and a `Hint:` line. This is the intended change to a *message*, not to the REPL display format, and it is covered by the e2e cases that assert type-error text, which each class PR updates. Per AGENTS.md the owner confirms the REPL-visible change.
* **`beamtalk test`:** a failing assertion shows the same text; an `on: TypeError do:` test can assert `e message` and `e selector`.
* **MCP and LSP clients:** the existing `error` response carries the formatted message and `error_kind` (`type_error`). `details` does not travel on that wire.

Replaced by this wording: `internal_error` "this is a bug in Beamtalk" for `function_clause`/`case_clause` (a bug report for a user mistake), `argument_error` "invalid argument", and `type_error` "bad arithmetic operation" (kind is right, message names Erlang). Callers who matched `on: ArgumentError` on `perform:` with a non-Symbol now get a `TypeError`; that is a documented change in the PR for that class.

### 6. Hand-written guards: coexistence and deletion

* **A generated guard runs first.** For a callee-reachable parameter the generated entry check precedes any hand-written check, which becomes unreachable for the type test.
* **Re-word, do not blindly delete.** Many "hand-written checks" are shared Erlang helpers, not per-method code: `beamtalk_primitive:string_to_binary/1` has 4 Erlang call sites outside its own module and is also the type check of the inline `++` lowering (`operators.rs::string_concat_doc`). Deleting it would turn call-site errors into raw crashes. The class PR instead (a) removes a check only where every caller of it is now guarded, and (b) otherwise changes the helper to take the user's selector so its message is the one wording. The 25 helper-name messages are fixed this way.
* **No per-parameter lint.** A lint cannot statically map an Erlang `raise_type_error` inside a shared helper to a (class, selector, parameter). Coexistence is policed by the conformance test below, not by a script.
* **Reference wording is pinned.** `report.py` today defines "correct" as the most common wording (`Type error in '<sel>' on <Class>`, detail in the hint); a migrated row would read "inconsistent" until the new wording dominates. Phase 1 pins the reference wording in `report.py` as the decision 4 form, so every row is judged against it from the start.
* **All 143 "correct" rows change message**, not just the 25 that quote helpers: they use the old `Type error in ...` wording. Their class PRs re-word them (the other 118 beside the 25 in decision 10 step 4). The hand-written `type_error` raise sites are the scope: 336 raise lines in 64 runtime modules (349 in 65 counting `beamtalk_error.erl`), as counted by the second review.
* **Nothing that passed may fail, and nothing valid may start failing.** Two ratchets, both generated tests that run in CI (the probe itself is not run in CI today: its README says so, and it needs an installed build): (1) *wrong-value rows* never move away from "correct"; (2) a **valid-value pass** (new in phase 1: a `Binary` for `String`, an `Array`/`Interval`/`Set` for `List`, a user object implementing `value` for `Block` (an **expected-to-change** case: with the owner's `Block` decision it must now raise `type_error`, and the test pins that), a user numeric type implementing the ADR 0116 hooks for `Number`, a tagged map for `Dictionary`) must keep returning what it returns today. Phase 1 turns both into a BUnit/EUnit-driven test over a generated case list from the probe's signature data, so the ratchet is enforced, not described.
* **Hand-written checks outside the table stay.** Union, protocol, value-range (`index >= 1`, "maxConcurrency must be a positive Integer") and `Character` checks are not type-shaped and remain. The generated guard covers the type; the body keeps the range check.

### 7. Relation to ADR 0025 ("types choose code, never results")

This is **not** a straight application of the amendment, and the ADR should not claim it is. The amendment's "the guard is the contract" means a guard *miss falls back to a byte-identical dynamic send*: results never change, and a lying annotation "gets the dynamic answer, including `doesNotUnderstand:`". A generated entry guard that **raises** on a miss changes the result for that argument. It changes nothing for an argument of the declared type, and for the rest it replaces a raw error, an unrelated structured error, or a silently wrong answer. It also cuts against ADR 0025 principle 4 (structural, not nominal) wherever a declared nominal type is narrower than the structural protocol the method really uses (`Block` vs anything that understands `value`, decided for `Block` below; `Number` vs the ADR 0116 hooks, exempt).

So ADR 0025 needs a real amendment, not one sentence: (1) carve **stdlib entry checks** out of amendment §1 ("declared parameter types of stdlib methods are enforced at method entry, ADR 0160; a miss raises `type_error`"); (2) state that user-class annotations remain warnings (decision 8); (3) record that a declared stdlib type enforced this way must be **no narrower** than the structural contract the method honours, which is what the valid-value ratchet checks, with **`Block` as the one named exception** (the owner chose real blocks only, so the structural contract is deliberately narrowed there). The amendment lands with phase 1. ADR 0116 and ADR 0133 (which supersedes ADR 0132) are added to Related ADRs.

### 8. Stdlib only; user classes do not get the checks

The generator runs for stdlib compilation only. User-defined classes are compiled as today, and their annotations stay warnings.

Reasons:

* ADR 0025's core principle is that annotations are warnings: a user can write a wrong annotation, a protocol type the compiler cannot test, or a deliberately over-narrow one while migrating code. Enforcing them at run time changes every typed program, with no opt-in.
* The stdlib's declared types are maintained by the same team as its primitives. They are **not** verified by the probe (it sends one wrong value and cannot find a declaration that is too narrow, see decision 3), so the valid-value ratchet in decision 6 is what earns them enforcement. User annotations have no such process.
* Cost: a guard on every typed user method adds cost to code we cannot measure, whereas the stdlib set is measured per PR.
* The callee-prologue generator runs only in `stdlib_mode` (`options.rs` `with_stdlib_mode`), so a user-defined method's parameters are never guarded. `stdlib_mode` is all-or-nothing, so it cannot by itself migrate class by class.

**The class switch (decision for this ADR): a compiler allowlist.** A data file of class names (`crates/beamtalk-codegen/src/core_erlang/argument_guard_classes.txt`) lists the classes whose parameters get a generated guard; a class PR adds its class(es) there. Chosen over a class pragma because it needs no parser or grammar change, it is read in one place, and it is compiled in. The cost: class PRs are **not purely stdlib**: each also touches that file. An entry may carry the scope `block-only` (`List block-only`, BT-6187): only the parameters declared `Block` get a check, in the callee prologue and the call-site emitters alike (both ask `class_guards_param_type`). It let a class migrate its `Block` parameters before the rest, without `@unchecked` markers that would read as permanent exemptions. BT-6211 dropped it from all nine classes that used it, so no class is on it now; the scope stays for the next class that needs it. The allowlist is **permanent**, not a migration scaffold: decision 8a keeps classes the probe does not cover off it indefinitely, so it does not go away when the last probed class migrates.

**Where each check runs.** The callee prologue is generated while compiling stdlib sources (`stdlib_mode`). The **call-site emitters (2a) run in every compilation, user code included**, because the code that calls `list collect: 5` is user code, compiled with `stdlib_mode` false (`options.rs:112`). They read the same compiled-in allowlist and key on the class their branch has *proven* (an `is_list`-true arm proves `List`), never on a guess about the receiver. "User classes do not get the checks" means a user-defined method's own parameters are not guarded; calls from user code *to* allowlisted stdlib classes are checked at the call site.

**8a. Only probed classes are guarded.** The probe skips 741 of its 1081 typed-parameter rows (1072 distinct typed parameters) (`File`, `Ets`, `Logger`, `Supervisor`, and others), heavy on `String` and `Symbol`, and has no valid-value cases for them; program arguments arrive as `Binary` where `String` is declared, so `File`-style `String` parameters fed from CLI arguments would start failing. A class enters the allowlist only when the probe (and its valid-value pass) covers its parameters. Skipped classes stay unguarded until their fixtures exist. Interaction with live patches and extensions: extensions to stdlib methods (ADR 0066): an extension method compiles in user mode and is unguarded; a patch that replaces a stdlib method body is recompiled in stdlib mode only if it is a stdlib source, otherwise unguarded. This is stated, not hidden. Enabling it for a `typed` user class later is a small change and a separate ADR; this ADR does not close that door.

### 9. Exemptions

The probe's 50 "silently accepted" rows fall into groups. Review found most need no opt-out mechanism once two rules are applied.

**Rule A: no guard for an unused (`_`-prefixed) parameter.** The stdlib already splits lazy conditionals by class: `True>>ifTrue: trueBlock` evaluates, `False>>ifTrue: _trueBlock` does not, and the untaken parameters are already `_`-prefixed (`_trueBlock`, `_nilBlock`, `_notNilBlock`). `Boolean`'s own versions are `subclassResponsibility`, so the probe's "Boolean" rows actually run True/False code. A guard on the evaluating class's non-`_` parameter gives the same message with no use-site mechanism, and `false ifTrue: 42` stays accepted because that parameter is unused. This replaces the deferred use-site check of the first draft.

**Rule B: equality is call-site lowered and unchecked.** `=:=`, `=/=`, `/=` are lowered at the call site (2a), keep their declared `Number`/`Symbol`/`Character` types for static checking, and are not guarded by this ADR. `respondsTo:`, `hasField:` are intrinsics that answer `false` for any argument and are marked `unchecked` below; `Behaviour` has no guard. Re-declaring parameters as `:: Object` is **not** the mechanism: it would drop the compile-time check and block inference for `and:`, `or:`, `detect:ifNone:` and the `Result` blocks.

| Group | Rows | Handled by |
|---|---|---|
| Equality (`=:=`, `=/=`, `/=` on `Integer`, `Float`, `Character`, `Symbol`) | 12 | Rule B (call-site lowered) |
| Lazy conditionals (`ifTrue:`, `ifFalse:`, `ifNil:`, `ifNotNil:`, their pairs, `and:`, `or:`, the four `Result` blocks, `detect:ifNone:` ×2) | 26 in total, of which 8 (`and:`, `or:`, `Result` ×4, `detect:ifNone:` ×2) are conditionally evaluated and are the remaining exemptions | Rule A for the untaken `_` parameters; the 8 via the mechanism below |
| Reflection predicates (`respondsTo:`, `hasField:`, `isKindOf:`) | 3 | `respondsTo:`, `hasField:` `unchecked` (they answer `false` for any argument, on both paths: `42 respondsTo: 42` answers `false` today); `isKindOf:` takes `Behaviour`, which has no guard |
| Character ordering | 4 | no `Character` guard (decision 3) |
| Not by design (`List ++ 42`, `List class new:`/`withAll:`, `Collection class withAll:`, `Boolean xor:`) | 5 | in scope for the generator (`++` via 2a) |

**The one opt-out mechanism: a per-parameter `unchecked` marker that keeps the declared type.** For the 8 remaining parameters and any equality parameter that a call-site emitter would otherwise guard, the method names the parameter in the pragma it already has or in a method-level form, and the declared type stays for the compile-time checker and block inference:

```beamtalk
=:= other :: Number -> Boolean @unchecked(other) => @primitive

and: aBlock :: Block(Boolean) -> Boolean @unchecked(aBlock) =>
  self ifTrue: aBlock ifFalse: [false]
```

**One spelling serves both body kinds (settled in phase 1a, BT-6206):** the method-level `@unchecked(param)`, written after the return type and before `=>`. It is a property of the method head, so the `@primitive unchecked(param)` modifier is not needed and does not exist. Each marker names one parameter; several are written as repeated markers (`@unchecked(i) @unchecked(v)`), because Beamtalk has no list comma. The grammar is in `docs/beamtalk-language-features.md` (Pragma Annotations). The compiler rejects a name that is not a parameter and emits no check for it. A `///` line saying why is required, enforced by `just lint-unchecked-params` (this is the only lint this ADR adds; there is no lint mapping Erlang helper raises to parameters, decision 6). The exact grammar is verified in the phase 1 PR against `docs/beamtalk-language-features.md` and the parser; the semantics are what is decided here. **Forwarding methods name the user's selector.** `and: aBlock => self ifTrue: aBlock ifFalse: [false]` (`boolean.bt:94`) with an `unchecked` `aBlock` would, for `true and: 42`, reach the inner `ifTrue:ifFalse:` guard and raise "Argument 1 of 'ifTrue:ifFalse:' on True", a selector the user never wrote. The rule: an error raised for an argument the user passed must name the selector the user called. For the eight `unchecked` forwarding methods the class PR rewrites the body so the unchecked parameter does not flow into a guarded parameter of another method, and the conformance test calls each with a wrong value and asserts the message names the user's selector. Stdlib-internal sends whose arguments were already checked at entry compile with the check suppressed, which also removes the repeated check on forwarding hops.

**How the eight are rewritten (BT-6211).** Each tests its unchecked argument on the path that evaluates it, with a typed `match:` arm (an inline guard from the same table, so the happy path costs nothing), and the other arm calls one `internal` method on `Object`, `rejectArgument:selector:position:parameter:expected:`, which never answers: it raises `raise_arg_type/6` for the selector, position and parameter it is given. `and:` is `self ifTrue: [aBlock match: [block :: Block -> block value; other :: Object -> (self rejectArgument: aBlock selector: #and: position: 1 parameter: #aBlock expected: #Block)]] ifFalse: [false]`: `false and: 42` stays accepted and `true and: 42` names `and:`, never `ifTrue:ifFalse:`. (The second arm is `other :: Object`, not `_`: a catch-all after a type arm leaves a never-matching `NoMatch` clause that `sys_core_fold` reports as `shadow`.) `Collection>>detect:ifNone:` and the four `Result` blocks do the same. `List>>detect:ifNone:` is the exception, by Rule 2: its non-literal `ifNone:` argument is answered as the value both on the lowered path and in the primitive, and no check names `detect:ifNone:`.

**Declarations narrower than the contract (BT-6211).** The valid-value ratchet found parameters that a guard would break: `List class withAll:`/`new:`, `Collection class withAll:` and `Bag class withAll:` accept an `Array`, `Interval` or `Set` (and answer it as is), and `Dictionary merge:` accepts a tagged map. Per decision 3 they keep the declared type for the compile-time checker (`List(E)`, `Dictionary(K, V)`) and are `@unchecked` with a reason, and the check is made by hand, in the one wording: `Collection` for the factories (so `List withAll: 42` raises, which it did not; `List withAll:`/`new:` in `beamtalk_collection`, `Collection`/`Bag withAll:` through `rejectArgument:`), any map for `merge:` (`beamtalk_map:merge/2`, so `Dictionary merge: 42` raises `type_error` instead of `badmap`). `List class new:` stays a plain FFI forward so it keeps running in the caller (BT-4640). `Set union:`, `intersection:`, `difference:` and `isSubsetOf:` take a `Set`, which has no generated guard (tagged map, decision 3), and raise the one wording by hand.

*Amendment (2026-12-21, [BT-6635](https://linear.app/beamtalk/issue/BT-6635)).* `Collection class withAll:` no longer has a default that answers its argument as is: it is `self subclassResponsibility`, and its `@unchecked(list)` and hand-written argument check are gone. `collect:`, `select:` and `reject:` are declared `-> Self`, and that default made a subclass without a builder answer a `List`, `Array`, `Interval` or `Set` while the type said `Self`. `class withAll:` is now a required method of every concrete `Collection` (the compiler warns about a concrete class that inherits a `self subclassResponsibility` method without defining it); a class that only needs iteration uses `Enumerable`. `Dictionary class withAll:` takes a `Dictionary` or key-value pairs, and `Interval class withAll:` raises: both override every inherited method that builds through `species withAll:`. The `List class withAll:` and `Bag class withAll:` rows above are unchanged.

The probe report gains an "exempt" column derived from the `unchecked` set, so an exempt row cannot hide.

### 10. Migration order and per-PR measurement

Migrate **class by class**, in order of raw-error count (largest first), with the probe as the conformance test:

1. **Non-block where a block is expected: 44 methods, 40 raw probe rows (BT-6187).** `List`, `Collection`, `Dictionary`, `Interval`, `Array`, `Tuple`, `Block whileTrue:`/`whileFalse:`, `Object`/`UndefinedObject` conditional blocks. Not gated: the `Block` question is decided (`is_function`). Most of these rows are call-site lowered (list ops, `ifNil:` family, `whileTrue:`), so the win depends on the call-site emitters (2a), not the callee prologue alone. `function_clause` stops reading as a Beamtalk bug.
2. **`badarith` in `Integer` and `Float` arithmetic: 12 (BT-6188).** `div:`, `bitAnd:`/`bitOr:`/`bitXor:`/`bitShift:`, `gcd:`/`lcm:`, `roundTo:`/`truncateTo:` are callee-reachable; `%` is call-site lowered (2a) and needs the operator emitter to use the same table. `Number` parameters with ADR 0116 hooks stay unguarded. Hottest paths: this PR carries the strictest measurement.
3. **`badarg`, `function_clause` and `badmap`: 13 (BT-6189).** `atan2:`, `asIntegerRadix:`, `String padLeft:`/`padRight:`, `Tuple` constructors, `Dictionary merge:` are callee-reachable; `**`, `perform:`, `perform:withArguments:` and `valueWithArguments:` are call-site lowered or intrinsic (2a) and need the lowering to emit the check.
4. **Wording-only and accepted-by-mistake rows** (82 inconsistent, 25 helper-name, the non-exempt accepted rows), class by class: `String`, `Binary`, `Set`, `DateTime`, `Duration`, `Uuid`, ...

Each PR:

* migrates one class (or one issue's methods) and moves that class's probe rows to "correct" with the single wording;
* deletes the hand-written checks the generator now covers (decision 6);
* regenerates `docs/development/stdlib-argument-checks-probe.md` and shows the before and after counts for its class, with **no row moving away from "correct"**;
* **measures its hot paths** and records the numbers in the PR description: **`just arg-check-bench`** (BT-6277) is the one command every argument-check PR runs. It times the 22 rows of `docs/development/arg-check-benchmark.md` (the `List`, `Array`, `Interval`, `Set`, `Dictionary`, `Boolean` and `Result` methods the class PRs touch) with opaque arguments and variable blocks, and prints the markdown table for the PR body; `--save` on main's codegen and `--baseline` on the branch add the before/after/delta columns, and a row more than 2 % slower is a finding. Beyond it, `just bench-dispatch time` for the dispatch-bound methods it touches (keyword primitives through `dispatch/3`; `Integer +` is call-site lowered and is **not** a guard benchmark), `benchmarks/vs-elixir` rows for `List`/`Dictionary` methods (`just bench-vs-elixir bench 7 <rows>`), and `scripts/probes/stdlib_bad_args/bench_guard.escript` for a new guard shape. The rule: a guard whose measured cost, taken with an opaque argument (see the caveat under Cost measurement), is more than about 1 ns on a method that costs under 50 ns, or more than 2 % on a `vs-elixir` row, is a finding; the PR either removes the guard for that parameter (listing it as an exemption with the measurement) or explains the cost. This matches the measured expectation (about 0.15 ns inline) with a margin for noise.

**Costs stated, not hidden.** About 563 guardable parameters plus 165 `Block` parameters (172 counting unions) would gain a prologue; phase 1 reports the generated-code size and stdlib compile-time delta from a real build. Stdlib-internal forwarding (`List class new:` to `withAll:`, `Boolean and:` to `ifTrue:ifFalse:`) and self-recursive methods re-check on every hop; the per-PR measurement covers them. Phase 1 must produce an **empty** `.core` diff with the option off, enforced with the `core-diff:enforce` label; every class PR carries `ci:core-diff` and shows the diff is only the generated prologues and the call-site checks of its class.

The generator itself (the table, `raise_arg_type`, the conformance fixture, lints) lands first with the allowlist empty, so no class is migrated. Each class PR then edits the stdlib sources (declaration fixes, deletions, re-worded helpers) **and** adds its class to the allowlist file (decision 8).

## Owner Answers (2026-12-14)

The independent review raised four questions touching the premises of decisions 2 and 3. The owner answered them; the sections above are updated to match.

1. **`Block` parameters accept real blocks only.** A stdlib parameter typed `Block` is guarded with `is_function` (arity stays out of it). This is a deliberate breaking change for methods where a `value`-answering object works today; they are listed in Consequences, with migration advice. The ADR 0025 amendment (structural typing does not extend to `Block`-typed stdlib parameters) is written under Related ADRs and Amendments. BT-6187 is no longer gated.
2. **Call sites emit the same check, from the same table** (2a). This extends decision 2. Wording and shape are identical on both paths.
3. **Re-measurement.** Decision 2 stands. Phase 1 re-measures with opaque arguments. If the cost is materially above the cited numbers, **phase 1 reports back before any class migrates**. No threshold change now.
4. **BT-6187's 44 methods versus the probe's 40 raw rows** is an implementation task, not an owner decision: phase 1 reconciles the two lists and records the extra methods.

## Prior Art

* **Pharo/Squeak.** (From memory, not re-verified for this ADR.) No declared parameter types. A wrong argument fails inside the primitive, often as `primitiveFailed` or a `doesNotUnderstand:` on an internal selector, the same two shapes the probe found (65 raw, 63 DNU). From memory, not re-checked for this ADR: arithmetic on a non-number fails through a coercion fallback that ends in a `doesNotUnderstand:` for an internal selector, a stdlib that reports a wrong argument by DNU rather than a type error. We keep the Smalltalk dynamic spirit by not checking user code (decision 8).
* **Erlang/OTP.** Guards on function heads are the idiom; `function_clause` is the failure. Beamtalk's stdlib methods are those functions, so a guard clause is idiomatic and cheap. Our departure: the failure clause raises a structured, user-worded error instead of leaking `function_clause`.
* **Elixir.** Guards plus `@spec`; `FunctionClauseError` names the function and arguments but in Erlang terms, and Elixir does not enforce `@spec`. Same lesson: the check in the callee covers all callers, a spec is advice.
* **Gleam.** Total static checking, so no run-time guard; FFI boundaries are the unchecked edge. Our dynamic sends and `perform:` are that edge, so the check lives at the callee.
* **Typed Racket contracts / gradual typing at boundaries.** Contracts at a typed/untyped boundary are the standard answer, with a measured cost. We apply the idea to the stdlib boundary only, and keep the cost measured per PR, which is the lesson of the "gradual typing performance" literature.

## User Impact

* **Newcomer.** A wrong argument says what was expected and what was given, in the selector they wrote. No "bug in Beamtalk" message for their own mistake. The same sentence appears at compile time and run time.
* **Smalltalk developer.** Stays dynamic: `=`, `and:`, `ifTrue:` keep accepting what Smalltalk accepts (decision 9), and user classes are untouched (decision 8). The difference from Pharo is a type error where Pharo would DNU on an internal selector. **One real break:** Smalltalk accepts any object that answers `value` where a block is expected (`true and: aThunk`); a `Block`-typed stdlib parameter now rejects it, and the user wraps the object in a block (`[thunk value]`) or uses `asBlock` (BT-6200).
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

### Alternative D: accept the `value` protocol for `Block` parameters (rejected, strict first)

* **Smalltalk purist:** "Anything that answers `value` is a block; `true and: aThunk` works in Pharo. A nominal `Block` guard throws away duck typing."
* **Language designer:** "One protocol, no breaking change, and ADR 0025's structural principle stays intact."
* **Newcomer / Smalltalker migrating code:** "I do not want to learn to wrap my objects."
* **Rebuttal:** the protocol is already inconsistent (`nil ifNil: thunk` fails today), and strict-first can be loosened later without breaking anyone, where the reverse cannot. `asBlock` (BT-6200) gives the explicit bridge.

## Alternatives Considered

### Out-of-line helper

`'at:'(Self, I) -> bt_check:integer(I, ...), body`. Rejected by the owner and by measurement (above). Kept only for the cold raise path.

### Check at the call site only (status quo extended)

Make the compile-time check stricter and add run-time checks to each *call site*. Rejected as the only mechanism: the unchecked paths are the dynamic ones (`perform:`, blocks, Erlang), and there is no call site to put the check in. It is still needed for the call-site-lowered operators and intrinsics (2a), from the same table.

### A new parallel guard table

A table in the generator mapping type names to BIFs. Rejected: the routing table already is that table, with a conformance fixture. A second one would be the duplicate AGENTS.md forbids.

### Hand-written `raise_type_error` everywhere, with a style guide

Rejected: it is the status quo that produced 25 helper-name messages and 82 inconsistent ones.

### Strict block-arity guard (`is_function(X, N)`)

Rejected: it converts today's correct `arity_mismatch` into `type_error` and breaks methods that accept two arities.

### Entry guard on lazy conditionals

Rejected: `false ifTrue: 42` would raise when it is accepted today by design. Rule A (no guard on unused `_` parameters) avoids it with no extra mechanism.

### Accept the `value` protocol for `Block` parameters

Treat any object that answers `value`/`value:` as a block: no `Block` guard, a non-callable raises where `value` is sent. It keeps today's structural behaviour and avoids the breaking change. **Rejected by the owner (2026-12-14): strict first.** The protocol is already inconsistent today (`nil ifNil: thunk` raises `badfun`; `#(1, 2) do:`/`collect:` and `Interval collect:` raise `function_clause`), the strict form is the simpler guard, and the protocol can be added later **without breaking anything** because a stricter-first API only ever gains accepted inputs. `asBlock` (BT-6200) is the bridge in the meantime.

### Generate guards for user classes now

See Steelman C. Deferred, not foreclosed.

## Consequences

### Positive

* The 65 raw-error rows and the 35 internal-selector DNUs that are not designed behaviour become one `type_error` message in the user's words, at compile time and at run time. The other 28 of the 63 DNU rows are the designed `*FromNumber:` hooks of ADR 0116 and stay.
* The check covers dynamic sends, `perform:`, blocks and Erlang callers, which the compile-time check never could.
* No new tables: the guard comes from the routing table the compiler already tests for conformance.
* The probe is a ratchet: it can only move toward "correct".
* Cost is measured per PR, and the inline shape was measured at about 0.15 ns on the hottest primitive.

### Negative

* A new codegen path in every stdlib method head. Each guard adds code size and a clause to read in `.core` output.
* `perform:` with a non-Symbol, and arithmetic with a non-number, change from `argument_error`/`badarith`-wrapped `type_error` to the new `type_error` message. Code that matched the old message text breaks; code that matched `TypeError` does not. Each PR lists it.
* Unions, protocols, tagged-map classes and `Character` stay unchecked or hand-checked, so the result is still a mixed state. The exemption table and "no generated guard" table are the honest record of that.
* The check has two emission points (callee prologue and call-site emitters, 2a), each a place to keep identical to the shared table; the conformance test compares them.
* Enforcing declared types exposes declarations that are narrower than the methods' real contract; fixing them is extra work in every class PR.
* **Breaking change for `value`-answering objects passed as blocks.** The rule: any `Block`-typed stdlib parameter now rejects a non-block. A user object that answers `value`/`value:` works today with, for example, `true ifTrue:`, `true and:`, `true or:`, `ifFalse:`, `ifTrue:ifFalse:`, `Dictionary collect:`, `Interval do:`, `Result map:`, `timesRepeat:`, `to:do:`, `to:by:do:`, `eachWithIndex:` and `do:separatedBy:` (measured with a `Thunk` class; `nil ifNil:`, `#(1, 2) do:`/`collect:` and `Interval collect:` already fail with `badfun`/`function_clause`). With a `Block` guard these raise `type_error`. A scan of the tree found no in-tree code that breaks: only negative tests that already expect `#type_error` pass non-blocks (the scan covered literals only, so a dynamically built non-block would not show). `asBlock` (BT-6200) is the bridge. Migration advice for users: wrap the object in a block, `[thunk value]` (or `[:x | thunk value: x]`). The migrating PR for each affected class lists the methods in its description and changelog.
* ADR 0025 gets a real amendment (decision 7), not a sentence.

### Neutral

* The compile-time check is unchanged. Its message becomes a tested shared fixture with the run-time one.
* User-class annotations remain warnings.
* The `Block` arity error is unchanged.

## Implementation

Phases, each a separate PR set under the BT-6065 epic:

1. **Generator and plumbing (size L).** Includes the call-site emitters of 2a: the `is_list`-true arm of each list-op footer (not `non_literal_callable_doc`; `inject:into:` is the Rule 1 exception: its check keys on `Collection`), the `ifNil:` family, `ensure:`/`on:do:`, `%`/`**`/`++`, `perform:`, `perform:withArguments:`, `valueWithArguments:`, `whileTrue:`/`whileFalse:`, and `fieldAt:`/`clearField:`/`error:`, the entry-versus-call-site conformance test, the opaque-argument re-measurement (report back to the owner before any class migrates if cost is materially above the cited numbers), and the BT-6187 list reconciliation (44 methods versus 40 probe rows; record the extra methods). `RoutingRow::argument_check`, the `Number` entry, `beamtalk_error:raise_arg_type/6`, the Rust/Erlang conformance fixture for the message, and the method-head prologue emitter and a `.core`-diff test (the prologue is not built through `ThreadedIr`), the valid-value and wrong-value ratchet tests, the coverage-split probe column, the opaque-argument re-measurement, and the ADR 0025 amendment. Generation goes through the `Document`/`form` API; no `format!`. No stdlib class migrates.
2. **BT-6187 (L).** Non-block where a block is expected, 44 methods (40 raw probe rows); not gated.
3. **BT-6188 (M).** `badarith` in `Integer`/`Float`, 12 methods, hot-path measurement.
4. **BT-6189 (M).** `badarg`, `function_clause`, `badmap`, 13 methods.
5. **Wording and accepted-by-mistake rows (M each, per class).** String, Binary, Set, DateTime, Duration, Uuid, and the rest. This step re-words all 143 "correct" rows (25 helper-name messages plus the 118 old-wording ones), alongside the 82 inconsistent rows.

**Where the prologue goes.** In a method with a Beamtalk body or `@primitive`: at the top of the function body. For the 379 `=> self delegate` methods: in the facade function, before the delegate call. For compiled actor methods: before any state access. For `native:` actors (`Subprocess`, `ReactiveSubprocess`), a dynamic send is `gen_server:call(Pid, {Sel, Args})` straight into the hand-written module (`beamtalk_primitive.erl`), which skips the facade: those classes are out of v1 (not on the allowlist). Class-side methods use the same prologue and say "on List class".

**Dialyzer specs.** `spec_codegen.rs:190` maps `String` to `binary()`, which is **disjoint** from the guard (it accepts only `{beamtalk_string, _}`), and `Symbol` to `atom()` and `Dictionary`/`Set` to `map()`, which are wider than the guards. v1 does not narrow generated `-spec`s; phase 1 audits them against the guards and `just dialyzer` must stay green. The `String`/`binary()` mismatch is an existing inconsistency recorded here, not fixed here. The audit is pinned by `spec_codegen::tests::guarded_parameter_specs_are_audited_against_the_guards` (BT-6207): of the guarded types only `String` has a spec the guard contradicts; `Integer`, `Float`, `Number`, `Boolean`, `List`, `Block`, `True`, `False` and `Nil` agree with it, and `Symbol`, `Tuple`, `Dictionary`, `Binary`, `Bitstring`, `Pid`, `Port` and `Reference` have a spec wider than the guard, which Dialyzer accepts. A newly guarded type fails that test until it is audited.

Affected components: codegen (`routing/`, `patterns/type_tests.rs`, method-head emission), runtime (`beamtalk_error`), stdlib sources (declaration fixes and helper re-wording), `docs/development/stdlib-argument-checks-probe.md` and the probe scripts, and the three docs below. No parser change beyond the `unchecked` pragma; no REPL display change.

**Surface parity (`docs/development/surface-parity.md`).** The error is the existing `#beamtalk_error{}` rendered by `beamtalk_error:format/1`, so CLI, REPL, MCP and LSP show the same text. Phase 1 adds a row stating that a stdlib argument type error is identical on every surface.

## Implementation Tracking

**Epic:** BT-6205
**Issues:** BT-6206, BT-6207, BT-6208, BT-6209, BT-6187, BT-6188, BT-6189, BT-6200, BT-6210, BT-6211, BT-6212
**Status:** In progress

| Phase | Issue | Status |
|---|---|---|
| 1a. `raise_arg_type/6`, the type→guard table, the `unchecked` marker | BT-6206 | Done (#6452) |
| 1b. Callee prologue emitter (`argument_guard.rs`) and the class allowlist (`argument_guard_classes.txt`, ships empty) | BT-6207 | Done (#6474) |
| 1c. Call-site argument-check emitters | BT-6208 | Done (#6470) |
| 1d. Wrong-value and valid-value ratchets, probe report columns, ADR 0025 amendment, BT-6187 reconciliation, surface-parity row | BT-6209 | Done (#6472) |
| `Symbol>>asBlock` and `Object>>asBlock`, the explicit conversion for a non-block callable | BT-6200 | Done (#6460) |
| 5a. String, Symbol, Binary, Regex, Json, Digest | BT-6210 | Done (#6484, follow-ups #6509 BT-6249) |
| 5b. The 12 `Integer`/`Float` `badarith` rows | BT-6188 | Done (#6485) |
| 5c. Integer, Float, Character, DateTime, Duration, Time, Uuid: generated checks and one wording | BT-6212 | Done (#6502) |
| 5d. `Block` parameters of List, Collection, Dictionary, Interval, Array, Tuple, Block, Object, UndefinedObject (`block-only`) | BT-6187 | Done (#6514) |
| 5b. The rest of those nine classes (`block-only` dropped), Set, Bag, Boolean, True, False, Result; the eight conditionally evaluated exemptions; the BT-6189 raw rows | BT-6211, BT-6189 | Done (#6522) |
| Method-entry argument checks name the receiver's class | BT-6267 | Done (#6528) |
| `just arg-check-bench`, the hot-path benchmark | | Done (#6535) |
| 6. Delete the hand-written checks the generated guard shadows (decision 6), where every caller is guarded | BT-6392 | In review |

## Migration Path

One source migration, and the rest are behavioural changes, each stated in the migrating PR's description:

* **Non-block callables passed where a block is expected** (a user object answering `value`) must be wrapped, `[thunk value]`, or converted with `asBlock` (BT-6200). The list of affected methods is in Consequences > Negative.

* Raw `internal_error`/`runtime_error`/`argument_error` become `TypeError` for wrong-typed stdlib arguments.
* Messages change to the one wording; the 25 helper-name messages are replaced.
* Previously accepted wrong arguments in the non-exempt rows (`List ++ 42`, ...) now raise.

## Related ADRs and Amendments

* **ADR 0025 (Gradual Typing and Protocols, Implemented).** Needs a real amendment (decision 7), to be added to ADR 0025 when phase 1 lands. Proposed text: *"Amendment (ADR 0160): for a stdlib class on the ADR 0160 allowlist, a declared parameter type that an Erlang guard can test is enforced where the method is reached, in the callee or at a call site that bypasses it, except for parameters marked `unchecked`, parameters whose name starts with `_`, and `Number` parameters that carry the ADR 0116 reflected hooks. A miss raises `type_error` instead of falling back to a dynamic send; this is a carve-out from amendment §1 and from the rule that annotations remain warnings. Structural typing (principle 4) does not extend to `Block`-typed stdlib parameters: only a real block is accepted. Annotations on user classes remain warnings."*
* **ADR 0116 (Number-on-the-left arithmetic coercion).** Cited: `Number` parameters with reflected hooks stay unguarded; 28 `*FromNumber:` DNU rows are designed behaviour.
* **Follow-up (not part of this ADR).** A follow-up issue adds `Symbol>>asBlock` and `Object>>asBlock` as the explicit way to pass a non-block callable to a `Block`-typed parameter. The full `value`-protocol option stays open as a later, non-breaking ADR.
* **ADR 0133 (supersedes ADR 0132, callee-side threaded entry points).** Cited: the list-op lowering of non-literal callables (`non_literal_callable_doc`) cites it (see its doc comment); bears on the `Block` question and on the call-site emitters (2a).
* **ADR 0066 (open-class extension methods).** Cited: extensions compile unguarded (decision 8).
* **ADR 0007 (Compilable Stdlib with Primitive Injection).** Cited: stdlib methods are `@primitive` bodies. No amendment.
* **ADR 0015 (Signal-Time Exception Objects and Error Class Hierarchy).** Cited: `type_error` maps to `TypeError`; fields reused unchanged. No amendment. `details` gains documented keys.
* **ADR 0137 §4 (`no_user_code`).** Cited as the precedent for a pragma modifier. No change.
* **ADR 0089 (Typed Document Leaves).** Cited: the generator must use `Document`/`form` constructors.
* **ADR 0111 (Lowered-IR verifier for state threading).** Cited: the prologue is outside `ThreadedIr`, so the verifier does not cover it; phase 1 adds its own test.
* **ADR 0075, 0076 (FFI types, Result at the FFI boundary).** Related: the Erlang boundary there uses declared types for completions only. Not changed.
* **ADR 0148 (Checked narrowing casts, Deferred).** Related: a future user-class check would build on it. Not changed.
* **ADR 0060 (Result type hybrid error handling).** Cited: argument errors are programmer errors and raise; they are not `Result` values.

## References

* Related issues: BT-6193 (this ADR), BT-6065 (probe, step 1: #6429), BT-6187, BT-6188, BT-6189
* Evidence: `docs/development/stdlib-argument-checks-probe.md`, `scripts/probes/stdlib_bad_args/` (including `bench_guard.escript`)
* Code: `crates/beamtalk-codegen/src/core_erlang/routing/`, `crates/beamtalk-codegen/src/core_erlang/patterns/type_tests.rs`, `crates/beamtalk-core/src/semantic_analysis/type_checker/validation/arguments.rs`, `runtime/apps/beamtalk_runtime/src/beamtalk_error.erl`, `stdlib/src/type_error.bt`, `stdlib/src/exception.bt`
* Related ADRs: 0007, 0015, 0025, 0060, 0066, 0075, 0076, 0089, 0111, 0116, 0133, 0137, 0148
* Documentation: `docs/development/surface-parity.md`, `docs/beamtalk-language-features.md`
