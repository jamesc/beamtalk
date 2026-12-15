# Stdlib argument checks: what a wrong-typed argument shows today

Probe results for BT-6065 (step 1, report only; no runtime, stdlib, compiler or message change). Measured on `main` at `6601d92` (BT-6209 working tree) with the `target/debug/beamtalk` built from it; first measured at `e262b1c`.

## How it was measured

`scripts/probes/stdlib_bad_args/` (the probe is re-runnable and not part of CI, but the ratchets generated from its cases are, see "Ratchets" below; see its README):

1. `signatures.py` reads every method signature in `stdlib/src/*.bt`. The compiler erases parameter types and exposes no metadata dump, so the sources are the only record of the declared types.
2. `probe.py` takes every typed parameter and calls the method with a clearly wrong value (a fixed table keyed by declared type: `42` for most, `"bad"` where a number or `Integer` is declared, `#bad` or `nil` where both are accepted), all other parameters valid. It generates one Beamtalk class, builds it with `beamtalk build`, and runs it with `beamtalk run`, each call inside `on: Exception do:`.
3. The call goes through **untyped variables**. Typed code is stopped earlier: `#(1, 2) at: "x"` is a compile error (`Argument 1 of 'at:' on List expects Integer, got String`), so the numbers below describe what dynamically typed code and `perform:`-style dispatch see, which is the path that has no static check.
4. `report.py` classifies each result and writes the tables below. **correct** is pinned to the ADR 0160 decision 4 wording (a `type_error` whose message reads `Argument N of 'sel' on Class expects Type, got Type`), not to whatever is most common today, so a migrated row counts as correct the moment it is re-worded. Each row also carries a **coverage** (callee-reachable or call-site lowered, `coverage.py`, ADR 0160 decision 2a) and an **exempt** column (an `@unchecked(param)` marker or a `_`-prefixed parameter).

Classification: **raw** means the error carries a raw Erlang reason (`function_clause`, `badarg`, `badarith`, `badfun`, `case_clause`, `badmap`) in `Exception>>reason`. The language guarantees the user never sees a bare tuple, so each one arrives wrapped (`internal_error`, `argument_error`, `runtime_error`, `type_error`) with a generic message, but no hand-written guard produced it. **correct** is a `type_error` in the decision 4 wording. **inconsistent** is any other structured error (today that includes every `type_error` in the old `Type error in '<sel>' on <Class>` wording). **accepted** means a result came back.

Limits: one wrong value per parameter, so a method that checks some wrong types and not others can look better than it is; receivers are single fixtures (Boolean has both `true` and `false`, the rest one value), so an argument a method only touches on some paths can look accepted; right-type-wrong-value arguments (an index out of range) are not probed; the skipped classes (below) cover about two thirds of the typed parameters.

## Findings

* The review's suspicion is confirmed by running it: `#(1, 2) collect: 5` raises `internal_error`, message `internal error (function_clause) - this is a bug in Beamtalk`, reason `#function_clause`.
* Most raw errors come from block arguments (`function_clause` 30, `badfun` 12, `case_clause` 2; the probe now has 341 rows, 64 raw) and from arithmetic or bit operations given a non-number (`badarith` 12, `badarg` 7).
* The 63 `does_not_understand` rows are structured, but name an internal selector the user never wrote (`Integer does not understand 'value'`, `String does not understand 'plusFromNumber:'`). They count as inconsistent wording.
* 49 calls are silently accepted. Equality (`=:=`, `/=`) accepting anything is by design. The rest are lazy evaluation: `true or: 42`, `false ifTrue: 42`, `nil ifNotNil: 42` return normally because the argument is never used on that receiver's path.
* Incidental: program arguments passed to `main:` are documented as `List(String)` but arrive as `Binary` (`s class` is `Binary`, and `"case" ++ s` fails). Not investigated further.

**Deliberate narrowing (BT-6188).** `Integer`/`Float` `roundTo:`, `truncateTo:` and `Float atan2:` take a `Number` that is only used as a primitive number, so they are guarded with `is_number`. A user numeric type that reached them only through the `/` and `*` reflected hooks (ADR 0116) is now rejected with a `type_error` (these rows already raised `type_error` before; only the wording and `form` change, ADR 0160 decision 6).

**Phase 5c (BT-6212): Integer, Float, Character, DateTime, Duration, Time, Uuid.** What is left unchanged on purpose, so no row hides:

* **The 28 `*FromNumber:` `does_not_understand` rows stay.** `5 + "x"` raises `String does not understand 'plusFromNumber:'` because the `Number` parameter of `+ - * /` and `< > <= >=` (and `Number max:`, `min:`, `between:and:`) reaches the ADR 0116 reflected hooks, so a user numeric type keeps working. That is designed behaviour, not a defect, and those parameters are `@unchecked` with a reason (`Integer`, `Float`) or `_`-prefixed (`Number`).
* **`Character` has no guard** (ADR 0160 decision 3: a `Character` is an integer at run time, so `is_integer` would accept any integer). Its 7 equality and ordering rows (`=:=`, `=/=`, `/=`, `<`, `>`, `<=`, `>=`) keep answering a Boolean for any argument, as before. `Character class value:` is guarded (its `Integer` parameter); its range check stays.
* **Equality** (`=:= =/= /=` on `Integer`, `Float`) answers `false`/`true` for any argument (Rule B).
* **`to:do:` and `to:by:do:` `end` and `step`** stay `@unchecked`: the declared `Integer` is narrower than the contract (any Number), and the inlined counted loop has no callee to guard, so both lowerings share one pinned `isKindOf: Number` message. Their `block` parameters are guarded at the public entry; `Interval do:` now calls the internal `runToBy:step:do:` so a bad block still names the selector the caller sent.
* **Declarations widened first** (decision 3): `DateTime parse:format:`, `format:`, `fromString:`, `Duration fromString:`, `Uuid fromString:`, `isValid:` take `String | Binary`, because their Erlang code accepted a bare `Binary` (the valid-value ratchet found it). A union has no generated guard, so these keep one hand-written check, now in the one wording.
* **Hand-written checks re-worded** where the declared type has no generated guard: `DateTime`/`Duration`/`Uuid` arguments (`-`, `<`, `<=`, `sameInstant:`, `differentInstant:`, ...) and `Time` `unit :: TimeUnit` (a union alias). `<=` and `differentInstant:` used to name `=<`/`=:=`; they now name the selector the caller sent.

**Phase 5d (BT-6187): the `Block` parameters of List, Collection, Dictionary, Interval, Array, Tuple, Block, Object, UndefinedObject.** A `Block` parameter now accepts only a real block (owner decision, ADR 0160 decision 3); a non-block raises `Argument N of 'sel' on Class expects Block, got Integer`. What is deliberately not done:

* **`block-only` scope.** The nine classes were on `argument_guard_classes.txt` as `Class block-only` for this phase: both emitters (callee prologue and call-site checks) read the one scope and guard only parameters declared `Block`. Phase 5b dropped it (below).
* **`inject:into:`** converts any receiver with `to_list`, so no class is proven (Rule 1) and the inlined fold never reaches the callee. Its non-literal callable is checked where it is bound, keyed on the declaring class (`Collection`), and the error names `class_of(receiver)` (`List`, `Array`, ...). A literal block needs no check.
* **`detect:ifNone:`** `noneBlock`/`default` is conditionally evaluated (decision 9). It is `Block`-typed, so the scope would guard it and `#(1, 2) detect: [...] ifNone: 42` would start raising; both are marked `@unchecked` with a reason so it keeps answering.

**Phase 5b (BT-6211, BT-6189): the rest of those classes, Set, Bag, Boolean, True, False, Result.** The `block-only` suffix is gone, the six classes are on the list, and the 6 raw rows (`Block valueWithArguments:`, `Dictionary merge:`, `Object perform:`, `perform:withArguments:`, `Tuple withAll:`, `Tuple new:`) are `type_error`s in the one wording. What is deliberately not done, so no row hides:

* **The eight conditionally evaluated exemptions** (`Boolean and:`, `or:`, `Result valueOrDo:`, `mapError:`, `ifError:`, `ifOk:ifError:` `errorBlock`, `Collection`/`List detect:ifNone:`) are `@unchecked` and their rows stay "accepted" on the path that does not evaluate the argument. On the path that does, each is rewritten to check the argument itself, so a non-block raises `type_error` naming the selector the user called (`Argument 1 of 'and:' on True expects Block, got Integer`), never the selector of a method it would be forwarded to. `List detect:ifNone:` keeps answering the value (Rule 2).
* **`Dictionary at:ifAbsent:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:` and `Tuple unwrapOrElse:` stay checked** at entry, in the branch not taken too: decision 9 names exactly eight exemptions and these four are not among them (ADR "Branch not taken").
* **`Object respondsTo:`, `hasField:`, `isKindOf:` are `@unchecked`** (they answer `false` for any argument; `Behaviour` has no guard), so their rows are exempt, not hidden.
* **Declarations narrower than the contract** (found by the valid-value ratchet): `List class withAll:`/`new:`, `Collection class withAll:`, `Bag class withAll:` (an `Array`, `Interval` or `Set` is accepted) and `Dictionary merge:` (a tagged map is accepted) keep their declared type, are `@unchecked`, and check by hand in the one wording (`Collection`, any map), so `List withAll: 42` and `Dictionary merge: 42` raise where the first answered `42`.
* **`Set union:`/`intersection:`/`difference:`/`isSubsetOf:`** take a `Set`, which has no generated guard, and raise the one wording from `beamtalk_set`.
* **`Object fieldAt:put:`** is lowered at the call site like `fieldAt:`, so its `name` is checked there; the coverage table now says so. The probe row was "callee-reachable" and `immutable_value` before.
* **Unchanged on purpose:** the 28 `*FromNumber:` DNU rows, `Symbol` ordering, `Integer to:do:` limits and the `Character` rows belong to earlier phases and are not touched.

<!-- BEGIN GENERATED (report.py) -->

## Counts

Typed parameters probed: **343** (of 1086 typed parameters in `stdlib/src`).

| Outcome | Count |
|---|---:|
| Correct: a `type_error` in the reference wording `Argument N of '<sel>' on <Class> expects <Type>, got <Type>` (ADR 0160 decision 4) | 263 |
| Structured error, any other wording | 35 |
| &nbsp;&nbsp;of which a `type_error` in the old wording `Type error in '<sel>' on <Class>` (re-worded by the class PRs) | 0 |
| Raw Erlang error (surfaces wrapped, with the Erlang reason and a generic message) | 0 |
| Silently accepted (a result came back) | 45 |
| Probe crashed / hung the node | 0 |
| Skipped (parameters) | 743 |

The reference wording is pinned to ADR 0160 decision 4 (`Argument N of '<sel>' on <Class> expects <Type>, got <Type>`), not to the most common wording. It is now also the most common one: 263 of the 298 structured errors; every other wording counts as "other wording" until a class PR re-words it.

### Coverage split and exemptions

*callee-reachable*: the check can live in the method's own prologue (dispatch, `perform:`, Erlang callers). *call-site lowered*: the send is lowered inline and never reaches a callee, so a call-site emitter has to carry the check (ADR 0160 decision 2a; the table is `coverage.py`). *Exempt*: the parameter is named by an `@unchecked(param)` marker or starts with `_` (Rule A), so no check is generated for it and its row is expected to stay as it is.

| Outcome | callee-reachable | call-site lowered | Exempt (of both) |
|---|---:|---:|---:|
| correct | 202 | 61 | 14 |
| inconsistent | 7 | 28 | 31 |
| raw | 0 | 0 | 0 |
| accepted | 19 | 26 | 38 |
| crash | 0 | 0 | 0 |
| **all** | 228 | 115 | 83 |

## Raw Erlang errors a user can reach

`Exception>>reason` carries the Erlang term for each. Grouped by reason; every row is one (class, selector, parameter).

## Silently accepted

A wrong-typed argument and a result came back. Two causes: the argument is never used on the receiver's path (`true or: 42`, `nil ifNotNil: 42` — laziness), or equality (`=:=`, `/=`) which accepts anything by design.

| Class | Selector | Parameter | Declared | Passed | Result class | Receiver |
|---|---|---|---|---|---|---|
| Boolean | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | Integer | `true` |
| Boolean | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | Integer | `false` |
| Boolean | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | Integer | `true` |
| Boolean | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | Integer | `false` |
| Boolean | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | False | `false` |
| Boolean | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | True | `true` |
| Boolean | `and:` | aBlock | `Block(Boolean)` | Integer 42 | False | `false` |
| Boolean | `or:` | aBlock | `Block(Boolean)` | Integer 42 | True | `true` |
| Character | `=:=` | other | `Character` | Integer 42 | False | `$a` |
| Character | `=/=` | other | `Character` | Integer 42 | True | `$a` |
| Character | `/=` | other | `Character` | Integer 42 | True | `$a` |
| Character | `<` | other | `Character` | Integer 42 | False | `$a` |
| Character | `>` | other | `Character` | Integer 42 | True | `$a` |
| Character | `<=` | other | `Character` | Integer 42 | False | `$a` |
| Character | `>=` | other | `Character` | Integer 42 | True | `$a` |
| Collection | `detect:ifNone:` | noneBlock | `Block(T)` | Integer 42 | Integer | `#(1, 2, 3)` |
| False | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | Integer | `false` |
| False | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | Integer | `false` |
| False | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | False | `false` |
| Float | `=:=` | other | `Number` | String "bad" | False | `2.5` |
| Float | `=/=` | other | `Number` | String "bad" | True | `2.5` |
| Float | `/=` | other | `Number` | String "bad" | True | `2.5` |
| Integer | `=:=` | other | `Number` | String "bad" | False | `5` |
| Integer | `=/=` | other | `Number` | String "bad" | True | `5` |
| Integer | `/=` | other | `Number` | String "bad" | True | `5` |
| List | `detect:ifNone:` | default | `Block(T)` | Integer 42 | Integer | `#(1, 2, 3)` |
| Object | `ifNil:` | _nilBlock | `Block(R)` | Integer 42 | Integer | `5` |
| Object | `ifNil:ifNotNil:` | _nilBlock | `Block` | Integer 42 | Integer | `5` |
| Object | `ifNotNil:ifNil:` | _nilBlock | `Block` | Integer 42 | Integer | `5` |
| Object | `respondsTo:` | selector | `Symbol` | Integer 42 | False | `5` |
| Object | `hasField:` | name | `Symbol` | Integer 42 | False | `5` |
| Object | `isKindOf:` | aClass | `Behaviour` | Integer 42 | False | `5` |
| Result | `valueOrDo:` | block | `Block(E, T)` | Integer 42 | Integer | `Result ok: 1` |
| Result | `mapError:` | block | `Block(E, F)` | Integer 42 | Result | `Result ok: 1` |
| Result | `ifError:` | block | `Block(E, Object)` | Integer 42 | Result | `Result ok: 1` |
| Result | `ifOk:ifError:` | errorBlock | `Block(E, R)` | Integer 42 | Integer | `Result ok: 1` |
| Symbol | `=:=` | other | `Symbol` | Integer 42 | False | `#abc` |
| Symbol | `=/=` | other | `Symbol` | Integer 42 | True | `#abc` |
| Symbol | `/=` | other | `Symbol` | Integer 42 | True | `#abc` |
| True | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | Integer | `true` |
| True | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | Integer | `true` |
| True | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | True | `true` |
| UndefinedObject | `ifNotNil:` | _notNilBlock | `Block` | Integer 42 | UndefinedObject | `nil` |
| UndefinedObject | `ifNil:ifNotNil:` | _notNilBlock | `Block(R)` | Integer 42 | Integer | `nil` |
| UndefinedObject | `ifNotNil:ifNil:` | _notNilBlock | `Block(R)` | Integer 42 | Integer | `nil` |

## Wording variants for a wrong-typed argument

Structured errors, message normalised (quoted selectors → `'<sel>'`, class names → `<Class>`).

| Count | Kind | Wording | Example (class selector) | Example message |
|---:|---|---|---|---|
| 167 | `#type_error` | `<Class> 1 of '<sel>' on <Class> expects <Class>, got <Class>` | Array `at:` | Argument 1 of 'at:' on Array expects Integer, got String |
| 42 | `#type_error` | `<Class> 1 of '<sel>' on <Class> class expects <Class>, got <Class>` | Array `withAll:` | Argument 1 of 'withAll:' on Array class expects List, got Integer |
| 28 | `#does_not_understand` | `<Class> does not understand '<sel>'` | Float `+` | String does not understand 'plusFromNumber:' |
| 27 | `#type_error` | `<Class> 2 of '<sel>' on <Class> expects <Class>, got <Class>` | Array `inject:into:` | Argument 2 of 'inject:into:' on Array expects Block, got Integer |
| 7 | `#type_error` | `<Class> 2 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:` | Argument 2 of 'year:month:day:' on DateTime class expects Integer, got String |
| 6 | `#type_error` | `<Class> 1 of '<sel>' on <Class> class expects <Class> \| <Class>, got <Class>` | Binary `withAll:` | Argument 1 of 'withAll:' on Binary class expects List \| Binary, got Integer |
| 3 | `#type_error` | `<Class> 3 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:` | Argument 3 of 'year:month:day:' on DateTime class expects Integer, got String |
| 2 | `#type_error` | `<Class> 4 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:hour:minute:second:` | Argument 4 of 'year:month:day:hour:minute:second:' on DateTime class expects In… |
| 2 | `#type_error` | `<Class> 5 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:hour:minute:second:` | Argument 5 of 'year:month:day:hour:minute:second:' on DateTime class expects In… |
| 2 | `#type_error` | `<Class> 6 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:hour:minute:second:` | Argument 6 of 'year:month:day:hour:minute:second:' on DateTime class expects In… |
| 2 | `#type_error` | `<Class> 3 of '<sel>' on <Class> expects <Class>, got <Class>` | Dictionary `at:ifPresent:ifAbsent:` | Argument 3 of 'at:ifPresent:ifAbsent:' on Dictionary expects Block, got Integer |
| 2 | `#type_error` | `<Class> limit must be a number` | Integer `to:do:` | Interval limit must be a number |
| 1 | `#type_error` | `<Class> 7 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:hour:minute:second:offsetMinutes:` | Argument 7 of 'year:month:day:hour:minute:second:offsetMinutes:' on DateTime cl… |
| 1 | `#type_error` | `<Class> 2 of '<sel>' on <Class> class expects <Class> \| <Class>, got <Class>` | DateTime `parse:format:` | Argument 2 of 'parse:format:' on DateTime class expects String \| Binary, got I… |
| 1 | `#type_error` | `<Class> 1 of '<sel>' on <Class> expects <Class> \| <Class>, got <Class>` | DateTime `format:` | Argument 1 of 'format:' on DateTime expects String \| Binary, got Integer |
| 1 | `#type_error` | `<Class> step must be a number` | Integer `to:by:do:` | Interval step must be a number |
| 1 | `#type_error` | `<Class>>><: cannot order a <Class> against <Class>` | Symbol `<` | Symbol>><: cannot order a Symbol against Integer |
| 1 | `#type_error` | `<Class>>>>: cannot order a <Class> against <Class>` | Symbol `>` | Symbol>>>: cannot order a Symbol against Integer |
| 1 | `#type_error` | `<Class>>><=: cannot order a <Class> against <Class>` | Symbol `<=` | Symbol>><=: cannot order a Symbol against Integer |
| 1 | `#type_error` | `<Class>>>>=: cannot order a <Class> against <Class>` | Symbol `>=` | Symbol>>>=: cannot order a Symbol against Integer |

Raw Erlang errors surface with these messages:

| Count | Kind | Message |
|---:|---|---|

In 0 of the 0 `Type error in '…' on …` messages the quoted selector is not the selector the user called (it is the Erlang helper name, e.g. `from_bytes`, `string_to_binary`):

| Class | Called | Message says |
|---|---|---|

## BT-6187 reconciliation: methods versus probe rows

The ADR counts 44 methods and 40 raw probe rows. The probe has **0 raw rows** for a `Block` parameter in these classes (Array, Block, Collection, Dictionary, Interval, List, Object, Tuple, UndefinedObject), and they belong to **0 distinct methods**: `Dictionary at:ifPresent:ifAbsent:` has two `Block` parameters and two raw rows. Every other group below is a method that takes a `Block` in the same classes but has no raw row.

| Group | Methods | Meaning |
|---|---:|---|
| raw | 0 | a raw Erlang error today (the 40 rows) |
| not probed | 2 | skipped by the probe, so no row (`Block ensure:` and `Block on:do:` show `{badfun, 42}`, ADR 0160 decision 2a) |
| does_not_understand | 0 | a non-block reaches `value`: structured, but names the internal selector (counted as wording-inconsistent) |
| accepted | 8 | the argument is not evaluated on the probed path (lazy or unused `_` parameter) |
| type_error | 54 | already a `type_error` (wording only) |

**not probed** (2): Block `ensure:`, Block `on:do:`

**accepted** (8): Collection `detect:ifNone:`, List `detect:ifNone:`, Object `ifNil:`, Object `ifNil:ifNotNil:`, Object `ifNotNil:ifNil:`, UndefinedObject `ifNil:ifNotNil:`, UndefinedObject `ifNotNil:`, UndefinedObject `ifNotNil:ifNil:`


## Full table

Receiver is the fixture in `probe.py` (`FIXTURES_INSTANCE`; class-side methods use the class). `Kind`/message are what `on: Exception do:` sees.

| Class | Selector | Parameter | Declared | Passed | Outcome | Coverage | Exempt | Kind | Message / reason |
|---|---|---|---|---|---|---|---|---|---|
| Boolean | `and:` | aBlock | `Block(Boolean)` | Integer 42 | accepted | callee-reachable | unchecked |  | result: False |
| Boolean | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: True |
| Boolean | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Boolean | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Boolean | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: False |
| Boolean | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Boolean | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Boolean | `or:` | aBlock | `Block(Boolean)` | Integer 42 | accepted | callee-reachable | unchecked |  | result: True |
| Character | `/=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: True |
| Character | `<` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: False |
| Character | `<=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: False |
| Character | `=/=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: True |
| Character | `=:=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: False |
| Character | `>` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: True |
| Character | `>=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: True |
| Collection | `detect:ifNone:` | noneBlock | `Block(T)` | Integer 42 | accepted | call-site lowered | unchecked |  | result: Integer |
| False | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| False | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: False |
| False | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Float | `/=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: True |
| Float | `=/=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: True |
| Float | `=:=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: False |
| Integer | `/=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: True |
| Integer | `=/=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: True |
| Integer | `=:=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: False |
| List | `detect:ifNone:` | default | `Block(T)` | Integer 42 | accepted | call-site lowered | unchecked |  | result: Integer |
| Object | `hasField:` | name | `Symbol` | Integer 42 | accepted | call-site lowered | unchecked |  | result: False |
| Object | `ifNil:` | _nilBlock | `Block(R)` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| Object | `ifNil:ifNotNil:` | _nilBlock | `Block` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| Object | `ifNotNil:ifNil:` | _nilBlock | `Block` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| Object | `isKindOf:` | aClass | `Behaviour` | Integer 42 | accepted | callee-reachable | unchecked |  | result: False |
| Object | `respondsTo:` | selector | `Symbol` | Integer 42 | accepted | call-site lowered | unchecked |  | result: False |
| Result | `ifError:` | block | `Block(E, Object)` | Integer 42 | accepted | callee-reachable | unchecked |  | result: Result |
| Result | `ifOk:ifError:` | errorBlock | `Block(E, R)` | Integer 42 | accepted | callee-reachable | unchecked |  | result: Integer |
| Result | `mapError:` | block | `Block(E, F)` | Integer 42 | accepted | callee-reachable | unchecked |  | result: Result |
| Result | `valueOrDo:` | block | `Block(E, T)` | Integer 42 | accepted | callee-reachable | unchecked |  | result: Integer |
| Symbol | `/=` | other | `Symbol` | Integer 42 | accepted | call-site lowered | unchecked |  | result: True |
| Symbol | `=/=` | other | `Symbol` | Integer 42 | accepted | call-site lowered | unchecked |  | result: True |
| Symbol | `=:=` | other | `Symbol` | Integer 42 | accepted | call-site lowered | unchecked |  | result: False |
| True | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: True |
| True | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| True | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| UndefinedObject | `ifNil:ifNotNil:` | _notNilBlock | `Block(R)` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| UndefinedObject | `ifNotNil:` | _notNilBlock | `Block` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: UndefinedObject |
| UndefinedObject | `ifNotNil:ifNil:` | _notNilBlock | `Block(R)` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| Float | `*` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'timesFromNumber:' |
| Float | `+` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'plusFromNumber:' |
| Float | `-` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'minusFromNumber:' |
| Float | `/` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'divFromNumber:' |
| Float | `<` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'lessThanFromNumber:' |
| Float | `<=` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'lessOrEqualFromNumber:' |
| Float | `>` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'greaterThanFromNumber:' |
| Float | `>=` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'greaterOrEqualFromNumber:' |
| Integer | `*` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'timesFromNumber:' |
| Integer | `+` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'plusFromNumber:' |
| Integer | `-` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'minusFromNumber:' |
| Integer | `/` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'divFromNumber:' |
| Integer | `<` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'lessThanFromNumber:' |
| Integer | `<=` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'lessOrEqualFromNumber:' |
| Integer | `>` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'greaterThanFromNumber:' |
| Integer | `>=` | other | `Number` | String "bad" | inconsistent | call-site lowered | unchecked | `#does_not_understand` | String does not understand 'greaterOrEqualFromNumber:' |
| Integer | `to:by:do:` | end | `Integer` | String "bad" | inconsistent | callee-reachable | unchecked | `#type_error` | Interval limit must be a number |
| Integer | `to:by:do:` | step | `Number` | String "bad" | inconsistent | callee-reachable | unchecked | `#type_error` | Interval step must be a number |
| Integer | `to:do:` | end | `Integer` | String "bad" | inconsistent | callee-reachable | unchecked | `#type_error` | Interval limit must be a number |
| Number | `*` | _other | `Number` | String "bad" | inconsistent | call-site lowered | unused (_) | `#does_not_understand` | String does not understand 'timesFromNumber:' |
| Number | `+` | _other | `Number` | String "bad" | inconsistent | call-site lowered | unused (_) | `#does_not_understand` | String does not understand 'plusFromNumber:' |
| Number | `-` | _other | `Number` | String "bad" | inconsistent | call-site lowered | unused (_) | `#does_not_understand` | String does not understand 'minusFromNumber:' |
| Number | `/` | _other | `Number` | String "bad" | inconsistent | call-site lowered | unused (_) | `#does_not_understand` | String does not understand 'divFromNumber:' |
| Number | `<` | _other | `Number` | String "bad" | inconsistent | call-site lowered | unused (_) | `#does_not_understand` | String does not understand 'lessThanFromNumber:' |
| Number | `<=` | _other | `Number` | String "bad" | inconsistent | call-site lowered | unused (_) | `#does_not_understand` | String does not understand 'lessOrEqualFromNumber:' |
| Number | `>` | _other | `Number` | String "bad" | inconsistent | call-site lowered | unused (_) | `#does_not_understand` | String does not understand 'greaterThanFromNumber:' |
| Number | `>=` | _other | `Number` | String "bad" | inconsistent | call-site lowered | unused (_) | `#does_not_understand` | String does not understand 'greaterOrEqualFromNumber:' |
| Number | `between:and:` | min | `Number` | String "bad" | inconsistent | callee-reachable |  | `#does_not_understand` | String does not understand 'greaterOrEqualFromNumber:' |
| Number | `between:and:` | max | `Number` | String "bad" | inconsistent | callee-reachable |  | `#does_not_understand` | String does not understand 'lessOrEqualFromNumber:' |
| Number | `max:` | other | `Number` | String "bad" | inconsistent | callee-reachable |  | `#does_not_understand` | String does not understand 'greaterThanFromNumber:' |
| Number | `min:` | other | `Number` | String "bad" | inconsistent | callee-reachable |  | `#does_not_understand` | String does not understand 'lessThanFromNumber:' |
| Symbol | `<` | other | `Symbol` | Integer 42 | inconsistent | call-site lowered | unchecked | `#type_error` | Symbol>><: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `<=` | other | `Symbol` | Integer 42 | inconsistent | call-site lowered | unchecked | `#type_error` | Symbol>><=: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `>` | other | `Symbol` | Integer 42 | inconsistent | call-site lowered | unchecked | `#type_error` | Symbol>>>: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `>=` | other | `Symbol` | Integer 42 | inconsistent | call-site lowered | unchecked | `#type_error` | Symbol>>>=: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Array | `at:` | index | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'at:' on Array expects Integer, got String |
| Array | `at:put:` | index | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'at:put:' on Array expects Integer, got String |
| Array | `collect:` | block | `Block(E, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'collect:' on Array expects Block, got Integer |
| Array | `do:` | block | `Block(E, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:' on Array expects Block, got Integer |
| Array | `drop:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'drop:' on Array expects Integer, got String |
| Array | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'inject:into:' on Array expects Block, got Integer |
| Array class | `new:` | elements | `List(E)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'new:' on Array class expects List, got Integer |
| Array | `select:` | block | `Block(E, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'select:' on Array expects Block, got Integer |
| Array | `sort:` | comparator | `Block(E, E, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'sort:' on Array expects Block, got Integer |
| Array | `take:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'take:' on Array expects Integer, got String |
| Array class | `withAll:` | list | `List(E)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'withAll:' on Array class expects List, got Integer |
| Bag | `add:withCount:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'add:withCount:' on Bag expects Integer, got String |
| Bag | `do:` | block | `Block(E, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:' on Bag expects Block, got Integer |
| Bag class | `withAll:` | list | `List(E)` | Integer 42 | correct | callee-reachable | unchecked | `#type_error` | Argument 1 of 'withAll:' on Bag class expects Collection, got Integer |
| Binary | `at:` | index | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'at:' on Binary expects Integer, got String |
| Binary | `byteAt:` | offset | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'byteAt:' on Binary expects Integer, got String |
| Binary | `concat:` | other | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'concat:' on Binary expects Binary, got Integer |
| Binary class | `deserialize:` | binary | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'deserialize:' on Binary class expects Binary, got Inte… |
| Binary class | `deserializeWithUsed:` | binary | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'deserializeWithUsed:' on Binary class expects Binary, … |
| Binary | `do:` | block | `Block` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:' on Binary expects Block, got Integer |
| Binary class | `fromBase64:` | str | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromBase64:' on Binary class expects String, got Integ… |
| Binary class | `fromBase64Url:` | str | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromBase64Url:' on Binary class expects String, got In… |
| Binary class | `fromBytes:` | bytes | `List(Integer)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromBytes:' on Binary class expects List, got Integer |
| Binary class | `fromHex:` | str | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromHex:' on Binary class expects String, got Integer |
| Binary | `includesSubstring:` | needle | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'includesSubstring:' on Binary expects Binary, got Inte… |
| Binary | `indexOf:` | needle | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'indexOf:' on Binary expects Binary, got Integer |
| Binary | `part:size:` | offset | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'part:size:' on Binary expects Integer, got String |
| Binary | `part:size:` | length | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'part:size:' on Binary expects Integer, got String |
| Binary class | `withAll:` | elements | `List \| Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'withAll:' on Binary class expects List \| Binary, got … |
| Block | `valueWithArguments:` | args | `List` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'valueWithArguments:' on Block expects List, got Integer |
| Block | `whileFalse:` | bodyBlock | `Block(R)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'whileFalse:' on Block expects Block, got Integer |
| Block | `whileTrue:` | bodyBlock | `Block(R)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'whileTrue:' on Block expects Block, got Integer |
| Boolean | `and:` | aBlock | `Block(Boolean)` | Integer 42 | correct | callee-reachable | unchecked | `#type_error` | Argument 1 of 'and:' on True expects Block, got Integer |
| Boolean | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | correct | callee-reachable | unused (_) | `#type_error` | Argument 1 of 'ifFalse:' on False expects Block, got Integer |
| Boolean | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | correct | callee-reachable | unused (_) | `#type_error` | Argument 1 of 'ifFalse:ifTrue:' on False expects Block, got Integer |
| Boolean | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | correct | callee-reachable | unused (_) | `#type_error` | Argument 2 of 'ifFalse:ifTrue:' on True expects Block, got Integer |
| Boolean | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | correct | callee-reachable | unused (_) | `#type_error` | Argument 1 of 'ifTrue:' on True expects Block, got Integer |
| Boolean | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | correct | callee-reachable | unused (_) | `#type_error` | Argument 1 of 'ifTrue:ifFalse:' on True expects Block, got Integer |
| Boolean | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | correct | callee-reachable | unused (_) | `#type_error` | Argument 2 of 'ifTrue:ifFalse:' on False expects Block, got Integer |
| Boolean | `or:` | aBlock | `Block(Boolean)` | Integer 42 | correct | callee-reachable | unchecked | `#type_error` | Argument 1 of 'or:' on False expects Block, got Integer |
| Boolean | `xor:` | other | `Boolean` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'xor:' on Boolean expects Boolean, got Integer |
| Boolean | `xor:` | other | `Boolean` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'xor:' on Boolean expects Boolean, got Integer |
| Character class | `value:` | codepoint | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'value:' on Character class expects Integer, got String |
| Collection | `allSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'allSatisfy:' on List expects Block, got Integer |
| Collection | `anySatisfy:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'anySatisfy:' on List expects Block, got Integer |
| Collection | `collect:` | block | `Block(E, R)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'collect:' on List expects Block, got Integer |
| Collection | `count:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'count:' on List expects Block, got Integer |
| Collection | `detect:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'detect:' on List expects Block, got Integer |
| Collection | `detect:ifNone:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'detect:ifNone:' on List expects Block, got Integer |
| Collection | `do:` | _block | `Block(E, Object)` | Integer 42 | correct | call-site lowered | unused (_) | `#type_error` | Argument 1 of 'do:' on List expects Block, got Integer |
| Collection | `do:separatedBy:` | block | `Block(E, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:separatedBy:' on Collection expects Block, got Inte… |
| Collection | `do:separatedBy:` | separatorBlock | `Block(Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'do:separatedBy:' on Collection expects Block, got Inte… |
| Collection | `eachWithIndex:` | block | `Block(E, Integer, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'eachWithIndex:' on Collection expects Block, got Integ… |
| Collection | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'inject:into:' on List expects Block, got Integer |
| Collection | `noneSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'noneSatisfy:' on Collection expects Block, got Integer |
| Collection | `parallelCollect:` | block | `Block(E, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'parallelCollect:' on Collection expects Block, got Int… |
| Collection | `parallelCollect:maxConcurrency:` | block | `Block(E, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'parallelCollect:maxConcurrency:' on Collection expects… |
| Collection | `parallelCollect:maxConcurrency:` | maxConcurrency | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'parallelCollect:maxConcurrency:' on Collection expects… |
| Collection | `reject:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'reject:' on List expects Block, got Integer |
| Collection | `select:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'select:' on List expects Block, got Integer |
| Collection class | `withAll:` | list | `List(E)` | Integer 42 | correct | callee-reachable | unchecked | `#type_error` | Argument 1 of 'withAll:' on Collection class expects Collection, got … |
| DateTime | `-` | other | `DateTime` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '-' on DateTime expects DateTime, got Integer |
| DateTime | `<` | other | `DateTime` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '<' on DateTime expects DateTime, got Integer |
| DateTime | `<=` | other | `DateTime` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '<=' on DateTime expects DateTime, got Integer |
| DateTime | `>` | other | `DateTime` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '>' on DateTime expects DateTime, got Integer |
| DateTime | `>=` | other | `DateTime` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '>=' on DateTime expects DateTime, got Integer |
| DateTime | `addDays:` | days | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'addDays:' on DateTime expects Integer, got String |
| DateTime | `addDuration:` | d | `Duration` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'addDuration:' on DateTime expects Duration, got Integer |
| DateTime | `addSeconds:` | secs | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'addSeconds:' on DateTime expects Integer, got String |
| DateTime | `diffSeconds:` | other | `DateTime` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'diffSeconds:' on DateTime expects DateTime, got Integer |
| DateTime | `differentInstant:` | other | `DateTime` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'differentInstant:' on DateTime expects DateTime, got I… |
| DateTime | `format:` | pattern | `String \| Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'format:' on DateTime expects String \| Binary, got Int… |
| DateTime class | `fromString:` | str | `String \| Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromString:' on DateTime class expects String \| Binar… |
| DateTime class | `fromTimestamp:` | ts | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromTimestamp:' on DateTime class expects Integer, got… |
| DateTime class | `parse:format:` | str | `String \| Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'parse:format:' on DateTime class expects String \| Bin… |
| DateTime class | `parse:format:` | pattern | `String \| Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'parse:format:' on DateTime class expects String \| Bin… |
| DateTime | `sameInstant:` | other | `DateTime` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'sameInstant:' on DateTime expects DateTime, got Integer |
| DateTime | `toOffset:` | minutes | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'toOffset:' on DateTime expects Integer, got String |
| DateTime class | `year:month:day:` | y | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'year:month:day:' on DateTime class expects Integer, go… |
| DateTime class | `year:month:day:` | m | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'year:month:day:' on DateTime class expects Integer, go… |
| DateTime class | `year:month:day:` | d | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 3 of 'year:month:day:' on DateTime class expects Integer, go… |
| DateTime class | `year:month:day:hour:minute:second:` | y | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'year:month:day:hour:minute:second:' on DateTime class … |
| DateTime class | `year:month:day:hour:minute:second:` | m | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'year:month:day:hour:minute:second:' on DateTime class … |
| DateTime class | `year:month:day:hour:minute:second:` | d | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 3 of 'year:month:day:hour:minute:second:' on DateTime class … |
| DateTime class | `year:month:day:hour:minute:second:` | h | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 4 of 'year:month:day:hour:minute:second:' on DateTime class … |
| DateTime class | `year:month:day:hour:minute:second:` | mi | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 5 of 'year:month:day:hour:minute:second:' on DateTime class … |
| DateTime class | `year:month:day:hour:minute:second:` | s | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 6 of 'year:month:day:hour:minute:second:' on DateTime class … |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | y | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | m | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | d | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 3 of 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | h | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 4 of 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | mi | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 5 of 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | s | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 6 of 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | off | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 7 of 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| Dictionary | `at:ifAbsent:` | block | `Block(T)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'at:ifAbsent:' on Dictionary expects Block, got Integer |
| Dictionary | `at:ifPresent:` | block | `Block(V, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'at:ifPresent:' on Dictionary expects Block, got Integer |
| Dictionary | `at:ifPresent:ifAbsent:` | presentBlock | `Block(V, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'at:ifPresent:ifAbsent:' on Dictionary expects Block, g… |
| Dictionary | `at:ifPresent:ifAbsent:` | absentBlock | `Block(T)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 3 of 'at:ifPresent:ifAbsent:' on Dictionary expects Block, g… |
| Dictionary | `collect:` | block | `Block(V, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'collect:' on Dictionary expects Block, got Integer |
| Dictionary | `do:` | block | `Block(V, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:' on Dictionary expects Block, got Integer |
| Dictionary | `doWithKey:` | block | `Block(K, V, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'doWithKey:' on Dictionary expects Block, got Integer |
| Dictionary | `keysAndValuesDo:` | block | `Block(K, V, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'keysAndValuesDo:' on Dictionary expects Block, got Int… |
| Dictionary | `merge:` | other | `Dictionary(K, V)` | Integer 42 | correct | callee-reachable | unchecked | `#type_error` | Argument 1 of 'merge:' on Dictionary expects Dictionary, got Integer |
| Dictionary | `reject:` | block | `Block(V, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'reject:' on Dictionary expects Block, got Integer |
| Dictionary | `select:` | block | `Block(V, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'select:' on Dictionary expects Block, got Integer |
| Digest class | `hmacSha256:key:` | input | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'hmacSha256:key:' on Digest class expects Binary, got I… |
| Digest class | `hmacSha256:key:` | key | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'hmacSha256:key:' on Digest class expects Binary, got I… |
| Digest class | `hmacSha512:key:` | input | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'hmacSha512:key:' on Digest class expects Binary, got I… |
| Digest class | `hmacSha512:key:` | key | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'hmacSha512:key:' on Digest class expects Binary, got I… |
| Digest class | `md5:` | input | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'md5:' on Digest class expects Binary, got Integer |
| Digest class | `sha256:` | input | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'sha256:' on Digest class expects Binary, got Integer |
| Digest class | `sha512:` | input | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'sha512:' on Digest class expects Binary, got Integer |
| Duration | `*` | scalar | `Number` | String "bad" | correct | call-site lowered |  | `#type_error` | Argument 1 of '*' on Duration expects Number, got String |
| Duration | `+` | other | `Duration` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '+' on Duration expects Duration, got Integer |
| Duration | `-` | other | `Duration` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '-' on Duration expects Duration, got Integer |
| Duration | `<` | other | `Duration` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '<' on Duration expects Duration, got Integer |
| Duration | `<=` | other | `Duration` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '<=' on Duration expects Duration, got Integer |
| Duration | `>` | other | `Duration` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '>' on Duration expects Duration, got Integer |
| Duration | `>=` | other | `Duration` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '>=' on Duration expects Duration, got Integer |
| Duration class | `days:` | n | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'days:' on Duration class expects Number, got String |
| Duration class | `fromString:` | str | `String \| Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromString:' on Duration class expects String \| Binar… |
| Duration class | `hours:` | n | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'hours:' on Duration class expects Number, got String |
| Duration class | `milliseconds:` | n | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'milliseconds:' on Duration class expects Number, got S… |
| Duration class | `minutes:` | n | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'minutes:' on Duration class expects Number, got String |
| Duration class | `seconds:` | n | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'seconds:' on Duration class expects Number, got String |
| False | `ifFalse:` | falseBlock | `Block(R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'ifFalse:' on False expects Block, got Integer |
| False | `ifFalse:ifTrue:` | falseBlock | `Block(R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'ifFalse:ifTrue:' on False expects Block, got Integer |
| False | `ifTrue:ifFalse:` | falseBlock | `Block(R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'ifTrue:ifFalse:' on False expects Block, got Integer |
| Float | `**` | other | `Number` | String "bad" | correct | call-site lowered |  | `#type_error` | Argument 1 of '**' on Float expects Number, got String |
| Float | `atan2:` | other | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'atan2:' on Float expects Number, got String |
| Float | `raisedTo:` | exponent | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'raisedTo:' on Float expects Number, got String |
| Float | `roundTo:` | quantum | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'roundTo:' on Float expects Number, got String |
| Float | `truncateTo:` | quantum | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'truncateTo:' on Float expects Number, got String |
| Integer | `%` | other | `Number` | String "bad" | correct | call-site lowered |  | `#type_error` | Argument 1 of '%' on Integer expects Number, got String |
| Integer | `**` | other | `Number` | String "bad" | correct | call-site lowered |  | `#type_error` | Argument 1 of '**' on Integer expects Number, got String |
| Integer | `bitAnd:` | other | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'bitAnd:' on Integer expects Integer, got String |
| Integer | `bitOr:` | other | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'bitOr:' on Integer expects Integer, got String |
| Integer | `bitShift:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'bitShift:' on Integer expects Integer, got String |
| Integer | `bitXor:` | other | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'bitXor:' on Integer expects Integer, got String |
| Integer | `div:` | other | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'div:' on Integer expects Integer, got String |
| Integer | `gcd:` | other | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'gcd:' on Integer expects Integer, got String |
| Integer | `lcm:` | other | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'lcm:' on Integer expects Integer, got String |
| Integer class | `parse:radix:` | text | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'parse:radix:' on Integer class expects Binary, got Int… |
| Integer class | `parse:radix:` | base | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'parse:radix:' on Integer class expects Integer, got St… |
| Integer | `raisedTo:` | exponent | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'raisedTo:' on Integer expects Number, got String |
| Integer | `roundTo:` | quantum | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'roundTo:' on Integer expects Number, got String |
| Integer | `timesRepeat:` | block | `Block(R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'timesRepeat:' on Integer expects Block, got Integer |
| Integer | `to:` | stop | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'to:' on Integer expects Integer, got String |
| Integer | `to:by:` | stop | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'to:by:' on Integer expects Integer, got String |
| Integer | `to:by:` | step | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'to:by:' on Integer expects Integer, got String |
| Integer | `to:by:do:` | block | `Block(Number, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 3 of 'to:by:do:' on Integer expects Block, got Integer |
| Integer | `to:do:` | block | `Block(Integer, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'to:do:' on Integer expects Block, got Integer |
| Integer | `truncateTo:` | quantum | `Number` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'truncateTo:' on Integer expects Number, got String |
| Interval | `at:` | index | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'at:' on Interval expects Integer, got String |
| Interval | `collect:` | block | `Block(Integer, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'collect:' on Interval expects Block, got Integer |
| Interval | `do:` | block | `Block(Integer, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:' on Interval expects Block, got Integer |
| Interval | `reject:` | block | `Block(Integer, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'reject:' on Interval expects Block, got Integer |
| Interval | `select:` | block | `Block(Integer, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'select:' on Interval expects Block, got Integer |
| Json class | `parse:` | jsonString | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'parse:' on Json class expects Binary, got Integer |
| List | `++` | other | `List(E)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '++' on List expects List, got Integer |
| List | `allSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'allSatisfy:' on List expects Block, got Integer |
| List | `anySatisfy:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'anySatisfy:' on List expects Block, got Integer |
| List | `at:` | index | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'at:' on List expects Integer, got String |
| List | `collect:` | block | `Block(E, R)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'collect:' on List expects Block, got Integer |
| List | `count:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'count:' on List expects Block, got Integer |
| List | `detect:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'detect:' on List expects Block, got Integer |
| List | `detect:ifNone:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'detect:ifNone:' on List expects Block, got Integer |
| List | `do:` | block | `Block(E, Object)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'do:' on List expects Block, got Integer |
| List | `drop:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'drop:' on List expects Integer, got String |
| List | `dropWhile:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'dropWhile:' on List expects Block, got Integer |
| List | `flatMap:` | block | `Block(E, List)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'flatMap:' on List expects Block, got Integer |
| List | `from:to:` | start | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'from:to:' on List expects Integer, got String |
| List | `from:to:` | end | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 2 of 'from:to:' on List expects Integer, got String |
| List | `groupBy:` | block | `Block(E, Object)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'groupBy:' on List expects Block, got Integer |
| List | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'inject:into:' on List expects Block, got Integer |
| List | `join:` | separator | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'join:' on List expects String, got Integer |
| List class | `new:` | elements | `List(E)` | Integer 42 | correct | callee-reachable | unchecked | `#type_error` | Argument 1 of 'new:' on List class expects Collection, got Integer |
| List | `partition:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'partition:' on List expects Block, got Integer |
| List | `reject:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'reject:' on List expects Block, got Integer |
| List | `select:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'select:' on List expects Block, got Integer |
| List | `sort:` | comparator | `Block(E, E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'sort:' on List expects Block, got Integer |
| List | `take:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'take:' on List expects Integer, got String |
| List | `takeWhile:` | block | `Block(E, Boolean)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'takeWhile:' on List expects Block, got Integer |
| List class | `withAll:` | list | `List(E)` | Integer 42 | correct | callee-reachable | unchecked | `#type_error` | Argument 1 of 'withAll:' on List class expects Collection, got Integer |
| List | `withoutDuplicatesBy:` | block | `Block(E, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'withoutDuplicatesBy:' on List expects Block, got Integ… |
| List | `zip:` | other | `List` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'zip:' on List expects List, got Integer |
| Object | `clearField:` | name | `Symbol` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'clearField:' on Integer expects Symbol, got Integer |
| Object | `error:` | message | `String` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'error:' on Integer expects String, got Integer |
| Object | `fieldAt:` | name | `Symbol` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'fieldAt:' on Integer expects Symbol, got Integer |
| Object | `fieldAt:put:` | name | `Symbol` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'fieldAt:put:' on Integer expects Symbol, got Integer |
| Object | `ifNil:ifNotNil:` | notNilBlock | `Block` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 2 of 'ifNil:ifNotNil:' on Integer expects Block, got Integer |
| Object | `ifNotNil:` | notNilBlock | `Block` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'ifNotNil:' on Integer expects Block, got Integer |
| Object | `ifNotNil:ifNil:` | notNilBlock | `Block` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'ifNotNil:ifNil:' on Integer expects Block, got Integer |
| Object | `perform:` | selector | `Symbol` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'perform:' on Integer expects Symbol, got Integer |
| Object | `perform:withArguments:` | selector | `Symbol` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'perform:withArguments:' on Integer expects Symbol, got… |
| Object | `perform:withArguments:` | args | `List` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 2 of 'perform:withArguments:' on Integer expects List, got I… |
| Regex class | `from:` | pattern | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'from:' on Regex class expects Binary, got Integer |
| Regex class | `from:options:` | pattern | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'from:options:' on Regex class expects Binary, got Inte… |
| Regex class | `from:options:` | opts | `List(RegexOption)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'from:options:' on Regex class expects List, got Integer |
| Result | `andThen:` | block | `Block(T, Result(R, E))` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'andThen:' on Result expects Block, got Integer |
| Result class | `fromTuple:` | tuple | `Tuple` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromTuple:' on Result class expects Tuple, got Integer |
| Result | `ifOk:ifError:` | okBlock | `Block(T, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'ifOk:ifError:' on Result expects Block, got Integer |
| Result | `map:` | block | `Block(T, R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'map:' on Result expects Block, got Integer |
| Result class | `tryDo:` | block | `Block(T)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'tryDo:' on Result class expects Block, got Integer |
| Set | `difference:` | other | `Set(E)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'difference:' on Set expects Set, got Integer |
| Set | `do:` | block | `Block(E, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:' on Set expects Block, got Integer |
| Set | `fromList:` | list | `List` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromList:' on Set expects List, got Integer |
| Set | `intersection:` | other | `Set(E)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'intersection:' on Set expects Set, got Integer |
| Set | `isSubsetOf:` | other | `Set(E)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'isSubsetOf:' on Set expects Set, got Integer |
| Set class | `new:` | elements | `List(E)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'new:' on Set class expects List, got Integer |
| Set | `union:` | other | `Set(E)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'union:' on Set expects Set, got Integer |
| Set class | `withAll:` | list | `List(E)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'withAll:' on Set class expects List, got Integer |
| String | `++` | other | `String` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '++' on String expects String, got Integer |
| String | `asIntegerRadix:` | radix | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'asIntegerRadix:' on String expects Integer, got String |
| String | `at:` | index | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'at:' on String expects Integer, got String |
| String | `collect:` | block | `Block(String, String)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'collect:' on String expects Block, got Integer |
| String | `do:` | block | `Block(String, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:' on String expects Block, got Integer |
| String | `drop:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'drop:' on String expects Integer, got String |
| String | `endsWith:` | suffix | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'endsWith:' on String expects Binary, got Integer |
| String class | `fromCodePoint:` | codePoint | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromCodePoint:' on String class expects Integer, got S… |
| String class | `fromCodePoints:` | list | `List` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromCodePoints:' on String class expects List, got Int… |
| String | `includesSubstring:` | substring | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'includesSubstring:' on String expects Binary, got Inte… |
| String | `indexOf:` | substring | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'indexOf:' on String expects Binary, got Integer |
| String | `matchesRegex:options:` | pattern | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'matchesRegex:options:' on String expects Binary, got I… |
| String | `matchesRegex:options:` | opts | `List(RegexOption)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'matchesRegex:options:' on String expects List, got Int… |
| String | `padLeft:` | width | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'padLeft:' on String expects Integer, got String |
| String | `padLeft:with:` | width | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'padLeft:with:' on String expects Integer, got String |
| String | `padLeft:with:` | char | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'padLeft:with:' on String expects String, got Integer |
| String | `padRight:` | width | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'padRight:' on String expects Integer, got String |
| String | `padRight:with:` | width | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'padRight:with:' on String expects Integer, got String |
| String | `padRight:with:` | char | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'padRight:with:' on String expects String, got Integer |
| String | `reject:` | block | `Block(String, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'reject:' on String expects Block, got Integer |
| String | `repeat:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'repeat:' on String expects Integer, got String |
| String | `replaceAll:with:` | old | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'replaceAll:with:' on String expects String, got Integer |
| String | `replaceAll:with:` | new | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'replaceAll:with:' on String expects String, got Integer |
| String | `replaceAllRegex:with:` | replacement | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'replaceAllRegex:with:' on String expects String, got I… |
| String | `replaceFirst:with:` | old | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'replaceFirst:with:' on String expects String, got Inte… |
| String | `replaceFirst:with:` | new | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'replaceFirst:with:' on String expects String, got Inte… |
| String | `replaceRegex:with:` | replacement | `String` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'replaceRegex:with:' on String expects String, got Inte… |
| String | `select:` | block | `Block(String, Boolean)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'select:' on String expects Block, got Integer |
| String | `split:` | separator | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'split:' on String expects Binary, got Integer |
| String | `splitOn:` | pattern | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'splitOn:' on String expects Binary, got Integer |
| String | `take:` | n | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'take:' on String expects Integer, got String |
| String class | `withAll:` | list | `List` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'withAll:' on String class expects List, got Integer |
| Time class | `monotonic:` | unit | `TimeUnit` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'monotonic:' on Time class expects TimeUnit, got Integer |
| Time class | `systemTime:` | unit | `TimeUnit` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'systemTime:' on Time class expects TimeUnit, got Integ… |
| True | `ifFalse:ifTrue:` | trueBlock | `Block(R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'ifFalse:ifTrue:' on True expects Block, got Integer |
| True | `ifTrue:` | trueBlock | `Block(R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'ifTrue:' on True expects Block, got Integer |
| True | `ifTrue:ifFalse:` | trueBlock | `Block(R)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'ifTrue:ifFalse:' on True expects Block, got Integer |
| Tuple | `at:` | index | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'at:' on Tuple expects Integer, got String |
| Tuple | `do:` | block | `Block(Object, Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'do:' on Tuple expects Block, got Integer |
| Tuple class | `new:` | elements | `List` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'new:' on Tuple class expects List, got Integer |
| Tuple | `unwrapOrElse:` | block | `Block(Object)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'unwrapOrElse:' on Tuple expects Block, got Integer |
| Tuple class | `withAll:` | list | `List` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'withAll:' on Tuple class expects List, got Integer |
| UndefinedObject | `ifNil:` | nilBlock | `Block(R)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'ifNil:' on UndefinedObject expects Block, got Integer |
| UndefinedObject | `ifNil:ifNotNil:` | nilBlock | `Block(R)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of 'ifNil:ifNotNil:' on UndefinedObject expects Block, got… |
| UndefinedObject | `ifNotNil:ifNil:` | nilBlock | `Block(R)` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 2 of 'ifNotNil:ifNil:' on UndefinedObject expects Block, got… |
| Uuid | `<` | other | `Uuid` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '<' on Uuid expects Uuid, got Integer |
| Uuid | `<=` | other | `Uuid` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '<=' on Uuid expects Uuid, got Integer |
| Uuid | `>` | other | `Uuid` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '>' on Uuid expects Uuid, got Integer |
| Uuid | `>=` | other | `Uuid` | Integer 42 | correct | call-site lowered |  | `#type_error` | Argument 1 of '>=' on Uuid expects Uuid, got Integer |
| Uuid class | `fromString:` | str | `String \| Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'fromString:' on Uuid class expects String \| Binary, g… |
| Uuid class | `isValid:` | str | `String \| Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'isValid:' on Uuid class expects String \| Binary, got … |

## Skipped

| Parameters | Reason | Classes |
|---:|---|---|
| 171 | workspace introspection | Inspector, SystemNavigation |
| 66 | starts processes | Actor, DynamicSupervisor, Parallel, Server, Supervisor |
| 53 | no clearly wrong value (Object / Dynamic / type variable) | Array, Bag, Binary, Block, Collection, DateTime, Dictionary, Duration, Json, List, Object, Queue, Regex, Result, Set, Tuple, Uuid, Value |
| 34 | class mutation | Behaviour, Protocol |
| 32 | file system | File, FileHandle |
| 29 | no safe fixture receiver | BindingsView, Bitstring, JsonMapping, ProtoObject, RetryPolicy |
| 29 | VM-global tables | Ets |
| 27 | selector suggests blocking / process / I/O behaviour | AnnouncementNavigation, Block, Collection, Exception, Integer, Number, OS, RetryPolicy, String |
| 26 | defines classes | ClassBuilder |
| 25 | supervision tree | SupervisionSpec, SupervisionTree |
| 21 | starts OS processes | ReactiveSubprocess, Subprocess |
| 19 | logging side effects | Logger |
| 18 | lazy stream (may not terminate) | Stream |
| 17 | global handlers | Telemetry |
| 16 | global announcer | Announcer, SystemAnnouncer |
| 16 | test framework | TestCase, TestRunner |
| 15 | internal (not user-callable) | JsonMapping, Object, ProcessNavigation, Result, RetryPolicy |
| 15 | workspace mutation | Workspace |
| 14 | VM tracing | Tracing |
| 12 | console I/O | Console, Transcript, TranscriptStream |
| 11 | timers / processes | Timer |
| 8 | process messaging | Pid, ReplyTo, TimeoutProxy |
| 7 | workspace / image access | Beamtalk |
| 7 | workspace change log | ChangeLog |
| 7 | OS / VM access (halt, getenv, ...) | System |
| 6 | mutates global VM state | PersistentTerm |
| 6 | mutates the process dictionary | ProcessDictionary |
| 6 | network | Tls |
| 4 | class-side method of a class not on the safe list | AnnouncementNavigation, JsonMapping, ProcessNavigation |
| 4 | VM-global resource | AtomicCounter |
| 4 | FFI to arbitrary modules | Erlang, ErlangModule |
| 4 | package access | Package |
| 4 | nondeterministic (also pure; skipped to keep re-runs identical) | Random |
| 3 | distribution | Node |
| 3 | no safe valid value for sibling parameter type TimeUnit | Time |
| 2 | workspace session | Session |
| 1 | program entry | Program |
| 1 | `,` cannot be written as a send in source (parse error) | String |

<!-- END GENERATED (report.py) -->

## BT-6187 reconciliation (44 methods versus 40 probe rows)

The ADR 0160 figures count different things: **40 is rows** (one per typed parameter) and **44 is methods**. The generated table above is the join:

* The 40 raw `Block` rows belong to **39 distinct methods**: `Dictionary at:ifPresent:ifAbsent:` has two `Block` parameters and so two rows.
* Two more methods take a `Block` in the BT-6187 classes and have **no row because the probe skips them** (`SKIP_SELECTOR` matches `^ensure` and `^on:do:`): `Block ensure:` and `Block on:do:`. Both show `{badfun, 42}` today (ADR 0160 decision 2a), so they belong to BT-6187. That makes 41.
* The other 3 of the 44 cannot be named from this repository: the BT-6187 list is in Linear. The candidates that fit "non-block where a block is expected" and are not raw rows are the 10 `does_not_understand` methods listed above (a non-block reaches `value`/`value:`: structured, but the message names an internal selector). BT-6187's author should match its list against that group; whichever 3 it holds are the remainder. The 4 "accepted" methods and the 9 that already raise `type_error` are not extras: the first are lazy or unused parameters (exempt, Rule A or `unchecked`), the second need only the new wording.

## Ratchets (BT-6209)

The probe is not run in CI, so its cases also feed two generated BUnit files that are (`scripts/probes/stdlib_bad_args/ratchet.py`, committed case list `ratchet-baseline.json`):

* `stdlib/test/stdlib_arg_ratchet_wrong_value_test.bt`: every row that raises `type_error` today (173) keeps doing so, and a row already in the decision 4 wording keeps it. A class PR that moves a row to `type_error` adds it by running `just arg-ratchet-capture`; `capture` refuses to write a baseline in which a `type_error` row moved away.
* `stdlib/test/stdlib_arg_ratchet_valid_value_test.bt`: a `Binary` for `String`, an `Array`/`Interval`/`Set` for `List`, a user numeric type with the ADR 0116 hooks (`ArgRatchetNumber`) for `Number`, and a tagged map (`ArgRatchetRecord`, a `Value`) for `Dictionary` keep returning what they return today, for every probed parameter of those declared types. A user object implementing `value` (`ArgRatchetThunk`) for `Block` is the one expected-to-change case: it is pinned to today's outcome (labelled `EXPECTED TO CHANGE`) until the method's class is on `argument_guard_classes.txt`, then to `type_error`.
* `just lint-arg-ratchet` (CI) fails if the baseline is not the case list `signatures.py` derives from `stdlib/src`, or if either test file differs from what `ratchet.py generate` writes. A class joining the allowlist therefore forces `just gen-arg-ratchet`, which flips that class's `Block` rows from today's outcome to `type_error`.


## Answers to the owner questions (recommendations)

**1. Generate guards from the declared types?** Yes, for the types a BIF can test: `Integer`, `Number`, `Float`, `String`/`Binary`, `Symbol`, `Boolean`, `Character`, `List`, `Dictionary`, `Tuple`, and `Block` with its arity (`is_function(F, N)`). Generic parameters (`Block(E, R)`, `List(E)`) are checked at their outer shape only. Evidence: 65 of 340 probed parameters reach Erlang with no guard, 50 are accepted, and the 143 that already have a good error all use one shape, so one generator can emit it. Types that no BIF can test (`Object`, `Dynamic`, type variables, protocols) generate nothing.

**2. Where?** In the callee, not at the call site. The probe sends to receivers of unknown class through untyped variables, and a call-site check cannot see the callee's signature there (nor under `perform:`). The check has to run when the primitive is entered. I did not read the primitive codegen to pick between a compiler-emitted check in the compiled stdlib class module's primitive stub and generated Erlang guard clauses; the first covers `self delegate` methods and keeps one rule in one place, the second leaves direct Erlang callers checked too. Either way the compiler can drop the check where the type checker has already proved the argument type.

**3. One wording.** The statically reported wording already exists: `Argument N of 'sel' on Class expects Declared, got Actual`. Use it at run time too, kind `type_error`, with the selector the user called (25 of today's `Type error in '…' on …` messages quote an Erlang helper name such as `from_bytes`). The dominant wording today, `Type error in '<sel>' on <Class>`, says nothing about which argument or type, and carries the detail only in the hint. Changing it alters 143+ messages, so it needs the owner's decision and an update to every test that asserts the old text.

**4. Cost.** Micro-benchmark (`bench_guard.escript`, 20M calls per variant, best of 7, two runs, OTP JIT; no Beamtalk dispatch included):

| Primitive | Bare | Inline guard (`is_number(B)` / `is_integer(N), N >= 1`) | Guard in a separate non-inlined function |
|---|---:|---:|---:|
| `Integer +` | 1.5 ns | +0.15 ns (run 1: −0.12) | +0.9 to +1.3 ns |
| `List at:` | 17 ns | −0.1 ns (run 1: −1.9) | +9.5 to +12 ns |

An inline guard clause costs nothing measurable (within ±2 ns run-to-run noise, and `lists:nth` dominates `at:`). The out-of-line helper is the expensive shape, so generated checks must be inline guards, not calls. I do not know why `at:` pays about 10 ns for the call; I did not investigate. Exemptions: none needed on this evidence for BIF-testable types. Equality and the other any-type operations have nothing to check. A real send adds dispatch cost the benchmark leaves out, so the relative overhead is smaller than the figures above, but I did not measure it.

**5. Hand-written guards: at once or per class?** Per class. Each class gets its generated guard and a conformance test (the probe is the test: no row for that class may be raw or accepted), then its hand-written `raise_type_error` calls go. Doing it at once changes every message in one release; per class keeps each change reviewable. Until a class is converted, a consistency lint can run the probe on it.
