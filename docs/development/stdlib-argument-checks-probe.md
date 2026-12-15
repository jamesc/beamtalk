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

<!-- BEGIN GENERATED (report.py) -->

## Counts

Typed parameters probed: **343** (of 1082 typed parameters in `stdlib/src`).

| Outcome | Count |
|---|---:|
| Correct: a `type_error` in the reference wording `Argument N of '<sel>' on <Class> expects <Type>, got <Type>` (ADR 0160 decision 4) | 138 |
| Structured error, any other wording | 110 |
| &nbsp;&nbsp;of which a `type_error` in the old wording `Type error in '<sel>' on <Class>` (re-worded by the class PRs) | 33 |
| Raw Erlang error (surfaces wrapped, with the Erlang reason and a generic message) | 46 |
| Silently accepted (a result came back) | 49 |
| Probe crashed / hung the node | 0 |
| Skipped (parameters) | 739 |

The reference wording is pinned to ADR 0160 decision 4 (`Argument N of '<sel>' on <Class> expects <Type>, got <Type>`), not to the most common wording. It is now also the most common one: 138 of the 248 structured errors; every other wording counts as "other wording" until a class PR re-words it.

### Coverage split and exemptions

*callee-reachable*: the check can live in the method's own prologue (dispatch, `perform:`, Erlang callers). *call-site lowered*: the send is lowered inline and never reaches a callee, so a call-site emitter has to carry the check (ADR 0160 decision 2a; the table is `coverage.py`). *Exempt*: the parameter is named by an `@unchecked(param)` marker or starts with `_` (Rule A), so no check is generated for it and its row is expected to stay as it is.

| Outcome | callee-reachable | call-site lowered | Exempt (of both) |
|---|---:|---:|---:|
| correct | 118 | 20 | 0 |
| inconsistent | 70 | 40 | 37 |
| raw | 18 | 28 | 1 |
| accepted | 23 | 26 | 27 |
| crash | 0 | 0 | 0 |
| **all** | 229 | 114 | 65 |

## Raw Erlang errors a user can reach

`Exception>>reason` carries the Erlang term for each. Grouped by reason; every row is one (class, selector, parameter).

### `function_clause` — 26

Surfaces as: `#internal_error` “internal error (function_clause) - this is a bug in Beamtalk” ×26

| Class | Selector | Parameter | Declared | Passed |
|---|---|---|---|---|
| Collection | `do:` | _block | `Block(E, Object)` | Integer 42 |
| Collection | `collect:` | block | `Block(E, R)` | Integer 42 |
| Collection | `select:` | block | `Block(E, Boolean)` | Integer 42 |
| Collection | `anySatisfy:` | block | `Block(E, Boolean)` | Integer 42 |
| Collection | `allSatisfy:` | block | `Block(E, Boolean)` | Integer 42 |
| Collection | `noneSatisfy:` | block | `Block(E, Boolean)` | Integer 42 |
| Collection | `count:` | block | `Block(E, Boolean)` | Integer 42 |
| Dictionary | `at:ifAbsent:` | block | `Block(T)` | Integer 42 |
| Dictionary | `at:ifPresent:` | block | `Block(V, R)` | Integer 42 |
| Dictionary | `at:ifPresent:ifAbsent:` | presentBlock | `Block(V, R)` | Integer 42 |
| Dictionary | `at:ifPresent:ifAbsent:` | absentBlock | `Block(T)` | Integer 42 |
| Dictionary | `do:` | block | `Block(V, Object)` | Integer 42 |
| Dictionary | `doWithKey:` | block | `Block(K, V, Object)` | Integer 42 |
| Dictionary | `keysAndValuesDo:` | block | `Block(K, V, Object)` | Integer 42 |
| Interval | `collect:` | block | `Block(Integer, R)` | Integer 42 |
| Interval | `select:` | block | `Block(Integer, Boolean)` | Integer 42 |
| List | `do:` | block | `Block(E, Object)` | Integer 42 |
| List | `collect:` | block | `Block(E, R)` | Integer 42 |
| List | `select:` | block | `Block(E, Boolean)` | Integer 42 |
| List | `flatMap:` | block | `Block(E, List)` | Integer 42 |
| List | `count:` | block | `Block(E, Boolean)` | Integer 42 |
| List | `anySatisfy:` | block | `Block(E, Boolean)` | Integer 42 |
| List | `allSatisfy:` | block | `Block(E, Boolean)` | Integer 42 |
| List | `takeWhile:` | block | `Block(E, Boolean)` | Integer 42 |
| List | `dropWhile:` | block | `Block(E, Boolean)` | Integer 42 |
| Tuple | `do:` | block | `Block(Object, Object)` | Integer 42 |

### `badfun` — 12

Surfaces as: `#runtime_error` “{badfun,42}” ×12

| Class | Selector | Parameter | Declared | Passed |
|---|---|---|---|---|
| Array | `inject:into:` | block | `Block(A, E, A)` | Integer 42 |
| Collection | `inject:into:` | block | `Block(A, E, A)` | Integer 42 |
| Collection | `reject:` | block | `Block(E, Boolean)` | Integer 42 |
| Interval | `reject:` | block | `Block(Integer, Boolean)` | Integer 42 |
| List | `reject:` | block | `Block(E, Boolean)` | Integer 42 |
| List | `inject:into:` | block | `Block(A, E, A)` | Integer 42 |
| Object | `ifNotNil:` | notNilBlock | `Block` | Integer 42 |
| Object | `ifNil:ifNotNil:` | notNilBlock | `Block` | Integer 42 |
| Object | `ifNotNil:ifNil:` | notNilBlock | `Block` | Integer 42 |
| UndefinedObject | `ifNil:` | nilBlock | `Block(R)` | Integer 42 |
| UndefinedObject | `ifNil:ifNotNil:` | nilBlock | `Block(R)` | Integer 42 |
| UndefinedObject | `ifNotNil:ifNil:` | nilBlock | `Block(R)` | Integer 42 |

### `badarg` — 5

Surfaces as: `#argument_error` “invalid argument” ×5

| Class | Selector | Parameter | Declared | Passed |
|---|---|---|---|---|
| Block | `valueWithArguments:` | args | `List` | Integer 42 |
| Object | `perform:` | selector | `Symbol` | Integer 42 |
| Object | `perform:withArguments:` | selector | `Symbol` | Integer 42 |
| Tuple class | `withAll:` | list | `List` | Integer 42 |
| Tuple class | `new:` | elements | `List` | Integer 42 |

### `case_clause` — 2

Surfaces as: `#internal_error` “internal error (case_clause) - this is a bug in Beamtalk” ×2

| Class | Selector | Parameter | Declared | Passed |
|---|---|---|---|---|
| Block | `whileTrue:` | bodyBlock | `Block(R)` | Integer 42 |
| Block | `whileFalse:` | bodyBlock | `Block(R)` | Integer 42 |

### `badmap` — 1

Surfaces as: `#type_error` “expected a Dictionary but got a non-map value” ×1

| Class | Selector | Parameter | Declared | Passed |
|---|---|---|---|---|
| Dictionary | `merge:` | other | `Dictionary(K, V)` | Integer 42 |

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
| Boolean | `xor:` | other | `Boolean` | Integer 42 | Integer | `false` |
| Character | `=:=` | other | `Character` | Integer 42 | False | `$a` |
| Character | `=/=` | other | `Character` | Integer 42 | True | `$a` |
| Character | `/=` | other | `Character` | Integer 42 | True | `$a` |
| Character | `<` | other | `Character` | Integer 42 | False | `$a` |
| Character | `>` | other | `Character` | Integer 42 | True | `$a` |
| Character | `<=` | other | `Character` | Integer 42 | False | `$a` |
| Character | `>=` | other | `Character` | Integer 42 | True | `$a` |
| Collection class | `withAll:` | list | `List(E)` | Integer 42 | Integer | `Collection` |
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
| List class | `withAll:` | list | `List(E)` | Integer 42 | Integer | `List` |
| List class | `new:` | elements | `List(E)` | Integer 42 | Integer | `List` |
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
| 72 | `#type_error` | `<Class> 1 of '<sel>' on <Class> expects <Class>, got <Class>` | Binary `do:` | Argument 1 of 'do:' on Binary expects Block, got Integer |
| 60 | `#does_not_understand` | `<Class> does not understand '<sel>'` | Bag `withAll:` | Integer does not understand 'do:' |
| 33 | `#type_error` | `<Class> error in '<sel>' on <Class>` | Array `withAll:` | Type error in 'withAll:' on Array |
| 30 | `#type_error` | `<Class> 1 of '<sel>' on <Class> class expects <Class>, got <Class>` | Binary `deserialize:` | Argument 1 of 'deserialize:' on Binary class expects Binary, got Integer |
| 10 | `#type_error` | `<Class> 2 of '<sel>' on <Class> expects <Class>, got <Class>` | Binary `part:size:` | Argument 2 of 'part:size:' on Binary expects Integer, got String |
| 7 | `#type_error` | `<Class> 2 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:` | Argument 2 of 'year:month:day:' on DateTime class expects Integer, got String |
| 6 | `#type_error` | `<Class> 1 of '<sel>' on <Class> class expects <Class> \| <Class>, got <Class>` | Binary `withAll:` | Argument 1 of 'withAll:' on Binary class expects List \| Binary, got Integer |
| 3 | `#type_error` | `<Class> 3 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:` | Argument 3 of 'year:month:day:' on DateTime class expects Integer, got String |
| 3 | `#immutable_value` | `<Class> call '<sel>' on <Class> (immutable value)` | Object `fieldAt:` | Cannot call 'fieldAt:' on Integer (immutable value) |
| 2 | `#type_error` | `<Class>>><: cannot order a <Class> against <Class>` | Bag `add:withCount:` | String>><: cannot order a String against Integer |
| 2 | `#type_error` | `<Class>>>>: cannot order a <Class> against <Class>` | Collection `parallelCollect:maxConcurrency:` | String>>>: cannot order a String against Integer |
| 2 | `#type_error` | `<Class> 4 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:hour:minute:second:` | Argument 4 of 'year:month:day:hour:minute:second:' on DateTime class expects In… |
| 2 | `#type_error` | `<Class> 5 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:hour:minute:second:` | Argument 5 of 'year:month:day:hour:minute:second:' on DateTime class expects In… |
| 2 | `#type_error` | `<Class> 6 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:hour:minute:second:` | Argument 6 of 'year:month:day:hour:minute:second:' on DateTime class expects In… |
| 2 | `#type_error` | `<Class> limit must be a number` | Integer `to:do:` | Interval limit must be a number |
| 2 | `#type_error` | `<Class>>>>=: cannot order a <Class> against <Class>` | Interval `at:` | String>>>=: cannot order a String against Integer |
| 1 | `#type_error` | `<Class> 7 of '<sel>' on <Class> class expects <Class>, got <Class>` | DateTime `year:month:day:hour:minute:second:offsetMinutes:` | Argument 7 of 'year:month:day:hour:minute:second:offsetMinutes:' on DateTime cl… |
| 1 | `#type_error` | `<Class> 2 of '<sel>' on <Class> class expects <Class> \| <Class>, got <Class>` | DateTime `parse:format:` | Argument 2 of 'parse:format:' on DateTime class expects String \| Binary, got I… |
| 1 | `#type_error` | `<Class> 1 of '<sel>' on <Class> expects <Class> \| <Class>, got <Class>` | DateTime `format:` | Argument 1 of 'format:' on DateTime expects String \| Binary, got Integer |
| 1 | `#type_error` | `<Class> step must be a number` | Integer `to:by:do:` | Interval step must be a number |
| 1 | `#type_error` | `<Class> 3 of '<sel>' on <Class> expects <Class>, got <Class>` | Integer `to:by:do:` | Argument 3 of 'to:by:do:' on Integer expects Block, got Integer |
| 1 | `#runtime_error` | `{bad_generator,42}` | List `++` | {bad_generator,42} |
| 1 | `#user_error` | `42` | Object `error:` | 42 |
| 1 | `#type_error` | `tryDo: expected a zero-arity block, got: 42` | Result `tryDo:` | tryDo: expected a zero-arity block, got: 42 |
| 1 | `#type_error` | `fromTuple: expected an {ok, <Class>} or {error, <Class>} tuple, got: 42` | Result `fromTuple:` | fromTuple: expected an {ok, Value} or {error, Reason} tuple, got: 42 |
| 1 | `#type_error` | `<Class>>><=: cannot order a <Class> against <Class>` | Symbol `<=` | Symbol>><=: cannot order a Symbol against Integer |

Raw Erlang errors surface with these messages:

| Count | Kind | Message |
|---:|---|---|
| 26 | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk |
| 12 | `#runtime_error` | {badfun,42} |
| 5 | `#argument_error` | invalid argument |
| 2 | `#internal_error` | internal error (case_clause) - this is a bug in Beamtalk |
| 1 | `#type_error` | expected a Dictionary but got a non-map value |

In 3 of the 33 `Type error in '…' on …` messages the quoted selector is not the selector the user called (it is the Erlang helper name, e.g. `from_bytes`, `string_to_binary`):

| Class | Called | Message says |
|---|---|---|
| Array | `new:` | `withAll:` |
| Set | `withAll:` | `fromList:` |
| Set | `new:` | `fromList:` |

## BT-6187 reconciliation: methods versus probe rows

The ADR counts 44 methods and 40 raw probe rows. The probe has **40 raw rows** for a `Block` parameter in these classes (Array, Block, Collection, Dictionary, Interval, List, Object, Tuple, UndefinedObject), and they belong to **39 distinct methods**: `Dictionary at:ifPresent:ifAbsent:` has two `Block` parameters and two raw rows. Every other group below is a method that takes a `Block` in the same classes but has no raw row.

| Group | Methods | Meaning |
|---|---:|---|
| raw | 39 | a raw Erlang error today (the 40 rows) |
| not probed | 2 | skipped by the probe, so no row (`Block ensure:` and `Block on:do:` show `{badfun, 42}`, ADR 0160 decision 2a) |
| does_not_understand | 10 | a non-block reaches `value`: structured, but names the internal selector (counted as wording-inconsistent) |
| accepted | 4 | the argument is not evaluated on the probed path (lazy or unused `_` parameter) |
| type_error | 9 | already a `type_error` (wording only) |

**not probed** (2): Block `ensure:`, Block `on:do:`

**does_not_understand** (10): Collection `do:separatedBy:`, Collection `eachWithIndex:`, Collection `parallelCollect:`, Collection `parallelCollect:maxConcurrency:`, Dictionary `collect:`, Dictionary `reject:`, Dictionary `select:`, Interval `do:`, List `withoutDuplicatesBy:`, Tuple `unwrapOrElse:`

**accepted** (4): Collection `detect:ifNone:`, List `detect:ifNone:`, Object `ifNil:`, UndefinedObject `ifNotNil:`


## Full table

Receiver is the fixture in `probe.py` (`FIXTURES_INSTANCE`; class-side methods use the class). `Kind`/message are what `on: Exception do:` sees.

| Class | Selector | Parameter | Declared | Passed | Outcome | Coverage | Exempt | Kind | Message / reason |
|---|---|---|---|---|---|---|---|---|---|
| Array | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | raw | callee-reachable |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Block | `valueWithArguments:` | args | `List` | Integer 42 | raw | call-site lowered |  | `#argument_error` | invalid argument — reason `#badarg` |
| Block | `whileFalse:` | bodyBlock | `Block(R)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (case_clause) - this is a bug in Beamtalk — reason `{#case_clause, 1}` |
| Block | `whileTrue:` | bodyBlock | `Block(R)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (case_clause) - this is a bug in Beamtalk — reason `{#case_clause, 1}` |
| Collection | `allSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `anySatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `collect:` | block | `Block(E, R)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `count:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `do:` | _block | `Block(E, Object)` | Integer 42 | raw | call-site lowered | unused (_) | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | raw | callee-reachable |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Collection | `noneSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `reject:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Collection | `select:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `at:ifAbsent:` | block | `Block(T)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `at:ifPresent:` | block | `Block(V, R)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `at:ifPresent:ifAbsent:` | presentBlock | `Block(V, R)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `at:ifPresent:ifAbsent:` | absentBlock | `Block(T)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `do:` | block | `Block(V, Object)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `doWithKey:` | block | `Block(K, V, Object)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `keysAndValuesDo:` | block | `Block(K, V, Object)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `merge:` | other | `Dictionary(K, V)` | Integer 42 | raw | callee-reachable |  | `#type_error` | expected a Dictionary but got a non-map value — reason `{#badmap, 42}` |
| Interval | `collect:` | block | `Block(Integer, R)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Interval | `reject:` | block | `Block(Integer, Boolean)` | Integer 42 | raw | callee-reachable |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Interval | `select:` | block | `Block(Integer, Boolean)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `allSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `anySatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `collect:` | block | `Block(E, R)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `count:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `do:` | block | `Block(E, Object)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `dropWhile:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `flatMap:` | block | `Block(E, List)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | raw | callee-reachable |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| List | `reject:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| List | `select:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `takeWhile:` | block | `Block(E, Boolean)` | Integer 42 | raw | call-site lowered |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Object | `ifNil:ifNotNil:` | notNilBlock | `Block` | Integer 42 | raw | call-site lowered |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Object | `ifNotNil:` | notNilBlock | `Block` | Integer 42 | raw | call-site lowered |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Object | `ifNotNil:ifNil:` | notNilBlock | `Block` | Integer 42 | raw | call-site lowered |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Object | `perform:` | selector | `Symbol` | Integer 42 | raw | call-site lowered |  | `#argument_error` | invalid argument — reason `#badarg` |
| Object | `perform:withArguments:` | selector | `Symbol` | Integer 42 | raw | call-site lowered |  | `#argument_error` | invalid argument — reason `#badarg` |
| Tuple | `do:` | block | `Block(Object, Object)` | Integer 42 | raw | callee-reachable |  | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Tuple class | `new:` | elements | `List` | Integer 42 | raw | callee-reachable |  | `#argument_error` | invalid argument — reason `#badarg` |
| Tuple class | `withAll:` | list | `List` | Integer 42 | raw | callee-reachable |  | `#argument_error` | invalid argument — reason `#badarg` |
| UndefinedObject | `ifNil:` | nilBlock | `Block(R)` | Integer 42 | raw | call-site lowered |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| UndefinedObject | `ifNil:ifNotNil:` | nilBlock | `Block(R)` | Integer 42 | raw | call-site lowered |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| UndefinedObject | `ifNotNil:ifNil:` | nilBlock | `Block(R)` | Integer 42 | raw | call-site lowered |  | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Boolean | `and:` | aBlock | `Block(Boolean)` | Integer 42 | accepted | callee-reachable |  |  | result: False |
| Boolean | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: True |
| Boolean | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Boolean | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Boolean | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: False |
| Boolean | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Boolean | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Boolean | `or:` | aBlock | `Block(Boolean)` | Integer 42 | accepted | callee-reachable |  |  | result: True |
| Boolean | `xor:` | other | `Boolean` | Integer 42 | accepted | callee-reachable |  |  | result: Integer |
| Character | `/=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: True |
| Character | `<` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: False |
| Character | `<=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: False |
| Character | `=/=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: True |
| Character | `=:=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: False |
| Character | `>` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: True |
| Character | `>=` | other | `Character` | Integer 42 | accepted | call-site lowered |  |  | result: True |
| Collection | `detect:ifNone:` | noneBlock | `Block(T)` | Integer 42 | accepted | call-site lowered |  |  | result: Integer |
| Collection class | `withAll:` | list | `List(E)` | Integer 42 | accepted | callee-reachable |  |  | result: Integer |
| False | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| False | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: False |
| False | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| Float | `/=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: True |
| Float | `=/=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: True |
| Float | `=:=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: False |
| Integer | `/=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: True |
| Integer | `=/=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: True |
| Integer | `=:=` | other | `Number` | String "bad" | accepted | call-site lowered | unchecked |  | result: False |
| List | `detect:ifNone:` | default | `Block(T)` | Integer 42 | accepted | call-site lowered |  |  | result: Integer |
| List class | `new:` | elements | `List(E)` | Integer 42 | accepted | callee-reachable |  |  | result: Integer |
| List class | `withAll:` | list | `List(E)` | Integer 42 | accepted | callee-reachable |  |  | result: Integer |
| Object | `hasField:` | name | `Symbol` | Integer 42 | accepted | call-site lowered |  |  | result: False |
| Object | `ifNil:` | _nilBlock | `Block(R)` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| Object | `ifNil:ifNotNil:` | _nilBlock | `Block` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| Object | `ifNotNil:ifNil:` | _nilBlock | `Block` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| Object | `isKindOf:` | aClass | `Behaviour` | Integer 42 | accepted | callee-reachable |  |  | result: False |
| Object | `respondsTo:` | selector | `Symbol` | Integer 42 | accepted | call-site lowered |  |  | result: False |
| Result | `ifError:` | block | `Block(E, Object)` | Integer 42 | accepted | callee-reachable |  |  | result: Result |
| Result | `ifOk:ifError:` | errorBlock | `Block(E, R)` | Integer 42 | accepted | callee-reachable |  |  | result: Integer |
| Result | `mapError:` | block | `Block(E, F)` | Integer 42 | accepted | callee-reachable |  |  | result: Result |
| Result | `valueOrDo:` | block | `Block(E, T)` | Integer 42 | accepted | callee-reachable |  |  | result: Integer |
| Symbol | `/=` | other | `Symbol` | Integer 42 | accepted | call-site lowered | unchecked |  | result: True |
| Symbol | `=/=` | other | `Symbol` | Integer 42 | accepted | call-site lowered | unchecked |  | result: True |
| Symbol | `=:=` | other | `Symbol` | Integer 42 | accepted | call-site lowered | unchecked |  | result: False |
| True | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: True |
| True | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| True | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted | callee-reachable | unused (_) |  | result: Integer |
| UndefinedObject | `ifNil:ifNotNil:` | _notNilBlock | `Block(R)` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| UndefinedObject | `ifNotNil:` | _notNilBlock | `Block` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: UndefinedObject |
| UndefinedObject | `ifNotNil:ifNil:` | _notNilBlock | `Block(R)` | Integer 42 | accepted | call-site lowered | unused (_) |  | result: Integer |
| Array | `at:` | index | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'at:' on Array |
| Array | `at:put:` | index | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'at:put:' on Array |
| Array | `collect:` | block | `Block(E, R)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'collect:' on Array |
| Array | `do:` | block | `Block(E, Object)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'do:' on Array |
| Array | `drop:` | n | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'drop:' on Array |
| Array class | `new:` | elements | `List(E)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'withAll:' on Array |
| Array | `select:` | block | `Block(E, Boolean)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'select:' on Array |
| Array | `sort:` | comparator | `Block(E, E, Boolean)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'sort:' on Array |
| Array | `take:` | n | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'take:' on Array |
| Array class | `withAll:` | list | `List(E)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'withAll:' on Array |
| Bag | `add:withCount:` | n | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | String>><: cannot order a String against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Bag | `do:` | block | `Block(E, Object)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Bag class | `withAll:` | list | `List(E)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'do:' |
| Boolean | `and:` | aBlock | `Block(Boolean)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable | unused (_) | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable | unused (_) | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable | unused (_) | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable | unused (_) | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable | unused (_) | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable | unused (_) | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `or:` | aBlock | `Block(Boolean)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `xor:` | other | `Boolean` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'not' |
| Collection | `detect:` | block | `Block(E, Boolean)` | Integer 42 | inconsistent | call-site lowered |  | `#type_error` | Type error in 'detect:' on List |
| Collection | `detect:ifNone:` | block | `Block(E, Boolean)` | Integer 42 | inconsistent | call-site lowered |  | `#type_error` | Type error in 'detect:ifNone:' on List |
| Collection | `do:separatedBy:` | block | `Block(E, Object)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Collection | `do:separatedBy:` | separatorBlock | `Block(Object)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
| Collection | `eachWithIndex:` | block | `Block(E, Integer, Object)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:value:' |
| Collection | `parallelCollect:` | block | `Block(E, R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Collection | `parallelCollect:maxConcurrency:` | block | `Block(E, R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Collection | `parallelCollect:maxConcurrency:` | maxConcurrency | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | String>>>: cannot order a String against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Dictionary | `collect:` | block | `Block(V, R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Dictionary | `reject:` | block | `Block(V, Boolean)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Dictionary | `select:` | block | `Block(V, Boolean)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| False | `ifFalse:` | falseBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
| False | `ifFalse:ifTrue:` | falseBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
| False | `ifTrue:ifFalse:` | falseBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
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
| Interval | `at:` | index | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | String>>>=: cannot order a String against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Interval | `do:` | block | `Block(Integer, Object)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| List | `++` | other | `List(E)` | Integer 42 | inconsistent | call-site lowered |  | `#runtime_error` | {bad_generator,42} — reason `{#bad_generator, 42}` |
| List | `at:` | index | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'at:' on List |
| List | `detect:` | block | `Block(E, Boolean)` | Integer 42 | inconsistent | call-site lowered |  | `#type_error` | Type error in 'detect:' on List |
| List | `detect:ifNone:` | block | `Block(E, Boolean)` | Integer 42 | inconsistent | call-site lowered |  | `#type_error` | Type error in 'detect:ifNone:' on List |
| List | `drop:` | n | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'drop:' on List |
| List | `from:to:` | start | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'from:to:' on List |
| List | `from:to:` | end | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'from:to:' on List |
| List | `groupBy:` | block | `Block(E, Object)` | Integer 42 | inconsistent | call-site lowered |  | `#type_error` | Type error in 'groupBy:' on List |
| List | `join:` | separator | `String` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'join:' on String |
| List | `partition:` | block | `Block(E, Boolean)` | Integer 42 | inconsistent | call-site lowered |  | `#type_error` | Type error in 'partition:' on List |
| List | `sort:` | comparator | `Block(E, E, Boolean)` | Integer 42 | inconsistent | call-site lowered |  | `#type_error` | Type error in 'sort:' on List |
| List | `take:` | n | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'take:' on List |
| List | `withoutDuplicatesBy:` | block | `Block(E, Object)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| List | `zip:` | other | `List` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'zip:' on List |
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
| Object | `clearField:` | name | `Symbol` | Integer 42 | inconsistent | call-site lowered |  | `#immutable_value` | Cannot call 'clearField:' on Integer (immutable value) |
| Object | `error:` | message | `String` | Integer 42 | inconsistent | call-site lowered |  | `#user_error` | 42 |
| Object | `fieldAt:` | name | `Symbol` | Integer 42 | inconsistent | call-site lowered |  | `#immutable_value` | Cannot call 'fieldAt:' on Integer (immutable value) |
| Object | `fieldAt:put:` | name | `Symbol` | Integer 42 | inconsistent | callee-reachable |  | `#immutable_value` | Cannot call 'fieldAt:put:' on Integer (immutable value) |
| Object | `perform:withArguments:` | args | `List` | Integer 42 | inconsistent | call-site lowered |  | `#does_not_understand` | Integer does not understand 'a' |
| Result | `andThen:` | block | `Block(T, Result(R, E))` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Result class | `fromTuple:` | tuple | `Tuple` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | fromTuple: expected an {ok, Value} or {error, Reason} tuple, got: 42 |
| Result | `ifOk:ifError:` | okBlock | `Block(T, R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Result | `map:` | block | `Block(T, R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value:' |
| Result class | `tryDo:` | block | `Block(T)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | tryDo: expected a zero-arity block, got: 42 |
| Set | `difference:` | other | `Set(E)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'difference:' on Set |
| Set | `do:` | block | `Block(E, Object)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'do:' on Set |
| Set | `fromList:` | list | `List` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'fromList:' on Set |
| Set | `intersection:` | other | `Set(E)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'intersection:' on Set |
| Set | `isSubsetOf:` | other | `Set(E)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'isSubsetOf:' on Set |
| Set class | `new:` | elements | `List(E)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'fromList:' on Set |
| Set | `union:` | other | `Set(E)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'union:' on Set |
| Set class | `withAll:` | list | `List(E)` | Integer 42 | inconsistent | callee-reachable |  | `#type_error` | Type error in 'fromList:' on Set |
| Symbol | `<` | other | `Symbol` | Integer 42 | inconsistent | call-site lowered | unchecked | `#type_error` | Symbol>><: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `<=` | other | `Symbol` | Integer 42 | inconsistent | call-site lowered | unchecked | `#type_error` | Symbol>><=: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `>` | other | `Symbol` | Integer 42 | inconsistent | call-site lowered | unchecked | `#type_error` | Symbol>>>: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `>=` | other | `Symbol` | Integer 42 | inconsistent | call-site lowered | unchecked | `#type_error` | Symbol>>>=: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| True | `ifFalse:ifTrue:` | trueBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
| True | `ifTrue:` | trueBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
| True | `ifTrue:ifFalse:` | trueBlock | `Block(R)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
| Tuple | `at:` | index | `Integer` | String "bad" | inconsistent | callee-reachable |  | `#type_error` | Type error in 'at:' on Tuple |
| Tuple | `unwrapOrElse:` | block | `Block(Object)` | Integer 42 | inconsistent | callee-reachable |  | `#does_not_understand` | Integer does not understand 'value' |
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
| Character class | `value:` | codepoint | `Integer` | String "bad" | correct | callee-reachable |  | `#type_error` | Argument 1 of 'value:' on Character class expects Integer, got String |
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
| Json class | `parse:` | jsonString | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'parse:' on Json class expects Binary, got Integer |
| Regex class | `from:` | pattern | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'from:' on Regex class expects Binary, got Integer |
| Regex class | `from:options:` | pattern | `Binary` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 1 of 'from:options:' on Regex class expects Binary, got Inte… |
| Regex class | `from:options:` | opts | `List(RegexOption)` | Integer 42 | correct | callee-reachable |  | `#type_error` | Argument 2 of 'from:options:' on Regex class expects List, got Integer |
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
| 15 | workspace mutation | Workspace |
| 14 | VM tracing | Tracing |
| 12 | console I/O | Console, Transcript, TranscriptStream |
| 11 | internal (not user-callable) | JsonMapping, ProcessNavigation, Result, RetryPolicy |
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
