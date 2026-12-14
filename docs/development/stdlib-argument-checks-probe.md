# Stdlib argument checks: what a wrong-typed argument shows today

Probe results for BT-6065 (step 1, report only; no runtime, stdlib, compiler or message change). Measured on `main` at `e262b1c` with the installed `beamtalk` edge build of that commit.

## How it was measured

`scripts/probes/stdlib_bad_args/` (re-runnable, not part of CI; see its README):

1. `signatures.py` reads every method signature in `stdlib/src/*.bt`. The compiler erases parameter types and exposes no metadata dump, so the sources are the only record of the declared types.
2. `probe.py` takes every typed parameter and calls the method with a clearly wrong value (a fixed table keyed by declared type: `42` for most, `"bad"` where a number or `Integer` is declared, `#bad` or `nil` where both are accepted), all other parameters valid. It generates one Beamtalk class, builds it with `beamtalk build`, and runs it with `beamtalk run`, each call inside `on: Exception do:`.
3. The call goes through **untyped variables**. Typed code is stopped earlier: `#(1, 2) at: "x"` is a compile error (`Argument 1 of 'at:' on List expects Integer, got String`), so the numbers below describe what dynamically typed code and `perform:`-style dispatch see, which is the path that has no static check.
4. `report.py` classifies each result and writes the tables below.

Classification: **raw** means the error carries a raw Erlang reason (`function_clause`, `badarg`, `badarith`, `badfun`, `case_clause`, `badmap`) in `Exception>>reason`. The language guarantees the user never sees a bare tuple, so each one arrives wrapped (`internal_error`, `argument_error`, `runtime_error`, `type_error`) with a generic message, but no hand-written guard produced it. **correct** is a `type_error` whose message is the most common wording. **inconsistent** is any other structured error. **accepted** means a result came back.

Limits: one wrong value per parameter, so a method that checks some wrong types and not others can look better than it is; receivers are single fixtures (Boolean has both `true` and `false`, the rest one value), so an argument a method only touches on some paths can look accepted; right-type-wrong-value arguments (an index out of range) are not probed; the skipped classes (below) cover about two thirds of the typed parameters.

## Findings

* The review's suspicion is confirmed by running it: `#(1, 2) collect: 5` raises `internal_error`, message `internal error (function_clause) - this is a bug in Beamtalk`, reason `#function_clause`.
* Most raw errors come from block arguments (`function_clause` 30, `badfun` 12, `case_clause` 2) and from arithmetic or bit operations given a non-number (`badarith` 12, `badarg` 8).
* The 63 `does_not_understand` rows are structured, but name an internal selector the user never wrote (`Integer does not understand 'value'`, `String does not understand 'plusFromNumber:'`). They count as inconsistent wording.
* 50 calls are silently accepted. Equality (`=:=`, `/=`) accepting anything is by design. The rest are lazy evaluation: `true or: 42`, `false ifTrue: 42`, `nil ifNotNil: 42` return normally because the argument is never used on that receiver's path.
* Incidental: program arguments passed to `main:` are documented as `List(String)` but arrive as `Binary` (`s class` is `Binary`, and `"case" ++ s` fails). Not investigated further.

<!-- BEGIN GENERATED (report.py) -->

## Counts

Typed parameters probed: **340** (of 1081 typed parameters in `stdlib/src`).

| Outcome | Count |
|---|---:|
| Correct structured error (`type_error`, wording `Type error in '<sel>' on <Class>`, the most common one) | 143 |
| Structured error, wording inconsistent with the most common wording | 82 |
| Raw Erlang error (surfaces wrapped, with the Erlang reason and a generic message) | 65 |
| Silently accepted (a result came back) | 50 |
| Probe crashed / hung the node | 0 |
| Skipped (parameters) | 741 |

The most common wording is `Type error in '<sel>' on <Class>` (a `type_error` whose detail is in the hint), used by 143 of the 225 structured errors.

## Raw Erlang errors a user can reach

`Exception>>reason` carries the Erlang term for each. Grouped by reason; every row is one (class, selector, parameter).

### `function_clause` — 30

Surfaces as: `#internal_error` “internal error (function_clause) - this is a bug in Beamtalk” ×30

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
| String | `padLeft:` | width | `Integer` | String "bad" |
| String | `padRight:` | width | `Integer` | String "bad" |
| String | `padLeft:with:` | width | `Integer` | String "bad" |
| String | `padRight:with:` | width | `Integer` | String "bad" |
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

### `badarith` — 12

Surfaces as: `#type_error` “bad arithmetic operation” ×12

| Class | Selector | Parameter | Declared | Passed |
|---|---|---|---|---|
| Float | `roundTo:` | quantum | `Number` | String "bad" |
| Float | `truncateTo:` | quantum | `Number` | String "bad" |
| Integer | `div:` | other | `Integer` | String "bad" |
| Integer | `%` | other | `Number` | String "bad" |
| Integer | `roundTo:` | quantum | `Number` | String "bad" |
| Integer | `truncateTo:` | quantum | `Number` | String "bad" |
| Integer | `bitAnd:` | other | `Integer` | String "bad" |
| Integer | `bitOr:` | other | `Integer` | String "bad" |
| Integer | `bitXor:` | other | `Integer` | String "bad" |
| Integer | `bitShift:` | n | `Integer` | String "bad" |
| Integer | `gcd:` | other | `Integer` | String "bad" |
| Integer | `lcm:` | other | `Integer` | String "bad" |

### `badarg` — 8

Surfaces as: `#argument_error` “invalid argument” ×8

| Class | Selector | Parameter | Declared | Passed |
|---|---|---|---|---|
| Block | `valueWithArguments:` | args | `List` | Integer 42 |
| Float | `atan2:` | other | `Number` | String "bad" |
| Integer | `**` | other | `Number` | String "bad" |
| Object | `perform:` | selector | `Symbol` | Integer 42 |
| Object | `perform:withArguments:` | selector | `Symbol` | Integer 42 |
| String | `asIntegerRadix:` | radix | `Integer` | String "bad" |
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
| List | `++` | other | `List(E)` | Integer 42 | List | `#(1, 2, 3)` |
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
| 143 | `#type_error` | `<Class> error in '<sel>' on <Class>` | Array `withAll:` | Type error in 'withAll:' on Array |
| 63 | `#does_not_understand` | `<Class> does not understand '<sel>'` | Bag `withAll:` | Integer does not understand 'do:' |
| 3 | `#immutable_value` | `<Class> call '<sel>' on <Class> (immutable value)` | Object `fieldAt:` | Cannot call 'fieldAt:' on Integer (immutable value) |
| 2 | `#type_error` | `<Class>>><: cannot order a <Class> against <Class>` | Bag `add:withCount:` | String>><: cannot order a String against Integer |
| 2 | `#type_error` | `<Class>>>>: cannot order a <Class> against <Class>` | Collection `parallelCollect:maxConcurrency:` | String>>>: cannot order a String against Integer |
| 2 | `#type_error` | `<Class> limit must be a number` | Integer `to:do:` | Interval limit must be a number |
| 2 | `#type_error` | `<Class> limit must be an <Class>` | Integer `to:` | Interval limit must be an Integer |
| 2 | `#type_error` | `<Class>>>>=: cannot order a <Class> against <Class>` | Interval `at:` | String>>>=: cannot order a String against Integer |
| 1 | `#type_error` | `<Class> step must be a number` | Integer `to:by:do:` | Interval step must be a number |
| 1 | `#type_error` | `<Class> step must be an <Class>` | Integer `to:by:` | Interval step must be an Integer |
| 1 | `#user_error` | `42` | Object `error:` | 42 |
| 1 | `#type_error` | `tryDo: expected a zero-arity block, got: 42` | Result `tryDo:` | tryDo: expected a zero-arity block, got: 42 |
| 1 | `#type_error` | `fromTuple: expected an {ok, <Class>} or {error, <Class>} tuple, got: 42` | Result `fromTuple:` | fromTuple: expected an {ok, Value} or {error, Reason} tuple, got: 42 |
| 1 | `#type_error` | `<Class>>><=: cannot order a <Class> against <Class>` | Symbol `<=` | Symbol>><=: cannot order a Symbol against Integer |

Raw Erlang errors surface with these messages:

| Count | Kind | Message |
|---:|---|---|
| 30 | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk |
| 12 | `#runtime_error` | {badfun,42} |
| 12 | `#type_error` | bad arithmetic operation |
| 8 | `#argument_error` | invalid argument |
| 2 | `#internal_error` | internal error (case_clause) - this is a bug in Beamtalk |
| 1 | `#type_error` | expected a Dictionary but got a non-map value |

In 25 of the 143 `Type error in '…' on …` messages the quoted selector is not the selector the user called (it is the Erlang helper name, e.g. `from_bytes`, `string_to_binary`):

| Class | Called | Message says |
|---|---|---|
| Array | `new:` | `withAll:` |
| Binary | `fromBytes:` | `from_bytes` |
| Binary | `withAll:` | `fromIolist:` |
| Binary | `deserializeWithUsed:` | `deserialize_with_used` |
| Binary | `do:` | `do` |
| Binary | `at:` | `at` |
| Binary | `byteAt:` | `byte_at` |
| Binary | `part:size:` | `part` |
| Binary | `part:size:` | `part` |
| Binary | `concat:` | `concat` |
| DateTime | `<=` | `=<` |
| DateTime | `sameInstant:` | `=:=` |
| DateTime | `differentInstant:` | `=:=` |
| Duration | `<=` | `=<` |
| Set | `withAll:` | `fromList:` |
| Set | `new:` | `fromList:` |
| String | `++` | `string_to_binary` |
| String | `includesSubstring:` | `includes:` |
| String | `replaceAll:with:` | `string_to_binary` |
| String | `replaceAll:with:` | `string_to_binary` |
| String | `replaceFirst:with:` | `string_to_binary` |
| String | `replaceFirst:with:` | `string_to_binary` |
| String | `padLeft:with:` | `string_to_binary` |
| String | `padRight:with:` | `string_to_binary` |
| Uuid | `<=` | `=<` |

## Full table

Receiver is the fixture in `probe.py` (`FIXTURES_INSTANCE`; class-side methods use the class). `Kind`/message are what `on: Exception do:` sees.

| Class | Selector | Parameter | Declared | Passed | Outcome | Kind | Message / reason |
|---|---|---|---|---|---|---|---|
| Array | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Block | `valueWithArguments:` | args | `List` | Integer 42 | raw | `#argument_error` | invalid argument — reason `#badarg` |
| Block | `whileFalse:` | bodyBlock | `Block(R)` | Integer 42 | raw | `#internal_error` | internal error (case_clause) - this is a bug in Beamtalk — reason `{#case_clause, 1}` |
| Block | `whileTrue:` | bodyBlock | `Block(R)` | Integer 42 | raw | `#internal_error` | internal error (case_clause) - this is a bug in Beamtalk — reason `{#case_clause, 1}` |
| Collection | `allSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `anySatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `collect:` | block | `Block(E, R)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `count:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `do:` | _block | `Block(E, Object)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Collection | `noneSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Collection | `reject:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Collection | `select:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `at:ifAbsent:` | block | `Block(T)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `at:ifPresent:` | block | `Block(V, R)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `at:ifPresent:ifAbsent:` | presentBlock | `Block(V, R)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `at:ifPresent:ifAbsent:` | absentBlock | `Block(T)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `do:` | block | `Block(V, Object)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `doWithKey:` | block | `Block(K, V, Object)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `keysAndValuesDo:` | block | `Block(K, V, Object)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Dictionary | `merge:` | other | `Dictionary(K, V)` | Integer 42 | raw | `#type_error` | expected a Dictionary but got a non-map value — reason `{#badmap, 42}` |
| Float | `atan2:` | other | `Number` | String "bad" | raw | `#argument_error` | invalid argument — reason `#badarg` |
| Float | `roundTo:` | quantum | `Number` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Float | `truncateTo:` | quantum | `Number` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `%` | other | `Number` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `**` | other | `Number` | String "bad" | raw | `#argument_error` | invalid argument — reason `#badarg` |
| Integer | `bitAnd:` | other | `Integer` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `bitOr:` | other | `Integer` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `bitShift:` | n | `Integer` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `bitXor:` | other | `Integer` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `div:` | other | `Integer` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `gcd:` | other | `Integer` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `lcm:` | other | `Integer` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `roundTo:` | quantum | `Number` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Integer | `truncateTo:` | quantum | `Number` | String "bad" | raw | `#type_error` | bad arithmetic operation — reason `#badarith` |
| Interval | `collect:` | block | `Block(Integer, R)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Interval | `reject:` | block | `Block(Integer, Boolean)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Interval | `select:` | block | `Block(Integer, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `allSatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `anySatisfy:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `collect:` | block | `Block(E, R)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `count:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `do:` | block | `Block(E, Object)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `dropWhile:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `flatMap:` | block | `Block(E, List)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `inject:into:` | block | `Block(A, E, A)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| List | `reject:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| List | `select:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| List | `takeWhile:` | block | `Block(E, Boolean)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Object | `ifNil:ifNotNil:` | notNilBlock | `Block` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Object | `ifNotNil:` | notNilBlock | `Block` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Object | `ifNotNil:ifNil:` | notNilBlock | `Block` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Object | `perform:` | selector | `Symbol` | Integer 42 | raw | `#argument_error` | invalid argument — reason `#badarg` |
| Object | `perform:withArguments:` | selector | `Symbol` | Integer 42 | raw | `#argument_error` | invalid argument — reason `#badarg` |
| String | `asIntegerRadix:` | radix | `Integer` | String "bad" | raw | `#argument_error` | invalid argument — reason `#badarg` |
| String | `padLeft:` | width | `Integer` | String "bad" | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| String | `padLeft:with:` | width | `Integer` | String "bad" | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| String | `padRight:` | width | `Integer` | String "bad" | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| String | `padRight:with:` | width | `Integer` | String "bad" | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Tuple | `do:` | block | `Block(Object, Object)` | Integer 42 | raw | `#internal_error` | internal error (function_clause) - this is a bug in Beamtalk — reason `#function_clause` |
| Tuple class | `new:` | elements | `List` | Integer 42 | raw | `#argument_error` | invalid argument — reason `#badarg` |
| Tuple class | `withAll:` | list | `List` | Integer 42 | raw | `#argument_error` | invalid argument — reason `#badarg` |
| UndefinedObject | `ifNil:` | nilBlock | `Block(R)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| UndefinedObject | `ifNil:ifNotNil:` | nilBlock | `Block(R)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| UndefinedObject | `ifNotNil:ifNil:` | nilBlock | `Block(R)` | Integer 42 | raw | `#runtime_error` | {badfun,42} — reason `{#badfun, 42}` |
| Boolean | `and:` | aBlock | `Block(Boolean)` | Integer 42 | accepted |  | result: False |
| Boolean | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted |  | result: True |
| Boolean | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| Boolean | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| Boolean | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted |  | result: False |
| Boolean | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| Boolean | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| Boolean | `or:` | aBlock | `Block(Boolean)` | Integer 42 | accepted |  | result: True |
| Boolean | `xor:` | other | `Boolean` | Integer 42 | accepted |  | result: Integer |
| Character | `/=` | other | `Character` | Integer 42 | accepted |  | result: True |
| Character | `<` | other | `Character` | Integer 42 | accepted |  | result: False |
| Character | `<=` | other | `Character` | Integer 42 | accepted |  | result: False |
| Character | `=/=` | other | `Character` | Integer 42 | accepted |  | result: True |
| Character | `=:=` | other | `Character` | Integer 42 | accepted |  | result: False |
| Character | `>` | other | `Character` | Integer 42 | accepted |  | result: True |
| Character | `>=` | other | `Character` | Integer 42 | accepted |  | result: True |
| Collection | `detect:ifNone:` | noneBlock | `Block(T)` | Integer 42 | accepted |  | result: Integer |
| Collection class | `withAll:` | list | `List(E)` | Integer 42 | accepted |  | result: Integer |
| False | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| False | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | accepted |  | result: False |
| False | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| Float | `/=` | other | `Number` | String "bad" | accepted |  | result: True |
| Float | `=/=` | other | `Number` | String "bad" | accepted |  | result: True |
| Float | `=:=` | other | `Number` | String "bad" | accepted |  | result: False |
| Integer | `/=` | other | `Number` | String "bad" | accepted |  | result: True |
| Integer | `=/=` | other | `Number` | String "bad" | accepted |  | result: True |
| Integer | `=:=` | other | `Number` | String "bad" | accepted |  | result: False |
| List | `++` | other | `List(E)` | Integer 42 | accepted |  | result: List |
| List | `detect:ifNone:` | default | `Block(T)` | Integer 42 | accepted |  | result: Integer |
| List class | `new:` | elements | `List(E)` | Integer 42 | accepted |  | result: Integer |
| List class | `withAll:` | list | `List(E)` | Integer 42 | accepted |  | result: Integer |
| Object | `hasField:` | name | `Symbol` | Integer 42 | accepted |  | result: False |
| Object | `ifNil:` | _nilBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| Object | `ifNil:ifNotNil:` | _nilBlock | `Block` | Integer 42 | accepted |  | result: Integer |
| Object | `ifNotNil:ifNil:` | _nilBlock | `Block` | Integer 42 | accepted |  | result: Integer |
| Object | `isKindOf:` | aClass | `Behaviour` | Integer 42 | accepted |  | result: False |
| Object | `respondsTo:` | selector | `Symbol` | Integer 42 | accepted |  | result: False |
| Result | `ifError:` | block | `Block(E, Object)` | Integer 42 | accepted |  | result: Result |
| Result | `ifOk:ifError:` | errorBlock | `Block(E, R)` | Integer 42 | accepted |  | result: Integer |
| Result | `mapError:` | block | `Block(E, F)` | Integer 42 | accepted |  | result: Result |
| Result | `valueOrDo:` | block | `Block(E, T)` | Integer 42 | accepted |  | result: Integer |
| Symbol | `/=` | other | `Symbol` | Integer 42 | accepted |  | result: True |
| Symbol | `=/=` | other | `Symbol` | Integer 42 | accepted |  | result: True |
| Symbol | `=:=` | other | `Symbol` | Integer 42 | accepted |  | result: False |
| True | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted |  | result: True |
| True | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| True | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| UndefinedObject | `ifNil:ifNotNil:` | _notNilBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| UndefinedObject | `ifNotNil:` | _notNilBlock | `Block` | Integer 42 | accepted |  | result: UndefinedObject |
| UndefinedObject | `ifNotNil:ifNil:` | _notNilBlock | `Block(R)` | Integer 42 | accepted |  | result: Integer |
| Bag | `add:withCount:` | n | `Integer` | String "bad" | inconsistent | `#type_error` | String>><: cannot order a String against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Bag | `do:` | block | `Block(E, Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Bag class | `withAll:` | list | `List(E)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'do:' |
| Boolean | `and:` | aBlock | `Block(Boolean)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifFalse:ifTrue:` | _falseBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifFalse:ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifTrue:` | _trueBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifTrue:ifFalse:` | _trueBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `ifTrue:ifFalse:` | _falseBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `or:` | aBlock | `Block(Boolean)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Boolean | `xor:` | other | `Boolean` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'not' |
| Collection | `do:separatedBy:` | block | `Block(E, Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Collection | `do:separatedBy:` | separatorBlock | `Block(Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Collection | `eachWithIndex:` | block | `Block(E, Integer, Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:value:' |
| Collection | `parallelCollect:` | block | `Block(E, R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Collection | `parallelCollect:maxConcurrency:` | block | `Block(E, R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Collection | `parallelCollect:maxConcurrency:` | maxConcurrency | `Integer` | String "bad" | inconsistent | `#type_error` | String>>>: cannot order a String against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Dictionary | `collect:` | block | `Block(V, R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Dictionary | `reject:` | block | `Block(V, Boolean)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Dictionary | `select:` | block | `Block(V, Boolean)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| False | `ifFalse:` | falseBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| False | `ifFalse:ifTrue:` | falseBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| False | `ifTrue:ifFalse:` | falseBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Float | `*` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'timesFromNumber:' |
| Float | `+` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'plusFromNumber:' |
| Float | `-` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'minusFromNumber:' |
| Float | `/` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'divFromNumber:' |
| Float | `<` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'lessThanFromNumber:' |
| Float | `<=` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'lessOrEqualFromNumber:' |
| Float | `>` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'greaterThanFromNumber:' |
| Float | `>=` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'greaterOrEqualFromNumber:' |
| Integer | `*` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'timesFromNumber:' |
| Integer | `+` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'plusFromNumber:' |
| Integer | `-` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'minusFromNumber:' |
| Integer | `/` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'divFromNumber:' |
| Integer | `<` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'lessThanFromNumber:' |
| Integer | `<=` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'lessOrEqualFromNumber:' |
| Integer | `>` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'greaterThanFromNumber:' |
| Integer | `>=` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'greaterOrEqualFromNumber:' |
| Integer | `timesRepeat:` | block | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Integer | `to:` | stop | `Integer` | String "bad" | inconsistent | `#type_error` | Interval limit must be an Integer |
| Integer | `to:by:` | stop | `Integer` | String "bad" | inconsistent | `#type_error` | Interval limit must be an Integer |
| Integer | `to:by:` | step | `Integer` | String "bad" | inconsistent | `#type_error` | Interval step must be an Integer |
| Integer | `to:by:do:` | end | `Integer` | String "bad" | inconsistent | `#type_error` | Interval limit must be a number |
| Integer | `to:by:do:` | step | `Number` | String "bad" | inconsistent | `#type_error` | Interval step must be a number |
| Integer | `to:by:do:` | block | `Block(Number, Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Integer | `to:do:` | end | `Integer` | String "bad" | inconsistent | `#type_error` | Interval limit must be a number |
| Integer | `to:do:` | block | `Block(Integer, Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Interval | `at:` | index | `Integer` | String "bad" | inconsistent | `#type_error` | String>>>=: cannot order a String against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Interval | `do:` | block | `Block(Integer, Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| List | `withoutDuplicatesBy:` | block | `Block(E, Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Number | `*` | _other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'timesFromNumber:' |
| Number | `+` | _other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'plusFromNumber:' |
| Number | `-` | _other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'minusFromNumber:' |
| Number | `/` | _other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'divFromNumber:' |
| Number | `<` | _other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'lessThanFromNumber:' |
| Number | `<=` | _other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'lessOrEqualFromNumber:' |
| Number | `>` | _other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'greaterThanFromNumber:' |
| Number | `>=` | _other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'greaterOrEqualFromNumber:' |
| Number | `between:and:` | min | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'greaterOrEqualFromNumber:' |
| Number | `between:and:` | max | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'lessOrEqualFromNumber:' |
| Number | `max:` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'greaterThanFromNumber:' |
| Number | `min:` | other | `Number` | String "bad" | inconsistent | `#does_not_understand` | String does not understand 'lessThanFromNumber:' |
| Object | `clearField:` | name | `Symbol` | Integer 42 | inconsistent | `#immutable_value` | Cannot call 'clearField:' on Integer (immutable value) |
| Object | `error:` | message | `String` | Integer 42 | inconsistent | `#user_error` | 42 |
| Object | `fieldAt:` | name | `Symbol` | Integer 42 | inconsistent | `#immutable_value` | Cannot call 'fieldAt:' on Integer (immutable value) |
| Object | `fieldAt:put:` | name | `Symbol` | Integer 42 | inconsistent | `#immutable_value` | Cannot call 'fieldAt:put:' on Integer (immutable value) |
| Object | `perform:withArguments:` | args | `List` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'a' |
| Result | `andThen:` | block | `Block(T, Result(R, E))` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Result class | `fromTuple:` | tuple | `Tuple` | Integer 42 | inconsistent | `#type_error` | fromTuple: expected an {ok, Value} or {error, Reason} tuple, got: 42 |
| Result | `ifOk:ifError:` | okBlock | `Block(T, R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Result | `map:` | block | `Block(T, R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value:' |
| Result class | `tryDo:` | block | `Block(T)` | Integer 42 | inconsistent | `#type_error` | tryDo: expected a zero-arity block, got: 42 |
| Symbol | `<` | other | `Symbol` | Integer 42 | inconsistent | `#type_error` | Symbol>><: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `<=` | other | `Symbol` | Integer 42 | inconsistent | `#type_error` | Symbol>><=: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `>` | other | `Symbol` | Integer 42 | inconsistent | `#type_error` | Symbol>>>: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| Symbol | `>=` | other | `Symbol` | Integer 42 | inconsistent | `#type_error` | Symbol>>>=: cannot order a Symbol against Integer — reason `{#beamtalk_ordering_type_erro…` |
| True | `ifFalse:ifTrue:` | trueBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| True | `ifTrue:` | trueBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| True | `ifTrue:ifFalse:` | trueBlock | `Block(R)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Tuple | `unwrapOrElse:` | block | `Block(Object)` | Integer 42 | inconsistent | `#does_not_understand` | Integer does not understand 'value' |
| Array | `at:` | index | `Integer` | String "bad" | correct | `#type_error` | Type error in 'at:' on Array |
| Array | `at:put:` | index | `Integer` | String "bad" | correct | `#type_error` | Type error in 'at:put:' on Array |
| Array | `collect:` | block | `Block(E, R)` | Integer 42 | correct | `#type_error` | Type error in 'collect:' on Array |
| Array | `do:` | block | `Block(E, Object)` | Integer 42 | correct | `#type_error` | Type error in 'do:' on Array |
| Array | `drop:` | n | `Integer` | String "bad" | correct | `#type_error` | Type error in 'drop:' on Array |
| Array class | `new:` | elements | `List(E)` | Integer 42 | correct | `#type_error` | Type error in 'withAll:' on Array |
| Array | `select:` | block | `Block(E, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'select:' on Array |
| Array | `sort:` | comparator | `Block(E, E, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'sort:' on Array |
| Array | `take:` | n | `Integer` | String "bad" | correct | `#type_error` | Type error in 'take:' on Array |
| Array class | `withAll:` | list | `List(E)` | Integer 42 | correct | `#type_error` | Type error in 'withAll:' on Array |
| Binary | `at:` | index | `Integer` | String "bad" | correct | `#type_error` | Type error in 'at' on Binary |
| Binary | `byteAt:` | offset | `Integer` | String "bad" | correct | `#type_error` | Type error in 'byte_at' on Binary |
| Binary | `concat:` | other | `Binary` | Integer 42 | correct | `#type_error` | Type error in 'concat' on Binary |
| Binary class | `deserialize:` | binary | `Binary` | Integer 42 | correct | `#type_error` | Type error in 'deserialize:' on Binary |
| Binary class | `deserializeWithUsed:` | binary | `Binary` | Integer 42 | correct | `#type_error` | Type error in 'deserialize_with_used' on Binary |
| Binary | `do:` | block | `Block` | Integer 42 | correct | `#type_error` | Type error in 'do' on Binary |
| Binary class | `fromBase64:` | str | `String` | Integer 42 | correct | `#type_error` | Type error in 'fromBase64:' on Binary |
| Binary class | `fromBase64Url:` | str | `String` | Integer 42 | correct | `#type_error` | Type error in 'fromBase64Url:' on Binary |
| Binary class | `fromBytes:` | bytes | `List(Integer)` | Integer 42 | correct | `#type_error` | Type error in 'from_bytes' on Binary |
| Binary class | `fromHex:` | str | `String` | Integer 42 | correct | `#type_error` | Type error in 'fromHex:' on Binary |
| Binary | `includesSubstring:` | needle | `Binary` | Integer 42 | correct | `#type_error` | Type error in 'includesSubstring:' on Binary |
| Binary | `indexOf:` | needle | `Binary` | Integer 42 | correct | `#type_error` | Type error in 'indexOf:' on Binary |
| Binary | `part:size:` | offset | `Integer` | String "bad" | correct | `#type_error` | Type error in 'part' on Binary |
| Binary | `part:size:` | length | `Integer` | String "bad" | correct | `#type_error` | Type error in 'part' on Binary |
| Binary class | `withAll:` | elements | `List` | Integer 42 | correct | `#type_error` | Type error in 'fromIolist:' on Binary |
| Character class | `value:` | codepoint | `Integer` | String "bad" | correct | `#type_error` | Type error in 'value:' on Character |
| Collection | `detect:` | block | `Block(E, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'detect:' on List |
| Collection | `detect:ifNone:` | block | `Block(E, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'detect:ifNone:' on List |
| DateTime | `-` | other | `DateTime` | Integer 42 | correct | `#type_error` | Type error in '-' on DateTime |
| DateTime | `<` | other | `DateTime` | Integer 42 | correct | `#type_error` | Type error in '<' on DateTime |
| DateTime | `<=` | other | `DateTime` | Integer 42 | correct | `#type_error` | Type error in '=<' on DateTime |
| DateTime | `>` | other | `DateTime` | Integer 42 | correct | `#type_error` | Type error in '>' on DateTime |
| DateTime | `>=` | other | `DateTime` | Integer 42 | correct | `#type_error` | Type error in '>=' on DateTime |
| DateTime | `addDays:` | days | `Integer` | String "bad" | correct | `#type_error` | Type error in 'addDays:' on DateTime |
| DateTime | `addDuration:` | d | `Duration` | Integer 42 | correct | `#type_error` | Type error in 'addDuration:' on DateTime |
| DateTime | `addSeconds:` | secs | `Integer` | String "bad" | correct | `#type_error` | Type error in 'addSeconds:' on DateTime |
| DateTime | `diffSeconds:` | other | `DateTime` | Integer 42 | correct | `#type_error` | Type error in 'diffSeconds:' on DateTime |
| DateTime | `differentInstant:` | other | `DateTime` | Integer 42 | correct | `#type_error` | Type error in '=:=' on DateTime |
| DateTime | `format:` | pattern | `String` | Integer 42 | correct | `#type_error` | Type error in 'format:' on DateTime |
| DateTime class | `fromString:` | str | `String` | Integer 42 | correct | `#type_error` | Type error in 'fromString:' on DateTime |
| DateTime class | `fromTimestamp:` | ts | `Integer` | String "bad" | correct | `#type_error` | Type error in 'fromTimestamp:' on DateTime |
| DateTime class | `parse:format:` | str | `String` | Integer 42 | correct | `#type_error` | Type error in 'parse:format:' on DateTime |
| DateTime class | `parse:format:` | pattern | `String` | Integer 42 | correct | `#type_error` | Type error in 'parse:format:' on DateTime |
| DateTime | `sameInstant:` | other | `DateTime` | Integer 42 | correct | `#type_error` | Type error in '=:=' on DateTime |
| DateTime | `toOffset:` | minutes | `Integer` | String "bad" | correct | `#type_error` | Type error in 'toOffset:' on DateTime |
| DateTime class | `year:month:day:` | y | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:' on DateTime |
| DateTime class | `year:month:day:` | m | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:' on DateTime |
| DateTime class | `year:month:day:` | d | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:' on DateTime |
| DateTime class | `year:month:day:hour:minute:second:` | y | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:' on DateTime |
| DateTime class | `year:month:day:hour:minute:second:` | m | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:' on DateTime |
| DateTime class | `year:month:day:hour:minute:second:` | d | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:' on DateTime |
| DateTime class | `year:month:day:hour:minute:second:` | h | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:' on DateTime |
| DateTime class | `year:month:day:hour:minute:second:` | mi | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:' on DateTime |
| DateTime class | `year:month:day:hour:minute:second:` | s | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:' on DateTime |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | y | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | m | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | d | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | h | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | mi | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | s | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| DateTime class | `year:month:day:hour:minute:second:offsetMinutes:` | off | `Integer` | String "bad" | correct | `#type_error` | Type error in 'year:month:day:hour:minute:second:offsetMinutes:' on D… |
| Digest class | `hmacSha256:key:` | input | `String \| Binary` | Integer 42 | correct | `#type_error` | Type error in 'hmacSha256:key:' on Digest |
| Digest class | `hmacSha256:key:` | key | `String \| Binary` | Integer 42 | correct | `#type_error` | Type error in 'hmacSha256:key:' on Digest |
| Digest class | `hmacSha512:key:` | input | `String \| Binary` | Integer 42 | correct | `#type_error` | Type error in 'hmacSha512:key:' on Digest |
| Digest class | `hmacSha512:key:` | key | `String \| Binary` | Integer 42 | correct | `#type_error` | Type error in 'hmacSha512:key:' on Digest |
| Digest class | `md5:` | input | `String \| Binary` | Integer 42 | correct | `#type_error` | Type error in 'md5:' on Digest |
| Digest class | `sha256:` | input | `String \| Binary` | Integer 42 | correct | `#type_error` | Type error in 'sha256:' on Digest |
| Digest class | `sha512:` | input | `String \| Binary` | Integer 42 | correct | `#type_error` | Type error in 'sha512:' on Digest |
| Duration | `*` | scalar | `Number` | String "bad" | correct | `#type_error` | Type error in '*' on Duration |
| Duration | `+` | other | `Duration` | Integer 42 | correct | `#type_error` | Type error in '+' on Duration |
| Duration | `-` | other | `Duration` | Integer 42 | correct | `#type_error` | Type error in '-' on Duration |
| Duration | `<` | other | `Duration` | Integer 42 | correct | `#type_error` | Type error in '<' on Duration |
| Duration | `<=` | other | `Duration` | Integer 42 | correct | `#type_error` | Type error in '=<' on Duration |
| Duration | `>` | other | `Duration` | Integer 42 | correct | `#type_error` | Type error in '>' on Duration |
| Duration | `>=` | other | `Duration` | Integer 42 | correct | `#type_error` | Type error in '>=' on Duration |
| Duration class | `days:` | n | `Number` | String "bad" | correct | `#type_error` | Type error in 'days:' on Duration |
| Duration class | `fromString:` | str | `String` | Integer 42 | correct | `#type_error` | Type error in 'fromString:' on Duration |
| Duration class | `hours:` | n | `Number` | String "bad" | correct | `#type_error` | Type error in 'hours:' on Duration |
| Duration class | `milliseconds:` | n | `Number` | String "bad" | correct | `#type_error` | Type error in 'milliseconds:' on Duration |
| Duration class | `minutes:` | n | `Number` | String "bad" | correct | `#type_error` | Type error in 'minutes:' on Duration |
| Duration class | `seconds:` | n | `Number` | String "bad" | correct | `#type_error` | Type error in 'seconds:' on Duration |
| Integer class | `parse:radix:` | text | `Binary` | Integer 42 | correct | `#type_error` | Type error in 'parse:radix:' on Integer |
| Integer class | `parse:radix:` | base | `Integer` | String "bad" | correct | `#type_error` | Type error in 'parse:radix:' on Integer |
| Json class | `parse:` | jsonString | `String` | Integer 42 | correct | `#type_error` | Type error in 'parse:' on Json |
| List | `at:` | index | `Integer` | String "bad" | correct | `#type_error` | Type error in 'at:' on List |
| List | `detect:` | block | `Block(E, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'detect:' on List |
| List | `detect:ifNone:` | block | `Block(E, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'detect:ifNone:' on List |
| List | `drop:` | n | `Integer` | String "bad" | correct | `#type_error` | Type error in 'drop:' on List |
| List | `from:to:` | start | `Integer` | String "bad" | correct | `#type_error` | Type error in 'from:to:' on List |
| List | `from:to:` | end | `Integer` | String "bad" | correct | `#type_error` | Type error in 'from:to:' on List |
| List | `groupBy:` | block | `Block(E, Object)` | Integer 42 | correct | `#type_error` | Type error in 'groupBy:' on List |
| List | `join:` | separator | `String` | Integer 42 | correct | `#type_error` | Type error in 'join:' on String |
| List | `partition:` | block | `Block(E, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'partition:' on List |
| List | `sort:` | comparator | `Block(E, E, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'sort:' on List |
| List | `take:` | n | `Integer` | String "bad" | correct | `#type_error` | Type error in 'take:' on List |
| List | `zip:` | other | `List` | Integer 42 | correct | `#type_error` | Type error in 'zip:' on List |
| Regex class | `from:` | pattern | `String` | Integer 42 | correct | `#type_error` | Type error in 'from:' on Regex |
| Regex class | `from:options:` | pattern | `String` | Integer 42 | correct | `#type_error` | Type error in 'from:options:' on Regex |
| Regex class | `from:options:` | opts | `List(RegexOption)` | Integer 42 | correct | `#type_error` | Type error in 'from:options:' on Regex |
| Set | `difference:` | other | `Set(E)` | Integer 42 | correct | `#type_error` | Type error in 'difference:' on Set |
| Set | `do:` | block | `Block(E, Object)` | Integer 42 | correct | `#type_error` | Type error in 'do:' on Set |
| Set | `fromList:` | list | `List` | Integer 42 | correct | `#type_error` | Type error in 'fromList:' on Set |
| Set | `intersection:` | other | `Set(E)` | Integer 42 | correct | `#type_error` | Type error in 'intersection:' on Set |
| Set | `isSubsetOf:` | other | `Set(E)` | Integer 42 | correct | `#type_error` | Type error in 'isSubsetOf:' on Set |
| Set class | `new:` | elements | `List(E)` | Integer 42 | correct | `#type_error` | Type error in 'fromList:' on Set |
| Set | `union:` | other | `Set(E)` | Integer 42 | correct | `#type_error` | Type error in 'union:' on Set |
| Set class | `withAll:` | list | `List(E)` | Integer 42 | correct | `#type_error` | Type error in 'fromList:' on Set |
| String | `++` | other | `String` | Integer 42 | correct | `#type_error` | Type error in 'string_to_binary' on String |
| String | `at:` | index | `Integer` | String "bad" | correct | `#type_error` | Type error in 'at:' on String |
| String | `collect:` | block | `Block(String, String)` | Integer 42 | correct | `#type_error` | Type error in 'collect:' on String |
| String | `do:` | block | `Block(String, Object)` | Integer 42 | correct | `#type_error` | Type error in 'do:' on String |
| String | `drop:` | n | `Integer` | String "bad" | correct | `#type_error` | Type error in 'drop:' on String |
| String | `endsWith:` | suffix | `String` | Integer 42 | correct | `#type_error` | Type error in 'endsWith:' on String |
| String class | `fromCodePoint:` | codePoint | `Integer` | String "bad" | correct | `#type_error` | Type error in 'fromCodePoint:' on String |
| String class | `fromCodePoints:` | list | `List` | Integer 42 | correct | `#type_error` | Type error in 'fromCodePoints:' on String |
| String | `includesSubstring:` | substring | `String` | Integer 42 | correct | `#type_error` | Type error in 'includes:' on String |
| String | `indexOf:` | substring | `String` | Integer 42 | correct | `#type_error` | Type error in 'indexOf:' on String |
| String | `matchesRegex:options:` | pattern | `String` | Integer 42 | correct | `#type_error` | Type error in 'matchesRegex:options:' on String |
| String | `matchesRegex:options:` | opts | `List(RegexOption)` | Integer 42 | correct | `#type_error` | Type error in 'matchesRegex:options:' on String |
| String | `padLeft:with:` | char | `String` | Integer 42 | correct | `#type_error` | Type error in 'string_to_binary' on String |
| String | `padRight:with:` | char | `String` | Integer 42 | correct | `#type_error` | Type error in 'string_to_binary' on String |
| String | `reject:` | block | `Block(String, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'reject:' on String |
| String | `repeat:` | n | `Integer` | String "bad" | correct | `#type_error` | Type error in 'repeat:' on String |
| String | `replaceAll:with:` | old | `String` | Integer 42 | correct | `#type_error` | Type error in 'string_to_binary' on String |
| String | `replaceAll:with:` | new | `String` | Integer 42 | correct | `#type_error` | Type error in 'string_to_binary' on String |
| String | `replaceAllRegex:with:` | replacement | `String` | Integer 42 | correct | `#type_error` | Type error in 'replaceAllRegex:with:' on String |
| String | `replaceFirst:with:` | old | `String` | Integer 42 | correct | `#type_error` | Type error in 'string_to_binary' on String |
| String | `replaceFirst:with:` | new | `String` | Integer 42 | correct | `#type_error` | Type error in 'string_to_binary' on String |
| String | `replaceRegex:with:` | replacement | `String` | Integer 42 | correct | `#type_error` | Type error in 'replaceRegex:with:' on String |
| String | `select:` | block | `Block(String, Boolean)` | Integer 42 | correct | `#type_error` | Type error in 'select:' on String |
| String | `split:` | separator | `String` | Integer 42 | correct | `#type_error` | Type error in 'split:' on String |
| String | `splitOn:` | pattern | `String` | Integer 42 | correct | `#type_error` | Type error in 'splitOn:' on String |
| String | `take:` | n | `Integer` | String "bad" | correct | `#type_error` | Type error in 'take:' on String |
| String class | `withAll:` | list | `List` | Integer 42 | correct | `#type_error` | Type error in 'withAll:' on String |
| Time class | `monotonic:` | unit | `TimeUnit` | Integer 42 | correct | `#type_error` | Type error in 'monotonic:' on Time |
| Time class | `systemTime:` | unit | `TimeUnit` | Integer 42 | correct | `#type_error` | Type error in 'systemTime:' on Time |
| Tuple | `at:` | index | `Integer` | String "bad" | correct | `#type_error` | Type error in 'at:' on Tuple |
| Uuid | `<` | other | `Uuid` | Integer 42 | correct | `#type_error` | Type error in '<' on Uuid |
| Uuid | `<=` | other | `Uuid` | Integer 42 | correct | `#type_error` | Type error in '=<' on Uuid |
| Uuid | `>` | other | `Uuid` | Integer 42 | correct | `#type_error` | Type error in '>' on Uuid |
| Uuid | `>=` | other | `Uuid` | Integer 42 | correct | `#type_error` | Type error in '>=' on Uuid |
| Uuid class | `fromString:` | str | `String` | Integer 42 | correct | `#type_error` | Type error in 'fromString:' on Uuid |
| Uuid class | `isValid:` | str | `String` | Integer 42 | correct | `#type_error` | Type error in 'isValid:' on Uuid |

## Skipped

| Parameters | Reason | Classes |
|---:|---|---|
| 171 | workspace introspection | Inspector, SystemNavigation |
| 66 | starts processes | Actor, DynamicSupervisor, Parallel, Server, Supervisor |
| 53 | no clearly wrong value (Object / Dynamic / type variable) | Array, Bag, Binary, Block, Collection, DateTime, Dictionary, Duration, Json, List, Object, Queue, Regex, Result, Set, Tuple, Uuid, Value |
| 34 | class mutation | Behaviour, Protocol |
| 32 | file system | File, FileHandle |
| 29 | selector suggests blocking / process / I/O behaviour | AnnouncementNavigation, Block, Collection, Exception, Float, Integer, Number, OS, RetryPolicy, String |
| 29 | no safe fixture receiver | BindingsView, Bitstring, JsonMapping, ProtoObject, RetryPolicy |
| 29 | VM-global tables | Ets |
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
