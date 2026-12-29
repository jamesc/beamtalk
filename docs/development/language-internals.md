# How the Language Is Built: Notes Behind the Guide

Notes for people who work on the compiler, the runtime or the standard library. The [language guide](../beamtalk-language-features.md) says what a program can rely on; this page says how it is done, in the order of the guide's pages. Nobody needs it to write Beamtalk.

## Classes and Values

Guide page: [guide-classes-and-values.md](../guide-classes-and-values.md).

### How a self send is compiled

- An actor's `self foo` dispatches through the module in the instance's own `'__class_mod__'` state key: one `maps:get('__class_mod__', State, Module)` per send, tens of nanoseconds.
- A `sealed` class can't be subclassed, so its instance-side `self` sends are direct calls without a lookup.
- A class-side `self foo` for a selector that the class defines, sealed or not, calls the compiled `class_foo` directly when the receiver is the defining class and no runtime-installed method shadows it: one `persistent_term` read of the shadow flag (`beamtalk_class_dispatch:class_self_direct_ok/4`). For a subclass as the receiver it walks the class hierarchy (`beamtalk_class_dispatch:class_self_send/3`, microseconds). Sealing the class or the selector doesn't change this.
- A class literal in a class method (`Base foo`) calls the method directly, behind the same guard, when the running receiver is `Base` itself; otherwise it is an ordinary class send in the same process.
- Every path passes the real class reference as `self`.

See ADR 0142 and ADR 0153.

### Methods defined with `>>` in the class's file

The compiler folds such a method into the class before analysis and codegen, in `build`, `run`, `test` and the REPL. It gets a dispatch arm, static and direct calls, type checking and reflection, and browsing and the LSP don't treat it as an extension. On a `native:` actor a class-side one folds into the facade module (instance sends go to the backing `gen_server`, so instance-side ones are refused). A reload replaces the whole class, folded methods included. See ADR 0152.

### Secret fields

`secretFields` is read only when a value is shown, so building a value, reading a field and sending a message cost nothing extra. The body must be a literal list because the compiler reads it; that is also why a `ClassBuilder` class with such a method hides every field.

### ClassBuilder

The grammar form emits the same `ClassBuilder` protocol. Each block value is lowered by the compiler into the same dispatchable fun as a method in a file, which is why `self` and `super` resolve. See ADR 0038 and ADR 0084.

### Doc comments

Source, AST, compiled module, runtime: doc comments aren't stripped. Flags that native code reads must be tested against the alias members; `beamtalk_regex_tests` does it for `RegexOption` with the `type_aliases` metadata of the stdlib app.

## Messages

Guide page: [guide-messages.md](../guide-messages.md).

### When arithmetic and comparisons are bare instructions

- **Arithmetic** is the bare Erlang instruction if the operand's declared type is a number: a field annotated `:: Integer`, `:: Float`, `:: Number` or `:: Integer | Nil`. An untyped field always gets a run-time type test, whatever its default, since writers outside the class can store any object in it; the test sends the message to objects. The counter benchmark (`docs/development/benchmarks.md`) measured no slowdown.
- **A comparison** is bare only if the compiler proves the receiver's kind: a literal, or `self` in `Integer`, `Float`, `Character` or `String`. A receiver declared `:: Integer`, `:: Float`, `:: Number`, `:: Character` or `:: String` gets one inline test for that kind; any other a test for a number or character. A receiver that fails is sent the operator as a message. The reason: the BEAM's `<` is a total order that never raises, and a declaration isn't enforced at run time, so trusting it would answer `nil > 10` with `true`.
- The argument of a comparison skips its test only if it is proved: a number or character literal, `self` in a number class, or for a String receiver a String literal or `self` in `String`.

### A number on the left

It is the mirror image of receiver dispatch: no `generality` tower, no `perform:` retry. Each `FromNumber:` method is an ordinary typed method. Where both operand types are known at compile time, the call site compiles to the bare instruction. See ADR 0116.

### Equality and hash

The four equality operators are lowered to the Erlang BIFs, without method lookup (ADR 0002). `perform:` and `respondsTo:` reach the declarations in `ProtoObject`, whose bodies are the same BIFs. `x hash` is `phash2`. `Dictionary` uses map keys and `Set` compares with `=:=` in the runtime, as do `lists:member/2`, `ets` and receive patterns, so an override would be invisible to them. That is why it is an error to declare one.

`equals:` on a primitive receiver: a raw hit answers `true` without dispatch, a raw miss answers `false` without dispatch unless the receiver's class chain overrides `equals:`.

### Pipelines and cascades

`|>` is defined by its rewrite to nested sends; there is no run-time part. See ADR 0145. `then:` isn't inlined and isn't `sealed`, and its `aBlock` parameter is untyped on purpose, so a class's own `then:` overrides it without a compatibility warning.

## Blocks and Control Flow

Guide page: [guide-blocks-and-control-flow.md](../guide-blocks-and-control-flow.md).

### The Two Tiers

- **Control flow messages** (`whileTrue:`, `do:`, `collect:`, `timesRepeat:`, …) are compiled in place, as tail-recursive loops that carry the changed variables. No cost beyond the loop.
- **Tier 2:** for collection messages with a receiver of unknown type the standard library uses a `{Result, StateAcc}` protocol. A pure block costs nothing extra, one that changes variables about 65 ns per call.
- A block of any other method that assigns a captured local is a compile error, since the BEAM has no heap shared between a block and its method (`docs/beamtalk-principles.md` §4, [ADR 0041](../ADR/0041-universal-state-threading-block-protocol.md), [ADR 0133](../ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)).
- The list of messages in the diagnostic's note comes from `crates/beamtalk-core/src/state_threading_selectors.rs`, the one list that codegen reads.

### Local-Threading Producers

A construct whose blocks write a local of the enclosing method answers its value together with the writes, and the enclosing frame rebinds them ([ADR 0131](../ADR/0131-outer-local-rebinds-as-threaded-value-preludes.md)). It is accepted as a statement anywhere, and as a value where a producer lowers it: a method-root operand site, a frame site (arm, protected body, handler, loop or fold body), or a REPL site. Anything else is an "is not threaded back" error. Rejected:

- a cascade part, a conditional's receiver, an interpolation, a `match:` subject, a guard write: no statement boundary for the write to come back through;
- a statement in a `whileTrue:` condition whose loop body is no block literal; `detect:ifNone:` with a stored search block;
- `^` of a writing loop in a plain closure in an actor method; a value site in an actor's fold body;
- a loop that writes a local of its own conditional arm: accepted as a statement, and as the whole value of an assignment in the arm if the conditional is at the root of an actor or value-type method. Rejected as such a value in a class method, at an operand or literal site of the arm, and in the arms of `and:`/`or:` and lookup handlers. A conditional, `on:do:`, `ensure:` or `match:` in such an arm threads back as a statement, an assignment's value or the arm's value, in a class method as a statement or the arm's value.

The lookups `at:ifAbsent:`, `at:ifPresent:` and `at:ifPresent:ifAbsent:` are lowered in place behind a run-time check for a `Dictionary`. `Result tryDo:` is recognised only for the literal class reference `Result`. For collection messages of other classes, the check at run time asks whether the message resolves to a standard library method or trait, and whether the class defines any other collection message itself.

### Non-Local Returns

`^` in a real closure is a throw that the method catches, and the method then compiles all its `^` that way. A method whose only block `^`s are guards at its top level (`ifTrue:`, `ifFalse:`, `ifNil:`, `ifNotNil:` and the two-branch forms) compiles to plain branches. Measured with 0.12.0-edge (stack size at depth 1000 and 5000): one-branch guards, and two-branch forms on `n == 0`, are constant; `n > 0 ifTrue: [^…] ifFalse: […]` with `n :: Integer`, and `n == 0 ifTrue: [^…] ifFalse: [^…]` with a statement after it, still use the throw. For a guard whose receiver might not be a Boolean, this holds if the block is just `^` and a literal, a variable or a field. Otherwise the receiver must be a Boolean by construction (`true`, `false`, an equality comparison, an ordering comparison whose left operand is a literal or a typed parameter that is never rebound), or, for a one-branch guard, typed `Boolean` from declared return types.

### ifFalse:ifTrue:

With at least one literal block, and none that takes parameters, it is compiled as `ifTrue:ifFalse:` with the arms exchanged. Not for a `self`, `super` or class receiver, nor for the first message of a cascade: these are ordinary sends. The type checker resolves it under its own selector, so a `Boolean | C` receiver loses the Boolean narrowing in the arms.

### Type Checking of Writes and ^

- `^x`, where `x` can only be the error variant, is typed `Result(Never, E)`. The narrowing ends at any reassignment and doesn't hold in a block that rebinds `x`, or whose sibling block does. Known gap: a block that was stored before the guard and runs inside it may rebind `x` unseen.
- The body of a repeatable block is inferred with each outer local that it writes typed as the join of its type before the block and after every turn. Two repeatable blocks of one send see each other's writes. After three passes, locals that still change are `Dynamic`. A cascade on a block literal counts as repeatable.

## Names and Visibility

Guide page: [guide-names-and-visibility.md](../guide-names-and-visibility.md).

### How a class loads

1. The file is compiled to a BEAM module named `bt@class_name` (ADR 0016), in a package `bt@package@class_name`, in the standard library `bt@stdlib@class_name`.
2. The module's `on_load` hook registers the class with the class registry. A class of the same name is hot-reloaded.
3. The class records the path of its source file for `reload`.

### Metadata

`__beamtalk_meta/0` records the visibility (`public` or `internal`) as an atom, and the internal fields under `internal_fields`. The LSP and REPL completion use it to leave internal items out of the suggestions for other packages. It also has `beamtalk_version` and `otp_release` (binaries) if a known toolchain compiled the module (ADR 0098); attaching to a workspace and the tools use them to find stale modules without reading the build stamp on disk.

Visibility has no cost at run time (ADR 0071).
