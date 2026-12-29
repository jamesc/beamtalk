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

## Collections and Files

Guide page: [guide-collections.md](../guide-collections.md).

### Counted Loops over an Interval

`(a to: b) do: [...]` and `(a to: b by: s) do: [...]` with a literal block that writes a captured local or a field compile to the same counted loop as `a to: b do: [...]`. No `Interval` is built. The answers and errors are those of the `Interval`, and a hot-loaded replacement of `Interval>>do:` or `Integer>>to:` takes effect the next time the loop is entered.

### Block-Scoped File Handles

`open:do:` and `open:mode:do:` are lowered at the call site (ADR 0109): only the open touches the `File` class; the block and the close run in the caller. The owner of an `open:mode:` handle is found the same way for a static send and for `File perform: #open:mode: ...`. The descriptor is a BEAM process that lives exactly as long as its owner.

### Ets, Queue, Bag, AtomicCounter

- A named table made at the REPL has the session as its ETS `heir`, so it outlives the worker that evaluated the input.
- `at:increment:` is `ets:update_counter`, `at:update:` a compare-and-swap loop, `removeKey:ifAbsent:` is `ets:take`.
- `Queue` wraps Erlang's `queue`, `AtomicCounter` wraps `atomics`, `Bag` holds a `Dictionary` of counts.

## Patterns

Guide page: [guide-pattern-matching.md](../guide-pattern-matching.md).

### How a Type Pattern Tests the Class

See ADR 0107 and `match_validators.rs`.

- Built-in classes are tested with a BIF or an exact atom: `Boolean` with `is_boolean/1`, `True`, `False` and `Nil` as atoms. `Symbol` excludes `nil`, `true` and `false`, which are atoms too. `Bitstring` is `is_bitstring` and not `is_binary`.
- A class with no visible subclass is tested for its exact class first. Only an instance of another user class falls back to a lookup in the live class table. A class with visible subclasses always uses that lookup (`isKindOf:`).
- `Binary` is sealed with `String` as its only subclass, so its test is closed and takes constant time.
- A live supervisor is a 4-tuple tagged `beamtalk_supervisor`, not `beamtalk_object` as an actor, and no tagged map as a `Value`. The test accepts that tag in element 1 and compares the class name in element 2.
- A `Dictionary` is a bare map without `$beamtalk_class`. Its test checks that this key is absent, so that it doesn't match other values that are maps.

### Optional Map Keys

Required keys stay in the Erlang map pattern. An optional key is one `maps:get/3` with its constant default, or one `maps:find/2` if it has a type test. No closure is built and nothing is dispatched, so a pattern costs less than the `at:ifAbsent:` sends.

### Big Integers in Float Segments

A bignum that a float equals exactly is folded to that float. Any other stays an integer: a construction converts it at run time with `float/1`, whose result differs between OTP versions, and a pattern never matches. A size or `unit:` beyond `i64` is a compile error.

### Static Type of a Binary Construction

`Binary` if all sizes are known and their sum is a multiple of 8 (a `float` segment always counts as whole bytes), `Bitstring` if the known sum is not, otherwise `Bitstring | Binary`.

## Types

Guide page: [guide-types.md](../guide-types.md).

- A `late` slot is unassigned when its key is absent from the state map; `clearField:` removes the key (`maps:remove`), there is no sentinel value.
- `unguarded-late-read`: `terminate/2` dispatch is wrapped in a `try`, so an error there never surfaces. The check follows one level of self-sends from `terminate:` and `handleInfo:`.
- The definite-assignment check uses the same predicate as the runtime check for actors after `initialize` (ADR 0078, ADR 0124); its severity follows the open-world policy (ADR 0100).
- Inside a generic method a type variable resolves through the enclosing method's identity substitution: a rigid placeholder, never the callee's binding for a variable of the same name.
- Metatypes (`C class`, ADR 0083) are name-only: `C class <: Class <: Behaviour <: Object`.

## Generics, Protocols and Traits

Guide page: [guide-generics-protocols-traits.md](../guide-generics-protocols-traits.md).

- Generics are declaration-site, with positional substitution, and erased (ADR 0068). `Block` parameters are bivariant on purpose: several stdlib slots are declared loose (`to:by:do:`, `Tuple do:`, `BindingsView do:`, `Actor onExit:`). Shape parameter slots are contravariant only (ADR 0147).
- The `on:do:` inference applies to `Block>>on:do:` with a receiver that is a `Block` or `Block(R) | Nil`; a receiver of unknown type gets the inference but not the warning.
- `-spec` emission: alias references become `user_type`; the bare form without parameter names is emitted; `bt__` prefix because `erl_lint` refuses to redefine a built-in type. An alias of the standard library falls through to `any()`; one from a dependency gets its own `-type` in the module that uses it.
- Traits are flattened: after it, nothing trait-shaped is left for the type checker, dispatch, `super` or hot reload (ADR 0127). `Enumerable` forwards to `List` over a snapshot, so no block crosses a self-send.
- `Inspector` is one class with a `kind` tag; classification lives in the runtime shim (ADR 0095). Not built: evaluate on live actors, per-class `inspectorFields`, `sealedFromInspection`, push updates.

## Unions and Shapes

Guide page: [guide-unions-and-shapes.md](../guide-unions-and-shapes.md).

- `type` is recognised by three-token lookahead at the top level (`type`, uppercase identifier, `=`). Aliases expand before any checker runs; recursive ones are resolved lazily and unfolded one level at a time (ADR 0108, ADR 0164).
- Each condition has two sets of facts, one for true and one for false; `and:`, `or:` and `not` combine them, and `ifTrue:`, guards, lazy blocks and loops read the same facts.
- A singleton receiver resolves its messages against `Symbol`, except equality comparisons, so that hints about impossible comparisons still fire.
- An arm of a tail `match:` that is a bare `^expr` contributes `Never`; its type is put back into the method's return type only for the bare tail `match:`. Doing it for the whole body conflicts with the `then: [:x | ^x]` rule.
- `Boolean>>ifTrue:` and `ifFalse:` are declared without a return type; a solo send infers the union of `Boolean` and the block's type.
- Shape slots are recorded as `Dictionary` in class metadata, because it is stored as atoms (255 bytes). A shape emits `map()` in specs.
- `browse-type-aliases` rows carry `params` and `recursive`; see surface-parity.md.
- Tests for the `&` and `\` examples: `stdlib/test/set_theoretic_docs_examples_test.bt`, `test-package-compiler/cases/set_theoretic_operators/main.bt`.

## Actors

Guide page: [guide-actors.md](../guide-actors.md).

### Direct calls of class methods

A literal send of a class method that the class defines or inherits compiles to a guarded direct call (ADR 0166, decision 6b).

- While nothing that the call relies on has changed since the node started, a class module calls the method after one check of the class's guard. After such a change (until the node restarts), and always in code typed at the prompt or in a script, it reads one `persistent_term` key for the call target. The key holds the class reference that the method receives.
- The runtime installs the key only while the class's direct-call flag holds (`beamtalk_class_shadow_flags:direct_call_ok/2`; a runtime class-method fun turns it off), a dynamic send would run the same compiled method in the caller, and the method is still exported. Otherwise the call falls back to the ordinary class send.
- For an inherited method the call goes to the class that defines it, with the named class as `self`. When the named class, or one between the two, comes to define the selector, the send runs that method.
- Some methods inherited from `Actor`, `Supervisor`, `DynamicSupervisor` and `TestCase` are answered by the runtime, so sends of methods inherited from those four stay ordinary class sends.
- A reload, a new superclass, `removeSelector:`, a runtime class-method fun and the removal of the class erase the flag and the keys. A reload does so while the old code is still current, so a send of a dropped method answers what a dynamic send answers, never `undef`. The key names the class too, so after `renameTo:` a call site with the old name doesn't reach the new class.
- A descendant's flag is erased just after an ancestor's change is written, so for a moment its static send can still run the old code.
- The `new`/`new:` direct-construction verdicts of `Value` classes are baked into each module; the runtime checks them against the class's ancestors.

### Class-module ABI

Each compiled class module records the runtime ABI as `module_abi` (currently `10`) in `__beamtalk_meta/0`. Class registration, hot reload and the release upgrade preflight refuse a module whose value is missing or different, with `abi_mismatch`. Modules from before ADR 0153 have `class_var_abi` instead and are refused the same way. It is the backstop behind the build stamp: a change of `BEAMTALK_VERSION` already invalidates a normal build. The loader checks a module when it is loaded, not those that already run.

The list behind `restart_required` is derived from the compiler: `runtime/apps/beamtalk_runtime/include/beamtalk_inlined_methods.hrl`.

### Redaction of secrets

- Every actor has a compiled `format_status/1`; the lists of `secretState` and `secretSelectors` are baked into the module, so no user code runs while OTP formats a report.
- The separate `proc_lib` crash report and a supervisor's reports are redacted by a logger filter that the runtime installs. It covers the mailbox (`messages`) and the process dictionary (`dictionary`): pending `continueWith:` steps, messages set with `self after:`, reasons of `watch:then:`, and actor state held there. In the crash reason, those reports redact only a value stored under a secret slot's name in a Dictionary.
- OTP also sends a log event to the node that started the process (`remote_console`, `erl -remsh`, an attached IDE). The runtime redacts it before it leaves the node. After OTP stopped its forwarding process for overload (off by default), such events can be lost; they are never sent unredacted.

### Reserved names

`beamtalk_actor_registry:reserved_name/1` refuses every name that starts with `beamtalk_`, and:
`application_controller`, `code_server`, `erl_prim_loader`, `erl_signal_server`, `error_logger`, `erts_code_purger`, `file_server_2`, `global_group`, `global_group_check`, `global_name_server`, `inet_db`, `init`, `kernel_refc`, `kernel_safe_sup`, `kernel_sup`, `logger`, `logger_handler_watcher`, `logger_proxy`, `logger_std_h_default`, `logger_sup`, `net_kernel`, `net_sup`, `rex`, `socket_registry`, `standard_error`, `standard_error_sup`, `standard_error_writer`, `user`, `user_drv`, `user_drv_reader`, `user_drv_writer`.

### Other

- The Transcript's rule for showing an actor is in `beamtalk_actor_print`, shared with the REPL result encoder.
- A supervised named child is started through `{beamtalk_actor_registry, spawnAs, [Name, Module, ...]}`, so each restart registers the name again.
- `Class named:` checks the class through the `'$beamtalk_actor'` process-dictionary marker.
- The hibernation figures come from `runtime/perf/bench_hibernate.escript`, OTP 28.

## Supervision

Guide page: [guide-supervision.md](../guide-supervision.md).

- The settings methods run in the supervisor's `init/1`. A message to `self` there is OTP's `calling_self`, which becomes `supervisor_start_failed` with a hint.
- A nested `X supervisionSpec` becomes the child spec `{beamtalk_supervisor, start_supervisor_child, [Module, Args]}`, which calls `Module:start_link(Args)`.
- A named spec emits a `#spawnAs:` or `#spawnWith:as:` start function, so the name is registered in the same call that starts the process.
- `DynamicSupervisor` has no `which:`: `simple_one_for_one` children are known by pid only, and `supervisor:which_children/1` copies the whole list. `startChild:name:` with `named:` is a `whereis/1` lookup. `simple_one_for_one` also has one child spec for all children, so there is no `childShutdown` per child.
- `ProcessNavigation` is a thin wrapper over `supervisor:which_children`. `SupervisionNode>>status` is a `sys:get_status` with a timeout. `beamtalk_process_navigation:from(Root, Limit)` shows all children of a truncated pool; Beamtalk has no message for it.

## Calling Erlang

Guide page: [guide-erlang.md](../guide-erlang.md).

### Turning Off the Result Conversion

Only for modules of the Beamtalk runtime and standard library: the names `beamtalk_*` are reserved, and a package with such a native module doesn't build.

A module whose functions return user data (`Ets` hands back what was stored, so `#ok` must stay `#ok`) exports `beamtalk_ffi_raw_results/0` with the spec `-> true`. `beamtalk_erlang_proxy` then passes its results through, and the compiler calls it without the proxy. Opt out only if no function signals success or failure with `ok`, `{ok, _}` or `{error, _}`. The inferred types don't change: a spec of `-> ok` or `ok | {error, _}` still gives `Result`, so don't use one there.

### The Type of an FFI Result

The rule is in `beamtalk_spec_reader:format_result_type/2`. The proxy always wraps the reason, so the error side is `Exception`, whatever the spec says; a `#beamtalk_error{}` reason wraps to an `Error` subclass and gives `Error`. A union of atoms that are only `ok` and `error`, or one of them alone, is a `Result`; a union with other atoms is a singleton union, though the coercion at run time doesn't know the spec ([ADR 0076](../ADR/0076-ok-error-tuple-to-result-at-ffi-boundary.md), ADR 0121).

### Class-Side signal

`Error signal: m`, `signal:reason:` and `signalKind:class:selector:hint:` to a class literal raise through the primitive, without a class send, while the send still resolves to `Exception`'s compiled method. A `class signal:` override, in the class, in an ancestor or added by a hot reload, takes the ordinary send, also from call sites compiled before it, and runs with the receiving class as `self`. `e stackTrace` builds its `StackFrame` objects on each read, so class names are resolved then.

### Where the Types Live

`beamtalk_result:t/0,2` in `runtime/apps/beamtalk_stdlib/src/beamtalk_result.erl`, `beamtalk_error:t/0` and `error/0` in `runtime/apps/beamtalk_runtime/src/beamtalk_error.erl`.

## Changing Running Code

Guide page: [guide-live-code.md](../guide-live-code.md).

### Direct Calls to a Class Module

A send whose receiver has a static type naming a `Value` or `Object` class (sealed or open), or `self` in such a class, compiles to a guarded direct call: when the receiver's class tag is exactly that class, the call goes to its compiled module, otherwise (a subclass instance, a wrong annotation) to the dynamic send. `Integer`, `List`, `Dictionary`, `Float`, `Symbol`, `True`, `False`, `UndefinedObject`, `Block`, `Tuple`, `Reference` and `Port` receivers use the representation test that the dynamic send routes on (`is_integer`, `is_list`, a map with no class tag). `String` and `Pid` do so except for the selectors that the dynamic send answers outside their module, such as the byte selectors that `String` shares with `Binary` (`byteAt:`, `asHex`). The list is `special_selectors` of the `String` row in `tagged_map_routing_conformance.json`; the runtime conformance tests check it against `beamtalk_primitive`. A method added to `String` never moves another selector.

`Binary`, `Boolean`, `Bitstring`, `Character`, abstract classes, `Object`, `Value`, actors, supervisors and exceptions always send dynamically. The result is what a dynamic send answers (ADR 0025 amendment). Patches, `removeSelector:` and a reload into the same module act inside the module, so direct calls see them. A built-in class can be neither removed nor redefined into another module.

### Class Methods Made from Funs

`removeSelector:` on the class side checks the runtime class-method fun first (`ClassBuilder classMethods:`), then the compiled class method, the order in which dispatch resolves them. A static send compiled while the fun was installed takes the change on its next call. `X class includesSelector:` answers `true` while the fun is installed. Erlang code can't install a bare fun as a class method; send `compile:source:` through the executor instead.

### Dispatch After a Removal

Dispatch walks the class chain live, with no flattened method table (ADR 0032), so removing an override exposes the inherited method at once.

### Flush

A flush splices each text into its byte span, without printing the AST, writes `<file>.tmp` and renames it. The module that an edit installed isn't rolled back when autoflush fails, because live actors may hold closures of it. An entry records text, prior text, byte span and epoch. Each start of a workspace has a new epoch.

### Re-Check of Dependents

Candidates come from `beamtalk_xref` (ADR 0087), keyed by selector and the inferred receiver type (ADR 0115). A sender whose receiver type can't reach the changed class or side is dropped before the check. Kept as candidates: untyped (`dynamic`) sends, sends indexed by a live patch (always recorded as `dynamic`), rows compiled without a type, and types that resolve to no loaded class or protocol. The number per reload is capped. One level, not transitive; proxy-routed calls (ADR 0104 §4) are invisible. Severity follows ADR 0100: a removed selector on a closed receiver is a hint.

### Shape Version of an Actor

The state map of a live actor has the internal key `'__shape_version__'`, written by `init/1` (absent means 1) and updated after a migration. No reflection shows it. `native:` classes have no generated `init/1` and `code_change/3` to carry it. The versioned envelope `pack/1` / `unpack/1` is runtime only (ADR 0123). A reconcile looks at `late` fields before the default and typed rules (ADR 0124 §8). `sys:get_state` and `sys:get_status` are handled by a suspended process, ordinary gen_server calls are not.

## Workspace and Reflection

Guide page: [guide-workspace-and-reflection.md](../guide-workspace-and-reflection.md).

### Text and Bytes

Every launcher boots the node with `-kernel standard_io_encoding unicode` and `+fnu`, so text, arguments and file names are UTF-8 under any locale. `Console writeBytes:` switches the device to latin1 for one write and then restores the encoding, in a helper process under a node-local lock: a caller that is killed can't leave stdout in latin1, and concurrent calls take turns. The REPL's capture device refuses the switch and encodes as UTF-8. The shared `user` device doesn't give the raw bytes of stdin, so invalid UTF-8 can't be detected there. The CLI doesn't change the code page of a Windows console (no `SetConsoleOutputCP`, no `chcp`).

### Transcript from Another Node

A process started from another node prints through the Logger here, and its lines also go to its group leader on that node, without waiting. If `sys.config` gives `beamtalk_transcript_log` another handler module, that copy goes through OTP's `logger_proxy`, whose queue drops events when very many wait.

### Removing and Renaming

`removeFromSystem` purges the BEAM module and the derived registries: xref, protocol conformance, compiler cache, workspace source. `renameTo:` takes reference positions from the compiler's syntax tree, not from text; `referencesTo:` covers methods, the compiler covers class declarations. The reference index has no entries for live patches. The new name is checked again once the rename holds its locks. Both runtime renames and the language server's rename run the cases in `runtime/apps/beamtalk_runtime/test/fixtures/rename_references_conformance.json`.

A rename entry in the ChangeLog has `sites` (rewritten and flushed) and, for a method, `candidate_sites` (possible senders, never rewritten). `ChangeEntry` has no accessor for them. `revert:` restores each recorded site and doesn't search again. A class removal is flushed by a rename in the same file system and an unlink, so a crash leaves a file that can be recovered.

The LSP gets `CreateFile` and `DeleteFile` operations whether or not the file is open, a `TextDocumentEdit` per site for a method rename, `TextEdit`s through `changes` for the references of a class rename, and `beamtalk-lsp/documentMoved` instead of `RenameFile`, which VS Code ignores when the old path is gone.

### Root Package

Every launcher records the root package as the `beamtalk_runtime` app-env key `root_package`, from `beamtalk.toml` (`beamtalk release` writes it into `sys.config`), and loads the package's `.app`. `Package classes` reads that `.app`; a sync refreshes the list in memory from the class registry, and only `beamtalk build` rewrites the file. `Program exit:` is `init:stop(N)`.

### Bindings

An evaluation works on a snapshot of the session state, so session writes are applied at its end. Workspace bindings are in a shared ETS table and are written at once.

## Watching a Running System

Guide page: [guide-observability.md](../guide-observability.md).

### Telemetry

`Telemetry` is `native: beamtalk_telemetry`: each method is a `self delegate` pass-through to the runtime module, so a wrapped error names `Telemetry` and the selector. Event names go to `telemetry` as atom lists (`[myapp, cache, miss]`). An emit costs about 0.2 to 0.4 µs more than a raw `telemetry:execute/3` (`docs/development/benchmarks.md`). `hasHandlers:` asks `telemetry:list_handlers/1`.

`Tracing` records its stats directly on the send path; they don't use the dispatch events. Amendments of ADR 0069 cover the opt-in stats, dispatch events and lifecycle events.

### Announcements

- There is no process per announcer. Subscriptions are rows in a shared ETS table, and the announcing process looks up the subscribers itself, by walking the event's superclass chain.
- `announce:`: each subscription with a runnable handler has one long-lived delivery process. A subscription made in a handler belongs to that process, so it lives as long as the outer subscription.
- `announceAndWait:`: each handler runs in a short-lived process that is monitored and not linked. A subscription made in it ends with that process. The limit bounds the whole wait; handlers that still run then are killed. It isn't ordered against events of `announce:`.
- `doOnce:` subscriptions are consumed atomically (`ets:take/2`), so they fire once also with several announcers at the same time.
- `SystemAnnouncer` is asynchronous only, because gathering the answers of many subscribers under rapid system events would start an unbounded number of processes.
- The announcement classes are in stdlib and runtime, not in a package, because the runtime itself publishes with them.

## Several Nodes

Guide page: [guide-distribution.md](../guide-distribution.md).

- A `Value` crosses in an envelope with its shape version (ADR 0123, 0125). A class object crosses as a by-name reference, a metaclass as `{'$beamtalk_metaclass_ref', Name}`, resolved in the receiver's class registry.
- An older peer: a class object that skips the wire (an FFI or `erpc` result, a raw message) and is nested deeper than the result or an `{ok, _}` payload is not `==` to this node's class, but messages to it work. Nodes from before BT-5939 can't exchange class or metaclass objects with this release (ADR 0158).
- The resolver for a global name after a split compares node names, not start times, because hosts' clocks need not agree. It never uses OTP's default `exit(Pid, kill)`. "No Beamtalk actor" includes an actor started by an older runtime during a rolling upgrade.
- `NodeShapeSkew`: a node compares its `Beamtalk shapeManifest` with each peer's. Classes that change together are checked in one round trip per peer, at most half a second after the first change, unless a check of that peer still runs. Changes made meanwhile wait for it, up to the remote-call timeout for a slow peer.

## Names and Visibility

Guide page: [guide-names-and-visibility.md](../guide-names-and-visibility.md).

### How a class loads

1. The file is compiled to a BEAM module named `bt@class_name` (ADR 0016), in a package `bt@package@class_name`, in the standard library `bt@stdlib@class_name`.
2. The module's `on_load` hook registers the class with the class registry. A class of the same name is hot-reloaded.
3. The class records the path of its source file for `reload`.

### Metadata

`__beamtalk_meta/0` records the visibility (`public` or `internal`) as an atom, and the internal fields under `internal_fields`. The LSP and REPL completion use it to leave internal items out of the suggestions for other packages. It also has `beamtalk_version` and `otp_release` (binaries) if a known toolchain compiled the module (ADR 0098); attaching to a workspace and the tools use them to find stale modules without reading the build stamp on disk.

Visibility has no cost at run time (ADR 0071).

## Tests and Warnings

Guide page: [guide-tests-and-warnings.md](../guide-tests-and-warnings.md).

### Where @expect Is Evaluated

One function, `apply_expect_directives`, applies the directives at the end of both diagnostic pipelines: `collect_diagnostics` (`beamtalk lint`: parsing, lint passes, semantic analysis) and `compute_project_diagnostics` (`build`, `test`, the LSP: semantic analysis and all later passes). Both use the same analysis entry points, so a diagnostic that both can produce is treated alike by both.

A directive is stale if this run produced no diagnostic of a matching category whose span lies in the annotated expression or declaration, and the run checked every listed category. Lint-only categories (`lint`, `actor_state_abroad`, and `dead_assignment` if the annotated code contains a block) are therefore left alone outside `beamtalk lint`. The other source of `dead_assignment`, an assignment as a `match:` arm, is checked by every command. A directive in a protocol's provided method is never stale, because its diagnostics depend on which classes use the protocol.

Lint and build fill the FFI type registry with the same extractor (`extract_type_specs`, from the `.beam` files of OTP and the dependencies). The cache in `_build/type_cache/` is only a fast path, so the order of build and lint doesn't matter.

`@expect lint` exists for fixtures that pin a codegen shape on purpose, such as a trailing `^`.

Errors that no category removes, although they carry one: class-side `self.x` (`type`), a sealed-class violation (`inheritance`), `Actor new` (`actor_new`), and a misplaced `Foo >> sel` definition (class not in the same file, on a protocol, or on the instance side of a same-file `native:` actor).

### The setUp Check

The check accepts as last statement: a bare `self`, a field assignment, a `with<Field>:` send or a chain of them (nested or as a pipeline), a local bound once to such a send, and a cascade on `self` whose only `with<Field>:` message is its last. For a cascade with several `with<Field>:` messages, `cascade-drops-update` reports each dropped message and the `setUp` check stays silent, also when `setUp` ends in a local bound to the cascade. If `cascade-drops-update` can't prove every dropped message (for example a hand-written `with*:` without `-> Self`), the `setUp` warning is given.

### Pragmas

| Pragma | Meaning |
|---|---|
| `@primitive` | dispatch by selector; the selector is that of the method. Preferred |
| `@primitive "selector"` | the same with another runtime name: `class signal -> Never => @primitive "classSignal"` |
| `@intrinsic name` | the compiler generates the code inline |
| `@intrinsic "name"` | the dispatch act itself, such as `"=="`, and the life of an actor, such as `"actorStop"`. The actor ones call the runtime by name: a new one needs a clause in `beamtalk_actor:intrinsic_selector/1`, or a self-send raises `does_not_understand`, and one in `beamtalk_actor_send:sync_send_pid/4` before the general one, or a self-send calls itself without end |

All give the same AST node. They are allowed in the standard library only (or with `--allow-primitives`).

```beamtalk
// stdlib/src/integer.bt
+ other => @primitive
// stdlib/src/block.bt
value => @intrinsic blockValue
// stdlib/src/value.bt
class sealed new -> Self => @intrinsic basicNew
```

The unquoted intrinsics in use: `blockValue`, `blockValue1` to `blockValue3`, `blockValueWithArguments`, `whileTrue`, `whileFalse`, `unaryWhileTrue`, `unaryWhileFalse`, `repeat`, `onDo`, `ensure`, `basicNew`, `basicNewWith`, `hash`, `respondsTo`, `fieldNames`, `fieldAt`, `fieldAtPut`, `hasField`, `clearField`, `dynamicSend`, `dynamicSendWithArgs`, `error`, `erlangModuleLookup`, `erlangApply`, `classBuilderRegister`, `loggerInfo`, `loggerWarn`, `loggerError`, `loggerDebug` and their `...Meta` forms. `timesRepeat:`, `to:do:` and `to:by:do:` are ordinary methods. The quoted ones are in `stdlib/src/proto_object.bt` and `stdlib/src/actor.bt`.

Which mechanism: guarded dispatch, `@primitive`; the dispatch act itself (`==`, `class`, `perform:`) and the life of an actor, `@intrinsic`; plain pass-through to one Erlang module, `native:` with `self delegate`.

#### no_user_code

`size -> Integer => @primitive no_user_code` promises that the primitive never runs user code, whatever the argument. The compiler then leaves out the state-threading bracket around the call in an actor method (ADR 0137 § 4). `beamtalk build-stdlib` checks it: the class must be `sealed`, the pragma a bare `@primitive` (no `@intrinsic`, no quoted selector), and every parameter a primitive type or a sealed value type. See `docs/development/actor-state-cell.md`.

#### @unchecked(param)

Typed parameters of stdlib methods get a generated type check at method entry and at the call sites that bypass the callee (ADR 0160 § 9). `@unchecked(param)` takes one parameter out of it; the compile-time checker and block inference still use the declared type. It is part of the method head, after the return type and before `=>`, for a primitive and a Beamtalk body alike:

```beamtalk
/// unchecked(other): the reflected `*FromNumber:` hooks accept user numeric types
+ other :: Number -> Number @unchecked(other) => @primitive

/// unchecked(aBlock): evaluated only when the receiver is true; `false and: 42` stays accepted
and: aBlock :: Block(Boolean) -> Boolean @unchecked(aBlock) =>
  self ifTrue: aBlock ifFalse: [false]
```

Repeat the marker for several parameters. An unknown or repeated name, or a malformed marker, is a compile error. On a user class it compiles and has no effect. `just lint-unchecked-params` demands a line `/// unchecked(param): <reason>` in the doc comment directly above the method.

#### Actor spawn and new

`Actor>>spawn` and `spawnWith:` are no intrinsics: `actor.bt` has real bodies (`(Erlang beamtalk_actor_ffi) doSpawn: self`), used by dynamic dispatch. Static call sites compile to the class module's `spawn/0,1` (`beamtalk_actor_start:spawn_instance/4`) and `class_self_spawn`.

`Actor>>new` and `new:` have bodies that send `Exception signalKind:class:selector:hint:`. Both are found by the ordinary class-side look-up (ADR 0170). `new` then runs the generated `new/0` of the actor's module, which calls `beamtalk_actor_start:refuse_new/1` and raises the same error; `new:` runs the declared body. The type checker proves that these bodies diverge.

#### Loops, on:do: and ensure: through perform:

`whileTrue:`, `whileFalse:`, `repeat`, `on:do:` and `ensure:` are compiled at the call site when written literally. Through `perform:` and other dynamic sends they run a generic implementation: a runtime loop, or a runtime `try`/`catch`. Blocks that write an actor's field work there too. `respondsTo:` answers `true` for all five. `stateful_block_dispatch` is still raised by some collection messages (`beamtalk_collection.erl`).
