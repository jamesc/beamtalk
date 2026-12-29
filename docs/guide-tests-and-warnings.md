<!-- btfixture: learning/fixtures/counter.bt -->

# Tests and Warnings

Part of the [language guide](beamtalk-language-features.md): `TestCase`, `@expect` and compiler pragmas.

**On this page:** [Diagnostic Suppression (`@expect`)](#diagnostic-suppression-expect) · [Pragma Annotations (`@primitive` and `@intrinsic`)](#pragma-annotations-primitive-and-intrinsic) · [TestCase — BUnit Testing](#testcase--bunit-testing)

## Diagnostic Suppression (`@expect`)

The `@expect` directive suppresses a specific category of diagnostic on the immediately following expression. It is a first-class language construct (not a comment) parsed as an expression in any expression list. Directives stacked above one expression all apply to it. A directive is no part of what a method does: a method whose body is `self delegate` still delegates with an `@expect` above it.

<!-- btskip: shows `@expect` directives, which need an enclosing method -->
```beamtalk
@expect dnu
someObject unknownMessage   // DNU hint suppressed

@expect type
42 + "hello"                // type warning suppressed

@expect type
42 unknownMethod            // also suppresses method-not-found (DNU) hints

@expect unused
x := computeSomething       // unused-variable warning suppressed

@expect all
anything                    // any diagnostic suppressed (discouraged — use a specific category)

@expect unresolved_ffi, type
(Erlang some_module) someCall   // suppresses both categories on this one expression
```

**Combined form (BT-3387):** A single `@expect` can list more than one category, separated by commas, to suppress every listed category on the same following expression or declaration — useful when one expression genuinely triggers two independent diagnostics at once (e.g. an FFI call to an unknown module — outside the known-OTP list, the `beamtalk_*` modules, and the package's own dependency/native modules — whose return type is also inferred as `Dynamic`). The directive is only reported stale if *none* of its listed categories match a real diagnostic and the run checked every one of them; if at least one does, the directive is satisfied even though another listed category turned out unnecessary.

**Suppression categories:**

| Category | Suppresses |
|----------|-----------|
| `dnu` | Does-not-understand hints |
| `type` | Type mismatch warnings *and* method-not-found (DNU) hints |
| `unused` | Unused variable warnings |
| `type_annotation` | Missing or redundant type annotation warnings in typed classes |
| `inheritance` | Nothing today: the sealed-class/sealed-method constraint violations are errors, which no category suppresses (see below). Kept so existing directives parse; such a directive reports `@expect cannot suppress an error`. `actor_new` is the same: `Actor new` is always an error |
| `visibility` | A name or message that reaches an `internal` class or method from outside its package (see [Visibility and Access Control](guide-names-and-visibility.md#visibility-and-access-control-adr-0071)) |
| `unresolved_class` | A class name the compiler cannot find in the compilation unit, in an expression or a type annotation (`unknown type`); suppress it when the class exists at runtime |
| `unresolved_ffi` | An `Erlang module` reference whose module the compiler does not know (suppress it when the module exists at runtime) |
| `arity_mismatch` | An Erlang FFI call whose argument count differs from the function's arity |
| `sendability` | A block that captures a process-bound handle, or a value from code not loaded at the same version on the far node, and is sent to another process or node (`remote_code_mismatch` at run time) |
| `match_arm_block` | A `match:` arm whose body is a bare block literal, which answers the Block as a value and never runs its statements (skipped when every arm is a block) |
| `binary_string_compare` | A hint: a `Binary` compared to a `String`, or used as a key of a `Dictionary(String, V)` / element of a `Set(String)`, which is always false or a miss (ADR 0086) |
| `class_method_process_resource` | A class-side method that runs in the caller's process (ADR 0142) directly creates a resource tied to the caller (`ets:new`, `open_port`, `link`, `monitor`, timers, …) or acts on the caller (`self()`, the process dictionary, `process_flag`) (BT-4302). In a constructor (`new`, `new:`, `startLink`, `startLink:`) also through a helper of the same package (BT-7199) |
| `cascade_drops_update` | A non-final cascade message on a value receiver that answers an updated copy, which the cascade discards (`p withX: 5; withY: 10`, ADR 0145 § 3, BT-4512) |
| `discarded_update` | A non-final statement-level send on a value receiver that answers an updated copy, which is thrown away (`p withX: 5.` alone, ADR 0145 § 3, BT-4522) |
| `ffi_nested_string` | A `String` nested in a collection argument (`List(String)`, `Dictionary` keys/values, `Tuple`) to a stock Erlang call reaches it tagged; an Erlang comparison against raw binaries misses (BT-4243, see [Strings at the FFI boundary](beamtalk-native-erlang.md#strings-at-the-ffi-boundary)) |
| `actor_state_abroad` | A block that touches its actor's state where it runs outside the actor's process (ADR 0137) *(lint-only, see below)* |
| `dead_assignment` | `beamtalk lint`'s "assignment inside an escaping block" check *(lint-only, see below)* |
| `lint` | Style/redundancy findings: `beamtalk lint`'s unnecessary-parentheses, redundant trailing `^`, cascade-candidate, … passes, plus the unreachable-code / shadowed-variable / unattached-doc-comment advisories *(lint-only, see below)* |
| `all` | Any diagnostic on the following expression *(discouraged — use a specific category)* |

**Errors are not suppressible (BT-5725):** `@expect` removes warnings, hints and lints, never an error. No category, not even `all`, removes a diagnostic of error severity, whatever its category: an error stops compilation, so hiding it would only move the failure to a later stage with a different message, or let broken code through. Examples are the class-side `self.x` error ("a class has no slots", ADR 0153), which carries the `type` category, a sealed-class violation (`inheritance`), and a misplaced `Foo >> sel` definition: one whose class is not defined in the same file (ADR 0152), one on a protocol, or an instance-side one on a same-file `native:` actor (BT-5184). A directive whose only matching diagnostics are errors leaves them in place and reports `@expect cannot suppress an error` (a warning) instead of "stale". (A directive inside a protocol's provided method is never reported stale, because whether its diagnostics exist depends on which classes use the protocol, so it gets no such warning either.) To test a runtime guard behind a compile-time error, reach it through a dynamic send such as `Counter perform: #new`. Raising a soft category to `"error"` in `[diagnostics]` happens after `@expect`, so such a diagnostic can still be suppressed.

**Lint-only categories (`dead_assignment`, `lint`, `actor_state_abroad`):** the diagnostics these suppress are produced only by `beamtalk lint`'s dedicated passes, which `beamtalk build`/`beamtalk test`, the LSP, and the REPL never run. Those surfaces therefore leave such a directive alone — neither satisfied nor reported stale — and only `beamtalk lint` validates it (BT-3384). `@expect lint` exists for test fixtures that deliberately pin a codegen shape the style lint would otherwise tell you to rewrite (e.g. a trailing `^` whose explicit-return lowering is the thing under test); ordinary code should just take the lint's advice.

**`@expect type` for method-not-found diagnostics:**

`@expect type` suppresses DNU hints unconditionally. A common use-case is type-erasure boundaries where `Result.unwrap` (or any other method returning `Object`) causes the type system to lose track of the concrete type:

<!-- btskip: shows `@expect` directives, which need an enclosing method -->
```beamtalk
// Result.unwrap returns Object — the type system cannot verify 'size' exists
@expect type
self assert: someResult unwrap size equals: 10
```

This is preferred over `@expect dnu` at type-erasure boundaries because it communicates *why* the diagnostic appears: a type-system limitation, not intentional dynamic dispatch.

**Declaration-level `@expect`:** In addition to suppressing diagnostics on expressions, `@expect` can be placed before `uses:` lines, `state:`/`field:` declarations and method definitions inside a class body, and above a method written outside it (`Counter >> make => ...`). There it must be alone on its line and indented no deeper than the method; otherwise it belongs to the body above. An `@expect` at column 0 ends the class or protocol body above it when a definition follows: above a `Foo >> m` it is that method's, and above a class, protocol or `type` definition it covers that definition. A directive at the top of a file always covers whatever comes next, never something further down. For a class or protocol that is the header line and what is reported about the definition as a whole, not its members (put an `@expect` on each member that needs one); for a `type` alias it is the whole declaration. Below a class, but not a protocol, it can also cover a statement at column 0. On a method's header line, `a => @expect type. n foo` covers the statement that follows it. A `(` at column 0 below a class or protocol header, a `uses:` line, a `type` alias, a `state:` field or a protocol signature starts a statement; type parameters are written on the line of the name. This suppresses diagnostics that fire on the declaration itself:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
typed Object subclass: Collection(E)
  @expect type
  first => (Erlang erlang) hd: self asErlangList   // polymorphic return — suppress missing-annotation warning
```

Declaration-level `@expect` supports the same categories, combined-category lists, and stale-directive rules as expression-level `@expect`.

**Unknown categories are parse errors:** Writing an unknown category (e.g. `@expect selfcapture`) is rejected at parse time with an error listing the valid names. This prevents typos from silently suppressing nothing.

**Stale directives:** If `@expect` does not suppress any diagnostic (because no matching diagnostic exists on the following expression or declaration), the compiler emits a warning to prevent directives from silently becoming out of date.

`@expect` works inside method bodies, inside block bodies (e.g., `ifTrue: [...]`, `collect: [...]`, `whileTrue: [...]`), on declarations in class definitions, inside `Protocol define:` bodies (above a provided method, to suppress a provision diagnostic published in the protocol file — `beamtalk build` and `beamtalk lint` only; BT-3671), and at module scope (BT-2010).

**Where `@expect` is evaluated (BT-2851):** `@expect` directives are matched and applied by a single function, `apply_expect_directives`, called at the end of both diagnostic pipelines:

- `beamtalk lint` — after parsing, lint passes, and semantic analysis (`collect_diagnostics` in the CLI's `lint` command).
- `beamtalk build` / `beamtalk test` / the LSP — after semantic analysis and all post-analysis passes (`compute_project_diagnostics`, the unified pipeline from BT-2009).

"Stale" means: for a given `@expect` directive, *this specific diagnostic run* produced no diagnostic of a matching category whose span falls inside the annotated expression or declaration. Both pipelines share the same semantic-analysis entry points and the same matching logic, so a diagnostic that either surface can produce is treated identically by both — an `@expect` is not stale on one surface and legitimate on the other for the same diagnostic.

This includes Erlang FFI argument-type diagnostics (`@expect type` on a call like `Erlang lists reverse: 42`): both `beamtalk lint` and `beamtalk build`/`beamtalk test` type-check FFI calls against the same native-type registry, populated by the same extractor (`extract_type_specs`) from OTP/dependency `.beam` files. Earlier, lint read that registry only from an on-disk cache (`_build/type_cache/`) written by a *previous* `beamtalk build`; on a project that had never been built, the cache read returned nothing, lint silently skipped the FFI argument-type check, and any `@expect type` added to suppress the corresponding build-time diagnostic was then reported "stale @expect" by lint. Lint now calls the same live extractor build does — which still reads the on-disk cache as a fast path when it is fresh — so both surfaces populate the registry identically regardless of build order.

## Pragma Annotations (`@primitive` and `@intrinsic`)

The standard library uses pragma annotations to declare methods whose implementations are provided by the compiler or runtime rather than written in Beamtalk code.

There are two pragma forms:

| Pragma | Syntax | Purpose |
|--------|--------|---------|
| `@primitive` | Bare (no selector) | **Selector-based dispatch**, selector inferred from the enclosing method. Equivalent to `@primitive "sel"` where `sel` is the method's own selector. Preferred form. |
| `@primitive "selector"` | Quoted selector | Same selector-based dispatch, but with an **explicit selector override** — used when the runtime function name differs from the method selector (e.g. class-side aliases like `signal => @primitive "classSignal"`). |
| `@intrinsic name` | Unquoted identifier | **Structural intrinsic** — the compiler generates specialized code inline. Used for spawning, block evaluation, control flow, reflection, etc. |

Both forms are semantically equivalent at the compiler level (they produce the same AST node), but the naming convention distinguishes their intent:

**`@primitive` (bare or quoted)** — runtime-dispatched method implementations. A bare `@primitive` infers its selector from the method, so the explicit string is only needed for genuine renames:
<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// In stdlib/src/integer.bt — bare form, selector inferred ('+' and 'asString')
+ other => @primitive
asString => @primitive

// In stdlib/src/exception.bt — explicit override (method 'signal' → runtime 'classSignal')
class signal -> Never => @primitive "classSignal"
```

**`no_user_code` (stdlib only).** A selector-based `@primitive` may end with the word `no_user_code` on the same line. It promises the primitive never runs user code for any argument, so the compiler can skip the state-threading bracket around the call in an actor method (ADR 0137 §4):

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// In stdlib/src/list.bt
size -> Integer => @primitive no_user_code
isEmpty -> Boolean => @primitive no_user_code
```

The promise is checked when the stdlib is built (`beamtalk build-stdlib` fails on a bad mark): the class must be `sealed`, the pragma selector-based (not `@intrinsic`, not an explicit quoted selector), and every parameter a primitive type or a sealed value type (a block or an open class could run user code). It is for stdlib authors; `stdlib/src/` is its only use, and the stdlib tests run through it. See [actor-state-cell.md](development/actor-state-cell.md).

**`@unchecked(param)` (stdlib only, ADR 0160 §9).** The stdlib's typed parameters get a generated argument type check at method entry and at the call sites that bypass the callee. `@unchecked(param)` opts one parameter out of that check while its declared type stays for the compile-time checker and block inference. There is **one spelling for both body kinds**: it is a property of the method head, written after the return type (if any) and before `=>`, so a `@primitive` body and a Beamtalk body write it the same way:

<!-- btskip: stdlib method-signature sketch (pragmas and a primitive body), not evaluable source -->
```beamtalk
// A primitive body: `5 + aMoney` reaches `Money>>plusFromNumber:` (ADR 0116)
/// unchecked(other): the reflected `*FromNumber:` hooks accept user numeric types (ADR 0116)
+ other :: Number -> Number @unchecked(other) => @primitive

// A Beamtalk body
/// unchecked(aBlock): evaluated only when the receiver is true; `false and: 42` stays accepted
and: aBlock :: Block(Boolean) -> Boolean @unchecked(aBlock) =>
  self ifTrue: aBlock ifFalse: [false]
```

Grammar: `@unchecked(` *parameter-name* `)`, zero or more, in the method head after the optional `-> Type`. A method with several unchecked parameters repeats the marker: `@unchecked(i) @unchecked(v)` (Beamtalk has no list comma). The name must be one of the method's own parameters: `@unchecked(other)` on a method with no parameter `other`, a repeated name, or a malformed marker is a compile error. A marker on a user class compiles but has no effect, since only stdlib methods get generated checks.

`just lint-unchecked-params` requires every unchecked parameter to carry a reason in the `///` block directly above the method, as a line `/// unchecked(param): <reason>`.

**`@intrinsic` (unquoted)** — compiler structural intrinsics:
<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// In stdlib/src/block.bt
value => @intrinsic blockValue
whileTrue: bodyBlock => @intrinsic whileTrue

// In stdlib/src/value.bt
class sealed new -> Self => @intrinsic basicNew

// In stdlib/src/object.bt
hash -> Integer => @intrinsic hash
```

The structural intrinsics in use: `blockValue`, `blockValue1`–`blockValue3`, `blockValueWithArguments`, `whileTrue`, `whileFalse`, `unaryWhileTrue`, `unaryWhileFalse`, `repeat`, `onDo`, `ensure`, `basicNew`, `basicNewWith`, `hash`, `respondsTo`, `fieldNames`, `fieldAt`, `fieldAtPut`, `hasField`, `clearField`, `dynamicSend`, `dynamicSendWithArgs`, `error`, `erlangModuleLookup`, `erlangApply`, `classBuilderRegister`, and the logger intrinsics `loggerInfo`, `loggerWarn`, `loggerError`, `loggerDebug` with their `...Meta` forms. `timesRepeat:`, `to:do:` and `to:by:do:` are ordinary Beamtalk methods, not intrinsics.

**`Actor>>spawn`/`spawnWith:` (BT-3072).** Unlike the intrinsics above, `spawn`/`spawnWith:` are *not* `@intrinsic` — `actor.bt` declares real FFI bodies (`(Erlang beamtalk_actor_ffi) doSpawn: self`). The compiler's static `Counter spawn` / `self spawn` call sites still lower directly to the class module's `spawn/0,1` (one call to `beamtalk_actor_start:spawn_instance/4`) and to `class_self_spawn` — the declared body is the documented source of behaviour for the dynamic dispatch path, mirroring `spawnAs:`/`spawnWith:as:`'s existing FFI-body shape. See `stdlib/src/actor.bt`.

**`Actor>>new`/`new:` (BT-3074).** Also not `@intrinsic` — `actor.bt` declares real bodies that send `Exception signalKind:class:selector:hint:` (BT-3042), the general-purpose pure-Beamtalk way to raise a named error kind with a hint. Both are found by the ordinary class-side look-up ([ADR 0170](ADR/0170-constructors-by-ordinary-look-up.md)). For `new` it then runs the generated `new/0` of the actor's module, one call to `beamtalk_actor_start:refuse_new/1`, which raises the same error; for `new:` it runs the declared body. The type checker correctly proves these bodies diverge via the class-side keyword send to `Exception signalKind:class:selector:hint:` (BT-3075 unified the type-string resolver).

**Relationship to `native:` (ADR 0101).** `@primitive` and `@intrinsic` cover native BEAM *value types* and compiler *substrate*. A third mechanism, the class-level `native:` declaration with `=> self delegate` bodies, covers whole-class **delegation** to a single Erlang module (a stateless `Object` such as `Stream`, or an `Actor` gen_server). Pick by what the method needs: guarded dispatch → `@primitive`; the dispatch act itself (`==`, `class`, `perform:`, actor lifecycle) → `@intrinsic`; pure pass-through to one module → `native:`. See [`native:` for stateless Objects](beamtalk-native-erlang.md#native-stateless-objects--native-for-object).

**`whileTrue:`/`whileFalse:`/`repeat`/`on:do:`/`ensure:` via `perform:` (BT-2908).** These five structural intrinsics have real semantics only at the call-site interception the compiler recognizes for a literal message send (e.g. `[cond] whileTrue: [body]` written directly in source). Reaching the compiled method body through any other dispatch path — `perform:`, `perform:withArguments:`, or other generic/dynamic sends — used to resolve to a placeholder and raise a misleading `does_not_understand` naming the wrong (internal) selector. This is now handled the same way BT-2812/BT-2888 handle it for `value*`/`do:`/`collect:`/etc.: a **Tier 1** (pure) condition/receiver/handler/cleanup block gets a real generic implementation — a runtime loop for `whileTrue:`/`whileFalse:`/`repeat`, a runtime `try`/`catch` for `on:do:`/`ensure:` — since neither needs the block's literal AST, only its (opaque, already-evaluated) fun value. A **Tier 2** (stateful, ADR-0041) block reached this way raises a clear `#stateful_block_dispatch` error instead, since a generically-dispatched call site has no live `StateAcc` to thread mutations through. `respondsTo:` returns `true` for these selectors either way, since the method genuinely is defined.

## TestCase — BUnit Testing

`TestCase` is a `Value subclass:` — setUp returns a new self with fields set (functional pattern), matching Erlang's EUnit and Elixir's ExUnit. The test runner threads the setUp return value to each test method. Each test gets a fresh copy, so tests cannot corrupt state for each other.

A test asserts with `self assert:equals:` and the other assertion methods. A `// =>` comment in a `TestCase` method is not checked, and the compiler warns about it; `// =>` asserts only in `.btscript` expression tests and documentation examples.

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
TestCase subclass: CounterTest
  field: counter = nil

  setUp => self.counter := Counter spawn

  testIncrement =>
    self.counter increment.
    self assert: (self.counter getValue) equals: 1
```

For multiple fields, chain the assignments — the LAST statement is what the runner threads through as `self`:

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
TestCase subclass: IntegrationTest
  field: db = nil
  field: cache = nil

  setUp =>
    self.db := DB connect
    self.cache := Cache spawn

  testLookup =>
    self.cache at: "key" put: "value".
    self assert: (self.cache at: "key") equals: "value"
```

**Key points:**
- Declare test instance variables with `field:` (not `state:`) since TestCase is a Value subclass
- `self.field := value` in the LAST statement of `setUp` returns the updated self — this is a special case for value-type field assignment (BT-833/BT-900), not the general rule that an assignment evaluates to the assigned value.
- Each test method receives the setUp'd value as `self` — mutations to actor references work normally, but `self` itself is immutable

**Any statement after the last `self.field := value` silently drops that field** (BT-3391) — `setUp`'s return value is always its last expression's value, and only a trailing field assignment (or bare `self`) evaluates to the updated self. Adding one more line after your last assignment — a `super setUp` call, a log line, an unrelated local — makes `setUp` return THAT statement's value instead, and every field set above it reads back as its default in every test method, with no compile or runtime error:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
setUp =>
  self.db := DB connect
  self.cache := Cache spawn
  Transcript show: "set up".   // <- adding this line breaks self.db and self.cache!
```

Fix it by ending with an explicit trailing `self`:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
setUp =>
  self.db := DB connect
  self.cache := Cache spawn
  Transcript show: "set up".
  self   // <- carries both field mutations forward
```

`beamtalk build`/`beamtalk lint` warn when a `setUp` mutates a field — via `self.field := value` or a `with<Field>:` send — and its last statement isn't a bare `self`, another field assignment, a `with<Field>:` send (or a chain of them, nested or written as a `|>` pipeline), or a cascade on `self` whose only `with<Field>:` message is its last.

A cascade on `self` with more than one `with<Field>:` message does not return the updated self either ([ADR 0145](ADR/0145-cascade-pipeline-semantics.md)). A cascade sends every message to the original receiver, so on a value each `with*:` returns its own copy and the cascade's value is the last message's result alone — every `with*:` before the last is silently dropped. The general `cascade-drops-update` warning reports this at each dropped message (here, `withCounter:`), so the `setUp` check adds no second warning of its own for this shape — also when `setUp` ends in a local bound to such a cascade (BT-4573). One `@expect cascade_drops_update` on the statement silences it. If `cascade-drops-update` cannot prove every dropped message (for example, one is a hand-written `with*:` method with no `-> Self` return annotation), the `setUp` warning above still fires. Turning `cascade-drops-update` off under `[diagnostics]` opts the project into fan-out cascades on values, so this shape then gets no warning at all. Chain the sends with a [pipeline](guide-messages.md#pipelines--adr-0145) instead, so each one applies to the previous result:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Wrong — `self withCounter: 1; withDb: 2` keeps only `db`; `counter` stays at its default
setUp => self withCounter: 1; withDb: 2

// Right — each send receives the copy the previous one returned
setUp => self withCounter: 1 |> withDb: 2

// Also right — the nested form the pipeline stands for
setUp => (self withCounter: 1) withDb: 2
```

Chained `with*:` setters (`self withCounter: (Counter spawn)`) remain a valid alternative to `self.field := value` — each `with*:` call itself returns the fully updated self, so the chain's own last call already carries every field set through. This only holds when the `with*:` chain is itself the trailing statement of `setUp`: like a bare `self.field := value`, its self-preserving return value only threads through when nothing follows it — the same trap applies, and `beamtalk lint` (BT-3391/BT-3395) warns for both forms.

### Suite-Level Setup — setUpOnce / tearDownOnce

For expensive fixtures shared across all tests in a class (database connections, ETS tables, supervisor trees), override `setUpOnce` and `tearDownOnce`. These run once per class, not once per test.

`setUpOnce` returns a fixture value accessible in each test method via `self suiteFixture`:

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
TestCase subclass: DatabaseTest
  setUpOnce => Database connect: "test_db"
  tearDownOnce => self suiteFixture close

  testQuery =>
    result := self suiteFixture query: "SELECT 1"
    self assert: result equals: 1

  testInsert =>
    self suiteFixture execute: "INSERT INTO t VALUES (1)"
    self assert: (self suiteFixture query: "SELECT count(*) FROM t") equals: 1
```

**Lifecycle order:** `setUpOnce → (setUp → test → tearDown)* → tearDownOnce`

**Key points:**
- `setUpOnce` returns the fixture value (any type). The default returns `nil`.
- `tearDownOnce` accesses the fixture via `self suiteFixture` for cleanup.
- `self suiteFixture` answers `nil` inside `setUp`: the runner injects the fixture before each test method, after `setUp` has run. Read it in the test methods and in `tearDownOnce`.
- `tearDownOnce` runs even if tests fail.
- An error in `tearDown` or `tearDownOnce` does not change a test's result. It is logged as a warning (`beamtalk test --show-logs`).
- If `setUpOnce` raises an error, all tests in the class fail with a clear message.
- Per-test `setUp`/`tearDown` still run for each test, providing both shared and per-test state.

### Messages That Nobody Understands

A cast (`worker foo!`) that the actor has no method for is an error in the log, and
the actor carries on. So that a test doesn't pass over one, `beamtalk test` fails a
test during which it was logged. The message belongs to the test that started the
actor, also when tests run in parallel. A cast that arrives after the test has
ended is too late to be seen, so send the actor an ordinary message after it: its
answer shows that the cast has arrived.

An actor that `setUpOnce` starts belongs to the class and not to one test. A cast
that it has no method for is in the log, and fails no test.

A test that does it on purpose names the selector first:

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
testAnOldWorkerIgnoresNews =>
  self allowUnknownCast: #news:
  self.worker perform: #news: withArguments: #(1)!
  self assert: self.worker count equals: 0
```

`allowUnknownCast:` doesn't check that the cast was sent. Only `beamtalk test` fails
such a test. In the REPL, and over MCP, the error is in the log.

### Waiting for a Condition — waitUntil:

`self waitUntil: [condition]` runs the block every few milliseconds until it answers `true`, for up to 20 seconds; `self waitUntil: [condition] timeout: limit` takes the limit in milliseconds or as a `Duration`. When the limit is reached the test fails, saying how long it waited. An error raised by the block fails the test at once, as itself. Where there is a reply or an exit to wait for, wait for that instead: call the actor, or monitor it.

```beamtalk
TestCase subclass: WaitingTest

  testTimerFires =>
    fired := AtomicCounter new: #waitingTestFired
    Timer after: 10 do: [fired increment]
    self waitUntil: [fired value =:= 1]
    fired delete
```

### Property Tests — Generated Cases

A property test states a law and lets the runner look for a value that breaks it ([ADR 0163](ADR/0163-property-based-testing-in-bunit.md)). `self forAll: anArbitrary check: [:value | ...]` runs the block on generated values, 100 by default, and fails with the smallest value it can find. An `Arbitrary` is built with the class-side constructors of `Arbitrary` and can be tried in the REPL with `sample:seed:` (the same seed always gives the same values):

```beamtalk
(Arbitrary integerFrom: 1 to: 6) sample: 5 seed: 42
// => #(5, 2, 3, 5, 4)
((Arbitrary listOf: Arbitrary byte maxSize: 3) sample: 2 seed: 1) allSatisfy: [:l | l class =:= List]
// => true
((Arbitrary integerFrom: 1 to: 3) map: [:n | n * 10]) sample: 4 seed: 7
// => _
```

`map:`, `bind:` and `filter:` reshape an `Arbitrary`. `Arbitrary oneOf:`, `elements:`, `frequency:`, `listOf:`, `tuple:`, `dictionaryOf:to:` and `recursive:base:` build structure from other Arbitraries; `Arbitrary constant:` is a fixed value. Every `Arbitrary`'s simplest value is its all-zero choice (`0`, `false`, `""`, the empty list, the first element), which is what a failure shrinks toward, so put the simplest alternative first.

```beamtalk
TestCase subclass: ListLawsTest

  class propertyCases -> Dictionary => #{#testConcatLength => 200}

  testReverseTwice =>
    self forAll: (Arbitrary listOf: Arbitrary integer) check: [:xs | xs reversed reversed =:= xs]

  testConcatLength =>
    self forAll: (Arbitrary listOf: Arbitrary integer) and: (Arbitrary listOf: Arbitrary integer) check: [:a :b |
      self assert: (a ++ b) size equals: a size + b size]

  testEvenSquaresAreEven =>
    self forAll: Arbitrary integer check: [:n |
      self assume: n isEven.
      (n * n) isEven]
```

A case **fails** when the block raises (a failed `assert:`, `does_not_understand`, any error) or answers `false`; any other answer passes, so a block can end on an assertion or on a plain Boolean. `self assume: cond` discards the case instead of failing it; discards from `assume:` and `filter:` are counted together, and a property that discards more than 10 cases per accepted case fails with a message naming which one. `forAll:and:check:` takes two Arbitraries; use `Arbitrary tuple:` for more. `class propertyCases` sets the case count per selector, and `class propertyCaseLimits` (default 1,000 ms) the deadline for one case, so a case that hangs fails at that case with a replay token.

**`setUp` runs once per property test, not once per case.** A case that changes shared state (an actor made in `setUp`, a registered name, a table, a file) must reset it at its start, inside the block, or build what it needs there. Each case runs in its own worker process, which is killed when the case ends, so linked processes and ports are cleaned up. `spawn` and `spawnAs:` don't link the actor they start, so a kill does not reach it. An unnamed one is left running. A named one (`spawnAs:`, `registerAs:`, a `Supervisor`) that the case started is stopped after the case, so that the next case can take the name. `forAll:check:ensure:` takes a third block that runs after every case (and every shrink), in the test process, with the generated value, for the rest of what a kill does not reach: an unnamed actor, a file, or a name the case gave to a process it did not start. It runs before the named actors are stopped.

"Started by the case" means started by the case's process, or by one that it started, `Parallel` and `fork` included. A class method the case calls, or an announcement handler it triggers, runs on the case's behalf, so what it starts before the case ends counts too. A case that starts something asynchronously must wait for it: what a handler starts after the case has ended is not stopped. An actor that another longer-lived actor or server (one made in `setUp`, or already running) starts for the case stays, as does one started on another node. A lazily started singleton that the case is the first to use is stopped too, so keep no reference to it outside the case.

```beamtalk
TestCase subclass: NamedActorPropertyTest

  testEachCaseCanTakeTheName =>
    self forAll: Arbitrary integer check: [:n |
      (Counter spawnAs: #prop_counter) isOk
    ]

(NamedActorPropertyTest run: #testEachCaseCanTakeTheName)
// => _
```

```beamtalk
TestCase subclass: FileRoundTripTest

  testWriteThenRead =>
    path := File tempDirectory ++ "/bunit-prop-doc.txt"
    self forAll: Arbitrary string
      check: [:text |
        (File writeAll: path contents: text) unwrap
        self assert: (File readAll: path) unwrap equals: text]
      ensure: [:text | File delete: path]
```

**Reading a failure.** The base seed is 0, so the same cases run every time, and a failure prints the case, the shrunk value and a replay token (here the buggy law `xs reversed =:= xs`):

```text
FAIL ListLawsTest testReverseOnce: property falsified at case 1 of 100 (base seed 0); shrunk in 15 steps to:
    #(0, 1)
  failure: the block answered false
  replay: beamtalk test --property-replay "ListLawsTest>>testReverseOnce#1=p1.AQAAAQABAAA"
```

`beamtalk test --property-replay TOKEN` (or `ListLawsTest run: #testReverseOnce replay: TOKEN` in the REPL) runs exactly that case. `beamtalk test --property-seed random --property-cases 10000` explores further; see [Parallel Test Runner](beamtalk-tooling.md#parallel-test-runner) for all the options. Before the fix merges, write the shrunk value as an example test (a literal, not the token). Generators for a library's own types live in that library's `test/` folder. See [Testing Strategy](development/testing-strategy.md#4c-bunit-property-tests-adr-0163) for seeds in CI and how properties relate to the other test tools.

### Stateful Properties — A Command List

To test something that keeps state (an actor, a codec table, a value threaded through calls), generate a *program*: a list of commands as plain data. The check folds the program through the system and through a model, and compares each reply with the model's. There is no state-machine class ([ADR 0163](ADR/0163-property-based-testing-in-bunit.md) decision 4); four plain methods do the job:

- **`next: model after: command`** is the model's step. It answers the new model and the reply the command should get. Both the generator and the check call it, so the model is written once.
- **`commandIn: model`** answers the `Arbitrary` of the commands allowed in that state. This is where a precondition goes: here, `#dequeue` only when the model is not empty.
- **`commands: n in: model`** draws one command, steps the model and recurses with `bind:`. Every command is drawn in the state the earlier ones leave. Shrinking replays this generator, so a shrunk program is always valid. If every command is allowed in every state, `Arbitrary listOf: aCommand` is enough.
- **The check** folds the program and asserts `{i, command, reply}` against `{i, command, expected}`, so a failure names its step.

```beamtalk
TestCase subclass: QueueModelTest

  /// The model's step: the new model and the reply the command should get.
  next: model after: command =>
    {kind, arg} := command
    kind =:= #enqueue
      ifTrue: [{model add: arg, nil}]
      ifFalse: [{model rest, model first}]

  /// The commands allowed in `model`: `#dequeue` only when it is not empty.
  commandIn: model =>
    enqueue := (Arbitrary integerFrom: 0 to: 9) map: [:x | {#enqueue, x}]
    model isEmpty
      ifTrue: [enqueue]
      ifFalse: [Arbitrary oneOf: {enqueue, Arbitrary constant: {#dequeue, nil}}]

  /// `n` commands, each drawn in the model state the earlier ones leave.
  commands: n in: model =>
    n =:= 0
      ifTrue: [Arbitrary constant: #()]
      ifFalse: [
        (self commandIn: model) bind: [:command |
          (self commands: n - 1 in: ((self next: model after: command) at: 1))
            map: [:more | more addFirst: command]]]

  /// The system's step: the reply and the new queue.
  run: command on: q =>
    {kind, arg} := command
    kind =:= #enqueue ifTrue: [^{nil, q enqueue: arg}]
    q dequeue

  program => (Arbitrary integerFrom: 0 to: 20) bind: [:n | self commands: n in: #()]

  testQueueMatchesModel =>
    self forAll: self program check: [:commands |
      q := Queue new
      model := #()
      1 to: commands size do: [:i |
        command := commands at: i
        {model, expected} := self next: model after: command
        {got, q} := self run: command on: q
        self assert: {i, command, got} equals: {i, command, expected}]
      self assert: q asList equals: model]
```

A failure prints the shrunk program. If the queue and the model disagreed on which end a dequeue takes, this test would fail with:

```text
FAIL QueueModelTest testQueueMatchesModel: property falsified at case 2 of 100 (base seed 0); shrunk in 17 steps to:
    #({#enqueue, 0}, {#enqueue, 1}, {#dequeue, nil})
  failure: Expected {3, {#dequeue, nil}, 1}, got {3, {#dequeue, nil}, 0}
  replay: beamtalk test --property-replay "QueueModelTest>>testQueueMatchesModel#1=p1.AwAAAQE"
```

The generator can be sampled like any other:

```beamtalk
((QueueModelTest new commands: 3 in: #()) sample: 1 seed: 5) first size
// => 3
```

If the system is an actor, spawn it inside the check block and stop it in an `ensure:` around the steps: `spawn` starts an unlinked actor, which the case's worker does not take down with it. `forAll:check:ensure:` cannot stop it, because its block gets the generated program, not the actor.

```text
stack := BoundedStack spawn
[...the steps...] ensure: [stack stop]
```

### Shared Tests — Abstract Test Cases

To run one list of tests against several subjects, write the tests once on an `abstract` `TestCase` subclass with a hook the subclasses answer, and give each subject a concrete subclass. A test class runs its own `test*` methods and those it inherits from every superclass below `TestCase` (as well as an inherited `setUp`/`tearDown`/`setUpOnce`/`tearDownOnce`); an `abstract` test class is never run itself.

```beamtalk
// stdlib/test/fixtures/stack_contract_test.bt
abstract TestCase subclass: StackContractTest
  subject => self subclassResponsibility

  testPushPop =>
    s := self subject new
    s push: 1
    self assert: s pop equals: 1

// stdlib/test/list_stack_test.bt
StackContractTest subclass: ListStackTest
  subject => ListStack
```

A shared base class can sit in any file: another file under `test/` (subdirectories included), `test/fixtures/`, `src/`, or a dependency package. `beamtalk test` runs every subclass however many classes lie between it and `TestCase`, also when you ask for one file (`beamtalk test test/list_stack_test.bt` compiles the base it needs).

Which classes run:

- An inherited `test*` method runs once in **each** concrete class that inherits it. A base with its own `test*` methods therefore runs them itself too, unless it is marked `abstract`.
- A class with no `test*` method, own or inherited, is not run, so a base that only holds `setUp` and helpers does not show up as an empty case.
- Give a base class a name no other test file in the package declares.

### Parallel Test Execution

By default, `beamtalk test` runs test classes concurrently (`--jobs 0` = auto, uses BEAM scheduler count). Each class runs in its own process.

Test classes that touch global state (persistent_term, registered process names, global ETS tables) must opt out by overriding `serial`:

```beamtalk
TestCase subclass: TracingTest

  class serial -> Boolean => true

  setUp => Tracing clear. Tracing disable
  testEnable => self assert: Tracing enable equals: nil
```

Serial classes run alone after all concurrent classes complete.

Use `--jobs 1` for fully sequential execution, or `--jobs N` to limit concurrency.

From the REPL, use `TestRunner runAll: maxJobs` to control concurrency programmatically:

```beamtalk
TestRunner runAll: 4        // run up to 4 classes concurrently
TestRunner runAll            // sequential (default from REPL)
```

---

See [Tooling](beamtalk-tooling.md) for CLI tools, REPL, VS Code extension, and testing framework.
