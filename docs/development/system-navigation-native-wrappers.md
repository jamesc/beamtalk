# SystemNavigation: Beamtalk logic over thin `native:` wrappers (BT-6269, phase 1 design)

**Status:** implemented (2026-12-16). Phase 1 (this design) was accepted by the owner on 2026-12-15; every step of phase 2 (section 9) has landed, see "Implementation record" below. Sections 1 to 8 are the design as decided and are left as written: they describe the code before the steps, so where they say "today" or name a seam, read the state before the step.
**Issue:** BT-6269. **Direction (owner, 2026-12-15):** "More Beamtalk, with clean native wrappers underneath." Navigation logic stays in Beamtalk, readable and composed there. The Erlang side is a set of thin `native:` classes, one per backing module, with no composition in Erlang.
**Related:** ADR 0101 Part 4 (the `internal` seams), ADR 0087 (maintained xref index and its miss policy), BT-6268 (`SelectorAudit` split, merged as #6540), BT-6238/BT-6240 (class row is the single store).

Checked against `origin/main` after #6540. Measurements come from a debug build of `5802aa8` (before #6540; the split moved code but changed no Erlang). Each evidence item in section 4 is marked **measured** or **unverified**.

## Implementation record

All steps merged to `main`. The acceptance checks in section 9 held for each.

| Step | What | PR |
|------|------|----|
| 0 | Characterise the scanners and xref misses (E2E, `loaded_unindexed_classes/0`) | #6549 (BT-6289) |
| 1 | Close the miss at the writer: `unindexed_runtime_fun` rows for sourceless `ClassBuilder` methods | #6557 (BT-6292) |
| R1 | `Beamtalk classNamed:` accepts `Symbol \| String`; drop the `findClass` seam | #6546 (BT-6290) |
| R2 | Class-side owner via `class`; drop `classObjectTag:` | #6554 (BT-6293) |
| R3 | `Behaviour liveName`; drop the `liveClassNameOf:` seam | #6563 (BT-6291) |
| 2a | `sendersOf/1`, `referencesTo/1` plain row readers; delete the fallback scans | #6580 (BT-6294) |
| 2b | `implementorsOf/1`, `definedSelectors/0`; delete the fallbacks | #6584 (BT-6295) |
| 2c | `allSends/0`, `allSentSelectors/0`; audits read the index, owner liveness in `SelectorAudit` | #6583 (BT-6296) |
| 2d | Delete the miss policy; amend ADR 0087 | #6605 (BT-6298) |
| 3 | `ffiSitesFor:` reads the index | #6558 (BT-6297) |
| (D12) | `beamtalk_xref` rebuilds its index from the class rows on restart | #6590 (BT-6346) |
| R4 | `classesNamed:` loops over `Beamtalk classNamed:`; delete `classesNamed/1` | #6612 (BT-6299) |
| 4 | `XrefIndex` and `MethodSourceScan` wrappers; scanners move to `beamtalk_method_source_scan` | #6615 (BT-6300) |
| 5 | ADR 0087 and ADR 0101 amendments, this record | BT-6301 |

**Deviations from the design as written:**

- `findSendersIn/2` and `findReferencesToIn/2` have had no Beamtalk caller since 2a. They moved to `beamtalk_method_source_scan` with their tests and are not wrapped (D4 lists four scanners).
- `class_defines_methods/1` is kept: `loaded_unindexed_classes/0` (D12) uses it. 2d deleted the rest of the policy code.
- `internal` on `XrefIndex` and `MethodSourceScan` is not enforced across packages yet. The stdlib metadata generator writes `is_internal: false` for every class, so E0401 does not fire for them. BT-6365 fixes the generator; until then the modifier states intent.
- `Workspace classes` lists loaded user classes, so the stdlib wrappers are not in it. They are in `Beamtalk allClasses` and `SystemNavigation allClasses`.
- The moved scanners still raise `type_error` with class `Beamtalk`, kept so the move stayed a pure code move.
- Four tests that used `SystemNavigation class >> #allSendsIn:` (a seam) as a class-side sample now use `#implementorsOf:` and the literal `XrefIndex`.

Contents: 1 Decisions · 2 Owner questions · 3 Context · 4 Evidence · 5 Alternatives considered · 6 Consequences · 7 Out of scope · 8 Test plan · 9 Phase-2 steps · Appendix.

## 1. Decisions

Status: **decided** (owner has ruled; the date is given where it was a question), **impl** (follows from other decisions; no open choice). No decision is open.

### Wrappers

| ID | Decision | Status |
|----|----------|--------|
| D1 | One `internal sealed typed Object subclass: X native: <module>` class per backing module, each method `class … => self delegate`. Two wrappers: `XrefIndex` (`beamtalk_xref`) and `MethodSourceScan` (D4). `Beamtalk` is already the public wrapper for `beamtalk_interface` and stays so. | decided (owner direction); spiked |
| D2 | Rename the six `beamtalk_xref` `*_bt` functions to camelCase and delete the old names, with **no aliases**, in the step that already rewrites each one (steps 2a to 2c). The `XrefIndex` selectors are those names. Callers updated in the same PR: `SystemNavigation`, `SelectorAudit`, `runtime/perf/bench_senders_xref.escript`, `runtime/perf/bench_recheck_fanout.escript`, `beamtalk_xref_tests`, and the generated builtin table (6). | decided (owner) |
| D3 | The six renamed functions, their result shapes, and what binds (table below). The raw readers keep their names: they have Erlang-side callers and none becomes dead. | decided (owner), shapes impl |
| D4 | Move the surviving per-method scanners out of `beamtalk_interface` into a new narrow module `beamtalk_method_source_scan`, wrapped as `MethodSourceScan` (`allSendsIn:`, `findFieldReadersIn:field:`, `findFieldWritersIn:field:`, `announceSitesIn:`). Build it once, at four methods. | impl (same direction as D1) |
| D5 | No `ClassLookup` or `ClassRegistry` wrapper. The class-lookup seams go to public reflection (D6 to D9). | decided (owner review) |

**D3 detail.** After steps 2a to 2c, in `beamtalk_xref`:

| Function (new) | Result | Replaces | Binds from `XrefIndex` |
|----------------|--------|----------|------------------------|
| `sendersOf/1` | `[bt_row()]` (`#{owner, class_side, method, line}`) | `senders_of_bt/1` (partition map) | `XrefIndex sendersOf:` |
| `referencesTo/1` | `[bt_row()]` | `references_to_bt/1` | `XrefIndex referencesTo:` |
| `implementorsOf/1` | `[impl_row()]` (`#{owner, class_side}`) | `implementors_of_bt/1` | `XrefIndex implementorsOf:` |
| `definedSelectors/0` | `[selector_row()]` (`#{owner, class_side, selector}`) | `defined_selectors_bt/0` | `XrefIndex definedSelectors` |
| `allSends/0` | `[send_row()]` (`bt_row()` plus `sent`, `recv`) | `all_sends_bt/0` | `XrefIndex allSends` |
| `allSentSelectors/0` | `[selector()]` | `all_sent_selectors_bt/0` | `XrefIndex allSentSelectors` |

Each is a projection of a raw reader with the stale-row filter and miss partition removed. The raw readers return other shapes and keep their names and Erlang callers: `senders_of/1,2` → `[site()]` (selector refactor, recheck, compiler, REPL nav ops), `references_to/1` → `[site()]` (class refactor, REPL nav ops), `implementors_of/1` → `[{Class, ClassSide}]` (selector refactor, REPL nav ops), `defined_selectors/2` → `[selector()]` (selector refactor, REPL browse, nav symbols). `XrefIndex implementorsOf:` binds the new `implementorsOf/1` (maps), never the raw `implementors_of/1` (tuples). Step 3 adds `ffiSites/3` in the same style.

```beamtalk
internal sealed typed Object subclass: XrefIndex native: beamtalk_xref

  class sendersOf: aSelector :: Symbol -> List(Dictionary) => self delegate
  class referencesTo: aClass :: Symbol -> List(Dictionary) => self delegate
  class implementorsOf: aSelector :: Symbol -> List(Dictionary) => self delegate
  class definedSelectors -> List(Dictionary) => self delegate
  class allSends -> List(Dictionary) => self delegate
  class allSentSelectors -> List(Symbol) => self delegate
```

### Public reflection API

| ID | Decision | Status |
|----|----------|--------|
| D6 | Widen `Beamtalk classNamed:` to `Symbol \| String` (the runtime already accepts both). `SystemNavigation` calls it in place of the `findClass:` seam; delete the `findClass/1` export (its body is identical to `classNamed/1`). `SystemNavigation allClasses` calls `Beamtalk allClasses` instead of its inline `(Erlang beamtalk_interface) allClasses`. | impl |
| D7 | Resolve a class-side owner as `(Beamtalk classNamed: owner) class`, guarded for `nil`, instead of adding `Beamtalk metaclassNamed:`. Drops the `classObjectTag:` seam. Valid only if `class` on a class object is message-free (read: yes, see section 4; test: R2). | decided (owner, 2026-12-15) |
| D8 | Replace the `liveClassNameOf:` seam with a new public `Behaviour liveName -> Symbol \| Nil`: the registered name, `nil` once removed, never sends to the class. `isRemoved:` and `sortKeyOf:` use it. The name `registeredName` is taken (`Actor>>registeredName`, `actor.bt:652`, the process-registry name). | decided (owner, 2026-12-15) |
| D9 | The public `SystemNavigation classesNamed:` becomes a Beamtalk loop over `Beamtalk classNamed:` dropping `nil`; delete the Erlang `classesNamed/1` and the `registeredClassesNamed:` seam. Only R4 deletes that seam (the public method uses it until then). One behaviour difference: a class still inside `init/1` answers `nil` after a delay instead of being skipped at once. | decided (owner, 2026-12-15) |

### Index and fallback

| ID | Decision | Status |
|----|----------|--------|
| D10 | Close the miss at its writer: `builder_method_xref/1` emits an `unindexed_runtime_fun` row for every installed selector without source. Side effect: a builder that mixes sourced and sourceless methods gains implementors for the sourceless ones, so `implementorsOf:` is not strictly "unchanged" for such a class. It is the intended answer. | impl |
| D11 | Delete the fallback scans and the miss policy (`miss_partition/1`, `class_defines_methods/1`, `log_xref_miss/2`, `bt_site_result/2`, the `Loaded` filter). This **reverses ADR 0087's miss policy**; the authoritativeness rule becomes a tested invariant instead of a runtime scan. | decided (owner, 2026-12-15) |
| D12 | Keep `beamtalk_xref:loaded_unindexed_classes/0` as a reader for tests and `beamtalk doctor` only; it feeds no runtime scan. At class publish, when a method-bearing class arrives with no xref rows (a `ClassInfo` without `method_xref`, such as a beam built before ADR 0087, or `xref_not_running`), log one `?LOG_WARNING` from `beamtalk_class_publish`. The load-time policy is **warn**, decided before the net is removed. | decided (owner, 2026-12-15) |
| D13 | Audit-row liveness is checked in Beamtalk, in `SelectorAudit`: after `allSends`/`definedSelectors`, resolve each distinct owner once through `Beamtalk classNamed:` and drop rows whose owner is `nil`. The Erlang `Loaded` filter is the only guard on those paths today (the nil-drop in `senderClassFor:classSide:` covers senders, references and implementors only), so step 2d does not land before this check exists and its race case passes without the Erlang filter. | decided (owner, 2026-12-15) |
| D14 | Answer `ffiSitesFor:` from the index: FFI call sites are already send rows (`recv_kind = erlang_ffi`, `target_module`); function name is the first keyword of the stored selector, arity the keyword count (unary 0). New reader `ffiSites/3`; delete the scan path. Rows are regrouped by `aScope methods` order so the result order is today's. | impl |
| D17 | `sendersOf:`/`referencesTo:` keep the index row order (an ETS bag order, not asserted by any test today). `ffiSitesFor:` keeps today's order by regrouping (D14). | decided (owner, 2026-12-15) |

### Scans

| ID | Decision | Status |
|----|----------|--------|
| D15 | Do not index field reads/writes or announce emission sites. | decided (owner, 2026-12-15) for the field half; announce half impl |
| D16 | Rule: index what is queried system-wide; scan what is queried per method or per hierarchy. Only `ffiSitesFor:` walks the whole system. | impl |
| D18 | The tolerant class walk (`liveClassesIn:inject:into:`, `liveClassesIn:select:`, `isRemoved:`) and the row mapping (`siteRecordsFrom:`, `senderClassFor:classSide:`) stay in `SystemNavigation`. `SelectorAudit` sends to them and copies nothing. A third user would justify extracting a leaf `ClassWalk` below both (`architecture-principles.md` § Duplication & the Shared-Leaf-Module Pattern). | impl |

### Plan and ADR amendments

| ID | Decision | Status |
|----|----------|--------|
| D19 | Step order: section 9. | impl |
| D20 | Amend **ADR 0087** (§Authoritativeness: the miss policy is replaced by a tested invariant and a load-time warning; the `_bt` partition API becomes plain row readers) and **ADR 0101** (Part 4: the 19 `internal` seams are superseded by `XrefIndex`, `MethodSourceScan` and public reflection; the "facade module" rejection stays valid, since these are one wrapper per module with composition in Beamtalk). | impl, lands in step 5 |

## 2. Owner questions

None open. The eight questions raised in review were answered on 2026-12-15, each as recommended, and are recorded in the decisions above:

| # | Decision | Answer (owner, 2026-12-15) |
|---|----------|----------------------------|
| Q1 | D11 | Delete the miss policy (reverses ADR 0087), after D10 and D12 land. |
| Q2 | D12 | Warn at load when a method-bearing class arrives unindexed. |
| Q3 | D9 | Accept that `classesNamed:` answers `nil` for a class mid-`init`. |
| Q4 | D7 | Use `(Beamtalk classNamed: owner) class` if R2's race test passes; otherwise add `Beamtalk metaclassNamed:`. |
| Q5 | D8 | `Behaviour liveName`. |
| Q6 | D13 | Audit-row liveness is checked in `SelectorAudit`. |
| Q7 | D17 | Keep ETS bag order for `sendersOf:`/`referencesTo:`. |
| Q8 | D15 | A release-mode `fieldReadersOf:in:` is not a requirement now. |

## 3. Context

### Today

`stdlib/src/system_navigation.bt` is 1 482 lines and `stdlib/src/selector_audit.bt` is 726 (after BT-6268, #6540). Both are plain `sealed typed Object` classes, not `native:`, because ADR 0101 made `native:` name one module and the queries reach several. Every Erlang call is an `internal` seam (system_navigation.bt lines 1407 to 1482, selector_audit.bt lines 715 to 726) or, in one case, inline:

| Backing module | Calls | What they do |
|----------------|------:|--------------|
| `beamtalk_xref` | 8 seams (6 in `SystemNavigation`, 2 in `SelectorAudit`) | the six `_bt` readers (`implementors_of_bt`, `senders_of_bt`, `references_to_bt`, `defined_selectors_bt`, `all_sends_bt`, `all_sent_selectors_bt`); each returns `#{#indexed, #fallback_classes}` |
| `beamtalk_interface` | 9 seams + 1 inline | `findClass`, `classesNamed`, `liveClassName`; scanners `allSendsIn`, `findSendersIn`, `findReferencesToIn`, `announceSitesIn`, `findFieldReadersIn`/`WritersIn`, `ffiSitesIn`; inline `(Erlang beamtalk_interface) allClasses` (public `SystemNavigation allClasses`, line 29) |
| `beamtalk_class_registry` | 1 seam | `class_object_tag` |

That is 17 seams plus one inline call, 18 `(Erlang …)` expressions. ADR 0101 counted 19 when it shipped. `beamtalk_extensions` is not called any more.

Two kinds of query:

- **Index-backed (the fallback was deleted in 2a–2d, BT-6298):** `implementorsOf:`, `sendersOf:`, `referencesTo:`, `selectorsMatching:`, and the audits in `SelectorAudit` (`unimplementedSelectors`, `unusedSelectors`). Each reads the index rows only; a loaded class the index lacks is a defect caught by the `loaded_unindexed_classes/0` invariant test (ADR 0087 § Authoritativeness).
- **Pure source scans:** `fieldReadersOf:in:`, `fieldWritersOf:in:`, `ffiSitesFor:`, `announcementsSentBy:`/`announcementSitesSentBy:`, `messagesSentBy:`, `methodsMatching:`.

### The scanners are not thin

In `beamtalk_interface.erl` the scanners take about 370 of 1 654 lines (lines 286 to 660): argument normalisation (`name_arg`), diagnostic logging (`log_compiler_diagnostics`), tuple reshaping. They call `beamtalk_compiler`, which a release does not start (`include-compiler = false` is the release default, `beamtalk_class_publish.erl`), and each degrades to `[]` without it. The compiler port is also not running under BUnit, so the per-method scanners return `[]` there (`stdlib/test/system_navigation_fields_test.bt` says so); they are testable only in the E2E REPL suite (section 8).

`beamtalk_xref` already composes in Erlang: `miss_partition/1` (loaded set minus indexed set, a `gen_server:call` per candidate, one log line per miss) and the stale-row drop against the loaded set. That is the layering the owner direction rules out, so phase 2 changes the Erlang as well as the Beamtalk.

## 4. Evidence

### Binding rules (ADR 0101)

- **Name matching, measured (spike).** The Erlang function is the first keyword with the colon removed, remaining keyword values positional, no `Self` for a class-side method (`docs/beamtalk-native-erlang.md`, "The naming rule (normative)", line 213). So `class findSendersIn: s selector: sel` binds to `beamtalk_interface:findSendersIn(S, Sel)`. The existing seam names (`sendersIn:selector:`) would not bind, which is why the `_bt` functions are renamed (D2) rather than wrapped under new Beamtalk names. A first keyword that is an Erlang reserved word is a compile error (`check_native_delegate_reserved_word`).
- **Result coercion, read.** Coercion fires only on a returned bare `{ok, V}` / `{error, R}` (ADR 0076). None of the planned bindings returns one: lists, maps, atoms, class-object 3-tuples. `implementorsOf/1` returns a list of maps. Any new wrapper function must be checked for this.
- **Error wrapping, measured (spike).** `XrefIndex no_such_function: #x` raised `does_not_understand` with message `XrefIndex does not understand 'no_such_function:'` and hint `Erlang error in beamtalk_xref:no_such_function: undef`. A failure inside an Erlang function surfaces as its own `#beamtalk_error{}` (`TypeError`, `findSendersIn:selector: expects a binary source and an atom or binary selector`). Errors therefore read `XrefIndex>>sendersOf:` once D2 makes selector and function agree. **Unverified:** the error context on the "guarded direct call" path that ADR 0101's `docs/beamtalk-native-erlang.md` describes for specs that prove no coercion is needed (BT-4765); the spike's failures all arrived with the Beamtalk class and selector, but each lowering was not tested.
- **Return types, measured.** `self delegate` needs a declared return type (`check_native_delegate_return_type`); stdlib builds with `--warnings-as-errors`. Typed callers get argument checks at compile time (the spike's `findSendersIn: 42 selector: #foo` was rejected as `expects String, got Integer`).
- **`internal` classes, measured in one package.** `internal sealed typed Object subclass: XrefIndex native: beamtalk_xref` compiled and was referenced from a class in the same package with no diagnostic. **Unverified:** the cross-package refusal (`E0401`); taken from the language-features page. Internal classes stay visible to reflection. **Step 4 finding (BT-6300):** the stdlib builtin metadata generator writes `is_internal: false` for every class (`generators.rs`), so the compiler does not refuse a cross-package use of `XrefIndex` or `MethodSourceScan`; the `internal` modifier documents intent only until the generator passes it through (follow-up).
- **Two classes on one module, measured.** `SpikeInterface native: beamtalk_interface` compiled and ran next to the public `Beamtalk`; several stdlib classes already share a module (`beamtalk_stream`, `beamtalk_telemetry`, `beamtalk_test_runner`, `beamtalk_session_primitives`). Not needed after D5.
- **File names, measured.** A file whose name differs from the class is a compile error: `xref_index.bt`, `method_source_scan.bt`.

### Class-lookup seams

| Seam | Finding (read from the code) |
|------|------------------------------|
| `findClass:` | `findClass/1` and `classNamed/1` have identical bodies (both call `handle_class_named/1`, which resolves metaclass tags through `resolve_metaclass_tag/1`). `Beamtalk classNamed:` (`beamtalk.bt:54`, `Symbol -> Class \| Nil`) is the same function. The "alias because `classNamed:` triggers compile-time validation" comment is stale for these callers: `ReflectionMethodValidator` accepts a symbol literal or any identifier. Callers of the export: `system_navigation.bt` (five sites) and `beamtalk_interface_registry_tests.erl`. `process_navigation.bt` and `supervision_tree.bt` define an unrelated `SupervisionTree>>findClass:`. `beamtalk_workspace_bootstrap.erl:50` mentions the name in a comment. One caller, the announce-site path, passes a class-name binary, which the runtime accepts and the `Symbol` type does not. |
| `classesNamed:` | The tolerant bulk lookup. It skips a class still inside `init/1` (no reverse-index row). `classNamed:` goes through `class_object_for_pid`, which calls the class process on a metadata miss, so for a class mid-`init` it blocks until the call times out, then answers `nil`. After steps 2a to 2c the only internal callers (the fallback scopes) are gone; the public `SystemNavigation classesNamed:` (documented, one example) remains. |
| `liveClassName:` | Backs `SystemNavigation isRemoved:` and `sortKeyOf:`. `Behaviour>>name` cannot replace it: it is `@primitive "className"`, which calls `class_name_safe/1`, which falls back to a `gen_server:call` on a reverse-index miss, so it exits `noproc` on a removed class. The pure-ETS reader already exists, `beamtalk_object_class_read:class_name_or_undefined/1` (no message, `undefined` on a miss). `liveClassName/1` adds the object-tag match and a remote-node check (`nil` for a pid on another node, BT-5192). R3 (BT-6291) replaced it with `Behaviour liveName`: the remote-node check went away with the seam, because a send resolves a foreign class object by name before `liveName` runs. |
| `class_object_tag:` | `Metaclass>>name` is `(self thisClass name asString ++ " class") asAtom`, the same display tag, but `senderClassFor:classSide:` holds only the owner name and the point of BT-4095 is not to send to a class that may be gone. `Object>>class` is `@intrinsic "class"`; for a class object it is `classClass/1` → `beamtalk_class_object:to_meta/1`, a pure tuple rewrite (no `gen_server:call`). **Message-free by reading, not by a race test**; R2 adds the test. |

### The miss

- **Code path, read.** A class is loaded when it has a class row (`beamtalk_class_registry:loaded_class_entries/0`, after BT-6238). The index is written in the class process's `init/1` (`beamtalk_object_class.erl:895`, `beamtalk_class_publish:register_xref/2`), synchronously, before `init` returns; redefinition goes through `refresh_xref/2` (purge then register); removal through `beamtalk_class_lifecycle:purge_class_registries/1`. `miss_partition/1` reports a class that is loaded, has no rows in the methods table, and defines methods.
- **Ways to be loaded, method-bearing and unindexed.** (1) `register_xref(_, [])` is a no-op and `builder_method_xref/1` (`beamtalk_class_builder.erl:519`) only emits rows for selectors with `methodSource:` text, so a ClassBuilder class of runtime funs has none: **reproduced**. (2) `register_xref/2` is skipped when `beamtalk_xref` is not running (`xref_not_running`, a debug log): early bootstrap and minimal embedded runtimes. (3) A `ClassInfo` with no `method_xref` key defaults to `[]` (`maps:get(method_xref, ClassInfo, [])`), so a beam built before ADR 0087 loads unindexed: **reasoned from the code, not run**. (4) A race between process start and the row appearing is closed by the synchronous `init/1` ordering; No window found.
- **Measured.** I counted `fallback_classes` from the partition that emits the `xref_miss` warning (one warning per entry per query). Counting log lines did not work: `beamtalk workspace logs` showed no `xref_miss` line even for the known miss.

| Scenario | Classes loaded | `fallback_classes` |
|----------|---------------:|--------------------|
| Stdlib at boot (REPL) | 133 | `#()` for the implementors, defined-selectors and all-sends partitions |
| Example packages: getting-started, bank, chat-room, gof-patterns, otp-tree, sicp | 136 to 166 | `#()` in all six |
| REPL: define, redefine, `Foo >> qux`, `Foo class >> make`, `removeSelector:`, `removeFromSystem`, redefine after removal | n/a | `#()` after every step |
| REPL: value class with no methods, then `Bare2 >> hello => 1` | n/a | `#()`; `implementorsOf: #hello` answers `#(Bare2)` from the index |
| REPL: `Object classBuilder name: #DynTwo; methods: #{#dynA => [:s \| 1], …}; register` | n/a | **`#(#DynTwo)`** |

- **The only live case.** `implementorsOf: #dynA` answered `#(DynTwo)` only through the fallback (`c includesSelector:`). `sendersOf:` and `referencesTo:` answered `#()` either way, because a runtime fun has no source. So the fallback matters for exactly `implementorsOf:` and `selectorsMatching:`, which need only selector names.
- **Spike: the fix works, measured.** Registering `unindexed_runtime_fun` rows (what the bootstrap stubs already do, `stub_method_entry/2`) emptied `fallback_classes`; `implementors_of_bt: #dynA` answered `#(#{#class_side => false, #owner => #DynSix})` and `SystemNavigation implementorsOf: #dynA` answered `#(DynSix)` from the index alone.
- **Not measured.** The BUnit suite with its fixtures loaded: the harness has no compiler port and the logger was not instrumented. The invariant test in step 0 answers it in CI.
- **Existing hole in the index, read.** For a live-patched method (`ClassBuilder` with `methodSource:`) `beamtalk_xref:build_method_entry/5` indexes sends but leaves `references` empty and drops sends whose selector is not yet an atom (`binary_to_existing_atom`). The class is indexed, so no fallback fires. Out of scope (section 7), but it bounds what any new row channel can promise.

### Index size and cost, measured

Stdlib-only REPL (133 classes), `ets:info/2`:

| Table | Rows | Memory |
|-------|-----:|-------:|
| `beamtalk_xref_senders` | 2 615 | 607 KB |
| `beamtalk_xref_references` | 3 901 | 693 KB |
| `beamtalk_xref_methods` | 1 793 | 409 KB |
| `beamtalk_xref_state_vars` | 137 | 14 KB |
| Total | 8 446 | ≈ 1.7 MB |

Synthetic load: `register_class/2` of one class with 1 000 methods × (3 sends + 1 reference) = 4 000 rows took 83 ms (two runs: 83.6, 82.8), about 21 µs per row; the senders table grew 221 bytes per row. The same arithmetic puts today's stdlib index inserts at about 175 ms at boot. Field accesses would add at most about 240 rows (upper bound from `grep 'self\.'`, comments included), ≈ +52 KB and +5 ms. **Unverified:** codegen time for an added AST visitor.

### Per-scan index coverage

| Query | Today | Index? | Verdict |
|-------|-------|--------|---------|
| `ffiSitesFor:` | scans every method of every class per call | **Already indexed**: every send row has `recv_kind` and, for `Erlang <module>` chains, `target_module`; `callers_of_native_module/1` reads them. The live-patch path records `target_module` too. 0 new rows, no codegen. | **Do** (D14) |
| `fieldReadersOf:in:`/`fieldWritersOf:in:` | scans the class and all subclasses | possible; ≤ 240 rows; new visitor; the live-patch path needs a new compiler-port operation | out of scope (D15) |
| `announcementsSentBy:` | scans one class's methods | needs receiver type resolution in codegen; 22 call sites in stdlib | do not (D15) |
| `messagesSentBy:`, `methodsMatching:` | one method; regex over sources | not index-shaped | keep scans |

## 5. Alternatives considered

| Alternative | Why rejected |
|-------------|--------------|
| **Do nothing** (keep the 17 seams and the fallback) | The scan layer stays untestable under BUnit, the miss policy stays as Erlang composition, and ≈ 330 lines of fallback code stay for a case one writer fix removes. |
| **One multi-module facade** (`SystemNavigation native: beamtalk_system_navigation`) | Already rejected by ADR 0101: it pushes the fold/fan-out logic into Erlang (wrong layer) or is pure indirection. This design keeps one wrapper per module and composes in Beamtalk. |
| **`ClassLookup` and `ClassRegistry` internal wrappers** | They hide reflection questions behind new internal names (owner review). Three of the four seams have a public home (D6 to D8). |
| **New public `Beamtalk metaclassNamed:`** instead of `(Beamtalk classNamed: owner) class` | Adds public API for a one-line composition. Kept as the fallback only if R2's race test shows `class` is not message-free. |
| **Re-derive the metaclass tag in Beamtalk** (`(owner asString ++ " class") asAtom`) | Copies the formula and the persistent-term caching the registry shares with `beamtalk_class_dispatch`; the no-duplicate-implementations rule forbids it. |
| **snake_case wrapper selectors** (`XrefIndex senders_of:`) | No stdlib class defines a snake_case selector, and the `_bt` functions exist only for Beamtalk. Renaming them (D2) costs the same one PR per function and leaves a wrapper that reads like the rest of the stdlib. |
| **camelCase aliases beside the old names** | A second spelling of each function; rename, never alias. |
| **Keep the scanners in `beamtalk_interface`** | The module backs the public `Beamtalk`, and the scanners depend on the optional compiler app. |
| **A runtime scan-if-missing safety net kept "just in case"** | If the invariant test holds the code is dead; if it does not, the index writer is the bug (D10, D12). |
| **Index field accesses and announce sites now** | Cost and risk exceed the payoff for queries bounded by one hierarchy or class (D15, D16). |

## 6. Consequences

- **Public API.** R1 widens `Beamtalk classNamed:` to `Symbol | String`. R3 adds `Behaviour liveName`. Nothing else in the plan adds or changes public API (R2 adds none if Q4 goes as recommended). Each needs a CHANGELOG entry and docs (`stdlib/src/beamtalk.bt` and `behaviour.bt` doc comments; `docs/beamtalk-language-features.md` where `classNamed:` is described).
- **Generated builtins.** `crates/beamtalk-core/src/semantic_analysis/class_hierarchy/generated_builtins.rs` lists the `_bt` function names (12 references today) and will list the new ones; regenerate it (`just verify-generated-builtins` fails otherwise). The new `Behaviour liveName` also needs regeneration.
- **Renamed Erlang functions.** Six `beamtalk_xref` functions (D2): update `beamtalk_xref_tests.erl` (26 references), `runtime/perf/bench_senders_xref.escript`, `runtime/perf/bench_recheck_fanout.escript`, `docs/development/benchmarks.md`, and the BUnit comments that name them. CHANGELOG history entries that name the old functions stay as written.
- **Reflection visibility.** `XrefIndex` and `MethodSourceScan` are `internal` but visible to reflection, so they appear in `Workspace classes` and in `unusedSelectors` scans. They are sent from `SystemNavigation`/`SelectorAudit`, so they are not "unused"; step 4 asserts it.
- **ADR amendments** (D20): ADR 0087 §Authoritativeness and ADR 0101 Part 4, in step 5.
- **Surface parity.** No surface changes; `docs/development/surface-parity.md` needs no entry (step 5 confirms).
- **Behaviour changes, all deliberate.** (a) A builder class that mixes sourced and sourceless methods gains implementors (D10). (b) `classesNamed:` on a class mid-`init` answers `nil` after a delay (D9, Q3). (c) `ffiSitesFor:` gains the nil-drop tolerance that senders already have, because index rows resolve through `senderClassFor:classSide:`; its order and shape do not change (D14). No other public query changes shape or order.
- **Line counts** (estimates from the method table of `system_navigation.bt`, not from a patch):

| | Today | After steps 0 to 5 and R1 to R4 |
|-|------:|-------------------------------:|
| `system_navigation.bt` | 1 482 | ≈ 1 270 |
| `selector_audit.bt` | 726 | ≈ 540 |
| Two wrapper files | 0 | ≈ 70 |
| `(Erlang …)` expressions in navigation code | 18 | 0 |

  In `system_navigation.bt`: the senders and references helpers (36 + 37), the `sendersIn`/`referencesIn` seams (6), ≈ 60 lines of inline fallback and miss-policy prose, the FFI scan (49) and, in R4, `registeredClassesNamed:` (4); the remaining seams (≈ 55) move into the wrappers or become calls to public reflection, and rewritten bodies add back ≈ 30. In `selector_audit.bt`: `collectAllSendsIn`, `appendAllSendsIn`, `recordSend`, `collectSentSelectorsIn`, `addSentSelectorsIn`, `unionFallbackClasses` and `selectorsForClass` (≈ 150) plus ≈ 40 of inline fallback, less the added liveness check (D13). Erlang: `beamtalk_xref.erl` loses `miss_partition/1`, `class_defines_methods/1`, `log_xref_miss/2`, `bt_site_result/2` (≈ 90 lines with docs); `beamtalk_interface.erl` loses ≈ 370 scanner lines, of which four functions move to `beamtalk_method_source_scan.erl`, plus `findClass/1`, `classesNamed/1` and `liveClassName/1`.

## 7. Out of scope

- **Indexing field reads/writes and announce sites** (D15). Revisit only if a release-mode answer for `fieldReadersOf:in:` becomes a requirement (Q8: not now); it needs a codegen visitor and a compiler-port operation for the live-patch path.
- **The live-patch `references` gap**: `build_method_entry/5` leaves `references` empty, so `referencesTo:` is incomplete for ClassBuilder methods built from `methodSource:`. Existing behaviour; the fallback never covered it.
- **The `collectFieldAccessesOf:` race**: it walks `aClass allSubclasses` with a plain `inject:into:`, not `liveClassesIn:`, so a subclass removed mid-query can raise. Existing behaviour.
- **BT-6240** (class readers to the row): the lookup functions stay where they are in `beamtalk_interface`; only their bodies change under it.

## 8. Test plan

- **Scanners are testable only in E2E.** The compiler port is not running under BUnit, so `MethodSourceScan` methods return `[]` there. Their behaviour is pinned in `tests/repl-protocol/cases/workspace_native_api.btscript`. BUnit covers selector existence, argument validation and, for the new wrappers, a round-trip against the real runtime module.
- **Characterisation first (step 0), E2E:** order and mid-query tolerance of `sendersOf:`, `referencesTo:`, `ffiSitesFor:`, `fieldReadersOf:in:`, `implementorsOf:`; an audit query racing `removeFromSystem`; `classesNamed:` on a class mid-`init` (expectation: `nil`, per Q3); `implementorsOf:` on a ClassBuilder runtime-fun class (a `PIN-BUG` until step 1, per the repo's convention that a fix flips every pin for its issue).
- **Invariant (EUnit):** `beamtalk_xref:loaded_unindexed_classes/0` is `[]` after stdlib boot, after loading each example package, and after the BUnit fixtures load. Replaces `beamtalk_xref_tests:miss_policy_fallback_test_` and its per-query `xref_miss` cases when the policy goes (2d).
- **Conformance corpus (step 3):** a generated test runs the old FFI scan and the new `ffiSites/3` over every `(Erlang m) f` site in stdlib and requires equal sets and equal order.
- **`class` is message-free (R2):** a race test removes a class between `Beamtalk classNamed:` and `class` and requires no exit.
- **Existing suites that must stay green and unchanged:** the `system_navigation_*` and `selector_audit_*` BUnit files, the E2E cases above, `beamtalk_interface_tests`, `beamtalk_interface_registry_tests` (calls renamed in R1), `beamtalk_dist_class_scope_tests`, `beamtalk_class_sup_tests`.
- **Doc examples:** `just test-stdlib-docs` runs the `///` examples in the touched files (`classesNamed:`, `isRemoved:`).

## 9. Phase-2 steps

Each step is one PR. "Implements" lists decisions. All owner questions are answered, so "Blocked by" is empty for every step; the column is kept to show which answer each step relies on. Independent steps can land in any order once their prerequisite is in. **Steps that add or change public API: R1 and R3.**

Order: 0; 1; R1, R2, R3 any time (independent of the xref steps and of each other); 2a to 2c after 1 (2c also after #6540, which has merged); 3 any time after 0; 2d after 2a to 2c and D13's check; R4 after R1 and 2a to 2c; 4 after 2d, 3, R1 to R4; 5 last.

| # | Step | Implements | Blocked by | Prerequisite | Acceptance check | Tests that pin it |
|---|------|-----------|------------|--------------|------------------|-------------------|
| 0 | **Characterise.** E2E cases and the invariant reader `beamtalk_xref:loaded_unindexed_classes/0` per section 8. No production change beyond the reader. | D12 | Q3 (answered) | none | New cases pass on `main`; the ClassBuilder runtime-fun case is a `PIN-BUG`; invariant is `[]` for stdlib, examples and fixtures | `workspace_native_api.btscript`, `beamtalk_xref_tests` |
| 1 | **Close the miss at the writer.** `builder_method_xref/1` emits `unindexed_runtime_fun` rows for installed selectors without source; `beamtalk_class_publish` logs the load-time warning for a method-bearing class with no rows. | D10, D12 | Q2 (answered) | 0 | Spike scenario: `fallback_classes` is `#()`; `implementorsOf:` answers from the index; the step-0 `PIN-BUG` flips | `beamtalk_class_builder_tests`, `beamtalk_xref_tests`, `class_builder_*` BUnit |
| R1 | **Widen `classNamed:` (public API).** `Symbol \| String`; `SystemNavigation` uses `Beamtalk classNamed:` and `Beamtalk allClasses`; delete `findClass/1`, the `findClass:` seam and the inline `allClasses` call; fix the comments at `beamtalk_workspace_bootstrap.erl:50` and in `beamtalk_interface.erl`. CHANGELOG + docs. | D6 | none | none | `grep -rn 'findClass' runtime/apps/*/src stdlib/src/system_navigation.bt` has no code hit; navigation tests unchanged; metaclass tags still resolve | `beamtalk_interface_tests` (atom and binary), `beamtalk_interface_registry_tests` (renamed calls), a BUnit `String`-argument case |
| R2 | **Class-side owner via `class`.** `senderClassFor:classSide:` uses `(Beamtalk classNamed: owner) class` with a `nil` guard; drop the `classObjectTag:` seam. If the race test fails, add `Beamtalk metaclassNamed:` instead (public API; CHANGELOG + docs). | D7 | Q4 (answered) | R1 | `grep -rn 'class_object_tag' stdlib/src` is empty; same objects for live, removed and class-side owners | race test (section 8), `system_navigation_senders_test`, `system_navigation_implementors_test` |
| R3 | **`Behaviour liveName` (public API).** `sealed` `@primitive` over `class_name_or_undefined/1`; `nil` for a removed class or a remote-node class object. `isRemoved:` and `sortKeyOf:` use it; delete `liveClassName/1` and the `liveClassNameOf:` seam. CHANGELOG + docs + generated-builtins regeneration. | D8 | Q5 (answered) | none | `isRemoved:` and `sortedByName:` behave as before, including a crashed class that keeps its row (BT-4552) and a remote-node class object (BT-5192) | the `liveClassName` EUnit cases moved to the primitive (`beamtalk_interface_tests`, `beamtalk_dist_class_scope_tests`, `beamtalk_class_sup_tests`), `system_navigation_live_walk_test` |
| 2a | **Senders and references.** Rename `senders_of_bt/1` → `sendersOf/1` and `references_to_bt/1` → `referencesTo/1` returning `[bt_row()]`; update callers (`SystemNavigation`, perf escripts, tests, generated builtins); delete `collectSendersFor…`, `appendSendersIn…`, `collectReferencesFor…`, `appendReferencesIn…` and the `sendersIn`/`referencesIn` seams. | D2, D3, D11 | Q1 (answered) | 1 | `system_navigation_senders_test`, `…_references_test`, E2E cases green and unchanged; ≈ 110 lines deleted | those tests; the step-0 invariant replaces the miss-policy EUnit case for these two queries |
| 2b | **Implementors and selector search.** Rename `implementors_of_bt/1` → `implementorsOf/1` and `defined_selectors_bt/0` → `definedSelectors/0`; delete the fallback blocks and `selectorsForClass:`. The `registeredClassesNamed:` seam stays (public `classesNamed:` uses it until R4). | D2, D3, D11 | Q1 (answered) | 1; independent of 2a | `system_navigation_implementors_test`, `…_selectors_matching_test` unchanged and green | those tests |
| 2c | **Audits.** Rename `all_sends_bt/0` → `allSends/0` and `all_sent_selectors_bt/0` → `allSentSelectors/0`; delete `collectAllSendsIn…`, `appendAllSendsIn…`, `recordSend…`, `collectSentSelectorsIn…`, `addSentSelectorsIn…`, `unionFallbackClasses…` in `SelectorAudit`; add the owner-liveness check (D13). | D2, D3, D11, D13 | Q1, Q6 (answered) | 1 | `selector_audit_unimplemented_test`, `…_unused_test` unchanged and green; the step-0 audit-vs-`removeFromSystem` case passes with the Erlang filter still in place | those tests, step-0 case |
| 2d | **Retire the policy code (done, BT-6298; `class_defines_methods/1` is kept for `loaded_unindexed_classes/0`).** Delete `miss_partition/1`, `log_xref_miss/2`, `bt_site_result/2` and the `Loaded` filter. | D11 | Q1, Q6 (answered) | 2a, 2b, 2c | The step-0 audit race case passes **without** the Erlang filter; `just lint`, `just dialyzer`, `just test-runtime`; no `xref_miss` string outside ADR 0087 | `beamtalk_xref_tests` |
| 3 | **FFI sites from the index.** New `beamtalk_xref:ffiSites/3` over the existing `erlang_ffi` send rows; `ffiSitesFor:` composes `XrefIndex ffiSites…` with `siteRecordsFrom:`, rows regrouped by `aScope methods` order; delete the scan path, the `ffiSitesIn` seam and the Erlang `ffiSitesIn/4`. | D14, D16 | Q7 (answered) | 0 | Conformance corpus equal in set and order; `system_navigation_ffi_sites_test` unchanged; ≈ 49 BT lines and ≈ 40 Erlang lines deleted | conformance corpus, `system_navigation_ffi_sites_test`, E2E case from step 0 |
| R4 | **Retire `classesNamed/1` (done, BT-6299).** `SystemNavigation classesNamed:` becomes a loop over `Beamtalk classNamed:` dropping `nil`; delete the Erlang export and the `registeredClassesNamed:` seam. | D9 | Q3 (answered) | R1, 2a, 2b, 2c | The doc example `classesNamed: #(#Integer, #NoSuchClass)  // => #(Integer)` still runs under `just test-stdlib-docs`; the step-0 mid-`init` case passes | `system_navigation_live_walk_test`, step-0 case |
| 4 | **Wrappers and the narrow scan module (done, BT-6300; `findSendersIn/2` and `findReferencesToIn/2`, which no Beamtalk code calls since 2a, moved with the module and keep their tests, unwrapped).** Add `XrefIndex`; move the four surviving scanners to `beamtalk_method_source_scan` and wrap them as `MethodSourceScan`; every `(Erlang …)` expression leaves `SystemNavigation` and `SelectorAudit`. | D1, D4 | none | 2d, 3, R1, R2, R3, R4 | `grep -cE '^[^/]*\(Erlang ' stdlib/src/system_navigation.bt stdlib/src/selector_audit.bt` prints 0 for both files (a code-only pattern: doc comments start with `/`); wrappers carry return types (no `delegate` warning); `beamtalk_interface_*_tests` split to match the move | a BUnit file per wrapper (selectors and a round-trip), existing navigation tests unchanged, an assertion that the wrappers' methods are not reported by `unusedSelectors` |
| 5 | **Docs and ADRs.** Amend ADR 0087 §Authoritativeness and ADR 0101 Part 4 (D20); confirm `surface-parity.md` needs no entry. | D20 | none | 4 | `just lint-docs-refs`, ADR status check, `just test-learn` | n/a |

## Appendix: spike and measurement log

All run from a debug build of `origin/main` at `5802aa8`. Nothing in this appendix is committed; the scripts lived in the session scratchpad.

**Binding spike** (scratch `--app` package, `src/xref_index.bt`, `src/spike_interface.bt`):

- `sealed typed Object subclass: XrefIndex native: beamtalk_xref` with `class senders_of_bt: … => self delegate` compiled; `XrefIndex defined_selectors_bt` answered the partition map, and `XrefIndex implementors_of: #asString` (the raw function) answered a list of `{Class, Side}` tuples with no `Result` coercion. This is why D3 binds `implementorsOf/1`, not the raw function.
- `class no_such_function: x => self delegate` raised `does_not_understand`: `XrefIndex does not understand 'no_such_function:'` / `Erlang error in beamtalk_xref:no_such_function: undef`.
- `SpikeInterface native: beamtalk_interface` compiled and ran next to `Beamtalk`; `findClass: #Integer` answered `Integer`; `findSendersIn: 42 selector: #foo` raised `TypeError` with the Erlang function's message.
- `internal sealed typed Object subclass: XrefIndex native: beamtalk_xref` compiled with no diagnostic.
- A file whose name differs from its class (`class_tag.bt` declaring `SpikeInterface`) is a compile error.

**Miss experiments** (REPL, piped input; probe `((Erlang beamtalk_xref) defined_selectors_bt) at: #fallback_classes`, the partition that logs `xref_miss`): stdlib, six example packages, define/redefine/patch/remove sequences, an empty class then `>>`. Only the ClassBuilder runtime-fun class appeared. Registering `unindexed_runtime_fun` rows for it removed it from `fallback_classes`.

**Index size and cost:** `ets:info(Table, size | memory)` on the stdlib-only REPL (word size 8); synthetic `register_class/2` of 1 000 methods × (3 sends + 1 reference) timed with `erlang:monotonic_time(microsecond)`: 83.6 ms and 82.8 ms, with the senders table growing from 2 615 to 5 615 rows and 75 848 to 158 896 words.

**Not measured:** codegen time for an added visitor; BUnit fixtures against the invariant; the cross-package `internal` refusal; the other Rust callers of the compiler-port queries; `class` on a class object under a removal race; the error context on every `native:` lowering path.
