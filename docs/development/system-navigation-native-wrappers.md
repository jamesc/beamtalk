# SystemNavigation: Beamtalk logic over thin `native:` wrappers (BT-6269, phase 1 design)

**Status:** design for owner review. No stdlib, runtime or codegen change in this phase.
**Issue:** BT-6269. **Direction (owner, 2026-12-15):** "More Beamtalk, with clean native wrappers underneath." Navigation logic stays in Beamtalk, readable and composed there. The Erlang side is a set of thin `native:` classes, one per backing module, with no composition in Erlang.
**Related:** ADR 0101 Part 4 (the 19 `internal` seams), ADR 0087 (maintained xref index and its miss policy), BT-6268 (`SelectorAudit` split, in flight), BT-6238/BT-6240 (class row is the single store).

Everything below was checked against `origin/main` at `5802aa8` (2026-12-15). Measurements were taken on a debug build of that commit. Where a number is an estimate and not a measurement, it says so.

## Answers in brief

| # | Question | Answer |
|---|----------|--------|
| 1 | Wrapper shape | Yes: one `internal sealed typed Object subclass: X native: <module>` per module, each method `class … => self delegate`. Spiked and it works. The selector must equal the Erlang function name (first keyword, colon dropped), so wrapper selectors are snake_case (`senders_of:`). Errors read `XrefIndex>>…` with the Erlang-named selector. `beamtalk_interface` is too broad (it also backs `Beamtalk`) and its scanners depend on the optional compiler app, so the scanners move to a narrow module. **Owner review (class-lookup seams):** no `ClassLookup` or `ClassRegistry` wrapper. Three of the four seams are reflection questions the public API answers or should answer: `Beamtalk classNamed:` (already exists), a new `Beamtalk metaclassNamed:`, and a new `Behaviour registeredName`. That leaves two wrappers, `XrefIndex` and `MethodSourceScan`. |
| 2 | The fallback | The miss **can** still happen, but only for one case: a `ClassBuilder` class whose methods are runtime funs with no `methodSource:`. Stdlib, all six example packages, and REPL define/redefine/patch/remove sessions produced zero misses. Close the one case at its source (index those methods as `unindexed_runtime_fun`, confirmed by spike) and the fallback scans can be deleted. |
| 3 | Index coverage | **FFI sites: already indexed** (`recv_kind = erlang_ffi` + `target_module` on every send row), so no codegen and no new rows. **Field reads/writes: possible**, about +240 rows at most on stdlib (≈ +3 % of the index), but the query is per hierarchy, not system-wide, so the payoff is small. **Announce sites: not worth it** (22 sites, per-class query, needs type resolution in codegen). |
| 4 | Layout | `SystemNavigation` ≈ 1 490 lines after BT-6268 (from 2 183 today, of which ≈ 690 move to `SelectorAudit`). After the recommended phase-2 steps, `SystemNavigation` ≈ 1 230 and `SelectorAudit` ≈ 540. The tolerant class walk and the row → `#{#class, #selector, #line}` mapping stay in `SystemNavigation`. `SelectorAudit` calls them; it copies nothing. |
| 5 | Behaviour | Every public query keeps its shape, order and BUnit/E2E tests. The miss policy goes away because the miss cannot occur once step 1 lands. Removed-mid-query tolerance (BT-4095, BT-4111) stays in Beamtalk, unchanged. |
| 6 | Phase 2 | Fourteen small PRs (below): all but step 6 recommended. Steps R2 and R3 add public API (CHANGELOG and docs); R1 widens a public signature. Not recommended: a seven-method `MethodSourceScan` wrapper, indexing announce sites, indexing field accesses before there is a release-mode need. |

## Where things stand today

`stdlib/src/system_navigation.bt` is 2 183 lines. It is a plain `sealed typed Object` class, not `native:`, because ADR 0101 made `native:` name one module and this class reaches several. Every Erlang call is funnelled through 19 `class internal` seams (lines 2100 to 2183):

| Backing module | Seams | What they do |
|----------------|------:|--------------|
| `beamtalk_xref` | 6 | `implementors_of_bt`, `senders_of_bt`, `references_to_bt`, `defined_selectors_bt`, `all_sends_bt`, `all_sent_selectors_bt`: each returns `#{#indexed, #fallback_classes}` |
| `beamtalk_interface` | 11 | `findClass`, `classesNamed`, `liveClassName`, plus the per-method scanners `allSendsIn`, `findSendersIn`, `findReferencesToIn`, `announceSitesIn`, `findFieldReadersIn`/`WritersIn`, `ffiSitesIn` |
| `beamtalk_class_registry` | 1 | `class_object_tag` |

Two corrections to the issue text:

- `beamtalk_extensions` is **not** called from `system_navigation.bt` any more (grep: zero hits). There are three backing modules, not four.
- Two of the `_bt` functions in `beamtalk_xref` already do composition in Erlang: `miss_partition/1` (loaded set minus indexed set, one `gen_server:call` per candidate, one log line per miss) and the stale-row drop against the loaded set. That is exactly the layering the owner direction rules out, so those functions change in phase 2 as well, not just the Beamtalk file.

Two kinds of query, as the issue says:

- **Index-backed with a fallback:** `implementorsOf:`, `sendersOf:`, `referencesTo:`, `selectorsMatching:`, and the two audits (`unimplementedSelectors`, `unusedSelectors`).
- **Pure source scans:** `fieldReadersOf:in:`, `fieldWritersOf:in:`, `ffiSitesFor:`, `announcementsSentBy:`/`announcementSitesSentBy:`, `messagesSentBy:`, `methodsMatching:`.

The scanners are not as thin as the seams suggest. In `beamtalk_interface.erl` they occupy about 370 of 1 654 lines (lines 286 to 660): argument normalisation (`name_arg`), diagnostic logging (`log_compiler_diagnostics`), tuple reshaping (`allSendsIn`). They call `beamtalk_compiler`, which is not started in a release (`include-compiler = false` is the release default, see `beamtalk_class_publish.erl`), and every one degrades to `[]` when the compiler is absent. `stdlib/test/system_navigation_fields_test.bt` records the consequence: the compiler port is not running under BUnit, so the per-method scanners return `[]` there and their behaviour is only testable in the E2E REPL suite.

## 1. Wrapper shape

### The proposed set

Each wrapper is a class-side facade (ADR 0129), `internal` to the stdlib package, in its own file named after the class (the compiler requires this):

```beamtalk
internal sealed typed Object subclass: XrefIndex native: beamtalk_xref

  class senders_of: aSelector :: Symbol -> List(Dictionary) => self delegate
  class references_to: aClass :: Symbol -> List(Dictionary) => self delegate
  class implementors_of: aSelector :: Symbol -> List(Tuple) => self delegate
  class defined_selectors -> List(Dictionary) => self delegate
  class all_sends -> List(Dictionary) => self delegate
  class all_sent_selectors -> List(Dictionary) => self delegate
```

| Wrapper | Module | Methods (end state) |
|---------|--------|---------------------|
| `XrefIndex` | `beamtalk_xref` | 6 to 7 readers (above, plus `ffi_sites` if step 3 lands) |
| `MethodSourceScan` | new `beamtalk_method_source_scan` | `allSendsIn`, `findFieldReadersIn`, `findFieldWritersIn`, `announceSitesIn` (4) |

`SystemNavigation` and `SelectorAudit` then contain no `(Erlang …)` expression at all. The class-lookup seams do **not** get wrappers; see the next subsection.

### ADR 0101 checks

**Name-matching rule (Part 1, "Naming rule", `docs/beamtalk-native-erlang.md:74`).** The Erlang function is the first keyword with the colon removed; the remaining keyword values follow as positional arguments; a class-side method gets no `Self`. So `class findSendersIn: s selector: sel` binds to `beamtalk_interface:findSendersIn(S, Sel)`. Consequences:

- The existing seam names (`sendersIn:selector:`, `fieldReadersIn:field:`) do **not** bind. They have to be renamed to the Erlang names (`findSendersIn:selector:`, `findFieldReadersIn:field:`).
- Wrapper selectors that mirror `beamtalk_xref` read as snake_case (`senders_of:`). I recommend accepting that. The alternative is to add camelCase exports (`sendersOf/1`) to `beamtalk_xref`, which is an Erlang module with an Erlang naming style, adds a second spelling of every function, and so breaks the "no duplicate implementations" rule in spirit. The wrapper is `internal`, so the odd spelling is not public API.
- A first keyword that is an Erlang reserved word is a compile error (`check_native_delegate_reserved_word`). None of the names above is one.

**Result coercion and error wrapping (Part 1 "`native:` must NOT lower to a bare call", Part 2).** `native:` goes through the shared `native_call` boundary, so it gets the same ADR 0076 coercion and the same wrap-by-default as inline FFI:

- Coercion only fires on a returned bare `{ok, V}` or `{error, R}`. None of the functions above returns one: they return lists, maps, atoms, or class-object 3-tuples. `implementors_of/1` returns a *list* of `{Class, Side}` pairs, which is not coerced. A reviewer should still check every new wrapper function for this, because a function that later returns `{error, _}` would silently turn into a `Result`.
- Errors carry the Beamtalk class and selector as context. Spike result: `XrefIndex no_such_function: #x` raised `does_not_understand` with message `XrefIndex does not understand 'no_such_function:'` and hint `Erlang error in beamtalk_xref:no_such_function: undef`. A `badarg`-style failure inside an Erlang function surfaces as the function's own `#beamtalk_error{}` (`TypeError`, message `findSendersIn:selector: expects a binary source and an atom or binary selector`). So errors read `XrefIndex>>senders_of:` as long as the Beamtalk selector is the Erlang name, which the rule above already forces.
- `self delegate` needs a declared return type or the build warns (`check_native_delegate_return_type`); stdlib builds with `--warnings-as-errors`.
- Typed callers get argument checks at compile time. The spike showed `findSendersIn: 42 selector: #foo` rejected as `expects String, got Integer`, which the current untyped seams do not do for the Erlang side.

**`internal` or public (language-features §"Class-Level `internal`", ADR 0071).** A class can be `internal`. Spike: `internal sealed typed Object subclass: XrefIndex native: beamtalk_xref` compiles in a package and is referenced from another class in the same package without a diagnostic. I did **not** verify the cross-package refusal (`E0401`); the language-features page documents it and I took it from there. `internal` classes stay visible to reflection and docs, so the wrappers will show up in `Workspace classes` and `unusedSelectors` output. They are sent from `SystemNavigation`/`SelectorAudit`, so they are not "unused", but step 0 should assert that.

**Two wrappers on one module.** The spike compiled and ran a second class (`SpikeInterface native: beamtalk_interface`) next to the public `Beamtalk`, and several stdlib classes already share a module (`beamtalk_stream`, `beamtalk_telemetry`, `beamtalk_test_runner`, `beamtalk_session_primitives`), so an internal second wrapper on `beamtalk_interface` is legal. After the owner review it is not needed (next subsection).

### The class-lookup seams: public reflection instead of two thin wrappers

An earlier draft of this document proposed `ClassLookup` (3 methods) and `ClassRegistry` (1 method). The owner's review asked whether those hide reflection questions behind new internal names. Checked one by one against the code:

| Seam | Finding | Proposed home | Public API? |
|------|---------|---------------|-------------|
| `findClass:` | `beamtalk_interface:findClass/1` and `classNamed/1` have identical bodies; both call `handle_class_named/1`, which already resolves metaclass tags (`#'Foo class'`) through `resolve_metaclass_tag/1`. The public `Beamtalk classNamed:` (`stdlib/src/beamtalk.bt`, `-> Class \| Nil`) is the same function. The "alias because `classNamed:` triggers compile-time validation" comment is stale for our callers: the validator (`ReflectionMethodValidator`) accepts a symbol literal or any identifier. Callers of the `findClass` export: only `system_navigation.bt` (lines 141, 244, 513, 750, 780) and `beamtalk_interface_registry_tests.erl`; `process_navigation.bt` and `supervision_tree.bt` define an unrelated `SupervisionTree>>findClass:` and do not call it. `beamtalk_workspace_bootstrap.erl:50` mentions the name in a comment only. One caller (announce sites, line 750) passes a class-name *binary*, which the runtime accepts but `classNamed:`'s `Symbol` type does not. | `SystemNavigation` calls `Beamtalk classNamed:`. Delete the `findClass` export and the seam; point the Erlang tests at `classNamed/1`. Widen `classNamed:` to `Symbol \| String` (the runtime already takes both; `beamtalk_interface_tests.erl:264` pins the binary case). | Signature widening of an existing public method (docs; CHANGELOG line) |
| `classesNamed:` | The tolerant bulk lookup. It skips a class still inside `init/1` (no reverse-index row yet), which `classNamed:` does not: `classNamed:` goes through `class_object_for_pid`, which calls the class process on a metadata miss, so a class mid-`init` blocks it until the call times out (then answers `nil`). The skip matters only under concurrent class loading. After steps 2a to 2c its only internal callers (the fallback scopes) are gone. | Do not make it public on `Beamtalk`. The public `SystemNavigation classesNamed:` (documented, one example) becomes a Beamtalk loop: `names inject: … into: [… Beamtalk classNamed: n …]` dropping `nil`. Delete the Erlang `classesNamed/1`. The one behaviour difference (a class mid-`init`: `nil` after a delay instead of skipped at once) gets a characterisation test; if the owner wants it kept, move the `class_name_for_pid` check into `handle_class_named/1` instead, which would also change `classNamed:`. | No |
| `liveClassName:` | Backs the public `SystemNavigation isRemoved:` and `sortKeyOf:`. `Behaviour>>name` cannot replace it: it is `@primitive "className"`, which calls `class_name_safe/1`, which falls back to a `gen_server:call` on a reverse-index miss, so on a removed class it exits `noproc`. The pure-ETS reader the walk needs already exists: `beamtalk_object_class_read:class_name_or_undefined/1` (no message, `undefined` on a miss). `liveClassName/1` adds only the object-tag match and a remote-node check (answers `nil` for a pid on another node, BT-5192). | A public `Behaviour>>registeredName -> Symbol \| Nil`: the name the class is registered under, `nil` once removed, never sends to the class. A `sealed` `@primitive` reflection method like `name` (reflection facades stay `@primitive`, ADR 0101 Part 3), so there is no wrapper. `SystemNavigation isRemoved:` stays as a one-line `aClass registeredName isNil`; `sortKeyOf:` uses `registeredName` directly (one atomic read, no check-then-`name` race). Delete `liveClassName/1`; `beamtalk_dist_class_scope_tests` and `beamtalk_class_sup_tests` keep their assertions against the new intrinsic. | **Yes, new public method** |
| `class_object_tag:` | `Metaclass>>name` is `(self thisClass name asString ++ " class") asAtom`, i.e. the same display tag. But `senderClassFor:classSide:` holds only the owner *name*, and the point of BT-4095 is to avoid sending to a class that may be gone, so it cannot ask a class object for its metaclass name. Re-deriving the tag in Beamtalk (`(owner asString ++ " class") asAtom`) would copy the formula and the persistent-term caching the registry already shares with `beamtalk_class_dispatch`, which the duplication rule forbids. | A public `Beamtalk metaclassNamed: aName -> Metaclass \| Nil`, the pair of `classNamed:`. Implemented in `beamtalk_interface` by the base-class branch of the existing `resolve_metaclass_tag/1` (a few lines, no tag string round trip). `senderClassFor:classSide:` becomes `isClassSide ifTrue: [Beamtalk metaclassNamed: owner] ifFalse: [Beamtalk classNamed: owner]`. Drops the `ClassRegistry` wrapper and the `class_object_tag` seam; `class_object_tag/1` stays in `beamtalk_class_registry` for its other callers. | **Yes, new public method** |

Result: no `ClassLookup`, no `ClassRegistry`. After phase 2 the navigation code reaches the runtime through two internal wrappers (`XrefIndex`, `MethodSourceScan`) and one public reflection surface (`Beamtalk classNamed:`/`metaclassNamed:`, `Behaviour registeredName`).

### Is `beamtalk_interface` too broad?

Yes, for the scanners. It is the backing module of the public `Beamtalk` class (help, version, `dispatch/3` for `@primitive`s), and the scanners reach into an optional app. Moving them out is a pure code move. I propose `beamtalk_method_source_scan` in `beamtalk_stdlib` (next to `beamtalk_interface`; same app, so no dependency change). The class-lookup functions stay in `beamtalk_interface` and are reached through the public `Beamtalk` class, as described above.

Note the wrapper set does **not** shrink the Beamtalk line count: the xref and scanner seams become about 60 lines of wrappers with doc comments. The value is a typed, testable layer plus the rest of this document. Do the wrappers late (step 4), once the deletions have shrunk the scanner set.

## 2. The fallback: can a loaded class still be missing from the index?

### Code path

A class is "loaded" when it has a row in the class store (`beamtalk_class_registry:loaded_class_entries/0`, after BT-6238). The index is written in the class process's `init/1` (`beamtalk_object_class.erl:895`, `beamtalk_class_publish:register_xref/2`), synchronously, before `init` returns, so a class is never observable as loaded without its rows. Redefinition goes through `refresh_xref/2` (purge then register, line 1201). Removal goes through `beamtalk_class_lifecycle:purge_class_registries/1`. `miss_partition/1` reports a class when it is loaded, has no rows in the methods table, and `class_defines_methods/1` is true.

That leaves three ways to be loaded, method-bearing and unindexed:

1. **`register_xref(_, [])` is a no-op, and the ClassBuilder path can produce `[]` for a class that has methods.** `builder_method_xref/1` (`beamtalk_class_builder.erl:519`) only emits rows for selectors that have `methodSource:`/`classMethodSource:` text. `methods: #{#a => [:s | 1]}` installs a runtime fun and no source, so there is no row. **Reproduced, see below.**
2. `register_xref/2` is skipped when `beamtalk_xref` is not running (`xref_not_running`, debug log). That is the early-bootstrap and minimal-embedded-runtime case; no class is indexed then, and the stub classes are re-registered by `refresh_xref` once compiled.
3. A narrow race between a class process starting and the registry row appearing is closed by the synchronous `init/1` ordering above. I did not find a window.

### Measurement

I counted `fallback_classes` from the same partition that emits the `xref_miss` warning (one warning per entry per query). Counting log lines was not usable: `beamtalk workspace logs` showed zero `xref_miss` lines even for the known miss below, so the log does not carry that warning at the workspace's level.

| Scenario | Loaded classes | `fallback_classes` |
|----------|---------------:|--------------------|
| Stdlib at boot (REPL) | 133 | `#()` for `implementors_of_bt`, `defined_selectors_bt`, `all_sends_bt` |
| Example packages: getting-started, bank, chat-room, gof-patterns, otp-tree, sicp | 136 to 166 | `#()` in all six, for `defined_selectors_bt` and `all_sends_bt` |
| REPL: define a class, redefine it, `Foo >> qux`, `Foo class >> make`, `removeSelector:`, `removeFromSystem`, redefine after removal | n/a | `#()` after every step |
| REPL: value class with no methods, then `Bare2 >> hello => 1` | n/a | `#()`; `implementorsOf: #hello` answers `#(Bare2)` from the index |
| REPL: `Object classBuilder name: #DynTwo; methods: #{#dynA => [:s \| 1], …}; register` | n/a | **`#(#DynTwo)`** |

Not run: the BUnit suite with its fixtures loaded. The BUnit harness does not start the compiler port, and I did not instrument the logger, so I cannot say how many misses the fixtures produce. Step 0 adds the invariant check that answers this in CI.

### The one live case, and the fix

`SystemNavigation implementorsOf: #dynA` answered `#(DynTwo)` only through the fallback (`c includesSelector:`). `sendersOf:` and `referencesTo:` answered `#()` either way, because a runtime fun has no source to scan. So for these classes the fallback matters for exactly two queries: `implementorsOf:` and `selectorsMatching:`, both of which only need selector names.

Spike (not committed): registering `unindexed_runtime_fun` rows for the class through `beamtalk_xref:register_class/2`, which is what the bootstrap stubs already do (`stub_method_entry/2`), made `fallback_classes` `#()` and `implementors_of_bt: #dynA` answer `#(#{#class_side => false, #owner => #DynSix})`; `SystemNavigation implementorsOf: #dynA` answered `#(DynSix)` from the index alone. The change for phase 2 is therefore local: `builder_method_xref/1` also emits an `unindexed_runtime_fun` row for each installed selector without source.

### Conclusion

The miss is a bug in the index writer, not a property of the design. Fix it there, assert the invariant in CI, and delete the scans. Delete the policy code too: `miss_partition/1`, `class_defines_methods/1`, `log_xref_miss/2`, the `Loaded` set, and the `_bt` partition shape (`#{indexed, fallback_classes}` becomes a plain row list). The stale-row drop in Erlang is redundant with Beamtalk's own tolerance: `senderClassFor:classSide:` answers `nil` for an owner that no longer resolves and every caller drops it (BT-4111).

If you want a safety net, keep one function `beamtalk_xref:loaded_unindexed_classes/0` and use it only from tests and `beamtalk doctor`. It must not feed a runtime scan.

Beamtalk helpers that become dead (line ranges from the method table of `system_navigation.bt`): `collectSendersFor:in:into:` (22), `appendSendersIn:…` (14), `collectReferencesFor:in:into:` (23), `appendReferencesIn:…` (14), `collectAllSendsIn:…` (36), `appendAllSendsIn:…` (28), `recordSend:…` (25), `collectSentSelectorsIn:into:` (29), `addSentSelectorsIn:into:` (16), `unionFallbackClasses:with:` (7), `selectorsForClass:` (11), and the seams `sendersIn:selector:`, `referencesIn:class:`, `registeredClassesNamed:`: about **231 lines**, plus about 100 lines of inline fallback code and miss-policy prose in `implementorsOf:`, `sendersOf:`, `referencesTo:`, `selectorsMatching:`, `unimplementedSelectors`, `unusedSelectors`. Total ≈ **330 lines**, counted from the method table, not from a patch. `walkMethodsOf:into:do:` stays while any scan remains (`methodsMatching:`, fields, announcements). `classesNamed:` is documented public API with a doc example, so it stays, as a Beamtalk loop over `Beamtalk classNamed:` (see section 1).

One caveat the miss policy never covered: for a *live-patched* method (`ClassBuilder` with `methodSource:`), `beamtalk_xref:build_method_entry/5` indexes sends but **leaves `references` empty** ("there is no runtime 'all references' walker") and drops sends whose selector is not yet an atom. The class is indexed, so no fallback fires, and `referencesTo:` is already incomplete for those methods. That is existing behaviour and out of scope here, but it matters for step 4 (any new channel needs a live-patch story).

## 3. Index coverage

Today the index has four tables. On a stdlib-only REPL (133 classes), measured with `ets:info/2`:

| Table | Rows | Memory |
|-------|-----:|-------:|
| `beamtalk_xref_senders` | 2 615 | 607 KB |
| `beamtalk_xref_references` | 3 901 | 693 KB |
| `beamtalk_xref_methods` | 1 793 | 409 KB |
| `beamtalk_xref_state_vars` | 137 | 14 KB |
| Total | 8 446 | ≈ 1.7 MB |

Cost calibration (synthetic, debug build): registering one class of 1 000 methods with 3 sends and 1 reference each (4 000 rows) took 83 ms through `beamtalk_xref:register_class/2`, about **21 µs per row**; the senders table grew by 221 bytes per row. The same arithmetic gives about 175 ms of index inserts for stdlib at boot today.

### Per scan

| Query | Today | Index it? | Rows added (stdlib) | Codegen | BT lines deleted | Verdict |
|-------|-------|-----------|---------------------|---------|-----------------:|---------|
| `ffiSitesFor:` | Scans **every method of every class** per call | **Already indexed.** Every send row has `recv_kind` and, for `Erlang <module>` chains, `target_module`; `callers_of_native_module/1` reads them already. Function name is the first keyword of the stored selector, arity is the keyword count (unary 0, binary 1). | 0 | none | 49 (`collectFfiSitesFor…` 23, `appendFfiSitesIn…` 18, seam 8) | **Do** |
| `fieldReadersOf:in:` / `fieldWritersOf:in:` | Scans the class and all subclasses | Possible: one row per `(class, field, read\|write, method, line)` | ≤ 238 (upper bound from `grep 'self\.'`, counts comments too) ≈ +52 KB, +5 ms at boot | New visitor beside the send walker (one extra traversal per method if not merged) | 46 + 3 + 3 | **Optional, last** |
| `announcementsSentBy:` | Scans one class's methods | Possible, but the event argument must resolve to an `Announcement` subclass, which needs type information in the codegen walk | 22 call sites | Type-aware walk | 62 | **Don't** |
| `messagesSentBy:` | Parses one method | Not needed | n/a | n/a | 0 | Keep the scan |
| `methodsMatching:` | Regex over every source | Not index-shaped | n/a | n/a | 0 | Keep |

The principle I would write down: **index what is queried system-wide; scan what is queried per method or per hierarchy.** `ffiSitesFor:` is the only scan that walks the whole system, and it is free to index. The field queries are bounded by one class hierarchy.

Why indexing fields is still worth listing: a scan needs the compiler port, which a release does not start, so `fieldReadersOf:in:` silently answers `#()` in a release today; and it is untestable under BUnit. Those are real, but they apply to every scan, and a release is not a stated target for these queries. I would not take the codegen and live-patch work on until someone needs the release-mode answer.

Rust side: `field_accesses_query.rs` (346 lines), `ffi_sites_query.rs` (365) and `announce_sites_query.rs` (307) are the compiler-port queries behind these scans. Grep finds the compiler-port handlers (`source_queries.rs`) as their only callers, so `ffi_sites_query.rs` and `field_accesses_query.rs` become deletable once nothing calls them. Confirm that in the step that deletes them; I did not trace every consumer (LSP, MCP, REPL ops).

Live patches: any new row channel must be written by the runtime live-patch path (`build_method_entry/5`) as well, or a patched method disappears from the answer where today's scan would find it. For FFI sites this is already true (`sends_from_source` records `target_module`), with the existing caveat that a never-seen function atom is dropped (`binary_to_existing_atom`). For fields it needs a new compiler-port operation.

## 4. The resulting layout

### After BT-6268 (`SelectorAudit` split)

BT-6268's PR is not open as of this writing, so this is a projection from the section map of `system_navigation.bt`:

| Part | Lines today (one file) | Where it lands |
|------|-----------------------:|----------------|
| Registry overview, tolerant walk, trait users, implementors, messagesSentBy, senders, announcements, references, fields, FFI, methodsMatching, selectorsMatching | 1 to 1 406 | `SystemNavigation` |
| Unimplemented selectors + unused selectors and their helpers | 1 407 to 2 099 (≈ 690) | `SelectorAudit` (+≈ 40 for header and docs) |
| Seams | 2 100 to 2 183 (84) | each seam goes with its callers |

Projected: `SystemNavigation` ≈ 1 490 lines, `SelectorAudit` ≈ 730. BT-6268's PR may differ; re-derive when it opens.

### After phase 2 (steps 0 to 5)

```beamtalk
// SystemNavigation: composes the wrappers; no (Erlang …) anywhere.
  class sendersOf: aSelector :: Symbol -> List(Dictionary) =>
    (aSelector isKindOf: Symbol) ifFalse: [
      self error: "SystemNavigation sendersOf: requires a Symbol argument"
    ]
    self siteRecordsFrom: (XrefIndex senders_of: aSelector)

  class implementorsOf: aSelector :: Symbol -> List(Behaviour) =>
    (aSelector isKindOf: Symbol) ifFalse: [
      self error: "SystemNavigation implementorsOf: requires a Symbol argument"
    ]
    (XrefIndex implementors_of: aSelector)
      inject: List new
      into: [:acc :pair |
        {owner, classSide} := pair
        cls := self senderClassFor: owner classSide: classSide
        cls isNil ifTrue: [acc] ifFalse: [acc add: cls]
      ]

  class ffiSitesFor: aSpec :: String -> List(Dictionary) =>
    {module, function, arity} := self parseFfiSpec: aSpec
    self siteRecordsFrom: (XrefIndex ffi_sites: module function: function arity: arity)
```

```beamtalk
// SelectorAudit: its own queries, shared walk and row mapping come from SystemNavigation.
  class unimplementedSelectors -> List(Dictionary) =>
    sends := XrefIndex all_sends
    defined := self definedSetFrom: XrefIndex defined_selectors
    … // the existing grouping/DNU-scope logic, minus the fallback scan
```

(Sketches only. The `ffi_sites` selector and its arguments are illustrative: step 3 decides the final shape. The `ffiSitesFor:` example above is the only place I changed a method's result shape, so I kept the call-site mapping through `siteRecordsFrom:`, the renamed `indexedSiteRecordsFrom:into:`.)

Where the shared pieces live:

- **Tolerant class walk** (`liveClassesIn:inject:into:`, `liveClassesIn:select:`, `isRemoved:`, `classesNamed:`): stays in `SystemNavigation`. They are public and documented, and `SelectorAudit` is the only other user. `SelectorAudit` sends them to `SystemNavigation`; it does not copy them. If a third user appears, extract a leaf `ClassWalk` below both, per `architecture-principles.md` § Duplication & the Shared-Leaf-Module Pattern.
- **Row → `#{#class, #selector, #line}` mapping** (`siteRecordsFrom:`, `senderClassFor:classSide:`): stays in `SystemNavigation` as `internal` helpers. `SelectorAudit` consumes `all_sends`/`defined_selectors` rows and does its own grouping, so it does not need them.
- **Stale and mid-query tolerance:** the nil-drop in `senderClassFor:classSide:` (BT-4111) and `liveClassesIn:` (BT-4095). Both are already Beamtalk; nothing moves.

### Line counts

| | Today | After BT-6268 | After steps 0 to 5 |
|-|------:|--------------:|-------------------:|
| `system_navigation.bt` | 2 183 | ≈ 1 490 | ≈ 1 230 |
| `selector_audit.bt` | n/a | ≈ 730 | ≈ 540 |
| Two wrapper files | 0 | 0 | ≈ 60 |
| `(Erlang …)` expressions in navigation code | 19 | 19 | 0 |

The fallback deletions split by where the code lives. In `system_navigation.bt`: senders and references helpers (36 + 37), the `sendersIn`/`referencesIn`/`registeredClassesNamed` seams (6), about 60 lines of inline fallback code and prose, and the FFI scan (49), roughly 190 lines in all. The seams that remain (≈ 50) become the two wrapper files or calls to public reflection, and the rewritten bodies add back ≈ 30, so ≈ 1 490 − 190 − 50 + 30 ≈ 1 230. In `selector_audit.bt`: `collectAllSendsIn`, `appendAllSendsIn`, `recordSend`, `collectSentSelectorsIn`, `addSentSelectorsIn`, `unionFallbackClasses` and `selectorsForClass` (≈ 150) plus ≈ 40 of inline fallback, so ≈ 730 − 190 ≈ 540. These are estimates from line ranges of the method table, not from a patch.

Erlang: `beamtalk_xref.erl` loses `miss_partition/1`, `class_defines_methods/1`, `log_xref_miss/2`, `bt_site_result/2` (≈ 90 lines with docs) and the `Loaded` filtering in four `_bt` functions; `beamtalk_interface.erl` loses ≈ 370 scanner lines, which move (4 of 7 functions survive) into `beamtalk_method_source_scan.erl`.

## 5. Behaviour

Every public query answers what it does today. What changes, and what does not:

| Query | Result shape | Order | Miss policy | Removed mid-query |
|-------|--------------|-------|-------------|-------------------|
| `implementorsOf:` | `List(Behaviour)`, instance side as class, class side as metaclass | index order (`implementors_of/1` returns `lists:usort` of `{Class, Side}`), then the fallback tail today; the tail disappears | Fallback gone; **only difference** is ClassBuilder-runtime-fun classes, which step 1 indexes, so the answer is unchanged | row whose owner no longer resolves is dropped (BT-4111) |
| `sendersOf:` / `referencesTo:` | `List(Dictionary)` with `#class #selector #line` | index row order, fallback appended today | as above (the fallback could never find a runtime-fun method's sends anyway: no source) | nil-drop, unchanged |
| `selectorsMatching:` | sorted unique `List(Symbol)` | `unique sort` | as above | `liveClassesIn:` on the fallback scope goes with the fallback |
| `unimplementedSelectors` / `unusedSelectors` | `List(Dictionary)` | unchanged: grouping and sort are Beamtalk | fallback scans removed; same ClassBuilder caveat | walks stay on `liveClassesIn:` |
| `ffiSitesFor:` | `List(Dictionary)` | **today:** class walk order, then method order, then line. **Index:** table order unless regrouped. Step 3 must regroup rows by `aScope methods` order so the result is identical, and pin it first. | n/a (no fallback today) | **improves:** index rows are nil-dropped like senders |
| `fieldReadersOf:in:` / `fieldWritersOf:in:` | unchanged (scans stay in the recommended plan) | unchanged | n/a | **existing gap, unchanged:** `collectFieldAccessesOf:` walks `aClass allSubclasses` with a plain `inject:into:`, not `liveClassesIn:`, so a subclass removed mid-query can raise. Out of scope; filed as a note for step 0's characterisation test. |
| `announcementsSentBy:` | unchanged (scan stays) | unchanged | n/a | unchanged |
| `messagesSentBy:` / `methodsMatching:` | unchanged | unchanged | n/a | unchanged |

Two honest notes on the table:

- "Index order" for `sendersOf:`/`referencesTo:` is an ETS bag order, not a specified one. Today's tests do not assert it. Step 0 should decide whether to pin it or to sort in Beamtalk; I recommend leaving it as is, because the issue is a no-behaviour-change refactor.
- **Audit paths and mid-query removal (review finding on this PR).** The nil-drop in `senderClassFor:classSide:` covers senders, references and implementors. For `defined_selectors` and `all_sends` (the audit queries) the Erlang `Loaded` filter is today the only guard against a row left by a class removed mid-query: such a row could hide an "unimplemented" report or add a phantom send. So step 0 adds a characterisation case for an audit query racing `removeFromSystem`, and steps 2c/2d must either keep an owner-liveness check on those rows in Beamtalk (via `liveClassesIn:` or `registeredName`) or keep the Erlang filter until that case passes without it. Step 2d does not land before then.
- The fallback removal is a behaviour change for **one input**: a class that is loaded, method-bearing and unindexed. That input is eliminated in step 1 (same PR train), and the invariant is asserted from then on. If step 1 slips, steps 2a to 2c must not land.

## 6. Phase 2 plan

Each step is one PR. "Independent" means it can land in any order relative to the others marked so, once its stated prerequisite is in.

| # | Step | Prerequisite | Acceptance check | Tests that pin it |
|---|------|--------------|------------------|-------------------|
| 0 | **Characterise.** Add E2E REPL-protocol cases (the compiler port is only there) for the order and mid-query tolerance of `sendersOf:`, `referencesTo:`, `ffiSitesFor:`, `fieldReadersOf:in:` and `implementorsOf:` on a ClassBuilder-runtime-fun class; add `beamtalk_xref:loaded_unindexed_classes/0` and an EUnit invariant that it is `[]` after stdlib boot; add a case for an audit query (`unimplementedSelectors`/`unusedSelectors`) racing `removeFromSystem`, and one for `classesNamed:` on a class mid-`init`. No production change beyond the reader. | none | New cases pass on `main`; the ClassBuilder-runtime-fun case **fails or is marked `PIN-BUG`** until step 1 | `tests/repl-protocol/cases/workspace_native_api.btscript`, `beamtalk_xref_tests` |
| 1 | **Close the miss at the writer.** `builder_method_xref/1` emits `unindexed_runtime_fun` rows for installed selectors with no source. | 0 (independent otherwise) | Spike scenario: `fallback_classes` is `#()` after `classBuilder … methods: … register`; `implementorsOf:` answers from the index; step-0 `PIN-BUG` flips | `beamtalk_class_builder_tests`, `beamtalk_xref_tests`, `class_builder_*` BUnit, step-0 invariant |
| 2a | **Drop the fallback for senders and references.** Erlang `senders_of_bt/1`, `references_to_bt/1` answer a plain `[bt_row()]`; delete `collectSendersFor…`, `appendSendersIn…`, `collectReferencesFor…`, `appendReferencesIn…`, the `sendersIn`/`referencesIn` seams | 1 | `system_navigation_senders_test`, `…_references_test`, E2E cases unchanged and green; ≈ 110 lines deleted | those tests; replace `miss_policy_fallback_test_` for these two queries with the step-0 invariant |
| 2b | Same for `implementorsOf:` and `selectorsMatching:` (and `defined_selectors_bt`): delete `selectorsForClass:`, fallback blocks (the `registeredClassesNamed:` seam stays: the public `classesNamed:` still uses it until R4) | 1; independent of 2a | `system_navigation_implementors_test`, `…_selectors_matching_test` unchanged and green | those tests; EUnit `miss_policy` cases retired |
| 2c | Same for the audit queries (`all_sends_bt`, `all_sent_selectors_bt`): delete `collectAllSendsIn…`, `appendAllSendsIn…`, `recordSend…`, `collectSentSelectorsIn…`, `addSentSelectorsIn…`, `unionFallbackClasses…`. **Rebase on BT-6268**: these methods live in `SelectorAudit` by then. Keep an owner-liveness check on `all_sends`/`defined_selectors` rows in Beamtalk (`liveClassesIn:` or `registeredName` once R3 is in), because the Erlang `Loaded` filter is their only guard today | 1 and BT-6268 merged; independent of 2a, 2b | `system_navigation_unimplemented_test`, `…_unused_test` (or their `SelectorAudit` names) unchanged and green; the step-0 audit-vs-`removeFromSystem` case passes with the Erlang filter still in place | those tests, step-0 case |
| 2d | **Retire the policy code.** Delete `miss_partition/1`, `class_defines_methods/1`, `log_xref_miss/2`, `bt_site_result/2` and the `Loaded` set from the remaining `_bt` functions; update ADR 0087 §Authoritativeness to say the invariant is test-enforced. **Does not land until the step-0 audit race case passes without the Erlang filter** | 2a, 2b, 2c | `just lint`, `just dialyzer`, `just test-runtime`; no `xref_miss` string left outside the ADR | `beamtalk_xref_tests` |
| 3 | **FFI sites from the index.** `beamtalk_xref:ffi_sites/3` reads existing `erlang_ffi` send rows (derive function and arity from the stored selector); `ffiSitesFor:` composes `XrefIndex` + `siteRecordsFrom:` with rows regrouped by `aScope methods` order; delete the scan path and the `ffiSitesIn` seam and Erlang function. Prove equality first: a conformance test runs the old scan and the index over every `(Erlang m) f` site in stdlib and requires equal sets (generated, not hand-picked) | 0 (independent of 1 to 2d) | Conformance test green; `system_navigation_ffi_sites_test` unchanged; ≈ 49 BT lines, ≈ 40 Erlang lines deleted | conformance test; `system_navigation_ffi_sites_test`; E2E case from step 0 |
| 4 | **Wrappers and the narrow scan module.** Add `XrefIndex`; move the four surviving scanners to `beamtalk_method_source_scan` and wrap them as `MethodSourceScan`; rename the seams to the Erlang names; remove every `(Erlang …)` expression from `SystemNavigation`/`SelectorAudit` | 2d, 3, R1, R2, R3, R4 (so the scan module is already four functions and the class-lookup seams are gone) | `grep -c '(Erlang' stdlib/src/system_navigation.bt stdlib/src/selector_audit.bt` is 0; `beamtalk_interface_*_tests` split to match the move; wrappers carry return types (no `delegate` warning) | new BUnit file per wrapper (`XrefIndex`, `MethodSourceScan`) asserting selectors and a round-trip; existing navigation tests unchanged; step-0 assertion that wrapper methods are not reported by `unusedSelectors` |
| 5 | **Docs.** ADR 0101 Part 4 gets a status line pointing at the wrappers; `docs/development/surface-parity.md` needs no entry (no surface change) but confirm; ADR 0087 note from 2d | 4 | `just lint-docs-refs`, `just test-learn` | n/a |
| 6 (optional, not recommended now) | Index field reads/writes: a codegen walker plus a compiler-port operation for the live-patch path. Only if a release-mode requirement for `fieldReadersOf:in:` appears | 0, 4 | Corpus test comparing scan and index over stdlib; `just test-corpus` | `system_navigation_fields_test` plus a new generated corpus |
| R1 | **Public API: widen `Beamtalk classNamed:`.** Parameter type `Symbol \| String` (the runtime already accepts both); `SystemNavigation` calls `Beamtalk classNamed:` instead of `findClass:`; delete the `findClass/1` export, the `findClass:` seam and the stale alias comment; point `beamtalk_interface_registry_tests` at `classNamed/1`; fix the comment at `beamtalk_workspace_bootstrap.erl:50`. **Adds/changes public API: CHANGELOG + `docs/beamtalk-language-features.md`/`beamtalk.bt` doc comment.** | none; independent of 0 to 3 | No `findClass` left in `runtime/` or `stdlib/src/system_navigation.bt`; every `system_navigation_*` test unchanged and green; metaclass tags still resolve (`Beamtalk classNamed: #'Foo class'`) | `beamtalk_interface_tests` (atom and binary), `beamtalk_interface_registry_tests` (renamed calls), a BUnit case for a `String` argument |
| R2 | **Public API: `Beamtalk metaclassNamed: aName -> Metaclass \| Nil`.** Base-class branch of `resolve_metaclass_tag/1` exported as `metaclassNamed/1`; `senderClassFor:classSide:` uses it; drop the `classObjectTag:` seam. **Adds public API: CHANGELOG + docs.** | none; independent of R1 | `senderClassFor:classSide:` answers the same objects as before for live, removed and class-side owners; `grep class_object_tag stdlib/src` is empty | `beamtalk_interface_tests`, `system_navigation_senders_test`, `system_navigation_implementors_test`, a case for `nil` on a removed class |
| R3 | **Public API: `Behaviour registeredName -> Symbol \| Nil`.** A `sealed` `@primitive` over `beamtalk_object_class_read:class_name_or_undefined/1` (pure ETS, no message), `nil` for a removed class or a class object on another node. `SystemNavigation isRemoved:` becomes `aClass registeredName isNil`; `sortKeyOf:` uses it; delete `liveClassName/1` and the `liveClassNameOf:` seam. **Adds public API: CHANGELOG + docs + `generated_builtins` regeneration.** | none; independent of R1, R2 | `SystemNavigation isRemoved:` and `sortedByName:` behave as before, including a crashed class that keeps its row (BT-4552) and a remote-node class object (BT-5192) | the existing `liveClassName` EUnit cases moved to the primitive (`beamtalk_interface_tests`, `beamtalk_dist_class_scope_tests`, `beamtalk_class_sup_tests`), `system_navigation_live_walk_test` |
| R4 | **Retire `classesNamed/1`.** `SystemNavigation classesNamed:` becomes a loop over `Beamtalk classNamed:` dropping `nil`; delete the Erlang export and the `registeredClassesNamed:` seam. Not public API (the public query keeps its signature); one documented behaviour difference for a class mid-`init`, or move the `class_name_for_pid` check into `handle_class_named/1` if the owner prefers (then it does change `classNamed:`) | R1, 2a, 2b, 2c (no internal callers left) | The doc example (`classesNamed: #(#Integer, #NoSuchClass)  // => #(Integer)`) still runs under `just test-stdlib-docs`; the step-0 mid-`init` case passes | `system_navigation_live_walk_test`, step-0 case |

Independent after the stated prerequisite: 2a, 2b, 2c. Step 3 is independent of everything but step 0. R1, R2 and R3 are independent of the xref steps and of each other, and can land first; R4 comes last of the R steps. **Steps that add or change public API: R1, R2, R3** (CHANGELOG entry and docs each); nothing else in the plan does. Steps 1 and 2d are serial (2d needs 2a to 2c).

### Recommended

- Do every step except 6. The R steps are the cheap, reviewable way to make the class-lookup seams disappear; they can start now, in parallel with the xref work. Sequence step 1 first among the code changes; it is the only step with a behaviour risk and it is small.
- Land step 3 early: it is the only scan that is system-wide, it needs no codegen, and it removes the largest runtime cost of any query in the file.
- Keep the wrapper step at the end. It is a lateral move in line count; it pays off in typing and testability, and doing it before the deletions means moving code twice.

### Do not

- **Do not** create `MethodSourceScan` as a seven-method wrapper up front. Three of the seven (`findSendersIn`, `findReferencesToIn`, `ffiSitesIn`) are deleted by steps 2a and 3. Build it once, at four methods.
- **Do not** index announce emission sites. 22 call sites in stdlib, a per-class query, and it needs receiver type resolution in codegen. The scan is bounded by one class's methods.
- **Do not** index field accesses (step 6) without a release-mode requirement. About +240 rows and a new live-patch operation to save 46 lines of Beamtalk for a bounded per-hierarchy query. If extending the index costs more than it saves, this is that case.
- **Do not** keep a runtime "scan if missing" path "just in case". If the invariant test holds, the code is dead; if it does not, the index writer is the bug.
- **Do not** add `ClassLookup` or `ClassRegistry` wrappers. They would hide reflection questions behind new internal names; the public reflection surface (R1 to R3) is the home.
- **Do not** add camelCase aliases to Erlang modules so the wrappers read nicely.

### Open questions for the owner

1. Is snake_case on the `internal` wrapper selectors acceptable (`XrefIndex senders_of:`), or do you want Erlang-side renames?
2. Are the two new public methods acceptable and well named: `Beamtalk metaclassNamed:` (R2) and `Behaviour registeredName` (R3)? The alternative for `registeredName` is `isRemoved`, but `sortKeyOf:` then has a check-then-`name` race.
3. For `classesNamed:` on a class mid-`init` (R4): accept the one behaviour difference, or move the init-skip into `classNamed:` (a public behaviour change)?
4. Is a release-mode answer for `fieldReadersOf:in:` (no compiler port) a requirement? It decides whether step 6 ever happens.

## Appendix: spike and measurement log

All run from a debug build of `origin/main` at `5802aa8`. Nothing here is committed; the scripts lived in the session scratchpad.

**Binding spike** (scratch `--app` package, `src/xref_index.bt`, `src/spike_interface.bt`):

- `sealed typed Object subclass: XrefIndex native: beamtalk_xref` with `class senders_of_bt: … => self delegate` etc. compiles; `XrefIndex defined_selectors_bt` answers `#()`-shaped partition data, `XrefIndex implementors_of: #asString` answers a list of `{Class, Side}` tuples (no `Result` coercion).
- `class no_such_function: x => self delegate` raised `does_not_understand`: `XrefIndex does not understand 'no_such_function:'` / `Erlang error in beamtalk_xref:no_such_function: undef`.
- `SpikeInterface native: beamtalk_interface` (a second class on a module `Beamtalk` already wraps) compiled and ran; `findClass: #Integer` answered `Integer`; `findSendersIn: 42 selector: #foo` raised `TypeError` with the Erlang function's message.
- `internal sealed typed Object subclass: XrefIndex native: beamtalk_xref` compiled with no diagnostic.
- A file whose name does not match the class (`class_tag.bt` declaring `SpikeInterface`) is a compile error; wrappers need `xref_index.bt` and `method_source_scan.bt`.

**Miss experiments** (REPL, piped input; probe `((Erlang beamtalk_xref) defined_selectors_bt) at: #fallback_classes`, the same partition that logs `xref_miss`): stdlib, six example packages, define/redefine/patch/remove sequences, empty class then `>>`; only the ClassBuilder-runtime-fun class appeared. Registering `unindexed_runtime_fun` rows for it removed it from `fallback_classes`.

**Index size and cost:** `ets:info(Table, size | memory)` on the stdlib-only REPL (word size 8); synthetic `register_class/2` of 1 000 methods × (3 sends + 1 reference) timed with `erlang:monotonic_time(microsecond)`: 83.6 ms and 82.8 ms on two runs, with the senders table growing from 2 615 to 5 615 rows and 75 848 to 158 896 words.

**Not measured:** codegen time for an added visitor; BUnit-fixture classes against the invariant; the cross-package `internal` refusal; the other Rust callers of the compiler-port queries.
