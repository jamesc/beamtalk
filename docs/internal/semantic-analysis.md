# Semantic Analysis

How `beamtalk-core`'s semantic analysis is organised today: the entry point,
its phases in the order they run, what it hands to lowering and codegen, and
the invariants that keep those hand-offs honest.

Code: `crates/beamtalk-core/src/semantic_analysis/`. Entry point:
`analyse_full` in `mod.rs` (`analyse` is `analyse_full` with a default
`AnalysisContext`).

For the language rules the analysis enforces see
`docs/beamtalk-language-features.md`; for the type system see
`docs/internal/type-system-design.md`. This page is about structure.

## The entry point and what it returns

```rust
pub fn analyse_full(module: &Module, ctx: AnalysisContext<'_>) -> AnalysedModule
```

`module` is the tree as written. Analysis does not read it directly: it builds
a **prepared tree** on an owned clone (phase −1 below) and runs every later
phase on that. The prepared tree is part of the answer, because every
span-keyed table analysis produces describes it:

```rust
pub struct AnalysedModule {
    pub module: Module,                    // the prepared tree, owned
    pub peeled_parens: PeeledParens,       // what peeling removed from it
    pub stdlib_protocol_uses: StdlibUses,  // (class, protocol) resolved to the stdlib's protocol
    pub result: AnalysisResult,            // side tables (Deref target)
}
```

`AnalysisResult` holds the diagnostics, `class_hierarchy`, `protocol_registry`,
`alias_registry`, `semantic_facts`, `type_map`, `method_return_types`,
`block_info` and `referenced_aliases`. `AnalysedModule` derefs to it, so
`analysed.class_hierarchy` works.

The caller keeps the module as written. Reflected method source, `@expect`
spans and the package-qualifier check read *that*, never the prepared tree;
`peeled_parens` is what lets reflected source put removed parentheses back.

### Package-level input: `PackageContext`

Everything analysis knows about files other than the one it is analysing (the
package's other classes, the dependencies' classes, protocols and their ASTs,
protocol sources, type aliases) lives in one immutable `PackageContext`
(`package_context.rs`), built once per package and borrowed by every file's
`AnalysisContext::with_package`. The classes are `Arc<ClassInfo>`, as in the
hierarchy's own class map, so folding them into a file's hierarchy
(`ClassHierarchy::add_shared_classes`) copies a pointer per class, never a
`ClassInfo`. A file's own classes come from its own tree and win a name clash.
`AnalysisContext::excluding_own_classes` leaves the package's entries named
like a class the file declares out of what analysis sees; `beamtalk build` and
`beamtalk lint` set it, the language service does not.

## Phases

In the order `analyse_full` runs them. Diagnostics are appended in this order,
so reordering a phase reorders output.

| Phase | What | Where |
|---|---|---|
| −1 | **Prepare the tree.** Fold same-file extensions into their class (BT-4721), flatten every `uses:` line into its class's body (ADR 0127 §3), peel redundant send-operand parentheses and canonicalise unary loops (BT-4059, `ast::normalize`). | `prepare_module`, `trait_expansion`, `ast/normalize.rs` |
| 0 | **Class hierarchy**, built from the flattened tree and stamped with trait provenance (`MethodInfo::origin`). Phases −1 and 0 are one function shared by every caller of that sequence: see below. | `flattened_hierarchy.rs`, `class_hierarchy/` |
| 0 (cont.) | Record how complete the cross-file knowledge is (ADR 0100), stamp the package (ADR 0071), inject pre-loaded cross-file classes (ADR 0050). | `install_class_hierarchy`, `inject_cross_file_classes` |
| 0.5 | **Protocol registration** (ADR 0068): seed with pre-loaded protocols, register the module's own. | `protocol_registry.rs` |
| 0.55 | **Trait semantic checks** (ADR 0127 §3 step 5, §3a, §5, §7): requirements, `excluding:`/`overriding:`, self-send bound. Needs the hierarchy *and* the registry. | `trait_expansion::check_after_hierarchy` |
| 0.6 | **Type aliases** (ADR 0108): baked stdlib, pre-loaded, then the module's own. | `alias_registry.rs` |
| 1 | **Name resolution**: scopes, undefined variables, REPL known vars. | `name_resolver.rs`, `scope.rs` |
| 2 | **Type checking** (ADR 0025): per-expression inference into `type_map`, method return types, narrowing, protocol conformance, alias dependencies. Reads the prepared tree as a `NormalisedModule`. | `type_checker/` |
| 3 | **Block contexts**: control flow vs stored vs passed, captures, mutations (ADR 0041), block-capture sendability (ADR 0103). | `analyser.rs`, `block_context.rs`, `block_analyzer.rs` |
| 4–8 | **Validators**, in order: 4 abstract instantiation; 5 class-aware, native/match/late-slot and structural checks; 6 module-level; 7 package qualifiers (reads the module *as written*); 8 visibility (ADR 0071). | `validators/`, `run_validators` |
| end | Stamp the declaring package on provision diagnostics. | `stdlib_protocols::stamp_provision_packages` |

`semantic_facts` (state-effect, block non-local-return and dispatch
classification) is computed once on the prepared tree right after phase −1,
before the hierarchy is installed; it has no hierarchy dependency.

The type checker is a full pass, not a stub. `analyse_full` calls it once per
module; the call counters in `class_hierarchy` and `type_checker`
(`BUILD_CALL_COUNT`, `CHECK_MODULE_CALL_COUNT`) and
`compute_semantic_facts` let `codegen/.../tests/analysis_handoff.rs` prove a
driver that hands analysis to codegen does not repeat any of them.

## Two shared pieces

### `flatten_and_build_hierarchy`

ADR 0127 §3 splits trait expansion around `ClassHierarchy::build`: provisions
are spliced in *before* the hierarchy exists so it sees them, and provenance is
stamped *after*. That sequence lives in one function,
`flattened_hierarchy::flatten_and_build_hierarchy`, parameterised by a
`FlattenSpec` (carried protocols, package, stdlib mode, whether to peel). Its
four callers differ only in the spec:

| Caller | `peel` | `stdlib_mode` |
|---|---|---|
| `analyse_full` (`prepare_module`) | yes | the context's |
| codegen's self-sufficient path (no analysis handed in) | yes (spliced provisions only) | no |
| language service `ProjectIndex` (hover and other hierarchy queries) | no | no |
| stdlib metadata generator (`build_stdlib/metadata.rs`) | no | yes |

`flattened_hierarchy_of` is the same for a caller that keeps its module: it
clones only when a class has a `uses:` line.

### `NormalisedModule`

"Operand parentheses are peeled" is an invariant many consumers need. A
consumer that needs it takes `&NormalisedModule` (in `ast::normalize`) instead
of re-running a `needs_normalising` scan and clone:

- `NormalisedModule::new(&Module)`: one scan, a peeled clone only if needed.
- `NormalisedModule::recording(&Module)`: the same, also returning the
  `PeeledParens`.
- `NormalisedModule::prepared(&Module)`: adopt a tree something upstream
  already normalised (analysis's prepared tree), no scan; debug builds check it.

The type checker's `check_normalised_with_protocols_and_aliases` takes it, so
`analyse_full` no longer scans its own freshly peeled tree.

## From analysis to codegen

```
parse ─► fold ─► analyse_full ─► AnalysedModule
                                   │ lower_analysed_module_for_codegen   (writebacks, in place)
                                   ▼
                       generate_analysed_module*(analysed, options)
```

1. **Lowering** (`lowering.rs`) is only the three writeback passes applied to
   `AnalysedModule::module`: inferred return types, `supervisor_kind`, and the
   indirect Value/Actor `class_kind`. It does not flatten, fold or peel; it
   cannot disagree with analysis about the tree because there is only one.
   `apply_codegen_writebacks` is the same trio for a tree the caller owns
   (codegen's self-sufficient path).
2. **Codegen** takes the lowered `AnalysedModule` through
   `generate_analysed_module`, `…_with_warnings` or `…_surfacing_verifier`
   (`beamtalk-codegen/src/core_erlang/driver.rs`). It consumes the hierarchy,
   semantic facts, type map, protocol registry and return types, and compiles
   the prepared tree with no second fold, flatten or peel. The
   `generate_module*(&Module, …)` entries are the *self-sufficient* path (unit
   tests, ad-hoc codegen, REPL trace mode): `canonical_module` folds and peels a
   clone, flattens with `flattened_hierarchy_of`, and derives the rest itself.

The hand-off is a contract, not enforced by the type system: a driver must
lower before handing off, or the output silently lacks the writebacks
(`analysed_module_without_driver_lowering_omits_writeback` pins this).

### What remains of the stale-hand-off branch

Codegen is also given the package's classes (`CodegenOptions::package`) and `class_superclass_index`.
They are normally the same cross-file classes the driver passed to
`AnalysisContext::with_package`, so folding them in changes nothing.
If they add a class analysis never saw, analysis inferred return types against a
narrower hierarchy than generation uses. `lower_for_generation` then drops the
driver's writebacks, re-infers over the wider hierarchy and writes back again,
in place on the owned tree, with the protocol and alias registries of the
analysis.

It stays because moving those stubs into `AnalysisContext` would change what
analysis infers, and with it diagnostics on every surface. The CLI build does
not trigger it. The compiler port does when the image has a class that analysis
didn't know, such as one made with `ClassBuilder`; so do the `stale_hand_off_*`
tests.

## Adding a phase

- Put it where its inputs exist: anything reading `class_hierarchy` runs after
  phase 0, anything reading `protocol_registry` after 0.5, anything reading
  types after 2.
- Read the prepared tree. Read the module as written only for a check that is
  about what the author wrote (package qualifiers, `@expect`).
- Keep span-keyed output on the prepared tree's spans; they equal the written
  tree's spans for every surviving node.
- A table that later passes need goes on `AnalysisResult`; one that only codegen
  needs, and that is about the tree itself, goes on `AnalysedModule`.
- Add the diagnostic category to `docs/development/surface-parity.md` if a
  surface can see it.
