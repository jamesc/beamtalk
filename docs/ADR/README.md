# Architecture Decision Records (ADRs)

This directory contains Architecture Decision Records (ADRs) for Beamtalk.

ADRs document significant architectural and design decisions, including:
- Language design choices
- Implementation strategies
- Trade-offs and their rationale

## Format

Each ADR follows the structure in [TEMPLATE.md](TEMPLATE.md). Key sections:

- **Status:** Proposed, Accepted, Implemented, Deferred, Deprecated, Superseded, Rejected
- **Context:** Background, problem statement, constraints
- **Decision:** What was decided, with code and REPL examples
- **Prior Art:** How reference languages handle this
- **User Impact:** How this affects each user persona
- **Steelman Analysis:** Best argument for rejected alternatives from each user cohort
- **Alternatives Considered:** What else was evaluated and why it was rejected
- **Consequences:** Positive, negative, and neutral impacts
- **Implementation:** Affected components and rough phases
- **Migration Path:** How to migrate existing code (if applicable)
- **References:** Related issues, ADRs, documentation

## ADR List

| Number | Title | Status | Date |
|--------|-------|--------|------|
| [0001](0001-no-compound-assignment.md) | No Compound Assignment in Beamtalk | Implemented | 2026-02-08 |
| [0002](0002-use-erlang-comparison-operators.md) | Use Erlang Comparison Operators Directly | Implemented | 2026-02-08 |
| [0003](0003-core-erlang-vs-erlang-source.md) | Keep Core Erlang as Primary Code Generation Target | Implemented | 2026-02-08 |
| [0004](0004-persistent-workspace-management.md) | Persistent Workspace Management | Implemented | 2026-02-15 |
| [0005](0005-beam-object-model-pragmatic-hybrid.md) | BEAM Object Model - Pragmatic Hybrid Approach | Implemented | 2026-02-08 |
| [0006](0006-unified-method-dispatch.md) | Unified Method Dispatch with Hierarchy Walking | Implemented | 2026-02-08 |
| [0007](0007-compilable-stdlib-with-primitive-injection.md) | Compilable Standard Library with Primitive Injection | Implemented | 2026-02-07 |
| [0008](0008-doc-comments-and-api-documentation.md) | Doc Comments and API Documentation | Implemented | 2026-02-15 |
| [0009](0009-otp-application-structure.md) | OTP Application Structure — Split Workspace from Runtime | Implemented | 2026-02-07 |
| [0010](0010-global-objects-and-singleton-dispatch.md) | Global Objects and Singleton Dispatch | Implemented (amended by 0142, 2026-10-30) | 2026-02-15 |
| [0011](0011-robustness-testing-layered-fuzzing.md) | Robustness Testing — Layered Fuzzing and Error Quality | Implemented | 2026-02-15 |
| [0012](0012-list-literal-syntax.md) | Collection Literal Syntax and the `#` Data Literal System | Implemented | 2026-02-15 |
| [0013](0013-class-variables-class-methods-instantiation.md) | Class Variables, Class-Side Methods, and Instantiation Protocol | Implemented (amended by 0142, 2026-10-30, and 0170, 2026-12-24) | 2026-02-15 |
| [0014](0014-beamtalk-test-framework.md) | Beamtalk Test Framework — Native Unit Tests and CLI Integration Tests | Implemented | 2026-02-15 |
| [0015](0015-repl-error-objects-and-exception-hierarchy.md) | Signal-Time Exception Objects and Error Class Hierarchy | Implemented | 2026-02-15 |
| [0016](0016-unified-stdlib-module-naming.md) | Unified Stdlib Packaging and Module Naming | Implemented | 2026-02-10 |
| [0017](0017-browser-connectivity-to-running-workspaces.md) | Browser Connectivity to Running Workspaces | Implemented (2026-06-07; Phase 3 LiveView IDE shipped, auth via 0091) | 2026-02-17 |
| [0018](0018-document-tree-codegen.md) | Document Tree Code Generation (Wadler-Lindig Pretty Printer) | Implemented | 2026-02-15 |
| [0019](0019-singleton-class-variables.md) | Singleton Access via Class Variables | Superseded by 0153 | 2026-02-15 |
| [0020](0020-connection-security.md) | Connection Security — mTLS, Proxies, and Network Overlays | Implemented | 2026-02-17 |
| [0021](0021-streams-and-io-design.md) | Stream — Lazy Pipeline for Value-Side Data | Implemented (Revised) | 2026-02-15 |
| [0022](0022-embedded-compiler-via-otp-port.md) | Embedded Compiler via OTP Port (with NIF option) | Implemented | 2026-02-15 |
| [0023](0023-string-interpolation-and-binaries.md) | String Interpolation Syntax and Compilation | Implemented | 2026-02-17 |
| [0024](0024-static-first-live-augmented-ide-tooling.md) | Static-First, Live-Augmented IDE Tooling | Implemented (Phase 1; Phase 3 largely done, LSP rename done in BT-5007; Phase 2 dropped 2026-11-18) | 2026-02-17 |
| [0025](0025-gradual-typing-and-protocols.md) | Gradual Typing and Protocols | Implemented (Phases 1–2); Phase 3 shipped via ADR 0068 (amended 2026-10-29: guarded static dispatch) | 2026-02-15 |
| [0026](0026-package-definition-and-project-manifest.md) | Package Definition and Project Manifest | Implemented | 2026-02-17 |
| [0027](0027-cross-platform-support.md) | Cross-Platform Support | Implemented; no Windows since 0.12.0 (Amendment 1) | 2026-02-17 |
| [0028](0028-beam-interop-strategy.md) | BEAM Interop Strategy | Implemented | 2026-02-17 |
| [0029](0029-streaming-eval-output.md) | Streaming Eval Output | Implemented | 2026-02-18 |
| [0030](0030-cargo-dist-evaluation.md) | cargo-dist Evaluation for Release Packaging | Rejected | 2026-02-18 |
| [0031](0031-flat-namespace-for-v01.md) | Flat Namespace for v0.1 | Superseded by 0070 | 2026-02-18 |
| [0032](0032-early-class-protocol.md) | Early Class Protocol — Behaviour and Class in Beamtalk Stdlib | Implemented | 2026-02-24 |
| [0033](0033-runtime-embedded-documentation.md) | Runtime-Embedded Documentation on Class and CompiledMethod | Implemented | 2026-02-24 |
| [0034](0034-stdlib-self-hosting-in-beamtalk.md) | Stdlib Self-Hosting — Moving Logic from Erlang to Beamtalk | Implemented | 2026-02-24 |
| [0035](0035-field-based-reflection-api.md) | Rename Instance Variable Reflection API from instVar to field | Implemented | 2026-02-24 |
| [0036](0036-full-metaclass-tower.md) | Full Metaclass Tower | Implemented | 2026-02-24 |
| [0037](0037-collection-class-hierarchy.md) | Collection Class Hierarchy — Shallow Abstract Layer with Minimal Primitive Surface | Implemented | 2026-02-24 |
| [0038](0038-subclass-classbuilder-protocol.md) | `subclass:` Grammar Desugaring to ClassBuilder Protocol | Implemented | 2026-02-24 |
| [0039](0039-syntax-pragmatism-vs-smalltalk.md) | Syntax Pragmatism vs Smalltalk | Implemented | 2026-02-24 |
| [0040](0040-workspace-native-repl-commands.md) | Workspace-Native REPL Commands, Facade/Dictionary Split, and Class-Based Reload | Implemented | 2026-02-24 |
| [0041](0041-universal-state-threading-block-protocol.md) | Universal State-Threading Block Protocol | Implemented | 2026-02-24 |
| [0042](0042-immutable-value-objects-actor-mutable-state.md) | Immutable Value Objects and Actor-Only Mutable State | Implemented | 2026-02-26 |
| [0043](0043-sync-by-default-actor-messaging.md) | Sync-by-Default Actor Messaging | Implemented | 2026-02-26 |
| [0044](0044-comments-as-first-class-ast-nodes.md) | Comments as First-Class AST Nodes | Implemented | 2026-02-28 |
| [0045](0045-repl-expression-completion-type-inference.md) | REPL Expression-Level Completion via Gradual Type Inference | Implemented | 2026-03-01 |
| [0046](0046-vscode-live-workspace-sidebar.md) | VSCode Live Workspace Sidebar | Implemented | 2026-03-02 |
| [0047](0047-return-type-arrow-token-disambiguation.md) | Return Type Arrow Token Disambiguation | Implemented | 2026-03-02 |
| [0048](0048-class-side-method-syntax.md) | Class-Side Method Syntax Redesign | Rejected (2026-11-18) | 2026-03-02 |
| [0049](0049-remove-method-level-sealed.md) | Remove Method-Level `sealed` — Infer Protection from `@primitive`/`@intrinsic` | Rejected (2026-11-18) | 2026-03-02 |
| [0050](0050-incremental-compiler-class-hierarchy.md) | Incremental Compiler ClassHierarchy via BEAM Metadata Streaming | Implemented | 2026-03-04 |
| [0051](0051-subprocess-execution.md) | Subprocess Execution — System Commands and Interactive Subprocess Actor | Accepted \| Implemented | 2026-03-05 |
| [0052](0052-recursive-descent-pratt-parsing.md) | Recursive Descent Parser with Pratt Parsing for Binary Operators | Accepted \| Implemented | 2026-03-05 |
| [0053](0053-double-colon-type-annotation-syntax.md) | Double-Colon Type Annotation Syntax | Implemented | 2026-03-05 |
| [0054](0054-communication-protocols.md) | Communication Protocols | Implemented | 2026-03-05 |
| [0055](0055-erlang-backed-class-authoring-protocol.md) | Erlang-Backed Class Authoring Protocol | Implemented | 2026-03-06 |
| [0056](0056-native-erlang-backed-actors.md) | `@native` — Erlang-Backed Actors | Implemented (2026-04-01) | 2026-03-07 |
| [0057](0057-authoritative-superclass-source.md) | Authoritative Superclass Source for Abstract Stdlib Classes | Implemented | 2026-03-07 |
| [0058](0058-platform-security-model.md) | Platform Security Model | Accepted (policy) | 2026-03-07 |
| [0059](0059-supervision-tree-syntax.md) | Supervision Tree Syntax | Implemented (extended and amended by 0135) | 2026-03-07 |
| [0060](0060-result-type-hybrid-error-handling.md) | Result Type — Hybrid Error Handling for Expected Failures | Implemented | 2026-03-08 |
| [0061](0061-program-entry-points-and-run-lifecycle.md) | Program Entry Points and Run Lifecycle | Implemented | 2026-03-10 |
| [0062](0062-bundled-example-corpus-mcp-search-tool.md) | Bundled Example Corpus and Search Tool for MCP Server | Implemented | 2026-03-15 |
| [0063](0063-remove-file-path-sandbox.md) | Remove File Path Sandbox | Implemented | 2026-03-16 |
| [0064](0064-runtime-logging-control-and-observability-api.md) | Runtime Logging Control and Observability API | Implemented | 2026-03-17 |
| [0065](0065-complete-otp-primitives-actor-lifecycle.md) | Complete OTP Primitives for Actor Lifecycle and Supervision | Implemented (error contract amended by 0134) | 2026-03-17 |
| [0066](0066-open-class-extension-methods.md) | Open Class Extension Methods (`>>` Syntax) | Implemented (superseded in part by 0152, 2026-11-24) | 2026-03-18 |
| [0067](0067-separate-state-field-keywords-by-class-kind.md) | Separate state:/field: Keywords by Class Kind | Implemented | 2026-03-18 |
| [0068](0068-parametric-types-and-protocols.md) | Parametric Types and Protocols | Accepted \| Implemented | 2026-03-20 |
| [0069](0069-actor-observability-and-tracing.md) | Actor Observability and Tracing | Implemented (amended 2026-10-21: `Telemetry` application events, BT-4025) | 2026-03-21 |
| [0070](0070-package-namespaces-and-dependencies.md) | Package Namespaces and Dependencies | Implemented (amended by 0171, 2026-12-26; to be amended by 0174) | 2026-03-24 |
| [0071](0071-class-visibility-internal-modifier.md) | Class Visibility — `internal` Modifier for Package-Scoped Access Control | Implemented | 2026-03-28 |
| [0072](0072-user-erlang-sources-in-packages.md) | User Erlang Sources in Beamtalk Packages | Implemented | 2026-03-29 |
| [0073](0073-package-distribution-and-discovery.md) | Package Distribution and Discovery | Implemented (Phases 1–2, 2026-07-27; Phase 2 simplified; Phase 3 not started) | 2026-03-31 |
| [0074](0074-deferred-metaprogramming.md) | Deferred Metaprogramming | Accepted (deferral) | 2026-04-01 |
| [0075](0075-erlang-ffi-type-definitions.md) | Erlang FFI Type Definitions | Implemented (all phases, 2026-09-03) | 2026-04-02 |
| [0076](0076-ok-error-tuple-to-result-at-ffi-boundary.md) | Convert Erlang ok/error Tuples to Result at FFI Boundary | Implemented | 2026-04-03 |
| [0077](0077-type-coverage-visibility.md) | Type Coverage Visibility | Implemented | 2026-04-05 |
| [0078](0078-actor-initialize-inheritance.md) | Actor Initialize Inheritance | Implemented | 2026-04-12 |
| [0079](0079-named-actor-registration.md) | Named Actor Registration | Implemented | 2026-04-15 |
| [0080](0080-supervisor-lifecycle-result.md) | Migrate Supervisor Lifecycle to Result | Implemented | 2026-04-16 |
| [0081](0081-first-class-session-object.md) | First-Class Session Object — Walkable Binding Layers | Implemented (amended by BT-5733, 2026-12-02) | 2026-05-09 |
| [0082](0082-method-level-edit-save-and-changelog.md) | Method-Level Edit and Save in the Live Workspace | Implemented | 2026-05-17 |
| [0083](0083-metaclass-aware-type-inference.md) | Metaclass-Aware Type Inference | Implemented | 2026-05-23 |
| [0084](0084-class-side-runtime-method-fun-dispatch.md) | Class-Side Runtime Method Installation and Fun Dispatch | Implemented (amended by 0142, 2026-10-30) | 2026-05-24 |
| [0085](0085-editor-live-image-representation.md) | Editor Live-Image Representation | Superseded by [0096](0096-system-browser-data-source.md) (2026-11-14) | 2026-05-24 |
| [0086](0086-string-subclass-of-binary.md) | Make String a Subclass of Binary | Implemented | 2026-03-21 |
| [0087](0087-maintained-xref-index-for-system-navigation.md) | Maintained Selector→Sites Cross-Reference Index for SystemNavigation | Implemented | 2026-05-26 |
| [0088](0088-direct-cerl-emission.md) | Direct Core Erlang AST Emission via ETF | Phases 1–4 Rejected; Wire Deferred | 2026-05-26 |
| [0089](0089-typed-document-leaves.md) | Typed Document Leaves for Core Erlang Codegen | Implemented | 2026-05-28 |
| [0090](0090-array-canonical-representation.md) | Canonical Array Representation for O(log n) `at:put:` | Implemented | 2026-06-02 |
| [0091](0091-remote-workspace-access-phoenix-authenticated-front.md) | Connection Security for Remote Workspace Access — Phoenix as Authenticated Front | Implemented | 2026-06-06 |
| [0092](0092-supervision-tree-introspection.md) | Supervision Tree Introspection API (Runtime Query Surface) | Implemented | 2026-06-07 |
| [0093](0093-announcements-event-substrate.md) | Announcements — Typed Event Substrate (Runtime Bus + stdlib Veneer) | Implemented | 2026-06-07 |
| [0094](0094-object-string-representation-protocols.md) | Object String Representation Protocols (printString / displayString / inspect) | Implemented | 2026-06-07 |
| [0095](0095-rich-navigable-inspector.md) | Rich Navigable Inspector — Drillable, Live-Refreshing Object Views | Implemented | 2026-06-11 |
| [0096](0096-system-browser-data-source.md) | System Browser Data Source — Class/Method Browse API for the LiveView IDE | Implemented (live-mode; cold-mode Phase 2 dropped 2026-11-18) | 2026-06-10 |
| [0097](0097-desktop-attach-client-node-per-workspace.md) | Desktop Attach Client — One Front Node per Workspace | Implemented (2026-09-24; release wiring is BT-5006; Linux/Windows hands-on verification pending) | 2026-06-13 |
| [0098](0098-build-artifact-provenance.md) | Build Artifact Provenance and Version-Based Staleness Invalidation | Implemented | 2026-06-23 |
| [0099](0099-cli-application-story.md) | CLI Application Story — Console, Arguments, Exit, and Packaging | Implemented | 2026-06-26 |
| [0100](0100-open-world-diagnostic-policy.md) | Open-World Diagnostic Policy for Unresolved Selectors and Classes | Implemented (2026-11-10) | 2026-06-27 |
| [0101](0101-unified-erlang-interop-native-objects.md) | Unified Erlang Interop — `native:` for Stateless Objects, Wrap-by-Default FFI, Clean `@primitive`/`@intrinsic`/`native:` Split | Implemented | 2026-06-28 |
| [0102](0102-set-theoretic-type-operators.md) | Set-Theoretic Type Operators (Intersection and Negation) for Narrowing and Atom Exhaustiveness | Implemented (Phases 1, 2, 4, 5 and 1b) | 2026-07-06 |
| [0103](0103-sendability-typing-from-class-kinds.md) | Sendability Typing from Class Kinds | Implemented (Phases 0–3) | 2026-07-05 |
| [0104](0104-typed-actor-protocols.md) | Typed Actor Protocols — the Class Interface Is the Protocol | Implemented | 2026-07-07 |
| [0105](0105-live-image-recheck-on-reload.md) | Live Image Re-Checking on Hot Reload | Implemented | 2026-07-11 |
| [0106](0106-opt-in-match-exhaustiveness-assertion.md) | Opt-In Asserted `match:` Exhaustiveness (`matchExhaustive:`) | Implemented | 2026-07-07 |
| [0107](0107-nil-and-type-patterns-in-match.md) | Nil and Type Patterns in `match:` | Implemented | 2026-07-12 |
| [0108](0108-named-union-type-aliases.md) | Named Union Type Aliases (`type` Declarations) | Implemented | 2026-07-15 |
| [0109](0109-block-scoped-class-methods-run-blocks-in-the-caller.md) | Block-Scoped Class Methods Run Their Block in the Caller's Process | Implemented (amended by 0142, 2026-10-30) | 2026-07-28 |
| [0110](0110-class-var-shadow-write-through-for-nlr-relay.md) | Class-Variable Shadow Write-Through for Foreign NLR Relay | Superseded by 0130 | 2026-10-06 |
| [0111](0111-lowered-ir-verifier-for-state-threading.md) | Mid-Level Lowered IR + Verifier for State Threading, Control Flow, and Non-Local Return | Implemented | 2026-08-11 |
| [0112](0112-method-level-removal-language-primitive.md) | Method-Level Removal Language Primitive (`Behaviour removeSelector:`) | Implemented | 2026-08-15 |
| [0113](0113-destructive-workspace-operations.md) | Destructive Workspace Operations — File Deletion in Flush | Implemented | 2026-08-18 |
| [0114](0114-class-and-method-rename.md) | Class and Method Rename in the Live Workspace | Implemented (2026-08-26) | 2026-08-25 |
| [0115](0115-xref-receiver-type-key.md) | Receiver-Type Key for `senders_of/1` Lookup | Implemented | 2026-08-20 |
| [0116](0116-number-on-the-left-arithmetic-coercion.md) | Double-Dispatch Coercion for Number-on-the-Left Arithmetic | Implemented (2026-08-25) | 2026-08-25 |
| [0117](0117-beamtalk-core-crate-split.md) | Splitting `beamtalk-core` into Sub-Crates | Implemented | 2026-08-30 |
| [0118](0118-expression-level-state-threading-preludes.md) | Expression-Level State Threading via ThreadedIr Preludes | Implemented (2026-09-05) | 2026-09-03 |
| [0119](0119-class-module-name-resolution-registry.md) | Class-Name↔Module-Name Resolution Registry | Implemented (2026-09-06) | 2026-09-05 |
| [0120](0120-value-type-self-threading-scope.md) | Value-Type `Self` Threading — Patch the Remaining Gaps, or Generalize `ThreadedIr`'s Storage Families? | Implemented | 2026-09-09 |
| [0121](0121-lone-ok-error-atom-specs-as-result.md) | Lone `ok`/`error` Atom Return Specs Map to `Result` in FFI Type Inference | Implemented (2026-09-15) | 2026-09-14 |
| [0122](0122-threaded-ir-storage-family-generalization-scope.md) | Unify `ThreadedIr` Storage-Family Threading | Implemented | 2026-09-16 |
| [0123](0123-versioned-state-migration.md) | Versioned State Migration as a Language Surface (`shapeVersion:` + `migrateFromVN:`) | Implemented | 2026-09-19 |
| [0124](0124-slots-late-assignment-definite-assignment.md) | Slots — Late Assignment and Definite Assignment | Implemented (2026-09-22) | 2026-09-18 |
| [0125](0125-otp-releases-and-upgrade-compatibility.md) | OTP Releases and Upgrade Compatibility | Implemented | 2026-09-24 |
| [0126](0126-distribution-location-transparent-actors.md) | Distribution and Location-Transparent Actors | Implemented (2026-09-24) | 2026-09-22 |
| [0127](0127-traits-for-behavioural-reuse.md) | Traits — Protocols with Provided Methods, Flattened into Users | Implemented (v1, 2026-09-28; post-v1 items in BT-3595 backlog) | 2026-09-23 |
| [0128](0128-opaque-callable-fold-threading-for-collection-homs.md) | Thread Captured-Local Block Accumulators Through Opaque Callable Forwarding to Stdlib Collection HOMs | Superseded by 0133 | 2026-09-23 |
| [0129](0129-class-side-system-facades.md) | Replace Injected `Beamtalk`/`Workspace`/`Transcript` Bindings with Class-Side Facades | Implemented (2026-09-30; amended by 0142, 2026-10-30) | 2026-09-25 |
| [0130](0130-class-variables-live-in-the-class-process.md) | Class Variables Live in the Class Process During an Invocation | Superseded by 0153 | 2026-10-06 |
| [0131](0131-outer-local-rebinds-as-threaded-value-preludes.md) | Outer-Local Rebinds as `ThreadedValue` Preludes in Every Context | Implemented | 2026-11-01 |
| [0132](0132-callee-side-threaded-entry-points-for-higher-order-methods.md) | Callee-Side Threaded Entry Points for Higher-Order Methods | Superseded by 0133 | 2026-10-17 |
| [0133](0133-scope-of-captured-variable-mutation-in-blocks.md) | Scope of Captured-Variable Mutation in Blocks | Implemented (2026-11-03) | 2026-10-18 |
| [0134](0134-errors-in-no-reply-handlers-crash-the-actor.md) | Errors in No-Reply Handlers Crash the Actor | Implemented (amended by 0172) | 2026-10-19 |
| [0135](0135-supervisor-instances-and-start-arguments.md) | Supervisor Instances and Start Arguments | Implemented (2026-10-21) | 2026-10-20 |
| [0136](0136-tuple-literal-expressions.md) | Tuple Literal Expressions | Implemented | 2026-10-20 |
| [0137](0137-actor-closures-see-live-state.md) | Actor Closures See the Actor's Live State | Implemented (2026-10-26; amended by 0142, 2026-10-30) | 2026-10-20 |
| [0138](0138-string-literal-escape-sequences.md) | String Literal Escape Sequences | Implemented (2026-10-26) | 2026-10-25 |
| [0139](0139-beam-abstraction-boundaries.md) | BEAM Abstraction Boundaries — What Leaks and What Doesn't | Implemented (2026-11-14; epic BT-4814; amended 2026-10-26 and 2026-11-14: rule narrowed to compiler-made names) | 2026-10-26 |
| [0140](0140-text-default-binaries.md) | Text-Default Binaries — a String Is the Raw Binary, Binary Is Explicit | Rejected | 2026-10-28 |
| [0141](0141-bitstring-sealed-class-for-unaligned-bitstrings.md) | Bitstring — a Sealed Class for Unaligned Bitstrings | Implemented | 2026-10-28 |
| [0142](0142-class-process-owns-only-class-state.md) | The Class Process Only Owns Class State — Stateless Class Methods Run in the Caller | Implemented (2026-10-30) | 2026-10-29 |
| [0143](0143-binary-construction-syntax.md) | Binary Construction Syntax — Reuse `<<...>>` in Expression Position | Implemented (2026-11-03) | 2026-11-01 |
| [0144](0144-class-side-protocol-types.md) | Class-Side Protocol Types — `P class` Means "a Class Conforming to `P`" | Implemented | 2026-11-04 |
| [0145](0145-cascade-pipeline-semantics.md) | Cascade Semantics for Immutable Values — Keep `;` Fan-Out, Add a `\|>` Pipeline | Implemented (2026-11-10) | 2026-11-06 |
| [0146](0146-non-local-return-through-ensure.md) | A `^` Commits the Actor's Cell, Not a Copy | Implemented (2026-11-11) | 2026-11-06 |
| [0147](0147-map-shape-types.md) | Map-Shape Types for Keyed Dictionaries | Implemented | 2026-11-11 |
| [0148](0148-checked-narrowing-casts.md) | Checked Narrowing Casts and the Trusted-Type Comparison Hole | Deferred (2026-11-14) | 2026-11-14 |
| [0149](0149-eep48-doc-chunks-for-beamtalk-modules.md) | EEP-48 Doc Chunks for Beamtalk Modules | Deferred (2026-11-14) | 2026-11-14 |
| [0150](0150-actor-registry-off-the-start-path.md) | Actor Registration Off the Start Path | Implemented (2026-11-16) | 2026-11-15 |
| [0151](0151-elixir-interop-and-mix-backed-packages.md) | Elixir Interop and Mix-Backed Packages | Proposed (2026-11-16) | 2026-11-16 |
| [0152](0152-remove-cross-file-extension-methods.md) | Remove Cross-File Extension Methods (Supersedes ADR 0066 in Part) | Accepted (to be amended by 0174) | 2026-11-24 |
| [0153](0153-remove-class-variables.md) | Remove Class Variables (`classState:`) | Implemented (2026-11-26) | 2026-11-24 |
| [0154](0154-uat-external-acceptance-gate-for-full-environments.md) | beamtalk-uat as the External Acceptance Gate for Full Environments | Accepted (2026-11-26) | 2026-11-26 |
| [0155](0155-optional-keys-in-map-patterns.md) | Optional Keys in Map Patterns | Accepted | 2026-11-27 |
| [0156](0156-single-home-for-actor-state-in-compiled-methods.md) | A Single Home for Actor State in Compiled Methods | Implemented (2026-12-11) | 2026-12-09 |
| [0157](0157-one-owner-for-live-image-edits-and-request-jobs.md) | One Owner for Live-Image Edits and Per-Request Jobs in the Workspace | Implemented (2026-12-10) | 2026-12-09 |
| [0158](0158-class-row-as-single-store-for-class-facts.md) | The ETS Class Row as the Single Store for Class Facts, and the Future of the Per-Class Process | Accepted (partially) | 2026-12-09 |
| [0159](0159-how-tests-are-built-split-and-run.md) | How Tests Are Built, Split and Run in CI and Locally ([evidence](0159-test-build-split-run-evidence.md)) | Accepted | 2026-12-12 |
| [0160](0160-generated-argument-type-checks-at-stdlib-method-entry.md) | Generated Argument Type Checks at Stdlib Method Entry | Accepted (2026-12-14) | 2026-12-14 |
| [0161](0161-type-compatibility-on-structured-types.md) | Decide Type Compatibility on a Structured Type, Not on Type-Name Strings | Implemented (2026-12-16) | 2026-12-15 |
| [0162](0162-model-based-and-fault-injection-tests-for-the-concurrent-cores.md) | Model-Based and Fault-Injection Tests for the Runtime's Concurrent Cores ([evidence](0162-model-tests-evidence.md)) | Implemented (2026-12-26) | 2026-12-18 |
| [0163](0163-property-based-testing-in-bunit.md) | Property-Based Testing in BUnit ([evidence](0163-property-tests-evidence.md)) | Accepted (2026-12-19) | 2026-12-19 |
| [0164](0164-recursive-and-parametric-type-aliases.md) | Recursive and Parametric Type Aliases | Accepted (2026-12-20) | 2026-12-20 |
| [0165](0165-ssh-transport-for-remote-workspaces.md) | SSH Transport for Remote Workspaces ([evidence](0165-ssh-wire-check-evidence.md)) | Implemented (2026-12-26) | 2026-12-20 |
| [0166](0166-type-guided-guarded-sends.md) | Type-Guided Guarded Sends: Widen Coverage, Keep the Shape, Collapse the Class-Side Guard ([evidence](0166-guarded-sends-evidence.md)) | Accepted (2026-12-21) | 2026-12-21 |
| [0167](0167-remove-the-per-class-process.md) | Remove the Per-Class Process (reopens ADR 0158 D3-D5) | Implemented (2026-12-27; amended by 0170, 2026-12-24) | 2026-12-21 |
| [0168](0168-pending-calls.md) | Pending Calls: a Send Whose Answer Arrives as a Message | Implemented (2026-12-22; amended by 0172, 2026-12-28) | 2026-12-22 |
| [0169](0169-agent-centred-ide.md) | An Agent-Centred LiveView IDE That Hosts the User's Own Agent ([evidence](0169-agent-trial-evidence.md)) | Accepted (2026-12-23, revised 2026-12-27 and 2026-12-28, parts provisional) | 2026-12-22 |
| [0170](0170-constructors-by-ordinary-look-up.md) | Constructors Found by the Ordinary Look-up, and One Spawn Function | Accepted (2026-12-24); part (a) implemented (BT-7079) | 2026-12-23 |
| [0171](0171-registry-pin-is-a-lower-bound.md) | A Registry Pin Means "At Least This Version" Within a Compatible Series | Implemented (2026-12-26) | 2026-12-26 |
| [0172](0172-messages-between-actors-arrive-at-methods.md) | Every Message Between Actors Arrives at a Method | Implemented (2026-12-28) | 2026-12-27 |
| [0173](0173-map-pattern-inside-a-map-pattern.md) | A Map Pattern Inside a Map Pattern | Accepted (2026-12-28) | 2026-12-28 |
| [0174](0174-class-known-by-package-and-name.md) | A Class Is Known by Its Package and Its Name ([evidence](0174-class-known-by-package-and-name-evidence.md)) | Accepted (2026-12-29); amends 0070 and 0152 when built | 2026-12-29 |

> ADR 0086 was originally numbered 0069 (a collision with *Actor Observability and Tracing*) and was renumbered on 2026-05-25.

## Creating New ADRs

Write one when a decision affects the design of the language, the core architecture, interoperability or behaviour that users see.

1. **Number sequentially:** Use the next available number (0003, 0004, etc.)
2. **Use descriptive titles:** Make it clear what decision is being made
3. **Document thoroughly:** Include context, rationale, and consequences
4. **Link to issues:** Reference Linear issues (e.g., BT-XXX) where relevant
5. **Update this index:** Add your ADR to the table above

## References

- [ADR template and best practices](https://github.com/joelparkerhenderson/architecture-decision-record)
- [Why write ADRs](https://cognitect.com/blog/2011/11/15/documenting-architecture-decisions)
