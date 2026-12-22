# Beamtalk Domain-Driven Design Model

**Status:** Draft - Comprehensive domain model for compiler and runtime

**Naming note:** Names listed under "Domain Services" and "Repositories" are conceptual roles. Where an entry gives a module (`beamtalk_...`) or a crate path it names real code; entries without one (for example `IntrinsicRegistry`, `StdlibCompiler`, `ClassKindResolver`, `ScopeGraph`, `ModuleFactory`, `ErrorFormatter`, `DispatchCodegen`, `StateCodegen`) describe a responsibility that no type of that name implements, and were not checked against the code one by one.

This document presents a domain-driven design (DDD) analysis of the Beamtalk compiler and runtime system, identifying core domains, bounded contexts, domain entities, value objects, aggregates, and ubiquitous language.

---

## Table of Contents

- [Overview](#overview)
- [Strategic Design](#strategic-design)
  - [Core Domains](#core-domains)
  - [Bounded Contexts](#bounded-contexts)
  - [Context Map](#context-map)
- [Ubiquitous Language](#ubiquitous-language)
- [Compiler Domain Model](#compiler-domain-model)
  - [Source Analysis Context](#source-analysis-context)
  - [Semantic Analysis Context](#semantic-analysis-context)
  - [Code Generation Context](#code-generation-context)
  - [Language Service Context](#language-service-context)
- [Runtime Domain Model](#runtime-domain-model)
  - [Actor System Context](#actor-system-context)
  - [Concurrency Context](#concurrency-context)
  - [Object System Context](#object-system-context)
  - [Hot Reload Context](#hot-reload-context)
  - [Workspace Context](#workspace-context)
  - [REPL Session Context](#repl-session-context)
  - [Beamtalk Facade Context](#beamtalk-facade-context)
- [Cross-Cutting Concerns](#cross-cutting-concerns)
- [Domain Events](#domain-events)
- [Architecture Decision Records](#architecture-decision-records)

---

## Overview

Beamtalk is a live, interactive Smalltalk-like language for the BEAM VM that brings Smalltalk's legendary live programming experience to Erlang's battle-tested runtime. While inspired by Smalltalk's syntax and philosophy, Beamtalk makes pragmatic choices for BEAM compatibility (see [Syntax Rationale](beamtalk-syntax-rationale.md)). The system comprises two major subsystems:

1. **Compiler** (Rust) - Compiles `.bt` source to BEAM bytecode via Core Erlang
2. **Runtime** (Erlang) - Provides actor execution, futures, class registry, and REPL

The DDD model helps us understand the distinct problem spaces, maintain clear boundaries, and establish a common vocabulary across the team.

---

## Strategic Design

### Core Domains

#### 1. Live Programming Domain (Core - Differentiator)

**What it does:** Enables continuous modification of running code without restarts

**Why it matters:** This is Beamtalk's unique value proposition - Smalltalk-style liveness on BEAM

**Subdomains:**
- Hot code reload with state migration
- Interactive REPL with persistent bindings
- Live actor inspection and modification
- Workspace-driven development

**Strategic importance:** This is what makes Beamtalk different from Gleam, Elixir, or LFE.

#### 2. Actor-Based Execution Domain (Core - Essential)

**What it does:** Maps Smalltalk objects to BEAM processes with sync-by-default message passing (`!` for fire-and-forget)

**Why it matters:** Bridges Smalltalk's object model with BEAM's process model

**Subdomains:**
- Actor lifecycle management
- Sync-by-default message dispatch (ADR 0043), `!` casts
- Future library (FFI-only, `beamtalk_future`)
- Fault isolation and supervision

#### 3. Language Compilation Domain (Supporting - Complex but not differentiating)

**What it does:** Transforms Beamtalk source code into executable BEAM bytecode

**Why it matters:** Required for the system to work, but not what makes Beamtalk special

**Subdomains:**
- Lexical analysis and parsing
- Semantic analysis and type checking
- Core Erlang code generation
- BEAM bytecode compilation (`compile:forms` in a BEAM node; `erlc` only for native `.erl` sources)

#### 4. Developer Tooling Domain (Supporting - Enables adoption)

**What it does:** Provides IDE integration, completions, diagnostics, hover info

**Why it matters:** Modern developers expect excellent tooling

**Subdomains:**
- Language Server Protocol (LSP)
- Incremental compilation
- Error recovery and diagnostics
- Source code queries

### Bounded Contexts

A bounded context is an explicit boundary within which a domain model is defined and applicable. Each context has its own ubiquitous language, and terms may mean different things across contexts.

```
┌─────────────────────────────────────────────────────────────────────┐
│                         DEVELOPER MACHINE                           │
│                                                                     │
│  ┌───────────────────────────────────────────────────────────────┐  │
│  │              LANGUAGE SERVICE CONTEXT (Rust)                   │  │
│  │  - Queries: Completions, Hover, Diagnostics                   │  │
│  │  - Incremental: per-file FileData map, ProjectIndex           │  │
│  │  - IDE Integration: LSP Protocol                              │  │
│  └───────────────────────────────────────────────────────────────┘  │
│                              ▲                                      │
│                              │ uses                                 │
│  ┌───────────────────────────┴───────────────────────────────────┐  │
│  │              COMPILER CONTEXT (Rust)                           │  │
│  │  ┌────────────────┐  ┌────────────────┐  ┌─────────────────┐ │   │
│  │  │ SOURCE         │→ │ SEMANTIC       │→ │ CODE            │ │   │
│  │  │ ANALYSIS       │  │ ANALYSIS       │  │ GENERATION      │ │   │
│  │  │ (Lexer/Parser) │  │ (Type/Name)    │  │ (Core Erlang)   │ │   │
│  │  └────────────────┘  └────────────────┘  └─────────────────┘ │   │
│  └───────────────────────────────────────────────────────────────┘  │
│                              │ produces                             │
│                              ▼                                      │
│                      [ .beam bytecode ]                             │
└──────────────────────────────┼──────────────────────────────────────┘
                                │ hot loads into
                                ▼
┌─────────────────────────────────────────────────────────────────────┐
│                         BEAM RUNTIME                                │
│                                                                     │
│  ┌───────────────────────────────────────────────────────────────┐  │
│  │              OBJECT SYSTEM CONTEXT (Erlang)                    │ │
│  │  - Class Registry: Global class metadata                      │  │
│  │  - Instance Tracking: process-marker scan (no registry)       │  │
│  │  - Method Dispatch: Super dispatch, DNU handling              │  │
│  └───────────────────────────────────────────────────────────────┘  │
│                              ▲                                      │
│                              │ uses                                 │
│  ┌───────────────────────────┴───────────────────────────────────┐  │
│  │              ACTOR SYSTEM CONTEXT (Erlang)                     │ │
│  │  - Actor Lifecycle: spawn, init, terminate                     │ │
│  │  - Message Dispatch: sync calls, `!` casts                    │  │
│  │  - State Management: Field maps with migration                │  │
│  └───────────────────────────────────────────────────────────────┘  │
│                              ▲                                      │
│                              │ uses                                 │
│  ┌───────────────────────────┴───────────────────────────────────┐  │
│  │              CONCURRENCY CONTEXT (Erlang)                      │ │
│  │  - Future/Promise: FFI-only future library                     │ │
│  │  - Process Monitors: Lifecycle tracking                        │ │
│  │  - Supervision: Restart strategies                             │ │
│  └───────────────────────────────────────────────────────────────┘  │
│                                                                     │
│  ┌───────────────────────────────────────────────────────────────┐  │
│  │              HOT RELOAD CONTEXT (Erlang)                       │ │
│  │  - Code Loading: BEAM code upgrade                            │  │
│  │  - State Migration: code_change/3 callbacks                   │  │
│  │  - Version Coexistence: Old/new code                          │  │
│  └───────────────────────────────────────────────────────────────┘  │
│                                                                     │
│  ┌───────────────────────────────────────────────────────────────┐  │
│  │              WORKSPACE CONTEXT (Erlang)                        │ │
│  │  - Lifecycle: detached BEAM node, idle cleanup                │  │
│  │  - Supervision: SessionSupervisor                              │  │
│  │  - Metadata: workspace_id, project_path, last_activity        │  │
│  └───────────────────────────────────────────────────────────────┘  │
│                              ▲                                      │
│                              │ hosts                                │
│  ┌───────────────────────────┴───────────────────────────────────┐  │
│  │              REPL SESSION CONTEXT (Erlang)                     │ │
│  │  - Expression Evaluation: On-demand compilation               │  │
│  │  - Binding Management: Per-session variable state             │  │
│  │  - Protocol: WebSocket JSON (nREPL-inspired)                  │  │
│  └───────────────────────────────────────────────────────────────┘  │
│                                                                     │
│  ┌───────────────────────────────────────────────────────────────┐  │
│  │              FACADE CONTEXT (Erlang)                           │ │
│  │  - Beamtalk: classes, help, version                           │  │
│  │  - Workspace: sessions, bindings, load, flush                 │  │
│  │  - Node: actors                                               │  │
│  └───────────────────────────────────────────────────────────────┘  │
└─────────────────────────────────────────────────────────────────────┘
```

### Context Map

The context map shows how bounded contexts relate and communicate:

| Upstream Context | Downstream Context | Relationship | Integration |
|-----------------|-------------------|--------------|-------------|
| SOURCE ANALYSIS | SEMANTIC ANALYSIS | Customer-Supplier | AST + Spans |
| SEMANTIC ANALYSIS | CODE GENERATION | Customer-Supplier | Typed AST |
| CODE GENERATION | ACTOR SYSTEM | Published Language | Core Erlang → BEAM |
| COMPILER | LANGUAGE SERVICE | Shared Kernel | AST, Spans, Errors |
| OBJECT SYSTEM | ACTOR SYSTEM | Conformist | Calls class registry APIs |
| CONCURRENCY | ACTOR SYSTEM | Partnership | Bidirectional dependencies |
| HOT RELOAD | ACTOR SYSTEM | Customer-Supplier | Triggers state migration |
| ACTOR SYSTEM | REPL SESSION | Anti-Corruption Layer | REPL wraps raw gen_server |
| WORKSPACE | REPL SESSION | Customer-Supplier | Workspace provides actor sup, module registry |
| WORKSPACE | HOT RELOAD | Customer-Supplier | Workspace triggers code upgrades via loader |
| WORKSPACE | OBJECT SYSTEM | Customer-Supplier | Workspace reads class registry, dispatches methods, reflects on fields |
| BEAMTALK GLOBAL | WORKSPACE | Façade | Single entry point exposing workspace state to user code |

**Key relationships:**

- **Customer-Supplier:** Clear upstream/downstream with explicit contracts
- **Partnership:** Mutual dependency requires close collaboration
- **Shared Kernel:** Carefully managed shared code (minimize this)
- **Published Language:** Well-defined intermediate format (Core Erlang)
- **Conformist:** Downstream accepts upstream's model wholesale
- **Anti-Corruption Layer:** Downstream protects itself with translation layer
- **Façade:** Upstream provides a simplified, unified interface over multiple downstream contexts

---

## Ubiquitous Language

A shared vocabulary used consistently across team, code, and documentation. Terms have precise meanings within their bounded context.

### Compiler Domain Terms

| Term | Definition | Context |
|------|------------|---------|
| **Span** | Source code location (byte offset range) | SOURCE ANALYSIS |
| **Token** | Lexical unit with type and span | SOURCE ANALYSIS |
| **AST Node** | Abstract syntax tree element with span | SOURCE ANALYSIS |
| **Expression** | AST node that evaluates to a value | SOURCE ANALYSIS |
| **Identifier** | Named reference (variable, class, method) | SOURCE ANALYSIS |
| **Selector** | Message name (unary, binary, keyword) | SOURCE ANALYSIS |
| **Binding** | Variable name to value association | SEMANTIC ANALYSIS |
| **Scope** | Naming context (local, instance, class) | SEMANTIC ANALYSIS |
| **Type Annotation** | Optional type constraint on identifier | SEMANTIC ANALYSIS |
| **Core Erlang** | Intermediate representation (IR) | CODE GENERATION |
| **Module** | Compilation unit (file containing classes/expressions) | All COMPILER |
| **Diagnostic** | Error, warning, or info message with span | LANGUAGE SERVICE |
| **Query** | Request for IDE information (hover, completion) | LANGUAGE SERVICE |
| **Completion** | Suggested code at cursor position | LANGUAGE SERVICE |

### Runtime Domain Terms

| Term | Definition | Context |
|------|------------|---------|
| **Actor** | BEAM process representing a Beamtalk object | ACTOR SYSTEM |
| **Message Send** | Synchronous call (default) or `!` cast between actors | ACTOR SYSTEM |
| **Selector** | Method identifier (atom like `increment` or `'at:put:'`) | ACTOR SYSTEM |
| **State Map** | Actor's field storage (Erlang map) | ACTOR SYSTEM |
| **Self** | Actor's own reference (#beamtalk_object record) | ACTOR SYSTEM |
| **Method** | Function implementing message handler | ACTOR SYSTEM |
| **doesNotUnderstand** | Catch-all handler for unknown messages | ACTOR SYSTEM |
| **Future** | Async result handle (BEAM process) | CONCURRENCY |
| **Promise** | (Synonym for Future) | CONCURRENCY |
| **Await** | Blocking wait for future result | CONCURRENCY |
| **Resolve** | Complete future with success value | CONCURRENCY |
| **Reject** | Complete future with error reason | CONCURRENCY |
| **Callback** | Function executed on future completion | CONCURRENCY |
| **Class** | Template defining actor behavior | OBJECT SYSTEM |
| **Instance** | Running actor (gen_server process) | OBJECT SYSTEM |
| **Superclass** | Parent class in inheritance hierarchy | OBJECT SYSTEM |
| **Method Dispatch** | Routing selector to implementation | OBJECT SYSTEM |
| **Super Dispatch** | Invoke superclass method implementation | OBJECT SYSTEM |
| **Class Registry** | Global map of class metadata | OBJECT SYSTEM |
| **Instance Tracking** | Scan of processes carrying the actor marker (ADR 0150) | OBJECT SYSTEM |
| **Hot Reload** | Loading new code into running system | HOT RELOAD |
| **Code Upgrade** | BEAM's hot swap mechanism | HOT RELOAD |
| **State Migration** | Transforming state for new code version | HOT RELOAD |
| **code_change/3** | OTP callback for state migration | HOT RELOAD |
| **REPL** | Read-Eval-Print Loop | REPL SESSION |
| **Binding** | Variable name to value association (session-local; kept while the session is detached and resumable) | REPL SESSION |
| **Evaluation** | Compile + load + execute expression in REPL session | REPL SESSION |
| **Session** | Single REPL connection with its own bindings and eval counter; detached, not destroyed, on disconnect | REPL SESSION |
| **EvalRequest** | Protocol message requesting expression evaluation | REPL SESSION |
| **EvalResponse** | Protocol message with result value, stdout output, warnings, status | REPL SESSION |
| **ProtocolMessage** | JSON WebSocket frame following nREPL-inspired op/id/session schema | REPL SESSION |
| **Workspace** | Long-lived detached BEAM node providing shared actors, modules, metadata | WORKSPACE |
| **WorkspaceId** | Unique identifier for a workspace (first 12 hex characters of the SHA256 of the project path, or an explicit name) | WORKSPACE |
| **ProjectPath** | Filesystem path of the project this workspace belongs to | WORKSPACE |
| **IdleTimeout** | Inactivity period after which a workspace self-terminates (default 4 hours) | WORKSPACE |
| **ActivityTimestamp** | Unix timestamp of last REPL, actor, or code-reload activity in the workspace | WORKSPACE |
| **Beamtalk** | Ordinary sealed class with a class-side API (analogous to `Smalltalk`): `allClasses`, `classNamed:`, `help:`, `version` | FACADE |

### Shared Terms (Cross-Context)

| Term | Definition | Usage |
|------|------------|-------|
| **Class Definition** | Declaration of actor template | COMPILER → RUNTIME |
| **Method Definition** | Declaration of message handler | COMPILER → RUNTIME |
| **State Declaration** | Instance variable definition | COMPILER → RUNTIME |
| **Beamtalk Object** | Record bundling class + pid | RUNTIME (cross-context) |

---

## Compiler Domain Model

### Source Analysis Context

**Purpose:** Transform raw text into structured AST

**Aggregates:**

#### 1. Module (Aggregate Root)

**Invariants:**
- Must have a valid span covering entire source
- Expressions and classes must have non-overlapping spans
- All child nodes' spans must be contained within module span

**Entities:**
- `ClassDefinition`: Name, superclass, state, methods
- `Expression`: Assignments, literals, message sends, blocks, etc.
- `Comment`: Documentation and inline comments

**Value Objects:**
- `Span`: (start: u32, end: u32) - immutable source location
- `Identifier`: (name: EcoString, span: Span)
- `Literal`: Integer, Float, String, Symbol, Array, Map
- `Token`: (type: TokenType, text: EcoString, span: Span)

**Repositories:**
- `FileCache`: In-memory map of path → parsed Module
- `SourceRepository`: Reads files from filesystem

**Domain Services:**
- `Lexer`: source text → token stream
- `Parser`: token stream → AST (with error recovery)
- `SyntaxValidator`: AST → syntax diagnostics

**Key Patterns:**
- **Error Recovery:** Parser continues after errors, inserts `Expression::Error` nodes
- **Immutable AST:** Once parsed, AST nodes never mutate (use new parse for changes)
- **Span Tracking:** Every node knows its source location for IDE features

**Example Domain Logic:**

```rust
// Parsing maintains span invariants
impl Parser {
    fn parse_expression(&mut self) -> Expression {
        let start = self.current_token().span.start;
        let expr = self.parse_primary();
        let end = self.previous_token().span.end;
        expr.with_span(Span::new(start, end)) // Span encapsulates child spans
    }
}
```

### Semantic Analysis Context

**Purpose:** Resolve names, check types, validate semantics

**Aggregates:**

#### 1. Scope (Aggregate Root)

**Invariants:**
- Child scopes can access parent bindings (shadowing allowed)
- Bindings within scope must have unique names
- Each scope has exactly one parent (except global scope)

**Entities:**
- `LocalScope`: Block or method local variables
- `InstanceScope`: Actor instance fields
- `ClassScope`: Class-level bindings

**Value Objects:**
- `Binding`: (name: Identifier, type: Type, kind: BindingKind)
- `Type`: Declared or inferred type information
- `TypeAnnotation`: Optional type constraint

**Repositories:**
- `ScopeGraph`: Hierarchical scope structure for name resolution
- `ClassModuleRegistry` (ADR 0119, BT-3435): the single authority for "what
  compiled Erlang module is class X in" — a `(PackageId, class name) →
  ModuleName` map plus its inverse, replacing the ad hoc re-derivations
  previously scattered across `beamtalk-cli`/`beamtalk-codegen`/`beamtalk-repl`/
  `beamtalk-compiler-port`. `ModuleName` (`Generated`/`Native`) and `PackageId`
  (`Stdlib`/`Package`/`SingleFile`) are its value objects. See ADR 0119 for the full design.

**Domain Services:**
- `NameResolver`: Resolves identifiers to bindings
- `TypeChecker`: Validates type constraints
- `SemanticValidator`: Validates message send arity, undefined names
- `BlockContextClassifier`: Determines block context (ControlFlow/Stored/Passed/Other)

**Key Patterns:**
- **Scope Chain:** Walk parent scopes for name resolution
- **Type Inference:** Bottom-up type propagation through AST
- **Lazy Analysis:** Only analyze what's queried (for IDE responsiveness)

**Example Domain Logic:**

```rust
impl NameResolver {
    fn resolve(&self, name: &Identifier, scope: &Scope) -> Option<Binding> {
        // Try current scope
        if let Some(binding) = scope.get(name) {
            return Some(binding.clone());
        }
        // Walk parent chain
        scope.parent.as_ref().and_then(|p| self.resolve(name, p))
    }
}

impl BlockContextClassifier {
    fn classify(&self, block_span: Span, parent: &Expression, in_assignment: bool) -> BlockContext {
        // Stored: block on RHS of assignment
        if in_assignment {
            return BlockContext::Stored;
        }
        // ControlFlow: literal block in control flow selector
        // Passed: block variable in any argument position
        // Other: return value, nested blocks, etc.
        // (see block_context.rs for full implementation)
    }
}
```

### Code Generation Context

**Purpose:** Transform AST into executable Core Erlang

**Class Kind Routing** (see [ADR 0007](ADR/0007-compilable-stdlib-with-primitive-injection.md)):

The code generator routes class definitions through one of two paths based on class kind (`cg/driver.rs`):

| Class Kind | Routing | Generated Code |
|------------|---------|----------------|
| **Actor** | `generate_actor_module()` | gen_server with `init/1`, `handle_call/3`, `handle_cast/2`, `spawn/0` |
| **Everything else** (Value types, primitives) | `generate_value_type_module()` | Map-backed with `new/0`, `new/1`, pure function methods |

Supervisor subclasses and `native:` actors branch inside `generate_actor_module()`.

Actors are the classes that inherit from `Actor`; every other class goes through the value-type path.

**Aggregates:**

#### 1. CompilationUnit (Aggregate Root)

**Invariants:**
- Every class file generates exactly one module (`bt@<package>@<file>`)
- Generated module names must be valid Erlang atoms
- All method arities must match selector keyword count

**Entities:**
- `GeneratedModule`: Core Erlang module definition
- `GeneratedFunction`: Erlang function with arity
- `GeneratedClause`: Function clause with pattern + body

**Value Objects:**
- `ErlangAtom`: Validated Erlang atom (no spaces, lowercase start)
- `ErlangVar`: Erlang variable (uppercase start)
- `ErlangExpr`: Core Erlang expression tree
- `ModuleName`: Namespaced module identifier

**Factories:**
- `CoreErlangGenerator`: Creates Core Erlang AST from Beamtalk AST
- `ModuleFactory`: Generates module boilerplate

**Domain Services:**
- `SelectorMangler`: Converts Beamtalk selectors to Erlang atoms (`'at:put:'`)
- `DispatchCodegen`: Generates method dispatch logic
- `StateCodegen`: Generates state map initialization

**Key Patterns:**
- **One Module per Class:** each class → one module `bt@<package>@<file>` holding the gen_server callbacks, `dispatch/4`, class-side functions and `__beamtalk_meta/0`
- **Dispatch Clauses:** methods are clauses of the module's `dispatch/4`; `method_table/0` is a module function
- **Self Record:** `#beamtalk_object{}` bundles class + pid for reflection

### Standard Library Context

**Purpose:** Compile `stdlib/src/*.bt` files into class metadata and BEAM modules via pragma-based primitive injection

**DDD Context:** Standard Library (see [ADR 0007](ADR/0007-compilable-stdlib-with-primitive-injection.md))

**Key Concepts:**

| Term | Definition |
|------|-----------|
| **Pragma** | In-body annotation (`@primitive name`) declaring a method's implementation |
| **Named Intrinsic** | Entry in compiler's finite registry mapping name → code generation function |
| **Primitive Type** | Class backed by native Erlang value (Integer, String, etc.) — method table only, no constructor |
| **Runtime Dispatch Module** | Erlang module (e.g., `beamtalk_integer.erl`) providing type checking and structured errors |

**Relationships:**
- **Consumes from:** Source Analysis Context (parsed AST from `stdlib/src/*.bt` files)
- **Feeds into:** Code Generation Context (class metadata, actor / non-actor routing, intrinsic bindings)
- **Collaborates with:** Object System Context (runtime dispatch modules execute the primitives)

**Domain Services:**
- `IntrinsicRegistry`: Maps intrinsic names to code generation functions (conceptual; implemented by `crates/beamtalk-codegen/src/core_erlang/intrinsics/`)
- `StdlibCompiler`: Compiles `stdlib/src/*.bt` through the normal pipeline, producing class metadata
- `ClassKindResolver`: Determines Actor / non-Actor from the superclass chain

**Key Invariant:** Every intrinsic name must resolve to exactly one code generation function. Unknown names are compile errors.

### Language Service Context

**Purpose:** Answer IDE queries incrementally

**Aggregates:**

#### 1. LanguageService (Aggregate Root)

**Invariants:**
- File cache entries match filesystem state (or marked stale)
- Query results always reference current file versions
- Response times < 100ms (soft invariant)

**Entities:**
- `CachedFile`: Parsed module + version + last modified time
- `DiagnosticSet`: Errors/warnings for a file
- `CompletionList`: Suggestions at a position

**Value Objects:** (defined in `language_service/value_objects.rs`)
- `ByteOffset`: Type-safe byte offset in source text
- `Position`: (line: u32, column: u32) with UTF-8 aware conversion
- `Location`: (file: Utf8PathBuf, span: Span)
- `Diagnostic`: Re-exported from parse diagnostics
- `Completion`: (label, kind, detail, documentation)
- `CompletionKind`: Enum for completion types (Function, Variable, Class, etc.)
- `HoverInfo`: (contents, documentation, span)

**Repositories:**
- `FileData` map: per-file source, AST and diagnostics (`SimpleLanguageService`); there is no query cache

#### 2. ProjectIndex (Aggregate Root)

**Purpose:** Cross-file class hierarchy and symbol index (ADR 0024, Phase 1)

**Invariants:**
- Merged hierarchy always reflects the current set of indexed files
- Stdlib classes are pre-indexed and never removed during file updates
- Built-in classes are never overwritten or removed

**Value Objects:**
- Per-file class name tracking (which classes came from which file)

**Key Operations:**
- `update_file`: Add/replace a file's class contributions
- `remove_file`: Remove a file's classes (preserving stdlib)
- `with_stdlib`: Pre-index stdlib class definitions from `stdlib/src/*.bt`

**Domain Services:**
- `CompletionProvider`: Suggest completions at cursor
- `DiagnosticProvider`: Collect errors/warnings
- `HoverProvider`: Show info on hover
- `DefinitionProvider`: Go-to-definition support (single-file and cross-file)

**Key Patterns:**
- **Incremental Parsing:** Only re-parse changed files
- **Lazy Evaluation:** Don't compute until queried
- **Error Recovery:** Never block IDE on parse errors

**Example Domain Logic:**

```rust
impl LanguageService {
    pub fn completions(&mut self, path: &Path, position: Position) -> Vec<Completion> {
        // Get or parse file
        let file = self.get_or_parse_file(path);
        
        // Find AST node at position
        let node = file.module.node_at_position(position)?;
        
        // Scope-aware completions
        let scope = self.scope_at_position(&file.module, position);
        scope.bindings().iter()
            .map(|b| Completion {
                label: b.name.clone(),
                kind: CompletionKind::Variable,
                detail: Some(b.type_.to_string()),
                insert_text: b.name.clone(),
            })
            .collect()
    }
}
```

### Build System Context (`beamtalk-package`)

**Purpose:** Offline package analysis shared by tooling (CLI, MCP) without pulling in CLI-only dependencies (BT-4689)

**Crate:** `beamtalk-package` — a leaf crate below `beamtalk-cli` and `beamtalk-mcp`; depends on `beamtalk-core`, `beamtalk-project`, `beamtalk-workspace`, `beamtalk-language-service`, `beamtalk-lint` and `beamtalk-env`, never on `beamtalk-cli`.

**Modules:**
- `manifest`: `beamtalk.toml` parsing and validation
- `dependency_classes`: best-effort, offline dependency class resolution
- `ffi_type_registry` / `native_type_specs`: ADR 0075 FFI type resolution
- `lint_pipeline` / `erlang_lint`: the analysis behind `beamtalk lint` and the MCP `lint`/`diagnostic_summary` tools

**Key Invariant:** One implementation of each rule; `beamtalk-cli` re-exports these modules rather than copying them.

---

---

## Runtime Domain Model

### Actor System Context

**Purpose:** Execute Beamtalk actors as BEAM processes

**Aggregates:**

#### 1. Actor (Aggregate Root)

**Invariants:**
- State map contains `'__class_mod__'` and `'__shape_version__'`; methods are clauses of the module's `dispatch/4`
- Actor pid must be valid and alive
- Method arity must match selector keyword count
- Self reference must match actor's actual class and pid

**Entities:**
- `ActorProcess`: gen_server implementing message dispatch
- `StateMap`: Field storage (Erlang map)
- `MethodTable`: Selector → implementation function map

**Value Objects:**
- `BeamtalkObject`: Record (class, class_mod, pid)
- `Selector`: Method name atom
- `MessageArgs`: List of argument values
- `DispatchResult`: {reply, Result, NewState} | {noreply, NewState} | {error, Reason, State}

**Factories:**
- `ActorFactory`: Spawns new actor instances via `start_link/2`

**Repositories:**
- (None - actors are ephemeral processes)

**Domain Services:**
- `MessageDispatcher`: Routes selector to method implementation
- `SuperDispatcher`: Walks class chain for super method
- `ErrorIsolator`: Catches errors in synchronous sends and returns them to the caller (from Flavors)
- `NameRegistry` (`beamtalk_actor_registry`): Named registration over OTP's local registry and `global` (ADR 0079, ADR 0126 §4): `register_name/2`, `spawnAs/2,3`, `spawnAsGlobal/2,3`, the reserved-name policy, pid → class / name lookups, and the `global` partition-heal conflict resolver. Not the `beamtalk_actor_registry` *process* (a node-wide actor tracker, `beamtalk_repl_actors`, deleted by ADR 0150), which only shares its name
- `RemoteSpawner` (`beamtalk_actor_remote`): Remote spawn and lookup (ADR 0126 §3): the `erpc` origin entry points and their `*_target` functions that run on the peer node
- `ActorFfi` (`beamtalk_actor_ffi`): The `(Erlang beamtalk_actor_ffi)` shims behind `stdlib/src/actor.bt` (`doSpawn*`, `registerAs:`, `named:`, `spawnOn:` and friends). The deferred-reply shims (`takeDeferredCall`, `ReplyTo`) stay in `beamtalk_actor`, next to the call-from machinery they read
- `PendingCall` (`beamtalk_pending_call`): A send whose answer the sender picks up in `handleInfo:` (ADR 0168). It builds the request and reads the reply with the same functions as a sync send (`beamtalk_actor_send:call_request/4`, `read_reply/4`)
- `beamtalk_actor` keeps one-line delegates for the functions peers or persisted MFAs address by module name (the `erpc` targets, `spawnAs`/`spawnAsGlobal`, the `global` resolve function) so mixed-version clusters keep working; see BT-4701

**Key Patterns:**
- **Process-per-Actor:** Each Beamtalk object is a BEAM process
- **Error Isolation:** for a synchronous send, an error in a method is returned to the caller and the actor keeps running (Flavors pattern); an error in a `!` cast terminates the actor (ADR 0134)
- **Self Record:** Pass `#beamtalk_object{}` to methods for reflection
- **Dual Dispatch Modes:** sync (`gen_server:call`, the default) vs. `!` cast (`gen_server:cast`, no reply)

**Example Domain Logic:**

The class's generated `dispatch/4` selects the method, and `safe_dispatch/3,4`
wraps it so an error in a method comes back to the caller instead of crashing
the instance (from Flavors):

```erlang
%% Sketch of the generated shape, not hand-written source
dispatch(Selector, Args, Self, State) ->
    case Selector of
        increment -> {reply, Result, NewState};   %% one clause per method
        Other     -> inherited_or_dnu(Other, Args, Self, State)
    end.
%% Result: {reply, Result, NewState} | {error, #beamtalk_error{}, State}
```

### Concurrency Context

**Purpose:** The future library (`beamtalk_future`): FFI-only, since message sends are synchronous (ADR 0043)

**Aggregates:**

#### 1. Future (Aggregate Root)

**Invariants:**
- Can only transition pending → resolved OR pending → rejected (one-way)
- Once resolved/rejected, value is immutable
- Waiters list only exists in pending state
- Resolved future terminates after 5 minutes of inactivity

**State Machine:**
```
    ┌─────────┐  resolve(Value)   ┌──────────┐
    │ pending │──────────────────→ │ resolved │─→ terminates
    └─────────┘                    └──────────┘   (5 min idle)
         │
         │ reject(Reason)
         ▼
    ┌──────────┐
    │ rejected │─→ terminates
    └──────────┘   (5 min idle)
```

**Entities:**
- `FutureProcess`: Process holding future state

**Value Objects:**
- `FuturePid`: Process ID of future (lightweight ~2KB)
- `FutureResult`: Value or reason
- `Waiter`: {await, Pid, Timeout} or {callback, Kind, Fun}

**Repositories:**
- (None - futures are ephemeral processes)

**Domain Services:**
- `FutureFactory`: Creates new pending futures
- `CallbackExecutor`: Runs callbacks on resolution/rejection
- `WaiterNotifier`: Sends messages to awaiting processes

**Key Patterns:**
- **Process-per-Future:** Each future is a lightweight process
- **Mailbox as State:** Future state = message handling behavior
- **Callback Registration:** Store callbacks as waiters
- **Timeout Handling:** Send timeout messages to waiters
- **Idle Timeout:** a settled future exits after 5 minutes without a message; a pending future nobody settles is rejected after 1 hour

**Example Domain Logic:**

```erlang
%% Future state machine
pending(Waiters) ->
    receive
        {resolve, Value} ->
            notify_waiters(Waiters, resolved, Value),
            resolved(Value);
        {await, Pid} ->
            pending([{await, Pid, infinity} | Waiters]);
        {add_callback, resolved, Callback} ->
            pending([{callback, resolved, Callback} | Waiters])
    end.

resolved(Value) ->
    receive
        {await, Pid} ->
            Pid ! {future_resolved, self(), Value},
            resolved(Value);
        {add_callback, resolved, Callback} ->
            Callback(Value),
            resolved(Value)
    after 300000 -> % 5 minutes
        ok  % Terminate to prevent leaks
    end.
```

### Object System Context

**Purpose:** Manage class metadata and instance tracking

**Aggregates:**

#### 1. ClassRegistry (Aggregate Root)

**Invariants:**
- Each class name maps to exactly one ClassInfo
- Superclass must exist in registry (except for root classes)
- Method selectors must be unique within a class
- Instance variables must have unique names

**Entities:**
- `ClassInfo`: Metadata for a single class
- `MethodInfo`: Metadata for a single method

**Value Objects:**
- `ClassName`: Atom identifying class
- `ModuleName`: Compiled BEAM module name
- `InstanceVariable`: Field name atom
- `MethodArity`: Number of arguments

**Repositories:**
- `ClassRegistry` (`beamtalk_class_registry`): stateless lookup and hierarchy functions over the ETS class row (`beamtalk_class_metadata`, the single store for class facts, ADR 0158) and `pg`; each class also has one `beamtalk_object_class` process
- (none for instances: live actors are found by scanning for the process marker, `beamtalk_actor_scan`; ADR 0150)

**Domain Services:**
- `ClassLookup`: Find class by name
- `InheritanceWalker`: Traverse class hierarchy
- `MethodResolver`: Find method in class or superclasses
- `InstanceTracker`: Enumerate live instances by scanning for the actor marker (`beamtalk_actor_scan`)

**Key Patterns:**
- **Single Store:** the ETS class row is the one store for class facts (ADR 0158); class objects are tagged tuples `{Tag, Name, Pid}`
- **Marker Scan for Instances:** Every actor's `init/1` writes a `'$beamtalk_actor'` process-dictionary marker; `allInstances` scans for it on demand (ADR 0150)
- **No Per-Start Registration:** Nothing is written to a table or sent to a server when an actor starts, so there is nothing to clean up on termination

**Example Domain Logic:**

```erlang
%% Super method dispatch: starts at the immediate superclass of CurrentClass
%% (beamtalk_dispatch:super/5), walking the hierarchy via the ETS class row
beamtalk_dispatch:super(Selector, Args, Self, State, CurrentClass)
    %% => {reply, Result, NewState} | {error, #beamtalk_error{}}
```

### Hot Reload Context

**Purpose:** Update running code without losing state

**Aggregates:**

#### 1. CodeUpgrade (Aggregate Root)

**Invariants:**
- Old and new code versions coexist during upgrade
- State migration must succeed or rollback
- All instances receive code_change/3 callback opportunity

**Entities:**
- `ModuleVersion`: Old or new version of module
- `StateMigration`: Transformation from old state schema to new

**Value Objects:**
- `OldState`: State map before upgrade
- `NewState`: State map after migration
- `UpgradeVersion`: Old version identifier

**Repositories:**
- (Uses BEAM's internal code server)

**Domain Services:**
- `CodeLoader`: Loads new BEAM bytecode
- `StateMigrator`: Executes code_change/3 callbacks (implemented in `beamtalk_hot_reload`); delegates field migration to `ShapeMigrator` (ADR 0123 Phase 2, BT-3536)
- `InstanceUpgrader`: Triggers sys:change_code/4 for instances
- `MigrationStatus`: Notes in the actor whether its migration runs or failed, and explains it to a caller whose send timed out (implemented in `beamtalk_migration_status`)
- `ShapeChainRunner`: Pure leaf — runs a class's declared `migrateFromVN:` chain over a field dictionary, given a migrations table, a version pair, and an invoker fun (implemented in `beamtalk_shape_chain`; no registry, no meta, no process — shared by hot reload and, later, persistence/distribution, ADR 0123 §3)
- `ShapeMigrator`: Resolves a class's module and migration table from `__beamtalk_meta`, runs `ShapeChainRunner` via `beamtalk_object_class:local_call/3`, reconciles the result against the flattened declared fields, and builds/reads the versioned `{beamtalk_shape, Class, ShapeVersion, Fields}` envelope (`pack/1`/`unpack/1`) that persistence and distribution (BT-3527) consume (implemented in `beamtalk_shape_migration`)

**Key Patterns:**
- **Two-Version Coexistence:** Old and new code both loaded
- **Lazy Upgrade:** Processes upgrade on next fully-qualified call
- **code_change/3 Callback:** OTP's state migration mechanism
- **Automatic Field Migration:** Add defaults, preserve unknowns — implemented via `beamtalk_shape_migration:migrate/3`'s reconcile step (`beamtalk_hot_reload:code_change/3` delegates to it)
- **Versioned State Migration (ADR 0123):** A class's live state carries `'__shape_version__'`; `code_change/3` reads it from the *old* state (read-before-seed), runs the declared `migrateFromVN:` chain (gaps are no-ops — only the final declared shape is known), then reconciles against the flattened field list. A failed migration leaves the instance **suspended**, state intact, rather than resumed onto new code with an old-shaped map (BT-3534's suspend-on-failure).

**Example Domain Logic:**

```erlang
%% Domain service: beamtalk_hot_reload
%% Centralizes code_change/3 callback logic for all gen_server behaviors.
%% Field migration (the "automatic field migration" pattern above) delegates
%% to beamtalk_shape_migration:migrate/3 — see that module's moduledoc for
%% the chain/reconcile contract this only sketches.
code_change(_OldVsn, State, #{module := Module}) when is_map(State) ->
    %% '__shape_version__' is read from the *incoming* State — the
    %% state's own version is the source of truth, not OldVsn (which lets
    %% the same chain run for persistence, where there is no OldVsn at all).
    OldShapeVersion = maps:get('__shape_version__', State, 1),
    Class = beamtalk_tagged_map:class_of(State, unknown),
    UserFields = maps:without(beamtalk_tagged_map:internal_fields(), State),
    case beamtalk_shape_migration:migrate(Class, OldShapeVersion, UserFields) of
        {ok, NewFields, NewShapeVersion} ->
            %% re-attach internal keys from Module's fresh init/1 defaults,
            %% stamp NewShapeVersion — see beamtalk_hot_reload:migrate_state/2
            {ok, reassemble(Module, NewFields, NewShapeVersion)};
        {error, BeamtalkError} ->
            %% beamtalk_hot_reload treats this as "leave the pid suspended,
            %% state intact" — never resumed onto new code with old state.
            {error, BeamtalkError}
    end.
```

### Workspace Context

**Purpose:** Manage the lifecycle and shared state of a long-lived detached BEAM node (the "workspace") that survives REPL disconnects, providing persistent actors, loaded modules, and project metadata to all connected sessions.

**Aggregates:**

#### 1. WorkspaceMeta (Aggregate Root)

**Invariants:**
- Workspace ID is immutable once assigned (first 12 hex characters of the SHA256 of the project path, or an explicit name)
- `last_activity` must be updated on every user interaction (session connect, actor spawn, code reload)
- The live actor set is not tracked here: it comes from the actor scan (`beamtalk_workspace_actors:list/0`); `ActorSpawned` only bumps `last_activity`
- `loaded_modules` tracks only modules loaded through the workspace bootstrap or REPL load ops

**Entities:**
- `WorkspaceMeta`: gen_server holding workspace identity, timestamps, loaded module list

**Value Objects:**
- `WorkspaceId`: binary identifier (e.g. `<<"my-feature">>` or SHA256 hex digest of project path)
- `ProjectPath`: absolute filesystem path for the project
- `ActivityTimestamp`: Unix timestamp (integer seconds) of last observed activity
- `NodeName`: Erlang atom identifying this workspace's BEAM node
- `WorkspaceMode`: `run | workspace | release` (ADR 0125 §1.4) — the required `mode` key of `beamtalk_workspace_sup`'s config, selecting which children start (only `workspace` starts the file logger, live-development stores and idle monitor; `release` starts the REPL listener only with `console => true`)
- `NodeCapabilities`: `#{mode, include_compiler}`, recorded by `beamtalk_workspace_sup:init/1` and classified by `beamtalk_capability` (in `beamtalk_runtime`, the shared leaf below both the REPL op layer and the `Behaviour` intrinsics). A `release` node refuses compile operations with `release_mode_no_compiler` (unless `include_compiler`) and workspace mutations with `release_mode_no_workspace` (ADR 0125 §1.5)

**Repositories:**
- `WorkspaceMetaServer`: gen_server (`beamtalk_workspace_meta`) holding state; persists to `~/.beamtalk/workspaces/{id}/metadata.json` with debounced writes

**Domain Services:**
- `IdleMonitor` (`beamtalk_idle_monitor`): Periodic timer; calls `init:stop/0` if idle time exceeds `max_idle_seconds`. Started only in `workspace` mode — never in `run` or `release` mode (ADR 0125 §1.4); `auto_cleanup => false` disables it.
- `ActorSupervisor` (`beamtalk_actor_sup`): a `simple_one_for_one` supervisor that is started with the workspace but currently has no children. Actors started with `spawn` are unlinked, unsupervised processes; they outlive the session because nothing links them to it.
- `SessionSupervisor` (`beamtalk_session_sup`): `simple_one_for_one` supervisor for REPL session shell processes; sessions are `temporary`
- `WorkspaceBootstrap` (`beamtalk_workspace_bootstrap`): Owns the `bind:as:` user-bindings ETS table and activates compiled project modules at startup (dependency ebins, then `_build/dev/ebin/bt@*.beam`)
- `Workspace` (`bt@stdlib@workspace` + `beamtalk_workspace_facade`): sealed, stateless class-side facade over the running workspace (ADR 0129); each call is guarded by `beamtalk_capability:require_workspace/1`

**Key Patterns:**
- **Node-per-Workspace:** Each workspace is a separate BEAM node (isolated code path, separate port/cookie)
- **Self-Terminating Idle Monitor:** No external daemon needed; each node watches itself and calls `init:stop/0` when idle
- **Actor Scan, Not Monitors:** `WorkspaceMeta` does not monitor actors; live actors come from `beamtalk_workspace_actors:list/0` (the actor scan)
- **Debounced Metadata Persistence:** Disk writes are coalesced with a 2-second timer to avoid write storms during high-activity periods

**Runtime Boundary (Customer-Supplier with Object System & Hot Reload):**

Workspace is a *customer* of the Object System context and the Hot Reload context. New cross-context calls from workspace source files to runtime modules should go through `beamtalk_runtime_api` (implemented in BT-1106), the approved entry point. This is a goal, not an enforced rule: existing workspace code still calls internal runtime modules directly in many places (for example `beamtalk_repl_docs`, `beamtalk_repl_loader_activate`), and those calls remain.

See `docs/development/erlang-guidelines.md` § Approved Cross-Context API for the full function mapping table.

**Example Domain Logic:**

```erlang
%% Domain service: beamtalk_idle_monitor
%% Periodically checks idle time and self-terminates (simplified: the real
%% check also requires no attached or running session and no unflushed
%% ChangeLog edit)
handle_info(check_idle, #state{enabled = true, max_idle_seconds = Max} = State) ->
    LastActivity = beamtalk_workspace_meta:get_last_activity(),
    IdleSeconds = erlang:system_time(second) - LastActivity,
    case IdleSeconds > Max andalso no_session_attached_or_running() andalso no_unflushed_edit() of
        true ->
            ?LOG_INFO("Workspace idle for ~p seconds, shutting down", [IdleSeconds]),
            init:stop();
        false ->
            ok
    end,
    TRef = erlang:send_after(?CHECK_INTERVAL, self(), check_idle),
    {noreply, State#state{timer_ref = TRef}}.

%% Aggregate root: beamtalk_workspace_meta
%% Holds identity, timestamps and loaded modules. Live actors are read from the
%% actor scan (beamtalk_workspace_actors:list/0), not tracked here.
```

### REPL Session Context

**Purpose:** Manage a single REPL client connection — evaluate expressions, maintain per-session variable bindings, and translate protocol messages to/from runtime operations.

**Aggregates:**

#### 1. Session (Aggregate Root)

**Invariants:**
- Each session has a unique session ID assigned at connection time
- Bindings map is consistent: variable names map to live values (dead PIDs are not automatically removed — this is intentional, matching Erlang shell semantics)
- `eval_counter` is monotonically increasing; used to generate unique temp module names (`beamtalk_repl_eval_{N}`)
- When the last client disconnects the session is detached, not terminated: it stays resumable, bindings included, for the session idle period (default 4 hours). A client resumes it with `resume`, or joins with `join` (REPL `:join`, `beamtalk workspace attach --session`)

**Entities:**
- `SessionProcess` (`beamtalk_repl_shell`): gen_server owning session bindings, eval counter, module tracker, class source cache

**Value Objects:**
- `Binding`: `{Name :: atom(), Value :: term()}` — variable name to runtime value
- `SessionId`: binary identifier, assigned at connection (e.g. `<<"session_1234_5678">>`)
- `EvalRequest`: `{expression: string(), subscriber: pid() | undefined}` — expression to evaluate with optional streaming subscriber
- `EvalResponse`: `{ok | error, Value, StdoutCapture :: binary(), Warnings :: [binary()], NewState}` — structured result
- `ProtocolMessage`: JSON map with `op`, `id`, `session` fields following the nREPL-inspired schema
- `ClassSource`: `{ClassName :: binary(), Source :: string()}` — cached inline class source for method patching (BT-571)

**Repositories:**
- (None — bindings live in the session process's memory, which outlives a disconnect until the idle period ends)

**Domain Services:**
- `Evaluator` (`beamtalk_repl_eval`): Core domain service. Compiles expression via compiler port, loads bytecode, executes, captures stdout. Handles class definitions, method patches, and module lifecycle separately from plain expression evaluation.
- `BindingManager` (`beamtalk_repl_state`, `beamtalk_repl_ops_session`): Get/set/clear bindings. Injects bindings into compiled module before execution; extracts new bindings after.
- `ProtocolHandler` (`beamtalk_repl_protocol`): Encodes/decodes JSON WebSocket frames in the nREPL-style op/id/session format (the pre-0.5.0 legacy format is gone). Routes ops to operation handlers via `beamtalk_repl_op_table`.
- `IoCapture` (`beamtalk_io_capture`): Intercepts `io:format` and `io:put_chars` calls during evaluation; forwards chunks to streaming subscriber for real-time output delivery (BT-696).
- `ModuleTracker` (`beamtalk_repl_modules`): Tracks which modules were loaded in this session, their source files, and load timestamps. Used by the `unload` op.
- `ActorScan` (`beamtalk_actor_scan`): Finds the live actors by scanning processes for the actor marker (pid → class). Used by `actors`, `inspect`, `kill` ops. There is no actor registry process (ADR 0150).

**Operation Handlers (Domain Services):**
`beamtalk_repl_op_table` is the authoritative list of ops; this is a summary by handler module:
- `OpsEval` (`beamtalk_repl_ops_eval`): `eval`
- `WsHandler` (`beamtalk_ws_handler`): `stdin`, `run-entry`, `subscribe-logs`, `unsubscribe-logs`
- `OpsSession` (`beamtalk_repl_ops_session`): `sessions`, `close`, `health`, `shutdown`
- `OpsLoad` (`beamtalk_repl_ops_load`): `load-source`, `load-project`, `unload`, `save-native-source`, `save-section`
- `OpsEdit` (`beamtalk_repl_ops_edit`): `save-method`, `save-class`, `revert-method`, `reload-file`, `remove-method`, `remove-class`, `rename-class`, `rename-method` (edits go through the single owner of live-image edits, ADR 0157)
- `OpsState` (`beamtalk_repl_ops_state`): `flush`, `changes`, `info`
- `OpsActors` (`beamtalk_repl_ops_actors`): `interrupt`, `actors`, `inspect`, `kill`
- `OpsDev` (`beamtalk_repl_ops_dev`): `complete`, `hover`, `diagnostics`, `show-codegen`, `test`, `test-all`, `describe`, `methods`, `list-classes`, and others
- Further handlers for `browse-*`, `git-*`, process, navigation and performance ops
- `Docs` (`beamtalk_repl_docs`): formatting helpers only (`format_class_docs/1`, `format_method_doc/2`, ...); there is no `docs` op

**Key Patterns:**
- **Detached Sessions:** the session survives a WebSocket close and can be resumed; actors spawned during the session are unlinked processes and continue regardless
- **Eval Counter Isolation:** Each expression compiles to a unique temp module name, preventing collisions across concurrent sessions
- **Streaming Output:** IoCapture intercepts stdout during eval and forwards chunks to the WebSocket handler before the final response (BT-696)
- **Stdin Blocking:** Eval can suspend waiting for `stdin` op from client; handled via process mailbox (BT-698)
- **Anti-Corruption Layer:** REPL never calls `gen_server:cast/call` on actor PIDs directly; routes through the workspace actor scan and class registry APIs

**Example Domain Logic:**

```erlang
%% Domain service: beamtalk_repl_eval
%% Core evaluation pipeline: compile → load → execute → capture result
do_eval(Expression, State, Subscriber) ->
    Counter = beamtalk_repl_state:get_eval_counter(State),
    ModuleName = list_to_atom("beamtalk_repl_eval_" ++ integer_to_list(Counter)),
    NewState = beamtalk_repl_state:increment_eval_counter(State),
    Bindings = beamtalk_repl_state:get_bindings(State),
    case compile_expression(Expression, ModuleName, Bindings) of
        {ok, class_definition, ClassInfo, Warnings} ->
            handle_class_definition(ClassInfo, Warnings, Expression, NewState);
        {ok, Beam, NewBindings, Warnings} ->
            {Output, Result} = beamtalk_io_capture:capture(Subscriber, fun() ->
                activate_module(ModuleName, Beam),
                ModuleName:eval()
            end),
            FinalState = beamtalk_repl_state:set_bindings(NewState, NewBindings),
            {ok, Result, Output, Warnings, FinalState};
        {error, Reason, Warnings} ->
            {error, Reason, <<>>, Warnings, NewState}
    end.
```

### Beamtalk Facade Context

**Purpose:** Expose stable, Smalltalk-inspired class-side facades (`Beamtalk`, `Workspace`, `Transcript`, `SystemNavigation`) that give user code a single entry point for reflection and workspace operations without exposing raw Erlang APIs (ADR 0129).

**Analogy:** `Beamtalk` is to Beamtalk what `Smalltalk` is to Pharo: the system reflection entry point. It is an ordinary sealed class, not an injected global.

**Aggregates:**

#### 1. Beamtalk (Class-Side Facade)

**Invariants:**
- A sealed, stateless class whose API is entirely class-side (`class sealed` methods); no instance, no `current`
- Resolves through the class registry like any other class, so it means the same thing in the REPL, `beamtalk run`, `beamtalk test` and releases
- Delegates to the backing native module (`beamtalk_interface`) and the class registry; never holds state itself
- Read-only reflection; mutation is done via normal message sends

**Entities:**
- (None — stateless façade, no mutable entities)

**Domain Services:**
- `Beamtalk` (`stdlib/src/beamtalk.bt`, native module `beamtalk_interface`): class registry (`allClasses`, `classNamed:`), help (`help:`, `help:selector:`, `erlangHelp:`, `erlangHelp:selector:`) and release reflection (`version`, `releaseInfo`, `shapeManifest`)
- `Workspace` (`stdlib/src/workspace.bt`, native module `beamtalk_workspace_facade`): project operations, guarded by `no_workspace` where no workspace runs
- `Transcript` (`stdlib/src/transcript.bt`, native module `beamtalk_transcript_facade`): the REPL's shared log; falls back to Logger outside an interactive workspace
- `SystemNavigation` (`stdlib/src/system_navigation.bt`): class-registry navigation queries

**Key Operations:**

| Message | Return | Delegates To |
|---------|--------|-------------|
| `Beamtalk allClasses` | List of class objects | `beamtalk_class_registry` |
| `Beamtalk classNamed: #Counter` | Class object (or nil) | `beamtalk_class_registry` |
| `Beamtalk version` | Version string | Runtime app env |
| `Beamtalk releaseInfo` | Release provenance Dictionary | `beamtalk_release` |
| `Workspace isAvailable` | Boolean | `beamtalk_capability` |
| `Node current actors` | `Result` of live actors | The actor scan (`beamtalk_actor_scan`; node facts live on `Node`, not `Beamtalk`) |

**Key Patterns:**
- **Façade over Multiple Contexts:** the facades hide the Workspace, Object System and Actor System contexts behind a few classes; callers don't need to know which gen_server to query
- **Read-Only Reflection:** actors are spawned via `ClassName spawn`, not via `Beamtalk spawn:`
- **Always Resolvable:** the facades are ordinary registered classes, available before any user code loads; only `Workspace` operations (and `Transcript recent`/`clear`) need a running workspace

**Example Domain Logic:**

```beamtalk
Beamtalk allClasses           // => #(Counter, Logger, Actor, Object, ...)
Beamtalk classNamed: #Counter // => Counter
Beamtalk version              // => "0.9.0"
Workspace isAvailable         // => true (in a workspace), false under `beamtalk test`
```

---

## Cross-Cutting Concerns

These concerns span multiple bounded contexts:

### 1. Error Handling

**Strategy:** Different approaches per context

| Context | Strategy | Rationale |
|---------|----------|-----------|
| COMPILER | Result types (`Result<T, E>`) | Rust idiomatic, explicit error handling |
| LANGUAGE SERVICE | Diagnostic collection | IDE needs all errors, not just first |
| ACTOR SYSTEM | Error isolation | Synchronous sends return errors to the caller and the actor lives; an error in a `!` cast terminates the actor |
| FUTURE | Rejection state | FFI futures reject with the error reason |

**Domain Service:** `ErrorFormatter` - consistent error messages across contexts

### 2. Logging and Observability

**Strategy:** Context-specific logging

| Context | Mechanism | What to Log |
|---------|-----------|-------------|
| COMPILER | `tracing` crate | Parse errors, codegen steps |
| LANGUAGE SERVICE | `tracing` | Query times, cache hits/misses |
| ACTOR SYSTEM | OTP `logger` | Actor crashes, DNU calls |
| HOT RELOAD | OTP `logger` | Code upgrades, migration failures |

**Domain Event:** `CodeUpgradeCompleted` - notify observers of successful reload

### 3. Performance Monitoring

**Critical Paths:**
- Keystroke → Diagnostics: < 50ms (LANGUAGE SERVICE)
- Save → Hot Reload: < 100ms (COMPILER → HOT RELOAD)
- REPL Expression: < 100ms (REPL → COMPILER → ACTOR)

**Metrics:**
- Parse time per file size (COMPILER)
- Actor spawn rate (ACTOR SYSTEM)
- Future completion rate (CONCURRENCY)

### 4. Testing Strategy

**Per-Context Testing:**

| Context | Test Type | Focus |
|---------|-----------|-------|
| SOURCE ANALYSIS | Property tests | Parse roundtrip, error recovery |
| SEMANTIC ANALYSIS | Example tests | Name resolution, type checking |
| CODE GENERATION | Snapshot tests | Core Erlang output stability |
| ACTOR SYSTEM | Unit tests (EUnit) | Message dispatch, error isolation |
| CONCURRENCY | EUnit | Future state machine invariants |
| HOT RELOAD | Integration tests | State migration correctness |

**Snapshot Testing:** `test-package-compiler/` contains parser and semantic snapshots and targeted assertions on individual generated functions (no whole-file Core Erlang snapshots, BT-6050)

---

## Domain Events

Domain events represent significant occurrences in the system. They enable loose coupling between bounded contexts.

### Compiler Domain Events

| Event | Payload | Triggered When | Subscribers |
|-------|---------|----------------|-------------|
| `FileParsed` | Module, Diagnostics | Parse completes | LANGUAGE SERVICE |
| `TypeCheckCompleted` | Module, Errors | Type checking done | LANGUAGE SERVICE |
| `CodeGenerated` | ModuleName, CoreErlang | Code generation completes | HOT RELOAD |
| `CompilationFailed` | Path, Errors | Compilation fails | LANGUAGE SERVICE |

### Runtime Domain Events

| Event | Payload | Triggered When | Subscribers |
|-------|---------|----------------|-------------|
| `ActorSpawned` | Class, Pid | Actor created | INSTANCE TRACKING |
| `ActorTerminated` | Class, Pid, Reason | Actor dies | INSTANCE TRACKING |
| `MessageDispatched` | Selector, Result | Message handled | (Tracing/debugging) |
| `FutureResolved` | FuturePid, Value | Future completes | Waiters |
| `FutureRejected` | FuturePid, Reason | Future fails | Waiters |
| `CodeUpgradeStarted` | Module, Version | Hot reload begins | Actor instances |
| `CodeUpgradeCompleted` | Module, Stats | Hot reload succeeds | Monitoring |
| `StateMigrationFailed` | Pid, Reason | code_change/3 fails | Supervision |
| `SessionStarted` | SessionId, Pid | WebSocket authenticated | WORKSPACE (update activity) |
| `SessionClosed` | SessionId, Reason | WebSocket closes | WORKSPACE (cleanup session sup) |
| `WorkspaceStarted` | WorkspaceId, ProjectPath, Port | Node startup complete | Monitoring |
| `WorkspaceStopped` | WorkspaceId, Reason | `init:stop/0` called | Monitoring |
| `WorkspaceIdleTimeout` | WorkspaceId, IdleSeconds | Idle limit exceeded | (triggers WorkspaceStopped) |
| `ModuleLoaded` | ModuleName, SourcePath | `load-source`, `load-project` or `reload-file` op | WORKSPACE (register module) |
| `ModuleUnloaded` | ModuleName | `unload` op or class redefinition | WORKSPACE (deregister module) |

**Event Flow Example: File Save → Hot Reload**

```
1. IDE saves file
2. LANGUAGE SERVICE → FileParsed event
3. COMPILER → CodeGenerated event
4. HOT RELOAD receives event
5. HOT RELOAD → CodeUpgradeStarted event
6. Actors receive code_change/3
7. HOT RELOAD → CodeUpgradeCompleted event
```

---

## Architecture Decision Records

### ADR-1: Rust for Compiler, Erlang for Runtime

**Context:** Need to choose languages for compiler and runtime subsystems

**Decision:** 
- Compiler in Rust (lexer, parser, codegen, LSP)
- Runtime in Erlang (actors, futures, class registry, REPL)

**Rationale:**
- Rust excels at compiler workloads (fast parsing, low memory)
- Erlang excels at runtime concurrency (millions of processes)
- BEAM is target platform, native Erlang integrates seamlessly
- No need to bootstrap (Rust compiles to machine code)

**Status:** Accepted

### ADR-2: Two Modules per Class (Flavors Pattern) — Superseded

**Context:** Need to decide module generation strategy

**Original decision:** two modules per class, `beamtalk_<class>_class` (metadata) and `beamtalk_<class>` (instance gen_server).

**Current state:** superseded. One module per class file is generated, named `bt@<file>` / `bt@<package>@<path>` / `bt@stdlib@<name>` (`ClassModuleRegistry`); it holds the gen_server callbacks, `dispatch/4`, class-side functions and `__beamtalk_meta/0`. Class facts live in the ETS class row (ADR 0158).

**Status:** Superseded

### ADR-3: Process-per-Future

**Context:** Need a result handle for the FFI future library (message sends themselves are synchronous, ADR 0043)

**Decision:** Each future is a lightweight BEAM process (~2KB)

**Alternatives Considered:**
- Ref + registry: Complex tracking, no isolation
- ETS-based: Fast lookup but manual cleanup

**Rationale:**
- BEAM processes are cheap enough (millions possible)
- Idle timeout ends a future (a settled future exits after 5 minutes without a message)
- Isolation (future crash doesn't affect actors)
- Simple implementation (state machine via receive loop)

**Status:** Accepted

### ADR-4: Error Isolation in Actors (Flavors Pattern)

**Context:** Should actor crashes propagate to caller?

**Decision:** For a synchronous send, the actor catches the error and returns it to the caller; for a `!` cast there is no caller, so the error terminates the actor (ADR 0134)

**Rationale:**
- Prevents cascading failures
- Caller chooses whether to crash or handle error
- Preserves actor state across errors
- Matches Flavors' successful approach

**Status:** Accepted

### ADR-5: Process-Marker Instance Tracking (amended by ADR 0150; first ETS-based)

**Context:** Need to implement `Class allInstances` for introspection

**Decision:** Each actor's `init/1` writes a `'$beamtalk_actor'` marker (the class) and a start time into its own process dictionary, and `allInstances` and the other readers enumerate actors by scanning processes for the marker (`beamtalk_actor_scan`). This replaces the original ETS table with process monitors (an `ordered_set` keyed `{Class, Pid}` since BT-4842), which put two registrations on every actor start (ADR 0150, option D, no table).

**Alternatives Considered:**
- Global heap scan: Impossible on BEAM (per-process heaps)
- Manual registration: Requires discipline, error-prone
- ETS table with process monitors (the original decision): a synchronous registration on every start, which dominated start cost under load (ADR 0150)

**Rationale:**
- No cost on the start path, and nothing to clean up when an actor dies
- A scan costs about 1.3 µs per process, paid only by the reader (ADR 0150)
- More efficient than Smalltalk's heap scan for large systems

**Status:** Accepted

### ADR-6: Pragmatic Hybrid Object Model

**Context:** How to map Smalltalk's object model to BEAM?

**Decision:** Embrace BEAM's actor model, reify what's natural, document limitations

**Alternatives Considered:**
- Meta-circular interpreter: Full Smalltalk semantics but 10-100x slower
- Dual-mode execution: Complex to maintain two implementations
- CPS transformation: 2-5x slower, complex debugging

**Rationale:**
- Performance critical for agent systems (millions of actors)
- BEAM processes ≈ Smalltalk objects (identity, state, behavior)
- Most Smalltalk features map cleanly (classes, methods, blocks, dispatch)
- Accept limitations (`thisContext`, `become:`) for performance
- Matches Gleam and LFE Flavors' successful approaches

**Status:** Implemented (see [ADR 0005](ADR/0005-beam-object-model-pragmatic-hybrid.md))

### ADR-7: Compiler as Language Service

**Context:** How to architect compiler for IDE integration?

**Decision:** TypeScript approach - compiler IS the language service, not separate

**Rationale:**
- Single code path for compilation and IDE queries
- Incremental parsing and caching built-in from day one
- Error recovery is mandatory, not optional
- Query-based architecture (Salsa-style) is not implemented; the language service uses per-file caching
- Sub-100ms response times feasible

**Status:** Accepted (see Principle 13 in beamtalk-principles.md)

---

## Summary

This DDD model provides:

1. **Strategic Clarity:** Core vs. supporting domains, bounded contexts, context map
2. **Ubiquitous Language:** Shared vocabulary across team, code, and docs
3. **Domain Models:** Aggregates, entities, value objects, services per context
4. **Event-Driven Integration:** Domain events for loose coupling
5. **Architectural Decisions:** Rationale for key design choices

**Key Insights:**

- **Live Programming** is the core differentiator (not just compilation)
- **Actor System** bridges Smalltalk objects and BEAM processes elegantly
- **Futures/Concurrency** are an FFI-only library; message sends are synchronous by default
- **Object System** provides Smalltalk semantics on BEAM primitives
- **Hot Reload** leverages BEAM's native code upgrade capabilities
- **Two subsystems** (Rust compiler + Erlang runtime) with clear boundaries
- **Flavors patterns** (two modules, error isolation, object records) proven successful

**Next Steps:**

1. Map existing code to bounded contexts (identify misalignments)
2. Establish context integration tests (validate anti-corruption layers)
3. Define domain events schema (enable event sourcing/auditing)
4. Document aggregate invariants in code (runtime assertions)
5. Refine ubiquitous language (update team communication)

---

## References

- [Domain-Driven Design](https://www.domainlanguage.com/ddd/) - Eric Evans
- [Implementing Domain-Driven Design](https://vaughnvernon.com/) - Vaughn Vernon
- [Beamtalk Architecture](beamtalk-architecture.md) - Technical details
- [Beamtalk Object Model (ADR 0005)](ADR/0005-beam-object-model-pragmatic-hybrid.md) - Smalltalk → BEAM mapping
- [Beamtalk Principles](beamtalk-principles.md) - Core design philosophy
- [LFE Flavors](https://github.com/rvirding/flavors) - OOP on BEAM reference implementation
