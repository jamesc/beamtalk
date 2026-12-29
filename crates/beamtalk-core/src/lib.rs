// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beamtalk compiler core.
//!
//! This crate contains the core compiler functionality:
//! - Lexical analysis (tokenization)
//! - Parsing (AST construction)
//! - Semantic analysis (type checking, name resolution)
//!
//! Code generation (Core Erlang output) lives in the standalone
//! `beamtalk-codegen` crate (ADR 0117 step 5), which depends on
//! this crate's Compilation context, never the reverse.
//!
//! The compiler is designed as a language service, prioritizing
//! IDE responsiveness over batch compilation speed.

#![doc = include_str!("../../../README.md")]

// This module is `pub`, not `pub(crate)` (ADR 0117 Decision step 5): the
// Language Service context (the standalone `beamtalk-language-service`
// crate) reaches `is_announce_selector` as the shared-leaf fact both it and
// this crate's `semantic_analysis` must agree on (see this module's own doc
// comment). It is a public-shaped leaf beneath two DDD contexts, only one of
// which lives inside this crate, so the other needs genuine `pub`
// visibility to reach it.
/// The sends that say how an actor's message is sent, `(self after: ms) look`
/// (ADR 0172): recognised here for the type checker, the validators and codegen.
pub mod actor_send_forms;
pub mod announce_selectors;
pub mod ast;
// This module is `pub`, not `pub(crate)`: `for_each_expr_seq` is used by the
// standalone `beamtalk-lint` crate (ADR 0117 Decision step 2).
pub mod ast_walker;
// `pub`: the one place the `_build/` layout is spelled; reached by the CLI,
// compiler port, LSP, MCP and `beamtalk-project` (BT-4884).
pub mod build_layout;
// `pub`: both readers of the build worker's output check its version here, the
// one of the specs in this crate and the one of the compile in the CLI (BT-7337).
pub mod build_worker_protocol;
pub mod compilation;
pub mod construct_descriptors;
pub mod doc_extract;
// Shared leaf: curated Erlang export/arity table read by the `arity_mismatch`
// lint and by `beamtalk-language-service` `Erlang <module>` completions (BT-4371).
pub mod ffi_exports;
// This module is `pub`, not `pub(crate)` (ADR 0117 Decision step 5) — same
// rationale as `announce_selectors` above; `erlang_module_of_receiver` is
// reached from `beamtalk-language-service`'s `queries::ffi_sites_query`.
pub mod ffi_receiver;
pub mod ffi_type_specs;
pub mod file_walker;
pub mod install_modules;
pub mod method_source_parse;
// This module is `pub`, not `pub(crate)` (ADR 0117 Decision step 5) — same
// rationale as `announce_selectors` above; `selector_span` is reached from
// `beamtalk-language-service`'s `queries` module.
pub mod method_source_walker;
pub mod near_miss_divider;
pub(crate) mod otp_layout;
pub mod statement_texts;
// This module is `pub`, not `pub(crate)`: `absolutize` is the shared leaf
// both this crate's `ffi_type_specs::find_runtime_dir_with_layout` and
// `beamtalk-cli`'s `release::assembly::absolutize` build on (BT-3624; see
// this module's own doc comment).
pub mod package_owner;
pub mod paths;
pub mod semantic_analysis;
pub mod source_analysis;
pub mod span;
// This module is `pub`, not `pub(crate)` (ADR 0117 Decision step 5): the
// standalone `beamtalk-codegen` crate's `core_erlang` reaches
// `is_exception_selector`/`is_conditional_selector` to decide state-threading
// codegen for exception handlers and conditionals.
pub mod state_threading_selectors;
pub mod synthetic_selectors;
pub mod test_helpers;
pub mod tool_expr;
pub mod unparse;

/// Re-export commonly used types.
///
/// Does not re-export `Completion`, `CompletionKind`, `HoverInfo`,
/// `LanguageService`, `Location`, `Position`, `ProjectIndex`, or
/// `SimpleLanguageService`: those live in the standalone
/// `beamtalk-language-service` crate, which this crate cannot depend on
/// without creating a cycle (Language Service depends on Compilation, never
/// the reverse). Callers that want them import directly from
/// `beamtalk_language_service::{...}`.
pub mod prelude {
    pub use crate::ast::{
        ClassDefinition, DeclaredKeyword, Expression, Identifier, Literal, MethodDefinition,
        Module, StateDeclaration, TypeAnnotation,
    };
    pub use crate::source_analysis::Span;
}

/// Compiler options controlling semantic analysis and code generation.
///
/// These flags control how the compiler handles stdlib-specific features
/// like `@primitive` pragmas (ADR 0007) and workspace bindings (ADR 0010).
#[derive(Debug, Clone, Default)]
#[allow(clippy::struct_excessive_bools)] // Config struct — bools are appropriate here
pub struct CompilerOptions {
    /// When true, the module being compiled is part of the standard library.
    /// Enables `@primitive` pragmas without warnings.
    pub stdlib_mode: bool,

    /// When true, allows `@primitive` pragmas in non-stdlib code.
    /// Emits a warning instead of an error.
    pub allow_primitives: bool,

    /// When true, suppress warning diagnostics during compilation.
    /// Useful for test fixtures that intentionally trigger warnings.
    pub suppress_warnings: bool,

    /// When true, treat warnings and hints as errors — compilation fails if any are emitted.
    pub warnings_as_errors: bool,

    /// When true, skip the effect-free lint check on `module.expressions`.
    ///
    /// Set this for bootstrap-test compilation, where top-level expressions are
    /// intentional test assertions (paired with `// =>` comments) rather than
    /// accidentally discarded values. Defaults to false so the REPL and normal
    /// `beamtalk build` / `beamtalk lint` paths all get the check.
    pub skip_module_expression_lint: bool,

    /// When true, the generated code is what a release ships: it leaves out the
    /// development check of constructors that run in the caller (ADR 0167 §4).
    /// It does not change the options of the BEAM compile, which runs all of
    /// `erlc`'s optimisation passes in every build (BT-7052). Set by
    /// `--optimize` and by the commands that produce a deliverable (`beamtalk
    /// release`, `beamtalk escript`). It is part of the build provenance stamp,
    /// so switching it rebuilds once.
    pub optimize_beam: bool,

    /// The package name of the module being compiled (ADR 0071).
    ///
    /// Threaded into semantic analysis via `AnalysisContext::with_options` to
    /// set the `package` field on `ClassInfo` entries built from AST source.
    /// `None` for REPL sessions and contexts where no package is active.
    pub current_package: Option<String>,

    /// Whether the file is a test source of its package, i.e. lies in the
    /// package's `test/` folder ([`ffi_type_specs::is_project_test_file`]).
    /// Nothing outside the package can use what it declares, so its
    /// signatures may name `internal` classes (no E0402, BT-7390). Set per
    /// file, not per package. Defaults to false.
    pub is_test_source: bool,

    /// How complete the cross-file knowledge injected into analysis is
    /// (ADR 0100 Rule 2 sequencing guard).
    ///
    /// Defaults to [`semantic_analysis::KnowledgeScope::ModuleOnly`]. Set to
    /// `ProjectComplete` only by orchestrators that walked the entire project
    /// (CLI build Pass 1, lint with a package root, the LSP after workspace
    /// preload) so the receiver-knowledge classifier can distinguish
    /// "parent missing because single-file analysis" from "parent missing
    /// because genuinely unresolved".
    pub knowledge_scope: semantic_analysis::KnowledgeScope,

    /// Erlang modules the `unresolved_ffi` check treats as known (BT-4022,
    /// BT-4724).
    ///
    /// Threaded into semantic analysis via `AnalysisContext::with_options`.
    /// Every surface populates this from the single source of truth,
    /// [`ffi_type_specs::collect_known_erlang_modules`]: every module of the
    /// installed OTP (from the one shared `erl` probe), the runtime's bundled
    /// applications, the package's compiled dependency ebin dirs and its own
    /// `native/*.erl` sources. The default has the check *disabled* — callers
    /// with no project or OTP on disk (REPL sessions, single-expression
    /// compiles) emit no unresolved-module warnings rather than false
    /// positives.
    pub known_erlang_modules: ffi_type_specs::KnownErlangModules,

    /// Package names a `pkg@Class` qualifier may name (ADR 0070 Phase 2):
    /// the package's declared dependencies, the package itself and the
    /// stdlib — see [`semantic_analysis::known_qualifier_packages`]. `None`
    /// (single files, manifest-less directories, an unreadable manifest)
    /// skips the check, since no package set exists to check against.
    pub known_packages: Option<std::collections::HashSet<String>>,

    /// The classes a workspace has loaded, each with its superclass, for a
    /// compile whose result is loaded into that workspace. A superclass that
    /// is neither here nor in the class hierarchy is reported as not loaded
    /// (BT-7127), also when a file of the project declares it. `None` for
    /// every other compile.
    pub loaded_superclasses: Option<std::collections::HashMap<String, String>>,
}
