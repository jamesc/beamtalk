// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Code generation driver — the entry points that turn a [`Module`] into
//! Core Erlang source text.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! [`generate_module`] and [`generate_module_with_warnings`] (the
//! analysis-to-codegen handoff decision tree) drive a single module's
//! generation; [`generate`] is the default-options convenience wrapper. The
//! two [`CoreErlangGenerator`]-associated helpers only the driver calls
//! (`compute_direct_call_eligible`, `is_actor_class`) live here too.

use crate::core_erlang::generator::CoreErlangGenerator;
use crate::core_erlang::refusal::Refused;
use crate::core_erlang::source_text::SourceText;
use crate::core_erlang::{
    CodeGenError, CodegenOptions, DirectCallClassInfo, DirectCallTable, GeneratedModule, Result,
};
use crate::core_erlang::{guard_returns, guard_types, later_sends};
use beamtalk_cerl_doc::Document;
use beamtalk_core::ast::{Module, normalize};
use beamtalk_core::semantic_analysis::flattened_hierarchy::{FlattenSpec, flattened_hierarchy_of};
use beamtalk_core::semantic_analysis::trait_expansion::stdlib_uses_of;
use beamtalk_core::semantic_analysis::{AnalysedModule, AnalysisResult};
use beamtalk_core::source_analysis::{Diagnostic, Span};
use ecow::EcoString;
use std::borrow::Cow;

/// Generates Core Erlang code from a Beamtalk module.
///
/// This is the main entry point for code generation. It transforms
/// the parsed AST into Core Erlang text that can be compiled by `erlc`.
///
/// # Value Types vs Actors
///
/// Routes to different code generators based on class hierarchy:
/// - **Actor subclasses** → `generate_actor_module` (`gen_server` with mailbox)
/// - **Object subclasses** → `generate_value_type_module` (plain Erlang maps)
///
/// # Errors
///
/// Returns [`CodeGenError`] if:
/// - The module uses unsupported features
/// - Code generation encounters an internal error
/// - Formatting fails
///
/// # Example
///
/// ```no_run
/// use beamtalk_codegen::core_erlang::{CodegenOptions, generate_module};
/// use beamtalk_core::ast::Module;
/// # use beamtalk_core::source_analysis::Span;
///
/// # let module = Module::new(Vec::new(), Span::new(0, 0));
/// let core_erlang = generate_module(&module, CodegenOptions::new("counter"))?;
/// println!("{}", core_erlang);
/// # Ok::<(), beamtalk_codegen::core_erlang::CodeGenError>(())
/// ```
pub fn generate_module(module: &Module, options: CodegenOptions) -> Result<String> {
    generate_module_with_warnings(module, options).map(|m| m.code)
}

/// Generates Core Erlang for a module, returning the code and only the
/// `ThreadedIr` verifier diagnostics (ADR 0111 amendment, BT-3724).
///
/// The production entry point for drivers that must surface a codegen-internal
/// invariant violation to the user without also surfacing every other codegen
/// warning ([`GeneratedModule::into_code_and_verifier_diagnostics`]). The
/// diagnostics are warnings: generation still succeeds with the generator's
/// (unverified) output.
///
/// # Errors
///
/// Same as [`generate_module_with_warnings`].
pub fn generate_module_surfacing_verifier(
    module: &Module,
    options: CodegenOptions,
) -> Result<(String, Vec<beamtalk_core::source_analysis::Diagnostic>)> {
    generate_module_with_warnings(module, options)
        .map(GeneratedModule::into_code_and_verifier_diagnostics)
}

/// Generates Core Erlang for a module, returning the code and any diagnostic warnings.
///
/// Like [`generate_module`] but also returns warnings emitted during generation.
/// Use this when you need to surface warnings (e.g., for IDE diagnostics or compiler output).
///
/// # Errors
///
/// Returns [`CodeGenError`] if:
/// - The module uses unsupported features
/// - Code generation encounters an internal error
/// - Formatting fails
/// - A class defines the same method twice (BT-4811)
pub fn generate_module_with_warnings(
    module: &Module,
    options: CodegenOptions,
) -> Result<GeneratedModule> {
    let (canonical, peeled_parens) = canonical_module(module)?;
    generate_prepared(canonical, peeled_parens, None, options, false)
        .map_err(|refused| refused.error)
}

/// Generates Core Erlang for the module a driver's
/// [`analyse_full`](beamtalk_core::semantic_analysis::analyse_full) prepared
/// (BT-6043), consuming its hierarchy, semantic facts, type map and inferred
/// return types instead of re-deriving them.
///
/// **Hand-off contract:** the caller has already run
/// [`lower_analysed_module_for_codegen`](beamtalk_core::semantic_analysis::lower_analysed_module_for_codegen)
/// on `analysed`. Its tree is already folded, flattened and peeled, so this
/// does none of that again (only the duplicate-method and foreign-extension
/// checks, which are about the tree's content, not its preparation). See
/// [`lower_for_generation`] for the one case that still re-prepares it.
///
/// # Errors
///
/// Same as [`generate_module_with_warnings`].
pub fn generate_analysed_module_with_warnings(
    analysed: AnalysedModule,
    options: CodegenOptions,
) -> Result<GeneratedModule> {
    generate_analysed(analysed, options, false).map_err(|refused| refused.error)
}

/// With `refusals_only`, the code is empty: see [`refusal_of_analysed_module`].
fn generate_analysed(
    analysed: AnalysedModule,
    options: CodegenOptions,
    refusals_only: bool,
) -> std::result::Result<GeneratedModule, Box<Refused>> {
    let AnalysedModule {
        module,
        peeled_parens,
        stdlib_protocol_uses,
        result,
    } = analysed;
    check_no_foreign_standalone_methods(&module)?;
    check_no_duplicate_methods(&module)?;
    generate_prepared(
        Cow::Owned(module),
        peeled_parens,
        Some((stdlib_protocol_uses, result)),
        options,
        refusals_only,
    )
}

/// What code generation refuses in an analysed module, as a diagnostic at the
/// place of the mistake; `None` when a build generates the module.
///
/// It runs [`generate_analysed_module_with_warnings`], the same lowering with
/// the same hand-off contract, without the parts that cannot refuse: the class
/// registration, the reflection metadata and the text of the module.
///
/// The diagnostic's [`provision`](Diagnostic::provision) names the protocol whose
/// file its span lies in, when the method comes from one.
#[must_use]
pub fn refusal_of_analysed_module(
    analysed: AnalysedModule,
    options: CodegenOptions,
) -> Option<Diagnostic> {
    let class_name = analysed.module.classes.first().map(|c| c.name.span);
    let refused = generate_analysed(analysed, options, true).err()?;
    Some(refused.into_diagnostic(class_name))
}

/// [`generate_analysed_module_with_warnings`], returning the code only.
///
/// # Errors
///
/// Same as [`generate_module_with_warnings`].
pub fn generate_analysed_module(
    analysed: AnalysedModule,
    options: CodegenOptions,
) -> Result<String> {
    generate_analysed_module_with_warnings(analysed, options).map(|m| m.code)
}

/// [`generate_module_surfacing_verifier`] for an analysed module.
///
/// # Errors
///
/// Same as [`generate_module_with_warnings`].
pub fn generate_analysed_module_surfacing_verifier(
    analysed: AnalysedModule,
    options: CodegenOptions,
) -> Result<(String, Vec<beamtalk_core::source_analysis::Diagnostic>)> {
    generate_analysed_module_with_warnings(analysed, options)
        .map(GeneratedModule::into_code_and_verifier_diagnostics)
}

/// What a driver's analysis hands codegen besides the prepared tree.
type AnalysisHandOff = (
    beamtalk_core::semantic_analysis::trait_expansion::StdlibUses,
    AnalysisResult,
);

/// Generation proper, over a canonical (folded, flattened-or-about-to-be,
/// peeled) module and the analysis handed off with it, if any.
fn generate_prepared(
    canonical: Cow<'_, Module>,
    peeled_parens: normalize::PeeledParens,
    analysis: Option<AnalysisHandOff>,
    options: CodegenOptions,
    refusals_only: bool,
) -> std::result::Result<GeneratedModule, Box<Refused>> {
    let mut options = options;
    let mut generator = configured_generator(&canonical, &mut options, peeled_parens);
    generator.refusals_only = refusals_only;
    let AnalysisBasis {
        mut hierarchy,
        analysis_handed_off,
        mut driver_method_return_types,
        protocol_registry,
        analysed_aliases,
        mut self_flattened,
    } = derive_analysis_basis(&canonical, analysis, &mut generator);
    let module: &Module = &canonical;

    // BT-4151: before the pre-loaded entries are folded into `hierarchy`
    // (which keeps one entry per name), record which class names more than
    // one package in scope declares — every cross-file/dependency/ambient
    // declaration plus this unit's own classes. Each producer (batch build,
    // `beamtalk test`, path dependencies, REPL, `compile:source:`) already
    // hands its whole scope in through `with_package`, so the signal
    // needs no per-producer plumbing.
    //
    // The unit's own package is the one its module name encodes (what its
    // `__beamtalk_meta` will carry); `shadowed_class_names_in_scope` (the
    // rule `analyse_full` applies too, BT-4283) also accepts the package
    // analysis stamped on the class. The set goes on `hierarchy` (for the
    // hierarchy's consumers) and the generator (`is_shadowed_class`); both
    // answer through `ShadowedClassNames::is_shadowed`.
    let own_package = generator.own_package_id();
    let shadowed = beamtalk_core::semantic_analysis::shadowed_class_names_in_scope(
        options.package.classes().iter().map(|ci| &**ci),
        module,
        own_package.declaring_package(),
        &hierarchy,
    );
    hierarchy.set_shadowed_class_names(shadowed.clone());
    generator.set_shadowed_class_names(
        shadowed.with(options.unpinned_classes.iter().map(String::as_str)),
    );

    // ADR 0050 Phase 4: inject richer user-class entries from BEAM metadata first,
    // so that add_external_superclasses (which uses contains_key before inserting)
    // does not overwrite BEAM data with partial stubs. Both calls are no-ops for
    // classes the handed-off analysis hierarchy already carries (both calls
    // insert only into vacant entries) — the common case, since a driver that
    // hands off analysis typically fed the same cross-file class metadata to
    // `AnalysisContext::with_package`. `class_superclass_index`
    // is codegen-only and has no `AnalysisContext` counterpart, so it
    // can still add genuinely new stub entries analysis never saw; both calls
    // report whether they did so the lowering step below knows whether the
    // handed-off AST preparation is still trustworthy.
    let added_beam_meta = hierarchy.add_shared_classes(options.package.classes());

    // Backfill missing cross-file superclass stubs (only for classes not
    // already present from build() or BEAM metadata).
    let added_superclasses = hierarchy.add_external_superclasses(&options.class_superclass_index);

    // The hand-off contract: a driver that handed off an `AnalysedModule` has
    // already called `semantic_analysis::lower_analysed_module_for_codegen` on
    // it, so its prepared tree carries the writebacks for the very
    // `class_hierarchy`/`method_return_types` handed off with it. While that
    // hand-off is trustworthy (no cross-file enrichment above added anything
    // analysis's hierarchy didn't have), codegen compiles the tree as it is.
    //
    // What remains of the stale-hand-off branch (BT-6043): the enrichment
    // above adds stub classes (`CodegenOptions::package`, `class_superclass_index`)
    // that exist only in codegen's inputs, never in `AnalysisContext`, so
    // analysis inferred return types against a narrower hierarchy than
    // generation sees. In that case `lower_for_generation` re-infers over the
    // owned prepared tree and rewrites the driver's writebacks. Making
    // those stubs an analysis input would change what analysis infers, and so
    // its diagnostics, on every surface; this issue only moves tree ownership.
    // The self-sufficient path (no analysis at all) takes the same branch.
    let lowered = lower_for_generation(
        canonical,
        &mut generator,
        &hierarchy,
        analysis_handed_off && !added_beam_meta && !added_superclasses,
        driver_method_return_types.take(),
        self_flattened.take(),
        KnownTypes {
            native: options.native_type_registry.clone(),
            protocols: protocol_registry.clone(),
            aliases: analysed_aliases,
        },
    );
    let module: &Module = &lowered;

    // Build the alias registry once, merging this module's own
    // `type_aliases` with any pre-loaded aliases from other modules in the
    // same compilation unit, so a cross-module alias reference resolves to
    // a `user_type` reference instead of falling through to `any()` in
    // generated `-spec`/`-type` attributes.
    generator.alias_registry =
        beamtalk_core::semantic_analysis::alias_registry::AliasRegistry::from_module_declarations_with_shared_pre_loaded(
            module,
            options.package.aliases(),
        );

    // ADR 0065: Set Server subclass flag for handle_info codegen dispatch.
    if let Some(class) = module.classes.first() {
        generator.is_server_subclass = hierarchy.is_server_subclass(&class.name.name);
    }

    // Stash the hierarchy for use by actor callback generation
    // (auto-chained initialize dispatch in handle_continue and inherited
    // typed-no-default field validation).
    generator.class_hierarchy = Some(hierarchy.clone());
    // Stashed first: the direct-call table is answered lazily per class from it
    // (BT-4690).
    // Pre-compute direct-call eligible class methods from the hierarchy.
    // A class method that its class defines and that runs in the caller
    // (ADR 0142 §2) can be called directly (bypassing gen_server dispatch):
    // a class has no state of its own (ADR 0153).
    generator.set_direct_call_eligible(&hierarchy, module);

    // BT-4486/BT-4630: protocol conformers are computed lazily per protocol
    // from this registry and the hierarchy.
    generator.protocol_registry = protocol_registry;

    // BT-4232: codegen matches send operands directly, without peeling, so the
    // module it generates from must be canonical. Test builds check it here,
    // after every rewrite above (flattening, writebacks), so a path that
    // skips `ast::normalize` fails the codegen tests.
    #[cfg(test)]
    beamtalk_core::ast::normalize::assert_operands_normalised(
        module,
        "generate_module_with_warnings",
    );

    // ADR 0172: `(self after: ms) look` is one call of the runtime. Rewritten
    // on a clone too, before the guard-style returns below, so that a guard
    // around one is still seen.
    let mut written_bodies = std::collections::HashMap::new();
    let later_rewritten_storage;
    let module: &Module = if later_sends::has_later_sends(module, &hierarchy) {
        let mut owned = module.clone();
        written_bodies = later_sends::rewrite_later_sends(&mut owned, &hierarchy);
        generator.semantic_facts = beamtalk_core::semantic_analysis::compute_semantic_facts(&owned);
        later_rewritten_storage = owned;
        &later_rewritten_storage
    } else {
        module
    };

    // BT-4415: compile guard-style early returns (`c ifTrue: [^v]. rest`)
    // as direct returns, on a clone, after every rewrite above. The tree
    // changed, so the facts derived from it are recomputed over the clone;
    // reflected method source keeps the bodies as written.
    let guard_rewritten_storage;
    let guard_types = guard_types::GuardTypes {
        type_map: &generator.type_map,
        hierarchy: &hierarchy,
        inferred_returns: &generator.method_return_types_written_back,
    };
    let module: &Module = if guard_returns::has_guard_returns(module, guard_types) {
        let mut owned = module.clone();
        generator.guard_rewrite = guard_returns::rewrite_guard_returns(&mut owned, guard_types);
        generator.semantic_facts = beamtalk_core::semantic_analysis::compute_semantic_facts(&owned);
        guard_rewritten_storage = owned;
        &guard_rewritten_storage
    } else {
        module
    };

    // The body from before the first rewrite is the one that was written.
    generator.guard_rewrite.bodies.extend(written_bodies);

    // Route based on whether class is actor or value type
    let doc = if CoreErlangGenerator::is_actor_class(module, &hierarchy) {
        generator.generate_actor_module(module)
    } else {
        generator.generate_value_type_module(module)
    }
    .map_err(|error| generator.refused(error, module))?;

    Ok(finish_generation(
        generator,
        &doc,
        module.span,
        options.inject_verifier_violation,
    )?)
}

/// Canonicalises the module the self-sufficient path compiles (borrowing it
/// when nothing needs changing) and answers the operand parentheses it peeled.
///
/// BT-4059: codegen compiles the canonical tree, with redundant
/// send-operand parentheses stripped (`ast::normalize`), so `(e) foo`
/// compiles exactly like `e foo`. A driver that hands off an
/// [`AnalysedModule`] never reaches this function: `analyse_full` already
/// folded, flattened and peeled its tree and recorded what it removed
/// (BT-6043). Here the tree is peeled on a clone, before semantic facts and
/// the hierarchy are derived from it, and only when there is something to
/// strip. The removed wrappers are recorded on the generator, so reflected
/// method source keeps them as written.
///
/// BT-4721: a file is one compilation unit for its class. Front-end drivers
/// fold same-file extensions before analysis; this keeps ad-hoc callers
/// (unit tests, tools that parse and generate directly) on the same single
/// fold rather than a second representation.
///
/// ADR 0152: after the fold, any standalone `X >> m` left in
/// `method_definitions` targets a class this module does not declare, and
/// codegen has no lowering for it (cross-file extension methods were
/// removed). That is an error here, not a silent drop: the front ends reject
/// it with a diagnostic first, so a module that reaches codegen with one has
/// skipped them.
fn canonical_module(module: &Module) -> Result<(Cow<'_, Module>, normalize::PeeledParens)> {
    let mut canonical: Cow<'_, Module> = Cow::Borrowed(module);
    if module
        .method_definitions
        .iter()
        .any(|md| beamtalk_core::compilation::is_same_file_extension(module, &md.class_name.name))
    {
        let mut owned = module.clone();
        // Fold diagnostics are the front end's to report; codegen only needs the tree.
        let _ = beamtalk_core::compilation::fold_same_file_extensions(&mut owned);
        canonical = Cow::Owned(owned);
    }
    check_no_foreign_standalone_methods(&canonical)?;
    check_no_duplicate_methods(&canonical)?;
    Ok(match canonical {
        Cow::Borrowed(module) => {
            let (normalised, peeled_parens) = normalize::NormalisedModule::recording(module);
            (normalised.into_cow(), peeled_parens)
        }
        Cow::Owned(mut owned) => {
            let peeled_parens = normalize::peel_operand_parens_recording(&mut owned);
            (Cow::Owned(owned), peeled_parens)
        }
    })
}

/// A generator carrying every option [`generate_module_with_warnings`]
/// plumbs through, so the rest of the driver reads only the generator.
/// Takes the owned option fields (`bindings`, `source_text`, …) out of
/// `options`; the ones later phases still read are left in place.
fn configured_generator(
    module: &Module,
    options: &mut CodegenOptions,
    peeled_parens: normalize::PeeledParens,
) -> CoreErlangGenerator {
    let mut generator = if let Some(bindings) = options.bindings.take() {
        CoreErlangGenerator::with_bindings(&options.module_name, bindings)
    } else {
        CoreErlangGenerator::new(&options.module_name)
    };
    generator.peeled_parens = peeled_parens;
    generator.current_pipeline_sends = module.pipeline_sends.clone();
    generator.current_literal_comments = module.literal_comments.clone();
    generator.source_text = options.source_text.take().map(SourceText::new);
    generator.set_stdlib_mode(options.stdlib_mode);
    generator.constructor_check = options.constructor_check;
    generator.unsettled_classes = std::mem::take(&mut options.unsettled_classes);
    generator
        .protocol_sources
        .clone_from(options.package.protocol_sources());
    generator.local_protocol_names = module
        .protocols
        .iter()
        .map(|p| p.name.name.clone())
        .collect();
    generator.set_class_module_index(std::mem::take(&mut options.class_module_index));
    // BT-4200: the unit's own class lives in the unit's own module, whatever
    // the (possibly stale) index says.
    if let Some(class) = module.classes.first() {
        generator.register_own_class_module(&class.name.name);
    }
    generator.source_path = options.source_path.take();
    generator.package_root = options.package_root.take();
    generator
        .native_type_registry
        .clone_from(&options.native_type_registry);
    // ADR 0098 Phase 3: bake the producing-toolchain identity into `__beamtalk_meta`.
    generator.beamtalk_version = options.beamtalk_version.take().map(EcoString::from);
    generator.otp_release = options.otp_release.take().map(EcoString::from);
    // Override codegen diagnostics flag if explicitly set in options.
    if let Some(enabled) = options.codegen_diagnostics {
        generator.codegen_diagnostics_enabled = enabled;
    }
    generator
}

/// What the analysis phase hands the rest of generation.
struct AnalysisBasis {
    hierarchy: beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
    /// Whether the driver's `AnalysisResult` was consumed (rather than
    /// re-derived here).
    analysis_handed_off: bool,
    /// The driver's inferred method return types (hand-off path only).
    driver_method_return_types: Option<
        std::collections::HashMap<
            beamtalk_core::semantic_analysis::MethodReturnKey,
            beamtalk_core::semantic_analysis::InferredType,
        >,
    >,
    protocol_registry: Option<
        std::sync::Arc<beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry>,
    >,
    /// The aliases as the analysis resolved them (hand-off path only).
    analysed_aliases:
        Option<std::sync::Arc<beamtalk_core::semantic_analysis::alias_registry::AliasRegistry>>,
    /// The `uses:`-flattened clone of the module (self-sufficient path only).
    self_flattened: Option<Module>,
}

/// The analysis phase: consume the driver's analysis, or derive the semantic
/// facts and class hierarchy here (self-sufficient codegen).
fn derive_analysis_basis(
    module: &Module,
    analysis: Option<AnalysisHandOff>,
    generator: &mut CoreErlangGenerator,
) -> AnalysisBasis {
    // Consume the driver's already-computed analysis when supplied
    // (`generate_analysed_module`) instead of re-deriving semantic facts,
    // the class hierarchy, and inferred method return types from scratch —
    // eliminating a second full type-checking pass per compiled module. `None`
    // preserves the previous self-sufficient behaviour for callers that don't
    // run analysis separately (unit tests, ad-hoc codegen).
    // Self-sufficient path only: the `uses:`-flattened clone of `module` (so
    // return-type inference below sees flattened provisions) and its origins.
    let mut self_flattened: Option<Module> = None;
    let mut protocol_registry = None;
    let mut analysed_aliases = None;
    let (hierarchy, analysis_handed_off, driver_method_return_types) =
        if let Some((stdlib_protocol_uses, analysis)) = analysis {
            protocol_registry = Some(std::sync::Arc::new(analysis.protocol_registry));
            analysed_aliases = Some(std::sync::Arc::new(analysis.alias_registry));
            generator.set_stdlib_protocol_uses(stdlib_protocol_uses);
            generator.semantic_facts = analysis.semantic_facts;
            // Carry the driver's already-computed `TypeMap` through
            // for `recv_type` projection. May be superseded below if this
            // generation's own cross-file enrichment invalidates the
            // hand-off and forces a fuller re-inference pass.
            generator.type_map = analysis.type_map;
            (
                analysis.class_hierarchy,
                true,
                Some(analysis.method_return_types),
            )
        } else {
            // ADR 0127 §3 (BT-3590): flatten `uses:` before computing
            // semantic facts or building the hierarchy here. Unlike the
            // `Some(analysis)` branch above (whose `hierarchy` *and*
            // `semantic_facts` both already reflect `analyse_full`'s own
            // flattened clone — `compute_semantic_facts` runs there only
            // after that clone's flattening reassigns `module`, per
            // `analyse_full`'s Phase -1), self-sufficient codegen has no
            // other driver flattening this module for it. Both
            // `compute_semantic_facts` and `ClassHierarchy::build` walk
            // `module.classes` directly — never `module.protocols` — so a
            // flattened provision is invisible to *both* unless this
            // module is flattened *before* either call: `SemanticFacts`
            // (state-effect/block-NLR/dispatch-kind classification) would
            // otherwise have no entry for the provision's own body,
            // silently degrading codegen for any flattened provision with
            // a block, loop, or self-send needing state-threading — not
            // just make `hierarchy` blind to it, which is the narrower
            // failure a hierarchy-only fix would have left in place.
            // Diagnostics are surfaced here: this
            // branch only runs when `analyse_full` never ran, so there is no
            // other pipeline to surface an unknown-protocol / provision-
            // conflict error (BT-3626). They are returned as warnings.
            let (flattened, flattened_module) = flattened_hierarchy_of(
                module,
                FlattenSpec {
                    external_protocols: &std::collections::HashMap::new(),
                    package: self_sufficient_package(generator),
                    stdlib_mode: false,
                    peel: true,
                },
            );
            generator
                .codegen_warnings
                .extend(flattened.expansion_diagnostics);
            // BT-3915: which `uses:` lines resolved to the stdlib's own protocols.
            let stdlib_uses = stdlib_uses_of(&flattened.resolved_uses);
            if !stdlib_uses.is_empty() {
                generator.set_stdlib_protocol_uses(stdlib_uses);
            }
            // BT-4059: `module` was peeled at codegen's entry, but the
            // provisions just spliced in were not; what peeling them removed
            // joins the generator's record.
            generator.peeled_parens.extend(flattened.peeled_parens);
            let flattened_module: &Module = match flattened_module {
                Some(owned) => self_flattened.insert(owned),
                None => module,
            };

            // Compute semantic facts before codegen begins.
            generator.semantic_facts =
                beamtalk_core::semantic_analysis::compute_semantic_facts(flattened_module);

            // The hierarchy is built once for the entire generation (ADR 0006),
            // with `MethodInfo::origin` stamped for flattened provisions
            // exactly as `analyse_full` does (BT-3626).
            let hierarchy = flattened.hierarchy;
            (hierarchy, false, None)
        };
    AnalysisBasis {
        hierarchy,
        analysis_handed_off,
        driver_method_return_types,
        protocol_registry,
        analysed_aliases,
        self_flattened,
    }
}

/// What the types of a module are inferred from, besides the class hierarchy.
///
/// The driver's analysis had all of it, so a second inference has to have it too:
/// with less, one class in the image that analysis didn't know made the code of
/// every other class slower (BT-7300).
struct KnownTypes {
    native:
        Option<std::sync::Arc<beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>>,
    protocols: Option<
        std::sync::Arc<beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry>,
    >,
    aliases:
        Option<std::sync::Arc<beamtalk_core::semantic_analysis::alias_registry::AliasRegistry>>,
}

/// The module generation reads: as the driver prepared it when its hand-off
/// is still `trusted_hand_off`, otherwise a clone re-inferred against the
/// (fuller) `hierarchy` with the codegen writebacks applied.
fn lower_for_generation<'m>(
    module: Cow<'m, Module>,
    generator: &mut CoreErlangGenerator,
    hierarchy: &beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
    trusted_hand_off: bool,
    mut driver_method_return_types: Option<
        std::collections::HashMap<
            beamtalk_core::semantic_analysis::MethodReturnKey,
            beamtalk_core::semantic_analysis::InferredType,
        >,
    >,
    mut self_flattened: Option<Module>,
    known: KnownTypes,
) -> Cow<'m, Module> {
    if trusted_hand_off {
        // `module` is used exactly as the driver prepared it (no
        // clone/re-infer below), so the driver's own `method_return_types`
        // map is precisely "which methods did inference write a return type
        // into" for *this* `module` — record it for `extract_method_source`
        // to strip before baking image-resident `__source__` text. `.take()`
        // rather than `.clone()`: `driver_method_return_types` is only read
        // again in the `else` arm below, which this branch never executes.
        generator.method_return_types_written_back =
            driver_method_return_types.take().unwrap_or_default();
        module
    } else {
        // Either way `module_owned` is already flattened: on the
        // self-sufficient path it starts from the flattened clone, so
        // `infer_types_and_returns` below sees flattened provisions
        // (BT-3626); a stale hand-off's module was flattened by the driver's
        // `lower_analysed_module_for_codegen`. So only the writebacks run
        // below — flattening it again here, without the analysis's carried
        // protocols and package, would re-resolve its still-present `uses:`
        // lines differently (a package's own `Comparable` falling back to the
        // stdlib's) and splice in provisions analysis never saw (BT-3915).
        let mut module_owned = self_flattened.take().unwrap_or_else(|| module.into_owned());
        // A driver that handed off `AnalysisResult` already wrote its
        // (narrower-hierarchy) inference into `module_owned` before we got
        // here — but `added_beam_meta`/`added_superclasses` just proved that
        // hand-off stale. Undo exactly those driver-written entries before
        // re-inferring: both `infer_method_return_types` (via
        // `resolve_self_delegate_return_type`, which trusts an
        // already-populated `return_type` as a declared annotation) and
        // `apply_return_type_writeback_from_map` only fill in a `None`
        // `return_type`, so without this the "fuller hierarchy" recompute
        // below would silently be a no-op for every method the driver's
        // pass already answered. `written_by` only ever contains
        // inference-derived keys, so this can never clear a genuine user
        // annotation (see `clear_return_type_writeback_for_keys`'s doc).
        if let Some(written_by) = &driver_method_return_types {
            beamtalk_core::semantic_analysis::clear_return_type_writeback_for_keys(
                &mut module_owned,
                written_by,
            );
        }
        // ADR 0115 Phase 2 spike §1d: `infer_types_and_returns_with_registries`
        // returns both `TypeMap` and `method_return_types` from the same
        // single `TypeChecker` pass `infer_method_return_types` already ran
        // — zero extra inference. Refreshes `generator.type_map` for this
        // (possibly fuller, re-inferred) hierarchy, superseding whatever the
        // `Some(analysis)` branch above set from the driver's now-stale
        // hand-off.
        let (type_map, method_return_types) =
            beamtalk_core::semantic_analysis::type_checker::infer_types_and_returns_with_registries(
                &module_owned,
                hierarchy,
                known.native,
                known.protocols,
                known.aliases,
            );
        generator.type_map = type_map;
        beamtalk_core::semantic_analysis::apply_codegen_writebacks(
            &mut module_owned,
            hierarchy,
            &method_return_types,
        );
        // Record which methods *this* (re-)inference wrote a
        // return type into, for `extract_method_source` to strip before
        // emitting image-resident `__source__` text — see the field's doc.
        generator.method_return_types_written_back = method_return_types;
        Cow::Owned(module_owned)
    }
}

/// The checks and bookkeeping after the module document is generated: the
/// guard-rewrite invariants, synced-call finish, the optional verifier hook
/// and (debug builds) the operand-order check.
fn finish_generation(
    mut generator: CoreErlangGenerator,
    doc: &Document<'_>,
    module_span: Span,
    inject_verifier_violation: bool,
) -> Result<GeneratedModule> {
    // BT-4415: a rewritten guard whose receiver no conditional decided
    // through `guard_condition_doc` would send a non-Boolean receiver
    // `ifTrue:ifFalse:` in place of the guard's own selector. A wrong
    // compile is worse than a refused one, so this holds in every build.
    let missed = generator.unconsumed_guard_conditions();
    if !missed.is_empty() {
        return Err(CodeGenError::Internal(format!(
            "BT-4415: guard conditions never decided through \
             `guard_condition_doc` (method, receiver span): {missed:?}"
        )));
    }
    // BT-4452: a guard the rewrite made exact because its receiver is a
    // typed comparison relies on that comparison lowering to a bare BIF,
    // which answers a Boolean; a dispatched one could answer anything.
    let unconfirmed = generator.unconfirmed_boolean_comparisons();
    if !unconfirmed.is_empty() {
        return Err(CodeGenError::Internal(format!(
            "BT-4452: typed guard comparisons not lowered to a bare BIF \
             (method, left operand span): {unconfirmed:?}"
        )));
    }

    // BT-7120: a fact about another class that the runtime isn't told of stays in the code when
    // that class changes, so this holds in every build too.
    let unrecorded = generator.unrecorded_assumptions();
    if !unrecorded.is_empty() {
        return Err(CodeGenError::Internal(format!(
            "BT-7120: the module relies on facts that its `-on_load` doesn't record: {unrecorded:?}"
        )));
    }

    generator.inject_synthetic_verifier_violation(inject_verifier_violation, module_span);
    if generator.refusals_only {
        return Ok(GeneratedModule {
            code: String::new(),
            warnings: Vec::new(),
        });
    }
    let code = doc.to_pretty_string();
    // BT-4591: left-to-right operand evaluation is a checked invariant on the
    // finished text — no list cell or map literal may hold two operands that
    // run code. Debug builds only: it is a codegen-bug backstop that the
    // stdlib / bootstrap corpus (`verify-threaded-ir`) exercises, not
    // something a release compile of user code should pay a scan for.
    if cfg!(debug_assertions) {
        let racing = super::operand_order_check::racing_operand_errors(&code);
        generator.report_threaded_ir_verify_errors(
            &racing,
            "list cell or map literal with operands evaluated out of source order",
            module_span,
        );
    }
    Ok(GeneratedModule {
        code,
        warnings: generator.codegen_warnings,
    })
}

/// The package codegen's own flattening resolves `uses:` as when no
/// `AnalysisResult` supplies one: the stdlib in stdlib mode (which has no
/// compiler-baked stdlib tier to fall back to), otherwise unknown.
fn self_sufficient_package(generator: &CoreErlangGenerator) -> Option<&'static str> {
    generator
        .stdlib_mode()
        .then_some(beamtalk_core::semantic_analysis::stdlib_protocols::STDLIB_PACKAGE)
}

/// Generates Core Erlang code with default module name `bt_module`.
///
/// Convenience wrapper around [`generate_module`] for simple use cases.
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
pub fn generate(module: &Module) -> Result<String> {
    generate_module(module, CodegenOptions::new("bt_module"))
}

impl CoreErlangGenerator {
    /// Starts the module's `direct_call_eligible` table and records the compiled
    /// class's own facts for `__beamtalk_meta/0`.
    fn set_direct_call_eligible(
        &mut self,
        hierarchy: &beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
        module: &Module,
    ) {
        self.direct_call_eligible = DirectCallTable::lazy();
        if let Some(class) = module.classes.first() {
            self.own_stdlib_trait_methods = self.own_stdlib_trait_methods_for(hierarchy, class);
            self.own_overrides_collection_selector =
                self.overrides_collection_selector_for(hierarchy, class);
            self.own_overrides_species_construction =
                self.overrides_species_construction_for(hierarchy, class);
        }
    }

    /// The class's instance-side methods that are provisions of a stdlib
    /// protocol, sorted (BT-3916). Provenance is `MethodInfo::origin` (the
    /// protocol a flattened method came from) joined with
    /// `stdlib_protocol_uses` (which `(class, protocol)` `uses:` lines
    /// resolved to the stdlib's own protocol), the same pair
    /// [`Self::flattened_method_source`] uses, so a package-local trait that
    /// shares a stdlib protocol's name is not mistaken for it.
    fn own_stdlib_trait_methods_for(
        &self,
        hierarchy: &beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
        class: &beamtalk_core::ast::ClassDefinition,
    ) -> Vec<String> {
        let Some(info) = hierarchy.get_class(class.name.name.as_str()) else {
            return Vec::new();
        };
        let mut own: Vec<String> = info
            .methods
            .iter()
            .filter(|m| {
                m.origin.as_ref().is_some_and(|origin| {
                    self.stdlib_protocol_uses
                        .contains(&(class.name.name.clone(), origin.clone()))
                })
            })
            .map(|m| m.selector.to_string())
            .collect();
        own.sort();
        own.dedup();
        own
    }

    /// Whether the class defines, outside the stdlib, a collection message the
    /// stdlib's collection methods run through (BT-3916): an own method, or a
    /// provision of a package-local trait, whose selector is one of
    /// `overridable_collection_selectors`. A provision of a stdlib protocol
    /// (`uses: Enumerable`) is the stdlib's own and does not count, and the
    /// stdlib's own classes record nothing (the runtime ignores their modules).
    fn overrides_collection_selector_for(
        &self,
        hierarchy: &beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
        class: &beamtalk_core::ast::ClassDefinition,
    ) -> bool {
        if self.stdlib_mode() {
            return false;
        }
        let Some(info) = hierarchy.get_class(class.name.name.as_str()) else {
            return false;
        };
        info.methods.iter().any(|m| {
            let stdlib_provision = m.origin.as_ref().is_some_and(|origin| {
                self.stdlib_protocol_uses
                    .contains(&(class.name.name.clone(), origin.clone()))
            });
            !stdlib_provision
                && beamtalk_core::state_threading_selectors::overridable_collection_selectors()
                    .any(|sel| sel == m.selector.as_str())
        })
    }

    /// Whether the class defines, outside the stdlib, a message the stdlib's
    /// `Collection` provisions build their answer with (BT-3951): `species`, or
    /// a class-side `withAll:` (the usual collection constructor). Recorded
    /// apart from `overrides_collection_selector` because it poisons only the
    /// species-dependent selectors (`collect:`, `select:`, `reject:`), and only
    /// when the receiver gets them from `Collection` rather than a trait.
    fn overrides_species_construction_for(
        &self,
        hierarchy: &beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
        class: &beamtalk_core::ast::ClassDefinition,
    ) -> bool {
        if self.stdlib_mode() {
            return false;
        }
        let Some(info) = hierarchy.get_class(class.name.name.as_str()) else {
            return false;
        };
        let class_side = info.class_methods.iter().any(|m| {
            beamtalk_core::state_threading_selectors::species_construction_class_selectors()
                .any(|sel| sel == m.selector.as_str())
        });
        class_side
            || info.methods.iter().any(|m| {
                let stdlib_provision = m.origin.as_ref().is_some_and(|origin| {
                    self.stdlib_protocol_uses
                        .contains(&(class.name.name.clone(), origin.clone()))
                });
                !stdlib_provision
                    && beamtalk_core::state_threading_selectors::species_construction_selectors()
                        .any(|sel| sel == m.selector.as_str())
            })
    }

    /// Computes the classes whose class methods may run in the caller (ADR
    /// 0142 §1), each compiled to a guarded direct call at static call sites
    /// (ADR 0142 §2), for every class of `hierarchy`.
    ///
    /// Only REPL expression codegen, which has no stashed hierarchy to ask
    /// lazily, builds the whole table; module codegen answers per class
    /// through [`Self::direct_call_info`] (BT-4690), so a module's
    /// incremental-build key depends on the classes it names, not on every class.
    ///
    /// Returns a mapping from class name to `DirectCallClassInfo` with the module
    /// name and set of eligible selectors.
    pub(in crate::core_erlang) fn compute_direct_call_eligible(
        hierarchy: &beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
        generator: &CoreErlangGenerator,
    ) -> std::collections::HashMap<String, DirectCallClassInfo> {
        // ADR 0119 Context: this is the only place that iterates *every*
        // hierarchy class unconditionally; the per-class rule is
        // `direct_call_info_for`.
        hierarchy
            .class_names()
            .filter_map(|class_name| {
                Self::direct_call_info_for(hierarchy, generator, class_name)
                    .map(|info| (class_name.to_string(), info))
            })
            .collect()
    }

    /// The direct-call entry for `class_name`, or `None` when it is not eligible.
    ///
    /// Eager tables answer from what they hold; the lazy table of module
    /// codegen computes the entry from `class_hierarchy` on first use and
    /// memoises it. This is the one place a send's target class is classified.
    pub(in crate::core_erlang) fn direct_call_info(
        &self,
        class_name: &str,
    ) -> Option<std::rc::Rc<DirectCallClassInfo>> {
        if let Some(known) = self.direct_call_eligible.known(class_name) {
            return known;
        }
        if !self.direct_call_eligible.is_lazy() {
            return None;
        }
        let hierarchy = self.class_hierarchy.as_ref()?;
        let info = Self::direct_call_info_for(hierarchy, self, class_name).map(std::rc::Rc::new);
        self.direct_call_eligible.remember(class_name, info.clone());
        info
    }

    /// The per-class eligibility rule behind [`Self::direct_call_info`].
    ///
    /// Eligibility is `ClassHierarchy::is_direct_call_eligible` in
    /// `beamtalk-core` (the class defines the method); the class must also have
    /// class methods or a direct constructor.
    fn direct_call_info_for(
        hierarchy: &beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
        generator: &CoreErlangGenerator,
        class_name: &str,
    ) -> Option<DirectCallClassInfo> {
        let class_info = hierarchy.get_class(class_name)?;
        let mut selectors = std::collections::HashSet::new();
        // Skip the method scan (but not the constructor rule below) for
        // method-less classes: a method-less Value still gets a direct `new/0`.
        for method in &class_info.class_methods {
            // ADR 0142 §1: own method. The single rule
            // shared with REPL codegen and the lints.
            if hierarchy.is_direct_call_eligible(class_name, &method.selector) {
                selectors.insert(method.selector.to_string());
            }
        }
        // Keyword constructors share the guarded direct `(ClassRef, args...)`
        // shape, so they join the selector set; `new`/`new:` need
        // arity-specific emission/lookup and travel in dedicated flags instead.
        // A `new:` that a user wrote is a class method like any other.
        let ctors = hierarchy.direct_constructors(class_name);
        if let Some(keyword) = &ctors.keyword {
            selectors.insert(keyword.to_string());
        }
        if selectors.is_empty() && !ctors.new0 && !ctors.new1 {
            return None;
        }
        Some(DirectCallClassInfo {
            module_name: EcoString::from(generator.compiled_module_name(class_name)),
            selectors,
            direct_new0: ctors.new0,
            direct_new1: ctors.new1,
        })
    }

    /// Determines if a class is an actor (process-based) or value type (plain term).
    ///
    /// **Actor classes:** Inherit from Actor or its subclasses. Generate `gen_server` code.
    /// **Value types:** Inherit from Object or Value (but not Actor). Generate plain Erlang
    /// maps/records via `generate_value_type_module`.
    ///
    /// # Implementation Note
    ///
    /// Delegates to `ClassHierarchy::compiles_as_actor` (shared with semantic analysis),
    /// which reads `ClassHierarchy::resolve_class_kind`, the single authority for
    /// actor/value classification (see its doc comment for the walk + default-to-`Object`
    /// policy on a fully-known chain), avoiding a second, independent walk that
    /// consults a hand-maintained list of "known value roots" (`Object`, `Exception`,
    /// `RuntimeError`, ...) that would go stale every time the exception hierarchy
    /// grows. Both `ClassKind::Value` and `ClassKind::Object` route to
    /// `generate_value_type_module` here — the Value/Object distinction only matters for
    /// auto-slot codegen *within* the value-type path, not for actor-vs-value routing.
    ///
    /// The one case `resolve_class_kind` cannot see through is a genuinely incomplete
    /// ancestor chain — a superclass that isn't registered in this `ClassHierarchy` at all
    /// (e.g. compiling a subclass file independently of its parent). `resolve_class_kind`
    /// resolves that to `ClassKind::Object` (neither `Actor` nor `Value` literal is found),
    /// but codegen has historically defaulted such classes to *actor* instead, for backward
    /// compatibility with independent per-file compilation. `ClassHierarchy::has_cross_file_parent`
    /// is the existing, already-tested predicate for "this chain has an unregistered
    /// ancestor" — reused here rather than re-deriving the same fact from a hardcoded list.
    ///
    /// # Returns
    ///
    /// - `true` if class inherits from Actor anywhere in the (fully-known) chain
    /// - `true` if a concrete (non-abstract) Supervisor/DynamicSupervisor subclass
    /// - `true` if the chain has an unregistered ancestor (incomplete-chain default, above)
    /// - `false` if class resolves to Value or Object on a fully-known chain
    /// - `true` if module contains no class (backward compatibility for REPL)
    pub(in crate::core_erlang) fn is_actor_class(
        module: &Module,
        hierarchy: &beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy,
    ) -> bool {
        // The routing rule itself lives in `ClassHierarchy::compiles_as_actor` so
        // the type checker's value-type method rules read the same rule (BT-4235).
        module
            .classes
            .first()
            .is_none_or(|class| hierarchy.compiles_as_actor(class))
    }
}

/// ADR 0152 backstop: reject a standalone `X >> m` that survived the same-file
/// fold. `canonical_module` has folded every method whose target class this
/// module declares (the one rule,
/// [`beamtalk_core::compilation::is_same_file_extension`], that analysis and
/// the fold share), so anything left in `method_definitions` extends a class
/// from outside its source, which codegen does not lower. Fails closed instead
/// of dropping the method. Front ends report it first, as a diagnostic from
/// [`beamtalk_core::compilation::reject_cross_file_extensions`]; a caller that
/// skips its diagnostics gets this.
fn check_no_foreign_standalone_methods(module: &Module) -> Result<()> {
    if let Some(def) = module.method_definitions.first() {
        let side = if def.is_class_method { " class" } else { "" };
        return Err(CodeGenError::UnsupportedFeature {
            feature: format!(
                "cross-file extension method `{}{side} >> {}`: cross-file extension methods were \
                 removed (ADR 0152)",
                def.class_name.name,
                def.method.selector.name()
            ),
            span: Some(def.method.head_span()),
        });
    }
    Ok(())
}

/// BT-4811 backstop: reject a class that defines one selector twice (after the
/// same-file fold), naming it, instead of emitting two Core Erlang functions
/// with the same name/arity, which makes `erlc` crash with an internal error.
/// Analysis already reports this; a caller that skips its diagnostics gets this.
fn check_no_duplicate_methods(module: &Module) -> Result<()> {
    for class in &module.classes {
        for (methods, side) in [
            (&class.methods, "instance"),
            (&class.class_methods, "class"),
        ] {
            if let Some(dup) = beamtalk_core::ast::duplicate_methods(methods).first() {
                return Err(CodeGenError::DuplicateMethod {
                    class: class.name.name.to_string(),
                    selector: dup.method.selector.name().to_string(),
                    side,
                    span: Some(dup.method.head_span()),
                });
            }
        }
    }
    Ok(())
}
