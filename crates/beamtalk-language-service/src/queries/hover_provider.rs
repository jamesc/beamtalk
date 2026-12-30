// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Hover provider for the language service.
//!
//! **DDD Context:** Language Service
//!
//! This domain service implements the `HoverProvider` from the DDD model.
//! It shows information on hover over symbols, literals, and keywords in the
//! editor. The provider follows LSP terminology and aligns with the ubiquitous
//! language defined in `docs/beamtalk-ddd-model.md`.
//!
//! # Design
//!
//! Hover information shows:
//! - Type signatures (future work - requires type system)
//! - Documentation comments
//! - Value information for constants
//!
//! # Performance
//!
//! Must respond in <50ms for typical file sizes.
//!
//! # References
//!
//! - DDD model: `docs/beamtalk-ddd-model.md` (Language Service Context)
//! - LSP specification: Language Server Protocol hover requests

use crate::queries::cursor_context::{ClassContext, find_class_context, resolve_receiver_class};
use crate::queries::shape_keys;
use crate::queries::signature_text;
use crate::queries::{FileAnalysis, protocols_for_module, type_of_parsed};
use crate::{HoverInfo, Position};
use beamtalk_core::ast::normalize::canonical_operand;
use beamtalk_core::ast::{
    CascadeMessage, ClassDefinition, Expression, Identifier, Literal, MapPair, MessageSelector,
    MethodDefinition, Module, Pattern, SlotKind, StateDeclaration, declared_shape_migrations,
};
use beamtalk_core::ast_walker::{CursorBound, children_in_source_order};
use beamtalk_core::semantic_analysis::type_checker::TypeMap;
use beamtalk_core::semantic_analysis::type_checker::native_type_registry::NativeTypeRegistry;
use beamtalk_core::semantic_analysis::{
    AliasRegistry, ClassHierarchy, InferredType, ProtocolRegistry,
};
use beamtalk_core::source_analysis::Span;
use std::sync::Arc;

/// Computes hover information at a given position.
///
/// # Arguments
///
/// * `module` - The parsed AST
/// * `source` - The source text
/// * `position` - The cursor position
/// * `hierarchy` - The class hierarchy for type context
/// * `native_types` - Native (Erlang FFI) type registry, for typed FFI hover
/// * `alias_registry` - Type alias registry (ADR 0108), so hover on
///   an alias-typed value or annotation resolves and displays
///   `AliasName (expansion)` instead of an unresolved nominal class. `None`
///   when the caller has no project-wide alias table.
/// * `protocol_registry` - The file's protocol registry (cross-file protocols
///   plus the module's own), so a `P class`-typed value hovers as
///   `P class` with the protocol metatype's semantics (ADR 0144). `None`
///   registers only the module's own protocols.
///
/// # Returns
///
/// Hover information if the position is over a relevant symbol, `None` otherwise.
///
/// # Examples
///
/// ```
/// use beamtalk_language_service::queries::hover_provider::compute_hover;
/// use beamtalk_language_service::Position;
/// use beamtalk_core::semantic_analysis::ClassHierarchy;
/// use beamtalk_core::source_analysis::{lex_with_eof, parse};
///
/// let source = "x := 42";
/// let tokens = lex_with_eof(source);
/// let (module, _) = parse(tokens);
/// let hierarchy = ClassHierarchy::build(&module).0;
///
/// let hover = compute_hover(&module, source, Position::new(0, 0), &hierarchy, None, None, None);
/// assert!(hover.is_some());
/// ```
#[must_use]
pub fn compute_hover(
    module: &Module,
    source: &str,
    position: Position,
    hierarchy: &ClassHierarchy,
    native_types: Option<&Arc<NativeTypeRegistry>>,
    alias_registry: Option<&Arc<AliasRegistry>>,
    protocol_registry: Option<Arc<ProtocolRegistry>>,
) -> Option<HoverInfo> {
    let protocol_registry = protocols_for_module(protocol_registry, module, hierarchy);
    let analysis = FileAnalysis::compute(
        module,
        hierarchy,
        native_types,
        &protocol_registry,
        alias_registry,
    );
    compute_hover_with_analysis(
        module,
        source,
        position,
        hierarchy,
        native_types,
        alias_registry,
        &analysis,
    )
}

/// [`compute_hover`] against an already-computed [`FileAnalysis`] of `module`
/// (BT-6041), so a hover does not re-run the type pass over the file.
#[allow(clippy::too_many_lines)] // one flat walk over each declaration site; splitting it would only scatter the sealed-flag threading (BT-5008)
pub(crate) fn compute_hover_with_analysis(
    module: &Module,
    source: &str,
    position: Position,
    hierarchy: &ClassHierarchy,
    native_types: Option<&Arc<NativeTypeRegistry>>,
    alias_registry: Option<&Arc<AliasRegistry>>,
    analysis: &FileAnalysis,
) -> Option<HoverInfo> {
    let offset = position.to_byte_offset(source)?;
    let offset_val = offset.get();

    // Find the class context at this position for self-type hover
    let class_context = find_class_context(module, offset_val, false);

    // The file's type map and the hierarchy with its inferred return types
    // overlaid, from the one `TypeChecker` pass. This enables chain-resolved
    // hover for methods whose return type is not explicitly annotated but can
    // be inferred from the method body. Also alias-aware (see
    // `alias_registry`'s doc above).
    let hierarchy = analysis.hierarchy(hierarchy);
    let type_map = analysis.type_map();
    // Below the type pass the lookups only read the registries, so they take
    // plain references.
    let native_types = native_types.map(AsRef::as_ref);
    let alias_registry = alias_registry.map(AsRef::as_ref);

    // Find declaration-level symbols (class names, superclasses, standalone method qualifiers)
    if let Some(hover) = find_hover_in_declarations(module, offset_val, hierarchy) {
        return Some(hover);
    }

    // Find the expression at this position
    for stmt in &module.expressions {
        if let Some(hover) = find_hover_in_expr(
            &stmt.expression,
            offset_val,
            &class_context,
            hierarchy,
            type_map,
            native_types,
            alias_registry,
        ) {
            return Some(hover);
        }
    }

    // Also search inside class method bodies
    for class in &module.classes {
        for method in &class.methods {
            if let Some(hover) = find_hover_on_method_signature(
                method,
                class.is_method_sealed(method),
                source,
                offset_val,
                false,
            ) {
                return Some(hover);
            }
            for body_stmt in &method.body {
                if let Some(hover) = find_hover_in_expr(
                    &body_stmt.expression,
                    offset_val,
                    &class_context,
                    hierarchy,
                    type_map,
                    native_types,
                    alias_registry,
                ) {
                    return Some(hover);
                }
            }
        }
        for method in &class.class_methods {
            if let Some(hover) = find_hover_on_method_signature(
                method,
                class.is_method_sealed(method),
                source,
                offset_val,
                true,
            ) {
                return Some(hover);
            }
            for body_stmt in &method.body {
                if let Some(hover) = find_hover_in_expr(
                    &body_stmt.expression,
                    offset_val,
                    &class_context,
                    hierarchy,
                    type_map,
                    native_types,
                    alias_registry,
                ) {
                    return Some(hover);
                }
            }
        }
    }

    // Also search standalone method definitions (Tonel-style)
    for smd in &module.method_definitions {
        if let Some(hover) = find_hover_on_method_signature(
            &smd.method,
            module
                .classes
                .iter()
                .find(|c| c.name.name == smd.class_name.name)
                .map_or(smd.method.is_sealed, |c| c.is_method_sealed(&smd.method)),
            source,
            offset_val,
            smd.is_class_method,
        ) {
            return Some(hover);
        }
        for body_stmt in &smd.method.body {
            if let Some(hover) = find_hover_in_expr(
                &body_stmt.expression,
                offset_val,
                &class_context,
                hierarchy,
                type_map,
                native_types,
                alias_registry,
            ) {
                return Some(hover);
            }
        }
    }

    // State defaults and protocol provided-method bodies are
    // expression roots too (BT-5079).
    let provided = module
        .unused_protocol_provided_methods()
        .flat_map(|m| m.body.iter().map(|s| &s.expression));
    for expr in module.state_default_exprs().chain(provided) {
        if let Some(hover) = find_hover_in_expr(
            expr,
            offset_val,
            &class_context,
            hierarchy,
            type_map,
            native_types,
            alias_registry,
        ) {
            return Some(hover);
        }
    }

    None
}

/// Finds hover information for declaration-level identifiers that are not expressions.
fn find_hover_in_declarations(
    module: &Module,
    offset: u32,
    hierarchy: &ClassHierarchy,
) -> Option<HoverInfo> {
    for class in &module.classes {
        if offset >= class.name.span.start() && offset < class.name.span.end() {
            let mut hover =
                class_reference_hover_info(&class.name.name, None, class.name.span, hierarchy);
            if let Some(chain) = shape_chain_summary(class) {
                hover.contents = format!("{}\n\n{chain}", hover.contents).into();
            }
            if let Some(doc) = &class.doc_comment {
                hover = hover.with_documentation(
                    beamtalk_core::doc_extract::strip_skip_markers(doc).into_owned(),
                );
            }
            return Some(hover);
        }
        // ADR 0123 §4 (BT-3539): hover on the `shapeVersion: N` clause
        // itself shows the same chain, anchored at the integer literal's
        // span so it fires independently of hovering the class name.
        if let Some(shape_version) = &class.shape_version
            && offset >= shape_version.span.start()
            && offset < shape_version.span.end()
        {
            let migrations = declared_shape_migrations(class);
            let chain = shape_chain_line(class.effective_shape_version(), &migrations);
            return Some(HoverInfo::new(
                format!(
                    "Declared shape version: `{}`\n\n{chain}",
                    shape_version.version
                ),
                shape_version.span,
            ));
        }
        if let Some(superclass) = &class.superclass
            && offset >= superclass.span.start()
            && offset < superclass.span.end()
        {
            return Some(class_reference_hover_info(
                &superclass.name,
                class.superclass_package.as_ref().map(|p| &p.name),
                superclass.span,
                hierarchy,
            ));
        }
        for state in &class.state {
            if offset >= state.name.span.start() && offset < state.name.span.end() {
                return Some(state_declaration_hover_info(state));
            }
            if let Some(type_annotation) = &state.type_annotation {
                let type_span = type_annotation.span();
                if offset >= type_span.start() && offset < type_span.end() {
                    return Some(HoverInfo::new(
                        format!(
                            "Type annotation: `{}`",
                            beamtalk_core::unparse::unparse_type_annotation_display(
                                type_annotation
                            )
                        ),
                        type_span,
                    ));
                }
            }
        }
    }

    for smd in &module.method_definitions {
        if offset >= smd.class_name.span.start() && offset < smd.class_name.span.end() {
            return Some(class_reference_hover_info(
                &smd.class_name.name,
                None,
                smd.class_name.span,
                hierarchy,
            ));
        }
    }

    // ADR 0108 Phase 8: hover on the alias name in its own `type
    // Name = ...` declaration shows the (immediate, as-written) expansion —
    // the reference-site case (hovering a value/annotation typed *through*
    // an alias) is already handled by `compute_hover`'s `alias_registry`
    // threading; this covers the declaration site itself, which
    // that threading doesn't reach (there's no inferred/annotation type at
    // the declaration token to look up).
    for alias in &module.type_aliases {
        if offset >= alias.name.span.start() && offset < alias.name.span.end() {
            return Some(alias_definition_hover_info(alias));
        }
    }

    None
}

/// Builds hover info for the alias name token in a `type Name = ...` (or
/// `internal type Name = ...`) declaration (ADR 0108 Phase 8).
/// Shows the RHS as written (mirrors [`state_declaration_hover_info`]'s
/// shape) plus the doc comment, if any.
fn alias_definition_hover_info(alias: &beamtalk_core::ast::TypeAliasDefinition) -> HoverInfo {
    let keyword = if alias.is_internal {
        "internal type"
    } else {
        "type"
    };
    let title = format!(
        "`{keyword} {} = {}`",
        beamtalk_core::unparse::type_alias_head_display(
            &alias.name.name,
            alias.params.iter().map(|p| p.name.name.as_str())
        ),
        beamtalk_core::unparse::unparse_type_annotation_display(&alias.annotation)
    );
    let mut hover = HoverInfo::new(title, alias.name.span);

    let mut doc_parts: Vec<String> = Vec::new();
    if let Some(doc) = alias
        .doc_comment
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty())
    {
        doc_parts.push(beamtalk_core::doc_extract::strip_skip_markers(doc).into_owned());
    }
    doc_parts.push("_type alias_".to_string());
    hover = hover.with_documentation(doc_parts.join("\n\n"));
    hover
}

/// Returns hover info when the cursor is over method declaration syntax.
///
/// Includes selector, parameter names, parameter types, and return type annotations.
fn find_hover_on_method_signature(
    method: &MethodDefinition,
    is_sealed: bool,
    source: &str,
    offset: u32,
    is_class_method: bool,
) -> Option<HoverInfo> {
    for parameter in &method.parameters {
        let parameter_span = parameter_name_span_in_signature(parameter.name.span, source);
        if offset >= parameter_span.start() && offset < parameter_span.end() {
            let mut hover = HoverInfo::new(
                format!("Parameter: `{}`", parameter.name.name),
                parameter_span,
            );
            if let Some(type_annotation) = &parameter.type_annotation {
                hover = hover.with_documentation(format!(
                    "Type: `{}`",
                    beamtalk_core::unparse::unparse_type_annotation_display(type_annotation)
                ));
            }
            return Some(hover);
        }

        if let Some(type_annotation) = &parameter.type_annotation {
            let type_span = type_annotation.span();
            if offset >= type_span.start() && offset < type_span.end() {
                return Some(HoverInfo::new(
                    format!(
                        "Type annotation: `{}`",
                        beamtalk_core::unparse::unparse_type_annotation_display(type_annotation)
                    ),
                    type_span,
                ));
            }
        }
    }

    if let Some(return_type) = &method.return_type {
        let return_span = return_type.span();
        if offset >= return_span.start() && offset < return_span.end() {
            return Some(HoverInfo::new(
                format!(
                    "Return type: `{}`",
                    beamtalk_core::unparse::unparse_type_annotation_display(return_type)
                ),
                return_span,
            ));
        }
    }

    let selector_span = selector_span_in_method_signature(method, source)?;
    if offset >= selector_span.start() && offset < selector_span.end() {
        Some(method_declaration_selector_hover_info(
            method,
            is_sealed,
            selector_span,
            is_class_method,
        ))
    } else {
        None
    }
}

/// Creates hover info for a method declaration selector with signature + docs.
fn method_declaration_selector_hover_info(
    method: &MethodDefinition,
    is_sealed: bool,
    span: Span,
    is_class_method: bool,
) -> HoverInfo {
    let signature = method_signature(method);
    let mut hover = HoverInfo::new(format!("```beamtalk\n{signature}\n```"), span);

    let mut doc_parts: Vec<String> = Vec::new();

    if let Some(doc_comment) = method
        .doc_comment
        .as_deref()
        .map(str::trim)
        .filter(|doc| !doc.is_empty())
    {
        doc_parts.push(beamtalk_core::doc_extract::strip_skip_markers(doc_comment).into_owned());
    } else {
        doc_parts.push(format!(
            "Selector: `{}` (arity: {})",
            method.selector.name(),
            method.selector.arity()
        ));
    }

    let side = if is_class_method {
        "class-side"
    } else {
        "instance-side"
    };
    let mut meta = side.to_string();
    if is_sealed {
        meta.push_str(", sealed");
    }
    // Show visibility annotation for internal methods (ADR 0071)
    if method.is_internal {
        meta.push_str(", internal");
    }
    doc_parts.push(format!("_{meta}_"));

    hover = hover.with_documentation(doc_parts.join("\n\n"));
    hover
}

/// Builds the "Shape chain: v1 → v2 (migrateFromV1:) → v3 (no hook,
/// structural fallback)" line for hovering a class's own migration chain
/// (ADR 0123 §4, BT-3539), or `None` when the class has never opted into
/// `shapeVersion:` and declares no `migrateFromVN:` methods — matching
/// `class_meta.rs`'s own omit-when-absent convention so hovering an
/// ordinary, unversioned class stays unchanged.
fn shape_chain_summary(class: &ClassDefinition) -> Option<String> {
    let migrations = declared_shape_migrations(class);
    if class.shape_version.is_none() && migrations.is_empty() {
        return None;
    }
    Some(shape_chain_line(
        class.effective_shape_version(),
        &migrations,
    ))
}

/// Upper bound on the number of steps [`shape_chain_line`] renders
/// individually. `shapeVersion:` is parsed as any positive `u32` literal
/// (`declarations.rs`'s `parse_optional_shape_version` checks only
/// `value > 0` and that it fits `u32`, no upper bound) — with no cap here, a
/// stray or malicious `shapeVersion: 4000000000` would make hover try to
/// build a multi-gigabyte string (and blow well past this module's own
/// documented <50ms budget) the moment the class name or its `shapeVersion:`
/// clause is hovered. No real class has anywhere near this many shape
/// versions, so the cap never truncates realistic chains.
const MAX_RENDERED_CHAIN_STEPS: u32 = 200;

/// Renders the migration chain from `v1` to `target`, walking each step and
/// naming its `migrateFromVN:` hook when `migrations` declares one for that
/// step, or noting "structural fallback" for a gap — the same semantics
/// `beamtalk_shape_migration:migrate/3` runs at reload (ADR 0123 §3, ¶2):
/// a step with no hook is a no-op on the dictionary, reconciled against the
/// final declared shape at the end of the chain.
fn shape_chain_line(target: u32, migrations: &[(u32, ecow::EcoString)]) -> String {
    if target > MAX_RENDERED_CHAIN_STEPS {
        // See MAX_RENDERED_CHAIN_STEPS: bail out before the per-step loop
        // below ever runs, rather than truncating a partially-built string.
        // Count only hooks that land *inside* the rendered `1..target`
        // range — `migrations` can carry an unreachable `migrateFromVN:`
        // for `N >= target` (a stray leftover after `shapeVersion:` was
        // lowered, or a typo'd version number; ADR 0123 §2 warns on these
        // separately at compile time), which must not inflate this count.
        let hooks_in_range = migrations.iter().filter(|(n, _)| *n < target).count();
        return format!(
            "**Shape chain:** v1 → … → v{target} (current) — {} steps ({hooks_in_range} with a declared migrateFromVN: hook), too long to render in full",
            target - 1,
        );
    }
    let mut segments = vec!["v1".to_string()];
    for from in 1..target {
        let to = from + 1;
        let step = migrations.iter().find(|(n, _)| *n == from).map_or_else(
            || format!("v{to} (no hook, structural fallback)"),
            |(_, selector)| format!("v{to} (`{selector}`)"),
        );
        segments.push(step);
    }
    if let Some(last) = segments.last_mut() {
        last.push_str(" — current");
    }
    format!("**Shape chain:** {}", segments.join(" → "))
}

fn state_declaration_hover_info(state: &StateDeclaration) -> HoverInfo {
    // ADR 0124 §1/§9 (BT-3550): `late` precedes the name in the declaration
    // as written (same position rule `unparse_state_declaration_inner` uses
    // for the full-declaration formatter), so hover must show it too — a
    // `late` slot's "legitimately unassigned after initialize" contract is
    // exactly what a reader hovering the declaration needs to see.
    // The same goes for `internal` (ADR 0071).
    let late = if state.slot_kind == SlotKind::Late {
        "late "
    } else {
        ""
    };
    let internal = if state.is_internal { "internal " } else { "" };
    let modifiers = format!("{internal}{late}");
    let title = if let Some(ty) = &state.type_annotation {
        format!(
            "`{modifiers}{} :: {}`",
            state.name.name,
            beamtalk_core::unparse::unparse_type_annotation_display(ty)
        )
    } else {
        format!("`{modifiers}{}`", state.name.name)
    };
    let mut hover = HoverInfo::new(title, state.name.span);

    let mut doc_parts: Vec<String> = Vec::new();
    if let Some(doc) = state
        .doc_comment
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty())
    {
        doc_parts.push(beamtalk_core::doc_extract::strip_skip_markers(doc).into_owned());
    }
    doc_parts.push(format!("_{modifiers}state variable_"));
    hover = hover.with_documentation(doc_parts.join("\n\n"));
    hover
}

/// Renders a method declaration's display signature: builds
/// [`beamtalk_core::unparse::SignatureParam`]s from the AST (type text rendered via
/// [`beamtalk_core::unparse::unparse_type_annotation_display`], the same renderer
/// `bt fmt` and the doc extractor use) and composes them with the shared
/// [`beamtalk_core::unparse::render_signature_text`] core. Hover shows no
/// `sealed`/`internal` prefix and no trailing ` =>` — just the plain
/// declaration shape.
fn method_signature(method: &MethodDefinition) -> String {
    use beamtalk_core::unparse::{
        SignatureParam, SignatureRenderOptions, SignatureSelector, render_signature_text,
        unparse_type_annotation_display,
    };

    let return_type = method
        .return_type
        .as_ref()
        .map(unparse_type_annotation_display);
    let param_type_text = |i: usize| -> Option<String> {
        method
            .parameters
            .get(i)
            .and_then(|p| p.type_annotation.as_ref())
            .map(unparse_type_annotation_display)
    };

    match &method.selector {
        MessageSelector::Unary(name) => render_signature_text(
            SignatureSelector::Unary(name),
            return_type.as_deref(),
            &SignatureRenderOptions::DISPLAY,
        ),
        MessageSelector::Binary(op) => {
            let type_text = param_type_text(0);
            let params = [SignatureParam {
                keyword: op,
                name: method.parameters.first().map(|p| p.name.name.as_str()),
                type_text: type_text.as_deref(),
            }];
            render_signature_text(
                SignatureSelector::Params(&params),
                return_type.as_deref(),
                &SignatureRenderOptions::DISPLAY,
            )
        }
        MessageSelector::Keyword(parts) => {
            let type_texts: Vec<Option<String>> = (0..parts.len()).map(param_type_text).collect();
            let params: Vec<SignatureParam<'_>> = parts
                .iter()
                .enumerate()
                .map(|(i, part)| SignatureParam {
                    keyword: &part.keyword,
                    name: method.parameters.get(i).map(|p| p.name.name.as_str()),
                    type_text: type_texts[i].as_deref(),
                })
                .collect();
            render_signature_text(
                SignatureSelector::Params(&params),
                return_type.as_deref(),
                &SignatureRenderOptions::DISPLAY,
            )
        }
    }
}

/// Extends a parameter-name span to include trailing `:` in signatures like `aBlock:`.
fn parameter_name_span_in_signature(span: Span, source: &str) -> Span {
    let end = span.end() as usize;
    if end < source.len() && source.as_bytes()[end] == b':' {
        Span::new(span.start(), span.end() + 1)
    } else {
        span
    }
}

/// Computes the selector span inside a method signature.
///
/// For keyword selectors, spans are taken directly from `KeywordPart` metadata.
/// For unary/binary selectors, the selector token comes from `method_header_selector_span`.
///
/// `pub(crate)` so `document_symbols_provider` can reuse it for `name_span`
/// instead of falling back to `method.span`'s start — which, for a class-side
/// (or `sealed`/`internal`) method, sits on the modifier keyword rather than
/// the selector (`parse_method_definition` captures `span` before consuming
/// modifiers). A second, independent span-finding implementation there would
/// only reintroduce the kind of "can't parse this shape" gap this function
/// already exists to avoid.
pub(crate) fn selector_span_in_method_signature(
    method: &MethodDefinition,
    source: &str,
) -> Option<Span> {
    match &method.selector {
        MessageSelector::Keyword(parts) => {
            let first = parts.first()?;
            let last = parts.last()?;
            Some(first.span.merge(last.span))
        }
        // The exact token the parser treats as the selector (skips modifiers
        // such as `internal`), not a text search that could match inside an
        // earlier word (BT-5079).
        MessageSelector::Unary(_) | MessageSelector::Binary(_) => {
            crate::SimpleLanguageService::method_header_selector_span(method, source)
        }
    }
}

/// Creates hover information for a message selector.
fn selector_hover_info(selector: &MessageSelector, span: Span) -> HoverInfo {
    let (kind, name, arity) = match selector {
        MessageSelector::Unary(name) => ("Unary message", name.as_str(), 0),
        MessageSelector::Binary(op) => ("Binary message", op.as_str(), 1),
        MessageSelector::Keyword(parts) => {
            let name = selector.name();
            return HoverInfo::new(
                format!("Keyword message: `{name}` (arity: {})", parts.len()),
                span,
            )
            .with_documentation("Keyword messages have named arguments ending in ':'");
        }
    };
    HoverInfo::new(format!("{kind}: `{name}` (arity: {arity})"), span)
}

/// Recursively searches for hover information in a destructuring pattern.
///
/// Walks pattern variable bindings and returns hover info when the offset
/// falls within a variable's span. Mirrors `collect_pattern_variables` from
/// codegen but produces `HoverInfo` instead of binding names.
fn find_hover_in_pattern(pattern: &Pattern, offset: u32, type_map: &TypeMap) -> Option<HoverInfo> {
    let span = pattern.span();
    if offset < span.start() || offset >= span.end() {
        return None;
    }
    match pattern {
        Pattern::Variable(ident) => {
            if offset >= ident.span.start() && offset < ident.span.end() {
                let type_info = type_map
                    .get(ident.span)
                    .and_then(InferredType::display_for_diagnostic);
                let contents = if let Some(ty) = type_info {
                    format!("Pattern variable: `{}` — Type: {ty}", ident.name)
                } else {
                    format!("Pattern variable: `{}`", ident.name)
                };
                Some(HoverInfo::new(contents, ident.span))
            } else {
                None
            }
        }
        Pattern::Tuple { elements, .. } => elements
            .iter()
            .find_map(|p| find_hover_in_pattern(p, offset, type_map)),
        Pattern::Array { elements, rest, .. } => elements
            .iter()
            .find_map(|p| find_hover_in_pattern(p, offset, type_map))
            .or_else(|| {
                rest.as_deref()
                    .and_then(|r| find_hover_in_pattern(r, offset, type_map))
            }),
        Pattern::List { elements, tail, .. } => elements
            .iter()
            .find_map(|p| find_hover_in_pattern(p, offset, type_map))
            .or_else(|| {
                tail.as_deref()
                    .and_then(|t| find_hover_in_pattern(t, offset, type_map))
            }),
        Pattern::Binary { segments, .. } => segments
            .iter()
            .find_map(|seg| find_hover_in_pattern(&seg.value, offset, type_map)),
        Pattern::Map { pairs, .. } => pairs
            .iter()
            .find_map(|pair| find_hover_in_pattern(&pair.value, offset, type_map)),
        Pattern::Constructor {
            class, keywords, ..
        } => {
            if offset >= class.span.start() && offset < class.span.end() {
                return Some(HoverInfo::new(
                    format!("Constructor type: `{}`", class.name),
                    class.span,
                ));
            }
            keywords
                .iter()
                .find_map(|(_, p)| find_hover_in_pattern(p, offset, type_map))
        }
        Pattern::Type { binding, class, .. } => {
            if offset >= class.span.start() && offset < class.span.end() {
                return Some(HoverInfo::new(
                    format!("Type pattern: `{}`", class.qualified_name()),
                    class.span,
                ));
            }
            if offset >= binding.span.start() && offset < binding.span.end() {
                return Some(HoverInfo::new(
                    format!(
                        "Pattern variable: `{}` — Type: {}",
                        binding.name,
                        class.qualified_name()
                    ),
                    binding.span,
                ));
            }
            None
        }
        Pattern::Nil(span) => Some(HoverInfo::new("Nil pattern".to_string(), *span)),
        Pattern::Wildcard(_) | Pattern::Literal(_, _) => None,
    }
}

/// What a hover query reads besides the expression under the cursor.
struct HoverEnv<'a> {
    context: &'a ClassContext<'a>,
    hierarchy: &'a ClassHierarchy,
    type_map: &'a TypeMap,
    native_types: Option<&'a NativeTypeRegistry>,
    alias_registry: Option<&'a AliasRegistry>,
}

/// Recursively searches for hover information in an expression.
fn find_hover_in_expr(
    expr: &Expression,
    offset: u32,
    context: &ClassContext<'_>,
    hierarchy: &ClassHierarchy,
    type_map: &TypeMap,
    native_types: Option<&NativeTypeRegistry>,
    alias_registry: Option<&AliasRegistry>,
) -> Option<HoverInfo> {
    let env = HoverEnv {
        context,
        hierarchy,
        type_map,
        native_types,
        alias_registry,
    };
    hover_in_expr(expr, offset, &env)
}

/// Hover under the cursor ([`CursorBound::Within`]): the leaf and special
/// cases are handled here, and every container that only holds sub-expressions
/// descends into whichever child holds the offset.
fn hover_in_expr(expr: &Expression, offset: u32, env: &HoverEnv<'_>) -> Option<HoverInfo> {
    if !CursorBound::Within.contains(expr.span(), offset) {
        return None;
    }
    let nested = || {
        children_in_source_order(expr)
            .into_iter()
            .find_map(|child| hover_in_expr(child, offset, env))
    };

    match expr {
        Expression::Identifier(ident) => Some(identifier_hover_info(ident, env)),
        Expression::ClassReference {
            name,
            package,
            span,
        } => Some(class_reference_hover_info(
            &name.name,
            package.as_ref().map(|p| &p.name),
            *span,
            env.hierarchy,
        )),
        Expression::Super(span) => Some(HoverInfo::new(
            "Keyword: `super` (superclass method dispatch)".to_string(),
            *span,
        )),
        Expression::Literal(lit, span) => Some(literal_hover_info(lit, *span)),
        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            span,
            ..
        } => message_send_hover(receiver, selector, arguments, *span, offset, env),
        Expression::Cascade {
            receiver, messages, ..
        } => cascade_hover(receiver, messages, offset, env),
        Expression::DestructureAssignment { pattern, .. } => {
            find_hover_in_pattern(pattern, offset, env.type_map).or_else(nested)
        }
        // On the parentheses themselves (BT-4237): the wrapper means
        // nothing, so it hovers as its inner expression's type. Only outside
        // the inner expression: a position inside it that finds no hover of
        // its own keeps giving none, as it does without the parentheses.
        Expression::Parenthesized { expression, span } => nested().or_else(|| {
            (!CursorBound::Within.contains(expression.span(), offset))
                .then(|| parenthesized_hover_info(expr, *span, env.type_map))
                .flatten()
        }),
        Expression::FieldAccess { field, .. }
            if offset >= field.span.start() && offset < field.span.end() =>
        {
            Some(field_hover_info(field, env))
        }
        Expression::Match { value, arms, .. } => {
            // A match arm also holds a pattern, which is not an expression and
            // so is not among the node's children: pattern, guard, body.
            hover_in_expr(value, offset, env).or_else(|| {
                arms.iter().find_map(|arm| {
                    find_hover_in_pattern(&arm.pattern, offset, env.type_map)
                        .or_else(|| {
                            arm.guard
                                .as_ref()
                                .and_then(|g| hover_in_expr(g, offset, env))
                        })
                        .or_else(|| hover_in_expr(&arm.body, offset, env))
                })
            })
        }
        Expression::MapLiteral { pairs, span } => {
            Some(map_literal_hover(expr, pairs, *span, offset, env))
        }
        // A literal built from sub-expressions hovers as itself when no
        // element does.
        Expression::ListLiteral { .. }
        | Expression::ArrayLiteral { .. }
        | Expression::TupleLiteral { .. }
        | Expression::StringInterpolation { .. }
        | Expression::BinaryConstruction { .. } => {
            nested().or_else(|| Some(composite_literal_hover_info(expr)))
        }
        Expression::Primitive {
            name,
            is_quoted,
            span,
            ..
        } => {
            let display = if *is_quoted {
                format!("Primitive: `@primitive \"{name}\"`")
            } else {
                format!("Primitive: `@primitive {name}`")
            };
            Some(HoverInfo::new(display, *span))
        }
        Expression::Error { message, span } => {
            Some(HoverInfo::new(format!("Error: {message}"), *span))
        }
        Expression::Spread { name, span } => Some(HoverInfo::new(
            format!("Rest pattern: `...{}`", name.name),
            *span,
        )),
        Expression::ExpectDirective { .. } => None,
        // Containers that only hold sub-expressions: a field access outside
        // its field name (the receiver), assignment, block and return.
        Expression::FieldAccess { .. }
        | Expression::Assignment { .. }
        | Expression::Block(_)
        | Expression::Return { .. } => nested(),
    }
}

/// Hover inside a map literal: a shape key (ADR 0147), a key or value
/// expression, else the literal itself.
fn map_literal_hover(
    expr: &Expression,
    pairs: &[MapPair],
    span: Span,
    offset: u32,
    env: &HoverEnv<'_>,
) -> HoverInfo {
    for pair in pairs {
        // ADR 0147: a symbol key of a literal that infers a shape
        // shows that key's value type.
        let key_span = pair.key.span();
        if let (Expression::Literal(Literal::Symbol(key), _), Some(literal_ty)) =
            (&pair.key, type_of_parsed(env.type_map, expr))
            && CursorBound::Within.contains(key_span, offset)
            && let Some(text) = shape_keys::key_hover_text(key, literal_ty, false)
        {
            return HoverInfo::new(text, key_span);
        }
        if let Some(hover) = hover_in_expr(&pair.key, offset, env)
            .or_else(|| hover_in_expr(&pair.value, offset, env))
        {
            return hover;
        }
    }
    HoverInfo::new(format!("Map literal with {} pairs", pairs.len()), span)
}

/// Hover for a list, array, tuple, interpolated-string or binary-construction
/// literal itself (no element under the cursor).
fn composite_literal_hover_info(expr: &Expression) -> HoverInfo {
    let (text, span) = match expr {
        Expression::ListLiteral { elements, span, .. } => (
            format!("List literal with {} elements", elements.len()),
            *span,
        ),
        Expression::ArrayLiteral { elements, span } => (
            format!("Array literal with {} elements", elements.len()),
            *span,
        ),
        Expression::TupleLiteral { elements, span } => (
            format!("Tuple literal with {} elements", elements.len()),
            *span,
        ),
        Expression::StringInterpolation { span, .. } => ("Interpolated string".to_string(), *span),
        _ => ("Binary construction".to_string(), expr.span()),
    };
    HoverInfo::new(text, span)
}

/// Hover for an identifier: `self` shows the type context; anything else shows
/// the inferred type and, for reference/handle-typed values, the sendability
/// tier.
fn identifier_hover_info(ident: &Identifier, env: &HoverEnv<'_>) -> HoverInfo {
    // Special handling for `self` - show type context
    if ident.name.as_str() == "self" {
        return self_hover_info(ident.span, env.context);
    }
    // Show inferred type if available
    let inferred = env.type_map.get(ident.span);
    // ADR 0164 §8: a recursive alias shows its name and one level.
    let type_info =
        inferred.and_then(|ty| ty.display_for_hover(env.alias_registry, Some(env.hierarchy)));
    let mut contents = if let Some(ty) = type_info {
        format!("Identifier: `{}` — Type: {ty}", ident.name)
    } else {
        format!("Identifier: `{}`", ident.name)
    };
    // ADR 0103: annotate reference/handle-typed values with their
    // sendability tier (the tier's sole v1 consumer).
    //
    // `alias_registry` (ADR 0108 follow-up)
    // is threaded through from `compute_hover` so an alias-typed
    // `Value` field's hover tier composes through the alias's
    // expansion instead of falling back to `Tier::Unknown` for
    // the opaque alias name.
    if let Some(tier) = inferred.and_then(|ty| {
        beamtalk_core::semantic_analysis::type_checker::sendability::hover_tier_label(
            ty,
            env.hierarchy,
            env.alias_registry,
        )
    }) {
        contents.push_str(" — Sendability: ");
        contents.push_str(&tier);
    }
    HoverInfo::new(contents, ident.span)
}

/// Hover for a literal, rendered via `unparse_literal_display` — the single
/// source of truth for literal-to-source rendering — so hover text agrees with
/// Beamtalk quoting/escaping rules.
fn literal_hover_info(lit: &Literal, span: Span) -> HoverInfo {
    let rendered = beamtalk_core::unparse::unparse_literal_display(lit);
    let info = match lit {
        Literal::Integer(_) | Literal::BigInteger(_) => format!("Integer: `{rendered}`"),
        Literal::Float(_) => format!("Float: `{rendered}`"),
        Literal::String(_) => format!("String: `{rendered}`"),
        Literal::Symbol(_) => format!("Symbol: `{rendered}`"),
        Literal::List(_) => "List literal".to_string(),
        Literal::Character(_) => format!("Character: `{rendered}`"),
    };
    HoverInfo::new(info, span)
}

/// Hover for the field name of a state-field access (`self.count`): the
/// declared state type from the class hierarchy, when there is one.
fn field_hover_info(field: &Identifier, env: &HoverEnv<'_>) -> HoverInfo {
    // `inherited_field_type` returns a bare `EcoString` from
    // `ClassHierarchy`, not a resolved `InferredType`, so it
    // never carries a `TypeProvenance::Aliased` tag the way
    // `type_map`'s `InferredType`s do for a local/parameter
    // value. Re-resolve through
    // `AliasRegistry::resolve_display_name` when the declared
    // type names a registered alias so hovering a state field
    // *access* (`self someField`) shows `AliasName (expansion)`
    // too, matching local/parameter hover; fall back to the raw
    // annotation text otherwise.
    let field_type = match env.context {
        ClassContext::InstanceMethod(class) => env
            .hierarchy
            .inherited_field_type(class.name.name.as_str(), field.name.as_str()),
        ClassContext::StandaloneInstanceMethod(name) => env
            .hierarchy
            .inherited_field_type(name, field.name.as_str()),
        _ => None,
    };
    let contents = if let Some(ty) = field_type {
        // Alias lookup only applies to a bare `Simple` name — a
        // `Generic`/`Union`/etc. declared type was never a
        // registered alias name to begin with (ADR 0108 aliases
        // are single bare identifiers), so it falls straight
        // through to its own `Display`.
        let display: String = match &ty {
            beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType::Simple(name) => env
                .alias_registry
                .and_then(|registry| registry.resolve_display_name(name))
                .map_or_else(|| ty.to_string(), |s| s.to_string()),
            _ => ty.to_string(),
        };
        format!("`{} :: {display}`", field.name)
    } else {
        format!("`{}`", field.name)
    };
    HoverInfo::new(contents, field.span).with_documentation("_state variable_".to_string())
}

/// Hover inside a message send: the receiver, then the arguments (and the key
/// of a shape-aware keyed read), then the selector itself.
fn message_send_hover(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
    span: Span,
    offset: u32,
    env: &HoverEnv<'_>,
) -> Option<HoverInfo> {
    if let Some(hover) = hover_in_expr(receiver, offset, env) {
        return Some(hover);
    }
    if let Some(hover) = named_message_hover(receiver, selector, arguments, offset, env) {
        return Some(hover);
    }
    // ADR 0147: the key of a shape-aware keyed read (`o at: #port`)
    // shows that key's value type.
    if let (Some(key_arg), Some(receiver_ty)) =
        (arguments.first(), type_of_parsed(env.type_map, receiver))
    {
        let key_span = key_arg.span();
        if CursorBound::Within.contains(key_span, offset)
            && let Some(text) =
                shape_keys::keyed_send_hover_text(&selector.name(), key_arg, receiver_ty)
        {
            return Some(HoverInfo::new(text, key_span));
        }
    }
    if let Some(hover) = arguments
        .iter()
        .find_map(|arg| hover_in_expr(arg, offset, env))
    {
        return Some(hover);
    }

    // At this point we know we're not hovering over the receiver or any argument.
    // Compute a more precise selector span based on selector type.
    let receiver_span = receiver.span();
    let selector_span = match selector {
        // For unary and binary messages, the selector appears between the end
        // of the receiver and the start of the first argument (if any), or
        // up to the end of the message send when there are no arguments.
        MessageSelector::Unary(_) | MessageSelector::Binary(_) => {
            let end = arguments
                .first()
                .map_or_else(|| span.end(), |arg| arg.span().start());
            Span::new(receiver_span.end(), end)
        }
        // For keyword messages, selector parts are interleaved with arguments.
        // We approximate by treating any position within the message send span
        // (that's not the receiver or an argument) as being over the selector,
        // and use the full span.
        MessageSelector::Keyword(_) => span,
    };
    if !(offset >= selector_span.start() && offset < selector_span.end()) {
        return None;
    }
    if let Some(hover) = resolved_selector_hover_info(
        receiver,
        selector,
        selector_span,
        env.context,
        env.hierarchy,
        env.type_map,
        env.native_types,
    ) {
        return Some(hover);
    }
    Some(selector_hover_info(selector, selector_span))
}

/// Hover on the symbol of `self watch: job then: #ended:reason:` (ADR 0172 §3):
/// the method that it names, as on a send of it to `self`.
fn named_message_hover(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
    offset: u32,
    env: &HoverEnv<'_>,
) -> Option<HoverInfo> {
    let (name, span) =
        beamtalk_core::actor_send_forms::message_named_to_self(receiver, selector, arguments)?;
    if !CursorBound::Within.contains(span, offset) {
        return None;
    }
    resolved_selector_hover_info(
        receiver,
        &MessageSelector::from_symbol(name)?,
        span,
        env.context,
        env.hierarchy,
        env.type_map,
        env.native_types,
    )
}

/// Hover inside a cascade: the receiver, then each later message's arguments
/// and selector.
fn cascade_hover(
    receiver: &Expression,
    messages: &[CascadeMessage],
    offset: u32,
    env: &HoverEnv<'_>,
) -> Option<HoverInfo> {
    if let Some(hover) = hover_in_expr(receiver, offset, env) {
        return Some(hover);
    }
    for msg in messages {
        let shared = beamtalk_core::ast_walker::cascade_shared_receiver(receiver);
        if let Some(hover) = named_message_hover(shared, &msg.selector, &msg.arguments, offset, env)
        {
            return Some(hover);
        }
        if let Some(hover) = msg
            .arguments
            .iter()
            .find_map(|arg| hover_in_expr(arg, offset, env))
        {
            return Some(hover);
        }
        // The selector region runs from the message start to its first
        // argument (or the message end); hover only there.
        let selector_end = msg
            .arguments
            .first()
            .map_or_else(|| msg.span.end(), |arg| arg.span().start());
        if offset >= msg.span.start() && offset < selector_end {
            let selector_span = Span::new(msg.span.start(), selector_end);
            if let Some(hover) = resolved_selector_hover_info(
                receiver,
                &msg.selector,
                selector_span,
                env.context,
                env.hierarchy,
                env.type_map,
                env.native_types,
            ) {
                return Some(hover);
            }
            return Some(selector_hover_info(&msg.selector, selector_span));
        }
    }
    None
}

fn resolved_selector_hover_info(
    receiver: &Expression,
    selector: &MessageSelector,
    span: Span,
    context: &ClassContext<'_>,
    hierarchy: &ClassHierarchy,
    type_map: &TypeMap,
    native_types: Option<&NativeTypeRegistry>,
) -> Option<HoverInfo> {
    // The receiver as analysis sees it (BT-4237): `(self) foo` resolves like
    // `self foo`, and its type is the type map's entry for that node.
    let receiver = canonical_operand(receiver);
    let selector_name = selector.name();
    let (receiver_class, class_side) =
        resolve_receiver_class(receiver, context, hierarchy, type_map)?;

    // ADR 0075 Phase 4: FFI hover for ErlangModule receivers.
    // When hovering over a selector on an ErlangModule<module_name>, look up
    // the function signature in NativeTypeRegistry and display typed info.
    if receiver_class == "ErlangModule" {
        return ffi_selector_hover_info(
            receiver,
            &selector_name,
            selector,
            span,
            type_map,
            native_types,
        );
    }

    let method = if class_side {
        hierarchy.find_class_method(receiver_class.as_str(), selector_name.as_str())?
    } else {
        hierarchy.find_method(receiver_class.as_str(), selector_name.as_str())?
    };

    let dispatch = if class_side {
        "class-side"
    } else {
        "instance-side"
    };
    let typed_sig = method_info_signature(method);
    let summary = format!("```beamtalk\n{typed_sig}\n```");

    let mut resolution_context = format!(
        "Resolved on `{receiver_class}` (defined in `{}`)",
        method.defined_in
    );
    // ADR 0127 §12: trait provenance. `origin` is `None` for class-body
    // methods (including overrides of a provided selector), so those hover
    // exactly as before.
    if let Some(origin) = method.origin.as_deref() {
        resolution_context = format!("{resolution_context}\n\n*provided by* `{origin}`");
    }
    let mut meta = dispatch.to_string();
    if method.is_sealed {
        meta.push_str(", sealed");
    }
    // Show visibility annotation for internal methods (ADR 0071)
    if method.is_internal {
        meta.push_str(", internal");
    }
    let meta_line = format!("_{meta}_");
    let existing_doc = method
        .doc
        .as_deref()
        .map(beamtalk_core::doc_extract::strip_skip_markers);
    let doc = match existing_doc.as_deref() {
        Some(existing) => format!("{existing}\n\n{resolution_context}\n\n{meta_line}"),
        None => format!("{resolution_context}\n\n{meta_line}"),
    };
    Some(
        HoverInfo::new(summary, span)
            .with_documentation(doc)
            .with_resolved_class(receiver_class.clone()),
    )
}

/// Builds hover info for an FFI call selector (ADR 0075 Phase 4).
///
/// Extracts the Erlang module name from the receiver's type map entry
/// (which is `ErlangModule<module_name>`), resolves the function name and
/// arity from the selector, and looks up the signature in `NativeTypeRegistry`.
fn ffi_selector_hover_info(
    receiver: &Expression,
    selector_name: &ecow::EcoString,
    selector: &MessageSelector,
    span: Span,
    type_map: &TypeMap,
    native_types: Option<&NativeTypeRegistry>,
) -> Option<HoverInfo> {
    // Extract the Erlang module name from the receiver's inferred type.
    // The receiver is typed as ErlangModule<module_name> by the type checker.
    let module_name = extract_erlang_module_name(receiver, type_map)?;

    // Extract the function name (first keyword) and arity.
    let function_name = selector_name
        .split(':')
        .next()
        .unwrap_or(selector_name.as_str());
    let arity = match selector {
        MessageSelector::Unary(_) => 0,
        MessageSelector::Binary(_) => 1,
        MessageSelector::Keyword(parts) => u8::try_from(parts.len()).unwrap_or(u8::MAX),
    };

    // Look up in NativeTypeRegistry for typed signature
    let sig = native_types.and_then(|reg| reg.lookup(&module_name, function_name, arity));

    let summary = if let Some(sig) = sig {
        format!("```beamtalk\n{}\n```", sig.display_signature())
    } else {
        // Fallback: show untyped FFI call info
        format!("```beamtalk\nErlang {module_name} {selector_name}\n```")
    };

    let provenance = if let Some(sig) = sig {
        match sig.provenance {
            beamtalk_core::semantic_analysis::type_checker::TypeProvenance::Extracted => {
                "auto-extracted from `.beam`"
            }
            beamtalk_core::semantic_analysis::type_checker::TypeProvenance::Declared(_) => {
                "from stub file"
            }
            _ => "native type registry",
        }
    } else {
        "no type info available"
    };

    let doc =
        format!("Erlang FFI: `{module_name}:{function_name}/{arity}`\n\n_Source: {provenance}_");
    Some(HoverInfo::new(summary, span).with_documentation(doc))
}

/// Extracts the Erlang module name from an `ErlangModule<module_name>` receiver.
///
/// Checks the type map for the receiver's inferred type, which should be
/// `Known { class_name: "ErlangModule", type_args: [Known { class_name: "lists" }] }`.
/// Falls back to checking if the receiver is a `MessageSend` with `Erlang` class
/// reference (for direct `Erlang lists reverse:` patterns).
fn extract_erlang_module_name(receiver: &Expression, type_map: &TypeMap) -> Option<String> {
    // First try the type map
    if let Some(InferredType::Known { type_args, .. }) = type_of_parsed(type_map, receiver)
        && let Some(InferredType::Known { class_name, .. }) = type_args.first()
    {
        return Some(class_name.to_string());
    }

    // Fall back to AST inspection for `Erlang <module>` pattern:
    // The outer expression has an inner MessageSend where receiver is ClassReference "Erlang"
    // and selector is Unary(module_name). But in that case, `receiver` here IS the inner
    // `Erlang lists` message send, so we look at it directly.
    if let Expression::MessageSend {
        receiver: inner_receiver,
        selector: MessageSelector::Unary(module_name),
        ..
    } = receiver
        && let Expression::ClassReference { name, .. } = inner_receiver.as_ref()
        && name.name == "Erlang"
    {
        return Some(module_name.to_string());
    }

    None
}

/// Formats a `MethodInfo` from the hierarchy as a typed signature string.
///
/// Uses `param_types` and `return_type` from the hierarchy.
/// Example output: `deposit: amount: Integer -> Integer`
/// Renders a resolved-call signature from a `ClassHierarchy::MethodInfo`.
/// Unlike [`method_signature`], `MethodInfo` carries only
/// resolved *types* per parameter, no parameter names (the hierarchy
/// doesn't retain them) — so each parameter renders as `keyword: Type`
/// (no ` :: `) rather than the declaration's `keyword name :: Type`. This
/// is the same shared core, driven by `SignatureParam { name: None, .. }`
/// (see the module's Family-B parity fixture in
/// `unparse::signature_text::tests`).
fn method_info_signature(
    method: &beamtalk_core::semantic_analysis::class_hierarchy::MethodInfo,
) -> String {
    use beamtalk_core::unparse::{
        SignatureParam, SignatureRenderOptions, SignatureSelector, render_signature_text,
    };

    let selector = method.selector.as_str();
    // `MethodInfo` types are structured `DeclaredType`s — render
    // once here (`Display` matches `TypeAnnotation::type_name` verbatim)
    // and hand the composer the text it contracts for.
    let return_type_text = method.return_type.as_ref().map(ToString::to_string);
    let return_type = return_type_text.as_deref();
    let param_type_texts = signature_text::param_type_texts(&method.param_types);

    if selector.contains(':') {
        // Keyword message: interleave keyword parts with param types.
        let keywords = signature_text::keyword_parts(selector);
        let params = signature_text::keyword_params(&keywords, &param_type_texts);
        render_signature_text(
            SignatureSelector::Params(&params),
            return_type,
            &SignatureRenderOptions::DISPLAY,
        )
    } else if method.arity == 1 {
        // Binary message
        let params = [SignatureParam {
            keyword: selector,
            name: None,
            type_text: param_type_texts.first().and_then(Option::as_deref),
        }];
        render_signature_text(
            SignatureSelector::Params(&params),
            return_type,
            &SignatureRenderOptions::DISPLAY,
        )
    } else {
        // Unary message
        render_signature_text(
            SignatureSelector::Unary(selector),
            return_type,
            &SignatureRenderOptions::DISPLAY,
        )
    }
}

/// Hover for a position on a `Parenthesized` node's own `(` or `)`: the
/// inner expression's type (BT-4237), the same type hovering the inner
/// expression shows. `None` when that type is not known.
fn parenthesized_hover_info(
    parenthesized: &Expression,
    span: Span,
    type_map: &TypeMap,
) -> Option<HoverInfo> {
    let ty = type_of_parsed(type_map, parenthesized)?.display_for_diagnostic()?;
    Some(HoverInfo::new(format!("Expression — Type: {ty}"), span))
}

/// Creates hover info for `self` based on the class context.
fn self_hover_info(span: Span, context: &ClassContext<'_>) -> HoverInfo {
    match context {
        ClassContext::InstanceMethod(class) => {
            HoverInfo::new(format!("self: `{}`", class.name.name), span).with_documentation(
                format!("Reference to the current `{}` instance", class.name.name),
            )
        }
        ClassContext::ClassMethod(class) => {
            HoverInfo::new(format!("self: `{} class`", class.name.name), span).with_documentation(
                format!(
                    "Reference to the `{}` class object (class-side method)",
                    class.name.name
                ),
            )
        }
        ClassContext::StandaloneInstanceMethod(name) => {
            HoverInfo::new(format!("self: `{name}`"), span)
                .with_documentation(format!("Reference to the current `{name}` instance"))
        }
        ClassContext::StandaloneClassMethod(name) => {
            HoverInfo::new(format!("self: `{name} class`"), span).with_documentation(format!(
                "Reference to the `{name}` class object (class-side method)"
            ))
        }
        ClassContext::ClassBody(_) | ClassContext::TopLevel => {
            HoverInfo::new("Keyword: `self` (current receiver)".to_string(), span)
        }
    }
}

/// Creates hover info for a class reference with hierarchy information.
///
/// When `package` is `Some`, the class is from a dependency package and the
/// hover shows "from package {name}" provenance (ADR 0070 Phase 5).
fn class_reference_hover_info(
    class_name: &ecow::EcoString,
    package: Option<&ecow::EcoString>,
    span: Span,
    hierarchy: &ClassHierarchy,
) -> HoverInfo {
    use std::fmt::Write;

    let mut info = format!("Class: `{class_name}`");

    // Show visibility annotation for internal classes (ADR 0071)
    if let Some(class_info) = hierarchy.get_class(class_name.as_str())
        && class_info.is_internal
    {
        let _ = write!(info, " (internal)");
    }

    // Show package provenance for dependency classes (ADR 0070 Phase 5)
    if let Some(pkg) = package {
        let _ = write!(info, " (from package `{pkg}`)");
    }

    if let Some(class_info) = hierarchy.get_class(class_name.as_str()) {
        // Add superclass info
        if let Some(ref superclass) = class_info.superclass {
            let _ = write!(info, "\n\nExtends: `{superclass}`");
        }

        // Add hierarchy chain
        let chain = hierarchy.superclass_chain(class_name.as_str());
        if !chain.is_empty() {
            let chain_str: Vec<&str> = chain.iter().map(ecow::EcoString::as_str).collect();
            let _ = write!(
                info,
                "\n\nHierarchy: {} → {}",
                class_name,
                chain_str.join(" → ")
            );
        }

        // Add state info with types
        if !class_info.state.is_empty() {
            let state_entries: Vec<String> = class_info
                .state
                .iter()
                .map(|s| {
                    let internal_tag = if class_info.internal_state.contains(s) {
                        " (internal)"
                    } else {
                        ""
                    };
                    if let Some(ty) = class_info.state_types.get(s) {
                        format!("{s}: {ty}{internal_tag}")
                    } else {
                        format!("{s}{internal_tag}")
                    }
                })
                .collect();
            let _ = write!(info, "\n\nState: {}", state_entries.join(", "));
        }

        // Add typed method summary (capped to avoid unwieldy hover popups)
        if !class_info.methods.is_empty() || !class_info.class_methods.is_empty() {
            const MAX_METHODS: usize = 10;
            let _ = write!(info, "\n\n**Methods:**");
            let total_instance = class_info.methods.len();
            for method in class_info.methods.iter().take(MAX_METHODS) {
                let sig = method_info_signature(method);
                let internal_tag = if method.is_internal {
                    " (internal)"
                } else {
                    ""
                };
                let _ = write!(info, "\n- `{sig}`{internal_tag}");
            }
            if total_instance > MAX_METHODS {
                let _ = write!(
                    info,
                    "\n- ...and {} more instance methods",
                    total_instance - MAX_METHODS
                );
            }
            let remaining_slots = MAX_METHODS.saturating_sub(total_instance);
            let class_display = if remaining_slots > 0 {
                remaining_slots
            } else {
                2 // Always show at least a couple class-side methods
            };
            let total_class = class_info.class_methods.len();
            for method in class_info.class_methods.iter().take(class_display) {
                let sig = method_info_signature(method);
                let internal_tag = if method.is_internal { ", internal" } else { "" };
                let _ = write!(info, "\n- `{sig}` (class{internal_tag})");
            }
            if total_class > class_display {
                let _ = write!(
                    info,
                    "\n- ...and {} more class methods",
                    total_class - class_display
                );
            }
        }
    }

    HoverInfo::new(info, span).with_class_name(class_name.clone())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ByteOffset;
    use beamtalk_core::semantic_analysis::ClassHierarchy;
    use beamtalk_core::source_analysis::{lex_with_eof, parse};

    /// Parse source and compute hover with a fresh hierarchy.
    fn hover_at(source: &str, position: Position) -> Option<HoverInfo> {
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        compute_hover(&module, source, position, &hierarchy, None, None, None)
    }

    /// Converts a byte offset (as returned by `str::find`/`str::rfind`) to a
    /// `Position`, for test convenience.
    fn pos_at(source: &str, offset: usize) -> Position {
        let offset = u32::try_from(offset).expect("test source under 4GB");
        Position::from_byte_offset(source, ByteOffset::new(offset)).unwrap()
    }

    #[test]
    fn selector_span_ignores_the_same_letters_inside_an_earlier_word() {
        // BT-5079: `in` sits inside the modifier `internal`.
        let source = "Object subclass: Foo\n  internal in => 1\n";
        let (module, _) = parse(lex_with_eof(source));
        let method = &module.classes[0].methods[0];
        let span = selector_span_in_method_signature(method, source).expect("span");
        assert_eq!(&source[span.start() as usize..span.end() as usize], "in");
        assert_eq!(span.start() as usize, source.find(" in =>").unwrap() + 1);
    }

    #[test]
    fn hover_on_a_dictionary_method_sent_to_a_map_literal() {
        // BT-4731: a symbol-keyed literal infers a shape; its sends still
        // resolve against `Dictionary`.
        let hover = hover_at("#{#a => 1} keys", Position::new(0, 12))
            .expect("hover on `keys` of a map literal");
        assert!(hover.contents.contains("keys"), "{}", hover.contents);
    }

    #[test]
    fn compute_hover_on_identifier() {
        let hover = hover_at("x := 42", Position::new(0, 0));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(hover.contents.contains('x'));
    }

    #[test]
    fn compute_hover_on_integer_literal() {
        // Position 5 is at "42"
        let hover = hover_at("x := 42", Position::new(0, 5));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(hover.contents.contains("42"));
    }

    #[test]
    fn compute_hover_on_string_literal() {
        // Position 5 is at the string
        let hover = hover_at(r#"x := "hello""#, Position::new(0, 5));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(hover.contents.contains("String"));
    }

    #[test]
    fn compute_hover_inside_tuple_literal_element() {
        // ADR 0136: hover descends into tuple-literal elements.
        let src = r#"x := {#a, "hello"}"#;
        let hover = hover_at(src, pos_at(src, src.find("\"hello").unwrap())).expect("hover");
        assert!(hover.contents.contains("String"), "got: {}", hover.contents);
        let hover = hover_at(src, pos_at(src, src.find('{').unwrap())).expect("hover");
        assert!(
            hover.contents.contains("Tuple literal with 2 elements"),
            "got: {}",
            hover.contents
        );
    }

    #[test]
    fn compute_hover_cursor_at_end_of_token_is_not_on_it() {
        // Hover uses the `Within` rule: the offset just past the last character
        // of `42` (the newline) is not on it; the last character is.
        let src = "x := 42\ny := 1";
        assert!(hover_at(src, Position::new(0, 6)).is_some());
        assert!(hover_at(src, Position::new(0, 7)).is_none());
    }

    #[test]
    fn compute_hover_inside_destructure_value_and_list_element() {
        // Containers the walker descends through: a destructuring assignment's
        // value, and a list literal's elements.
        let src = "{a, b} := #(1, \"hi\")";
        let hover = hover_at(src, pos_at(src, src.find("\"hi").unwrap())).expect("hover");
        assert!(hover.contents.contains("String"), "got: {}", hover.contents);
    }

    #[test]
    fn compute_hover_outside_expr_returns_none() {
        // Position 100 is way out of bounds
        let hover = hover_at("x := 42", Position::new(10, 0));
        assert!(hover.is_none());
    }

    // --- ADR 0103: sendability tier hover ---

    #[test]
    fn hover_shows_sendableref_for_pid() {
        let src = "Object subclass: M\n  run: p :: Pid =>\n    p printString\n";
        // Line 2, col 4 is the `p` use in the body.
        let hover = hover_at(src, Position::new(2, 4)).expect("hover");
        assert!(
            hover.contents.contains("Sendability: SendableRef"),
            "expected SendableRef tier, got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_shows_composed_handle_scope_for_value() {
        // Wrapper is a Value carrying a Port field — it inherits
        // HandleScoped(#process) structurally, and hover must say so.
        let src = "typed Value subclass: Wrapper\n  field: p :: Port = nil\n\n\
                   Object subclass: M\n  run: w :: Wrapper =>\n    w printString\n";
        // Line 5, col 4 is the `w` use in the body.
        let hover = hover_at(src, Position::new(5, 4)).expect("hover");
        assert!(
            hover
                .contents
                .contains("Sendability: HandleScoped(#process)"),
            "expected composed HandleScoped(#process) tier, got: {}",
            hover.contents
        );
    }

    /// An alias-typed field (`type PortAlias = Port`) composes its
    /// sendability tier through the alias's expansion when `compute_hover`'s
    /// `alias_registry` is threaded all the way through to `hover_tier_label`,
    /// instead of silently omitting the tier line for the opaque alias name.
    #[test]
    fn hover_shows_composed_handle_scope_for_alias_typed_value_field() {
        use beamtalk_core::semantic_analysis::alias_registry::AliasRegistry;
        use beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry;

        let src = "type PortAlias = Port\ntyped Value subclass: Wrapper\n  field: p :: PortAlias = nil\n\n\
                   Object subclass: M\n  run: w :: Wrapper =>\n    w printString\n";
        let tokens = lex_with_eof(src);
        let (module, parse_diags) = parse(tokens);
        assert!(parse_diags.is_empty(), "parse failed: {parse_diags:?}");
        let hierarchy = ClassHierarchy::build(&module).0;
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);
        assert!(diags.is_empty(), "unexpected alias diagnostics: {diags:?}");

        // Line 6, col 4 is the `w` use in the body.
        let hover = compute_hover(
            &module,
            src,
            Position::new(6, 4),
            &hierarchy,
            None,
            Some(&std::sync::Arc::new(registry.clone())),
            None,
        )
        .expect("hover");
        assert!(
            hover
                .contents
                .contains("Sendability: HandleScoped(#process)"),
            "expected composed HandleScoped(#process) tier through the alias, got: {}",
            hover.contents
        );

        // Without the registry, the alias name stays opaque and the tier
        // silently falls back to Unknown (no tier line) — the fallback
        // this test guards against regressing back to.
        let hover_no_registry = compute_hover(
            &module,
            src,
            Position::new(6, 4),
            &hierarchy,
            None,
            None,
            None,
        )
        .expect("hover");
        assert!(
            !hover_no_registry.contents.contains("Sendability:"),
            "without the registry the tier should stay silent (Unknown), got: {}",
            hover_no_registry.contents
        );
    }

    #[test]
    fn hover_on_optional_map_key_binding_shows_nil_widened_type() {
        // ADR 0155: `?#a => v` over `#{?#a => Integer}` binds `Integer | Nil`;
        // with a fitting default it binds `Integer`.
        let src = "Object subclass: M\n  run: o :: #{?#a => Integer} =>\n    #{?#a => v, ?#a => w = 0} := o\n    v printString\n    w printString\n";
        let v = hover_at(src, Position::new(3, 4)).expect("hover on v");
        assert!(v.contents.contains("Integer | Nil"), "got: {}", v.contents);
        let w = hover_at(src, Position::new(4, 4)).expect("hover on w");
        assert!(
            w.contents.contains("Integer") && !w.contents.contains("Nil"),
            "got: {}",
            w.contents
        );
    }

    #[test]
    fn hover_on_optional_map_key_pattern_variable_names_it() {
        // The binding site of an optional key is a pattern variable like any other.
        let src = "x match: [#{?#port => p = 80} -> p]";
        let col = u32::try_from(src.find("p =").expect("binding")).expect("small");
        let hover = hover_at(src, Position::new(0, col)).expect("hover on p");
        assert!(hover.contents.contains("`p`"), "got: {}", hover.contents);
    }

    #[test]
    fn hover_omits_tier_for_sendable() {
        let src = "Object subclass: M\n  run: n :: Integer =>\n    n printString\n";
        let hover = hover_at(src, Position::new(2, 4)).expect("hover");
        assert!(
            !hover.contents.contains("Sendability:"),
            "Sendable values must not show a tier line, got: {}",
            hover.contents
        );
    }

    #[test]
    fn compute_hover_on_binary_message() {
        // Position 7 is at the "+" operator
        let hover = hover_at("x := 3 + 4", Position::new(0, 7));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Binary message") || hover.contents.contains("```beamtalk"),
            "Unexpected hover contents: {}",
            hover.contents
        );
        assert!(hover.contents.contains('+') || hover.contents.contains("arity"));
    }

    #[test]
    fn compute_hover_on_unary_message() {
        // Position 9 is at "size"
        let hover = hover_at("x := obj size", Position::new(0, 9));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Unary message") || hover.contents.contains("Method:"),
            "Unexpected hover contents: {}",
            hover.contents
        );
        assert!(hover.contents.contains("size") || hover.contents.contains("arity"));
    }

    #[test]
    fn hover_on_resolved_keyword_call_site_shows_method_resolution() {
        let source = "Object subclass: Counter\n  increment => 1\n\nCounter new increment";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let selector_offset = source.rfind("increment").unwrap();
        let pos = pos_at(source, selector_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(hover.is_some(), "Should hover call-site selector");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("```beamtalk"),
            "Unexpected hover contents: {}",
            hover.contents
        );
        assert!(
            hover
                .documentation
                .as_deref()
                .unwrap_or_default()
                .contains("Resolved on `Counter`"),
            "Unexpected hover documentation: {:?}",
            hover.documentation
        );
    }

    /// BT-5095: the rendered markdown is exactly what it was before hover
    /// started carrying structured class data.
    #[test]
    fn class_hover_markdown_is_unchanged_and_carries_class_name() {
        let source = "Object subclass: Counter\n  increment => 1\n\nCounter new";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let pos = pos_at(source, source.rfind("Counter").unwrap());
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None).unwrap();
        assert_eq!(
            hover.contents.as_str(),
            "Class: `Counter`\n\nExtends: `Object`\n\nHierarchy: Counter → Object → ProtoObject\n\n**Methods:**\n- `increment -> Integer`"
        );
        assert_eq!(hover.documentation, None);
        assert_eq!(hover.class_name.as_deref(), Some("Counter"));
        assert!(!hover.method_resolved);
    }

    #[test]
    fn method_hover_markdown_is_unchanged_and_carries_resolved_class() {
        let source = "Object subclass: Counter\n  increment => 1\n\nCounter new increment";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let pos = pos_at(source, source.rfind("increment").unwrap());
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None).unwrap();
        assert_eq!(
            hover.contents.as_str(),
            "```beamtalk\nincrement -> Integer\n```"
        );
        assert_eq!(
            hover.documentation.as_deref(),
            Some("Resolved on `Counter` (defined in `Counter`)\n\n_instance-side_")
        );
        assert_eq!(hover.class_name.as_deref(), Some("Counter"));
        assert!(hover.method_resolved);
    }

    #[test]
    fn hover_without_a_class_has_no_class_name() {
        let hover = hover_at("x := 42", Position::new(0, 0)).unwrap();
        assert_eq!(hover.class_name, None);
        assert!(!hover.method_resolved);
    }

    #[test]
    fn compute_hover_on_class_reference() {
        // Position 0 is at "Counter"
        let hover = hover_at("Counter spawn", Position::new(0, 0));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(hover.contents.contains("Class: `Counter`"));
    }

    #[test]
    fn compute_hover_on_class_reference_camelcase() {
        // Position 0 is at "MyCounterActor"
        let hover = hover_at("MyCounterActor spawn", Position::new(0, 0));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(hover.contents.contains("Class: `MyCounterActor`"));
    }

    #[test]
    fn hover_on_package_qualified_class_reference() {
        // Package-qualified class references show provenance
        let source = "json@Parser new";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::with_builtins();

        // Position at "Parser" (after "json@")
        let pos = Position::new(0, 5);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(hover.is_some(), "Should hover on package-qualified class");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Class: `Parser`"),
            "Should contain class name: {}",
            hover.contents
        );
        assert!(
            hover.contents.contains("from package `json`"),
            "Should show package provenance: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_unqualified_class_reference_no_package() {
        // Unqualified class references should NOT show package provenance
        let hover = hover_at("Counter spawn", Position::new(0, 0));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(
            !hover.contents.contains("from package"),
            "Unqualified class should not show package: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_primitive_quoted() {
        use beamtalk_core::ast::Expression;
        use beamtalk_core::source_analysis::Span;

        let ctx = ClassContext::TopLevel;
        let hierarchy = ClassHierarchy::with_builtins();

        let expr = Expression::Primitive {
            name: "erlang_add".into(),
            is_quoted: true,
            is_intrinsic: false,
            is_inferred: false,
            no_user_code: false,
            span: Span::new(0, 22),
        };
        let hover = find_hover_in_expr(&expr, 5, &ctx, &hierarchy, &TypeMap::new(), None, None);
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(hover.contents.contains("`@primitive \"erlang_add\"`"));
    }

    #[test]
    fn hover_on_primitive_unquoted() {
        use beamtalk_core::ast::Expression;
        use beamtalk_core::source_analysis::Span;

        let ctx = ClassContext::TopLevel;
        let hierarchy = ClassHierarchy::with_builtins();

        let expr = Expression::Primitive {
            name: "size".into(),
            is_quoted: false,
            is_intrinsic: false,
            is_inferred: false,
            no_user_code: false,
            span: Span::new(0, 15),
        };
        let hover = find_hover_in_expr(&expr, 5, &ctx, &hierarchy, &TypeMap::new(), None, None);
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(hover.contents.contains("`@primitive size`"));
        assert!(!hover.contents.contains("'size'"));
    }

    #[test]
    fn hover_on_self_in_instance_method() {
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // "self" appears at offset 59 in the method body
        // Find the exact offset of "self" in the source
        let self_offset = source.find("self.count").unwrap();
        let pos = pos_at(source, self_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(hover.is_some(), "Should find hover for self");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("self: `Counter`"),
            "Should show 'self: Counter', got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_self_in_class_method() {
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  class withInitial: n => self new: #{count => n}\n\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // Find "self" in the class method body
        let class_method_self = source.find("self new:").unwrap();
        let pos = pos_at(source, class_method_self);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(
            hover.is_some(),
            "Should find hover for self in class method"
        );
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("self: `Counter class`"),
            "Should show 'self: Counter class', got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_class_reference_shows_hierarchy() {
        // Use "Counter spawn" as top-level expression after class definition
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\nCounter spawn";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // Find the position of the top-level "Counter" reference
        let counter_pos = source.rfind("Counter").unwrap();
        let pos = pos_at(source, counter_pos);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(hover.is_some(), "Should find hover for Counter reference");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Class: `Counter`"),
            "Should show class name, got: {}",
            hover.contents
        );
        assert!(
            hover.contents.contains("Extends: `Actor`"),
            "Should show superclass, got: {}",
            hover.contents
        );
        assert!(
            hover.contents.contains("State: count"),
            "Should show state variables, got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_state_declaration_name() {
        let source = "Object subclass: Counter\n  /// The current count\n  state: count :: Integer = 0\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let offset = source.find("count ::").unwrap();
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(hover.is_some(), "Should hover state declaration name");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("`count :: Integer`"),
            "Should show name and type, got: {}",
            hover.contents
        );
        assert!(
            hover
                .documentation
                .as_deref()
                .unwrap_or_default()
                .contains("The current count"),
            "Should show doc comment, got: {:?}",
            hover.documentation
        );
        assert!(
            hover
                .documentation
                .as_deref()
                .unwrap_or_default()
                .contains("state variable"),
            "Should show state variable label, got: {:?}",
            hover.documentation
        );
    }

    #[test]
    fn hover_on_state_declaration_name_no_doc() {
        let source = "Object subclass: Counter\n  state: count = 0\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let offset = source.find("count =").unwrap();
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(
            hover.is_some(),
            "Should hover undocumented state declaration"
        );
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("`count`"),
            "Should show name, got: {}",
            hover.contents
        );
        assert!(
            hover
                .documentation
                .as_deref()
                .unwrap_or_default()
                .contains("state variable"),
            "Should show state variable label, got: {:?}",
            hover.documentation
        );
    }

    #[test]
    fn hover_on_late_state_declaration_name() {
        // BT-3550 (ADR 0124 §9): hover on a `late` declaration must show
        // `late` — it changes the slot's contract (legitimately unassigned
        // after `initialize`), so hiding it would show a plain, misleading
        // `proc :: Subprocess` declaration.
        let source =
            "Actor subclass: CodexClient\n  late state: proc :: Subprocess\n  launch => self.proc";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let offset = source.find("proc ::").unwrap();
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(hover.is_some(), "Should hover late state declaration name");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("`late proc :: Subprocess`"),
            "Should show `late` before the name, got: {}",
            hover.contents
        );
        assert!(
            hover
                .documentation
                .as_deref()
                .unwrap_or_default()
                .contains("late state variable"),
            "Should show the late state variable label, got: {:?}",
            hover.documentation
        );
    }

    #[test]
    fn hover_shows_that_a_field_is_internal() {
        // BT-7391 (ADR 0071): at the declaration, and in the summary of the class.
        let source = "Actor subclass: Machine\n  late internal state: gears :: Gears\n\nMachine";
        let (module, _) = parse(lex_with_eof(source));
        let hierarchy = ClassHierarchy::build(&module).0;
        let hover_on = |text: &str| {
            let pos = pos_at(source, source.rfind(text).unwrap());
            compute_hover(&module, source, pos, &hierarchy, None, None, None).expect("hover")
        };

        let declaration = hover_on("gears ::");
        assert!(
            declaration
                .contents
                .contains("`internal late gears :: Gears`"),
            "{}",
            declaration.contents
        );
        let documentation = declaration.documentation.unwrap_or_default();
        assert!(
            documentation.contains("_internal late state variable_"),
            "{documentation}"
        );
        let class = hover_on("Machine").contents;
        assert!(class.contains("gears: Gears (internal)"), "{class}");
    }

    #[test]
    fn hover_on_builtin_class_reference_shows_hierarchy() {
        let hover = hover_at("Integer class", Position::new(0, 0));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(hover.contents.contains("Class: `Integer`"));
        assert!(hover.contents.contains("Extends: `Number`"));
    }

    #[test]
    fn hover_on_self_at_top_level() {
        let source = "self doSomething";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let hover = compute_hover(
            &module,
            source,
            Position::new(0, 0),
            &hierarchy,
            None,
            None,
            None,
        );
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Keyword: `self`"),
            "Top-level self should show generic info, got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_identifier_shows_inferred_type() {
        let source = "x := 42\nx";
        let hover = hover_at(source, Position::new(1, 0));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Type: Integer"),
            "Should show inferred type Integer, got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_singleton_eq_false_branch_shows_negation() {
        // ADR 0102 §1/§4 ("REPL session"): the false branch of a
        // singleton-eq test narrows via `difference` to a `Negation` — hover
        // must render it as `Symbol \ #foo`, not fall back to the bare
        // `Symbol` declared type.
        //
        // Uses `=:=` (strict equality) rather than bare `=`: the narrowing
        // detector (`singleton_eq.rs`) recognises both identically, but only
        // `=:=` has a binding power entry in the expression parser's Pratt
        // table (`binary_binding_power`) — bare `=` is not currently wired
        // into binary-expression parsing (it appears only as `field: x =
        // default` syntax), so it cannot be used here.
        let source = "x :: Symbol := #other\n(x =:= #foo) ifFalse: [x]";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // Position at the `x` inside the `ifFalse:` block, not the
        // declaration or the guard.
        let offset = source.rfind("[x]").unwrap() + 1;
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(hover.is_some(), "Should hover on narrowed `x`");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Type: Symbol \\ #foo"),
            "Should show narrowed Negation type `Symbol \\ #foo`, got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_untyped_identifier_no_type_annotation() {
        // Variable not yet assigned — should show identifier without type
        let source = "x";
        let hover = hover_at(source, Position::new(0, 0));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Identifier: `x`"),
            "Should show identifier, got: {}",
            hover.contents
        );
        assert!(
            !hover.contents.contains("Type:"),
            "Should NOT show type for unknown identifier, got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_string_variable_shows_type() {
        let source = "x := \"hello\"\nx";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let hover = compute_hover(
            &module,
            source,
            Position::new(1, 0),
            &hierarchy,
            None,
            None,
            None,
        );
        assert!(hover.is_some(), "Should find hover");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Type: String"),
            "Should show inferred type String, got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_self_in_standalone_instance_method() {
        let source = "Counter >> increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let self_offset = source.find("self.count").unwrap();
        let pos = pos_at(source, self_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(
            hover.is_some(),
            "Should find hover for self in standalone method"
        );
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("self: `Counter`"),
            "Should show 'self: Counter', got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_self_in_standalone_class_method() {
        let source = "Counter class >> withInitial: n => self new: #{count => n}";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let self_offset = source.find("self new:").unwrap();
        let pos = pos_at(source, self_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(
            hover.is_some(),
            "Should find hover for self in standalone class method"
        );
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("self: `Counter class`"),
            "Should show 'self: Counter class', got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_method_declaration_selector_unary() {
        let source = "Object subclass: Counter\n  state: value = 0\n\n  increment => self.value := self.value + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let selector_offset = source.find("increment =>").unwrap();
        let pos = pos_at(source, selector_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(hover.is_some(), "Should hover method declaration selector");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("increment"),
            "Unexpected hover contents: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_declaration_in_sealed_class_shows_sealed_without_keyword() {
        // BT-5008: a method of a sealed class hovers as sealed whether or not it
        // carries the keyword; an open class's plain method does not.
        let hover_meta = |source: &str, needle: &str| {
            let (module, _) = parse(lex_with_eof(source));
            let hierarchy = ClassHierarchy::build(&module).0;
            let pos = pos_at(source, source.find(needle).unwrap());
            let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
            let hover = hover.expect("hover on declaration");
            format!("{} {:?}", hover.contents, hover.documentation)
        };
        let sealed = "sealed Object subclass: Leaf\n  value => 42\n  class make => 1";
        assert!(hover_meta(sealed, "value =>").contains("sealed"));
        assert!(hover_meta(sealed, "make =>").contains("sealed"));
        let open = "Object subclass: Open\n  value => 42";
        assert!(!hover_meta(open, "value =>").contains("sealed"));
    }

    #[test]
    fn hover_on_method_declaration_selector_keyword() {
        let source = "Object subclass: Counter\n  at: index put: value => value";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let selector_offset = source.find("at:").unwrap();
        let pos = pos_at(source, selector_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(hover.is_some(), "Should hover keyword declaration selector");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("at: index put: value"),
            "Unexpected hover contents: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_method_declaration_typed_parameter_name_with_colon() {
        let source = "Object subclass: Boolean\n  and: aBlock :: Block -> Boolean => self ifTrue: aBlock ifFalse: [false]";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let param_offset = source.find("aBlock ::").unwrap();
        let pos = pos_at(source, param_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(hover.is_some(), "Should hover typed parameter name");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Parameter: `aBlock`"),
            "Unexpected hover contents: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_method_declaration_parameter_type_and_return_type() {
        let source = "Object subclass: Boolean\n  and: aBlock :: Block -> Boolean => self ifTrue: aBlock ifFalse: [false]";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let param_type_offset = source.find("Block ->").unwrap();
        let param_type_pos = pos_at(source, param_type_offset);
        let param_type_hover = compute_hover(
            &module,
            source,
            param_type_pos,
            &hierarchy,
            None,
            None,
            None,
        );
        assert!(param_type_hover.is_some(), "Should hover parameter type");
        let param_type_hover = param_type_hover.unwrap();
        assert!(
            param_type_hover
                .contents
                .contains("Type annotation: `Block`"),
            "Unexpected parameter type hover: {}",
            param_type_hover.contents
        );

        let return_type_offset = source.find("-> Boolean").unwrap() + 3;
        let return_type_pos = pos_at(source, return_type_offset);
        let return_type_hover = compute_hover(
            &module,
            source,
            return_type_pos,
            &hierarchy,
            None,
            None,
            None,
        );
        assert!(return_type_hover.is_some(), "Should hover return type");
        let return_type_hover = return_type_hover.unwrap();
        assert!(
            return_type_hover
                .contents
                .contains("Return type: `Boolean`"),
            "Unexpected return type hover: {}",
            return_type_hover.contents
        );
    }

    #[test]
    fn hover_docs_carry_no_skip_marker() {
        // BT-6252: class, method and state hovers show docs without `btskip` markers.
        let source = "/// Class doc.\n/// <!-- btskip: illustrative -->\n/// ```beamtalk\n/// 1 // => 1\n/// ```\nObject subclass: Counter\n  /// State doc.\n  /// <!-- btskip: state reason -->\n  state: n :: Integer = 0\n\n  /// Increments.\n  /// <!-- btskip: BUG: method reason -->\n  /// ```beamtalk\n  /// 1 // => 1\n  /// ```\n  increment -> Integer => 1";
        let (module, _) = parse(lex_with_eof(source));
        let hierarchy = ClassHierarchy::build(&module).0;
        for (needle, expect) in [
            ("Counter\n", "Class doc."),
            ("increment ->", "Increments."),
            ("n ::", "State doc."),
        ] {
            let pos = pos_at(source, source.find(needle).unwrap());
            let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None)
                .unwrap_or_else(|| panic!("no hover for {needle}"));
            let doc = hover.documentation.as_deref().unwrap_or_default();
            assert!(doc.contains(expect), "{needle}: {doc}");
            assert!(!doc.contains("btskip"), "{needle}: {doc}");
        }
    }

    #[test]
    fn hover_strips_marker_line_inside_code_fence_too() {
        // BT-6252 decision: `strip_skip_markers` is line-based, so a marker line inside
        // a fence is removed as well. Pinned so a change to the shared helper is deliberate.
        let source = "Object subclass: Counter\n  /// Doc.\n  /// ```text\n  /// <!-- btskip: in fence -->\n  /// ```\n  increment -> Integer => 1";
        let (module, _) = parse(lex_with_eof(source));
        let hierarchy = ClassHierarchy::build(&module).0;
        let pos = pos_at(source, source.find("increment ->").unwrap());
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None).unwrap();
        let doc = hover.documentation.as_deref().unwrap_or_default();
        assert!(!doc.contains("btskip"), "{doc}");
        assert!(doc.contains("```text"), "{doc}");
    }

    #[test]
    fn hover_on_method_declaration_selector_prefers_doc_comment() {
        let source = "Object subclass: Counter\n  /// Increments the counter by one\n  increment -> Integer => 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let selector_offset = source.find("increment ->").unwrap();
        let pos = pos_at(source, selector_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(hover.is_some(), "Should hover declaration selector");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("increment -> Integer"),
            "Unexpected hover contents: {}",
            hover.contents
        );
        assert!(
            hover
                .documentation
                .as_deref()
                .unwrap_or_default()
                .contains("Increments the counter by one"),
            "Expected doc comment in hover documentation, got: {:?}",
            hover.documentation
        );
    }

    #[test]
    fn hover_on_superclass_name_in_class_declaration() {
        let source = "Object subclass: Counter\n  increment => 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let object_offset = source.find("Object").unwrap();
        let pos = pos_at(source, object_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(hover.is_some(), "Should hover superclass identifier");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Class: `Object`"),
            "Unexpected hover contents: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_class_name_in_class_declaration() {
        let source = "Object subclass: Counter\n  increment => 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let class_offset = source.find("Counter").unwrap();
        let pos = pos_at(source, class_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);

        assert!(hover.is_some(), "Should hover class declaration name");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Class: `Counter`"),
            "Unexpected hover contents: {}",
            hover.contents
        );
    }

    // --- shapeVersion:/migrateFromVN: chain hover tests (ADR 0123 §4, BT-3539) ---

    #[test]
    fn hover_on_class_name_shows_migration_chain() {
        let source = concat!(
            "Actor subclass: Cart\n",
            "  shapeVersion: 3\n",
            "  state: items = #()\n",
            "\n",
            "  class migrateFromV1: old -> Dictionary =>\n",
            "    old\n",
        );
        let class_offset = source.find("Cart").unwrap();
        let hover = hover_at(source, pos_at(source, class_offset));
        assert!(hover.is_some(), "Should hover class declaration name");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Shape chain"),
            "Unexpected hover contents: {}",
            hover.contents
        );
        assert!(
            hover.contents.contains("v1"),
            "chain should include v1: {}",
            hover.contents
        );
        assert!(
            hover.contents.contains("`migrateFromV1:`"),
            "chain should name the migrateFromV1: hook for the v1 → v2 step: {}",
            hover.contents
        );
        assert!(
            hover.contents.contains("v3 (no hook, structural fallback)"),
            "the v2 → v3 step has no hook and should note the structural fallback: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_shape_version_clause_shows_declared_version_and_chain() {
        let source = concat!(
            "Actor subclass: Cart\n",
            "  shapeVersion: 2\n",
            "  state: items = #()\n",
            "\n",
            "  class migrateFromV1: old -> Dictionary =>\n",
            "    old\n",
        );
        let version_offset = source.find("shapeVersion: 2").unwrap() + "shapeVersion: ".len();
        let hover = hover_at(source, pos_at(source, version_offset));
        assert!(hover.is_some(), "Should hover the shapeVersion: clause");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("Declared shape version: `2`"),
            "Unexpected hover contents: {}",
            hover.contents
        );
        assert!(
            hover.contents.contains("`migrateFromV1:`"),
            "chain should name the migrateFromV1: hook: {}",
            hover.contents
        );
    }

    /// BT-5095: appending the shape chain to a class-name hover must keep the
    /// structured `class_name` (the LSP stdlib policy note reads it).
    #[test]
    fn hover_on_class_name_with_shape_chain_keeps_class_name() {
        let source = concat!(
            "Actor subclass: Cart\n",
            "  shapeVersion: 2\n",
            "  state: items = #()\n",
            "\n",
            "  class migrateFromV1: old -> Dictionary =>\n",
            "    old\n",
        );
        let hover = hover_at(source, pos_at(source, source.find("Cart").unwrap())).unwrap();
        assert!(hover.contents.contains("Shape chain"), "{}", hover.contents);
        assert_eq!(hover.class_name.as_deref(), Some("Cart"));
    }

    #[test]
    fn hover_on_class_with_no_shape_version_omits_chain() {
        // A class that never opted into ADR 0123 shows no shape chain —
        // matches `class_meta.rs`'s own omit-when-absent convention.
        let source = "Actor subclass: Plain\n  state: x = 0\n\n  method => self.x";
        let class_offset = source.find("Plain").unwrap();
        let hover = hover_at(source, pos_at(source, class_offset));
        assert!(hover.is_some());
        let hover = hover.unwrap();
        assert!(
            !hover.contents.contains("Shape chain"),
            "an unversioned class should not show a shape chain: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_shape_version_with_gap_notes_structural_fallback() {
        // v1 -> v2 -> v3 -> v4, only migrateFromV2: defined: v1->v2 and
        // v3->v4 are both structural-fallback gaps.
        let source = concat!(
            "Actor subclass: Session\n",
            "  shapeVersion: 4\n",
            "  state: user = \"\"\n",
            "\n",
            "  class migrateFromV2: old -> Dictionary =>\n",
            "    old\n",
        );
        let class_offset = source.find("Session").unwrap();
        let hover = hover_at(source, pos_at(source, class_offset));
        let hover = hover.expect("should hover class declaration name");
        assert!(
            hover
                .contents
                .contains("v2 (no hook, structural fallback) → v3 (`migrateFromV2:`) → v4 (no hook, structural fallback)"),
            "gaps on both sides of the one declared hook should each read as structural fallback: {}",
            hover.contents
        );
    }

    #[test]
    fn shape_chain_line_caps_pathologically_large_shape_version() {
        // A `shapeVersion:` far beyond any real class (the parser only
        // checks `value > 0` and that it fits `u32` — no upper bound) must
        // not make this build a multi-gigabyte string or iterate billions
        // of times; it should bail out to the capped summary instead. This
        // calls the renderer directly (rather than through a parsed source
        // string) so the test itself stays fast regardless of the cap.
        let huge = MAX_RENDERED_CHAIN_STEPS + 1;
        let migrations = vec![(1u32, ecow::EcoString::from("migrateFromV1:"))];
        let line = shape_chain_line(huge, &migrations);
        assert!(
            line.contains("too long to render in full"),
            "expected the capped summary form, got: {line}"
        );
        assert!(
            line.contains(&format!("v{huge}")),
            "capped summary should still name the current version: {line}"
        );
        assert!(
            !line.contains("structural fallback"),
            "capped summary must not enumerate individual steps: {line}"
        );
    }

    #[test]
    fn shape_chain_line_at_the_cap_still_renders_in_full() {
        // One step below the cap: still the full per-step rendering, not
        // the capped summary — confirms the boundary is exact.
        let migrations: Vec<(u32, ecow::EcoString)> = Vec::new();
        let line = shape_chain_line(MAX_RENDERED_CHAIN_STEPS, &migrations);
        assert!(
            !line.contains("too long to render in full"),
            "a chain exactly at the cap should still render step-by-step: {line}"
        );
        assert!(line.contains("structural fallback"));
    }

    #[test]
    fn shape_chain_line_capped_summary_excludes_unreachable_hooks_from_its_count() {
        // Bot review finding (PR #3947): the capped-summary branch's hook
        // count must only include migrateFromVN: steps inside the rendered
        // `1..target` range — an unreachable one (N >= target, e.g. left
        // over after shapeVersion: was lowered) must not inflate it.
        let huge = MAX_RENDERED_CHAIN_STEPS + 1;
        let migrations = vec![
            (1u32, ecow::EcoString::from("migrateFromV1:")),
            // Unreachable: >= huge, so outside the 1..huge rendered range.
            (huge, ecow::EcoString::from("migrateFromV999999:")),
        ];
        let line = shape_chain_line(huge, &migrations);
        assert!(
            line.contains("1 with a declared migrateFromVN: hook"),
            "the unreachable hook at N >= target must not be counted: {line}"
        );
    }

    // --- Chain resolution hover tests ---
    //
    // Verify that hovering over a message selector shows the resolved return type
    // when the receiver class is known (stdlib annotations,
    // user-defined method annotations, or inferred types).

    #[test]
    fn hover_on_stdlib_selector_shows_return_type() {
        // Hovering over `size` in `"hello" size` should show `size -> Integer`
        // "hello" is 7 chars, space at 7, size starts at 8
        let source = r#""hello" size"#;
        let pos = pos_at(source, 8); // inside "size"
        let hover = hover_at(source, pos);
        assert!(hover.is_some(), "Should hover on stdlib selector");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("-> Integer"),
            "Hover should show return type Integer for String#size. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_chained_selector_shows_return_type() {
        // Hovering over `abs` in `"hello" size abs` should show `abs -> Integer`
        // "hello" size = 12 chars, space at 12, abs at 13-15
        let source = r#""hello" size abs"#;
        let pos = pos_at(source, 13); // inside "abs"
        let hover = hover_at(source, pos);
        assert!(hover.is_some(), "Should hover on chained selector");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("-> Integer"),
            "Hover should show return type Integer for Integer#abs. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_user_defined_annotated_selector_shows_return_type() {
        // A user-defined method with an explicit -> Integer annotation
        let source = "Object subclass: Box\n  value -> Integer => 42\n\nb := Box new\nb value";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let selector_offset = source.rfind("value").unwrap();
        let pos = pos_at(source, selector_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(
            hover.is_some(),
            "Should hover on user-defined annotated selector"
        );
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("-> Integer"),
            "Hover should show annotated return type. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_user_defined_inferred_selector_shows_return_type() {
        // A user-defined method whose return type is inferred from the body
        let source = "Object subclass: Box\n  value => 42\n\nb := Box new\nb value";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let selector_offset = source.rfind("value").unwrap();
        let pos = pos_at(source, selector_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(
            hover.is_some(),
            "Should hover on user-defined inferred selector"
        );
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("-> Integer"),
            "Hover should show inferred return type. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_tuple_destructure_pattern_variable() {
        // `{a, b} := someTuple` — hover over `a` (offset 1) and `b` (offset 4)
        let source = "{a, b} := 42";
        let hover_a = hover_at(source, Position::new(0, 1));
        assert!(
            hover_a.is_some(),
            "Should get hover info for pattern variable `a`"
        );
        assert!(
            hover_a.unwrap().contents.contains("`a`"),
            "Hover for `a` should mention the exact variable name"
        );

        let hover_b = hover_at(source, Position::new(0, 4));
        assert!(
            hover_b.is_some(),
            "Should get hover info for pattern variable `b`"
        );
        assert!(
            hover_b.unwrap().contents.contains("`b`"),
            "Hover for `b` should mention the exact variable name"
        );
    }

    #[test]
    fn hover_on_array_destructure_pattern_variable() {
        // `#[a, b] := someArray` — hover over `a` (offset 2) and `b` (offset 5)
        let source = "#[a, b] := 42";
        let hover_a = hover_at(source, Position::new(0, 2));
        assert!(
            hover_a.is_some(),
            "Should get hover info for pattern variable `a`"
        );
        assert!(
            hover_a.unwrap().contents.contains("`a`"),
            "Hover for `a` should mention the exact variable name"
        );

        let hover_b = hover_at(source, Position::new(0, 5));
        assert!(
            hover_b.is_some(),
            "Should get hover info for pattern variable `b`"
        );
        assert!(
            hover_b.unwrap().contents.contains("`b`"),
            "Hover for `b` should mention the exact variable name"
        );
    }

    #[test]
    fn hover_on_match_arm_pattern_variable() {
        // `x match: [v -> 1]` — hover over `v` (column 10)
        // x=0, ' '=1, m=2, a=3, t=4, c=5, h=6, :=7, ' '=8, [=9, v=10
        let source = "x match: [v -> 1]";
        let hover = hover_at(source, Position::new(0, 10));
        assert!(
            hover.is_some(),
            "Should get hover info for match arm pattern variable `v`"
        );
        assert!(
            hover.unwrap().contents.contains("`v`"),
            "Hover should mention the pattern variable name"
        );
    }

    #[test]
    fn hover_on_match_arm_pattern_tuple_variable() {
        // `x match: [{a, b} -> a]` — hover over `a` in the arm pattern (offset 11)
        // "x match: [{a, b} -> a]"
        //  012345678901234567890123
        // x=0, ' '=1, match=2-6, :=7, ' '=8, [=9, {=10, a=11
        let source = "x match: [{a, b} -> a]";
        let hover_a = hover_at(source, Position::new(0, 11));
        assert!(
            hover_a.is_some(),
            "Should get hover info for match arm tuple pattern variable `a`"
        );
        assert!(
            hover_a.unwrap().contents.contains("`a`"),
            "Hover should mention the pattern variable name `a`"
        );

        let hover_b = hover_at(source, Position::new(0, 14));
        assert!(
            hover_b.is_some(),
            "Should get hover info for match arm tuple pattern variable `b`"
        );
        assert!(
            hover_b.unwrap().contents.contains("`b`"),
            "Hover should mention the pattern variable name `b`"
        );
    }

    #[test]
    fn hover_on_match_arm_guard_expression() {
        // `x match: [v when: [v > 0] -> v]` — hover over the `v` inside the guard (column 19)
        // Indices:  0         1         2         3
        //           012345678901234567890123456789012
        //                             ^ column 19 (`v` in the guard)
        let source = "x match: [v when: [v > 0] -> v]";
        let hover = hover_at(source, Position::new(0, 19));
        assert!(
            hover.is_some(),
            "Should get hover info for identifier in match arm guard"
        );
        assert!(
            hover.unwrap().contents.contains("`v`"),
            "Hover for guard expression should mention the identifier `v`"
        );
    }

    #[test]
    fn hover_on_destructure_rhs_still_works() {
        // Hovering the RHS of a destructure should still show hover info
        let source = "{a, b} := 42";
        // offset 10 is at "42"
        let hover = hover_at(source, Position::new(0, 10));
        assert!(
            hover.is_some(),
            "Should get hover info for RHS literal in destructure"
        );
        assert!(
            hover.unwrap().contents.contains("42"),
            "Hover for RHS should mention the literal value"
        );
    }

    // --- ADR 0071: Visibility annotations in hover ---

    #[test]
    fn hover_on_internal_class_shows_visibility_annotation() {
        // internal before "subclass:" marks the class as internal
        let source = "Object subclass: Foo internal\n  helper => 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // Hover over "Foo" (class name declaration at offset 17)
        let pos = Position::new(0, 17);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(hover.is_some(), "Should hover on internal class name");
        let hover = hover.unwrap();
        assert!(
            hover.contents.contains("(internal)"),
            "Hover on internal class should show '(internal)'. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_internal_method_declaration_shows_visibility() {
        let source = "Object subclass: Foo\n  internal helper => 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // Hover over "helper" method selector
        let helper_offset = source.find("helper").unwrap();
        let pos = pos_at(source, helper_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        assert!(hover.is_some(), "Should hover on internal method selector");
        let hover = hover.unwrap();
        let doc = hover.documentation.as_deref().unwrap_or("");
        assert!(
            doc.contains("internal"),
            "Hover on internal method should show 'internal' in docs. Got: {doc}",
        );
    }

    // --- FFI hover tests (ADR 0075 Phase 4) ---

    #[test]
    fn ffi_hover_shows_typed_signature_from_registry() {
        use beamtalk_core::semantic_analysis::type_checker::TypeProvenance;
        use beamtalk_core::semantic_analysis::type_checker::native_type_registry::{
            FunctionSignature, NativeTypeRegistry, ParamType,
        };

        let source = "Erlang lists reverse: #(1, 2, 3)";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let mut registry = NativeTypeRegistry::new();
        registry.register_module(
            "lists",
            vec![FunctionSignature {
                name: "reverse".to_string(),
                arity: 1,
                params: vec![ParamType {
                    keyword: Some(ecow::EcoString::from("list")),
                    type_: InferredType::known("List"),
                }],
                return_type: InferredType::known("List"),
                provenance: TypeProvenance::Extracted,
                line: None,
                declared: None,
            }],
        );

        // Hover over "reverse:" — the selector of the FFI call
        // Source: "Erlang lists reverse: #(1, 2, 3)"
        //         0123456789012345678901234
        let reverse_offset = source.find("reverse").unwrap();
        let pos = pos_at(source, reverse_offset);
        let hover = compute_hover(
            &module,
            source,
            pos,
            &hierarchy,
            Some(&std::sync::Arc::new(registry.clone())),
            None,
            None,
        );
        let hover = hover.expect("should get hover for FFI selector");
        assert!(
            hover.contents.contains("reverse:"),
            "FFI hover should show typed signature. Got: {}",
            hover.contents
        );
        assert!(
            hover.contents.contains("List"),
            "FFI hover should show parameter type. Got: {}",
            hover.contents
        );
        let doc = hover.documentation.as_deref().unwrap_or("");
        assert!(
            doc.contains("lists:reverse/1"),
            "FFI hover should show Erlang module:function/arity. Got: {doc}"
        );
        assert!(
            doc.contains("auto-extracted"),
            "FFI hover should show provenance. Got: {doc}"
        );
    }

    /// Hovering an expression *downstream* of a well-specced FFI
    /// call (not the FFI call site itself) must show the propagated
    /// concrete type, not `Dynamic`. `compute_hover`'s
    /// `enrich_hierarchy_with_inferred_returns` call must receive the
    /// caller's `native_types` registry, or only the FFI call site itself
    /// (handled by a separate, special-cased lookup) resolves correctly —
    /// everything built from its result stays `Dynamic(UntypedFfi)`.
    #[test]
    fn ffi_hover_on_downstream_expression_shows_propagated_type() {
        use beamtalk_core::semantic_analysis::type_checker::TypeProvenance;
        use beamtalk_core::semantic_analysis::type_checker::native_type_registry::{
            FunctionSignature, NativeTypeRegistry, ParamType,
        };

        let source = "Object subclass: Nav\n  run =>\n    \
            y := Erlang lists reverse: #(1, 2, 3)\n    y";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let mut registry = NativeTypeRegistry::new();
        registry.register_module(
            "lists",
            vec![FunctionSignature {
                name: "reverse".to_string(),
                arity: 1,
                params: vec![ParamType {
                    keyword: Some(ecow::EcoString::from("list")),
                    type_: InferredType::known("List"),
                }],
                return_type: InferredType::known("List"),
                provenance: TypeProvenance::Extracted,
                line: None,
                declared: None,
            }],
        );

        // Hover over the second (downstream) use of `y`, not the assignment.
        let y_use_offset = source.rfind('y').unwrap();
        let pos = pos_at(source, y_use_offset);
        let hover = compute_hover(
            &module,
            source,
            pos,
            &hierarchy,
            Some(&std::sync::Arc::new(registry.clone())),
            None,
            None,
        );
        let hover = hover.expect("should get hover for downstream identifier");
        assert!(
            hover.contents.contains("List"),
            "Downstream expression should show the type propagated from the \
             FFI call, not Dynamic. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn ffi_hover_without_registry_shows_untyped_info() {
        let source = "Erlang lists reverse: #(1, 2, 3)";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // Hover over "reverse:" — no registry provided
        let reverse_offset = source.find("reverse").unwrap();
        let pos = pos_at(source, reverse_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        let hover = hover.expect("should get hover even without registry");
        let doc = hover.documentation.as_deref().unwrap_or("");
        assert!(
            doc.contains("Erlang FFI"),
            "FFI hover should indicate it is an Erlang FFI call. Got: {doc}"
        );
    }

    #[test]
    fn hover_on_unannotated_param_shows_dynamic_reason() {
        // An unannotated parameter `x` should show Dynamic (unannotated parameter)
        let source = "Object subclass: Foo\n  doSomething: x => x";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // Hover over the `x` in the method body (the return expression)
        let body_x_offset = source.rfind('x').unwrap();
        let pos = pos_at(source, body_x_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        let hover = hover.expect("should get hover for unannotated param reference");
        assert!(
            hover.contents.contains("Dynamic (unannotated parameter)"),
            "Unannotated param should show reason. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_annotated_param_shows_concrete_type() {
        // An annotated parameter should show the declared type, not Dynamic
        let source = "Object subclass: Foo\n  doSomething: x :: Integer => x";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        // Hover over the `x` in the method body
        let body_x_offset = source.rfind('x').unwrap();
        let pos = pos_at(source, body_x_offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        let hover = hover.expect("should get hover for annotated param reference");
        assert!(
            hover.contents.contains("Integer"),
            "Annotated param should show Integer. Got: {}",
            hover.contents
        );
        assert!(
            !hover.contents.contains("Dynamic"),
            "Annotated param should not be Dynamic. Got: {}",
            hover.contents
        );
    }

    // ── ADR 0108: display-name provenance for hover ──────────────

    /// Builds an `AliasRegistry` registered against `module`/`hierarchy`,
    /// mirroring the batch registration order (classes → protocols →
    /// aliases) `analyse_full` uses (see `alias_registry.rs`'s module doc).
    fn alias_registry_for(module: &Module, hierarchy: &ClassHierarchy) -> AliasRegistry {
        let protocol_registry =
            beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(module, hierarchy, &protocol_registry);
        assert!(diags.is_empty(), "unexpected alias diagnostics: {diags:?}");
        registry
    }

    #[test]
    fn hover_on_alias_typed_param_shows_alias_name_and_expansion() {
        // ADR 0108's flagship example: hover on a `RestartStrategy`-typed
        // value shows the alias name *and* the structural expansion, not
        // just one or the other.
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let alias_registry = alias_registry_for(&module, &hierarchy);

        // Hover over `policy` in the method body (the return expression).
        let offset = source.rfind("=> policy").unwrap() + "=> ".len();
        let pos = pos_at(source, offset);
        let hover = compute_hover(
            &module,
            source,
            pos,
            &hierarchy,
            None,
            Some(&std::sync::Arc::new(alias_registry.clone())),
            None,
        );
        let hover = hover.expect("should get hover for alias-typed param reference");
        assert!(
            hover
                .contents
                .contains("RestartStrategy (#temporary | #transient | #permanent)"),
            "Alias-typed value should show `AliasName (expansion)`. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_a_recursive_alias_shows_its_name_and_one_level() {
        // ADR 0164 §8: the name, then exactly one unfolding; the inner
        // reference prints by name.
        let source = "type Tree = Nil | Integer | List(Tree)\n\n\
                       Object subclass: Probe\n  run: t :: Tree => t\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let alias_registry = alias_registry_for(&module, &hierarchy);
        let offset = source.rfind("=> t").unwrap() + "=> ".len();
        let hover = compute_hover(
            &module,
            source,
            pos_at(source, offset),
            &hierarchy,
            None,
            Some(&std::sync::Arc::new(alias_registry)),
            None,
        )
        .expect("hover on a recursive-alias-typed value");
        assert!(
            hover
                .contents
                .contains("Type: Tree (Nil | Integer | List(Tree))"),
            "{}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_parametric_alias_instantiation_shows_its_arguments_and_expansion() {
        // ADR 0164 §8: a non-recursive instantiation shows its display name
        // with the arguments, then the expansion.
        let source = "type Option(T) = T | Nil\n\n\
                       Object subclass: Probe\n  run: x :: Option(Integer) => x\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let alias_registry = alias_registry_for(&module, &hierarchy);
        let offset = source.rfind("=> x").unwrap() + "=> ".len();
        let hover = compute_hover(
            &module,
            source,
            pos_at(source, offset),
            &hierarchy,
            None,
            Some(&std::sync::Arc::new(alias_registry)),
            None,
        )
        .expect("should get hover for an instantiation-typed param");
        assert!(
            hover.contents.contains("Option(Integer) (Integer | Nil)"),
            "Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_without_alias_registry_does_not_resolve_alias() {
        // Sanity check for the `alias_registry: None` default (real LSP
        // callers today — see `language_service::mod::hover`'s doc): without
        // a registry, `RestartStrategy` resolves as an ordinary (unresolved)
        // nominal class name, and it must
        // never show the `AliasName (expansion)` format by accident.
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let offset = source.rfind("=> policy").unwrap() + "=> ".len();
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        let hover = hover.expect("should get hover for alias-typed param reference");
        assert!(
            !hover.contents.contains('('),
            "Without an alias registry, hover must not show `AliasName (expansion)`. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_singleton_eq_false_branch_shows_structural_type_no_alias_name() {
        // ADR 0108 v1 scope: narrowing residuals never carry the alias name
        // — the false branch of `policy =:= #temporary` renders the plain
        // structural `#transient | #permanent`, not `RestartStrategy
        // (#transient | #permanent)`. Pins this as intentional (see
        // `TypeProvenance::Aliased`'s doc and `union_of`'s "best provenance"
        // exclusion), not a regression to fix later.
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\
                       policy :: RestartStrategy := #transient\n\
                       (policy =:= #temporary) ifFalse: [policy]";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let alias_registry = alias_registry_for(&module, &hierarchy);

        // Position at `policy` inside the `ifFalse:` block, not the
        // declaration or the guard.
        let offset = source.rfind("[policy]").unwrap() + 1;
        let pos = pos_at(source, offset);
        let hover = compute_hover(
            &module,
            source,
            pos,
            &hierarchy,
            None,
            Some(&std::sync::Arc::new(alias_registry.clone())),
            None,
        );
        let hover = hover.expect("should hover on narrowed `policy`");
        assert!(
            hover.contents.contains("#transient | #permanent"),
            "Should show the narrowed structural union. Got: {}",
            hover.contents
        );
        assert!(
            !hover.contents.contains("RestartStrategy"),
            "Narrowing residual must not carry the alias name (ADR 0108 v1 scope). Got: {}",
            hover.contents
        );
    }

    // ---- ADR 0108 Phase 8: hover on the alias declaration itself ----

    #[test]
    fn hover_on_alias_declaration_name_shows_expansion() {
        // Cursor directly on `RestartStrategy` in `type RestartStrategy =
        // ...` — distinct from the reference-site case above (hovering a
        // value/annotation *typed through* the alias); this is the
        // declaration token itself.
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let offset = source.find("RestartStrategy").unwrap() + 3;
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        let hover = hover.expect("should get hover on the alias declaration name");
        assert!(
            hover.contents.contains("RestartStrategy"),
            "Got: {}",
            hover.contents
        );
        assert!(
            hover
                .contents
                .contains("#temporary | #transient | #permanent"),
            "Should show the RHS expansion. Got: {}",
            hover.contents
        );
        assert_eq!(hover.span, module.type_aliases[0].name.span);
    }

    #[test]
    fn hover_on_parametric_alias_declaration_name_shows_its_parameters() {
        // ADR 0164 §8: the declaration as written, `type Table(K, V) = ...`.
        let source = "type Table(K, V) = Dictionary(K, V)\n";
        let (module, _) = parse(lex_with_eof(source));
        let hierarchy = ClassHierarchy::build(&module).0;

        let offset = source.find("Table").unwrap() + 2;
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None)
            .expect("should get hover on the alias declaration name");
        assert!(
            hover
                .contents
                .contains("`type Table(K, V) = Dictionary(K, V)`"),
            "Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_internal_alias_declaration_name_shows_internal_keyword() {
        let source = "internal type JsonKey = #a | #b\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let offset = source.find("JsonKey").unwrap() + 2;
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        let hover = hover.expect("should get hover on the internal alias declaration name");
        assert!(
            hover.contents.contains("internal type"),
            "Got: {}",
            hover.contents
        );
    }

    // ── State field *access* hover (the `Expression::FieldAccess`
    // gap left, since `state_field_type` reads a bare `EcoString`
    // from `ClassHierarchy` with no alias provenance) ─────────────────────

    #[test]
    fn hover_on_alias_typed_state_field_access_shows_alias_name_and_expansion() {
        // Hovering `self.policy` (a state field *access*) must show
        // `AliasName (expansion)` too, matching what hovering an
        // alias-typed parameter/local already shows (see
        // `hover_on_alias_typed_param_shows_alias_name_and_expansion`).
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Actor subclass: Supervisor\n  state: policy :: RestartStrategy = #temporary\n\n  \
                       currentPolicy => self.policy\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let alias_registry = alias_registry_for(&module, &hierarchy);

        // Hover over `policy` in `self.policy` (the field access, not the
        // `state:` declaration itself).
        let offset = source.rfind("self.policy").unwrap() + "self.".len();
        let pos = pos_at(source, offset);
        let hover = compute_hover(
            &module,
            source,
            pos,
            &hierarchy,
            None,
            Some(&std::sync::Arc::new(alias_registry.clone())),
            None,
        );
        let hover = hover.expect("should get hover for alias-typed state field access");
        assert!(
            hover
                .contents
                .contains("RestartStrategy (#temporary | #transient | #permanent)"),
            "Alias-typed field access should show `AliasName (expansion)`. Got: {}",
            hover.contents
        );
    }

    #[test]
    fn hover_on_alias_typed_state_field_access_without_alias_registry_shows_raw_name() {
        // Sanity check mirroring `hover_without_alias_registry_does_not_resolve_alias`:
        // without a registry, the field access falls back to the raw
        // (unresolved) declared type text, matching the
        // real-LSP-caller default when no project-wide alias table is
        // available yet.
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Actor subclass: Supervisor\n  state: policy :: RestartStrategy = #temporary\n\n  \
                       currentPolicy => self.policy\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let offset = source.rfind("self.policy").unwrap() + "self.".len();
        let pos = pos_at(source, offset);
        let hover = compute_hover(&module, source, pos, &hierarchy, None, None, None);
        let hover = hover.expect("should get hover for alias-typed state field access");
        assert!(
            hover.contents.contains("RestartStrategy") && !hover.contents.contains('('),
            "Without an alias registry, hover must show the raw name with no expansion. Got: {}",
            hover.contents
        );
    }

    /// BT-7462: a field inherited from a generic class shows the type that the
    /// subclass gives it, not the parameter it is declared with.
    #[test]
    fn hover_on_an_inherited_generic_field_shows_the_subclass_type() {
        let source = "Actor subclass: Slot(T)\n  state: item :: T | Nil = nil\n\n\
                      Slot(Integer) subclass: Box\n  read => self.item\n";
        let offset = source.rfind("item").unwrap();
        let hover = hover_at(source, pos_at(source, offset)).expect("hover on `self.item`");
        assert!(
            hover.contents.contains("`item :: Integer | Nil`"),
            "{}",
            hover.contents
        );
    }

    /// BT-4059/BT-4237 pin: hover walks the parsed tree, which keeps a
    /// redundant operand's parentheses, while the type map comes from the
    /// operand-normalised tree. Hovering the wrapped operand answers for the
    /// operand; the `(` itself hovers as the inner expression's type.
    #[test]
    fn hover_through_redundant_operand_parens() {
        let src = "x := 42\ny := (x) + 1";
        let inner = hover_at(src, pos_at(src, src.rfind("x)").unwrap()))
            .expect("hover on the parenthesised operand");
        assert!(inner.contents.contains('x'), "{}", inner.contents);
        assert!(
            inner.contents.contains("Type: Integer"),
            "{}",
            inner.contents
        );
        let paren = hover_at(src, pos_at(src, src.rfind('(').unwrap()))
            .expect("hover on the operand's `(`");
        assert_eq!(paren.contents, "Expression — Type: Integer");
        let open = src.rfind('(').unwrap();
        let close = src.rfind(')').unwrap();
        assert_eq!(
            paren.span,
            Span::new(
                u32::try_from(open).unwrap(),
                u32::try_from(close + 1).unwrap()
            )
        );
    }

    /// BT-4237: only the `(` / `)` themselves fall back to the wrapper's hover.
    /// Every position inside the parentheses hovers exactly as it does without
    /// them: no `Expression — Type: …` over the whole wrapper.
    #[test]
    fn positions_inside_parens_hover_as_without_them() {
        let bare = "x := 42\ny := x + 1 \ny abs";
        let wrapped = "x := 42\ny := (x + 1)\ny abs";
        let inner_start = wrapped.find("(x").unwrap() + 1;
        let bare_start = bare.find("x +").unwrap();
        for i in 0.."x + 1".len() {
            let w = hover_at(wrapped, pos_at(wrapped, inner_start + i));
            let b = hover_at(bare, pos_at(bare, bare_start + i));
            assert_eq!(
                w.as_ref().map(|h| &h.contents),
                b.as_ref().map(|h| &h.contents),
                "offset {i} into `x + 1`"
            );
            assert!(
                w.is_none_or(|h| !h.contents.starts_with("Expression — ")),
                "offset {i} must not fall back to the wrapper's hover"
            );
        }
        let close = hover_at(wrapped, pos_at(wrapped, wrapped.find(')').unwrap()))
            .expect("hover on the operand's `)`");
        assert_eq!(close.contents, "Expression — Type: Integer");
    }

    /// The `Type: …` part of a hover's contents.
    fn hover_type(hover: &HoverInfo) -> &str {
        let contents = hover.contents.as_str();
        let at = contents.find("Type: ").expect("hover shows a type");
        contents[at..].split(" — ").next().unwrap_or_default()
    }

    /// BT-4237: hovering `x` in `(x) foo` and in `x foo` gives the same type,
    /// the selector resolves on the same class, and the `(` shows that type
    /// too.
    #[test]
    fn hover_on_parenthesised_receiver_matches_the_bare_receiver() {
        let bare = "x := 42\ny := x abs";
        let wrapped = "x := 42\ny := (x) abs";
        let at = |src: &str, needle: &str| {
            hover_at(src, pos_at(src, src.rfind(needle).unwrap()))
                .unwrap_or_else(|| panic!("hover on {needle:?} in {src:?}"))
        };
        let bare_x = at(bare, "x abs");
        let wrapped_x = at(wrapped, "x) abs");
        assert_eq!(hover_type(&bare_x), "Type: Integer");
        assert_eq!(hover_type(&wrapped_x), hover_type(&bare_x));
        assert_eq!(hover_type(&at(wrapped, "(x)")), hover_type(&bare_x));
        let bare_selector = at(bare, "abs");
        let wrapped_selector = at(wrapped, "abs");
        assert_eq!(wrapped_selector.contents, bare_selector.contents);
        assert_eq!(wrapped_selector.documentation, bare_selector.documentation);
    }

    /// BT-4341: hover on a method documented with the BT-4337 `## Options`
    /// convention shows the signature plus the rendered option bullets —
    /// both on the declaration selector and at a send site.
    #[test]
    fn hover_on_options_doc_shows_signature_plus_option_bullets() {
        // Typed like a real BT-4337 options method (BT-4382): both hovers
        // carry the parameter and return types, asserted in full. The
        // declaration shows the source signature; a send site shows the
        // hierarchy's signature, which has types but no parameter names.
        const DECLARATION_HOVER: &str =
            "```beamtalk\nfetch: url :: String options: opts :: List(FetchOption) -> String\n```";
        const SEND_SITE_HOVER: &str =
            "```beamtalk\nfetch: String options: List(FetchOption) -> String\n```";
        let source = concat!(
            "type FetchOption = #timeout | #retries\n",
            "Object subclass: Fetcher\n",
            "  /// Fetch a URL with options.\n",
            "  ///\n",
            "  /// ## Arguments\n",
            "  /// - `url` (String) — the URL to fetch.\n",
            "  ///\n",
            "  /// ## Options\n",
            "  /// - `#timeout` (Integer, default `5000`) — request timeout in milliseconds.\n",
            "  /// - `#retries` (Integer, default `3`) — times to retry on failure.\n",
            "  class fetch: url :: String options: opts :: List(FetchOption) -> String => url\n",
            "  run => Fetcher fetch: 1 options: 2\n",
        );
        let tokens = lex_with_eof(source);
        let (module, diags) = parse(tokens);
        assert!(diags.is_empty(), "Parse errors: {diags:?}");
        let hierarchy = ClassHierarchy::build(&module).0;

        let assert_options_hover = |hover: Option<HoverInfo>, expected_signature: &str| {
            let hover = hover.expect("hover on method with ## Options docs");
            assert_eq!(hover.contents, expected_signature);
            let doc = hover.documentation.as_deref().unwrap_or_default();
            assert!(
                doc.contains("## Options"),
                "hover keeps the ## Options section, got: {doc:?}"
            );
            for bullet in ["`#timeout`", "`#retries`", "default `5000`", "default `3`"] {
                assert!(
                    doc.contains(bullet),
                    "hover keeps option bullet {bullet:?}, got: {doc:?}"
                );
            }
        };

        // Declaration selector.
        let offset = source.find("fetch: url").unwrap();
        assert_options_hover(hover_at(source, pos_at(source, offset)), DECLARATION_HOVER);

        // Send site: hovering the call resolves via the hierarchy.
        let offset = source.rfind("fetch: 1").unwrap();
        assert_options_hover(
            compute_hover(
                &module,
                source,
                pos_at(source, offset),
                &hierarchy,
                None,
                None,
                None,
            ),
            SEND_SITE_HOVER,
        );
    }
}
