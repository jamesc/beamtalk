// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//! Completion provider for the language service.
//!
//! **DDD Context:** Language Service
//!
//! This domain service implements the `CompletionProvider` from the DDD model.
//! It suggests completions at the cursor position based on the current editing
//! context. The provider follows LSP terminology and aligns with the ubiquitous
//! language defined in `docs/beamtalk-ddd-model.md`.
//!
//! # Design
//!
//! Completions are context-sensitive and consider:
//! - Position in the source (is it after a dot? after whitespace?)
//! - Surrounding AST nodes (in a block? in a message send?)
//! - Available identifiers in scope
//! - Language keywords and built-in types
//!
//! # Performance
//!
//! Must respond in <50ms for typical file sizes.
//!
//! # References
//!
//! - DDD model: `docs/beamtalk-ddd-model.md` (Language Service Context)
//! - LSP specification: Language Server Protocol completion requests
use crate::queries::cursor_context::{ClassContext, find_class_context};
use crate::queries::erlang_modules;
use crate::queries::shape_keys;
use crate::queries::signature_text;
use crate::queries::{FileAnalysis, protocols_for_module, type_of_parsed};
use crate::{Completion, CompletionKind, Position};
use beamtalk_core::ast::normalize::canonical_operand;
use beamtalk_core::ast::{
    BinarySegment, ClassKind, Expression, MethodDefinition, Module, declared_shape_migrations,
};
use beamtalk_core::ast_walker::{
    CursorBound, children_in_source_order, for_each_expr_seq, walk_expression,
};
use beamtalk_core::semantic_analysis::class_hierarchy::{ClassInfo, MethodInfo};
use beamtalk_core::semantic_analysis::protocol_registry::ProtocolMethodRequirement;
use beamtalk_core::semantic_analysis::type_checker::TypeMap;
use beamtalk_core::semantic_analysis::type_checker::native_type_registry::NativeTypeRegistry;
use beamtalk_core::semantic_analysis::{
    AliasRegistry, ClassHierarchy, InferredType, ProtocolRegistry,
};
use beamtalk_core::source_analysis::{Span, Token, TokenKind, lex};
use ecow::EcoString;
use std::collections::HashSet;
use std::fmt::Write;
use std::sync::Arc;
/// Returns `true` if the class is internal and belongs to a different package
/// than `current_package` (ADR 0071).
///
/// Internal classes should be excluded from cross-package completions.
/// Returns `false` when:
/// - The class is not internal
/// - Either side has no package set (REPL/script context)
/// - Both belong to the same package
fn is_cross_package_internal_class(info: &ClassInfo, current_package: Option<&str>) -> bool {
    if !info.is_internal {
        return false;
    }
    let Some(class_pkg) = info.package.as_deref() else {
        return false;
    };
    let Some(cur_pkg) = current_package else {
        return false;
    };
    class_pkg != cur_pkg
}
/// Returns `true` if the method is internal and its defining class belongs to a
/// different package than `current_package` (ADR 0071).
///
/// Internal methods should be excluded from cross-package completions.
fn is_cross_package_internal_method(
    method: &MethodInfo,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
) -> bool {
    if !method.is_internal {
        return false;
    }
    let Some(cur_pkg) = current_package else {
        return false;
    };
    let Some(class_info) = hierarchy.get_class(method.defined_in.as_str()) else {
        return false;
    };
    let Some(class_pkg) = class_info.package.as_deref() else {
        return false;
    };
    class_pkg != cur_pkg
}
/// Computes code completions at a given position in a module.
///
/// # Arguments
///
/// * `module` - The parsed AST
/// * `source` - The source text
/// * `position` - The cursor position
///
/// # Returns
///
/// A list of completion suggestions appropriate for the context.
///
/// # Examples
///
/// ```
/// use beamtalk_language_service::queries::completion_provider::compute_completions;
/// use beamtalk_language_service::Position;
/// use beamtalk_core::semantic_analysis::ClassHierarchy;
/// use beamtalk_core::source_analysis::{lex_with_eof, parse};
///
/// let source = "x := 42";
/// let tokens = lex_with_eof(source);
/// let (module, _) = parse(tokens);
/// let hierarchy = ClassHierarchy::build(&module).0;
///
/// let completions = compute_completions(&module, source, Position::new(0, 0), &hierarchy, None, None);
/// assert!(!completions.is_empty());
/// // Should include keywords like "self", "true", "false"
/// assert!(completions.iter().any(|c| c.label == "self"));
/// ```
#[must_use]
pub fn compute_completions(
    module: &Module,
    source: &str,
    position: Position,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
    native_types: Option<&Arc<NativeTypeRegistry>>,
) -> Vec<Completion> {
    compute_completions_with_registries(
        module,
        source,
        position,
        hierarchy,
        current_package,
        native_types,
        None,
        None,
    )
}

/// Like [`compute_completions`], additionally taking the project-wide
/// registries — the counterpart of hover's
/// `infer_types_and_returns_with_registries` threading.
///
/// A separate function — rather than adding the parameters to
/// [`compute_completions`] directly — keeps that function's signature
/// source-compatible with every existing caller and test.
/// `alias_registry = None` and `protocol_registry = None` behave identically
/// to [`compute_completions`].
///
/// `alias_registry` offers type alias names alongside class/protocol names
/// in type-annotation position (ADR 0108 Phase 8).
///
/// `protocol_registry` is the file's protocol registry (cross-file protocols
/// plus the module's own), so a receiver typed `P class` completes `P`'s
/// `class` requirements and then the class-object protocol (ADR 0144).
/// With `None`, only the module's own protocols are registered. It is an
/// `Arc` so the registry built once per request is shared with the type
/// pass rather than deep-cloned again (BT-4450).
#[must_use]
// Each registry is independent project context, threaded straight through to
// the shared type pass (`enrich_hierarchy_with_inferred_returns`).
#[allow(clippy::too_many_arguments)]
pub fn compute_completions_with_registries(
    module: &Module,
    source: &str,
    position: Position,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
    native_types: Option<&Arc<NativeTypeRegistry>>,
    alias_registry: Option<&Arc<AliasRegistry>>,
    protocol_registry: Option<Arc<ProtocolRegistry>>,
) -> Vec<Completion> {
    compute_completions_with_analysis(
        module,
        source,
        position,
        hierarchy,
        current_package,
        native_types,
        alias_registry,
        protocol_registry,
        &|registry| {
            Arc::new(FileAnalysis::compute(
                module,
                hierarchy,
                native_types,
                registry,
                alias_registry,
            ))
        },
    )
}

/// [`compute_completions_with_registries`] reading the file's type pass from
/// `analysis` rather than running it (BT-6041).
///
/// `analysis` is called at most once, with the file's protocol registry, and
/// only when the completion reaches the type pass: an `Erlang` module
/// completion, a `self.` completion or a shape-key completion answers
/// without one. The service hands back its cached [`FileAnalysis`].
#[allow(clippy::too_many_arguments)] // the project context the type pass is threaded through
pub(crate) fn compute_completions_with_analysis(
    module: &Module,
    source: &str,
    position: Position,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
    native_types: Option<&Arc<NativeTypeRegistry>>,
    alias_registry: Option<&Arc<AliasRegistry>>,
    protocol_registry: Option<Arc<ProtocolRegistry>>,
    analysis: &dyn Fn(&Arc<ProtocolRegistry>) -> Arc<FileAnalysis>,
) -> Vec<Completion> {
    // Validate position is within bounds
    let offset = match position.to_byte_offset(source) {
        Some(o) => o.get(),
        None => return Vec::new(),
    };
    let mut completions = Vec::new();
    // Check for Erlang module context first — if we're completing
    // after "Erlang" or "Erlang <module>", return specialized completions
    if let Some(erlang_completions) =
        compute_erlang_completions(module, source, offset, native_types.map(AsRef::as_ref))
    {
        return erlang_completions;
    }
    // After `package@`, only that package's names fit (ADR 0070 §4).
    if let Some(package) = qualifier_before_cursor(source, offset) {
        return compute_qualified_completions(
            package,
            module,
            hierarchy,
            current_package,
            alias_registry.map(AsRef::as_ref),
            protocol_registry.as_deref(),
        );
    }
    // Determine class context at cursor position
    let context = find_class_context(module, offset, true);
    // Check for `self.` context — if cursor is right after `self.` inside an
    // instance method, return state fields + instance methods (fields are only
    // accessible via `self.`).
    if is_after_self_dot(source, offset) {
        let self_class_name = match &context {
            ClassContext::InstanceMethod(_) | ClassContext::StandaloneInstanceMethod(_) => {
                context.self_class()
            }
            _ => None,
        };
        if let Some((class_name, _)) = self_class_name {
            return compute_self_dot_completions(class_name.as_str(), hierarchy, current_package);
        }
    }
    // ADR 0147 (BT-4735): at a shape-key site (`at: #|`, or a key position in a
    // map literal expected to be a shape) offer the shape's keys.
    if let Some(keys) = shape_keys::compute_shape_key_completions(
        source,
        offset,
        hierarchy,
        native_types,
        alias_registry,
        protocol_registry.clone(),
    ) {
        return keys;
    }
    // The class is looked up where the form starts: a `(` that isn't closed yet ends
    // the parsed method before the cursor.
    if let Some((form, fits)) = method_that_a_form_names(source, offset)
        && let form = find_class_context(module, form, true)
        && let ClassContext::InstanceMethod(_) | ClassContext::StandaloneInstanceMethod(_) = &form
        && let Some((class_name, _)) = form.self_class()
        && hierarchy.is_actor_subclass(&class_name)
    {
        return compute_named_method_completions(&class_name, fits, hierarchy, current_package);
    }
    let protocol_registry = protocols_for_module(protocol_registry, module, hierarchy);
    // The file's type map and the hierarchy with its inferred return types
    // overlaid, from the one TypeChecker pass. The TypeChecker consults its
    // own inferred method_return_types during chain resolution, so a second
    // pass is no longer needed for correct chain completion filtering.
    let analysis = analysis(&protocol_registry);
    let hierarchy = analysis.hierarchy(hierarchy);
    let type_map = analysis.type_map();
    // Below the type pass the lookups only read the registries, so they take
    // plain references.
    let alias_registry = alias_registry.map(AsRef::as_ref);
    // Try to find receiver type at cursor for type-filtered completions.
    // Right after `|>` (or a partial selector after it) the receiver is the
    // pipeline value before the `|>`, not whatever expression precedes the
    // cursor (ADR 0145 § 2, consequence 3).
    let receiver_type = match pipeline_receiver_end(source, offset) {
        Some(end) => find_pipeline_receiver_type(module, end, type_map),
        None => find_receiver_type(module, offset, type_map),
    };
    // Add keyword completions (context-aware for field:/state: by class kind)
    add_keyword_completions(&mut completions, &context, hierarchy);
    // Add identifiers from the current scope (including method-local variables)
    add_identifier_completions(module, offset, &mut completions);
    // Add class names as completions (filtering internal classes from other packages)
    add_class_name_completions(module, hierarchy, current_package, &mut completions);
    // Add type alias names as completions (ADR 0108 Phase 8) — a
    // separate loop since aliases are never registered into `hierarchy`
    // (see `add_alias_name_completions`'s doc).
    if let Some(alias_registry) = alias_registry {
        add_alias_name_completions(module, alias_registry, current_package, &mut completions);
    }
    add_alias_param_completions(module, offset, &mut completions);
    // Add message completions from class hierarchy (context-aware, type-filtered)
    add_hierarchy_completions(
        module,
        hierarchy,
        &protocol_registry,
        &context,
        receiver_type.as_ref(),
        current_package,
        &mut completions,
    );
    // Remove duplicates
    deduplicate_completions(&mut completions);
    completions
}
/// Whether a method with this number of arguments can be named.
type FitsArity = fn(usize) -> bool;

/// Which methods the symbol at the cursor can name in `self watch: job then: #` or
/// `self ask: agent then: #` (ADR 0172 §3, §4), by their number of arguments. `None`
/// anywhere else.
///
/// The answer can be followed by more arguments, but `withArguments:` isn't written
/// yet, so any method with one or more fits. Also answers where the send starts.
///
/// Read from the tokens, since the send doesn't parse yet: back from `then:` to
/// the `watch:` or `ask:` of the same send, which follows `self` or the `;` of a cascade. The
/// cascade's receiver isn't looked for: one on another object gets this class's
/// methods too.
fn method_that_a_form_names(source: &str, offset: u32) -> Option<(u32, FitsArity)> {
    let tokens = lex(source.get(..offset as usize)?);
    let [prior @ .., then, name] = tokens.as_slice() else {
        return None;
    };
    let is_keyword =
        |token: &Token, text: &str| matches!(token.kind(), TokenKind::Keyword(k) if k == text);
    if !matches!(name.kind(), TokenKind::Hash | TokenKind::Symbol(_))
        || name.span().end() != offset
        || !is_keyword(then, "then:")
    {
        return None;
    }
    let mut depth = 0_u32;
    for (at, token) in prior.iter().enumerate().rev() {
        match token.kind() {
            TokenKind::RightParen | TokenKind::RightBracket | TokenKind::RightBrace => depth += 1,
            TokenKind::LeftParen
            | TokenKind::LeftBracket
            | TokenKind::LeftBrace
            | TokenKind::MapOpen
            | TokenKind::ListOpen
            | TokenKind::ArrayOpen => {
                depth = depth.checked_sub(1)?;
            }
            TokenKind::Keyword(keyword) if depth == 0 => {
                let fits: FitsArity = match keyword.as_str() {
                    "watch:" => |takes| takes == 2,
                    "ask:" => |takes| takes >= 1,
                    _ => return None,
                };
                let start = &prior[at.checked_sub(1)?];
                let to_self = match start.kind() {
                    TokenKind::Semicolon => true,
                    TokenKind::Identifier(name) => name == "self",
                    _ => false,
                };
                return to_self.then_some((start.span().start(), fits));
            }
            _ => {}
        }
    }
    None
}

/// The methods of the actor class that `watch:then:` or `ask:then:` can name: those
/// whose number of arguments `fits`. Its own come first, then what it inherits up to `Actor`.
fn compute_named_method_completions(
    class_name: &str,
    fits: FitsArity,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
) -> Vec<Completion> {
    hierarchy
        .all_methods(class_name)
        .into_iter()
        .filter(|method| {
            fits(method.selector.matches(':').count())
                && hierarchy.is_actor_subclass(&method.defined_in)
                && method.defined_in != "Actor"
                && !is_cross_package_internal_method(method, hierarchy, current_package)
        })
        .map(|method| {
            let doc = method_completion_doc(&method, false);
            with_method_doc(
                Completion::new(method.selector.as_str(), CompletionKind::Function),
                doc,
            )
        })
        .collect()
}

/// Checks if the cursor is in an `Erlang <module>` context and returns
/// specialized completions.
///
/// Returns `Some(completions)` if the cursor is:
/// - Right after `Erlang ` → suggests common Erlang module names
/// - Right after `Erlang <module> ` → suggests module exports as Beamtalk selectors
///
/// Returns `None` if the cursor is not in an Erlang context.
fn compute_erlang_completions(
    module: &Module,
    source: &str,
    offset: u32,
    native_types: Option<&NativeTypeRegistry>,
) -> Option<Vec<Completion>> {
    // Look for the Erlang context by examining the text before the cursor
    let text_before = &source[..offset as usize];
    let trimmed = text_before.trim_end();
    // Check for "Erlang <module>" context (cursor after module name)
    // Pattern: text ends with "Erlang <word>" where <word> is a known module
    if let Some(erlang_module) = detect_erlang_module_context(trimmed)
        && let Some(module_info) = erlang_modules::find_module(erlang_module)
    {
        let mut completions = Vec::new();
        let mut seen = HashSet::new();
        for &(name, arity) in module_info.exports {
            let selector = erlang_modules::export_to_selector(name, arity);
            if seen.insert(selector.clone()) {
                // ADR 0075: Use native type registry for typed detail when available
                let (detail, doc) = if let Some(sig) =
                    native_types.and_then(|r| r.lookup(erlang_module, name, arity))
                {
                    let typed_detail = sig.display_signature();
                    let doc = format!(
                        "Erlang function `{module_name}:{name}/{arity}`\n\n`{typed_detail}`",
                        module_name = module_info.name,
                    );
                    (typed_detail, doc)
                } else {
                    let detail = erlang_modules::export_detail(module_info.name, name, arity);
                    let doc = format!(
                        "Erlang function `{module_name}:{name}/{arity}`",
                        module_name = module_info.name
                    );
                    (detail, doc)
                };
                completions.push(
                    Completion::new(selector.as_str(), CompletionKind::Function)
                        .with_detail(detail)
                        .with_documentation(doc),
                );
            }
        }
        return Some(completions);
    }
    // Check for "Erlang" context (cursor right after "Erlang")
    // Also check by walking the AST for a ClassReference("Erlang") near cursor
    if detect_erlang_class_context(module, trimmed, offset) {
        let mut completions = Vec::new();
        for module_info in erlang_modules::CURATED_MODULES {
            completions.push(
                Completion::new(module_info.name, CompletionKind::Module)
                    .with_detail(format!("Erlang module: {}", module_info.name))
                    .with_documentation(module_info.description),
            );
        }
        return Some(completions);
    }
    None
}
/// Returns `true` if `b` is a completion word-boundary character.
///
/// Delegates to [`beamtalk_core::source_analysis::is_completion_word_char`], the
/// canonical (char-based) definition shared with the CLI REPL's
/// tab-completer — this module works with raw source bytes, so it re-wraps
/// each byte as a `char` (safe here: every caller only ever tests ASCII
/// bytes, and non-ASCII UTF-8 continuation bytes correctly fall through as
/// "not a word char" either way).
fn is_identifier_char(b: u8) -> bool {
    beamtalk_core::source_analysis::is_completion_word_char(b as char)
}
/// Detects if the text before cursor ends with `Erlang <module_name>`.
///
/// Returns the module name if found and recognized.
fn detect_erlang_module_context(trimmed: &str) -> Option<&str> {
    // Find the last word (potential module name)
    let last_space = trimmed.rfind(' ')?;
    let module_name = &trimmed[last_space + 1..];
    // Check the text before the module name ends with "Erlang"
    let before_module = trimmed[..last_space].trim_end();
    if before_module.ends_with("Erlang") {
        // Verify "Erlang" is at a word boundary
        let erlang_start = before_module.len() - "Erlang".len();
        if erlang_start == 0 || !is_identifier_char(before_module.as_bytes()[erlang_start - 1]) {
            return Some(module_name);
        }
    }
    None
}
/// Detects if the cursor is right after the `Erlang` class reference.
fn detect_erlang_class_context(module: &Module, trimmed: &str, offset: u32) -> bool {
    // Text-based check: does the text before cursor end with "Erlang"?
    if trimmed.ends_with("Erlang") {
        let erlang_start = trimmed.len() - "Erlang".len();
        if erlang_start == 0 || !is_identifier_char(trimmed.as_bytes()[erlang_start - 1]) {
            return true;
        }
    }
    // Cheap textual hint before AST fallback — only scan when "Erlang" is near cursor
    if let Some(idx) = trimmed.rfind("Erlang")
        && trimmed.len().saturating_sub(idx) <= 32
    {
        return find_erlang_class_ref(module, offset);
    }
    false
}
/// Walks the AST to find a `ClassReference("Erlang")` expression near the cursor.
fn find_erlang_class_ref(module: &Module, offset: u32) -> bool {
    let all_exprs = module.expressions.iter().map(|s| &s.expression).chain(
        module
            .classes
            .iter()
            .flat_map(|c| {
                c.methods
                    .iter()
                    .chain(c.class_methods.iter())
                    .flat_map(|m| m.body.iter().map(|s| &s.expression))
            })
            .chain(
                module
                    .method_definitions
                    .iter()
                    .flat_map(|smd| smd.method.body.iter().map(|s| &s.expression)),
            ),
    );
    for expr in all_exprs {
        if has_erlang_class_ref_at(expr, offset) {
            return true;
        }
    }
    false
}
/// Recursively checks if an expression contains a `ClassReference("Erlang")`
/// just before the cursor offset.
fn has_erlang_class_ref_at(expr: &Expression, offset: u32) -> bool {
    match expr {
        Expression::ClassReference { name, span, .. } => {
            name.name == "Erlang" && offset >= span.end() && offset <= span.end() + 2
        }
        Expression::MessageSend {
            receiver,
            arguments,
            ..
        } => {
            has_erlang_class_ref_at(receiver, offset)
                || arguments
                    .iter()
                    .any(|arg| has_erlang_class_ref_at(arg, offset))
        }
        Expression::Assignment { target, value, .. } => {
            has_erlang_class_ref_at(target, offset) || has_erlang_class_ref_at(value, offset)
        }
        Expression::Parenthesized { expression, .. } => has_erlang_class_ref_at(expression, offset),
        Expression::Block(block) => block
            .body
            .iter()
            .any(|s| has_erlang_class_ref_at(&s.expression, offset)),
        Expression::Cascade {
            receiver, messages, ..
        } => {
            has_erlang_class_ref_at(receiver, offset)
                || messages.iter().any(|msg| {
                    msg.arguments
                        .iter()
                        .any(|a| has_erlang_class_ref_at(a, offset))
                })
        }
        Expression::Return { value, .. } => has_erlang_class_ref_at(value, offset),
        Expression::ArrayLiteral { elements, .. } | Expression::TupleLiteral { elements, .. } => {
            elements.iter().any(|e| has_erlang_class_ref_at(e, offset))
        }
        _ => false,
    }
}
/// Adds keyword completions.
fn add_keyword_completions(
    completions: &mut Vec<Completion>,
    context: &ClassContext<'_>,
    hierarchy: &ClassHierarchy,
) {
    // This static list and the live REPL/MCP completion engine's
    // `builtin_keywords/0` (`beamtalk_repl_ops_dev_complete.erl`) are two engines that
    // cannot literally share code (Rust vs. Erlang) but should offer the same
    // control-flow vocabulary — a keyword missing from one and not the other
    // is a completion gap on whichever surface is missing it. This list's
    // core control-flow keywords are pinned against `builtin_keywords/0` by a
    // shared conformance fixture
    // (`runtime/apps/beamtalk_workspace/test/fixtures/completion_keyword_vocabulary_corpus.json`),
    // asserted by `keyword_completions_cover_shared_vocabulary_corpus` below
    // and `builtin_keywords_covers_shared_vocabulary_corpus_test` in
    // `beamtalk_repl_ops_dev_tests.erl` — keep both lists a superset of the
    // corpus.
    let keywords = [
        ("self", "Reference to the current object"),
        ("super", "Reference to the superclass"),
        ("true", "Boolean true value"),
        ("false", "Boolean false value"),
        ("nil", "Null/absent value"),
        ("match:", "Pattern matching expression"),
        (
            "matchExhaustive:",
            "Pattern matching expression, asserted exhaustive (BT-2763 / ADR 0106)",
        ),
        ("if:then:else:", "Conditional expression"),
        ("ifTrue:", "Conditional expression (Boolean)"),
        ("ifFalse:", "Conditional expression (Boolean)"),
        ("ifTrue:ifFalse:", "Conditional expression (Boolean)"),
        (
            "whileTrue:",
            "Loop while the receiver block's condition is true",
        ),
        ("timesRepeat:", "Repeat a block a fixed number of times"),
    ];
    for (keyword, doc) in &keywords {
        completions
            .push(Completion::new(*keyword, CompletionKind::Keyword).with_documentation(*doc));
    }
    // Offer field:/state: based on class kind when inside a class body.
    if let ClassContext::ClassBody(class) = context {
        let kind = hierarchy.resolve_class_kind(&class.name.name);
        match kind {
            ClassKind::Value => {
                completions.push(
                    Completion::new("field:", CompletionKind::Keyword)
                        .with_documentation("Immutable data field (Value subclass)")
                        .with_detail("field: name :: Type = default"),
                );
            }
            ClassKind::Actor => {
                completions.push(
                    Completion::new("state:", CompletionKind::Keyword)
                        .with_documentation("Mutable process state (Actor subclass)")
                        .with_detail("state: name :: Type = default"),
                );
            }
            ClassKind::Object => {
                // Object subclasses cannot have instance data — don't offer either keyword
            }
        }
        // ADR 0123 §4 (BT-3539): offer `migrateFromV<N-1>:` in a class body
        // once the class has bumped `shapeVersion:` past the implicit
        // default. `N-1` is read off the class's own declared
        // `shape_version` (`effective_shape_version`), never hardcoded — a
        // class at v3 offers `migrateFromV2:`, one at v5 offers
        // `migrateFromV4:`. Suppressed once that step already exists, so
        // completion doesn't re-suggest a hook the author already wrote.
        let target_version = class.effective_shape_version();
        if target_version > 1 {
            let prev_version = target_version - 1;
            let already_defined = declared_shape_migrations(class)
                .iter()
                .any(|(n, _)| *n == prev_version);
            if !already_defined {
                let selector = format!("migrateFromV{prev_version}:");
                completions.push(
                    Completion::new(selector.clone(), CompletionKind::Function)
                        .with_documentation(format!(
                            "Migration step: shape v{prev_version} → v{target_version} (ADR 0123)"
                        ))
                        .with_detail(format!("class {selector} old -> Dictionary =>")),
                );
            }
        }
    }
}
/// Returns `true` if the cursor is after `self.` (possibly followed by a
/// partial identifier the user is typing, e.g., `self.co|`).
fn is_after_self_dot(source: &str, offset: u32) -> bool {
    let bytes = source.as_bytes();
    let offset = offset as usize;
    // Back up over any trailing identifier fragment (e.g., `self.co|` → `self.|`).
    let mut cursor = offset;
    while cursor > 0
        && bytes
            .get(cursor - 1)
            .is_some_and(|&b| is_identifier_char(b))
    {
        cursor -= 1;
    }
    if cursor < 5 {
        return false;
    }
    // Use safe slicing to avoid panicking on UTF-8 boundary misalignment.
    let Some(slice) = source.get(cursor - 5..cursor) else {
        return false;
    };
    if slice != "self." {
        return false;
    }
    // Ensure `self` is a standalone keyword, not the tail of another identifier
    // (e.g., `doself.` should not match).
    cursor == 5
        || bytes
            .get(cursor - 6)
            .is_none_or(|&b| !is_identifier_char(b))
}
/// Computes completions for the `self.` context: state fields + instance methods.
fn compute_self_dot_completions(
    class_name: &str,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
) -> Vec<Completion> {
    let mut completions = Vec::new();
    // Add state fields (including inherited from superclasses)
    for field_name in hierarchy.all_state(class_name) {
        // A field that is internal to another package (ADR 0071)
        if current_package.is_some_and(|package| {
            hierarchy
                .field_internal_elsewhere(class_name, &field_name, package)
                .is_some()
        }) {
            continue;
        }
        completions.push(
            Completion::new(field_name.as_str(), CompletionKind::Field)
                .with_documentation(format!("Field: {field_name}")),
        );
    }
    // Add instance methods (delegate filtering uses receiver_class, not context)
    let mut seen = HashSet::new();
    for method in hierarchy.all_methods(class_name) {
        if method.selector == "delegate"
            && method.defined_in == "Actor"
            && !hierarchy.is_native(class_name)
        {
            continue;
        }
        // Filter internal methods from other packages (ADR 0071)
        if is_cross_package_internal_method(&method, hierarchy, current_package) {
            continue;
        }
        if seen.insert(method.selector.clone()) {
            let doc = method_completion_doc(&method, false);
            completions.push(with_method_doc(
                Completion::new(method.selector.as_str(), CompletionKind::Function)
                    .with_detail(method_completion_detail(&method, class_name)),
                doc,
            ));
        }
    }
    completions
}
/// Adds identifier completions from the module and the current method scope.
fn add_identifier_completions(module: &Module, offset: u32, completions: &mut Vec<Completion>) {
    let mut identifiers = HashSet::new();
    // Collect all identifiers from top-level expressions
    for stmt in &module.expressions {
        collect_identifiers_from_expr(&stmt.expression, &mut identifiers);
    }
    // Collect identifiers from the method body containing the cursor
    if let Some(method) = find_method_at_offset(module, offset) {
        for param in &method.parameters {
            identifiers.insert(param.name.name.clone());
        }
        for stmt in &method.body {
            collect_identifiers_from_expr(&stmt.expression, &mut identifiers);
        }
    }
    // Add them as completions
    for ident in identifiers {
        completions.push(Completion::new(ident, CompletionKind::Variable));
    }
}
/// Finds the method definition containing the given byte offset.
///
/// Uses `Span::end()` (exclusive) correctly: checks `offset < end`, then
/// probes `offset - 1` for the cursor-at-end-of-method boundary case
/// (common when typing at the end of a method body).
fn find_method_at_offset(module: &Module, offset: u32) -> Option<&MethodDefinition> {
    let probe = offset.saturating_sub(1);
    // Check instance and class methods in classes
    for class in &module.classes {
        for method in class.methods.iter().chain(class.class_methods.iter()) {
            let span = method.span;
            if (offset >= span.start() && offset < span.end())
                || (probe >= span.start() && probe < span.end())
            {
                return Some(method);
            }
        }
    }
    // Check standalone method definitions
    for smd in &module.method_definitions {
        let span = smd.method.span;
        if (offset >= span.start() && offset < span.end())
            || (probe >= span.start() && probe < span.end())
        {
            return Some(&smd.method);
        }
    }
    None
}
/// The `json` of a `json@` or `json@Par` that ends at the cursor.
fn qualifier_before_cursor(source: &str, offset: u32) -> Option<&str> {
    let before = source.get(..offset as usize)?;
    let is_name = |c: char| c.is_ascii_alphanumeric() || c == '_';
    let before = before.trim_end_matches(is_name).strip_suffix('@')?;
    let package = &before[before.trim_end_matches(is_name).len()..];
    package
        .starts_with(|c: char| c.is_ascii_lowercase())
        .then_some(package)
}

/// The classes, protocols and type aliases of `package`, for `package@`.
fn compute_qualified_completions(
    package: &str,
    module: &Module,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
    alias_registry: Option<&AliasRegistry>,
    protocol_registry: Option<&ProtocolRegistry>,
) -> Vec<Completion> {
    // What the current package declares carries no package in the registries
    // of protocols and aliases.
    let declares = |declared: Option<&str>| declared.or(current_package) == Some(package);
    let mut completions = Vec::new();
    add_class_name_completions(module, hierarchy, current_package, &mut completions);
    completions.retain(|c| {
        let protocol = protocol_registry.and_then(|registry| registry.get(&c.label));
        match hierarchy.get_class(&c.label).map(|class| &class.package) {
            Some(Some(owner)) => owner == package,
            _ => protocol.is_some_and(|protocol| declares(protocol.package.as_deref())),
        }
    });
    if let Some(aliases) = alias_registry {
        let mut names = Vec::new();
        add_alias_name_completions(module, aliases, current_package, &mut names);
        names.retain(|c| {
            declares(
                aliases
                    .get(&c.label)
                    .and_then(|alias| alias.package.as_deref()),
            )
        });
        completions.append(&mut names);
    }
    if let Some(protocols) = protocol_registry {
        for name in protocols.protocol_names() {
            let owner = protocols.get(name).and_then(|p| p.package.as_deref());
            if declares(owner) && hierarchy.get_class(name).is_none() {
                completions.push(
                    Completion::new(name.as_str(), CompletionKind::Class)
                        .with_documentation(format!("Protocol: {name}")),
                );
            }
        }
    }
    completions
}
/// Adds class names as completions (from module + hierarchy builtins).
fn add_class_name_completions(
    module: &Module,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
    completions: &mut Vec<Completion>,
) {
    let mut seen = HashSet::new();
    // Add user-defined classes from the module (with richer documentation)
    // These are always visible (same-file classes are same-package by definition).
    for class in &module.classes {
        let name = &class.name.name;
        if seen.insert(name.clone()) {
            let doc = class.superclass.as_ref().map_or_else(
                || format!("Class: {name}"),
                |s| format!("Class: {name} (extends {})", s.name),
            );
            completions.push(
                Completion::new(name.as_str(), CompletionKind::Class).with_documentation(doc),
            );
        }
    }
    // Add all known classes from the hierarchy (builtins + any others),
    // filtering out internal classes from other packages (ADR 0071).
    for class_name in hierarchy.class_names() {
        if seen.insert(class_name.clone()) {
            if let Some(info) = hierarchy.get_class(class_name.as_str()) {
                if is_cross_package_internal_class(info, current_package) {
                    continue;
                }
                let doc = info.superclass.as_ref().map_or_else(
                    || format!("Class: {class_name}"),
                    |s| format!("Class: {class_name} (extends {s})"),
                );
                completions.push(
                    Completion::new(class_name.as_str(), CompletionKind::Class)
                        .with_documentation(doc),
                );
            } else {
                completions.push(
                    Completion::new(class_name.as_str(), CompletionKind::Class)
                        .with_documentation(format!("Class: {class_name}")),
                );
            }
        }
    }
}
/// Adds type alias names as completions (module-local `type` declarations
/// plus any project-wide aliases in `alias_registry`) — the alias-namespace
/// counterpart to [`add_class_name_completions`] (ADR 0108 Phase 8).
///
/// Aliases are never registered into [`ClassHierarchy`] (they're checked
/// bidirectionally against it instead — see `alias_registry.rs`'s module
/// doc), so they need this separate loop rather than folding into the
/// existing hierarchy walk. Mirrors `add_class_name_completions`'s
/// same-file-first, then-registry dedup shape — including filtering
/// cross-package `internal` entries out of the *project-wide* loop only
/// (same-file aliases are always same-package by definition, so
/// `module.type_aliases` never needs the check, exactly like
/// `add_class_name_completions`'s `module.classes` loop above).
fn add_alias_name_completions(
    module: &Module,
    alias_registry: &AliasRegistry,
    current_package: Option<&str>,
    completions: &mut Vec<Completion>,
) {
    let mut seen = HashSet::new();
    // Same-file aliases first (richer documentation: doc comment available).
    for alias in &module.type_aliases {
        let name = &alias.name.name;
        if seen.insert(name.clone()) {
            let mut doc = format!(
                "type alias: {} = {}",
                beamtalk_core::unparse::type_alias_head_display(
                    name,
                    alias.params.iter().map(|p| p.name.name.as_str())
                ),
                beamtalk_core::unparse::unparse_type_annotation_display(&alias.annotation)
            );
            if let Some(doc_comment) = alias
                .doc_comment
                .as_deref()
                .map(beamtalk_core::doc_extract::strip_skip_markers)
                .map(|d| d.trim().to_owned())
                .filter(|s| !s.is_empty())
            {
                let _ = write!(doc, "\n\n{doc_comment}");
            }
            completions.push(
                Completion::new(name.as_str(), CompletionKind::Class).with_documentation(doc),
            );
        }
    }
    // Project-wide aliases (cross-file, from `AliasRegistry`).
    for (name, info) in alias_registry.aliases() {
        if is_cross_package_internal_alias(info, current_package) {
            continue;
        }
        if seen.insert(name.clone()) {
            let doc = format!(
                "type alias: {} = {}",
                beamtalk_core::unparse::type_alias_head_display(
                    name,
                    info.params.iter().map(EcoString::as_str)
                ),
                beamtalk_core::unparse::unparse_type_annotation_display(&info.annotation)
            );
            completions.push(
                Completion::new(name.as_str(), CompletionKind::Class).with_documentation(doc),
            );
        }
    }
}

/// Inside a `type` declaration, its own type parameters (ADR 0164 §8): a
/// parameter is in scope only on its alias's right-hand side, so it is
/// offered there and nowhere else.
fn add_alias_param_completions(module: &Module, offset: u32, completions: &mut Vec<Completion>) {
    let Some(alias) = module
        .type_aliases
        .iter()
        .find(|alias| offset >= alias.name.span.end() && offset <= alias.span.end())
    else {
        return;
    };
    for param in &alias.params {
        completions.push(
            Completion::new(param.name.name.as_str(), CompletionKind::Class)
                .with_detail(format!("type parameter of `{}`", alias.name.name)),
        );
    }
}

/// Returns `true` if the alias is internal and belongs to a different
/// package than `current_package` (ADR 0071/0108) — the alias-namespace
/// counterpart to [`is_cross_package_internal_class`], with identical
/// semantics (an unknown package on either side is never treated as a
/// collision, matching `AliasRegistry::add_pre_loaded`'s own conservative
/// seeding-boundary rule).
fn is_cross_package_internal_alias(
    info: &beamtalk_core::semantic_analysis::AliasInfo,
    current_package: Option<&str>,
) -> bool {
    if !info.is_internal {
        return false;
    }
    let Some(alias_pkg) = info.package.as_deref() else {
        return false;
    };
    let Some(cur_pkg) = current_package else {
        return false;
    };
    alias_pkg != cur_pkg
}

/// Recursively collects identifiers from an expression.
fn collect_identifiers_from_expr(expr: &Expression, identifiers: &mut HashSet<EcoString>) {
    match expr {
        Expression::Identifier(ident) => {
            identifiers.insert(ident.name.clone());
        }
        Expression::Assignment { target, value, .. } => {
            collect_identifiers_from_expr(target, identifiers);
            collect_identifiers_from_expr(value, identifiers);
        }
        Expression::MessageSend {
            receiver,
            arguments,
            ..
        } => {
            collect_identifiers_from_expr(receiver, identifiers);
            for arg in arguments {
                collect_identifiers_from_expr(arg, identifiers);
            }
        }
        Expression::Block(block) => {
            for param in &block.parameters {
                identifiers.insert(param.name.clone());
            }
            for stmt in &block.body {
                collect_identifiers_from_expr(&stmt.expression, identifiers);
            }
        }
        Expression::Return { value, .. } => {
            collect_identifiers_from_expr(value, identifiers);
        }
        Expression::ArrayLiteral { elements, .. } | Expression::TupleLiteral { elements, .. } => {
            for e in elements {
                collect_identifiers_from_expr(e, identifiers);
            }
        }
        Expression::Parenthesized { expression, .. } => {
            collect_identifiers_from_expr(expression, identifiers);
        }
        Expression::FieldAccess { receiver, .. } => {
            // Only recurse into the receiver — the field name is accessed on
            // the receiver, not a standalone variable in scope.
            collect_identifiers_from_expr(receiver, identifiers);
        }
        Expression::Cascade {
            receiver, messages, ..
        } => {
            collect_identifiers_from_expr(receiver, identifiers);
            for msg in messages {
                for arg in &msg.arguments {
                    collect_identifiers_from_expr(arg, identifiers);
                }
            }
        }
        Expression::Match { value, arms, .. } => {
            collect_identifiers_from_expr(value, identifiers);
            for arm in arms {
                collect_identifiers_from_expr(&arm.body, identifiers);
            }
        }
        Expression::StringInterpolation { segments, .. } => {
            for segment in segments {
                if let beamtalk_core::ast::StringSegment::Interpolation(expr) = segment {
                    collect_identifiers_from_expr(expr, identifiers);
                }
            }
        }
        Expression::BinaryConstruction { segments, .. } => {
            for expr in segments.iter().flat_map(BinarySegment::sub_expressions) {
                collect_identifiers_from_expr(expr, identifiers);
            }
        }
        _ => {}
    }
}
/// Distinguishes between instance-side and class-side receivers for type-filtered completions.
#[derive(Debug)]
enum ReceiverSide {
    /// An instance of the class (show instance methods)
    Instance(EcoString),
    /// The class itself (show class-side methods like `spawn`, `new`)
    Class(EcoString),
    /// The class object of some class conforming to the named protocol — a
    /// `P class` value (ADR 0144). Shows `P`'s `class` requirements, then the
    /// class-object protocol every class answers.
    ProtocolClass(EcoString),
}
/// Finds the inferred type of the expression immediately before the cursor.
///
/// This enables type-filtered completions: if the cursor follows an expression
/// with a known type, we can restrict method suggestions to that type.
///
/// Returns `None` if no receiver can be determined (falls back to showing all methods).
fn find_receiver_type(module: &Module, offset: u32, type_map: &TypeMap) -> Option<ReceiverSide> {
    // Search expressions for one that ends just before the cursor
    // (the cursor is after the receiver, typing a message to send)
    let expressions = module
        .expressions
        .iter()
        .map(|s| &s.expression)
        .chain(module.classes.iter().flat_map(|c| {
            c.methods
                .iter()
                .chain(c.class_methods.iter())
                .flat_map(|m| m.body.iter().map(|s| &s.expression))
        }))
        .chain(
            module
                .method_definitions
                .iter()
                .flat_map(|smd| smd.method.body.iter().map(|s| &s.expression)),
        );
    for expr in expressions {
        if let Some(ty) = find_receiver_in_expr(expr, offset, type_map) {
            return Some(ty);
        }
    }
    None
}
/// If the cursor completes a pipeline stage, the byte offset where the value
/// piped into that stage ends.
///
/// This works on tokens, not the AST (ADR 0145 § 2, consequence 3): the parser
/// desugars `|>` into nested sends, and a `|>` with no stage after it yet
/// leaves no send behind. A stage is being completed when the last token
/// before the cursor is a `PipeGt`, or an identifier ending at the cursor (a
/// partial selector) right after a `PipeGt`. The answer is the end of the
/// token before that `|>`.
fn pipeline_receiver_end(source: &str, offset: u32) -> Option<u32> {
    let before = source.get(..offset as usize)?;
    let tokens = lex(before);
    let mut rev = tokens.iter().rev();
    let mut last = rev.next()?;
    if matches!(last.kind(), TokenKind::Identifier(_)) && last.span().end() == offset {
        last = rev.next()?;
    }
    if !matches!(last.kind(), TokenKind::PipeGt) {
        return None;
    }
    rev.next().map(|token| token.span().end())
}

/// The receiver side of the pipeline value that ends at `end`: the outermost
/// expression ending there, since `|>` binds looser than every message
/// (`a at: 1 |> m` sends `m` to `a at: 1`, not to `1`).
///
/// An assignment or return is never a pipeline's value (it binds looser
/// still), so the walk looks through them.
fn find_pipeline_receiver_type(
    module: &Module,
    end: u32,
    type_map: &TypeMap,
) -> Option<ReceiverSide> {
    // The walk is pre-order, so the first match is the outermost one.
    let mut found: Option<Option<ReceiverSide>> = None;
    for_each_expr_seq(module, |body| {
        for stmt in body {
            if found.is_some() {
                return;
            }
            walk_expression(&stmt.expression, &mut |expr| {
                if found.is_none()
                    && expr.span().end() == end
                    && !matches!(
                        expr,
                        Expression::Assignment { .. } | Expression::Return { .. }
                    )
                {
                    found = Some(receiver_side_of_expr(expr, type_map));
                }
            });
        }
    });
    found.flatten()
}

/// The completion [`ReceiverSide`] of `expr` itself, as the receiver of the
/// next message: a class reference (or `SomeClass class`) offers class-side
/// methods, anything else its inferred type.
fn receiver_side_of_expr(expr: &Expression, type_map: &TypeMap) -> Option<ReceiverSide> {
    match expr {
        Expression::ClassReference { name, .. } => Some(ReceiverSide::Class(name.name.clone())),
        // `SomeClass class <TAB>` — `class` sent to a ClassReference stays on class-side
        Expression::MessageSend {
            receiver, selector, ..
        } if selector.name() == "class" => match canonical_operand(receiver) {
            Expression::ClassReference { name, .. } => Some(ReceiverSide::Class(name.name.clone())),
            _ => type_of_parsed(type_map, expr).and_then(receiver_side_of_type),
        },
        // A removed operand wrapper has no type-map entry of its own
        // (BT-4237): `type_of_parsed` completes it as its inner expression.
        _ => type_of_parsed(type_map, expr).and_then(receiver_side_of_type),
    }
}

/// Map an inferred type to the completion [`ReceiverSide`] for the value it
/// describes: a `Known` instance offers instance-side methods, while a `Meta`
/// metatype (a class object, ADR 0083) offers class-side methods, and a
/// `ProtocolMeta` (`P class`, ADR 0144) offers `P`'s `class` requirements.
/// Unions, Dynamic, and Never have no single receiver side.
fn receiver_side_of_type(ty: &InferredType) -> Option<ReceiverSide> {
    match ty {
        // A map shape (ADR 0147) is a `Dictionary` for every message that is
        // not a shape-aware keyed operation, so it completes as one.
        InferredType::Known { .. } | InferredType::Shape { .. } => ty
            .instance_class()
            .map(|(n, _)| ReceiverSide::Instance(n.clone())),
        // An unbound type variable completes as the (unknown) class of its
        // name, as it did when it was a `Known` (BT-6314).
        InferredType::TypeVar { name, .. } => Some(ReceiverSide::Instance(name.clone())),
        // A symbol singleton completes as the instance of its source spelling
        // (`#ok`), as it did when it was a `Known` (BT-6314).
        InferredType::Singleton { name, .. } => {
            Some(ReceiverSide::Instance(format!("#{name}").into()))
        }
        InferredType::Meta { class_name: n, .. } => Some(ReceiverSide::Class(n.clone())),
        InferredType::ProtocolMeta {
            protocol_name: n, ..
        } => Some(ReceiverSide::ProtocolClass(n.clone())),
        InferredType::Union { .. }
        | InferredType::Dynamic(_)
        | InferredType::Never
        // A `Negation` (`Symbol \ #foo`) has no single receiver side (ADR 0102).
        | InferredType::Negation { .. }
        // Nor does an `Intersection` (`P1 & P2`, ADR 0102) — it has no
        // single class name to dispatch instance/class-side completions from.
        | InferredType::Intersection { .. }
        // A recursive alias reference completes through its head-normal form
        // (ADR 0164 phase 5); until then, like the union it usually is, no
        // single receiver side.
        | InferredType::AliasRef { .. } => None,
    }
}

/// Recursively search for a receiver expression at the given cursor offset.
///
/// The cursor is "within" an expression when it is on it, just after it, or one
/// space past it ([`CursorBound::Trailing`]): completion runs on the token the
/// user has just finished typing.
fn find_receiver_in_expr(
    expr: &Expression,
    offset: u32,
    type_map: &TypeMap,
) -> Option<ReceiverSide> {
    if !CursorBound::Trailing.contains(expr.span(), offset) {
        return None;
    }
    // The cursor is "right after" an expression when it is at its end or one
    // space past it.
    let just_after =
        |span: Span| offset >= span.end() && CursorBound::Trailing.contains(span, offset);
    // Children are tried last to first: `Trailing` lets an earlier sibling's
    // span reach the next one's first character, and the cursor belongs to the
    // token typed last.
    let nested = || {
        children_in_source_order(expr)
            .into_iter()
            .rev()
            .find_map(|child| find_receiver_in_expr(child, offset, type_map))
    };
    match expr {
        // If cursor is right after a message send, the result type is the receiver
        Expression::MessageSend {
            receiver,
            arguments,
            span,
            ..
        } => {
            // Check arguments first (inner-most match wins)
            for arg in arguments {
                if let Some(ty) = find_receiver_in_expr(arg, offset, type_map) {
                    return Some(ty);
                }
            }
            if let Some(ty) = find_receiver_in_expr(receiver, offset, type_map) {
                return Some(ty);
            }
            // If cursor is just after the message send span, use the send's result type
            if just_after(*span) {
                return receiver_side_of_expr(expr, type_map);
            }
            None
        }
        // If cursor is right after an identifier, use its type
        Expression::Identifier(ident) => {
            if just_after(ident.span) {
                type_map.get(ident.span).and_then(receiver_side_of_type)
            } else {
                None
            }
        }
        // If cursor is right after a class reference, use class-side methods;
        // after a literal, its type.
        Expression::ClassReference { span, .. } | Expression::Literal(_, span) => {
            if just_after(*span) {
                receiver_side_of_expr(expr, type_map)
            } else {
                None
            }
        }
        // If cursor is right after a field access (`self.transport`), use the
        // field's type — e.g. a `:: Transport class` field (ADR 0144).
        Expression::FieldAccess { span, .. } => {
            if just_after(*span) {
                type_map.get(*span).and_then(receiver_side_of_type)
            } else {
                nested()
            }
        }
        Expression::Parenthesized { span, .. } => {
            if just_after(*span) {
                receiver_side_of_expr(expr, type_map)
            } else {
                nested()
            }
        }
        // Assignments, blocks and every other container: descend.
        _ => nested(),
    }
}

/// Adds completions filtered by a known receiver type.
///
/// Returns `true` if completions were added (caller should skip context-based fallback).
fn add_receiver_type_completions(
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    receiver_type: Option<&ReceiverSide>,
    context: &ClassContext<'_>,
    current_package: Option<&str>,
    completions: &mut Vec<Completion>,
) -> bool {
    let mut seen = HashSet::new();
    match receiver_type {
        Some(ReceiverSide::Instance(class_name)) if hierarchy.has_class(class_name) => {
            for method in hierarchy.all_methods(class_name) {
                if should_exclude_delegate(
                    &method.selector,
                    &method.defined_in,
                    context,
                    Some(class_name),
                    hierarchy,
                ) {
                    continue;
                }
                // Filter internal methods from other packages (ADR 0071)
                if is_cross_package_internal_method(&method, hierarchy, current_package) {
                    continue;
                }
                if seen.insert(method.selector.clone()) {
                    let doc = method_completion_doc(&method, false);
                    completions.push(with_method_doc(
                        Completion::new(method.selector.as_str(), CompletionKind::Function)
                            .with_detail(method_completion_detail(&method, class_name)),
                        doc,
                    ));
                }
            }
            true
        }
        Some(ReceiverSide::Class(class_name)) if hierarchy.has_class(class_name) => {
            for method in hierarchy.all_class_methods(class_name) {
                if should_exclude_delegate(
                    &method.selector,
                    &method.defined_in,
                    context,
                    Some(class_name),
                    hierarchy,
                ) {
                    continue;
                }
                // Filter internal methods from other packages (ADR 0071)
                if is_cross_package_internal_method(&method, hierarchy, current_package) {
                    continue;
                }
                if seen.insert(method.selector.clone()) {
                    let doc = method_completion_doc(&method, true);
                    completions.push(with_method_doc(
                        Completion::new(method.selector.as_str(), CompletionKind::Function)
                            .with_detail(method_completion_detail(&method, class_name)),
                        doc,
                    ));
                }
            }
            true
        }
        Some(ReceiverSide::ProtocolClass(protocol_name)) => {
            let Some(protocol) = protocol_registry.get(protocol_name) else {
                return false;
            };
            // The protocol's `class` requirements first — the selectors the
            // type checker resolves a `P class` send against (ADR 0144).
            let receiver_display = format!("{protocol_name} class");
            for requirement in &protocol.class_methods {
                if seen.insert(requirement.selector.clone()) {
                    completions.push(
                        Completion::new(requirement.selector.as_str(), CompletionKind::Function)
                            .with_documentation(format!(
                                "class requirement of protocol `{protocol_name}`"
                            ))
                            .with_detail(requirement_completion_detail(
                                requirement,
                                &receiver_display,
                            )),
                    );
                }
            }
            // Then the class-object protocol every class answers: the
            // metaclass tower's instance side (`Metaclass → Class →
            // Behaviour → Object → ProtoObject`, ADR 0083), the fallback the
            // type checker resolves a `P class` send against.
            for method in hierarchy.all_methods("Metaclass") {
                if is_cross_package_internal_method(&method, hierarchy, current_package) {
                    continue;
                }
                if seen.insert(method.selector.clone()) {
                    let doc = method_completion_doc(&method, false);
                    completions.push(with_method_doc(
                        Completion::new(method.selector.as_str(), CompletionKind::Function)
                            .with_detail(method_completion_detail(&method, &method.defined_in)),
                        doc,
                    ));
                }
            }
            true
        }
        _ => false,
    }
}
/// Builds a detail string for a completion item showing type information.
///
/// Example: `on Counter -> Integer` or `on Integer (other: Number) -> Number`
fn method_completion_detail(
    method: &beamtalk_core::semantic_analysis::class_hierarchy::MethodInfo,
    class_name: &str,
) -> String {
    signature_detail(
        class_name,
        &signature_text::param_type_texts(&method.param_types),
        signature_text::type_text(method.return_type.as_ref()),
    )
}
/// [`method_completion_detail`] for a protocol `class` requirement (ADR
/// 0144), whose signature is declared on the protocol rather than on a
/// class: e.g. `on Transport class (String) -> Transport`.
fn requirement_completion_detail(requirement: &ProtocolMethodRequirement, owner: &str) -> String {
    signature_detail(
        owner,
        &signature_text::param_type_texts(&requirement.param_types),
        signature_text::type_text(requirement.return_type.as_ref()),
    )
}
/// The shared `on Owner (P1, P2) -> R` completion-detail format: parameter
/// types appear only when at least one is declared (an undeclared one shows
/// as `Dynamic`), the return type only when declared.
fn signature_detail(
    owner: &str,
    param_types: &[Option<String>],
    return_type: Option<String>,
) -> String {
    let mut detail = format!("on {owner}");
    if param_types.iter().any(Option::is_some) {
        let type_parts: Vec<&str> = param_types
            .iter()
            .map(|t| t.as_deref().unwrap_or("Dynamic"))
            .collect();
        let _ = write!(detail, " ({})", type_parts.join(", "));
    }
    if let Some(return_type) = return_type {
        let _ = write!(detail, " -> {return_type}");
    }
    detail
}
/// Returns the documentation string for a method completion, or `None` when
/// the method has a doc string that is nothing but `btskip` marker lines (so
/// there is no documentation to show; BT-6256).
///
/// Uses the generated `doc` string if present; otherwise falls back to the
/// `DefinedIn#selector` format used for user-written methods.
fn method_completion_doc(
    method: &beamtalk_core::semantic_analysis::class_hierarchy::MethodInfo,
    class_side: bool,
) -> Option<String> {
    if let Some(doc) = &method.doc {
        let stripped = beamtalk_core::doc_extract::strip_skip_markers(doc);
        return (!stripped.trim().is_empty()).then(|| stripped.into_owned());
    }
    Some(if class_side {
        format!("class {}#{}", method.defined_in, method.selector)
    } else {
        format!("{}#{}", method.defined_in, method.selector)
    })
}
/// Attaches a method's completion documentation, when it has any.
fn with_method_doc(completion: Completion, doc: Option<String>) -> Completion {
    match doc {
        Some(doc) => completion.with_documentation(doc),
        None => completion,
    }
}
/// Returns `true` if the `delegate` method from `Actor` should be excluded from completions.
///
/// The sealed `delegate` method on `Actor` is only meaningful for native classes
/// (those with a `native:` declaration). Showing it on non-native actors would be
/// misleading since calling it raises an error at runtime (ADR 0056).
///
/// Only filters `delegate` when it is defined on `Actor` — user-defined methods
/// named `delegate` on other classes are not affected.
///
/// When a concrete receiver class is known (typed completions), the receiver's
/// native status is used instead of the editing context.
fn should_exclude_delegate(
    selector: &str,
    defined_in: &str,
    context: &ClassContext<'_>,
    receiver_class: Option<&str>,
    hierarchy: &ClassHierarchy,
) -> bool {
    // ADR 0101: `delegate` is a sentinel on both the `Actor` base
    // (ADR 0056) and the `Object` base. On non-native classes it raises at
    // runtime, so hide it from completions there. User-defined `delegate`
    // methods on other classes are unaffected.
    if selector != "delegate" || (defined_in != "Actor" && defined_in != "Object") {
        return false;
    }
    // When the receiver class is known, check its native status directly.
    if let Some(class_name) = receiver_class {
        return !hierarchy.is_native(class_name);
    }
    // Fallback to editing context for untyped completions.
    match context {
        ClassContext::InstanceMethod(class)
        | ClassContext::ClassMethod(class)
        | ClassContext::ClassBody(class) => class.backing_module.is_none(),
        ClassContext::StandaloneInstanceMethod(name)
        | ClassContext::StandaloneClassMethod(name) => !hierarchy.is_native(name),
        ClassContext::TopLevel => true,
    }
}
/// Adds method completions from the class hierarchy.
///
/// Uses the cursor's class context to provide relevant completions:
/// - In an instance method: instance methods of the enclosing class
/// - In a class method: class-side methods of the enclosing class
/// - At top level: all methods from all module classes + Object methods
///
/// When `receiver_type` is `Some`, completions are filtered to only show methods
/// available on that type — instance methods for `Instance`, class-side methods
/// for `Class` (type-aware completions).
#[allow(clippy::too_many_lines)]
fn add_hierarchy_completions(
    module: &Module,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    context: &ClassContext<'_>,
    receiver_type: Option<&ReceiverSide>,
    current_package: Option<&str>,
    completions: &mut Vec<Completion>,
) {
    // If we have a known receiver type, show only methods for that type
    if add_receiver_type_completions(
        hierarchy,
        protocol_registry,
        receiver_type,
        context,
        current_package,
        completions,
    ) {
        return;
    }
    let mut seen = HashSet::new();
    // Fall back to context-based completions (Dynamic or no receiver)
    match context {
        ClassContext::InstanceMethod(_) | ClassContext::StandaloneInstanceMethod(_) => {
            let (class_name, _) = context.self_class().unwrap_or_default();
            let class_name = class_name.as_str();
            collect_method_completions(
                hierarchy.all_methods(class_name),
                false,
                context,
                None,
                hierarchy,
                current_package,
                &mut seen,
                completions,
            );
            // State/field completions are only offered after `self.` — see
            // the `is_after_self_dot` early-return path in
            // `compute_self_dot_completions`.
        }
        ClassContext::ClassMethod(_) | ClassContext::StandaloneClassMethod(_) => {
            let (class_name, _) = context.self_class().unwrap_or_default();
            let class_name = class_name.as_str();
            collect_method_completions(
                hierarchy.all_class_methods(class_name),
                true,
                context,
                None,
                hierarchy,
                current_package,
                &mut seen,
                completions,
            );
            // Also include instance methods (class methods can access them via instances)
            collect_method_completions(
                hierarchy.all_methods(class_name),
                false,
                context,
                None,
                hierarchy,
                current_package,
                &mut seen,
                completions,
            );
        }
        ClassContext::ClassBody(class) => {
            // Inside a class body but not in a method — show instance and class-side methods
            let class_name = class.name.name.as_str();
            collect_method_completions(
                hierarchy.all_methods(class_name),
                false,
                context,
                None,
                hierarchy,
                current_package,
                &mut seen,
                completions,
            );
            collect_method_completions(
                hierarchy.all_class_methods(class_name),
                true,
                context,
                None,
                hierarchy,
                current_package,
                &mut seen,
                completions,
            );
        }
        ClassContext::TopLevel => {
            for class in &module.classes {
                let name = class.name.name.as_str();
                collect_method_completions(
                    hierarchy.all_methods(name),
                    false,
                    context,
                    None,
                    hierarchy,
                    current_package,
                    &mut seen,
                    completions,
                );
                collect_method_completions(
                    hierarchy.all_class_methods(name),
                    true,
                    context,
                    None,
                    hierarchy,
                    current_package,
                    &mut seen,
                    completions,
                );
            }
            // Always include common Object/ProtoObject methods for general completions
            collect_method_completions(
                hierarchy.all_methods("Object"),
                false,
                context,
                None,
                hierarchy,
                current_package,
                &mut seen,
                completions,
            );
        }
    }
}
/// Collects methods into completions, filtering out `delegate` where inappropriate
/// and internal methods from other packages (ADR 0071).
#[allow(clippy::too_many_arguments)]
fn collect_method_completions(
    methods: impl IntoIterator<Item = beamtalk_core::semantic_analysis::class_hierarchy::MethodInfo>,
    is_class_side: bool,
    context: &ClassContext<'_>,
    receiver_class: Option<&str>,
    hierarchy: &ClassHierarchy,
    current_package: Option<&str>,
    seen: &mut HashSet<EcoString>,
    completions: &mut Vec<Completion>,
) {
    for method in methods {
        if should_exclude_delegate(
            &method.selector,
            &method.defined_in,
            context,
            receiver_class,
            hierarchy,
        ) {
            continue;
        }
        // Filter internal methods from other packages (ADR 0071)
        if is_cross_package_internal_method(&method, hierarchy, current_package) {
            continue;
        }
        if seen.insert(method.selector.clone()) {
            let doc = method_completion_doc(&method, is_class_side);
            completions.push(with_method_doc(
                Completion::new(method.selector.as_str(), CompletionKind::Function),
                doc,
            ));
        }
    }
}
/// Removes duplicate completions based on label.
///
/// Keeps the first occurrence of each unique label.
fn deduplicate_completions(completions: &mut Vec<Completion>) {
    let mut seen = HashSet::new();
    completions.retain(|c| {
        // Check for existence before cloning
        if seen.contains(&c.label) {
            false
        } else {
            seen.insert(c.label.clone());
            true
        }
    });
}
/// Resolve the inferred type of an expression for REPL completion fallback.
///
/// Parses `source` as a Beamtalk expression, runs type inference using `hierarchy`,
/// and returns the class name of the last top-level expression's type.
///
/// Returns `None` when:
/// - No top-level expression was parsed (empty or only class/method definitions)
/// - The type cannot be statically determined (`Dynamic`)
///
/// Used by the `resolve_completion_type` compiler port command to handle complex
/// expressions that `tokenise_send_chain/1` cannot parse (parenthesised
/// subexpressions, binary message chains, keyword sends mid-chain).
///
/// `native_type_registry` (ADR 0075) lets an expression whose type
/// came from an FFI call resolve to its typed return. `None` when no registry
/// is available to the caller — the `beamtalk-compiler-port` REPL completion
/// path currently has none readily available in its call chain.
#[must_use]
pub fn resolve_expression_type(
    source: &str,
    hierarchy: &ClassHierarchy,
    native_type_registry: Option<&NativeTypeRegistry>,
) -> Option<String> {
    resolve_statement_types(source, hierarchy, native_type_registry)
        .pop()
        .flatten()
}

/// The inferred class of each top-level statement's value in `source`, in
/// order: one parse and one inference pass for the whole source, so
/// statement `i` is typed in the context of the statements before it.
/// [`resolve_expression_type`] is the last entry, so a REPL eval's result and
/// each step of a traced eval are typed by one rule (BT-5834). The compiler
/// port additionally reports no class from the first statement holding a `^`
/// that can end the eval (BT-5851,
/// `statement_classes_before_early_return`); completion's answer does not
/// apply that rule.
///
/// An entry is `None` when that statement's type cannot be statically
/// determined (`Dynamic`).
#[must_use]
pub fn resolve_statement_types(
    source: &str,
    hierarchy: &ClassHierarchy,
    native_type_registry: Option<&NativeTypeRegistry>,
) -> Vec<Option<String>> {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
    let (module, _diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    let type_map =
        beamtalk_core::semantic_analysis::infer_types(&module, hierarchy, native_type_registry);
    statement_classes(&module, &type_map)
}

/// The class of each of `module`'s top-level statements in an
/// already-computed `type_map`: the rule [`resolve_statement_types`] applies
/// after its own inference, shared with the compiler port, which reads the
/// type map of the analysis its compile already ran (BT-5834).
#[must_use]
pub fn statement_classes(
    module: &beamtalk_core::ast::Module,
    type_map: &beamtalk_core::semantic_analysis::type_checker::TypeMap,
) -> Vec<Option<String>> {
    module
        .expressions
        .iter()
        .map(|statement| {
            // A map shape (`#{#a => 1}`, ADR 0147) resolves as its `Dictionary`.
            type_of_parsed(type_map, &statement.expression)
                .and_then(InferredType::instance_class)
                .map(|(class_name, _)| class_name.to_string())
        })
        .collect()
}
#[cfg(test)]
mod tests {
    //! Unit tests for code completion functionality.
    //!
    //! Tests verify that completions:
    //! - Include language keywords (self, super, true, false, nil)
    //! - Include identifiers from the current scope
    //! - Include common message selectors (at:, do:, size)
    //! - Deduplicate repeated identifiers
    //! - Handle edge cases (invalid positions, empty source, block parameters)
    //! - Provide appropriate documentation and completion kinds
    use super::*;
    use beamtalk_core::source_analysis::{lex_with_eof, parse};
    /// Parse source and compute completions with a fresh hierarchy.
    fn completions_at(source: &str, position: Position) -> Vec<Completion> {
        completions_at_with_package(source, position, None)
    }
    #[test]
    fn resolve_statement_types_types_each_statement_in_context() {
        // BT-5834: each statement is typed after the ones before it, and the
        // last entry is what `resolve_expression_type` answers.
        let hierarchy = ClassHierarchy::with_builtins();
        let source = "c := $A. c. c := 1. c. \"x\"";
        let types = resolve_statement_types(source, &hierarchy, None);
        assert_eq!(
            types.iter().map(Option::as_deref).collect::<Vec<_>>(),
            vec![
                Some("Character"),
                Some("Character"),
                Some("Integer"),
                Some("Integer"),
                Some("String"),
            ]
        );
        assert_eq!(
            resolve_expression_type(source, &hierarchy, None).as_deref(),
            Some("String")
        );
    }
    #[test]
    fn resolve_expression_type_answers_dictionary_for_a_map_literal() {
        // BT-4731: a symbol-keyed literal infers a shape; the REPL/MCP
        // completion port still gets its `Dictionary` class.
        let hierarchy = ClassHierarchy::with_builtins();
        assert_eq!(
            resolve_expression_type("#{#a => 1}", &hierarchy, None).as_deref(),
            Some("Dictionary")
        );
    }

    /// Parse source and compute completions with a specific package context.
    fn completions_at_with_package(
        source: &str,
        position: Position,
        current_package: Option<&str>,
    ) -> Vec<Completion> {
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        compute_completions(&module, source, position, &hierarchy, current_package, None)
    }
    #[test]
    fn compute_completions_includes_keywords() {
        let completions = completions_at("x := 42", Position::new(0, 0));
        assert!(completions.iter().any(|c| c.label == "self"));
        assert!(completions.iter().any(|c| c.label == "true"));
        assert!(completions.iter().any(|c| c.label == "false"));
    }
    #[test]
    fn compute_completions_includes_identifiers() {
        let completions = completions_at("x := 42.\ny := x", Position::new(1, 0));
        assert!(completions.iter().any(|c| c.label == "x"));
        assert!(completions.iter().any(|c| c.label == "y"));
    }
    #[test]
    fn compute_completions_includes_messages() {
        let completions = completions_at("", Position::new(0, 0));
        // Should include Object/ProtoObject methods
        assert!(completions.iter().any(|c| c.label == "isNil"));
        assert!(completions.iter().any(|c| c.label == "class"));
        assert!(completions.iter().any(|c| c.label == "respondsTo:"));
    }
    #[test]
    fn compute_completions_no_duplicates() {
        let completions = completions_at("x := 1.\nx := 2", Position::new(0, 0));
        let x_count = completions.iter().filter(|c| c.label == "x").count();
        assert_eq!(x_count, 1);
    }
    #[test]
    fn compute_completions_with_invalid_position() {
        // Position beyond end of file
        let completions = completions_at("x := 42", Position::new(100, 100));
        // Should return empty vec for out-of-bounds position
        assert!(completions.is_empty());
    }
    #[test]
    fn compute_completions_with_block_expressions() {
        let completions = completions_at("block := [:x | x + 1]", Position::new(0, 0));
        // Should include both the block variable and parameter
        assert!(completions.iter().any(|c| c.label == "block"));
        assert!(completions.iter().any(|c| c.label == "x"));
    }
    #[test]
    fn compute_completions_with_message_sends() {
        let completions = completions_at("obj doSomething", Position::new(0, 0));
        // Should include the identifier
        assert!(completions.iter().any(|c| c.label == "obj"));
    }
    #[test]
    fn compute_completions_empty_source() {
        let completions = completions_at("", Position::new(0, 0));
        // Should still return keywords and common messages
        assert!(!completions.is_empty());
        assert!(completions.iter().any(|c| c.label == "self"));
    }
    #[test]
    fn keyword_completions_have_documentation() {
        // Use completions_at to get keyword completions via the full pipeline
        let completions = completions_at("x := 42", Position::new(0, 0));
        // All keywords should have documentation
        let keyword_completions: Vec<_> = completions
            .iter()
            .filter(|c| matches!(c.kind, CompletionKind::Keyword))
            .collect();
        assert!(!keyword_completions.is_empty());
        for completion in keyword_completions {
            assert!(
                completion.documentation.is_some(),
                "Keyword '{}' should have documentation",
                completion.label
            );
        }
    }
    /// Conformance: every keyword in the shared corpus must be
    /// offered here and by the Erlang REPL/MCP engine's `builtin_keywords/0`.
    /// The corpus is the single source of truth both implementations are
    /// pinned to; the Erlang side asserts the identical cases in
    /// `beamtalk_repl_ops_dev_tests:builtin_keywords_covers_shared_vocabulary_corpus_test/0`.
    #[test]
    fn keyword_completions_cover_shared_vocabulary_corpus() {
        let path = beamtalk_workspace::cargo_workspace_root!().join(
            "runtime/apps/beamtalk_workspace/test/fixtures/completion_keyword_vocabulary_corpus.json",
        );
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let corpus: Vec<String> = serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!corpus.is_empty(), "corpus must have cases");
        let completions = completions_at("x := 42", Position::new(0, 0));
        let labels: std::collections::HashSet<&str> =
            completions.iter().map(|c| c.label.as_str()).collect();
        for keyword in &corpus {
            assert!(
                labels.contains(keyword.as_str()),
                "corpus keyword {keyword:?} missing from add_keyword_completions"
            );
        }
    }
    #[test]
    fn hierarchy_completions_include_object_methods() {
        let completions = completions_at("", Position::new(0, 0));
        // Should include Object methods like isNil, class, respondsTo:
        assert!(completions.iter().any(|c| c.label == "isNil"));
        assert!(completions.iter().any(|c| c.label == "class"));
        assert!(completions.iter().any(|c| c.label == "respondsTo:"));
        // All method completions should have Function kind
        let method_completions: Vec<_> = completions
            .iter()
            .filter(|c| matches!(c.kind, CompletionKind::Function))
            .collect();
        assert!(!method_completions.is_empty());
        for completion in method_completions {
            assert!(completion.documentation.is_some());
        }
    }
    #[test]
    fn completions_include_inherited_methods_for_class_module() {
        // Parse a module with an Actor subclass
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let completions =
            compute_completions(&module, source, Position::new(0, 0), &hierarchy, None, None);
        // Should include inherited Actor methods (spawn)
        assert!(
            completions.iter().any(|c| c.label == "spawn"),
            "Should include inherited 'spawn' from Actor"
        );
        // Should include inherited Object methods (isNil)
        assert!(
            completions.iter().any(|c| c.label == "isNil"),
            "Should include inherited 'isNil' from Object"
        );
        // Should include inherited ProtoObject methods (class)
        assert!(
            completions.iter().any(|c| c.label == "class"),
            "Should include inherited 'class' from ProtoObject"
        );
    }
    #[test]
    fn completions_in_instance_method_include_instance_methods() {
        // Position inside the `increment` method body
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        // Position at the method body (after "=> ")
        let completions = compute_completions(
            &module,
            source,
            Position::new(3, 17),
            &hierarchy,
            None,
            None,
        );
        // Should include the class's own method
        assert!(
            completions.iter().any(|c| c.label == "increment"),
            "Should include own method 'increment'"
        );
        // Should include inherited methods
        assert!(
            completions.iter().any(|c| c.label == "isNil"),
            "Should include inherited 'isNil' from Object"
        );
    }
    #[test]
    fn completions_in_standalone_methods_use_the_extended_class() {
        // BT-4682: a standalone method (`Counter >> m`) completes against the
        // class it extends, like a method declared inside the class body.
        let source = "Actor subclass: Counter\n  state: count = 0\n  increment => 1\n\nActor subclass: Other\n  otherOnly => 1\n\nCounter >> twice => 2\nCounter class >> make => 3";
        let (module, _) = parse(lex_with_eof(source));
        let hierarchy = ClassHierarchy::build(&module).0;
        let labels_at = |marker: &str| -> Vec<String> {
            let offset = u32::try_from(source.find(marker).unwrap()).unwrap() + 3;
            let position =
                Position::from_byte_offset(source, crate::ByteOffset::new(offset)).unwrap();
            compute_completions(&module, source, position, &hierarchy, None, None)
                .into_iter()
                .map(|c| c.label.to_string())
                .collect()
        };
        let instance = labels_at("=> 2");
        assert!(instance.iter().any(|l| l == "increment"));
        assert!(!instance.iter().any(|l| l == "otherOnly"), "{instance:?}");
        let class_side = labels_at("=> 3");
        assert!(class_side.iter().any(|l| l == "spawn"));
        assert!(
            !class_side.iter().any(|l| l == "otherOnly"),
            "{class_side:?}"
        );
    }
    #[test]
    fn completions_after_self_dot_include_state_fields() {
        // Cursor right after `self.` — state fields should appear.
        // Trailing `c` simulates the user starting to type a field name.
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.c";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let completions = compute_completions(
            &module,
            source,
            Position::new(3, 20),
            &hierarchy,
            None,
            None,
        );
        // Should include state variable as field completion
        assert!(
            completions
                .iter()
                .any(|c| c.label == "count" && c.kind == CompletionKind::Field),
            "Should include state variable 'count' as Field after self., got: {:?}",
            completions
                .iter()
                .map(|c| (&c.label, &c.kind))
                .collect::<Vec<_>>()
        );
    }
    #[test]
    fn completions_without_self_dot_exclude_state_fields() {
        // Cursor inside method body but NOT after `self.` — state fields should NOT appear
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        // Position at col 17 — after `self.count := s` (not after self.)
        let completions = compute_completions(
            &module,
            source,
            Position::new(3, 17),
            &hierarchy,
            None,
            None,
        );
        // Should NOT include bare state variable
        assert!(
            !completions
                .iter()
                .any(|c| c.label == "count" && c.kind == CompletionKind::Field),
            "Should NOT include state 'count' as bare Field (only after self.)"
        );
    }
    #[test]
    fn completions_in_method_include_local_variables() {
        let source = "Object subclass: Foo\n  test =>\n    first := \"foo\"\n    first ++ \"bar\"\n    b := fi";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        // Position at end of last line (after "fi")
        let completions = compute_completions(
            &module,
            source,
            Position::new(4, 10),
            &hierarchy,
            None,
            None,
        );
        // Should include 'first' as a variable from the method body
        assert!(
            completions
                .iter()
                .any(|c| c.label == "first" && c.kind == CompletionKind::Variable),
            "Should include local variable 'first' from method body, got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn completions_in_method_include_parameters() {
        let source =
            "Object subclass: Foo\n  greet: name =>\n    msg := \"Hello \" ++ name\n    ms";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        // Position at end of last line (after "ms")
        let completions =
            compute_completions(&module, source, Position::new(3, 6), &hierarchy, None, None);
        // Should include 'name' parameter
        assert!(
            completions
                .iter()
                .any(|c| c.label == "name" && c.kind == CompletionKind::Variable),
            "Should include method parameter 'name', got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        // Should include 'msg' local variable
        assert!(
            completions
                .iter()
                .any(|c| c.label == "msg" && c.kind == CompletionKind::Variable),
            "Should include local variable 'msg', got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn completions_include_class_names() {
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let completions =
            compute_completions(&module, source, Position::new(0, 0), &hierarchy, None, None);
        // Should include user-defined class
        assert!(
            completions
                .iter()
                .any(|c| c.label == "Counter" && c.kind == CompletionKind::Class),
            "Should include class name 'Counter'"
        );
        // Should include builtin classes
        assert!(
            completions
                .iter()
                .any(|c| c.label == "Integer" && c.kind == CompletionKind::Class),
            "Should include builtin class 'Integer'"
        );
    }
    #[test]
    fn completions_in_class_method_include_class_methods() {
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  class withInitial: n => self new: #{count => n}\n\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        // Position inside the class method body (line 3, after "=> ")
        let completions = compute_completions(
            &module,
            source,
            Position::new(3, 22),
            &hierarchy,
            None,
            None,
        );
        // Should include the class method itself
        assert!(
            completions.iter().any(|c| c.label == "withInitial:"),
            "Should include class method 'withInitial:'"
        );
    }
    #[test]
    fn top_level_completions_include_class_side_methods() {
        // When a class has class-side methods, top-level completions should include them
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  class withInitial: n => self new: #{count => n}\n\n  increment => self.count := self.count + 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        // Position at top level (line 0 is part of class definition,
        // but completions at any position include all module methods)
        // Use Position(0, 0) which is before class keyword
        let completions =
            compute_completions(&module, source, Position::new(0, 0), &hierarchy, None, None);
        // Should include class-side methods from module classes
        assert!(
            completions.iter().any(|c| c.label == "withInitial:"),
            "Should include class-side method 'withInitial:'"
        );
        // Should also include instance methods
        assert!(
            completions.iter().any(|c| c.label == "increment"),
            "Should include instance method 'increment'"
        );
    }
    #[test]
    fn completions_filtered_by_receiver_type() {
        // When cursor is after a known-typed expression, completions should be filtered
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\n  value => self.count\n\nc := Counter spawn\nc ";
        let completions = completions_at(source, Position::new(8, 2));
        // Should include Counter's methods
        let has_increment = completions.iter().any(|c| c.label == "increment");
        let has_value = completions.iter().any(|c| c.label == "value");
        // If type-filtering works, increment and value should appear
        // (they're Counter instance methods)
        assert!(
            has_increment || has_value,
            "Should include Counter instance methods when receiver type is known. Got labels: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    /// BT-6255: a user-source method's doc carries a `btskip` marker; the
    /// completion documentation must not show it (shared `strip_skip_markers`).
    #[test]
    fn method_completion_documentation_strips_skip_markers() {
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  /// Bumps the count.\n  /// <!-- btskip: needs a running actor -->\n  increment => self.count := self.count + 1\n\nc := Counter spawn\nc ";
        let completions = completions_at(source, Position::new(8, 2));
        let doc = completions
            .iter()
            .find(|c| c.label == "increment")
            .and_then(|c| c.documentation.as_deref())
            .expect("increment completion should carry documentation");
        assert!(doc.contains("Bumps the count."), "{doc}");
        assert!(!doc.contains("btskip"), "{doc}");
    }

    /// BT-6256: a doc made only of `btskip` marker lines has nothing to show, so
    /// the completion carries no documentation at all (not an empty string).
    #[test]
    fn method_completion_documentation_is_none_when_only_skip_markers() {
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  /// <!-- btskip: needs a running actor -->\n  increment => self.count := self.count + 1\n\nc := Counter spawn\nc ";
        let completions = completions_at(source, Position::new(7, 2));
        let completion = completions
            .iter()
            .find(|c| c.label == "increment")
            .expect("increment completion should be offered");
        assert_eq!(completion.documentation, None);
    }

    #[test]
    fn completions_receiver_found_one_space_past_the_token() {
        // Completion uses the `Trailing` rule: with the cursor one space past the
        // end of `c` (`c |`), `find_receiver_in_expr` still resolves `c`'s type.
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\nc := Counter spawn\nc ";
        let completions = completions_at(source, Position::new(6, 2));
        assert!(
            completions.iter().any(|c| c.label == "increment"),
            "cursor one past the token should resolve `c` to Counter"
        );
    }

    #[test]
    fn completions_receiver_found_inside_a_tuple_literal() {
        // Containers are descended into too, and the later element wins when the
        // earlier one's trailing slack reaches it.
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\nc := Counter spawn\nt := {1, c }";
        let completions = completions_at(source, Position::new(6, 11));
        assert!(
            completions.iter().any(|c| c.label == "increment"),
            "cursor after `c` in a tuple should resolve to Counter"
        );
    }

    #[test]
    fn completions_dynamic_type_shows_all_methods() {
        // For untyped variables, should fall back to showing all methods
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\nx := foo\nx ";
        let completions = completions_at(source, Position::new(5, 2));
        // Should include methods from all classes (fall back behavior)
        let has_is_nil = completions.iter().any(|c| c.label == "isNil");
        assert!(
            has_is_nil,
            "Dynamic type should include Object methods (fallback). Got labels: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    // --- field:/state: class-kind-aware completion tests ---
    #[test]
    fn value_class_body_offers_field_not_state() {
        // Cursor inside a Value subclass body, on the blank line between
        // the class header and the method definition.
        let source = "Value subclass: Point\n  field: x = 0\n\n  getX => self.x";
        let completions = completions_at(source, Position::new(2, 0));
        assert!(
            completions.iter().any(|c| c.label == "field:"),
            "Value class body should offer 'field:' completion. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            !completions.iter().any(|c| c.label == "state:"),
            "Value class body should NOT offer 'state:' completion"
        );
    }
    #[test]
    fn actor_class_body_offers_state_not_field() {
        // Cursor inside an Actor subclass body, on the blank line.
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1";
        let completions = completions_at(source, Position::new(2, 0));
        assert!(
            completions.iter().any(|c| c.label == "state:"),
            "Actor class body should offer 'state:' completion. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            !completions.iter().any(|c| c.label == "field:"),
            "Actor class body should NOT offer 'field:' completion"
        );
    }
    #[test]
    fn object_class_body_offers_neither_field_nor_state() {
        // Cursor inside an Object subclass body.
        let source = "Object subclass: Helper\n\n  class doStuff => 42";
        let completions = completions_at(source, Position::new(1, 0));
        assert!(
            !completions.iter().any(|c| c.label == "field:"),
            "Object class body should NOT offer 'field:' completion"
        );
        assert!(
            !completions.iter().any(|c| c.label == "state:"),
            "Object class body should NOT offer 'state:' completion"
        );
    }
    #[test]
    fn top_level_offers_neither_field_nor_state() {
        // Cursor at top level, not inside any class.
        let source = "x := 42";
        let completions = completions_at(source, Position::new(0, 0));
        assert!(
            !completions.iter().any(|c| c.label == "field:"),
            "Top level should NOT offer 'field:' completion"
        );
        assert!(
            !completions.iter().any(|c| c.label == "state:"),
            "Top level should NOT offer 'state:' completion"
        );
    }
    #[test]
    fn field_completion_has_correct_kind_and_docs() {
        let source = "Value subclass: Point\n  field: x = 0\n\n  getX => self.x";
        let completions = completions_at(source, Position::new(2, 0));
        let field_completion = completions
            .iter()
            .find(|c| c.label == "field:")
            .expect("should have field: completion");
        assert_eq!(field_completion.kind, CompletionKind::Keyword);
        assert!(field_completion.documentation.is_some());
        assert!(field_completion.detail.is_some());
    }
    #[test]
    fn state_completion_has_correct_kind_and_docs() {
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1";
        let completions = completions_at(source, Position::new(2, 0));
        let state_completion = completions
            .iter()
            .find(|c| c.label == "state:")
            .expect("should have state: completion");
        assert_eq!(state_completion.kind, CompletionKind::Keyword);
        assert!(state_completion.documentation.is_some());
        assert!(state_completion.detail.is_some());
    }
    #[test]
    fn inherited_value_subclass_offers_field() {
        // A class that indirectly inherits from Value should still get field: completions.
        // "Value subclass: Base" then "Base subclass: Child" — Child resolves to ClassKind::Value.
        let source =
            "Value subclass: Base\n  field: x = 0\n\nBase subclass: Child\n\n  getX => self.x";
        let completions = completions_at(source, Position::new(4, 0));
        assert!(
            completions.iter().any(|c| c.label == "field:"),
            "Inherited Value subclass body should offer 'field:'. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            !completions.iter().any(|c| c.label == "state:"),
            "Inherited Value subclass body should NOT offer 'state:'"
        );
    }
    // --- migrateFromVN: completion tests (ADR 0123 §4, BT-3539) ---
    #[test]
    fn shape_version_bump_offers_migrate_from_previous_version() {
        // shapeVersion: 2 with no migrateFromV1: yet — offer the step down
        // from the implicit default (v1).
        let source = "Actor subclass: Cart\n  shapeVersion: 2\n  state: items = #()\n\n  increment => self.items";
        let completions = completions_at(source, Position::new(3, 0));
        assert!(
            completions.iter().any(|c| c.label == "migrateFromV1:"),
            "shapeVersion: 2 with no migrateFromV1: yet should offer migrateFromV1:. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn migrate_from_completion_is_sourced_from_declared_version_not_static() {
        // A class at v5 must offer migrateFromV4:, never a hardcoded
        // migrateFromV1: — the "not a static string" half of the
        // acceptance criteria.
        let source = "Actor subclass: Cart\n  shapeVersion: 5\n  state: items = #()\n\n  increment => self.items";
        let completions = completions_at(source, Position::new(3, 0));
        assert!(
            completions.iter().any(|c| c.label == "migrateFromV4:"),
            "shapeVersion: 5 should offer migrateFromV4: (N-1). Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            !completions.iter().any(|c| c.label == "migrateFromV1:"),
            "must not offer a hardcoded migrateFromV1: for a class at v5"
        );
    }
    #[test]
    fn migrate_from_completion_suppressed_once_step_already_defined() {
        // migrateFromV1: is already declared, so the class body's normal
        // "existing class methods" completion path already offers it (like
        // any other declared method) — the shapeVersion:-bump heuristic
        // must not offer a *second*, duplicate migrateFromV1: entry.
        let source = "Actor subclass: Cart\n  shapeVersion: 2\n  state: items = #()\n\n  class migrateFromV1: old -> Dictionary =>\n    old\n\n  increment => self.items";
        let completions = completions_at(source, Position::new(3, 0));
        let count = completions
            .iter()
            .filter(|c| c.label == "migrateFromV1:")
            .count();
        assert_eq!(
            count, 1,
            "migrateFromV1: should appear exactly once (as the existing method), not duplicated by the completion heuristic. Got {count} entries"
        );
    }
    #[test]
    fn no_shape_version_offers_no_migrate_from_completion() {
        // A class at the implicit v1 default (no shapeVersion: clause) has
        // no "previous version" to migrate from.
        let source = "Actor subclass: Plain\n  state: x = 0\n\n  method => self.x";
        let completions = completions_at(source, Position::new(2, 0));
        assert!(
            !completions
                .iter()
                .any(|c| c.label.starts_with("migrateFromV")),
            "a class at the implicit v1 default should not offer a migrateFromV completion. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn migrate_from_completion_has_correct_kind_and_docs() {
        let source = "Actor subclass: Cart\n  shapeVersion: 2\n  state: items = #()\n\n  increment => self.items";
        let completions = completions_at(source, Position::new(3, 0));
        let completion = completions
            .iter()
            .find(|c| c.label == "migrateFromV1:")
            .expect("should offer migrateFromV1: completion");
        assert_eq!(completion.kind, CompletionKind::Function);
        assert!(completion.documentation.is_some());
        assert!(completion.detail.is_some());
    }
    // --- Erlang module completion tests ---
    #[test]
    fn erlang_class_reference_suggests_module_names() {
        // Cursor right after "Erlang " should suggest module names
        let source = "Erlang ";
        let completions = completions_at(source, Position::new(0, 7));
        assert!(
            completions.iter().any(|c| c.label == "lists"),
            "Should suggest 'lists' module. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            completions.iter().any(|c| c.label == "maps"),
            "Should suggest 'maps' module"
        );
        assert!(
            completions.iter().any(|c| c.label == "erlang"),
            "Should suggest 'erlang' module"
        );
        assert!(
            completions.iter().any(|c| c.label == "string"),
            "Should suggest 'string' module"
        );
        // All should have Module kind
        for c in &completions {
            assert_eq!(
                c.kind,
                CompletionKind::Module,
                "Erlang module completions should have Module kind"
            );
        }
    }
    #[test]
    fn erlang_module_suggests_exports() {
        // Cursor right after "Erlang lists " should suggest list exports
        let source = "Erlang lists ";
        let completions = completions_at(source, Position::new(0, 13));
        assert!(
            completions.iter().any(|c| c.label == "reverse:"),
            "Should suggest 'reverse:' from lists. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            completions.iter().any(|c| c.label == "map:with:"),
            "Should suggest 'map:with:' (map/2) from lists"
        );
        assert!(
            completions.iter().any(|c| c.label == "sort:"),
            "Should suggest 'sort:' (sort/1) from lists"
        );
        assert!(
            completions.iter().any(|c| c.label == "foldl:with:with:"),
            "Should suggest 'foldl:with:with:' (foldl/3) from lists"
        );
        // All should have Function kind
        for c in &completions {
            assert_eq!(
                c.kind,
                CompletionKind::Function,
                "Erlang export completions should have Function kind"
            );
        }
    }
    #[test]
    fn erlang_module_exports_have_detail() {
        let source = "Erlang lists ";
        let completions = completions_at(source, Position::new(0, 13));
        let reverse = completions.iter().find(|c| c.label == "reverse:");
        assert!(reverse.is_some(), "Should have reverse: completion");
        let reverse = reverse.unwrap();
        assert_eq!(
            reverse.detail.as_deref(),
            Some("lists:reverse/1"),
            "Detail should show Erlang function signature"
        );
    }
    #[test]
    fn erlang_unknown_module_returns_no_exports() {
        // Unknown module should not return export completions,
        // falls back to normal completions
        let source = "Erlang nonexistent_module ";
        let completions = completions_at(source, Position::new(0, 25));
        // Should not have any Erlang export completions
        // Instead should have normal completions (keywords, etc.)
        assert!(
            completions.iter().any(|c| c.label == "self"),
            "Should fall back to normal completions for unknown module. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn erlang_maps_module_exports() {
        let source = "Erlang maps ";
        let completions = completions_at(source, Position::new(0, 12));
        assert!(
            completions.iter().any(|c| c.label == "get:with:"),
            "Should suggest 'get:with:' (get/2) from maps. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            completions.iter().any(|c| c.label == "keys:"),
            "Should suggest 'keys:' from maps"
        );
        assert!(
            completions.iter().any(|c| c.label == "new"),
            "Should suggest 'new' (new/0) from maps"
        );
    }
    #[test]
    fn erlang_math_module_exports() {
        let source = "Erlang math ";
        let completions = completions_at(source, Position::new(0, 12));
        assert!(
            completions.iter().any(|c| c.label == "pi"),
            "Should suggest 'pi' (pi/0) from math. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            completions.iter().any(|c| c.label == "pow:with:"),
            "Should suggest 'pow:with:' (pow/2) from math"
        );
        assert!(
            completions.iter().any(|c| c.label == "sqrt:"),
            "Should suggest 'sqrt:' (sqrt/1) from math"
        );
    }
    #[test]
    fn erlang_bif_module_suggests_multi_arity_variants() {
        // BT-4145: multi-arity BIFs must offer every real arity, not just /1.
        let source = "Erlang erlang ";
        let completions = completions_at(source, Position::new(0, 14));
        let labels: Vec<&str> = completions.iter().map(|c| c.label.as_str()).collect();
        for (selector, detail) in [
            ("integer_to_binary:", "erlang:integer_to_binary/1"),
            ("integer_to_binary:with:", "erlang:integer_to_binary/2"),
            ("atom_to_binary:with:", "erlang:atom_to_binary/2"),
            ("binary_to_atom:with:", "erlang:binary_to_atom/2"),
            ("binary_to_list:with:with:", "erlang:binary_to_list/3"),
            ("spawn:with:", "erlang:spawn/2"),
            ("spawn:with:with:with:", "erlang:spawn/4"),
        ] {
            let c = completions.iter().find(|c| c.label == selector);
            assert!(
                c.is_some(),
                "Should suggest '{selector}' from erlang. Got: {labels:?}"
            );
            assert_eq!(c.unwrap().detail.as_deref(), Some(detail));
        }
        // binary_to_list/2 does not exist in OTP (only /1 and /3).
        assert!(
            !labels.contains(&"binary_to_list:with:"),
            "binary_to_list/2 is not a real export"
        );
    }
    #[test]
    fn erlang_completions_deduplicate_overloaded_selectors() {
        // lists has both sort/1 and sort/2 — the selector "sort:" should appear,
        // and "sort:with:" should also appear, but no duplicate "sort:"
        let source = "Erlang lists ";
        let completions = completions_at(source, Position::new(0, 13));
        let sort_count = completions.iter().filter(|c| c.label == "sort:").count();
        assert_eq!(sort_count, 1, "sort: should appear exactly once");
    }
    #[test]
    fn erlang_completions_in_assignment() {
        // Should work in assignment context too
        let source = "result := Erlang lists ";
        let completions = completions_at(source, Position::new(0, 23));
        assert!(
            completions.iter().any(|c| c.label == "reverse:"),
            "Should suggest exports after 'Erlang lists' in assignment. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn erlang_module_completions_have_documentation() {
        let source = "Erlang ";
        let completions = completions_at(source, Position::new(0, 7));
        let lists = completions.iter().find(|c| c.label == "lists");
        assert!(lists.is_some());
        assert!(
            lists.unwrap().documentation.is_some(),
            "Module completions should have documentation"
        );
    }
    #[test]
    fn erlang_completions_show_types_from_native_registry() {
        // ADR 0075: verify typed completions when NativeTypeRegistry is provided
        use beamtalk_core::semantic_analysis::type_checker::native_type_registry::{
            FunctionSignature, NativeTypeRegistry, ParamType,
        };
        use beamtalk_core::semantic_analysis::type_checker::{InferredType, TypeProvenance};
        let source = "Erlang lists ";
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
        #[expect(clippy::cast_possible_truncation, reason = "test source < 4GB")]
        let position = Position::new(0, source.len() as u32);
        let completions = compute_completions(
            &module,
            source,
            position,
            &hierarchy,
            None,
            Some(&std::sync::Arc::new(registry.clone())),
        );
        let reverse = completions.iter().find(|c| c.label == "reverse:");
        assert!(reverse.is_some(), "Should find reverse: completion");
        let detail = reverse.unwrap().detail.as_deref().unwrap_or("");
        assert_eq!(
            detail, "reverse: list :: List -> List",
            "Detail should show typed signature from NativeTypeRegistry"
        );
    }
    #[test]
    fn detect_erlang_module_context_basic() {
        assert_eq!(detect_erlang_module_context("Erlang lists"), Some("lists"));
        assert_eq!(detect_erlang_module_context("Erlang maps"), Some("maps"));
        assert_eq!(
            detect_erlang_module_context("x := Erlang lists"),
            Some("lists")
        );
    }
    #[test]
    fn detect_erlang_module_context_no_match() {
        assert_eq!(detect_erlang_module_context("NotErlang lists"), None);
        assert_eq!(detect_erlang_module_context("Erlang"), None);
        assert_eq!(detect_erlang_module_context("FooErlang lists"), None);
        assert_eq!(detect_erlang_module_context("Foo_Erlang lists"), None);
    }
    // --- Chain resolution tests ---
    //
    // Verify that completions are type-filtered when the receiver is a chained
    // message send whose return type is known (stdlib annotations,
    // user-defined method annotations, or inferred types).
    #[test]
    fn chain_resolution_stdlib_single_send_offers_typed_completions() {
        // `"hello" size ` → cursor after Integer result → should offer Integer methods
        // "hello" is 7 chars, space, size is 4 chars = 12 chars total. Cursor at 13.
        let source = r#""hello" size "#;
        let completions = completions_at(source, Position::new(0, 13));
        assert!(
            completions.iter().any(|c| c.label == "abs"),
            "Should offer Integer#abs after String#size chain. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            completions.iter().any(|c| c.label == "negated"),
            "Should offer Integer#negated after String#size chain. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    // --- Pipeline `|>` completion (ADR 0145, BT-4518) ---
    //
    // Completion right after `|>`, or after a partial selector in a stage,
    // offers the selectors of the value piped into the stage. `Integer#abs`
    // marks Integer completions; `String#trimLeft` marks String ones.

    /// Completion labels at the end of `source`.
    fn labels_at_end(source: &str) -> Vec<String> {
        let line = source.matches('\n').count();
        let last = source.rsplit('\n').next().unwrap_or(source);
        let col = last.chars().count();
        completions_at(
            source,
            Position::new(u32::try_from(line).unwrap(), u32::try_from(col).unwrap()),
        )
        .into_iter()
        .map(|c| c.label.to_string())
        .collect()
    }

    fn assert_offers_integer_not_string(source: &str) {
        let labels = labels_at_end(source);
        assert!(
            labels.iter().any(|l| l == "abs"),
            "{source:?}: should offer Integer#abs. Got: {labels:?}"
        );
        assert!(
            !labels.iter().any(|l| l == "trimLeft"),
            "{source:?}: should be filtered to Integer. Got: {labels:?}"
        );
    }

    fn assert_offers_string_not_integer(source: &str) {
        let labels = labels_at_end(source);
        assert!(
            labels.iter().any(|l| l == "trimLeft"),
            "{source:?}: should offer String#trimLeft. Got: {labels:?}"
        );
        assert!(
            !labels.iter().any(|l| l == "abs"),
            "{source:?}: should be filtered to String. Got: {labels:?}"
        );
    }

    /// Conformance: completing a pipeline stage, the LSP and the live
    /// `complete` op (`parse_receiver_and_prefix/1` in
    /// `beamtalk_repl_ops_dev.erl`, shared by the REPL, MCP and LiveView)
    /// agree on the stage's receiver — the value before the last `|>`. Both
    /// assert the cases in the shared corpus; the Erlang side in
    /// `pipeline_receiver_matches_shared_corpus_test`.
    #[test]
    fn pipeline_receiver_matches_shared_corpus() {
        let path = beamtalk_workspace::cargo_workspace_root!().join(
            "runtime/apps/beamtalk_workspace/test/fixtures/completion_pipeline_receiver_corpus.json",
        );
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        for case in &cases {
            let field = |key: &str| case[key].as_str().expect("string field");
            let (line, receiver, prefix) = (field("line"), field("receiver"), field("prefix"));
            let offset = u32::try_from(line.len()).unwrap();
            let end = pipeline_receiver_end(line, offset)
                .unwrap_or_else(|| panic!("{line:?}: not seen as a pipeline stage"));
            assert_eq!(
                line[..end as usize].trim_start(),
                receiver,
                "{line:?}: receiver"
            );
            assert!(line.ends_with(prefix), "{line:?}: prefix {prefix:?}");
        }
    }

    #[test]
    fn pipeline_receiver_end_ignores_lines_without_a_trailing_pipe() {
        for line in [
            r#""hello" size "#,
            r#""hello" size ab"#,
            r#""hello" |> size "#,
        ] {
            let offset = u32::try_from(line.len()).unwrap();
            assert_eq!(pipeline_receiver_end(line, offset), None, "{line:?}");
        }
    }

    #[test]
    fn pipeline_completion_right_after_pipe() {
        assert_offers_integer_not_string(r#""hello" size |> "#);
        assert_offers_integer_not_string(r#""hello" size |>"#);
        assert_offers_string_not_integer(r#""hello" |> "#);
    }

    #[test]
    fn pipeline_completion_after_partial_selector_in_stage() {
        assert_offers_integer_not_string(r#""hello" size |> ab"#);
        assert_offers_string_not_integer(r#""hello" |> tri"#);
    }

    #[test]
    fn pipeline_completion_after_multi_stage_pipeline() {
        assert_offers_integer_not_string(r#""hello" size |> abs |> "#);
        assert_offers_integer_not_string(r#""hello" reverse |> size |> neg"#);
        // A multi-message stage: the stage's value is `("hello" size) abs`.
        assert_offers_integer_not_string(r#""hello" |> size abs |> "#);
    }

    #[test]
    fn pipeline_completion_uses_whole_keyword_stage_not_its_last_argument() {
        // `|>` binds looser than a keyword message, so the stage receives
        // `"hello" take: 2` (a String), not `2`.
        assert_offers_string_not_integer(r#""hello" take: 2 |> "#);
        assert_offers_string_not_integer(r#"s := "hello" take: 2 |> tri"#);
    }

    #[test]
    fn pipeline_completion_on_a_continuation_line() {
        assert_offers_integer_not_string("x := \"hello\" size\n  |> ");
        assert_offers_integer_not_string("x := \"hello\" size |>\n  ab");
    }

    #[test]
    fn pipeline_completion_inside_method_body() {
        assert_offers_integer_not_string("Object subclass: Box\n  run => \"hello\" size |> ab");
    }

    #[test]
    fn pipeline_completion_inside_block() {
        assert_offers_integer_not_string("b := [:s :: String | s size |> ");
    }

    #[test]
    fn pipeline_completion_class_reference_offers_class_side() {
        let labels = labels_at_end("Integer |> ");
        assert!(
            !labels.iter().any(|l| l == "abs"),
            "a class reference before `|>` completes class-side. Got: {labels:?}"
        );
    }

    #[test]
    fn chain_resolution_stdlib_two_hop_chain_offers_typed_completions() {
        // `"hello" size abs ` → Integer#abs -> Integer → should offer Integer methods again
        // "hello" size abs = 16 chars, space at 16, cursor at 17
        let source = r#""hello" size abs "#;
        let completions = completions_at(source, Position::new(0, 17));
        assert!(
            completions.iter().any(|c| c.label == "negated"),
            "Should offer Integer methods after two-hop chain. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            completions.iter().any(|c| c.label == "isEven"),
            "Should offer Integer#isEven after two-hop chain. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn chain_resolution_user_defined_annotated_method() {
        // A user-defined method with an explicit return type annotation:
        // `Object subclass: Box\n  value -> Integer => 42`
        // When completing after `(Box new) value `, completions should include Integer methods
        let source = "Object subclass: Box\n  value -> Integer => 42\n\nb := Box new\nb value ";
        // Line 4, col 8 is after "b value "
        let completions = completions_at(source, Position::new(4, 8));
        assert!(
            completions.iter().any(|c| c.label == "abs"),
            "Should offer Integer#abs for annotated method. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn chain_resolution_user_defined_inferred_method() {
        // A user-defined method whose return type is inferrable from its body:
        // `Object subclass: Box\n  value => 42`  ← body is Integer literal → inferred Integer
        // Completions after `b value ` should include Integer methods
        let source = "Object subclass: Box\n  value => 42\n\nb := Box new\nb value ";
        let completions = completions_at(source, Position::new(4, 8));
        assert!(
            completions.iter().any(|c| c.label == "abs"),
            "Should offer Integer#abs for inferred-return-type method. Got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    #[test]
    fn chain_resolution_detail_shows_receiver_class() {
        // Completions after `"hello" size ` should have detail showing "on Integer"
        let source = r#""hello" size "#;
        let completions = completions_at(source, Position::new(0, 13));
        let abs = completions.iter().find(|c| c.label == "abs");
        assert!(abs.is_some(), "Should include abs completion");
        let abs = abs.unwrap();
        assert!(
            abs.detail.as_deref().is_some_and(|d| d.contains("Integer")),
            "Detail should show receiver class Integer. Got: {:?}",
            abs.detail
        );
    }
    // --- Actor class vs instance method set tests ---
    #[test]
    fn actor_instance_completions_exclude_spawn_methods() {
        // `c <TAB>` where c is an actor instance should NOT offer spawn/spawnWith: (class-side only)
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\nc := Counter spawn\nc ";
        let completions = completions_at(source, Position::new(6, 2));
        let labels: Vec<&str> = completions.iter().map(|c| c.label.as_str()).collect();
        assert!(
            !labels.contains(&"spawn"),
            "Actor instance should NOT offer 'spawn'. Got: {labels:?}"
        );
        assert!(
            !labels.contains(&"spawnWith:"),
            "Actor instance should NOT offer 'spawnWith:'. Got: {labels:?}"
        );
        // Should still offer instance methods
        assert!(
            labels.contains(&"increment"),
            "Actor instance should offer 'increment'. Got: {labels:?}"
        );
    }
    #[test]
    fn counter_class_reference_completions_include_spawn() {
        // `Counter <TAB>` (ClassReference) should offer spawn/spawnWith:
        // new/new: overrides removed from Actor — no longer offered as class methods
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\nCounter ";
        let completions = completions_at(source, Position::new(5, 8));
        let labels: Vec<&str> = completions.iter().map(|c| c.label.as_str()).collect();
        assert!(
            labels.contains(&"spawn"),
            "Counter class-side should offer 'spawn'. Got: {labels:?}"
        );
        assert!(
            labels.contains(&"spawnWith:"),
            "Counter class-side should offer 'spawnWith:'. Got: {labels:?}"
        );
    }
    #[test]
    fn counter_class_message_completions_include_spawn() {
        // `Counter class <TAB>` should offer the same class-side methods as `Counter <TAB>`
        // new/new: overrides removed from Actor — no longer offered as class methods
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\nCounter class ";
        let completions = completions_at(source, Position::new(5, 14));
        let labels: Vec<&str> = completions.iter().map(|c| c.label.as_str()).collect();
        assert!(
            labels.contains(&"spawn"),
            "Counter class <TAB> should offer 'spawn'. Got: {labels:?}"
        );
        assert!(
            labels.contains(&"spawnWith:"),
            "Counter class <TAB> should offer 'spawnWith:'. Got: {labels:?}"
        );
        // Should NOT offer instance methods via `class` keyword
        assert!(
            !labels.contains(&"increment"),
            "Counter class <TAB> should NOT offer instance method 'increment'. Got: {labels:?}"
        );
    }
    #[test]
    fn actor_instance_completions_include_instance_methods() {
        // `c <TAB>` should offer stop/kill/isAlive (Actor instance methods)
        let source = "Actor subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\nc := Counter spawn\nc ";
        let completions = completions_at(source, Position::new(6, 2));
        let labels: Vec<&str> = completions.iter().map(|c| c.label.as_str()).collect();
        assert!(
            labels.contains(&"stop"),
            "Actor instance should offer 'stop'. Got: {labels:?}"
        );
        assert!(
            labels.contains(&"isAlive"),
            "Actor instance should offer 'isAlive'. Got: {labels:?}"
        );
    }
    // --- resolve_expression_type tests ---
    #[test]
    fn resolve_expression_type_string_literal() {
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("\"hello\"", &hierarchy, None);
        assert_eq!(result.as_deref(), Some("String"));
    }
    #[test]
    fn resolve_expression_type_integer_literal() {
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("42", &hierarchy, None);
        assert_eq!(result.as_deref(), Some("Integer"));
    }
    #[test]
    fn resolve_expression_type_parenthesized() {
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("(\"hello\")", &hierarchy, None);
        assert_eq!(result.as_deref(), Some("String"));
    }
    #[test]
    fn resolve_expression_type_binary_send() {
        // "foo" ++ "bar" should resolve to String (String#++: returns String)
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("\"foo\" ++ \"bar\"", &hierarchy, None);
        assert_eq!(result.as_deref(), Some("String"));
    }
    #[test]
    fn resolve_expression_type_parenthesized_binary_send() {
        // ("foo" ++ "bar") should resolve to String
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("(\"foo\" ++ \"bar\")", &hierarchy, None);
        assert_eq!(result.as_deref(), Some("String"));
    }
    #[test]
    fn resolve_expression_type_chained_sends() {
        // "hello" size — String#size returns Integer
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("\"hello\" size", &hierarchy, None);
        assert_eq!(result.as_deref(), Some("Integer"));
    }
    #[test]
    fn resolve_expression_type_empty_source() {
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("", &hierarchy, None);
        assert_eq!(result, None);
    }
    #[test]
    fn resolve_expression_type_unknown_variable() {
        // Bare variable with no bindings — type is Dynamic
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("x", &hierarchy, None);
        assert_eq!(result, None);
    }
    // --- Parenthesised subexpression as receiver ---
    #[test]
    fn resolve_expression_type_parenthesized_unary_send() {
        // ("hello" size) — the result of String#size (Integer) wrapped in parens
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("(\"hello\" size)", &hierarchy, None);
        assert_eq!(result.as_deref(), Some("Integer"));
    }
    #[test]
    fn resolve_expression_type_parenthesized_unknown_variable() {
        // (myList size) — myList is untyped, graceful fallback
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("(myList size)", &hierarchy, None);
        assert_eq!(result, None);
    }
    // --- Keyword sends mid-chain ---
    #[test]
    fn resolve_expression_type_keyword_send_collect_returns_array() {
        // #[1, 2, 3] collect: [:x | x * 2] — Array(E)#collect: returns Array(R)
        // Generic return types extract base class for completion.
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("#[1, 2, 3] collect: [:x | x * 2]", &hierarchy, None);
        assert_eq!(result.as_deref(), Some("Array"));
    }
    #[test]
    fn resolve_expression_type_keyword_send_inject_returns_type_param() {
        // #[1, 2, 3] inject: 0 into: [...] — inject:into: returns type param A
        // A is resolved from the initial value argument (0 :: Integer)
        // via plain param type inference, so the return type is Integer.
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type(
            "#[1, 2, 3] inject: 0 into: [:acc :x | acc + x]",
            &hierarchy,
            None,
        );
        assert_eq!(result.as_deref(), Some("Integer"));
    }
    #[test]
    fn resolve_expression_type_keyword_send_untyped_receiver_returns_none() {
        // myList collect: [...] — myList is untyped (Dynamic), graceful fallback
        let hierarchy = ClassHierarchy::with_builtins();
        let result = resolve_expression_type("myList collect: [:x | x]", &hierarchy, None);
        assert_eq!(result, None);
    }
    #[test]
    fn resolve_expression_type_with_native_registry_resolves_ffi_call() {
        // With a NativeTypeRegistry, an FFI call's typed return
        // resolves instead of staying Dynamic.
        use beamtalk_core::semantic_analysis::type_checker::TypeProvenance;
        use beamtalk_core::semantic_analysis::type_checker::native_type_registry::{
            FunctionSignature, NativeTypeRegistry, ParamType,
        };

        let hierarchy = ClassHierarchy::with_builtins();
        let mut registry = NativeTypeRegistry::new();
        registry.register_module(
            "lists",
            vec![FunctionSignature {
                name: "reverse".to_string(),
                arity: 1,
                params: vec![ParamType {
                    keyword: Some(EcoString::from("list")),
                    type_: InferredType::known("List"),
                }],
                return_type: InferredType::known("List"),
                provenance: TypeProvenance::Extracted,
                line: None,
                declared: None,
            }],
        );

        let result = resolve_expression_type(
            "Erlang lists reverse: #(1, 2, 3)",
            &hierarchy,
            Some(&registry),
        );
        assert_eq!(result.as_deref(), Some("List"));

        // Registry-blind default (None) preserves the previous behaviour.
        let result_none =
            resolve_expression_type("Erlang lists reverse: #(1, 2, 3)", &hierarchy, None);
        assert_eq!(result_none, None);
    }
    // ── delegate completion filtering ─────────────────────────────
    #[test]
    fn delegate_excluded_from_completions_in_non_native_actor() {
        // Inside an instance method of a non-native Actor subclass,
        // `delegate` should not appear in completions.
        // Define Actor with delegate method, then a non-native subclass.
        let source = "Object subclass: Actor\n  delegate => 1\nActor subclass: Counter\n  increment => self ";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let completions = compute_completions(
            &module,
            source,
            Position::new(3, 19),
            &hierarchy,
            None,
            None,
        );
        assert!(
            !completions.iter().any(|c| c.label == "delegate"),
            "delegate should be excluded for non-native actors"
        );
    }
    #[test]
    fn delegate_included_in_completions_for_native_actor() {
        // Inside an instance method of a native Actor subclass,
        // `delegate` SHOULD appear in completions.
        let source = "Object subclass: Actor\n  delegate => 1\nActor subclass: Proc native: beamtalk_proc\n  run => self del";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        // Position inside the method body (on "del" partial text)
        let completions = compute_completions(
            &module,
            source,
            Position::new(3, 13),
            &hierarchy,
            None,
            None,
        );
        assert!(
            completions.iter().any(|c| c.label == "delegate"),
            "delegate should be included for native actors"
        );
    }
    // --- ADR 0071: Cross-package visibility filtering ---
    #[test]
    fn internal_class_excluded_from_cross_package_completions() {
        let source = "x := 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        // Inject an internal class from package "other_pkg"
        hierarchy.add_from_beam_meta(vec![
            beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo {
                is_internal: true,
                package: Some(EcoString::from("other_pkg")),
                ..ClassInfo::test("SecretHelper", Some("Object"))
            },
        ]);
        // From a different package: internal class should be filtered out
        let completions = compute_completions(
            &module,
            source,
            Position::new(0, 0),
            &hierarchy,
            Some("my_pkg"),
            None,
        );
        assert!(
            !completions.iter().any(|c| c.label == "SecretHelper"),
            "Internal class from other package should be excluded"
        );
    }
    #[test]
    fn internal_class_visible_in_same_package_completions() {
        let source = "x := 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        hierarchy.add_from_beam_meta(vec![
            beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo {
                is_internal: true,
                package: Some(EcoString::from("my_pkg")),
                ..ClassInfo::test("InternalHelper", Some("Object"))
            },
        ]);
        // From the same package: internal class should be visible
        let completions = compute_completions(
            &module,
            source,
            Position::new(0, 0),
            &hierarchy,
            Some("my_pkg"),
            None,
        );
        assert!(
            completions.iter().any(|c| c.label == "InternalHelper"),
            "Internal class from same package should be included"
        );
    }
    #[test]
    fn internal_class_visible_when_no_package_context() {
        let source = "x := 1";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        hierarchy.add_from_beam_meta(vec![
            beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo {
                is_internal: true,
                package: Some(EcoString::from("some_pkg")),
                ..ClassInfo::test("InternalHelper", Some("Object"))
            },
        ]);
        // No package context (REPL/script): internal classes still visible
        let completions =
            compute_completions(&module, source, Position::new(0, 0), &hierarchy, None, None);
        assert!(
            completions.iter().any(|c| c.label == "InternalHelper"),
            "Internal class should be visible when no package context"
        );
    }
    #[test]
    fn cross_package_internal_method_helper() {
        let mut hierarchy = ClassHierarchy::with_builtins();
        // Inject a class with both public and internal methods from "other_pkg"
        hierarchy.add_from_beam_meta(vec![
            beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo {
                package: Some(EcoString::from("other_pkg")),
                methods: vec![
                    MethodInfo {
                        selector: EcoString::from("publicMethod"),
                        arity: 0,
                        defined_in: EcoString::from("RemoteService"),
                        is_sealed: false,
                        is_internal: false,
                        spawns_block: false,
                        return_type: None,
                        param_types: vec![],
                        doc: None,

                        origin: None,
                        primitive: None,
                        constant_value: None,
                        answers_receiver: false,
                        is_abstract: false,
                        param_names: vec![],
                        unchecked_params: std::collections::BTreeSet::new(),
                    },
                    MethodInfo {
                        selector: EcoString::from("internalHelper"),
                        arity: 0,
                        defined_in: EcoString::from("RemoteService"),
                        is_sealed: false,
                        is_internal: true,
                        spawns_block: false,
                        return_type: None,
                        param_types: vec![],
                        doc: None,

                        origin: None,
                        primitive: None,
                        constant_value: None,
                        answers_receiver: false,
                        is_abstract: false,
                        param_names: vec![],
                        unchecked_params: std::collections::BTreeSet::new(),
                    },
                ],
                ..ClassInfo::test("RemoteService", Some("Object"))
            },
        ]);
        let public_method = hierarchy
            .find_method("RemoteService", "publicMethod")
            .unwrap();
        let internal_method = hierarchy
            .find_method("RemoteService", "internalHelper")
            .unwrap();
        // Public method: never filtered
        assert!(
            !is_cross_package_internal_method(public_method, &hierarchy, Some("my_pkg")),
            "Public method should not be filtered"
        );
        // Internal method from other package: should be filtered
        assert!(
            is_cross_package_internal_method(internal_method, &hierarchy, Some("my_pkg")),
            "Internal method from other_pkg should be filtered for my_pkg"
        );
        // Internal method from same package: should NOT be filtered
        assert!(
            !is_cross_package_internal_method(internal_method, &hierarchy, Some("other_pkg")),
            "Internal method from same package should not be filtered"
        );
        // No package context (REPL): should NOT be filtered
        assert!(
            !is_cross_package_internal_method(internal_method, &hierarchy, None),
            "Internal method should not be filtered when no package context"
        );
    }
    #[test]
    fn cross_package_internal_class_helper() {
        let internal_class = beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo {
            is_internal: true,
            package: Some(EcoString::from("other_pkg")),
            ..ClassInfo::test("InternalClass", Some("Object"))
        };
        // Cross-package: should be filtered
        assert!(
            is_cross_package_internal_class(&internal_class, Some("my_pkg")),
            "Internal class from other_pkg should be filtered for my_pkg"
        );
        // Same package: should NOT be filtered
        assert!(
            !is_cross_package_internal_class(&internal_class, Some("other_pkg")),
            "Internal class from same package should not be filtered"
        );
        // No package context: should NOT be filtered
        assert!(
            !is_cross_package_internal_class(&internal_class, None),
            "Internal class should not be filtered when no package context"
        );
        let public_class = beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo {
            name: EcoString::from("PublicClass"),
            is_internal: false,
            package: Some(EcoString::from("other_pkg")),
            ..internal_class.clone()
        };
        // Public class: never filtered
        assert!(
            !is_cross_package_internal_class(&public_class, Some("my_pkg")),
            "Public class should never be filtered"
        );
    }
    #[test]
    fn internal_method_excluded_from_typed_receiver_completions() {
        // Use source that references RemoteService with a typed variable
        let source = "Object subclass: Client\n  doWork: svc :: RemoteService =>\n    svc pub";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        // Inject RemoteService with both public and internal methods
        hierarchy.add_from_beam_meta(vec![
            beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo {
                package: Some(EcoString::from("other_pkg")),
                methods: vec![
                    MethodInfo {
                        selector: EcoString::from("publicMethod"),
                        arity: 0,
                        defined_in: EcoString::from("RemoteService"),
                        is_sealed: false,
                        is_internal: false,
                        spawns_block: false,
                        return_type: None,
                        param_types: vec![],
                        doc: None,

                        origin: None,
                        primitive: None,
                        constant_value: None,
                        answers_receiver: false,
                        is_abstract: false,
                        param_names: vec![],
                        unchecked_params: std::collections::BTreeSet::new(),
                    },
                    MethodInfo {
                        selector: EcoString::from("internalHelper"),
                        arity: 0,
                        defined_in: EcoString::from("RemoteService"),
                        is_sealed: false,
                        is_internal: true,
                        spawns_block: false,
                        return_type: None,
                        param_types: vec![],
                        doc: None,

                        origin: None,
                        primitive: None,
                        constant_value: None,
                        answers_receiver: false,
                        is_abstract: false,
                        param_names: vec![],
                        unchecked_params: std::collections::BTreeSet::new(),
                    },
                ],
                ..ClassInfo::test("RemoteService", Some("Object"))
            },
        ]);
        // Completions from "my_pkg" — internal method should be excluded
        let completions = compute_completions(
            &module,
            source,
            Position::new(2, 8),
            &hierarchy,
            Some("my_pkg"),
            None,
        );
        assert!(
            completions.iter().any(|c| c.label == "publicMethod"),
            "Public method should be included in typed receiver completions"
        );
        assert!(
            !completions.iter().any(|c| c.label == "internalHelper"),
            "Internal method from other package should be excluded from typed receiver completions"
        );
    }
    #[test]
    fn an_internal_field_is_offered_in_its_own_package_only() {
        // BT-7391 (ADR 0071): `self.` in a subclass of another package's class.
        let (library, _) = parse(lex_with_eof(
            "Value subclass: Template\n  field: name = 1\n  internal field: nodes = 2",
        ));
        let mut classes = ClassHierarchy::extract_class_infos(&library);
        for class in &mut classes {
            class.package = Some(EcoString::from("other_pkg"));
        }
        let source = "Template subclass: Mine\n  read => self.";
        let (module, _) = parse(lex_with_eof(source));
        let mut hierarchy = ClassHierarchy::build(&module).0;
        hierarchy.add_from_beam_meta(classes);
        let offered = |package: &str| -> Vec<String> {
            compute_completions(
                &module,
                source,
                Position::new(1, 15),
                &hierarchy,
                Some(package),
                None,
            )
            .into_iter()
            .map(|completion| completion.label.to_string())
            .filter(|label| ["name", "nodes", "withNodes:"].contains(&label.as_str()))
            .collect::<std::collections::BTreeSet<_>>()
            .into_iter()
            .collect()
        };
        assert_eq!(offered("my_pkg"), ["name"]);
        assert_eq!(offered("other_pkg"), ["name", "nodes", "withNodes:"]);
    }
    // --- is_after_self_dot unit tests ---
    #[test]
    fn is_after_self_dot_basic() {
        assert!(is_after_self_dot("self.", 5));
        assert!(is_after_self_dot("x := self.c", 10));
    }
    #[test]
    fn is_after_self_dot_rejects_tail_of_identifier() {
        // "doself." should not match — `self` is part of a larger identifier
        assert!(!is_after_self_dot("doself.", 7));
        assert!(!is_after_self_dot("myself.", 7));
    }
    #[test]
    fn is_after_self_dot_accepts_after_non_identifier() {
        // After space, paren, operator — `self` is standalone
        assert!(is_after_self_dot(" self.", 6));
        assert!(is_after_self_dot("(self.", 6));
        assert!(is_after_self_dot("=self.", 6));
    }
    #[test]
    fn is_after_self_dot_with_partial_identifier() {
        // Cursor after `self.co` — should back up over `co` and match `self.`
        assert!(is_after_self_dot("self.co", 7));
        assert!(is_after_self_dot(" self.count", 11));
        assert!(is_after_self_dot("x := self.c", 11));
        // But not for `doself.co`
        assert!(!is_after_self_dot("doself.co", 9));
    }
    // -----------------------------------------------------------------------
    // Protocol class object completions
    // -----------------------------------------------------------------------
    /// ADR 0144: with no project registry, a module's own protocols still
    /// type a `P class` receiver, so it completes `P`'s `class` requirements
    /// rather than the protocol object's class side.
    #[test]
    fn protocol_metatype_completions_without_project_registry() {
        let source = "Protocol define: Wire\n  class label -> String\n\nObject subclass: Caller\n  run: w :: Wire class =>\n    w \n";
        let mut hierarchy = ClassHierarchy::with_builtins();
        let (module, _) = parse(lex_with_eof(source));
        hierarchy.register_protocol_classes(&module);
        let completions =
            compute_completions(&module, source, Position::new(5, 6), &hierarchy, None, None);
        let label = completions
            .iter()
            .find(|c| c.label == "label")
            .expect("the class requirement is offered");
        assert_eq!(label.detail.as_deref(), Some("on Wire class -> String"));
        assert!(
            !completions.iter().any(|c| c.label == "requiredMethods"),
            "the protocol object's class side is not offered"
        );
    }
    #[test]
    fn protocol_class_object_completions() {
        // Protocol class objects should offer requiredMethods and conformingClasses.
        let source = "Protocol define: Printable\n  asString -> String\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        hierarchy.register_protocol_classes(&module);
        // Directly test add_receiver_type_completions with a Class receiver
        let context = ClassContext::TopLevel;
        let receiver = ReceiverSide::Class(EcoString::from("Printable"));
        let mut completions = Vec::new();
        let result = add_receiver_type_completions(
            &hierarchy,
            &ProtocolRegistry::new(),
            Some(&receiver),
            &context,
            None,
            &mut completions,
        );
        assert!(
            result,
            "add_receiver_type_completions should return true for protocol class"
        );
        assert!(
            completions.iter().any(|c| c.label == "requiredMethods"),
            "Protocol class should offer 'requiredMethods' completion, got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            completions.iter().any(|c| c.label == "conformingClasses"),
            "Protocol class should offer 'conformingClasses' completion"
        );
    }
    #[test]
    fn protocol_class_visible_in_hierarchy() {
        // After register_protocol_classes, the protocol name should appear as a class
        let source = "Protocol define: Printable\n  asString -> String\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        hierarchy.register_protocol_classes(&module);
        assert!(
            hierarchy.has_class("Printable"),
            "Printable should be registered as a class in the hierarchy"
        );
        let class = hierarchy.get_class("Printable").unwrap();
        assert_eq!(class.superclass.as_deref(), Some("Protocol"));
        assert!(class.is_sealed);
        assert!(class.is_abstract);
        assert_eq!(class.class_methods.len(), 2);
    }
    #[test]
    fn protocol_class_does_not_overwrite_real_class() {
        // If a class and protocol share a name, the class wins
        let source = "Object subclass: Foo\n  bar => 1\n\nProtocol define: Foo\n  baz\n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        hierarchy.register_protocol_classes(&module);
        let class = hierarchy.get_class("Foo").unwrap();
        assert_eq!(
            class.superclass.as_deref(),
            Some("Object"),
            "Real class should not be overwritten by protocol entry"
        );
    }
    #[test]
    fn completions_in_match_pattern_position_include_nil_keyword() {
        // `nil` is a valid pattern-position keyword in `match:` arms
        // (ADR 0107) — surface parity with other pattern completions.
        let source = "x match: [\n  \n]";
        let completions = completions_at(source, Position::new(1, 2));
        assert!(
            completions
                .iter()
                .any(|c| c.label == "nil" && matches!(c.kind, CompletionKind::Keyword)),
            "Expected 'nil' keyword completion inside a match: pattern position"
        );
    }
    #[test]
    fn completions_after_double_colon_in_pattern_include_class_names() {
        // `::` in pattern position (`binding :: ClassName`, ADR 0107)
        // is a valid completion trigger — class names should be suggested,
        // the same way they already are after `Constructor` pattern names.
        let source = "x match: [\n  s :: \n]";
        let completions = completions_at(source, Position::new(1, 7));
        assert!(
            completions.iter().any(|c| c.label == "String"),
            "Expected 'String' class-name completion after '::' in pattern position"
        );
        assert!(
            completions.iter().any(|c| c.label == "Integer"),
            "Expected 'Integer' class-name completion after '::' in pattern position"
        );
    }

    // ---- ADR 0108 Phase 8: type alias completions ----

    fn alias_registry_for(module: &Module, hierarchy: &ClassHierarchy) -> AliasRegistry {
        let protocol_registry =
            beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(module, hierarchy, &protocol_registry);
        assert!(diags.is_empty(), "unexpected alias diagnostics: {diags:?}");
        registry
    }

    #[test]
    fn completions_include_same_file_alias_name() {
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Object subclass: Supervisor\n  restart: policy :: \n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        let alias_registry = alias_registry_for(&module, &hierarchy);

        let completions = compute_completions_with_registries(
            &module,
            source,
            Position::new(3, 20),
            &hierarchy,
            None,
            None,
            Some(&std::sync::Arc::new(alias_registry.clone())),
            None,
        );

        assert!(
            completions
                .iter()
                .any(|c| c.label == "RestartStrategy" && c.kind == CompletionKind::Class),
            "Expected alias name 'RestartStrategy' in type-annotation-position completions, \
             got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        // Class/protocol names must still be offered alongside aliases.
        assert!(
            completions.iter().any(|c| c.label == "Integer"),
            "Expected builtin class 'Integer' alongside the alias completion"
        );
    }

    #[test]
    fn completions_without_alias_registry_omit_alias_name() {
        // `alias_registry = None` (the default `compute_completions` shape)
        // must not offer alias names — matches the behaviour for
        // every caller that hasn't threaded a registry through yet.
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Object subclass: Supervisor\n  restart: policy :: \n";
        let completions = completions_at(source, Position::new(3, 20));
        assert!(
            !completions.iter().any(|c| c.label == "RestartStrategy"),
            "Alias name should not appear without an alias registry"
        );
    }

    #[test]
    fn completions_include_project_wide_alias_from_registry() {
        // A cross-file alias (present in `alias_registry` but not in
        // `module.type_aliases`) must also be offered — the project-wide
        // half of `add_alias_name_completions`.
        let other_source = "type JsonKey = #a | #b\n";
        let other_tokens = lex_with_eof(other_source);
        let (other_module, _) = parse(other_tokens);
        let other_hierarchy = ClassHierarchy::build(&other_module).0;
        let alias_registry = alias_registry_for(&other_module, &other_hierarchy);

        let source = "Object subclass: Supervisor\n  restart: policy :: \n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let completions = compute_completions_with_registries(
            &module,
            source,
            Position::new(1, 20),
            &hierarchy,
            None,
            None,
            Some(&std::sync::Arc::new(alias_registry.clone())),
            None,
        );

        assert!(
            completions.iter().any(|c| c.label == "JsonKey"),
            "Expected cross-file alias name 'JsonKey' from the project-wide registry, got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }

    #[test]
    fn alias_completion_documents_the_parameter_list() {
        // ADR 0164 §8: the documentation shows the declaration as written,
        // parameters included, for a same-file and a cross-file alias.
        let other_source = "type Table(K, V) = Dictionary(K, V)\n";
        let (other_module, _) = parse(lex_with_eof(other_source));
        let other_hierarchy = ClassHierarchy::build(&other_module).0;
        let alias_registry = alias_registry_for(&other_module, &other_hierarchy);

        let source =
            "type Maybe(T) = T | Nil\n\nObject subclass: Supervisor\n  restart: policy :: \n";
        let (module, _) = parse(lex_with_eof(source));
        let hierarchy = ClassHierarchy::build(&module).0;

        let completions = compute_completions_with_registries(
            &module,
            source,
            Position::new(3, 20),
            &hierarchy,
            None,
            None,
            Some(&std::sync::Arc::new(alias_registry.clone())),
            None,
        );
        let doc_of = |label: &str| {
            completions
                .iter()
                .find(|c| c.label == label)
                .and_then(|c| c.documentation.clone())
                .unwrap_or_else(|| panic!("no completion for {label}"))
        };
        assert!(
            doc_of("Maybe").starts_with("type alias: Maybe(T) = T | Nil"),
            "{}",
            doc_of("Maybe")
        );
        assert!(
            doc_of("Table").starts_with("type alias: Table(K, V) = Dictionary(K, V)"),
            "{}",
            doc_of("Table")
        );
    }

    #[test]
    fn completions_exclude_cross_package_internal_alias() {
        // ADR 0071/0108: an `internal type` declared in a different package
        // must not leak into completions across the package boundary — the
        // alias-namespace counterpart to `add_class_name_completions`'s
        // existing `is_cross_package_internal_class` filter.
        use beamtalk_core::semantic_analysis::AliasInfo;
        use beamtalk_core::source_analysis::Span;

        let mut alias_registry = AliasRegistry::new();
        alias_registry.register_test_alias(AliasInfo {
            name: "SecretKey".into(),
            params: vec![],
            annotation: beamtalk_core::ast::TypeAnnotation::Simple(
                beamtalk_core::ast::Identifier::new("String", Span::new(0, 1)),
            ),
            is_internal: true,
            package: Some("other_pkg".into()),
            span: Span::new(0, 1),

            file: None,
        });
        alias_registry.register_test_alias(AliasInfo {
            name: "LocalKey".into(),
            params: vec![],
            annotation: beamtalk_core::ast::TypeAnnotation::Simple(
                beamtalk_core::ast::Identifier::new("String", Span::new(0, 1)),
            ),
            is_internal: true,
            package: Some("my_pkg".into()),
            span: Span::new(0, 1),

            file: None,
        });

        let source = "Object subclass: Supervisor\n  restart: policy :: \n";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;

        let completions = compute_completions_with_registries(
            &module,
            source,
            Position::new(1, 20),
            &hierarchy,
            Some("my_pkg"),
            None,
            Some(&std::sync::Arc::new(alias_registry.clone())),
            None,
        );

        assert!(
            !completions.iter().any(|c| c.label == "SecretKey"),
            "Cross-package internal alias must not leak into completions, got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
        assert!(
            completions.iter().any(|c| c.label == "LocalKey"),
            "Same-package internal alias should still be offered, got: {:?}",
            completions.iter().map(|c| &c.label).collect::<Vec<_>>()
        );
    }
    /// BT-4237/BT-4238 pin: type inference reads the operand-normalised tree,
    /// so a receiver written `(x)` completes exactly like `x`, both after the
    /// whole send and right after the `)` (whose wrapper has no type-map
    /// entry of its own).
    #[test]
    fn parenthesised_receiver_completes_like_the_bare_receiver() {
        fn labels(source: &str, offset: usize) -> Vec<EcoString> {
            let offset = u32::try_from(offset).expect("small test source");
            let position =
                Position::from_byte_offset(source, crate::ByteOffset::new(offset)).unwrap();
            let mut labels: Vec<EcoString> = completions_at(source, position)
                .into_iter()
                .map(|c| c.label)
                .collect();
            labels.sort();
            labels
        }
        let bare = "x := \"hello\".\nx size ";
        let wrapped = "x := \"hello\".\n(x) size ";
        let bare_labels = labels(bare, bare.len());
        assert!(
            bare_labels.iter().any(|l| l == "abs"),
            "Integer methods after `x size`: {bare_labels:?}"
        );
        assert_eq!(labels(wrapped, wrapped.len()), bare_labels);

        // Right after the `)` of a wrapped receiver: the String methods `x`
        // itself offers.
        let src = "x := \"hello\".\n(x) size";
        let after_paren = labels(src, src.find(')').unwrap() + 1);
        assert!(
            after_paren.iter().any(|l| l == "size") && !after_paren.iter().any(|l| l == "abs"),
            "String methods after `(x)`: {after_paren:?}"
        );
    }
}
