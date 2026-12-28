// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! References provider for the language service.
//!
//! **DDD Context:** Language Service
//!
//! This domain service implements the `ReferencesProvider` from the DDD model.
//! It finds all references to a symbol (class name or method selector) across
//! all indexed files.
//!
//! # Design
//!
//! References are collected by walking the AST of each file:
//! - **Class/protocol references**: All `Identifier` and `ClassReference` nodes matching the name,
//!   plus class definitions referencing it as a superclass. Classes and protocols share a namespace and are collected
//!   through the same entry point.
//! - **Method selector references**: All `MessageSend` and `Cascade` nodes with matching selector,
//!   plus method definitions with matching selector
//!
//! # Performance
//!
//! Must respond in <500ms for typical project sizes (project-wide search).
//!
//! # References
//!
//! - DDD model: `docs/beamtalk-ddd-model.md` (Language Service Context)
//! - ADR 0024: Static-First, Live-Augmented IDE Tooling
//! - LSP specification: Language Server Protocol textDocument/references

use crate::Location;
use beamtalk_core::actor_send_forms::message_named_to_self;
use beamtalk_core::ast::{
    ClassDefinition, Expression, Identifier, MethodDefinition, Module, ParameterDefinition,
    Pattern, ProtocolDefinition, ProtocolMethodSignature, StateDeclaration, TypeAliasDefinition,
    TypeAnnotation, TypeParamDecl,
};
use beamtalk_core::ast_walker::{
    WalkNode, for_each_root_expr, walk_expression_and_patterns, walk_sends,
};
use beamtalk_core::method_source_parse::ParsedMethodSource;
use beamtalk_core::source_analysis::Span;
use camino::Utf8PathBuf;

/// Find all references to a class or protocol name across files.
///
/// Classes and protocols share a single namespace (protocol
/// names are registered as synthetic class entries), so this function collects references for
/// both shapes through the same entry point.
///
/// Collects all locations where the name appears as:
/// - An identifier in expressions (variable references to class/protocol)
/// - A class reference expression
/// - A superclass in class definitions
/// - A class definition name
/// - A protocol definition name
pub fn find_class_references<'a>(
    class_name: &str,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Vec<Location> {
    let mut results = Vec::new();

    for (file_path, module) in files {
        // Class definitions: name and superclass.
        for class in &module.classes {
            collect_class_definition_refs(class, class_name, file_path, &mut results);
        }

        // Protocol definitions: name and method signatures.
        for protocol in &module.protocols {
            collect_protocol_definition_refs(protocol, class_name, file_path, &mut results);
        }

        // `declare native:` signatures mention class names in type annotations.
        for native in &module.native_declarations {
            for sig in &native.method_signatures {
                collect_protocol_method_signature_refs(sig, class_name, file_path, &mut results);
            }
        }

        // Type alias definitions: declaration name and any reference to
        // `class_name` inside the RHS annotation — e.g. `type B = A | #z`
        // referencing alias `A`, or an alias RHS referencing a real class
        // (ADR 0108 Phase 8). `class_name` here may itself be a
        // class, protocol, or alias name; `collect_type_annotation_refs` is
        // shape-generic and doesn't care which.
        for alias in &module.type_aliases {
            collect_alias_definition_refs(alias, class_name, file_path, &mut results);
        }

        // Standalone method definitions: class name references and signature
        // type annotations (parity with class-method signatures).
        for smd in &module.method_definitions {
            if smd.class_name.name == class_name {
                results.push(Location::new(file_path.clone(), smd.class_name.span));
            }
            collect_method_signature_refs(&smd.method, class_name, file_path, &mut results);
        }

        // Every expression root: statements, method bodies, state
        // defaults, protocol provided-method bodies (BT-5079).
        for_each_root_expr(module, |expr| {
            collect_class_refs(expr, class_name, file_path, &mut results);
        });
    }

    results
}

/// Byte offset of `name` in `text` when it occurs exactly once as a whole word.
///
/// The one rule for narrowing a reference span (`pkg@Name` spans more than the
/// bare name) to the name itself; the LSP rename and
/// [`find_class_reference_spans`] both use it.
pub(crate) fn whole_word_offset(text: &str, name: &str) -> Option<usize> {
    let mut offsets = whole_word_offsets(text, name);
    let found = offsets.next()?;
    offsets.next().is_none().then_some(found)
}

/// Every byte offset of `name` in `text` where it is a whole word. The one
/// word-boundary rule behind [`whole_word_offset`] and the parse-error check
/// in [`find_class_reference_spans`].
pub(crate) fn whole_word_offsets<'a>(
    text: &'a str,
    name: &'a str,
) -> impl Iterator<Item = usize> + 'a {
    let is_word = |c: char| c.is_alphanumeric() || c == '_';
    text.match_indices(name)
        .map(|(idx, _)| idx)
        .filter(move |&idx| {
            let before_ok = !text[..idx].chars().next_back().is_some_and(is_word);
            let after_ok = !text[idx + name.len()..].chars().next().is_some_and(is_word);
            before_ok && after_ok
        })
}

/// A method's source text that did not parse, so its class references cannot
/// be listed. A rename that read this as "no references" would leave the old
/// name in the method.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MethodSourceParseError {
    /// The parser's first error message.
    pub message: String,
}

impl std::fmt::Display for MethodSourceParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "the method does not parse: {}", self.message)
    }
}

impl std::error::Error for MethodSourceParseError {}

/// Every reference to class `class_name` inside one method's source text, as
/// byte spans of the bare name relative to `method_source`, in source order.
///
/// Backs the runtime's `Behaviour>>renameTo:` (BT-6233). The references are
/// the ones [`find_class_references`] reports, which is what the LSP class
/// rename rewrites: identifiers, class references, type annotations and
/// patterns. A name inside a string literal, a `//` or `///` comment, or a
/// `#Name` symbol is not a reference and is not returned. That is the
/// reference behaviour for symbols: a class rename never rewrites `#Name`,
/// because the symbol may name anything.
///
/// A reference that cannot be narrowed to the bare name is skipped rather
/// than guessed at.
///
/// # Errors
///
/// [`MethodSourceParseError`] when the method text does not parse AND mentions
/// `class_name` as a whole word (BT-6248): the tree is then missing parts of
/// the method, and "no references" would be a guess a rewrite must not act on.
/// A method that does not parse but never mentions the name has no reference
/// for the error to hide, so it is not refused. A method whose selector is
/// also a class-header clause (`native:`, `shapeVersion:`) parses like any
/// other: the wrapper closes the class header first (BT-6253).
pub fn find_class_reference_spans(
    method_source: &str,
    class_name: &str,
) -> Result<Vec<Span>, MethodSourceParseError> {
    let parsed = ParsedMethodSource::parse(method_source);
    if let Some(message) = parsed.first_error()
        && whole_word_offsets(method_source, class_name)
            .next()
            .is_some()
    {
        return Err(MethodSourceParseError {
            message: message.to_string(),
        });
    }
    let path = Utf8PathBuf::from("<method>");
    let wrapped = &parsed.wrapped;
    let mut spans: Vec<Span> = find_class_references(class_name, [(&path, &parsed.module)])
        .into_iter()
        .filter_map(|loc| {
            // `None` for a reference inside the synthetic prefix.
            let input_start = ParsedMethodSource::input_offset(loc.span.start())?;
            let (start, end) = (loc.span.start() as usize, loc.span.end() as usize);
            let rel = whole_word_offset(wrapped.get(start..end)?, class_name)?;
            let bare = input_start + u32::try_from(rel).ok()?;
            Some(Span::new(
                bare,
                bare + u32::try_from(class_name.len()).ok()?,
            ))
        })
        .collect();
    spans.sort_by_key(|span| (span.start(), span.end()));
    spans.dedup();
    Ok(spans)
}

/// Emit class-definition references (definition name, superclass, type-parameter
/// bounds, state type annotations, method signature type annotations).
///
/// Walks every site at which a class or protocol name can appear *textually* as
/// part of a class declaration.
fn collect_class_definition_refs(
    class: &ClassDefinition,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    if class.name.name == name {
        results.push(Location::new(file_path.clone(), class.name.span));
    }
    collect_class_declaration_refs(class, name, file_path, results);

    // Method signature type annotations (parameters and return type). The
    // method bodies themselves are walked separately by the caller.
    for method in class.methods.iter().chain(class.class_methods.iter()) {
        collect_method_signature_refs(method, name, file_path, results);
    }
}

/// The references in a class's declaration, without its own name, its methods and
/// the default values of its fields: superclass and its type arguments, `uses:`
/// lines and field types.
pub(crate) fn collect_class_declaration_refs(
    class: &ClassDefinition,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    if let Some(ref superclass) = class.superclass
        && superclass.name == name
    {
        results.push(Location::new(file_path.clone(), superclass.span));
    }
    // `Collection(Printable) subclass: Labels`.
    for arg in &class.superclass_type_args {
        collect_type_annotation_refs(arg, name, file_path, results);
    }

    // State type annotations — e.g. `state: x :: Printable = nil`.
    for state in &class.state {
        collect_state_type_annotation_refs(state, name, file_path, results);
    }

    // `uses: Protocol(TypeArgs)` lines (BT-5132): the protocol name and any
    // type arguments. `excluding:`/`overriding:` entries are selectors, not
    // class names, so they are not visited.
    for used in &class.uses {
        if used.protocol.name == name {
            results.push(Location::new(file_path.clone(), used.protocol.span));
        }
        for arg in &used.type_args {
            collect_type_annotation_refs(arg, name, file_path, results);
        }
    }
}

/// Emit protocol-definition references (definition name,
/// method signature type annotations).
pub(crate) fn collect_protocol_definition_refs(
    protocol: &ProtocolDefinition,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    if protocol.name.name == name {
        results.push(Location::new(file_path.clone(), protocol.name.span));
    }

    // Protocol method signatures can mention protocol names in
    // parameter and return type annotations, e.g. `do: block :: Block(E, Object)`.
    for sig in protocol
        .method_signatures
        .iter()
        .chain(protocol.class_method_signatures.iter())
    {
        collect_protocol_method_signature_refs(sig, name, file_path, results);
    }
}

/// Emit alias-definition references (declaration name, and any reference to
/// `name` inside the RHS annotation) — the alias-namespace counterpart to
/// [`collect_class_definition_refs`] / [`collect_protocol_definition_refs`]
/// (ADR 0108 Phase 8).
pub(crate) fn collect_alias_definition_refs(
    alias: &TypeAliasDefinition,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    if alias.name.name == name {
        results.push(Location::new(file_path.clone(), alias.name.span));
    }
    collect_type_annotation_refs(&alias.annotation, name, file_path, results);
}

/// The type alias declaration and its own type parameter under the cursor at
/// `offset`: on the parameter in the declaration's parameter list, or on a
/// use of it in the right-hand side (ADR 0164 §1: a parameter is in scope
/// only on its alias's right-hand side). `None` anywhere else, so a name
/// that is not one of the enclosing alias's parameters takes the ordinary
/// class/alias path.
pub(crate) fn alias_param_at(
    module: &Module,
    offset: u32,
) -> Option<(&TypeAliasDefinition, &TypeParamDecl)> {
    let covers = |span: Span| offset >= span.start() && offset < span.end();
    module.type_aliases.iter().find_map(|alias| {
        alias.params.iter().find_map(|param| {
            if covers(param.name.span) {
                return Some((alias, param));
            }
            let mut uses = Vec::new();
            collect_type_annotation_refs(
                &alias.annotation,
                &param.name.name,
                &Utf8PathBuf::new(),
                &mut uses,
            );
            uses.iter()
                .any(|l| covers(l.span))
                .then_some((alias, param))
        })
    })
}

/// Every reference to the type parameter `param` of `alias`: its
/// declaration in the parameter list, then each use in the right-hand side
/// (ADR 0164 §8). A parameter is visible nowhere else, so these are all of
/// them.
pub(crate) fn alias_param_references(
    alias: &TypeAliasDefinition,
    param: &TypeParamDecl,
    file_path: &Utf8PathBuf,
) -> Vec<Location> {
    let mut results = vec![Location::new(file_path.clone(), param.name.span)];
    collect_type_annotation_refs(&alias.annotation, &param.name.name, file_path, &mut results);
    results
}

/// Emit references to `name` inside a `state:` or `class:` declaration's type
/// annotation (e.g. `state: x :: Printable = nil`).
fn collect_state_type_annotation_refs(
    state: &StateDeclaration,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    if let Some(type_annotation) = &state.type_annotation {
        collect_type_annotation_refs(type_annotation, name, file_path, results);
    }
}

/// Emit references to `name` inside a class method's signature (parameter type
/// annotations and return type).
pub(crate) fn collect_method_signature_refs(
    method: &MethodDefinition,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    for parameter in &method.parameters {
        collect_parameter_type_annotation_refs(parameter, name, file_path, results);
    }
    if let Some(return_type) = &method.return_type {
        collect_type_annotation_refs(return_type, name, file_path, results);
    }
}

/// Emit references to `name` inside a protocol method signature (parameter
/// type annotations and return type).
fn collect_protocol_method_signature_refs(
    sig: &ProtocolMethodSignature,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    for parameter in &sig.parameters {
        collect_parameter_type_annotation_refs(parameter, name, file_path, results);
    }
    if let Some(return_type) = &sig.return_type {
        collect_type_annotation_refs(return_type, name, file_path, results);
    }
}

/// Emit references to `name` inside a parameter's optional type annotation.
fn collect_parameter_type_annotation_refs(
    parameter: &ParameterDefinition,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    if let Some(type_annotation) = &parameter.type_annotation {
        collect_type_annotation_refs(type_annotation, name, file_path, results);
    }
}

/// Recursively collect every occurrence of `name` inside a type annotation.
///
/// Mirrors the variant coverage of
/// `SimpleLanguageService::find_identifier_in_type_annotation` but emits *all*
/// matches rather than finding one at a cursor offset.
fn collect_type_annotation_refs(
    annotation: &TypeAnnotation,
    name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    match annotation {
        TypeAnnotation::Simple(identifier) => {
            if identifier.name == name {
                results.push(Location::new(file_path.clone(), identifier.span));
            }
        }
        TypeAnnotation::Union { types, .. }
        | TypeAnnotation::SelfApplied {
            arguments: types, ..
        } => {
            for ty in types {
                collect_type_annotation_refs(ty, name, file_path, results);
            }
        }
        TypeAnnotation::Generic {
            base, parameters, ..
        } => {
            if base.name == name {
                results.push(Location::new(file_path.clone(), base.span));
            }
            for ty in parameters {
                collect_type_annotation_refs(ty, name, file_path, results);
            }
        }
        TypeAnnotation::Difference { base, excluded, .. } => {
            collect_type_annotation_refs(base, name, file_path, results);
            collect_type_annotation_refs(excluded, name, file_path, results);
        }
        TypeAnnotation::Intersection { left, right, .. } => {
            collect_type_annotation_refs(left, name, file_path, results);
            collect_type_annotation_refs(right, name, file_path, results);
        }
        TypeAnnotation::ClassOf { class_name, .. } => {
            if class_name.name == name {
                results.push(Location::new(file_path.clone(), class_name.span));
            }
        }
        TypeAnnotation::Shape { fields, .. } => {
            for field in fields {
                collect_type_annotation_refs(&field.value, name, file_path, results);
            }
        }
        TypeAnnotation::Singleton { .. }
        | TypeAnnotation::SelfType { .. }
        | TypeAnnotation::SelfClass { .. } => {}
    }
}

/// Collect the class name references in `expr`.
///
/// A closure over [`walk_expression_and_patterns`]: an `Identifier` or
/// `ClassReference` spelling `class_name`, and a `Constructor` or `Type`
/// pattern naming it (`Result` in `Result ok: v`) are the leaf cases. Mirrors
/// `find_identifier_in_pattern` in `crate` so goto-definition and
/// find-references see the same set of sites.
pub(crate) fn collect_class_refs(
    expr: &Expression,
    class_name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    let first = results.len();
    walk_expression_and_patterns(expr, &mut |node| match node {
        WalkNode::Expr(Expression::Identifier(ident)) if ident.name == class_name => {
            results.push(Location::new(file_path.clone(), ident.span));
        }
        WalkNode::Expr(Expression::ClassReference { name, .. }) if name.name == class_name => {
            results.push(Location::new(file_path.clone(), name.span));
        }
        WalkNode::Pattern(Pattern::Constructor { class, .. } | Pattern::Type { class, .. })
            if class.name == class_name =>
        {
            results.push(Location::new(file_path.clone(), class.span));
        }
        // `w :: Widget := ...` names a class in its binding's annotation.
        WalkNode::Expr(Expression::Assignment {
            type_annotation: Some(annotation),
            ..
        }) => collect_type_annotation_refs(annotation, class_name, file_path, results),
        // So does a typed block parameter, `[:w :: Widget | ...]`.
        WalkNode::Expr(Expression::Block(block)) => {
            for annotation in block
                .parameters
                .iter()
                .filter_map(|parameter| parameter.type_annotation.as_ref())
            {
                collect_type_annotation_refs(annotation, class_name, file_path, results);
            }
        }
        WalkNode::Expr(_) | WalkNode::Pattern(_) => {}
    });
    // A match arm's patterns are reported ahead of its scrutinee; restore
    // source order.
    results[first..].sort_by_key(|location| location.span.start());
}

/// Find call sites of a selector across files — sends only, no
/// method-definition headers.
///
/// Backs the LSP `callHierarchy/incomingCalls` cold-file fallback.
/// Incoming calls are by definition *places that call the method*, so a
/// method's own definition header must be excluded — otherwise the editor
/// would list the method itself (and every other implementor) as an
/// "incoming call".
///
/// Collects locations where the selector appears as:
/// - A `MessageSend` with matching selector
/// - A cascade message with matching selector
///
/// Method-definition headers are deliberately omitted; use
/// [`find_selector_references`] when you also want the definitions
/// (e.g. for `textDocument/references`).
pub fn find_selector_send_sites<'a>(
    selector_name: &str,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Vec<Location> {
    let mut results = Vec::new();

    for (file_path, module) in files {
        // Every expression root, the same iterator rename and class
        // references use: statements, method bodies, state
        // defaults, protocol provided-method bodies (BT-5132).
        for_each_root_expr(module, |expr| {
            collect_selector_refs(expr, selector_name, file_path, &mut results);
        });
    }

    results
}

/// Find all references to a method selector across files.
///
/// Collects all locations where the selector appears as:
/// - A message send with matching selector
/// - A cascade message with matching selector
/// - A method definition with matching selector
pub fn find_selector_references<'a>(
    selector_name: &str,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Vec<Location> {
    let mut results = Vec::new();

    for (file_path, module) in files {
        // Method definitions in classes, and the selectors their `uses:`
        // lines name in `excluding:` / `overriding:` (BT-5188).
        for class in &module.classes {
            collect_method_def_refs(&class.methods, selector_name, file_path, &mut results);
            collect_method_def_refs(&class.class_methods, selector_name, file_path, &mut results);
            for (_, entry) in uses_clause_selectors(class) {
                if entry.name == selector_name {
                    results.push(Location::new(
                        file_path.clone(),
                        selector_symbol_span(entry),
                    ));
                }
            }
        }

        // A standalone `Foo >> sel` left in `method_definitions` is a rejected
        // cross-file extension (ADR 0152), not a declaration of `sel`
        // (BT-5184).

        // Message sends and cascades in every expression root.
        for_each_root_expr(module, |expr| {
            collect_selector_refs(expr, selector_name, file_path, &mut results);
        });
    }

    results
}

/// Which `uses:` clause a selector entry was written in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum UsesClause {
    /// `excluding: #(#sel, …)`.
    Excluding,
    /// `overriding: #(#sel, …)`.
    Overriding,
}

impl UsesClause {
    /// The clause's keyword, as written.
    pub(crate) const fn keyword(self) -> &'static str {
        match self {
            Self::Excluding => "excluding:",
            Self::Overriding => "overriding:",
        }
    }
}

/// The selectors a class's `uses:` lines name in `excluding:` and
/// `overriding:` clauses, with the line they are on and which clause, in
/// source order (BT-5188).
pub(crate) fn uses_clause_entries(
    class: &ClassDefinition,
) -> impl Iterator<Item = (&beamtalk_core::ast::ProtocolUse, UsesClause, &Identifier)> {
    class.uses.iter().flat_map(|used| {
        used.excluding
            .iter()
            .map(move |e| (used, UsesClause::Excluding, e))
            .chain(
                used.overriding
                    .iter()
                    .map(move |e| (used, UsesClause::Overriding, e)),
            )
    })
}

/// [`uses_clause_entries`] without the `uses:` line.
fn uses_clause_selectors(
    class: &ClassDefinition,
) -> impl Iterator<Item = (UsesClause, &Identifier)> {
    uses_clause_entries(class).map(|(_, clause, entry)| (clause, entry))
}

/// The selector text of a `#sel` entry: its span without the `#`, like every
/// other selector reference. A quoted symbol keeps its whole span.
fn selector_symbol_span(entry: &Identifier) -> Span {
    let name_len = u32::try_from(entry.name.len()).unwrap_or(u32::MAX);
    if entry.span.end() - entry.span.start() == name_len + 1 {
        Span::new(entry.span.start() + 1, entry.span.end())
    } else {
        entry.span
    }
}

/// Collect method definition references with matching selector.
fn collect_method_def_refs(
    methods: &[beamtalk_core::ast::MethodDefinition],
    selector_name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    for method in methods {
        if method.selector.name() == selector_name {
            results.push(Location::new(file_path.clone(), method.span));
        }
    }
}

/// Find only the **method-definition** sites for a selector across files.
///
/// Returns one [`Location`] per method definition whose selector matches —
/// the same shape `find_selector_references` would return for those sites
/// (full method `span`, matching the AST-walker's call-site contract), but
/// **without** the call/cascade sites.
///
/// Used by [`crate`] to overlay declaration sites onto
/// runtime-attached `textDocument/references` results. The
/// runtime path returns `senders_of/1` (call sites only); merging this
/// helper's output back in restores parity with the cold-file walker
/// when `includeDeclaration = true`.
pub fn find_selector_declarations<'a>(
    selector_name: &str,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Vec<Location> {
    let mut results = Vec::new();
    for (file_path, module) in files {
        for class in &module.classes {
            collect_method_def_refs(&class.methods, selector_name, file_path, &mut results);
            collect_method_def_refs(&class.class_methods, selector_name, file_path, &mut results);
        }
        // Not `module.method_definitions`: see `find_selector_references`.
    }
    results
}

/// Find only the **class/protocol declaration name** sites for a name
/// across files.
///
/// Returns one [`Location`] per class or protocol definition whose name
/// matches — pointing at the declared name token only (not superclass
/// references, type-annotation occurrences, or other reference sites).
///
/// Used by [`crate`] to overlay class declaration sites
/// onto runtime-attached `textDocument/references` results. The
/// runtime path's `references_to/1` returns sites that *use* the class
/// (type annotations, class literals, etc.) but never the declaration site
/// itself; merging this helper's output back in restores parity with the
/// cold-file walker when `includeDeclaration = true`.
pub fn find_class_declarations<'a>(
    class_name: &str,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Vec<Location> {
    let mut results = Vec::new();
    for (file_path, module) in files {
        for class in &module.classes {
            if class.name.name == class_name {
                results.push(Location::new(file_path.clone(), class.name.span));
            }
        }
        for protocol in &module.protocols {
            if protocol.name.name == class_name {
                results.push(Location::new(file_path.clone(), protocol.name.span));
            }
        }
        // ADR 0108 Phase 8: a type-alias declaration name is also
        // a valid target here — `SimpleLanguageService::alias_name_at` uses
        // this function (via `find_class_declarations`) to find an alias's
        // own declaration site so the LSP `references` handler can exclude
        // it from an `include_declaration = false` response.
        for alias in &module.type_aliases {
            if alias.name.name == class_name {
                results.push(Location::new(file_path.clone(), alias.name.span));
            }
        }
    }
    results
}

/// Collect the references to `selector_name` among the sends in `expr`.
///
/// A closure over [`walk_sends`], which pairs every send, a cascade's later
/// messages included, with its selector.
fn collect_selector_refs(
    expr: &Expression,
    selector_name: &str,
    file_path: &Utf8PathBuf,
    results: &mut Vec<Location>,
) {
    let first = results.len();
    walk_sends(expr, &mut |send| {
        if send.selector.name() == selector_name {
            let ref_span = selector_reference_span(send.selector).unwrap_or(send.span);
            results.push(Location::new(file_path.clone(), ref_span));
        }
        // `self watch: job then: #ended:reason:` sends `ended:reason:`.
        if let Some((name, span)) =
            message_named_to_self(send.receiver, send.selector, send.arguments)
            && name == selector_name
        {
            results.push(Location::new(file_path.clone(), span));
        }
    });
    // `walk_sends` reports a cascade's messages together, ahead of the sends
    // nested in their receiver and arguments; restore source order.
    results[first..].sort_by_key(|location| location.span.start());
}

/// The span of a keyword selector's first keyword part (BT-5132: not the
/// first-to-last merge, which also covered the arguments between the parts),
/// or `None` for unary/binary selectors, whose reference is the whole send.
fn selector_reference_span(selector: &beamtalk_core::ast::MessageSelector) -> Option<Span> {
    match selector {
        beamtalk_core::ast::MessageSelector::Keyword(parts) => parts.first().map(|p| p.span),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::queries::parse_source;

    // BT-6248: a method that does not parse is an error, never "no references".
    #[test]
    fn class_reference_spans_reject_a_method_that_does_not_parse() {
        let err = find_class_reference_spans("foo => Foo new: (1 +", "Foo")
            .expect_err("an unparseable method is not an empty result");
        assert!(!err.message.is_empty());
        assert!(err.to_string().contains("does not parse"));
    }

    #[test]
    fn class_reference_spans_ignore_a_parse_error_that_hides_no_reference() {
        assert_eq!(
            find_class_reference_spans("foo => 1 +", "Foo").expect("no mention, no refusal"),
            vec![]
        );
        // A longer name that merely contains the class name is no mention.
        assert!(find_class_reference_spans("foo => FooBar new: (1 +", "Foo").is_ok());
    }

    // BT-6253: `native:` and `shapeVersion:` read as class-header clauses to
    // the wrapper; a method with that selector is renamed like any other.
    #[test]
    fn class_reference_spans_find_the_class_in_a_header_clause_selector_method() {
        for (source, offset) in [
            ("native: x => x foo: Foo new", 20),
            ("shapeVersion: x => Foo new: x", 19),
        ] {
            let spans = find_class_reference_spans(source, "Foo")
                .unwrap_or_else(|e| panic!("{source}: {e}"));
            assert_eq!(spans, vec![Span::new(offset, offset + 3)], "{source}");
        }
    }

    #[test]
    fn class_reference_spans_accept_a_method_that_parses() {
        let spans = find_class_reference_spans("foo => Foo new", "Foo").expect("parses");
        assert_eq!(spans.len(), 1);
        assert!(
            find_class_reference_spans("foo => 1", "Foo")
                .expect("parses")
                .is_empty()
        );
    }

    #[test]
    fn find_class_references_in_expressions() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("x := Foo new\ny := Foo bar");

        let refs = find_class_references("Foo", [(&file, &module)]);
        assert_eq!(refs.len(), 2);
        assert!(refs.iter().all(|r| r.file == file));
    }

    #[test]
    fn find_references_inside_tuple_literal() {
        // ADR 0136: references descend into tuple-literal elements.
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("x := {Foo new, Foo bar: 1}");
        let refs = find_class_references("Foo", [(&file, &module)]);
        assert_eq!(refs.len(), 2);
        let refs = find_selector_references("bar:", [(&file, &module)]);
        assert_eq!(refs.len(), 1);
    }

    #[test]
    fn find_class_references_in_class_definition() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("Object subclass: Foo\n  bar => 1");

        let refs = find_class_references("Foo", [(&file, &module)]);
        // Should find the class name in the definition
        assert!(!refs.is_empty());
    }

    #[test]
    fn find_class_references_as_superclass() {
        let file = Utf8PathBuf::from("test.bt");
        let module =
            parse_source("Object subclass: Base\n  foo => 1\nBase subclass: Child\n  bar => 2");

        let refs = find_class_references("Base", [(&file, &module)]);
        // Should find: class definition name + superclass reference
        assert_eq!(refs.len(), 2);
    }

    #[test]
    fn find_class_references_cross_file() {
        let file_a = Utf8PathBuf::from("a.bt");
        let module_a = parse_source("Object subclass: Foo\n  bar => 1");

        let file_b = Utf8PathBuf::from("b.bt");
        let module_b = parse_source("x := Foo new");

        let refs = find_class_references("Foo", [(&file_a, &module_a), (&file_b, &module_b)]);
        // file_a: class definition name, file_b: Foo identifier
        assert_eq!(refs.len(), 2);
        assert!(refs.iter().any(|r| r.file == file_a));
        assert!(refs.iter().any(|r| r.file == file_b));
    }

    #[test]
    fn find_selector_references_in_message_sends() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("x bar\ny bar");

        let refs = find_selector_references("bar", [(&file, &module)]);
        assert_eq!(refs.len(), 2);
    }

    #[test]
    fn find_selector_references_in_destructure_value() {
        // The send on the right of `{a, b} :=` is a call site like any other.
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("{a, b} := x bar");

        let refs = find_selector_send_sites("bar", [(&file, &module)]);
        assert_eq!(refs.len(), 1);
    }

    #[test]
    fn find_selector_references_in_cascade_are_in_source_order() {
        // The cascade's messages are reported together by the walker, ahead of
        // the send nested in the first message's argument; the result is still
        // in source order.
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("t foo: (u bar); baz");

        let mut starts = Vec::new();
        for selector in ["foo:", "bar", "baz"] {
            let refs = find_selector_send_sites(selector, [(&file, &module)]);
            assert_eq!(refs.len(), 1, "{selector}");
            starts.push(refs[0].span.start());
        }
        assert!(starts.windows(2).all(|w| w[0] < w[1]), "{starts:?}");
    }

    #[test]
    fn find_selector_references_in_method_definition() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("Object subclass: Foo\n  bar => 1");

        let refs = find_selector_references("bar", [(&file, &module)]);
        // Should find method definition
        assert!(!refs.is_empty());
    }

    #[test]
    fn find_selector_references_cross_file() {
        let file_a = Utf8PathBuf::from("a.bt");
        let module_a = parse_source("Object subclass: Foo\n  bar => 1");

        let file_b = Utf8PathBuf::from("b.bt");
        let module_b = parse_source("x := Foo new\nx bar");

        let refs = find_selector_references("bar", [(&file_a, &module_a), (&file_b, &module_b)]);
        // file_a: method definition, file_b: message send
        assert_eq!(refs.len(), 2);
        assert!(refs.iter().any(|r| r.file == file_a));
        assert!(refs.iter().any(|r| r.file == file_b));
    }

    #[test]
    fn find_selector_references_keyword_message() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("x at: 1 put: 2\ny at: 3 put: 4");

        let refs = find_selector_references("at:put:", [(&file, &module)]);
        assert_eq!(refs.len(), 2);
    }

    #[test]
    fn find_selector_references_no_match() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("x bar");

        let refs = find_selector_references("baz", [(&file, &module)]);
        assert!(refs.is_empty());
    }

    #[test]
    fn find_class_references_in_method_bodies() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("Object subclass: Widget\n  make => Foo new");

        // Foo appears inside method body — should be found
        let refs = find_class_references("Foo", [(&file, &module)]);
        assert!(!refs.is_empty(), "Should find Foo in method body");
    }

    #[test]
    fn find_selector_references_in_method_bodies() {
        let file = Utf8PathBuf::from("test.bt");
        let module =
            parse_source("Object subclass: Widget\n  doWork: x => x bar\n  go => self bar");

        // "bar" appears as method send inside method bodies
        let refs = find_selector_references("bar", [(&file, &module)]);
        // Should find: 2 message sends in method bodies
        assert!(
            refs.len() >= 2,
            "Should find bar in method bodies, found {}",
            refs.len()
        );
    }

    // Find-references for protocol names.
    //
    // `find_class_references` now also walks `module.protocols`. Expression-site references were already covered
    // by `collect_class_refs` — the regression test below pins that behaviour.

    #[test]
    fn find_references_protocol_definition_name() {
        let file = Utf8PathBuf::from("protocols.bt");
        let module = parse_source("Protocol define: Printable\n  asString -> String\n");

        let refs = find_class_references("Printable", [(&file, &module)]);
        assert_eq!(refs.len(), 1, "definition site should be reported once");
        assert_eq!(refs[0].span, module.protocols[0].name.span);
    }

    #[test]
    fn find_references_protocol_name_in_method_body() {
        // Regression: expression-site references to a protocol name should
        // still be collected through the existing `collect_class_refs` walker.
        // We embed the reference inside a class method body because bare
        // `x := Printable ...` at the top level of a file with a preceding
        // protocol definition does not parse cleanly (parser state carryover).
        let file = Utf8PathBuf::from("use_protocol.bt");
        let module = parse_source(
            "Protocol define: Printable\n  asString -> String\n\n\
             Object subclass: Widget\n  show => Printable requiredMethods\n",
        );

        let refs = find_class_references("Printable", [(&file, &module)]);
        assert_eq!(refs.len(), 2, "expected 2 refs, got {refs:?}");
        // First: protocol definition.
        assert!(refs.iter().any(|r| r.span == module.protocols[0].name.span));
        // Second: ClassReference inside the `show` method body.
        let method_span = module.classes[0].methods[0].span;
        assert!(
            refs.iter().any(|r| {
                r.span.start() >= method_span.start() && r.span.end() <= method_span.end()
            }),
            "expected a method-body reference, got {refs:?}"
        );
    }

    #[test]
    fn find_references_protocol_cross_file() {
        let file_a = Utf8PathBuf::from("printable.bt");
        let module_a = parse_source("Protocol define: Printable\n  asString -> String\n");

        let file_b = Utf8PathBuf::from("logger.bt");
        let module_b = parse_source(
            "Actor subclass: Logger(T)\n  \
             log: msg :: Printable => self\n",
        );

        let refs = find_class_references("Printable", [(&file_a, &module_a), (&file_b, &module_b)]);
        // Expect: definition in file_a + annotation in file_b.
        assert_eq!(refs.len(), 2, "expected 2 refs, got {refs:?}");
        assert!(refs.iter().any(|r| r.file == file_a));
        assert!(refs.iter().any(|r| r.file == file_b));
    }

    // -----------------------------------------------------------------------
    // Parity with find_identifier_at_position — state /
    // method-signature type annotations must be reported as references so that
    // goto-definition and find-references see the same set of sites.
    // -----------------------------------------------------------------------

    #[test]
    fn find_references_protocol_in_state_type_annotation() {
        let file = Utf8PathBuf::from("widget.bt");
        let module = parse_source(
            "Protocol define: Printable\n  asString -> String\n\n\
             Actor subclass: Widget\n  state: label :: Printable = nil\n  \
             show => self.label\n",
        );

        let refs = find_class_references("Printable", [(&file, &module)]);
        // Expect: protocol definition + state type annotation reference.
        assert_eq!(refs.len(), 2, "expected 2 refs, got {refs:?}");
        assert!(refs.iter().any(|r| r.span == module.protocols[0].name.span));
        let state_ty_span = match &module.classes[0].state[0].type_annotation {
            Some(TypeAnnotation::Simple(id)) => id.span,
            other => panic!("expected Simple type annotation, got {other:?}"),
        };
        assert!(refs.iter().any(|r| r.span == state_ty_span));
    }

    #[test]
    fn find_references_protocol_in_method_parameter_type_annotation() {
        let file = Utf8PathBuf::from("renderer.bt");
        let module = parse_source(
            "Protocol define: Printable\n  asString -> String\n\n\
             Object subclass: Renderer\n  \
             render: x :: Printable => x asString\n",
        );

        let refs = find_class_references("Printable", [(&file, &module)]);
        // Expect: protocol definition + method parameter type annotation reference.
        assert_eq!(refs.len(), 2, "expected 2 refs, got {refs:?}");
        assert!(refs.iter().any(|r| r.span == module.protocols[0].name.span));
    }

    #[test]
    fn find_references_protocol_in_method_return_type() {
        let file = Utf8PathBuf::from("factory.bt");
        let module = parse_source(
            "Protocol define: Printable\n  asString -> String\n\n\
             Object subclass: Factory\n  \
             make -> Printable => Factory new\n",
        );

        let refs = find_class_references("Printable", [(&file, &module)]);
        // Expect: protocol definition + method return type reference.
        // (The `Factory` in the body is unrelated.)
        assert_eq!(refs.len(), 2, "expected 2 refs, got {refs:?}");
        assert!(refs.iter().any(|r| r.span == module.protocols[0].name.span));
    }

    #[test]
    fn find_references_protocol_in_protocol_method_signature() {
        let file = Utf8PathBuf::from("collection.bt");
        let module = parse_source(
            "Protocol define: Printable\n  asString -> String\n\n\
             Protocol define: Renderable\n  \
             printAll: items :: Printable -> Printable\n",
        );

        let refs = find_class_references("Printable", [(&file, &module)]);
        // Expect: Printable definition + parameter type + return type in Renderable.
        assert_eq!(refs.len(), 3, "expected 3 refs, got {refs:?}");
    }

    // -----------------------------------------------------------------------
    // Constructor patterns in match arms must report the class name
    // as a reference: `find_class_references` walks the
    // arm body, guard, and pattern, so `Result ok: v -> v` is
    // visible to find-references on `Result`.
    // -----------------------------------------------------------------------

    #[test]
    fn find_class_references_in_constructor_pattern() {
        let file = Utf8PathBuf::from("classify.bt");
        let module = parse_source(
            "Value subclass: Result\n  ok: v\n  error: e\n\n\
             Object subclass: Classifier\n  \
             classify: r => r match: [\n    \
             Result ok: v -> v;\n    \
             Result error: _ -> 0\n  ]\n",
        );

        let refs = find_class_references("Result", [(&file, &module)]);
        // Expect: class definition + two constructor pattern sites.
        // The method body does not reference `Result` as an expression.
        assert_eq!(refs.len(), 3, "expected 3 refs, got {refs:?}");
        // First ref is the class definition.
        assert!(refs.iter().any(|r| r.span == module.classes[0].name.span));
    }

    #[test]
    fn find_class_references_constructor_pattern_plus_expression() {
        let file = Utf8PathBuf::from("flow.bt");
        let module = parse_source(
            "Value subclass: Result\n  ok: v\n  error: e\n\n\
             Object subclass: Flow\n  \
             run => (Result ok: 1) match: [\n    \
             Result ok: v -> v;\n    \
             Result error: _ -> 0\n  ]\n",
        );

        let refs = find_class_references("Result", [(&file, &module)]);
        // Expect: class definition + expression-site `Result ok: 1`
        // + two constructor pattern sites.
        assert_eq!(refs.len(), 4, "expected 4 refs, got {refs:?}");
    }

    #[test]
    fn find_class_references_constructor_pattern_with_guard() {
        let file = Utf8PathBuf::from("guarded.bt");
        let module = parse_source(
            "Value subclass: Result\n  ok: v\n  error: e\n\n\
             Object subclass: Guarded\n  \
             run: r => r match: [\n    \
             Result ok: v when: v > 0 -> v;\n    \
             Result ok: _ -> 0;\n    \
             Result error: _ -> -1\n  ]\n",
        );

        let refs = find_class_references("Result", [(&file, &module)]);
        // Expect: class definition + three constructor pattern sites
        // (one with a guard, two without).
        assert_eq!(refs.len(), 4, "expected 4 refs, got {refs:?}");
    }

    // ----------------------------------------------------------------
    // Declaration-only helpers (declaration-merge support).
    // ----------------------------------------------------------------

    #[test]
    fn find_selector_declarations_returns_only_method_definitions() {
        let file = Utf8PathBuf::from("test.bt");
        // One method definition + two call sites for `bar`.
        let module = parse_source("Object subclass: Foo\n  bar => 1\nx bar\ny bar");

        let decls = find_selector_declarations("bar", [(&file, &module)]);
        let refs = find_selector_references("bar", [(&file, &module)]);

        assert_eq!(decls.len(), 1, "expected 1 declaration, got {decls:?}");
        // The full reference set is strictly larger (defs + sends).
        assert!(refs.len() > decls.len());
        // Every declaration site is also present in the full reference set.
        for d in &decls {
            assert!(refs.iter().any(|r| r.file == d.file && r.span == d.span));
        }
    }

    #[test]
    fn find_selector_declarations_cross_file_and_polymorphic() {
        let file_a = Utf8PathBuf::from("a.bt");
        let file_b = Utf8PathBuf::from("b.bt");
        // Two different classes both define `ping` — declaration helper must
        // surface both (declaration-merge for polymorphic selectors).
        let module_a = parse_source("Object subclass: Foo\n  ping => 1");
        let module_b = parse_source("Object subclass: Bar\n  ping => 2\nx ping");

        let decls =
            find_selector_declarations("ping", [(&file_a, &module_a), (&file_b, &module_b)]);
        assert_eq!(decls.len(), 2, "expected 2 declarations, got {decls:?}");
        assert!(decls.iter().any(|r| r.file == file_a));
        assert!(decls.iter().any(|r| r.file == file_b));
    }

    #[test]
    fn find_selector_declarations_includes_class_side_and_folded_extension() {
        let file = Utf8PathBuf::from("test.bt");
        // Instance-side def + class-side def + same-file `>>` def of the same
        // selector (folded into Foo, as the index does). All three are
        // declarations; the cross-file `Integer >> bar` (an ADR 0152 error,
        // left in `method_definitions`) is not (BT-5184).
        let mut module = parse_source(
            "Object subclass: Foo\n  bar => 1\n  class bar => 2\n\nFoo >> bar => 3\nInteger >> bar => 4",
        );
        let _ = beamtalk_core::compilation::fold_same_file_extensions(&mut module);
        assert_eq!(module.method_definitions.len(), 1);

        let decls = find_selector_declarations("bar", [(&file, &module)]);
        assert_eq!(decls.len(), 3, "expected 3 declarations, got {decls:?}");
        let refs = find_selector_references("bar", [(&file, &module)]);
        assert_eq!(refs.len(), 3, "expected 3 references, got {refs:?}");
    }

    #[test]
    fn find_selector_declarations_empty_for_unknown_selector() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("Object subclass: Foo\n  bar => 1");
        let decls = find_selector_declarations("baz", [(&file, &module)]);
        assert!(decls.is_empty());
    }

    #[test]
    fn find_class_declarations_returns_only_class_definition_name() {
        let file = Utf8PathBuf::from("test.bt");
        // One class def + two use sites of `Foo`.
        let module = parse_source("Object subclass: Foo\n  bar => 1\nx := Foo new\ny := Foo bar");

        let decls = find_class_declarations("Foo", [(&file, &module)]);
        let refs = find_class_references("Foo", [(&file, &module)]);

        assert_eq!(decls.len(), 1, "expected 1 declaration, got {decls:?}");
        assert!(refs.len() > decls.len());
        for d in &decls {
            assert!(refs.iter().any(|r| r.file == d.file && r.span == d.span));
        }
    }

    #[test]
    fn find_class_declarations_does_not_match_superclass_or_annotation() {
        let file = Utf8PathBuf::from("test.bt");
        // `Base` appears as superclass and in an annotation but is *not*
        // declared in this file — the helper must return 0.
        let module = parse_source(
            "Object subclass: Child of: Base\n  state: b :: Base = nil\n  use: b => b",
        );
        let decls = find_class_declarations("Base", [(&file, &module)]);
        assert!(decls.is_empty(), "expected 0 declarations, got {decls:?}");
    }

    #[test]
    fn find_class_declarations_includes_protocol_definitions() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("Protocol define: Printable\n  printOn: aStream");
        let decls = find_class_declarations("Printable", [(&file, &module)]);
        assert_eq!(decls.len(), 1, "expected 1 protocol declaration");
    }

    // ---- ADR 0108 Phase 8: find-references for type aliases ----

    #[test]
    fn find_references_alias_definition_name() {
        let file = Utf8PathBuf::from("aliases.bt");
        let module = parse_source("type RestartStrategy = #temporary | #transient | #permanent\n");

        let refs = find_class_references("RestartStrategy", [(&file, &module)]);
        assert_eq!(refs.len(), 1, "definition site should be reported once");
        assert_eq!(refs[0].span, module.type_aliases[0].name.span);
    }

    #[test]
    fn find_references_alias_in_annotation_site() {
        let file = Utf8PathBuf::from("supervisor.bt");
        let module = parse_source(
            "type RestartStrategy = #temporary | #transient | #permanent\n\n\
             Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n",
        );

        let refs = find_class_references("RestartStrategy", [(&file, &module)]);
        // Expect: declaration name + the `policy :: RestartStrategy` parameter
        // annotation.
        assert_eq!(refs.len(), 2, "expected 2 refs, got {refs:?}");
        assert!(
            refs.iter()
                .any(|r| r.span == module.type_aliases[0].name.span)
        );
        let param_type_span = module.classes[0].methods[0].parameters[0]
            .type_annotation
            .as_ref()
            .unwrap()
            .span();
        assert!(
            refs.iter().any(|r| r.span == param_type_span),
            "expected the parameter annotation site, got {refs:?}"
        );
    }

    #[test]
    fn find_references_alias_referenced_inside_another_alias_rhs() {
        // `type B = A | #z` referencing alias `A` — the transitive-edge case
        // ADR 0108 calls out for the hot-reload trigger and that
        // find-references must also see (a redefinition of `A` alone must
        // still be discoverable as affecting `B`'s declaration site).
        let file = Utf8PathBuf::from("aliases.bt");
        let module = parse_source("type A = Integer | Symbol\ntype B = A | #z\n");

        let refs = find_class_references("A", [(&file, &module)]);
        assert_eq!(refs.len(), 2, "expected 2 refs, got {refs:?}");
        assert!(
            refs.iter()
                .any(|r| r.span == module.type_aliases[0].name.span)
        );
    }

    #[test]
    fn find_references_alias_cross_file() {
        let file_a = Utf8PathBuf::from("RestartStrategy.bt");
        let module_a =
            parse_source("type RestartStrategy = #temporary | #transient | #permanent\n");

        let file_b = Utf8PathBuf::from("supervisor.bt");
        let module_b = parse_source(
            "Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n",
        );

        let refs = find_class_references(
            "RestartStrategy",
            [(&file_a, &module_a), (&file_b, &module_b)],
        );
        assert_eq!(
            refs.len(),
            2,
            "expected 2 refs across both files, got {refs:?}"
        );
        assert!(refs.iter().any(|r| r.file == file_a));
        assert!(refs.iter().any(|r| r.file == file_b));
    }

    #[test]
    fn find_class_declarations_includes_alias_definitions() {
        let file = Utf8PathBuf::from("aliases.bt");
        let module = parse_source("type RestartStrategy = #temporary | #transient | #permanent\n");
        let decls = find_class_declarations("RestartStrategy", [(&file, &module)]);
        assert_eq!(decls.len(), 1, "expected 1 alias declaration");
        assert_eq!(decls[0].span, module.type_aliases[0].name.span);
    }
}

#[cfg(test)]
mod uses_clause_tests {
    use super::*;
    use crate::queries::parse_source;

    /// BT-5188: `excluding:` / `overriding:` entries are references to the
    /// selector they name.
    #[test]
    fn selector_references_include_uses_clause_entries() {
        let source =
            "Object subclass: Foo\n  uses: Greets excluding: #(#greet) overriding: #(#greet)\n";
        let module = parse_source(source);
        let path = Utf8PathBuf::from("/p/Foo.bt");
        let refs = find_selector_references("greet", [(&path, &module)]);
        let texts: Vec<&str> = refs
            .iter()
            .map(|l| &source[l.span.start() as usize..l.span.end() as usize])
            .collect();
        assert_eq!(texts, ["greet", "greet"], "the selector text, without `#`");
    }
}
