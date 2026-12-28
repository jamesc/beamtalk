// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Definition provider for the language service.
//!
//! **DDD Context:** Language Service
//!
//! This domain service implements the `DefinitionProvider` from the DDD model.
//! It locates symbol definitions for go-to-definition requests, supporting
//! both single-file and cross-file lookups via `ProjectIndex`.
//!
//! # Design
//!
//! Definition resolution follows a priority order:
//! 1. Local variable assignment in the current file (first assignment heuristic)
//! 2. Class definition in any indexed file (via `ProjectIndex`)
//!
//! # Performance
//!
//! Must respond in <100ms for typical project sizes.
//!
//! # References
//!
//! - DDD model: `docs/beamtalk-ddd-model.md` (Language Service Context)
//! - ADR 0024: Static-First, Live-Augmented IDE Tooling
//! - LSP specification: Language Server Protocol textDocument/definition

use crate::queries::cursor_context::find_class_context;
use crate::{Location, ProjectIndex};
use beamtalk_core::actor_send_forms::message_named_to_self;
use beamtalk_core::ast::normalize::canonical_operand;
use beamtalk_core::ast::{Expression, MessageSelector, MethodDefinition, Module};
use beamtalk_core::ast_walker::{CursorBound, children_in_source_order};
use beamtalk_core::semantic_analysis::type_checker::{NativeTypeRegistry, TypeMap};
use beamtalk_core::semantic_analysis::{ClassHierarchy, InferredType, infer_types};
use beamtalk_core::source_analysis::Span;
use camino::Utf8PathBuf;
use ecow::EcoString;
use std::collections::{HashMap, HashSet};

/// Find the definition of a variable by name within a module (first assignment heuristic).
///
/// Walks the AST looking for the first `Assignment` where the target identifier
/// matches `name`. Returns the span of the target identifier if found.
#[must_use]
pub fn find_definition_in_module(module: &Module, name: &str) -> Option<Span> {
    for stmt in &module.expressions {
        if let Some(span) = find_definition_in_expr(&stmt.expression, name) {
            return Some(span);
        }
    }
    None
}

/// Find the definition of a symbol, searching across all indexed files.
///
/// Resolution order:
/// 1. Local variable assignment in `current_file`
/// 2. Class definition matching the identifier name in any indexed file
/// 3. Protocol definition matching the identifier name in any indexed file —
///    but *only* when the hierarchy marks the name as a synthetic protocol
///    class entry. This prevents a preindexed real class (from
///    `with_stdlib` / `with_project_index`) from being shadowed by an open
///    protocol with the same name when the real class source file isn't
///    present in `files`.
///
/// The `files` parameter provides access to parsed modules for all indexed files.
#[must_use]
pub fn find_definition_cross_file<'a>(
    name: &str,
    current_file: &Utf8PathBuf,
    current_module: &Module,
    project_index: &ProjectIndex,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Option<Location> {
    // 1. Local variable definition in current file
    if let Some(span) = find_definition_in_module(current_module, name) {
        return Some(Location::new(current_file.clone(), span));
    }

    // 2. Class or protocol definition in the project index, honouring the
    //    protocol/class shadowing rule.
    find_class_or_protocol_declaration(name, project_index, files)
}

/// Resolve the declaration site of a class or protocol `name`, applying the
/// protocol/class shadowing rule.
///
/// Protocol names are registered as synthetic class entries, so
/// [`ClassHierarchy::has_class`] returns true for both real classes and
/// protocols. We walk the indexed files once looking for a real class
/// declaration — that wins unconditionally. Otherwise, fall back to a protocol
/// match only when the hierarchy explicitly marks the name as a protocol class
/// ([`ClassHierarchy::is_protocol_class`]).
///
/// Built-in/stdlib classes can still have source files (e.g. `stdlib/src/*.bt`),
/// so we always search indexed files for a concrete declaration span.
///
/// Returns `None` when the name isn't known to the hierarchy, or when it *is*
/// known but no source span is available (a real class whose source file isn't
/// open — consistent with stdlib classes that have no indexed source).
///
/// This is the single source of truth for class/protocol declaration
/// resolution, shared by [`find_definition_cross_file`] (goto-definition) and
/// the language-service type-hierarchy path, so the two
/// agree on which declaration a name resolves to.
#[must_use]
pub fn find_class_or_protocol_declaration<'a>(
    name: &str,
    project_index: &ProjectIndex,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Option<Location> {
    if !project_index.hierarchy().has_class(name) {
        // ADR 0108 Phase 8: `name` isn't a class or protocol
        // (protocols are registered as synthetic class entries, so
        // `has_class` already covers both) — try the alias namespace next.
        // Type aliases are never registered into `ClassHierarchy` (they're
        // a peer namespace, collision-checked against it instead — see
        // `alias_registry.rs`'s module doc), so they need their own lookup
        // rather than falling out of the check above.
        return find_alias_declaration(name, project_index, files);
    }

    let mut protocol_match: Option<Location> = None;
    for (file_path, module) in files {
        for class in &module.classes {
            if class.name.name.as_str() == name {
                return Some(Location::new(file_path.clone(), class.name.span));
            }
        }
        if protocol_match.is_none() {
            for protocol in &module.protocols {
                if protocol.name.name.as_str() == name {
                    protocol_match = Some(Location::new(file_path.clone(), protocol.name.span));
                    break;
                }
            }
        }
    }

    // Only return the protocol fallback when the hierarchy definitively knows
    // this name as a protocol. Otherwise, the hierarchy entry refers to a real
    // class whose source isn't open; returning None keeps the behaviour
    // consistent with class-only lookup (stdlib classes with no open source
    // file already return None).
    protocol_match.filter(|_| project_index.hierarchy().is_protocol_class(name))
}

/// Resolve the declaration site of a type alias `name` (ADR 0108 Phase 8)
/// — the alias-namespace counterpart to the class/protocol lookup
/// in [`find_class_or_protocol_declaration`], which calls this as its
/// fallback when `name` isn't known to the [`ClassHierarchy`].
///
/// Gated on [`ProjectIndex::alias_registry`] rather than a hierarchy check
/// (aliases are never registered there), then walks indexed files for the
/// matching `TypeAliasDefinition`'s name span. Returns `None` when the name
/// isn't a known alias, or when it is but no indexed file's source is open
/// (consistent with the class/protocol lookup's stdlib-without-source
/// behaviour).
#[must_use]
fn find_alias_declaration<'a>(
    name: &str,
    project_index: &ProjectIndex,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Option<Location> {
    if !project_index.alias_registry().has_alias(name) {
        return None;
    }
    for (file_path, module) in files {
        for alias in &module.type_aliases {
            if alias.name.name.as_str() == name {
                return Some(Location::new(file_path.clone(), alias.name.span));
            }
        }
    }
    None
}

/// Find the definition of a method selector, searching across all indexed files.
///
/// Uses `ClassHierarchy` to determine which class defines the method, then
/// locates the `MethodDefinition` AST node in the defining file.
#[must_use]
pub fn find_method_definition_cross_file<'a>(
    selector: &str,
    project_index: &ProjectIndex,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Option<Location> {
    find_method_definition_cross_file_with_receiver(selector, None, project_index, files)
}

/// Receiver-derived context for selector definition resolution.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReceiverClassContext {
    pub class_name: EcoString,
    pub class_side: bool,
}

/// Receiver hint captured at a selector call site.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReceiverHint {
    ClassReference(EcoString),
    SelfReceiver,
    SuperReceiver,
    Expression(Span),
}

/// Selector lookup result including receiver hint for contextual resolution.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SelectorLookup {
    pub selector_name: EcoString,
    pub selector_span: Span,
    pub receiver_hint: ReceiverHint,
}

/// Find the definition of a method selector with optional receiver class context.
#[must_use]
pub fn find_method_definition_cross_file_with_receiver<'a>(
    selector: &str,
    receiver_context: Option<&ReceiverClassContext>,
    project_index: &ProjectIndex,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Option<Location> {
    // Find which class defines this selector via the merged hierarchy
    let hierarchy = project_index.hierarchy();
    let (defining_class, class_side) = receiver_context
        .and_then(|context| {
            find_defining_class_from_receiver(selector, context, hierarchy)
                .map(|class_name| (class_name, Some(context.class_side)))
        })
        .or_else(|| {
            find_defining_class(selector, hierarchy).map(|class_name| (class_name, None))
        })?;

    // ADR 0127 §12: a method flattened into `defining_class` by `uses:` is not
    // written in that class's file — jump to the protocol's provision instead
    // (`MethodInfo::origin`, stamped by `build_hierarchy_with_trait_origins`).
    // Provisions are instance-side only.
    let files: Vec<(&'a Utf8PathBuf, &'a Module)> = files.into_iter().collect();
    if class_side != Some(true) {
        let origin = hierarchy
            .find_method(defining_class.as_str(), selector)
            .and_then(|method| method.origin.clone());
        if let Some(protocol) = origin {
            for (file_path, module) in &files {
                if let Some(span) = find_protocol_provision_in_module(module, &protocol, selector) {
                    return Some(Location::new((*file_path).clone(), span));
                }
            }
        }
    }

    // Search files for the class definition containing this method
    for (file_path, module) in files {
        if let Some(span) = find_method_in_module(module, &defining_class, selector, class_side) {
            return Some(Location::new(file_path.clone(), span));
        }
    }

    None
}

/// Find the provided (`=>`-bodied) method `selector` of protocol `protocol` in
/// `module` (ADR 0127 §1).
fn find_protocol_provision_in_module(
    module: &Module,
    protocol: &str,
    selector: &str,
) -> Option<Span> {
    module
        .protocols
        .iter()
        .filter(|p| p.name.name == protocol)
        .flat_map(|p| p.provided_methods.iter())
        .find(|method| method.selector.name() == selector)
        .map(|method| method.span)
}

/// Find the definition of a method selector scoped to the MRO starting at
/// `receiver_class`, without the cross-class global-search fallback used by
/// [`find_method_definition_cross_file_with_receiver`].
///
/// This is the scoped lookup needed for "Go to Definition on a method header":
/// given the enclosing class's superclass, return the nearest
/// ancestor that defines the selector, or `None` if no ancestor does. The
/// global fallback present in the standard receiver-based lookup must be
/// disabled here, because it would otherwise navigate back to the current
/// class's own definition of the selector (or to an unrelated class that
/// happens to define the same name) — the exact opposite of "go to my
/// parent's method".
///
/// The walk visits `receiver_class` first and then its superclass chain.
/// Both class-body methods (`class.methods` / `class.class_methods`) and
/// Tonel-style standalone definitions (`module.method_definitions`) are
/// considered. Tonel-style definitions live on the module, not on the
/// `ClassDefinition`, so candidate spans are harvested by walking each
/// module's AST directly; the MRO walk itself still uses
/// [`ClassHierarchy::superclass_chain`] to produce the class ordering.
///
/// # Complexity
///
/// This is a single-pass implementation: each file is walked *at most once*
/// per request, regardless of MRO length. We first collect a workspace-wide
/// `HashMap<class_name, Location>` by walking every module's classes and
/// standalone method definitions, filtering to class names present in the
/// MRO and selectors matching `selector` on the given side. Then we iterate
/// the MRO in order and return the first class with a recorded candidate,
/// preserving the strict nearest-ancestor semantics.
///
/// Cost: `O(Σ(|module.classes| + |module.method_definitions|))` AST node
/// visits, plus `O(|MRO|)` for the final lookup walk. This replaces the
/// earlier `O(|MRO| × |files|)` implementation, which re-walked every file
/// for every MRO class.
#[must_use]
pub fn find_overridden_method_definition<'a>(
    selector: &str,
    receiver_class: &ReceiverClassContext,
    project_index: &ProjectIndex,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
) -> Option<Location> {
    let hierarchy = project_index.hierarchy();

    // MRO walk order: the receiver class itself, then its ancestors. The
    // initial capacity covers the typical hierarchy depth (receiver → a
    // handful of user ancestors → Object → ProtoObject) without forcing
    // an immediate reallocation when `extend` appends the superclass chain.
    let mut mro: Vec<EcoString> = Vec::with_capacity(8);
    mro.push(receiver_class.class_name.clone());
    mro.extend(hierarchy.superclass_chain(receiver_class.class_name.as_str()));

    // Build a lookup set of MRO class names so each module walk can cheaply
    // filter out unrelated classes without any per-class linear search.
    let mro_set: HashSet<&str> = mro.iter().map(EcoString::as_str).collect();

    // Single pass over files: for each module, walk its classes and
    // standalone method definitions exactly once, recording the first span
    // we see for each MRO class that defines `selector` on the right side.
    // Cross-file first-wins matches the previous behaviour — the earlier
    // implementation also returned the first file in iteration order that
    // contained the match.
    //
    // Common-case short-circuit: the MRO starts with the receiver class
    // itself, so if any file contributes a match for that class, it's
    // automatically the best possible answer and no later file can beat it.
    // Return early to avoid an unnecessary full-workspace scan in the
    // typical "immediate parent defines the method" case. This preserves
    // the early-exit behaviour a per-MRO-class re-walk would give, without
    // its cost for deep MRO chains.
    let nearest = receiver_class.class_name.as_str();
    let mut candidates: HashMap<EcoString, Location> = HashMap::new();
    for (file_path, module) in files {
        collect_method_definitions_in_module(
            module,
            file_path,
            &mro_set,
            selector,
            receiver_class.class_side,
            &mut candidates,
        );
        if let Some(location) = candidates.remove(nearest) {
            return Some(location);
        }
    }

    // Walk the rest of the MRO in nearest-first order. We already handled
    // `mro[0]` (the receiver class itself) inside the loop above, so skip
    // it here — if it's not in `candidates` by this point, no file ever
    // contributed it and there's nothing more to do for that entry.
    //
    // Strict MRO-only: if none of the remaining ancestors defines the
    // selector either, return None rather than falling back to any other
    // class. We use `remove` (not `get`) to move the Location out of the
    // map without a clone — each MRO entry is visited at most once.
    for class_name in mro.iter().skip(1) {
        if let Some(location) = candidates.remove(class_name) {
            return Some(location);
        }
    }
    None
}

/// Walk a single module once, collecting the first matching `(class, span)`
/// pair for every class name in `mro_set` that defines `selector` on the
/// given side.
///
/// Populates `candidates` with `class_name → Location` entries. Existing
/// entries are NOT overwritten (first-file-wins across the workspace).
/// This is the building block for [`find_overridden_method_definition`]'s
/// single-pass behaviour: the caller invokes it once per file and then
/// walks the MRO against the accumulated map.
fn collect_method_definitions_in_module(
    module: &Module,
    file_path: &Utf8PathBuf,
    mro_set: &HashSet<&str>,
    selector: &str,
    class_side: bool,
    candidates: &mut HashMap<EcoString, Location>,
) {
    // Inline class-body methods. For each matching class in the MRO set,
    // scan the correct side (instance vs class methods) and record the
    // first matching selector.
    for class in &module.classes {
        let class_name = class.name.name.as_str();
        if !mro_set.contains(class_name) {
            continue;
        }
        if candidates.contains_key(class_name) {
            continue;
        }
        let methods = if class_side {
            &class.class_methods
        } else {
            &class.methods
        };
        for method in methods {
            if method.selector.name() == selector {
                candidates.insert(
                    class.name.name.clone(),
                    Location::new(file_path.clone(), method.span),
                );
                break;
            }
        }
    }

    // Standalone (Tonel-style) method definitions: `Foo >> bar => ...`.
    // These are NOT attached to `class.methods`, so we look at them
    // separately. The existing `find_method_in_module` helper returns
    // `smd.span` (not `smd.method.span`); mirror that so navigation lands
    // in the same place it did before this optimization.
    for smd in &module.method_definitions {
        let class_name = smd.class_name.name.as_str();
        if !mro_set.contains(class_name) {
            continue;
        }
        if candidates.contains_key(class_name) {
            continue;
        }
        if smd.is_class_method != class_side {
            continue;
        }
        if smd.method.selector.name() == selector {
            candidates.insert(
                smd.class_name.name.clone(),
                Location::new(file_path.clone(), smd.span),
            );
        }
    }
}

/// Resolve the immediate superclass of the class enclosing `offset`, returning
/// a [`ReceiverClassContext`] suitable for passing to
/// [`find_overridden_method_definition`].
///
/// This powers "Go to Definition on a method header": when the
/// cursor is on the selector in a method definition header, the desired
/// navigation target is the overridden parent method. Callers detect the
/// header click separately (via `offset_in_method_header_selector`) and then
/// use this helper to produce a receiver context pointing at the enclosing
/// class's immediate superclass. [`find_overridden_method_definition`] then
/// walks the MRO from that superclass upward to locate the nearest ancestor
/// that defines the selector, matching standard override semantics.
///
/// Returns `None` when:
/// - The offset is not inside any method definition (top-level code), or
/// - The enclosing class has no superclass (e.g. `ProtoObject`).
///
/// The `class_side` flag in the returned context mirrors the enclosing
/// method's side (instance-side or class-side), so a class-side method header
/// click correctly resolves to the parent's class-side method.
#[must_use]
pub fn resolve_enclosing_superclass_context(
    module: &Module,
    offset: u32,
    hierarchy: &ClassHierarchy,
) -> Option<ReceiverClassContext> {
    find_class_context(module, offset, false)
        .superclass_name(hierarchy)
        .map(|(class_name, class_side)| ReceiverClassContext {
            class_name,
            class_side,
        })
}

/// Resolve receiver class context for a selector lookup at the given offset.
///
/// `native_types` (ADR 0075) lets a receiver whose type came from an
/// FFI call (e.g. `x := Erlang lists reverse: y`) resolve to its typed
/// return, so go-to-definition on `x someMethod` isn't left registry-blind.
/// `None` preserves the previous behaviour.
#[must_use]
pub fn resolve_receiver_class_context(
    module: &Module,
    offset: u32,
    selector_lookup: &SelectorLookup,
    hierarchy: &ClassHierarchy,
    native_types: Option<&NativeTypeRegistry>,
) -> Option<ReceiverClassContext> {
    resolve_receiver_class_context_with(module, offset, selector_lookup, hierarchy, |span| {
        receiver_class_of(&infer_types(module, hierarchy, native_types), span)
    })
}

/// [`resolve_receiver_class_context`] reading the registry-blind type map from
/// `type_map` (BT-6041), so repeated go-to-definition on a file does not re-run
/// the type pass. `type_map` runs only for an expression receiver, the one case
/// that needs inference.
pub(crate) fn resolve_receiver_class_context_with_type_map<'t>(
    module: &Module,
    offset: u32,
    selector_lookup: &SelectorLookup,
    hierarchy: &ClassHierarchy,
    type_map: impl FnOnce() -> &'t TypeMap,
) -> Option<ReceiverClassContext> {
    resolve_receiver_class_context_with(module, offset, selector_lookup, hierarchy, |span| {
        receiver_class_of(type_map(), span)
    })
}

/// The class `type_map` gives the expression at `span`, as a receiver context.
fn receiver_class_of(type_map: &TypeMap, span: Span) -> Option<ReceiverClassContext> {
    type_map
        .get(span)
        // A map shape (ADR 0147) resolves as its `Dictionary`.
        .and_then(InferredType::instance_class)
        .map(|(class_name, _)| ReceiverClassContext {
            class_name: class_name.clone(),
            class_side: false,
        })
}

/// The shared body of the two entry points above. `expression_class` runs
/// only for an expression receiver, the one case that needs inference
/// (BT-5080).
fn resolve_receiver_class_context_with(
    module: &Module,
    offset: u32,
    selector_lookup: &SelectorLookup,
    hierarchy: &ClassHierarchy,
    expression_class: impl FnOnce(Span) -> Option<ReceiverClassContext>,
) -> Option<ReceiverClassContext> {
    let class_context = find_class_context(module, offset, false);
    match &selector_lookup.receiver_hint {
        ReceiverHint::ClassReference(name) => Some(ReceiverClassContext {
            class_name: name.clone(),
            class_side: true,
        }),
        ReceiverHint::SelfReceiver => {
            class_context
                .self_class()
                .map(|(class_name, class_side)| ReceiverClassContext {
                    class_name,
                    class_side,
                })
        }
        ReceiverHint::SuperReceiver => {
            class_context
                .superclass_name(hierarchy)
                .map(|(class_name, class_side)| ReceiverClassContext {
                    class_name,
                    class_side,
                })
        }
        // Inference is the expensive step; only the expression-receiver case
        // needs it (BT-5080), so `self`/`super`/`ClassName` lookups skip it.
        ReceiverHint::Expression(span) => expression_class(*span),
    }
}

/// Find which class defines a given selector in the hierarchy.
///
/// Prefers user-defined classes over builtin/stdlib classes to ensure
/// go-to-definition navigates to user code when a selector is defined
/// in both user code and stdlib. Ambiguous matches are resolved deterministically
/// by scanning class names in lexical order.
fn find_defining_class(selector: &str, hierarchy: &ClassHierarchy) -> Option<EcoString> {
    let mut builtin_match = None;
    let mut class_names: Vec<&EcoString> = hierarchy.class_names().collect();
    class_names.sort_unstable_by(|a, b| a.as_str().cmp(b.as_str()));

    for class_name in class_names {
        for method in hierarchy.all_methods(class_name) {
            if method.selector == selector && method.defined_in == *class_name {
                if ClassHierarchy::is_builtin_class(class_name) {
                    // Remember but keep searching for user-defined match
                    if builtin_match.is_none() {
                        builtin_match = Some(class_name.clone());
                    }
                } else {
                    return Some(class_name.clone());
                }
            }
        }
    }

    builtin_match
}

fn find_defining_class_from_receiver(
    selector: &str,
    receiver_context: &ReceiverClassContext,
    hierarchy: &ClassHierarchy,
) -> Option<EcoString> {
    if receiver_context.class_side {
        hierarchy
            .find_class_method(receiver_context.class_name.as_str(), selector)
            .map(|method| method.defined_in.clone())
    } else {
        hierarchy
            .find_method(receiver_context.class_name.as_str(), selector)
            .map(|method| method.defined_in.clone())
    }
}

/// Find a method definition within a module, given the class name and selector.
fn find_method_in_module(
    module: &Module,
    class_name: &str,
    selector: &str,
    class_side: Option<bool>,
) -> Option<Span> {
    // Search class definitions
    for class in &module.classes {
        if class.name.name == class_name {
            if class_side != Some(true) {
                for method in &class.methods {
                    if method.selector.name() == selector {
                        return Some(method.span);
                    }
                }
            }
            if class_side != Some(false) {
                for method in &class.class_methods {
                    if method.selector.name() == selector {
                        return Some(method.span);
                    }
                }
            }
        }
    }
    // Search standalone method definitions (Tonel-style)
    for smd in &module.method_definitions {
        if smd.class_name.name == class_name
            && smd.method.selector.name() == selector
            && class_side.is_none_or(|expected| expected == smd.is_class_method)
        {
            return Some(smd.span);
        }
    }
    None
}

/// Find the selector at a given byte offset in an expression.
///
/// Returns the full selector name and the span of the selector keyword/operator
/// that the cursor is on.
pub fn find_selector_in_expr(expr: &Expression, offset: u32) -> Option<(EcoString, Span)> {
    find_selector_lookup_in_expr(expr, offset)
        .map(|lookup| (lookup.selector_name, lookup.selector_span))
}

/// Find selector lookup details at a given byte offset in an expression.
///
/// Returns a [`SelectorLookup`] containing:
/// - full selector name,
/// - selector span under the cursor, and
/// - receiver hint used for context-aware method resolution.
///
/// Unlike [`find_selector_in_expr`], this API keeps receiver metadata so
/// callers can resolve class-side/instance-side selector targets.
pub fn find_selector_lookup_in_expr(expr: &Expression, offset: u32) -> Option<SelectorLookup> {
    if !CursorBound::Within.contains(expr.span(), offset) {
        return None;
    }

    match expr {
        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            span,
            ..
        } => find_selector_lookup_in_message_send(receiver, selector, arguments, *span, offset),
        Expression::Cascade {
            receiver, messages, ..
        } => find_selector_lookup_in_cascade(receiver, messages, offset),
        _ => children_in_source_order(expr)
            .into_iter()
            .find_map(|child| find_selector_lookup_in_expr(child, offset)),
    }
}

fn find_selector_lookup_in_message_send(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
    message_span: Span,
    offset: u32,
) -> Option<SelectorLookup> {
    // Check receiver first
    if let Some(result) = find_selector_lookup_in_expr(receiver, offset) {
        return Some(result);
    }
    if let Some(result) = named_message_lookup(receiver, selector, arguments, offset) {
        return Some(result);
    }
    // Check arguments
    for arg in arguments {
        if let Some(result) = find_selector_lookup_in_expr(arg, offset) {
            return Some(result);
        }
    }
    // Check if cursor is on the selector itself
    if let Some((selector_name, selector_span)) = selector_span_contains(
        selector,
        offset,
        selector_span_for_message_send(receiver.span(), arguments, message_span),
    ) {
        return Some(SelectorLookup {
            selector_name,
            selector_span,
            receiver_hint: receiver_hint_for_expr(receiver),
        });
    }
    None
}

/// The cursor is on the symbol of `self watch: job then: #ended:reason:`
/// (ADR 0172 §3), which stands for a send of `ended:reason:` to `self`.
fn named_message_lookup(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
    offset: u32,
) -> Option<SelectorLookup> {
    let (name, span) = message_named_to_self(receiver, selector, arguments)?;
    CursorBound::Within
        .contains(span, offset)
        .then(|| SelectorLookup {
            selector_name: name.clone(),
            selector_span: span,
            receiver_hint: ReceiverHint::SelfReceiver,
        })
}

fn find_selector_lookup_in_cascade(
    receiver: &Expression,
    messages: &[beamtalk_core::ast::CascadeMessage],
    offset: u32,
) -> Option<SelectorLookup> {
    if let Some(result) = find_selector_lookup_in_expr(receiver, offset) {
        return Some(result);
    }
    for msg in messages {
        let shared = beamtalk_core::ast_walker::cascade_shared_receiver(receiver);
        if let Some(result) = named_message_lookup(shared, &msg.selector, &msg.arguments, offset) {
            return Some(result);
        }
        // Check arguments
        for arg in &msg.arguments {
            if let Some(result) = find_selector_lookup_in_expr(arg, offset) {
                return Some(result);
            }
        }
        // Check cascade message selector
        if let Some((selector_name, selector_span)) = selector_span_contains(
            &msg.selector,
            offset,
            selector_span_for_cascade_message(&msg.arguments, msg.span),
        ) {
            return Some(SelectorLookup {
                selector_name,
                selector_span,
                receiver_hint: receiver_hint_for_expr(receiver),
            });
        }
    }
    None
}

fn receiver_hint_for_expr(receiver: &Expression) -> ReceiverHint {
    // The receiver as analysis sees it (BT-4237): `(self) foo` goes to the
    // same definition as `self foo`, and an expression receiver's span is
    // that node's, which the (operand-normalised) type map has an entry for.
    let receiver = canonical_operand(receiver);
    match receiver {
        Expression::ClassReference { name, .. } => ReceiverHint::ClassReference(name.name.clone()),
        expr if expr.is_self() => ReceiverHint::SelfReceiver,
        Expression::Super(_) => ReceiverHint::SuperReceiver,
        _ => ReceiverHint::Expression(receiver.span()),
    }
}

fn selector_span_for_message_send(
    receiver_span: Span,
    arguments: &[Expression],
    message_span: Span,
) -> Span {
    let start = receiver_span.end();
    let end = arguments
        .first()
        .map_or(message_span.end(), |arg| arg.span().start());
    Span::new(start, end)
}

fn selector_span_for_cascade_message(arguments: &[Expression], message_span: Span) -> Span {
    let end = arguments
        .first()
        .map_or(message_span.end(), |arg| arg.span().start());
    Span::new(message_span.start(), end)
}

/// Check if cursor offset is within a selector's span, returning full name + span.
fn selector_span_contains(
    selector: &MessageSelector,
    offset: u32,
    computed_span: Span,
) -> Option<(EcoString, Span)> {
    match selector {
        MessageSelector::Unary(_) | MessageSelector::Binary(_) => (offset >= computed_span.start()
            && offset < computed_span.end())
        .then(|| (selector.name(), computed_span)),
        MessageSelector::Keyword(parts) => {
            // Each keyword part has its own span
            let full_name = selector.name();
            for part in parts {
                if offset >= part.span.start() && offset < part.span.end() {
                    return Some((full_name, part.span));
                }
            }
            None
        }
    }
}

/// Info about a native delegate method's backing module.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NativeDelegateInfo {
    /// The backing Erlang module name (e.g., `beamtalk_subprocess`).
    pub backing_module: EcoString,
    /// The delegate method's selector name (e.g., `writeLine:`, `readLine`,
    /// `open:args:`). For an actor's instance method it names the message the
    /// backing module's `handle_call` takes; for any other method only its
    /// first keyword names code, as [`Self::target`] says.
    pub selector: EcoString,
    /// The Erlang code in the backing module that the method runs.
    pub target: NativeDelegateTarget,
}

/// What a `self delegate` method runs in its backing module.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum NativeDelegateTarget {
    /// An actor's instance method: a message to the backing `gen_server`.
    HandleCallClause,
    /// Any other method: a call of this exported function (ADR 0101), with the
    /// receiver as the first argument on the instance side.
    Function { name: EcoString, arity: usize },
}

impl NativeDelegateInfo {
    /// The delegate `method` of `class_name`, whose backing module is
    /// `backing_module`.
    fn of(
        class_name: &str,
        backing_module: &EcoString,
        method: &MethodDefinition,
        class_side: bool,
        hierarchy: &ClassHierarchy,
    ) -> Self {
        let target = if !class_side && hierarchy.is_actor_subclass(class_name) {
            NativeDelegateTarget::HandleCallClause
        } else {
            NativeDelegateTarget::Function {
                name: method.selector.leading_word().into(),
                arity: method.parameters.len() + usize::from(!class_side),
            }
        };
        Self {
            backing_module: backing_module.clone(),
            selector: method.selector.name(),
            target,
        }
    }
}

/// Check if a location from `goto_definition` points to a self-delegate method
/// in a native class. If so, returns the backing module name and what the
/// method runs there. `hierarchy` tells an actor from any other class.
///
/// This is used by the LSP to redirect navigation from the `.bt` method stub
/// to the backing `.erl` implementation file (ADR 0056).
#[must_use]
pub fn check_native_delegate<'a>(
    location: &Location,
    files: impl IntoIterator<Item = (&'a Utf8PathBuf, &'a Module)>,
    hierarchy: &ClassHierarchy,
) -> Option<NativeDelegateInfo> {
    let is_delegate =
        |method: &MethodDefinition| method.span == location.span && method.is_self_delegate();
    for (file_path, module) in files {
        if *file_path != location.file {
            continue;
        }
        // Check inline class methods
        for class in &module.classes {
            let Some(backing) = &class.backing_module else {
                continue;
            };
            let instance = class.methods.iter().map(|m| (m, false));
            let class_side = class.class_methods.iter().map(|m| (m, true));
            if let Some((method, class_side)) =
                instance.chain(class_side).find(|(m, _)| is_delegate(m))
            {
                return Some(NativeDelegateInfo::of(
                    &class.name.name,
                    &backing.name,
                    method,
                    class_side,
                    hierarchy,
                ));
            }
        }
        // Check Tonel-style standalone method definitions (e.g., `MyNative >> sel => self delegate`)
        for smd in &module.method_definitions {
            if !is_delegate(&smd.method) {
                continue;
            }
            // Find the backing module from the class definition in this file
            for class in &module.classes {
                if class.name.name == smd.class_name.name
                    && let Some(backing) = &class.backing_module
                {
                    return Some(NativeDelegateInfo::of(
                        &class.name.name,
                        &backing.name,
                        &smd.method,
                        smd.is_class_method,
                        hierarchy,
                    ));
                }
            }
        }
    }
    None
}

/// The text of an Erlang source file, which is UTF-8 or else Latin-1 (where
/// every byte is its code point).
#[must_use]
pub fn erlang_source_text(bytes: Vec<u8>) -> String {
    String::from_utf8(bytes)
        .unwrap_or_else(|e| e.into_bytes().into_iter().map(char::from).collect())
}

/// The 1-based line in `content`, the backing module's text, where the code of
/// `delegate` starts, or `None` if it is not found.
#[must_use]
pub fn native_delegate_line(content: &str, delegate: &NativeDelegateInfo) -> Option<u32> {
    match &delegate.target {
        NativeDelegateTarget::HandleCallClause => {
            handle_call_clause_line(content, &delegate.selector)
        }
        NativeDelegateTarget::Function { name, arity } => function_line(content, name, *arity),
    }
}

/// The 1-based line of the first clause of the function `name/arity`: a line
/// that starts with its head, at column 1, outside a triple-quoted string.
///
/// Pinned with the runtime's `beamtalk_native_function:function/3` to
/// `runtime/apps/beamtalk_workspace/test/fixtures/native_function_line_corpus.json`.
#[must_use]
pub fn function_line(content: &str, name: &str, arity: usize) -> Option<u32> {
    let mut offset = 0;
    let mut in_text_block = false;
    for (line, number) in content.split_inclusive('\n').zip(1u32..) {
        // A triple-quoted string opens at the end of a line and closes at the
        // start of one.
        if in_text_block || opens_text_block(line) {
            in_text_block = !in_text_block || !line.trim_start().starts_with(r#"""""#);
            offset += line.len();
            continue;
        }
        let head = line.strip_prefix(name).or_else(|| {
            line.strip_prefix('\'')?
                .strip_prefix(name)?
                .strip_prefix('\'')
        });
        if let Some(rest) = head
            && rest.starts_with('(')
            && argument_count(&content[offset + line.len() - rest.len() + 1..]) == Some(arity)
        {
            return Some(number);
        }
        offset += line.len();
    }
    None
}

/// Whether the Erlang `line` opens a triple-quoted string: it ends with three
/// quotes that are not part of a comment.
fn opens_text_block(line: &str) -> bool {
    let line = line.trim_end();
    if !line.ends_with(r#"""""#) {
        return false;
    }
    let mut chars = line.chars();
    let mut quote = None;
    while let Some(c) = chars.next() {
        match (quote, c) {
            (None, '%') => return false,
            // A character literal, one character more when it is an escape.
            (None, '$') => {
                let _ = chars
                    .next()
                    .filter(|&c| c == '\\')
                    .and_then(|_| chars.next());
            }
            (None, '"' | '\'') => quote = Some(c),
            (Some(_), '\\') => {
                chars.next();
            }
            (Some(open), _) if c == open => quote = None,
            _ => {}
        }
    }
    true
}

/// The number of arguments in `text`, which follows the `(` of an Erlang
/// function head. `None` if the `)` is not there.
fn argument_count(text: &str) -> Option<usize> {
    let mut chars = text.chars().peekable();
    let mut depth = 0usize;
    let mut commas = 0usize;
    let mut empty = true;
    while let Some(c) = chars.next() {
        match c {
            ')' if depth == 0 => return Some(if empty { 0 } else { commas + 1 }),
            '%' => {
                chars.by_ref().find(|&c| c == '\n');
                continue;
            }
            c if c.is_whitespace() => continue,
            ',' if depth == 0 => commas += 1,
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth = depth.saturating_sub(1),
            '<' if chars.next_if_eq(&'<').is_some() => depth += 1,
            '>' if chars.next_if_eq(&'>').is_some() => depth = depth.saturating_sub(1),
            '"' | '\'' => {
                while let Some(inside) = chars.next() {
                    if inside == '\\' {
                        chars.next();
                    } else if inside == c {
                        break;
                    }
                }
            }
            // A character literal: `$)`, `$\n`.
            '$' => {
                chars.next_if_eq(&'\\');
                chars.next();
            }
            _ => {}
        }
        empty = false;
    }
    None
}

/// Extracts the concrete `handle_call` selector from a single line of Erlang
/// source, or `None` if the line is not a `handle_call` clause head with a
/// concrete selector.
///
/// This is the Rust mirror of the runtime's
/// `beamtalk_repl_ops_browse_native:clause_selector/1`. Both implementations are pinned
/// to the shared conformance corpus at
/// `runtime/apps/beamtalk_workspace/test/fixtures/handle_call_clause_corpus.json`
/// so the LSP's go-to-implementation and the System Browser's
/// native-source jump resolve the same clause for the same selector.
///
/// It mirrors the Erlang regex
/// `^\s*handle_call\(\{\s*'?([a-z][A-Za-z0-9_:]*)'?\s*,` exactly:
///
/// - anchored to line start after optional indentation (a mid-line
///   `handle_call(` in a comment or assignment is not a clause head),
/// - the first message-tuple element must be a *concrete* selector — a quoted
///   atom (`'writeLine:'`) or a bare lowercase-initial atom (`readLine`),
/// - generic clauses that bind a variable (`{Selector, …}`, uppercase-initial)
///   or a catch-all (`handle_call(Msg, …)`, no opening brace) match nothing and
///   are skipped.
///
/// As in the Erlang regex, the opening and closing quotes are independently
/// optional, so the match does not require them to balance.
#[must_use]
pub fn clause_selector(line: &str) -> Option<&str> {
    // ^\s* — the whitespace class is PCRE non-Unicode `\s` minus `\n`: callers
    // (`handle_call_clause_line`) pre-split on `\n`, so no line reaching here can
    // begin with one. The remaining members (space, tab, CR, VT, FF) match `\s`.
    let rest = line.trim_start_matches([' ', '\t', '\r', '\u{0b}', '\u{0c}']);
    // handle_call(
    let rest = rest.strip_prefix("handle_call(")?;
    // {
    let rest = rest.strip_prefix('{')?;
    // \s*
    let rest = rest.trim_start_matches([' ', '\t', '\r', '\u{0b}', '\u{0c}']);
    // '?  (optional opening quote)
    let rest = rest.strip_prefix('\'').unwrap_or(rest);
    // [a-z][A-Za-z0-9_:]*
    let mut chars = rest.char_indices();
    match chars.next() {
        Some((_, c)) if c.is_ascii_lowercase() => {}
        _ => return None,
    }
    let mut end = rest.len();
    for (idx, c) in chars {
        if c.is_ascii_alphanumeric() || c == '_' || c == ':' {
            continue;
        }
        end = idx;
        break;
    }
    let selector = &rest[..end];
    let after = &rest[end..];
    // '?\s*,  — optional closing quote, optional whitespace, then a comma.
    let after = after.strip_prefix('\'').unwrap_or(after);
    let after = after.trim_start_matches([' ', '\t', '\r', '\u{0b}', '\u{0c}']);
    if after.starts_with(',') {
        Some(selector)
    } else {
        None
    }
}

/// Resolves the 1-based line number of the `handle_call` clause for `selector`
/// in the backing module's `.erl` `content`, or `None` if no clause matches
/// (e.g. a delegate that replies from `handle_info`, or source unavailable).
///
/// Scans line-by-line via [`clause_selector`], mirroring the runtime's
/// `beamtalk_repl_ops_browse_native:handle_call_clause_lines/1` +
/// `selected_clause/2`. The first matching clause wins (clause order is dispatch
/// order in Erlang).
#[must_use]
pub fn handle_call_clause_line(content: &str, selector: &str) -> Option<u32> {
    content
        .split('\n')
        .zip(1u32..)
        .find_map(|(line, n)| (clause_selector(line) == Some(selector)).then_some(n))
}

/// Info about an Erlang FFI call site for goto-definition.
///
/// Returned when the cursor is on the selector of an `Erlang <module> <function>:` call,
/// so the LSP can redirect navigation to the backing `.erl` source file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FfiCallInfo {
    /// The Erlang module name (e.g., `lists`, `beamtalk_runtime`).
    pub module_name: EcoString,
    /// The Erlang function name (e.g., `reverse`).
    pub function_name: EcoString,
    /// Erlang arity of the function.
    pub arity: u8,
    /// Source line number (1-based) of the function definition in the `.erl` file.
    ///
    /// Populated from `FunctionSignature::line` when the registry is available.
    /// `None` if the registry has no line info or the function isn't found.
    pub line: Option<u32>,
}

/// Check if the cursor offset is on the selector of an Erlang FFI call.
///
/// Detects the pattern `Erlang <module> <function>:` where `<module>` is a
/// unary message to the `Erlang` class reference and `<function>:` is the
/// outer selector. Returns the module and function names for `.erl` lookup.
#[must_use]
pub fn check_ffi_call(module: &Module, offset: u32) -> Option<FfiCallInfo> {
    // Check top-level expressions
    for stmt in &module.expressions {
        if let Some(info) = find_ffi_call_in_expr(&stmt.expression, offset) {
            return Some(info);
        }
    }
    // Check class method bodies
    for class in &module.classes {
        for method in class.methods.iter().chain(class.class_methods.iter()) {
            for stmt in &method.body {
                if let Some(info) = find_ffi_call_in_expr(&stmt.expression, offset) {
                    return Some(info);
                }
            }
        }
    }
    // Check standalone method bodies
    for smd in &module.method_definitions {
        for stmt in &smd.method.body {
            if let Some(info) = find_ffi_call_in_expr(&stmt.expression, offset) {
                return Some(info);
            }
        }
    }
    None
}

/// Recursively search for an FFI call pattern at the given offset.
fn find_ffi_call_in_expr(expr: &Expression, offset: u32) -> Option<FfiCallInfo> {
    let span = expr.span();
    if !CursorBound::Within.contains(span, offset) {
        return None;
    }

    // Look inside the receiver and arguments first, so a nested FFI call wins;
    // then, for a send, check whether the cursor is on this send's own FFI
    // selector or module name.
    children_in_source_order(expr)
        .into_iter()
        .find_map(|child| find_ffi_call_in_expr(child, offset))
        .or_else(|| match expr {
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                ..
            } => check_ffi_message_send(receiver, selector, arguments, span, offset),
            _ => None,
        })
}

/// Check if a `MessageSend` is an FFI call with the cursor on the selector or module name.
///
/// Handles two patterns:
/// - Cursor on `reverse:` in `Erlang lists reverse: x` → returns module + function
/// - Cursor on `lists` in `Erlang lists` → returns module only
fn check_ffi_message_send(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
    send_span: Span,
    offset: u32,
) -> Option<FfiCallInfo> {
    // Pattern 1: receiver is `Erlang <module>`, cursor is on the outer selector.
    // Use selector_span_contains for proper multi-keyword hit testing (e.g.,
    // `seq: 1 to: 10` — cursor on either `seq:` or `to:` should navigate).
    if let Expression::MessageSend {
        receiver: inner_receiver,
        selector: MessageSelector::Unary(module_name_str),
        ..
    } = receiver
        && let Expression::ClassReference { name, .. } = inner_receiver.as_ref()
        && name.name == "Erlang"
    {
        let computed_span = selector_span_for_message_send(receiver.span(), arguments, send_span);
        if selector_span_contains(selector, offset, computed_span).is_some() {
            let selector_name = selector.name();
            let function_name = selector_name
                .split(':')
                .next()
                .unwrap_or(selector_name.as_str());
            let arity = u8::try_from(arguments.len()).unwrap_or(u8::MAX);
            return Some(FfiCallInfo {
                module_name: module_name_str.clone(),
                function_name: EcoString::from(function_name),
                arity,
                line: None, // Populated by language service from registry
            });
        }
    }

    // Pattern 2: receiver is `Erlang`, cursor is on the module name
    if let Expression::ClassReference { name, .. } = receiver
        && name.name == "Erlang"
        && let MessageSelector::Unary(module_name_str) = selector
    {
        let sel_start = receiver.span().end();
        let sel_end = send_span.end();
        if offset >= sel_start && offset < sel_end {
            return Some(FfiCallInfo {
                module_name: module_name_str.clone(),
                function_name: EcoString::new(),
                arity: 0,
                line: None, // Module-level navigation, no specific function
            });
        }
    }

    None
}

/// Recursively search for a variable definition (first assignment) in an expression.
fn find_definition_in_expr(expr: &Expression, name: &str) -> Option<Span> {
    match expr {
        Expression::Assignment { target, .. } => {
            if let Expression::Identifier(ident) = target.as_ref()
                && ident.name == name
            {
                return Some(ident.span);
            }
            None
        }
        Expression::Block(block) => block
            .body
            .iter()
            .find_map(|s| find_definition_in_expr(&s.expression, name)),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::queries::parse_source;
    use beamtalk_core::semantic_analysis::ClassHierarchy;

    #[test]
    fn selector_lookup_cursor_at_end_of_selector_is_not_on_it() {
        // Go-to-definition uses the `Within` rule: the offset just past the last
        // character of the send is not on the selector; its last character is.
        let module = parse_source("x size\ny := 1");
        let send = &module.expressions[0].expression;
        assert!(find_selector_lookup_in_expr(send, 5).is_some());
        assert!(find_selector_lookup_in_expr(send, 6).is_none());
    }

    #[test]
    fn selector_lookup_descends_into_list_literal_elements() {
        let module = parse_source("#(1, x size)");
        let offset = u32::try_from("#(1, x ".len()).unwrap();
        let lookup = find_selector_lookup_in_expr(&module.expressions[0].expression, offset)
            .expect("`size` inside a list literal");
        assert_eq!(lookup.selector_name.as_str(), "size");
    }

    #[test]
    fn find_definition_variable_assignment() {
        let module = parse_source("x := 42\ny := x");
        let span = find_definition_in_module(&module, "x");
        assert!(span.is_some());
        assert_eq!(span.unwrap().start(), 0);
    }

    #[test]
    fn find_definition_not_found() {
        let module = parse_source("x := 42");
        let span = find_definition_in_module(&module, "y");
        assert!(span.is_none());
    }

    #[test]
    fn find_definition_in_block() {
        let module = parse_source("[x := 42]");
        let span = find_definition_in_module(&module, "x");
        assert!(span.is_some());
    }

    #[test]
    fn cross_file_local_variable_preferred() {
        let file_a = Utf8PathBuf::from("a.bt");
        let module_a = parse_source("x := 42\ny := x");
        let index = ProjectIndex::new();

        let loc =
            find_definition_cross_file("x", &file_a, &module_a, &index, [(&file_a, &module_a)]);
        assert!(loc.is_some());
        let loc = loc.unwrap();
        assert_eq!(loc.file, file_a);
    }

    #[test]
    fn cross_file_class_definition() {
        let file_a = Utf8PathBuf::from("a.bt");
        let module_a = parse_source("Object subclass: Foo\n  bar => 1");
        let hierarchy_a = ClassHierarchy::build(&module_a).0;

        let file_b = Utf8PathBuf::from("b.bt");
        let module_b = parse_source("x := Foo new");

        let mut index = ProjectIndex::new();
        index.update_file(file_a.clone(), &hierarchy_a);

        let loc = find_definition_cross_file(
            "Foo",
            &file_b,
            &module_b,
            &index,
            [(&file_a, &module_a), (&file_b, &module_b)],
        );
        assert!(loc.is_some());
        let loc = loc.unwrap();
        assert_eq!(loc.file, file_a);
    }

    #[test]
    fn cross_file_stdlib_class() {
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source("x := Integer new");
        let index = ProjectIndex::new();

        // Integer is a built-in, not defined in any file — so no location
        let loc = find_definition_cross_file("Integer", &file, &module, &index, [(&file, &module)]);
        assert!(loc.is_none());
    }

    #[test]
    fn cross_file_stdlib_class_with_source_loaded() {
        let file_collection = Utf8PathBuf::from("stdlib/src/collection.bt");
        let module_collection = parse_source("abstract Object subclass: Collection");
        let hierarchy_collection = ClassHierarchy::build(&module_collection).0;

        let file_set = Utf8PathBuf::from("stdlib/src/set.bt");
        let module_set = parse_source("sealed Collection subclass: Set");
        let hierarchy_set = ClassHierarchy::build(&module_set).0;

        let mut index = ProjectIndex::new();
        index.update_file(file_collection.clone(), &hierarchy_collection);
        index.update_file(file_set.clone(), &hierarchy_set);

        let loc = find_definition_cross_file(
            "Collection",
            &file_set,
            &module_set,
            &index,
            [
                (&file_collection, &module_collection),
                (&file_set, &module_set),
            ],
        );

        assert!(loc.is_some());
        let loc = loc.unwrap();
        assert_eq!(loc.file, file_collection);
    }

    #[test]
    fn cross_file_method_definition() {
        let file_a = Utf8PathBuf::from("a.bt");
        let module_a = parse_source("Object subclass: Foo\n  bar => 1\n  baz: x => x + 1");
        let hierarchy_a = ClassHierarchy::build(&module_a).0;

        let mut index = ProjectIndex::new();
        index.update_file(file_a.clone(), &hierarchy_a);

        // Should find 'bar' method definition
        let loc = find_method_definition_cross_file("bar", &index, [(&file_a, &module_a)]);
        assert!(loc.is_some());
        let loc = loc.unwrap();
        assert_eq!(loc.file, file_a);

        // Should find 'baz:' method definition
        let loc = find_method_definition_cross_file("baz:", &index, [(&file_a, &module_a)]);
        assert!(loc.is_some());
    }

    #[test]
    fn cross_file_method_definition_not_found() {
        let file_a = Utf8PathBuf::from("a.bt");
        let module_a = parse_source("Object subclass: Foo\n  bar => 1");
        let hierarchy_a = ClassHierarchy::build(&module_a).0;

        let mut index = ProjectIndex::new();
        index.update_file(file_a.clone(), &hierarchy_a);

        let loc = find_method_definition_cross_file("nonexistent", &index, [(&file_a, &module_a)]);
        assert!(loc.is_none());
    }

    #[test]
    fn cross_file_method_definition_across_files() {
        let file_a = Utf8PathBuf::from("a.bt");
        let module_a = parse_source("Object subclass: Foo\n  bar => 1");
        let hierarchy_a = ClassHierarchy::build(&module_a).0;

        let file_b = Utf8PathBuf::from("b.bt");
        let module_b = parse_source("x := Foo new\nx bar");
        let hierarchy_b = ClassHierarchy::build(&module_b).0;

        let mut index = ProjectIndex::new();
        index.update_file(file_a.clone(), &hierarchy_a);
        index.update_file(file_b.clone(), &hierarchy_b);

        // From file_b, should find method in file_a
        let loc = find_method_definition_cross_file(
            "bar",
            &index,
            [(&file_a, &module_a), (&file_b, &module_b)],
        );
        assert!(loc.is_some());
        let loc = loc.unwrap();
        assert_eq!(loc.file, file_a);
    }

    #[test]
    fn find_selector_in_keyword_message() {
        let source = "obj at: 1 put: 2";
        let module = parse_source(source);
        // The keyword "at:" starts at position 4
        let result = find_selector_in_expr(&module.expressions[0].expression, 4);
        assert!(result.is_some());
        let (name, _span) = result.unwrap();
        assert_eq!(name, "at:put:");
    }

    #[test]
    fn find_selector_not_on_selector() {
        let source = "obj at: 1 put: 2";
        let module = parse_source(source);
        // Position 0 is on "obj" (receiver), not a selector
        let result = find_selector_in_expr(&module.expressions[0].expression, 0);
        assert!(result.is_none());
    }

    #[test]
    fn find_selector_in_unary_message() {
        let source = "obj size";
        let module = parse_source(source);
        // Position 4 is on/near "size"
        let result = find_selector_in_expr(&module.expressions[0].expression, 4);
        assert!(result.is_some());
        let (name, _span) = result.unwrap();
        assert_eq!(name, "size");
    }

    #[test]
    fn find_selector_in_binary_message() {
        let source = "3 + 4";
        let module = parse_source(source);
        // Position 2 is on/near "+"
        let result = find_selector_in_expr(&module.expressions[0].expression, 2);
        assert!(result.is_some());
        let (name, _span) = result.unwrap();
        assert_eq!(name, "+");
    }

    #[test]
    fn check_native_delegate_returns_backing_module() {
        let file = Utf8PathBuf::from("native.bt");
        // BT-7218: with a directive above the delegation, too.
        for body in ["self delegate", "\n    @expect all\n    self delegate"] {
            let source = format!("Actor subclass: Foo native: bar_mod\n  doStuff => {body}");
            let module = parse_source(&source);
            let method_span = module.classes[0].methods[0].span;

            let location = Location::new(file.clone(), method_span);
            let info = check_native_delegate(
                &location,
                [(&file, &module)],
                &hierarchy_with_protocols(&module),
            )
            .expect("a delegation");
            assert_eq!(info.backing_module, "bar_mod");
            assert_eq!(info.selector, "doStuff");
        }
    }

    #[test]
    fn check_native_delegate_returns_none_for_non_native_class() {
        let file = Utf8PathBuf::from("normal.bt");
        let module = parse_source("Object subclass: Foo\n  bar => 42");
        let method_span = module.classes[0].methods[0].span;

        let location = Location::new(file.clone(), method_span);
        let result = check_native_delegate(
            &location,
            [(&file, &module)],
            &hierarchy_with_protocols(&module),
        );
        assert!(result.is_none());
    }

    #[test]
    fn check_native_delegate_returns_none_for_non_delegate_method() {
        let file = Utf8PathBuf::from("native.bt");
        let module = parse_source(
            "Actor subclass: Foo native: bar_mod\n  doStuff => self delegate\n  helper => 42",
        );
        // helper method is at index 1 — not a self delegate
        let method_span = module.classes[0].methods[1].span;

        let location = Location::new(file.clone(), method_span);
        let result = check_native_delegate(
            &location,
            [(&file, &module)],
            &hierarchy_with_protocols(&module),
        );
        assert!(result.is_none());
    }

    // Goto-definition for protocol names.
    //
    // Protocol names are registered as synthetic class entries in
    // `ClassHierarchy`, so `has_class("Printable")` returns true. These tests
    // verify that `find_definition_cross_file` returns the protocol's
    // declaration span (from `module.protocols`) rather than falling through
    // to `None` after not finding a matching `ClassDefinition`.

    /// Build a `ClassHierarchy` for a module with protocols registered as
    /// synthetic class entries (mirrors the `update_file` call sites that
    /// pre-populate hierarchies in `language_service::SimpleLanguageService`).
    fn hierarchy_with_protocols(module: &Module) -> ClassHierarchy {
        let mut hierarchy = ClassHierarchy::build(module).0;
        hierarchy.register_protocol_classes(module);
        hierarchy
    }

    #[test]
    fn goto_definition_protocol_same_file() {
        let file = Utf8PathBuf::from("protocols.bt");
        let module = parse_source("Protocol define: Printable\n  asString -> String\n");
        let mut index = ProjectIndex::new();
        index.update_file(file.clone(), &hierarchy_with_protocols(&module));

        let loc =
            find_definition_cross_file("Printable", &file, &module, &index, [(&file, &module)]);
        let loc = loc.expect("goto-def should resolve to protocol declaration");
        assert_eq!(loc.file, file);
        assert_eq!(loc.span, module.protocols[0].name.span);
    }

    #[test]
    fn goto_definition_protocol_cross_file() {
        let file_a = Utf8PathBuf::from("printable.bt");
        let module_a = parse_source("Protocol define: Printable\n  asString -> String\n");

        let file_b = Utf8PathBuf::from("User.bt");
        let module_b = parse_source("Object subclass: User\n  describe => self asString\n");

        let mut index = ProjectIndex::new();
        index.update_file(file_a.clone(), &hierarchy_with_protocols(&module_a));
        index.update_file(file_b.clone(), &hierarchy_with_protocols(&module_b));

        let loc = find_definition_cross_file(
            "Printable",
            &file_b,
            &module_b,
            &index,
            [(&file_a, &module_a), (&file_b, &module_b)],
        );
        let loc = loc.expect("protocol defined in file_a should be found from file_b");
        assert_eq!(loc.file, file_a);
        assert_eq!(loc.span, module_a.protocols[0].name.span);
    }

    #[test]
    fn goto_definition_class_wins_over_protocol_on_name_collision() {
        // If a class and protocol share a name in different files, the real
        // class definition should win (parity with `register_protocol_classes`
        // precedence — see project_index.rs::real_class_not_overwritten_by_protocol_cross_file).
        let file_class = Utf8PathBuf::from("real_class.bt");
        let module_class = parse_source("Object subclass: Foo\n  bar => 1\n");

        let file_protocol = Utf8PathBuf::from("protocol_foo.bt");
        let module_protocol = parse_source("Protocol define: Foo\n  baz -> Integer\n");

        let mut index = ProjectIndex::new();
        index.update_file(file_class.clone(), &hierarchy_with_protocols(&module_class));
        index.update_file(
            file_protocol.clone(),
            &hierarchy_with_protocols(&module_protocol),
        );

        let loc = find_definition_cross_file(
            "Foo",
            &file_class,
            &module_class,
            &index,
            // Iterate with the protocol file first to prove class still wins.
            [
                (&file_protocol, &module_protocol),
                (&file_class, &module_class),
            ],
        );
        let loc = loc.expect("name collision should still resolve");
        assert_eq!(loc.file, file_class, "real class should win over protocol");
        assert_eq!(loc.span, module_class.classes[0].name.span);
    }

    // ---- ADR 0108 Phase 8: goto-definition for type aliases ----

    /// Registers `module`'s type aliases into `index` for `file` — mirrors
    /// `hierarchy_with_protocols`'s role for the class/protocol tests above.
    fn index_with_aliases(index: &mut ProjectIndex, file: Utf8PathBuf, module: &Module) {
        let infos = beamtalk_core::semantic_analysis::AliasRegistry::extract_alias_infos(module);
        index.update_file_aliases(file, infos);
    }

    #[test]
    fn goto_definition_alias_same_file() {
        let file = Utf8PathBuf::from("aliases.bt");
        let module = parse_source("type RestartStrategy = #temporary | #transient | #permanent\n");
        let mut index = ProjectIndex::new();
        index.update_file(file.clone(), &hierarchy_with_protocols(&module));
        index_with_aliases(&mut index, file.clone(), &module);

        let loc = find_definition_cross_file(
            "RestartStrategy",
            &file,
            &module,
            &index,
            [(&file, &module)],
        );
        let loc = loc.expect("goto-def should resolve to the alias declaration");
        assert_eq!(loc.file, file);
        assert_eq!(loc.span, module.type_aliases[0].name.span);
    }

    #[test]
    fn goto_definition_alias_cross_file() {
        let file_a = Utf8PathBuf::from("RestartStrategy.bt");
        let module_a =
            parse_source("type RestartStrategy = #temporary | #transient | #permanent\n");

        let file_b = Utf8PathBuf::from("supervisor.bt");
        let module_b = parse_source(
            "Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n",
        );

        let mut index = ProjectIndex::new();
        index.update_file(file_a.clone(), &hierarchy_with_protocols(&module_a));
        index_with_aliases(&mut index, file_a.clone(), &module_a);
        index.update_file(file_b.clone(), &hierarchy_with_protocols(&module_b));

        let loc = find_definition_cross_file(
            "RestartStrategy",
            &file_b,
            &module_b,
            &index,
            [(&file_a, &module_a), (&file_b, &module_b)],
        );
        let loc = loc.expect("alias defined in file_a should be found from file_b");
        assert_eq!(loc.file, file_a);
        assert_eq!(loc.span, module_a.type_aliases[0].name.span);
    }

    #[test]
    fn goto_definition_unknown_alias_name_returns_none() {
        let file = Utf8PathBuf::from("aliases.bt");
        let module = parse_source("type RestartStrategy = #temporary | #transient | #permanent\n");
        let mut index = ProjectIndex::new();
        index.update_file(file.clone(), &hierarchy_with_protocols(&module));
        index_with_aliases(&mut index, file.clone(), &module);

        let loc = find_definition_cross_file(
            "TotallyUnknownName",
            &file,
            &module,
            &index,
            [(&file, &module)],
        );
        assert!(loc.is_none());
    }

    #[test]
    fn resolve_receiver_class_context_with_native_registry_resolves_ffi_typed_receiver() {
        // A receiver whose type came from an FFI call only resolves
        // when a NativeTypeRegistry is supplied.
        use beamtalk_core::semantic_analysis::type_checker::TypeProvenance;
        use beamtalk_core::semantic_analysis::type_checker::native_type_registry::{
            FunctionSignature, NativeTypeRegistry, ParamType,
        };

        let source = "x := Erlang lists reverse: #(1, 2, 3).\nx size";
        let module = parse_source(source);
        let hierarchy = ClassHierarchy::build(&module).0;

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

        let size_offset =
            u32::try_from(source.rfind("size").expect("source contains 'size'")).unwrap();
        let selector_lookup =
            find_selector_lookup_in_expr(&module.expressions[1].expression, size_offset)
                .expect("cursor should be on the 'size' selector");

        let context_with_registry = resolve_receiver_class_context(
            &module,
            size_offset,
            &selector_lookup,
            &hierarchy,
            Some(&registry),
        );
        assert_eq!(
            context_with_registry,
            Some(ReceiverClassContext {
                class_name: EcoString::from("List"),
                class_side: false,
            }),
            "FFI-typed receiver should resolve when registry is provided"
        );

        // Registry-blind default (None) preserves the previous behaviour.
        let context_without_registry = resolve_receiver_class_context(
            &module,
            size_offset,
            &selector_lookup,
            &hierarchy,
            None,
        );
        assert!(
            context_without_registry.is_none(),
            "Without a registry, FFI-typed receiver should stay unresolved"
        );
    }

    #[test]
    fn goto_definition_unknown_protocol_returns_none() {
        let file = Utf8PathBuf::from("protocols.bt");
        let module = parse_source("Protocol define: Printable\n  asString -> String\n");
        let mut index = ProjectIndex::new();
        index.update_file(file.clone(), &hierarchy_with_protocols(&module));

        let loc =
            find_definition_cross_file("Nonexistent", &file, &module, &index, [(&file, &module)]);
        assert!(loc.is_none());
    }

    #[test]
    fn goto_definition_prefers_preindexed_real_class_over_open_protocol() {
        // A preindexed real class (e.g. from stdlib) whose source file is NOT
        // passed into `files` must not be shadowed by an open protocol that
        // happens to share a name. Returning `None` here is correct: we know a
        // real class exists but cannot produce a concrete location for it.
        //
        // Build a hierarchy that contains a real class `Foo` from a closed
        // file, then merge in an open protocol `Foo` from the user's file.
        let file_real_class = Utf8PathBuf::from("stdlib/src/Foo.bt");
        let module_real_class = parse_source("Object subclass: Foo\n  bar => 1\n");
        let hierarchy_real_class = ClassHierarchy::build(&module_real_class).0;

        let file_protocol = Utf8PathBuf::from("user.bt");
        let module_protocol = parse_source("Protocol define: Foo\n  baz -> Integer\n");

        let mut index = ProjectIndex::new();
        // Step 1: index the real class file so the hierarchy knows Foo is a class.
        index.update_file(file_real_class.clone(), &hierarchy_real_class);
        // Step 2: index the protocol file — register_protocol_classes refuses to
        // overwrite the real class entry, so `is_protocol_class("Foo")` stays false.
        index.update_file(
            file_protocol.clone(),
            &hierarchy_with_protocols(&module_protocol),
        );

        // Only `file_protocol` is "open" — the real class source isn't in `files`.
        let loc = find_definition_cross_file(
            "Foo",
            &file_protocol,
            &module_protocol,
            &index,
            [(&file_protocol, &module_protocol)],
        );
        assert!(
            loc.is_none(),
            "open protocol must not shadow a preindexed real class, got {loc:?}"
        );
    }

    // ── single-pass find_overridden_method_definition ─────────────
    //
    // These tests exercise the optimized single-pass implementation. The key
    // invariants the rewrite must preserve are:
    //
    //   1. Strict MRO-only semantics — no fall back to unrelated classes that
    //      happen to define the same selector.
    //   2. Correct nearest-ancestor precedence when multiple ancestors define
    //      the selector (closer wins).
    //   3. No regressions on the single-class and single-file cases covered
    //      by the test suite above.
    //
    // The "deep MRO × many files" test is the worst case that prompted the
    // optimization: 100 files, each adding one link to a 100-class chain, and
    // a single matching method at the very top of the chain. With the old
    // implementation this required `O(|MRO| × |files|)` = 100 × 100 passes
    // over module ASTs; with the new implementation it's a single pass.

    #[test]
    fn find_overridden_strict_mro_only_ignores_unrelated_class_with_same_selector() {
        // Regression guard: ensures the single-pass implementation preserves
        // the strict-MRO-only invariant. Class `Sibling` is unrelated to
        // `Child`'s ancestry but defines the same selector — it must be
        // ignored even though the single-pass walk sees it.
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source(
            "Object subclass: Parent\n\
             Object subclass: Sibling\n  greet => 99\n\
             Parent subclass: Child\n  greet => 2",
        );
        let hierarchy = ClassHierarchy::build(&module).0;

        let mut index = ProjectIndex::new();
        index.update_file(file.clone(), &hierarchy);

        let receiver = ReceiverClassContext {
            class_name: EcoString::from("Parent"),
            class_side: false,
        };
        let loc = find_overridden_method_definition("greet", &receiver, &index, [(&file, &module)]);
        assert!(
            loc.is_none(),
            "Parent has no `greet`; Sibling must not leak through the single-pass walk, got {loc:?}"
        );
    }

    #[test]
    fn find_overridden_class_side_methods_resolve_via_class_side_branch() {
        // Locks the `class.class_methods` branch of
        // `collect_method_definitions_in_module`: with `class_side: true`,
        // the single-pass walk must look at class-side definitions only.
        // An instance-side method with the same selector must NOT leak
        // through (that would indicate the class-side filter is broken).
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source(
            "Object subclass: Parent\n  class greet => 1\n  greet => 99\n\
             Parent subclass: Child\n  class greet => 2",
        );
        let hierarchy = ClassHierarchy::build(&module).0;

        let mut index = ProjectIndex::new();
        index.update_file(file.clone(), &hierarchy);

        let receiver = ReceiverClassContext {
            class_name: EcoString::from("Parent"),
            class_side: true,
        };
        let loc = find_overridden_method_definition("greet", &receiver, &index, [(&file, &module)])
            .expect("Parent has a class-side greet");
        assert_eq!(loc.file, file);
        // The returned span must point at a class-side method, not at the
        // instance-side one with the same selector. Parent's class-side
        // `greet` is authored before its instance-side `greet`, so its span
        // should come first in the source. Assert explicitly that the
        // returned span matches the class-side method's recorded span.
        let parent = &module.classes[0];
        let class_side_span = parent
            .class_methods
            .iter()
            .find(|m| m.selector.name() == "greet")
            .map(|m| m.span)
            .expect("Parent has a class-side greet in the AST");
        assert_eq!(
            loc.span, class_side_span,
            "class_side=true must return the class-side method span"
        );
    }

    #[test]
    fn find_overridden_standalone_tonel_method_resolves() {
        // Locks the `module.method_definitions` branch of
        // `collect_method_definitions_in_module`: Tonel-style
        // `Parent >> greet => ...` lives on the module, not the class
        // definition. The single-pass walk must harvest its span from
        // `module.method_definitions` (not `class.methods`).
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source(
            "Object subclass: Parent\n\
             Parent subclass: Child\n\
             Parent >> greet => 1\n\
             Child >> greet => 2",
        );
        let hierarchy = ClassHierarchy::build(&module).0;

        let mut index = ProjectIndex::new();
        index.update_file(file.clone(), &hierarchy);

        let receiver = ReceiverClassContext {
            class_name: EcoString::from("Parent"),
            class_side: false,
        };
        let loc = find_overridden_method_definition("greet", &receiver, &index, [(&file, &module)])
            .expect("Parent has a standalone greet");
        assert_eq!(loc.file, file);
        // The returned span must match the standalone-definition span
        // (`smd.span`), not the inner `smd.method.span`, mirroring the
        // behaviour of `find_method_in_module`.
        let parent_standalone = module
            .method_definitions
            .iter()
            .find(|smd| smd.class_name.name == "Parent" && smd.method.selector.name() == "greet")
            .expect("Parent's standalone greet is in module.method_definitions");
        assert_eq!(
            loc.span, parent_standalone.span,
            "standalone lookup must return smd.span, not smd.method.span"
        );
    }

    #[test]
    fn find_overridden_nearest_ancestor_wins_over_further_ancestor() {
        // If multiple ancestors define the selector, the nearest one must
        // win. A single-pass implementation that accidentally iterates the
        // candidate map in hash order rather than MRO order would fail this.
        let source = "Object subclass: Grandparent\n  greet => 1\n\
                      Grandparent subclass: Parent\n  greet => 2\n\
                      Parent subclass: Child\n  greet => 3";
        let file = Utf8PathBuf::from("test.bt");
        let module = parse_source(source);
        let hierarchy = ClassHierarchy::build(&module).0;

        let mut index = ProjectIndex::new();
        index.update_file(file.clone(), &hierarchy);

        // Receiver = Parent — the nearest ancestor of Parent defining `greet`
        // is Parent itself (MRO walks self first).
        let receiver = ReceiverClassContext {
            class_name: EcoString::from("Parent"),
            class_side: false,
        };
        let loc = find_overridden_method_definition("greet", &receiver, &index, [(&file, &module)])
            .expect("Parent defines greet");
        assert_eq!(loc.file, file);
        // Parent's greet lives strictly after Grandparent's greet in source
        // order, so its span must start at or after Parent's class declaration
        // (and definitely after Grandparent's greet body).
        let parent_decl_offset = source.find("Grandparent subclass: Parent").unwrap();
        assert!(
            (loc.span.start() as usize) >= parent_decl_offset,
            "expected Parent's greet (≥ {parent_decl_offset}), got {}",
            loc.span.start()
        );
    }

    #[test]
    fn find_overridden_deep_mro_many_files_returns_top_of_chain() {
        // Worst case: deep MRO across many files. Build a chain
        // Class0 <- Class1 <- ... <- Class99, each in its own file, with
        // `greet` defined only on `Class0`. From `Class99`, the MRO walk
        // must traverse 100 classes and resolve to `Class0`.
        //
        // With the old O(|MRO| × |files|) implementation this would require
        // ~10,000 per-file scans; the single-pass implementation does it in
        // 100 file walks total. The correctness check here ensures the
        // rewrite still returns the right answer for the worst shape.
        const N: usize = 100;

        let mut files_modules: Vec<(Utf8PathBuf, Module)> = Vec::with_capacity(N);
        for i in 0..N {
            let source = if i == 0 {
                // Only Class0 defines the selector we're looking for.
                "Object subclass: Class0\n  greet => 0".to_string()
            } else {
                format!("Class{} subclass: Class{i}\n  other => {i}", i - 1)
            };
            let path = Utf8PathBuf::from(format!("class{i}.bt"));
            files_modules.push((path, parse_source(&source)));
        }

        // Build the merged hierarchy across every file so
        // `superclass_chain("Class99")` knows the full ancestry.
        let mut index = ProjectIndex::new();
        for (path, module) in &files_modules {
            let hierarchy = ClassHierarchy::build(module).0;
            index.update_file(path.clone(), &hierarchy);
        }

        // Sanity check: the hierarchy really walks through every user class.
        // The chain also includes Object and ProtoObject above Class0, so its
        // length is >= N-1, and Class0 must appear in it.
        let chain = index.hierarchy().superclass_chain("Class99");
        assert!(
            chain.len() >= N - 1,
            "expected a ≥{}-deep superclass chain for Class99, got {}",
            N - 1,
            chain.len()
        );
        assert!(
            chain.iter().any(|c| c == "Class0"),
            "Class0 should appear in Class99's ancestry, got {chain:?}"
        );

        let receiver = ReceiverClassContext {
            class_name: EcoString::from("Class99"),
            class_side: false,
        };
        let files_iter = files_modules.iter().map(|(p, m)| (p, m));
        let loc = find_overridden_method_definition("greet", &receiver, &index, files_iter)
            .expect("Class0 defines greet — the top of the MRO must be found");

        assert_eq!(
            loc.file,
            Utf8PathBuf::from("class0.bt"),
            "expected navigation to class0.bt (the only file defining `greet`)"
        );
    }

    #[test]
    #[ignore = "wall-clock timing — opt in via `cargo test -- --ignored` for \
                BT-1943 perf regression checks"]
    fn find_overridden_deep_mro_many_files_under_target_latency() {
        // Verify the optimization actually meets the <10ms target
        // for the worst-case shape described above. Wall-clock assertions
        // are inherently noisy on shared CI runners, so this test is
        // `#[ignore]`d by default and only runs when opted in via
        // `cargo test -- --ignored`. Run it manually after any change to
        // `find_overridden_method_definition` or its helpers.
        //
        // Debug threshold: 250ms. That's ~25x the <10ms release-mode goal
        // stated on the issue, which is enough to catch a catastrophic
        // regression (e.g. someone accidentally reintroducing the quadratic
        // `O(|MRO| × |files|)` walk) without over-specifying the absolute
        // number. Release-mode measurements should comfortably fit 10ms.
        use std::time::Instant;

        const N: usize = 100;

        // Reuse the shape from the correctness test above. Parsing and
        // hierarchy construction run *before* the timed region so the
        // measurement reflects only the definition-lookup hot path — which
        // is what an LSP request actually pays on already-parsed modules.
        let mut files_modules: Vec<(Utf8PathBuf, Module)> = Vec::with_capacity(N);
        for i in 0..N {
            let source = if i == 0 {
                "Object subclass: Class0\n  greet => 0".to_string()
            } else {
                format!("Class{} subclass: Class{i}\n  other => {i}", i - 1)
            };
            let path = Utf8PathBuf::from(format!("class{i}.bt"));
            files_modules.push((path, parse_source(&source)));
        }

        let mut index = ProjectIndex::new();
        for (path, module) in &files_modules {
            let hierarchy = ClassHierarchy::build(module).0;
            index.update_file(path.clone(), &hierarchy);
        }

        let receiver = ReceiverClassContext {
            class_name: EcoString::from("Class99"),
            class_side: false,
        };

        // The actual timed region: just the definition lookup, not the
        // index/parse setup. This matches what an LSP request pays on the
        // hot path.
        let start = Instant::now();
        let loc = find_overridden_method_definition(
            "greet",
            &receiver,
            &index,
            files_modules.iter().map(|(p, m)| (p, m)),
        );
        let elapsed = start.elapsed();

        assert!(loc.is_some(), "worst-case lookup should still succeed");
        assert!(
            elapsed.as_millis() < 250,
            "expected <250ms for 100 files × 100-deep MRO, got {}ms — \
             this indicates find_overridden_method_definition has regressed \
             to an O(|MRO|×|files|) walk",
            elapsed.as_millis()
        );
    }

    // `handle_call` clause-selector resolution shared between the LSP
    // (this module) and the runtime (`beamtalk_repl_ops_browse_native:clause_selector/1`).

    #[test]
    fn clause_selector_quoted_keyword() {
        assert_eq!(
            clause_selector("handle_call({'writeLine:', [Data]}, _From, State) ->"),
            Some("writeLine:")
        );
    }

    #[test]
    fn clause_selector_bare_atom() {
        assert_eq!(
            clause_selector("handle_call({readLine, []}, From, State) ->"),
            Some("readLine")
        );
    }

    #[test]
    fn clause_selector_multi_keyword() {
        assert_eq!(
            clause_selector("handle_call({'open:args:', [Path, Args]}, _From, State) ->"),
            Some("open:args:")
        );
    }

    #[test]
    fn clause_selector_indented_head_matches() {
        assert_eq!(
            clause_selector("    handle_call({readLine, []}, F, S) ->"),
            Some("readLine")
        );
    }

    #[test]
    fn clause_selector_skips_generic_and_catch_all() {
        // {Selector, ...} binds an uppercase variable — not a concrete selector.
        assert_eq!(
            clause_selector("handle_call({Selector, Args, Ctx}, From, State) ->"),
            None
        );
        // The bare-variable catch-all clause.
        assert_eq!(clause_selector("handle_call(Msg, _From, State) ->"), None);
    }

    #[test]
    fn clause_selector_skips_non_clause_lines() {
        // A -spec line is not a clause head (no `{` after the paren).
        assert_eq!(
            clause_selector("-spec handle_call(term(), term(), map()) ->"),
            None
        );
        // A comment mentioning handle_call is not a clause head.
        assert_eq!(
            clause_selector("%% see handle_call({readLine, []}, ...)"),
            None
        );
        // An assignment calling handle_call is not a clause head.
        assert_eq!(
            clause_selector("    R = handle_call({readLine, []}, F, S),"),
            None
        );
        // handle_cast is not handle_call.
        assert_eq!(
            clause_selector("handle_cast({readLine, []}, State) ->"),
            None
        );
    }

    #[test]
    fn handle_call_clause_line_resolves_first_match() {
        let content = "init(C) -> {ok, C}.\n\
                       handle_call({Selector, Args}, From, State) ->\n\
                       handle_call({'writeLine:', [Data]}, _From, State) ->\n\
                       handle_call({readLine, []}, From, State) ->\n\
                       handle_call(Msg, _From, State) ->\n";
        // 1-based line numbers; the generic and catch-all clauses are skipped.
        assert_eq!(handle_call_clause_line(content, "writeLine:"), Some(3));
        assert_eq!(handle_call_clause_line(content, "readLine"), Some(4));
        // A selector with no matching clause (delegate replies elsewhere) → None.
        assert_eq!(handle_call_clause_line(content, "close"), None);
    }

    /// The Rust side of the function corpus; the runtime's is
    /// `beamtalk_repl_ops_browse_tests:native_function_corpus_test/0`.
    #[test]
    fn function_line_matches_shared_corpus() {
        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("runtime/apps/beamtalk_workspace/test/fixtures/native_function_line_corpus.json");
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        for case in &cases {
            let source = case["source"].as_str().expect("case.source");
            let name = case["name"].as_str().expect("case.name");
            let arity = usize::try_from(case["arity"].as_u64().expect("case.arity")).unwrap();
            assert_eq!(
                function_line(source, name, arity).map(u64::from),
                case["line"].as_u64(),
                "{name}/{arity} in {source:?}"
            );
        }
    }

    /// Conformance: every case in the shared corpus must resolve the
    /// same selector here as the runtime's `clause_selector/1` does. The corpus
    /// is the single source of truth both implementations are pinned to; the
    /// Erlang side asserts the identical cases in
    /// `beamtalk_repl_ops_browse_tests:clause_selector_corpus_test/0`.
    #[test]
    fn clause_selector_matches_shared_corpus() {
        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("runtime/apps/beamtalk_workspace/test/fixtures/handle_call_clause_corpus.json");
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        for case in &cases {
            let line = case["line"].as_str().expect("case.line is a string");
            let expected = case["selector"].as_str();
            let why = case["why"].as_str().unwrap_or("");
            assert_eq!(
                clause_selector(line),
                expected,
                "corpus mismatch for line {line:?} ({why})"
            );
        }
    }
}
