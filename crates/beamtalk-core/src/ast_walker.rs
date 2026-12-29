// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared AST expression walker for lint, validator and codegen passes.
//!
//! **DDD Context:** Compilation
//!
//! Provides the functions used by lint, validator and language-service passes:
//!
//! - [`for_each_expr_seq`] — iterate every top-level statement sequence in a module
//!   (module-level expressions, method bodies, standalone method bodies).
//!
//! - [`walk_expression`] — pre-order recursive walk of a single expression tree,
//!   calling a visitor closure on every node.
//!
//! - [`walk_module`] — convenience: pre-order walk of **all** expressions in a module.
//!
//! - [`for_each_child`] / [`children_in_source_order`] — an expression's direct
//!   children, the one enumeration [`walk_expression`] runs on; [`CursorBound`]
//!   names the span-end rule for cursor queries that descend through them;
//!   [`for_each_child_mut`] is the mutable twin.
//!
//! - [`expression_depth`] / [`dismantle_expression`] (and the type-annotation
//!   twins [`type_annotation_depth`] / [`dismantle_type_annotation`]) —
//!   measure and drop a tree without recursion, for trees too deep to walk
//!   (BT-5181).
//!
//! - [`walk_expression_and_patterns`] — [`walk_expression`] that also reports
//!   match-arm patterns, for passes that look for names a pattern carries.
//!
//! - [`walk_sends`] / [`walk_expression_and_sends`] / [`cascade_sends`] — every
//!   message send with cascades expanded, each cascade message paired with the
//!   cascade's shared receiver (BT-3761).
//!
//! # Why this exists
//!
//! Before this module, every lint pass and many validator checks had their own
//! hand-rolled traversal. The module-level loop appeared 7+ times identically,
//! and the expression match had 15+ arms duplicated 5+ times. Every
//! *context-free* walk — one that only needs to see each node, with no state
//! that changes as it descends — is now a closure over [`walk_expression`]:
//! the lint effect-free check, the package-qualifier and cross-package checks,
//! `@primitive` validation, `@expect` directive collection and the
//! method-source reference scan.
//!
//! # What is NOT handled here
//!
//! Passes with state that must be threaded through the traversal (scope
//! tracking in `shadowed_block_param`, the `local_threading` validator, the
//! `block_facts` analyses, the `facts` state-effect pass) or passes that need
//! sequence-level awareness (e.g. `cascade_candidate`) keep their own
//! recursive traversal. This module handles the common pre-order-visitor
//! pattern.
//!
//! A closure over [`walk_expression`] sees a node *before* its children, and
//! the walker descends into block bodies itself: a pass that handles a
//! `Block` node must not also recurse into the block's statements. Where a
//! pass's output order used to follow a different traversal order, it sorts
//! what it adds into source order.

use crate::ast::{
    BinarySegment, CascadeMessage, Expression, ExpressionStatement, Identifier, MessageSelector,
    MethodDefinition, Module, Pattern, StringSegment, TypeAnnotation,
};
use crate::method_source_walker::for_each_type_annotation_class_ref;
use crate::source_analysis::Span;

// ── Module-level iterators ────────────────────────────────────────────────────

/// Calls `f` once for each top-level statement sequence in the module.
///
/// The three sequences are:
/// - The module-level expression list (`module.expressions`)
/// - Every method body (both instance and class methods)
/// - Every standalone method definition body
///
/// Block bodies are **not** included — they are nested inside expression trees,
/// not top-level statement sequences.
///
/// `pub` (not `pub(crate)`): lint passes live in the standalone
/// `beamtalk-lint` crate; `unnecessary_parens`'s pass calls this from there.
pub fn for_each_expr_seq<F>(module: &Module, mut f: F)
where
    F: FnMut(&[ExpressionStatement]),
{
    f(&module.expressions);
    for method in module.all_methods() {
        f(&method.body);
    }
}

/// Calls `f` once for every root expression in the module: top-level
/// statements, every method body statement, every state
/// default (BT-5026), and the bodies of protocol provided methods that no
/// class carries a copy of.
///
/// The one enumeration the IDE layer (rename, references, hover, definition)
/// uses so a traversal cannot cover method bodies and forget state defaults
/// (BT-5079). Block bodies are not separate roots; they sit inside these trees.
pub fn for_each_root_expr<'a, F>(module: &'a Module, mut f: F)
where
    F: FnMut(&'a Expression),
{
    for stmt in &module.expressions {
        f(&stmt.expression);
    }
    for method in module
        .all_methods()
        .chain(module.unused_protocol_provided_methods())
    {
        for stmt in &method.body {
            f(&stmt.expression);
        }
    }
    for expr in module.state_default_exprs() {
        f(expr);
    }
}

/// Calls `f` with every class name written as a type in `module`: in each
/// annotation (`type` aliases, superclass and `uses:` type arguments, state,
/// signatures of methods, protocols and `declare native:`, typed locals and
/// block parameters) and in each type pattern. Nested types are included.
///
/// On a flattened module a provided method is visited once per using class as
/// well; pass the module as written to see each name once.
pub fn for_each_class_name_in_types(module: &Module, mut f: impl FnMut(&Identifier)) {
    let f = &mut f;
    for alias in &module.type_aliases {
        for_each_type_annotation_class_ref(&alias.annotation, f);
    }
    for class in &module.classes {
        for ty in class
            .superclass_type_args
            .iter()
            .chain(class.uses.iter().flat_map(|u| &u.type_args))
            .chain(
                class
                    .state
                    .iter()
                    .filter_map(|s| s.type_annotation.as_ref()),
            )
        {
            for_each_type_annotation_class_ref(ty, f);
        }
    }
    let signatures = module
        .protocols
        .iter()
        .flat_map(|p| p.method_signatures.iter().chain(&p.class_method_signatures))
        .chain(
            module
                .native_declarations
                .iter()
                .flat_map(|n| &n.method_signatures),
        );
    let methods = module
        .all_methods()
        .chain(module.unused_protocol_provided_methods());
    for (parameters, return_type) in signatures
        .map(|s| (&s.parameters, &s.return_type))
        .chain(methods.map(|m| (&m.parameters, &m.return_type)))
    {
        for ty in parameters
            .iter()
            .filter_map(|p| p.type_annotation.as_ref())
            .chain(return_type)
        {
            for_each_type_annotation_class_ref(ty, f);
        }
    }
    for_each_root_expr(module, |expr| for_each_class_name_in_expr_types(expr, f));
}

/// The part of [`for_each_class_name_in_types`] inside one expression: typed
/// locals, block parameters and type patterns.
pub fn for_each_class_name_in_expr_types(expr: &Expression, f: &mut impl FnMut(&Identifier)) {
    walk_expression_and_patterns(expr, &mut |node| match node {
        WalkNode::Expr(e) => {
            for_each_expr_type_annotation(e, &mut |ty| for_each_type_annotation_class_ref(ty, f));
        }
        WalkNode::Pattern(Pattern::Type { class, .. }) => f(class),
        WalkNode::Pattern(_) => {}
    });
}

// ── Expression walker ─────────────────────────────────────────────────────────

/// Returns `true` if `expr`'s tree contains an [`Expression::Block`] literal
/// anywhere (descending into nested blocks, like [`walk_expression`]).
///
/// Used by `beamtalk-core`'s `@expect` target check (a plausibly-lint-only
/// `@expect dead_assignment` target is one that holds a block).
/// `beamtalk-codegen`'s class-variable send commit rule (BT-3690) used it too,
/// until ADR 0153 removed class variables.
#[must_use]
pub fn expression_contains_block(expr: &Expression) -> bool {
    let mut found = false;
    walk_expression(expr, &mut |e| {
        if matches!(e, Expression::Block(_)) {
            found = true;
        }
    });
    found
}

/// Recursively walks an expression tree in pre-order, calling `f` on every node.
///
/// The visitor is called on the current node **before** recursing into its children.
/// Every `Expression` variant is handled — including `ArrayLiteral`, which
/// was once missing from several hand-rolled walkers, and `TupleLiteral`.
///
/// Unlike [`crate::ast::visitor::Visitor`], this walker **descends into nested
/// [`crate::ast::Block`] bodies** — see that module's comparison table, which
/// names lint, validators and *codegen* as this walker's audience.
///
/// `pub` (not `pub(crate)`): `beamtalk-codegen`'s
/// `reject_unthreadable_value_self_field_write` needs the same descend-into-blocks
/// walk to find a `self.field :=` write buried in a loop-body statement's
/// nested block, and re-deriving a second exhaustive `Expression` match there
/// is exactly the "silent-miss on a new variant" duplication this module
/// exists to prevent (AGENTS.md's no-duplicate-implementations rule).
pub fn walk_expression<F>(expr: &Expression, f: &mut F)
where
    F: FnMut(&Expression),
{
    f(expr);
    for_each_child(expr, &mut |child| walk_expression(child, f));
}

/// Calls `f` on each direct child expression of `expr`, in source order.
///
/// The one place that knows which sub-expressions each [`Expression`] variant
/// holds: [`walk_expression`] recurses through it, and
/// [`children_in_source_order`] collects it. A new variant is added here once.
/// Match-arm patterns are not expressions and are not reported (see
/// [`walk_expression_and_patterns`]); a `Block`'s children are its statements'
/// expressions, and a `Cascade`'s are its receiver, then the arguments of each
/// later message.
pub fn for_each_child<'a>(expr: &'a Expression, f: &mut dyn FnMut(&'a Expression)) {
    match expr {
        Expression::MessageSend {
            receiver,
            arguments,
            ..
        } => {
            f(receiver);
            arguments.iter().for_each(f);
        }
        Expression::Block(block) => {
            for stmt in &block.body {
                f(&stmt.expression);
            }
        }
        Expression::Assignment { target, value, .. } => {
            f(target);
            f(value);
        }
        Expression::Return { value, .. } | Expression::DestructureAssignment { value, .. } => {
            f(value);
        }
        Expression::Cascade {
            receiver, messages, ..
        } => {
            f(receiver);
            for msg in messages {
                msg.arguments.iter().for_each(&mut *f);
            }
        }
        Expression::Parenthesized { expression, .. } => f(expression),
        Expression::FieldAccess { receiver, .. } => f(receiver),
        Expression::Match { value, arms, .. } => {
            f(value);
            for arm in arms {
                if let Some(guard) = &arm.guard {
                    f(guard);
                }
                f(&arm.body);
            }
        }
        Expression::MapLiteral { pairs, .. } => {
            for pair in pairs {
                f(&pair.key);
                f(&pair.value);
            }
        }
        Expression::ListLiteral { elements, tail, .. } => {
            elements.iter().for_each(&mut *f);
            if let Some(t) = tail {
                f(t);
            }
        }
        Expression::ArrayLiteral { elements, .. } | Expression::TupleLiteral { elements, .. } => {
            elements.iter().for_each(f);
        }
        Expression::StringInterpolation { segments, .. } => {
            for seg in segments {
                if let StringSegment::Interpolation(e) = seg {
                    f(e);
                }
            }
        }
        Expression::BinaryConstruction { segments, .. } => {
            segments
                .iter()
                .flat_map(BinarySegment::sub_expressions)
                .for_each(f);
        }
        // Leaf nodes — nothing to recurse into.
        Expression::Literal(..)
        | Expression::Identifier(..)
        | Expression::ClassReference { .. }
        | Expression::Super(..)
        | Expression::Primitive { .. }
        | Expression::ExpectDirective { .. }
        | Expression::Error { .. }
        | Expression::Spread { .. } => {}
    }
}

/// The direct child expressions of `expr`, in source order (see
/// [`for_each_child`]).
///
/// For cursor queries: "descend into the child that holds the offset" is
/// `children_in_source_order(expr).into_iter().find_map(|child| ...)`, with the
/// child's own span test deciding whether it holds the offset
/// ([`CursorBound`]).
#[must_use]
pub fn children_in_source_order(expr: &Expression) -> Vec<&Expression> {
    let mut children = Vec::new();
    for_each_child(expr, &mut |child| children.push(child));
    children
}

/// How a cursor query decides that a byte offset is inside a [`Span`].
///
/// An editor cursor sits *between* characters, so a cursor "on" a token is
/// ambiguous at the token's end. Providers differ on purpose, so each names the
/// rule it wants:
///
/// - hover and go-to-definition ask what is *under* the cursor: [`Self::Within`];
/// - signature help keeps the call open while the cursor touches its last
///   character: [`Self::Touching`];
/// - completion looks at the expression the cursor has just typed past, which
///   includes the one trailing space: [`Self::Trailing`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CursorBound {
    /// `start <= offset < end`: the offset is on one of the span's characters.
    Within,
    /// `start <= offset <= end`: the offset may also sit just after the span.
    Touching,
    /// `start <= offset <= end + 1`: as `Touching`, plus one character past
    /// the span (the space after a finished token).
    Trailing,
}

impl CursorBound {
    /// Whether `offset` is inside `span` under this rule.
    #[must_use]
    pub fn contains(self, span: Span, offset: u32) -> bool {
        if offset < span.start() {
            return false;
        }
        match self {
            Self::Within => offset < span.end(),
            Self::Touching => offset <= span.end(),
            Self::Trailing => offset <= span.end().saturating_add(1),
        }
    }
}

/// Recursively walks an expression tree in pre-order, calling `f` on every
/// node with a mutable reference — the write counterpart of
/// [`walk_expression`], for passes that rewrite nodes in place (e.g.
/// `trait_expansion`'s body-local type-annotation substitution).
///
/// Runs on [`for_each_child_mut`], the mutable twin of [`for_each_child`]
/// (the one child enumeration [`walk_expression`] runs on) — a new
/// `Expression` variant must be added to both, or a pass relying on either
/// silently stops seeing it.
pub fn walk_expression_mut<F>(expr: &mut Expression, f: &mut F)
where
    F: FnMut(&mut Expression),
{
    f(expr);
    for_each_child_mut(expr, &mut |child| walk_expression_mut(child, f));
}

/// Calls `f` on each direct child expression of `expr`, in source order,
/// with a mutable reference — the write counterpart of [`for_each_child`],
/// which [`walk_expression_mut`] and [`dismantle_expression`] run on.
///
/// Kept in variant-for-variant lockstep with [`for_each_child`]; the
/// `walk_mut_visit_count_matches_read_only_walker` test enforces it.
pub fn for_each_child_mut(expr: &mut Expression, f: &mut dyn FnMut(&mut Expression)) {
    match expr {
        Expression::MessageSend {
            receiver,
            arguments,
            ..
        } => {
            f(receiver);
            for arg in arguments {
                f(arg);
            }
        }
        Expression::Block(block) => {
            for stmt in &mut block.body {
                f(&mut stmt.expression);
            }
        }
        Expression::Assignment { target, value, .. } => {
            f(target);
            f(value);
        }
        Expression::Return { value, .. } | Expression::DestructureAssignment { value, .. } => {
            f(value);
        }
        Expression::Cascade {
            receiver, messages, ..
        } => {
            f(receiver);
            for msg in messages {
                for arg in &mut msg.arguments {
                    f(arg);
                }
            }
        }
        Expression::Parenthesized { expression, .. } => {
            f(expression);
        }
        Expression::FieldAccess { receiver, .. } => {
            f(receiver);
        }
        Expression::Match { value, arms, .. } => {
            f(value);
            for arm in arms {
                if let Some(guard) = &mut arm.guard {
                    f(guard);
                }
                f(&mut arm.body);
            }
        }
        Expression::MapLiteral { pairs, .. } => {
            for pair in pairs {
                f(&mut pair.key);
                f(&mut pair.value);
            }
        }
        Expression::ListLiteral { elements, tail, .. } => {
            for elem in elements {
                f(elem);
            }
            if let Some(t) = tail {
                f(t);
            }
        }
        Expression::ArrayLiteral { elements, .. } | Expression::TupleLiteral { elements, .. } => {
            for elem in elements {
                f(elem);
            }
        }
        Expression::StringInterpolation { segments, .. } => {
            for seg in segments {
                if let StringSegment::Interpolation(e) = seg {
                    f(e);
                }
            }
        }
        Expression::BinaryConstruction { segments, .. } => {
            segments
                .iter_mut()
                .flat_map(BinarySegment::sub_expressions_mut)
                .for_each(f);
        }
        // Leaf nodes — nothing to recurse into.
        Expression::Literal(..)
        | Expression::Identifier(..)
        | Expression::ClassReference { .. }
        | Expression::Super(..)
        | Expression::Primitive { .. }
        | Expression::ExpectDirective { .. }
        | Expression::Error { .. }
        | Expression::Spread { .. } => {}
    }
}

/// The depth of `expr`'s tree: 1 for a leaf, counting one level per
/// [`for_each_child`] step. Measured with an explicit stack, so a tree too
/// deep for a recursive walk can still be measured (BT-5181).
#[must_use]
pub fn expression_depth(expr: &Expression) -> usize {
    expression_depth_with(expr, &mut |_| None)
}

/// [`expression_depth`], taking the depth of any subtree `known` answers
/// for instead of walking it. `known` is asked once for each node the walk
/// reaches, before its children, so a caller that already measured some
/// subtrees visits only the nodes above them (BT-5237).
pub fn expression_depth_with(
    expr: &Expression,
    known: &mut dyn FnMut(&Expression) -> Option<usize>,
) -> usize {
    tree_depth_with(expr, for_each_child, known)
}

/// The depth of the tree under `root` whose children `children` lists,
/// measured with an explicit stack; `known` may answer a subtree's depth
/// instead (see [`expression_depth_with`]).
fn tree_depth_with<'a, T>(
    root: &'a T,
    children: fn(&'a T, &mut dyn FnMut(&'a T)),
    known: &mut dyn FnMut(&T) -> Option<usize>,
) -> usize {
    let mut max = 0;
    let mut stack = vec![(root, 1usize)];
    while let Some((node, depth)) = stack.pop() {
        if let Some(below) = known(node) {
            max = max.max(depth - 1 + below);
            continue;
        }
        max = max.max(depth);
        children(node, &mut |child| stack.push((child, depth + 1)));
    }
    max
}

/// Drops `expr` without recursion: each node's children are detached onto an
/// explicit stack before the node itself is dropped. The compiler-generated
/// `Drop` recurses once per tree level, so a tree too deep for a recursive
/// walk must be released through this (BT-5181).
pub fn dismantle_expression(expr: Expression) {
    let mut stack = vec![expr];
    while let Some(mut node) = stack.pop() {
        for_each_child_mut(&mut node, &mut |child| {
            let span = child.span();
            stack.push(std::mem::replace(
                child,
                Expression::Error {
                    message: ecow::EcoString::new(),
                    span,
                },
            ));
        });
    }
}

/// Calls `f` on each type annotation `expr` itself carries (not its
/// children's): a typed local's (`x :: T := …`) and each block parameter's
/// (`[:x :: T | …]`). The one definition of "an annotation in a body",
/// shared by the trait-flattening hygiene and substitution passes and the
/// unknown-type check (BT-6523); [`for_each_expr_type_annotation_mut`] is
/// its mutable twin, and a test holds the two to the same positions.
pub fn for_each_expr_type_annotation<'a>(
    expr: &'a Expression,
    f: &mut dyn FnMut(&'a TypeAnnotation),
) {
    match expr {
        Expression::Assignment {
            type_annotation: Some(ty),
            ..
        } => f(ty),
        Expression::Block(block) => block
            .parameters
            .iter()
            .filter_map(|p| p.type_annotation.as_ref())
            .for_each(f),
        _ => {}
    }
}

/// The mutable twin of [`for_each_expr_type_annotation`]: the same
/// positions, handed out for rewriting.
pub fn for_each_expr_type_annotation_mut(
    expr: &mut Expression,
    f: &mut dyn FnMut(&mut TypeAnnotation),
) {
    match expr {
        Expression::Assignment {
            type_annotation: Some(ty),
            ..
        } => f(ty),
        Expression::Block(block) => block
            .parameters
            .iter_mut()
            .filter_map(|p| p.type_annotation.as_mut())
            .for_each(f),
        _ => {}
    }
}

/// Calls `f` on each type annotation nested directly in `ty`: union
/// members, generic arguments, the operands of `&`/`\`, a nilable's inner
/// type and shape field types.
pub fn for_each_type_child<'a>(ty: &'a TypeAnnotation, f: &mut dyn FnMut(&'a TypeAnnotation)) {
    match ty {
        TypeAnnotation::Union { types, .. }
        | TypeAnnotation::SelfApplied {
            arguments: types, ..
        }
        | TypeAnnotation::Generic {
            parameters: types, ..
        } => types.iter().for_each(f),
        TypeAnnotation::Difference { base, excluded, .. } => {
            f(base);
            f(excluded);
        }
        TypeAnnotation::Intersection { left, right, .. } => {
            f(left);
            f(right);
        }
        TypeAnnotation::Shape { fields, .. } => {
            for field in fields {
                f(&field.value);
            }
        }
        TypeAnnotation::Simple(..)
        | TypeAnnotation::Singleton { .. }
        | TypeAnnotation::SelfType { .. }
        | TypeAnnotation::SelfClass { .. }
        | TypeAnnotation::ClassOf { .. } => {}
    }
}

/// The depth of `ty`'s tree (1 for a leaf), measured with an explicit
/// stack — the [`expression_depth`] of type annotations (BT-5181).
#[must_use]
pub fn type_annotation_depth(ty: &TypeAnnotation) -> usize {
    type_annotation_depth_with(ty, &mut |_| None)
}

/// [`type_annotation_depth`], taking the depth of any subtree `known`
/// answers for instead of walking it — the [`expression_depth_with`] of
/// type annotations (BT-5237).
pub fn type_annotation_depth_with(
    ty: &TypeAnnotation,
    known: &mut dyn FnMut(&TypeAnnotation) -> Option<usize>,
) -> usize {
    tree_depth_with(ty, for_each_type_child, known)
}

/// Drops `ty` without recursion — the [`dismantle_expression`] of type
/// annotations (BT-5181). Takes each node apart by value, so the match must
/// stay exhaustive, in step with [`for_each_type_child`].
pub fn dismantle_type_annotation(ty: TypeAnnotation) {
    let mut stack = vec![ty];
    while let Some(node) = stack.pop() {
        match node {
            TypeAnnotation::Union { types, .. }
            | TypeAnnotation::SelfApplied {
                arguments: types, ..
            }
            | TypeAnnotation::Generic {
                parameters: types, ..
            } => stack.extend(types),
            TypeAnnotation::Difference { base, excluded, .. } => {
                stack.push(*base);
                stack.push(*excluded);
            }
            TypeAnnotation::Intersection { left, right, .. } => {
                stack.push(*left);
                stack.push(*right);
            }
            TypeAnnotation::Shape { fields, .. } => {
                stack.extend(fields.into_iter().map(|field| field.value));
            }
            TypeAnnotation::Simple(..)
            | TypeAnnotation::Singleton { .. }
            | TypeAnnotation::SelfType { .. }
            | TypeAnnotation::SelfClass { .. }
            | TypeAnnotation::ClassOf { .. } => {}
        }
    }
}

// ── Pattern walker ───────────────────────────────────────────────────────────

/// Recursively walks a [`Pattern`] tree, calling `f` on every [`Expression`]
/// embedded in it.
///
/// Today the only expression slot in `Pattern` is `BinarySegment::size`.  The
/// walker is defensive: it traverses all container variants (Tuple, Array,
/// List, Map, Constructor, Binary) so that future grammar extensions that add
/// expression slots elsewhere do not silently regress any pass built on this
/// function.
///
/// `pub` (not `pub(crate)`): `beamtalk-language-service` query passes call
/// this from their own crate and cannot use `pub(crate)`.
pub fn walk_pattern<F>(pattern: &Pattern, f: &mut F)
where
    F: FnMut(&Expression),
{
    for_each_pattern_child(pattern, &mut |child| match child {
        PatternChild::Pattern(inner) => walk_pattern(inner, f),
        PatternChild::Size(size) => f(size),
    });
}

/// One direct child of a [`Pattern`]: a nested pattern, or the size
/// expression of a binary segment.
enum PatternChild<'a> {
    Pattern(&'a Pattern),
    Size(&'a Expression),
}

/// Calls `f` on each direct child of `pattern`, in source order (a binary
/// segment's value pattern, then its size).
///
/// The one place that knows what each [`Pattern`] variant holds:
/// [`walk_pattern`] and [`walk_pattern_nodes`] both recurse through it.
fn for_each_pattern_child<'a>(pattern: &'a Pattern, f: &mut dyn FnMut(PatternChild<'a>)) {
    match pattern {
        Pattern::Binary { segments, .. } => {
            for segment in segments {
                f(PatternChild::Pattern(&segment.value));
                if let Some(size) = &segment.size {
                    f(PatternChild::Size(size));
                }
            }
        }
        Pattern::Tuple { elements, .. } => {
            for element in elements {
                f(PatternChild::Pattern(element));
            }
        }
        Pattern::Array { elements, rest, .. } => {
            for element in elements {
                f(PatternChild::Pattern(element));
            }
            if let Some(rest_pattern) = rest {
                f(PatternChild::Pattern(rest_pattern));
            }
        }
        Pattern::List { elements, tail, .. } => {
            for element in elements {
                f(PatternChild::Pattern(element));
            }
            if let Some(tail_pattern) = tail {
                f(PatternChild::Pattern(tail_pattern));
            }
        }
        Pattern::Map { pairs, .. } => {
            for pair in pairs {
                f(PatternChild::Pattern(&pair.value));
            }
        }
        Pattern::Constructor { keywords, .. } => {
            for (_selector, inner) in keywords {
                f(PatternChild::Pattern(inner));
            }
        }
        Pattern::Wildcard(..)
        | Pattern::Literal(..)
        | Pattern::Variable(..)
        | Pattern::Nil(..)
        | Pattern::Type { .. } => {}
    }
}

// ── Expression + pattern walker ──────────────────────────────────────────────

/// One node of [`walk_expression_and_patterns`]: an expression or a pattern.
#[derive(Debug, Clone, Copy)]
pub enum WalkNode<'a> {
    /// An expression node, exactly as [`walk_expression`] visits it.
    Expr(&'a Expression),
    /// A match-arm pattern node (the arm's pattern and every nested pattern).
    Pattern(&'a Pattern),
}

/// [`walk_expression`] that also visits the patterns of every `Match` arm.
///
/// [`walk_expression`] reports expressions only, so a pass that looks for
/// something a pattern carries (the class name of a `Result ok: v` constructor
/// pattern, a `v :: Integer` type pattern) cannot see it. This reports each arm's
/// pattern, then every pattern nested in it, as a [`WalkNode::Pattern`] in
/// pre-order, and walks the size expression of a binary-pattern segment as an
/// ordinary expression subtree.
///
/// A `Match`'s patterns are reported right after the `Match` node itself and
/// before its scrutinee is walked, so the pre-order is *not* source order: a
/// pass whose output order matters sorts what it collects.
pub fn walk_expression_and_patterns<F>(expr: &Expression, f: &mut F)
where
    F: FnMut(WalkNode<'_>),
{
    walk_expression(expr, &mut |e| {
        f(WalkNode::Expr(e));
        match e {
            Expression::Match { arms, .. } => {
                for arm in arms {
                    walk_pattern_nodes(&arm.pattern, f);
                }
            }
            // `{a :: Integer, _} := t` names a class in its pattern (BT-5284).
            Expression::DestructureAssignment { pattern, .. } => walk_pattern_nodes(pattern, f),
            _ => {}
        }
    });
}

/// Pre-order walk of `pattern` and every pattern nested in it, for
/// [`walk_expression_and_patterns`].
fn walk_pattern_nodes<F>(pattern: &Pattern, f: &mut F)
where
    F: FnMut(WalkNode<'_>),
{
    f(WalkNode::Pattern(pattern));
    for_each_pattern_child(pattern, &mut |child| match child {
        PatternChild::Pattern(inner) => walk_pattern_nodes(inner, f),
        PatternChild::Size(size) => walk_expression_and_patterns(size, f),
    });
}

// ── Cascade-expanding send iterator ──────────────────────────────────────────

/// Where a [`SendRef`] sits relative to a cascade.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SendSite {
    /// An ordinary `MessageSend` node that is not a cascade message.
    Plain,
    /// A cascade's first message. The parser folds it into the cascade's
    /// receiver as a whole `MessageSend`; it is reported here, at the cascade,
    /// and not again when the walk reaches that folded node.
    CascadeFirst,
    /// A cascade's second or later message, which the AST stores as a bare
    /// selector and arguments; it never appears as a node of its own.
    CascadeLater,
}

/// Every method in `module`, of either side, with the name of its class: those
/// declared in a class body and standalone `Foo >> bar => ...` definitions.
pub fn methods(module: &Module) -> impl Iterator<Item = (&str, &MethodDefinition, bool)> {
    let declared = module.classes.iter().flat_map(|class| {
        let name = class.name.name.as_str();
        let instance_side = class
            .methods
            .iter()
            .map(move |method| (name, method, false));
        instance_side.chain(
            class
                .class_methods
                .iter()
                .map(move |method| (name, method, true)),
        )
    });
    let standalone = module.method_definitions.iter().map(|def| {
        (
            def.class_name.name.as_str(),
            &def.method,
            def.is_class_method,
        )
    });
    declared.chain(standalone)
}

/// The instance methods of [`methods`].
pub fn instance_methods(module: &Module) -> impl Iterator<Item = (&str, &MethodDefinition)> {
    methods(module)
        .filter(|(_, _, class_side)| !class_side)
        .map(|(class_name, method, _)| (class_name, method))
}

/// One message send, with the receiver it is actually sent to: for a cascade
/// message, the cascade's shared receiver.
#[derive(Debug, Clone, Copy)]
pub struct SendRef<'a> {
    /// The expression the message is sent to.
    pub receiver: &'a Expression,
    /// The message selector.
    pub selector: &'a MessageSelector,
    /// The message arguments.
    pub arguments: &'a [Expression],
    /// Whether the send is a cast (`!`). A later cascade message never is.
    pub is_cast: bool,
    /// Whether, and where, the send is a cascade message.
    pub site: SendSite,
    /// Where a diagnostic about this send is reported: the whole send for a
    /// plain or folded-first cascade send, the message's own span for a later
    /// cascade message (which has no node of its own). The type checker's
    /// `cascade-drops-update` and the `setUp` lint both read this, so they
    /// agree on where a dropped message is (BT-4573).
    pub span: Span,
}

/// The one receiver every message of a cascade is sent to.
///
/// The parser folds a cascade's first message into `Cascade::receiver` as a
/// whole `MessageSend`, so the shared receiver is that send's inner receiver
/// (or `receiver` itself when it is not a send). The later messages are stored
/// as bare selector/arguments, so callers judging them must pair each with
/// this receiver (BT-3716). [`cascade_sends`] does the pairing; codegen reads
/// this for the shared receiver of a cascade it is classifying.
#[must_use]
pub fn cascade_shared_receiver(receiver: &Expression) -> &Expression {
    match receiver {
        Expression::MessageSend {
            receiver: inner, ..
        } => inner,
        other => other,
    }
}

/// Every message of the cascade `expr`, in source order, each paired with the
/// cascade's shared receiver: the folded first message
/// ([`SendSite::CascadeFirst`]) then each later one
/// ([`SendSite::CascadeLater`]). Empty when `expr` is not a cascade.
///
/// The one place that expands a cascade into sends: every pass that judges
/// "what is sent to what" goes through this (or [`walk_sends`]), so none of
/// them can forget the later messages again (BT-3716, BT-3761).
pub fn cascade_sends(expr: &Expression) -> impl Iterator<Item = SendRef<'_>> {
    let parts = match expr {
        Expression::Cascade {
            receiver, messages, ..
        } => Some(cascade_part_sends(receiver, messages)),
        _ => None,
    };
    parts.into_iter().flatten()
}

/// The second and later messages of the cascade `expr`, each paired with the
/// cascade's shared receiver. Empty when `expr` is not a cascade.
///
/// For a pass driven by [`walk_expression`]: the walker already reaches the
/// folded first message as a plain `MessageSend` (it is `Cascade::receiver`),
/// so a pass judging every send visits plain sends there and the later
/// messages here, and judges each message exactly once.
pub fn later_cascade_sends(expr: &Expression) -> impl Iterator<Item = SendRef<'_>> {
    cascade_sends(expr).filter(|s| s.site == SendSite::CascadeLater)
}

/// [`cascade_sends`] for a cascade already taken apart into its `receiver`
/// (the folded first `MessageSend`, or a bare receiver) and its later
/// `messages`, as the type checker holds it.
pub fn cascade_part_sends<'a>(
    receiver: &'a Expression,
    messages: &'a [CascadeMessage],
) -> impl Iterator<Item = SendRef<'a>> {
    let shared = cascade_shared_receiver(receiver);
    let first = match receiver {
        Expression::MessageSend {
            selector,
            arguments,
            is_cast,
            span,
            ..
        } => Some(SendRef {
            receiver: shared,
            selector,
            arguments,
            is_cast: *is_cast,
            site: SendSite::CascadeFirst,
            span: *span,
        }),
        _ => None,
    };
    let later = messages.iter().map(move |msg| SendRef {
        receiver: shared,
        selector: &msg.selector,
        arguments: &msg.arguments,
        is_cast: false,
        site: SendSite::CascadeLater,
        span: msg.span,
    });
    first.into_iter().chain(later)
}

/// One step of [`walk_expression_and_sends`].
#[derive(Debug, Clone, Copy)]
pub enum WalkEvent<'a> {
    /// An expression node, exactly as [`walk_expression`] visits it.
    Expr(&'a Expression),
    /// A message send, cascades expanded (see [`walk_sends`]).
    Send(SendRef<'a>),
}

/// [`walk_expression`] that also reports every message send as a
/// [`WalkEvent::Send`], immediately after the node that carries it: each
/// `MessageSend` node once, and each cascade's messages (first included,
/// paired with the shared receiver) at the `Cascade` node. A cascade's folded
/// first `MessageSend` is still visited as a [`WalkEvent::Expr`] but is not
/// reported as a second send.
///
/// For passes that need sends and other nodes (field accesses, assignments)
/// in one ordered walk; [`walk_sends`] is the sends-only form.
pub fn walk_expression_and_sends<F>(expr: &Expression, f: &mut F)
where
    F: FnMut(WalkEvent<'_>),
{
    // A cascade is visited before its receiver (pre-order), so its folded
    // first send is known by identity by the time the walk reaches it.
    let mut cascade_firsts: std::collections::HashSet<*const Expression> =
        std::collections::HashSet::new();
    walk_expression(expr, &mut |e| {
        f(WalkEvent::Expr(e));
        match e {
            Expression::Cascade { receiver, .. } => {
                cascade_firsts.insert(std::ptr::from_ref::<Expression>(receiver));
                for send in cascade_sends(e) {
                    f(WalkEvent::Send(send));
                }
            }
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                is_cast,
                span,
            } if !cascade_firsts.contains(&std::ptr::from_ref(e)) => {
                f(WalkEvent::Send(SendRef {
                    receiver,
                    selector,
                    arguments,
                    is_cast: *is_cast,
                    site: SendSite::Plain,
                    span: *span,
                }));
            }
            _ => {}
        }
    });
}

/// Every message send in `expr` (nested blocks included), in pre-order, with
/// cascades expanded: each message of a cascade is reported once, paired with
/// the cascade's shared receiver.
pub fn walk_sends<F>(expr: &Expression, f: &mut F)
where
    F: FnMut(SendRef<'_>),
{
    walk_expression_and_sends(expr, &mut |event| {
        if let WalkEvent::Send(send) = event {
            f(send);
        }
    });
}

/// Walks all expressions in every statement sequence of a module (pre-order).
///
/// Equivalent to calling `walk_expression` on every expression in every
/// sequence yielded by [`for_each_expr_seq`]. Use this when a pass needs
/// to visit every expression node in the module without any sequence-level
/// awareness.
pub(crate) fn walk_module<F>(module: &Module, f: &mut F)
where
    F: FnMut(&Expression),
{
    for_each_expr_seq(module, |seq| {
        for stmt in seq {
            walk_expression(&stmt.expression, f);
        }
    });
    // BT-5026: state defaults and the provided-method bodies
    // that have no flattened copy (`Module::unused_protocol_provided_methods`)
    // are not statement sequences of
    // `for_each_expr_seq`, but the validators built on this walker must see
    // them (`state: w = AbstractThing new`).
    for default in module.state_default_exprs() {
        walk_expression(default, f);
    }
    for method in module.unused_protocol_provided_methods() {
        for stmt in &method.body {
            walk_expression(&stmt.expression, f);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_helpers::test_support::parse_bt;

    /// BT-6523: the two body-annotation visitors see the same positions.
    #[test]
    fn expr_type_annotation_visitors_agree() {
        let mut expr =
            first_module_expr("[:a :: Integer :b | c :: String := a. [:d :: Symbol | d] value: b]");
        let mut seen = Vec::new();
        walk_expression(&expr, &mut |e| {
            for_each_expr_type_annotation(e, &mut |ty| seen.push(ty.type_name()));
        });
        let mut seen_mut = Vec::new();
        walk_expression_mut(&mut expr, &mut |e| {
            for_each_expr_type_annotation_mut(e, &mut |ty| seen_mut.push(ty.type_name()));
        });
        seen.sort();
        seen_mut.sort();
        assert_eq!(seen, vec!["Integer", "String", "Symbol"]);
        assert_eq!(seen, seen_mut);
    }

    /// Returns the first module-level expression from `source`.
    ///
    /// Panics if the module has no top-level expressions.
    fn first_module_expr(source: &str) -> Expression {
        let module = parse_bt(source);
        module
            .expressions
            .first()
            .expect("expected at least one module-level expression")
            .expression
            .clone()
    }

    /// Counts how many nodes `walk_expression` visits when walking `expr`.
    fn count_visits(expr: &Expression) -> usize {
        let mut count = 0;
        walk_expression(expr, &mut |_| count += 1);
        count
    }

    /// Counts how many times `for_each_expr_seq` invokes its callback,
    /// and the total number of statements summed across all sequences.
    fn for_each_tally(module: &Module) -> (usize, usize) {
        let mut calls = 0;
        let mut stmts = 0;
        for_each_expr_seq(module, |seq| {
            calls += 1;
            stmts += seq.len();
        });
        (calls, stmts)
    }

    // ── for_each_expr_seq ────────────────────────────────────────────────

    #[test]
    fn for_each_visits_module_expressions_once() {
        let module = parse_bt("1\n2\n3\n");
        let (calls, stmts) = for_each_tally(&module);
        assert_eq!(calls, 1, "only module.expressions should produce a call");
        assert_eq!(stmts, 3, "all three module-level statements should be seen");
    }

    #[test]
    fn for_each_visits_empty_module_once() {
        let module = parse_bt("Object subclass: Empty\n");
        let (calls, stmts) = for_each_tally(&module);
        assert_eq!(
            calls, 1,
            "module.expressions is always visited (even if empty)"
        );
        assert_eq!(stmts, 0);
    }

    #[test]
    fn for_each_visits_each_instance_method_body() {
        let module = parse_bt("Object subclass: C\n  one => 1\n  two => 2\n");
        let (calls, _) = for_each_tally(&module);
        assert_eq!(calls, 3, "1 module + 2 instance methods");
    }

    #[test]
    fn for_each_visits_each_class_method_body() {
        let module = parse_bt("Object subclass: C\n  class makeOne => 1\n  class makeTwo => 2\n");
        let (calls, _) = for_each_tally(&module);
        assert_eq!(calls, 3, "1 module + 2 class methods");
    }

    #[test]
    fn for_each_visits_standalone_method_definitions() {
        let module = parse_bt("String >> shout => self\nString >> hush => self\n");
        let (calls, _) = for_each_tally(&module);
        assert_eq!(calls, 3, "1 module + 2 standalone methods");
    }

    #[test]
    fn for_each_visits_all_sequence_kinds() {
        let module = parse_bt(
            "42\n\
             Object subclass: C\n  \
                 inst => 1\n  \
                 class cls => 2\n\
             String >> ext => self\n",
        );
        let (calls, stmts) = for_each_tally(&module);
        // 1 (module) + 1 instance + 1 class + 1 standalone = 4 callbacks.
        assert_eq!(calls, 4);
        // 1 module-level stmt + 3 single-stmt method bodies = 4 stmts.
        assert_eq!(stmts, 4);
    }

    // ── walk_expression: leaf nodes ─────────────────────────────────────

    #[test]
    fn walk_visits_literal_once() {
        let expr = first_module_expr("42\n");
        assert!(matches!(expr, Expression::Literal(..)));
        assert_eq!(count_visits(&expr), 1);
    }

    #[test]
    fn walk_visits_identifier_once() {
        let module = parse_bt("x := 1\nx\n");
        let ident = module.expressions[1].expression.clone();
        assert!(matches!(ident, Expression::Identifier(..)));
        assert_eq!(count_visits(&ident), 1);
    }

    // ── walk_expression: recursive branches ─────────────────────────────

    #[test]
    fn walk_message_send_visits_receiver_and_arguments() {
        // `1 + 2` → MessageSend with receiver=1 and one argument=2 → 3 visits.
        let expr = first_module_expr("1 + 2\n");
        assert!(matches!(expr, Expression::MessageSend { .. }));
        assert_eq!(count_visits(&expr), 3);
    }

    #[test]
    fn walk_block_visits_body_statements() {
        // Block `[1. 2]` has two body statements → 1 (Block) + 2 leaves = 3.
        let expr = first_module_expr("[1. 2]\n");
        assert!(matches!(expr, Expression::Block(_)));
        assert_eq!(count_visits(&expr), 3);
    }

    #[test]
    fn walk_assignment_visits_target_and_value() {
        // `x := 1` → Assignment + target Identifier + value Literal = 3.
        let expr = first_module_expr("x := 1\n");
        assert!(matches!(expr, Expression::Assignment { .. }));
        assert_eq!(count_visits(&expr), 3);
    }

    #[test]
    fn walk_destructure_assignment_visits_value() {
        // `{a, b} := someTuple` → DestructureAssignment + value Identifier = 2.
        // (The pattern is not an Expression and is not walked.)
        let expr = first_module_expr("{a, b} := someTuple\n");
        assert!(matches!(expr, Expression::DestructureAssignment { .. }));
        assert_eq!(count_visits(&expr), 2);
    }

    #[test]
    fn walk_return_visits_value() {
        // `^42` only parses inside a method body.
        let module = parse_bt("Object subclass: C\n  m => ^42\n");
        let body = &module.classes[0].methods[0].body;
        let expr = body[0].expression.clone();
        assert!(matches!(expr, Expression::Return { .. }));
        assert_eq!(count_visits(&expr), 2);
    }

    #[test]
    fn walk_cascade_visits_receiver_and_message_arguments() {
        // The parser stores the first message as part of the cascade receiver
        // (a MessageSend), and the remaining cascaded messages in `messages`.
        // For `obj foo: 1; bar: 2`:
        //   - Cascade node                              (1 visit)
        //   - receiver = `obj foo: 1` MessageSend      → 3 visits
        //       (MessageSend itself, obj, literal 1)
        //   - messages = [`bar: 2`] → arg literal `2`   (1 visit)
        // Total = 5.
        let expr = first_module_expr("obj foo: 1; bar: 2\n");
        assert!(matches!(expr, Expression::Cascade { .. }));
        assert_eq!(count_visits(&expr), 5);
    }

    /// `(receiver rendering, selector, is_cast, site)` of every send in `src`.
    fn sends_of(src: &str) -> Vec<(String, String, bool, SendSite)> {
        let expr = first_module_expr(src);
        let mut sends = Vec::new();
        walk_sends(&expr, &mut |s| {
            let receiver = match s.receiver {
                Expression::Identifier(id) => id.name.to_string(),
                Expression::MessageSend { selector, .. } => format!("<{}>", selector.name()),
                other => format!("{other:?}"),
            };
            sends.push((receiver, s.selector.name().to_string(), s.is_cast, s.site));
        });
        sends
    }

    #[test]
    fn walk_sends_expands_a_cascade_once_with_the_shared_receiver() {
        assert_eq!(
            sends_of("obj foo: 1; bar: 2; baz\n"),
            vec![
                ("obj".into(), "foo:".into(), false, SendSite::CascadeFirst),
                ("obj".into(), "bar:".into(), false, SendSite::CascadeLater),
                ("obj".into(), "baz".into(), false, SendSite::CascadeLater),
            ]
        );
    }

    #[test]
    fn walk_sends_cascade_receiver_chain_is_an_ordinary_send() {
        // `obj make foo; bar` cascades to the result of `obj make`.
        assert_eq!(
            sends_of("obj make foo; bar\n"),
            vec![
                ("<make>".into(), "foo".into(), false, SendSite::CascadeFirst),
                ("<make>".into(), "bar".into(), false, SendSite::CascadeLater),
                ("obj".into(), "make".into(), false, SendSite::Plain),
            ]
        );
    }

    #[test]
    fn walk_sends_reports_plain_sends_in_nested_blocks_and_cascade_arguments() {
        assert_eq!(
            sends_of("obj foo; bar: [x baz]\n"),
            vec![
                ("obj".into(), "foo".into(), false, SendSite::CascadeFirst),
                ("obj".into(), "bar:".into(), false, SendSite::CascadeLater),
                ("x".into(), "baz".into(), false, SendSite::Plain),
            ]
        );
    }

    #[test]
    fn walk_expression_and_sends_visits_every_node_once() {
        let expr = first_module_expr("obj foo: 1; bar: 2\n");
        let (mut nodes, mut sends) = (0, 0);
        walk_expression_and_sends(&expr, &mut |event| match event {
            WalkEvent::Expr(_) => nodes += 1,
            WalkEvent::Send(_) => sends += 1,
        });
        assert_eq!(nodes, count_visits(&expr));
        assert_eq!(sends, 2);
    }

    #[test]
    fn cascade_sends_is_empty_for_a_non_cascade() {
        let expr = first_module_expr("obj foo\n");
        assert_eq!(cascade_sends(&expr).count(), 0);
    }

    #[test]
    fn walk_parenthesized_visits_inner() {
        // `(42)` → Parenthesized + Literal = 2.
        let expr = first_module_expr("(42)\n");
        assert!(matches!(expr, Expression::Parenthesized { .. }));
        assert_eq!(count_visits(&expr), 2);
    }

    #[test]
    fn walk_field_access_visits_receiver() {
        // `self.x` → FieldAccess + receiver Identifier = 2. Only valid inside a method.
        let module = parse_bt("Object subclass: C\n  state: x = 0\n  m => self.x\n");
        let expr = module.classes[0].methods[0].body[0].expression.clone();
        assert!(matches!(expr, Expression::FieldAccess { .. }));
        assert_eq!(count_visits(&expr), 2);
    }

    #[test]
    fn walk_match_without_guard_visits_value_and_arm_body() {
        // `x match: [_ -> 1]` → Match + value(x) + arm body(1) = 3.
        let expr = first_module_expr("x match: [_ -> 1]\n");
        assert!(matches!(expr, Expression::Match { .. }));
        assert_eq!(count_visits(&expr), 3);
    }

    #[test]
    fn walk_match_with_guard_visits_guard_and_body() {
        // The parser stores the guard as the *inner* expression of the
        // `when: [...]` block, not the surrounding block itself. For
        // `x match: [_ when: [true] -> 1]`:
        //   - Match node     (1)
        //   - value `x`      (1)
        //   - guard `true`   (1, literal — block wrapping is stripped)
        //   - body `1`       (1)
        // Total = 4.
        let expr = first_module_expr("x match: [_ when: [true] -> 1]\n");
        assert!(matches!(expr, Expression::Match { .. }));
        assert_eq!(count_visits(&expr), 4);
    }

    #[test]
    fn walk_map_literal_visits_keys_and_values() {
        // `#{#a => 1, #b => 2}` → MapLiteral + 2 keys + 2 values = 5.
        let expr = first_module_expr("#{#a => 1, #b => 2}\n");
        assert!(matches!(expr, Expression::MapLiteral { .. }));
        assert_eq!(count_visits(&expr), 5);
    }

    #[test]
    fn walk_list_literal_visits_elements() {
        // `#(1, 2, 3)` → ListLiteral + 3 elements = 4. No tail.
        let expr = first_module_expr("#(1, 2, 3)\n");
        let tail_is_none = matches!(&expr, Expression::ListLiteral { tail: None, .. });
        assert!(tail_is_none);
        assert_eq!(count_visits(&expr), 4);
    }

    #[test]
    fn walk_list_literal_with_tail_visits_tail() {
        // `#(1 | rest)` → ListLiteral + element(1) + tail(rest) = 3.
        let expr = first_module_expr("#(1 | rest)\n");
        let tail_is_some = matches!(&expr, Expression::ListLiteral { tail: Some(_), .. });
        assert!(tail_is_some);
        assert_eq!(count_visits(&expr), 3);
    }

    #[test]
    fn walk_array_literal_visits_elements() {
        // `#[1, 2, 3]` → ArrayLiteral + 3 elements = 4.
        let expr = first_module_expr("#[1, 2, 3]\n");
        assert!(matches!(expr, Expression::ArrayLiteral { .. }));
        assert_eq!(count_visits(&expr), 4);
    }

    #[test]
    fn walk_string_interpolation_visits_only_interpolated_segments() {
        // `"hi {name}!"` → StringInterpolation + interpolated identifier(name) = 2.
        // Literal text segments are not Expression nodes and are not visited.
        let expr = first_module_expr("\"hi {name}!\"\n");
        assert!(matches!(expr, Expression::StringInterpolation { .. }));
        assert_eq!(count_visits(&expr), 2);
    }

    // ── walk_module ─────────────────────────────────────────────────────

    #[test]
    fn walk_module_visits_expressions_across_all_sequences() {
        // 1 module-level literal (1 visit)
        // + instance method body `1 + 2` (3 visits)
        // + class method body `99` (1 visit)
        // + standalone method body `self` (1 visit, identifier)
        // = 6 visits total.
        let module = parse_bt(
            "42\n\
             Object subclass: C\n  \
                 add => 1 + 2\n  \
                 class makeIt => 99\n\
             String >> ext => self\n",
        );
        let mut count = 0;
        walk_module(&module, &mut |_| count += 1);
        assert_eq!(count, 6);
    }

    // ── walk_expression_mut ─────────────────────────────────────────────

    /// Counts visits via `walk_expression_mut`, mirroring `count_visits` —
    /// asserts the mutable walker visits exactly as many nodes as the
    /// read-only one for the same tree shape.
    fn count_visits_mut(expr: &mut Expression) -> usize {
        let mut count = 0;
        walk_expression_mut(expr, &mut |_| count += 1);
        count
    }

    #[test]
    fn walk_mut_visit_count_matches_read_only_walker() {
        let mut expr = first_module_expr("x := 1\n");
        assert_eq!(count_visits_mut(&mut expr), 3);
    }

    #[test]
    fn walk_mut_can_rewrite_a_nested_assignment_type_annotation() {
        // `[ y :: Integer := 1 ]` — a block body containing a typed
        // assignment. Descends into the block (mirroring `walk_expression`'s
        // descend-into-blocks behaviour) and rewrites the nested
        // `Assignment`'s type annotation in place.
        let mut expr = first_module_expr("[ y :: Integer := 1 ]\n");
        let mut rewrites = 0;
        walk_expression_mut(&mut expr, &mut |node| {
            if let Expression::Assignment {
                type_annotation: Some(ty),
                ..
            } = node
            {
                *ty = crate::ast::TypeAnnotation::simple("Replaced", ty.span());
                rewrites += 1;
            }
        });
        assert_eq!(rewrites, 1, "expected exactly one Assignment rewritten");

        let Expression::Block(block) = &expr else {
            panic!("expected a Block expression");
        };
        let Expression::Assignment {
            type_annotation: Some(ty),
            ..
        } = &block.body[0].expression
        else {
            panic!("expected the block's sole statement to be a typed Assignment");
        };
        assert!(matches!(ty, crate::ast::TypeAnnotation::Simple(id) if id.name == "Replaced"));
    }

    // ── walk_expression_and_patterns ─────────────────────────────────────

    #[test]
    fn walk_expression_and_patterns_reports_constructor_patterns_in_a_tuple() {
        // `Result` and `Wrapper` appear only inside a match-arm tuple pattern,
        // which `walk_expression` alone never reports.
        let module = parse_bt(
            "Object subclass: C\n  f: x =>\n    x match: [\n      {Result ok: v, Wrapper value: w} -> v;\n      _ -> nil]\n",
        );
        let mut classes = Vec::new();
        let mut exprs = 0;
        for_each_expr_seq(&module, |seq| {
            for stmt in seq {
                walk_expression_and_patterns(&stmt.expression, &mut |node| match node {
                    WalkNode::Expr(_) => exprs += 1,
                    WalkNode::Pattern(Pattern::Constructor { class, .. }) => {
                        classes.push(class.name.to_string());
                    }
                    WalkNode::Pattern(_) => {}
                });
            }
        });
        assert_eq!(classes, ["Result", "Wrapper"]);
        assert!(exprs > 0, "expression nodes are still reported");
    }

    #[test]
    fn walk_expression_and_patterns_reports_type_patterns_in_a_destructure() {
        let module = parse_bt("Object subclass: C\n  f: x =>\n    {_, n :: Integer} := x\n    n\n");
        let mut classes = Vec::new();
        for_each_expr_seq(&module, |seq| {
            for stmt in seq {
                walk_expression_and_patterns(&stmt.expression, &mut |node| {
                    if let WalkNode::Pattern(Pattern::Type { class, .. }) = node {
                        classes.push(class.name.to_string());
                    }
                });
            }
        });
        assert_eq!(classes, ["Integer"]);
    }

    // ── children_in_source_order / CursorBound ────────────────────────────

    #[test]
    fn children_are_in_source_order_for_the_variants_a_cursor_descends_through() {
        // Receiver, then arguments.
        let send = first_module_expr("a foo: b bar: c\n");
        let names: Vec<_> = children_in_source_order(&send)
            .iter()
            .map(|c| matches!(c, Expression::Identifier(id) if ["a", "b", "c"].contains(&id.name.as_str())))
            .collect();
        assert_eq!(names, [true, true, true]);

        // A list literal: elements, then the tail; a leaf has no children.
        let list = first_module_expr("#(1, 2)\n");
        assert_eq!(children_in_source_order(&list).len(), 2);
        let leaf = first_module_expr("42\n");
        assert!(children_in_source_order(&leaf).is_empty());
    }

    #[test]
    fn children_agree_with_walk_expression_node_count() {
        // `walk_expression` is built on `for_each_child`, so the two never drift:
        // every node but the root is some node's child.
        let expr = first_module_expr("x := (a foo: [ :y | y bar ] baz: #{1 => 2}) qux\n");
        let mut via_children = 0;
        let mut stack = vec![&expr];
        while let Some(e) = stack.pop() {
            via_children += 1;
            stack.extend(children_in_source_order(e));
        }
        assert_eq!(via_children, count_visits(&expr));
    }

    #[test]
    fn cursor_bound_names_the_cursor_at_end_of_token_rule() {
        let span = Span::new(10, 15);
        // On the token.
        for bound in [
            CursorBound::Within,
            CursorBound::Touching,
            CursorBound::Trailing,
        ] {
            assert!(bound.contains(span, 10), "{bound:?} start");
            assert!(bound.contains(span, 14), "{bound:?} last char");
            assert!(!bound.contains(span, 9), "{bound:?} before");
        }
        // Just after the last character (cursor at the end of the token).
        assert!(!CursorBound::Within.contains(span, 15));
        assert!(CursorBound::Touching.contains(span, 15));
        assert!(CursorBound::Trailing.contains(span, 15));
        // One further (the space after the token).
        assert!(!CursorBound::Touching.contains(span, 16));
        assert!(CursorBound::Trailing.contains(span, 16));
        assert!(!CursorBound::Trailing.contains(span, 17));
    }
}
