// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Control-flow narrowing and divergence type inference.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Covers `Expression::Match` (arm-type union with nil/class-pattern
//! residual narrowing, ADR 0107 Phase A), pattern-variable binding shared
//! with `DestructureAssignment`, early-return narrowing after a diverging
//! `ifTrue:`/`ifFalse:` guard (ADR 0068 Phase 1g), and the `Never`/divergence
//! detection ([`Self::block_diverges`]) that narrowing depends on.

use crate::ast::{
    Expression, Literal, MapPatternDefault, MatchArm, MessageSelector, Pattern, WellKnownSelector,
};
use crate::semantic_analysis::block_facts::arm_outer_writes;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::type_checker::TypeCx;
use crate::semantic_analysis::type_checker::inference::block_outer_writes::{
    DeferredBlockWrite, MatchArmPath,
};
use crate::semantic_analysis::type_checker::narrowing::NarrowingInfo;
use crate::semantic_analysis::type_checker::narrowing::extract::extract_variable_name;
use crate::semantic_analysis::type_checker::narrowing::facts::{Facts, FactsCtx, LoopCondition};
use crate::semantic_analysis::type_checker::narrowing::visitors::{
    block_has_return, block_may_reassign, expr_may_write_fields,
};
use crate::semantic_analysis::type_checker::type_resolver;
use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use crate::semantic_analysis::type_checker::{
    DynamicReason, EnvKey, InferredType, TypeChecker, TypeEnv, TypeStringContext,
};
use crate::source_analysis::Span;

impl TypeChecker {
    /// Bind all named variables in a destructuring `pattern` into `env` as `Dynamic`.
    ///
    /// Delegates to [`crate::semantic_analysis::extract_pattern_bindings`] to walk
    /// all pattern variants (including `Binary` segments) consistently. Wildcards
    /// and literals are skipped; duplicates are silently ignored (the name resolver
    /// already reports them as errors earlier in the pipeline).
    pub(in crate::semantic_analysis::type_checker) fn bind_pattern_vars(
        pattern: &Pattern,
        env: &mut TypeEnv,
    ) {
        let (bindings, _diagnostics) = crate::semantic_analysis::extract_pattern_bindings(pattern);
        for id in bindings {
            env.set_local(
                id.name.clone(),
                InferredType::Dynamic(DynamicReason::Unknown),
            );
        }
    }

    /// Bind the variables of a destructuring assignment from the right-hand
    /// side's type (BT-4487, BT-5351).
    ///
    /// Every plain variable is typed by the one position walk
    /// (`narrow_in_position`), at any depth: a tuple element is typed like
    /// `t at: i` would be (see `infer_literal_index_tuple_at`), a list element
    /// is `T` and a list tail `List(T)` over a `List(T)`, a map value takes its
    /// shape type as is (`Object` included, ADR 0147), and a `Result`
    /// `ok:`/`error:` slot its payload type. Any other `Object`, `Dynamic`,
    /// unresolved-generic or unknown position binds as `Dynamic(Unknown)`:
    /// `Object` is never a useful typed-send target.
    ///
    /// `Nil` is dropped from the right-hand side (a nil value raises
    /// `#pattern_mismatch`). A tuple position needs a `Tuple(..)` of the
    /// pattern's arity, or a union whose every member is one (the element type
    /// is then the per-position union); otherwise its variables stay
    /// `Dynamic`, as [`Self::bind_pattern_vars`] left them. Wildcard and
    /// literal elements bind nothing, and `x :: T` is left to
    /// `bind_annotated_destructure_vars`.
    pub(in crate::semantic_analysis::type_checker) fn bind_destructure_vars(
        &mut self,
        pattern: &Pattern,
        value_ty: &InferredType,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
    ) {
        // Variables are bound by the fallback first so every name is
        // defined; typed positions then overwrite their entry.
        Self::bind_pattern_vars(pattern, env);
        // BT-5351: one position walk types every plain variable (tuple,
        // list, map value, `Result` payload); `x :: T` is left to
        // `bind_annotated_destructure_vars`.
        self.narrow_in_position(pattern, Some(value_ty), false, hierarchy, env);
    }

    /// Apply `x :: T` annotations in a destructuring pattern (BT-5284).
    ///
    /// The annotation is the declared type of the local and wins over any
    /// inferred position type, exactly as in `x :: T := expr`. It is trusted,
    /// not tested at runtime. For a tuple position, or an element of a
    /// collection ([`Self::sequence_positions`]), whose type is known, an
    /// incompatible annotation draws the same assignment-mismatch warning as
    /// `x :: T := expr`.
    pub(in crate::semantic_analysis::type_checker) fn bind_annotated_destructure_vars(
        &mut self,
        pattern: &Pattern,
        value_ty: &InferredType,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
    ) {
        let positions = match pattern {
            Pattern::Tuple { elements, .. } => Self::tuple_positions(
                &Self::non_nil_type(value_ty, &self.structural_cx()),
                elements.len(),
            ),
            Pattern::Array { elements, .. } | Pattern::List { elements, .. } => self
                .sequence_positions(pattern, value_ty, hierarchy)
                .and_then(|(element, _)| element)
                .map(|element| vec![element; elements.len()]),
            _ => None,
        };
        let mut annotated: Vec<(
            &crate::ast::Identifier,
            &crate::ast::Identifier,
            Option<InferredType>,
        )> = Vec::new();
        Self::collect_type_patterns(pattern, &mut |binding, class, idx| {
            let position = match (idx, &positions) {
                (Some(i), Some(p)) => p.get(i).cloned(),
                _ => None,
            };
            annotated.push((binding, class, position));
        });
        for (binding, class, position) in annotated {
            // Resolve like `x :: T := expr` (aliases, protocols, hot-reload
            // alias dependencies), not as a bare class name.
            let declared = self.resolve_pattern_class(class, hierarchy);
            if let Some(position) = position
                && let Some(mismatch) =
                    Self::detect_assignment_type_mismatch(&position, &declared, &self.cx(hierarchy))
            {
                self.emit_assignment_type_mismatch(
                    &mismatch,
                    &position,
                    &declared,
                    hierarchy,
                    binding.span.merge(class.span),
                );
            }
            env.set_local(binding.name.clone(), declared);
        }
    }

    /// Widen the bindings of a top-level map pattern's optional keys
    /// (ADR 0155), once every other rule has typed them: an absent key binds
    /// the default `D`, or `nil`, so a binding of type `T` becomes `T | D`
    /// or `T | Nil`. A `Dynamic` binding stays `Dynamic`. A key that no
    /// closed shape of the scrutinee names is always absent and binds exactly
    /// `D` (or `Nil`). A default that does not fit the pair's `x :: T` draws
    /// a warning.
    pub(in crate::semantic_analysis::type_checker) fn widen_optional_map_key_types(
        &mut self,
        pattern: &Pattern,
        scrutinee_ty: &InferredType,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
    ) {
        let Pattern::Map { pairs, .. } = pattern else {
            return;
        };
        for pair in pairs.iter().filter(|p| p.is_optional()) {
            let default_ty = pair.default.as_ref().map(|(d, _)| match d {
                MapPatternDefault::Literal(lit) => Self::infer_literal(lit),
                MapPatternDefault::Nil => {
                    InferredType::known(WellKnownClass::UndefinedObject.as_str())
                }
                MapPatternDefault::True | MapPatternDefault::False => {
                    InferredType::known(WellKnownClass::Boolean.as_str())
                }
                MapPatternDefault::EmptyMap => InferredType::known("Dictionary"),
            });
            if let (Pattern::Type { class, .. }, Some((_, span)), Some(d)) =
                (&pair.value, &pair.default, &default_ty)
            {
                let declared = self.resolve_pattern_class(class, hierarchy);
                if let Some(mismatch) =
                    Self::detect_assignment_type_mismatch(d, &declared, &self.cx(hierarchy))
                {
                    self.emit_assignment_type_mismatch(&mismatch, d, &declared, hierarchy, *span);
                }
            }
            let name = match &pair.value {
                Pattern::Variable(id) => &id.name,
                Pattern::Type { binding, .. } if binding.name != "_" => &binding.name,
                _ => continue,
            };
            let absent_ty = default_ty
                .unwrap_or_else(|| InferredType::known(WellKnownClass::UndefinedObject.as_str()));
            let always_absent = match &pair.key {
                crate::ast::MapPatternKey::Symbol(key) => {
                    Self::map_key_always_absent(scrutinee_ty, key)
                }
                crate::ast::MapPatternKey::StringLit(_) => false,
            };
            let bound = if always_absent {
                absent_ty
            } else {
                match env.get_local(name) {
                    Some(ty @ (InferredType::Dynamic(_) | InferredType::Never)) => ty,
                    Some(ty) => InferredType::union_of(&[ty, absent_ty]),
                    None => continue,
                }
            };
            env.set_local(name.clone(), bound);
        }
    }

    /// Resolve the class of an `x :: T` pattern like `x :: T := expr` does
    /// (aliases, protocols, hot-reload alias dependencies), not as a bare
    /// class name.
    fn resolve_pattern_class(
        &mut self,
        class: &crate::ast::Identifier,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        super::super::type_resolver::ResolutionContext::new(
            self.alias_registry.as_deref(),
            &self.referenced_aliases,
            Some(hierarchy),
        )
        .resolve_type_annotation(
            &crate::ast::TypeAnnotation::simple(class.name.clone(), class.span),
            &super::super::type_resolver::SubstitutionMap::new(),
            self.protocol_registry.as_deref(),
        )
    }

    /// BT-5332 / BT-5336: narrow every `x :: T` nested inside a composite
    /// match-arm pattern (tuple, list, map value, constructor keyword, array)
    /// like a top-level `x :: T` arm. The runtime class test guarantees `T`
    /// inside the arm; where the scrutinee's type at that position is known
    /// (tuple element, map-shape value, `Result ok:`/`error:` payload) the
    /// binding is `intersect_with_class(position, T)`, exactly as a top-level
    /// arm. Elsewhere it is the bare `T`. A top-level type pattern is
    /// narrowed by `infer_match` itself, from the scrutinee's residual type,
    /// and a top-level variable keeps the arm's own binding (BT-5351 types
    /// nested positions only); `_ :: T` binds nothing.
    fn type_nested_pattern_positions(
        &mut self,
        pattern: &Pattern,
        scrutinee_ty: &InferredType,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
    ) {
        if matches!(pattern, Pattern::Type { .. } | Pattern::Variable(_)) {
            return;
        }
        self.narrow_in_position(pattern, Some(scrutinee_ty), true, hierarchy, env);
    }

    /// Bind a nested `x :: T` to `T`, intersected with the `position` type
    /// where that is known (BT-5332 / BT-5336).
    fn narrow_type_pattern(
        &mut self,
        binding: &crate::ast::Identifier,
        class: &crate::ast::Identifier,
        position: Option<&InferredType>,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
    ) {
        if binding.name == "_" {
            return;
        }
        let declared = self.resolve_pattern_class(class, hierarchy);
        // `Object` is never a useful typed-send target; keep the
        // unchecked `Dynamic` binding, as destructuring does.
        if Self::is_dynamic_position(&declared) {
            return;
        }
        let narrowed = match (position, &declared) {
            (Some(pos), InferredType::Known { class_name, .. })
                if !Self::is_dynamic_position(pos) =>
            {
                let refined = Self::intersect_with_class(pos, class_name, &self.cx(hierarchy));
                // A position disjoint from `T` intersects to `Never`,
                // which would silence every later check on the
                // binding. Keep the bare `T` (BT-5332) instead.
                if matches!(refined, InferredType::Never) {
                    declared
                } else {
                    refined
                }
            }
            _ => declared,
        };
        env.set_local(binding.name.clone(), narrowed);
    }

    /// The type of the elements, if known, and of the rest of a collection
    /// `pattern` over a value of type `position` (BT-5301, BT-7418): a `T` and
    /// a `List(T)` over a `List(T)`. The destructuring form
    /// ([`Pattern::Array`]) reads an `Array(T)` too, and its rest is a
    /// collection of the same class. It names the places of a pair
    /// (`#[name, value] := pair asArray`), where the elements of mixed type are
    /// not all of either type: those stay unknown.
    fn sequence_positions(
        &self,
        pattern: &Pattern,
        position: &InferredType,
        hierarchy: &ClassHierarchy,
    ) -> Option<(Option<InferredType>, InferredType)> {
        let destructures = matches!(pattern, Pattern::Array { .. });
        let sequence = Self::non_nil_type(position, &self.structural_cx());
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = &sequence
        else {
            return None;
        };
        let [element] = type_args.as_slice() else {
            return None;
        };
        if !(WellKnownClass::List.is(class_name)
            || (destructures && WellKnownClass::Array.is(class_name)))
        {
            return None;
        }
        // A recursive alias may stand for a union (ADR 0164).
        let normal = self.cx(hierarchy).head_normal_if_alias(element);
        let mixed = matches!(
            normal.as_ref().unwrap_or(element),
            InferredType::Union { .. }
        );
        let element = (!(destructures && mixed)).then(|| element.clone());
        Some((element, sequence))
    }

    /// Walk `pattern`, which is matched against a value of type `position`
    /// (`None` when unknown), typing its variables from the position (BT-5351):
    /// a plain variable binds the position type (`Dynamic` where the position
    /// is `Object`/`Dynamic`/unknown), and with `narrow_types` each nested
    /// `x :: T` binds `T` intersected with the position. A destructure passes
    /// `false`: its annotations are declarations, applied afterwards by
    /// `bind_annotated_destructure_vars`.
    ///
    /// The walk also emits the map-pattern key warning (BT-5361): each
    /// `Pattern::Map` with a known `position` is checked by
    /// `warn_map_pattern_keys`, so every caller must pass `Some(position)`.
    /// The elements of a pattern over a `List(T)` (or an `Array(T)`, in a
    /// destructuring) have the position `T` ([`Self::sequence_positions`]).
    fn narrow_in_position(
        &mut self,
        pattern: &Pattern,
        position: Option<&InferredType>,
        narrow_types: bool,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
    ) {
        match pattern {
            // A pattern variable always shadows an outer local of its name,
            // so an unknown or `Object` position resets it to `Dynamic`.
            Pattern::Variable(id) => {
                let bound = match position {
                    Some(pos) if !Self::is_dynamic_position(pos) => pos.clone(),
                    _ => InferredType::Dynamic(DynamicReason::Unknown),
                };
                env.set_local(id.name.clone(), bound);
            }
            Pattern::Type { binding, class, .. } if narrow_types => {
                self.narrow_type_pattern(binding, class, position, hierarchy, env);
            }
            Pattern::Tuple { elements, .. } => {
                let positions = position.and_then(|p| {
                    Self::tuple_positions(
                        &Self::non_nil_type(p, &self.structural_cx()),
                        elements.len(),
                    )
                });
                for (i, e) in elements.iter().enumerate() {
                    let pos = positions.as_ref().and_then(|p| p.get(i));
                    self.narrow_in_position(e, pos, narrow_types, hierarchy, env);
                }
            }
            // A segment value has no position type: it shadows as `Dynamic`.
            Pattern::Binary { segments, .. } => {
                for segment in segments {
                    self.narrow_in_position(&segment.value, None, narrow_types, hierarchy, env);
                }
            }
            Pattern::Array {
                elements,
                rest: tail,
                ..
            }
            | Pattern::List { elements, tail, .. } => {
                let (element, sequence) = position
                    .and_then(|p| self.sequence_positions(pattern, p, hierarchy))
                    .unzip();
                let element = element.flatten();
                for e in elements {
                    self.narrow_in_position(e, element.as_ref(), narrow_types, hierarchy, env);
                }
                if let Some(t) = tail {
                    self.narrow_in_position(t, sequence.as_ref(), narrow_types, hierarchy, env);
                }
            }
            Pattern::Map { pairs, .. } => {
                // ADR 0147 / BT-5361: warn on a key no closed shape at this
                // position names, top-level or nested alike.
                if let Some(p) = position {
                    self.warn_map_pattern_keys(pattern, p);
                    self.check_map_pattern_names_internal_field(pairs, p, hierarchy);
                }
                for pair in pairs {
                    let pos = match (&pair.key, position) {
                        (crate::ast::MapPatternKey::Symbol(key), Some(p)) => {
                            Self::map_pattern_value_type(p, key)
                        }
                        _ => None,
                    };
                    match (&pair.value, &pos) {
                        // ADR 0147: a map value binds its shape type as is,
                        // `Object` included.
                        (Pattern::Variable(id), Some(ty)) => {
                            env.set_local(id.name.clone(), ty.clone());
                        }
                        _ => self.narrow_in_position(
                            &pair.value,
                            pos.as_ref(),
                            narrow_types,
                            hierarchy,
                            env,
                        ),
                    }
                }
            }
            Pattern::Constructor {
                class, keywords, ..
            } => {
                // `Result(T, E)` payload slots: `ok:` is `T`, `error:` is `E`.
                let scrutinee = position.map(|p| Self::non_nil_type(p, &self.structural_cx()));
                let args = scrutinee
                    .as_ref()
                    .filter(|_| class.name == "Result")
                    .and_then(Self::result_type_args);
                for (kw, e) in keywords {
                    let pos = args.and_then(|(ok, err)| match kw.name.as_str() {
                        "ok:" => Some(ok),
                        "error:" => Some(err),
                        _ => None,
                    });
                    self.narrow_in_position(e, pos, narrow_types, hierarchy, env);
                }
            }
            _ => {}
        }
    }

    /// Visit every `Pattern::Type` in `pattern`. `idx` is the element index
    /// when the type pattern is a direct element of the top-level tuple.
    fn collect_type_patterns<'p>(
        pattern: &'p Pattern,
        visit: &mut dyn FnMut(
            &'p crate::ast::Identifier,
            &'p crate::ast::Identifier,
            Option<usize>,
        ),
    ) {
        match pattern {
            Pattern::Tuple { elements, .. }
            | Pattern::Array { elements, .. }
            | Pattern::List { elements, .. } => {
                for (i, e) in elements.iter().enumerate() {
                    if let Pattern::Type { binding, class, .. } = e {
                        visit(binding, class, Some(i));
                    } else {
                        Self::collect_type_patterns(e, &mut |b, c, _| visit(b, c, None));
                    }
                }
                if let Pattern::List { tail: Some(t), .. } = pattern {
                    Self::collect_type_patterns(t, &mut |b, c, _| visit(b, c, None));
                }
            }
            Pattern::Map { pairs, .. } => {
                for p in pairs {
                    Self::collect_type_patterns(&p.value, &mut |b, c, _| visit(b, c, None));
                }
            }
            Pattern::Constructor { keywords, .. } => {
                for (_, e) in keywords {
                    Self::collect_type_patterns(e, &mut |b, c, _| visit(b, c, None));
                }
            }
            Pattern::Type { binding, class, .. } => visit(binding, class, None),
            _ => {}
        }
    }

    /// Whether a destructured tuple position must bind as `Dynamic`: it is
    /// `Dynamic`, bare `Object`, or an unresolved type variable — or, for a
    /// union column, any member is (BT-4628).
    fn is_dynamic_position(ty: &InferredType) -> bool {
        match ty.without_exclusion() {
            InferredType::Dynamic(_) | InferredType::TypeVar { .. } => true,
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => class_name == "Object" && type_args.is_empty(),
            InferredType::Union { members, .. } => members.iter().any(Self::is_dynamic_position),
            _ => false,
        }
    }

    /// The arity of a `Tuple(A, B, ...)` type, or of a union whose every
    /// member is a `Tuple` of that one arity; `None` for anything else.
    /// The one rule for "a tuple of known arity" shared by destructure
    /// element typing ([`Self::tuple_positions`]) and the BT-5831
    /// destructure length check.
    pub(in crate::semantic_analysis::type_checker) fn tuple_arity(
        ty: &InferredType,
    ) -> Option<usize> {
        match ty {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } if class_name == "Tuple" && !type_args.is_empty() => Some(type_args.len()),
            InferredType::Union { members, .. } => {
                let mut arities = members.iter().map(Self::tuple_arity);
                let first = arities.next()??;
                arities.all(|a| a == Some(first)).then_some(first)
            }
            _ => None,
        }
    }

    /// Per-position element types of `ty` if it is a `Tuple(..)` of exactly
    /// `arity` positions, or a union of only such tuples (element-wise union).
    fn tuple_positions(ty: &InferredType, arity: usize) -> Option<Vec<InferredType>> {
        if Self::tuple_arity(ty) != Some(arity) {
            return None;
        }
        match ty {
            InferredType::Known { type_args, .. } => Some(type_args.clone()),
            InferredType::Union { members, .. } => {
                let rows: Vec<Vec<InferredType>> = members
                    .iter()
                    .map(|m| Self::tuple_positions(m, arity))
                    .collect::<Option<_>>()?;
                Some(
                    (0..arity)
                        .map(|i| {
                            let col: Vec<InferredType> =
                                rows.iter().map(|r| r[i].clone()).collect();
                            InferredType::union_of(&col)
                        })
                        .collect(),
                )
            }
            _ => None,
        }
    }

    /// Check whether a block's execution cannot fall through to the enclosing
    /// method's next statement.
    ///
    /// A block "diverges" when any of the following hold:
    /// - It contains a non-local return `^expr` (already handled by
    ///   [`block_has_return`]).
    /// - Its body's inferred return type is [`InferredType::Never`] — i.e. the
    ///   last expression is a call to a `-> Never`-returning method such as
    ///   `Object>>error:` or `Object>>notImplemented`.
    /// - Any statement inside the body has — or *contains* as a descendant —
    ///   an expression of inferred type `Never`. This covers both
    ///   `[self error: "…". ^nil]` (trailing `^nil` unreachable) and
    ///   `[logger info: (self error: "…")]` (the diverging call is buried
    ///   in a method-send argument). This walks descendants via
    ///   [`Self::expr_contains_never`], symmetric with the `^`-walker
    ///   [`Self::expr_contains_return`].
    ///
    /// The block's inferred type is read from [`TypeChecker::type_map`] as the
    /// final type-arg of its `Block(...)` representation (populated by
    /// [`Self::infer_block_with_narrowing`]). The block must therefore have
    /// been type-checked already; callers run this after the enclosing
    /// expression has been inferred.
    pub(in crate::semantic_analysis::type_checker) fn block_diverges(
        &self,
        block: &crate::ast::Block,
    ) -> bool {
        if block_has_return(block) {
            return true;
        }
        // Look up the block's type from the type_map; the last type-arg of the
        // `Block(P1, ..., Pn, R)` representation is the body's return type.
        if let Some(InferredType::Known {
            class_name,
            type_args,
            ..
        }) = self.type_map.get(block.span)
            && WellKnownClass::from_str(class_name) == Some(WellKnownClass::Block)
            && let Some(body_ty) = type_args.last()
            && matches!(body_ty, InferredType::Never)
        {
            return true;
        }
        block
            .body
            .iter()
            .any(|stmt| self.expr_contains_never(&stmt.expression))
    }

    /// Recursively check whether `expr` — or any sub-expression — has
    /// inferred type [`InferredType::Never`] in the type map.
    ///
    /// This is the `Never`-typed companion to
    /// [`crate::semantic_analysis::type_checker::narrowing::visitors::expr_contains_return`]: both share the
    /// exhaustive [`crate::ast::visitor`] walker so every sub-expression
    /// variant gets covered. A diverging call such as
    /// `self error: "…"` is detected whether it appears as the whole
    /// statement (`[self error: "…"]`), as a receiver, buried in a message
    /// send argument (`[logger info: (self error: "…")]`), inside a
    /// `DestructureAssignment`, `Match`, `MapLiteral`, `ListLiteral`, etc.
    ///
    /// **Nested block literals are opaque**: a block value is *constructed*,
    /// not *executed*, at this position. Guards like
    /// `[callbacks add: [self error: "later"]]` would otherwise be
    /// mis-classified as diverging even though the outer block still falls
    /// through. This is the [`crate::ast::visitor::Visitor`] default.
    pub(in crate::semantic_analysis::type_checker) fn expr_contains_never(
        &self,
        expr: &Expression,
    ) -> bool {
        use crate::ast::visitor::{Visitor, walk_expr};

        struct Finder<'a> {
            type_map: &'a crate::semantic_analysis::type_checker::TypeMap,
            found: bool,
        }
        impl<'ast> Visitor<'ast> for Finder<'_> {
            fn visit_expr(&mut self, e: &'ast Expression) {
                if self.found {
                    return;
                }
                if matches!(self.type_map.get(e.span()), Some(InferredType::Never)) {
                    self.found = true;
                    return;
                }
                walk_expr(self, e);
            }
            // `visit_block` default (opaque) preserves the rule that
            // inert block literals must NOT count toward divergence.
        }

        let mut finder = Finder {
            type_map: &self.type_map,
            found: false,
        };
        finder.visit_expr(expr);
        finder.found
    }

    /// Remove `UndefinedObject` (nil) from a union type or convert a known type
    /// to itself if it is non-nil — the `isNil ifFalse:` branch type.
    ///
    /// ADR 0102 §2: for a union receiver this routes through the set-theoretic
    /// `difference` operator with `P = UndefinedObject` (nil's type). `"Nil"` is
    /// subtracted alongside the canonical `UndefinedObject` as a defensive alias
    /// — `resolve_type_keyword` should canonicalize to
    /// `"UndefinedObject"`, but downstream callers may encounter `"Nil"` from
    /// BEAM metadata or return-type strings.
    ///
    /// Two behaviours are preserved from the pre-operator implementation:
    /// - **Nil-only-union → `Dynamic` softening.** A union whose members are all
    ///   nil would collapse to `Never` under `difference`; instead it softens to
    ///   `Dynamic(Unknown)` so an unreachable `ifNotNil:` body still compiles.
    /// - **Non-union pass-through.** A non-union type is returned unchanged (we
    ///   cannot make a non-union "more non-nil"), rather than subtracting nil —
    ///   which would turn a bare `UndefinedObject` receiver into `Never`.
    ///
    /// Takes the judgement's context (ADR 0164 §4), whose alias table will
    /// unfold a recursive alias reference; a reference is not a union at its
    /// head, so until then it passes through unchanged.
    pub(in crate::semantic_analysis::type_checker) fn non_nil_type(
        ty: &InferredType,
        cx: &TypeCx<'_>,
    ) -> InferredType {
        match ty {
            // ADR 0164 §4: a recursive alias whose unfolding is a union loses
            // its nil members like any other union.
            InferredType::AliasRef { .. } => match cx.head_normal(ty) {
                normal @ InferredType::Union { .. } => Self::non_nil_type(&normal, cx),
                _ => ty.clone(),
            },
            InferredType::Union { .. } => match Self::without_nil(ty, cx) {
                // Nil-only union collapses to `Never`; soften to `Dynamic`.
                InferredType::Never => InferredType::Dynamic(DynamicReason::Unknown),
                stripped => stripped,
            },
            // If the variable is not a union, narrowing away nil for a non-union
            // type means it stays the same (we can't make it "more non-nil").
            _ => ty.clone(),
        }
    }

    /// Whether `nil` is the only value of type `ty` (BT-7435).
    pub(in crate::semantic_analysis::type_checker) fn is_exactly_nil(
        ty: &InferredType,
        cx: &TypeCx<'_>,
    ) -> bool {
        matches!(ty, InferredType::Known { .. } | InferredType::Union { .. })
            && matches!(Self::without_nil(ty, cx), InferredType::Never)
    }

    /// `ty` without `nil`: `Never` when nothing else is in it.
    fn without_nil(ty: &InferredType, cx: &TypeCx<'_>) -> InferredType {
        let provenance =
            crate::semantic_analysis::type_checker::TypeProvenance::Inferred(Span::default());
        // `P = UndefinedObject | Nil` (both nil spellings).
        let nil = InferredType::simple_union(&["nil", "Nil"]);
        // `nil`/`Nil` are matched by exact equality, not subclassing, so the
        // subtraction stays structural (no hierarchy).
        InferredType::difference(ty, &nil, provenance, &cx.without_hierarchy())
    }

    /// [`Self::resolve_narrowing_variable_type`] with this checker's alias and
    /// protocol registries.
    pub(in crate::semantic_analysis::type_checker) fn narrowing_variable_type(
        &self,
        var_key: &EnvKey,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        Self::resolve_narrowing_variable_type(
            var_key,
            env,
            hierarchy,
            &self.resolution_context(hierarchy),
            self.protocol_registry.as_deref(),
        )
    }

    /// Resolve the current type of a narrowing variable from the environment.
    ///
    /// For locals, this is a simple env lookup. For
    /// [`EnvKey::SelfField`] we prefer a previously
    /// pushed narrowing, falling back to the declared state type resolved
    /// through the class hierarchy when none is present.
    ///
    /// `alias_registry` (ADR 0108) is threaded
    /// through so a `self.field isNil ifFalse: [...]` narrowing check on a
    /// cross-file alias-typed field expands the alias instead of falling
    /// back to an opaque nominal class; `protocol_registry` so a
    /// `P class | Nil` field resolves to a protocol metatype (ADR 0144).
    pub(in crate::semantic_analysis::type_checker) fn resolve_narrowing_variable_type(
        var_key: &EnvKey,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
        aliases: &type_resolver::ResolutionContext<'_>,
        protocol_registry: Option<&ProtocolRegistry>,
    ) -> InferredType {
        // Regular env lookup first (handles locals and previously-narrowed fields).
        if let Some(ty) = env.get(var_key) {
            return ty;
        }
        // For `self.<field>` keys, resolve via the class
        // hierarchy using the `self` binding in the env.
        if let EnvKey::SelfField(field_name) = var_key
            && let Some(InferredType::Known {
                class_name,
                type_args,
                ..
            }) = env.get_local("self")
            && let Some(owner) = hierarchy.field_owner(&class_name, field_name)
            && let Some(field_type) = owner.state_types.get(field_name)
        {
            // BT-7418: in `Gen(Template) subclass: Box` the inherited `field:
            // item :: T` holds a `Template`, as its getter answers one.
            let subst = if owner.name == class_name {
                type_resolver::SubstitutionMap::new()
            } else {
                Self::build_inherited_substitution_map(
                    aliases,
                    hierarchy,
                    &class_name,
                    &type_args,
                    &owner.name,
                )
            };
            return aliases.resolve_declared_type(
                field_type,
                &subst,
                protocol_registry,
                TypeStringContext::Declared,
            );
        }
        InferredType::Dynamic(DynamicReason::Unknown)
    }

    /// Apply early-return narrowing to the environment after a statement.
    ///
    /// Detects `<cond> ifTrue: [<diverge>]` / `ifFalse: [<diverge>]` /
    /// `ifTrue: [<diverge>] ifFalse: [...]` (and the dual) — if the branch
    /// whose test is *not* the one we fall through cannot fall through (either
    /// a non-local return `^` or a diverging call such as `self error: "..."`
    /// whose inferred type is `Never`), the facts the condition proves on the
    /// other path (BT-4710: [`Self::condition_facts`], so `isNil`, `notNil`,
    /// `isKindOf:`, … and `and:` / `or:` chains of them) narrow the rest of
    /// the method. Covers both local variables and synthetic `self.field`
    /// keys via [`Self::resolve_narrowing_variable_type`].
    pub(in crate::semantic_analysis::type_checker) fn apply_early_return_narrowing(
        &mut self,
        expr: &Expression,
        env: &mut TypeEnv,
        hierarchy: &ClassHierarchy,
    ) {
        let Expression::MessageSend {
            receiver,
            selector: selector @ MessageSelector::Keyword(_),
            arguments,
            ..
        } = expr
        else {
            return;
        };
        let is_if_true = selector.well_known() == Some(WellKnownSelector::IfTrue);
        let is_if_false = selector.well_known() == Some(WellKnownSelector::IfFalse);
        let is_if_true_if_false = selector.well_known() == Some(WellKnownSelector::IfTrueIfFalse);
        if !(is_if_true || is_if_false || is_if_true_if_false) {
            return;
        }
        let mut facts = self.condition_facts(receiver, env, hierarchy, FactsCtx::post_guard());
        if facts.when_true.is_empty() && facts.when_false.is_empty() {
            return;
        }
        // BT-4715: don't re-add a field narrowing a fall-through self-send undid.
        if self.fallthrough_may_self_send(receiver, arguments) {
            facts.drop_fields();
        }

        if is_if_true || is_if_true_if_false {
            // In both shapes, the true block is argument 0.
            let Some(Expression::Block(true_block)) = arguments.first() else {
                return;
            };
            if !self.block_diverges(true_block) {
                // BT-4199: the dual `ifTrue: [...] ifFalse: [diverging]` shape —
                // reaching the next statement proves the condition held.
                if is_if_true_if_false {
                    self.narrow_after_diverging_false_block(&facts.when_true, arguments, env);
                }
                return;
            }
            // For `ifTrue:ifFalse:`, execution may reach the next
            // statement through the `ifFalse:` block. If that block
            // reassigns a tested variable (e.g. `[self.user := nil]`
            // or `[x := nil]`), the post-statement narrowing would be
            // unsound — skip it.
            if is_if_true_if_false
                && let Some(Expression::Block(false_block)) = arguments.get(1)
                && facts
                    .when_false
                    .keys()
                    .any(|key| block_may_reassign(false_block, key))
            {
                return;
            }
            // The true block diverges, so any execution reaching the next
            // statement came through the false path.
            facts.when_false.push_onto(env);
        } else if is_if_false {
            // `<receiver> ifFalse: [diverging]` — reaching the next statement
            // proves the condition held.
            let Some(Expression::Block(false_block)) = arguments.first() else {
                return;
            };
            if self.block_diverges(false_block) {
                facts.when_true.push_onto(env);
            }
        }
    }

    /// BT-7336: narrow the environment after `[cond] whileTrue: [...]` (or
    /// `whileFalse:`) by the opposite of what its body starts with. The
    /// condition's last answer is what ended the loop, and nothing runs
    /// between it and the next statement, so unlike a guard's these facts
    /// need no look at the blocks. Only for a loop that is a statement of its
    /// own: in a cascade or a larger expression more code follows it.
    pub(in crate::semantic_analysis::type_checker) fn apply_loop_exit_narrowing(
        &mut self,
        expr: &Expression,
        env: &mut TypeEnv,
        hierarchy: &ClassHierarchy,
    ) {
        let Expression::MessageSend {
            receiver,
            selector,
            arguments,
            is_cast: false,
            ..
        } = expr
        else {
            return;
        };
        let Some(condition) = LoopCondition::of(receiver, selector, arguments) else {
            return;
        };
        let mut facts = self.loop_condition_facts(
            condition.expression,
            !condition.runs_on,
            FactsCtx::post_guard(),
            env,
            hierarchy,
        );
        facts.drop_unbound_locals(env);
        facts.push_onto(env);
    }

    /// BT-4715: can a send to `self`/`super` run on a path that falls through
    /// to the statement after the guard `<receiver> if…: arguments`? That is
    /// the tested expression itself (`(self.f isNil or: [self isStale])`) or
    /// any branch block that does not diverge. A diverging branch never
    /// reaches the next statement, so a self-send in it (`[self log. ^0]`)
    /// leaves the post-guard narrowing intact.
    fn fallthrough_may_self_send(&self, receiver: &Expression, arguments: &[Expression]) -> bool {
        expr_may_write_fields(receiver, &self.type_map, self.protocol_registry.as_deref())
            || arguments.iter().any(|arg| match arg {
                Expression::Block(block) => {
                    !self.block_diverges(block)
                        && expr_may_write_fields(
                            arg,
                            &self.type_map,
                            self.protocol_registry.as_deref(),
                        )
                }
                other => {
                    expr_may_write_fields(other, &self.type_map, self.protocol_registry.as_deref())
                }
            })
    }

    /// BT-4199: `<test> ifTrue: [...] ifFalse: [diverging]` — reaching the
    /// next statement proves the test held, so narrow by the facts true of it
    /// (unless the true block reassigns a tested variable).
    fn narrow_after_diverging_false_block(
        &self,
        when_true: &Facts,
        arguments: &[Expression],
        env: &mut TypeEnv,
    ) {
        let (Some(Expression::Block(true_block)), Some(Expression::Block(false_block))) =
            (arguments.first(), arguments.get(1))
        else {
            return;
        };
        if self.block_diverges(false_block)
            && !when_true
                .keys()
                .any(|key| block_may_reassign(true_block, key))
        {
            when_true.push_onto(env);
        }
    }

    /// The type the tested variable takes in the "complementary" (false)
    /// branch of a narrowing, mirroring `infer_args_with_narrowing`'s
    /// `ifFalse:` arm: an explicit `false_type` (class test /
    /// Result / singleton) if set, else non-nil for `isNil` checks, else
    /// `None` (no useful narrowing — e.g. `class =:=`'s false branch, which
    /// deliberately stays unnarrowed per `ClassTestKind`).
    pub(in crate::semantic_analysis::type_checker) fn early_return_false_branch_type(
        info: &NarrowingInfo,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
        aliases: &type_resolver::ResolutionContext<'_>,
        protocol_registry: Option<&ProtocolRegistry>,
    ) -> Option<InferredType> {
        if let Some(ref false_ty) = info.false_type {
            Some(false_ty.clone())
        } else if info.is_nil_check {
            let current_ty = Self::resolve_narrowing_variable_type(
                &info.variable,
                env,
                hierarchy,
                aliases,
                protocol_registry,
            );
            Some(Self::non_nil_type(&current_ty, &aliases.structural_cx()))
        } else {
            None
        }
    }

    /// Infer a `value match: [...]` / `value matchExhaustive: [...]`
    /// expression as the union of its arm body types — the
    /// `Expression::Match` arm of `infer_expr`'s dispatch.
    ///
    /// `Never`-typed arms are eliminated from the union. An unguarded arm
    /// narrows the scrutinee's residual type for subsequent arms (ADR 0107
    /// Phase A, [`Self::left_by_pattern`]).
    #[allow(clippy::too_many_arguments)] // split from infer_expr's dispatch, mirrors its arity
    pub(in crate::semantic_analysis::type_checker) fn infer_match(
        &mut self,
        value: &Expression,
        arms: &[MatchArm],
        exhaustive: bool,
        span: Span,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
        in_abstract_method: bool,
    ) -> InferredType {
        let scrutinee_ty = self.infer_expr(value, hierarchy, env, in_abstract_method);
        // ADR 0164 §4: a recursive alias reference is matched on its
        // head-normal form, so ADR 0102, 0106 and 0107 apply to it as to the
        // spelled-out union; the residuals keep their inner references.
        let scrutinee_ty = self
            .cx(hierarchy)
            .head_normal_if_alias(&scrutinee_ty)
            .unwrap_or(scrutinee_ty);
        // ADR 0102 §4 (advisory `Warning`) vs.
        // ADR 0106 (opt-in asserted `Error`, `matchExhaustive:`).
        // Distinct from (and does not replace) the
        // pattern-based sealed-constructor check, which still runs
        // separately in `validators::match_validators`.
        if exhaustive {
            self.check_asserted_match_exhaustiveness(&scrutinee_ty, arms, span, hierarchy);
        } else {
            self.check_singleton_match_exhaustiveness(&scrutinee_ty, arms, span, hierarchy);
            // BT-5725: a `Result` variant matched only by a type pattern the
            // scrutinee's type does not guarantee is not covered.
            self.check_result_type_pattern_coverage(&scrutinee_ty, arms, span, hierarchy);
        }

        // ADR 0107 Phase A: a `nil` arm narrows the
        // scrutinee to `UndefinedObject` inside its own body (mirrors
        // `x isNil ifTrue:`), and — when unguarded — removes `Nil`
        // from what subsequent arms see (mirrors `x isNil ifFalse:`'s
        // `non_nil_type`), reusing the exact narrowing algebra
        // already established by `is_nil.rs`. A guarded `nil when:
        // [...] ->` arm does not guarantee coverage, so it does not
        // narrow the residual for later arms (same rule
        // `singleton_match_residual` uses for guarded arms). Only
        // applies when the scrutinee has a stable narrowable key
        // (`extract_variable_name`) — an arbitrary expression
        // scrutinee has nothing to narrow.
        let scrutinee_key = extract_variable_name(value.unwrap_parens());
        let mut residual_scrutinee_ty = scrutinee_ty.clone();
        // BT-7435: what no arm so far has matched. Unlike the residual above,
        // which types the bodies, it is `Never` once nothing is left.
        let mut unmatched_ty = scrutinee_ty;
        let mut paths: Vec<MatchArmPath<'_>> = Vec::new();

        let mut arm_writes: Vec<DeferredBlockWrite> = Vec::new();
        let arm_types: Vec<InferredType> = arms
            .iter()
            .map(|arm| {
                let mut arm_env = env.child();
                Self::bind_pattern_vars(&arm.pattern, &mut arm_env);
                // ADR 0147: map-pattern keys no closed shape names are warned,
                // and the variables typed, by the position walk in
                // `type_nested_pattern_positions` (BT-5351, BT-5361).

                // ADR 0107 Phase A: a `binding :: ClassName`
                // arm narrows `binding` to `ClassName`, computed the
                // same way `isKindOf:`'s true branch does
                // (`intersect_with_class`, shared with
                // `compute_class_narrowing`) — from the scrutinee's
                // *current* residual type, not the original
                // `scrutinee_ty`, so a `Type` arm after an unguarded
                // `nil ->`/`Type` arm sees the narrower residual.
                // Overwrites the `Dynamic` `bind_pattern_vars` (above)
                // just set for `binding`.
                let type_pattern_narrowed =
                    if let Pattern::Type { binding, class, .. } = &arm.pattern {
                        let narrowed = Self::intersect_with_class(
                            &residual_scrutinee_ty,
                            &class.name,
                            &self.cx(hierarchy),
                        );
                        // `_ :: T` (BT-5294) binds nothing to narrow.
                        if binding.name != "_" {
                            arm_env.set_local(binding.name.clone(), narrowed.clone());
                        }
                        Some(narrowed)
                    } else {
                        None
                    };

                if let Some(key) = &scrutinee_key {
                    if matches!(arm.pattern, Pattern::Nil(_)) {
                        arm_env.set(
                            key.clone(),
                            InferredType::known(WellKnownClass::UndefinedObject.as_str()),
                        );
                    } else if let Some(narrowed) = &type_pattern_narrowed {
                        // The scrutinee variable (if it has a stable
                        // name) denotes the same value as `binding` —
                        // give it the identical narrowed type inside
                        // this arm, so `raw match: [path :: String ->
                        // raw ...]` sees `raw` narrowed too, not just
                        // `path`.
                        arm_env.set(key.clone(), narrowed.clone());
                    } else {
                        // Deliberately overwrites whatever
                        // `bind_pattern_vars` (above) just set for
                        // this key: today that's `Dynamic` for
                        // a pattern-bound variable (a nested `x :: T` is
                        // narrowed again afterwards), so the residual
                        // here is strictly more precise.
                        arm_env.set(key.clone(), residual_scrutinee_ty.clone());
                    }
                }
                // BT-5332/BT-5336: nested `x :: T` bindings narrow to `T`
                // (intersected with the position type when known), after the scrutinee-key
                // rewrite above so a nested binding that shadows the
                // scrutinee variable keeps its narrowed type.
                self.type_nested_pattern_positions(
                    &arm.pattern,
                    &residual_scrutinee_ty,
                    hierarchy,
                    &mut arm_env,
                );
                // ADR 0155: an optional key may be absent.
                self.widen_optional_map_key_types(
                    &arm.pattern,
                    &residual_scrutinee_ty,
                    hierarchy,
                    &mut arm_env,
                );
                // Guard sees `binding`/scrutinee already narrowed
                // above (ADR 0107: "scope includes the arm's `when:`
                // guard, not just its body").
                // BT-4650: widenings queued by the arm guard and body name a local in
                // `arm_env`, where a pattern variable may shadow an outer
                // local of the same name. Collect them in a frame of their
                // own and forward only those that name the outer binding.
                let outer_deferred = std::mem::take(&mut self.deferred_block_widenings);
                if let Some(guard) = &arm.guard {
                    self.infer_expr(guard, hierarchy, &mut arm_env, in_abstract_method);
                    // BT-5362: an ordering guard never matches operands it cannot order.
                    self.check_guard_ordering(guard, hierarchy);
                }
                let body_ty =
                    self.infer_expr(&arm.body, hierarchy, &mut arm_env, in_abstract_method);
                let arm_deferred =
                    std::mem::replace(&mut self.deferred_block_widenings, outer_deferred);
                arm_writes.extend(self.writes_of_match_arm(arm, arm_deferred, &arm_env, env));
                if !matches!(unmatched_ty, InferredType::Never) {
                    paths.push(MatchArmPath {
                        arm,
                        env: arm_env,
                        comes_back: !Self::is_return_arm(arm)
                            && !matches!(body_ty, InferredType::Never),
                    });
                }
                if arm.guard.is_none() {
                    let cx = self.cx(hierarchy);
                    unmatched_ty = Self::left_by_pattern(&unmatched_ty, &arm.pattern, &cx);
                    residual_scrutinee_ty =
                        Self::residual_after_arm(residual_scrutinee_ty.clone(), &arm.pattern, &cx);
                }
                // BT-4458: an arm whose body is a bare `^expr` never produces a
                // value for the match — it leaves the enclosing method — so it
                // contributes `Never`, not `expr`'s type. A method whose tail is
                // this match gets those `^` types back in its return type: see
                // [`Self::tail_match_return_types`].
                if Self::is_return_arm(arm) {
                    InferredType::Never
                } else {
                    body_ty
                }
            })
            .collect();
        // The arms exclude each other, so none saw another's writes; the code
        // after the `match:` sees all of them.
        // `matchExhaustive:` asserts that the arms cover the scrutinee, and is an
        // error where they don't.
        let cover = !arm_writes.is_empty()
            && (exhaustive || Self::arms_cover(&unmatched_ty, arms, &self.cx(hierarchy)));
        self.apply_match_arm_writes(&arm_writes, &paths, cover, hierarchy, env);
        if arm_types.is_empty() {
            InferredType::Dynamic(DynamicReason::AmbiguousControlFlow)
        } else {
            InferredType::union_of(&arm_types)
        }
    }

    /// The type the scrutinee, a `residual` before it, has in the arms after an
    /// unguarded arm with `pattern`.
    fn residual_after_arm(
        residual: InferredType,
        pattern: &Pattern,
        cx: &TypeCx<'_>,
    ) -> InferredType {
        if matches!(pattern, Pattern::Nil(_)) {
            return Self::non_nil_type(&residual, cx);
        }
        // No value is left for the arms after a type pattern that covers the
        // scrutinee. After any other pattern that does, they keep the type
        // they had, so that their bodies are still checked.
        match Self::left_by_pattern(&residual, pattern, cx) {
            InferredType::Never if !matches!(pattern, Pattern::Type { .. }) => residual,
            left => left,
        }
    }

    /// What a `match:` arm wrote outside itself. The writes its blocks
    /// `deferred` go on to the enclosing send, except those of a name the
    /// arm's own pattern binds (BT-4650). Answered are the writes that are
    /// only in `arm_env`, which is dropped with the arm (BT-7336); an arm
    /// that is a bare `^` hands none on.
    fn writes_of_match_arm(
        &mut self,
        arm: &MatchArm,
        deferred: Vec<DeferredBlockWrite>,
        arm_env: &TypeEnv,
        env: &TypeEnv,
    ) -> Vec<DeferredBlockWrite> {
        let (bound, _) = crate::semantic_analysis::extract_match_arm_bindings(&arm.pattern);
        self.deferred_block_widenings.extend(
            deferred
                .into_iter()
                .filter(|w| !bound.iter().any(|id| w.is_local(&id.name))),
        );
        if Self::is_return_arm(arm) {
            return Vec::new();
        }
        arm_outer_writes(arm, &|name| env.get_local(name).is_some())
            .into_iter()
            .filter_map(|write| DeferredBlockWrite::of(write, arm_env))
            .collect()
    }

    /// The type of the values of type `ty` that an unguarded arm with
    /// `pattern` leaves to the arms after it: `Never` when it matches them all,
    /// `ty` when what it matches cannot be taken off (a number, a list).
    ///
    /// - a type pattern takes off its class, like `isKindOf:`'s false branch
    ///   (ADR 0102 §5); that is also how a Boolean literal is matched
    ///   (`_ :: True`)
    /// - `nil` and a symbol take off that one value
    /// - a tuple pattern takes off something only where a single element
    ///   decides whether it matches, every other one matching each value of
    ///   its own type: then that element is what a tuple left over lacks
    ///   (BT-7113). With two such elements either may be the one that differs,
    ///   and nothing is known about a tuple left over.
    fn left_by_pattern(ty: &InferredType, pattern: &Pattern, cx: &TypeCx<'_>) -> InferredType {
        // ADR 0164 §4: a recursive alias is matched on its head-normal form, and
        // keeps its name where nothing is taken off.
        if let Some(normal) = cx.head_normal_if_alias(ty) {
            let left = Self::left_by_pattern(&normal, pattern, cx);
            return if left == normal { ty.clone() } else { left };
        }
        let without = |taken: &InferredType| {
            let provenance =
                crate::semantic_analysis::type_checker::TypeProvenance::Inferred(Span::default());
            InferredType::difference(ty, taken, provenance, cx)
        };
        match pattern {
            Pattern::Wildcard(_) | Pattern::Variable(_) => InferredType::Never,
            Pattern::Nil(_) => Self::without_nil(ty, cx),
            Pattern::Type { class, .. } => without(&InferredType::known(class.name.clone())),
            Pattern::Literal(Literal::Symbol(name), _) => {
                without(&InferredType::singleton(name.clone()))
            }
            Pattern::Tuple { elements, .. } => match ty {
                InferredType::Union { members, .. } => {
                    let left: Vec<InferredType> = members
                        .iter()
                        .map(|member| Self::left_by_pattern(member, pattern, cx))
                        .filter(|left| !matches!(left, InferredType::Never))
                        .collect();
                    // `union_of` reads an empty list as "nothing known".
                    if left.is_empty() {
                        InferredType::Never
                    } else {
                        InferredType::union_of(&left)
                    }
                }
                InferredType::Known {
                    class_name,
                    type_args,
                    provenance,
                } if Self::tuple_arity(ty) == Some(elements.len()) => {
                    let mut deciding = type_args
                        .iter()
                        .zip(elements)
                        .map(|(position, element)| Self::left_by_pattern(position, element, cx))
                        .enumerate()
                        .filter(|(_, left)| !matches!(left, InferredType::Never));
                    match (deciding.next(), deciding.next()) {
                        (None, _) => InferredType::Never,
                        (Some((index, left)), None) => {
                            let mut type_args = type_args.clone();
                            type_args[index] = left;
                            InferredType::Known {
                                class_name: class_name.clone(),
                                type_args,
                                provenance: provenance.clone(),
                            }
                        }
                        (Some(_), Some(_)) => ty.clone(),
                    }
                }
                _ => ty.clone(),
            },
            _ => ty.clone(),
        }
    }

    /// BT-4458: is `arm`'s body a bare `^expr` (possibly parenthesised)?
    fn is_return_arm(arm: &MatchArm) -> bool {
        matches!(arm.body.unwrap_parens(), Expression::Return { .. })
    }

    /// BT-4458: the types of the `^` arms of a `match:` that is a method
    /// body's last statement.
    ///
    /// Method return inference reads only the last statement's type, and
    /// [`Self::infer_match`] gives `^` arms `Never`, so without these the
    /// `^` values would drop out of the method's return type: a mismatch
    /// against a declared `-> T` would go unreported, and an all-`^` tail
    /// would infer `-> Never` and make sends to the method count as diverging.
    pub(in crate::semantic_analysis::type_checker) fn tail_match_return_types(
        &self,
        body: &[crate::ast::ExpressionStatement],
    ) -> Vec<InferredType> {
        let Some(Expression::Match { arms, .. }) = body.last().map(|s| &s.expression) else {
            return Vec::new();
        };
        arms.iter()
            .filter(|arm| Self::is_return_arm(arm))
            // `type_map` never records `Dynamic(Unknown)`; an arm with no entry is
            // that, not an arm to drop (dropping it would leave an all-`^` tail
            // as `Never`).
            .map(|arm| {
                self.type_map
                    .get(arm.body.span())
                    .cloned()
                    .unwrap_or(InferredType::Dynamic(DynamicReason::Unknown))
            })
            .collect()
    }
}
