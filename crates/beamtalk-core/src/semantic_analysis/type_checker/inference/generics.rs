// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Generic substitution and method-local type-parameter inference.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Builds and resolves the substitution maps that turn a class's type
//! parameters (`Result(T, E)`) and a method's own local type parameters
//! (`inject:into:`'s `A`) into concrete [`InferredType`]s at a call site,
//! composing through the inheritance chain (ADR 0068 Phase 1b) where the
//! method is inherited from a superclass.

use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::type_checker::TypeCx;
use crate::semantic_analysis::type_checker::type_resolver;
use crate::semantic_analysis::type_checker::{
    CollectedReturn, CollectedReturnKind, DynamicReason, InferredType, TypeChecker, TypeProvenance,
    TypeStringContext,
};
use crate::source_analysis::Span;
use ecow::EcoString;

/// Where a `Self(T1, …, Tn)` return type lands for one receiver class (see
/// [`TypeChecker::self_applied_target`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub(in crate::semantic_analysis::type_checker) enum SelfAppliedTarget {
    /// The receiver's class, with the receiver parameter at `positions[j]`
    /// replaced by `Tj`; its other parameters keep their arguments.
    Receiver(Vec<usize>),
    /// The receiver's class has no type parameters and inherits the
    /// declaring class unparameterised (`Tuple`, `Binary`): the bare
    /// receiver class, as plain `Self` gives.
    Raw,
    /// The receiver's class fixes a declaring-class parameter
    /// (`Interval` extends `Collection(Integer)`), or forwards one twice or
    /// nested: the declaring class re-parameterised, `Collection(T1)`.
    Declaring,
}

impl TypeChecker {
    /// Resolve a type parameter through class-level and method-local
    /// substitution maps. Returns the resolved type, or `Dynamic` if
    /// the parameter cannot be resolved.
    ///
    /// Handles nested generics (e.g., `List(E)`) by delegating to
    /// [`type_resolver::resolve_declared_type`], which recursively
    /// resolves inner type params.
    ///
    /// `param` is a structured [`DeclaredType`] rather than a raw
    /// string — the bare-name fast path (`method_subst` → `class_subst` →
    /// known-class → Dynamic) only ever matched a whole-string key anyway
    /// (a `Generic`'s rendered form like `"List(E)"` never appears as a
    /// substitution-map key), so it stays keyed on the `Simple` case; every
    /// other shape (`Generic`, `Union`, …) delegates to the shared resolver.
    pub(in crate::semantic_analysis::type_checker) fn resolve_type_param(
        param: &DeclaredType,
        class_subst: &HashMap<EcoString, InferredType>,
        method_subst: &HashMap<EcoString, InferredType>,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        if let DeclaredType::Simple(name) = param {
            // Check method-local substitution first (e.g., A from inject:into:)
            if let Some(ty) = method_subst.get(name) {
                return ty.clone();
            }
            // Then class-level substitution (e.g., E from List(String))
            if let Some(ty) = class_subst.get(name) {
                return ty.clone();
            }
            // If it's a known class name (e.g., Boolean, Integer), return it directly
            if hierarchy.has_class(name) {
                return InferredType::known(name.clone());
            }
            // Unresolved type param — stay Dynamic
            return InferredType::Dynamic(DynamicReason::UnannotatedParam);
        }
        // Nested generics (e.g., `List(E)`) and every other
        // non-bare shape delegate to the shared substitution-context
        // resolver, which recursively resolves inner type params. Merge
        // `method_subst` over `class_subst` (method-local wins) to match
        // this function's own bare-name precedence above.
        let mut subst: type_resolver::SubstitutionMap = class_subst.clone();
        subst.extend(method_subst.iter().map(|(k, v)| (k.clone(), v.clone())));
        type_resolver::resolve_declared_type_without_aliases(
            param,
            &subst,
            None,
            TypeStringContext::Substitution,
            Some(hierarchy),
        )
    }

    /// Build a substitution map from a class's type parameters and concrete type arguments.
    ///
    /// Given a class like `Result(T, E)` and concrete args `[Integer, IOError]`,
    /// builds `{T → Integer, E → IOError}`.
    ///
    /// Returns an empty map if the class has no type params or the args are empty.
    pub(in crate::semantic_analysis::type_checker) fn build_substitution_map(
        hierarchy: &ClassHierarchy,
        class_name: &str,
        type_args: &[InferredType],
    ) -> HashMap<EcoString, InferredType> {
        let mut map = HashMap::new();
        if type_args.is_empty() {
            return map;
        }
        if let Some(class_info) = hierarchy.get_class(class_name) {
            for (param, arg) in class_info.type_params.iter().zip(type_args.iter()) {
                map.insert(param.clone(), arg.clone());
            }
        }
        map
    }

    /// Build a substitution map that composes through the inheritance chain.
    ///
    /// When a method is inherited from a superclass, the type parameter names in
    /// the method signature refer to the superclass's type params, not the receiver's.
    /// This method walks from `receiver_class` up to `method_class`, composing
    /// the `superclass_type_args` at each level to produce a substitution map
    /// whose keys are the `method_class`'s type params.
    ///
    /// Example: `Collection(E) subclass: Array(E)` with receiver `Array(Integer)`:
    /// - Array's `type_args`: `[Integer]` produces Array's subst: `{E → Integer}`
    /// - Array's `superclass_type_args`: `[ParamRef(0)]` produces Collection's args: `[Integer]`
    /// - Collection's subst: `{E → Integer}` (returned)
    ///
    /// A superclass written without type arguments (`Mid subclass: Leaf(X)`)
    /// leaves its parameters unbound from there up, also one with the name of a
    /// parameter of the subclass.
    ///
    /// Falls back to `build_substitution_map(receiver_class, type_args)` when
    /// `method_class == receiver_class` (no inheritance to compose through).
    ///
    /// A concrete superclass argument is resolved through `aliases`, as
    /// [`type_resolver::super_receiver_type`] does for `super`: a class that
    /// extends `Base(Num)` inherits methods over what `Num` stands for.
    ///
    /// **References:** ADR 0068 Challenge 4
    pub(in crate::semantic_analysis::type_checker) fn build_inherited_substitution_map(
        aliases: &type_resolver::ResolutionContext<'_>,
        hierarchy: &ClassHierarchy,
        receiver_class: &str,
        receiver_type_args: &[InferredType],
        method_class: &str,
    ) -> HashMap<EcoString, InferredType> {
        use crate::semantic_analysis::class_hierarchy::SuperclassTypeArg;

        // Fast path: method is defined on the receiver class itself
        if receiver_class == method_class {
            return Self::build_substitution_map(hierarchy, receiver_class, receiver_type_args);
        }

        // Nothing to compose: neither the receiver nor a class on the way up to
        // `method_class` has type arguments. A non-generic class can fix some,
        // itself or through a superclass (`Leaf` extends `IntArray`, which
        // extends `Collection(Integer)`).
        if receiver_type_args.is_empty()
            && !std::iter::once(receiver_class)
                .chain(
                    hierarchy
                        .superclass_chain(receiver_class)
                        .iter()
                        .map(EcoString::as_str),
                )
                .take_while(|class| *class != method_class)
                .filter_map(|class| hierarchy.get_class(class))
                .any(|info| !info.superclass_type_args.is_empty())
        {
            return HashMap::new();
        }

        // Walk the inheritance chain from receiver to method_class,
        // composing type args at each level.
        let mut current_class = receiver_class.to_string();
        let mut current_args = receiver_type_args.to_vec();
        let mut visited = std::collections::HashSet::new();

        while current_class != method_class {
            if !visited.insert(current_class.clone()) {
                break; // cycle guard
            }

            let Some(info) = hierarchy.get_class(&current_class) else {
                break;
            };

            let Some(ref superclass) = info.superclass else {
                break;
            };

            if info.superclass_type_args.is_empty() {
                // A superclass without type arguments: nothing says what its
                // parameters are, not even one with the name of a parameter of
                // this class, so they stay unbound from here up (BT-7030),
                // until a class further up extends `Base(Integer)`.
                current_args = Vec::new();
                current_class = superclass.to_string();
                continue;
            }

            // Compose: resolve each superclass_type_arg using current_args
            let current_subst =
                Self::build_substitution_map(hierarchy, &current_class, &current_args);
            let mut super_args = Vec::new();
            for sta in &info.superclass_type_args {
                match sta {
                    SuperclassTypeArg::ParamRef { param_index } => {
                        if let Some(arg) = current_args.get(*param_index) {
                            super_args.push(arg.clone());
                        } else {
                            super_args.push(InferredType::Dynamic(DynamicReason::Unknown));
                        }
                    }
                    SuperclassTypeArg::Concrete { declared } => {
                        if let DeclaredType::Simple(name) = declared {
                            // A "concrete" arg that's actually a bare name
                            // matching the current class's own subst keys —
                            // e.g. a param propagated through an edge case
                            // that didn't classify it as `ParamRef` at
                            // construction time. Preserves
                            // lookup-by-whole-name behaviour exactly.
                            if let Some(resolved) = current_subst.get(name) {
                                super_args.push(resolved.clone());
                                continue;
                            }
                        }
                        super_args.push(aliases.resolve_declared_type(
                            declared,
                            &current_subst,
                            None,
                            TypeStringContext::Substitution,
                        ));
                    }
                }
            }

            current_class = superclass.to_string();
            current_args = super_args;
        }

        // Build the final substitution map for the method's defining class
        Self::build_substitution_map(hierarchy, method_class, &current_args)
    }

    /// Where a `Self(T1, …, Tn)` return type declared on `declaring_class`
    /// lands for a receiver of `receiver_class`: the inverse of
    /// [`Self::build_inherited_substitution_map`]'s positional walk. That map
    /// takes receiver arguments to declaring-class parameters; this takes
    /// each declaring-class parameter to the receiver parameter it is
    /// forwarded from, reading the `ParamRef` indices of
    /// `superclass_type_args`; a level that declares none forwards nothing.
    pub(in crate::semantic_analysis::type_checker) fn self_applied_target(
        hierarchy: &ClassHierarchy,
        receiver_class: &str,
        declaring_class: &str,
    ) -> SelfAppliedTarget {
        use crate::semantic_analysis::class_hierarchy::SuperclassTypeArg;

        let Some(receiver_info) = hierarchy.get_class(receiver_class) else {
            return SelfAppliedTarget::Declaring;
        };
        let Some(declaring_info) = hierarchy.get_class(declaring_class) else {
            return SelfAppliedTarget::Declaring;
        };
        // For each parameter of the current class, the receiver parameter it
        // comes from (`None`: fixed, nested or unmapped).
        let mut sources: Vec<Option<usize>> =
            (0..receiver_info.type_params.len()).map(Some).collect();
        // A level fixed a declaring-chain parameter to a type of its own
        // (`Interval` extends `Collection(Integer)`).
        let mut fixed = false;
        let mut current = EcoString::from(receiver_class);
        let mut visited = HashSet::new();
        while current != declaring_class {
            if !visited.insert(current.clone()) {
                return SelfAppliedTarget::Declaring;
            }
            let Some(info) = hierarchy.get_class(&current) else {
                return SelfAppliedTarget::Declaring;
            };
            let Some(superclass) = info.superclass.clone() else {
                return SelfAppliedTarget::Declaring;
            };
            let Some(super_info) = hierarchy.get_class(&superclass) else {
                return SelfAppliedTarget::Declaring;
            };
            let by_name = |name: &EcoString| {
                info.type_params
                    .iter()
                    .position(|p| p == name)
                    .and_then(|i| sources.get(i).copied().flatten())
            };
            sources = if info.superclass_type_args.is_empty() {
                // As in `build_inherited_substitution_map`.
                vec![None; super_info.type_params.len()]
            } else {
                info.superclass_type_args
                    .iter()
                    .map(|arg| match arg {
                        SuperclassTypeArg::ParamRef { param_index } => {
                            sources.get(*param_index).copied().flatten()
                        }
                        SuperclassTypeArg::Concrete {
                            declared: DeclaredType::Simple(name),
                        } if info.type_params.contains(name) => by_name(name),
                        SuperclassTypeArg::Concrete { declared } => {
                            // A nested use of a parameter (`Collection(List(E))`)
                            // is unmappable; anything else is a fixed type.
                            if !declared.mentions_any(&info.type_params) {
                                fixed = true;
                            }
                            None
                        }
                    })
                    .collect()
            };
            current = superclass;
        }
        let mut positions = Vec::with_capacity(declaring_info.type_params.len());
        for i in 0..declaring_info.type_params.len() {
            match sources.get(i).copied().flatten() {
                Some(p) if !positions.contains(&p) => positions.push(p),
                _ => {
                    return if receiver_info.type_params.is_empty() && !fixed {
                        SelfAppliedTarget::Raw
                    } else {
                        SelfAppliedTarget::Declaring
                    };
                }
            }
        }
        SelfAppliedTarget::Receiver(positions)
    }

    /// Does the declared type mention `Self` / `Self class`
    /// *anywhere* in its tree (including, harmlessly, at the top level —
    /// callers reach this check only after already special-casing and
    /// returning on a bare top-level `Self`/`Self class`, so in practice
    /// this only ever fires for the *nested* case)?
    ///
    /// Walks the structured [`DeclaredType`] directly rather than
    /// substring-searching its rendered form.
    pub(in crate::semantic_analysis::type_checker) fn declared_type_contains_self(
        dt: &DeclaredType,
    ) -> bool {
        match dt {
            DeclaredType::SelfType | DeclaredType::SelfClass | DeclaredType::SelfApplied(_) => true,
            DeclaredType::Simple(_) | DeclaredType::Singleton(_) | DeclaredType::ClassOf(_) => {
                false
            }
            DeclaredType::Union(members) => members.iter().any(Self::declared_type_contains_self),
            DeclaredType::Generic { parameters, .. } => {
                parameters.iter().any(Self::declared_type_contains_self)
            }
            DeclaredType::Shape { fields, .. } => fields
                .iter()
                .any(|f| Self::declared_type_contains_self(&f.value)),
            DeclaredType::Difference { base, excluded } => {
                Self::declared_type_contains_self(base)
                    || Self::declared_type_contains_self(excluded)
            }
            DeclaredType::Intersection { left, right } => {
                Self::declared_type_contains_self(left) || Self::declared_type_contains_self(right)
            }
        }
    }

    /// The names in a `Block(..., Result)` parameter's result slot, each with what
    /// the argument block's result says it is: the whole result for a bare name
    /// (`R`), the type argument in the same place for a generic (`List(R)`, BT-7388), at
    /// any depth.
    /// A result of another class, or without type arguments, says nothing: `Dynamic`.
    fn block_result_bindings(
        declared: &DeclaredType,
        actual: &InferredType,
    ) -> Vec<(EcoString, InferredType)> {
        match declared {
            DeclaredType::Simple(name) => vec![(name.clone(), actual.clone())],
            DeclaredType::Generic { base, parameters } => {
                let type_args: &[InferredType] = match actual.without_exclusion() {
                    InferredType::Known {
                        class_name,
                        type_args,
                        ..
                    } if class_name == base => type_args,
                    _ => &[],
                };
                let unknown = InferredType::Dynamic(DynamicReason::Unknown);
                parameters
                    .iter()
                    .enumerate()
                    .flat_map(|(i, parameter)| {
                        Self::block_result_bindings(parameter, type_args.get(i).unwrap_or(&unknown))
                    })
                    .collect()
            }
            _ => Vec::new(),
        }
    }

    /// Infer method-local type parameters from call-site arguments.
    ///
    /// Extracts type params from ANY parametric parameter type — e.g., `Block(T, R)`,
    /// `Result(T, E)`, `Array(T)`, `Dictionary(K, V)`. For each declared type parameter
    /// in the param type, if it is method-local (not a class-level type param and not a
    /// known class name), it is matched positionally against the argument's actual `type_args`.
    ///
    /// ADR 0164 §5: with `aliases`, a declared parameter type is read with
    /// its aliases expanded first ([`AliasRegistry::expand_structural`]), so
    /// `x :: Option(T)` is matched as `T | Nil`; a union whose one type
    /// variable is method-local binds it to the argument less the union's
    /// other members (`Integer | Nil` against `T | Nil` binds `T := Integer`).
    ///
    /// [`AliasRegistry::expand_structural`]: crate::semantic_analysis::alias_registry::AliasRegistry::expand_structural
    #[allow(clippy::too_many_lines)] // one pass per parameter shape: bare, union, `Block`, generic
    pub(in crate::semantic_analysis::type_checker) fn infer_method_local_params(
        method: &crate::semantic_analysis::class_hierarchy::MethodInfo,
        arg_types: &[InferredType],
        class_subst: &HashMap<EcoString, InferredType>,
        hierarchy: &ClassHierarchy,
        class_name: &str,
        aliases: Option<&AliasRegistry>,
    ) -> HashMap<EcoString, InferredType> {
        let cx = TypeCx::detached_without_protocols(
            Some(hierarchy),
            aliases,
            "only subtracts a union's named members from the argument, which conformance has no part in",
        );
        let mut method_subst = HashMap::new();
        // Bindings observed in a `Block(..., R)` param's *result* slot, kept
        // apart from argument-position bindings so alternative arms sharing
        // one type variable (`ifTrue: Block(R) ifFalse: Block(R) -> R`) are
        // joined with branch (union) semantics rather than unified with
        // Known-beats-Dynamic (BT-4207). Ordered for deterministic output.
        let mut branch_arms: Vec<(EcoString, Vec<InferredType>)> = Vec::new();

        // Identify which single-letter uppercase identifiers in param/return types
        // are NOT class-level type params — those are method-local.
        // A name `class_subst` already binds is the receiver's too: a
        // protocol's type parameters (BT-6526) live in the protocol registry,
        // not the hierarchy, and arrive only through `class_subst`. An
        // argument never rebinds them.
        let class_type_params: HashSet<&EcoString> = hierarchy
            .get_class(class_name)
            .map(|info| info.type_params.iter().collect::<HashSet<_>>())
            .unwrap_or_default()
            .into_iter()
            .chain(class_subst.keys())
            .collect();

        let is_method_local = |name: &EcoString| {
            matches!(
                type_resolver::resolve_bare_declared_name(name, hierarchy),
                InferredType::TypeVar { .. }
            ) && !class_type_params.contains(name)
        };

        for (i, param_type_opt) in method.param_types.iter().enumerate() {
            let Some(param_type) = param_type_opt else {
                continue;
            };
            let Some(arg_ty) = arg_types.get(i) else {
                continue;
            };
            let param_type = &*Self::expand_param_aliases(param_type, aliases, hierarchy);
            Self::bind_union_type_var(
                param_type,
                arg_ty,
                hierarchy,
                &cx,
                &is_method_local,
                &mut method_subst,
            );

            // Handle plain (non-parametric) type param parameters.
            // e.g., `inject: initial :: A` — if A is method-local, map it to the arg type.
            //
            // For a bare `A` parameter, `A` represents the *whole* argument type
            // including any nilability. Don't strip nil here — that would turn
            // `identity: x :: A -> A` called with `String | Nil` into `A = String`
            // and lose the nullability in the inferred return. Nil-stripping is
            // only safe for the outer-generic path below (`List(T)` etc.) where
            // the union shape doesn't match the param shape anyway.
            if let DeclaredType::Simple(param_eco) = param_type
                && matches!(
                    type_resolver::resolve_bare_declared_name(param_eco, hierarchy),
                    InferredType::TypeVar { .. }
                )
            {
                let param_eco = param_eco.clone();
                if !class_type_params.contains(&param_eco) && Self::is_concrete_binding(arg_ty) {
                    Self::merge_method_local_binding(&mut method_subst, param_eco, arg_ty.clone());
                }
            }

            // Handle any parametric type: TypeName(A, B, ...) parameter types.
            if let DeclaredType::Generic {
                base: declared_base,
                parameters: declared_params,
            } = param_type
            {
                // A declared slot names a type parameter only when it is a bare
                // name; a nested generic or a union is not one.
                let slot_name = |slot: &DeclaredType| match slot {
                    DeclaredType::Simple(name) => Some(name.clone()),
                    _ => None,
                };

                // Normalise the arg type — if it's a nullable union
                // (e.g. `List(String) | Nil`), strip nil and try to unify with
                // the non-nil member. This is the common "optional collection"
                // shape that previously fell through to Dynamic.
                let stripped;
                let effective_arg = if matches!(arg_ty, InferredType::Union { .. }) {
                    stripped = Self::non_nil_type(arg_ty, &cx.without_hierarchy());
                    &stripped
                } else {
                    arg_ty
                }
                .without_exclusion();

                if WellKnownClass::Block.is(declared_base.as_str()) {
                    // A `Block(P1, ..., Pn, R)` param: the last declared slot
                    // is the block's *result*, aligned with the argument
                    // block's last type arg (its arity may differ from the
                    // declared one, e.g. `ifNotNil: Block(R)` given `[:v |
                    // ...]`); the leading slots are its parameters. A
                    // Dynamic or bare `Block` argument contributes an
                    // unknown result arm, so a sibling arm cannot claim
                    // the whole join (BT-4207).
                    let Some((result_decl, param_decls)) = declared_params.split_last() else {
                        continue;
                    };
                    let (actual_params, actual_result) = Self::split_block_arg(effective_arg);
                    for (declared, actual) in param_decls.iter().zip(actual_params.iter()) {
                        if let Some(decl_eco) = slot_name(declared)
                            && is_method_local(&decl_eco)
                        {
                            Self::merge_method_local_binding(
                                &mut method_subst,
                                decl_eco,
                                actual.clone(),
                            );
                        }
                    }
                    let Some(actual) = actual_result else {
                        continue;
                    };
                    for (result_eco, actual) in Self::block_result_bindings(result_decl, &actual) {
                        if !is_method_local(&result_eco) {
                            continue;
                        }
                        match branch_arms.iter_mut().find(|(k, _)| *k == result_eco) {
                            Some((_, arms)) => arms.push(actual),
                            None => branch_arms.push((result_eco, vec![actual])),
                        }
                    }
                } else if let InferredType::Known {
                    class_name: arg_class,
                    type_args,
                    ..
                } = effective_arg
                {
                    // Verify the base class matches (e.g., Result == Result)
                    if arg_class == declared_base && !type_args.is_empty() {
                        // Zip declared params with actual type args positionally
                        for (declared, actual) in declared_params.iter().zip(type_args.iter()) {
                            // Only infer if this is a method-local type param
                            // (single uppercase letter, not a class-level param, not a known class)
                            if let Some(decl_eco) = slot_name(declared)
                                && is_method_local(&decl_eco)
                            {
                                Self::merge_method_local_binding(
                                    &mut method_subst,
                                    decl_eco,
                                    actual.clone(),
                                );
                            }
                        }
                    }
                }
            }
        }

        // Join each type variable's block-result arms first (branch
        // semantics), then unify that join with any argument-position
        // binding for the same variable (Known-beats-Dynamic).
        for (key, arms) in branch_arms {
            Self::merge_method_local_binding(&mut method_subst, key, Self::join_branch_arms(&arms));
        }

        method_subst
    }

    /// `param_type` with its aliases expanded (ADR 0164 §5), so `x ::
    /// Option(T)` is matched as `T | Nil`; unchanged without an alias table.
    fn expand_param_aliases<'a>(
        param_type: &'a DeclaredType,
        aliases: Option<&AliasRegistry>,
        hierarchy: &ClassHierarchy,
    ) -> Cow<'a, DeclaredType> {
        match aliases {
            Some(registry) => Cow::Owned(registry.expand_structural(
                param_type,
                &|name| type_resolver::names_type_var(name, Some(hierarchy)),
                &mut |_| {},
            )),
            None => Cow::Borrowed(param_type),
        }
    }

    /// Binds the one type variable of a union-typed parameter (`T | Nil`,
    /// from `x :: Option(T)`), when it is method-local, to the argument less
    /// the union's other members, through the shared `difference` (ADR 0164
    /// §5). Nothing when `param_type` is no union, the union has no type
    /// variable or more than one, or the argument leaves no concrete type.
    fn bind_union_type_var(
        param_type: &DeclaredType,
        arg_ty: &InferredType,
        hierarchy: &ClassHierarchy,
        cx: &TypeCx<'_>,
        is_method_local: &dyn Fn(&EcoString) -> bool,
        method_subst: &mut HashMap<EcoString, InferredType>,
    ) {
        let DeclaredType::Union(members) = param_type else {
            return;
        };
        let is_type_var = |m: &DeclaredType| match m {
            DeclaredType::Simple(name) => type_resolver::names_type_var(name, Some(hierarchy)),
            _ => false,
        };
        let mut vars = members.iter().filter(|m| is_type_var(m));
        let (Some(DeclaredType::Simple(var)), None) = (vars.next(), vars.next()) else {
            return;
        };
        if !is_method_local(var) {
            return;
        }
        let others: Vec<DeclaredType> = members
            .iter()
            .filter(|m| !is_type_var(m))
            .cloned()
            .collect();
        // The other members are already alias-expanded: the caller read the
        // parameter through `expand_structural`.
        let others_ty = type_resolver::resolve_declared_type_without_aliases(
            &DeclaredType::Union(others),
            &HashMap::new(),
            None,
            TypeStringContext::Declared,
            Some(hierarchy),
        );
        let bound = InferredType::difference(
            arg_ty,
            &others_ty,
            TypeProvenance::Inferred(Span::default()),
            cx,
        );
        if Self::is_concrete_binding(&bound) {
            Self::merge_method_local_binding(method_subst, var.clone(), bound);
        }
    }

    /// Split an argument passed to a `Block(...)` param into its parameter
    /// types and its result type (the last type arg). A bare `Block` or a
    /// `Dynamic` argument has no parameter types and an unknown
    /// (`Dynamic(Unknown)`) result. A union with at least one `Block` member
    /// (`Block(Integer) | Block(Nil)`, `Block | Handler`) has no aligned
    /// parameter types; its result is the branch join of each member's
    /// result, a non-`Block` member counting as unknown (BT-4240). Any other
    /// argument contributes nothing.
    fn split_block_arg(arg: &InferredType) -> (&[InferredType], Option<InferredType>) {
        let is_block = |ty: &InferredType| matches!(ty, InferredType::Known { class_name, .. } if WellKnownClass::Block.is(class_name));
        match arg {
            InferredType::Known { type_args, .. } if is_block(arg) => {
                match type_args.split_last() {
                    Some((result, params)) => (params, Some(result.clone())),
                    None => (&[], Some(InferredType::Dynamic(DynamicReason::Unknown))),
                }
            }
            InferredType::Dynamic(_) => (&[], Some(InferredType::Dynamic(DynamicReason::Unknown))),
            InferredType::Union { members, .. } if members.iter().any(is_block) => {
                let results: Vec<InferredType> = members
                    .iter()
                    .map(|member| match Self::split_block_arg(member) {
                        (_, Some(result)) if is_block(member) => result,
                        _ => InferredType::Dynamic(DynamicReason::Unknown),
                    })
                    .collect();
                (&[], Some(Self::join_branch_arms(&results)))
            }
            _ => (&[], None),
        }
    }

    /// Join the result types of alternative block arms that share one
    /// method-local type variable — e.g. `R` in `ifTrue: Block(R) ifFalse:
    /// Block(R) -> R`, `ifNil:ifNotNil:`, `ifOk:ifError:` (BT-4207).
    ///
    /// Exactly one arm runs, so the result is the *union* of the arms. A
    /// `Dynamic` arm therefore makes the join `Dynamic`: letting a concrete
    /// arm win (as argument-position unification in
    /// [`Self::merge_method_local_binding`] does) would type
    /// `c ifTrue: [d foo] ifFalse: [nil]` as plain `Nil` and flag every
    /// later send as a DNU on `UndefinedObject`.
    ///
    /// - An `ExplicitDynamic` arm is authoritative and survives as-is
    ///   (BT-2865).
    /// - A `Dynamic` arm mixed with a concrete arm yields
    ///   `Dynamic(DynamicBranch)`, a non-root-cause reason that does not
    ///   re-warn "Dynamic in typed class" — the `Dynamic` arm already
    ///   reported itself at its source (BT-2039's single-warning intent).
    /// - `Never` arms (`[self error: ...]`) are the union identity and are
    ///   skipped; otherwise arms combine via [`InferredType::union_of`].
    pub(in crate::semantic_analysis::type_checker) fn join_branch_arms(
        arms: &[InferredType],
    ) -> InferredType {
        if let Some(explicit) = arms
            .iter()
            .find(|ty| matches!(ty, InferredType::Dynamic(DynamicReason::ExplicitDynamic)))
        {
            return explicit.clone();
        }
        let has_dynamic = arms.iter().any(|ty| matches!(ty, InferredType::Dynamic(_)));
        let has_concrete = arms
            .iter()
            .any(|ty| !matches!(ty, InferredType::Dynamic(_) | InferredType::Never));
        if has_dynamic && has_concrete {
            return InferredType::Dynamic(DynamicReason::DynamicBranch);
        }
        InferredType::union_of(arms)
    }

    /// What a method without a declared return type answers (BT-7404): what its
    /// last expression does (`tail`) or one of its `^`s. An error passed on
    /// (`r isError ifTrue: [^r]`) has no success value, so it gets the success
    /// type of the other answers, if those have only one.
    pub(in crate::semantic_analysis::type_checker) fn join_answers(
        tail: InferredType,
        returns: &[CollectedReturn],
    ) -> InferredType {
        let mut answers = vec![tail];
        let mut errors = Vec::new();
        for returned in returns {
            match &returned.kind {
                CollectedReturnKind::Value(ty) => answers.push(ty.clone()),
                CollectedReturnKind::ResultErrorVariant(ty) => errors.push(ty),
            }
        }
        let success = {
            let mut successes: Vec<&InferredType> = Vec::new();
            for (success, _) in answers.iter().filter_map(Self::result_type_args) {
                if !successes.contains(&success) {
                    successes.push(success);
                }
            }
            match successes.as_slice() {
                [only] => Some((*only).clone()),
                _ => None,
            }
        };
        answers.extend(errors.into_iter().map(|error| match &success {
            Some(success) => Self::with_result_success(error, success.clone()),
            None => error.clone(),
        }));
        Self::join_branch_arms(&answers)
    }

    /// Whether `ty` is a binding a method-local type parameter keeps against a
    /// `Dynamic` one: a class or what is left of one, a type variable, a symbol
    /// singleton or a union of them.
    fn is_concrete_binding(ty: &InferredType) -> bool {
        matches!(
            ty,
            InferredType::Known { .. }
                | InferredType::TypeVar { .. }
                | InferredType::Singleton { .. }
                | InferredType::Negation { .. }
                | InferredType::Union { .. }
        )
    }

    /// Merge a new binding for a method-local type parameter, preferring Known
    /// types over Dynamic — except an *explicitly declared*
    /// `Dynamic` binding, which is authoritative and always wins.
    ///
    /// This is *argument-position unification* (e.g. `inject: initial :: A
    /// into: Block(A, E, A)`'s `A` seen as both the initial value and a block
    /// parameter). Alternative block *results* sharing one type variable
    /// (`ifTrue: Block(R) ifFalse: Block(R) -> R`) are first combined by
    /// [`Self::join_branch_arms`] with union semantics, where a Dynamic arm
    /// is not discarded (BT-4207); only that joined result reaches this merge.
    ///
    /// When the same type parameter appears in multiple argument
    /// positions, a last-wins `insert` could collapse a Known binding to
    /// `Dynamic(UntypedFfi)` whenever one position was an untyped FFI call.
    /// Preserve the Known binding instead. This applies broadly — every `DynamicReason`
    /// other than `ExplicitDynamic` means "we don't have enough information
    /// to give a concrete type", so Known wins regardless of *which*
    /// uninformative reason it is or which side arrived first (an earlier,
    /// narrower version of this rule only protected one arrival order and
    /// only two reasons, which under-protected the common case: most
    /// `Dynamic` bindings observed in real code are `UnannotatedParam`,
    /// `Unknown`, etc., not specifically `UntypedFfi`/`DynamicSpec`).
    ///
    /// `DynamicReason::ExplicitDynamic` means the *opposite* — the
    /// author wrote `Dynamic` in a type annotation (e.g. `T` in `Result(
    /// Dynamic, Error)`), so `okBlock :: Block(T, R)`'s inferred return is
    /// genuinely, deliberately `Dynamic`. That must survive being unified
    /// with a Known binding from a sibling argument position (e.g.
    /// `ifError:`'s block returning a concrete `nil`) — R can't soundly
    /// collapse to "definitely Nil" when one branch can produce anything.
    /// Whichever side is `ExplicitDynamic` always wins, in either order.
    ///
    /// Two Known/Union bindings (no Dynamic on either side) unify via
    /// `union_of` rather than last-wins, so neither is silently discarded.
    ///
    /// `pub(in crate::semantic_analysis::type_checker)` so `type_checker::tests` can
    /// unit-test the merge rules directly rather than only indirectly through diagnostics.
    pub(in crate::semantic_analysis::type_checker) fn merge_method_local_binding(
        method_subst: &mut HashMap<EcoString, InferredType>,
        key: EcoString,
        new_ty: InferredType,
    ) {
        let Some(existing) = method_subst.get(&key).cloned() else {
            method_subst.insert(key, new_ty);
            return;
        };
        let is_explicit_dynamic =
            |ty: &InferredType| matches!(ty, InferredType::Dynamic(DynamicReason::ExplicitDynamic));
        if is_explicit_dynamic(&existing) {
            return; // Authoritative — keep it regardless of new_ty.
        }
        if is_explicit_dynamic(&new_ty) {
            method_subst.insert(key, new_ty);
            return;
        }
        if Self::is_concrete_binding(&existing) && matches!(new_ty, InferredType::Dynamic(_)) {
            return; // Keep the existing Known/Union — Dynamic loses.
        }
        if matches!(existing, InferredType::Dynamic(_)) && Self::is_concrete_binding(&new_ty) {
            method_subst.insert(key, new_ty);
            return;
        }
        method_subst.insert(key, InferredType::union_of(&[existing, new_ty]));
    }
}
