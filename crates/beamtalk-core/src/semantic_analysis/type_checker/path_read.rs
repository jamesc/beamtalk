// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The type of `atPath: #("a", 1) ifAbsent: [...]` (BT-7323).
//!
//! The declared answer is `Dynamic`: no signature can say what lies some keys
//! deep. With a path written as a list literal the receiver's type can be
//! followed key by key, as the run-time walk
//! (`beamtalk_collection:at_path_if_absent/3`) follows the value.

use crate::ast::{Expression, Literal};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;

use super::type_context::TypeCx;
use super::well_known::WellKnownClass;
use super::{InferredType, TypeChecker};

impl TypeChecker {
    /// The type of an `atPath:ifAbsent:` send to a `Dictionary` or `List`, or
    /// `None` when the path is no list literal, or the receiver's type does not
    /// say what is at it: the declared `Dynamic` stands then.
    ///
    /// Warns on a key that no value there can have, as `at:ifAbsent:` does.
    pub(super) fn infer_path_read_send(
        &mut self,
        receiver_ty: &InferredType,
        arguments: &[Expression],
        arg_types: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) -> Option<InferredType> {
        let ([path, block], [_, block_ty]) = (arguments, arg_types) else {
            return None;
        };
        let Expression::ListLiteral {
            elements,
            tail: None,
            ..
        } = path
        else {
            return None;
        };
        // Any other receiver answers a method of its own, or none. A union
        // with `Nil` takes the ordinary route too: `nil` doesn't understand
        // the send, so the path is followed once the `nil` is ruled out.
        if !matches!(receiver_ty, InferredType::Shape { .. })
            && !receiver_ty
                .as_known()
                .is_some_and(|name| name == "Dictionary" || name == "List")
        {
            return None;
        }
        // No block with a known answer: the ordinary route checks the argument
        // against `Block(T)`, and answers the declared `Dynamic`.
        let absent = Self::block_arg_result_ty(block, block_ty)?;
        let cx = self.cx(hierarchy);
        let mut here = receiver_ty.clone();
        let mut never_there = None;
        for key in elements {
            if let Some(normal) = cx.head_normal_if_alias(&here) {
                here = normal;
            }
            if let Expression::Literal(Literal::Symbol(name), span) = key
                && Self::map_key_always_absent(&here, name)
            {
                never_there = Some((here.clone(), name.clone(), *span));
            }
            let mut found = Vec::new();
            value_types_at(&here, key, &cx, hierarchy, &mut found)?;
            // Nothing can be there: `union_of` of no members is `Dynamic`.
            here = if found.is_empty() {
                InferredType::Never
            } else {
                InferredType::union_of(&found)
            };
        }
        if let Some((ty, key, span)) = never_there {
            self.warn_key_always_absent(&ty, &key, span);
        }
        if elements.is_empty() {
            return Some(here);
        }
        Some(InferredType::union_of(&[here, absent]))
    }
}

/// Adds to `found` the type of what is below a value of type `ty` at `key`,
/// one per member that can hold something there. A member that never does
/// (a String, `nil`, a closed shape without the key) adds nothing. `None` when
/// the type doesn't tell.
fn value_types_at(
    ty: &InferredType,
    key: &Expression,
    cx: &TypeCx<'_>,
    hierarchy: &ClassHierarchy,
    found: &mut Vec<InferredType>,
) -> Option<()> {
    if let Some(normal) = cx.head_normal_if_alias(ty) {
        return value_types_at(&normal, key, cx, hierarchy, found);
    }
    match ty {
        InferredType::Union { members, .. } => members
            .iter()
            .try_for_each(|member| value_types_at(member, key, cx, hierarchy, found)),
        InferredType::Shape { fields, open, .. } => {
            let Expression::Literal(literal, _) = key else {
                return None;
            };
            let field = match literal {
                Literal::Symbol(name) => fields.iter().find(|f| f.key == *name),
                _ => None,
            };
            match field {
                Some(field) => found.push(field.value.clone()),
                None if *open => return None,
                None => {}
            }
            Some(())
        }
        InferredType::Known {
            class_name,
            type_args,
            ..
        } => match (class_name.as_str(), type_args.as_slice()) {
            ("Dictionary", [_, value]) => {
                found.push(value.clone());
                Some(())
            }
            ("List", [element]) => {
                // Only an Integer is an index; a key of unknown value may be one.
                if !matches!(key, Expression::Literal(literal, _) if !matches!(literal, Literal::Integer(_)))
                {
                    found.push(element.clone());
                }
                Some(())
            }
            (name, _)
                if WellKnownClass::from_str(name).is_some_and(WellKnownClass::is_nil_class) =>
            {
                Some(())
            }
            // Dictionary and List are sealed, so a class that isn't above
            // them (nor one of them, without its type arguments) has no
            // instance that the walk goes into. Either may conform to a
            // protocol, which the language service registers as a class.
            (name, _) => (hierarchy.has_class(name)
                && !hierarchy.is_protocol_class(name)
                && !hierarchy.is_subclass_of("Dictionary", name)
                && !hierarchy.is_subclass_of("List", name))
            .then_some(()),
        },
        InferredType::Singleton { .. } | InferredType::Never => Some(()),
        _ => None,
    }
}
