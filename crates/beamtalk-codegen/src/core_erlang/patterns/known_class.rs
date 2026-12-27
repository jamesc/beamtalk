// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! One decision about the class of a `match:` scrutinee for all its class arms (BT-7097).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A class arm on its own (`_ :: Red -> …`) tests the class tag and, for another tag, asks the
//! class table whether that class is below `Red`. A chain of such arms asks once per arm. Here the
//! first arm of the chain decides the class of the value for all of them:
//!
//! ```erlang
//! let K = case X of
//!           <~{'$beamtalk_class' := Tag}~> -> case Tag of
//!               <'Red'>   -> 'Red'                             % the first arm takes it
//!               <'Green'> -> case persistent_term:get({'beamtalk_superclass_chain', 'Green'}, 'undefined') of
//!                              <'Value<Object<ProtoObject'> -> 'Green'
//!                              <_> -> 'undecided'
//!                            end
//!               <_> -> 'undecided'
//!             end
//!           <_> -> 'undecided'
//!         end in …
//! ```
//!
//! and each arm asks `K`:
//!
//! ```erlang
//! case K of <'Green'> -> 'true' <'undecided'> -> <the arm's own test> <_> -> 'false' end
//! ```
//!
//! **Hot code loading.** Whether an instance of `Green` matches an arm depends on `Green` and its
//! superclasses alone. The compiler knows both as they were, and `K` is `'Green'` only while the
//! runtime has the same superclasses for it (`beamtalk_superclass_chain`). `sealed` plays no part. A
//! class loaded again with another superclass, a class or a superclass that is gone, an instance
//! of a class that no arm names and a caller that was compiled against other classes all leave
//! `K` undecided, and the arms run their own tests, in order. The arms keep their order, their
//! guards and the arms of other kinds between them in either case.
//!
//! `erlc` turns the tests of `K` into jumps, because `K` is an atom that each path of the first
//! `case` fixes.

use super::super::CoreErlangGenerator;
use super::super::routing;
use super::type_tests::InstanceShape;
use crate::core_erlang::class_assumptions::ClassAssumption;
use crate::core_erlang::sentinel_tags;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, docvec, leaf};
use beamtalk_core::ast::{MatchArm, Pattern};
use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;

/// The value of `K` when the arms must test the value themselves. No class has this name.
const UNDECIDED: &str = "undecided";

/// The module that keeps the chains, which is also the head of their keys.
const CHAIN_MODULE: &str = "beamtalk_superclass_chain";

/// Stands between two names of a chain.
const CHAIN_SEPARATOR: char = '<';

/// The longest atom of the BEAM, in characters.
const MAX_ATOM_CHARS: usize = 255;

/// The variable that holds the decided class of one scrutinee.
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct KnownClass {
    var: String,
    /// The classes `var` can hold, in the order of the arms.
    classes: Vec<String>,
}

/// The atom for `superclasses`, nearest first, or `None` when they have none: the twin of
/// `beamtalk_superclass_chain:encode/1`, pinned to it by `superclass_chain_conformance.json`.
fn superclass_chain_atom<S: AsRef<str>>(superclasses: &[S]) -> Option<String> {
    let mut chain = String::new();
    for (i, name) in superclasses.iter().enumerate() {
        let name = name.as_ref();
        if name.contains(CHAIN_SEPARATOR) {
            return None;
        }
        if i > 0 {
            chain.push(CHAIN_SEPARATOR);
        }
        chain.push_str(name);
    }
    (chain.chars().count() <= MAX_ATOM_CHARS).then_some(chain)
}

/// `call 'persistent_term':'get'({'beamtalk_superclass_chain', 'Class'}, 'undefined')`.
pub(in crate::core_erlang) fn superclass_chain_read_doc(class_name: &str) -> Document<'static> {
    form::call(
        "persistent_term",
        "get",
        [
            form::tuple([leaf::atom(CHAIN_MODULE), leaf::atom(class_name.to_string())]),
            leaf::atom("undefined"),
        ],
    )
}

/// The chain of `class_name`, or `None` when the compiler does not know all its superclasses, or
/// when it has no instance of its own.
pub(in crate::core_erlang) fn chain_of(
    hierarchy: &ClassHierarchy,
    class_name: &str,
) -> Option<String> {
    let last = hierarchy.ancestors(class_name).last()?;
    let concrete = hierarchy
        .get_class(class_name)
        .is_some_and(|class| !class.is_abstract);
    (concrete && last.superclass.is_none())
        .then(|| superclass_chain_atom(&hierarchy.superclass_chain(class_name)))
        .flatten()
}

/// The class of an arm that asks the class table: a class arm whose test the routing table does not
/// give (that one is a type test, and cheap).
fn class_arm(arm: &MatchArm) -> Option<&str> {
    match &arm.pattern {
        Pattern::Type { class, .. } if routing::type_test(&class.name).is_none() => {
            Some(class.name.as_str())
        }
        _ => None,
    }
}

impl CoreErlangGenerator {
    /// Before the class arm `arm` over `match_var` is compiled: when it is the first of two or more,
    /// answers the `case` that decides the class for all of them, and from here on
    /// [`Self::known_class_test`] uses it. [`Self::close_known_class`] binds it around the arms.
    pub(super) fn open_known_class(
        &mut self,
        match_var: &str,
        arm: &MatchArm,
        rest_arms: &[MatchArm],
    ) -> Option<Document<'static>> {
        if self.known_classes.contains_key(match_var) {
            return None;
        }
        let first = class_arm(arm)?;
        rest_arms.iter().find_map(class_arm)?;
        let hierarchy = self.pattern_class_hierarchy()?;

        // `(class, the chain to check)`. The first arm takes every instance of its class, whatever
        // the superclasses are, unless a guard can send it on.
        let mut classes: Vec<(String, Option<String>)> = Vec::new();
        for name in std::iter::once(arm).chain(rest_arms).filter_map(class_arm) {
            if classes.iter().any(|(class, _)| class == name) {
                continue;
            }
            if name == first && arm.guard.is_none() {
                classes.push((name.to_string(), None));
            } else if let Some(chain) = chain_of(hierarchy, name) {
                classes.push((name.to_string(), Some(chain)));
            }
        }
        if classes.is_empty() {
            return None;
        }

        let class_doc = self.decide_class_doc(match_var, &classes);
        let known = KnownClass {
            var: self.fresh_temp_var("KnownClass"),
            classes: classes.into_iter().map(|(class, _)| class).collect(),
        };
        self.known_classes.insert(match_var.to_string(), known);
        Some(class_doc)
    }

    /// `let K = <class_doc> in <arms>`, after the arms are compiled.
    pub(super) fn close_known_class(
        &mut self,
        match_var: &str,
        class_doc: Document<'static>,
        arms: Document<'static>,
    ) -> Document<'static> {
        let Some(known) = self.known_classes.remove(match_var) else {
            unreachable!("open_known_class decided the class of {match_var}")
        };
        form::let_in(leaf::var(known.var), class_doc, arms, Layout::Flat)
    }

    /// The test of a class arm: read from the decided class of `match_var`, or `own_test` (a
    /// `'true'`/`'false'`) when nothing is decided.
    pub(super) fn known_class_test(
        &mut self,
        match_var: &str,
        class_name: &str,
        own_test: Document<'static>,
    ) -> Document<'static> {
        let Some(known) = self.known_classes.get(match_var).cloned() else {
            return own_test;
        };
        let clause = |pattern, body| form::clause([pattern], None, body, Layout::Flat);
        let mut clauses: Vec<Document<'static>> = known
            .classes
            .iter()
            .filter(|class| {
                class.as_str() == class_name
                    || self
                        .pattern_class_hierarchy()
                        .is_some_and(|h| h.is_subclass_of(class, class_name))
            })
            .map(|class| clause(leaf::atom(class.clone()), leaf::atom("true")))
            .collect();
        clauses.push(clause(leaf::atom(UNDECIDED), own_test));
        let other = self.fresh_temp_var("OtherClass");
        clauses.push(clause(leaf::var(other), leaf::atom("false")));
        form::case_of(leaf::var(known.var), clauses, Layout::Flat)
    }

    /// The `case` whose value is the class of `match_var` when it is one of `classes` with the
    /// given chain, else [`UNDECIDED`].
    fn decide_class_doc(
        &mut self,
        match_var: &str,
        classes: &[(String, Option<String>)],
    ) -> Document<'static> {
        let mut by_shape = Vec::new();
        for shape in InstanceShape::ALL {
            let of_shape: Vec<&(String, Option<String>)> = classes
                .iter()
                .filter(|(class, _)| self.instance_shape(class) == shape)
                .collect();
            if of_shape.is_empty() {
                continue;
            }
            let tag = self.fresh_temp_var("ClassTag");
            let mut by_tag: Vec<Document<'static>> = Vec::new();
            for (class, chain) in of_shape {
                let decided = leaf::atom(class.clone());
                let body = match chain {
                    None => decided,
                    Some(chain) => {
                        let by_chain = [
                            form::clause([leaf::atom(chain.clone())], None, decided, Layout::Flat),
                            self.undecided_clause(),
                        ];
                        let read =
                            form::case_of(superclass_chain_read_doc(class), by_chain, Layout::Flat);
                        self.assume(
                            ClassAssumption::Chain {
                                class: class.clone(),
                                chain: chain.clone(),
                            },
                            leaf::atom(class.clone()),
                            read,
                        )
                    }
                };
                by_tag.push(form::clause(
                    [leaf::atom(class.clone())],
                    None,
                    body,
                    Layout::Flat,
                ));
            }
            by_tag.push(self.undecided_clause());
            let pattern = self.instance_pattern(shape, leaf::var(tag.clone()));
            by_shape.push(form::clause(
                [pattern],
                None,
                form::case_of(leaf::var(tag), by_tag, Layout::Flat),
                Layout::Flat,
            ));
        }
        by_shape.push(self.undecided_clause());
        form::case_of(leaf::var(match_var.to_string()), by_shape, Layout::Flat)
    }

    /// The pattern of an instance of `shape` with `class` where its class is: a variable to bind, or
    /// the atom of the class.
    pub(super) fn instance_pattern(
        &mut self,
        shape: InstanceShape,
        class: Document<'static>,
    ) -> Document<'static> {
        let head = match shape {
            InstanceShape::TaggedMap => {
                return docvec![
                    "~{",
                    leaf::atom(sentinel_tags::CLASS_TAG),
                    " := ",
                    class,
                    "}~"
                ];
            }
            InstanceShape::ActorReference => "beamtalk_object",
            InstanceShape::SupervisorReference => "beamtalk_supervisor",
        };
        form::tuple([
            leaf::atom(head),
            class,
            leaf::var(self.fresh_temp_var("Module")),
            leaf::var(self.fresh_temp_var("Pid")),
        ])
    }

    fn undecided_clause(&mut self) -> Document<'static> {
        let other = self.fresh_temp_var("OtherClass");
        form::clause(
            [leaf::var(other)],
            None,
            leaf::atom(UNDECIDED),
            Layout::Flat,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The Erlang side asserts the same cases in
    /// `beamtalk_superclass_chain_tests:chain_matches_shared_fixture_test/0`.
    #[test]
    fn superclass_chain_matches_shared_fixture() {
        let path = crate::core_erlang::tests::repo_root()
            .join("runtime/apps/beamtalk_runtime/test/fixtures/superclass_chain_conformance.json");
        let raw = std::fs::read_to_string(&path).expect("read fixture");
        let cases: Vec<serde_json::Value> = serde_json::from_str(&raw).expect("array");
        assert!(!cases.is_empty());
        for case in &cases {
            let superclasses: Vec<&str> = case["superclasses"]
                .as_array()
                .expect("superclasses")
                .iter()
                .map(|name| name.as_str().expect("name"))
                .collect();
            assert_eq!(
                superclass_chain_atom(&superclasses).as_deref(),
                case["chain"].as_str(),
                "{case}"
            );
            let key: Vec<String> = case["key"]
                .as_array()
                .expect("key")
                .iter()
                .map(|k| format!("'{}'", k.as_str().expect("atom")))
                .collect();
            assert_eq!(
                superclass_chain_read_doc(case["class"].as_str().expect("class"))
                    .to_pretty_string(),
                format!(
                    "call 'persistent_term':'get'({{{}}}, 'undefined')",
                    key.join(", ")
                )
            );
        }
    }
}
