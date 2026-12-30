// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `Pattern::Type` (`binding :: ClassName`) runtime-test strategies.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! ADR 0107 Phase A. [`CoreErlangGenerator::generate_type_pattern`]
//! picks and applies one of the per-class runtime-test shapes — see its
//! own doc comment for the full strategy breakdown — dispatched from
//! `generate_match_chain` (`patterns::match_lowering`).

use super::super::routing::{self, ArgumentCheck, Guard, SendGuard};
use super::super::{CoreErlangGenerator, Result};
use super::match_lowering::MatchThreading;
use crate::core_erlang::sentinel_tags;
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Identifier, Literal, MapPatternKey, MapPatternPair, MatchArm, Pattern};

/// The head of the `String` representation, the `{'beamtalk_string', Bytes}`
/// tuple ([`Guard::StringTag`], BT-4173): shared by the `case` renderer
/// ([`CoreErlangGenerator::wrap_string_test`]) and the expression renderer
/// ([`guard_boolean_test`]). Its size is the shared fixture's
/// ([`string_tag_size`]).
const STRING_TAG: &str = "beamtalk_string";

/// The size of the [`STRING_TAG`] tuple, read from the shared routing
/// fixture's reserved tuple tags, which must list it.
fn string_tag_size() -> i64 {
    routing::reserved_tuple_tags()
        .iter()
        .find(|reserved| reserved.tag == STRING_TAG)
        .map_or_else(
            || unreachable!("the routing fixture reserves the {STRING_TAG} tag"),
            |reserved| i64::from(reserved.size),
        )
}

/// The atoms that are not `Symbol`s ([`Guard::Symbol`]): `nil`, `true` and
/// `false` belong to `UndefinedObject` and `Boolean`. Shared by the `case`
/// renderer ([`CoreErlangGenerator::wrap_symbol_test`]) and the expression
/// renderer ([`guard_boolean_test`]).
pub(super) const NON_SYMBOL_ATOMS: [&str; 3] = ["nil", "true", "false"];

/// The expression form of a routing [`Guard`]: one guard-safe boolean built
/// only from `erlang` type-test and comparison BIFs, for a site that needs
/// the test as a value rather than a `case` around its two outcomes (the
/// right-operand test of a `String` or `Symbol` ordering comparison, BT-5213,
/// which the `@primitive` bodies build without a generator). `None` for the
/// guard kinds with no such form here. The `case` renderers
/// ([`CoreErlangGenerator::render_type_test`]) stay the renderers of record;
/// `tests::string_symbol_comparison_right_operand::boolean_guard_tests_agree_with_the_case_renderers` runs
/// both over the same terms.
///
/// `subject` is any guard-safe expression, not just a variable: a `when:`
/// guard cannot bind one, so it repeats the operand (BT-5355).
pub(in crate::core_erlang) fn guard_boolean_test(
    guard: Guard,
    subject: &Document<'static>,
) -> Option<Document<'static>> {
    let subject = || subject.clone();
    match guard {
        Guard::Bif(bif) => Some(form::call("erlang", bif, [subject()])),
        Guard::StringTag => Some(form::call(
            "erlang",
            "is_record",
            [
                subject(),
                leaf::atom(STRING_TAG),
                leaf::int_lit(string_tag_size()),
            ],
        )),
        Guard::Symbol => Some(NON_SYMBOL_ATOMS.iter().fold(
            form::call("erlang", "is_atom", [subject()]),
            |acc, excluded| {
                let differs = form::call("erlang", "=/=", [subject(), leaf::atom(*excluded)]);
                form::call("erlang", "and", [acc, differs])
            },
        )),
        Guard::ExactAtom(atom) => Some(form::call("erlang", "=:=", [subject(), leaf::atom(atom)])),
        Guard::UnreservedTuple => Some(unreserved_tuple_guard(&subject())),
        Guard::BinaryOrStringTag | Guard::UnalignedBitstring | Guard::UntaggedMap => None,
    }
}

/// The expression form of an [`ArgumentCheck`] (ADR 0160 decision 3): one
/// boolean expression over `subject`, total for every check the table
/// produces. "Total" is the property that matters: it answers `true` or
/// `false` for every term and never raises, so it is safe as a `case`
/// scrutinee at method entry. It is *not* promised to be a legal Erlang guard:
/// the `Dictionary` test is a nested `case` (`is_map_key/2` raises on a
/// non-map, so `is_map` selects the arm), which a `when` clause cannot hold.
/// It is [`guard_boolean_test`] for the kinds that function covers, plus the
/// three it leaves out (`Binary`, `Bitstring`, `Dictionary`: compositions of
/// BIFs that need no `maps:get`) and `Number` (`is_number`).
///
/// The `case` renderers ([`CoreErlangGenerator::render_type_test`]) stay the
/// renderers of record; `tests::argument_guard_agrees_with_the_case_renderers`
/// runs both over the same terms, so a renderer cannot drift.
pub(in crate::core_erlang) fn argument_guard_test(
    check: ArgumentCheck,
    subject: &Document<'static>,
) -> Document<'static> {
    let subject = || subject.clone();
    match check {
        ArgumentCheck::Number => form::call("erlang", "is_number", [subject()]),
        // BT-6249: short-circuits, see `symbol_argument_test`.
        ArgumentCheck::Guard(Guard::Symbol) => symbol_argument_test(&subject()),
        ArgumentCheck::Guard(guard) => {
            if let Some(test) = guard_boolean_test(guard, &subject()) {
                return test;
            }
            match guard {
                // A bare binary or the `String` tag (BT-4228). Short-circuits
                // (BT-6210): `erlang:or/2` evaluates both tests, which
                // `bench_guard.escript` measures at +1..5 ns against ~0 ns for a
                // `case`, and a bare binary is the common argument.
                Guard::BinaryOrStringTag => form::case_of(
                    form::call("erlang", "is_binary", [subject()]),
                    [
                        form::clause(
                            [leaf::atom("true")],
                            None,
                            leaf::atom("true"),
                            form::Layout::Flat,
                        ),
                        form::clause(
                            [leaf::atom("false")],
                            None,
                            guard_boolean_test(Guard::StringTag, &subject()).unwrap_or_else(|| {
                                unreachable!("StringTag has an expression form")
                            }),
                            form::Layout::Flat,
                        ),
                    ],
                    form::Layout::Flat,
                ),
                // `is_bitstring` and not `is_binary` (ADR 0141).
                Guard::UnalignedBitstring => form::call(
                    "erlang",
                    "and",
                    [
                        form::call("erlang", "is_bitstring", [subject()]),
                        form::call(
                            "erlang",
                            "not",
                            [form::call("erlang", "is_binary", [subject()])],
                        ),
                    ],
                ),
                // A map with neither class key. `is_map_key/2` raises on a
                // non-map, so `is_map` selects the arm rather than `and`.
                Guard::UntaggedMap => form::case_of(
                    form::call("erlang", "is_map", [subject()]),
                    [
                        form::clause(
                            [leaf::atom("true")],
                            None,
                            [sentinel_tags::CLASS_TAG, sentinel_tags::CLASS_MOD]
                                .iter()
                                .map(|key| {
                                    form::call(
                                        "erlang",
                                        "not",
                                        [form::call(
                                            "erlang",
                                            "is_map_key",
                                            [leaf::atom(*key), subject()],
                                        )],
                                    )
                                })
                                .reduce(|acc, doc| form::call("erlang", "and", [acc, doc]))
                                .unwrap_or_else(|| unreachable!("two class keys")),
                            form::Layout::Flat,
                        ),
                        form::clause([leaf::atom("false")], None, false_doc(), form::Layout::Flat),
                    ],
                    form::Layout::Flat,
                ),
                Guard::Bif(_)
                | Guard::StringTag
                | Guard::UnreservedTuple
                | Guard::Symbol
                | Guard::ExactAtom(_) => {
                    unreachable!("guard_boolean_test covers {guard:?}")
                }
            }
        }
    }
}

/// The argument form of `Symbol` (BT-6249): `is_atom` first, then one `case`
/// on the three non-Symbol atoms, which the BEAM compiles to a single value
/// dispatch. [`guard_boolean_test`] chains four BIF calls through
/// `erlang:and/2`, which evaluates all of them (`bench_guard.escript` measures
/// +6..27 ns); the routing guards keep it because they need an expression.
fn symbol_argument_test(subject: &Document<'static>) -> Document<'static> {
    let subject = || subject.clone();
    form::case_of(
        form::call("erlang", "is_atom", [subject()]),
        [
            form::clause(
                [leaf::atom("true")],
                None,
                form::case_of(
                    subject(),
                    NON_SYMBOL_ATOMS
                        .iter()
                        .map(|excluded| {
                            form::clause(
                                [leaf::atom(*excluded)],
                                None,
                                false_doc(),
                                form::Layout::Flat,
                            )
                        })
                        .chain(std::iter::once(form::clause(
                            [leaf::var("_Cor_AnySymbol")],
                            None,
                            true_doc(),
                            form::Layout::Flat,
                        ))),
                    form::Layout::Flat,
                ),
                form::Layout::Flat,
            ),
            form::clause([leaf::atom("false")], None, false_doc(), form::Layout::Flat),
        ],
        form::Layout::Flat,
    )
}

/// The guard form of `x :: Tuple` ([`Guard::UnreservedTuple`], BT-5853):
/// `is_tuple(V)` and, for every reserved tag, `not is_record(V, Tag, Size)`.
/// A reserved tagged tuple (an actor reference, a `String`, a
/// supervisor handle) is structurally a plain tuple, so a tuple pattern of
/// its size must not match it. `tests::string_symbol_comparison_right_operand::
/// boolean_guard_tests_agree_with_the_case_renderers` runs it against
/// [`CoreErlangGenerator::tuple_shape_test`].
pub(super) fn unreserved_tuple_guard(subject: &Document<'static>) -> Document<'static> {
    and_all(
        form::call("erlang", "is_tuple", [subject.clone()]),
        not_reserved_heads(subject, None),
    )
}

/// `not is_record(V, Tag, Size)` for each reserved tag, only those of `size`
/// when given: a tuple pattern has a fixed size, so a tag of another size can
/// never match it.
fn not_reserved_heads(subject: &Document<'static>, size: Option<usize>) -> Vec<Document<'static>> {
    routing::reserved_tuple_tags()
        .iter()
        .filter(|reserved| size.is_none_or(|n| reserved.size as usize == n))
        .map(|reserved| {
            let reserved_head = form::call(
                "erlang",
                "is_record",
                [
                    subject.clone(),
                    leaf::atom(reserved.tag),
                    leaf::int_lit(i64::from(reserved.size)),
                ],
            );
            form::call("erlang", "not", [reserved_head])
        })
        .collect()
}

fn and_all(first: Document<'static>, rest: Vec<Document<'static>>) -> Document<'static> {
    rest.into_iter()
        .fold(first, |acc, doc| form::call("erlang", "and", [acc, doc]))
}

/// The clause guard a whole-arm (or destructure) tuple pattern needs so it
/// does not match a reserved tagged tuple (BT-5853), or `None` when the
/// pattern cannot match one: not a tuple pattern, no reserved tag has its
/// size, or its first element is a literal other than a reserved tag
/// (`{#ok, v}`). The pattern itself already fixes `is_tuple` and the size, so
/// only the reserved tags of that size are excluded.
pub(super) fn top_level_tuple_arm_guard(
    match_var: &str,
    pattern: &Pattern,
) -> Option<Document<'static>> {
    let size = reservable_tuple_size(pattern)?;
    let mut heads = not_reserved_heads(&leaf::var(match_var.to_string()), Some(size));
    if heads.is_empty() {
        return None;
    }
    let first = heads.remove(0);
    Some(and_all(first, heads))
}

/// The size of a tuple pattern that can match a reserved tagged tuple (so
/// needs [`top_level_tuple_arm_guard`]), or `None` when it cannot: not a
/// tuple pattern, no reserved tag has its size, or its first element is a
/// literal other than a reserved tag (`{#ok, v}`).
fn reservable_tuple_size(pattern: &Pattern) -> Option<usize> {
    let Pattern::Tuple { elements, .. } = pattern else {
        return None;
    };
    if let Some(Pattern::Literal(lit, _)) = elements.first() {
        let reserved_head = matches!(
            lit,
            Literal::Symbol(sym)
                if routing::reserved_tuple_tags().iter().any(|r| r.tag == sym.as_str())
        );
        if !reserved_head {
            return None;
        }
    }
    routing::reserved_tuple_tags()
        .iter()
        .any(|reserved| reserved.size as usize == elements.len())
        .then_some(elements.len())
}

/// Whether a tuple pattern nested in another pattern needs an alias and a
/// guard (BT-5855): it can match a reserved tagged tuple of its size.
pub(super) fn nested_tuple_needs_guard(pattern: &Pattern) -> bool {
    reservable_tuple_size(pattern).is_some()
}

/// The clause guard that a map pattern needs over `subject`, a map, so that
/// it reads only what the value's class declares (BT-7403, BT-7449), or
/// `None` when it needs none:
///
/// - `#{}` names no key, so it matches a `Dictionary` alone: a map with
///   neither class key.
/// - a pattern with a key that the runtime keeps inside a value of a class
///   ([`routing::private_keys`], [`routing::private_values`]) must not match
///   that value. A `Value` with such a field still matches. Other keys need no
///   guard.
pub(super) fn map_pattern_guard(
    subject: &str,
    pairs: &[MapPatternPair],
) -> Option<Document<'static>> {
    if pairs.is_empty() {
        let lacks = |key: &'static str| form::call("erlang", "not", [has_key(subject, key)]);
        return Some(and_all(
            lacks(sentinel_tags::CLASS_TAG),
            vec![lacks(sentinel_tags::CLASS_MOD)],
        ));
    }
    map_keys_guard(subject, pairs.iter().map(|pair| &pair.key))
}

/// `call 'erlang':'is_map_key'('key', Subject)`.
fn has_key(subject: &str, key: &'static str) -> Document<'static> {
    form::call(
        "erlang",
        "is_map_key",
        [leaf::atom(key), leaf::var(subject.to_string())],
    )
}

/// [`map_pattern_guard`] for a pattern with the given keys, at least one,
/// which `subject` holds.
///
/// ```erlang
/// case call 'erlang':'is_map_key'('$beamtalk_class', M) of
///   <'true'> when 'true' -> <M is none of the classes that hold the keys as private ones>
///   <'false'> when 'true' -> 'true'
/// end
/// ```
pub(super) fn map_keys_guard<'k>(
    subject: &str,
    keys: impl IntoIterator<Item = &'k MapPatternKey>,
) -> Option<Document<'static>> {
    // A value of a class has no string keys.
    let keys: Vec<&str> = keys
        .into_iter()
        .map(|key| match key {
            MapPatternKey::Symbol(key) => Some(key.as_str()),
            MapPatternKey::StringLit(_) => None,
        })
        .collect::<Option<_>>()?;
    let value_of = |key: &'static str| {
        form::call(
            "erlang",
            "map_get",
            [leaf::atom(key), leaf::var(subject.to_string())],
        )
    };
    let other_classes = routing::private_keys()
        .iter()
        .filter(|class| {
            keys.iter().any(|key| class.private.contains(key))
                && keys
                    .iter()
                    .all(|key| class.private.contains(key) || class.declared.contains(key))
        })
        .map(|class| {
            let tag = value_of(sentinel_tags::CLASS_TAG);
            form::call("erlang", "=/=", [tag, leaf::atom(class.class)])
        });
    // The value may lack `key`, so the test of its tuple asks for the key first.
    let other_values = routing::private_values()
        .iter()
        .filter(|value| keys.iter().any(|key| value.private.contains(key)))
        .map(|value| {
            let is_private = form::call(
                "erlang",
                "is_record",
                [
                    value_of(value.key),
                    leaf::atom(value.tag),
                    leaf::int_lit(value.size),
                ],
            );
            true_unless(
                has_key(subject, value.key),
                form::call("erlang", "not", [is_private]),
            )
        });
    let mut tests = other_classes.chain(other_values);
    let first = tests.next()?;
    let of_no_such_class = and_all(first, tests.collect());
    Some(true_unless(
        has_key(subject, sentinel_tags::CLASS_TAG),
        of_no_such_class,
    ))
}

/// `then` where `condition` holds, else `'true'`. `then` may use what
/// `condition` proves: `and` runs both sides.
fn true_unless(condition: Document<'static>, then: Document<'static>) -> Document<'static> {
    form::case_of(
        condition,
        [
            form::clause([true_doc()], None, then, form::Layout::Flat),
            form::clause([false_doc()], None, true_doc(), form::Layout::Flat),
        ],
        form::Layout::Flat,
    )
}

/// The guard of a pattern over `subject`, leaving out what stands inside it:
/// [`top_level_tuple_arm_guard`] or [`map_pattern_guard`].
pub(super) fn own_pattern_guard(subject: &str, pattern: &Pattern) -> Option<Document<'static>> {
    match pattern {
        Pattern::Map { pairs, .. } => map_pattern_guard(subject, pairs),
        _ => top_level_tuple_arm_guard(subject, pattern),
    }
}

/// The clause guard of a native arm pattern: the whole-pattern guard
/// ([`own_pattern_guard`]) `and`ed with the guards of every tuple and map
/// pattern nested inside it (`nested`, collected by
/// `generate_pattern_guarded`, BT-5855), or `None` when there are none.
pub(super) fn pattern_shape_guard(
    match_var: &str,
    pattern: &Pattern,
    nested: Vec<Document<'static>>,
) -> Option<Document<'static>> {
    let mut all: Vec<Document<'static>> = own_pattern_guard(match_var, pattern)
        .into_iter()
        .chain(nested)
        .collect();
    if all.is_empty() {
        return None;
    }
    let first = all.remove(0);
    Some(and_all(first, all))
}

/// The `when` guard of a native `match:` arm: the tuple guard of
/// [`pattern_shape_guard`] `and`ed with the arm's own `when:` guard,
/// `'true'` when neither applies. `guard_doc` is the arm guard, already
/// lowered in the arm's scope.
pub(super) fn native_arm_guard_doc(
    tuple_guard: Option<Document<'static>>,
    guard_doc: Option<Document<'static>>,
) -> Document<'static> {
    match (tuple_guard, guard_doc) {
        (Some(tuple), Some(user)) => form::call("erlang", "and", [tuple, user]),
        (Some(tuple), None) => tuple,
        (None, Some(user)) => user,
        (None, None) => leaf::atom("true"),
    }
}

fn true_doc() -> Document<'static> {
    Document::Str("'true'")
}

fn false_doc() -> Document<'static> {
    Document::Str("'false'")
}

/// Whether a *nested* sub-pattern (inside a tuple, list, map value or
/// constructor keyword) is a type pattern (BT-5294). A top-level type arm is
/// not counted: it has its own path (`generate_type_pattern`).
pub(super) fn pattern_has_nested_type(pattern: &Pattern) -> bool {
    fn any_type(pattern: &Pattern) -> bool {
        match pattern {
            Pattern::Type { .. } => true,
            _ => pattern_has_nested_type(pattern),
        }
    }
    match pattern {
        Pattern::Tuple { elements, .. } => elements.iter().any(any_type),
        Pattern::List { elements, tail, .. } => {
            elements.iter().any(any_type) || tail.as_deref().is_some_and(any_type)
        }
        Pattern::Map { pairs, .. } => pairs.iter().any(|pair| any_type(&pair.value)),
        Pattern::Constructor { keywords, .. } => {
            keywords.iter().any(|(_, binding)| any_type(binding))
        }
        Pattern::Array { .. }
        | Pattern::Binary { .. }
        | Pattern::Type { .. }
        | Pattern::Wildcard(_)
        | Pattern::Literal(..)
        | Pattern::Nil(_)
        | Pattern::Variable(_) => false,
    }
}

impl CoreErlangGenerator {
    /// BT-5294: replaces every type sub-pattern nested inside a composite
    /// pattern with a plain variable (the binding itself, or a fresh one for
    /// `_ :: T`), collecting `(core variable, class)` pairs in source order.
    /// The class test cannot be a native sub-pattern, so the arm matches the
    /// shape first and tests each hoisted value afterwards
    /// ([`Self::generate_nested_type_arm`]).
    pub(super) fn hoist_nested_types(
        &mut self,
        pattern: &mut Pattern,
        hoisted: &mut Vec<(String, Identifier)>,
    ) {
        match pattern {
            Pattern::Tuple { elements, .. } => {
                for elem in elements {
                    self.hoist_type_subpattern(elem, hoisted);
                }
            }
            Pattern::List { elements, tail, .. } => {
                for elem in elements {
                    self.hoist_type_subpattern(elem, hoisted);
                }
                if let Some(tail) = tail {
                    self.hoist_type_subpattern(tail, hoisted);
                }
            }
            Pattern::Map { pairs, .. } => {
                for pair in pairs {
                    self.hoist_type_subpattern(&mut pair.value, hoisted);
                }
            }
            Pattern::Constructor { keywords, .. } => {
                for (_, binding) in keywords {
                    self.hoist_type_subpattern(binding, hoisted);
                }
            }
            Pattern::Array { .. }
            | Pattern::Binary { .. }
            | Pattern::Type { .. }
            | Pattern::Wildcard(_)
            | Pattern::Literal(..)
            | Pattern::Nil(_)
            | Pattern::Variable(_) => {}
        }
    }

    /// Hoists the type tests out of one sub-pattern, itself included.
    pub(super) fn hoist_type_subpattern(
        &mut self,
        sub: &mut Pattern,
        hoisted: &mut Vec<(String, Identifier)>,
    ) {
        if let Pattern::Type {
            binding,
            class,
            span,
        } = sub
        {
            let (class, span) = (class.clone(), *span);
            let var = if binding.name == "_" {
                let tmp = self.fresh_temp_var("TypeNested");
                *sub = Pattern::Variable(Identifier::new(tmp.as_str(), span));
                tmp
            } else {
                let var = Self::to_core_erlang_var(&binding.name);
                *sub = Pattern::Variable(binding.clone());
                var
            };
            hoisted.push((var, class));
        } else {
            self.hoist_nested_types(sub, hoisted);
        }
    }

    /// Compiles a match arm whose composite pattern nests type sub-patterns
    /// (BT-5294), e.g. `{#ok, n :: Integer} -> ...`.
    ///
    /// The outer pattern (with each `x :: T` hoisted to a plain variable)
    /// matches natively; then each hoisted value is class-tested in source
    /// order, exactly like a top-level type arm; the arm guard runs last,
    /// with every variable bound. Any miss falls through to the later arms.
    pub(super) fn generate_nested_type_arm(
        &mut self,
        match_var: &str,
        arm: &MatchArm,
        outer: &Pattern,
        hoisted: &[(String, Identifier)],
        rest_arms: &[MatchArm],
        threading: Option<&MatchThreading<'_>>,
    ) -> Result<Document<'static>> {
        self.push_scope();
        Self::collect_pattern_variables(outer, |name, core_var| {
            self.bind_var(name, core_var);
        });
        let guard_doc = match &arm.guard {
            Some(guard) => Some(self.generate_guard_expression(guard)?),
            None => None,
        };
        let body_doc = self.generate_match_arm_body(&arm.body, threading)?;
        self.pop_scope();

        let shared = self.generate_shared_rest(match_var, rest_arms, threading)?;
        let rest_doc = shared.apply();

        let mut nested = Vec::new();
        let outer_doc = self.generate_pattern_guarded(outer, &mut nested)?;
        let tuple_guard = pattern_shape_guard(match_var, outer, nested);

        let mut inner = match guard_doc {
            Some(guard_doc) => Self::guarded_success_doc(guard_doc, body_doc, &rest_doc),
            None => body_doc,
        };
        for (var, class) in hoisted.iter().rev() {
            inner = self.dispatch_type_pattern_strategy(var, &class.name, inner, &rest_doc);
        }

        let fallthrough = self.fresh_temp_var("NoMatch");
        Ok(shared.bind_around(form::case_of(
            leaf::var(match_var.to_string()),
            [
                form::clause([outer_doc], tuple_guard, inner, form::Layout::Flat),
                form::clause([leaf::var(fallthrough)], None, rest_doc, form::Layout::Flat),
            ],
            form::Layout::Flat,
        )))
    }

    /// `case 'true' of <'true'> when GUARD -> body <'true'> when 'true' ->
    /// rest end`: the guard sits in Core Erlang guard position, so a guard
    /// that raises fails silently and falls through to `rest`.
    pub(super) fn guarded_success_doc(
        guard_doc: Document<'static>,
        body_doc: Document<'static>,
        rest_doc: &Document<'static>,
    ) -> Document<'static> {
        form::case_of(
            leaf::atom("true"),
            [
                form::clause(
                    [leaf::atom("true")],
                    Some(guard_doc),
                    body_doc,
                    form::Layout::Flat,
                ),
                form::clause(
                    [leaf::atom("true")],
                    None,
                    rest_doc.clone(),
                    form::Layout::Flat,
                ),
            ],
            form::Layout::Flat,
        )
    }
}

/// The representation of an instance of a user class. It changes when the class is loaded again as
/// another kind, so compiled code may use it only as a guess (BT-7240).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum InstanceShape {
    /// A map with the class at `'$beamtalk_class'`.
    TaggedMap,
    /// `{'beamtalk_object', Class, Module, Pid}`.
    ActorReference,
    /// `{'beamtalk_supervisor', Class, Module, Pid}`.
    SupervisorReference,
}

impl InstanceShape {
    pub(super) const ALL: [Self; 3] = [
        Self::TaggedMap,
        Self::ActorReference,
        Self::SupervisorReference,
    ];
}

impl CoreErlangGenerator {
    /// Compiles a single `Pattern::Type` match arm (`binding :: ClassName ->
    /// body`) — ADR 0107 Phase A.
    ///
    /// Dispatches to one of these runtime-test shapes based on `class`'s
    /// name, generalizing two existing codegen strategies (no new runtime
    /// mechanism is introduced):
    ///
    /// - **`String`** (BT-4173): exactly the `{'beamtalk_string', bytes}`
    ///   2-tuple tag ([`Self::wrap_string_test`]) — a bare binary is a
    ///   `Binary`, never a `String`.
    /// - **`Binary`** (BT-4228): subclass-aware — `is_binary`, else the
    ///   `String` tag test ([`Self::wrap_binary_test`]), so `b :: Binary`
    ///   agrees with `isKindOf: Binary` and also matches a `String`. Write
    ///   byte-vs-text discrimination String-arm-first.
    /// - **Guard-safe BIF primitives** (`Integer` →
    ///   `is_integer`, `Float` → `is_float`, `List` → `is_list`): a
    ///   single-level `case call 'erlang':'is_X'(_Match) of <'true'> -> ...
    ///   <'false'> -> rest end` ([`Self::wrap_bif_test`]), generalizing
    ///   `generate_array_match_arm` (`patterns::match_lowering`)'s outer `is_map` check to an
    ///   arbitrary guard-safe boolean-returning BIF.
    /// - **`Symbol`**: `is_atom(X) andalso X =/= nil andalso X =/= true
    ///   andalso X =/= false` ([`Self::wrap_symbol_test`]), expressed as
    ///   four nested boolean-case tests rather than `andalso` (every
    ///   sub-test is total/side-effect-free, so nesting is equivalent and
    ///   avoids reproducing `andalso`'s try/catch desugaring) — this
    ///   excludes `nil`/`true`/`false` explicitly so an earlier `s ::
    ///   Symbol` arm can never shadow a later `nil ->`/`b :: Boolean` arm
    ///   (all four are plain Erlang atoms with no distinguishing runtime
    ///   tag).
    /// - **`Boolean`**: the guard-safe `is_boolean` BIF
    ///   ([`Self::wrap_bif_test`]), true for exactly `'true'`/`'false'` —
    ///   not a bare `is_atom` guard, for the same shadowing reason as
    ///   `Symbol`.
    /// - **`Dictionary`**: a map without a class tag
    ///   ([`Self::wrap_untagged_map_test`]).
    /// - **User classes** ([`Self::class_arm_test`]): the class name at the
    ///   place where each representation of an instance has it (the
    ///   `'$beamtalk_class'` of a tagged map, `element(2)` of an actor or a
    ///   supervisor reference). An instance of any other class asks
    ///   [`Self::kind_of_call`] (BT-4319), so an instance of a subclass the
    ///   compiler could not see still matches. The test covers every
    ///   representation, whatever kind the class was when this code was
    ///   compiled: it can be loaded again as another kind (BT-7240).
    /// - **Classes with subclasses** (BT-4319, ADR 0107 Phase B):
    ///   [`Self::kind_of_call`] — a runtime `isKindOf:`-equivalent
    ///   class-table lookup, so subclass instances match.
    /// - **`Block`**: `is_function` — a Beamtalk block compiles to a plain
    ///   Erlang `fun`, never a map, so it needs its own guard-safe BIF
    ///   entry rather than falling into the tagged-class path.
    /// - **`True`/`False`/`Nil`/`UndefinedObject`**: `True`/`False` are
    ///   real (sealed, leaf) stdlib subclasses of `Boolean`, and
    ///   `UndefinedObject` (canonical) / `Nil` (legacy alias) are
    ///   the nil class — all four are resolvable, leaf class names a type
    ///   pattern can legally name, but all four compile to a bare atom
    ///   (`'true'`/`'false'`/`'nil'`), never a map, so
    ///   [`Self::wrap_single_atom_test`] tests the one exact atom directly
    ///   instead of the tagged-class `is_map` check.
    pub(super) fn generate_type_pattern(
        &mut self,
        match_var: &str,
        arm: &MatchArm,
        binding: &Identifier,
        class: &Identifier,
        rest_arms: &[MatchArm],
        threading: Option<&MatchThreading<'_>>,
    ) -> Result<Document<'static>> {
        // BT-7097: this arm and the later ones ask for the class only once.
        let known_class = self.open_known_class(match_var, arm, rest_arms);

        // Bind `binding` to the whole matched value and generate guard/body
        // FIRST (before rest_arms) so state_version/temp-var counters are
        // not advanced by later arms before this arm's own codegen — same
        // ordering rationale as `generate_array_match_arm`.
        self.push_scope();
        let core_binding = Self::to_core_erlang_var(&binding.name);
        if binding.name != "_" {
            self.bind_var(&binding.name, &core_binding);
        }
        let body_doc = self.generate_match_arm_body(&arm.body, threading)?;
        self.pop_scope();

        // Rest is generated AFTER the current arm to prevent state leakage,
        // and bound once: every test shape below falls through from several
        // sites (BT-4141).
        let shared = self.generate_shared_rest(match_var, rest_arms, threading)?;
        let rest_doc = shared.apply();

        // Use `case 'true' of <'true'> when GUARD -> body <'true'> when
        // 'true' -> rest end` (Core Erlang guard position) so guard
        // evaluation errors silently fail and fall through, matching Erlang
        // guard semantics — same shape `generate_array_match_arm` uses for
        // its own optional guard.
        let success_doc = if let Some(guard) = &arm.guard {
            let guard_doc = self.generate_guard_expression(guard)?;
            Self::guarded_success_doc(guard_doc, body_doc, &rest_doc)
        } else {
            body_doc
        };

        // `binding` denotes the whole matched value — not a decomposed
        // field, unlike `Pattern::Array`'s per-element extraction. `_ :: T`
        // (BT-5332) binds nothing, so it emits no `let`.
        let bound_success = if binding.name == "_" {
            success_doc
        } else {
            form::let_in(
                leaf::var(core_binding),
                leaf::var(match_var.to_string()),
                success_doc,
                form::Layout::Flat,
            )
        };

        let test_doc =
            self.dispatch_type_pattern_strategy(match_var, &class.name, bound_success, &rest_doc);
        let arms_doc = shared.bind_around(test_doc);
        Ok(match known_class {
            Some(class_doc) => self.close_known_class(match_var, class_doc, arms_doc),
            None => arms_doc,
        })
    }

    /// Picks (and applies) one of `generate_type_pattern`'s per-class
    /// runtime-test strategies — factored out purely to keep
    /// `generate_type_pattern` itself under the line-count lint; see that
    /// function's doc comment for the full strategy breakdown.
    ///
    /// `class_name` is looked up in the routing table first
    /// ([`routing::type_test`], generated from the shared routing fixture,
    /// BT-4292) — a class name whose test shape depends only on the name,
    /// not on `self.class_hierarchy`, is table-driven via
    /// [`Self::render_type_test`]. The fallback below (actor/supervisor/
    /// generic tagged-class) stays a hand-written default: it needs a
    /// hierarchy lookup a static table keyed by name alone cannot express.
    pub(super) fn dispatch_type_pattern_strategy(
        &mut self,
        match_var: &str,
        class_name: &str,
        bound_success: Document<'static>,
        rest_doc: &Document<'static>,
    ) -> Document<'static> {
        if let Some(test) = routing::type_test(class_name) {
            return self.render_type_test(test, match_var, bound_success, rest_doc);
        }
        let own_test = self.class_arm_test(match_var, class_name);
        let test = self.known_class_test(match_var, class_name, own_test);
        Self::branch_on_test(test, bound_success, rest_doc)
    }

    /// Whether the value in `match_var` is an instance of the user class `class_name`
    /// or of a class below it, as a `'true'`/`'false'`: the test of one arm on its own.
    fn class_arm_test(&mut self, match_var: &str, class_name: &str) -> Document<'static> {
        // BT-4319 (ADR 0107 Phase B): a class with subclasses matches its
        // subclasses' instances too (`isKindOf:` semantics), so an exact tag
        // test is wrong. The class table is consulted at run time, which
        // keeps the answer correct for subclasses defined in other files or
        // added by hot reload.
        let is_non_leaf = self
            .pattern_class_hierarchy()
            .is_some_and(|h| !h.direct_subclasses(class_name).is_empty());
        if is_non_leaf {
            return Self::kind_of_call(match_var, class_name);
        }
        // A class with no *visible* subclass keeps a constant-time exact-tag
        // fast path, but an instance of a different user class falls back to
        // the same runtime kind-of test. A subclass the compiler could not
        // see (another package, or added by hot reload after this module was
        // compiled) therefore still matches, and the arm means the same
        // whatever the compiling unit could see (BT-4319).
        //
        // BT-7240: that holds for the representation too. A class that was an
        // actor when this module was compiled can be a value by the time it
        // runs, so the test never says `'false'` because the value has another
        // shape than the class had then.
        let exact = InstanceShape::ALL.map(|shape| {
            let class = leaf::atom(class_name.to_string());
            (self.instance_pattern(shape, class), true_doc())
        });
        let other_references = [
            InstanceShape::ActorReference,
            InstanceShape::SupervisorReference,
        ]
        .map(|shape| {
            let class = leaf::var(self.fresh_temp_var("OtherClass"));
            let pattern = self.instance_pattern(shape, class);
            (pattern, Self::kind_of_call(match_var, class_name))
        });
        // Any other map: the class table reads the class of one without a tag too.
        let other_map = (
            Document::Str("~{}~"),
            Self::kind_of_call(match_var, class_name),
        );
        let no_instance = leaf::var(self.fresh_temp_var("NoMatch"));
        form::case_of(
            leaf::var(match_var.to_string()),
            exact
                .into_iter()
                .chain([other_map])
                .chain(other_references)
                .chain([(no_instance, false_doc())])
                .map(|(pattern, body)| form::clause([pattern], None, body, form::Layout::Flat)),
            form::Layout::Flat,
        )
    }

    /// How an instance of the user class `class_name` is represented.
    pub(super) fn instance_shape(&self, class_name: &str) -> InstanceShape {
        let Some(hierarchy) = self.pattern_class_hierarchy() else {
            return InstanceShape::TaggedMap;
        };
        if hierarchy.is_actor_subclass(class_name) {
            InstanceShape::ActorReference
        } else if hierarchy.is_supervisor_subclass(class_name)
            || hierarchy.is_dynamic_supervisor_subclass(class_name)
        {
            InstanceShape::SupervisorReference
        } else {
            InstanceShape::TaggedMap
        }
    }

    /// Subclass-aware test for a class that has subclasses (BT-4319). The runtime
    /// answers `class_of(X)` inherits from `Class`, agreeing with
    /// `X isKindOf: Class` for any value regardless of its representation
    /// (tagged map, actor or supervisor tuple, primitive).
    ///
    /// `call 'beamtalk_behaviour_intrinsics':'valueIsKindOfClass'(X, 'Class')`,
    /// evaluating to `'true'`/`'false'`.
    fn kind_of_call(match_var: &str, class_name: &str) -> Document<'static> {
        docvec![
            "call 'beamtalk_behaviour_intrinsics':'valueIsKindOfClass'(",
            leaf::var(match_var.to_string()),
            ", ",
            leaf::atom(class_name.to_string()),
            ")"
        ]
    }

    /// Dispatches a routing-table [`Guard`] to its renderer — the one
    /// renderer per guard kind the shared routing fixture names.
    pub(in crate::core_erlang) fn render_type_test(
        &mut self,
        test: Guard,
        match_var: &str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        match test {
            Guard::Bif(bif) => Self::wrap_bif_test(match_var, bif, success, rest),
            Guard::StringTag => self.wrap_string_test(match_var, success, rest),
            Guard::BinaryOrStringTag => self.wrap_binary_test(match_var, success, rest),
            Guard::UnalignedBitstring => Self::wrap_bitstring_test(match_var, success, rest),
            Guard::UnreservedTuple => self.wrap_tuple_test(match_var, success, rest),
            Guard::Symbol => Self::wrap_symbol_test(match_var, success, rest),
            Guard::ExactAtom(atom) => self.wrap_single_atom_test(match_var, atom, success, rest),
            Guard::UntaggedMap => self.wrap_untagged_map_test(match_var, success, rest),
        }
    }

    /// Renders a typed send's [`SendGuard`] around its guarded direct call
    /// (BT-4294): `success` when `var` passes, `rest` otherwise. An exact
    /// guard reuses the type-pattern renderer of its fixture kind, so a
    /// routing guard has one Core Erlang rendering however it is used.
    pub(in crate::core_erlang) fn render_send_guard(
        &mut self,
        guard: SendGuard,
        var: &str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        match guard {
            SendGuard::Exact(test) => self.render_type_test(test, var, success, rest),
            SendGuard::TupleWithoutReservedHead => {
                let test = self.tuple_without_reserved_head_test(var);
                Self::branch_on_test(test, success, rest)
            }
            SendGuard::BareBinary => Self::wrap_bif_test(var, "is_binary", success, rest),
        }
    }

    /// [`SendGuard::TupleWithoutReservedHead`], evaluating to
    /// `'true'`/`'false'`: `is_tuple`, then an empty tuple passes (it has no
    /// head; the dynamic path routes `{}` to `Tuple`), else `element(1)` must
    /// be none of the reserved tags, whatever the size.
    fn tuple_without_reserved_head_test(&mut self, var: &str) -> Document<'static> {
        let v = leaf::var(var.to_string());
        let mut tags: Vec<&'static str> = Vec::new();
        for reserved in routing::reserved_tuple_tags() {
            if !tags.contains(&reserved.tag) {
                tags.push(reserved.tag);
            }
        }
        let other_head = self.fresh_temp_var("Unreserved");
        let mut clauses: Vec<Document<'static>> = Vec::with_capacity(tags.len() + 1);
        for tag in tags {
            clauses.push(docvec!["<", leaf::atom(tag), "> when 'true' -> 'false' "]);
        }
        clauses.push(docvec![
            "<",
            leaf::var(other_head),
            "> when 'true' -> 'true'"
        ]);
        docvec![
            "case call 'erlang':'is_tuple'(",
            v.clone(),
            ") of ",
            "<'true'> when 'true' -> ",
            "case call 'erlang':'=='(call 'erlang':'tuple_size'(",
            v.clone(),
            "), 0) of ",
            "<'true'> when 'true' -> 'true' ",
            "<'false'> when 'true' -> ",
            "case call 'erlang':'element'(1, ",
            v,
            ") of ",
            Document::Vec(clauses),
            " end ",
            "end ",
            "<'false'> when 'true' -> 'false' end"
        ]
    }

    /// `case call 'erlang':'BIF'(_Match) of <'true'> -> success <'false'> ->
    /// rest end` — the single-level generalization of
    /// `generate_array_match_arm`'s outer `is_map` check to an arbitrary
    /// guard-safe boolean-returning BIF (`is_binary`, `is_boolean`, `is_integer`,
    /// `is_float`, `is_list`). No wildcard fallback clause is needed: these
    /// BIFs only ever return `'true'`/`'false'`, exactly like the existing
    /// `is_map` check's 2-clause case.
    fn wrap_bif_test(
        match_var: &str,
        bif: &'static str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        docvec![
            "case call 'erlang':'",
            Document::Str(bif),
            "'(",
            leaf::var(match_var.to_string()),
            ") of ",
            "<'true'> when 'true' -> ",
            success,
            " <'false'> when 'true' -> ",
            rest.clone(),
            " end"
        ]
    }

    /// Tests whether the scrutinee is exactly a `String` —
    /// `{'beamtalk_string', bytes}` (BT-4173). One tuple pattern, which any other
    /// value (no tuple, another size, another tag) fails without raising, so
    /// `rest` is written once (BT-7327: a typed send's `rest` is the dynamic send
    /// with its arguments, and three copies of it cost compile time). The second
    /// clause is marked as the compiler's own: where erlc sees that the value is
    /// a `String`, it would warn that the clause cannot match.
    /// A bare binary never matches: it is a `Binary`, tested by the
    /// `is_binary` BIF entry.
    fn wrap_string_test(
        &mut self,
        match_var: &str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        let elements: Vec<Document<'static>> = (1..string_tag_size())
            .map(|_| leaf::var(self.fresh_temp_var("StringPart")))
            .collect();
        let no_match = self.fresh_temp_var("NoMatch");
        let string_pattern = form::tuple(std::iter::once(leaf::atom(STRING_TAG)).chain(elements));
        form::case_of(
            leaf::var(match_var.to_string()),
            [
                form::clause([string_pattern], None, success, form::Layout::Flat),
                leaf::compiler_generated(form::clause(
                    [leaf::var(no_match)],
                    None,
                    rest.clone(),
                    form::Layout::Flat,
                )),
            ],
            form::Layout::Flat,
        )
    }

    /// Subclass-aware `Binary` test (BT-4228): `is_binary(X)`, else the
    /// [`Self::wrap_string_test`] tag test. `Binary` is sealed with `String`
    /// as its only subclass, so this two-shape test is exactly
    /// `isKindOf: Binary`. The two shapes compute one `'true'`/`'false'`
    /// that a single `case` branches on, so `success` is emitted once
    /// (BT-4141).
    fn wrap_binary_test(
        &mut self,
        match_var: &str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        let is_string = self.wrap_string_test(match_var, true_doc(), &false_doc());
        let is_binary = Self::wrap_bif_test(match_var, "is_binary", true_doc(), &is_string);
        Self::branch_on_test(is_binary, success, rest)
    }

    /// `Bitstring` test (ADR 0141): `is_bitstring(X) andalso not
    /// is_binary(X)`, as two nested guard-safe BIF tests computing one
    /// `'true'`/`'false'` that a single `case` branches on, so `success` is
    /// emitted once (BT-4141).
    fn wrap_bitstring_test(
        match_var: &str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        let not_binary = Self::wrap_bif_test(match_var, "is_binary", false_doc(), &true_doc());
        let is_bitstring = Self::wrap_bif_test(match_var, "is_bitstring", not_binary, &false_doc());
        Self::branch_on_test(is_bitstring, success, rest)
    }

    /// `case <test> of <'true'> -> success <'false'> -> rest end`, for a
    /// test shape rendered with `'true'`/`'false'` at its sites (BT-4141).
    fn branch_on_test(
        test: Document<'static>,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        docvec![
            "case ",
            test,
            " of ",
            "<'true'> when 'true' -> ",
            success,
            " <'false'> when 'true' -> ",
            rest.clone(),
            " end"
        ]
    }

    /// `is_atom(X) andalso X =/= nil andalso X =/= true andalso X =/=
    /// false` (ADR 0107 Phase A `Symbol` guard — see
    /// [`Self::generate_type_pattern`]'s doc for why this excludes the
    /// other atom-representation patterns). Expressed as four nested
    /// 2-clause boolean-case tests rather than `andalso`: every sub-test
    /// here is total and side-effect-free (an atom guard BIF or `=/=`), so
    /// nesting evaluates identically without reproducing `andalso`'s
    /// try/catch desugaring.
    fn wrap_symbol_test(
        match_var: &str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        let v = leaf::var(match_var.to_string());
        let tests = std::iter::once(form::call("erlang", "is_atom", [v.clone()])).chain(
            NON_SYMBOL_ATOMS
                .iter()
                .map(|excluded| form::call("erlang", "=/=", [v.clone(), leaf::atom(*excluded)])),
        );
        tests
            .collect::<Vec<_>>()
            .into_iter()
            .rev()
            .fold(success, |acc, test| {
                docvec![
                    "case ",
                    test,
                    " of ",
                    "<'true'> when 'true' -> ",
                    acc,
                    " <'false'> when 'true' -> ",
                    rest.clone(),
                    " end"
                ]
            })
    }

    /// Exact literal match on a single atom (`'true'`, `'false'`, or
    /// `'nil'`) — used for the `True`/`False` `Boolean` subclasses and the
    /// nil class (`UndefinedObject`, or its legacy alias `Nil`).
    /// None of these is a map, so [`Self::class_arm_test`] would never
    /// match; a bare `is_atom` guard would also be wrong
    /// (see [`Self::generate_type_pattern`]'s doc on why `Symbol`/`Boolean`
    /// need atom-exclusion rather than a bare `is_atom`) — this tests the
    /// exact expected atom directly, falling through to `rest` on any
    /// other value.
    fn wrap_single_atom_test(
        &mut self,
        match_var: &str,
        atom: &'static str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        let no_match = self.fresh_temp_var("NoMatch");
        docvec![
            "case ",
            leaf::var(match_var.to_string()),
            " of ",
            "<'",
            Document::Str(atom),
            "'> when 'true' -> ",
            success,
            " <",
            leaf::var(no_match),
            "> when 'true' -> ",
            rest.clone(),
            " end"
        ]
    }

    /// `Tuple` matches any Erlang tuple **except** the reserved shapes the
    /// runtime gives another meaning: a tuple of a reserved tag's size whose
    /// first element is that tag ([`routing::reserved_tuple_tags`], from the
    /// shared routing fixture — `{'beamtalk_string', _}` is a `String`,
    /// `{'beamtalk_object', _, _, _}` an actor or class object and
    /// `{'beamtalk_supervisor', _, _, _}` a supervisor handle). Without these
    /// exclusions each is *also* a plain Erlang tuple structurally, so
    /// `x :: Tuple` would incorrectly match it too.
    /// (`Supervisor`/`DynamicSupervisor` subclasses
    /// are themselves valid type-pattern `class` names, handled by
    /// [`Self::class_arm_test`] — this exclusion
    /// still applies to an *unrelated* `x :: Tuple` arm that could see one
    /// of these values flow through.)
    ///
    /// The test computes one `'true'`/`'false'`, so `success` is emitted
    /// once (BT-4141).
    fn wrap_tuple_test(
        &mut self,
        match_var: &str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        let is_tuple = self.tuple_shape_test(match_var);
        Self::branch_on_test(is_tuple, success, rest)
    }

    /// The `Tuple` test's shape ([`Self::wrap_tuple_test`]), evaluating to
    /// `'true'`/`'false'`: `is_tuple`, then for each reserved tag size (in
    /// first-seen fixture order) a `tuple_size` check whose `'true'` branch
    /// rejects that size's tags at `element(1)`, falling through size by
    /// size to `'true'`.
    fn tuple_shape_test(&mut self, match_var: &str) -> Document<'static> {
        let v = leaf::var(match_var.to_string());
        let mut sizes: Vec<(u32, Vec<&'static str>)> = Vec::new();
        for reserved in routing::reserved_tuple_tags() {
            match sizes.iter_mut().find(|(size, _)| *size == reserved.size) {
                Some((_, tags)) => tags.push(reserved.tag),
                None => sizes.push((reserved.size, vec![reserved.tag])),
            }
        }
        let mut unreserved = true_doc();
        for (size, tags) in sizes.into_iter().rev() {
            let not_reserved = self.fresh_temp_var("NotReserved");
            let mut clauses: Vec<Document<'static>> = Vec::with_capacity(tags.len() + 1);
            for tag in tags {
                clauses.push(docvec!["<", leaf::atom(tag), "> when 'true' -> 'false' "]);
            }
            clauses.push(docvec![
                "<",
                leaf::var(not_reserved),
                "> when 'true' -> 'true'"
            ]);
            unreserved = docvec![
                "case call 'erlang':'=='(call 'erlang':'tuple_size'(",
                v.clone(),
                "), ",
                leaf::int_lit(i64::from(size)),
                ") of ",
                "<'true'> when 'true' -> ",
                "case call 'erlang':'element'(1, ",
                v.clone(),
                ") of ",
                Document::Vec(clauses),
                " end ",
                "<'false'> when 'true' -> ",
                unreserved,
                " end"
            ];
        }
        docvec![
            "case call 'erlang':'is_tuple'(",
            v,
            ") of ",
            "<'true'> when 'true' -> ",
            unreserved,
            " <'false'> when 'true' -> 'false' end"
        ]
    }

    /// `Dictionary`: a map from which `beamtalk_tagged_map:class_of/1` reads
    /// no class — no `'$beamtalk_class'` tag (a `maps:get/3` default of
    /// `'undefined'`) **and**
    /// no `'__class_mod__'` key, which `class_of/1` honours for a migrated
    /// compiled actor's state (BT-4292). Conservative by one edge: a
    /// `'__class_mod__'` naming a module without `class_name/0` still
    /// dispatches as a `Dictionary` at run time but fails this test, so a
    /// guard built on it only misses (never mis-targets). `success` is
    /// emitted once.
    fn wrap_untagged_map_test(
        &mut self,
        match_var: &str,
        success: Document<'static>,
        rest: &Document<'static>,
    ) -> Document<'static> {
        let is_untagged = self.untagged_map_test_doc(match_var);
        Self::branch_on_test(is_untagged, success, rest)
    }

    /// A boolean expression: whether `match_var` is a plain `Dictionary`, an
    /// Erlang map with no class tag (`'$beamtalk_class'`) and no class-module
    /// key. Shared by the `x :: Dictionary` type test and the optional-key
    /// map patterns of ADR 0155.
    pub(in crate::core_erlang) fn untagged_map_test_doc(
        &mut self,
        match_var: &str,
    ) -> Document<'static> {
        let tagged = self.fresh_temp_var("Tagged");
        let v = leaf::var(match_var.to_string());
        let untagged = form::case_of(
            form::call(
                "maps",
                "get",
                [
                    leaf::atom(sentinel_tags::CLASS_TAG),
                    v.clone(),
                    leaf::atom("undefined"),
                ],
            ),
            [
                form::clause(
                    [leaf::atom("undefined")],
                    None,
                    form::call(
                        "erlang",
                        "not",
                        [form::call(
                            "erlang",
                            "is_map_key",
                            [leaf::atom(sentinel_tags::CLASS_MOD), v.clone()],
                        )],
                    ),
                    form::Layout::Flat,
                ),
                form::clause([leaf::var(tagged)], None, false_doc(), form::Layout::Flat),
            ],
            form::Layout::Flat,
        );
        form::case_of(
            form::call("erlang", "is_map", [v]),
            [
                form::clause([leaf::atom("true")], None, untagged, form::Layout::Flat),
                form::clause([leaf::atom("false")], None, false_doc(), form::Layout::Flat),
            ],
            form::Layout::Flat,
        )
    }
}
