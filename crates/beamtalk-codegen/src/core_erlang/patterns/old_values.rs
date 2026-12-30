// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Map patterns on a `Value` built before a hot reload added a field (BT-6773).
//!
//! A map pattern matches a `Value` by its stored keys, so an instance that
//! lacks a field added since would take the wrong arm, or raise in a
//! destructure. `beamtalk_value_shape` supplies the field, as it does for
//! `self.x` (`value_type_codegen::slot_reads`). Only symbol keys can name a
//! field. A map pattern nested in another pattern matches the stored keys.

use super::super::CoreErlangGenerator;
use super::super::sentinel_tags;
use super::super::value_type_codegen::slot_reads::VALUE_SHAPE_MODULE;
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{docvec, join, leaf};
use beamtalk_core::ast::{MapPatternKey, MatchArm, Pattern};

/// `~{k := P, …}~`
fn exact_map_pattern(
    pairs: impl IntoIterator<Item = (Document<'static>, Document<'static>)>,
) -> Document<'static> {
    let pairs: Vec<Document<'static>> = pairs
        .into_iter()
        .map(|(key, value)| docvec![key, " := ", value])
        .collect();
    docvec!["~{", join(pairs, &Document::Str(", ")), "}~"]
}

/// The symbol keys that the top-level map patterns of `arms` require.
fn required_symbol_keys(arms: &[MatchArm]) -> Vec<String> {
    let mut keys: Vec<String> = Vec::new();
    for arm in arms {
        let Pattern::Map { pairs, .. } = &arm.pattern else {
            continue;
        };
        // A pattern with an optional key matches no `Value` (ADR 0155).
        if super::optional_map_keys::pattern_has_optional_key(&arm.pattern) {
            continue;
        }
        for pair in pairs {
            if let MapPatternKey::Symbol(key) = &pair.key
                && !keys.iter().any(|k| k == key.as_str())
            {
                keys.push(key.to_string());
            }
        }
    }
    keys
}

impl CoreErlangGenerator {
    /// The scrutinee of a `match:` whose arms have map patterns: `value_doc`,
    /// in its class's current shape when it is a tagged map that lacks a key
    /// the arms name. An untagged map costs one failed key test, a `Value`
    /// that holds the keys one match.
    ///
    /// The fast clause asks for the keys of every arm. With one clause per arm,
    /// an old instance that holds the keys of a later arm would skip an earlier
    /// arm that its completed copy matches.
    ///
    /// ```erlang
    /// let Raw = <value> in
    /// case Raw of
    ///   <~{'$beamtalk_class' := Tag, 'x' := Held}~> when 'true' -> Raw
    ///   <~{'$beamtalk_class' := Tag}~> when 'true' ->
    ///     call 'beamtalk_value_shape':'current'(Raw)
    ///   <_> when 'true' -> Raw
    /// end
    /// ```
    pub(super) fn current_shape_scrutinee(
        &mut self,
        arms: &[MatchArm],
        value_doc: &Document<'static>,
    ) -> Document<'static> {
        let keys = required_symbol_keys(arms);
        if keys.is_empty() {
            return value_doc.clone();
        }
        let raw = self.fresh_temp_var("Raw");
        // `_` is an ordinary variable in Core Erlang, so each one needs a name.
        let tag = (
            leaf::atom(sentinel_tags::CLASS_TAG),
            leaf::var(self.fresh_temp_var("Tag")),
        );
        let held: Vec<(Document<'static>, Document<'static>)> = keys
            .into_iter()
            .map(|key| (leaf::atom(key), leaf::var(self.fresh_temp_var("Held"))))
            .collect();
        let holds_keys = exact_map_pattern(std::iter::once(tag.clone()).chain(held));
        let raw_doc = || leaf::var(raw.clone());
        form::let_in(
            raw_doc(),
            value_doc.clone(),
            form::case_of(
                raw_doc(),
                [
                    form::clause([holds_keys], None, raw_doc(), Layout::Flat),
                    form::clause(
                        [exact_map_pattern([tag])],
                        None,
                        form::call(VALUE_SHAPE_MODULE, "current", [raw_doc()]),
                        Layout::Flat,
                    ),
                    form::clause([Document::Str("_")], None, raw_doc(), Layout::Flat),
                ],
                Layout::Flat,
            ),
            Layout::Flat,
        )
    }

    /// The value of a destructure's required `key`: the one `rhs_var` holds,
    /// else what `beamtalk_value_shape:pattern_key/2` answers or raises.
    /// A key that the runtime keeps inside a value is not read (BT-7403, BT-7449).
    pub(super) fn destructured_key_doc(
        &mut self,
        key: &MapPatternKey,
        rhs_var: &str,
    ) -> Document<'static> {
        let held_guard = super::type_tests::map_keys_guard(rhs_var, [key]);
        let key_doc = super::map_pattern_key_doc(key);
        let rhs = || leaf::var(rhs_var.to_string());
        let held = self.fresh_temp_var("Held");
        let read_or_raise = self.annotate_current_send_call(form::call(
            VALUE_SHAPE_MODULE,
            "pattern_key",
            [key_doc.clone(), rhs()],
        ));
        form::case_of(
            rhs(),
            [
                form::clause(
                    [exact_map_pattern([(
                        key_doc.clone(),
                        leaf::var(held.clone()),
                    )])],
                    held_guard,
                    leaf::var(held),
                    Layout::Flat,
                ),
                form::clause([Document::Str("_")], None, read_or_raise, Layout::Flat),
            ],
            Layout::Flat,
        )
    }

    /// The check of `#{} := value`, which names no key: `value` must be a
    /// `Dictionary`, as for an arm `#{}`.
    pub(super) fn required_dictionary_doc(&mut self, rhs_var: &str) -> Document<'static> {
        self.annotate_current_send_call(form::call(
            VALUE_SHAPE_MODULE,
            "require_dictionary",
            [leaf::var(rhs_var.to_string())],
        ))
    }
}
