// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which stdlib methods compiled code runs in place of a send.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! `list do: [...]`, `a + b` or `flag ifTrue: [...]` compile to a loop, a BIF
//! or a `case` for the receivers they are made for. No send happens there, so a
//! stdlib module loaded later with another source of `List>>do:` would change
//! some call sites and not others. The runtime refuses such a load
//! (`beamtalk_inlined_method`, BT-7071). The list it reads is derived here:
//! [`inlined_receivers`] asks the tables the lowerings themselves use, and
//! [`inlined_methods`] resolves each selector against the stdlib's classes.
//!
//! `tests/inlined_methods_drift.rs` compiles a send of every stdlib selector
//! and compares what is in the generated code with [`inlined_receivers`].

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;

use beamtalk_core::ast::{KeywordPart, MessageSelector, WellKnownSelector, normalize};
use beamtalk_core::construct_descriptors::{Construct, ConstructKind, descriptor_of};
use beamtalk_core::semantic_analysis::number_coercion::OperatorFamily;
use beamtalk_core::source_analysis::Span;
use beamtalk_core::state_threading_selectors::{
    StructuralBinary, is_dictionary_inline_lookup, structural_binary,
};

use super::in_place_read::classes_read_in_place;
use super::intrinsics::PERFORM_WITH_ARGS_TIMEOUT;

/// The receivers for which compiled code answers a selector itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InlinedReceivers {
    /// Every receiver: the method is never sent (`isNil`, `==`).
    Every,
    /// Every receiver that answers the selector with a stdlib method: the fold
    /// of a block that assigns a captured variable (ADR 0133).
    EveryCollection,
    /// Instances of these classes.
    Classes(&'static [&'static str]),
}

const NUMBERS: InlinedReceivers = InlinedReceivers::Classes(&["Integer", "Float", "Character"]);
const INTEGERS: InlinedReceivers = InlinedReceivers::Classes(&["Integer", "Character"]);
const ORDERED: InlinedReceivers =
    InlinedReceivers::Classes(&["Integer", "Float", "Character", "String", "Symbol"]);
const BOOLEANS: InlinedReceivers = InlinedReceivers::Classes(&["True", "False"]);
const BLOCKS: InlinedReceivers = InlinedReceivers::Classes(&["Block"]);
const DICTIONARIES: InlinedReceivers = InlinedReceivers::Classes(&["Dictionary"]);

/// The receivers for which compiled code answers `selector` without sending
/// it, or `None` when it is always a send.
#[must_use]
pub fn inlined_receivers(selector: &MessageSelector) -> Option<InlinedReceivers> {
    if selector.is_answered_by_compiler() {
        return Some(InlinedReceivers::Every);
    }
    let name = selector.name();
    if let MessageSelector::Binary(op) = selector {
        return match structural_binary(op) {
            Some(StructuralBinary::Power) => Some(NUMBERS),
            Some(StructuralBinary::Remainder) => Some(INTEGERS),
            Some(StructuralBinary::Concat) => Some(InlinedReceivers::Classes(&["List", "String"])),
            Some(StructuralBinary::Equality(_)) => Some(InlinedReceivers::Every),
            // Looked up in the class, so it finds the new method.
            Some(StructuralBinary::MethodLookup) => None,
            None => OperatorFamily::of(op).map(|family| match family {
                OperatorFamily::Arithmetic => NUMBERS,
                OperatorFamily::Ordering => ORDERED,
            }),
        };
    }
    if let Some(row) = descriptor_of(&name) {
        return Some(match row.kind {
            ConstructKind::BooleanConditional | ConstructKind::ShortCircuit => BOOLEANS,
            ConstructKind::NilConditional => InlinedReceivers::Every,
            ConstructKind::WhileLoop | ConstructKind::Exception => BLOCKS,
            ConstructKind::CountedLoop => INTEGERS,
            ConstructKind::Iteration | ConstructKind::Fold | ConstructKind::Search => {
                match row.construct {
                    // Any other collection is walked with its own `do:`, or
                    // natively until that is replaced (the runtime's flags).
                    Construct::Do => InlinedReceivers::Classes(&["List", "Dictionary"]),
                    Construct::DoWithKey | Construct::KeysAndValuesDo => DICTIONARIES,
                    _ => InlinedReceivers::EveryCollection,
                }
            }
        });
    }
    if is_dictionary_inline_lookup(&name) {
        return Some(DICTIONARIES);
    }
    if selector.is_block_invocation()
        || normalize::written_unary_loop_selectors().contains(&name.as_str())
    {
        return Some(BLOCKS);
    }
    // The negation of the other two-block conditional, and `not`: like
    // `ifTrue:`, a `case` whose last arm sends to any other receiver.
    if matches!(name.as_str(), "ifFalse:ifTrue:" | "not") {
        return Some(BOOLEANS);
    }
    // An actor's method reads and writes its own fields itself.
    if matches!(
        name.as_str(),
        "fieldAt:" | "fieldAt:put:" | "hasField:" | "clearField:"
    ) {
        return Some(InlinedReceivers::Every);
    }
    // Only for a receiver whose class is known when it is compiled.
    if let Some(classes) = classes_read_in_place(&name) {
        return Some(InlinedReceivers::Classes(classes));
    }
    match selector.well_known() {
        // The raise and the look-up of `perform:` are compiled in, whatever the
        // stdlib's own methods of these names say.
        Some(
            WellKnownSelector::Error
            | WellKnownSelector::IsKindOf
            | WellKnownSelector::Perform
            | WellKnownSelector::PerformWithArgs,
        ) => Some(InlinedReceivers::Every),
        _ if name == PERFORM_WITH_ARGS_TIMEOUT => Some(InlinedReceivers::Every),
        _ => None,
    }
}

/// [`inlined_receivers`] of the selector spelled `name`.
#[must_use]
pub fn inlined_receivers_of(name: &str) -> Option<InlinedReceivers> {
    inlined_receivers(&selector_of(name))
}

fn selector_of(name: &str) -> MessageSelector {
    if name.contains(':') && name.starts_with(|c: char| c.is_alphabetic() || c == '_') {
        MessageSelector::Keyword(
            name.split_inclusive(':')
                .map(|part| KeywordPart::new(part, Span::new(0, 0)))
                .collect(),
        )
    } else if name.starts_with(|c: char| c.is_alphabetic() || c == '_') {
        MessageSelector::Unary(name.into())
    } else {
        MessageSelector::Binary(name.into())
    }
}

/// A stdlib class, as far as [`inlined_methods`] needs it.
#[derive(Debug, Clone)]
pub struct StdlibClass<'a> {
    /// `None` for a root class.
    pub superclass: Option<&'a str>,
    /// The instance methods the class defines itself.
    pub selectors: BTreeSet<&'a str>,
}

/// `class → selectors`: the instance methods whose source must not change while
/// code compiled against the stdlib is loaded.
///
/// For a receiver of class `C` that is `C`'s chain up to the class that defines
/// the method. The classes below the definer are listed too: a method added
/// there would answer the sends, and not the call sites compiled in place.
#[must_use]
pub fn inlined_methods<'a>(
    classes: &BTreeMap<&'a str, StdlibClass<'a>>,
) -> BTreeMap<&'a str, BTreeSet<&'a str>> {
    let selectors: BTreeSet<&str> = classes
        .values()
        .flat_map(|class| class.selectors.iter().copied())
        .collect();
    let mut listed: BTreeMap<&str, BTreeSet<&str>> = BTreeMap::new();
    for selector in selectors {
        let Some(receivers) = inlined_receivers_of(selector) else {
            continue;
        };
        for (&name, class) in classes {
            let is_receiver = match receivers {
                // No class may define such a method below the stdlib's own.
                InlinedReceivers::Every => class.selectors.contains(selector),
                InlinedReceivers::EveryCollection => true,
                InlinedReceivers::Classes(names) => names.contains(&name),
            };
            if !is_receiver {
                continue;
            }
            for class in chain_to_definer(classes, name, selector) {
                listed.entry(class).or_default().insert(selector);
            }
        }
    }
    listed
}

/// `class` and its superclasses up to the one that defines `selector`; empty
/// when none does.
fn chain_to_definer<'a>(
    classes: &BTreeMap<&'a str, StdlibClass<'a>>,
    class: &'a str,
    selector: &str,
) -> Vec<&'a str> {
    let mut chain = Vec::new();
    let mut current = Some(class);
    while let Some(name) = current {
        let Some(info) = classes.get(name) else {
            break;
        };
        chain.push(name);
        if info.selectors.contains(selector) {
            return chain;
        }
        current = info.superclass;
    }
    Vec::new()
}

/// The Erlang header the runtime reads the list from.
#[must_use]
pub fn erlang_header(methods: &BTreeMap<&str, BTreeSet<&str>>) -> String {
    let mut code = String::from(
        "%% AUTO-GENERATED from stdlib/src/*.bt by `beamtalk build-stdlib` — do not edit manually.\n\
         %% Copyright 2026 James Casey\n\
         %% SPDX-License-Identifier: Apache-2.0\n\
         \n\
         %% The stdlib instance methods that compiled code runs in place of a send\n\
         %% (`crates/beamtalk-codegen/src/core_erlang/inlined_methods.rs`).\n\
         \n\
         -ifndef(BEAMTALK_INLINED_METHODS_HRL).\n\
         -define(BEAMTALK_INLINED_METHODS_HRL, true).\n\
         \n\
         -define(BEAMTALK_INLINED_METHODS, #{\n",
    );
    for (i, (class, selectors)) in methods.iter().enumerate() {
        let _ = writeln!(code, "    '{class}' => [");
        for (j, selector) in selectors.iter().enumerate() {
            let sep = if j + 1 == selectors.len() { "" } else { "," };
            let _ = writeln!(code, "        '{selector}'{sep}");
        }
        let sep = if i + 1 == methods.len() { "" } else { "," };
        let _ = writeln!(code, "    ]{sep}");
    }
    code.push_str("}).\n\n-endif.\n");
    code
}

#[cfg(test)]
mod tests {
    use super::*;

    fn class<'a>(superclass: Option<&'a str>, selectors: &[&'a str]) -> StdlibClass<'a> {
        StdlibClass {
            superclass,
            selectors: selectors.iter().copied().collect(),
        }
    }

    #[test]
    fn a_method_is_listed_in_every_class_up_to_its_definer() {
        let classes = BTreeMap::from([
            ("Object", class(None, &["isNil", "reversed"])),
            ("Collection", class(Some("Object"), &["count:", "do:"])),
            (
                "List",
                class(Some("Collection"), &["count:", "do:", "reversed", "size"]),
            ),
            ("Set", class(Some("Collection"), &["do:"])),
            ("DateTime", class(Some("Object"), &["<"])),
        ]);
        let expected = BTreeMap::from([
            ("Object", BTreeSet::from(["isNil"])),
            ("Collection", BTreeSet::from(["count:"])),
            ("List", BTreeSet::from(["count:", "do:", "size"])),
            ("Set", BTreeSet::from(["count:"])),
        ]);
        assert_eq!(inlined_methods(&classes), expected);
    }
}
