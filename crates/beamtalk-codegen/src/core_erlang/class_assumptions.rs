// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What a class module was compiled to rely on, given to the runtime when it loads (BT-7120).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Compiled code uses a fact about another class without looking it up while
//! `beamtalk_class_guard:changed/0` answers `false`: the superclasses of a class that a `match:`
//! decides on, and the function that a class-side send runs. That is right only if the runtime
//! knows the facts and makes the guard answer `true` before one of them stops being so. So a
//! module gives its facts to `beamtalk_class_assumptions:record/1` in its `-on_load`, before any
//! of its code can run.
//!
//! Only a module with that `-on_load` may leave the look-up out. Code of the REPL and scripts have
//! none, and [`CoreErlangGenerator::assume`] tells their send sites to look the fact up each time.

use std::collections::BTreeSet;

use super::CoreErlangGenerator;
use beamtalk_cerl_doc::{Document, docvec, form, join, leaf, line};

/// One fact about a class. The runtime reads the same shapes
/// (`beamtalk_class_assumptions:assumption/0`).
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(in crate::core_erlang) enum ClassAssumption {
    /// `class` has the superclasses that `chain` names (`superclass_chain_atom`).
    Chain { class: String, chain: String },
    /// `selector` sent to the class `class` runs `module:function`.
    ClassSide {
        class: String,
        selector: String,
        module: String,
        function: String,
    },
    /// `selector` sent to an instance of `class` answers the field of that name, and does nothing else.
    Getter { class: String, selector: String },
}

impl ClassAssumption {
    fn doc(&self) -> Document<'static> {
        let atom = |name: &String| leaf::atom(name.clone());
        match self {
            Self::Chain { class, chain } => {
                form::tuple([leaf::atom("chain"), atom(class), atom(chain)])
            }
            Self::ClassSide {
                class,
                selector,
                module,
                function,
            } => form::tuple([
                leaf::atom("class_side"),
                atom(class),
                atom(selector),
                atom(module),
                atom(function),
            ]),
            Self::Getter { class, selector } => {
                form::tuple([leaf::atom("getter"), atom(class), atom(selector)])
            }
        }
    }
}

impl CoreErlangGenerator {
    /// From here on the module's send sites may rely on a fact that they [`Self::assume`]. The
    /// module must then have the `-on_load` of [`Self::take_assumptions_doc`].
    pub(in crate::core_erlang) fn start_assumptions(&mut self) {
        self.class_assumptions = Some(BTreeSet::new());
    }

    /// Whether [`Self::assume`] makes a site that relies on its fact.
    pub(in crate::core_erlang) fn records_assumptions(&self) -> bool {
        self.class_assumptions.is_some()
    }

    /// `unchanged` while the guard says that no class has changed, else `lookup`. Only `lookup` in a
    /// module that gives no facts to the runtime.
    pub(in crate::core_erlang) fn assume(
        &mut self,
        fact: ClassAssumption,
        unchanged: Document<'static>,
        lookup: Document<'static>,
    ) -> Document<'static> {
        let Some(facts) = self.class_assumptions.as_mut() else {
            return lookup;
        };
        facts.insert(fact);
        unless_any_class_changed(unchanged, lookup)
    }

    /// `do <the call that gives the module's facts to the runtime>`, if it has any. Send sites that are
    /// compiled after this rely on nothing.
    pub(in crate::core_erlang) fn take_assumptions_doc(&mut self) -> Option<Document<'static>> {
        if fault!(DropRecordedAssumptions) {
            return None;
        }
        let facts = self.class_assumptions.take().filter(|f| !f.is_empty())?;
        let list = docvec![
            "[",
            join(facts.iter().map(ClassAssumption::doc), &Document::Str(", ")),
            "]"
        ];
        Some(docvec![
            line(),
            form::do_prefix(form::call("beamtalk_class_assumptions", "record", [list]))
        ])
    }

    /// The facts that code of this module relies on and that no `-on_load` gives to the runtime.
    /// Nothing would notice a change of them, so a finished module must have none.
    pub(in crate::core_erlang) fn unrecorded_assumptions(&self) -> Vec<&ClassAssumption> {
        self.class_assumptions.iter().flatten().collect()
    }
}

/// `unchanged` while `beamtalk_class_guard:changed/0` answers `false`, else `lookup`.
pub(in crate::core_erlang) fn unless_any_class_changed(
    unchanged: Document<'static>,
    lookup: Document<'static>,
) -> Document<'static> {
    let layout = form::Layout::Flat;
    form::case_of(
        form::call("beamtalk_class_guard", "changed", []),
        [
            form::clause([leaf::atom("false")], None, unchanged, layout),
            form::clause([leaf::var("_")], None, lookup, layout),
        ],
        layout,
    )
}
