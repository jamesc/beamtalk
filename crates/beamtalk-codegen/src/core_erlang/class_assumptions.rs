// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What a class module was compiled to rely on, given to the runtime when it loads (BT-7120).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Compiled code uses a fact about another class without looking it up while the `changed/0` of
//! that class's guard module answers `false`: the module that the class is in, its superclasses
//! where a `match:` decides on them, the function that a class-side send runs, and that a method
//! only reads a slot. That is right only if the runtime knows the facts and makes the guard answer
//! `true` before one of them stops being so. So a module gives its facts to
//! `beamtalk_class_assumptions:record/1` in its `-on_load`, before any of its code can run. That
//! also makes the guard modules, which have no file.
//!
//! Only a module with that `-on_load` may leave the look-up out. Code of the REPL and scripts have
//! none, and [`CoreErlangGenerator::assume`] tells their send sites to look the fact up each time.

use std::cell::RefCell;

use super::CoreErlangGenerator;
use super::sentinel_tags::CLASS_GUARD_PREFIX;
use beamtalk_cerl_doc::{Document, docvec, form, join, leaf, line};

/// One fact about a class. The runtime reads the same shapes
/// (`beamtalk_class_assumptions:assumption/0`).
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(in crate::core_erlang) enum ClassAssumption {
    /// `class` never left the module it was in when this code was compiled
    /// (`superclass_module.rs`). Every other fact says that too.
    Module { class: String },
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

/// Erlang's limit on the bytes of a module's name in a `.beam` file.
const MAX_MODULE_NAME_BYTES: usize = 255;

impl ClassAssumption {
    /// The class that the fact is about.
    fn class(&self) -> &str {
        let (Self::Module { class }
        | Self::Chain { class, .. }
        | Self::ClassSide { class, .. }
        | Self::Getter { class, .. }) = self;
        class
    }

    /// The module whose `changed/0` answers `false` while the fact holds. `None` for a class with
    /// too long a name for one, which is looked up each time.
    fn guard(&self) -> Option<String> {
        let mut name = String::from(CLASS_GUARD_PREFIX);
        name.push_str(self.class());
        (name.len() <= MAX_MODULE_NAME_BYTES).then_some(name)
    }

    fn doc(&self) -> Document<'static> {
        let atom = |name: &String| leaf::atom(name.clone());
        match self {
            Self::Module { class } => form::tuple([leaf::atom("module"), atom(class)]),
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
        self.class_assumptions = Some(RefCell::default());
    }

    /// The guard module to ask before relying on `fact`, which the module then gives to the
    /// runtime. `None` in a module that gives it nothing, and for a class that is not loaded as this
    /// module takes it to be (`CodegenOptions::with_unsettled_classes`): the code looks the fact up
    /// each time.
    pub(in crate::core_erlang) fn rely_on(&self, fact: ClassAssumption) -> Option<String> {
        let facts = self.class_assumptions.as_ref()?;
        let guard = fact.guard()?;
        if self.is_unsettled_class(fact.class()) {
            return None;
        }
        facts.borrow_mut().insert(fact);
        Some(guard)
    }

    /// Whether `class` or a superclass of it is among the unsettled ones.
    fn is_unsettled_class(&self, class: &str) -> bool {
        let unsettled = &self.unsettled_classes;
        !unsettled.is_empty()
            && (unsettled.contains(class)
                || self.class_hierarchy.as_ref().is_some_and(|hierarchy| {
                    let superclasses = hierarchy.superclass_chain(class);
                    superclasses
                        .iter()
                        .any(|name| unsettled.contains(name.as_str()))
                }))
    }

    /// `unchanged` while the guard says that `fact` holds, else `lookup`; only `lookup` without a
    /// guard ([`Self::rely_on`]).
    pub(in crate::core_erlang) fn assume(
        &self,
        fact: ClassAssumption,
        unchanged: Document<'static>,
        lookup: Document<'static>,
    ) -> Document<'static> {
        unless_class_changed(self.rely_on(fact), unchanged, lookup)
    }

    /// `do <the call that gives the module's facts to the runtime>`, if it has any. Send sites that
    /// are compiled after this rely on nothing.
    pub(in crate::core_erlang) fn take_assumptions_doc(&mut self) -> Option<Document<'static>> {
        if fault!(DropRecordedAssumptions) {
            return None;
        }
        let facts = self.class_assumptions.take()?.into_inner();
        if facts.is_empty() {
            return None;
        }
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
    pub(in crate::core_erlang) fn unrecorded_assumptions(&self) -> Vec<ClassAssumption> {
        self.class_assumptions
            .iter()
            .flat_map(|facts| facts.borrow().iter().cloned().collect::<Vec<_>>())
            .collect()
    }
}

/// `unchanged` while the `changed/0` of the module `guard` answers `false`, else `lookup`; only
/// `lookup` without a guard.
pub(in crate::core_erlang) fn unless_class_changed(
    guard: Option<String>,
    unchanged: Document<'static>,
    lookup: Document<'static>,
) -> Document<'static> {
    let Some(guard) = guard else {
        return lookup;
    };
    let layout = form::Layout::Flat;
    form::case_of(
        form::call(guard, "changed", []),
        [
            form::clause([leaf::atom("false")], None, unchanged, layout),
            form::clause([leaf::var("_")], None, lookup, layout),
        ],
        layout,
    )
}
