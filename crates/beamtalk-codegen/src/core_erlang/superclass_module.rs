// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Calls from compiled code to the module of a class that can move (BT-7099).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A class asks its superclass's module for what it inherits: `new/0`,
//! `init/1`, `has_method/1` and the rest of a `dispatch/3`. A send whose
//! receiver has a known class calls that class's module, and so does a `spawn`.
//! The module's name is fixed when the caller is compiled, and it can be wrong
//! later: a class made with `ClassBuilder` has no module, and one that is
//! redefined with `ClassBuilder` or loaded into another module leaves its old
//! code behind. So each such call is guarded by the note that the runtime keeps
//! for a class that moved (`beamtalk_superclass_module`), and asks the runtime
//! instead when the note names another module. Until a first class moves there is
//! no note to read, which `beamtalk_class_guard` answers (BT-7120).

use beamtalk_core::ast::ClassDefinition;

use super::CoreErlangGenerator;
use super::class_assumptions::unless_any_class_changed;
use super::sentinel_tags::SUPERCLASS_MODULE_PREFIX;
use beamtalk_cerl_doc::{Document, form, leaf};

/// Erlang's limit on the characters of an atom.
const MAX_ATOM_CHARS: usize = 255;

/// Whether the class in `module` stays in it: a class of the standard library can't be redefined.
fn is_fixed_module(module: &str) -> bool {
    module.starts_with("bt@stdlib@")
}

/// `direct` while `class` is in `module`, else `moved`. See [`SuperclassModule::unless_moved`].
pub(in crate::core_erlang) fn unless_class_moved(
    class: &str,
    module: &str,
    direct: Document<'static>,
    moved: Document<'static>,
) -> Document<'static> {
    while_class_in_module(class, module, direct, moved, |read| {
        unless_any_class_changed(leaf::atom(module.to_string()), read)
    })
}

/// [`unless_class_moved`] for code that only runs once `beamtalk_class_guard:changed/0` answered
/// `true`: it doesn't ask that again.
pub(in crate::core_erlang) fn unless_class_moved_after_change(
    class: &str,
    module: &str,
    direct: Document<'static>,
    moved: Document<'static>,
) -> Document<'static> {
    while_class_in_module(class, module, direct, moved, |read| read)
}

/// `current` makes the module that the class is in from the read of its key.
fn while_class_in_module(
    class: &str,
    module: &str,
    direct: Document<'static>,
    moved: Document<'static>,
    current: impl FnOnce(Document<'static>) -> Document<'static>,
) -> Document<'static> {
    if is_fixed_module(module) {
        return direct;
    }
    let mut key = String::from(SUPERCLASS_MODULE_PREFIX);
    key.push_str(class);
    if key.chars().count() > MAX_ATOM_CHARS {
        // The runtime keeps no note for such a name (`beamtalk_superclass_module:key/1`).
        return moved;
    }
    form::case_of(
        current(module_read_doc(key, module)),
        [
            form::clause(
                [leaf::atom(module.to_string())],
                None,
                direct,
                form::Layout::Flat,
            ),
            form::clause([leaf::var("_")], None, moved, form::Layout::Flat),
        ],
        form::Layout::Flat,
    )
}

/// The module that the class of `key` is in, for code compiled while it was in `module`.
///
/// No class has a key until one leaves its module, and `beamtalk_class_guard:changed/0` answers
/// `false` until then. That call costs less than half of the read (BT-7120), so it comes first
/// ([`unless_class_moved`]). The answer is `module` itself on that path, so `erlc` goes from it
/// straight to the direct call.
fn module_read_doc(key: String, module: &str) -> Document<'static> {
    form::call(
        "persistent_term",
        "get",
        [leaf::atom(key), leaf::atom(module.to_string())],
    )
}

/// The superclass of a class, as the class is compiled against it.
pub(in crate::core_erlang) struct SuperclassModule {
    /// The class that is being compiled.
    pub(in crate::core_erlang) class_name: String,
    /// Its superclass.
    pub(in crate::core_erlang) superclass: String,
    /// The module the superclass is in now.
    pub(in crate::core_erlang) module: String,
}

impl SuperclassModule {
    /// `direct` while the superclass is in `module`, else `moved`.
    ///
    /// ```erlang
    /// case case call 'beamtalk_class_guard':'changed'() of
    ///        <'false'> when 'true' -> 'bt@app@counter'
    ///        <_> when 'true' ->
    ///          call 'persistent_term':'get'('$bt_superclass_module:Counter', 'bt@app@counter')
    ///      end of
    ///   <'bt@app@counter'> when 'true' -> Direct
    ///   <_> when 'true' -> Moved
    /// end
    /// ```
    ///
    /// Only `direct` for a class of the standard library, which can't be redefined.
    pub(in crate::core_erlang) fn unless_moved(
        &self,
        direct: Document<'static>,
        moved: Document<'static>,
    ) -> Document<'static> {
        unless_class_moved(&self.superclass, &self.module, direct, moved)
    }

    /// The instance that the superclass's `new/0` answers.
    pub(in crate::core_erlang) fn new_call(&self) -> Document<'static> {
        self.unless_moved(
            form::call(self.module.clone(), "new", []),
            form::call(
                "beamtalk_class_instantiation",
                "parent_new",
                [leaf::atom(self.class_name.clone())],
            ),
        )
    }

    /// The state that the superclass's `init/1` answers for `args`.
    pub(in crate::core_erlang) fn init_call(&self, args: &Document<'static>) -> Document<'static> {
        self.unless_moved(
            form::call(self.module.clone(), "init", [args.clone()]),
            form::call(
                "beamtalk_class_instantiation",
                "parent_init",
                [leaf::atom(self.class_name.clone()), args.clone()],
            ),
        )
    }

    /// The secret slots and selectors that the superclass and the classes above it declare.
    pub(in crate::core_erlang) fn secrets_call(&self) -> Document<'static> {
        self.unless_moved(
            form::call(self.module.clone(), "__beamtalk_secrets", []),
            form::call(
                "beamtalk_actor_redaction",
                "inherited_secrets",
                [leaf::atom(self.class_name.clone())],
            ),
        )
    }

    /// The idle time after which the superclass's actors hibernate.
    pub(in crate::core_erlang) fn hibernate_after_call(&self) -> Document<'static> {
        self.unless_moved(
            form::call(
                "beamtalk_actor",
                "hibernate_after",
                [leaf::atom(self.module.clone())],
            ),
            form::call(
                "beamtalk_actor",
                "inherited_hibernate_after",
                [leaf::atom(self.class_name.clone())],
            ),
        )
    }

    /// Whether the superclass or a class above it has the method `Selector`.
    pub(in crate::core_erlang) fn has_method_call(&self) -> Document<'static> {
        self.unless_moved(
            form::call(self.module.clone(), "has_method", [leaf::var("Selector")]),
            form::call(
                "beamtalk_dispatch",
                "inherits_method",
                [leaf::var("Selector"), leaf::atom(self.class_name.clone())],
            ),
        )
    }

    /// An inherited send in a `dispatch/3`, which `direct` makes while the superclass is in
    /// `module`.
    pub(in crate::core_erlang) fn inherited_send(
        &self,
        direct: Document<'static>,
    ) -> Document<'static> {
        self.unless_moved(
            direct,
            form::call(
                "beamtalk_dispatch",
                "inherited_value",
                [
                    leaf::var("Selector"),
                    leaf::var("Args"),
                    leaf::var("Self"),
                    leaf::atom(self.class_name.clone()),
                ],
            ),
        )
    }
}

impl CoreErlangGenerator {
    /// Whether a call from this unit to `class` in `module` needs the guard: not for a class that
    /// can't be redefined, and not for the unit's own class, whose code runs while the class is
    /// in it.
    pub(in crate::core_erlang) fn is_guarded_class_module(
        &self,
        class: &str,
        module: &str,
    ) -> bool {
        !is_fixed_module(module) && self.own_class_module(class).is_none()
    }

    /// The superclass of `class`; `None` for `ProtoObject`, which has none.
    pub(in crate::core_erlang) fn superclass_module(
        &self,
        class: &ClassDefinition,
    ) -> Option<SuperclassModule> {
        let superclass = class.superclass_name();
        Some(SuperclassModule {
            class_name: class.name.name.to_string(),
            superclass: superclass.to_string(),
            module: self.superclass_module_name(superclass)?,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn text(superclass: &str, module: &str) -> String {
        SuperclassModule {
            class_name: "Sub".to_string(),
            superclass: superclass.to_string(),
            module: module.to_string(),
        }
        .new_call()
        .to_pretty_string()
    }

    #[test]
    fn a_superclass_that_can_be_redefined_is_guarded() {
        let code = text("Base", "bt@app@base");
        assert!(
            code.contains("'persistent_term':'get'('$bt_superclass_module:Base', 'bt@app@base')"),
            "{code}"
        );
        assert!(code.contains("call 'bt@app@base':'new'()"), "{code}");
        assert!(
            code.contains("call 'beamtalk_class_instantiation':'parent_new'('Sub')"),
            "{code}"
        );
    }

    #[test]
    fn a_stdlib_superclass_is_called_directly() {
        assert_eq!(
            text("Value", "bt@stdlib@value"),
            "call 'bt@stdlib@value':'new'()"
        );
    }

    #[test]
    fn a_name_too_long_for_a_key_always_asks_the_runtime() {
        let code = text(&"B".repeat(250), "bt@app@b");
        assert_eq!(
            code,
            "call 'beamtalk_class_instantiation':'parent_new'('Sub')"
        );
    }
}
