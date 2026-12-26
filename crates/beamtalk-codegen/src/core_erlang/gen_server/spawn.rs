// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor spawn and instantiation error code generation.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Generates an actor module's `spawn*` functions and its `new/0`, `new/1`.
//! Each is one call to `beamtalk_actor_start` (ADR 0170 §3), which holds the
//! argument check, the start, the wrapping of the pid and the errors.

use super::super::CoreErlangGenerator;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::Layout;
use beamtalk_cerl_doc::{Document, form, leaf, line};
use beamtalk_core::ast::Module;

/// The runtime module that starts an actor, and refuses to.
const ACTOR_START_MODULE: &str = "beamtalk_actor_start";

/// Which family of per-actor-module spawn entry points to generate or call.
///
/// `Plain` is `spawn/0,1` (`spawn` / `spawnWith:`); `Monitored` is
/// `spawn_monitored/0,1` (`spawnMonitored` / `spawnMonitoredWith:`, BT-4104),
/// which answers `{Actor, MonitorRef}` with the monitor created atomically
/// with the process (`beamtalk_actor:safe_spawn_monitored/2`).
/// `MonitoredAsync` is `spawn_monitored_async/0,1` (`spawnMonitoredAsync` /
/// `spawnMonitoredAsyncWith:`, BT-4477): the same `{Actor, MonitorRef}` answer
/// but the caller does not wait for `init/1` or `initialize`
/// (`beamtalk_actor:safe_spawn_monitored_async/2`), so a start failure arrives
/// as the monitor's `DOWN`, not as a raise.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::core_erlang) enum SpawnVariant {
    Plain,
    Monitored,
    MonitoredAsync,
}

impl SpawnVariant {
    /// Every variant, in the order an actor module defines them. The
    /// exhaustive `match` below makes a new variant a compile error here until
    /// it is listed.
    pub(in crate::core_erlang) const ALL: [Self; 3] = {
        match Self::Plain {
            Self::Plain | Self::Monitored | Self::MonitoredAsync => {}
        }
        [Self::Plain, Self::Monitored, Self::MonitoredAsync]
    };

    /// The variant an anonymous class-side spawn selector belongs to, or
    /// `None` when the selector/arity is not one.
    pub(in crate::core_erlang) fn of_selector(selector: &str, arity: usize) -> Option<Self> {
        Self::ALL
            .into_iter()
            .find(|variant| variant.selectors().get(arity) == Some(&selector))
    }

    /// The exported per-module function name.
    pub(in crate::core_erlang) fn function_name(self) -> &'static str {
        match self {
            Self::Plain => "spawn",
            Self::Monitored => "spawn_monitored",
            Self::MonitoredAsync => "spawn_monitored_async",
        }
    }

    /// The `beamtalk_class_instantiation` helper a class-method self-send
    /// lowers to.
    pub(in crate::core_erlang) fn class_self_helper(self) -> &'static str {
        match self {
            Self::Plain => "class_self_spawn",
            Self::Monitored => "class_self_spawn_monitored",
            Self::MonitoredAsync => "class_self_spawn_monitored_async",
        }
    }

    /// The selectors of the variant's function of no argument and of its
    /// function of the init map.
    fn selectors(self) -> [&'static str; 2] {
        match self {
            Self::Plain => ["spawn", "spawnWith:"],
            Self::Monitored => ["spawnMonitored", "spawnMonitoredWith:"],
            Self::MonitoredAsync => ["spawnMonitoredAsync", "spawnMonitoredAsyncWith:"],
        }
    }
}

/// Why a class's `spawn*` functions refuse to start it, as
/// `beamtalk_actor_start:refuse_spawn/3` takes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::core_erlang) enum SpawnRefusal {
    /// The class is abstract.
    Abstract,
    /// A `native:` class cannot be started monitored: its backing module's own
    /// `start_link` has no atomic monitor (BT-4104, BT-4477).
    NativeMonitored,
}

impl SpawnRefusal {
    fn atom(self) -> &'static str {
        match self {
            Self::Abstract => "abstract",
            Self::NativeMonitored => "native_monitored",
        }
    }
}

/// The functions `name/0` and `name/1`, the second of the init map, that are
/// one call each to a function of `beamtalk_actor_start`. `call` builds that call
/// from the init map (`~{}~` in `name/0`) and the selector of the function.
fn actor_start_functions(
    name: &str,
    selectors: [&'static str; 2],
    call: impl Fn(Document<'static>, Document<'static>) -> Document<'static>,
) -> Document<'static> {
    let function = |params: Vec<Document<'static>>, init_args, selector| {
        let body = call(init_args, leaf::atom(selector));
        docvec![form::fun_def(name, params, body, Layout::Block), "\n\n"]
    };
    let [unary, keyword] = selectors;
    let init_args = leaf::var("InitArgs");
    docvec![
        function(Vec::new(), Document::Str("~{}~"), unary),
        function(vec![init_args.clone()], init_args, keyword),
    ]
}

impl CoreErlangGenerator {
    /// Generates `variant`'s function of no argument and its function of the
    /// init map:
    ///
    /// ```erlang
    /// 'spawn'/0 = fun () ->
    ///     call 'beamtalk_actor_start':'spawn_instance'('Counter', 'counter', ~{}~, 'spawn')
    /// 'spawn'/1 = fun (InitArgs) ->
    ///     call 'beamtalk_actor_start':'spawn_instance'('Counter', 'counter', InitArgs, 'spawnWith:')
    /// ```
    ///
    /// Every spawn of the class goes through these functions: a literal
    /// `Counter spawn` calls them, and so do the dynamic send
    /// (`beamtalk_class_instantiation:handle_spawn/4`) and `self spawn` in a
    /// class method (`class_self_spawn`). A call site never calls
    /// `spawn_instance/4` itself, so a class that is reloaded as abstract is
    /// not started by a caller compiled before that.
    pub(in crate::core_erlang) fn generate_spawn_functions(
        &mut self,
        variant: SpawnVariant,
    ) -> Document<'static> {
        let class = leaf::atom(self.class_name());
        let module = leaf::atom(self.module_name.clone());
        actor_start_functions(
            variant.function_name(),
            variant.selectors(),
            |init_args, selector| {
                form::call(
                    ACTOR_START_MODULE,
                    "spawn_instance",
                    [class.clone(), module.clone(), init_args, selector],
                )
            },
        )
    }

    /// Generates `variant`'s two functions for a class that they must not start:
    ///
    /// ```erlang
    /// 'spawn'/0 = fun () ->
    ///     call 'beamtalk_actor_start':'refuse_spawn'('Shape', 'spawn', 'abstract')
    /// ```
    pub(in crate::core_erlang) fn generate_refused_spawn_functions(
        &mut self,
        variant: SpawnVariant,
        why: SpawnRefusal,
    ) -> Document<'static> {
        let class = leaf::atom(self.class_name());
        actor_start_functions(
            variant.function_name(),
            variant.selectors(),
            |_, selector| {
                form::call(
                    ACTOR_START_MODULE,
                    "refuse_spawn",
                    [class.clone(), selector, leaf::atom(why.atom())],
                )
            },
        )
    }

    /// Generates an actor's `new/0` and `new/1`, which raise: an actor is made
    /// with `spawn` and `spawnWith:`.
    ///
    /// `handle_new_compiled`'s `Module:new` reaches them, past class-method
    /// dispatch. `actor.bt`'s own `class sealed new` / `new:` signal the same
    /// error from Beamtalk code; no dispatch path reaches those bodies today.
    pub(in crate::core_erlang) fn generate_refused_new_functions() -> Document<'static> {
        actor_start_functions("new", ["new", "new:"], |_, selector| {
            form::call(ACTOR_START_MODULE, "refuse_new", [selector])
        })
    }

    /// Builds the 4-step `instantiation_error` let-chain expression that always
    /// raises, for the `new/0`, `new/1` of a value or object class that has no
    /// instances to make.
    ///
    /// ```text
    /// let Error0 = call 'beamtalk_error':'new'('instantiation_error', '<class>') in
    /// let Error1 = call 'beamtalk_error':'with_selector'(Error0, '<selector>') in
    /// let Error2 = call 'beamtalk_error':'with_hint'(Error1, <<"hint">>) in
    /// call 'beamtalk_error':'raise'(Error2)
    /// ```
    pub(in crate::core_erlang) fn instantiation_error_expr(
        class_name: impl Into<String>,
        selector: impl Into<String>,
        hint: &str,
    ) -> Document<'static> {
        docvec![
            super::super::errors::BeamtalkErrorChain::new(
                "instantiation_error",
                leaf::atom(class_name)
            )
            .selector(leaf::atom(selector))
            .hint(leaf::binary_lit(hint))
            .build(
                vec![
                    super::super::errors::ErrorBinding::plain("Error0"),
                    super::super::errors::ErrorBinding::plain("Error1"),
                    super::super::errors::ErrorBinding::plain("Error2")
                ],
                line()
            ),
            "call 'beamtalk_error':'raise'(Error2)",
        ]
    }

    /// Generates the `superclass/0` class method for reflection.
    ///
    /// Returns the superclass name as an atom, or `'nil'` for root classes.
    ///
    /// # Generated Code
    ///
    /// ```erlang
    /// 'superclass'/0 = fun () -> 'Actor'
    /// ```
    #[allow(clippy::unused_self)] // method on impl for API consistency
    pub(in crate::core_erlang) fn generate_superclass_function(
        &self,
        module: &Module,
    ) -> Document<'static> {
        let superclass_atom = module
            .classes
            .first()
            .and_then(|c| c.superclass.as_ref())
            .map_or("nil", |s| s.name.as_str());

        let doc = docvec![
            docvec![
                "'superclass'/0 = fun () -> ",
                leaf::atom(superclass_atom.to_string()),
            ],
            "\n",
            "\n",
        ];
        doc
    }
}

#[cfg(test)]
mod tests {
    use super::{SpawnRefusal, SpawnVariant};
    use crate::core_erlang::CoreErlangGenerator;
    use beamtalk_core::ast::{ClassDefinition, ClassKind, Module};
    use beamtalk_core::test_helpers::test_support::empty_module;

    fn generator() -> CoreErlangGenerator {
        CoreErlangGenerator::new("counter")
    }

    fn module_with_superclass(sc: &str) -> Module {
        let class = ClassDefinition::test("Counter", Some(sc), ClassKind::Actor);
        Module {
            pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
            literal_comments: beamtalk_core::ast::LiteralComments::default(),
            classes: vec![class],
            ..empty_module()
        }
    }

    /// Each `spawn*` function is one call to the runtime, with the arguments it
    /// was given as a list.
    #[test]
    fn spawn_functions_are_one_call_each() {
        for (variant, function, selector) in [
            (SpawnVariant::Plain, "spawn", "spawn"),
            (SpawnVariant::Monitored, "spawn_monitored", "spawnMonitored"),
            (
                SpawnVariant::MonitoredAsync,
                "spawn_monitored_async",
                "spawnMonitoredAsync",
            ),
        ] {
            let out = generator()
                .generate_spawn_functions(variant)
                .to_pretty_string();
            assert_eq!(
                out,
                format!(
                    "'{function}'/0 = fun () ->\n    \
                     call 'beamtalk_actor_start':'spawn_instance'('Counter', 'counter', ~{{}}~, '{selector}')\n\n\
                     '{function}'/1 = fun (InitArgs) ->\n    \
                     call 'beamtalk_actor_start':'spawn_instance'('Counter', 'counter', InitArgs, '{selector}With:')\n\n"
                )
            );
        }
    }

    #[test]
    fn refused_spawn_functions_are_one_call_each() {
        for (why, atom) in [
            (SpawnRefusal::Abstract, "abstract"),
            (SpawnRefusal::NativeMonitored, "native_monitored"),
        ] {
            let out = generator()
                .generate_refused_spawn_functions(SpawnVariant::Monitored, why)
                .to_pretty_string();
            assert_eq!(
                out,
                format!(
                    "'spawn_monitored'/0 = fun () ->\n    \
                     call 'beamtalk_actor_start':'refuse_spawn'('Counter', 'spawnMonitored', '{atom}')\n\n\
                     'spawn_monitored'/1 = fun (InitArgs) ->\n    \
                     call 'beamtalk_actor_start':'refuse_spawn'('Counter', 'spawnMonitoredWith:', '{atom}')\n\n"
                )
            );
        }
    }

    #[test]
    fn refused_new_functions_are_one_call_each() {
        assert_eq!(
            CoreErlangGenerator::generate_refused_new_functions().to_pretty_string(),
            "'new'/0 = fun () ->\n    call 'beamtalk_actor_start':'refuse_new'('new')\n\n\
             'new'/1 = fun (InitArgs) ->\n    call 'beamtalk_actor_start':'refuse_new'('new:')\n\n"
        );
    }

    #[test]
    fn instantiation_error_expr_builds_error_chain() {
        let out =
            CoreErlangGenerator::instantiation_error_expr("MyClass", "new", "Use spawn instead")
                .to_pretty_string();
        assert!(
            out.contains("instantiation_error"),
            "expected error kind: {out}"
        );
        assert!(out.contains("'MyClass'"), "expected class atom: {out}");
        assert!(out.contains("'new'"), "expected selector atom: {out}");
        assert!(out.contains("with_hint"), "expected hint call: {out}");
        assert!(out.contains("raise"), "expected raise call: {out}");
    }

    #[test]
    fn generate_superclass_function_no_classes_returns_nil() {
        let g = generator();
        let m = empty_module();
        let out = g.generate_superclass_function(&m).to_pretty_string();
        assert!(
            out.contains("'superclass'/0 = fun ()"),
            "expected superclass/0: {out}"
        );
        assert!(out.contains("'nil'"), "expected nil atom: {out}");
    }

    #[test]
    fn generate_superclass_function_returns_superclass_atom() {
        let g = generator();
        let m = module_with_superclass("Actor");
        let out = g.generate_superclass_function(&m).to_pretty_string();
        assert!(out.contains("'Actor'"), "expected Actor atom: {out}");
    }
}
