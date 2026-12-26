// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Spawn and instantiation sends.
//!
//! Lowers `spawn`/`spawnWith:`/`await` and the other instantiation intrinsics
//! sent to a class reference or to `self` in a class method, including
//! supervisor starts and named-registration spawns.
//!
//! **DDD Context:** Compilation — Code Generation

use crate::core_erlang::gen_server::SpawnVariant;
use crate::core_erlang::superclass_module::unless_class_moved;
use crate::core_erlang::{CoreErlangGenerator, Result};

use super::ClassSendArgs;
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Expression, Literal, MessageSelector};

/// A named-registration spawn sent to `self` in a class method
/// (`spawnAs:` / `spawnWith:as:`), lowered to a
/// `beamtalk_class_instantiation` helper.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::core_erlang) enum NamedSpawn {
    /// `spawnAs:`.
    As,
    /// `spawnWith:as:`.
    WithAs,
}

impl NamedSpawn {
    /// Every form, for the runtime export contract
    /// (`runtime_export_contract_tests`). The exhaustive `match` makes a new
    /// form a compile error here until it is listed.
    #[cfg(test)]
    pub(in crate::core_erlang) const ALL: [Self; 2] = {
        match Self::As {
            Self::As | Self::WithAs => {}
        }
        [Self::As, Self::WithAs]
    };

    /// The `beamtalk_class_instantiation` helper it calls.
    pub(in crate::core_erlang) fn helper(self) -> &'static str {
        match self {
            Self::As => "class_self_spawn_as",
            Self::WithAs => "class_self_spawn_with",
        }
    }

    /// The selector, as the atom passed to the helper.
    pub(super) fn selector(self) -> &'static str {
        match self {
            Self::As => "spawnAs:",
            Self::WithAs => "spawnWith:as:",
        }
    }

    /// The prefix of the result variable.
    fn result_prefix(self) -> &'static str {
        match self {
            Self::As => "SpawnAsRes",
            Self::WithAs => "SpawnWithAsRes",
        }
    }
}

/// The call shape a spawn-family send to a class reference was lowered to,
/// passed to `beamtalk_class_instantiation:resolve_spawn_module_or_raise/3`
/// so a shadowed class resolved at call time is checked against it (BT-4404).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::core_erlang) enum SpawnTargetKind {
    /// `Module:spawn/0,1` or `Module:spawn_monitored/0,1`: needs an actor.
    Actor,
    /// `beamtalk_supervisor:class_start/4`: needs a supervisor.
    Supervisor,
}

impl SpawnTargetKind {
    /// The `Kind` atom the runtime helper takes.
    pub(super) fn runtime_atom(self) -> &'static str {
        match self {
            Self::Actor => "actor",
            Self::Supervisor => "supervisor",
        }
    }
}

/// The class-side spawn-family selectors that start a supervisor instance
/// (ADR 0135 §1), with their arities: lowered for supervisor receivers to
/// `beamtalk_supervisor:class_start/4` instead of the actor spawn intrinsics.
/// `spawnMonitored`/`spawnMonitoredWith:` (BT-4104) are here only so a
/// supervisor receiver reaches `class_start/4`'s clear unsupported error
/// rather than a `spawn_monitored` export supervisor modules do not have.
pub(in crate::core_erlang) fn is_supervisor_spawn_selector(
    selector_atom: &str,
    arity: usize,
) -> bool {
    matches!(
        (selector_atom, arity),
        ("spawn" | "spawnMonitored" | "spawnMonitoredAsync", 0)
            | (
                "spawnWith:" | "spawnAs:" | "spawnMonitoredWith:" | "spawnMonitoredAsyncWith:",
                1,
            )
            | ("spawnWith:as:", 2)
    )
}

impl CoreErlangGenerator {
    /// Handles the spawn-family intrinsics. (The name predates BT-5909, which
    /// removed the `await` intrinsics; ADR 0135 refers to it.)
    ///
    /// Returns `Some(())` if the message was handled, `None` if it should
    /// fall through to the next dispatch strategy.
    pub(super) fn try_handle_spawn_await(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
    ) -> Result<Option<Document<'static>>> {
        // ADR 0135 §1: the spawn family on a Supervisor/DynamicSupervisor
        // class reference starts the tree in the caller via the runtime
        // start helper (a supervisor module has no `spawn/0,1`).
        if let Expression::ClassReference { name, package, .. } = receiver {
            let selector_atom = selector.name();
            if is_supervisor_spawn_selector(&selector_atom, arguments.len())
                && self.is_supervisor_class(&name.name)
            {
                let pkg = package.as_ref().map(|p| p.name.as_str());
                let module_doc = self.class_reference_spawn_module_doc(
                    &name.name,
                    pkg,
                    &selector_atom,
                    SpawnTargetKind::Supervisor,
                );
                let doc = self.generate_supervisor_class_start(
                    leaf::atom(name.name.to_string()),
                    module_doc,
                    &selector_atom,
                    ClassSendArgs::Exprs(arguments),
                )?;
                return Ok(Some(doc));
            }
        }

        // `spawn`/`spawnWith:` and (BT-4104) `spawnMonitored`/
        // `spawnMonitoredWith:` on a class reference call the module's own
        // `spawn/0,1` / `spawn_monitored/0,1` in the calling process — so a
        // monitored spawn's monitor belongs to the sender. Only match
        // ClassReference, not Identifier.
        if let Expression::ClassReference { name, package, .. } = receiver
            && let Some(variant) = SpawnVariant::of_selector(&selector.name(), arguments.len())
        {
            let pkg = package.as_ref().map(|p| p.name.as_str());
            let doc = self.generate_actor_spawn_qualified(
                &name.name,
                pkg,
                &selector.name(),
                arguments.first(),
                variant,
            )?;
            return Ok(Some(doc));
        }

        Ok(None)
    }

    /// BT-6058: the keys of a lone map-literal argument when every key is a
    /// symbol literal (`#{#a => x, #b => y}`),
    /// de-duplicated and sorted (the order is irrelevant to the runtime's
    /// subset check, and a canonical order lets call sites with the same keys
    /// share one cache entry); `None` for anything else (a variable, a computed key, a
    /// non-literal argument, an empty map). Only then is the init-key set
    /// known at the call site.
    pub(in crate::core_erlang) fn literal_atom_keys(
        arguments: ClassSendArgs<'_>,
    ) -> Option<Vec<String>> {
        let ClassSendArgs::Exprs([Expression::MapLiteral { pairs, .. }]) = arguments else {
            return None;
        };
        if pairs.is_empty() {
            return None;
        }
        let mut keys: Vec<String> = Vec::with_capacity(pairs.len());
        for pair in pairs {
            let Expression::Literal(Literal::Symbol(name), _) = &pair.key else {
                return None;
            };
            keys.push(name.to_string());
        }
        keys.sort();
        keys.dedup();
        Some(keys)
    }

    /// A Core Erlang list of atom literals: `['a', 'b']`.
    pub(in crate::core_erlang) fn atom_list_doc(atoms: &[String]) -> Document<'static> {
        let items: Vec<Document<'static>> = atoms.iter().map(|a| leaf::atom(a.clone())).collect();
        docvec!["[", Self::join_docs_with_commas(items), "]"]
    }

    /// Lowers instantiation-like selectors (`new`, `spawn`, `spawnAs:`, ...) into
    /// direct calls on `beamtalk_class_instantiation`, bypassing the class
    /// `gen_server` to avoid deadlock from within a class method.
    ///
    /// ClassName/Module create an instance of the CALLING class (the
    /// running class `gen_server` process) for inherited factory methods.
    ///
    /// ADR 0109 amendment: ClassName/Module/IsAbstract are derived from
    /// `ClassSelf` (closure-captured) rather than read from the process
    /// dictionary, so a block invoked from *another* process still
    /// resolves against the block's own lexical class — preserving that intent
    /// rather than overriding it (`ClassSelf` already carries the same value the
    /// process dictionary did in every non-block case).
    pub(super) fn try_instantiation_intrinsic(
        &mut self,
        selector_atom: &str,
        arguments: ClassSendArgs<'_>,
    ) -> Result<Option<Document<'static>>> {
        // ADR 0135 §1: `self spawn…` in a class method of a supervisor class
        // starts a supervisor instance of the receiving class (a subclass
        // when inherited) in the calling process.
        if is_supervisor_spawn_selector(selector_atom, arguments.len())
            && self.is_supervisor_class(&self.class_name())
        {
            let doc = self.generate_supervisor_class_start(
                Self::class_self_name_doc(),
                Self::class_self_module_doc(selector_atom),
                selector_atom,
                arguments,
            )?;
            return Ok(Some(doc));
        }
        match selector_atom {
            "new" | "new:" => {
                // BT-6058: `self new: #{#a => x, #b => y}` — every key an atom
                // literal. The runtime proves the keys declared for the receiving
                // class once per class generation, then skips `check_init_args/5`.
                let literal_keys = if selector_atom == "new:" {
                    Self::literal_atom_keys(arguments)
                } else {
                    None
                };
                // Hoist the arguments' preludes ahead of the call.
                let (args_preamble, args_doc) = self.thread_class_send_args(arguments)?;
                if let Some(keys) = literal_keys {
                    let call_doc = form::call(
                        "beamtalk_class_instantiation",
                        "class_self_new_declared",
                        [
                            Self::class_self_name_doc(),
                            Self::atom_list_doc(&keys),
                            args_doc,
                        ],
                    );
                    return Ok(Some(self.close_prelude(&args_preamble, call_doc, "NewRes")));
                }
                let call_doc = docvec![
                    "call 'beamtalk_class_instantiation':'class_self_new'(",
                    Self::class_self_name_doc(),
                    ", ",
                    Self::class_self_module_doc(selector_atom),
                    ", [",
                    args_doc,
                    "])"
                ];
                Ok(Some(self.close_prelude(&args_preamble, call_doc, "NewRes")))
            }
            // BT-4104: `spawnMonitored`/`spawnMonitoredWith:` lower the same
            // way to `class_self_spawn_monitored` — the monitor belongs to the
            // process running the class method (its caller).
            "spawn"
            | "spawnWith:"
            | "spawnMonitored"
            | "spawnMonitoredWith:"
            | "spawnMonitoredAsync"
            | "spawnMonitoredAsyncWith:" => {
                let Some(variant) = SpawnVariant::of_selector(selector_atom, arguments.len())
                else {
                    return Ok(None);
                };
                let (args_preamble, args_doc) = self.thread_class_send_args(arguments)?;
                let call_doc = docvec![
                    "call 'beamtalk_class_instantiation':",
                    leaf::atom(variant.class_self_helper()),
                    "(",
                    Self::class_self_name_doc(),
                    ", ",
                    Self::class_self_module_doc(selector_atom),
                    ", call 'beamtalk_class_instantiation':'resolve_is_abstract_or_raise'(",
                    Self::class_self_name_doc(),
                    ", ",
                    leaf::atom(selector_atom),
                    "), [",
                    args_doc,
                    "])"
                ];
                Ok(Some(self.close_prelude(
                    &args_preamble,
                    call_doc,
                    "SpawnRes",
                )))
            }
            // Named-registration spawn variants inherited from Actor.
            // Without these arms, the fallthrough in the caller emits
            // `call 'CURRENT_MODULE':'spawnAs' / 'spawnWithas'` — neither function
            // exists, so calls crash at runtime with `undef`.
            "spawnAs:" => Ok(Some(
                self.generate_class_self_named_spawn(NamedSpawn::As, arguments)?,
            )),
            "spawnWith:as:" => Ok(Some(
                self.generate_class_self_named_spawn(NamedSpawn::WithAs, arguments)?,
            )),
            _ => Ok(None),
        }
    }

    /// True when `class_name` is `Supervisor`, `DynamicSupervisor` or a
    /// subclass of either (ADR 0135 §1 carve-out from the actor spawn
    /// intrinsics).
    fn is_supervisor_class(&self, class_name: &str) -> bool {
        self.supervisor_classes.contains(class_name)
            || self.class_hierarchy.as_ref().is_some_and(|h| {
                h.is_supervisor_subclass(class_name) || h.is_dynamic_supervisor_subclass(class_name)
            })
    }

    /// True when the compiler can prove `class_name` is neither an actor nor
    /// a supervisor: it has a `ClassInfo` whose superclass chain is fully
    /// known and reaches neither `Actor` nor a supervisor base (BT-4443). An
    /// unknown class or an incomplete chain is not proof, matching the
    /// runtime's `beamtalk_supervisor:spawn_kind/1` treating `unknown` as
    /// "decides nothing". The hierarchy is keyed by bare name, so callers
    /// only ask this of an unqualified reference.
    fn is_known_non_spawnable_class(&self, class_name: &str) -> bool {
        !self.is_supervisor_class(class_name)
            && self.class_hierarchy.as_ref().is_some_and(|h| {
                h.has_class(class_name)
                    && !h.has_cross_file_parent(class_name)
                    && !h.is_actor_subclass(class_name)
            })
    }

    /// Whether a spawn-family send to the class reference `class_name`
    /// (optionally `package`-qualified) resolves the module it starts its
    /// process from at call time rather than pinning it (BT-4278).
    ///
    /// Normally the module is the compile-time one
    /// (`compiled_module_name_qualified`). An *unqualified* reference to a shadowed name
    /// ([`Self::is_shadowed_class`]) is one last-wins runtime class, so the
    /// compile-time package's module is not necessarily the one a dynamic
    /// send reaches: the module is resolved at call time from the class
    /// registry instead, through the same lookup helper as the class-side
    /// `self spawn` family ([`Self::class_module_lookup_doc`]) —
    ///
    /// ```erlang
    /// call 'beamtalk_class_instantiation':'resolve_spawn_module_or_raise'('Counter', 'spawn', 'actor')
    /// ```
    ///
    /// The trailing kind lets the runtime reject a winning class of a
    /// different kind (an actor where a supervisor start was compiled, a
    /// Value class, …) with a structured error (BT-4404).
    ///
    /// The spawn itself stays in the caller (a dynamic `class_send` would
    /// start it inside the class `gen_server`, and has no monitored-spawn
    /// clause). A package-qualified reference (`json@Counter spawn`) to a
    /// shadowed name says which of the classes it means, and keeps the module.
    ///
    /// BT-4443: an unqualified reference to a class the compiler knows is
    /// not spawnable ([`Self::is_known_non_spawnable_class`]) resolves at
    /// call time too. A pinned `Module:spawn/0` on a Value or Object class
    /// would fail with a raw `undef` (the type checker's class-side
    /// does-not-understand is only a lint, not a build error), whereas the
    /// lookup raises the same structured `does_not_understand` as the dynamic
    /// route (`beamtalk_class_instantiation:do_handle_spawn/5`) — and still
    /// spawns in the caller if the class has since been redefined as an
    /// actor.
    ///
    /// BT-6614: so does a class whose module is not certain
    /// ([`Self::is_class_module_uncertain`]), and a package-qualified one
    /// ([`Self::is_qualified_class_module_uncertain`]).
    fn spawn_module_resolved_at_runtime(&self, class_name: &str, package: Option<&str>) -> bool {
        match package {
            Some(package) => self.is_qualified_class_module_uncertain(package, class_name),
            None => {
                self.is_shadowed_class(class_name)
                    || self.is_known_non_spawnable_class(class_name)
                    || self.is_class_module_uncertain(class_name)
            }
        }
    }

    /// Whether the module of `class_name` can be another one when the send
    /// runs. In a running workspace the module a name gives may belong to
    /// another class: after `RnX renameTo: #RnY`, `bt@rn_x` is `RnY`'s, and a
    /// new `RnX` is in `bt@rn_x__2`. That leaves two references that must not
    /// pin a module:
    ///
    /// - to a class this compile knows nothing of, where the name would only
    ///   be a guess;
    /// - to a class that is in such a module now, since it gets its usual one
    ///   back when it is removed and loaded again.
    ///
    /// Neither happens for the resolved classes of a build. A unit compiled
    /// without any class index keeps the derived name.
    fn is_class_module_uncertain(&self, class_name: &str) -> bool {
        let registry = self.class_module_registry();
        if registry.is_empty()
            || self.own_class_module(class_name).is_some()
            || Self::is_known_stdlib_type(class_name)
        {
            return false;
        }
        registry
            .module_for_class(&self.own_package_id(), class_name)
            .is_none_or(|module| !is_usual_module(module.as_str(), class_name))
    }

    /// [`Self::is_class_module_uncertain`] for `package@class_name`.
    ///
    /// An expression at the prompt is in no package, and its index has every
    /// loaded class under that unit's own key. Only a class that is in the very
    /// module the qualified name gives is certain there. In a unit of a
    /// package, a class of a dependency can be missing from the index; its
    /// derived name is right.
    fn is_qualified_class_module_uncertain(&self, package: &str, class_name: &str) -> bool {
        let registry = self.class_module_registry();
        if registry.is_empty()
            || self.is_shadowed_class(class_name)
            || self.own_class_module(class_name).is_some()
            || Self::is_known_stdlib_type(class_name)
        {
            return false;
        }
        let own = self.own_package_id();
        if !self.module_name.starts_with("bt@") {
            let named =
                beamtalk_core::ast::resolve_qualified_module_name(class_name, Some(package));
            return registry
                .module_for_class(&own, class_name)
                .is_none_or(|module| module.as_str() != named);
        }
        let target = beamtalk_core::semantic_analysis::PackageId::Package(package.to_string());
        match registry.module_for_class(&target, class_name) {
            Some(module) => !is_usual_module(module.as_str(), class_name),
            None => own == target,
        }
    }

    /// The module of `package@class_name`, looked up when the send runs. The
    /// runtime raises when the class of that name is another package's.
    fn qualified_spawn_module_lookup_doc(
        package: &str,
        class_name: &str,
        selector_atom: &str,
        kind: SpawnTargetKind,
    ) -> Document<'static> {
        form::call(
            "beamtalk_class_instantiation",
            "resolve_qualified_spawn_module_or_raise",
            [
                leaf::binary_lit(package),
                leaf::atom(class_name.to_string()),
                leaf::atom(selector_atom.to_string()),
                leaf::atom(kind.runtime_atom()),
            ],
        )
    }

    /// See [`Self::spawn_module_resolved_at_runtime`] for when the module is
    /// looked up at call time rather than pinned.
    ///
    /// `kind` is the call shape the caller emits around the module; the
    /// runtime lookup checks the winning class can take it (BT-4404).
    pub(super) fn class_reference_spawn_module_doc(
        &self,
        class_name: &str,
        package: Option<&str>,
        selector_atom: &str,
        kind: SpawnTargetKind,
    ) -> Document<'static> {
        let lookup = match package {
            Some(package) => {
                Self::qualified_spawn_module_lookup_doc(package, class_name, selector_atom, kind)
            }
            None => Self::class_module_lookup_doc(
                leaf::atom(class_name.to_string()),
                selector_atom,
                Some(kind),
            ),
        };
        if self.spawn_module_resolved_at_runtime(class_name, package) {
            return lookup;
        }
        // BT-7099: the class may be in another module, or in none, by the time the send runs.
        let module = self.compiled_module_name_qualified(class_name, package);
        if !self.is_guarded_class_module(class_name, &module) {
            return leaf::atom(module);
        }
        unless_class_moved(
            self.class_module_guard(class_name, &module),
            class_name,
            &module,
            leaf::atom(module.clone()),
            lookup,
        )
    }

    /// Lowers a spawn-family send on a supervisor class (ADR 0135 §1) to the
    /// runtime start helper, run in the caller's process — never class-method
    /// dispatch, which would run the whole tree start inside the class
    /// `gen_server`:
    ///
    /// ```erlang
    /// call 'beamtalk_supervisor':'class_start'('Pool', 'bt@pool', 'spawnWith:', [Args])
    /// ```
    fn generate_supervisor_class_start(
        &mut self,
        class_doc: Document<'static>,
        module_doc: Document<'static>,
        selector_atom: &str,
        arguments: ClassSendArgs<'_>,
    ) -> Result<Document<'static>> {
        let (args_preamble, args_doc) = self.thread_class_send_args(arguments)?;
        let call_doc = docvec![
            "call 'beamtalk_supervisor':'class_start'(",
            class_doc,
            ", ",
            module_doc,
            ", ",
            leaf::atom(selector_atom.to_string()),
            ", [",
            args_doc,
            "])"
        ];
        Ok(self.close_prelude(&args_preamble, call_doc, "SupStart"))
    }

    /// Shared emitter for `self spawnAs:` and `self spawnWith:as:` in
    /// class-method context. Emits a call to `beamtalk_class_instantiation`'s
    /// Result-returning helper with ClassName/Module/IsAbstract derived from
    /// `ClassSelf` (ADR 0109 amendment — see `try_instantiation_intrinsic`),
    /// followed by the Beamtalk-level arguments.
    fn generate_class_self_named_spawn(
        &mut self,
        named: NamedSpawn,
        arguments: ClassSendArgs<'_>,
    ) -> Result<Document<'static>> {
        let selector_atom = named.selector();
        let (args_preamble, args_doc) = self.thread_class_send_args(arguments)?;
        let call_doc = docvec![
            "call 'beamtalk_class_instantiation':'",
            Document::Str(named.helper()),
            "'(",
            Self::class_self_name_doc(),
            ", ",
            Self::class_self_module_doc(selector_atom),
            ", call 'beamtalk_class_instantiation':'resolve_is_abstract_or_raise'(",
            Self::class_self_name_doc(),
            ", ",
            leaf::atom(selector_atom),
            "), ",
            args_doc,
            ")"
        ];
        Ok(self.close_prelude(&args_preamble, call_doc, named.result_prefix()))
    }

    /// Generates actor spawn with optional package qualifier (ADR 0070 Phase 2).
    ///
    /// When `package` is `Some`, uses `resolve_qualified_module_name` to compute
    /// the BEAM module name directly (e.g., `json@Parser` → `bt@json@parser`).
    /// When `None`, falls back to `compiled_module_name` for standard resolution.
    ///
    /// Calls the module's `spawn/0,1` directly, in the REPL as everywhere else.
    /// The REPL used to look up `__repl_actor_registry__` in the bindings and
    /// register the pid after the call; under ADR 0150 (BT-4951) a started
    /// actor is found by the `'$beamtalk_actor'` marker its `init/1` writes, so
    /// there is nothing to register.
    ///
    /// `SpawnVariant::Monitored` (BT-4104) calls `spawn_monitored/0,1`
    /// instead; its answer is `{ActorObject, MonRef}`.
    ///
    /// The module comes from [`Self::class_reference_spawn_module_doc`]: an
    /// unqualified shadowed class name (BT-4278) resolves it at call time
    /// into a `let`-bound temporary, so the spawn still runs in the caller.
    pub(in crate::core_erlang) fn generate_actor_spawn_qualified(
        &mut self,
        class_name: &str,
        package: Option<&str>,
        selector_atom: &str,
        init_args: Option<&Expression>,
        variant: SpawnVariant,
    ) -> Result<Document<'static>> {
        let module_expr = self.class_reference_spawn_module_doc(
            class_name,
            package,
            selector_atom,
            SpawnTargetKind::Actor,
        );
        // The module of a stdlib class is an atom, used as-is; anything else is bound to a
        // temporary.
        let (module_binding, module_doc): (Option<(String, Document<'static>)>, Document<'static>) =
            if self.spawn_module_resolved_at_runtime(class_name, package)
                || self.is_guarded_class_module(
                    class_name,
                    &self.compiled_module_name_qualified(class_name, package),
                )
            {
                let var = self.fresh_temp_var("SpawnMod");
                (Some((var.clone(), module_expr)), leaf::var(var))
            } else {
                (None, module_expr)
            };
        let body = self.generate_actor_spawn_call(&module_doc, init_args, variant)?;
        Ok(match module_binding {
            Some((var, lookup)) => docvec!["let ", leaf::var(var), " = ", lookup, " in ", body],
            None => body,
        })
    }

    /// Body of [`Self::generate_actor_spawn_qualified`] once the module
    /// expression (`module_doc`, an atom or a bound variable) is known.
    fn generate_actor_spawn_call(
        &mut self,
        module_doc: &Document<'static>,
        init_args: Option<&Expression>,
        variant: SpawnVariant,
    ) -> Result<Document<'static>> {
        let args_doc = match init_args {
            Some(args) => self.expression_doc(args)?,
            None => Document::Nil,
        };
        Ok(docvec![
            "call ",
            module_doc.clone(),
            ":",
            leaf::atom(variant.function_name()),
            "(",
            args_doc,
            ")"
        ])
    }
}

/// Whether `module` ends as the module of a file of `class_name` does:
/// `bt@pkg@rn_x` for `RnX`, or `bt@pkg@scheme@env` for a `SchemeEnv` in
/// `scheme/env.bt`.
fn is_usual_module(module: &str, class_name: &str) -> bool {
    let name = beamtalk_core::ast::to_module_name(class_name);
    let mut tail = String::new();
    for segment in module.rsplit('@') {
        tail = if tail.is_empty() {
            segment.to_string()
        } else {
            format!("{segment}_{tail}")
        };
        if tail == name {
            return true;
        }
    }
    false
}

#[cfg(test)]
mod tests {
    use super::is_usual_module;

    #[test]
    fn usual_module_is_named_after_the_class() {
        assert!(is_usual_module("bt@rn_x", "RnX"));
        assert!(is_usual_module("bt@pkg@sub@rn_x", "RnX"));
        assert!(is_usual_module("bt@sicp@scheme@env", "SchemeEnv"));
        assert!(!is_usual_module("bt@rn_x__2", "RnX"));
        assert!(!is_usual_module("bt@rn_x", "RnY"));
        assert!(!is_usual_module("bt@rn_x", "X"));
    }
}
