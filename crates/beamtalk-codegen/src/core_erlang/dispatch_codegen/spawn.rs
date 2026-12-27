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
use crate::core_erlang::patterns::known_class::chain_of;
use crate::core_erlang::superclass_module::{is_fixed_module, unless_class_moved};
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

/// How a spawn-family send to a class reference reaches the class
/// ([`CoreErlangGenerator::spawn_target`]).
enum SpawnTarget {
    /// Calls the module, which can't be another one.
    Pinned(String),
    /// Calls the module while the class has not changed, else sends to the class.
    Guarded(String),
    /// Calls the module that the runtime looks up.
    LookedUp,
    /// Sends to the class.
    Sent,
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
                let (preamble, args_doc) =
                    self.thread_class_send_args(ClassSendArgs::Exprs(arguments))?;
                let args = self.fresh_temp_var("SpawnArgs");
                let start = self.spawn_send_doc(
                    &name.name,
                    pkg,
                    &selector_atom,
                    SpawnTargetKind::Supervisor,
                    leaf::var(args.clone()),
                    |module_doc| {
                        Self::supervisor_class_start_doc(
                            leaf::atom(name.name.to_string()),
                            module_doc,
                            &selector_atom,
                            leaf::var(args.clone()),
                        )
                    },
                );
                let call_doc = form::let_in(
                    leaf::var(args),
                    docvec!["[", args_doc, "]"],
                    start,
                    form::Layout::Flat,
                );
                return Ok(Some(self.close_prelude(&preamble, call_doc, "SupStart")));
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
    /// "decides nothing". The hierarchy is keyed by bare name, so it says
    /// nothing about a qualified reference to a shadowed name.
    fn is_known_non_spawnable_class(&self, class_name: &str) -> bool {
        !self.is_supervisor_class(class_name)
            && self.pattern_class_hierarchy().is_some_and(|h| {
                h.has_class(class_name)
                    && !h.has_cross_file_parent(class_name)
                    && !h.is_actor_subclass(class_name)
            })
    }

    /// How a spawn-family send to the class reference `class_name`
    /// (optionally `package`-qualified) reaches the class.
    ///
    /// Normally its compile-time module is called directly
    /// (`compiled_module_name_qualified`), while the runtime says that the class is still in it
    /// and still of that kind; else the send goes to the class as any other class send does.
    ///
    /// An *unqualified* reference to a shadowed name ([`Self::is_shadowed_class`]) is one
    /// last-wins runtime class, so the compile-time package's module is not necessarily the one
    /// a dynamic send reaches (BT-4278). The runtime looks the module up and rejects a winning
    /// class of a different kind with an error that says how to pick one (BT-4404):
    ///
    /// ```erlang
    /// call 'beamtalk_class_instantiation':'resolve_spawn_module_or_raise'('Counter', 'spawn', 'actor')
    /// ```
    ///
    /// So does a package-qualified reference (`json@Counter spawn`) whose module is not certain
    /// ([`Self::is_qualified_class_module_uncertain`], BT-6614).
    ///
    /// There is no module to pin for a class that the compiler knows is not spawnable
    /// ([`Self::is_known_non_spawnable_class`], BT-4443), nor for one whose module is not certain
    /// ([`Self::is_class_module_uncertain`]): those are always sent to the class, which raises a
    /// structured `does_not_understand` for a Value or Object class, and starts one that has since
    /// been redefined as an actor or a supervisor.
    fn spawn_target(&self, class_name: &str, package: Option<&str>) -> SpawnTarget {
        let uncertain = match package {
            Some(package) if self.is_qualified_class_module_uncertain(package, class_name) => {
                return SpawnTarget::LookedUp;
            }
            Some(_) => false,
            None if self.is_shadowed_class(class_name) => return SpawnTarget::LookedUp,
            None => {
                self.is_known_non_spawnable_class(class_name)
                    || self.is_class_module_uncertain(class_name)
            }
        };
        if uncertain {
            return SpawnTarget::Sent;
        }
        let module = self.compiled_module_name_qualified(class_name, package);
        if is_fixed_module(&module) {
            SpawnTarget::Pinned(module)
        } else {
            SpawnTarget::Guarded(module)
        }
    }

    /// A spawn-family send to a class reference: `direct` gives the call for the module it is
    /// handed. `args_list_doc` is the send's arguments as a list, for the class send, so it must
    /// not evaluate anything.
    fn spawn_send_doc(
        &mut self,
        class_name: &str,
        package: Option<&str>,
        selector_atom: &str,
        kind: SpawnTargetKind,
        args_list_doc: Document<'static>,
        direct: impl FnOnce(Document<'static>) -> Document<'static>,
    ) -> Document<'static> {
        let class_send = {
            let class = || leaf::atom(class_name.to_string());
            let selector = || leaf::atom(selector_atom.to_string());
            let send = form::call(
                "beamtalk_class_dispatch",
                "class_send",
                [class(), selector(), args_list_doc],
            );
            match package {
                None => send,
                Some(package) => form::seq(
                    form::call(
                        "beamtalk_class_dispatch",
                        "require_class_of_package",
                        [leaf::binary_lit(package), class(), selector()],
                    ),
                    send,
                    form::Layout::Flat,
                ),
            }
        };
        match self.spawn_target(class_name, package) {
            SpawnTarget::Pinned(module) => direct(leaf::atom(module)),
            SpawnTarget::Sent => class_send,
            SpawnTarget::LookedUp => {
                let lookup = match package {
                    Some(package) => Self::qualified_spawn_module_lookup_doc(
                        package,
                        class_name,
                        selector_atom,
                        kind,
                    ),
                    None => Self::class_module_lookup_doc(
                        leaf::atom(class_name.to_string()),
                        selector_atom,
                        Some(kind),
                    ),
                };
                let var = self.fresh_temp_var("SpawnMod");
                form::let_in(
                    leaf::var(var.clone()),
                    lookup,
                    direct(leaf::var(var)),
                    form::Layout::Flat,
                )
            }
            SpawnTarget::Guarded(module) => {
                let direct = direct(leaf::atom(module.clone()));
                // The hierarchy has one class of each name, which for a shadowed one can be
                // another package's.
                let hierarchy = self
                    .pattern_class_hierarchy()
                    .filter(|h| h.has_class(class_name) && !self.is_shadowed_class(class_name));
                match hierarchy.map(|h| chain_of(h, class_name)) {
                    Some(Some(chain)) if !self.is_known_non_spawnable_class(class_name) => {
                        self.while_same_kind(class_name, &module, chain, direct, class_send)
                    }
                    // The class has no `spawn`, or nothing could tell that it became another kind.
                    Some(_) => class_send,
                    // The runtime says what kind the class is, whose superclasses are not known.
                    None => {
                        let kind_now = unless_class_moved(
                            self.class_module_guard(class_name, &module),
                            class_name,
                            &module,
                            form::call(
                                "beamtalk_supervisor",
                                "spawn_kind",
                                [leaf::atom(class_name.to_string())],
                            ),
                            leaf::atom("undefined"),
                        );
                        form::case_of(
                            kind_now,
                            [
                                (leaf::atom(kind.runtime_atom()), direct),
                                (leaf::var("_"), class_send),
                            ]
                            .map(|(pattern, body)| {
                                form::clause([pattern], None, body, form::Layout::Flat)
                            }),
                            form::Layout::Flat,
                        )
                    }
                }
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
        let call_doc = Self::supervisor_class_start_doc(
            class_doc,
            module_doc,
            selector_atom,
            docvec!["[", args_doc, "]"],
        );
        Ok(self.close_prelude(&args_preamble, call_doc, "SupStart"))
    }

    fn supervisor_class_start_doc(
        class_doc: Document<'static>,
        module_doc: Document<'static>,
        selector_atom: &str,
        args_list_doc: Document<'static>,
    ) -> Document<'static> {
        form::call(
            "beamtalk_supervisor",
            "class_start",
            [
                class_doc,
                module_doc,
                leaf::atom(selector_atom.to_string()),
                args_list_doc,
            ],
        )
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
    /// [`Self::spawn_target`] says when the module is not called directly.
    pub(in crate::core_erlang) fn generate_actor_spawn_qualified(
        &mut self,
        class_name: &str,
        package: Option<&str>,
        selector_atom: &str,
        init_args: Option<&Expression>,
        variant: SpawnVariant,
    ) -> Result<Document<'static>> {
        let arg = match init_args {
            Some(args) => Some((self.fresh_temp_var("SpawnArg"), self.expression_doc(args)?)),
            None => None,
        };
        let arg_doc = || arg.iter().map(|(var, _)| leaf::var(var.clone()));
        let args_list_doc = docvec!["[", Self::join_docs_with_commas(arg_doc().collect()), "]"];
        let spawn = self.spawn_send_doc(
            class_name,
            package,
            selector_atom,
            SpawnTargetKind::Actor,
            args_list_doc,
            |module_doc| {
                docvec![
                    "call ",
                    module_doc,
                    ":",
                    leaf::atom(variant.function_name()),
                    "(",
                    Self::join_docs_with_commas(arg_doc().collect()),
                    ")"
                ]
            },
        );
        Ok(match arg {
            Some((var, value)) => form::let_in(leaf::var(var), value, spawn, form::Layout::Flat),
            None => spawn,
        })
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
