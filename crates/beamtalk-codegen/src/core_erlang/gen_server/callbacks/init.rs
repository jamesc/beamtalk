// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor `gen_server` callbacks: `init/1` (split from `callbacks`, BT-5041).
//!
//! **DDD Context:** Compilation — Code Generation

use crate::core_erlang::sentinel_tags;
use crate::core_erlang::{CoreErlangGenerator, Result};
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, INDENT, leaf, line, nest};
use beamtalk_core::ast::{ClassDefinition, Expression, Module, SlotKind};

use super::{
    CommittedStateKeys, INTERNAL_STATE_KEYS, InternalStateKey, arm, arm_inline, bind, case_block,
    skip_initialize_case,
};

/// The variable of `init/1` that holds `beamtalk_actor_chain:enter/1`'s answer.
const CHAIN_VAR: &str = "_ChainFacts";

impl CoreErlangGenerator {
    /// Generates the `init/1` callback for `gen_server`.
    ///
    /// For classes with non-Actor superclasses, the init function:
    /// 1. Calls parent's `init(InitArgs)` to get inherited state
    /// 2. Creates a map with this class's metadata and fields
    /// 3. Merges: parent defaults → child defaults → user `InitArgs` (user wins)
    /// 4. Returns `{ok, FinalState}` or propagates parent init errors
    ///
    /// For base classes (extending Actor), it generates a simple init:
    /// 1. Creates a default state map with `__class_mod__` and field values
    /// 2. Merges `InitArgs` into the default state (`InitArgs` values override defaults)
    /// 3. Returns `{ok, FinalState}`
    ///
    /// # Generated Code (with inheritance)
    ///
    /// ```erlang
    /// 'init'/1 = fun (InitArgs) ->
    ///     case call 'counter':'init'(InitArgs) of
    ///         <{'ok', ParentState}> when 'true' ->
    ///             let ChildFields = ~{
    ///                 '__class_mod__' => 'logging_counter',
    ///                 '__shape_version__' => 1,
    ///                 'logCount' => 0
    ///             }~
    ///             in let MergedState = call 'maps':'merge'(ParentState, ChildFields)
    ///             in let CheckedArgs = <BT-4030 unknown-key check, leaf call only>
    ///             in let FinalState = call 'maps':'merge'(MergedState, CheckedArgs)
    ///             in {'ok', FinalState}
    ///         <{'error', Reason}> when 'true' ->
    ///             %% Propagate parent init error
    ///             {'error', Reason}
    ///     end
    /// ```
    ///
    /// # Generated Code (base class)
    ///
    /// ```erlang
    /// 'init'/1 = fun (InitArgs) ->
    ///     let DefaultState = ~{
    ///         '__class_mod__' => 'counter',
    ///         '__shape_version__' => 1,
    ///         'value' => 0
    ///     }~
    ///     in let CheckedArgs = <BT-4030 unknown-key check>
    ///     in let FinalState = call 'maps':'merge'(DefaultState, CheckedArgs)
    ///        in {'ok', FinalState}
    /// ```
    #[allow(clippy::too_many_lines)] // inheritance-aware init with parent state merge
    pub(in crate::core_erlang) fn generate_init_function(
        &mut self,
        module: &Module,
    ) -> Result<Document<'static>> {
        // Find the current class to check for superclass
        // NOTE: This requires the .bt file to have an explicit class definition
        // like "Counter subclass: LoggingCounter" (see tests/fixtures/logging_counter.bt).
        // Module-level expressions without a class definition take the base class path below.
        let current_class = self.current_class(module);

        // Check if we have a superclass that's not Actor (base class)
        // When true, we'll call the parent's init to inherit state fields
        let has_parent_init = current_class.is_some_and(Self::has_parent_actor_module);

        let module_name = self.module_name.clone();

        // ADR 0123 §1: `'__shape_version__'` is the leaf class's own
        // declared `shapeVersion:` (default 1) — never inherited, since
        // shape versions and migration chains are per concrete class
        // (BT-3534 added the internal-fields plumbing; this is what makes
        // the written value non-default).
        let shape_version = current_class.map_or(1, ClassDefinition::effective_shape_version);

        // Use the clean Beamtalk class name (e.g., "EventStore") for
        // lifecycle telemetry metadata instead of the compiled Erlang module name
        // (e.g., "bt@exdura@event_store"). This matches how dispatch traces
        // report class names via lookup_class/1.
        let class_name = current_class.map_or_else(|| module_name.clone(), |c| c.name.name.clone());

        let init_return = Self::init_return_doc(&class_name);

        if has_parent_init {
            // Call parent's init to get inherited state, then merge with our state
            // SAFETY: has_parent_init is true only when current_class.is_some(),
            // so this expect cannot fail unless there's a logic error
            let class = current_class.expect("has_parent_init implies current_class is Some");
            let parent = self
                .superclass_module(class)
                .expect("a parent actor module implies a superclass");

            // Get this class's own state fields
            let own_state_fields = self.generate_own_state_fields(module)?;
            let (own_prelude, own_state_fields) =
                (own_state_fields.prelude, own_state_fields.fields);

            let doc = docvec![
                form::fun_def(
                    "init",
                    [leaf::var("InitArgs")],
                    // ADR 0079: set the `$beamtalk_actor` marker
                    // so `class named:` / `allRegistered` can filter this
                    // process as a Beamtalk actor. Guarded by
                    // `__skip_initialize__` so parent helpers don't overwrite
                    // the leaf class's marker.
                    Self::beamtalk_actor_marker_doc(
                        &class_name,
                        docvec![
                            "%% Call parent init to get inherited state fields",
                            line(),
                            // Pass __skip_initialize__ to parent so it
                            // doesn't dispatch initialize — only the leaf should.
                            bind(
                                leaf::var("_ParentArgs"),
                                form::call(
                                    "maps",
                                    "put",
                                    [
                                        leaf::atom(sentinel_tags::SKIP_INITIALIZE),
                                        leaf::atom("true"),
                                        leaf::var("InitArgs"),
                                    ],
                                ),
                                case_block(
                                    parent.init_call(&leaf::var("_ParentArgs")),
                                    [
                                        arm(
                                            [form::tuple([
                                                leaf::atom("ok"),
                                                leaf::var("ParentState"),
                                            ])],
                                            docvec![
                                                "%% Merge parent state with the fields declared by this class",
                                                line(),
                                                own_prelude,
                                                // The `in let` chain keeps `in` at the start of each
                                                // line, which no `form::let_in` layout produces.
                                                "let ChildFields = ~{",
                                                nest(
                                                    INDENT,
                                                    docvec![
                                                        line(),
                                                        Self::internal_state_prefix_doc(
                                                            &module_name,
                                                            shape_version
                                                        ),
                                                        Document::Vec(own_state_fields),
                                                    ]
                                                ),
                                                line(),
                                                "}~",
                                                line(),
                                                "in let MergedState = ",
                                                form::call(
                                                    "maps",
                                                    "merge",
                                                    [
                                                        leaf::var("ParentState"),
                                                        leaf::var("ChildFields"),
                                                    ],
                                                ),
                                                line(),
                                                // Merge InitArgs last so user-provided values override defaults
                                                // Order: parent defaults → child defaults → user overrides
                                                // `self.class_name()` (not the AST-or-module
                                                // `class_name` above): identical when a class is
                                                // present, and consistent with the spawn arms
                                                // for expression modules with no class.
                                                Self::check_init_args_guarded_doc(
                                                    &self.class_name(),
                                                    "MergedState",
                                                ),
                                                line(),
                                                "in let FinalState = ",
                                                form::call(
                                                    "maps",
                                                    "merge",
                                                    [
                                                        leaf::var("MergedState"),
                                                        leaf::var("CheckedArgs"),
                                                    ],
                                                ),
                                                line(),
                                                init_return.clone(),
                                            ]
                                        ),
                                        arm(
                                            [form::tuple([
                                                leaf::atom("error"),
                                                leaf::var("Reason"),
                                            ])],
                                            docvec![
                                                "%% Propagate parent init error",
                                                line(),
                                                form::tuple([
                                                    leaf::atom("error"),
                                                    leaf::var("Reason")
                                                ]),
                                            ]
                                        ),
                                    ],
                                ),
                            ),
                        ],
                    ),
                    Layout::Block,
                ),
                "\n",
                "\n",
            ];
            Ok(doc)
        } else {
            // No parent, or parent is Actor base class - generate normal init
            let initial_state_fields = self.generate_initial_state_fields(module)?;
            let (initial_prelude, initial_state_fields) =
                (initial_state_fields.prelude, initial_state_fields.fields);

            let doc = docvec![
                form::fun_def(
                    "init",
                    [leaf::var("InitArgs")],
                    // ADR 0079: set the `$beamtalk_actor` marker
                    // so `class named:` / `allRegistered` can filter this
                    // process as a Beamtalk actor. Guarded by
                    // `__skip_initialize__` so parent helpers don't overwrite
                    // the leaf class's marker.
                    Self::beamtalk_actor_marker_doc(
                        &class_name,
                        docvec![
                            initial_prelude,
                            // The `in let` chain keeps `in` at the start of each
                            // line, which no `form::let_in` layout produces.
                            "let DefaultState = ~{",
                            nest(
                                INDENT,
                                docvec![
                                    line(),
                                    Self::internal_state_prefix_doc(&module_name, shape_version),
                                    Document::Vec(initial_state_fields),
                                ]
                            ),
                            line(),
                            "}~",
                            line(),
                            // Merge InitArgs into DefaultState - InitArgs values override defaults
                            // `self.class_name()`: see the MergedState path above.
                            Self::check_init_args_guarded_doc(&self.class_name(), "DefaultState"),
                            line(),
                            "in let FinalState = ",
                            form::call(
                                "maps",
                                "merge",
                                [leaf::var("DefaultState"), leaf::var("CheckedArgs")],
                            ),
                            line(),
                            init_return,
                        ],
                    ),
                    Layout::Block,
                ),
                "\n",
                "\n",
            ];
            Ok(doc)
        }
    }

    /// BT-4030: the leaf-only `spawnWith:` unknown-key check.
    ///
    /// Binds `CheckedArgs` — `InitArgs` validated via `check_spawn_args/5`
    /// against the class's full declared field set (own, inherited, and
    /// `late`, resolved from metadata at runtime). An undeclared key ends the
    /// start with an `#unknown_field` rejection, which the spawner raises as
    /// itself (`check_spawn_args/5`). Guarded by `__skip_initialize__` like the
    /// marker and `init_return` below: a parent-helper call carries the
    /// leaf's own keys and skips, leaving validation to the leaf. The
    /// `'$bt_init_ack'` protocol key rides in `ExtraAllowed` since the
    /// spawner adds it to every map's start args.
    ///
    /// Let-chain convention: opens with `in` (closing the base-state
    /// binding) and ends with a bare `end` (the following `in let
    /// FinalState` closes this one) — mirroring the neighbouring
    /// `in let MergedState` / `in let FinalState` items.
    fn check_init_args_guarded_doc(
        class_name: &str,
        base_state_var: &'static str,
    ) -> Document<'static> {
        docvec![
            "in let CheckedArgs = ",
            skip_initialize_case(
                arm_inline([leaf::atom("true")], leaf::var("InitArgs")),
                arm(
                    [leaf::atom("false")],
                    crate::core_erlang::errors::check_init_args_call_doc(
                        "check_spawn_args",
                        leaf::atom(class_name.to_owned()),
                        "spawnWith:",
                        Document::Str(base_state_var),
                        Document::Str("InitArgs"),
                        &[sentinel_tags::INIT_ACK],
                    ),
                ),
            ),
        ]
    }

    /// The `'__class_mod__'` and `'__shape_version__' => N` internal-key
    /// pair, as map-literal entries (each after the first needs its own
    /// leading `, `) — the prefix shared, byte for byte, by both `init/1`
    /// code paths: the base-class `DefaultState` map and the subclass
    /// `ChildFields` map both start every internal-key block with these
    /// same two entries against the same `module_name`.
    ///
    /// `'__shape_version__'` is ADR 0123 Phase 0's (BT-3534) hot-reload
    /// shape version key; `shape_version` is this leaf class's own
    /// effective `shapeVersion:` (ADR 0123 §1, default `1`) — never the
    /// superclass's, since shape versions are per concrete class.
    ///
    /// The entries come from [`INTERNAL_STATE_KEYS`], the same table the
    /// committed-state guard ([`clean_state_let`]) matches, so the guard
    /// can never disagree with the map `init/1` builds.
    fn internal_state_prefix_doc(module_name: &str, shape_version: u32) -> Document<'static> {
        let mut parts: Vec<Document<'static>> = Vec::new();
        for (i, key) in INTERNAL_STATE_KEYS.iter().enumerate() {
            if i > 0 {
                parts.push(line());
                parts.push(Document::Str(", "));
            }
            parts.push(leaf::atom(key.name()));
            parts.push(Document::Str(" => "));
            parts.push(match key {
                InternalStateKey::ClassMod => leaf::atom(module_name.to_owned()),
                InternalStateKey::ShapeVersion => leaf::int_lit(i64::from(shape_version)),
            });
        }
        Document::Vec(parts)
    }

    /// BT-4113: every declared field of the class and its ancestors: with
    /// [`INTERNAL_STATE_KEYS`], the key set a committed state map of this
    /// actor holds when it carries no codegen-internal `__local__`
    /// temporaries. The generated callbacks skip the `strip_local_temps/1`
    /// key scan when the new state holds all of these keys and no others
    /// (see [`clean_state_let`]).
    ///
    /// The guard checks presence as well as count, so it stays sound
    /// whatever the runtime field set turns out to be: an ancestor missing
    /// from the compile-time hierarchy, a superclass redefined without this
    /// module being recompiled, or a hot-reload shape migration only make it
    /// fall back to the scan. This answers `None` (always strip) where the
    /// key set is unknown or the fast path could rarely match: no class
    /// identity or hierarchy, a script module seeding extra keys from
    /// top-level assignments, or a `late` slot anywhere in the chain (a
    /// defaultless one is absent until first assigned).
    pub(super) fn committed_state_keys(&self, module: &Module) -> Option<CommittedStateKeys> {
        if module
            .expressions
            .iter()
            .any(|stmt| matches!(stmt.expression, Expression::Assignment { .. }))
        {
            return None;
        }
        let class = self.current_class(module)?;
        let hierarchy = self.class_hierarchy.as_ref()?;
        let class_name = class.name.name.as_str();
        hierarchy.get_class(class_name)?;
        let fields = hierarchy.all_state(class_name);
        if fields
            .iter()
            .any(|f| hierarchy.state_field_kind(class_name, f) == SlotKind::Late)
        {
            return None;
        }
        Some(CommittedStateKeys(fields))
    }

    /// ADR 0079: Generate the `$beamtalk_actor` process-dictionary
    /// marker call. Every Beamtalk actor init/1 sets this so `all_registered/0`,
    /// `class named:`, and future tooling can distinguish compiled Beamtalk
    /// actors from raw OTP processes via
    /// `erlang:process_info(Pid, {dictionary, '$beamtalk_actor'})`.
    ///
    /// Guarded by `__skip_initialize__` so that when a subclass's init/1 calls
    /// the parent as a state-building helper, the parent does not overwrite
    /// the subclass's marker — the leaf class name is what downstream lookups
    /// need.
    ///
    /// `beamtalk_actor_chain:enter/1` writes the marker and the start time, and
    /// lets the process trap exits when its superclass chain has a `terminate:`
    /// or `onLinkedExit:reason:` to run (BT-3596, BT-4052). It answers what else
    /// the chain decides, for the end of `init/1` ([`Self::init_return_doc`]).
    /// The class table is asked at each start; nothing about the classes above
    /// this one is written into the code (BT-7119).
    fn beamtalk_actor_marker_doc(class_name: &str, body: Document<'static>) -> Document<'static> {
        bind(
            leaf::var(CHAIN_VAR),
            skip_initialize_case(
                arm_inline([leaf::atom("true")], leaf::atom("skipped")),
                arm(
                    [leaf::atom("false")],
                    form::call(
                        "beamtalk_actor_chain",
                        "enter",
                        [leaf::atom(class_name.to_owned())],
                    ),
                ),
            ),
            body,
        )
    }

    /// Generate the lifecycle call for `init/1` (`start`) and `terminate/2` (`stop`).
    ///
    /// Emits `call 'beamtalk_actor':'lifecycle_started'(Class)` or
    /// `'lifecycle_stopped'(Class, Reason)` (BT-4997). The runtime function
    /// announces `ActorSpawned` / `ActorStopped`, records the trace-store
    /// aggregate, and builds and emits the `[beamtalk, actor, lifecycle, _]`
    /// telemetry event only while lifecycle events are enabled, so the generated
    /// code builds no event metadata itself. Takes the clean Beamtalk class name
    /// (e.g., `EventStore`), not the compiled module name, so lifecycle traces
    /// match dispatch trace format.
    pub(super) fn lifecycle_call_let(
        function: &'static str,
        telemetry_var: &'static str,
        class_name: &str,
        extra_args: Vec<Document<'static>>,
        body: Document<'static>,
    ) -> Document<'static> {
        let mut args = vec![leaf::atom(class_name.to_owned())];
        args.extend(extra_args);
        bind(
            leaf::var(telemetry_var),
            form::call("beamtalk_actor", function, args),
            body,
        )
    }

    /// The end of `init/1`.
    ///
    /// Called as the state helper of a subclass (`__skip_initialize__`), it
    /// answers the state alone. As the actor's own `init/1` it answers
    /// `beamtalk_actor_chain:init_result/3`, which announces the start and,
    /// when there is an `initialize` to run or a field to check, defers to
    /// `handle_continue/2`.
    fn init_return_doc(class_name: &str) -> Document<'static> {
        docvec![
            "in ",
            skip_initialize_case(
                arm(
                    [leaf::atom("true")],
                    // Strip the flag from state before returning
                    bind(
                        leaf::var("CleanState"),
                        form::call(
                            "maps",
                            "remove",
                            [
                                leaf::atom(sentinel_tags::SKIP_INITIALIZE),
                                leaf::var("FinalState")
                            ],
                        ),
                        form::tuple([leaf::atom("ok"), leaf::var("CleanState")]),
                    ),
                ),
                arm(
                    [leaf::atom("false")],
                    form::call(
                        "beamtalk_actor_chain",
                        "init_result",
                        [
                            leaf::atom(class_name.to_owned()),
                            leaf::var("FinalState"),
                            leaf::var(CHAIN_VAR),
                        ],
                    ),
                ),
            ),
        ]
    }
}
