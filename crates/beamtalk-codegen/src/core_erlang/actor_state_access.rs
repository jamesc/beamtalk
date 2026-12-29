// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor-closure access to the actor's state (ADR 0137 §3, Phase 2b).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A method body threads `State` in locals. A *closure* written in an actor
//! instance method (a block that is not lowered in place: a `fun` value) has
//! no threaded `State`: it runs inside the actor, between a bracketed call's
//! store and reload ([`super::synced_call`]), or in some other process. Its
//! field reads and writes therefore go through `beamtalk_actor_state`, the one
//! owner of the cell: in place, with nothing rebound.
//!
//! Inside a closure the generator is in *cell mode*
//! ([`CoreErlangGenerator::in_cell_closure`]): [`CoreErlangGenerator::in_actor_instance_context`]
//! and the `State` family's eligibility are false there, so every lowering that
//! would thread `State` (a conditional arm, a loop body, a self-send) treats the
//! body like a class method's: a field write is an expression with a side
//! effect, and a self-send is an ordinary message to `Self`.
//!
//! ## Capture
//!
//! A closure created in a method body captures the method's current threaded
//! `State` version (the variable in scope where the `fun` is created: it costs
//! nothing). A closure created inside another closure binds
//! `beamtalk_actor_state:capture(Self, OuterCapture)` around its `fun`: the cell
//! at home (current, the enclosing closure writes it in place), the enclosing
//! capture otherwise. The capture is consulted only away from home, where a
//! read answers it and a write raises `actor_state_unreachable`.

use super::erlang_types::ErlangVar;
use super::threaded_ir::CellBoundary;
use super::{CodeGenContext, CoreErlangGenerator};
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::{Document, leaf};
use beamtalk_core::ast::Block;

/// The process-dictionary key of the actor-state cell. The one copy outside
/// `beamtalk_actor_state.erl`'s `?CELL`, pinned to it by
/// `cell_key_matches_the_runtime_define` below.
pub(in crate::core_erlang) const CELL_KEY: &str = "$bt_actor_state";

/// The actor closure being lowered: the Core Erlang variable holding the
/// creation-time capture its field reads fall back to away from home.
///
/// A *method-level* closure ([`Self::method_level`]) is not a closure at all:
/// it marks an actor instance method body lowered in cell mode (ADR 0156
/// Phase 1). Its fields are read and written through the cell *inline*
/// (`erlang:get`/`erlang:put` on the tagged `{Owner, Map}`), because the body
/// always runs at home; a `fun` created inside it is an ordinary closure and
/// keeps the `beamtalk_actor_state` API path (it can run away from home).
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct ActorClosure {
    /// Whether this marks the method body itself (see the type doc).
    method_level: bool,
    /// Whether the method this closure is in lowers in cell mode (a closure in
    /// a method that opted out keeps the threaded semantics).
    in_cell_method: bool,
    /// The capture variable: the enclosing method's `State` version at the
    /// closure's creation, or the `capture/2` binding of a nested closure.
    capture: String,
    /// Whether anything lowered inside the closure read [`Self::capture`], so a
    /// nested closure binds `capture/2` only when it is used.
    used: std::rc::Rc<std::cell::Cell<bool>>,
}

impl ActorClosure {
    fn new(capture: String) -> Self {
        Self {
            method_level: false,
            in_cell_method: false,
            capture,
            used: std::rc::Rc::default(),
        }
    }

    /// The marker of an actor method body lowered in cell mode. Its capture is
    /// the method's entry `State` (read only by an away `super` send).
    fn method_level() -> Self {
        Self {
            method_level: true,
            in_cell_method: true,
            capture: "State".to_string(),
            used: std::rc::Rc::default(),
        }
    }

    /// The capture variable, noting that it was read.
    fn capture(&self) -> &str {
        self.used.set(true);
        &self.capture
    }
}

/// A `beamtalk_actor_state` helper: its name and, in the type, its arity.
///
/// [`actor_state_call`] takes `[Document; N]` for a `Helper<N>`, so emitting
/// the wrong number of arguments is a compile error at the call site, not a
/// failure at codegen time or an `undef` when the generated module runs.
/// `runtime_export_contract_tests` checks every entry against the runtime's
/// `-export` blocks, so renaming or unexporting a helper fails the build too.
#[derive(Debug, Clone, Copy)]
pub(in crate::core_erlang) struct Helper<const N: usize> {
    name: &'static str,
}

impl<const N: usize> Helper<N> {
    const fn new(name: &'static str) -> Self {
        Self { name }
    }

    /// The helper's `(name, arity)`, for the export conformance check.
    #[cfg(test)]
    pub(in crate::core_erlang) const fn entry(self) -> (&'static str, usize) {
        (self.name, N)
    }
}

/// Every `beamtalk_actor_state` helper codegen emits.
pub(in crate::core_erlang) mod actor_state_helper {
    use super::Helper;

    pub const INSTALL: Helper<1> = Helper::new("install");
    pub const UNINSTALL: Helper<1> = Helper::new("uninstall");
    pub const TAKE: Helper<0> = Helper::new("take");
    pub const STORE: Helper<1> = Helper::new("store");
    pub const SNAPSHOT: Helper<0> = Helper::new("snapshot");
    pub const RESTORE: Helper<2> = Helper::new("restore");
    pub const CALL_FOREIGN: Helper<3> = Helper::new("call_foreign");
    pub const REFRESH: Helper<2> = Helper::new("refresh");
    pub const CAPTURE: Helper<2> = Helper::new("capture");
    pub const VIEW: Helper<2> = Helper::new("view");
    pub const COMMIT: Helper<2> = Helper::new("commit");
    pub const GET: Helper<3> = Helper::new("get");
    pub const PUT: Helper<3> = Helper::new("put");
    pub const HAS: Helper<2> = Helper::new("has");
    pub const HAS_CAPTURE: Helper<3> = Helper::new("has");
    pub const CLEAR: Helper<2> = Helper::new("clear");
    pub const SUPER_SEND: Helper<5> = Helper::new("super_send");

    /// Every helper above, for the export conformance check.
    #[cfg(test)]
    pub const ALL: &[(&str, usize)] = &[
        INSTALL.entry(),
        UNINSTALL.entry(),
        TAKE.entry(),
        STORE.entry(),
        SNAPSHOT.entry(),
        RESTORE.entry(),
        CALL_FOREIGN.entry(),
        REFRESH.entry(),
        CAPTURE.entry(),
        VIEW.entry(),
        COMMIT.entry(),
        GET.entry(),
        PUT.entry(),
        HAS.entry(),
        HAS_CAPTURE.entry(),
        CLEAR.entry(),
        SUPER_SEND.entry(),
    ];
}

/// The one emitter of a `call 'beamtalk_actor_state':'<helper>'(<args>...)`.
///
/// Every codegen site that reaches the actor-state cell goes through here —
/// bracket stores and loads, closure reads/writes/captures/`super` sends,
/// `on:do:` and `ensure:` boundaries, callback install/uninstall, and the
/// `dispatch/4` foreign exits — so the module and function atoms are built
/// with [`leaf::atom`] in one place (ADR 0089). `helper` is one of
/// [`actor_state_helper`]'s entries and `args` the call's full argument list;
/// its length is the helper's arity by type, so a wrong count does not compile.
pub(in crate::core_erlang) fn actor_state_call<const N: usize>(
    helper: Helper<N>,
    args: [Document<'static>; N],
) -> Document<'static> {
    let mut parts: Vec<Document<'static>> = vec![
        Document::Str("call "),
        leaf::atom("beamtalk_actor_state"),
        Document::Str(":"),
        leaf::atom(helper.name),
        Document::Str("("),
    ];
    for (i, arg) in args.into_iter().enumerate() {
        if i > 0 {
            parts.push(Document::Str(", "));
        }
        parts.push(arg);
    }
    parts.push(Document::Str(")"));
    Document::Vec(parts)
}

/// `erlang:get('$bt_actor_state')`: the tagged cell `{Owner, Map}`.
fn inline_cell_get() -> Document<'static> {
    form::call("erlang", "get", [leaf::atom(CELL_KEY)])
}

/// `erlang:element(2, erlang:get('$bt_actor_state'))`: the cell's state map.
fn inline_cell_map() -> Document<'static> {
    form::call("erlang", "element", [leaf::int_lit(2), inline_cell_get()])
}

impl CoreErlangGenerator {
    /// Whether the code being compiled is inside an actor closure in cell mode.
    pub(in crate::core_erlang) fn in_cell_closure(&self) -> bool {
        self.actor_closure.is_some()
    }

    /// Whether the code being compiled is an actor instance method body lowered
    /// in cell mode (ADR 0156 Phase 1), not a closure inside one.
    pub(in crate::core_erlang) fn in_method_cell_mode(&self) -> bool {
        self.actor_closure
            .as_ref()
            .is_some_and(|closure| closure.method_level)
    }

    /// Whether the code being compiled is in a method that lowers in cell mode:
    /// its body, or a closure inside it.
    pub(in crate::core_erlang) fn in_cell_mode_method(&self) -> bool {
        self.actor_closure
            .as_ref()
            .is_some_and(|closure| closure.in_cell_method)
    }

    /// Runs `lower` with the current method body marked as lowered in cell
    /// mode ([`Self::in_method_cell_mode`]), then clears the mark.
    pub(in crate::core_erlang) fn in_method_cell_scope<T>(
        &mut self,
        lower: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved = self.actor_closure.replace(ActorClosure::method_level());
        let out = lower(self);
        self.actor_closure = saved;
        out
    }

    /// Whether the body being compiled threads no actor `State`: a class method
    /// (a class has no state of its own, ADR 0153) or an actor
    /// closure (the cell, ADR 0137 §3). Locals thread through a fresh scratch
    /// map and fields are accessed in place.
    pub(in crate::core_erlang) fn threads_no_actor_state(&self) -> bool {
        self.in_class_method() || self.in_cell_closure()
    }

    /// Whether running `block` can read or write the actor's state or run user
    /// code in this process: a `self.field` access, a bare field name, a send to
    /// `self` or `super`, or a send that may run user code, nested blocks
    /// included. A closure that does none of these never looks at the cell, so
    /// the call that runs it needs no bracket.
    pub(in crate::core_erlang) fn block_touches_actor_state(&self, block: &Block) -> bool {
        self.analysis_touches_actor_state(&self.block_profile_or_analyze(block))
    }

    /// Whether a block literal compiled now becomes an actor closure in cell
    /// mode: an actor instance method body (the same scope the cell bracket
    /// is built for, [`Self::synced_calls_active`]).
    pub(in crate::core_erlang) fn cell_closures_apply(&self) -> bool {
        self.synced_calls_scope()
    }

    /// The capture variable of the closure being lowered.
    pub(in crate::core_erlang) fn actor_closure_capture(&self) -> Option<&str> {
        self.actor_closure.as_ref().map(ActorClosure::capture)
    }

    /// Runs `build_fun` (which generates the `fun` of a block literal at
    /// `at`) in cell mode and binds the closure's capture around the result
    /// when it is nested in another closure (see the module doc). Outside an
    /// actor instance method nothing changes.
    ///
    /// BT-4180: a closure created inside a stateless loop that brackets
    /// guarded operators captures the cell (`take()`) at creation, bound
    /// around the `fun`: the slow paths of earlier iterations wrote the cell
    /// past the loop-entry `State`, and a capture of that `State` would show
    /// the closure's away-from-home reads the actor as of loop entry. The
    /// source is the read choke point's ([`Self::actor_state_source`]).
    pub(in crate::core_erlang) fn with_actor_closure(
        &mut self,
        build_fun: impl FnOnce(&mut Self) -> super::Result<Document<'static>>,
    ) -> super::Result<Document<'static>> {
        let (capture, fun) = self.with_actor_closure_parts(build_fun)?;
        Ok(docvec![capture, fun])
    }

    /// [`Self::with_actor_closure`] with the capture's binding
    /// (`let _ASCaptureN = ... in `, empty when the closure needs none) apart
    /// from the `fun`, for a caller that names the `fun` itself.
    pub(in crate::core_erlang) fn with_actor_closure_parts(
        &mut self,
        build_fun: impl FnOnce(&mut Self) -> super::Result<Document<'static>>,
    ) -> super::Result<(Document<'static>, Document<'static>)> {
        if !self.cell_closures_apply() {
            return Ok((Document::Nil, build_fun(self)?));
        }
        // A closure created directly in a cell-mode method body is a
        // top-level closure: the method-level marker is not an enclosing
        // closure, and the cell it captures is current (`take()`).
        let in_method = self.in_method_cell_mode();
        if !in_method && let Some(outer) = self.actor_closure.clone() {
            let capture = self.fresh_temp_var("ASCapture");
            let mut inner = ActorClosure::new(capture.clone());
            inner.in_cell_method = outer.in_cell_method;
            let used = std::rc::Rc::clone(&inner.used);
            let saved = self.actor_closure.replace(inner);
            let built = build_fun(self);
            self.actor_closure = saved;
            let fun = built?;
            if !used.get() {
                return Ok((Document::Nil, fun));
            }
            let source = actor_state_call(
                actor_state_helper::CAPTURE,
                [leaf::var("Self"), leaf::var(outer.capture().to_string())],
            );
            return Ok((form::let_prefix(leaf::var(capture), source), fun));
        }
        // The method's own current `State` version, where the `fun` is
        // created — or, in a bracketed region or a cell-mode method, the cell
        // at creation.
        let source = if in_method {
            ActorStateSource::Cell
        } else {
            ActorStateSource::Var(self.actor_state_read_var())
        };
        match source {
            ActorStateSource::Var(capture) => {
                let mut inner = ActorClosure::new(capture);
                inner.in_cell_method = in_method;
                let saved = self.actor_closure.replace(inner);
                let built = build_fun(self);
                self.actor_closure = saved;
                Ok((Document::Nil, built?))
            }
            ActorStateSource::Cell => {
                let capture = self.fresh_temp_var("ASCapture");
                let mut inner = ActorClosure::new(capture.clone());
                inner.in_cell_method = in_method;
                let used = std::rc::Rc::clone(&inner.used);
                let saved = self.actor_closure.replace(inner);
                let built = build_fun(self);
                self.actor_closure = saved;
                let fun = built?;
                if !used.get() {
                    return Ok((Document::Nil, fun));
                }
                let source = super::threaded_ir::cell_take_call();
                Ok((form::let_prefix(leaf::var(capture), source), fun))
            }
        }
    }

    /// ADR 0156 Phase 2b (BT-5979): `self fieldAt:`, `fieldAt:put:`, `hasField:`
    /// and `clearField:` in a cell-mode method (or a closure in one). The cell
    /// is the one home of the fields, so each reads or writes it directly: the
    /// threaded form reads the `State` variable, which a cell-mode body does
    /// not keep current. `None` outside that scope (the intrinsic's own paths
    /// apply). `fieldAt:` is the runtime's `read_field/2` on the state view, so
    /// a `late` slot raises exactly as the threaded read does; `clearField:`
    /// answers `Self`, as the threaded `lower_stmt_self_clear_field` does.
    pub(in crate::core_erlang) fn cell_self_slot_reflection_doc(
        &mut self,
        receiver: &beamtalk_core::ast::Expression,
        selector: &str,
        arguments: &[beamtalk_core::ast::Expression],
    ) -> super::Result<Option<Document<'static>>> {
        if !(receiver.is_self()
            && self.in_cell_mode_method()
            && self.context == super::CodeGenContext::Actor
            && !self.in_class_method()
            && self.lookup_var("self").is_none())
        {
            return Ok(None);
        }
        let name_var = self.fresh_var("Name");
        let name_code = self.expression_doc(&arguments[0])?;
        let mut head = form::let_prefix(leaf::var(name_var.clone()), name_code);
        let name = || leaf::var(name_var.clone());
        let body = match selector {
            // Each call that can raise has the line itself (BT-7386): it is nested in a `let`.
            "fieldAt:" => {
                let view = self.cell_view_doc();
                self.annotate_current_send_call(form::call(
                    "beamtalk_reflection",
                    "read_field",
                    [name(), view],
                ))
            }
            // Away from home a closure answers from its capture, as `self.x`
            // (`get/3`) and `fieldAt:` (`view/2`) do: `hasField:` never raises.
            "hasField:" if self.in_method_cell_mode() => {
                actor_state_call(actor_state_helper::HAS, [leaf::var("Self"), name()])
            }
            "hasField:" => actor_state_call(
                actor_state_helper::HAS_CAPTURE,
                [leaf::var("Self"), name(), self.closure_capture_doc()],
            ),
            "clearField:" => {
                let ok_var = self.fresh_temp_var("ClrOk");
                let clear =
                    actor_state_call(actor_state_helper::CLEAR, [leaf::var("Self"), name()]);
                docvec![
                    form::let_prefix(leaf::var(ok_var), self.annotate_current_send_call(clear)),
                    leaf::var("Self")
                ]
            }
            "fieldAt:put:" => {
                let val_var = self.fresh_temp_var("Val");
                let ok_var = self.fresh_temp_var("PutOk");
                let value_code = self.expression_doc(&arguments[1])?;
                head = docvec![
                    head,
                    form::let_prefix(leaf::var(val_var.clone()), value_code)
                ];
                let put = actor_state_call(
                    actor_state_helper::PUT,
                    [leaf::var("Self"), name(), leaf::var(val_var.clone())],
                );
                docvec![
                    form::let_prefix(leaf::var(ok_var), self.annotate_current_send_call(put)),
                    leaf::var(val_var)
                ]
            }
            _ => return Ok(None),
        };
        Ok(Some(docvec![head, body]))
    }

    /// `beamtalk_actor_state:view(Self, Capture)`: the state map a read sees,
    /// the cell at home and the creation-time capture away.
    pub(in crate::core_erlang) fn cell_view_doc(&self) -> Document<'static> {
        if self.in_method_cell_mode() {
            return inline_cell_map();
        }
        actor_state_call(
            actor_state_helper::VIEW,
            [leaf::var("Self"), self.closure_capture_doc()],
        )
    }

    /// The closure's creation-time capture variable, or `'none'`.
    fn closure_capture_doc(&self) -> Document<'static> {
        self.actor_closure_capture()
            .map_or_else(|| Document::Str("'none'"), |c| leaf::var(c.to_string()))
    }

    /// A read of field `name` inside an actor closure.
    pub(in crate::core_erlang) fn cell_field_read_doc(&self, name: &str) -> Document<'static> {
        if self.in_method_cell_mode() {
            // ADR 0156 §C3 re-run: the inline form on the tagged cell, the
            // same `maps:get/2` the threaded read makes on its `State`.
            return form::call(
                "maps",
                "get",
                [leaf::atom(name.to_string()), inline_cell_map()],
            );
        }
        let capture = self.closure_capture_doc();
        actor_state_call(
            actor_state_helper::GET,
            [leaf::var("Self"), leaf::atom(name.to_string()), capture],
        )
    }

    /// A `super` send inside an actor closure:
    /// `beamtalk_actor_state:super_send(Self, Capture, Class, Selector, Args)`.
    pub(in crate::core_erlang) fn cell_super_send_doc(
        &self,
        selector: &str,
        class_name: &str,
        args_doc: Document<'static>,
    ) -> Document<'static> {
        let capture = self.closure_capture_doc();
        actor_state_call(
            actor_state_helper::SUPER_SEND,
            [
                leaf::var("Self"),
                capture,
                leaf::atom(class_name.to_string()),
                leaf::atom(selector.to_string()),
                docvec!["[", args_doc, "]"],
            ],
        )
    }

    /// The entry half of an `on:do:` catch boundary's cell obligation
    /// ([`CellBoundary`]): store the method's pre-region `State` so the region's
    /// closures read it, or snapshot the cell inside a closure.
    pub(in crate::core_erlang) fn cell_boundary_entry_doc(
        boundary: &CellBoundary,
    ) -> Document<'static> {
        match boundary {
            CellBoundary::Snapshot(snapshot) => docvec![
                "let ",
                leaf::var(snapshot.name().to_string()),
                " = ",
                actor_state_call(actor_state_helper::SNAPSHOT, []),
                " in "
            ],
        }
    }

    /// The catch half of the cell obligation: put the cell back to the region's
    /// pre-region state before the handler runs. The snapshot arm passes
    /// `Self` so `restore/2` only rolls back at home (BT-4122): away from
    /// home the cell holds another actor's state and is left alone.
    pub(in crate::core_erlang) fn cell_boundary_restore_doc(
        boundary: &CellBoundary,
    ) -> Document<'static> {
        match boundary {
            CellBoundary::Snapshot(snapshot) => form::do_prefix(actor_state_call(
                actor_state_helper::RESTORE,
                [leaf::var("Self"), leaf::var(snapshot.name().to_string())],
            )),
        }
    }

    /// Whether code compiled right now runs against the live cell rather than
    /// a threaded `State`: inside an actor closure (no threaded `State`).
    pub(in crate::core_erlang) fn cell_is_live(&self) -> bool {
        self.in_cell_closure()
    }

    /// The cell obligation an `on:do:` built here carries: `Snapshot` where
    /// the cell is live ([`Self::cell_is_live`]), none anywhere else.
    pub(in crate::core_erlang) fn on_do_cell_boundary(
        &self,
        ex_class_term: &str,
    ) -> Option<CellBoundary> {
        self.cell_is_live()
            .then(|| CellBoundary::Snapshot(ErlangVar::new([ex_class_term, "CellSnap"].concat())))
    }

    /// A write of field `name` inside an actor closure to the value `value_doc`
    /// evaluates to; the expression's own value is the assigned value.
    ///
    /// BT-6639: when `discarded` nobody reads that value, so the write answers
    /// its `put` result instead. A literal assigned value would otherwise end
    /// the expression in an ignored position, which erlc reports as "a term is
    /// constructed, but never used".
    pub(in crate::core_erlang) fn cell_field_write_doc(
        &mut self,
        name: &str,
        value_doc: Document<'static>,
        discarded: bool,
    ) -> Document<'static> {
        let val_var = self.fresh_temp_var("ASVal");
        let ok_var = self.fresh_temp_var("ASOk");
        let tail = if discarded {
            ok_var.clone()
        } else {
            val_var.clone()
        };
        if self.in_method_cell_mode() {
            let cell_var = self.fresh_temp_var("ASCell");
            return docvec![
                form::let_prefix(leaf::var(val_var.clone()), value_doc),
                form::let_prefix(leaf::var(cell_var.clone()), inline_cell_get()),
                form::let_prefix(
                    leaf::var(ok_var),
                    form::call(
                        "erlang",
                        "put",
                        [
                            leaf::atom(CELL_KEY),
                            form::tuple([
                                form::call(
                                    "erlang",
                                    "element",
                                    [leaf::int_lit(1), leaf::var(cell_var.clone())],
                                ),
                                form::call(
                                    "maps",
                                    "put",
                                    [
                                        leaf::atom(name.to_string()),
                                        leaf::var(val_var.clone()),
                                        form::call(
                                            "erlang",
                                            "element",
                                            [leaf::int_lit(2), leaf::var(cell_var)],
                                        ),
                                    ],
                                ),
                            ]),
                        ],
                    ),
                ),
                leaf::var(tail),
            ];
        }
        docvec![
            "let ",
            leaf::var(val_var.clone()),
            " = ",
            value_doc,
            " in let ",
            leaf::var(ok_var),
            " = ",
            actor_state_call(
                actor_state_helper::PUT,
                [
                    leaf::var("Self"),
                    leaf::atom(name.to_string()),
                    leaf::var(val_var.clone())
                ]
            ),
            " in ",
            leaf::var(tail)
        ]
    }
}

/// Where a closure's creation-time capture comes from.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(in crate::core_erlang) enum ActorStateSource {
    /// The live cell (`take()`).
    Cell,
    /// A variable: the threaded `State` in scope.
    Var(String),
}

impl CoreErlangGenerator {
    /// Whether the code being compiled is in the scope the cell protocol covers
    /// (an actor instance method body, closures included): the context test
    /// behind a method body's cell mode and
    /// [`Self::cell_closures_apply`] (a closure, which reads the cell directly).
    pub(in crate::core_erlang) fn synced_calls_scope(&self) -> bool {
        self.context == CodeGenContext::Actor
            && !self.in_class_method()
            && !self.is_repl_mode()
            // A compiled class, or a legacy `name := [block]` clause: BT-6023
            // lowers a legacy clause in cell mode like an instance method, so
            // it must be in scope (else `lower_method_body_with_reply` refuses
            // it). The flag makes that explicit rather than relying on
            // `setup_class_identity` having created a `ClassContext`.
            && (self.class_context.is_some() || self.in_legacy_clause)
            // Outside a method body (a `state:` default, built while the state
            // map itself is being made) there is no `State` to store.
            && self.current_method_selector.is_some()
    }

    /// BT-4180: the threaded `State` variable an actor-state read reads.
    pub(in crate::core_erlang) fn actor_state_read_var(&self) -> String {
        self.current_field_read_state_var()
    }

    /// The `State` in scope for a site that stores it rather than reads from it.
    pub(in crate::core_erlang) fn state_var_to_store(&self) -> String {
        self.current_field_read_state_var()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-6037: a legacy `name := [block]` clause is in synced-calls scope
    /// because the flag says so, not because a `ClassContext` happens to exist
    /// (BT-6023 lowers the clause in cell mode, which refuses out-of-scope
    /// bodies).
    #[test]
    fn a_legacy_clause_is_in_synced_calls_scope_without_a_class_context() {
        let mut generator = CoreErlangGenerator::new("legacy");
        generator.context = CodeGenContext::Actor;
        generator.current_method_selector = Some("foo".into());
        generator.class_context = None;
        assert!(
            !generator.synced_calls_scope(),
            "no class, no legacy clause"
        );
        generator.in_legacy_clause = true;
        assert!(generator.synced_calls_scope(), "a legacy clause");
        generator.current_method_selector = None;
        assert!(!generator.synced_calls_scope(), "outside a method body");
    }
}
