// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0160 decisions 2 and 8: the callee prologue, the generated argument
//! type check at the head of a stdlib method.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A method of an allowlisted class compiled in `stdlib_mode` starts with one
//! `case` per checkable parameter, ahead of the method's own body (and of its
//! NLR boundary and any actor state access):
//!
//! ```erlang
//! '__method_at:'/2 = fun (Self, Index) ->
//!     case call 'erlang':'is_integer'(Index) of
//!         <'true'> when 'true' -> <existing body>
//!         <'false'> when 'true' ->
//!             call 'beamtalk_error':'raise_arg_type'(call 'beamtalk_primitive':'class_of'(Self), 'at:', 1, 'index', 'Integer', Index)
//!     end
//! ```
//!
//! Core Erlang funs have no head guards, so the test is a `case` in the body.
//! It is emitted from the method-head emitters with `form::case_of` and the
//! typed leaves (ADR 0089). It is **not** lowered through `ThreadedIr`, so
//! ADR 0111's `verify()` does not cover it; the tests in `argument_guard/tests.rs`
//! hold its own conformance test (a prologue is a chain of `case`s over total
//! tests, and a body that passes is unchanged).
//!
//! * The check table is [`routing::argument_check_for_param`] (phase 1a): one
//!   place decides what `Integer` means, and what is exempt (`_`-prefixed
//!   parameters, `@unchecked` parameters, `Number` parameters carrying the
//!   ADR 0116 hooks).
//! * The class switch is `argument_guard_classes.txt`, compiled in and read
//!   only here ([`class_is_guarded`]). Classes join it one PR at a time.
//! * The error is `beamtalk_error:raise_arg_type/6` with the *receiver's* class,
//!   `beamtalk_primitive:class_of(Self)` (`True` for `true xor: 42` though
//!   `xor:` is declared on `Boolean`; `List class` for a class-side method on
//!   `List`, as `ClassSelf` is the class object), per ADR 0160 decision 4 and
//!   as the call-site emitters (BT-6208, BT-6229) raise (BT-6267).
//!
//! `native:` actors (`Subprocess`, `ReactiveSubprocess`) are out of v1: a
//! dynamic send reaches their hand-written module and skips the facade, so
//! [`CoreErlangGenerator::argument_guards_for`] never guards them.

use super::method_frame::CLASS_SELF_VAR;
use super::routing::{self, ArgumentCheck};
use super::{CodeGenContext, CoreErlangGenerator};
use crate::core_erlang::patterns::argument_guard_test;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, leaf};
use beamtalk_core::ast::{ClassDefinition, MethodDefinition};
use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;

/// The compiled-in class switch of ADR 0160 decision 8.
const ALLOWLIST: &str = include_str!("argument_guard_classes.txt");

/// How much of a class the generated checks cover.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum GuardScope {
    /// Every parameter whose declared type the table guards.
    All,
    /// Only the parameters declared `Block` (BT-6187: a class migrated in two
    /// steps, its `Block` parameters first).
    BlockOnly,
}

/// The entries of `argument_guard_classes.txt`: one `Class [block-only]` per
/// line, `#` starts a comment, blank lines are skipped.
fn allowlist_entries() -> impl Iterator<Item = (&'static str, GuardScope)> {
    parse_allowlist(ALLOWLIST)
}

/// [`allowlist_entries`] over any text (the tests parse their own).
fn parse_allowlist(text: &str) -> impl Iterator<Item = (&str, GuardScope)> {
    text.lines()
        .map(|line| line.split('#').next().unwrap_or("").trim())
        .filter(|line| !line.is_empty())
        .map(|line| {
            let mut words = line.split_whitespace();
            let name = words.next().unwrap_or("");
            match words.next() {
                None => (name, GuardScope::All),
                Some("block-only") => {
                    assert!(
                        words.next().is_none(),
                        "argument_guard_classes.txt: unexpected text after the scope of `{name}`"
                    );
                    (name, GuardScope::BlockOnly)
                }
                Some(other) => panic!("argument_guard_classes.txt: unknown scope `{other}`"),
            }
        })
}

/// The class names in `argument_guard_classes.txt`.
#[cfg(test)]
fn allowlisted_classes() -> impl Iterator<Item = &'static str> {
    allowlist_entries().map(|(name, _)| name)
}

/// The scope of the stdlib class `name`, or `None` when it is not guarded.
///
/// In a test build a list installed by [`fault::with_argument_guard_classes`]
/// stands in for the file (every listed class at full scope), so the prologue
/// is proved on a test class without touching the shipped list.
fn class_guard_scope(name: &str) -> Option<GuardScope> {
    #[cfg(any(test, feature = "test"))]
    if let Some(classes) = super::fault::argument_guard_classes_override() {
        return classes.iter().any(|c| c == name).then_some(GuardScope::All);
    }
    allowlist_entries()
        .find(|(class, _)| *class == name)
        .map(|(_, scope)| scope)
}

/// Whether the stdlib class `name` gets generated argument checks (decision
/// 8). The one reader of the allowlist: the callee prologue and the call-site
/// emitters (BT-6208) both ask here.
pub(in crate::core_erlang) fn class_is_guarded(name: &str) -> bool {
    class_guard_scope(name).is_some()
}

/// Whether a parameter declared `ty` of the stdlib class `name` is inside the
/// class's scope: the class is guarded, and, for a `block-only` class, the
/// parameter is a `Block`. The callee prologue and every call-site emitter
/// ask here, so they cannot disagree on a partly migrated class.
pub(in crate::core_erlang) fn class_guards_param_type(name: &str, ty: &DeclaredType) -> bool {
    class_guard_scope(name).is_some_and(|scope| scope.covers(ty))
}

impl GuardScope {
    /// Whether a parameter declared `ty` is inside this scope.
    fn covers(self, ty: &DeclaredType) -> bool {
        match self {
            Self::All => true,
            Self::BlockOnly => matches!(
                ty,
                DeclaredType::Simple(head) | DeclaredType::Generic { base: head, .. }
                    if head == "Block"
            ),
        }
    }
}

/// One guarded parameter of a method.
#[derive(Debug, Clone)]
struct ArgumentGuard {
    /// The Core Erlang variable the parameter is bound to.
    var: String,
    /// The test the table assigns its declared type.
    check: ArgumentCheck,
    /// 1-based position, as `raise_arg_type/6` and the message count it.
    position: usize,
    /// The source name of the parameter.
    param_name: String,
    /// The declared type as the message names it (`Integer`, `List`).
    expected: String,
}

/// The prologue of one method: what it checks and how it names the receiver.
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct ArgumentGuards {
    /// The Core Erlang variable holding the receiver (`Self`, or `ClassSelf`
    /// on the class side); the error names `class_of` of it.
    self_var: &'static str,
    /// The selector the user called.
    selector: String,
    guards: Vec<ArgumentGuard>,
}

/// The type name a message states for a declared type: the head of a generic
/// (`List(E)` is `List`; element and block-arity types are not tested), and
/// `Nil` for `UndefinedObject` as every user-facing message renders it.
fn expected_name(ty: &DeclaredType) -> Option<String> {
    let name = match ty {
        DeclaredType::Simple(name) => name,
        DeclaredType::Generic { base, .. } => base,
        _ => return None,
    };
    Some(if name == "UndefinedObject" {
        "Nil".to_string()
    } else {
        name.to_string()
    })
}

impl ArgumentGuards {
    /// The guards of `method` whose parameters are bound to `param_vars` (in
    /// declaration order), or `None` when no parameter is checkable.
    fn plan(
        method: &MethodDefinition,
        param_vars: &[String],
        class_name: &str,
        class_side: bool,
    ) -> Option<Self> {
        let guards: Vec<ArgumentGuard> = method
            .parameters
            .iter()
            .zip(param_vars)
            .enumerate()
            .filter_map(|(i, (param, var))| {
                let ty = param.type_annotation.as_ref().map(DeclaredType::from);
                if !class_guards_param_type(class_name, ty.as_ref()?) {
                    return None;
                }
                let unchecked = method
                    .unchecked_params
                    .iter()
                    .any(|u| u.name == param.name.name);
                let check =
                    routing::argument_check_for_param(ty.as_ref(), &param.name.name, unchecked)
                        .ok()?;
                Some(ArgumentGuard {
                    var: var.clone(),
                    check,
                    position: i + 1,
                    param_name: param.name.name.to_string(),
                    expected: expected_name(ty.as_ref()?)?,
                })
            })
            .collect();
        if guards.is_empty() {
            return None;
        }
        Some(Self {
            self_var: if class_side { CLASS_SELF_VAR } else { "Self" },
            selector: method.selector.name().to_string(),
            guards,
        })
    }

    /// `body` behind the prologue: one `case` per guarded parameter, the first
    /// parameter outermost, each passing arm continuing to the next test and
    /// finally to `body`, each failing arm raising `raise_arg_type/6`.
    pub(in crate::core_erlang) fn wrap(&self, body: Document<'static>) -> Document<'static> {
        self.guards.iter().rev().fold(body, |inner, guard| {
            let subject = leaf::var(guard.var.clone());
            let raise = form::call(
                "beamtalk_error",
                "raise_arg_type",
                [
                    form::call(
                        "beamtalk_primitive",
                        "class_of",
                        [leaf::var(self.self_var.to_string())],
                    ),
                    leaf::atom(self.selector.clone()),
                    leaf::int_lit(i64::try_from(guard.position).unwrap_or(i64::MAX)),
                    leaf::atom(guard.param_name.clone()),
                    leaf::atom(guard.expected.clone()),
                    subject.clone(),
                ],
            );
            form::case_of(
                argument_guard_test(guard.check, &subject),
                [
                    form::clause([leaf::atom("true")], None, inner, Layout::Block),
                    form::clause([leaf::atom("false")], None, raise, Layout::Block),
                ],
                Layout::Block,
            )
        })
    }
}

impl CoreErlangGenerator {
    /// The prologue of `method` of `class`, or `None` when it gets none: not a
    /// `stdlib_mode` compile, the class is not on the allowlist (decision 8),
    /// the class is a `native:` actor (out of v1), or no parameter is
    /// checkable. `param_vars` are the variables
    /// [`MethodFrame::enter`](super::method_frame::MethodFrame::enter) bound
    /// to the method's parameters, in declaration order.
    pub(in crate::core_erlang) fn argument_guards_for(
        &self,
        class: &ClassDefinition,
        method: &MethodDefinition,
        param_vars: &[String],
        class_side: bool,
    ) -> Option<ArgumentGuards> {
        if !self.stdlib_mode() || !class_is_guarded(class.name.name.as_str()) {
            return None;
        }
        // A `native:` actor's dynamic send is a `gen_server:call` straight
        // into its hand-written module, which skips the facade.
        if matches!(self.context, CodeGenContext::Actor) && class.backing_module.is_some() {
            return None;
        }
        ArgumentGuards::plan(method, param_vars, class.name.name.as_str(), class_side)
    }
}

#[cfg(test)]
mod tests;
