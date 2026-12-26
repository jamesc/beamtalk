// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The constructor half of the `class-method-process-resource` lint
//! (BT-7199, ADR 0167 stage 3).
//!
//! **DDD Context:** Semantic Analysis
//!
//! `new`, `new:`, `startLink` and `startLink:` are going to run in the process
//! that calls them. What such a constructor creates then ends with that caller,
//! while a constructor owner keeps it today. So this half looks further than the
//! one for ordinary class methods: it also reports the `Ets` constructors, and it
//! follows
//!
//! - class-side and instance-side helpers of the same package: a send to `self`,
//!   to a class name, or to a receiver whose type is known, when no known
//!   subclass overrides the method;
//! - functions of `native/*.erl`, by the calls that the spec reader found in
//!   their `.beam` ([`NativeTypeRegistry::process_calls`]).
//!
//! What it cannot decide it leaves alone: a receiver of unknown type, an actor
//! (whose methods run in its own process), a block that another method may store
//! or run elsewhere, and a resource that the same method gives up again.
//!
//! Helpers are followed inside one class, however long the chain, by
//! [`resource_methods_of`], whose answer is published in
//! [`ClassInfo::resource_methods`]. A constructor reads the answer of the class
//! it sends to. A helper that only reaches a resource through yet another class,
//! or through a native function of another file's class, is not seen.
//!
//! [`ClassInfo::resource_methods`]: crate::semantic_analysis::class_hierarchy::ClassInfo

use std::collections::{BTreeSet, HashMap, HashSet};

use ecow::{EcoString, eco_format};

use super::class_process_ffi_validators::{CallerEffect, given_up_by, is_giving_up, row_for_send};
use super::structural_validators::{erlang_arity, erlang_function_name};
use crate::ast::{ClassDefinition, Expression, MessageSelector, MethodDefinition, Module};
use crate::ast_walker::for_each_child;
use crate::ffi_receiver::erlang_module_of_receiver;
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::class_hierarchy::{ClassInfo, ResourceMethod};
use crate::semantic_analysis::type_checker::{InferredType, NativeTypeRegistry, TypeMap};
use crate::source_analysis::{Diagnostic, DiagnosticCategory};
use crate::state_threading_selectors::{
    is_state_threaded_block_receiver, is_state_threading_keyword_selector, is_try_do_selector,
    lookup_shape,
};

/// The class methods of `Ets` that make a table owned by the calling process.
const ETS_CONSTRUCTORS: &[&str] = &["new:type:", "private:", "protected:", "newOrExisting:type:"];

/// The call string of `Ets>>delete`, which gives up what an [`ETS_CONSTRUCTORS`]
/// send made.
const ETS_DELETE: &str = "Ets delete";

/// What a method body is read with.
#[derive(Clone, Copy)]
struct Body<'a> {
    class: Option<&'a ClassDefinition>,
    native: Option<&'a NativeTypeRegistry>,
}

impl Body<'_> {
    /// The process-tied calls that evaluating `expr` itself makes (not its
    /// children): creating ones and those that give something up again.
    fn calls_of(self, expr: &Expression) -> Vec<EcoString> {
        let Expression::MessageSend {
            receiver,
            selector,
            arguments,
            ..
        } = expr
        else {
            return Vec::new();
        };
        if let Some(module) = erlang_module_of_receiver(receiver) {
            let Some(function) = erlang_function_name(selector) else {
                return Vec::new();
            };
            let arity = erlang_arity(selector, arguments.len());
            let creates = row_for_send(receiver, selector)
                .is_some_and(|row| row.in_caller == CallerEffect::Resource);
            if creates || is_giving_up(module, &function, arity) {
                return vec![eco_format!("{module}:{function}/{arity}")];
            }
            return self.native_calls(module, &function, arity);
        }
        let name = selector.name();
        if is_ets_reference(receiver) && ETS_CONSTRUCTORS.contains(&name.as_str()) {
            return vec![eco_format!("Ets {name}")];
        }
        if name == "delete" {
            return vec![ETS_DELETE.into()];
        }
        Vec::new()
    }

    fn native_calls(self, module: &str, function: &str, arity: usize) -> Vec<EcoString> {
        let (Some(native), Ok(arity)) = (self.native, u8::try_from(arity)) else {
            return Vec::new();
        };
        native
            .process_calls(module, function, arity)
            .iter()
            .map(EcoString::from)
            .collect()
    }

    /// The calls of a `self delegate` body: those of the backing function.
    fn delegate_calls(self, method: &MethodDefinition) -> Vec<EcoString> {
        let module = self.class.and_then(|class| class.backing_module.as_ref());
        match (module, erlang_function_name(&method.selector)) {
            (Some(module), Some(function)) if method.is_self_delegate() => {
                self.native_calls(&module.name, &function, method.parameters.len())
            }
            _ => Vec::new(),
        }
    }
}

fn is_ets_reference(expr: &Expression) -> bool {
    matches!(
        expr,
        Expression::ClassReference { name, package: None, .. } if name.name == "Ets"
    )
}

/// Calls `f` on `expr` and on everything below it that runs as part of the same
/// method in the same process. A block runs in place when it is the receiver or an
/// argument of a control-flow or collection message; any other block may be
/// stored, or run by another process, so its body is left out.
fn walk_in_place<'a>(expr: &'a Expression, f: &mut dyn FnMut(&'a Expression)) {
    f(expr);
    let runs_blocks = matches!(
        expr,
        Expression::MessageSend { selector, .. } if runs_its_blocks(&selector.name())
    );
    for_each_child(expr, &mut |child| match child {
        Expression::Block(_) if !runs_blocks => {}
        Expression::Block(_) => for_each_child(child, &mut |inner| walk_in_place(inner, f)),
        _ => walk_in_place(child, f),
    });
}

fn runs_its_blocks(selector: &str) -> bool {
    is_state_threading_keyword_selector(selector)
        || is_state_threaded_block_receiver(selector)
        || is_try_do_selector(selector)
        || lookup_shape(selector).is_some()
}

/// The creating calls among `calls` that nothing in `calls` gives up, sorted.
fn kept(calls: &[EcoString]) -> Vec<EcoString> {
    let is_given_up = |call: &str| calls.iter().any(|other| gives_up(other, call));
    let sorted: BTreeSet<&EcoString> = calls
        .iter()
        .filter(|call| is_creating(call) && !is_given_up(call))
        .collect();
    sorted.into_iter().cloned().collect()
}

/// `ets:new/2` as `("ets", "new", 2)`.
fn parts(call: &str) -> Option<(&str, &str, usize)> {
    let (module, rest) = call.split_once(':')?;
    let (function, arity) = rest.rsplit_once('/')?;
    Some((module, function, arity.parse().ok()?))
}

fn is_creating(call: &str) -> bool {
    match parts(call) {
        Some((module, function, _)) => !given_up_by(module, function).is_empty(),
        None => call != ETS_DELETE,
    }
}

fn gives_up(call: &str, created: &str) -> bool {
    match (parts(call), parts(created)) {
        (Some((module, function, arity)), Some((made_module, made_function, _))) => {
            given_up_by(made_module, made_function)
                .iter()
                .any(|row| row.matches(module, function, arity))
        }
        (None, None) => call == ETS_DELETE && created != ETS_DELETE,
        _ => false,
    }
}

/// `(is class-side, selector)`.
type MethodKey = (bool, EcoString);

/// What one method does itself, and the methods of its own class it runs.
#[derive(Default)]
struct Scan {
    calls: Vec<EcoString>,
    sends: Vec<MethodKey>,
}

/// The methods of `class` that create something tied to the process that runs
/// them, as far as `class` alone decides it.
pub(crate) fn resource_methods_of(class: &ClassDefinition) -> Vec<ResourceMethod> {
    resource_methods_with(class, None)
}

fn resource_methods_with(
    class: &ClassDefinition,
    native: Option<&NativeTypeRegistry>,
) -> Vec<ResourceMethod> {
    let body = Body {
        class: Some(class),
        native,
    };
    let sides = [(true, &class.class_methods), (false, &class.methods)];
    let methods = || {
        sides
            .iter()
            .flat_map(|(side, methods)| methods.iter().map(move |method| (*side, method)))
    };
    let scans: HashMap<MethodKey, Scan> = methods()
        .map(|(side, method)| {
            let key = (side, method.selector.name());
            (key, scan(method, side, class, body))
        })
        .collect();
    if !scans
        .values()
        .flat_map(|s| &s.calls)
        .any(|c| is_creating(c))
    {
        return Vec::new();
    }
    methods()
        .filter_map(|(is_class_side, method)| {
            let selector = method.selector.name();
            let calls = kept(&reached((is_class_side, selector.clone()), &scans));
            (!calls.is_empty()).then_some(ResourceMethod {
                selector,
                is_class_side,
                calls,
            })
        })
        .collect()
}

fn scan(method: &MethodDefinition, class_side: bool, class: &ClassDefinition, body: Body) -> Scan {
    let mut scan = Scan {
        calls: body.delegate_calls(method),
        sends: Vec::new(),
    };
    for statement in &method.body {
        walk_in_place(&statement.expression, &mut |expr| {
            scan.calls.extend(body.calls_of(expr));
            if let Expression::MessageSend {
                receiver, selector, ..
            } = expr
                && let Some(side) = own_side(receiver, class_side, class)
            {
                scan.sends.push((side, selector.name()));
            }
        });
    }
    scan
}

/// The side of `class` that answers a send to `receiver`: `self`, the class by
/// name, or a new instance of either.
fn own_side(receiver: &Expression, class_side: bool, class: &ClassDefinition) -> Option<bool> {
    let is_class = |expr: &Expression| {
        (class_side && expr.is_self())
            || matches!(
                expr,
                Expression::ClassReference { name, package: None, .. }
                    if name.name == class.name.name
            )
    };
    if receiver.is_self() {
        return Some(class_side);
    }
    if is_class(receiver) {
        return Some(true);
    }
    match receiver {
        Expression::MessageSend {
            receiver, selector, ..
        } if is_class(receiver) => {
            let selector = selector.name();
            let written = class
                .class_methods
                .iter()
                .any(|method| method.selector.name() == selector);
            (matches!(selector.as_str(), "new" | "new:" | "basicNew") && !written).then_some(false)
        }
        _ => None,
    }
}

/// Every process-tied call that `start` reaches inside its class.
fn reached(start: MethodKey, scans: &HashMap<MethodKey, Scan>) -> Vec<EcoString> {
    let mut seen = HashSet::new();
    let mut open = vec![start];
    let mut calls = Vec::new();
    while let Some(key) = open.pop() {
        let Some(scan) = scans.get(&key) else {
            continue;
        };
        if seen.insert(key) {
            calls.extend(scan.calls.iter().cloned());
            open.extend(scan.sends.iter().cloned());
        }
    }
    calls
}

/// Reports what the constructors of one file create.
pub(super) struct ConstructorCheck<'a> {
    hierarchy: &'a ClassHierarchy,
    types: &'a TypeMap,
    native: Option<&'a NativeTypeRegistry>,
    /// Every class of the file, with [`resource_methods_with`] the native
    /// functions, which `ClassInfo::resource_methods` does not know.
    in_file: HashMap<&'a str, (&'a ClassDefinition, Vec<ResourceMethod>)>,
}

/// One expression of a constructor that creates something: how the message
/// names it, and the calls it reaches.
struct Finding<'a> {
    expr: &'a Expression,
    name: EcoString,
    calls: Vec<EcoString>,
}

impl<'a> ConstructorCheck<'a> {
    pub(super) fn new(
        module: &'a Module,
        hierarchy: &'a ClassHierarchy,
        types: &'a TypeMap,
        native: Option<&'a NativeTypeRegistry>,
    ) -> Self {
        let in_file = module
            .classes
            .iter()
            .map(|class| {
                let methods = resource_methods_with(class, native);
                (class.name.name.as_str(), (class, methods))
            })
            .collect();
        Self {
            hierarchy,
            types,
            native,
            in_file,
        }
    }

    pub(super) fn check(
        &self,
        class_name: &str,
        method: &MethodDefinition,
        diagnostics: &mut Vec<Diagnostic>,
    ) {
        let selector = method.selector.name();
        let links_on_purpose = selector.starts_with("startLink");
        let body = Body {
            class: self.in_file.get(class_name).map(|(class, _)| *class),
            native: self.native,
        };
        let mut findings: Vec<Finding<'_>> = Vec::new();
        for statement in &method.body {
            walk_in_place(&statement.expression, &mut |expr| {
                let Expression::MessageSend {
                    receiver,
                    selector: sent,
                    arguments,
                    ..
                } = expr
                else {
                    return;
                };
                if let Some(row) = row_for_send(receiver, sent) {
                    let own_pid = row.module == "erlang" && row.function == "self";
                    if row.in_caller == CallerEffect::Identity
                        && !(links_on_purpose && own_pid)
                        && !is_giving_up(row.module, row.function, arguments.len())
                    {
                        let call = row.call(sent, arguments.len());
                        diagnostics.push(acts_on_caller(class_name, &selector, &call, expr));
                    }
                }
                let direct = body.calls_of(expr);
                let (name, calls) = if direct.is_empty() {
                    match self.helper(class_name, receiver, sent) {
                        Some(helper) => helper,
                        None => return,
                    }
                } else {
                    (name_of(receiver, sent, arguments.len()), direct)
                };
                findings.push(Finding { expr, name, calls });
            });
        }
        let delegated = body.delegate_calls(method);
        if let (false, Some(statement)) = (delegated.is_empty(), method.body.first()) {
            findings.push(Finding {
                expr: &statement.expression,
                name: "self delegate".into(),
                calls: delegated,
            });
        }

        let all: Vec<EcoString> = findings.iter().flat_map(|f| f.calls.clone()).collect();
        let kept = kept(&all);
        for finding in findings {
            let created = finding.calls.iter().find(|call| {
                let is_link = matches!(parts(call), Some(("erlang", "link" | "spawn_link", _)));
                kept.contains(call) && !(links_on_purpose && is_link)
            });
            if let Some(call) = created {
                diagnostics.push(ends_with_caller(class_name, &selector, &finding, call));
            }
        }
    }

    /// The method that a send of `selector` to `receiver` runs, when it is known,
    /// belongs to the package of `class_name` and creates something: how to name it
    /// and what it calls. A constructor is reported where it is written.
    fn helper(
        &self,
        class_name: &str,
        receiver: &Expression,
        selector: &MessageSelector,
    ) -> Option<(EcoString, Vec<EcoString>)> {
        let selector = selector.name();
        let (target, class_side) = match receiver {
            _ if receiver.is_self() => (class_name, true),
            Expression::ClassReference {
                name,
                package: None,
                ..
            } if !self.hierarchy.is_shadowed_class(&name.name) => (name.name.as_str(), true),
            Expression::ClassReference { .. } => return None,
            _ => match self.types.get(receiver.span())? {
                InferredType::Known { class_name, .. } => (class_name.as_str(), false),
                _ => return None,
            },
        };
        let method = if class_side {
            if ClassInfo::is_process_bound_class_selector(&selector) {
                return None;
            }
            self.hierarchy.find_class_method(target, &selector)?
        } else {
            if self.hierarchy.is_actor_subclass(target) || self.is_overridden(target, &selector) {
                return None;
            }
            self.hierarchy.find_method(target, &selector)?
        };
        let definer = method.defined_in.as_str();
        let info = self.hierarchy.get_class(definer)?;
        if info.package != self.hierarchy.get_class(class_name)?.package {
            return None;
        }
        let published = self
            .in_file
            .get(definer)
            .map_or(&info.resource_methods, |(_, methods)| methods);
        let creating = published
            .iter()
            .find(|m| m.is_class_side == class_side && m.selector == selector)?;
        let side = if class_side { " class" } else { "" };
        Some((
            eco_format!("{definer}{side}>>{selector}"),
            creating.calls.clone(),
        ))
    }

    fn is_overridden(&self, class_name: &str, selector: &str) -> bool {
        self.hierarchy
            .all_subclasses(class_name)
            .iter()
            .filter_map(|sub| self.hierarchy.get_class(sub))
            .any(|sub| sub.methods.iter().any(|m| m.selector == selector))
    }
}

/// How a message names a direct call: `ets:new/2`, `my_native:open/1` or
/// `Ets new:type:`.
fn name_of(receiver: &Expression, selector: &MessageSelector, arguments: usize) -> EcoString {
    if let Some(module) = erlang_module_of_receiver(receiver)
        && let Some(function) = erlang_function_name(selector)
    {
        let arity = erlang_arity(selector, arguments);
        return eco_format!("{module}:{function}/{arity}");
    }
    eco_format!("Ets {}", selector.name())
}

fn ends_with_caller(
    class_name: &str,
    selector: &str,
    finding: &Finding<'_>,
    call: &str,
) -> Diagnostic {
    let name = &finding.name;
    let through = if name == call {
        EcoString::new()
    } else {
        eco_format!(" (through `{call}`)")
    };
    Diagnostic::warning(
        format!(
            "constructor `{class_name} class>>{selector}` calls `{name}`, which creates a \
             resource tied to the process that runs it{through} — constructors are going to run \
             in their caller's process, so the resource will end with the caller"
        ),
        finding.expr.span(),
    )
    .with_hint("create the resource in an Actor's `initialize`; the actor then owns it")
    .with_category(DiagnosticCategory::ClassMethodProcessResource)
}

fn acts_on_caller(class_name: &str, selector: &str, call: &str, expr: &Expression) -> Diagnostic {
    Diagnostic::warning(
        format!(
            "constructor `{class_name} class>>{selector}` calls `{call}`, which reads or changes \
             the process that runs it — constructors are going to run in their caller's process, \
             so it will act on the caller"
        ),
        expr.span(),
    )
    .with_hint("move what needs a process of its own into an Actor")
    .with_category(DiagnosticCategory::ClassMethodProcessResource)
}

#[cfg(test)]
#[path = "constructor_resource_validators_tests.rs"]
mod tests;
