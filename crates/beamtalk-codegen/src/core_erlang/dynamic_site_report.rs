// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The dynamic-site report (BT-4292): with `BEAMTALK_CODEGEN_DIAGNOSTICS=1`,
//! every send that compiles to `beamtalk_message_dispatch:send/3` gets a hint
//! naming the receiver's static type and the reason it stayed dynamic.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! The reason is not re-derived here: it is the [`StaysDynamic`] gate that
//! [`CoreErlangGenerator::typed_send_target`] — the same decision the
//! `typed_guarded` handler emits from — rejected the send at. This module
//! only describes it, adding detail the gate does not need (the routing row
//! of a built-in, the supervisor-family root of a supervisor subclass). Epic BT-4291 measures its baseline and progress with
//! it (`benchmarks/vs-elixir/results/bench-bt4292-baseline.md`).
//!
//! Each hint reads
//!
//! ```text
//! Send 'asHex' at line 12: dynamic dispatch (receiver: String [Object, declared]; reason: builtin — String: the dynamic path answers 'asHex' outside bt@stdlib@string)
//! ```
//!
//! The word after `reason: ` is a stable token (`untyped`, `builtin`,
//! `supervisor`, `abstract`, `root`, `actor`, `exception`, `cascade`, …) for counting
//! sites by reason.
//!
//! A written send whose reason is `untyped` also says how many classes in
//! scope define its selector themselves (BT-6615, ADR 0166 Decision 4):
//! `reason: untyped; implementors: 1 — Body`, `implementors: 0` or
//! `implementors: 3`. A class side is its own implementor (`Body class`);
//! the methods a `Value` class gets for its fields count; an inherited method
//! is not a second one, and a protocol is none. Extension methods (`>>`)
//! are not in the class hierarchy, so they are not counted. The count is data
//! only: no code is generated from it.
//!
//! ## Coverage
//!
//! Reported ([`CoreErlangGenerator::report_dynamic_site`]): every written
//! send that falls through to the generic dispatch, each cascade message
//! (always reason `cascade`, with the receiver's gate as detail — removing
//! the gate would not make it static),
//! each string-interpolation segment's `displayString` without a guarded
//! route, and the block `value`/`value:`…/`valueWithArguments:` intrinsics'
//! non-fun fallback unless the receiver is typed `Block`
//! ([`CoreErlangGenerator::report_block_value_fallback`], BT-4596).
//!
//! Not reported, though they emit `send/3`:
//!
//! * miss arms behind a guard — the guarded direct call's, a binary
//!   operator's non-number fallback, the list-op intrinsics' `is_list`
//!   fallback (`do:`, `collect:`, `anySatisfy:`, …) and an inlined
//!   `ifTrue:`/`ifFalse:` on a non-boolean: the guard is the typed path;
//! * the `perform:` family (`perform:`, `perform:withArguments:`,
//!   `perform:withArguments:timeout:`): the selector is a runtime value, so
//!   there is no static send to report;
//! * reflective intrinsics with their own handling (`fieldNames`,
//!   `fieldAt:`, `fieldAt:put:`) and `error:`'s class-side probe;
//! * the `at:` sends a pattern match or destructuring assignment makes on
//!   an array it binds from.

use super::CoreErlangGenerator;
use super::dispatch_codegen::{StaysDynamic, supervisor_family_root};
use super::routing::{self, NoBuiltinRoute};
use beamtalk_core::ast::{ClassKind, Expression, MessageSelector};
use beamtalk_core::semantic_analysis::{InferredType, TypeProvenance};
use beamtalk_core::source_analysis::Span;

/// How the receiver's static type reads in the report.
fn describe_type(ty: Option<&InferredType>, kind: Option<ClassKind>) -> String {
    let Some(ty) = ty else {
        return "untyped (no recorded type)".to_string();
    };
    let shape = match ty {
        // Reported as they were when a type variable and a symbol singleton
        // were a `Known` of a class the hierarchy does not know (BT-6314).
        InferredType::Known { provenance, .. }
        | InferredType::TypeVar { provenance, .. }
        | InferredType::Singleton { provenance, .. } => {
            let kind = kind.map_or("unknown class", |kind| match kind {
                ClassKind::Object => "Object",
                ClassKind::Actor => "Actor",
                ClassKind::Value => "Value",
            });
            format!("{kind}, {}", describe_provenance(provenance))
        }
        InferredType::Union { .. } => "union".to_string(),
        InferredType::Negation { .. } => "negation".to_string(),
        InferredType::Intersection { .. } => "intersection".to_string(),
        InferredType::Meta { .. } => "metatype".to_string(),
        InferredType::ProtocolMeta { .. } => "protocol metatype".to_string(),
        InferredType::Shape { .. } => "map shape".to_string(),
        InferredType::AliasRef { .. } => "recursive alias".to_string(),
        InferredType::Dynamic(_) => "dynamic".to_string(),
        InferredType::Never => "never".to_string(),
    };
    format!("{} [{shape}]", ty.display_name())
}

fn describe_provenance(provenance: &TypeProvenance) -> &'static str {
    match provenance {
        TypeProvenance::Declared(_) => "declared",
        TypeProvenance::Inferred(_) => "inferred",
        TypeProvenance::Substituted(_) => "substituted",
        TypeProvenance::Extracted => "extracted",
        TypeProvenance::Aliased { .. } => "aliased",
    }
}

/// The routing fixture's account of why a representation-routed class has
/// no guarded direct route (BT-4294).
fn describe_routed(class: &str, why: NoBuiltinRoute) -> String {
    let row = routing::row(class);
    let target = row
        .and_then(|row| row.target_module)
        .unwrap_or("its module");
    match why {
        NoBuiltinRoute::DynamicOnly(why) => format!("builtin — {class}: {why}"),
        NoBuiltinRoute::NoSingleRoute => {
            format!("builtin — {class} has no single representation route")
        }
        NoBuiltinRoute::SpecialSelector(selector) => {
            format!("builtin — {class}: the dynamic path answers '{selector}' outside {target}")
        }
    }
}

/// Which kind of `send/3` site a report entry is for.
#[derive(Clone, Copy)]
enum SiteKind {
    /// A send that could have taken the `typed_guarded` handler's path.
    Send,
    /// A cascade message, which always sends dynamically.
    Cascade,
}

impl CoreErlangGenerator {
    /// Emits the dynamic-site report entry for `receiver selector` when
    /// diagnostics are on: the receiver's static type and the
    /// [`StaysDynamic`] gate that kept the send dynamic. The one emitter for
    /// every `send/3` site the report covers, written or compiler-made.
    pub(in crate::core_erlang) fn report_dynamic_site(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
    ) {
        self.emit_dynamic_site(receiver, selector, receiver.span(), SiteKind::Send);
    }

    /// BT-4596: the report entry for one cascade message, located at the
    /// message (`span`) rather than the shared receiver, so each message
    /// reports its own line (BT-4392). A cascade always sends dynamically,
    /// whatever its receiver's type, so its reason is always `cascade`, with
    /// the receiver's gate (if any) as detail.
    pub(in crate::core_erlang) fn report_cascade_send(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        span: Span,
    ) {
        self.emit_dynamic_site(receiver, selector, span, SiteKind::Cascade);
    }

    fn emit_dynamic_site(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        span: Span,
        kind: SiteKind,
    ) {
        if !self.codegen_diagnostics_enabled {
            return;
        }
        let line_info = self
            .span_to_line(span)
            .map_or(String::new(), |l| format!(" at line {l}"));
        let description = self.dynamic_site_description(receiver, selector, kind);
        self.emit_codegen_diagnostic(
            format!(
                "Send '{}'{line_info}: dynamic dispatch ({description})",
                selector.name()
            ),
            span,
        );
    }

    /// BT-4596: the report entry for a block `value`/`value:`/
    /// `valueWithArguments:` intrinsic's non-fun fallback. A receiver whose
    /// trusted static type is `Block` is not a dynamic site: the
    /// `is_function` test is its guard and the fallback only a miss arm, as
    /// in a guarded direct call. Any other receiver reaches the fallback
    /// whenever it is not a fun, so it is reported like a written send.
    pub(in crate::core_erlang) fn report_block_value_fallback(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
    ) {
        if self
            .trusted_static_class(receiver)
            .is_ok_and(|class| class.as_str() == "Block")
        {
            return;
        }
        self.report_dynamic_site(receiver, selector);
    }

    /// The `(receiver: …; reason: …)` part of a dynamic-dispatch hint for
    /// `receiver selector`.
    fn dynamic_site_description(
        &self,
        receiver: &Expression,
        selector: &MessageSelector,
        site: SiteKind,
    ) -> String {
        let ty = self.type_map.get(receiver.span());
        let class_name = ty
            .and_then(InferredType::instance_class)
            .map(|(class_name, _)| class_name.as_str());
        let hierarchy = self.class_hierarchy.as_ref();
        let kind = class_name.and_then(|class| {
            hierarchy
                .filter(|h| h.get_class(class).is_some())
                .map(|h| h.resolve_class_kind(class))
        });
        let gate = self.typed_send_target(receiver, selector).err();
        let reason = match (site, gate) {
            // A cascade stays dynamic whatever its receiver's gate, so the
            // token is `cascade`; the gate is only detail.
            (SiteKind::Cascade, None) => {
                "cascade — every cascade message dispatches dynamically".to_string()
            }
            (SiteKind::Cascade, Some(gate)) => format!(
                "cascade — every cascade message dispatches dynamically (receiver gate: {})",
                self.describe_gate(&gate, class_name)
            ),
            // The `typed_guarded` handler would have claimed this send had it
            // reached `HANDLERS`; a dynamic send here came another way.
            (SiteKind::Send, None) => "eligible — a guarded direct call applies, but this send site bypassed the typed_guarded handler".to_string(),
            (SiteKind::Send, Some(StaysDynamic::Untyped)) => format!(
                "{}{}",
                self.describe_gate(&StaysDynamic::Untyped, class_name),
                self.describe_implementors(&selector.name())
            ),
            (SiteKind::Send, Some(gate)) => self.describe_gate(&gate, class_name),
        };
        format!("receiver: {}; reason: {reason}", describe_type(ty, kind))
    }

    /// The `; implementors: N` detail of an `untyped` site (BT-6615): how many
    /// classes in scope define `selector` themselves, naming the one when there
    /// is exactly one. Empty without a class hierarchy to count in.
    fn describe_implementors(&self, selector: &str) -> String {
        let Some(hierarchy) = self.class_hierarchy.as_ref() else {
            return String::new();
        };
        let mut found = Vec::new();
        for (name, info) in hierarchy.iter_classes() {
            if hierarchy.is_protocol_class(name) {
                continue;
            }
            if info.methods.iter().any(|m| m.selector == selector) {
                found.push(name.to_string());
            }
            if info.class_methods.iter().any(|m| m.selector == selector) {
                found.push(format!("{name} class"));
            }
        }
        match found.as_slice() {
            [only] => format!("; implementors: 1 — {only}"),
            _ => format!("; implementors: {}", found.len()),
        }
    }

    fn describe_gate(&self, gate: &StaysDynamic, class_name: Option<&str>) -> String {
        let class = class_name.unwrap_or("?");
        match gate {
            StaysDynamic::Untyped => "untyped".to_string(),
            StaysDynamic::UnionMemberUntyped(member) => {
                format!("union-member-untyped — union member {member} has no static class")
            }
            StaysDynamic::UnionMember { class, why } => format!(
                "union-member — {class}: {}",
                self.describe_gate(why, Some(class.as_str()))
            ),
            StaysDynamic::UnionTooManyArms => format!(
                "union-too-many — more than {} guardable member classes",
                super::dispatch_codegen::MAX_PROTOCOL_ARMS
            ),
            StaysDynamic::BinarySelector => "binary-selector".to_string(),
            StaysDynamic::PerformFamily => {
                "perform — the dynamic path does not dispatch this selector as sent".to_string()
            }
            StaysDynamic::RepresentationRouted(why) => describe_routed(class, *why),
            StaysDynamic::RuntimeOnlyBuiltin => {
                format!("runtime-only — {class} has no compiled module")
            }
            StaysDynamic::UnknownClass => format!("unknown-class — {class} is not in scope"),
            StaysDynamic::Abstract => format!("abstract — {class} has no instances of its own"),
            StaysDynamic::RepresentationAncestor => format!(
                "root — {class} is an ancestor of representation-routed built-ins, so its instances are rarely tagged {class}"
            ),
            StaysDynamic::SupervisorFamily => self.describe_supervisor_family(class),
            StaysDynamic::AmbiguousPackage => {
                format!("ambiguous — {class} is declared by more than one package (BT-4151)")
            }
            StaysDynamic::ModuleLess => format!("module-less — {class} has no compiled module"),
            StaysDynamic::NotValueKind => format!("actor — {class} instances are actor references"),
            StaysDynamic::ExceptionFamily => {
                format!("exception — {class} is dispatched by the runtime's exception path")
            }
            StaysDynamic::CrossFileParent => {
                format!("cross-file-parent — {class}'s ancestry is not fully known")
            }
            StaysDynamic::ProtocolNoConformers => {
                format!("protocol — no known conformer of {class} is a guardable tagged class")
            }
            StaysDynamic::ProtocolTooManyConformers => format!(
                "protocol-too-many — {class} has more than {} guardable conformers",
                super::dispatch_codegen::MAX_PROTOCOL_ARMS
            ),
        }
    }

    /// The `supervisor` reason: `class`'s instances are the `beamtalk_supervisor`
    /// tuples of its supervisor-family root.
    fn describe_supervisor_family(&self, class: &str) -> String {
        let root = self
            .class_hierarchy
            .as_ref()
            .and_then(|hierarchy| supervisor_family_root(hierarchy, class))
            .unwrap_or_else(|| class.into());
        format!("supervisor — {class} instances are {root} handles (beamtalk_supervisor tuples)")
    }
}
