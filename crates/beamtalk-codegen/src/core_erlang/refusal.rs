// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Where a refused module goes wrong, for a driver that shows the place
//! (`beamtalk check`).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A [`CodeGenError`] is made deep in the lowering, often without a position,
//! and a position in a method that a protocol provides (ADR 0127 §3) is one of
//! the protocol's file. The generator therefore notes the innermost expression
//! that an error leaves, with the protocol of the method that it is in.

use beamtalk_core::ast::{ClassDefinition, MethodDefinition, Module};
use beamtalk_core::source_analysis::{Diagnostic, Span};
use ecow::EcoString;

use super::{CodeGenError, CoreErlangGenerator};

/// The place that an error was raised at.
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct RefusalSite {
    /// The error's text: a site only counts for the error it was noted for, since
    /// a lowering may recover from one.
    message: String,
    span: Span,
    provided_by: Option<Provider>,
}

/// The protocol whose file a [`RefusalSite`] lies in.
#[derive(Debug, Clone)]
struct Provider {
    class: EcoString,
    protocol: EcoString,
    /// The protocol's package, where it's known.
    package: Option<EcoString>,
}

/// A [`CodeGenError`] on its way out of the driver, with its place.
pub(in crate::core_erlang) struct Refused {
    pub(in crate::core_erlang) error: CodeGenError,
    site: Option<RefusalSite>,
}

impl From<CodeGenError> for Box<Refused> {
    fn from(error: CodeGenError) -> Self {
        Box::new(Refused { error, site: None })
    }
}

impl Refused {
    /// The error as a diagnostic, at the place it was noted for. An error about
    /// the module as a whole is at `class_name`.
    pub(in crate::core_erlang) fn into_diagnostic(self, class_name: Option<Span>) -> Diagnostic {
        let Self { error, site } = self;
        let Some(site) = site else {
            let span = error.span().or(class_name).unwrap_or_default();
            return Diagnostic::error(error.message_without_offset(), span);
        };
        let mut diagnostic = Diagnostic::error(error.message_without_offset(), site.span);
        if let Some(provider) = site.provided_by {
            diagnostic.set_provision_origin(provider.protocol, provider.class);
            if let Some(origin) = diagnostic.provision.as_mut() {
                origin.package = provider.package;
            }
        }
        diagnostic
    }
}

impl CoreErlangGenerator {
    /// Notes that `error` leaves the code at `span`. The first place that an error
    /// is noted for, the innermost one, is kept; its own position goes first.
    pub(in crate::core_erlang) fn note_refusal(&mut self, error: &CodeGenError, span: Span) {
        let message = error.to_string();
        if self
            .refusal_site
            .as_ref()
            .is_some_and(|site| site.message == message)
        {
            return;
        }
        let provided_by = self
            .current_method_selector
            .clone()
            .filter(|_| !self.in_class_method())
            .and_then(|selector| self.provider_of(&selector));
        self.refusal_site = Some(RefusalSite {
            message,
            span: error.span().unwrap_or(span),
            provided_by,
        });
    }

    /// [`Self::note_refusal`] for an error that leaves the instance method `method`,
    /// whose frame is closed by now.
    pub(in crate::core_erlang) fn refused_in_method(
        &mut self,
        method: &MethodDefinition,
        error: CodeGenError,
    ) -> CodeGenError {
        let outer = self
            .current_method_selector
            .replace(method.selector.name().to_string());
        self.note_refusal(&error, method.span);
        self.current_method_selector = outer;
        error
    }

    /// `error` with the place that it was noted for.
    pub(in crate::core_erlang) fn refused(
        &mut self,
        error: CodeGenError,
        module: &Module,
    ) -> Box<Refused> {
        let message = error.to_string();
        let site = self
            .refusal_site
            .take()
            .filter(|site| site.message == message)
            .or_else(|| self.signature_site(&error, message, module.classes.first()?));
        Box::new(Refused { error, site })
    }

    /// The place of an error about a type in the signature of a method that a protocol
    /// provides. Such an error comes from the module's attributes, outside of any method.
    fn signature_site(
        &self,
        error: &CodeGenError,
        message: String,
        class: &ClassDefinition,
    ) -> Option<RefusalSite> {
        let span = error.span()?;
        let names_type_at = |method: &&MethodDefinition| {
            method
                .parameters
                .iter()
                .filter_map(|p| p.type_annotation.as_ref())
                .chain(method.return_type.as_ref())
                .any(|t| t.span().start() <= span.start() && span.end() <= t.span().end())
        };
        let provided_by = class
            .methods
            .iter()
            .filter(names_type_at)
            .find_map(|method| self.provider_of(&method.selector.name()))?;
        Some(RefusalSite {
            message,
            span,
            provided_by: Some(provided_by),
        })
    }

    /// The protocol whose file the instance method `selector` lies in. `None` for a method
    /// of the class itself, and for one of a protocol in the same file.
    fn provider_of(&self, selector: &str) -> Option<Provider> {
        let protocol = self.flattened_method_origin(selector)?;
        let source = self.flattened_method_source(selector, false);
        if source.is_none() && self.local_protocol_names.contains(&protocol) {
            return None;
        }
        Some(Provider {
            class: self.class_identity()?.class_name().into(),
            protocol,
            package: source.and_then(|source| source.package),
        })
    }
}
