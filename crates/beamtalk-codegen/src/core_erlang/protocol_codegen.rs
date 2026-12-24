// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The module of a file that defines protocols and no class (ADR 0068).
//!
//! **DDD Context:** Code Generation
//!
//! A protocol is registered when its module loads, and that is all the module
//! does: it has no instances to make, no process to start and no method to
//! run (BT-7046). A protocol's provided methods are compiled into the classes
//! that `uses:` it (ADR 0127).

use super::{CodeGenContext, CoreErlangGenerator, Result, spec_codegen};
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::{Document, leaf};
use beamtalk_core::ast::Module;

impl CoreErlangGenerator {
    /// Generates the module of a file with protocols and no class:
    /// `register_class/0`, run on load, and `__beamtalk_protocol_source/0` when
    /// a protocol has provided methods.
    pub(super) fn generate_protocol_module(
        &mut self,
        module: &Module,
    ) -> Result<Document<'static>> {
        self.context = CodeGenContext::Actor;
        self.setup_class_identity(module);

        let referenced_aliases = spec_codegen::AliasUses::default();
        self.record_protocol_alias_uses(module, &referenced_aliases);
        let alias_type_attrs =
            spec_codegen::generate_alias_type_attrs(&self.alias_registry, &referenced_aliases)?;
        let alias_types = spec_codegen::format_alias_type_attributes(&alias_type_attrs)
            .map_or(Document::Nil, |attrs| docvec![",\n     ", attrs]);

        let protocol_source = self.protocol_source_function(module);
        let exports = docvec![
            "'register_class'/0",
            if protocol_source.is_some() {
                Document::Str(", '__beamtalk_protocol_source'/0")
            } else {
                Document::Nil
            },
        ];
        let attributes = docvec![
            "'on_load' = [{'register_class', 0}]",
            self.file_attr(),
            self.source_path_attr(),
            alias_types,
        ];
        let body = docvec![
            "\n",
            self.generate_register_class(module, false),
            protocol_source.unwrap_or(Document::Nil),
        ];
        Ok(super::module_shell::core_module(
            self.module_name.to_string(),
            exports,
            attributes,
            body,
        ))
    }

    /// `'__beamtalk_protocol_source'/0` (ADR 0127 §10), when `module` has a
    /// protocol with provisions and the source text is known: it returns the
    /// module's own source text, the carrier a compile path uses to flatten a
    /// trait it has only as a `.beam` (no checkout).
    pub(super) fn protocol_source_function(&self, module: &Module) -> Option<Document<'static>> {
        let source = self.source_text.as_deref()?;
        module
            .protocols
            .iter()
            .any(beamtalk_core::semantic_analysis::trait_expansion::is_provision_bearing)
            .then(|| {
                docvec![
                    "\n",
                    "'__beamtalk_protocol_source'/0 = fun () ->\n    ",
                    leaf::embedded_text(source),
                    "\n",
                ]
            })
    }

    /// Marks in `referenced_aliases` the type aliases that the module's
    /// protocol signatures name.
    ///
    /// A protocol method signature has no function to attach a `-spec` to, so
    /// `generate_class_specs` never sees it, but the protocol registration
    /// embeds a `user_type` reference for an alias it names, which needs the
    /// matching named `-type` in the module header.
    pub(super) fn record_protocol_alias_uses(
        &self,
        module: &Module,
        referenced_aliases: &spec_codegen::AliasUses,
    ) {
        for protocol in &module.protocols {
            for sig in protocol
                .method_signatures
                .iter()
                .chain(protocol.class_method_signatures.iter())
            {
                let annotations = sig
                    .parameters
                    .iter()
                    .filter_map(|param| param.type_annotation.as_ref())
                    .chain(sig.return_type.as_ref());
                for annotation in annotations {
                    // The registration builds the document again.
                    let _ = spec_codegen::type_annotation_to_spec(
                        annotation,
                        Some(&self.alias_registry),
                        Some(referenced_aliases),
                    );
                }
            }
        }
    }
}
