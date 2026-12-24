// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Flatten `uses:`, build the class hierarchy, stamp trait provenance.
//!
//! **DDD Context:** Semantic Analysis
//!
//! ADR 0127 §3 splits trait expansion in two around
//! [`ClassHierarchy::build`]: the provided methods are spliced into each
//! class's own body *before* the hierarchy is built (so the hierarchy sees
//! them), and `MethodInfo::origin` is stamped *after* it exists (BT-3590,
//! BT-3626). That sequence is a rule of its own: a caller that builds the
//! hierarchy from an unflattened module, or forgets the stamp, answers a
//! different question than `analyse_full` does.
//!
//! It used to be written out four times (`analyse_full`, codegen's
//! self-sufficient path, the language service's `ProjectIndex`, and the
//! stdlib metadata generator), each free to drift. [`flatten_and_build_hierarchy`]
//! is the one copy (BT-6043); the four callers differ only in the
//! [`FlattenSpec`] they pass.

use super::class_hierarchy::ClassHierarchy;
use super::trait_expansion::{self, ResolvedUses};
use crate::ast::Module;
use crate::ast::normalize::{self, PeeledParens};
use crate::semantic_analysis::trait_expansion::ProtocolDefMap;
use crate::source_analysis::Diagnostic;

/// What varies between the callers of [`flatten_and_build_hierarchy`].
#[derive(Debug, Clone, Copy)]
pub struct FlattenSpec<'a> {
    /// Protocols carried in from other files or packages, keyed by bare name.
    pub external_protocols: &'a ProtocolDefMap,
    /// The package `uses:` lines resolve as
    /// ([`trait_expansion::known_package`] of the compiled package).
    pub package: Option<&'a str>,
    /// Whether built-in classes may subclass sealed ones (stdlib sources).
    pub stdlib_mode: bool,
    /// Peel send-operand parentheses (BT-4059) on the flattened tree, after
    /// expansion so spliced-in provisions are peeled too, and *before* the
    /// hierarchy is built from it. `false` leaves the tree's parentheses, as
    /// the language service and the metadata generator read it.
    pub peel: bool,
}

/// The outcome of [`flatten_and_build_hierarchy`].
#[derive(Debug)]
pub struct FlattenedHierarchy {
    /// Diagnostics from expanding `uses:` lines.
    pub expansion_diagnostics: Vec<Diagnostic>,
    /// The package each `uses:` line resolved its protocol in.
    pub resolved_uses: ResolvedUses,
    /// What peeling removed (empty unless [`FlattenSpec::peel`]).
    pub peeled_parens: PeeledParens,
    /// The hierarchy of the flattened module, with trait provenance stamped.
    pub hierarchy: ClassHierarchy,
    /// Diagnostics from building the hierarchy.
    pub hierarchy_diagnostics: Vec<Diagnostic>,
}

/// Attributes to its protocol a finding the hierarchy build made about a
/// flattened method, such as an override of a sealed one. The build reports it
/// at the method, before the method is known to be a provision.
fn attribute_hierarchy_findings(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut [Diagnostic],
) {
    for class in &module.classes {
        for method in &class.methods {
            let name = &class.name.name;
            let Some(protocol) = hierarchy.provision_of(name, &method.selector.name()) else {
                continue;
            };
            // Another class in the module may flatten the same provision, at the
            // same span: each takes one finding of each kind.
            let mut taken = std::collections::HashSet::new();
            for diagnostic in diagnostics
                .iter_mut()
                .filter(|d| d.span == method.span && d.provision.is_none())
            {
                if taken.insert(diagnostic.message.clone()) {
                    diagnostic.set_provision_origin(protocol.clone(), name.clone());
                }
            }
        }
    }
}

/// Flattens `module`'s `uses:` lines in place, optionally peels it, builds its
/// [`ClassHierarchy`] and stamps `MethodInfo::origin` on the provided methods.
pub fn flatten_and_build_hierarchy(
    module: &mut Module,
    spec: FlattenSpec<'_>,
) -> FlattenedHierarchy {
    let mut expansion_diagnostics = Vec::new();
    let mut resolved_uses = ResolvedUses::new();
    let mut origins = trait_expansion::OriginMap::new();
    if module.classes.iter().any(|c| !c.uses.is_empty()) {
        let (diagnostics, class_origins, resolved) =
            trait_expansion::expand_module_with_resolved_uses(
                module,
                spec.external_protocols,
                spec.package,
            );
        expansion_diagnostics = diagnostics;
        origins = class_origins;
        resolved_uses = resolved;
    }
    let peeled_parens = if spec.peel {
        normalize::peel_operand_parens_recording(module)
    } else {
        PeeledParens::default()
    };
    let (mut hierarchy, mut hierarchy_diagnostics) =
        ClassHierarchy::build_with_options(module, spec.stdlib_mode);
    trait_expansion::apply_origins(&mut hierarchy, &origins);
    attribute_hierarchy_findings(module, &hierarchy, &mut hierarchy_diagnostics);
    FlattenedHierarchy {
        expansion_diagnostics,
        resolved_uses,
        peeled_parens,
        hierarchy,
        hierarchy_diagnostics,
    }
}

/// [`flatten_and_build_hierarchy`] over a module the caller keeps as it is: a
/// module with no `uses:` line is read in place (so [`FlattenSpec::peel`] has
/// nothing to act on); any other is flattened, and peeled if asked, on a
/// clone, which is returned alongside.
pub fn flattened_hierarchy_of(
    module: &Module,
    spec: FlattenSpec<'_>,
) -> (FlattenedHierarchy, Option<Module>) {
    if !module.classes.iter().any(|c| !c.uses.is_empty()) {
        // Nothing to flatten or peel: build over the module as it is.
        let (hierarchy, hierarchy_diagnostics) =
            ClassHierarchy::build_with_options(module, spec.stdlib_mode);
        return (
            FlattenedHierarchy {
                expansion_diagnostics: Vec::new(),
                resolved_uses: ResolvedUses::new(),
                peeled_parens: PeeledParens::default(),
                hierarchy,
                hierarchy_diagnostics,
            },
            None,
        );
    }
    let mut owned = module.clone();
    let flattened = flatten_and_build_hierarchy(&mut owned, spec);
    (flattened, Some(owned))
}
