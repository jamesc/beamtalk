// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The package-level knowledge every file of a package is analysed against.
//!
//! **DDD Context:** Semantic Analysis
//!
//! A package build analyses N files, and each needs the same cross-file
//! knowledge: the classes of every other file and of the dependencies, the
//! protocols (as metadata and as the ASTs `uses:` flattening needs), where each
//! protocol was declared, and the type aliases. That knowledge is built once
//! and shared. [`PackageContext`] is that bundle; [`AnalysisContext`] borrows
//! it ([`AnalysisContext::with_package`]) instead of owning copies of its
//! parts, so a caller no longer clones five vectors per file.
//!
//! The classes are held as `Arc<ClassInfo>`, the same representation the
//! [`ClassHierarchy`](crate::semantic_analysis::ClassHierarchy)'s class map
//! uses: folding the package's classes into a file's hierarchy
//! ([`ClassHierarchy::add_shared_classes`]) copies one pointer per class, never
//! a `ClassInfo`. A file's own classes are what the hierarchy adds on top, and
//! the "current file wins" rule is unchanged: a shared entry only fills a name
//! the file has not already taken.
//!
//! [`AnalysisContext`]: crate::semantic_analysis::AnalysisContext
//! [`AnalysisContext::with_package`]: crate::semantic_analysis::AnalysisContext::with_package
//! [`ClassHierarchy::add_shared_classes`]: crate::semantic_analysis::ClassHierarchy::add_shared_classes

use std::sync::Arc;

use crate::ast::ProtocolDefinition;
use crate::semantic_analysis::alias_registry::AliasInfo;
use crate::semantic_analysis::class_hierarchy::ClassInfo;
use crate::semantic_analysis::protocol_registry::ProtocolInfo;
use crate::semantic_analysis::protocol_source::ProtocolSourceMap;

/// Immutable package-level analysis input, built once per package (or once per
/// session for the language service and the compiler port) and shared by every
/// file analysed against it.
///
/// An empty context is the conservative default: no cross-file knowledge, so a
/// reference outside the file under analysis stays unresolved (the same
/// degradation an unset `AnalysisContext` has always had).
#[derive(Debug, Default, Clone)]
pub struct PackageContext {
    /// Classes of every other file in the package and of the dependencies.
    classes: Vec<Arc<ClassInfo>>,
    /// Protocol name/signature metadata from outside the file under analysis.
    protocols: Vec<ProtocolInfo>,
    /// Full protocol ASTs (ADR 0127 §10a), for `uses:` flattening.
    protocol_defs: Vec<ProtocolDefinition>,
    /// Source identity (file and package) of `protocol_defs` (ADR 0127 §3).
    protocol_sources: ProtocolSourceMap,
    /// Type aliases declared outside the file under analysis (ADR 0108).
    aliases: Vec<AliasInfo>,
}

impl PackageContext {
    /// An empty context: no cross-file knowledge.
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// A shareable empty context, for a caller that analyses with no package.
    #[must_use]
    pub fn shared_empty() -> Arc<Self> {
        Arc::new(Self::default())
    }

    /// This context behind the `Arc` every file shares it through.
    #[must_use]
    pub fn into_shared(self) -> Arc<Self> {
        Arc::new(self)
    }

    /// The classes, taking ownership (each is wrapped once, here).
    #[must_use]
    pub fn with_classes(mut self, classes: Vec<ClassInfo>) -> Self {
        self.classes = classes.into_iter().map(Arc::new).collect();
        self
    }

    /// The classes, already shared: no `ClassInfo` is copied.
    #[must_use]
    pub fn with_shared_classes(mut self, classes: Vec<Arc<ClassInfo>>) -> Self {
        self.classes = classes;
        self
    }

    /// Protocol name/signature metadata.
    #[must_use]
    pub fn with_protocols(mut self, protocols: Vec<ProtocolInfo>) -> Self {
        self.protocols = protocols;
        self
    }

    /// Full protocol ASTs, for `uses:` flattening.
    #[must_use]
    pub fn with_protocol_defs(mut self, protocol_defs: Vec<ProtocolDefinition>) -> Self {
        self.protocol_defs = protocol_defs;
        self
    }

    /// Source identity of the protocols in [`Self::protocol_defs`].
    #[must_use]
    pub fn with_protocol_sources(mut self, protocol_sources: ProtocolSourceMap) -> Self {
        self.protocol_sources = protocol_sources;
        self
    }

    /// Type aliases declared outside the file under analysis.
    #[must_use]
    pub fn with_aliases(mut self, aliases: Vec<AliasInfo>) -> Self {
        self.aliases = aliases;
        self
    }

    /// Replaces the classes in place. For an owner that holds the context
    /// behind an `Arc` and edits it through `Arc::make_mut` before sharing it
    /// (a builder chain); a context already shared is never edited.
    pub fn set_classes(&mut self, classes: Vec<ClassInfo>) {
        self.classes = classes.into_iter().map(Arc::new).collect();
    }

    /// Replaces the already-shared classes in place; see [`Self::set_classes`].
    pub fn set_shared_classes(&mut self, classes: Vec<Arc<ClassInfo>>) {
        self.classes = classes;
    }

    /// Replaces the aliases in place; see [`Self::set_classes`].
    pub fn set_aliases(&mut self, aliases: Vec<AliasInfo>) {
        self.aliases = aliases;
    }

    /// Replaces the protocol sources in place; see [`Self::set_classes`].
    pub fn set_protocol_sources(&mut self, protocol_sources: ProtocolSourceMap) {
        self.protocol_sources = protocol_sources;
    }

    /// The package's and its dependencies' classes.
    #[must_use]
    pub fn classes(&self) -> &[Arc<ClassInfo>] {
        &self.classes
    }

    /// Protocol name/signature metadata.
    #[must_use]
    pub fn protocols(&self) -> &[ProtocolInfo] {
        &self.protocols
    }

    /// Full protocol ASTs.
    #[must_use]
    pub fn protocol_defs(&self) -> &[ProtocolDefinition] {
        &self.protocol_defs
    }

    /// Source identity of [`Self::protocol_defs`].
    #[must_use]
    pub fn protocol_sources(&self) -> &ProtocolSourceMap {
        &self.protocol_sources
    }

    /// Type aliases declared outside the file under analysis.
    #[must_use]
    pub fn aliases(&self) -> &[AliasInfo] {
        &self.aliases
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn default_context_has_no_cross_file_knowledge() {
        let ctx = PackageContext::new();
        assert!(ctx.classes().is_empty());
        assert!(ctx.protocols().is_empty());
        assert!(ctx.protocol_defs().is_empty());
        assert!(ctx.protocol_sources().is_empty());
        assert!(ctx.aliases().is_empty());
    }

    /// The counter that pins "no per-file deep clone": N files analysed against
    /// one context all hold the context's own `ClassInfo` allocations. A copy
    /// would be a different allocation, so `shares_class_with` would fail, and
    /// the context's strong count would not rise by one per file.
    #[test]
    fn files_analysed_against_one_package_share_its_classes() {
        use crate::semantic_analysis::{AnalysisContext, analyse_full};
        use crate::test_helpers::test_support::parse_bt;

        let package = PackageContext::new().with_classes(
            ["Alpha", "Beta", "Gamma"]
                .map(|n| ClassInfo::test(n, Some("Object")))
                .to_vec(),
        );
        let held: Vec<Arc<ClassInfo>> = package.classes().to_vec();
        let baseline = Arc::strong_count(&held[0]);

        // Every file declares a class of its own, and `Gamma` too in the last.
        let files = [
            "Object subclass: One
",
            "Object subclass: Two
",
            "Object subclass: Gamma
",
        ];
        let mut analysed = Vec::new();
        for (i, src) in files.iter().enumerate() {
            let result = analyse_full(
                &parse_bt(src),
                AnalysisContext::default()
                    .with_package(&package)
                    .excluding_own_classes(),
            );
            for class in package.classes() {
                // The file's own `Gamma` wins over the package's.
                let own = class.name == "Gamma" && i == 2;
                assert_eq!(
                    result.class_hierarchy.shares_class_with(&class.name, class),
                    !own,
                    "file {i}, class {}",
                    class.name
                );
            }
            analysed.push(result);
        }
        // Alpha is held by the context, `held`, and one hierarchy per file.
        assert_eq!(Arc::strong_count(&held[0]), baseline + files.len());
    }

    #[test]
    fn shared_classes_are_not_copied() {
        let class = Arc::new(ClassInfo::test("Shared", Some("Object")));
        let ctx = PackageContext::new().with_shared_classes(vec![Arc::clone(&class)]);
        assert!(Arc::ptr_eq(&class, &ctx.classes()[0]));
    }
}
