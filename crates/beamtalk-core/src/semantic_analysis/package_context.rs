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

use std::collections::{HashMap, HashSet};
use std::sync::{Arc, Mutex, OnceLock};

use ecow::EcoString;

use crate::ast::ProtocolDefinition;
use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use crate::semantic_analysis::class_hierarchy::ClassInfo;
use crate::semantic_analysis::protocol_registry::ProtocolInfo;
use crate::semantic_analysis::protocol_source::ProtocolSourceMap;
use crate::source_analysis::Diagnostic;

/// Immutable package-level analysis input, built once per package (or once per
/// session for the language service and the compiler port) and shared by every
/// file analysed against it.
///
/// An empty context is the conservative default: no cross-file knowledge, so a
/// reference outside the file under analysis stays unresolved (the same
/// degradation an unset `AnalysisContext` has always had).
#[derive(Debug, Default, Clone)]
pub struct PackageContext {
    /// Facts derived from the lists below, found once and shared. Never part of
    /// the context's identity: a clone starts with none, and every setter drops them.
    caches: DerivedFacts,
    /// Classes of every other file in the package and of the dependencies.
    classes: Vec<Arc<ClassInfo>>,
    /// Protocol name/signature metadata from outside the file under analysis.
    protocols: Vec<Arc<ProtocolInfo>>,
    /// Classes and protocols known to be declared outside the file under
    /// analysis, whether or not their definitions are in the lists above.
    declared_names: Arc<HashSet<EcoString>>,
    /// Full protocol ASTs (ADR 0127 §10a), for `uses:` flattening.
    protocol_defs: Vec<Arc<ProtocolDefinition>>,
    /// Source identity (file and package) of `protocol_defs` (ADR 0127 §3).
    protocol_sources: ProtocolSourceMap,
    /// Type aliases declared outside the file under analysis (ADR 0108).
    aliases: Vec<Arc<AliasInfo>>,
    /// Whether the caller reports the package's alias problems itself
    /// ([`Self::alias_collisions`], once, against the declaring file), so no
    /// file's analysis repeats them. Off by default: a caller that has not
    /// opted in (a one-off analysis, a file under no project) still sees them.
    alias_collisions_reported_by_caller: bool,
    /// Set for text that belongs to no file in a project workspace; see
    /// [`Self::with_alias_problems_left_to_the_build`].
    alias_problems_left_to_the_build: bool,
    /// Names of aliases whose collision the caller reports from a wider view
    /// than this context (the language service's per-file context leaves out
    /// the file's own aliases), so [`Self::alias_collisions`] cannot see them.
    reported_alias_names: Vec<EcoString>,
    /// Errors about recursive aliases the caller reports from that wider view.
    reported_alias_problems: Vec<Diagnostic>,
}

/// A problem among a package's pre-loaded type aliases, found once for the
/// whole package: a collision of two of them (or of one with a class or
/// protocol), or a recursive alias ADR 0164 §3 rejects, such as a cycle.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AliasCollision {
    /// The file that declares the colliding alias, when the package's alias
    /// list carries it ([`AliasInfo::file`]); `diagnostic`'s span is an offset
    /// into it.
    pub file: Option<EcoString>,
    /// The name of the colliding alias, or of the alias a recursive alias
    /// problem is reported at.
    pub alias: EcoString,
    /// The problem, as `AliasRegistry::add_pre_loaded` reports it.
    pub diagnostic: Diagnostic,
}

impl AliasCollision {
    /// The diagnostic, if `file` is the one it is reported in.
    #[must_use]
    pub fn reported_in(self, file: &str) -> Option<Diagnostic> {
        (self.file.as_deref() == Some(file)).then_some(self.diagnostic)
    }
}

/// What seeding an alias registry with a package's aliases produces — the
/// accepted aliases, the collisions and cycles found among them — computed
/// once per package and replayed into every file whose own declarations cannot
/// change the outcome (see `analyse_full`'s alias registration).
#[derive(Debug)]
pub(crate) struct AliasSeeding {
    /// The registry as seeding leaves it.
    pub(crate) registry: AliasRegistry,
    /// The diagnostics seeding reported, in the order it reported them.
    pub(crate) diagnostics: Vec<Diagnostic>,
    /// The collisions and recursive-alias problems among `diagnostics`, each
    /// with the file it is reported in.
    pub(crate) collisions: Vec<AliasCollision>,
    /// Whether any seeding call ran, i.e. whether a file's analysis consulted the
    /// alias-seeding surface (`consulted::ScanKind::AliasSeeding`).
    pub(crate) scanned: bool,
    /// The baked stdlib alias names a file's analysis looked up by name while
    /// deciding which of them to seed (`consulted` records those reads).
    pub(crate) consulted_names: Vec<EcoString>,
}

/// The derived facts of a [`PackageContext`], see its `caches` field.
#[derive(Debug, Default)]
struct DerivedFacts {
    /// The package alias seeding, one per `current_package` it was asked for
    /// (a `beamtalk test` run compiles files of several packages against one
    /// context, and each package's seeding is built once).
    alias_seeding: Mutex<HashMap<Option<EcoString>, Arc<AliasSeeding>>>,
    /// The names of the package's classes.
    class_names: OnceLock<HashSet<EcoString>>,
}

impl Clone for DerivedFacts {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl PackageContext {
    /// Whether the package has a class named `name`.
    pub(crate) fn has_class_named(&self, name: &str) -> bool {
        self.caches
            .class_names
            .get_or_init(|| self.classes.iter().map(|c| c.name.clone()).collect())
            .contains(name)
    }

    /// The package's alias seeding for `current_package`: built by `build` the
    /// first time it is asked for that package and handed out from then on, to
    /// every file, from any thread.
    pub(crate) fn alias_seeding(
        &self,
        current_package: Option<&str>,
        build: impl FnOnce() -> AliasSeeding,
    ) -> Arc<AliasSeeding> {
        let mut seedings = self
            .caches
            .alias_seeding
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let key = current_package.map(EcoString::from);
        if let Some(seeding) = seedings.get(&key) {
            return Arc::clone(seeding);
        }
        let seeding = Arc::new(build());
        seedings.insert(key, Arc::clone(&seeding));
        seeding
    }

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
        self.caches = DerivedFacts::default();
        self
    }

    /// Names of classes and protocols that the package or its dependencies
    /// declare, for a caller that knows a name before its definition (the
    /// compiler port, while a project loads file by file). Such a name is not
    /// unknown; nothing else is known about it.
    #[must_use]
    pub fn with_declared_names(mut self, names: Arc<HashSet<EcoString>>) -> Self {
        self.declared_names = names;
        self
    }

    /// See [`Self::with_declared_names`].
    pub(crate) fn declared_names(&self) -> &Arc<HashSet<EcoString>> {
        &self.declared_names
    }

    /// The classes, already shared: no `ClassInfo` is copied.
    #[must_use]
    pub fn with_shared_classes(mut self, classes: Vec<Arc<ClassInfo>>) -> Self {
        self.classes = classes;
        self.caches = DerivedFacts::default();
        self
    }

    /// Protocol name/signature metadata.
    #[must_use]
    pub fn with_protocols(mut self, protocols: Vec<ProtocolInfo>) -> Self {
        self.protocols = protocols.into_iter().map(Arc::new).collect();
        self.caches = DerivedFacts::default();
        self
    }

    /// Protocol metadata, already shared: nothing is copied.
    #[must_use]
    pub fn with_shared_protocols(mut self, protocols: Vec<Arc<ProtocolInfo>>) -> Self {
        self.protocols = protocols;
        self.caches = DerivedFacts::default();
        self
    }

    /// Full protocol ASTs, for `uses:` flattening.
    #[must_use]
    pub fn with_protocol_defs(mut self, protocol_defs: Vec<ProtocolDefinition>) -> Self {
        self.protocol_defs = protocol_defs.into_iter().map(Arc::new).collect();
        self.caches = DerivedFacts::default();
        self
    }

    /// Full protocol ASTs, already shared: no definition is copied.
    #[must_use]
    pub fn with_shared_protocol_defs(
        mut self,
        protocol_defs: Vec<Arc<ProtocolDefinition>>,
    ) -> Self {
        self.protocol_defs = protocol_defs;
        self.caches = DerivedFacts::default();
        self
    }

    /// Source identity of the protocols in [`Self::protocol_defs`].
    #[must_use]
    pub fn with_protocol_sources(mut self, protocol_sources: ProtocolSourceMap) -> Self {
        self.protocol_sources = protocol_sources;
        self.caches = DerivedFacts::default();
        self
    }

    /// Type aliases declared outside the file under analysis.
    #[must_use]
    pub fn with_aliases(mut self, aliases: Vec<AliasInfo>) -> Self {
        self.aliases = aliases.into_iter().map(Arc::new).collect();
        self.caches = DerivedFacts::default();
        self
    }

    /// Type aliases, already shared: nothing is copied.
    #[must_use]
    pub fn with_shared_aliases(mut self, aliases: Vec<Arc<AliasInfo>>) -> Self {
        self.aliases = aliases;
        self.caches = DerivedFacts::default();
        self
    }

    /// Marks the caller as reporting the package's alias problems itself
    /// ([`Self::alias_collisions`]): a file's analysis against this context
    /// leaves them out instead of repeating them in every file.
    #[must_use]
    pub fn with_alias_collisions_reported_by_caller(mut self) -> Self {
        self.alias_collisions_reported_by_caller = true;
        self
    }

    /// Analysis against this context leaves out what is wrong with project
    /// files' aliases without the analysed text, which belongs to no file (the
    /// prompt): the build of those files reports it.
    #[must_use]
    pub fn with_alias_problems_left_to_the_build(mut self) -> Self {
        self.alias_problems_left_to_the_build = true;
        self
    }

    pub(crate) fn alias_problems_left_to_the_build(&self) -> bool {
        self.alias_problems_left_to_the_build
    }

    /// Also hands over what the caller reports from a wider view than this
    /// context's own aliases, for the analysis of `file`: an alias it declares
    /// drops its own copy of a clash reported there, and a recursive-alias
    /// problem reported in any file is not repeated.
    #[must_use]
    pub fn with_reported_alias_collisions(
        mut self,
        file: &str,
        reported: &[AliasCollision],
    ) -> Self {
        self.reported_alias_names = reported
            .iter()
            .filter(|c| c.file.as_deref() == Some(file))
            .map(|c| c.alias.clone())
            .collect();
        self.reported_alias_problems = reported.iter().map(|c| c.diagnostic.clone()).collect();
        self
    }

    /// The errors given to [`Self::with_reported_alias_collisions`].
    pub(crate) fn reported_alias_problems(&self) -> &[Diagnostic] {
        &self.reported_alias_problems
    }

    /// The aliases of the file with a clash reported there; see
    /// [`Self::with_reported_alias_collisions`].
    pub(crate) fn reported_alias_names(&self) -> &[EcoString] {
        &self.reported_alias_names
    }

    /// Whether the caller reports alias collisions itself; see
    /// [`Self::with_alias_collisions_reported_by_caller`].
    #[must_use]
    pub fn alias_collisions_reported_by_caller(&self) -> bool {
        self.alias_collisions_reported_by_caller
    }

    /// Replaces the classes in place. For an owner that holds the context
    /// behind an `Arc` and edits it through `Arc::make_mut` before sharing it
    /// (a builder chain); a context already shared is never edited.
    pub fn set_classes(&mut self, classes: Vec<ClassInfo>) {
        self.classes = classes.into_iter().map(Arc::new).collect();
        self.caches = DerivedFacts::default();
    }

    /// Replaces the already-shared classes in place; see [`Self::set_classes`].
    pub fn set_shared_classes(&mut self, classes: Vec<Arc<ClassInfo>>) {
        self.classes = classes;
        self.caches = DerivedFacts::default();
    }

    /// Replaces the aliases in place; see [`Self::set_classes`].
    pub fn set_aliases(&mut self, aliases: Vec<AliasInfo>) {
        self.aliases = aliases.into_iter().map(Arc::new).collect();
        self.caches = DerivedFacts::default();
    }

    /// Replaces the protocol sources in place; see [`Self::set_classes`].
    pub fn set_protocol_sources(&mut self, protocol_sources: ProtocolSourceMap) {
        self.protocol_sources = protocol_sources;
        self.caches = DerivedFacts::default();
    }

    /// The package's and its dependencies' classes.
    #[must_use]
    pub fn classes(&self) -> &[Arc<ClassInfo>] {
        &self.classes
    }

    /// Protocol name/signature metadata.
    #[must_use]
    pub fn protocols(&self) -> &[Arc<ProtocolInfo>] {
        &self.protocols
    }

    /// Full protocol ASTs.
    #[must_use]
    pub fn protocol_defs(&self) -> &[Arc<ProtocolDefinition>] {
        &self.protocol_defs
    }

    /// Source identity of [`Self::protocol_defs`].
    #[must_use]
    pub fn protocol_sources(&self) -> &ProtocolSourceMap {
        &self.protocol_sources
    }

    /// Type aliases declared outside the file under analysis.
    #[must_use]
    pub fn aliases(&self) -> &[Arc<AliasInfo>] {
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

    /// The same pin for the rest of the package's knowledge: the protocols and
    /// aliases every file's registry is seeded with are the context's own
    /// allocations, as are the protocol definitions a `uses:` flattens from.
    #[test]
    fn protocols_aliases_and_definitions_are_shared_not_copied() {
        use crate::semantic_analysis::alias_registry::AliasRegistry;
        use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
        use crate::semantic_analysis::trait_expansion::first_wins_protocol_map;
        use crate::semantic_analysis::{AnalysisContext, analyse_full};
        use crate::test_helpers::test_support::parse_bt;

        let declaring = parse_bt(
            "Protocol define: Wired\n  class label -> String\n\ntype Wiring = Integer | String\n",
        );
        let package = PackageContext::new()
            .with_protocols(ProtocolRegistry::extract_protocol_infos(&declaring))
            .with_protocol_defs(declaring.protocols.clone())
            .with_aliases(AliasRegistry::extract_package_alias_infos(
                &declaring,
                Some("dep"),
                None,
            ));
        let (protocol, alias, def) = (
            Arc::clone(&package.protocols()[0]),
            Arc::clone(&package.aliases()[0]),
            Arc::clone(&package.protocol_defs()[0]),
        );

        // The map a file flattens `uses:` against points at the same definition.
        let carried = first_wins_protocol_map(package.protocol_defs().iter().map(Arc::clone));
        assert!(Arc::ptr_eq(&carried["Wired"], &def));

        for src in ["Object subclass: One\n", "Object subclass: Two\n"] {
            let result = analyse_full(
                &parse_bt(src),
                AnalysisContext::default()
                    .with_current_package("app")
                    .with_package(&package),
            );
            assert!(
                result
                    .protocol_registry
                    .shares_protocol_with("Wired", &protocol),
                "the file's protocol registry copied `Wired`"
            );
            assert!(
                result.alias_registry.shares_alias_with("Wiring", &alias),
                "the file's alias registry copied `Wiring`"
            );
        }
        // Protocol, alias, and definition are held by the context, the locals
        // above, and one registry/map per analysed file at most; none was copied.
        assert!(Arc::strong_count(&protocol) >= 2);
    }

    #[test]
    fn a_provision_is_copied_only_when_its_names_are_rewritten() {
        use crate::semantic_analysis::protocol_source::{ProtocolSource, ProtocolSourceMap};
        use crate::semantic_analysis::trait_expansion::{
            first_wins_protocol_map, resolve_provision_names,
        };
        use crate::test_helpers::test_support::parse_bt;

        let carried_module = |body: &str| {
            let mut module = parse_bt(&format!(
                "Protocol define: Greets\n  run: text :: String -> Integer => {body}\n"
            ));
            for protocol in &mut module.protocols {
                protocol.package = Some("json".into());
            }
            module
        };
        let package_classes = vec![ClassInfo {
            package: Some("json".into()),
            ..ClassInfo::test("Parser", Some("Object"))
        }];
        let mut sources = ProtocolSourceMap::new();
        sources.insert(
            "Greets".into(),
            ProtocolSource {
                path: None,
                text: "".into(),
                package: Some("json".into()),
            },
        );

        // A provision that names nothing of json's package is shared as is.
        let plain = carried_module("text size");
        let mut map = first_wins_protocol_map(plain.protocols.clone());
        let before = Arc::clone(&map["Greets"]);
        resolve_provision_names(&mut map, &sources, &package_classes, Some("app"));
        assert!(Arc::ptr_eq(&map["Greets"], &before), "untouched, so shared");

        // One that names `Parser` is rewritten on a copy; the original keeps
        // its bare name, so every other file still sees it unqualified.
        let naming = carried_module("Parser parse: text");
        let mut map = first_wins_protocol_map(naming.protocols.clone());
        let before = Arc::clone(&map["Greets"]);
        resolve_provision_names(&mut map, &sources, &package_classes, Some("app"));
        assert!(
            !Arc::ptr_eq(&map["Greets"], &before),
            "rewritten, so copied"
        );
        let qualifier_of = |def: &ProtocolDefinition| {
            let mut found = Vec::new();
            for stmt in &def.provided_methods[0].body {
                crate::ast_walker::walk_expression(&stmt.expression, &mut |expr| {
                    if let crate::ast::Expression::ClassReference { name, package, .. } = expr {
                        found.push((name.name.to_string(), package.is_some()));
                    }
                });
            }
            found
        };
        assert_eq!(qualifier_of(&before), [("Parser".to_string(), false)]);
        assert_eq!(qualifier_of(&map["Greets"]), [("Parser".to_string(), true)]);
    }

    /// The registry seeds protocols first-definition-wins and the flattener
    /// builds its map first-definition-wins; both must pick the same definition
    /// for a name two packages declare, or a `uses:` flattens one protocol while
    /// conformance is checked against the other. The rule is written twice, so
    /// this test is what keeps them aligned.
    #[test]
    fn the_registry_and_the_flattener_pick_the_same_first_definition() {
        use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
        use crate::semantic_analysis::trait_expansion::first_wins_protocol_map;
        use crate::test_helpers::test_support::parse_bt;

        let declared_in = |package: &str| {
            let mut module = parse_bt("Protocol define: Dup\n  class label -> String\n");
            for protocol in &mut module.protocols {
                protocol.package = Some(package.into());
            }
            let mut infos = ProtocolRegistry::extract_protocol_infos(&module);
            for info in &mut infos {
                info.package = Some(package.into());
            }
            (infos, module.protocols)
        };
        for order in [["app", "dep"], ["dep", "app"]] {
            let (mut infos, mut defs) = (Vec::new(), Vec::new());
            for package in order {
                let (i, d) = declared_in(package);
                infos.extend(i);
                defs.extend(d);
            }
            let package = PackageContext::new()
                .with_protocols(infos)
                .with_protocol_defs(defs);

            let mut registry = ProtocolRegistry::new();
            let _ = registry.add_pre_loaded_shared(
                package.protocols().iter().map(Arc::clone),
                &crate::semantic_analysis::ClassHierarchy::with_builtins(),
                None,
            );
            let flattened = first_wins_protocol_map(package.protocol_defs().iter().map(Arc::clone));
            assert_eq!(
                registry.get("Dup").and_then(|p| p.package.as_deref()),
                flattened["Dup"].package.as_deref(),
                "registry and flattener disagree for order {order:?}"
            );
            assert_eq!(
                registry.get("Dup").and_then(|p| p.package.as_deref()),
                Some(order[0])
            );
        }
    }

    #[test]
    fn shared_classes_are_not_copied() {
        let class = Arc::new(ClassInfo::test("Shared", Some("Object")));
        let ctx = PackageContext::new().with_shared_classes(vec![Arc::clone(&class)]);
        assert!(Arc::ptr_eq(&class, &ctx.classes()[0]));
    }
}
