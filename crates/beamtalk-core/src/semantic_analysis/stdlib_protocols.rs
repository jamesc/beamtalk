// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The stdlib's protocols (`Comparable`, `Enumerable`, `Printable`, …),
//! available to every user compilation (ADR 0127 §10a; BT-3915).
//!
//! **DDD Context:** Semantic Analysis
//!
//! The stdlib is not a resolved dependency of a user package, so no compile
//! path carries its protocol ASTs in `pre_loaded_protocol_defs` the way it
//! carries a path dependency's. Instead they are baked into the compiler,
//! exactly like the stdlib's classes (`ClassHierarchy::with_builtins`): `beamtalk
//! build-stdlib` generates `generated_stdlib_protocol_files()` (in
//! `class_hierarchy/generated_builtins.rs`), which `include_str!`s each stdlib
//! file declaring a protocol — the stdlib source itself, not
//! a copy — and this module parses those files once. (`include_str!` ties
//! `beamtalk-core` to this repository's layout; the crate is not published.)
//!
//! Only the provision-bearing ones take part in `uses:` resolution; the rest
//! (`Printable`, `JsonRepresentable`) are seeded into the checker's
//! `ProtocolRegistry` so bounds and annotations naming them are checked
//! (BT-5338).
//!
//! The provision-bearing ones are the *last* tier of `uses:` resolution: the
//! current module's own
//! protocols win, then every protocol carried in from elsewhere
//! (`external_protocols` — another file of the package, a dependency), and
//! only then the stdlib's. So a package that declares its own `Comparable`
//! keeps it. The fallback lives in `trait_expansion`'s resolver, the one
//! place every surface (CLI `build`/`test`/`lint`, REPL/workspace, LSP, MCP
//! lint) resolves a `uses:` line, so surfaces cannot disagree. It is off
//! while compiling the stdlib itself ([`is_stdlib_package`]), which carries
//! its own protocols live from `stdlib/src/` rather than from the snapshot
//! baked into the compiler that is building it.

use std::collections::HashMap;
use std::sync::OnceLock;

use ecow::EcoString;

use crate::ast::ProtocolDefinition;
use crate::semantic_analysis::protocol_source::{ProtocolSource, ProtocolSourceMap};
use crate::semantic_analysis::trait_expansion::first_wins_protocol_map;
use crate::source_analysis::Diagnostic;

/// The package every stdlib protocol is declared in — the same identity
/// `build_stdlib.rs` stamps on stdlib classes, aliases and protocol sources.
pub const STDLIB_PACKAGE: &str = "stdlib";

/// Whether `package` is the stdlib itself, which never falls back to the
/// compiler-baked stdlib protocols (see the module doc).
#[must_use]
pub fn is_stdlib_package(package: Option<&str>) -> bool {
    package == Some(STDLIB_PACKAGE)
}

/// Parsed stdlib protocols, built once from the generated file table.
struct StdlibProtocols {
    /// Keyed as [`first_wins_protocol_map`] keys a map: bare name and
    /// `stdlib@Name`.
    map: HashMap<EcoString, ProtocolDefinition>,
    /// Each protocol's source file, by bare name.
    sources: ProtocolSourceMap,
    /// Every protocol the baked files declare — provision-bearing or not — by
    /// bare name. Only the type checker's registry seeding reads this
    /// (BT-5338); `uses:` resolution and shadowing see `map` / `sources`,
    /// which stay provision-bearing only.
    all: HashMap<EcoString, ProtocolDefinition>,
}

fn stdlib_protocols() -> &'static StdlibProtocols {
    static PROTOCOLS: OnceLock<StdlibProtocols> = OnceLock::new();
    PROTOCOLS.get_or_init(|| {
        parse_protocol_files(
            crate::semantic_analysis::class_hierarchy::generated_stdlib_protocol_files(),
        )
    })
}

/// Parses `(path, text)` stdlib files, stamped as declared in
/// [`STDLIB_PACKAGE`]. Every protocol goes into `all` and `map`
/// (BT-5881: a requirements-only one such as `Printable` must resolve for
/// `uses:` too); only the provision-bearing ones go into `sources`.
fn parse_protocol_files(files: Vec<(&'static str, &'static str)>) -> StdlibProtocols {
    let mut defs = Vec::new();
    let mut all = HashMap::new();
    let mut sources = ProtocolSourceMap::new();
    for (path, text) in files {
        let (module, _diagnostics) =
            crate::source_analysis::parse(crate::source_analysis::lex_with_eof(text));
        for mut protocol in module.protocols {
            protocol.package = Some(STDLIB_PACKAGE.into());
            all.entry(protocol.name.name.clone())
                .or_insert_with(|| protocol.clone());
            // Source identity is only for line-mapping flattened provisions, so
            // only provision-bearing protocols have one. It also defines
            // `is_stdlib_protocol_name`, which a dependency's own
            // requirements-only namesake must stay clear of (BT-5338).
            if crate::semantic_analysis::trait_expansion::is_provision_bearing(&protocol) {
                sources.insert(
                    protocol.name.name.clone(),
                    ProtocolSource {
                        path: Some(path.into()),
                        text: text.into(),
                        package: Some(STDLIB_PACKAGE.into()),
                    },
                );
            }
            defs.push(protocol);
        }
    }
    StdlibProtocols {
        map: first_wins_protocol_map(defs),
        sources,
        all,
    }
}

/// The stdlib protocols keyed as [`first_wins_protocol_map`] keys a map, for
/// the resolver's last-tier fallback.
pub(crate) fn stdlib_protocol_map() -> &'static HashMap<EcoString, ProtocolDefinition> {
    &stdlib_protocols().map
}

/// Whether `name` (bare) names one of the stdlib's provision-bearing
/// protocols — a name a dependency's protocol never shadows
/// (`is_dependency_shadow`).
#[must_use]
pub fn is_stdlib_protocol_name(name: &str) -> bool {
    stdlib_protocols().sources.contains_key(name)
}

/// Names of every baked stdlib protocol (bare, provision-bearing or not), in a
/// stable order.
pub(crate) fn stdlib_protocol_names() -> &'static [EcoString] {
    static NAMES: OnceLock<Vec<EcoString>> = OnceLock::new();
    NAMES.get_or_init(|| {
        let mut names: Vec<EcoString> = stdlib_protocols().all.keys().cloned().collect();
        names.sort();
        names
    })
}

/// The definition of baked stdlib protocol `name` (bare), provision-bearing or
/// not, for seeding the type checker's registry (BT-5338). Bare names only: a
/// `stdlib@`-qualified name resolves through the `uses:`
/// resolver, so only provision-bearing protocols match it.
pub(crate) fn stdlib_protocol_definition(name: &str) -> Option<&'static ProtocolDefinition> {
    stdlib_protocols().all.get(name)
}

/// The source file of stdlib protocol `name`, if it is one.
#[must_use]
pub fn stdlib_protocol_source(name: &str) -> Option<&'static ProtocolSource> {
    stdlib_protocols().sources.get(name)
}

/// Stamps [`ProvisionOrigin::package`](crate::source_analysis::ProvisionOrigin::package)
/// on every provision diagnostic raised in a class whose `uses:` of that
/// protocol resolved to a protocol declared in another package — the stdlib's
/// own, or a dependency's (`uses`, from
/// [`trait_expansion::expand_module_with_resolved_uses`](crate::semantic_analysis::trait_expansion::expand_module_with_resolved_uses)),
/// so a reporter renders it against the file of the protocol that was
/// flattened and never against a same-named protocol of another package
/// (BT-3915, BT-3944).
pub fn stamp_provision_packages(
    diagnostics: &mut [Diagnostic],
    uses: &crate::semantic_analysis::trait_expansion::ResolvedUses,
) {
    if uses.is_empty() {
        return;
    }
    for diagnostic in diagnostics {
        let Some(origin) = diagnostic.provision.as_mut() else {
            continue;
        };
        let package = origin
            .users
            .iter()
            .find_map(|user| uses.get(&(user.clone(), origin.protocol.clone())));
        if let Some(package) = package {
            origin.package = Some(package.clone());
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every stdlib protocol, sorted by name.
    fn stdlib_protocol_defs() -> Vec<&'static ProtocolDefinition> {
        let mut defs: Vec<_> = stdlib_protocols()
            .map
            .iter()
            .filter(|(key, def)| **key == def.name.name)
            .map(|(_, def)| def)
            .collect();
        defs.sort_by(|a, b| a.name.name.cmp(&b.name.name));
        defs
    }

    #[test]
    fn carries_comparable_and_enumerable_from_the_stdlib_sources() {
        let names: Vec<&str> = stdlib_protocol_defs()
            .iter()
            .map(|p| p.name.name.as_str())
            .collect();
        assert!(names.contains(&"Comparable"), "{names:?}");
        assert!(names.contains(&"Enumerable"), "{names:?}");
        for def in stdlib_protocol_defs() {
            assert_eq!(def.package.as_deref(), Some(STDLIB_PACKAGE));
        }
        assert!(
            names.contains(&"Printable"),
            "requirements-only stdlib protocols resolve too (BT-5881): {names:?}"
        );
        let source = stdlib_protocol_source("Enumerable").expect("Enumerable source");
        assert_eq!(source.path.as_deref(), Some("stdlib/src/enumerable.bt"));
        assert!(source.text.contains("Protocol define: Enumerable(E)"));
    }

    /// The generated table names exactly the stdlib files that declare a
    /// provision-bearing protocol, so a new one in `stdlib/src/` cannot be
    /// silently missing from user compilation (and a removed one cannot
    /// linger) until `build-stdlib` regenerates the table.
    #[test]
    fn generated_table_matches_stdlib_sources() {
        let stdlib_src = beamtalk_workspace::cargo_workspace_root!().join("stdlib/src");
        let mut expected = Vec::new();
        for entry in std::fs::read_dir(&stdlib_src).expect("stdlib/src") {
            let path = entry.expect("dir entry").path();
            // `build_stdlib`'s `generate_protocol_files_section`
            // keys the generated table by file name, which is only unique
            // while `stdlib/src` is flat.
            assert!(
                !path.is_dir(),
                "stdlib/src must stay flat, found directory {}",
                path.display()
            );
            if path.extension().and_then(|e| e.to_str()) != Some("bt") {
                continue;
            }
            let text = std::fs::read_to_string(&path).expect("read stdlib source");
            let (module, _) =
                crate::source_analysis::parse(crate::source_analysis::lex_with_eof(&text));
            if !module.protocols.is_empty() {
                let name = path
                    .file_name()
                    .and_then(|n| n.to_str())
                    .expect("file name");
                expected.push(format!("stdlib/src/{name}"));
            }
        }
        expected.sort();
        let generated: Vec<String> =
            crate::semantic_analysis::class_hierarchy::generated_stdlib_protocol_files()
                .into_iter()
                .map(|(path, _)| path.to_string())
                .collect();
        assert_eq!(
            generated, expected,
            "generated_stdlib_protocol_files() is stale — run `just build` (build-stdlib) to \
             regenerate generated_builtins.rs"
        );
    }

    #[test]
    fn stamps_only_provisions_of_resolved_uses() {
        let span = crate::source_analysis::Span::default();
        let mut diagnostics = vec![
            Diagnostic::warning("in stdlib provision", span)
                .with_provision_origin("Comparable", "Rank"),
            Diagnostic::warning("in user provision", span)
                .with_provision_origin("Comparable", "Other"),
        ];
        let uses = [(("Rank".into(), "Comparable".into()), STDLIB_PACKAGE.into())]
            .into_iter()
            .collect();
        stamp_provision_packages(&mut diagnostics, &uses);
        assert_eq!(
            diagnostics[0]
                .provision
                .as_ref()
                .and_then(|o| o.package.as_deref()),
            Some(STDLIB_PACKAGE)
        );
        assert_eq!(
            diagnostics[1]
                .provision
                .as_ref()
                .and_then(|o| o.package.as_deref()),
            None
        );
    }
}
