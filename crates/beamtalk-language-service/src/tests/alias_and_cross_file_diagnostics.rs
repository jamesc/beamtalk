// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Type-alias visibility in the project-wide registry (completions,
//! go-to-definition, find-references, hover) and cross-file diagnostics
//! resolution (classes, protocols, extensions, severity overrides, stdlib
//! shadowing).

use super::common::*;

// -----------------------------------------------------------------------
// ADR 0108 Phase 8: completions, goto-definition, find-
// references, and hover for type aliases via `SimpleLanguageService`
// -----------------------------------------------------------------------

#[test]
fn alias_visible_in_project_wide_registry_after_update_file() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("aliases.bt");
    service.update_file(
        file.clone(),
        "type RestartStrategy = #temporary | #transient | #permanent\n".to_string(),
    );

    assert!(
        service
            .project_index
            .alias_registry()
            .has_alias("RestartStrategy"),
        "alias should be tracked in the project-wide registry after update_file"
    );
}

#[test]
fn alias_removed_from_registry_when_file_removed() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("aliases.bt");
    service.update_file(
        file.clone(),
        "type RestartStrategy = #temporary | #transient | #permanent\n".to_string(),
    );
    assert!(
        service
            .project_index
            .alias_registry()
            .has_alias("RestartStrategy")
    );

    service.remove_file(&file);
    assert!(
        !service
            .project_index
            .alias_registry()
            .has_alias("RestartStrategy"),
        "alias should be dropped from the project-wide registry when its file is removed"
    );
}

#[test]
fn completions_include_alias_name_cross_file() {
    let mut service = SimpleLanguageService::new();
    let file_a = Utf8PathBuf::from("aliases.bt");
    let file_b = Utf8PathBuf::from("supervisor.bt");
    service.update_file(
        file_a,
        "type RestartStrategy = #temporary | #transient | #permanent\n".to_string(),
    );
    service.update_file(
        file_b.clone(),
        "Object subclass: Supervisor\n  restart: policy :: \n".to_string(),
    );

    let completions = service.completions(&file_b, Position::new(1, 20));
    assert!(
        completions.iter().any(|c| c.label == "RestartStrategy"),
        "Expected cross-file alias name in completions, got: {:?}",
        completions.iter().map(|c| &c.label).collect::<Vec<_>>()
    );
}

#[test]
fn goto_definition_alias_from_annotation_site_cross_file() {
    let mut service = SimpleLanguageService::new();
    let file_a = Utf8PathBuf::from("aliases.bt");
    let file_b = Utf8PathBuf::from("supervisor.bt");
    service.update_file(
        file_a.clone(),
        "type RestartStrategy = #temporary | #transient | #permanent\n".to_string(),
    );
    service.update_file(
        file_b.clone(),
        "Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n".to_string(),
    );

    // "  restart: policy :: RestartStrategy =>" — "RestartStrategy" starts at column 21.
    let def = service.goto_definition(&file_b, Position::new(1, 25));
    let loc = def.expect("goto-def should navigate to the alias declaration");
    assert_eq!(loc.file, file_a);
    assert_eq!(loc.span.start(), 5); // "type " is 5 chars.
}

#[test]
fn find_references_alias_from_definition_site_cross_file() {
    let mut service = SimpleLanguageService::new();
    let file_a = Utf8PathBuf::from("aliases.bt");
    let file_b = Utf8PathBuf::from("supervisor.bt");
    service.update_file(
        file_a.clone(),
        "type RestartStrategy = #temporary | #transient | #permanent\n".to_string(),
    );
    service.update_file(
        file_b.clone(),
        "Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n".to_string(),
    );

    // Cursor on the alias declaration name in file_a, col 10.
    let refs = service.find_references(&file_a, Position::new(0, 10));
    assert_eq!(
        refs.len(),
        2,
        "expected 2 refs (decl + annotation site), got {refs:?}"
    );
    assert!(refs.iter().any(|r| r.file == file_a));
    assert!(refs.iter().any(|r| r.file == file_b));
}

#[test]
fn hover_resolves_alias_through_project_wide_registry() {
    // Regression guard for the `hover()` call site: it must thread the
    // project-wide `AliasRegistry` (not `None`) so a cross-file
    // alias-typed reference resolves to `AliasName (expansion)`.
    let mut service = SimpleLanguageService::new();
    let file_a = Utf8PathBuf::from("aliases.bt");
    let file_b = Utf8PathBuf::from("supervisor.bt");
    service.update_file(
        file_a,
        "type RestartStrategy = #temporary | #transient | #permanent\n".to_string(),
    );
    service.update_file(
        file_b.clone(),
        "Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n".to_string(),
    );

    // Hover on the final `policy` (the alias-typed parameter's use,
    // mirroring `hover_provider`'s flagship test) — line 1, column 40:
    // "  restart: policy :: RestartStrategy => policy".
    let hover = service.hover(&file_b, Position::new(1, 40));
    let hover = hover.expect("should get hover for the alias-typed parameter reference");
    assert!(
        hover
            .contents
            .contains("RestartStrategy (#temporary | #transient | #permanent)"),
        "Expected `AliasName (expansion)` via the project-wide registry, got: {}",
        hover.contents
    );
}

#[test]
fn alias_name_at_identifies_alias_and_rejects_class_name() {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("mixed.bt");
    service.update_file(
        file.clone(),
        "type RestartStrategy = #temporary | #transient | #permanent\n\nObject subclass: Foo\n  bar => 1\n"
            .to_string(),
    );

    assert_eq!(
        service.alias_name_at(&file, Position::new(0, 10)),
        Some(EcoString::from("RestartStrategy"))
    );
    assert_eq!(service.alias_name_at(&file, Position::new(2, 20)), None);
}

/// A cursor on `Foo` in `policy :: Foo` (parameter-annotation
/// position) must be recognized as an unresolved type reference even
/// though the file declaring `type Foo = ...` is deliberately never
/// passed to `update_file` here — this simulates workspace preload not
/// having reached that file yet (or the preload budget exhausting
/// first). `alias_name_at` alone misses this case because it requires
/// the alias to already be registered in the project-wide index.
#[test]
fn unresolved_type_reference_at_detects_annotation_position_before_declaring_file_indexed() {
    let mut service = SimpleLanguageService::new();
    let file_b = Utf8PathBuf::from("supervisor.bt");
    service.update_file(
        file_b.clone(),
        "Object subclass: Supervisor\n  restart: policy :: Foo => policy\n".to_string(),
    );

    assert!(
        !service.is_project_complete(),
        "preload hasn't run in this test; project_complete defaults to false"
    );
    // "  restart: policy :: Foo => policy" — `Foo` occupies columns 21-23.
    assert_eq!(
        service.unresolved_type_reference_at(&file_b, Position::new(1, 22)),
        Some(EcoString::from("Foo")),
        "cursor on `Foo` in annotation position must be flagged as an \
         unresolved type reference even though no file declares it yet"
    );
    assert_eq!(
        service.alias_name_at(&file_b, Position::new(1, 22)),
        None,
        "alias_name_at only recognizes already-registered aliases"
    );

    // find_references must route through the class-aware walker (which
    // matches by name text, not registry membership) instead of
    // silently falling through to the identifier-only fallback, which
    // never looks at type annotations and would return nothing here.
    let refs = service.find_references(&file_b, Position::new(1, 22));
    assert_eq!(
        refs.len(),
        1,
        "expected the annotation-site reference itself, got {refs:?}"
    );
}

/// `has_incomplete_reference_coverage_at` must agree with the
/// two checks it combines (`alias_name_at` for an already-resolved
/// alias, `unresolved_type_reference_at` for a not-yet-indexed one) —
/// it's a single-AST-walk optimization, not a behavior change.
#[test]
fn has_incomplete_reference_coverage_at_matches_split_checks() {
    let mut service = SimpleLanguageService::new();
    let file_a = Utf8PathBuf::from("aliases.bt");
    let file_b = Utf8PathBuf::from("supervisor.bt");
    service.update_file(
        file_a,
        "type RestartStrategy = #temporary | #transient | #permanent\n".to_string(),
    );
    service.update_file(
        file_b.clone(),
        "Object subclass: Supervisor\n  restart: policy :: RestartStrategy => policy\n".to_string(),
    );

    // Resolved alias reference (RestartStrategy is indexed via file_a).
    assert!(service.has_incomplete_reference_coverage_at(&file_b, Position::new(1, 22)));

    // Unresolved type-reference position (Foo, at columns 19-21, is
    // never declared anywhere).
    let file_c = Utf8PathBuf::from("unresolved.bt");
    service.update_file(
        file_c.clone(),
        "Object subclass: Widget\n  render: shape :: Foo => shape\n".to_string(),
    );
    assert!(service.has_incomplete_reference_coverage_at(&file_c, Position::new(1, 20)));

    // Method selector (bar, at columns 2-4): neither check fires — method
    // headers are not walked by find_identifier_at_position.
    let file_d = Utf8PathBuf::from("plain.bt");
    service.update_file(
        file_d.clone(),
        "Object subclass: Plain\n  bar => 1\n".to_string(),
    );
    assert!(!service.has_incomplete_reference_coverage_at(&file_d, Position::new(1, 3)));
}

/// `SimpleLanguageService::diagnostics` must hand off the
/// cross-file class set from the `ProjectIndex` to the unified diagnostic
/// pipeline, so that a file referencing a class defined elsewhere does
/// not produce a spurious `UnresolvedClass` diagnostic.
#[test]
fn diagnostics_resolve_cross_file_class_via_project_index() {
    use beamtalk_core::source_analysis::DiagnosticCategory;

    let mut service = SimpleLanguageService::new();
    let src_file = Utf8PathBuf::from("src/Foo.bt");
    let test_file = Utf8PathBuf::from("test/FooTest.bt");

    service.update_file(
        src_file.clone(),
        "Object subclass: Foo\n  class demo => 42\n".to_string(),
    );
    service.update_file(
        test_file.clone(),
        "Object subclass: FooTest\n  class run =>\n    Foo demo\n".to_string(),
    );

    let diags = service.diagnostics(&test_file);
    let unresolved: Vec<_> = diags
        .iter()
        .filter(|d| d.category == Some(DiagnosticCategory::UnresolvedClass))
        .collect();
    assert!(
        unresolved.is_empty(),
        "cross-file class `Foo` should resolve via ProjectIndex, got: {unresolved:?}"
    );
}

/// `ProjectIndex::cross_file_alias_infos_for` must stamp every alias
/// with its `package` and thread `current_package` to
/// `AliasRegistry::add_pre_loaded`'s seeding-boundary exclusion, so a
/// dependency's `internal type Foo = ...` (indexed from
/// `_build/deps/<name>/src/`, mirroring `beamtalk-lsp`'s filesystem-driven
/// dependency preload) stays invisible (and not go-to-definition-navigable)
/// from every other indexed file, honoring ADR 0108's `internal`
/// modifier on this surface. A dependency's *public* alias must still
/// resolve — this mirrors `beamtalk-cli`'s
/// `lint_resolves_dependency_protocol_and_public_alias_but_not_internal_alias`.
///
/// Uses `goto_definition` (rather than a diagnostic) as the resolution
/// signal: an annotation naming an alias absent from the project-wide
/// `AliasRegistry` doesn't necessarily produce a diagnostic at all
/// (`check_annotation_for_unresolved_alias` only warns when there's a
/// near-miss *suggestion* — see its doc), whereas `goto_definition`
/// navigating to the alias's declaration is an unambiguous "this name
/// resolved" signal, exactly like
/// `goto_definition_alias_from_annotation_site_cross_file` above uses
/// for the same-project case.
#[test]
fn goto_definition_excludes_dependency_internal_alias_but_resolves_public_one() {
    let mut service = SimpleLanguageService::new();
    let dep_file = Utf8PathBuf::from("_build/deps/http/src/Types.bt");
    let consumer_file = Utf8PathBuf::from("src/Client.bt");

    service.update_file(
        dep_file.clone(),
        "internal type Secret = String\ntype PublicId = Integer\n".to_string(),
    );
    service.update_file(
        consumer_file.clone(),
        "Object subclass: Client\n  useSecret: s :: Secret => s\n  useId: i :: PublicId => i\n"
            .to_string(),
    );

    // "  useSecret: s :: Secret => s" — the annotation's "Secret" starts
    // at column 18.
    let secret_def = service.goto_definition(&consumer_file, Position::new(1, 20));
    assert!(
        secret_def.is_none(),
        "a dependency's internal alias must not resolve (navigate) from a \
         consumer file, got: {secret_def:?}"
    );

    // "  useId: i :: PublicId => i" — the annotation's "PublicId" starts
    // at column 14.
    let public_def = service.goto_definition(&consumer_file, Position::new(2, 18));
    let loc = public_def
        .expect("a dependency's public alias must still resolve (navigate) from a consumer file");
    assert_eq!(loc.file, dep_file);
}

/// A protocol declared in a different project file must be visible to LSP
/// diagnostics, so a `uses:` line naming it does not produce a false
/// "unknown protocol" error, matching `beamtalk build`/`beamtalk lint`.
/// Mirrors `diagnostics_resolve_cross_file_class_via_project_index`, but
/// for protocols.
#[test]
fn diagnostics_resolve_cross_file_protocol_via_project_index() {
    let mut service = SimpleLanguageService::new();
    let base_file = Utf8PathBuf::from("src/Base.bt");
    let user_file = Utf8PathBuf::from("src/Widget.bt");

    service.update_file(
        base_file,
        "Protocol define: BaseProto\n  base -> Boolean\n  ping -> Boolean => true\n".to_string(),
    );
    service.update_file(
        user_file.clone(),
        "Object subclass: Widget\n  uses: BaseProto\n  base => true\n".to_string(),
    );

    let diags = service.diagnostics(&user_file);
    let unknown_protocol: Vec<_> = diags
        .iter()
        .filter(|d| d.message.contains("unknown protocol"))
        .collect();
    assert!(
        unknown_protocol.is_empty(),
        "cross-file protocol `BaseProto` should resolve via ProjectIndex, got: {unknown_protocol:?}"
    );
}

/// BT-5881: a requirements-only protocol (no provided methods) declared in
/// another project file resolves for `uses:`, as it does for `beamtalk build`.
#[test]
fn diagnostics_resolve_cross_file_requirements_only_protocol_bt_5881() {
    let mut service = SimpleLanguageService::new();
    let proto_file = Utf8PathBuf::from("src/Greeter.bt");
    let user_file = Utf8PathBuf::from("src/Animal.bt");
    service.update_file(
        proto_file,
        "Protocol define: Greeter\n  greet -> String\n".to_string(),
    );
    service.update_file(
        user_file.clone(),
        "Object subclass: Animal\n  uses: Greeter\n\n  greet -> String => \"...\"\n".to_string(),
    );
    let diags = service.diagnostics(&user_file);
    assert!(
        !diags.iter().any(|d| d.message.contains("unknown protocol")),
        "requirements-only cross-file protocol must resolve, got: {diags:?}"
    );
}

/// Negative control for the two tests around it: with no declaring file,
/// the same `uses:` line does report an unknown protocol.
#[test]
fn diagnostics_report_unknown_protocol_when_no_file_declares_it() {
    let mut service = SimpleLanguageService::new();
    let user_file = Utf8PathBuf::from("src/Widget.bt");
    service.update_file(
        user_file.clone(),
        "Object subclass: Widget\n  uses: BaseProto\n  base => true\n".to_string(),
    );
    let diags = service.diagnostics(&user_file);
    assert!(
        diags.iter().any(|d| d.message.contains("unknown protocol")),
        "expected an unknown-protocol diagnostic, got: {diags:?}"
    );
}

/// A protocol exported by an indexed path dependency (under
/// `_build/deps/<name>/src/`, mirroring how the alias-resolution path
/// already covers dependency files) must resolve in a consumer file —
/// parity with `beamtalk-cli`'s dependency-side test for the same wiring.
#[test]
fn diagnostics_resolve_dependency_protocol_via_project_index() {
    let mut service = SimpleLanguageService::new();
    let dep_file = Utf8PathBuf::from("_build/deps/http/src/Base.bt");
    let consumer_file = Utf8PathBuf::from("src/Widget.bt");

    service.update_file(
        dep_file,
        "Protocol define: BaseProto\n  base -> Boolean\n  ping -> Boolean => true\n".to_string(),
    );
    service.update_file(
        consumer_file.clone(),
        "Object subclass: Widget\n  uses: BaseProto\n  base => true\n".to_string(),
    );

    let diags = service.diagnostics(&consumer_file);
    let unknown_protocol: Vec<_> = diags
        .iter()
        .filter(|d| d.message.contains("unknown protocol"))
        .collect();
    assert!(
        unknown_protocol.is_empty(),
        "a dependency-exported protocol should resolve via ProjectIndex, got: {unknown_protocol:?}"
    );
}

/// A same-project file's `internal type Foo = ...` must
/// stay visible to every *other* same-project file (ADR 0108: internal
/// aliases are usable throughout their declaring package, not just their
/// declaring file) — only a *different* package's internal alias should
/// ever be excluded. Both files here are stamped with the same
/// same-project marker (`ProjectIndex`'s `CURRENT_PROJECT_PACKAGE_MARKER`),
/// so this must not regress into over-exclusion.
#[test]
fn goto_definition_resolves_same_project_internal_alias_cross_file() {
    let mut service = SimpleLanguageService::new();
    let alias_file = Utf8PathBuf::from("src/Types.bt");
    let consumer_file = Utf8PathBuf::from("src/Client.bt");

    service.update_file(
        alias_file.clone(),
        "internal type Secret = String\n".to_string(),
    );
    service.update_file(
        consumer_file.clone(),
        "Object subclass: Client\n  useSecret: s :: Secret => s\n".to_string(),
    );

    // "  useSecret: s :: Secret => s" — the annotation's "Secret" starts
    // at column 18.
    let def = service.goto_definition(&consumer_file, Position::new(1, 20));
    let loc = def.expect("a same-project internal alias should resolve (navigate) cross-file");
    assert_eq!(loc.file, alias_file);
}

/// ADR 0100 Rule 3 surface parity: `SimpleLanguageService`
/// must apply the `[diagnostics]` table set via `set_diagnostics_overrides`
/// exactly like `beamtalk build` does — a `dnu = "error"` override
/// promotes the default `Hint` on an unresolved selector to `Error`.
#[test]
fn diagnostics_applies_severity_overrides() {
    use beamtalk_core::compilation::diagnostics_policy::{
        DiagnosticSeverityOverride, DiagnosticsTable,
    };
    use beamtalk_core::source_analysis::{DiagnosticCategory, Severity};

    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("src/Dnu.bt");
    service.update_file(file.clone(), "\"hello\" frobnicate".to_string());

    // Baseline: no overrides set, Rule 1 default is Hint.
    let baseline = service.diagnostics(&file);
    assert!(
        baseline
            .iter()
            .any(|d| d.category == Some(DiagnosticCategory::Dnu) && d.severity == Severity::Hint),
        "expected a Dnu Hint before any override: {baseline:?}"
    );

    let mut table = DiagnosticsTable::new();
    table.insert(DiagnosticCategory::Dnu, DiagnosticSeverityOverride::Error);
    service.set_diagnostics_overrides(table);

    let overridden = service.diagnostics(&file);
    assert!(
        overridden
            .iter()
            .any(|d| d.category == Some(DiagnosticCategory::Dnu) && d.severity == Severity::Error),
        "dnu = \"error\" override must promote the Dnu diagnostic to Error: {overridden:?}"
    );
}

/// Opening a stdlib source file must not emit "conflicts with
/// stdlib class" diagnostics for every class the file defines. The
/// language service now sets `stdlib_mode = true` for files tracked as
/// stdlib in the `ProjectIndex`.
#[test]
fn diagnostics_skip_stdlib_shadowing_for_stdlib_files() {
    use crate::project_index::ProjectIndex;

    // Pre-index a stdlib file defining `Counter`.
    let stdlib_path = Utf8PathBuf::from("stdlib/src/Counter.bt");
    let stdlib_source = "Object subclass: Counter\n  class zero => 0\n".to_string();
    let (index, _) = ProjectIndex::with_stdlib(&[(stdlib_path.clone(), stdlib_source.clone())]);

    let mut service = SimpleLanguageService::with_project_index(index);
    // Re-register through update_file so `files` has an entry for it.
    service.update_file(stdlib_path.clone(), stdlib_source);

    let diags = service.diagnostics(&stdlib_path);
    let shadowing: Vec<_> = diags
        .iter()
        .filter(|d| d.message.contains("conflicts with a stdlib class"))
        .collect();
    assert!(
        shadowing.is_empty(),
        "stdlib files should not emit stdlib-shadowing diagnostics, got: {shadowing:?}"
    );
}

/// BT-4721: a same-file extension is folded into its class, so another file
/// sees it as an ordinary method, and a duplicate or a native-actor
/// instance-side extension is reported in the editor like `beamtalk build`.
#[test]
fn same_file_extension_is_a_class_method_and_errors_surface() {
    let mut service = SimpleLanguageService::new();
    let host = Utf8PathBuf::from("src/Host.bt");
    let user = Utf8PathBuf::from("src/UseHost.bt");
    service.update_file(
        host.clone(),
        "Value subclass: Host\n  field: x :: Integer = 0\n\nHost >> extra => self.x\n".to_string(),
    );
    service.update_file(
        user.clone(),
        "Object subclass: UseHost\n  class demo => (Host x: 1) extra\n".to_string(),
    );
    let dnu: Vec<_> = service
        .diagnostics(&user)
        .into_iter()
        .filter(|d| d.message.contains("extra"))
        .collect();
    assert!(dnu.is_empty(), "folded extension should resolve: {dnu:?}");

    let dup = Utf8PathBuf::from("src/Dup.bt");
    service.update_file(
        dup.clone(),
        "Object subclass: Dup\n  foo => 1\n\nDup >> foo => 2\n".to_string(),
    );
    assert!(
        service
            .diagnostics(&dup)
            .iter()
            .any(|d| d.message.contains("Duplicate method `foo`")),
        "duplicate same-file definition must be an error in the editor"
    );

    let native = Utf8PathBuf::from("src/Svc.bt");
    service.update_file(
        native.clone(),
        "Actor subclass: Svc native: svc_backing\n  ping => self delegate\n\nSvc >> extra => 1\n"
            .to_string(),
    );
    assert!(
        service
            .diagnostics(&native)
            .iter()
            .any(|d| d.message.contains("native actor")),
        "instance-side extension on a native actor must be an error in the editor"
    );
}

// -----------------------------------------------------------------------
// BT-4778: a dependency's `internal type` aliases are expanded in the
// signatures the LSP indexes, as the CLI does (BT-4615 / BT-4707).
// -----------------------------------------------------------------------

const VAULT_SRC: &str = "Object subclass: Vault\n  fetch: n :: Integer -> Secret => \"x\"\n";
const CLIENT_SRC: &str = "Object subclass: Client\n  run: v :: Vault -> Integer => v fetch: 1\n";

fn mismatch_diags(service: &SimpleLanguageService, file: &Utf8PathBuf) -> Vec<String> {
    service
        .diagnostics(file)
        .into_iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("String") && m.contains("Integer"))
        .collect()
}

/// A dependency's public method returns its own `internal type Secret =
/// String`. The consumer's alias scope never sees `Secret`, so unless the
/// index expands it, the consumer type-checks against an unknown nominal
/// type and the `String`/`Integer` mismatch goes unreported.
#[test]
fn diagnostics_expand_dependency_internal_alias_in_method_signature() {
    let consumer_file = Utf8PathBuf::from("src/Client.bt");
    let mut service = SimpleLanguageService::new();
    service.update_file(
        Utf8PathBuf::from("_build/deps/vault/src/Vault.bt"),
        format!("internal type Secret = String\n{VAULT_SRC}"),
    );
    service.update_file(consumer_file.clone(), CLIENT_SRC.to_string());
    assert!(
        !mismatch_diags(&service, &consumer_file).is_empty(),
        "expanded alias should surface the String/Integer return mismatch"
    );
}

/// Negative control: without the dependency's `internal type` declaration the
/// return type stays unknown and no mismatch is reported, proving the
/// expansion (not something else) produces the diagnostic above.
#[test]
fn no_mismatch_when_dependency_alias_is_not_declared() {
    let consumer_file = Utf8PathBuf::from("src/Client.bt");
    let mut service = SimpleLanguageService::new();
    service.update_file(
        Utf8PathBuf::from("_build/deps/vault/src/Vault.bt"),
        VAULT_SRC.to_string(),
    );
    service.update_file(consumer_file.clone(), CLIENT_SRC.to_string());
    assert!(mismatch_diags(&service, &consumer_file).is_empty());
}

/// `internal` is package-private: the alias lives in one dependency file and
/// is used in another, indexed in either order.
#[test]
fn diagnostics_expand_dependency_alias_declared_in_sibling_file() {
    let types = Utf8PathBuf::from("_build/deps/vault/src/Types.bt");
    let vault = Utf8PathBuf::from("_build/deps/vault/src/Vault.bt");
    let consumer_file = Utf8PathBuf::from("src/Client.bt");
    for alias_first in [true, false] {
        let mut service = SimpleLanguageService::new();
        let types_src = "internal type Secret = String\n".to_string();
        if alias_first {
            service.update_file(types.clone(), types_src);
            service.update_file(vault.clone(), VAULT_SRC.to_string());
        } else {
            service.update_file(vault.clone(), VAULT_SRC.to_string());
            service.update_file(types.clone(), types_src);
        }
        service.update_file(consumer_file.clone(), CLIENT_SRC.to_string());
        assert!(
            !mismatch_diags(&service, &consumer_file).is_empty(),
            "alias declared in a sibling dependency file must expand (alias_first={alias_first})"
        );
    }
}

/// Removing the file that declares a dependency's `internal` alias must
/// re-index its siblings, so they stop exporting the stale expansion.
#[test]
fn removing_dependency_alias_file_drops_sibling_expansion() {
    let types = Utf8PathBuf::from("_build/deps/vault/src/Types.bt");
    let consumer_file = Utf8PathBuf::from("src/Client.bt");
    let mut service = SimpleLanguageService::new();
    service.update_file(types.clone(), "internal type Secret = String\n".to_string());
    service.update_file(
        Utf8PathBuf::from("_build/deps/vault/src/Vault.bt"),
        VAULT_SRC.to_string(),
    );
    service.update_file(consumer_file.clone(), CLIENT_SRC.to_string());
    assert!(!mismatch_diags(&service, &consumer_file).is_empty());

    service.remove_file(&types);
    assert!(mismatch_diags(&service, &consumer_file).is_empty());
}

/// An alias whose body changes re-expands the siblings.
#[test]
fn changing_dependency_alias_body_reexpands_sibling() {
    let types = Utf8PathBuf::from("_build/deps/vault/src/Types.bt");
    let consumer_file = Utf8PathBuf::from("src/Client.bt");
    let mut service = SimpleLanguageService::new();
    service.update_file(types.clone(), "internal type Secret = String\n".to_string());
    service.update_file(
        Utf8PathBuf::from("_build/deps/vault/src/Vault.bt"),
        VAULT_SRC.to_string(),
    );
    service.update_file(consumer_file.clone(), CLIENT_SRC.to_string());
    assert!(!mismatch_diags(&service, &consumer_file).is_empty());

    // `Integer` return matches the consumer's `Integer`: no mismatch left.
    service.update_file(types, "internal type Secret = Integer\n".to_string());
    assert!(mismatch_diags(&service, &consumer_file).is_empty());
}

/// Moving an alias declaration (a line inserted above it) leaves its
/// expansion unchanged, so it is not an alias change.
#[test]
fn moving_dependency_alias_is_not_an_alias_change() {
    let types = Utf8PathBuf::from("_build/deps/vault/src/Types.bt");
    let mut service = SimpleLanguageService::new();
    service.update_file(types.clone(), "internal type Secret = String\n".to_string());
    let before = service.project_index.internal_aliases_of(&types);
    service.update_file(
        types.clone(),
        "\n\ninternal type Secret = String\n".to_string(),
    );
    assert_eq!(before, service.project_index.internal_aliases_of(&types));
    assert!(!before.is_empty());
}

/// ADR 0164: giving a dependency's internal alias parameters changes what
/// a sibling's `Secret(Integer)` means even though the alias body's text is
/// unchanged: without parameters it is an opaque generic class, with them it
/// is the alias (`String`). It must count as an alias change, so the
/// sibling's exported signature is re-expanded and the consumer sees the
/// `String`/`Integer` mismatch.
#[test]
fn adding_dependency_alias_parameters_reexpands_sibling() {
    let types = Utf8PathBuf::from("_build/deps/vault/src/Types.bt");
    let vault = Utf8PathBuf::from("_build/deps/vault/src/Vault.bt");
    let consumer_file = Utf8PathBuf::from("src/Client.bt");
    let vault_src = "Object subclass: Vault\n  fetch: n :: Integer -> Secret(Integer) => \"x\"\n";
    let mut service = SimpleLanguageService::new();
    service.update_file(types.clone(), "internal type Secret = String\n".to_string());
    service.update_file(vault, vault_src.to_string());
    service.update_file(consumer_file.clone(), CLIENT_SRC.to_string());
    assert!(mismatch_diags(&service, &consumer_file).is_empty());
    let before = service.project_index.internal_aliases_of(&types);

    service.update_file(
        types.clone(),
        "internal type Secret(T) = String\n".to_string(),
    );
    assert_ne!(before, service.project_index.internal_aliases_of(&types));
    assert!(
        !mismatch_diags(&service, &consumer_file).is_empty(),
        "the sibling's `Secret(Integer)` must re-expand to `String`"
    );
}

/// A workspace preload indexes the files as a batch ([`SimpleLanguageService::update_files`]):
/// the result matches indexing them one at a time, whatever the order.
#[test]
fn batch_indexing_expands_dependency_aliases_in_any_order() {
    let types = Utf8PathBuf::from("_build/deps/vault/src/Types.bt");
    let vault = Utf8PathBuf::from("_build/deps/vault/src/Vault.bt");
    let consumer_file = Utf8PathBuf::from("src/Client.bt");
    for alias_first in [true, false] {
        let mut batch = vec![
            (types.clone(), "internal type Secret = String\n".to_string()),
            (vault.clone(), VAULT_SRC.to_string()),
        ];
        if !alias_first {
            batch.reverse();
        }
        batch.push((consumer_file.clone(), CLIENT_SRC.to_string()));
        let mut service = SimpleLanguageService::new();
        service.update_files(batch);
        assert!(
            !mismatch_diags(&service, &consumer_file).is_empty(),
            "batch-indexed alias must expand (alias_first={alias_first})"
        );
    }
}

// -----------------------------------------------------------------------
// ADR 0070 Phase 2 (BT-4928): `pkg@Class` qualifier validation in the LSP
// -----------------------------------------------------------------------

fn unknown_package_messages(service: &SimpleLanguageService, file: &Utf8PathBuf) -> Vec<String> {
    service
        .diagnostics(file)
        .into_iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("Unknown package"))
        .collect()
}

const QUALIFIED_REF_SOURCE: &str = "Object subclass: Foo\n  make => xml@Parser new\n";

#[test]
fn undeclared_package_qualifier_is_reported_under_a_registered_root() {
    let mut service = SimpleLanguageService::new();
    let root = Utf8PathBuf::from("proj");
    let file = root.join("src").join("Foo.bt");
    service.set_root_qualifier_packages(vec![(
        root,
        beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), ["json"]),
    )]);
    service.update_file(file.clone(), QUALIFIED_REF_SOURCE.to_string());

    let messages = unknown_package_messages(&service, &file);
    assert_eq!(messages.len(), 1, "got: {messages:?}");
    assert!(
        messages[0].contains("Unknown package 'xml' in qualified reference"),
        "got: {messages:?}"
    );
}

#[test]
fn declared_package_qualifier_is_not_reported() {
    let mut service = SimpleLanguageService::new();
    let root = Utf8PathBuf::from("proj");
    let file = root.join("src").join("Foo.bt");
    service.set_root_qualifier_packages(vec![(
        root,
        beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), ["xml"]),
    )]);
    service.update_file(file.clone(), QUALIFIED_REF_SOURCE.to_string());

    assert!(unknown_package_messages(&service, &file).is_empty());
}

#[test]
fn package_qualifier_is_not_checked_without_a_package_set() {
    // No manifest / unreadable manifest: no set registered, so no check -
    // both for a file under no root and for a service never given a set.
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("proj").join("src").join("Foo.bt");
    service.update_file(file.clone(), QUALIFIED_REF_SOURCE.to_string());
    assert!(unknown_package_messages(&service, &file).is_empty());

    service.set_root_qualifier_packages(vec![(
        Utf8PathBuf::from("other"),
        beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), []),
    )]);
    assert!(unknown_package_messages(&service, &file).is_empty());
}

#[test]
fn package_qualifier_uses_the_most_specific_root_set() {
    let mut service = SimpleLanguageService::new();
    let outer = Utf8PathBuf::from("proj");
    let inner = outer.join("deps").join("xmlpkg");
    let file = inner.join("src").join("Foo.bt");
    service.set_root_qualifier_packages(vec![
        (
            outer,
            beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), []),
        ),
        (
            inner,
            beamtalk_core::semantic_analysis::known_qualifier_packages(Some("xmlpkg"), ["xml"]),
        ),
    ]);
    service.update_file(file.clone(), QUALIFIED_REF_SOURCE.to_string());

    assert!(unknown_package_messages(&service, &file).is_empty());
}

#[test]
fn unregistered_dependency_checkout_is_not_checked_against_the_consumer_set() {
    let mut service = SimpleLanguageService::new();
    let root = Utf8PathBuf::from("proj");
    let stale = root
        .join("_build")
        .join("deps")
        .join("removed")
        .join("src")
        .join("Foo.bt");
    service.set_root_qualifier_packages(vec![(
        root,
        beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), []),
    )]);
    service.update_file(stale.clone(), QUALIFIED_REF_SOURCE.to_string());

    assert!(unknown_package_messages(&service, &stale).is_empty());
}

#[test]
fn registered_dependency_checkout_uses_its_own_set() {
    let mut service = SimpleLanguageService::new();
    let root = Utf8PathBuf::from("proj");
    let dep_root = root.join("_build").join("deps").join("xmlpkg");
    let file = dep_root.join("src").join("Foo.bt");
    service.set_root_qualifier_packages(vec![
        (
            root,
            beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), []),
        ),
        (
            dep_root,
            beamtalk_core::semantic_analysis::known_qualifier_packages(Some("xmlpkg"), []),
        ),
    ]);
    service.update_file(file.clone(), QUALIFIED_REF_SOURCE.to_string());

    assert_eq!(unknown_package_messages(&service, &file).len(), 1);
}

/// The unresolved-class messages of a one-file project that names `Gone`,
/// with `package_roots` registered and the preload complete.
fn unknown_class_messages(package_roots: Vec<(Utf8PathBuf, bool)>) -> Vec<String> {
    unknown_class_messages_beside(package_roots, &[], true)
}

/// [`unknown_class_messages`] for a project that also has `other_files`.
fn unknown_class_messages_beside(
    package_roots: Vec<(Utf8PathBuf, bool)>,
    other_files: &[(&str, &str)],
    preloaded: bool,
) -> Vec<String> {
    let mut service = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("proj").join("src").join("foo.bt");
    service.set_package_roots(package_roots);
    service.set_project_complete(preloaded);
    for (name, source) in other_files {
        service.update_file(file.with_file_name(name), (*source).into());
    }
    service.update_file(
        file.clone(),
        "Object subclass: Foo\n  make => Gone new\n".into(),
    );
    service
        .diagnostics(&file)
        .into_iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("No class is called"))
        .collect()
}

#[test]
fn a_one_class_package_reports_an_unknown_class() {
    let messages = unknown_class_messages(vec![(Utf8PathBuf::from("proj"), true)]);
    assert_eq!(messages.len(), 1, "got: {messages:?}");
}

/// BT-7014: other classes in view do not make up for the part that is missing.
#[test]
fn a_package_with_a_missing_part_reports_no_unknown_class() {
    let others = [("bar.bt", "Object subclass: Bar\n")];
    for (all_dependencies, preloaded, expected) in
        [(true, true, 1), (false, true, 0), (true, false, 0)]
    {
        let roots = vec![(Utf8PathBuf::from("proj"), all_dependencies)];
        let messages = unknown_class_messages_beside(roots, &others, preloaded);
        assert_eq!(
            messages.len(),
            expected,
            "{all_dependencies}, {preloaded}: {messages:?}"
        );
    }
}

/// The parser drops a class whose header it cannot read, so `Gone` may exist.
#[test]
fn a_package_file_with_parse_errors_leaves_other_files_without_unknown_classes() {
    let roots = || vec![(Utf8PathBuf::from("proj"), true)];
    for (source, expected) in [
        ("Collection(E subclass: Gone\n", 0),
        ("Object subclass: Bar\n  broken => (\n", 0),
        ("Object subclass: Bar\n", 1),
    ] {
        let messages = unknown_class_messages_beside(roots(), &[("bar.bt", source)], true);
        assert_eq!(messages.len(), expected, "{source}: {messages:?}");
    }
}

#[test]
fn a_file_with_no_project_to_know_reports_no_unknown_class() {
    // No manifest above the file, or a dependency that is not on disk.
    for package_roots in [
        Vec::new(),
        vec![(Utf8PathBuf::from("other"), true)],
        vec![(Utf8PathBuf::from("proj"), false)],
    ] {
        let messages = unknown_class_messages(package_roots.clone());
        assert!(messages.is_empty(), "{package_roots:?}: {messages:?}");
    }
}

// -----------------------------------------------------------------------
// ADR 0070 §3 (BT-5800): package class-name clashes in the LSP, with the
// same text `beamtalk build` prints
// -----------------------------------------------------------------------

fn write_path_package(root: &std::path::Path, name: &str, deps: &[&str], files: &[(&str, &str)]) {
    let dir = root.join(name);
    std::fs::create_dir_all(dir.join("src")).unwrap();
    let mut manifest = format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n");
    if !deps.is_empty() {
        manifest.push_str("\n[dependencies]\n");
        manifest.extend(
            deps.iter()
                .map(|dep| format!("{dep} = {{ path = \"../{dep}\" }}\n")),
        );
    }
    std::fs::write(dir.join("beamtalk.toml"), manifest).unwrap();
    for (file, body) in files {
        std::fs::write(dir.join("src").join(file), body).unwrap();
    }
}

fn class_name_errors(service: &SimpleLanguageService, file: &Utf8PathBuf) -> Vec<String> {
    service
        .diagnostics(file)
        .into_iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.starts_with("Class '"))
        .collect()
}

#[test]
fn project_class_named_like_a_dependency_class_is_reported_in_the_editor() {
    let temp = tempfile::TempDir::new().unwrap();
    let parser = "Object subclass: Parser\n  class who => 1\n";
    write_path_package(temp.path(), "json", &[], &[("parser.bt", parser)]);
    write_path_package(temp.path(), "app", &["json"], &[("parser.bt", parser)]);
    let root = Utf8PathBuf::from_path_buf(temp.path().canonicalize().unwrap())
        .unwrap()
        .join("app");

    let mut service = SimpleLanguageService::new();
    service.set_root_qualifier_packages(vec![(
        root.clone(),
        beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), ["json"]),
    )]);
    let file = root.join("src").join("parser.bt");
    service.update_file(file.clone(), parser.to_string());

    // The message `beamtalk build` prints (the CLI's
    // `test_build_rejects_project_class_with_a_dependency_class_name`).
    assert_eq!(
        class_name_errors(&service, &file),
        [
            "Class 'Parser' in src/parser.bt is also defined by dependency 'json' \
             (json@Parser, declared in json/src/parser.bt)"
        ]
    );
}

#[test]
fn dependency_vs_dependency_class_clash_is_reported_on_every_project_file() {
    let temp = tempfile::TempDir::new().unwrap();
    let parser = "Object subclass: Parser\n  class who => 1\n";
    let main = "Object subclass: Main\n  class run => 1\n";
    write_path_package(temp.path(), "json", &[], &[("parser.bt", parser)]);
    write_path_package(temp.path(), "utils", &[], &[("parser.bt", parser)]);
    write_path_package(temp.path(), "app", &["json", "utils"], &[("main.bt", main)]);
    let root = Utf8PathBuf::from_path_buf(temp.path().canonicalize().unwrap())
        .unwrap()
        .join("app");

    let mut service = SimpleLanguageService::new();
    service.set_root_qualifier_packages(vec![(
        root.clone(),
        beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), ["json", "utils"]),
    )]);
    let file = root.join("src").join("main.bt");
    service.update_file(file.clone(), main.to_string());

    assert_eq!(
        class_name_errors(&service, &file),
        [
            "Class 'Parser' is defined by more than one package in the dependency graph: \
             'json' (json@Parser, declared in json/src/parser.bt); \
             'utils' (utils@Parser, declared in utils/src/parser.bt)"
        ]
    );
}

#[test]
fn a_project_without_class_name_clashes_has_no_class_name_errors_in_the_editor() {
    let temp = tempfile::TempDir::new().unwrap();
    let main = "Object subclass: Main\n  class run => 1\n";
    write_path_package(
        temp.path(),
        "json",
        &[],
        &[("parser.bt", "Object subclass: Parser\n")],
    );
    write_path_package(temp.path(), "app", &["json"], &[("main.bt", main)]);
    let root = Utf8PathBuf::from_path_buf(temp.path().canonicalize().unwrap())
        .unwrap()
        .join("app");

    let mut service = SimpleLanguageService::new();
    service.set_root_qualifier_packages(vec![(
        root.clone(),
        beamtalk_core::semantic_analysis::known_qualifier_packages(Some("app"), ["json"]),
    )]);
    let file = root.join("src").join("main.bt");
    service.update_file(file.clone(), main.to_string());
    assert!(class_name_errors(&service, &file).is_empty());
}

// -----------------------------------------------------------------------
// BT-6135: a package-level alias collision is reported once, in the file
// that declares the colliding alias
// -----------------------------------------------------------------------

/// Every diagnostic in `files` that reports an alias collision, as
/// `(file, 1-based line of its span)`.
fn alias_collisions_reported(
    service: &SimpleLanguageService,
    files: &[Utf8PathBuf],
) -> Vec<(Utf8PathBuf, usize)> {
    let mut found = Vec::new();
    for file in files {
        let source = service.get_file(file).unwrap().source.clone();
        for diagnostic in service.diagnostics(file) {
            if diagnostic.message.contains("collides with") && diagnostic.message.contains("Shared")
            {
                let line = source[..diagnostic.span.start() as usize]
                    .matches('\n')
                    .count()
                    + 1;
                found.push((file.clone(), line));
            }
        }
    }
    found
}

#[test]
fn an_alias_collision_is_reported_once_in_the_declaring_file() {
    let mut service = SimpleLanguageService::new();
    let a = Utf8PathBuf::from("a_alias.bt");
    let b = Utf8PathBuf::from("b_alias.bt");
    let mut files = vec![a.clone(), b.clone()];
    service.update_file(a.clone(), "type Shared = Integer\n".to_string());
    // The colliding declaration is on line 3 of its file: line 1 of `a_alias.bt`
    // would be the wrong place for it.
    service.update_file(
        b.clone(),
        "// the second Shared\n\ntype Shared = String\n".to_string(),
    );
    for i in 0..4 {
        let plain = Utf8PathBuf::from(format!("plain{i}.bt"));
        service.update_file(
            plain.clone(),
            format!("Object subclass: Plain{i}\n  foo => {i}\n"),
        );
        files.push(plain);
    }

    let reported = alias_collisions_reported(&service, &files);
    assert_eq!(
        reported.len(),
        1,
        "reported once, not once per file: {reported:?}"
    );
    let (file, line) = &reported[0];
    assert!(
        (file == &a && *line == 1) || (file == &b && *line == 3),
        "reported in the file whose alias the span points at: {file}:{line}"
    );
}

#[test]
fn an_alias_collision_goes_away_when_its_declaring_file_is_fixed() {
    let mut service = SimpleLanguageService::new();
    let a = Utf8PathBuf::from("a_alias.bt");
    let b = Utf8PathBuf::from("b_alias.bt");
    let files = [a.clone(), b.clone()];
    service.update_file(a.clone(), "type Shared = Integer\n".to_string());
    service.update_file(b.clone(), "type Shared = String\n".to_string());
    assert_eq!(alias_collisions_reported(&service, &files).len(), 1);

    // Renaming the alias in `b` removes the collision from every file.
    service.update_file(b.clone(), "type Other = String\n".to_string());
    assert_eq!(
        alias_collisions_reported(&service, &files),
        Vec::new(),
        "the package-wide view is rebuilt after an edit"
    );
}

/// BT-7404: a cycle is a fact about the package too, also one among two files:
/// it is reported once, where it starts, and goes away when it is broken.
#[test]
fn an_alias_cycle_is_reported_once_in_the_declaring_file() {
    let mut service = SimpleLanguageService::new();
    let a = Utf8PathBuf::from("a_alias.bt");
    let b = Utf8PathBuf::from("b_alias.bt");
    let plain = Utf8PathBuf::from("plain.bt");
    let mine = Utf8PathBuf::from("mine.bt");
    service.update_file(a.clone(), "type Bc = Ab | Nil\n".to_string());
    service.update_file(b.clone(), "\n\ntype Ab = Bc | Integer\n".to_string());
    service.update_file(
        plain.clone(),
        "Object subclass: Plain\n  foo => 1\n".to_string(),
    );
    service.update_file(mine.clone(), "type Mine = Integer\n".to_string());
    let cycles = |service: &SimpleLanguageService| -> Vec<(Utf8PathBuf, u32)> {
        [&a, &b, &plain, &mine]
            .into_iter()
            .flat_map(|file| {
                service
                    .diagnostics(file)
                    .into_iter()
                    .filter(|d| d.message.contains("type alias cycle"))
                    .map(|d| (file.clone(), d.span.start()))
                    .collect::<Vec<_>>()
            })
            .collect()
    };
    assert_eq!(cycles(&service), vec![(b.clone(), 2)]);

    service.update_file(a.clone(), "type Bc = Nil\n".to_string());
    assert_eq!(cycles(&service), Vec::new());
}

/// The `Shared` collision diagnostics in `file`, as `(message, line)`.
fn shared_collisions_in(service: &SimpleLanguageService, file: &Utf8PathBuf) -> Vec<String> {
    service
        .diagnostics(file)
        .into_iter()
        .filter(|d| d.message.contains("Shared") && d.message.contains("collides"))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn a_clash_with_a_dependency_alias_is_reported_on_the_project_file_only() {
    let mut service = SimpleLanguageService::new();
    let project = Utf8PathBuf::from("src/app.bt");
    let dependency = Utf8PathBuf::from("_build/deps/dep/src/types.bt");
    let plain = Utf8PathBuf::from("src/plain.bt");
    service.update_file(project.clone(), "type Shared = Integer\n".to_string());
    service.update_file(dependency.clone(), "type Shared = String\n".to_string());
    service.update_file(
        plain.clone(),
        "Object subclass: Plain\n  foo => 1\n".to_string(),
    );

    let on_project = shared_collisions_in(&service, &project);
    assert_eq!(on_project.len(), 1, "{on_project:?}");
    assert!(
        on_project[0].contains("_build/deps/dep/src/types.bt"),
        "names the dependency file: {on_project:?}"
    );
    assert!(shared_collisions_in(&service, &dependency).is_empty());
    assert!(shared_collisions_in(&service, &plain).is_empty());
}

#[test]
fn a_clash_with_a_stdlib_alias_is_reported_on_the_project_file_only() {
    let mut service = SimpleLanguageService::new();
    let stdlib = Utf8PathBuf::from("stdlib/src/types.bt");
    let project = Utf8PathBuf::from("src/app.bt");
    service.project_index.mark_stdlib_file(stdlib.clone());
    service.update_file(stdlib.clone(), "type Shared = String\n".to_string());
    service.update_file(project.clone(), "type Shared = Integer\n".to_string());

    let on_project = shared_collisions_in(&service, &project);
    assert_eq!(on_project.len(), 1, "{on_project:?}");
    assert!(
        on_project[0].contains("stdlib/src/types.bt"),
        "names the stdlib file: {on_project:?}"
    );
    assert!(shared_collisions_in(&service, &stdlib).is_empty());
}

#[test]
fn an_alias_named_like_a_class_is_reported_once_in_the_declaring_file() {
    let mut service = SimpleLanguageService::new();
    let class_file = Utf8PathBuf::from("widget.bt");
    let alias_file = Utf8PathBuf::from("w_alias.bt");
    service.update_file(
        class_file.clone(),
        "Object subclass: Widget\n  go => 1\n".to_string(),
    );
    service.update_file(alias_file.clone(), "type Widget = Integer\n".to_string());

    let clashes = |file: &Utf8PathBuf| {
        service
            .diagnostics(file)
            .into_iter()
            .filter(|d| d.message.contains("Widget"))
            .count()
    };
    assert_eq!(clashes(&alias_file), 1, "one error on the alias, not two");
    assert_eq!(clashes(&class_file), 0, "none on the class's file");
}

#[test]
fn findings_in_a_provided_method_name_the_protocol_file() {
    let mut service = SimpleLanguageService::new();
    let user = Utf8PathBuf::from("alpha.bt");
    service.update_file(
        Utf8PathBuf::from("probing.bt"),
        "Protocol define: Probing\n  probe -> Integer => 3 bogus\n  shout => nowhere\n".to_string(),
    );
    let source = "Object subclass: Alpha\n  uses: Probing\n";
    service.update_file(user.clone(), source.to_string());

    let diagnostics = service.diagnostics(&user);
    for (finding, position) in [("bogus", "probing.bt:2:23"), ("nowhere", "probing.bt:3:12")] {
        let found = diagnostics
            .iter()
            .find(|d| d.message.contains(finding))
            .unwrap_or_else(|| panic!("no `{finding}` in {diagnostics:?}"));
        assert!(
            found
                .message
                .contains(&format!("(in protocol Probing, {position})")),
            "{}",
            found.message
        );
        // On the `uses:` clause, not at the protocol file's offsets.
        let span = found.span.start() as usize..found.span.end() as usize;
        assert_eq!(&source[span], "Probing");
    }
}
