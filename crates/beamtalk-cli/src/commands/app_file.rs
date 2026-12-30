// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! OTP `.app` file generation for beamtalk packages.
//!
//! **DDD Context:** Build System
//!
//! Generates OTP application resource files (`.app`) from compiled
//! beamtalk packages. See ADR 0026 §3 for the package ↔ OTP mapping.

use camino::Utf8Path;
use miette::{Context, IntoDiagnostic, Result};

use crate::beam_compiler::escape_erlang_string;
use crate::commands::package_origin::PackageOrigin;
use crate::commands::util::format_sorted_atom_list;
use beamtalk_package::manifest::PackageManifest;

/// Metadata for a class discovered during compilation.
///
/// ADR 0070 Phase 4: Extended with `package`, `kind`, and `type_params`
/// for cross-package compiler resolution.
#[derive(Debug, Clone)]
pub struct ClassMetadata {
    /// The BEAM module name (e.g., `bt@my_counter@counter`).
    pub module: String,
    /// The beamtalk class name (e.g., `Counter`).
    pub class_name: String,
    /// The parent class name (e.g., `Actor`, `Object`).
    pub parent_class: String,
    /// The package that owns this class (from `beamtalk.toml`).
    pub package: String,
    /// The class kind: `"object"`, `"value"`, or `"actor"` (ADR 0067).
    pub kind: String,
    /// Generic type parameter names (ADR 0068), e.g., `["T", "E"]`.
    pub type_params: Vec<String>,
}

/// Metadata for a `type` alias declaration discovered during compilation
/// (ADR 0108 Phase 8).
///
/// Aliases erase entirely — they produce no BEAM module, so unlike a class
/// there is no live process or `-file` compile attribute the runtime can
/// reflect on later. This struct is the *only* durable record of a package's
/// alias declarations once compiled; it is written into the `.app` file's
/// `{env, [{type_aliases, [...]}]}` list so the `browse-type-aliases`
/// term-op (`beamtalk_repl_ops_browse_aliases:browse_type_aliases/0`) can read it
/// back via `application:get_env/2`, mirroring how `browse-native-modules`
/// reads the `native_modules` env key.
///
/// Deliberately **not** filtered by `internal` here (unlike
/// [`build_class_metadata`](super::build::build_class_metadata), which drops
/// internal classes from the `.app` file entirely) — a class's `internal`
/// visibility is still enforced live, since `browse-classes` reflects on
/// loaded classes regardless of what the `.app` file says. An alias
/// has no such live fallback, so *every* declared alias (internal or not)
/// must round-trip through the `.app` file for the current package's own
/// browse listing to be complete; the seeding-boundary exclusion for a
/// *dependency's* internal aliases is applied at browse time instead
/// (`beamtalk_repl_ops_browse.erl`), comparing each row's `internal` flag
/// against the browsing session's current project package.
#[derive(Debug, Clone)]
pub struct AliasMetadata {
    /// The alias name (e.g., `RestartStrategy`).
    pub name: String,
    /// The alias's declared type parameters (ADR 0164: `type Table(K, V) =
    /// ...`), empty for an alias without them. Written to the `.app` row only
    /// when non-empty, so a reader that predates it sees no change.
    pub params: Vec<String>,
    /// Whether the alias is recursive: in a cycle of its package's alias
    /// reference graph, a self-reference included (ADR 0164 §2). Written to
    /// the `.app` row only when true, so a reader that predates it sees no
    /// change.
    pub recursive: bool,
    /// The alias's right-hand-side, rendered to Beamtalk display form (e.g.
    /// `"#temporary | #transient | #permanent"`) via
    /// `beamtalk_core::unparse::unparse_type_annotation_display`.
    pub expansion: String,
    /// The alias's `///` doc comment, if any.
    pub doc: Option<String>,
    /// The source file the alias was declared in (as given in the package's
    /// source file list — no live module to recover this from at runtime).
    pub source_file: String,
    /// Whether this is an `internal type Foo = ...` alias (ADR 0071 / ADR
    /// 0108 Phase 5).
    pub internal: bool,
}

/// Generate an OTP `.app` file for a compiled package.
///
/// The `.app` file is written to `{build_dir}/{package_name}.app` and contains:
/// - `{description, ...}` from manifest
/// - `{vsn, ...}` from manifest
/// - `{licenses, [...]}` from manifest, when `[package] licenses` is set
/// - `{modules, [...]}` auto-discovered from compiled modules
/// - `{registered, []}`
/// - `{applications, [kernel, stdlib, ...bt_deps..., ...hex_deps..., beamtalk_runtime, beamtalk_workspace]}`
/// - `{mod, {beamtalk_{appname}_app, []}}` when `app_callback_module` is `Some`
/// - `{env, [{classes, [...]}]}` class→module mapping, plus `{supervisor, 'X'}`
///   when `supervisor_class` is `Some` (the `[application] supervisor` class),
///   and `{package_metadata, #{...}}` ([`format_package_metadata_entry`], also
///   for `origin`)
#[allow(clippy::too_many_arguments)]
pub fn generate_app_file(
    build_dir: &Utf8Path,
    manifest: &PackageManifest,
    module_names: &[String],
    class_metadata: &[ClassMetadata],
    app_callback_module: Option<&str>,
    native_module_names: &[String],
    bt_dep_names: &[String],
    hex_dep_names: &[String],
    alias_metadata: &[AliasMetadata],
    supervisor_class: Option<&str>,
    origin: Option<&PackageOrigin>,
) -> Result<()> {
    let app_content = format_app_file(
        manifest,
        module_names,
        class_metadata,
        app_callback_module,
        native_module_names,
        bt_dep_names,
        hex_dep_names,
        alias_metadata,
        supervisor_class,
        origin,
    );
    let app_path = build_dir.join(format!("{}.app", manifest.name));

    crate::commands::util::write_atomic_if_changed(&app_path, &app_content, ".beamtalk-app.")
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write .app file '{app_path}'"))?;

    Ok(())
}

/// Format the OTP `.app` file content as an Erlang term.
#[allow(clippy::too_many_arguments)]
fn format_app_file(
    manifest: &PackageManifest,
    module_names: &[String],
    class_metadata: &[ClassMetadata],
    app_callback_module: Option<&str>,
    native_module_names: &[String],
    bt_dep_names: &[String],
    hex_dep_names: &[String],
    alias_metadata: &[AliasMetadata],
    supervisor_class: Option<&str>,
    origin: Option<&PackageOrigin>,
) -> String {
    let description = escape_erlang_string(
        manifest
            .description
            .as_deref()
            .unwrap_or("A beamtalk package"),
    );
    let version = escape_erlang_string(&manifest.version);
    let licenses_entry = match manifest.licenses.as_deref() {
        Some(licenses) if !licenses.is_empty() => {
            let items: Vec<String> = licenses
                .iter()
                .map(|l| format!("\"{}\"", escape_erlang_string(l)))
                .collect();
            format!("\n    {{licenses, [{}]}},", items.join(", "))
        }
        _ => String::new(),
    };

    let modules_list = format_sorted_atom_list(module_names);
    let classes_list = format_classes_list(class_metadata);
    let native_modules_entry = format_native_modules_entry(native_module_names);
    let type_aliases_entry = format_type_aliases_entry(alias_metadata);
    let applications_list = format_applications_list(bt_dep_names, hex_dep_names);
    let supervisor_entry = format_supervisor_entry(supervisor_class);
    let package_metadata_entry = format_package_metadata_entry(
        manifest.description.as_deref(),
        manifest.licenses.as_deref().unwrap_or_default(),
        manifest.repository.as_deref(),
        manifest.documentation.as_deref(),
        origin,
    );

    let mod_entry = match app_callback_module {
        Some(cb_module) => format!("\n    {{mod, {{{cb_module}, []}}}},"),
        None => String::new(),
    };

    format!(
        r#"{{application, {name}, [
    {{description, "{description}"}},
    {{vsn, "{version}"}},{licenses}
    {{modules, [{modules}]}},
    {{registered, []}},
    {{applications, [{applications}]}},{mod_entry}
    {{env, [
        {{classes, [{classes}]}}{native_modules}{type_aliases}{supervisor}{package_metadata}
    ]}}
]}}.
"#,
        name = manifest.name,
        description = description,
        version = version,
        licenses = licenses_entry,
        modules = modules_list,
        applications = applications_list,
        classes = classes_list,
        mod_entry = mod_entry,
        native_modules = native_modules_entry,
        type_aliases = type_aliases_entry,
        supervisor = supervisor_entry,
        package_metadata = package_metadata_entry,
    )
}

/// Format the `{supervisor, 'X'}` entry for the `.app` `env` section (BT-3633).
///
/// Records the `[application] supervisor` class name for every package that
/// declares one, including path dependencies (which get no `{mod, ...}`
/// callback), so `(Package named: "my_app") supervisorClass` can read it back
/// through `application:get_env/2`.
fn format_supervisor_entry(supervisor_class: Option<&str>) -> String {
    supervisor_class.map_or_else(String::new, |class_name| {
        format!(",\n        {{supervisor, '{class_name}'}}")
    })
}

/// Format the `{package_metadata, #{...}}` entry for the `.app` `env` section
/// (BT-7367): what `[package]` says about the package for people, with only the
/// keys it declares. `(Package named: "http") repository` and its siblings read
/// it back. It is in `env` because OTP drops unknown keys of the application
/// itself (such as `licenses`) when it loads one.
///
/// `fetched_from`, `fetched_commit` and `repository_directory` are not the
/// package's word: see [`PackageOrigin`].
///
/// Returns an empty string when there is none of them.
///
/// `pub(crate)`: the stdlib build writes the same entry.
pub(crate) fn format_package_metadata_entry(
    description: Option<&str>,
    licenses: &[String],
    repository: Option<&str>,
    documentation: Option<&str>,
    origin: Option<&PackageOrigin>,
) -> String {
    let binary = |text: &str| format!("<<\"{}\"/utf8>>", escape_erlang_string(text));
    let mut entries: Vec<String> = Vec::new();
    if let Some(description) = description {
        entries.push(format!("description => {}", binary(description)));
    }
    if !licenses.is_empty() {
        let items: Vec<String> = licenses.iter().map(|l| binary(l)).collect();
        entries.push(format!("licenses => [{}]", items.join(", ")));
    }
    if let Some(repository) = repository {
        entries.push(format!("repository => {}", binary(repository)));
    }
    if let Some(documentation) = documentation {
        entries.push(format!("documentation => {}", binary(documentation)));
    }
    if let Some(fetched_from) = origin.and_then(|origin| origin.fetched_from.as_ref()) {
        entries.push(format!("fetched_from => {}", binary(&fetched_from.page)));
        entries.push(format!(
            "fetched_commit => {}",
            binary(&fetched_from.commit)
        ));
    }
    if let Some(directory) = origin.and_then(|origin| origin.directory.as_ref()) {
        entries.push(format!("repository_directory => {}", binary(directory)));
    }
    if entries.is_empty() {
        return String::new();
    }
    format!(
        ",\n        {{package_metadata, #{{{}}}}}",
        entries.join(", ")
    )
}

/// Format the `{applications, [...]}` list for the `.app` file.
///
/// ADR 0072 §7: Direct hex deps are listed between `stdlib` and
/// `beamtalk_runtime` so that `application:ensure_all_started` walks
/// the dependency tree correctly. Transitive deps (e.g., `ranch` via
/// `cowboy`) are covered by each dependency's own `.app` file.
///
/// ADR 0125 §1.4: `beamtalk_workspace` is listed right after
/// `beamtalk_runtime` so OTP starts the workspace application — and with
/// it, `beamtalk_workspace_app:start/2`'s app-env-driven activation of
/// every shipped `bt@*` class — before this package's own
/// `beamtalk_<pkg>_app:start/2` runs (`outputs.rs:316-341`). Unconditional,
/// like `beamtalk_runtime` above it: a dependency package's `.app` gets the
/// same entry as the project's own, since both are staged as ordinary OTP
/// applications in a release (ADR 0125 §1.2) and neither needs a `{mod, …}`
/// entry to declare the dependency correctly.
fn format_applications_list(bt_dep_names: &[String], hex_dep_names: &[String]) -> String {
    let mut apps = vec!["kernel".to_string(), "stdlib".to_string()];
    if !bt_dep_names.is_empty() {
        let mut sorted = bt_dep_names.to_vec();
        sorted.sort();
        apps.extend(sorted);
    }
    if !hex_dep_names.is_empty() {
        let mut sorted = hex_dep_names.to_vec();
        sorted.sort();
        apps.extend(sorted);
    }
    apps.push("beamtalk_runtime".to_string());
    apps.push("beamtalk_workspace".to_string());
    apps.join(", ")
}

/// Format the `{native_modules, [...]}` entry for the `.app` `env` section.
///
/// ADR 0072 Phase 1: When a package has `native/*.erl` files, their module
/// names are listed here so OTP tooling and runtime code can discover them.
/// Returns an empty string when there are no native modules (packages without
/// `native/` are unaffected).
fn format_native_modules_entry(native_module_names: &[String]) -> String {
    if native_module_names.is_empty() {
        return String::new();
    }
    let mut sorted = native_module_names.to_vec();
    sorted.sort();
    let modules = sorted.join(", ");
    format!(",\n        {{native_modules, [{modules}]}}")
}

/// Format the `{type_aliases, [...]}` entry for the `.app` `env` section.
///
/// ADR 0108 Phase 8: each entry is a map with `name` (atom, same
/// naming rules as a class name), `expansion`/`source_file`/`doc` (Erlang
/// strings — arbitrary display text, not identifiers, so they are escaped
/// the same way `description` is rather than emitted as atoms), and
/// `internal` (boolean):
/// ```erlang
/// #{name => 'RestartStrategy', expansion => "#temporary | #transient | #permanent",
///   doc => "Restart strategy for a supervised child.", source_file => "src/restart.bt",
///   internal => false}
/// ```
/// Returns an empty string when there are no type aliases, exactly like
/// [`format_native_modules_entry`] — packages with no `type` declarations
/// are unaffected (no `type_aliases` key at all, distinct from an empty
/// list, matching the `native_modules` precedent).
///
/// `pub(crate)` (not private): reused by
/// `build_stdlib::generators::generate_app_file`/`generate_app_src_file`
/// so `beamtalk_stdlib.app`'s `env` gets the same `{type_aliases,
/// [...]}` key the ordinary `beamtalk build` pipeline already emits here —
/// see this module's `AliasMetadata` doc for why that key exists.
pub(crate) fn format_type_aliases_entry(alias_metadata: &[AliasMetadata]) -> String {
    if alias_metadata.is_empty() {
        return String::new();
    }
    let mut sorted = alias_metadata.to_vec();
    sorted.sort_by(|a, b| a.name.cmp(&b.name));
    let entries = sorted
        .iter()
        .map(|a| {
            let doc = match &a.doc {
                Some(d) => format!("\"{}\"", escape_erlang_string(d)),
                None => "undefined".to_string(),
            };
            let params = if a.params.is_empty() {
                String::new()
            } else {
                format!(
                    ", params => [{}]",
                    a.params
                        .iter()
                        .map(|p| format!("'{p}'"))
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            };
            let recursive = if a.recursive {
                ", recursive => true"
            } else {
                ""
            };
            format!(
                "#{{name => '{name}', expansion => \"{expansion}\", doc => {doc}, \
                 source_file => \"{source_file}\", internal => {internal}{params}{recursive}}}",
                name = a.name,
                expansion = escape_erlang_string(&a.expansion),
                doc = doc,
                source_file = escape_erlang_string(&a.source_file),
                internal = a.internal,
            )
        })
        .collect::<Vec<_>>()
        .join(",\n            ");
    format!(",\n        {{type_aliases, [{entries}]}}")
}

/// Format a single class metadata entry in ADR 0070 Phase 4 map format.
///
/// Shared by [`format_classes_list`] (the `beamtalk build` pipeline) and the
/// stdlib build's `.app` / `.app.src` generators, so both emit the same map
/// shape.
pub(crate) fn format_class_entry(c: &ClassMetadata) -> String {
    let type_params = if c.type_params.is_empty() {
        "[]".to_string()
    } else {
        format!(
            "[{}]",
            c.type_params
                .iter()
                .map(|tp| format!("'{tp}'"))
                .collect::<Vec<_>>()
                .join(", ")
        )
    };
    format!(
        "#{{name => '{class}', module => '{module}', parent => '{parent}', \
         package => '{package}', kind => {kind}, type_params => {type_params}}}",
        module = c.module,
        class = c.class_name,
        parent = c.parent_class,
        package = c.package,
        kind = c.kind,
        type_params = type_params
    )
}

/// Format the class metadata list for the `.app` file.
///
/// ADR 0070 Phase 4: Each entry is a map with module, class, parent, package,
/// kind, and `type_params` fields:
/// ```erlang
/// #{name => 'Counter', module => 'bt@app@counter', parent => 'Actor',
///   package => 'my_app', kind => actor, type_params => []}
/// ```
fn format_classes_list(class_metadata: &[ClassMetadata]) -> String {
    if class_metadata.is_empty() {
        return String::new();
    }
    let mut sorted = class_metadata.to_vec();
    sorted.sort_by(|a, b| a.module.cmp(&b.module));
    sorted
        .iter()
        .map(format_class_entry)
        .collect::<Vec<_>>()
        .join(",\n            ")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::package_origin::FetchedFrom;
    use tempfile::TempDir;

    fn test_manifest(name: &str, version: &str, description: Option<&str>) -> PackageManifest {
        PackageManifest {
            name: name.to_string(),
            version: version.to_string(),
            description: description.map(String::from),
            licenses: None,
            repository: None,
            documentation: None,
            strict_deps: false,
            min_beamtalk: None,
        }
    }

    #[test]
    fn test_format_app_file_writes_licenses() {
        let mut manifest = test_manifest("my_app", "0.1.0", None);
        manifest.licenses = Some(vec!["Apache-2.0".to_string(), "MIT".to_string()]);
        let result = format_app_file(&manifest, &[], &[], None, &[], &[], &[], &[], None, None);
        assert!(
            result.contains("{licenses, [\"Apache-2.0\", \"MIT\"]},"),
            "{result}"
        );

        let none = format_app_file(
            &test_manifest("my_app", "0.1.0", None),
            &[],
            &[],
            None,
            &[],
            &[],
            &[],
            &[],
            None,
            None,
        );
        assert!(!none.contains("licenses"), "{none}");
    }

    #[test]
    fn test_format_app_file_writes_where_a_dependency_was_fetched_from() {
        let manifest = test_manifest("http", "0.1.0", None);
        let origin = PackageOrigin {
            fetched_from: Some(FetchedFrom {
                page: "https://example.test/http".to_string(),
                commit: "4f2a".to_string(),
            }),
            directory: Some("libs/http".to_string()),
        };
        let origin = Some(&origin);
        let result = format_app_file(&manifest, &[], &[], None, &[], &[], &[], &[], None, origin);
        assert!(
            result.contains(
                "{package_metadata, #{fetched_from => <<\"https://example.test/http\"/utf8>>, \
                 fetched_commit => <<\"4f2a\"/utf8>>, \
                 repository_directory => <<\"libs/http\"/utf8>>}}"
            ),
            "{result}"
        );
    }

    #[test]
    fn test_format_app_file_writes_package_metadata() {
        let format = |manifest: &PackageManifest| {
            format_app_file(manifest, &[], &[], None, &[], &[], &[], &[], None, None)
        };
        let mut manifest = test_manifest("my_app", "0.1.0", Some("Say \"hé\""));
        manifest.licenses = Some(vec!["MIT".to_string()]);
        manifest.repository = Some("https://example.test/my_app".to_string());
        manifest.documentation = Some("https://docs.example.test/".to_string());
        let result = format(&manifest);
        assert!(
            result.contains(
                "{package_metadata, #{description => <<\"Say \\\"hé\\\"\"/utf8>>, \
                 licenses => [<<\"MIT\"/utf8>>], \
                 repository => <<\"https://example.test/my_app\"/utf8>>, \
                 documentation => <<\"https://docs.example.test/\"/utf8>>}}"
            ),
            "{result}"
        );
        // The default description of the application is not the package's.
        let none = format(&test_manifest("my_app", "0.1.0", None));
        assert!(!none.contains("package_metadata"), "{none}");
    }

    #[test]
    fn test_format_app_file_basic() {
        let manifest = test_manifest("my_app", "0.1.0", Some("A test app"));
        let modules = vec![
            "bt@my_app@main".to_string(),
            "bt@my_app@counter".to_string(),
        ];
        let classes = vec![];

        let result = format_app_file(
            &manifest,
            &modules,
            &classes,
            None,
            &[],
            &[],
            &[],
            &[],
            None,
            None,
        );

        assert!(result.contains("{application, my_app, ["));
        assert!(result.contains("{description, \"A test app\"}"));
        assert!(result.contains("{vsn, \"0.1.0\"}"));
        assert!(result.contains("'bt@my_app@counter'"));
        assert!(result.contains("'bt@my_app@main'"));
        assert!(
            result
                .contains("{applications, [kernel, stdlib, beamtalk_runtime, beamtalk_workspace]}")
        );
        assert!(result.contains("{classes, []}"));
        assert!(result.ends_with(".\n"));
        assert!(!result.contains("{mod,"));
    }

    #[test]
    fn test_format_app_file_default_description() {
        let manifest = test_manifest("my_app", "0.1.0", None);
        let result = format_app_file(&manifest, &[], &[], None, &[], &[], &[], &[], None, None);

        assert!(result.contains("{description, \"A beamtalk package\"}"));
    }

    #[test]
    fn test_format_app_file_with_classes() {
        let manifest = test_manifest("my_counter", "0.1.0", Some("A counter example"));
        let modules = vec!["bt@my_counter@counter".to_string()];
        let classes = vec![ClassMetadata {
            module: "bt@my_counter@counter".to_string(),
            class_name: "Counter".to_string(),
            parent_class: "Actor".to_string(),
            package: "my_counter".to_string(),
            kind: "actor".to_string(),
            type_params: vec![],
        }];

        let result = format_app_file(
            &manifest,
            &modules,
            &classes,
            None,
            &[],
            &[],
            &[],
            &[],
            None,
            None,
        );

        assert!(
            result.contains("name => 'Counter'"),
            "should contain class name in map. Got: {result}"
        );
        assert!(
            result.contains("package => 'my_counter'"),
            "should contain package. Got: {result}"
        );
        assert!(
            result.contains("kind => actor"),
            "should contain kind. Got: {result}"
        );
        assert!(
            result.contains("type_params => []"),
            "should contain empty type_params. Got: {result}"
        );
    }

    #[test]
    fn test_format_sorted_atom_list_sorted() {
        let modules = vec!["bt@app@zebra".to_string(), "bt@app@alpha".to_string()];
        let result = format_sorted_atom_list(&modules);
        assert_eq!(result, "'bt@app@alpha', 'bt@app@zebra'");
    }

    #[test]
    fn test_format_sorted_atom_list_empty() {
        let result = format_sorted_atom_list(&[]);
        assert_eq!(result, "");
    }

    #[test]
    fn test_generate_app_file_writes_file() {
        let temp = TempDir::new().unwrap();
        let build_dir = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let manifest = test_manifest("my_app", "0.1.0", Some("Test"));
        let modules = vec!["bt@my_app@main".to_string()];
        let classes = vec![];

        generate_app_file(
            &build_dir,
            &manifest,
            &modules,
            &classes,
            None,
            &[],
            &[],
            &[],
            &[],
            None,
            None,
        )
        .unwrap();

        let app_path = build_dir.join("my_app.app");
        assert!(app_path.exists());
        let content = std::fs::read_to_string(&app_path).unwrap();
        assert!(content.contains("{application, my_app, ["));
    }

    #[test]
    fn test_format_classes_list_multiple() {
        let classes = vec![
            ClassMetadata {
                module: "bt@app@b".to_string(),
                class_name: "Bravo".to_string(),
                parent_class: "Object".to_string(),
                package: "app".to_string(),
                kind: "object".to_string(),
                type_params: vec![],
            },
            ClassMetadata {
                module: "bt@app@a".to_string(),
                class_name: "Alpha".to_string(),
                parent_class: "Actor".to_string(),
                package: "app".to_string(),
                kind: "actor".to_string(),
                type_params: vec![],
            },
        ];
        let result = format_classes_list(&classes);
        // Should be sorted by module name — Alpha (bt@app@a) before Bravo (bt@app@b)
        assert!(
            result.find("'Alpha'").unwrap() < result.find("'Bravo'").unwrap(),
            "classes should be sorted by module name. Got: {result}"
        );
    }

    #[test]
    fn test_format_classes_list_with_type_params() {
        let classes = vec![ClassMetadata {
            module: "bt@app@container".to_string(),
            class_name: "Container".to_string(),
            parent_class: "Object".to_string(),
            package: "app".to_string(),
            kind: "object".to_string(),
            type_params: vec!["T".to_string(), "E".to_string()],
        }];
        let result = format_classes_list(&classes);
        assert!(
            result.contains("type_params => ['T', 'E']"),
            "should contain type_params. Got: {result}"
        );
    }

    #[test]
    fn test_format_app_file_escapes_description() {
        let manifest = test_manifest("my_app", "0.1.0", Some(r#"A "quoted" app"#));
        let result = format_app_file(&manifest, &[], &[], None, &[], &[], &[], &[], None, None);
        assert!(result.contains(r#"{description, "A \"quoted\" app"}"#));
    }

    #[test]
    fn test_format_app_file_with_mod_entry() {
        let manifest = test_manifest("my_app", "0.1.0", Some("An OTP app"));
        let result = format_app_file(
            &manifest,
            &[],
            &[],
            Some("beamtalk_my_app_app"),
            &[],
            &[],
            &[],
            &[],
            None,
            None,
        );
        assert!(result.contains("{mod, {beamtalk_my_app_app, []}}"));
    }

    #[test]
    fn test_format_app_file_records_supervisor_in_env() {
        let manifest = test_manifest("my_app", "0.1.0", None);
        let with = format_app_file(
            &manifest,
            &[],
            &[],
            None,
            &[],
            &[],
            &[],
            &[],
            Some("AppSup"),
            None,
        );
        assert!(with.contains("{supervisor, 'AppSup'}"), "got: {with}");
        let without = format_app_file(&manifest, &[], &[], None, &[], &[], &[], &[], None, None);
        assert!(!without.contains("{supervisor,"));
    }

    #[test]
    fn test_format_app_file_without_mod_entry() {
        let manifest = test_manifest("my_app", "0.1.0", None);
        let result = format_app_file(&manifest, &[], &[], None, &[], &[], &[], &[], None, None);
        assert!(!result.contains("{mod,"));
    }

    #[test]
    fn test_generate_app_file_with_supervisor_writes_mod() {
        let temp = TempDir::new().unwrap();
        let build_dir = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let manifest = test_manifest("my_app", "0.1.0", Some("Test"));
        let modules = vec!["bt@my_app@app_sup".to_string()];
        let classes = vec![];

        generate_app_file(
            &build_dir,
            &manifest,
            &modules,
            &classes,
            Some("beamtalk_my_app_app"),
            &[],
            &[],
            &[],
            &[],
            None,
            None,
        )
        .unwrap();

        let content = std::fs::read_to_string(build_dir.join("my_app.app")).unwrap();
        assert!(content.contains("{mod, {beamtalk_my_app_app, []}}"));
    }

    #[test]
    fn test_format_native_modules_entry_empty() {
        let result = format_native_modules_entry(&[]);
        assert_eq!(result, "");
    }

    #[test]
    fn test_format_native_modules_entry_sorted() {
        let modules = vec!["zebra_mod".to_string(), "alpha_mod".to_string()];
        let result = format_native_modules_entry(&modules);
        assert!(
            result.contains("{native_modules, [alpha_mod, zebra_mod]}"),
            "native_modules should be sorted. Got: {result}"
        );
    }

    #[test]
    fn test_format_native_modules_entry_single() {
        let modules = vec!["hello_native".to_string()];
        let result = format_native_modules_entry(&modules);
        assert!(
            result.contains("{native_modules, [hello_native]}"),
            "Got: {result}"
        );
    }

    #[test]
    fn test_format_app_file_with_native_modules() {
        let manifest = test_manifest("http", "0.1.0", Some("HTTP package"));
        let modules = vec!["bt@http@client".to_string()];
        let native_modules = vec![
            "beamtalk_http_server".to_string(),
            "beamtalk_http".to_string(),
        ];

        let result = format_app_file(
            &manifest,
            &modules,
            &[],
            None,
            &native_modules,
            &[],
            &[],
            &[],
            None,
            None,
        );

        assert!(
            result.contains("{native_modules, [beamtalk_http, beamtalk_http_server]}"),
            "Should contain sorted native_modules in env. Got: {result}"
        );
        assert!(
            result.contains("{classes, []}"),
            "Should still contain classes. Got: {result}"
        );
    }

    #[test]
    fn test_format_app_file_without_native_modules_unchanged() {
        let manifest = test_manifest("my_app", "0.1.0", Some("No native"));
        let result = format_app_file(&manifest, &[], &[], None, &[], &[], &[], &[], None, None);

        assert!(
            !result.contains("native_modules"),
            "Should not contain native_modules when empty. Got: {result}"
        );
    }

    #[test]
    fn test_format_applications_list_no_hex_deps() {
        let result = format_applications_list(&[], &[]);
        assert_eq!(
            result,
            "kernel, stdlib, beamtalk_runtime, beamtalk_workspace"
        );
    }

    #[test]
    fn test_format_applications_list_with_hex_deps_sorted() {
        let hex_deps = vec!["gun".to_string(), "cowboy".to_string()];
        let result = format_applications_list(&[], &hex_deps);
        assert_eq!(
            result,
            "kernel, stdlib, cowboy, gun, beamtalk_runtime, beamtalk_workspace"
        );
    }

    #[test]
    fn test_format_applications_list_with_bt_deps_sorted() {
        let bt_deps = vec!["yaml".to_string(), "http".to_string()];
        let result = format_applications_list(&bt_deps, &[]);
        assert_eq!(
            result,
            "kernel, stdlib, http, yaml, beamtalk_runtime, beamtalk_workspace"
        );
    }

    #[test]
    fn test_format_applications_list_with_bt_and_hex_deps() {
        let bt_deps = vec!["http".to_string()];
        let hex_deps = vec!["cowboy".to_string()];
        let result = format_applications_list(&bt_deps, &hex_deps);
        assert_eq!(
            result,
            "kernel, stdlib, http, cowboy, beamtalk_runtime, beamtalk_workspace"
        );
    }

    #[test]
    fn test_format_app_file_with_hex_deps() {
        let manifest = test_manifest("http", "0.1.0", Some("HTTP package"));
        let hex_deps = vec!["gun".to_string(), "cowboy".to_string()];

        let result = format_app_file(
            &manifest,
            &[],
            &[],
            None,
            &[],
            &[],
            &hex_deps,
            &[],
            None,
            None,
        );

        assert!(
            result.contains("{applications, [kernel, stdlib, cowboy, gun, beamtalk_runtime, beamtalk_workspace]}"),
            "Should list hex deps between stdlib and beamtalk_runtime. Got: {result}"
        );
    }

    #[test]
    fn test_format_app_file_with_hex_deps_and_native_modules() {
        let manifest = test_manifest("http", "0.1.0", Some("HTTP package"));
        let native_modules = vec!["beamtalk_http".to_string()];
        let hex_deps = vec!["gun".to_string()];

        let result = format_app_file(
            &manifest,
            &[],
            &[],
            None,
            &native_modules,
            &[],
            &hex_deps,
            &[],
            None,
            None,
        );

        assert!(
            result.contains(
                "{applications, [kernel, stdlib, gun, beamtalk_runtime, beamtalk_workspace]}"
            ),
            "Should include hex deps. Got: {result}"
        );
        assert!(
            result.contains("{native_modules, [beamtalk_http]}"),
            "Should include native modules. Got: {result}"
        );
    }

    #[test]
    fn test_format_type_aliases_entry_empty() {
        let result = format_type_aliases_entry(&[]);
        assert_eq!(result, "");
    }

    #[test]
    fn test_format_type_aliases_entry_carries_alias_params() {
        // ADR 0164: a parametric alias's row lists its parameters, so a REPL
        // seeded from the `.app` can resend `type Table(K, V) = ...`; a row
        // without parameters keeps today's exact shape.
        let alias = |name: &str, params: &[&str]| AliasMetadata {
            name: name.to_string(),
            params: params.iter().map(ToString::to_string).collect(),
            expansion: "Dictionary(K, V)".to_string(),
            doc: None,
            source_file: "src/table.bt".to_string(),
            internal: false,
            recursive: false,
        };
        let result = format_type_aliases_entry(&[alias("Table", &["K", "V"]), alias("Plain", &[])]);
        assert!(
            result.contains("internal => false, params => ['K', 'V']}"),
            "{result}"
        );
        assert!(
            result.contains(
                "#{name => 'Plain', expansion => \"Dictionary(K, V)\", doc => undefined, \
                 source_file => \"src/table.bt\", internal => false}"
            ),
            "{result}"
        );
    }

    #[test]
    fn test_format_type_aliases_entry_marks_recursive_aliases() {
        // ADR 0164: a recursive alias's row says so; any other row keeps
        // its exact shape.
        let alias = |name: &str, recursive: bool| AliasMetadata {
            name: name.to_string(),
            params: vec![],
            recursive,
            expansion: "Integer | List(Json)".to_string(),
            doc: None,
            source_file: "src/json.bt".to_string(),
            internal: false,
        };
        let result = format_type_aliases_entry(&[alias("Json", true), alias("Plain", false)]);
        assert!(
            result.contains("internal => false, recursive => true}"),
            "{result}"
        );
        assert!(
            result.contains(
                "#{name => 'Plain', expansion => \"Integer | List(Json)\", doc => undefined, \
                 source_file => \"src/json.bt\", internal => false}"
            ),
            "{result}"
        );
    }

    #[test]
    fn test_format_type_aliases_entry_with_doc() {
        let aliases = vec![AliasMetadata {
            name: "RestartStrategy".to_string(),
            params: vec![],
            expansion: "#temporary | #transient | #permanent".to_string(),
            doc: Some("Restart strategy for a supervised child.".to_string()),
            source_file: "src/restart_strategy.bt".to_string(),
            internal: false,
            recursive: false,
        }];
        let result = format_type_aliases_entry(&aliases);
        assert!(
            result.contains("name => 'RestartStrategy'"),
            "Got: {result}"
        );
        assert!(
            result.contains("expansion => \"#temporary | #transient | #permanent\""),
            "Got: {result}"
        );
        assert!(
            result.contains("doc => \"Restart strategy for a supervised child.\""),
            "Got: {result}"
        );
        assert!(
            result.contains("source_file => \"src/restart_strategy.bt\""),
            "Got: {result}"
        );
        assert!(result.contains("internal => false"), "Got: {result}");
    }

    #[test]
    fn test_format_type_aliases_entry_escapes_backslash_in_expansion() {
        // A `Difference`-typed alias's rendered expansion contains a
        // literal `\` (e.g. `type PublicTag = Symbol \ (#reserved | #internal)`
        // unparses to `"Symbol \\ (#reserved | #internal)"`, see
        // `unparse::tests::difference_type_unparse` for the Beamtalk-source
        // form). Since the `.app` file is a literal Erlang string (escaped via
        // `escape_erlang_string`, not a binary), an un-escaped `\` would
        // corrupt the next character when the `.app` file is `file:consult`ed
        // — this proves the escape survives the round trip textually.
        let aliases = vec![AliasMetadata {
            name: "PublicTag".to_string(),
            params: vec![],
            expansion: "Symbol \\ (#reserved | #internal)".to_string(),
            doc: None,
            source_file: "src/public_tag.bt".to_string(),
            internal: false,
            recursive: false,
        }];
        let result = format_type_aliases_entry(&aliases);
        assert!(
            result.contains(r#"expansion => "Symbol \\ (#reserved | #internal)""#),
            "backslash must be doubled for a valid Erlang string literal. Got: {result}"
        );
    }

    #[test]
    fn test_format_type_aliases_entry_without_doc() {
        let aliases = vec![AliasMetadata {
            name: "TimeoutMs".to_string(),
            params: vec![],
            expansion: "Integer".to_string(),
            doc: None,
            source_file: "src/timeout.bt".to_string(),
            internal: true,
            recursive: false,
        }];
        let result = format_type_aliases_entry(&aliases);
        assert!(result.contains("doc => undefined"), "Got: {result}");
        assert!(result.contains("internal => true"), "Got: {result}");
    }

    #[test]
    fn test_format_type_aliases_entry_sorted() {
        let aliases = vec![
            AliasMetadata {
                name: "Zebra".to_string(),
                params: vec![],
                expansion: "Integer".to_string(),
                doc: None,
                source_file: "src/z.bt".to_string(),
                internal: false,
                recursive: false,
            },
            AliasMetadata {
                name: "Alpha".to_string(),
                params: vec![],
                expansion: "Integer".to_string(),
                doc: None,
                source_file: "src/a.bt".to_string(),
                internal: false,
                recursive: false,
            },
        ];
        let result = format_type_aliases_entry(&aliases);
        assert!(
            result.find("'Alpha'").unwrap() < result.find("'Zebra'").unwrap(),
            "aliases should be sorted by name. Got: {result}"
        );
    }

    #[test]
    fn test_format_app_file_with_type_aliases() {
        let manifest = test_manifest("my_app", "0.1.0", Some("Test"));
        let aliases = vec![AliasMetadata {
            name: "JsonKey".to_string(),
            params: vec![],
            expansion: "String".to_string(),
            doc: None,
            source_file: "src/json.bt".to_string(),
            internal: false,
            recursive: false,
        }];
        let result = format_app_file(
            &manifest,
            &[],
            &[],
            None,
            &[],
            &[],
            &[],
            &aliases,
            None,
            None,
        );
        assert!(
            result.contains("{type_aliases, ["),
            "Should contain type_aliases entry. Got: {result}"
        );
        assert!(result.contains("name => 'JsonKey'"), "Got: {result}");
    }

    #[test]
    fn test_format_app_file_without_type_aliases_unchanged() {
        let manifest = test_manifest("my_app", "0.1.0", Some("No aliases"));
        let result = format_app_file(&manifest, &[], &[], None, &[], &[], &[], &[], None, None);
        assert!(
            !result.contains("type_aliases"),
            "Should not contain type_aliases when empty. Got: {result}"
        );
    }
}
