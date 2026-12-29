// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Per-category `[diagnostics]` severity-override policy (ADR 0100 Rule 3).
//!
//! **DDD Context:** Compilation
//!
//! These types and functions represent the parsed `[diagnostics]` section of
//! `beamtalk.toml` — a per-category severity-override table — plus the pass
//! that applies it to a list of diagnostics. They live in `beamtalk-core`
//! (not `beamtalk-cli`) so that both the CLI (`beamtalk build`) and the LSP
//! (`beamtalk-lsp`) can apply the same policy without `beamtalk-lsp`
//! depending on `beamtalk-cli` (see
//! `docs/development/architecture-principles.md` — dependencies flow
//! downward only; `beamtalk-lsp` may depend on `beamtalk-core`, never on
//! `beamtalk-cli`).

use super::toml_value::value_type_name;
use crate::ast::{
    ExpectCategory, Expression, ExpressionStatement, MethodDefinition, Module, body_exprs,
};
use crate::ast_walker::{expression_contains_block, walk_expression};
use crate::semantic_analysis::near_names::no_class_message;
use crate::semantic_analysis::stdlib_protocols::is_stdlib_package;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, DiagnosticSubject, Severity, Span};
use ecow::EcoString;
use std::collections::BTreeMap;

/// A per-category diagnostic severity override (ADR 0100 Rule 3).
///
/// Values map to the `[diagnostics]` table strings in `beamtalk.toml`:
/// `"off"` (drop the diagnostic entirely), `"lint"` / `"hint"` / `"warn"` /
/// `"error"` (set that [`Severity`] as the category's *base* severity for the
/// package, ahead of Rule 1's completeness-ladder default and behind
/// site-level `@expect`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DiagnosticSeverityOverride {
    /// Drop diagnostics in this category entirely — never shown, never
    /// promoted by `--warnings-as-errors`.
    Off,
    /// Style/redundancy-lint severity (suppressed outside `beamtalk lint`).
    Lint,
    /// Informational-hint severity.
    Hint,
    /// Warning severity.
    Warn,
    /// Error severity — fails the build unconditionally, independent of
    /// `--warnings-as-errors`.
    Error,
}

impl DiagnosticSeverityOverride {
    /// Parses one of the four accepted `[diagnostics]` value strings.
    /// Returns `None` on an unrecognised string — the caller attaches the
    /// offending `key` context via [`DiagnosticsTableError::InvalidSeverityForKey`].
    fn parse(s: &str) -> Option<Self> {
        match s {
            "off" => Some(Self::Off),
            "lint" => Some(Self::Lint),
            "hint" => Some(Self::Hint),
            "warn" => Some(Self::Warn),
            "error" => Some(Self::Error),
            _ => None,
        }
    }
}

/// A parsed and validated `[diagnostics]` table (ADR 0100 Rule 3): per-category
/// severity overrides, keyed by [`DiagnosticCategory`]. Empty when the
/// section is absent — absence preserves today's Rule 1 defaults.
pub type DiagnosticsTable = BTreeMap<DiagnosticCategory, DiagnosticSeverityOverride>;

/// Errors parsing a `beamtalk.toml` `[diagnostics]` table (ADR 0100 Rule 3).
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error, miette::Diagnostic)]
pub enum DiagnosticsTableError {
    /// The manifest text itself is not valid TOML.
    #[error("invalid TOML: {0}")]
    InvalidToml(String),
    /// `[diagnostics]` is present but is not a table.
    #[error("[diagnostics] must be a table, not a {found}")]
    NotATable {
        /// The TOML value kind actually found (e.g. `"string"`).
        found: &'static str,
    },
    /// A `[diagnostics]` key is not one of the recognised kebab-case categories.
    #[error(
        "[diagnostics] has unknown category '{key}' — expected one of: {}",
        diagnostic_category_keys()
    )]
    UnknownCategory {
        /// The offending key as written in the manifest.
        key: String,
    },
    /// A `[diagnostics]` value is not a string.
    #[error("[diagnostics] '{key}' must be a severity string, not a {found}")]
    NotAString {
        /// The key whose value has the wrong type.
        key: String,
        /// The TOML value kind actually found (e.g. `"integer"`).
        found: &'static str,
    },
    /// A `[diagnostics]` value is a string but not one of the four accepted
    /// severities.
    #[error(
        "[diagnostics] '{key}': invalid diagnostic severity '{severity}' — expected one of \
         \"off\", \"lint\", \"hint\", \"warn\", \"error\""
    )]
    InvalidSeverityForKey {
        /// The key whose value is invalid.
        key: String,
        /// The offending severity string.
        severity: String,
    },
}

/// The user-configurable [`DiagnosticCategory`]s, in the order the
/// "expected one of ..." error message lists their `[diagnostics]` keys.
///
/// The keys themselves are declared once, next to the category
/// (`DiagnosticCategory::config_key`); this list only fixes the message order,
/// and `diagnostic_category_order_covers_every_configurable_category` fails if
/// it and the declaration disagree. Not configurable (no key):
/// `InternalVerifier`, `CodegenReport`, the ADR 0131 local-threading errors,
/// and `MisplacedExtension`, which must never be turned off.
const DIAGNOSTIC_CATEGORY_ORDER: &[DiagnosticCategory] = &[
    DiagnosticCategory::Dnu,
    DiagnosticCategory::Type,
    DiagnosticCategory::Unused,
    DiagnosticCategory::EmptyBody,
    DiagnosticCategory::Lint,
    DiagnosticCategory::DeadAssignment,
    DiagnosticCategory::ActorNew,
    DiagnosticCategory::Visibility,
    DiagnosticCategory::UnresolvedClass,
    DiagnosticCategory::UnresolvedFfi,
    DiagnosticCategory::ArityMismatch,
    DiagnosticCategory::TypeAnnotation,
    DiagnosticCategory::Inheritance,
    DiagnosticCategory::Sendability,
    DiagnosticCategory::NativeDeclarationLocation,
    DiagnosticCategory::FileClassNameMismatch,
    DiagnosticCategory::DefiniteAssignment,
    DiagnosticCategory::UnguardedLateRead,
    DiagnosticCategory::MatchArmBlock,
    DiagnosticCategory::ClassMethodProcessResource,
    DiagnosticCategory::ActorStateAbroad,
    DiagnosticCategory::FfiNestedString,
    DiagnosticCategory::BinaryStringCompare,
    DiagnosticCategory::CascadeDropsUpdate,
    DiagnosticCategory::DiscardedUpdate,
    DiagnosticCategory::HandleInfoNoCatchAll,
    DiagnosticCategory::PendingCallUnanswered,
    DiagnosticCategory::RawMessageUnseen,
    DiagnosticCategory::NarrowingCast,
    DiagnosticCategory::LongLine,
];

/// Categories that are **off unless a `[diagnostics]` entry enables them**
/// (BT-4719). Every other category passes through an absent table entry
/// unchanged; these are dropped instead, so an existing package gains no
/// warning until it opts in.
const DEFAULT_OFF_CATEGORIES: &[DiagnosticCategory] = &[DiagnosticCategory::NarrowingCast];

/// Drops the diagnostics of [`DEFAULT_OFF_CATEGORIES`] that `table` does not
/// enable (no entry, or an explicit `"off"`). For the paths that have no `[diagnostics]` table at all.
pub fn drop_default_off_diagnostics(diagnostics: &mut Vec<Diagnostic>, table: &DiagnosticsTable) {
    diagnostics.retain(|d| match d.category {
        Some(c) if DEFAULT_OFF_CATEGORIES.contains(&c) => table
            .get(&c)
            .is_some_and(|o| *o != DiagnosticSeverityOverride::Off),
        _ => true,
    });
}

/// The `[diagnostics]` keys and their categories, in [`DIAGNOSTIC_CATEGORY_ORDER`].
fn diagnostic_category_table() -> impl Iterator<Item = (&'static str, DiagnosticCategory)> {
    DIAGNOSTIC_CATEGORY_ORDER
        .iter()
        .filter_map(|&c| c.config_key().map(|k| (k, c)))
}

/// Maps a `[diagnostics]` table key (kebab-case) to its [`DiagnosticCategory`].
fn diagnostic_category_from_kebab(key: &str) -> Option<DiagnosticCategory> {
    diagnostic_category_table()
        .find(|(k, _)| *k == key)
        .map(|(_, category)| category)
}

/// All valid `[diagnostics]` table keys, comma-separated, in table order —
/// for the "expected one of ..." error message on an unrecognised key.
fn diagnostic_category_keys() -> String {
    diagnostic_category_table()
        .map(|(k, _)| k)
        .collect::<Vec<_>>()
        .join(", ")
}

/// `[diagnostics]` keys of lints that no longer exist (ADR 0153 removed
/// `class-state-abroad` and `class-process-ffi` with class variables, and
/// `class-var-reflection-shadowing` once a class's own `fieldAt:` method
/// answered on every route, BT-5155; BT-5196 removed `extension-conflict`,
/// `deprecation` and `shadowed-class`, whose diagnostics were never emitted;
/// the `@expect deprecation` / `@expect shadowed_class` names still parse and
/// are reported stale, `extension-conflict` never had an `@expect` name).
/// A manifest that still sets one keeps
/// building: the key is ignored, as the matching `@expect` name is accepted
/// and reported stale.
const REMOVED_DIAGNOSTIC_KEYS: &[&str] = &[
    "class-state-abroad",
    "class-process-ffi",
    "class-var-reflection-shadowing",
    "extension-conflict",
    "deprecation",
    "shadowed-class",
];

/// Parse and validate the `[diagnostics]` section of a manifest (ADR 0100 Rule 3).
///
/// `diagnostics` is the raw TOML value of the `[diagnostics]` key, already
/// extracted from a deserialized manifest (e.g. `beamtalk-cli`'s `Manifest`
/// struct). Returns an empty table if the section is missing or empty —
/// absence preserves today's Rule 1 completeness-ladder defaults.
///
/// # Errors
///
/// Returns [`DiagnosticsTableError`] if `[diagnostics]` is present but is not
/// a table, contains a key that isn't a recognised kebab-case category, or
/// contains a value that isn't one of the four accepted severity strings
/// (`"off"`, `"lint"`, `"hint"`, `"warn"`, `"error"`).
pub fn parse_diagnostics_table(
    diagnostics: Option<&toml::Value>,
) -> Result<DiagnosticsTable, DiagnosticsTableError> {
    let Some(raw_value) = diagnostics else {
        return Ok(BTreeMap::new());
    };

    let table = raw_value
        .as_table()
        .ok_or_else(|| DiagnosticsTableError::NotATable {
            found: value_type_name(raw_value),
        })?;

    if table.is_empty() {
        return Ok(BTreeMap::new());
    }

    let mut result = DiagnosticsTable::new();
    for (key, value) in table {
        if REMOVED_DIAGNOSTIC_KEYS.contains(&key.as_str()) {
            continue;
        }
        let Some(category) = diagnostic_category_from_kebab(key) else {
            return Err(DiagnosticsTableError::UnknownCategory { key: key.clone() });
        };

        let severity_str = value
            .as_str()
            .ok_or_else(|| DiagnosticsTableError::NotAString {
                key: key.clone(),
                found: value_type_name(value),
            })?;

        let severity = DiagnosticSeverityOverride::parse(severity_str).ok_or_else(|| {
            DiagnosticsTableError::InvalidSeverityForKey {
                key: key.clone(),
                severity: severity_str.to_string(),
            }
        })?;

        result.insert(category, severity);
    }

    Ok(result)
}

/// Parse the `[diagnostics]` table directly out of a `beamtalk.toml` file's
/// raw TOML content (ADR 0100 Rule 3).
///
/// Unlike [`parse_diagnostics_table`] (which takes the pre-extracted
/// `[diagnostics]` sub-value from an already-deserialized manifest struct),
/// this parses the *whole* manifest text itself and pulls out just the
/// `[diagnostics]` key. This is the entry point for callers — like the LSP —
/// that have no `Manifest`/`PackageManifest` struct of their own to
/// deserialize into and must not depend on `beamtalk-cli` just to read one
/// section of `beamtalk.toml`.
///
/// # Errors
///
/// Returns [`DiagnosticsTableError`] if `manifest_toml` is not valid TOML, or
/// if its `[diagnostics]` section fails validation for any of the reasons
/// documented on [`parse_diagnostics_table`].
pub fn parse_diagnostics_table_from_manifest_toml(
    manifest_toml: &str,
) -> Result<DiagnosticsTable, DiagnosticsTableError> {
    let value: toml::Value = toml::from_str(manifest_toml)
        .map_err(|e: toml::de::Error| DiagnosticsTableError::InvalidToml(e.to_string()))?;
    parse_diagnostics_table(value.get("diagnostics"))
}

/// Load and parse the `[diagnostics]` severity-override table from
/// `<root>/beamtalk.toml` (ADR 0100 Rule 3).
///
/// Lenient by design: a root with no `beamtalk.toml`, or one whose manifest
/// fails to parse, yields an empty table (Rule 1 defaults) — a malformed
/// manifest already fails loudly at `beamtalk build` time. Non-`NotFound` I/O
/// errors and parse failures are logged at `WARN` so the mismatch is
/// discoverable without blocking compilation or diagnostics.
///
/// This is the shared per-root loader for both `beamtalk-compiler-port` and
/// `beamtalk-lsp`, which each previously reimplemented the same pattern.
#[must_use]
pub fn load_diagnostics_table_for_root(root: &std::path::Path) -> DiagnosticsTable {
    let manifest_path = root.join("beamtalk.toml");
    let content = match std::fs::read_to_string(&manifest_path) {
        Ok(c) => c,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return DiagnosticsTable::new(),
        Err(e) => {
            tracing::warn!(
                path = %manifest_path.display(),
                error = %e,
                "could not read beamtalk.toml for [diagnostics] overrides; \
                 using Rule 1 defaults for this root"
            );
            return DiagnosticsTable::new();
        }
    };
    match parse_diagnostics_table_from_manifest_toml(&content) {
        Ok(table) => table,
        Err(e) => {
            tracing::warn!(
                path = %manifest_path.display(),
                error = %e,
                "failed to parse [diagnostics] table in beamtalk.toml; \
                 using Rule 1 defaults for this root"
            );
            DiagnosticsTable::new()
        }
    }
}

/// Parse `[package] name` directly out of a `beamtalk.toml` file's raw TOML
/// content, for the same reason
/// [`parse_diagnostics_table_from_manifest_toml`] exists: the LSP has no
/// `Manifest`/`PackageManifest` struct of its own to deserialize into and
/// must not depend on `beamtalk-cli` just to read one field of
/// `beamtalk.toml`.
///
/// Returns `None` for invalid TOML, a missing `[package]` table, or a
/// missing/non-string `name` key — every case is a "no known package name
/// for this root" signal to the caller, not a hard error; `beamtalk-lsp`
/// must keep working with the `CURRENT_PROJECT_PACKAGE_MARKER` fallback for
/// a workspace root with a malformed or absent manifest.
#[must_use]
pub fn parse_package_name_from_manifest_toml(manifest_toml: &str) -> Option<String> {
    let value: toml::Value = toml::from_str(manifest_toml).ok()?;
    value
        .get("package")?
        .get("name")?
        .as_str()
        .map(str::to_string)
}

/// Apply a package's `[diagnostics]` severity-override table (ADR 0100 Rule 3)
/// to a list of diagnostics.
///
/// For each diagnostic whose category has a table entry: `"off"` drops the
/// diagnostic; `"lint"` / `"hint"` / `"warn"` / `"error"` rewrite its
/// `severity` in place, becoming the category's *base* severity for the
/// package. Diagnostics with no category, or whose category has no table
/// entry, pass through unchanged — an empty table (no manifest, or no
/// `[diagnostics]` section) is a complete no-op, preserving today's Rule 1
/// defaults.
///
/// **Severity floor:** a diagnostic that already carries `Severity::Error`
/// is never touched by the table, even if its category has an entry. Rule 3
/// is an *escalation* mechanism for the soft, open-world diagnostics the
/// completeness ladder (Rule 1) produces (`Hint`/`Warning`) — it is not a
/// blanket switch that can quietly turn a hard structural compile error
/// (e.g. `ActorNew`, `Inheritance`, `EmptyBody`) into a passing build.
///
/// Must run after `@expect` suppression and before the
/// `--warnings-as-errors` promotion pass, which is a *final* pass over
/// whatever this step resolves to (ADR 0100 Rule 3).
#[must_use]
pub fn apply_diagnostics_table(
    diagnostics: Vec<Diagnostic>,
    table: &DiagnosticsTable,
) -> Vec<Diagnostic> {
    let mut diagnostics = diagnostics;
    drop_default_off_diagnostics(&mut diagnostics, table);
    if table.is_empty() {
        return diagnostics;
    }

    diagnostics
        .into_iter()
        .filter_map(|mut diagnostic| {
            let Some(category) = diagnostic.category else {
                return Some(diagnostic);
            };
            // Severity floor: a diagnostic that already arrived as `Error`
            // (e.g. `ActorNew` — "Actor subclass must use spawn,
            // not new" — or `Inheritance` / `EmptyBody` hard-error checks) is
            // never a Rule 1 completeness-ladder soft diagnostic; it's a
            // structural compile error unrelated to open-world uncertainty.
            // ADR 0100 Rule 3 frames the table as opt-in *escalation* of soft
            // diagnostics, not silent de-escalation of hard ones — a `warn`
            // or `off` entry for one of these categories must not quietly
            // turn a guaranteed compile error into a passing build.
            if diagnostic.severity == Severity::Error {
                return Some(diagnostic);
            }
            match table.get(&category) {
                None => Some(diagnostic),
                Some(DiagnosticSeverityOverride::Off) => None,
                Some(DiagnosticSeverityOverride::Lint) => {
                    diagnostic.severity = Severity::Lint;
                    Some(diagnostic)
                }
                Some(DiagnosticSeverityOverride::Hint) => {
                    diagnostic.severity = Severity::Hint;
                    Some(diagnostic)
                }
                Some(DiagnosticSeverityOverride::Warn) => {
                    diagnostic.severity = Severity::Warning;
                    Some(diagnostic)
                }
                Some(DiagnosticSeverityOverride::Error) => {
                    diagnostic.severity = Severity::Error;
                    Some(diagnostic)
                }
            }
        })
        .collect()
}

/// Checks the finalizer runs over the assembled diagnostics, before the
/// default-off drop (see [`finalize_diagnostics`]). The flags name checks the
/// finalizer runs itself; `extra` carries diagnostics a caller already computed.
#[derive(Debug, Default)]
pub struct PreChecks<'a> {
    /// The file's basename without extension, for the file-name/class-name
    /// agreement check; `None` skips it (REPL, in-memory snippets).
    pub file_stem: Option<&'a str>,
    /// Warn when the module shadows a stdlib class or protocol name. Callers
    /// set it for user code analysed as a whole file, never for stdlib itself
    /// or a single-method patch.
    pub stdlib_shadowing: bool,
    /// Dependency registry for the unresolved-class hint, cross-package
    /// collision detection and transitive-dependency usage warnings.
    pub dep_registry: Option<&'a crate::semantic_analysis::DependencyRegistry>,
    /// Promote transitive dependency usage warnings to errors.
    pub strict_deps: bool,
    /// Diagnostics a caller computed outside `beamtalk-core` (e.g. package
    /// class-name errors), appended after the checks above and so subject to
    /// `@expect` and the `[diagnostics]` table like every other.
    pub extra: Vec<Diagnostic>,
}

/// Options for [`finalize_diagnostics`].
#[derive(Debug)]
pub struct FinalizeOptions<'a> {
    /// The package's `[diagnostics]` table; empty is a no-op apart from the
    /// default-off lints.
    pub overrides: &'a DiagnosticsTable,
    /// Whether `@expect` for a lint-pass-only category is validated for
    /// staleness ([`LINT_PASS_ONLY_CATEGORIES`]). True only where the
    /// dedicated lint passes (`beamtalk-lint`) ran, since otherwise such a
    /// directive would always look stale.
    pub validate_lint_pass_expects: bool,
    /// Whether the `unresolved_ffi` check ran (`AnalysisResult::unresolved_ffi_checked`).
    pub unresolved_ffi_checked: bool,
    /// Whether the analysis had the types of Erlang functions. Without them
    /// an `@expect` that type findings could satisfy is never stale.
    pub native_types_read: bool,
    /// The module's source text. When `Some`, near-miss section-divider
    /// diagnostics are appended as the unpromotable tail; `None` skips them.
    pub source: Option<&'a str>,
    /// The checks to run first.
    pub pre_checks: PreChecks<'a>,
}

/// The one owner of post-analysis diagnostic stage order, shared by
/// `beamtalk build`, the LSP, `beamtalk lint` and the MCP lint tools, the REPL
/// and the compiler port:
///
/// 1. pre-checks ([`PreChecks`]) append to `diagnostics`;
/// 2. default-off lints are dropped, so an off lint can neither satisfy nor
///    hide a stale `@expect`;
/// 3. `@expect` directives suppress matching diagnostics;
/// 4. the `[diagnostics]` table re-severities what is left (ADR 0100 Rule 3);
/// 5. near-miss section dividers are appended **last**.
///
/// Stage 5 is after the table on purpose. `@expect` matches a diagnostic by
/// its target declaration's span, which never contains a divider comment's
/// own line, so no `@expect` could ever have matched one. The table acts by
/// [`DiagnosticCategory`], and the dividers share `Lint` with checks that
/// *do* need the table, so the only way to keep a project's config from
/// promoting a divider to a build-breaking severity is to append it after.
///
/// `diagnostics` is the caller's own list, in the caller's order: parse
/// diagnostics, earlier passes (`@primitive` validation), lint-pass output and
/// analysis diagnostics. This function never reorders it, only appends and
/// removes.
#[must_use]
pub fn finalize_diagnostics(
    module: &Module,
    mut diagnostics: Vec<Diagnostic>,
    options: FinalizeOptions<'_>,
) -> Vec<Diagnostic> {
    let FinalizeOptions {
        overrides,
        validate_lint_pass_expects,
        unresolved_ffi_checked,
        native_types_read,
        source,
        pre_checks,
    } = options;

    diagnostics.extend(
        crate::semantic_analysis::module_validator::check_class_file_name_agreement(
            module,
            pre_checks.file_stem,
        ),
    );
    if let Some(registry) = pre_checks.dep_registry {
        enrich_unresolved_class_hints(&mut diagnostics, registry);
    }
    if pre_checks.stdlib_shadowing {
        crate::semantic_analysis::check_stdlib_name_shadowing(module, &mut diagnostics);
        // BT-5890: protocol names are reserved the same way.
        crate::semantic_analysis::check_stdlib_protocol_reservation(module, &mut diagnostics);
    }
    if let Some(registry) = pre_checks.dep_registry {
        // ADR 0070 Phase 3.
        crate::semantic_analysis::check_collision_at_use_sites(module, registry, &mut diagnostics);
        crate::semantic_analysis::check_transitive_dep_usage(
            module,
            registry,
            pre_checks.strict_deps,
            &mut diagnostics,
        );
    }
    diagnostics.extend(pre_checks.extra);

    drop_default_off_diagnostics(&mut diagnostics, overrides);
    apply_expect_directives_with_ffi_check(
        module,
        &mut diagnostics,
        !validate_lint_pass_expects,
        unresolved_ffi_checked,
        native_types_read,
    );
    let mut diagnostics = apply_diagnostics_table(diagnostics, overrides);
    if let Some(source) = source {
        crate::near_miss_divider::check_near_miss_dividers(source, &mut diagnostics);
    }
    diagnostics
}

/// Adds the "did you mean … from dependency" hint to an unresolved-class
/// warning whose class a dependency package exports.
fn enrich_unresolved_class_hints(
    diagnostics: &mut [Diagnostic],
    registry: &crate::semantic_analysis::DependencyRegistry,
) {
    for diag in diagnostics {
        if let Some(DiagnosticSubject::UnresolvedClass(class_name)) = &diag.subject
            && let Some(exports) = registry.lookup(class_name)
            && let Some(export) = exports.first()
        {
            // The class itself is a better answer than one with a similar name.
            let message = no_class_message(class_name);
            if diag.message.starts_with(message.as_str()) {
                diag.message = message;
            }
            diag.hint = Some(
                format!(
                    "Did you mean `{class_name}` from dependency '{}'? \
                     Ensure the dependency is declared in beamtalk.toml.",
                    export.package
                )
                .into(),
            );
        }
    }
}

// ADR 0117 Decision step 5: `compute_diagnostics`,
// `compute_diagnostics_with_known_vars`, `apply_expect_directives`, and its
// private helpers live here rather than in `beamtalk-language-service`'s
// `queries::diagnostic_provider` (which re-exports them under their
// original names/paths for existing call sites), because they are pure
// Compilation-context diagnostics post-processing — like
// `apply_diagnostics_table` above, their neighbor — with zero
// Language-Service-specific types (no `Position`, `Completion`, ...). Living
// here is what lets `beamtalk-core`'s own extensive
// `semantic_analysis::type_checker` unit-test suite (67+ call sites across
// its `tests/` submodule) keep computing full-pipeline `@expect`-suppressed
// diagnostics without `beamtalk-core` taking a dev-dependency on
// `beamtalk-language-service` — which would be a cyclic self-dependency for
// its own unit tests specifically (unlike the crate's existing self-`path`
// dev-dependency for `test_support`, which only integration tests under
// `tests/` exercise — see that entry's own comment in `Cargo.toml` — a unit
// test compiles as part of the same `--cfg test` compilation as the library
// itself, so an external crate it depends on would link a *different*,
// non-test-cfg build of this same library, and the two builds' otherwise-
// identical types are not interchangeable to rustc).

/// Computes diagnostics for a module.
///
/// This runs both parse-time and semantic analysis diagnostics.
///
/// # Arguments
///
/// * `module` - The parsed AST
/// * `parse_diagnostics` - Diagnostics from the parser
///
/// # Returns
///
/// A list of all diagnostics (errors and warnings).
///
/// # Examples
///
/// ```
/// use beamtalk_core::compilation::diagnostics_policy::compute_diagnostics;
/// use beamtalk_core::source_analysis::{lex_with_eof, parse};
///
/// let source = "x := 42";
/// let tokens = lex_with_eof(source);
/// let (module, parse_diags) = parse(tokens);
///
/// let diagnostics = compute_diagnostics(&module, parse_diags);
/// assert!(diagnostics.is_empty()); // Valid code has no errors
/// ```
#[must_use]
pub fn compute_diagnostics(module: &Module, parse_diagnostics: Vec<Diagnostic>) -> Vec<Diagnostic> {
    compute_diagnostics_with_known_vars(module, parse_diagnostics, &[])
}

/// Computes diagnostics with pre-defined REPL variables.
///
/// Variables in `known_vars` are treated as already defined, preventing
/// "Undefined variable" errors for REPL session variables.
#[must_use]
pub fn compute_diagnostics_with_known_vars(
    module: &Module,
    parse_diagnostics: Vec<Diagnostic>,
    known_vars: &[&str],
) -> Vec<Diagnostic> {
    let mut all_diagnostics = parse_diagnostics;

    // Run semantic analysis with known variables
    let analysis_result = crate::semantic_analysis::analyse_full(
        module,
        crate::semantic_analysis::AnalysisContext::default().with_known_vars(known_vars),
    );
    all_diagnostics.extend(analysis_result.result.diagnostics);
    // No `[diagnostics]` table on this path: opt-in lints stay off. Every
    // `@expect` category is validated, as `apply_expect_directives` does,
    // those that need the native types too.
    finalize_diagnostics(
        module,
        all_diagnostics,
        FinalizeOptions {
            overrides: &DiagnosticsTable::new(),
            validate_lint_pass_expects: true,
            unresolved_ffi_checked: true,
            native_types_read: true,
            source: None,
            pre_checks: PreChecks::default(),
        },
    )
}

/// Diagnostic categories that `beamtalk lint`'s dedicated lint passes
/// (`beamtalk_lint::run_lint_passes`) can produce for a shape `analyse_full`'s
/// semantic analysis itself never checks.
///
/// `DiagnosticCategory::DeadAssignment` is **not** exclusively lint-pass-only:
/// `analyse_full`'s own `warn_assignment_in_match_arms`
/// (`semantic_analysis/validators/match_validators.rs`) also produces it, for
/// an assignment as the direct body of a `match:` arm — every caller of this
/// module already runs that check, lint pass or not. The only shape genuinely
/// unreachable without `run_lint_passes` is `beamtalk-lint`'s
/// `DeadBlockAssignmentPass`: a captured outer local reassigned
/// inside a block literal that isn't passed to a selector the compiler's
/// state-threading recognizes — and that shape, by construction, always
/// contains a block literal. [`expect_category_unchecked`] uses this list
/// together with each directive's own `contains_block` flag (not the
/// category alone) so a plain match-arm `@expect dead_assignment` — which has
/// no block literal anywhere near it — stays subject to normal staleness
/// checking even under [`apply_expect_directives_excluding_lint_only`].
///
/// `beamtalk build`/`beamtalk test`, the LSP, and the REPL never call
/// `run_lint_passes`, so a `DeadBlockAssignmentPass` diagnostic can never
/// appear in the diagnostics list they hand to `apply_expect_directives`, and
/// an `@expect` suppressing one would always look "stale" from their point of
/// view even when `beamtalk lint` genuinely still needs it — there is no
/// state of the source that could satisfy both tools' staleness checks
/// simultaneously otherwise. [`apply_expect_directives_excluding_lint_only`]
/// is the staleness entry point for every pipeline that does not run lint
/// passes; only `beamtalk lint` itself (and any other caller that actually
/// runs the lint passes, e.g. the MCP server's own lint-equivalent path —
/// both through `beamtalk_package::lint_pipeline::analyse_file`) should keep calling plain [`apply_expect_directives`], which
/// validates every category unconditionally.
///
/// [`DiagnosticCategory::Lint`] is here for the same reason: every
/// `beamtalk lint` pass (`beamtalk-lint`'s trailing-caret, unnecessary-parens,
/// cascade-candidate, … checks) reports under it, and none of those passes
/// run anywhere else. Unlike `dead_assignment` there is no cheap structural
/// gate (`contains_block`) that separates the lint-pass-only shapes from the
/// few `Lint`-category advisories `analyse_full` itself emits (unreachable
/// code after `^`, shadowed variables, unattached doc comments), so an
/// `@expect lint` is left alone unconditionally by the excluding variant —
/// `beamtalk lint` still validates it in full.
///
/// [`DiagnosticCategory::ActorStateAbroad`] is here for the same reason as
/// `Lint`: only `beamtalk-lint`'s `ActorStateAbroadPass` produces it, and
/// that pass runs nowhere else. Like `Lint` there is no cheap structural
/// gate, so `@expect actor_state_abroad` is left alone unconditionally.
const LINT_PASS_ONLY_CATEGORIES: &[DiagnosticCategory] = &[
    DiagnosticCategory::DeadAssignment,
    DiagnosticCategory::Lint,
    DiagnosticCategory::ActorStateAbroad,
];

/// The categories whose findings can need the type of an Erlang function
/// (ADR 0075): when those types were not read, the finding may be missing
/// only for that reason.
const NATIVE_TYPE_CATEGORIES: &[DiagnosticCategory] = &[
    DiagnosticCategory::Type,
    DiagnosticCategory::Dnu,
    // The redundant-annotation lint compares with the inferred type of the
    // right-hand side, which can be an Erlang call.
    DiagnosticCategory::TypeAnnotation,
    DiagnosticCategory::FfiNestedString,
    DiagnosticCategory::BinaryStringCompare,
    DiagnosticCategory::Sendability,
    DiagnosticCategory::DiscardedUpdate,
    DiagnosticCategory::CascadeDropsUpdate,
];

/// Returns `true` if this specific directive's staleness cannot be evaluated
/// because the check that could confirm or refute it was never run in this
/// invocation.
///
/// `unchecked` names the categories this invocation didn't run lint passes
/// for (see [`LINT_PASS_ONLY_CATEGORIES`]); `contains_block` says whether
/// *this directive's own target expression* contains a block literal — the
/// only shape `beamtalk-lint`'s `DeadBlockAssignmentPass` can apply to. A
/// `dead_assignment` directive is only "unchecked" when both hold: the
/// category is lint-pass-only for this invocation, AND the target could
/// plausibly be the lint-only shape. A target with no block literal (e.g. a
/// bare match-arm assignment) can only ever be `analyse_full`'s own
/// match-arm check, which every caller already runs — so it's never
/// "unchecked", and an unmatched one is correctly reported stale.
///
/// `all` is deliberately exempted regardless of `contains_block`: narrowing
/// it here would silently defang staleness checking for *every* `@expect
/// all` in a build, not just the ones that happen to depend on a lint-only
/// category — staleness checking stays scoped to the specific categories
/// that are genuinely lint-only.
///
/// This match is intentionally exhaustive (no `_` arm): adding a new
/// [`ExpectCategory`] variant is a compile error here until this function
/// says whether it's lint-only, so that fact can never silently drift from
/// [`LINT_PASS_ONLY_CATEGORIES`].
fn expect_category_unchecked(
    expect_cat: ExpectCategory,
    unchecked: &[DiagnosticCategory],
    contains_block: bool,
) -> bool {
    if unchecked.is_empty() {
        return false;
    }
    if unchecked
        .iter()
        .any(|c| NATIVE_TYPE_CATEGORIES.contains(c) && c.is_covered_by(expect_cat))
    {
        return true;
    }
    match expect_cat {
        ExpectCategory::DeadAssignment => {
            contains_block && unchecked.contains(&DiagnosticCategory::DeadAssignment)
        }
        // No structural gate — see `LINT_PASS_ONLY_CATEGORIES`'s doc.
        ExpectCategory::Lint => unchecked.contains(&DiagnosticCategory::Lint),
        ExpectCategory::ActorStateAbroad => {
            unchecked.contains(&DiagnosticCategory::ActorStateAbroad)
        }
        // BT-4724: unchecked only when OTP discovery was unavailable, so the
        // check never ran (see `AnalysisResult::unresolved_ffi_checked`).
        ExpectCategory::UnresolvedFfi => unchecked.contains(&DiagnosticCategory::UnresolvedFfi),
        // Every other category (including `all`, deliberately — see this
        // function's doc) is produced by `analyse_full`'s semantic analysis,
        // which every caller of this function always runs, so once the Erlang
        // types were read none of them can be "unchecked".
        ExpectCategory::All
        | ExpectCategory::Dnu
        | ExpectCategory::Type
        | ExpectCategory::Unused
        | ExpectCategory::ActorNew
        | ExpectCategory::Visibility
        | ExpectCategory::UnresolvedClass
        | ExpectCategory::ArityMismatch
        | ExpectCategory::TypeAnnotation
        | ExpectCategory::Inheritance
        | ExpectCategory::Sendability
        | ExpectCategory::MatchArmBlock
        | ExpectCategory::ClassMethodProcessResource
        | ExpectCategory::FfiNestedString
        | ExpectCategory::BinaryStringCompare
        | ExpectCategory::CascadeDropsUpdate
        | ExpectCategory::DiscardedUpdate
        // Deprecated, parse-only (ADR 0130): nothing produces it, so it is
        // never "unchecked" — it is reported stale like any unmatched directive.
        | ExpectCategory::StoredClosure
        // Deprecated, parse-only (ADR 0153): the lints were removed.
        | ExpectCategory::ClassStateAbroad
        | ExpectCategory::ClassProcessFfi
        // Deprecated, parse-only (BT-5196): nothing ever produced them.
        | ExpectCategory::Deprecation
        | ExpectCategory::ShadowedClass
        | ExpectCategory::ClassVarReflectionShadowing => false,
    }
}

/// Applies `@expect` directives to suppress matching diagnostics.
///
/// For each `@expect category` directive in the module, any diagnostic
/// whose span is contained within the *following* expression's span and
/// whose category matches is removed from `diagnostics`. If no matching
/// diagnostic is found, the directive itself becomes an error ("stale @expect").
///
/// This is called by both the language service (LSP/diagnostic provider) and
/// the CLI compiler after all diagnostics have been collected.
///
/// Validates staleness for every category. Only appropriate for a pipeline
/// that has actually run `beamtalk_lint::run_lint_passes` (`beamtalk lint`,
/// and the MCP server's lint-equivalent path) — every other caller should use
/// [`apply_expect_directives_excluding_lint_only`] instead.
pub fn apply_expect_directives(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    apply_expect_directives_impl(module, diagnostics, &[]);
}

/// Like [`apply_expect_directives`], but an `@expect` directive whose
/// category is produced only by `beamtalk lint`'s dedicated lint passes (see
/// [`LINT_PASS_ONLY_CATEGORIES`]) is neither validated as stale nor treated
/// as satisfied — silently left alone — because this invocation never ran
/// the check that could confirm or refute it.
///
/// Use this from any pipeline that does not call
/// `beamtalk_lint::run_lint_passes` before checking staleness: `beamtalk
/// build`/`beamtalk test` and the LSP (`compute_project_diagnostics_with_analysis`),
/// and the REPL (through `finalize_diagnostics`).
pub fn apply_expect_directives_excluding_lint_only(
    module: &Module,
    diagnostics: &mut Vec<Diagnostic>,
) {
    apply_expect_directives_impl(module, diagnostics, LINT_PASS_ONLY_CATEGORIES);
}

/// [`apply_expect_directives`] / [`apply_expect_directives_excluding_lint_only`]
/// with the `unresolved_ffi` check's outcome folded in (BT-4724): when
/// `unresolved_ffi_checked` is `false` (OTP discovery unavailable, so the check
/// was skipped), `@expect unresolved_ffi` is left alone instead of being
/// reported stale. `exclude_lint_only` selects the
/// [`apply_expect_directives_excluding_lint_only`] behaviour.
pub fn apply_expect_directives_with_ffi_check(
    module: &Module,
    diagnostics: &mut Vec<Diagnostic>,
    exclude_lint_only: bool,
    unresolved_ffi_checked: bool,
    native_types_read: bool,
) {
    let mut unchecked: Vec<DiagnosticCategory> = if exclude_lint_only {
        LINT_PASS_ONLY_CATEGORIES.to_vec()
    } else {
        Vec::new()
    };
    if !unresolved_ffi_checked {
        unchecked.push(DiagnosticCategory::UnresolvedFfi);
    }
    if !native_types_read {
        unchecked.extend_from_slice(NATIVE_TYPE_CATEGORIES);
    }
    apply_expect_directives_impl(module, diagnostics, &unchecked);
}

/// A collected `@expect` directive: its (possibly multi-category)
/// category list, optional reason, the directive's own span (for stale
/// warnings), the span of the expression/declaration it targets (for
/// diagnostic matching), and whether that target contains a block literal
/// (see [`expect_category_unchecked`]).
type ExpectDirectiveEntry = (Vec<ExpectCategory>, Option<EcoString>, Span, Span, bool);

/// A stale `@expect` directive pending its warning: category list, optional
/// reason, and the directive's own span.
type StaleExpectEntry = (Vec<ExpectCategory>, Option<EcoString>, Span);

/// Collects `method`'s declaration-level `@expect` and every statement-level
/// `@expect` in its body.
///
/// `contains_block` for the declaration-level directive is deliberately
/// whole-method, matching a declaration-level `@expect`'s own suppression
/// scope (it covers a matching diagnostic ANYWHERE in the method, not just an
/// adjacent statement — unlike a statement-level `@expect`, which has no
/// "whole body" to fall back to). This means an unrelated block literal
/// elsewhere in the same method (e.g. a `do:` loop) can make a stale,
/// block-free `@expect dead_assignment` (e.g. one covering only a match-arm
/// assignment) go unflagged by `build`/`test`/LSP/REPL — `beamtalk lint`
/// still catches it regardless, and no real diagnostic is ever wrongly
/// suppressed either way. Accepted as a low-impact miss on the "you can
/// remove this now-unnecessary pragma" warning rather than narrowing a
/// method-level directive's target below what it actually covers.
fn collect_method_directives(
    method: &crate::ast::MethodDefinition,
    directives: &mut Vec<ExpectDirectiveEntry>,
) {
    if let Some((ref cats, ref reason, expect_span)) = method.expect {
        directives.push((
            cats.clone(),
            reason.clone(),
            expect_span,
            method.span,
            exprs_contain_block(&method.body),
        ));
    }
    collect_directives_from_exprs(&method.body, directives);
}

/// Collects the `@expect` above each `uses:` line, which targets that line.
fn collect_use_directives(
    uses: &[crate::ast::ProtocolUse],
    directives: &mut Vec<ExpectDirectiveEntry>,
) {
    for use_line in uses {
        if let Some((ref cats, ref reason, expect_span)) = use_line.expect {
            directives.push((
                cats.clone(),
                reason.clone(),
                expect_span,
                use_line.span,
                false,
            ));
        }
    }
}

/// Applies the `@expect` directives written inside the provided methods of
/// `protocols` to the flattened-provision diagnostics of those protocols.
///
/// A diagnostic in a trait provision is raised while analysing each *using*
/// class, carries a [`Diagnostic::provision`] tag, and its span is an offset
/// into the *protocol's* file (ADR 0127 §3) — so the using file's own
/// [`apply_expect_directives`] pass can neither match an `@expect` written in
/// the protocol file nor should it match a tagged diagnostic against an
/// unrelated directive by coincidence of offsets. Publishers that report a
/// provision diagnostic once in the protocol's file call this on the merged
/// diagnostics first: every tagged diagnostic for a listed protocol contained in a
/// directive's target and matching its category is removed.
///
/// Unmatched directives are deliberately *not* reported stale: whether a
/// provision diagnostic exists depends on which users were analysed in this
/// run (a protocol with no users, or a `beamtalk lint <subset>` run that
/// skipped them, must not turn a valid `@expect` into a warning).
pub fn apply_protocol_expect_directives(
    protocols: &[impl std::borrow::Borrow<crate::ast::ProtocolDefinition>],
    diagnostics: &mut Vec<Diagnostic>,
) {
    // Directives per protocol name; first definition wins, like
    // `ProtocolRegistry::add_pre_loaded` and the protocol source map.
    let mut by_protocol: BTreeMap<&str, Vec<ExpectDirectiveEntry>> = BTreeMap::new();
    for protocol in protocols.iter().map(std::borrow::Borrow::borrow) {
        by_protocol
            .entry(protocol.name.name.as_str())
            .or_insert_with(|| {
                let mut directives = Vec::new();
                for method in &protocol.provided_methods {
                    collect_method_directives(method, &mut directives);
                }
                directives
            });
    }
    diagnostics.retain(|diag| {
        let Some(origin) = &diag.provision else {
            return true;
        };
        // A provision from the stdlib's own protocol (BT-3915) is never
        // suppressed by a same-named user protocol's `@expect`. Stdlib
        // protocol files carry no `@expect` today, so there is nothing of
        // theirs to route here; if one ever does, load it from
        // `stdlib_protocols` keyed the same way.
        if is_stdlib_package(origin.package.as_deref()) {
            return true;
        }
        let Some(directives) = by_protocol.get(origin.protocol.as_str()) else {
            return true;
        };
        !directives.iter().any(|(cats, _, _, target_span, _)| {
            diag.is_expect_suppressible()
                && target_span.contains(diag.span)
                && cats.iter().any(|cat| category_matches(*cat, diag.category))
        })
    });
}

fn apply_expect_directives_impl(
    module: &Module,
    diagnostics: &mut Vec<Diagnostic>,
    unchecked_categories: &[DiagnosticCategory],
) {
    let mut directives: Vec<ExpectDirectiveEntry> = Vec::new();

    collect_directives_from_exprs(&module.expressions, &mut directives);
    let whole_definitions = retarget_to_definitions(module, &mut directives);
    for class in &module.classes {
        // Collect declaration-level @expect from state declarations.
        // directive_span = the @expect token span (for stale warnings),
        // target_span = the declaration span (for matching diagnostics).
        for state_decl in &class.state {
            if let Some((ref cats, ref reason, expect_span)) = state_decl.expect {
                let contains_block = state_decl
                    .default_value
                    .as_ref()
                    .is_some_and(expression_contains_block);
                directives.push((
                    cats.clone(),
                    reason.clone(),
                    expect_span,
                    state_decl.span,
                    contains_block,
                ));
            }
        }
        collect_use_directives(&class.uses, &mut directives);
        for method in class.methods.iter().chain(class.class_methods.iter()) {
            collect_method_directives(method, &mut directives);
        }
    }
    for standalone in &module.method_definitions {
        collect_method_directives(&standalone.method, &mut directives);
    }

    if directives.is_empty() {
        return;
    }

    let mut suppressed_indices: Vec<usize> = Vec::new();
    let mut stale_directives: Vec<StaleExpectEntry> = Vec::new();
    let mut error_targeting_directives: Vec<Span> = Vec::new();

    for (cats, reason, directive_span, target_span, contains_block) in &directives {
        let mut matched = false;
        let mut matched_error = false;
        let whole = whole_definitions.get(&directive_span.start());
        for (i, diag) in diagnostics.iter().enumerate() {
            // A provision-tagged diagnostic's span is an offset into the
            // protocol's file, never this module's — see
            // [`apply_protocol_expect_directives`].
            if diag.provision.is_none()
                && (target_span.contains(diag.span) || whole == Some(&diag.span))
                && cats.iter().any(|cat| category_matches(*cat, diag.category))
            {
                // BT-5725: an error is never removed, whatever the category.
                if diag.is_expect_suppressible() {
                    suppressed_indices.push(i);
                    matched = true;
                } else if diag.severity == Severity::Error {
                    matched_error = true;
                }
            }
        }
        // A compound `@expect a, b` that matched nothing is stale only when
        // each of its categories could be judged: one that could not may be
        // the one the directive is there for.
        let any_unchecked = cats
            .iter()
            .any(|cat| expect_category_unchecked(*cat, unchecked_categories, *contains_block));
        if !matched && (matched_error || !any_unchecked) {
            if matched_error {
                // Say why the directive did nothing, instead of calling it stale.
                error_targeting_directives.push(*directive_span);
            } else {
                stale_directives.push((cats.clone(), reason.clone(), *directive_span));
            }
        }
    }

    // Remove suppressed diagnostics (in reverse order to preserve indices)
    suppressed_indices.sort_unstable();
    suppressed_indices.dedup();
    for i in suppressed_indices.into_iter().rev() {
        diagnostics.remove(i);
    }

    for span in error_targeting_directives {
        diagnostics.push(
            Diagnostic::warning(
                "@expect cannot suppress an error: errors stop compilation and must be fixed",
                span,
            )
            .with_hint("Fix the error, then remove the `@expect` directive"),
        );
    }

    // Emit warnings for stale directives: warning, not error, so
    // compilation can proceed — the annotation is just unnecessary.
    for (cats, reason, span) in stale_directives {
        let cats_str = cats
            .iter()
            .map(|c| c.as_str())
            .collect::<Vec<_>>()
            .join(", ");
        let message = if let Some(reason) = reason {
            format!(
                "stale @expect {cats_str} \"{reason}\": no matching diagnostic found on the following expression — consider removing it"
            )
        } else {
            format!(
                "stale @expect {cats_str}: no matching diagnostic found on the following expression — consider removing it"
            )
        };
        diagnostics.push(
            Diagnostic::warning(message, span)
                .with_hint("Remove the `@expect` directive if the diagnostic was fixed"),
        );
    }
}

/// Returns true if the `@expect` category matches a diagnostic category.
///
/// `@expect type` matches both type-mismatch warnings (`DiagnosticCategory::Type`)
/// and method-not-found hints (`DiagnosticCategory::Dnu`).  A common motivation
/// for the latter is type-erasure boundaries — e.g. `Result.unwrap` returns
/// `Object`, so any method call on the result produces a DNU hint — but the
/// suppression applies unconditionally whenever `@expect type` is written.
fn category_matches(expect_cat: ExpectCategory, diag_cat: Option<DiagnosticCategory>) -> bool {
    expect_cat == ExpectCategory::All || diag_cat.is_some_and(|c| c.is_covered_by(expect_cat))
}

/// A top-level definition as an `@expect` target.
struct DefinitionTarget {
    /// The part whose diagnostics the directive covers.
    covered: Span,
    /// The span of the whole definition: a diagnostic about it as a whole has
    /// exactly this span.
    whole: Span,
    /// Whether the covered part holds a block, which decides whether
    /// `dead_assignment` can be judged without the lint passes.
    contains_block: bool,
}

/// The top-level definitions of `module`. A class or protocol is covered up to
/// the end of its header, not its members: a directive that hid warnings in all
/// of them would be too wide. A native declaration is covered the same way; a
/// type alias and a `Foo >> bar` method are covered whole.
fn definition_targets(module: &Module) -> Vec<DefinitionTarget> {
    let header = |whole: Span, parts: &mut dyn Iterator<Item = Span>| DefinitionTarget {
        covered: parts.fold(Span::new(whole.start(), whole.start()), Span::merge),
        whole,
        contains_block: false,
    };
    let method = |method: &MethodDefinition| DefinitionTarget {
        covered: method.span,
        whole: method.span,
        contains_block: exprs_contain_block(&method.body),
    };
    // `Foo >> bar` in the file of `Foo`, which a compile folds into the class.
    let folded = module.classes.iter().flat_map(|class| {
        class
            .methods
            .iter()
            .chain(&class.class_methods)
            .filter(|m| m.span.start() >= class.span.end() || m.span.end() <= class.span.start())
    });
    let classes = module.classes.iter().map(|class| {
        let parts = std::iter::once(class.name.span)
            .chain(class.type_params.iter().map(|param| param.span))
            .chain(class.backing_module.iter().map(|module| module.span))
            .chain(class.handle_scope.iter().map(|scope| scope.span));
        header(class.span, &mut { parts })
    });
    let protocols = module.protocols.iter().map(|protocol| {
        let parts = std::iter::once(protocol.name.span)
            .chain(protocol.type_params.iter().map(|param| param.span));
        header(protocol.span, &mut { parts })
    });
    let natives = module
        .native_declarations
        .iter()
        .map(|native| header(native.span, &mut std::iter::once(native.module.span)));
    let whole = |span: Span| DefinitionTarget {
        covered: span,
        whole: span,
        contains_block: false,
    };
    classes
        .chain(protocols)
        .chain(natives)
        .chain(module.type_aliases.iter().map(|alias| whole(alias.span)))
        .chain(
            module
                .method_definitions
                .iter()
                .map(|m| &m.method)
                .chain(folded)
                .map(method),
        )
        .collect()
}

/// Points each top-level `@expect` that has a definition next in the source at
/// that definition, in place of the next statement, which may be far below it
/// (BT-7183). Directives stacked above one definition all cover it. Returns the
/// whole-definition span of each retargeted directive, by the directive's start.
fn retarget_to_definitions(
    module: &Module,
    directives: &mut [ExpectDirectiveEntry],
) -> BTreeMap<u32, Span> {
    let definitions = definition_targets(module);
    let statements: Vec<Span> = module
        .expressions
        .iter()
        .filter(|s| !matches!(s.expression, Expression::ExpectDirective { .. }))
        .map(|s| s.expression.span())
        .collect();
    let top_level: Vec<u32> = module
        .expressions
        .iter()
        .filter(|s| matches!(s.expression, Expression::ExpectDirective { .. }))
        .map(|s| s.expression.span().start())
        .collect();
    let mut whole_spans = BTreeMap::new();
    for (_, _, directive_span, target_span, contains_block) in directives {
        if !top_level.contains(&directive_span.start()) {
            continue;
        }
        let after = |start: u32| start >= directive_span.end();
        let next_statement = statements
            .iter()
            .map(|span| span.start())
            .filter(|start| after(*start))
            .min();
        let next_definition = definitions
            .iter()
            .filter(|d| after(d.whole.start()))
            .min_by_key(|d| d.whole.start());
        if let Some(definition) = next_definition
            && next_statement.is_none_or(|at| definition.whole.start() < at)
        {
            *target_span = definition.covered;
            *contains_block = definition.contains_block;
            whole_spans.insert(directive_span.start(), definition.whole);
        }
    }
    whole_spans
}

/// Collects the `@expect` directives that sit directly in the statement list
/// `exprs`: the target span of each is the span of the next expression that is
/// not a directive itself (if present), so stacked directives share a target.
fn collect_flat_directives(
    exprs: &[ExpressionStatement],
    directives: &mut Vec<ExpectDirectiveEntry>,
) {
    for (i, stmt) in exprs.iter().enumerate() {
        if let Expression::ExpectDirective {
            categories,
            reason,
            span,
        } = &stmt.expression
        {
            if let Some(next) = body_exprs(&exprs[i + 1..]).next() {
                directives.push((
                    categories.clone(),
                    reason.clone(),
                    *span,
                    next.span(),
                    expression_contains_block(next),
                ));
            } else {
                // Trailing @expect with no following expression — treat as stale.
                // Use the directive's own span as the target span so it will
                // never match any real diagnostic and will always be reported stale.
                directives.push((categories.clone(), reason.clone(), *span, *span, false));
            }
        }
    }
}

/// Collects `@expect` directives from an expression list.
///
/// After scanning the flat statement list, walks the expression subtrees
/// (with the shared [`walk_expression`], which descends into blocks) to find
/// `@expect` directives inside block bodies — `ifTrue: [...]`,
/// `collect: [:x | ...]`, nested blocks, match arms and so on, each with the
/// same target rule. The directives this call adds are left in source
/// order.
fn collect_directives_from_exprs(
    exprs: &[ExpressionStatement],
    directives: &mut Vec<ExpectDirectiveEntry>,
) {
    let first_new = directives.len();
    collect_flat_directives(exprs, directives);
    for stmt in exprs {
        walk_expression(&stmt.expression, &mut |e| {
            if let Expression::Block(block) = e {
                collect_flat_directives(&block.body, directives);
            }
        });
    }
    directives[first_new..].sort_by_key(|entry| entry.2.start());
}

/// Returns `true` if `exprs` contains a block literal anywhere in its tree —
/// see [`crate::ast_walker::expression_contains_block`].
fn exprs_contain_block(exprs: &[ExpressionStatement]) -> bool {
    exprs
        .iter()
        .any(|stmt| expression_contains_block(&stmt.expression))
}

/// What a REPL `load-project` does with one diagnostic (BT-4334, BT-4377).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LiveRecheckVerdict {
    /// `Error` severity: the compile itself fails, before any recheck.
    CompileError,
    /// A non-error `Dnu`/`Type` diagnostic: the whole-image recheck reports
    /// it as a finding (`relevant_image_diagnostic/1` answers `true`).
    Finding,
    /// Neither: the load succeeds as far as this diagnostic is concerned.
    Pass,
}

impl LiveRecheckVerdict {
    /// The fixture spelling (`live_recheck_verdict_conformance.json`).
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::CompileError => "compile_error",
            Self::Finding => "finding",
            Self::Pass => "pass",
        }
    }
}

/// Classifies a lint-pipeline diagnostic the way a REPL `load-project`
/// would (BT-4334).
///
/// The `Finding` arm is the Rust side of `relevant_image_diagnostic/1` in
/// `runtime/apps/beamtalk_workspace/src/beamtalk_recheck.erl`: any non-error
/// `Dnu`/`Type` diagnostic. The `CompileError` arm is the compile step that
/// runs before the recheck (and that `relevant_image_diagnostic/1` therefore
/// drops). Both sides are pinned to the shared fixture
/// `runtime/apps/beamtalk_workspace/test/fixtures/live_recheck_verdict_conformance.json`
/// (Rust: `live_recheck_verdict_matches_shared_corpus` below; Erlang:
/// `beamtalk_recheck_tests:relevant_image_diagnostic_matches_shared_corpus_test/0`).
#[must_use]
pub fn live_recheck_verdict(diag: &Diagnostic) -> LiveRecheckVerdict {
    if diag.severity == Severity::Error {
        LiveRecheckVerdict::CompileError
    } else if matches!(
        diag.category,
        Some(DiagnosticCategory::Dnu | DiagnosticCategory::Type)
    ) {
        LiveRecheckVerdict::Finding
    } else {
        LiveRecheckVerdict::Pass
    }
}

/// Whether a diagnostic fails the `--warnings-as-errors` gate: anything a
/// REPL `load-project` would reject (see [`live_recheck_verdict`]). Plain
/// `lint` only counts `Severity::Lint`, so the same source would otherwise
/// pass CLI and fail REPL.
#[must_use]
pub fn is_live_recheck_failure(diag: &Diagnostic) -> bool {
    live_recheck_verdict(diag) != LiveRecheckVerdict::Pass
}

#[cfg(test)]
mod tests {

    use super::*;
    use crate::source_analysis::{Span, lex_with_eof, parse};

    fn dnu_diagnostic(severity: Severity) -> Diagnostic {
        let mut d = Diagnostic::warning("test dnu", Span::new(0, 1));
        d.severity = severity;
        d.category = Some(DiagnosticCategory::Dnu);
        d
    }

    fn finalize_opts<'a>(
        overrides: &'a DiagnosticsTable,
        source: Option<&'a str>,
        pre_checks: PreChecks<'a>,
    ) -> FinalizeOptions<'a> {
        FinalizeOptions {
            overrides,
            validate_lint_pass_expects: false,
            unresolved_ffi_checked: true,
            native_types_read: true,
            source,
            pre_checks,
        }
    }

    /// A near-miss divider is appended after the `[diagnostics]` table, so a
    /// project that promotes the `lint` category cannot turn it into a
    /// build-breaking error (BT-5911: `beamtalk lint` used to append it
    /// before the table).
    #[test]
    fn finalize_appends_near_miss_dividers_after_the_table() {
        let source = "// == Short ==\nx := 1\n";
        let (module, parse_diags) = parse(lex_with_eof(source));
        let mut table = DiagnosticsTable::new();
        table.insert(DiagnosticCategory::Lint, DiagnosticSeverityOverride::Error);
        let out = finalize_diagnostics(
            &module,
            parse_diags,
            finalize_opts(&table, Some(source), PreChecks::default()),
        );
        let dividers: Vec<_> = out
            .iter()
            .filter(|d| d.message.contains("divider"))
            .collect();
        assert!(
            !dividers.is_empty(),
            "expected a divider diagnostic: {out:?}"
        );
        assert!(
            dividers.iter().all(|d| d.severity != Severity::Error),
            "a divider must never be promoted: {dividers:?}"
        );
    }

    /// Diagnostics in `PreChecks::extra` (`@primitive` validation, package
    /// class errors in the compiler port) go through the same table as every
    /// other diagnostic (BT-5911: the port used to append them afterwards).
    #[test]
    fn finalize_applies_the_table_to_extra_pre_check_diagnostics() {
        let (module, _) = parse(lex_with_eof("x := 1"));
        let mut table = DiagnosticsTable::new();
        table.insert(DiagnosticCategory::Dnu, DiagnosticSeverityOverride::Off);
        let out = finalize_diagnostics(
            &module,
            Vec::new(),
            finalize_opts(
                &table,
                None,
                PreChecks {
                    extra: vec![dnu_diagnostic(Severity::Warning)],
                    ..Default::default()
                },
            ),
        );
        assert!(out.is_empty(), "{out:?}");
    }

    #[test]
    fn a_top_level_expect_covers_the_definition_below_it() {
        for definition in [
            "Object subclass: D\n  b => 2\n",
            "Protocol define: P\n  one -> Integer\n",
            "type Num = Integer\n",
        ] {
            let source = format!("@expect type\n{definition}\nx := 1\n");
            let (module, _) = parse(lex_with_eof(&source));
            let at = u32::try_from(source.find(definition).unwrap()).unwrap();
            let name = |offset: usize| {
                let start = at + u32::try_from(offset).unwrap();
                Span::new(start, start + 1)
            };
            let x = u32::try_from(source.find("x :=").unwrap()).unwrap();
            let warning = |span| {
                let mut d = Diagnostic::warning("w", span);
                d.category = Some(DiagnosticCategory::Type);
                d
            };

            // On the first line of the definition: covered.
            let mut diagnostics = vec![warning(name(0)), warning(Span::new(x, x + 1))];
            apply_expect_directives(&module, &mut diagnostics);
            assert_eq!(diagnostics, vec![warning(Span::new(x, x + 1))], "{source}");

            // Nothing on the definition: stale, and the statement below keeps its own.
            let mut diagnostics = vec![warning(Span::new(x, x + 1))];
            apply_expect_directives(&module, &mut diagnostics);
            assert_eq!(diagnostics.len(), 2, "{source}: {diagnostics:?}");
            assert!(
                diagnostics[1].message.starts_with("stale @expect"),
                "{source}"
            );
        }
    }

    #[test]
    fn a_top_level_expect_covers_a_class_header_and_not_its_members() {
        let source = "@expect type\n@expect dnu\nObject subclass: D\n  b => 2\n";
        let (module, _) = parse(lex_with_eof(source));
        let class = &module.classes[0];
        let warning = |span, category| {
            let mut d = Diagnostic::warning("w", span);
            d.category = Some(category);
            d
        };
        let mut diagnostics = vec![
            warning(class.span, DiagnosticCategory::Type),
            warning(class.name.span, DiagnosticCategory::Dnu),
            warning(class.methods[0].span, DiagnosticCategory::Type),
        ];
        apply_expect_directives(&module, &mut diagnostics);
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        assert_eq!(diagnostics[0].span, class.methods[0].span);
    }

    #[test]
    fn a_stacked_expect_knows_the_method_below_holds_a_block() {
        let source = "@expect dead_assignment\n@expect type\n\
                      Integer >> m => #(1, 2) do: [:x | y := x]\n";
        let (module, parse_diags) = parse(lex_with_eof(source));
        assert!(parse_diags.is_empty(), "{parse_diags:?}");
        let mut diagnostics = Vec::new();
        apply_expect_directives_impl(&module, &mut diagnostics, LINT_PASS_ONLY_CATEGORIES);
        assert!(
            !diagnostics
                .iter()
                .any(|d| d.message.contains("dead_assignment")),
            "{diagnostics:?}"
        );
    }

    /// A compile of a file folds `Foo >> m` into `Foo` before this pass.
    #[test]
    fn a_stacked_expect_covers_a_method_folded_into_its_class() {
        for side in ["Foo >> m", "Foo class >> m"] {
            let source = format!(
                "Object subclass: Foo\n  a => 1\n\n@expect dnu\n@expect type\n\
                 {side} => self frobnicate\n\nObject subclass: Bar\n  b => 2\n"
            );
            let (mut module, parse_diags) = parse(lex_with_eof(&source));
            assert!(parse_diags.is_empty(), "{parse_diags:?}");
            crate::compilation::same_file_fold::fold_same_file_extensions(&mut module);
            assert!(module.method_definitions.is_empty(), "{side} is folded");
            let send = u32::try_from(source.find("self frobnicate").unwrap()).unwrap();
            let mut diagnostics = vec![
                Diagnostic::hint("no such method", Span::new(send, send + 15))
                    .with_category(DiagnosticCategory::Dnu),
            ];
            apply_expect_directives(&module, &mut diagnostics);
            assert!(diagnostics.is_empty(), "{side}: {diagnostics:?}");
        }
    }

    /// An `@expect` above a `uses:` line applies to it (BT-7123).
    #[test]
    fn an_expect_above_a_uses_line_suppresses_its_diagnostics() {
        let source = "Object subclass: A\n  @expect dnu\n  uses: P\n";
        let (module, parse_diags) = parse(lex_with_eof(source));
        assert!(parse_diags.is_empty(), "{parse_diags:?}");
        let mut diagnostics = vec![Diagnostic {
            span: module.classes[0].uses[0].span,
            ..dnu_diagnostic(Severity::Hint)
        }];
        apply_expect_directives(&module, &mut diagnostics);
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
    }

    /// Without the types of Erlang functions, a directive that a type-derived
    /// finding could satisfy is left alone; others are still judged.
    #[test]
    fn an_expect_that_erlang_types_could_satisfy_is_not_stale_without_them() {
        let source = "@expect type\nx := 1\n@expect dnu\ny := 2\n\
                      @expect all\nz := 3\n@expect arity_mismatch\nw := 4\n\
                      @expect type_annotation\nv := 5\n";
        let (module, _) = parse(lex_with_eof(source));
        for (native_types_read, expected) in [(true, 5), (false, 1)] {
            let overrides = DiagnosticsTable::new();
            let mut options = finalize_opts(&overrides, None, PreChecks::default());
            options.native_types_read = native_types_read;
            let stale = finalize_diagnostics(&module, Vec::new(), options)
                .into_iter()
                .filter(|d| d.message.contains("stale @expect"))
                .count();
            assert_eq!(stale, expected, "types read: {native_types_read}");
        }
    }

    /// An error the directive did meet is explained even when another
    /// category could not be judged.
    #[test]
    fn an_expect_over_an_error_is_explained_without_erlang_types() {
        let (module, _) = parse(lex_with_eof("@expect all\nx := 1\n"));
        let span = module.expressions[1].expression.span();
        let overrides = DiagnosticsTable::new();
        let mut options = finalize_opts(&overrides, None, PreChecks::default());
        options.native_types_read = false;
        let error = Diagnostic::error("broken", span);
        let out = finalize_diagnostics(&module, vec![error], options);
        assert!(
            out.iter()
                .any(|d| d.message.starts_with("@expect cannot suppress an error")),
            "{out:?}"
        );
    }

    /// `build` cannot judge `dead_assignment` around a block, so it cannot
    /// call a list naming it stale; `lint` can.
    #[test]
    fn a_list_naming_a_category_that_cannot_be_judged_is_not_stale() {
        let source = "@expect dead_assignment, dnu\nflag ifTrue: [x := 1]\n";
        let (module, _) = parse(lex_with_eof(source));
        for (validate_lint_pass_expects, expected) in [(true, 1), (false, 0)] {
            let overrides = DiagnosticsTable::new();
            let mut options = finalize_opts(&overrides, None, PreChecks::default());
            options.validate_lint_pass_expects = validate_lint_pass_expects;
            let stale = finalize_diagnostics(&module, Vec::new(), options)
                .into_iter()
                .filter(|d| d.message.contains("stale @expect"))
                .count();
            assert_eq!(stale, expected, "lint ran: {validate_lint_pass_expects}");
        }
    }

    /// Stdlib shadowing is a pre-check, so it is subject to the table too.
    #[test]
    fn finalize_runs_stdlib_shadowing_only_when_asked() {
        let source = "Object subclass: Integer\n  foo => 42";
        let (module, parse_diags) = parse(lex_with_eof(source));
        let table = DiagnosticsTable::new();
        let shadows = |pre_checks: PreChecks<'_>| {
            finalize_diagnostics(
                &module,
                parse_diags.clone(),
                finalize_opts(&table, None, pre_checks),
            )
            .iter()
            .any(|d| d.message.contains("conflicts with a stdlib class"))
        };
        assert!(!shadows(PreChecks::default()));
        assert!(shadows(PreChecks {
            stdlib_shadowing: true,
            ..Default::default()
        }));
    }

    #[test]
    fn parse_diagnostics_table_absent_is_empty() {
        let table = parse_diagnostics_table(None).unwrap();
        assert!(table.is_empty());
    }

    #[test]
    fn parse_diagnostics_table_all_categories() {
        let toml_str = r#"
dnu = "hint"
type = "hint"
unused = "warn"
empty-body = "error"
lint = "off"
dead-assignment = "warn"
actor-new = "error"
visibility = "error"
unresolved-class = "warn"
unresolved-ffi = "warn"
arity-mismatch = "warn"
type-annotation = "hint"
inheritance = "error"
sendability = "hint"
native-declaration-location = "error"
file-class-name-mismatch = "error"
definite-assignment = "error"
unguarded-late-read = "error"
match-arm-block = "off"
class-method-process-resource = "off"
actor-state-abroad = "off"
ffi-nested-string = "off"
binary-string-compare = "off"
cascade-drops-update = "off"
discarded-update = "off"
handleinfo-no-catch-all = "error"
pending-call-unanswered = "error"
raw-message-unseen = "error"
narrowing-cast = "lint"
long-line = "off"
"#;
        let value: toml::Value = toml::from_str(toml_str).unwrap();
        let table = parse_diagnostics_table(Some(&value)).unwrap();
        assert_eq!(table.len(), DIAGNOSTIC_CATEGORY_ORDER.len());
        assert_eq!(
            table[&DiagnosticCategory::Dnu],
            DiagnosticSeverityOverride::Hint
        );
        assert_eq!(
            table[&DiagnosticCategory::Inheritance],
            DiagnosticSeverityOverride::Error
        );
        assert_eq!(
            table[&DiagnosticCategory::DefiniteAssignment],
            DiagnosticSeverityOverride::Error
        );
        assert_eq!(
            table[&DiagnosticCategory::LongLine],
            DiagnosticSeverityOverride::Off
        );
    }

    #[test]
    fn diagnostic_category_order_covers_every_configurable_category() {
        let mut ordered: Vec<_> = DIAGNOSTIC_CATEGORY_ORDER.to_vec();
        ordered.sort_unstable();
        let mut configurable: Vec<_> = DiagnosticCategory::ALL
            .iter()
            .copied()
            .filter(|c| c.config_key().is_some())
            .collect();
        configurable.sort_unstable();
        assert_eq!(ordered, configurable);
    }

    #[test]
    fn diagnostic_category_table_keys_name_their_category() {
        // Each `[diagnostics]` key spells its category's variant name
        // (hyphens dropped, case-folded), and no key or category repeats —
        // so a new row can't silently point a key at the wrong category.
        let mut keys = std::collections::BTreeSet::new();
        let mut categories = std::collections::BTreeSet::new();
        for (key, category) in diagnostic_category_table() {
            assert_eq!(
                key.replace('-', ""),
                format!("{category:?}").to_lowercase(),
                "key `{key}` does not spell {category:?}"
            );
            assert!(keys.insert(key), "duplicate key `{key}`");
            assert!(
                categories.insert(category),
                "duplicate category {category:?}"
            );
            assert_eq!(diagnostic_category_from_kebab(key), Some(category));
        }
    }

    #[test]
    fn parse_diagnostics_table_rejects_unknown_category() {
        let value: toml::Value = toml::from_str("not-a-category = \"warn\"").unwrap();
        let err = parse_diagnostics_table(Some(&value)).unwrap_err();
        assert!(
            err.to_string().contains("unknown category"),
            "should mention unknown category: {err}"
        );
    }

    #[test]
    fn parse_diagnostics_table_rejects_invalid_severity() {
        let value: toml::Value = toml::from_str("dnu = \"critical\"").unwrap();
        let err = parse_diagnostics_table(Some(&value)).unwrap_err();
        assert!(
            err.to_string().contains("invalid diagnostic severity"),
            "should mention invalid severity: {err}"
        );
    }

    #[test]
    fn parse_diagnostics_table_rejects_non_string_value() {
        let value: toml::Value = toml::from_str("dnu = 42").unwrap();
        let err = parse_diagnostics_table(Some(&value)).unwrap_err();
        assert!(
            err.to_string().contains("severity string"),
            "should mention expected string type: {err}"
        );
    }

    #[test]
    fn parse_diagnostics_table_from_manifest_toml_extracts_section() {
        let manifest = r#"
[package]
name = "my_app"
version = "0.1.0"

[diagnostics]
dnu = "error"
"#;
        let table = parse_diagnostics_table_from_manifest_toml(manifest).unwrap();
        assert_eq!(table.len(), 1);
        assert_eq!(
            table[&DiagnosticCategory::Dnu],
            DiagnosticSeverityOverride::Error
        );
    }

    #[test]
    fn parse_diagnostics_table_from_manifest_toml_no_section_is_empty() {
        let manifest = "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n";
        let table = parse_diagnostics_table_from_manifest_toml(manifest).unwrap();
        assert!(table.is_empty());
    }

    #[test]
    fn parse_diagnostics_table_from_manifest_toml_rejects_invalid_toml() {
        let err = parse_diagnostics_table_from_manifest_toml("not [ valid toml").unwrap_err();
        assert!(
            matches!(err, DiagnosticsTableError::InvalidToml(_)),
            "expected InvalidToml, got {err:?}"
        );
    }

    #[test]
    fn parse_package_name_from_manifest_toml_extracts_name() {
        let manifest = "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n";
        assert_eq!(
            parse_package_name_from_manifest_toml(manifest),
            Some("my_app".to_string())
        );
    }

    #[test]
    fn parse_package_name_from_manifest_toml_missing_package_table_is_none() {
        assert_eq!(
            parse_package_name_from_manifest_toml("[diagnostics]\ndnu = \"error\"\n"),
            None
        );
    }

    #[test]
    fn parse_package_name_from_manifest_toml_non_string_name_is_none() {
        assert_eq!(
            parse_package_name_from_manifest_toml("[package]\nname = 42\n"),
            None
        );
    }

    #[test]
    fn parse_package_name_from_manifest_toml_invalid_toml_is_none() {
        assert_eq!(
            parse_package_name_from_manifest_toml("not [ valid toml"),
            None
        );
    }

    #[test]
    fn apply_diagnostics_table_empty_table_is_noop() {
        let diags = vec![dnu_diagnostic(Severity::Hint)];
        let table = DiagnosticsTable::new();
        let result = apply_diagnostics_table(diags.clone(), &table);
        assert_eq!(result.len(), diags.len());
        assert_eq!(result[0].severity, Severity::Hint);
    }

    #[test]
    fn apply_diagnostics_table_off_drops_diagnostic() {
        let diags = vec![dnu_diagnostic(Severity::Hint)];
        let mut table = DiagnosticsTable::new();
        table.insert(DiagnosticCategory::Dnu, DiagnosticSeverityOverride::Off);
        let result = apply_diagnostics_table(diags, &table);
        assert!(result.is_empty());
    }

    #[test]
    fn apply_diagnostics_table_error_promotes_severity() {
        let diags = vec![dnu_diagnostic(Severity::Hint)];
        let mut table = DiagnosticsTable::new();
        table.insert(DiagnosticCategory::Dnu, DiagnosticSeverityOverride::Error);
        let result = apply_diagnostics_table(diags, &table);
        assert_eq!(result.len(), 1);
        assert_eq!(result[0].severity, Severity::Error);
    }

    #[test]
    fn apply_diagnostics_table_escalates_definite_assignment_warning_to_error() {
        // ADR 0124 §6: a Value-heavy codebase can escalate the Warning-tier
        // definite-assignment advisory to a hard Error via `[diagnostics]`
        // (the same generic Rule 3 escalation every category gets — no
        // per-category wiring needed beyond the category existing).
        let mut diag = Diagnostic::warning("test definite assignment", Span::new(0, 1));
        diag.category = Some(DiagnosticCategory::DefiniteAssignment);
        let mut table = DiagnosticsTable::new();
        table.insert(
            DiagnosticCategory::DefiniteAssignment,
            DiagnosticSeverityOverride::Error,
        );
        let result = apply_diagnostics_table(vec![diag], &table);
        assert_eq!(result.len(), 1);
        assert_eq!(result[0].severity, Severity::Error);
    }

    #[test]
    fn apply_diagnostics_table_never_touches_existing_hard_error() {
        // Severity floor: a hard structural Error (e.g. ActorNew) must never
        // be de-escalated by a table entry, even "off".
        let diags = vec![dnu_diagnostic(Severity::Error)];
        let mut table = DiagnosticsTable::new();
        table.insert(DiagnosticCategory::Dnu, DiagnosticSeverityOverride::Off);
        let result = apply_diagnostics_table(diags, &table);
        assert_eq!(result.len(), 1, "hard Error must survive an 'off' entry");
        assert_eq!(result[0].severity, Severity::Error);
    }

    #[test]
    fn load_diagnostics_table_for_root_missing_manifest_is_empty() {
        let dir = tempfile::tempdir().unwrap();
        let table = load_diagnostics_table_for_root(dir.path());
        assert!(table.is_empty());
    }

    #[test]
    fn load_diagnostics_table_for_root_invalid_toml_is_empty() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("beamtalk.toml"), "not [ valid toml").unwrap();
        let table = load_diagnostics_table_for_root(dir.path());
        assert!(table.is_empty());
    }

    #[test]
    fn load_diagnostics_table_for_root_manifest_without_diagnostics_section_is_empty() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(
            dir.path().join("beamtalk.toml"),
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let table = load_diagnostics_table_for_root(dir.path());
        assert!(table.is_empty());
    }

    #[test]
    fn load_diagnostics_table_for_root_io_error_other_than_not_found_is_empty() {
        // Place a directory where beamtalk.toml would live to trigger EISDIR
        // (a non-NotFound I/O error), exercising the warn-and-return branch.
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir(dir.path().join("beamtalk.toml")).unwrap();
        let table = load_diagnostics_table_for_root(dir.path());
        assert!(table.is_empty());
    }

    #[test]
    fn load_diagnostics_table_for_root_valid_diagnostics_section_is_parsed() {
        let dir = tempfile::tempdir().unwrap();
        let manifest =
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n\n[diagnostics]\ndnu = \"error\"\n";
        std::fs::write(dir.path().join("beamtalk.toml"), manifest).unwrap();
        let table = load_diagnostics_table_for_root(dir.path());
        assert_eq!(table.len(), 1);
        assert_eq!(
            table[&DiagnosticCategory::Dnu],
            DiagnosticSeverityOverride::Error
        );
    }

    // ── @expect staleness scoped to lint-vs-non-lint categories ───

    /// Plain `apply_expect_directives` (used by `beamtalk lint`, which always
    /// runs `beamtalk_lint::run_lint_passes` first) validates every category
    /// — with no matching diagnostic, `@expect dead_assignment` is genuinely
    /// stale. Mirrors `beamtalk-language-service`'s pre-existing
    /// `expect_dead_assignment_stale_when_no_diagnostic` (same source), kept
    /// here as the baseline the next test's fixed behavior contrasts with.
    #[test]
    fn apply_expect_directives_dead_assignment_stale_when_no_diagnostic() {
        let source = "@expect dead_assignment\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        apply_expect_directives(&module, &mut diagnostics);

        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect")),
            "plain apply_expect_directives should flag dead_assignment stale \
             when no diagnostic exists, got: {diagnostics:?}"
        );
    }

    /// ADR 0130 §Migration Path: `@expect stored_closure` still parses (the
    /// category is deprecated and parse-only) and, since nothing produces a
    /// matching diagnostic any more, becomes an ordinary stale-expectation
    /// warning rather than a parse error.
    #[test]
    fn expect_stored_closure_parses_and_is_reported_stale_warning() {
        let source = "@expect stored_closure\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        assert!(
            parse_diags.is_empty(),
            "`@expect stored_closure` must still parse, got: {parse_diags:?}"
        );
        let mut diagnostics = parse_diags;
        apply_expect_directives_excluding_lint_only(&module, &mut diagnostics);

        let stale: Vec<_> = diagnostics
            .iter()
            .filter(|d| d.message.contains("stale @expect stored_closure"))
            .collect();
        assert_eq!(stale.len(), 1, "got: {diagnostics:?}");
        assert_eq!(stale[0].severity, Severity::Warning);
    }

    /// ADR 0153 (BT-5154): a manifest that still sets a removed lint's
    /// `[diagnostics]` key keeps parsing; the key is ignored.
    #[test]
    fn removed_class_variable_lint_keys_are_ignored() {
        let value: toml::Value = toml::from_str(
            "class-state-abroad = \"off\"\nclass-process-ffi = \"off\"\n\
             class-var-reflection-shadowing = \"off\"\nextension-conflict = \"off\"\n\
             deprecation = \"off\"\nshadowed-class = \"off\"\ndnu = \"off\"",
        )
        .unwrap();
        let table = parse_diagnostics_table(Some(&value)).unwrap();
        assert_eq!(table.len(), 1, "{table:?}");
    }

    /// ADR 0153 (BT-5154): the removed class-variable lints' `@expect` names
    /// still parse and are reported stale, like `stored_closure`.
    #[test]
    fn expect_removed_class_variable_lint_names_parse_and_are_reported_stale() {
        for name in [
            "class_state_abroad",
            "class_process_ffi",
            "class_var_reflection_shadowing",
            "deprecation",
            "shadowed_class",
        ] {
            let source = format!("@expect {name}\n42");
            let (module, parse_diags) = parse(lex_with_eof(&source));
            assert!(parse_diags.is_empty(), "{name}: {parse_diags:?}");
            assert!(!ExpectCategory::valid_names().contains(&name), "{name}");
            let mut diagnostics = parse_diags;
            apply_expect_directives_excluding_lint_only(&module, &mut diagnostics);
            let stale = diagnostics
                .iter()
                .filter(|d| d.message.contains(&format!("stale @expect {name}")))
                .count();
            assert_eq!(stale, 1, "{name}: {diagnostics:?}");
        }
    }

    /// `beamtalk build`/`beamtalk test`/the LSP/the REPL never run
    /// `beamtalk_lint::run_lint_passes`, so a `DeadBlockAssignmentPass`
    /// diagnostic can never appear in their diagnostics list. An `@expect
    /// dead_assignment` whose target contains a block literal — the only
    /// shape that pass can apply to — must be silently left alone (neither
    /// stale nor satisfied) by `apply_expect_directives_excluding_lint_only`,
    /// unlike plain `apply_expect_directives` (previous test), which
    /// correctly flags the identical source stale since it assumes the lint
    /// pass ran.
    #[test]
    fn apply_expect_directives_excluding_lint_only_does_not_flag_dead_assignment_stale() {
        let source = "@expect dead_assignment\n[42] value";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        apply_expect_directives_excluding_lint_only(&module, &mut diagnostics);

        assert!(
            !diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect")),
            "apply_expect_directives_excluding_lint_only must not flag a \
             block-literal target as stale, got: {diagnostics:?}"
        );
    }

    /// `DiagnosticCategory::DeadAssignment` is not
    /// exclusively lint-pass-only — `analyse_full`'s own
    /// `warn_assignment_in_match_arms` also produces it, for an assignment
    /// inside a `match:` arm, and every caller already runs that check. A
    /// `@expect dead_assignment` whose target contains no block literal at
    /// all (so it can't possibly be the lint-only stored-block shape) must
    /// still be flagged stale by `apply_expect_directives_excluding_lint_only`
    /// when nothing matches it — exactly like plain `apply_expect_directives`
    /// — because there's no reason it could only be satisfiable by a check
    /// this invocation doesn't run.
    #[test]
    fn apply_expect_directives_excluding_lint_only_still_flags_dead_assignment_stale_without_a_block()
     {
        let source = "@expect dead_assignment\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        apply_expect_directives_excluding_lint_only(&module, &mut diagnostics);

        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect")),
            "a dead_assignment @expect on a target with no block literal \
             (e.g. the match-arm shape analyse_full already checks) should \
             still be flagged stale, got: {diagnostics:?}"
        );
    }

    /// This scoping applies only to categories that are genuinely lint-only: a
    /// category `beamtalk build` DOES check via `analyse_full` (`dnu`, here)
    /// must still be validated for staleness by the excluding variant, same
    /// as plain `apply_expect_directives` — only the
    /// [`LINT_PASS_ONLY_CATEGORIES`] entries (`dead_assignment`, `lint`) are
    /// exempted.
    #[test]
    fn apply_expect_directives_excluding_lint_only_still_flags_other_categories_stale() {
        let source = "@expect dnu\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        apply_expect_directives_excluding_lint_only(&module, &mut diagnostics);

        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect")),
            "apply_expect_directives_excluding_lint_only should still flag a \
             non-lint-only category as stale, got: {diagnostics:?}"
        );
    }

    /// Defensive: if a `DeadAssignment` diagnostic genuinely *is* present on
    /// the `@expect`'s target expression, the excluding variant must still
    /// suppress it exactly like plain `apply_expect_directives` would — the
    /// exclusion only changes the "no matching diagnostic found" staleness
    /// verdict, never a real match.
    #[test]
    fn apply_expect_directives_excluding_lint_only_still_suppresses_a_present_dead_assignment_diagnostic()
     {
        let source = "@expect dead_assignment\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        let target_span = module.expressions.last().unwrap().expression.span();
        diagnostics.push(
            Diagnostic::lint("test dead assignment", target_span)
                .with_category(DiagnosticCategory::DeadAssignment),
        );
        apply_expect_directives_excluding_lint_only(&module, &mut diagnostics);

        assert!(
            !diagnostics
                .iter()
                .any(|d| d.category == Some(DiagnosticCategory::DeadAssignment)),
            "a real DeadAssignment diagnostic on the target expression must \
             still be suppressed, got: {diagnostics:?}"
        );
        assert!(
            !diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect")),
            "got: {diagnostics:?}"
        );
    }

    // ── `@expect unresolved_ffi` when the check was skipped (BT-4724) ──

    /// With OTP discovery unavailable the `unresolved_ffi` check never ran, so
    /// the directive cannot be validated and must not be reported stale
    /// (which `--warnings-as-errors` would turn into a failure).
    #[test]
    fn expect_unresolved_ffi_not_stale_when_check_skipped() {
        let source = "@expect unresolved_ffi\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        for exclude_lint_only in [false, true] {
            let mut diagnostics = parse_diags.clone();
            apply_expect_directives_with_ffi_check(
                &module,
                &mut diagnostics,
                exclude_lint_only,
                false,
                true,
            );
            assert!(
                !diagnostics
                    .iter()
                    .any(|d| d.message.contains("stale @expect")),
                "skipped check must not flag the directive stale, got: {diagnostics:?}"
            );
        }
    }

    /// When the check ran and found nothing, the directive is genuinely stale.
    #[test]
    fn expect_unresolved_ffi_stale_when_check_ran() {
        let source = "@expect unresolved_ffi\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        apply_expect_directives_with_ffi_check(&module, &mut diagnostics, false, true, true);
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect unresolved_ffi")),
            "got: {diagnostics:?}"
        );
    }

    // ── `@expect lint` — the other lint-pass-only category ──

    /// `beamtalk lint` (plain `apply_expect_directives`) runs every
    /// `beamtalk-lint` pass first, so an `@expect lint` with nothing to
    /// suppress is genuinely stale there.
    #[test]
    fn apply_expect_directives_lint_stale_when_no_diagnostic() {
        let source = "@expect lint\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        apply_expect_directives(&module, &mut diagnostics);

        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect lint")),
            "plain apply_expect_directives should flag @expect lint stale \
             when no diagnostic exists, got: {diagnostics:?}"
        );
    }

    /// `beamtalk build`/`test`/the LSP/the REPL never run the lint passes,
    /// so the `Lint`-category diagnostic an `@expect lint` exists to
    /// suppress (e.g. a deliberately redundant trailing `^` in a codegen
    /// fixture) can never be in their list — the directive must be left
    /// alone, not reported stale, exactly like `dead_assignment`.
    #[test]
    fn apply_expect_directives_excluding_lint_only_does_not_flag_lint_stale() {
        let source = "@expect lint\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        apply_expect_directives_excluding_lint_only(&module, &mut diagnostics);

        assert!(
            !diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect")),
            "apply_expect_directives_excluding_lint_only must leave @expect lint \
             alone, got: {diagnostics:?}"
        );
    }

    /// A real `Lint`-category diagnostic on the target is suppressed by
    /// `@expect lint` on both entry points, and only that category — a
    /// `Type` diagnostic on the same target survives.
    #[test]
    fn apply_expect_directives_lint_suppresses_only_lint_category() {
        for excluding in [false, true] {
            let source = "@expect lint\n42";
            let tokens = lex_with_eof(source);
            let (module, parse_diags) = parse(tokens);
            let mut diagnostics = parse_diags;
            let target_span = module.expressions.last().unwrap().expression.span();
            diagnostics.push(Diagnostic::lint("test style lint", target_span));
            diagnostics.push(
                Diagnostic::hint("test type", target_span).with_category(DiagnosticCategory::Type),
            );
            if excluding {
                apply_expect_directives_excluding_lint_only(&module, &mut diagnostics);
            } else {
                apply_expect_directives(&module, &mut diagnostics);
            }

            assert!(
                !diagnostics
                    .iter()
                    .any(|d| d.category == Some(DiagnosticCategory::Lint)),
                "excluding={excluding}: the Lint diagnostic must be suppressed, got: {diagnostics:?}"
            );
            assert!(
                diagnostics
                    .iter()
                    .any(|d| d.category == Some(DiagnosticCategory::Type)),
                "excluding={excluding}: @expect lint must not touch a Type diagnostic, got: {diagnostics:?}"
            );
            assert!(
                !diagnostics
                    .iter()
                    .any(|d| d.message.contains("stale @expect")),
                "excluding={excluding}: got: {diagnostics:?}"
            );
        }
    }

    // ── combined `@expect cat1, cat2` form ──

    /// The motivating case: a single expression that genuinely triggers two
    /// distinct diagnostic categories at once (e.g. an unresolved-FFI call
    /// whose return type is also inferred as Dynamic) can be fully
    /// suppressed by one `@expect unresolved_ffi, type` directive, instead
    /// of requiring an artificial second expression to attach a second
    /// `@expect` to.
    #[test]
    fn apply_expect_directives_combined_categories_suppresses_both() {
        let source = "@expect unresolved_ffi, type\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        let target_span = module.expressions.last().unwrap().expression.span();
        diagnostics.push(
            Diagnostic::warning("test unresolved ffi", target_span)
                .with_category(DiagnosticCategory::UnresolvedFfi),
        );
        diagnostics.push(
            Diagnostic::hint("test type", target_span).with_category(DiagnosticCategory::Type),
        );
        apply_expect_directives(&module, &mut diagnostics);

        assert!(
            diagnostics
                .iter()
                .all(|d| d.category != Some(DiagnosticCategory::UnresolvedFfi)
                    && d.category != Some(DiagnosticCategory::Type)),
            "both categories listed in a combined @expect should be suppressed, got: {diagnostics:?}"
        );
        assert!(
            !diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect")),
            "a combined @expect satisfied by real diagnostics must not be stale, got: {diagnostics:?}"
        );
    }

    /// A combined directive is not stale as long as *any* of its listed
    /// categories matches a real diagnostic — an unused category in the
    /// list doesn't make the whole directive stale.
    #[test]
    fn apply_expect_directives_combined_categories_not_stale_when_only_one_matches() {
        let source = "@expect unresolved_ffi, sendability\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        let target_span = module.expressions.last().unwrap().expression.span();
        diagnostics.push(
            Diagnostic::warning("test unresolved ffi", target_span)
                .with_category(DiagnosticCategory::UnresolvedFfi),
        );
        apply_expect_directives(&module, &mut diagnostics);

        assert!(
            !diagnostics
                .iter()
                .any(|d| d.message.contains("stale @expect")),
            "one matching category out of several listed must not be stale, got: {diagnostics:?}"
        );
    }

    /// When *none* of a combined directive's categories match anything, the
    /// whole directive is reported stale — and the warning names every
    /// category that was listed, not just the first.
    #[test]
    fn apply_expect_directives_combined_categories_stale_lists_all_categories() {
        let source = "@expect unused, sendability\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let mut diagnostics = parse_diags;
        apply_expect_directives(&module, &mut diagnostics);

        let stale = diagnostics
            .iter()
            .find(|d| d.message.contains("stale @expect"))
            .unwrap_or_else(|| panic!("expected a stale @expect warning, got: {diagnostics:?}"));
        assert!(
            stale.message.contains("unused") && stale.message.contains("sendability"),
            "stale warning should name every listed category, got: {}",
            stale.message
        );
    }

    /// BT-3671: a provision diagnostic (span in the protocol's file) is
    /// suppressed by an `@expect` above the provided method, matched by
    /// category; untagged diagnostics and other protocols' are untouched.
    #[test]
    fn protocol_expect_suppresses_matching_provision_diagnostic_bt_3671() {
        let source = "Protocol define: Broken\n  name -> String\n\n  @expect type\n  probe -> Integer => 3 bogus\n";
        let (module, parse_diags) = parse(lex_with_eof(source));
        assert!(parse_diags.is_empty(), "{parse_diags:?}");
        assert!(module.protocols[0].provided_methods[0].expect.is_some());

        let start = u32::try_from(source.find("bogus").unwrap()).unwrap();
        let span = Span::new(start, start + 5);
        let provision = |protocol: &str, category| {
            let mut d = Diagnostic::warning("dnu", span).with_provision_origin(protocol, "Alpha");
            d.category = Some(category);
            d
        };
        let mut diags = vec![
            provision("Broken", DiagnosticCategory::Dnu),
            provision("Broken", DiagnosticCategory::Unused),
            provision("Other", DiagnosticCategory::Dnu),
        ];
        let mut own = Diagnostic::warning("own", span);
        own.category = Some(DiagnosticCategory::Dnu);
        diags.push(own);

        apply_protocol_expect_directives(&module.protocols, &mut diags);

        // `@expect type` covers the DNU for `Broken` only.
        assert_eq!(diags.len(), 3, "{diags:?}");
        assert!(diags.iter().all(|d| {
            !(d.provision.as_ref().is_some_and(|o| o.protocol == "Broken")
                && d.category == Some(DiagnosticCategory::Dnu))
        }));
    }

    /// BT-3915: a package-local `Comparable` with an `@expect`, and a class
    /// that `uses: stdlib@Comparable` — the stdlib provision's diagnostic
    /// (stamped `package: stdlib` by analysis) is not suppressed by the local
    /// protocol's directive, even at a coinciding span; the local protocol's
    /// own provision diagnostic still is.
    #[test]
    fn local_protocol_expect_never_suppresses_a_stdlib_provision_bt_3915() {
        let source = "Protocol define: Comparable\n  < other -> Boolean\n\n  @expect type\n  probe -> Integer => 3 bogus\n";
        let (module, parse_diags) = parse(lex_with_eof(source));
        assert!(parse_diags.is_empty(), "{parse_diags:?}");
        let start = u32::try_from(source.find("bogus").unwrap()).unwrap();
        let span = Span::new(start, start + 5);
        let provision = |user: &str, stdlib: bool| {
            let mut d = Diagnostic::warning("dnu", span).with_provision_origin("Comparable", user);
            d.category = Some(DiagnosticCategory::Dnu);
            if stdlib && let Some(origin) = d.provision.as_mut() {
                origin.package = Some("stdlib".into());
            }
            d
        };
        let mut diags = vec![provision("Rank", true), provision("Local", false)];

        apply_protocol_expect_directives(&module.protocols, &mut diags);

        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(
            diags[0]
                .provision
                .as_ref()
                .and_then(|o| o.package.as_deref()),
            Some("stdlib"),
            "the stdlib provision diagnostic must survive: {diags:?}"
        );
    }

    /// A provision diagnostic must not be matched by an unrelated `@expect`
    /// in a *using* file whose spans merely coincide by offset.
    #[test]
    fn user_file_expect_ignores_provision_tagged_diagnostics_bt_3671() {
        let source = "Object subclass: Foo\n  @expect type\n  bar => 1\n";
        let (module, _) = parse(lex_with_eof(source));
        let start = u32::try_from(source.find("bar").unwrap()).unwrap();
        let mut d = Diagnostic::warning("dnu", Span::new(start, start + 3))
            .with_provision_origin("Broken", "Foo");
        d.category = Some(DiagnosticCategory::Dnu);
        let mut diags = vec![d];
        apply_expect_directives(&module, &mut diags);
        assert!(
            diags.iter().any(|d| d.provision.is_some()),
            "provision diagnostic kept: {diags:?}"
        );
    }

    /// BT-4377: the `--warnings-as-errors` verdict and the REPL whole-image
    /// recheck (`relevant_image_diagnostic/1` in `beamtalk_recheck.erl`) are
    /// both pinned to one shared severity × category → verdict corpus. The
    /// Erlang half is
    /// `beamtalk_recheck_tests:relevant_image_diagnostic_matches_shared_corpus_test/0`.
    #[test]
    fn live_recheck_verdict_matches_shared_corpus() {
        use crate::source_analysis::category_name;

        let corpus = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(
            "../../runtime/apps/beamtalk_workspace/test/fixtures/live_recheck_verdict_conformance.json",
        );
        let raw = std::fs::read_to_string(&corpus).expect("read verdict corpus");
        let rows: Vec<serde_json::Value> = serde_json::from_str(&raw).expect("JSON array");
        assert!(!rows.is_empty());

        let severities = [
            Severity::Error,
            Severity::Warning,
            Severity::Hint,
            Severity::Lint,
        ];
        let categories = [
            DiagnosticCategory::Dnu,
            DiagnosticCategory::Type,
            DiagnosticCategory::UnresolvedClass,
            DiagnosticCategory::Lint,
        ];
        for row in &rows {
            let sev_str = row["severity"].as_str().expect("row.severity");
            let severity = *severities
                .iter()
                .find(|s| s.as_str() == sev_str)
                .unwrap_or_else(|| panic!("unknown severity {sev_str:?}"));
            let category = row["category"].as_str().map(|name| {
                *categories
                    .iter()
                    .find(|c| category_name(**c) == name)
                    .unwrap_or_else(|| panic!("unknown category {name:?}"))
            });
            let mut diag = Diagnostic::hint("corpus row", Span::default());
            diag.severity = severity;
            diag.category = category;
            let expected = row["verdict"].as_str().expect("row.verdict");
            assert_eq!(
                live_recheck_verdict(&diag).as_str(),
                expected,
                "verdict for {row}"
            );
            assert_eq!(
                is_live_recheck_failure(&diag),
                expected != "pass",
                "gate for {row}"
            );
        }
    }

    // ── Default-off categories (BT-4719) ───────────────────────────────────

    #[test]
    fn narrowing_cast_dropped_by_default_and_when_off() {
        let diag = || {
            Diagnostic::lint("cast", Span::default())
                .with_category(DiagnosticCategory::NarrowingCast)
        };
        let empty = DiagnosticsTable::new();
        assert!(apply_diagnostics_table(vec![diag()], &empty).is_empty());
        let mut off = DiagnosticsTable::new();
        off.insert(
            DiagnosticCategory::NarrowingCast,
            DiagnosticSeverityOverride::Off,
        );
        assert!(apply_diagnostics_table(vec![diag()], &off).is_empty());
    }

    #[test]
    fn narrowing_cast_enabled_and_raised_via_table() {
        let diag = Diagnostic::lint("cast", Span::default())
            .with_category(DiagnosticCategory::NarrowingCast);
        let mut lint = DiagnosticsTable::new();
        lint.insert(
            DiagnosticCategory::NarrowingCast,
            DiagnosticSeverityOverride::Lint,
        );
        let out = apply_diagnostics_table(vec![diag.clone()], &lint);
        assert_eq!(out.len(), 1);
        assert_eq!(out[0].severity, Severity::Lint);
        let mut warn = DiagnosticsTable::new();
        warn.insert(
            DiagnosticCategory::NarrowingCast,
            DiagnosticSeverityOverride::Warn,
        );
        assert_eq!(
            apply_diagnostics_table(vec![diag], &warn)[0].severity,
            Severity::Warning
        );
    }

    #[test]
    fn narrowing_cast_key_parses_from_manifest() {
        let table = parse_diagnostics_table_from_manifest_toml(
            "[diagnostics]\nnarrowing-cast = \"warn\"\n",
        )
        .unwrap();
        assert_eq!(
            table[&DiagnosticCategory::NarrowingCast],
            DiagnosticSeverityOverride::Warn
        );
    }

    // ── BT-5725: `@expect` never removes an error ──────────────────────────

    /// Every diagnostic category, plus none.
    fn all_diagnostic_categories() -> Vec<Option<DiagnosticCategory>> {
        DiagnosticCategory::ALL
            .iter()
            .copied()
            .map(Some)
            .chain([None])
            .collect()
    }

    /// The general rule (BT-5725): for every `@expect` category (including
    /// `all`) and every diagnostic category, an `Error` inside the directive's
    /// target survives, at statement level and at method level. Suppression
    /// depends only on severity, category and span, so this covers every
    /// error the analyser can emit.
    #[test]
    fn expect_never_removes_an_error() {
        use crate::source_analysis::Severity;
        let sources = [
            // statement-level directive over `x foo`
            "Object subclass: Foo\n  bar =>\n    @expect CAT\n    x foo\n",
            // method-level directive
            "Object subclass: Foo\n  @expect CAT\n  bar => x foo\n",
        ];
        for src_template in sources {
            for &expect_cat in ExpectCategory::ALL {
                let src = src_template.replace("CAT", expect_cat.as_str());
                let module = crate::test_helpers::test_support::parse_ok(&src);
                let target = Span::new(
                    u32::try_from(src.rfind("x foo").unwrap()).unwrap(),
                    u32::try_from(src.rfind("x foo").unwrap() + 5).unwrap(),
                );
                for diag_cat in all_diagnostic_categories() {
                    let mut error = Diagnostic::error("boom", target);
                    error.category = diag_cat;
                    let mut diags = vec![error];
                    apply_expect_directives(&module, &mut diags);
                    assert!(
                        diags
                            .iter()
                            .any(|d| d.severity == Severity::Error && d.message == "boom"),
                        "`@expect {}` removed an error of category {diag_cat:?}: {diags:?}",
                        expect_cat.as_str()
                    );
                }
            }
        }
    }

    /// The same directives still remove a warning of a matching category,
    /// so the rule is about severity, not a broken matcher.
    #[test]
    fn expect_still_removes_a_matching_warning() {
        let src = "Object subclass: Foo\n  bar =>\n    @expect type\n    x foo\n";
        let module = crate::test_helpers::test_support::parse_ok(src);
        let start = u32::try_from(src.rfind("x foo").unwrap()).unwrap();
        let mut diags = vec![
            Diagnostic::warning("soft", Span::new(start, start + 5))
                .with_category(DiagnosticCategory::Type),
        ];
        apply_expect_directives(&module, &mut diags);
        assert!(diags.is_empty(), "{diags:?}");
    }

    /// A default-off lint is gone before `@expect` is applied, so it does not
    /// keep an `@expect all` from being reported as stale.
    #[test]
    fn expect_does_not_count_a_default_off_lint() {
        let src = "Object subclass: Foo\n  bar =>\n    @expect all\n    x foo\n";
        let module = crate::test_helpers::test_support::parse_ok(src);
        let start = u32::try_from(src.rfind("x foo").unwrap()).unwrap();
        let lint = Diagnostic::lint("cast", Span::new(start, start + 5))
            .with_category(DiagnosticCategory::NarrowingCast);
        let out = finalize_diagnostics(
            &module,
            vec![lint],
            FinalizeOptions {
                overrides: &DiagnosticsTable::new(),
                validate_lint_pass_expects: true,
                unresolved_ffi_checked: true,
                native_types_read: true,
                source: None,
                pre_checks: PreChecks::default(),
            },
        );
        assert!(
            out.iter().any(|d| d.message.contains("stale"))
                && out.iter().all(|d| d.message != "cast"),
            "{out:?}"
        );
    }
}
