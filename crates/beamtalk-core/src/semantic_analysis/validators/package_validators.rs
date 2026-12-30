// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Package qualifier validation (ADR 0070, Phase 2).
//!
//! **DDD Context:** Semantic Analysis
//!
//! Validates that package qualifiers in `ClassReference` nodes and
//! `StandaloneMethodDefinition` targets, `uses: pkg@Proto` lines and the
//! bodies of a protocol's provided methods name a known package (a declared
//! dependency, the current package or the stdlib), and that a qualified class
//! name is not that of another package's class (BT-7121).

use super::structural_validators::is_resolver_known_type_name;
use crate::ast::{Expression, Identifier, Module, TypeParamDecl};
use crate::ast_walker::{for_each_class_name_in_types, walk_expression};
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::near_names::{near_names, no_class_message, with_near_names};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::removed_names::{RemovedClass, removed_class};
use crate::semantic_analysis::trait_expansion::{known_package, missing_protocol_diagnostic};
use crate::source_analysis::{Diagnostic, DiagnosticCategory, DiagnosticSubject, Span};
use ecow::{EcoString, eco_format};
use std::collections::HashSet;

/// The one "Unknown package" error every qualifier site reports (ADR 0070):
/// `message` says where the qualifier was written, the span and the hint are
/// the same for all of them.
fn unknown_package_diagnostic(pkg: &Identifier, message: String) -> Diagnostic {
    Diagnostic::error(message, pkg.span).with_hint(format!(
        "Add '{}' to [dependencies] in beamtalk.toml",
        pkg.name
    ))
}

/// The hint for `pkg@name` when `name` is the `what` of the package `owner`.
fn other_package_hint(pkg: &Identifier, name: &Identifier, owner: &str, what: &str) -> String {
    format!(
        "The {what} {0} is from package '{owner}', not '{1}'. Write {0} or {owner}@{0} for it",
        name.name, pkg.name
    )
}

/// Validates all package qualifiers in the module against known dependencies.
///
/// `module` must be the module as written, not its flattened form: a
/// `uses:`d provision is spliced into each using class, and would be checked
/// again there (and, when the protocol is in another file, reported against
/// the wrong file).
///
/// Emits an error for each package qualifier that doesn't match a known
/// package, for each qualified name of a class that is known to be another
/// package's (BT-7121), and for each name that its package doesn't have
/// (BT-7434). The last one is an error, as in a type, and not the warning that an
/// unknown bare name gets: the package is named, and its classes are all known.
/// Where they may not be ([`Unknown`]) it is a warning, or nothing.
/// Build the `known_packages` set with
/// [`known_qualifier_packages`](crate::semantic_analysis::known_qualifier_packages):
/// the `[dependencies]` of `beamtalk.toml`, the package itself and the stdlib.
///
/// Without `known_packages` (single-file scripts, a manifest-less directory, the
/// prompt) a class of another package is left to the run-time check, except as a
/// superclass: one whose package the compiler does not know is checked when the
/// class is registered (BT-7134).
pub fn check_package_qualifiers(
    module: &Module,
    names: &PackageNames<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    // Check class references in top-level expressions
    for stmt in &module.expressions {
        check_expression_packages(&stmt.expression, module, names, diagnostics);
    }

    // Check class references within class definitions
    for class in &module.classes {
        // Check superclass if it has a package qualifier
        if let (Some(pkg), Some(superclass)) = (&class.superclass_package, &class.superclass) {
            diagnostics.extend(names.error(pkg, superclass, Position::Superclass, module));
        }

        // `uses: pkg@Proto` names a package too (BT-4929).
        for use_ in &class.uses {
            if let Some(pkg) = &use_.package
                && names.is_unknown_package(pkg)
            {
                // The flattener reports an unresolvable `uses:` as "no source
                // available" (or "unknown protocol"). For a package nobody
                // declared that is the same mistake, so the more precise
                // "Unknown package" replaces it instead of adding to it.
                // Built by the flattener's own constructor, so the two cannot
                // drift apart.
                let flattener_error = missing_protocol_diagnostic(use_);
                diagnostics.retain(|d| *d != flattener_error);
                diagnostics.push(unknown_package_diagnostic(
                    pkg,
                    format!(
                        "Unknown package '{}' in protocol reference '{}@{}'",
                        pkg.name, pkg.name, use_.protocol.name
                    ),
                ));
            }
        }

        // Check expressions in method bodies
        for method in &class.methods {
            for stmt in &method.body {
                check_expression_packages(&stmt.expression, module, names, diagnostics);
            }
        }

        for method in &class.class_methods {
            for stmt in &method.body {
                check_expression_packages(&stmt.expression, module, names, diagnostics);
            }
        }

        // Check state variable default values
        for state in &class.state {
            if let Some(ref default) = state.default_value {
                check_expression_packages(default, module, names, diagnostics);
            }
        }
    }

    // Provided-method bodies in a protocol's own file (BT-4929). `module` is
    // the module as written (see `analyse_full`'s Phase 7), so a body is seen
    // here once; the copies the flattener splices into each using class's
    // `methods` are not part of it.
    for protocol in &module.protocols {
        for method in &protocol.provided_methods {
            for stmt in &method.body {
                check_expression_packages(&stmt.expression, module, names, diagnostics);
            }
        }
    }

    // Check standalone method definitions
    for method_def in &module.method_definitions {
        for stmt in &method_def.method.body {
            check_expression_packages(&stmt.expression, module, names, diagnostics);
        }
    }
}

/// What the `package@Name`s of a file are checked against.
pub struct PackageNames<'a> {
    /// The packages a qualifier may name. `None` when there is no package: at the
    /// prompt, or for a file outside one.
    pub known_packages: Option<&'a HashSet<String>>,
    /// The package the file belongs to.
    pub current_package: Option<&'a str>,
    /// The known classes.
    pub hierarchy: &'a ClassHierarchy,
    /// The known protocols.
    pub protocols: &'a ProtocolRegistry,
    /// The known type aliases.
    pub aliases: &'a AliasRegistry,
    pub unknown: Unknown,
}

/// What to say of a `package@Name` that nothing declares.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Unknown {
    /// Something not seen may declare it.
    NotReported,
    /// It isn't there now, but a workspace may load it before the code runs:
    /// code at the prompt, or in a file outside a project.
    Warning,
    /// Every class of the package is known, and it is none of them.
    Error,
}

/// Where a `package@Name` is written.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Position {
    Type,
    Expression,
    Superclass,
}

impl Position {
    /// What the name is called in the "Unknown package" error.
    fn reference(self) -> &'static str {
        match self {
            Position::Type => "type",
            Position::Expression => "qualified reference",
            Position::Superclass => "superclass reference",
        }
    }
}

/// Who declares a name.
enum Declared<'a> {
    /// The package, and what the name is: "class", "protocol" or "type alias".
    By(&'a str, &'static str),
    /// Something declares it, in a package that isn't known.
    Somewhere,
    Nowhere,
}

impl<'a> PackageNames<'a> {
    fn declared(&self, name: &str, module: &Module) -> Declared<'a> {
        let by = |package: Option<&'a str>, what| {
            known_package(package)
                .map_or(Declared::Somewhere, |package| Declared::By(package, what))
        };
        if self.hierarchy.is_shadowed_class(name) {
            return Declared::Somewhere;
        }
        let class = self.hierarchy.get_class(name);
        if let Some(package) = class.and_then(|class| class.package.as_deref()) {
            return by(Some(package), "class");
        }
        // Before a class without a package, since a protocol is one too. A
        // protocol of the current package carries none.
        if let Some(protocol) = self.protocols.get(name) {
            let package = protocol.package.as_deref().or(self.current_package);
            return by(package, "protocol");
        }
        if class.is_some() {
            return Declared::Somewhere;
        }
        if self.aliases.get(name).is_some() {
            return by(self.alias_package(name, module), "type alias");
        }
        if self.hierarchy.is_declared(name)
            || !(self.unknown != Unknown::NotReported || is_resolver_known_type_name(name))
        {
            return Declared::Somewhere;
        }
        Declared::Nowhere
    }

    /// The package of the type alias `name`. One of `module` carries none: it is
    /// the current package's.
    fn alias_package(&self, name: &str, module: &Module) -> Option<&'a str> {
        let here = module.type_aliases.iter().any(|a| a.name.name == name);
        let current = self.current_package.filter(|_| here);
        self.aliases.get(name)?.package.as_deref().or(current)
    }

    fn is_unknown_package(&self, pkg: &Identifier) -> bool {
        self.known_packages
            .is_some_and(|known| !known.contains(pkg.name.as_str()))
    }

    /// The error for `pkg@name`, if it has one: nobody declared `pkg`, or it is
    /// not the package that declares `name`. A running system has one class per
    /// name, so `json@Ctr` can then never name a class.
    ///
    /// A name whose package is unknown (loaded at the prompt or from a file
    /// outside a package), or that several packages declare, is left to the
    /// run-time check.
    fn error(
        &self,
        pkg: &Identifier,
        name: &Identifier,
        position: Position,
        module: &Module,
    ) -> Option<Diagnostic> {
        if self.is_unknown_package(pkg) {
            return Some(unknown_package_diagnostic(
                pkg,
                format!(
                    "Unknown package '{}' in {} '{}@{}'",
                    pkg.name,
                    position.reference(),
                    pkg.name,
                    name.name
                ),
            ));
        }
        let is_type = position == Position::Type;
        if is_type && is_type_param_at(name, module, self.hierarchy) {
            return Some(
                Diagnostic::error(
                    format!(
                        "`{0}` is a type parameter here, so `{1}@{0}` can't name a class",
                        name.name, pkg.name
                    ),
                    pkg.span.merge(name.span),
                )
                .with_hint(format!("Rename the type parameter `{}`", name.name)),
            );
        }
        // Every class that a release removed was the standard library's.
        let removed = removed_class(&name.name).filter(|_| pkg.name == "stdlib");
        let mut near = Vec::new();
        let mut severity = Unknown::Error;
        let hint = match self.declared(&name.name, module) {
            Declared::Somewhere => return None,
            // An alias is erased: there is nothing to send a message to.
            Declared::By(owner, "type alias") if !is_type => format!(
                "{} is a type alias of package '{owner}'. A type alias can only be written as a type",
                name.name
            ),
            Declared::By(owner, _) if owner == pkg.name => return None,
            // The run-time check's, as `check_package_qualifiers` says.
            Declared::By(..)
                if self.known_packages.is_none() && position == Position::Expression =>
            {
                return None;
            }
            Declared::By(owner, what) => other_package_hint(pkg, name, owner, what),
            // `check_superclass_known`'s warning.
            Declared::Nowhere
                if position == Position::Superclass && self.unknown != Unknown::Error =>
            {
                return None;
            }
            Declared::Nowhere => {
                severity = self.unknown;
                if removed.is_none() {
                    near = self.near_names(pkg, name, is_type, module);
                }
                let what = if is_type {
                    "class, protocol or type alias"
                } else {
                    "class or protocol"
                };
                removed.map_or_else(
                    || format!("Package '{}' has no public {what} of this name", pkg.name),
                    RemovedClass::hint,
                )
            }
        };
        let message = no_class_message(&format!("{}@{}", pkg.name, name.name));
        let message = with_near_names(&message, &near);
        let span = pkg.span.merge(name.span);
        if severity != Unknown::Warning {
            return Some(Diagnostic::error(message, span).with_hint(hint));
        }
        let warning = Diagnostic::warning(message, span)
            .with_category(DiagnosticCategory::UnresolvedClass)
            .with_subject(DiagnosticSubject::UnresolvedClass(name.name.clone()));
        Some(if removed.is_some() {
            warning.with_hint(hint)
        } else if near.is_empty() {
            // With the package, `@expect` wouldn't stop the error of a build.
            warning.with_hint(format!(
                "If it exists when the code runs, write {} without the package, \
                 with @expect unresolved_class before it",
                name.name
            ))
        } else {
            warning
        })
    }

    /// The names of `pkg` that `name` may be a slip of, written with the package.
    fn near_names(
        &self,
        pkg: &Identifier,
        name: &Identifier,
        is_type: bool,
        module: &Module,
    ) -> Vec<EcoString> {
        let here = |package: Option<&str>| package == Some(pkg.name.as_str());
        let classes = self.hierarchy.class_names().filter(|class| {
            here(
                self.hierarchy
                    .get_class(class)
                    .and_then(|class| class.package.as_deref()),
            )
        });
        let protocols = self.protocols.protocol_names().filter(|protocol| {
            let package = self.protocols.get(protocol).map(|p| p.package.as_deref());
            here(package.and_then(|package| package.or(self.current_package)))
        });
        let aliases = self
            .aliases
            .alias_names()
            .filter(|alias| is_type && here(self.alias_package(alias, module)));
        near_names(&name.name, classes.chain(protocols).chain(aliases))
            .iter()
            .map(|near| eco_format!("{}@{near}", pkg.name))
            .collect()
    }
}

/// Whether `name`, a type in `module`, stands where a class, a protocol or an
/// alias has a type parameter of that name. The type is resolved by its bare
/// name, and the parameter comes first.
///
/// A `Box >> put: x => …` sees the parameters of `Box` but is written outside
/// it, so a class's scope is its own text and that of each of its methods. The
/// class of one that is not folded into it is only in the hierarchy.
fn is_type_param_at(name: &Identifier, module: &Module, hierarchy: &ClassHierarchy) -> bool {
    let is_in = |scope: Span| scope.start() <= name.span.start() && name.span.end() <= scope.end();
    let has = |params: &[TypeParamDecl]| params.iter().any(|p| p.name.name == name.name);
    module.classes.iter().any(|class| {
        let mut methods = class.methods.iter().chain(&class.class_methods);
        has(&class.type_params) && (is_in(class.span) || methods.any(|method| is_in(method.span)))
    }) || module.method_definitions.iter().any(|def| {
        is_in(def.span)
            && hierarchy
                .get_class(&def.class_name.name)
                .is_some_and(|class| class.type_params.contains(&name.name))
    }) || module
        .protocols
        .iter()
        .any(|protocol| is_in(protocol.span) && has(&protocol.type_params))
        || module
            .type_aliases
            .iter()
            .any(|alias| is_in(alias.span) && has(&alias.params))
}

/// Checks every `package@Name` written as a type, in an annotation or a type
/// pattern (ADR 0070 §4): the package must be known, and must be the one that
/// declares the class, protocol or alias `Name`. The type itself is the one
/// called `Name`, so without this a wrong package would be ignored.
///
/// `module` must be the module as written, as for [`check_package_qualifiers`].
/// A name without a qualifier is `check_unresolved_type_annotations`'s and
/// `check_type_pattern_classes`'s.
pub fn check_type_name_packages(
    module: &Module,
    names: &PackageNames<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for_each_class_name_in_types(module, |name| {
        if let Some(pkg) = &name.package {
            diagnostics.extend(names.error(pkg, name, Position::Type, module));
        }
    });
}

/// Checks `expr` and everything under it for package-qualified class
/// references (walked with the shared [`walk_expression`]).
fn check_expression_packages(
    expr: &Expression,
    module: &Module,
    names: &PackageNames<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_expression(expr, &mut |e| {
        if let Expression::ClassReference {
            name,
            package: Some(pkg),
            ..
        } = e
        {
            diagnostics.extend(names.error(pkg, name, Position::Expression, module));
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semantic_analysis::class_hierarchy::ClassInfo;
    use crate::source_analysis::Severity;
    use crate::test_helpers::test_support::parse_bt;

    /// [`check_package_qualifiers`] with these known packages, where an unknown
    /// name may be declared elsewhere.
    fn check(
        module: &Module,
        known: &HashSet<String>,
        hierarchy: &ClassHierarchy,
        diagnostics: &mut Vec<Diagnostic>,
    ) {
        let names = PackageNames {
            known_packages: Some(known),
            current_package: Some("app"),
            hierarchy,
            protocols: &ProtocolRegistry::new(),
            aliases: &AliasRegistry::new(),
            unknown: Unknown::NotReported,
        };
        check_package_qualifiers(module, &names, diagnostics);
    }

    /// What `check_package_qualifiers` must report for a case.
    #[derive(Clone, Copy, Debug)]
    enum Outcome {
        /// A diagnostic whose message contains this text.
        Message(&'static str),
        /// No diagnostic at all.
        Clean,
        /// No `Error`-severity diagnostic.
        NoErrors,
        /// Exactly this many `Error`-severity diagnostics.
        Errors(usize),
    }

    /// One row per case: `(case, source, known packages, outcome)`. The case
    /// name is in the failure message.
    const QUALIFIER_CASES: &[(&str, &str, &[&str], Outcome)] = &[
        (
            "known_package_qualifier_no_error",
            "json@Parser parse: input",
            &["json"],
            Outcome::NoErrors,
        ),
        (
            "unknown_package_qualifier_produces_error",
            "xml@Parser parse: input",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "unqualified_class_reference_no_error",
            "Counter spawn",
            &["json"],
            Outcome::Clean,
        ),
        (
            "qualified_in_method_body_checked",
            "Object subclass: Foo\n  bar => xml@Parser parse: \"test\"",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "multiple_unknown_packages_multiple_errors",
            "a := xml@Parser parse: \"x\".\nb := yaml@Loader load: \"y\"",
            &["json"],
            Outcome::Errors(2),
        ),
        (
            "qualified_in_block_body",
            "[:x | xml@Parser parse: x]",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "qualified_superclass_known_package",
            "json@Parser subclass: LenientParser\n  parse => 42",
            &["json"],
            Outcome::NoErrors,
        ),
        (
            "qualified_in_state_default_value",
            "Object subclass: Foo\n  state: x = xml@Parser default\n  bar => 42",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "qualified_in_parenthesized_expression",
            "(xml@Parser parse: 1)",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "qualified_in_field_access_receiver",
            "xml@Parser.field",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "qualified_in_map_literal_value",
            "#{#a => xml@Parser parse: 1}",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "qualified_in_list_literal_element_and_tail",
            "#(1, xml@Parser parse: 1 | rest)",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "qualified_in_array_literal_element",
            "#[1, xml@Parser parse: 1]",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "qualified_in_string_interpolation",
            "\"result: {xml@Parser parse: 1}\"",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
        (
            "qualified_in_destructure_assignment_value",
            "#(a, b) := xml@Parser parse: 1",
            &["json"],
            Outcome::Message("Unknown package 'xml'"),
        ),
    ];

    #[test]
    fn package_qualifier_cases() {
        for &(case, src, known_packages, outcome) in QUALIFIER_CASES {
            let module = parse_bt(src);
            let known: HashSet<String> = known_packages.iter().map(ToString::to_string).collect();
            let mut diags = Vec::new();
            check(
                &module,
                &known,
                &ClassHierarchy::with_builtins(),
                &mut diags,
            );
            let errors: Vec<_> = diags
                .iter()
                .filter(|d| d.severity == Severity::Error)
                .collect();
            match outcome {
                Outcome::Message(text) => assert!(
                    diags.iter().any(|d| d.message.contains(text)),
                    "[{case}] expected a diagnostic containing {text:?}, got: {diags:?}"
                ),
                Outcome::Clean => {
                    assert!(
                        diags.is_empty(),
                        "[{case}] expected no diagnostics, got: {diags:?}"
                    );
                }
                Outcome::NoErrors => {
                    assert!(
                        errors.is_empty(),
                        "[{case}] expected no errors, got: {errors:?}"
                    );
                }
                Outcome::Errors(n) => assert_eq!(
                    errors.len(),
                    n,
                    "[{case}] expected {n} errors, got: {errors:?}"
                ),
            }
        }
    }

    /// `(class, message)` for every error on `src`, in a package `app` that
    /// depends on `json`. `Ctr` is `app`'s, `Parser` is `json`'s and the package
    /// of `Loose` is unknown.
    fn class_name_errors(src: &str) -> Vec<String> {
        let mut hierarchy = ClassHierarchy::with_builtins();
        let class = |name: &str, package: Option<&str>| ClassInfo {
            package: package.map(Into::into),
            ..ClassInfo::test(name, Some("Object"))
        };
        hierarchy.add_from_beam_meta(vec![
            class("Ctr", Some("app")),
            class("Parser", Some("json")),
            class("Loose", None),
        ]);
        let known = crate::semantic_analysis::known_qualifier_packages(Some("app"), ["json"]);
        let mut diags = Vec::new();
        check(&parse_bt(src), &known, &hierarchy, &mut diags);
        assert!(diags.iter().all(|d| d.severity == Severity::Error));
        diags.iter().map(|d| d.message.to_string()).collect()
    }

    /// BT-7121: a qualified name of another package's class names no class, in
    /// every place one can stand.
    #[test]
    fn a_class_of_another_package_is_not_found() {
        for src in [
            "json@Ctr k",
            "json@Ctr",
            "json@Ctr spawn",
            "3 isKindOf: json@Ctr",
            "[1] on: json@Ctr do: [:e | e]",
            "Object subclass: Foo\n  bar => json@Ctr new",
            "Object subclass: Foo\n  class bar => json@Ctr new",
            "Object subclass: Foo\n  state: x = json@Ctr new",
            "json@Ctr subclass: Foo\n  bar => 1",
            "Protocol define: P\n  bar => json@Ctr new",
        ] {
            assert_eq!(
                class_name_errors(src),
                ["No class is called `json@Ctr`."],
                "for {src:?}"
            );
        }
        assert_eq!(
            class_name_errors("json@Integer"),
            ["No class is called `json@Integer`."]
        );
    }

    /// Only a class known to be another package's is reported.
    #[test]
    fn a_class_name_that_may_be_right_is_not_reported() {
        for src in [
            "json@Parser k",
            "app@Ctr k",
            "Ctr k",
            "stdlib@Integer",
            "json@Loose k",
            "json@Unheard k",
        ] {
            assert_eq!(class_name_errors(src), [""; 0], "for {src:?}");
        }
    }

    /// Calls `f` with the names of a package `app` that depends on `json`: `Ctr`
    /// is `app`'s, `Parser` and the alias `Level` are `json`'s.
    fn with_names<T>(unknown: Unknown, f: impl FnOnce(&PackageNames<'_>) -> T) -> T {
        use crate::semantic_analysis::alias_registry::AliasInfo;
        let mut hierarchy = ClassHierarchy::with_builtins();
        let class = |name: &str, package: Option<&str>| ClassInfo {
            package: package.map(Into::into),
            ..ClassInfo::test(name, Some("Object"))
        };
        hierarchy.add_from_beam_meta(vec![
            class("Ctr", Some("app")),
            class("Parser", Some("json")),
            class("Loose", None),
            ClassInfo {
                type_params: vec!["Parser".into()],
                ..class("Crate", Some("app"))
            },
        ]);
        let mut aliases = AliasRegistry::new();
        aliases.add_pre_loaded(
            vec![AliasInfo {
                package: Some("json".into()),
                ..AliasInfo::from_definition(&parse_bt("type Level = #low | #high").type_aliases[0])
            }],
            &hierarchy,
            &ProtocolRegistry::new(),
            Some("app"),
        );
        let known = crate::semantic_analysis::known_qualifier_packages(Some("app"), ["json"]);
        let names = PackageNames {
            known_packages: Some(&known),
            current_package: Some("app"),
            hierarchy: &hierarchy,
            protocols: &ProtocolRegistry::new(),
            aliases: &aliases,
            unknown,
        };
        f(&names)
    }

    /// `(message, hint)` of the errors for `name` wherever a class name can stand
    /// in an expression, and as a superclass, which must agree.
    fn expression_errors(name: &str, unknown: Unknown) -> Vec<(String, String)> {
        let errors = |src: &str| {
            let mut diags = Vec::new();
            with_names(unknown, |names| {
                check_package_qualifiers(&parse_bt(src), names, &mut diags);
            });
            assert!(diags.iter().all(|d| d.severity == Severity::Error));
            diags
                .iter()
                .map(|d| {
                    let span = d.span.start() as usize..d.span.end() as usize;
                    assert_eq!(&src[span], name, "{src}");
                    (
                        d.message.to_string(),
                        d.hint.as_ref().expect("a hint").to_string(),
                    )
                })
                .collect::<Vec<_>>()
        };
        let send = errors(&format!("{name} new"));
        for src in [
            format!("Object subclass: Foo\n  bar => {name} new"),
            format!("Object subclass: Foo\n  class bar: x => [x isKindOf: {name}] value"),
            format!("Object subclass: Foo\n  field: x = {name} new"),
            format!("Protocol define: P\n  bar => {name} new"),
            format!("{name} subclass: Foo\n  bar => 1"),
        ] {
            assert_eq!(errors(&src), send, "{src}");
        }
        send
    }

    /// `(message, hint)` of the errors for `ty` as a parameter type, a type
    /// pattern and an alias's body, which must agree.
    fn type_errors(ty: &str, unknown: Unknown) -> Vec<(String, String)> {
        let errors = |src: String| -> Vec<(String, String)> {
            let mut diags = Vec::new();
            with_names(unknown, |names| {
                check_type_name_packages(&parse_bt(&src), names, &mut diags);
            });
            assert!(diags.iter().all(|d| d.severity == Severity::Error));
            diags
                .iter()
                .map(|d| {
                    assert_eq!(
                        &src[d.span.start() as usize..d.span.end() as usize],
                        if d.message.starts_with("Unknown package") {
                            ty.split('@').next().unwrap()
                        } else {
                            ty
                        }
                    );
                    (
                        d.message.to_string(),
                        d.hint.as_ref().expect("a hint").to_string(),
                    )
                })
                .collect()
        };
        let parameter = errors(format!("Object subclass: Foo\n  bar: x :: {ty} => 1"));
        for src in [
            format!("Object subclass: Foo\n  bar: x => x match: [y :: {ty} -> y; _ -> 1]"),
            format!("Object subclass: Foo\n  field: x :: List({ty}) = nil"),
            format!("Object subclass: Foo\n  bar -> {ty} | Nil => nil"),
            format!("type Maybe = {ty} | Nil"),
            format!("Protocol define: P\n  bar: x :: {ty} -> Integer"),
        ] {
            assert_eq!(errors(src.clone()), parameter, "{src}");
        }
        parameter
    }

    /// BT-7398: `pkg@Name` as a type names a package that is known, and the
    /// package that declares `Name`.
    #[test]
    fn a_type_name_is_checked_against_its_package() {
        for ty in ["json@Parser", "app@Ctr", "stdlib@Integer", "json@Level"] {
            assert_eq!(type_errors(ty, Unknown::Error), [], "{ty}");
        }
        for (ty, message, hint) in [
            (
                "xml@Parser",
                "Unknown package 'xml' in type 'xml@Parser'",
                "Add 'xml' to [dependencies] in beamtalk.toml",
            ),
            (
                "json@Ctr",
                "No class is called `json@Ctr`.",
                "The class Ctr is from package 'app', not 'json'. Write Ctr or app@Ctr for it",
            ),
            (
                "app@Level",
                "No class is called `app@Level`.",
                "The type alias Level is from package 'json', not 'app'. Write Level or json@Level for it",
            ),
            (
                "json@Nope",
                "No class is called `json@Nope`.",
                "Package 'json' has no public class, protocol or type alias of this name",
            ),
            (
                "json@Dynamic",
                "No class is called `json@Dynamic`.",
                "Package 'json' has no public class, protocol or type alias of this name",
            ),
        ] {
            assert_eq!(
                type_errors(ty, Unknown::Error),
                [(message.to_string(), hint.to_string())],
                "{ty}"
            );
        }
    }

    /// BT-7434: the package's classes are known, so a name it doesn't have is an
    /// error in an expression as it is in a type.
    #[test]
    fn a_class_name_is_checked_against_its_package() {
        for name in ["json@Parser", "app@Ctr", "stdlib@Integer", "json@Loose"] {
            assert_eq!(expression_errors(name, Unknown::Error), [], "{name}");
        }
        let no_class = "Package 'json' has no public class or protocol of this name";
        for (name, message, hint) in [
            ("json@Nope", "No class is called `json@Nope`.", no_class),
            (
                "json@Parsr",
                "No class is called `json@Parsr`. Did you mean `json@Parser`?",
                no_class,
            ),
            // `Ctr` is not suggested: it is another package's.
            ("json@Ctrr", "No class is called `json@Ctrr`.", no_class),
            (
                "json@Ctr",
                "No class is called `json@Ctr`.",
                "The class Ctr is from package 'app', not 'json'. Write Ctr or app@Ctr for it",
            ),
            (
                "json@Level",
                "No class is called `json@Level`.",
                "Level is a type alias of package 'json'. A type alias can only be written as a type",
            ),
        ] {
            assert_eq!(
                expression_errors(name, Unknown::Error),
                [(message.to_string(), hint.to_string())],
                "{name}"
            );
        }
        assert_eq!(expression_errors("json@Nope", Unknown::NotReported), []);
    }

    /// A type parameter hides a class of its name, with or without the package.
    #[test]
    fn a_type_parameter_hides_the_class_of_its_name() {
        let module_errors = |module: &Module| {
            let mut diags = Vec::new();
            with_names(Unknown::NotReported, |names| {
                check_type_name_packages(module, names, &mut diags);
            });
            diags
                .iter()
                .map(|d| d.message.to_string())
                .collect::<Vec<_>>()
        };
        // As a build sees it: with the `>>` methods in their class.
        let errors = |src: &str| {
            let mut module = parse_bt(src);
            crate::compilation::same_file_fold::fold_same_file_extensions(&mut module);
            module_errors(&module)
        };
        for src in [
            "Object subclass: Box(Parser)\n  put: x :: json@Parser => x",
            "Object subclass: Box(Parser)\n  put: x => x match: [y :: json@Parser -> y; _ -> 1]",
            "Protocol define: Box(Parser)\n  put: x :: json@Parser -> Integer",
            "type Pair(Parser) = List(json@Parser)",
            "Object subclass: Box(Parser)\n  a => 1\n\nBox >> put: x :: json@Parser => x",
            "Object subclass: Box(Parser)\n  a => 1\n\nBox class >> put: x :: json@Parser => x",
            // The class is not in this file, as at the prompt.
            "Crate >> put: x :: json@Parser => x",
        ] {
            assert_eq!(
                errors(src),
                ["`Parser` is a type parameter here, so `json@Parser` can't name a class"],
                "{src}"
            );
        }
        // Only where the parameter is.
        let other = "Object subclass: Box(Parser)\n  a => 1\n\nObject subclass: Foo\n  \
                     put: x :: json@Parser => x";
        assert_eq!(errors(other), [""; 0]);
        let other = "Object subclass: Box(Parser)\n  a => 1\n\nObject subclass: Foo\n  a => 1\n\n\
                     Foo >> put: x :: json@Parser => x";
        assert_eq!(errors(other), [""; 0]);
        assert_eq!(errors("Ctr >> put: x :: json@Parser => x"), [""; 0]);
    }

    /// A class that a release removed: the hint says what to use instead.
    #[test]
    fn a_removed_class_of_the_standard_library_has_its_hint() {
        let hint = removed_class("Future").expect("an entry").hint();
        for unknown in [Unknown::Warning, Unknown::Error] {
            for src in [
                "Object subclass: Foo\n  bar => stdlib@Future new",
                "Object subclass: Foo\n  bar: x :: stdlib@Future => x",
            ] {
                let mut diags = Vec::new();
                with_names(unknown, |names| {
                    check_package_qualifiers(&parse_bt(src), names, &mut diags);
                    check_type_name_packages(&parse_bt(src), names, &mut diags);
                });
                let [diag] = &diags[..] else {
                    panic!("one finding for {src}: {diags:?}");
                };
                assert_eq!(diag.message, "No class is called `stdlib@Future`.");
                assert_eq!(diag.hint.as_deref(), Some(hint.as_str()), "{src}");
            }
        }
    }

    /// The whole analysis says it once: no "unknown class" or "unknown
    /// superclass" warning beside the error.
    #[test]
    fn an_unknown_class_of_a_package_is_reported_once() {
        use crate::semantic_analysis::KnowledgeScope;
        let findings = |src: &str, knowledge_scope| {
            let known = crate::semantic_analysis::known_qualifier_packages(Some("app"), ["json"]);
            let context = crate::semantic_analysis::PackageContext::new().with_classes(
                ClassHierarchy::extract_class_infos(&parse_bt("Object subclass: Other\n")),
            );
            let options = crate::CompilerOptions {
                knowledge_scope,
                ..Default::default()
            };
            crate::semantic_analysis::analyse_full(
                &parse_bt(src),
                crate::semantic_analysis::AnalysisContext::default()
                    .with_options(&options)
                    .with_known_packages(known)
                    .with_current_package("app")
                    .with_package(&context),
            )
            .diagnostics
            .iter()
            .map(|d| (d.severity, d.message.to_string()))
            .collect::<Vec<_>>()
        };
        for src in [
            "Object subclass: Foo\n  bar => json@Nope new",
            "json@Nope subclass: Foo\n  bar => 1",
            "Object subclass: Foo\n  bar: x :: json@Nope => x",
        ] {
            assert_eq!(
                findings(src, KnowledgeScope::ProjectComplete),
                [(
                    Severity::Error,
                    "No class is called `json@Nope`.".to_string()
                )],
                "{src}"
            );
            // In a workspace the class may be loaded later.
            let [(severity, message)] = &findings(src, KnowledgeScope::ModuleOnly)[..] else {
                panic!("one finding for {src}");
            };
            assert_eq!(*severity, Severity::Warning, "{src}");
            assert!(message.contains("Nope`"), "{src}: {message}");
            assert_eq!(findings(src, KnowledgeScope::Incomplete), [], "{src}");
        }
        // An alias of the file itself is near too.
        let src = "type Level = #low | #high\n\nObject subclass: Foo\n  bar: x :: app@Levl => x";
        assert_eq!(
            findings(src, KnowledgeScope::ProjectComplete),
            [(
                Severity::Error,
                "No class is called `app@Levl`. Did you mean `app@Level`?".to_string()
            )]
        );
    }

    /// A class whose package isn't known, or one the compiler hasn't seen in a
    /// file outside a package, may be right.
    #[test]
    fn a_type_name_that_may_be_right_is_not_reported() {
        assert_eq!(type_errors("json@Loose", Unknown::Error), []);
        assert_eq!(type_errors("json@Unheard", Unknown::NotReported), []);
    }

    #[test]
    fn a_superclass_is_checked_without_a_package_set() {
        let errors = |src: &str| {
            let mut diags = Vec::new();
            let names = PackageNames {
                known_packages: None,
                current_package: None,
                hierarchy: &ClassHierarchy::with_builtins(),
                protocols: &ProtocolRegistry::new(),
                aliases: &AliasRegistry::new(),
                unknown: Unknown::NotReported,
            };
            check_package_qualifiers(&parse_bt(src), &names, &mut diags);
            diags
                .iter()
                .map(|d| d.message.to_string())
                .collect::<Vec<_>>()
        };
        assert_eq!(
            errors("json@Value subclass: Foo\n  bar => 1"),
            ["No class is called `json@Value`."]
        );
        assert_eq!(errors("stdlib@Value subclass: Foo\n  bar => 1"), [""; 0]);
        assert_eq!(errors("json@Unheard subclass: Foo\n  bar => 1"), [""; 0]);
    }

    /// Without a package set the run-time check reports `json@Object`, so no
    /// other check may report it first as if it were the stdlib's `Object`.
    #[test]
    fn a_class_of_another_package_is_not_judged_as_the_one_of_that_name() {
        let errors = |src: &str| {
            crate::semantic_analysis::analyse(&parse_bt(src))
                .diagnostics
                .iter()
                .filter(|d| d.severity == Severity::Error)
                .map(|d| d.message.to_string())
                .collect::<Vec<_>>()
        };
        for class in ["Object", "Integer", "Collection"] {
            for prefix in ["", "stdlib@"] {
                let send = format!("{prefix}{class} new");
                assert_eq!(errors(&send).len(), 1, "for {send:?}");
            }
            assert_eq!(errors(&format!("json@{class} new")), [""; 0]);
        }
    }

    /// BT-7180: the checks of `new` are about `pkg@Name` only when the class
    /// called `Name` is known to be `pkg`'s: not one of another package, or one
    /// with no package, as at the prompt.
    #[test]
    fn new_is_judged_only_for_a_class_known_to_be_of_the_package() {
        let classes = parse_bt(
            "Object subclass: Obj\nActor subclass: Act\nValue subclass: Val\n\
             abstract Value subclass: Abs\n",
        );
        let errors = |src: &str, package: Option<&str>| {
            let mut infos = ClassHierarchy::extract_class_infos(&classes);
            if let Some(package) = package {
                ClassHierarchy::stamp_package_on_infos(&mut infos, package);
            }
            let context = crate::semantic_analysis::PackageContext::new().with_classes(infos);
            crate::semantic_analysis::analyse_full(
                &parse_bt(src),
                crate::semantic_analysis::AnalysisContext::default().with_package(&context),
            )
            .diagnostics
            .iter()
            .filter(|d| d.severity == Severity::Error)
            .map(|d| d.message.to_string())
            .collect::<Vec<_>>()
        };
        for class in ["Obj", "Act", "Abs"] {
            let send = format!("json@{class} new");
            assert_eq!(errors(&send, None), [""; 0], "{send} at the prompt");
            assert_eq!(
                errors(&send, Some("dep")),
                [""; 0],
                "{send} of another package"
            );
            assert_eq!(errors(&send, Some("json")).len(), 1, "{send} of json");
            assert_eq!(errors(&format!("{class} new"), None).len(), 1, "{class}");
        }
        for package in [None, Some("dep"), Some("json")] {
            assert_eq!(errors("json@Val new", package), [""; 0]);
        }
    }

    /// BT-7180: nor do the type checker and the other checks of a class name
    /// say anything about `pkg@Name` from a class not known to be `pkg`'s.
    #[test]
    fn nothing_is_said_about_a_class_not_known_to_be_of_the_package() {
        let classes = parse_bt(
            "Actor subclass: Act\n  class ping: n :: Integer -> Nil => nil\n\
             Object subclass: Obj\n  class ping: n :: Integer -> Nil => nil\n",
        );
        let findings = |src: &str| {
            let infos = ClassHierarchy::extract_class_infos(&classes);
            let context = crate::semantic_analysis::PackageContext::new().with_classes(infos);
            crate::semantic_analysis::analyse_full(
                &parse_bt(src),
                crate::semantic_analysis::AnalysisContext::default().with_package(&context),
            )
            .diagnostics
            .iter()
            .map(|d| d.message.to_string())
            .collect::<Vec<_>>()
        };
        for send in [
            "Obj frobnicate",
            "Obj ping: \"x\"",
            "Object subclass: N\n  class f: x => (x asType: Obj) frobnicate",
            "Object subclass: N\n  class f: x => (x isKindOf: Obj) ifTrue: [x frobnicate]",
        ] {
            assert_ne!(findings(send), [""; 0], "{send}");
            let qualified = send
                .replace("Obj ", "json@Obj ")
                .replace("Obj)", "json@Obj)");
            assert_eq!(findings(&qualified), [""; 0], "{qualified}");
        }
    }

    /// BT-7188: `pkg@Name subclass:` takes nothing from a `Name` of another
    /// package: the class is judged as one whose superclass the compiler has
    /// never heard of. A `Name` with no package may be `pkg`'s, so only its
    /// seal is left to the runtime.
    #[test]
    fn a_superclass_not_known_to_be_of_the_package_is_not_followed() {
        let classes = parse_bt(
            "sealed Object subclass: Late\n  class k => 1\n  i => 1\nObject subclass: Open\n  \
             sealed k => 1\n  class sealed c => 1\nActor subclass: Act\n\
             Object subclass: Gen(T)\ninternal Object subclass: Hidden\n",
        );
        // Compiled as part of the package `app`.
        let findings = |src: &str, package: Option<&str>, known: bool| {
            let mut infos = if known {
                ClassHierarchy::extract_class_infos(&classes)
            } else {
                ClassHierarchy::extract_class_infos(&parse_bt("Object subclass: Other\n"))
            };
            if let Some(package) = package {
                ClassHierarchy::stamp_package_on_infos(&mut infos, package);
            }
            let context = crate::semantic_analysis::PackageContext::new().with_classes(infos);
            crate::semantic_analysis::analyse_full(
                &parse_bt(src),
                crate::semantic_analysis::AnalysisContext::default()
                    .with_current_package("app")
                    .with_package(&context),
            )
            .diagnostics
            .iter()
            // A message may name the superclass as it was written.
            .map(|d| d.message.replace("json@", ""))
            .filter(|m| !m.starts_with("No class is called "))
            .collect::<Vec<_>>()
        };
        for (superclass, rest) in [
            ("Late", "X"),
            ("Late", "X\n  class k => 2"),
            ("Late", "X\n  i => 2"),
            ("Open", "X\n  k => 2"),
            ("Open", "X\n  class c => 2"),
            ("Act", "X\n  run => X new"),
            ("Open", "X\n  run => self frobnicate"),
            ("Gen", "X(E)"),
            ("Hidden", "X"),
        ] {
            let bare = format!("{superclass} subclass: {rest}\n");
            let qualified = format!("json@{bare}");
            let unheard = findings(&qualified, None, false);
            assert_eq!(
                findings(&qualified, Some("dep"), true),
                unheard,
                "{qualified}"
            );
            // With no package, all but the seal is as for the bare name.
            let mut bare_of_none = findings(&bare, None, true);
            bare_of_none.retain(|m| !m.starts_with("Cannot subclass sealed"));
            assert_eq!(
                findings(&qualified, None, true),
                bare_of_none,
                "{qualified}"
            );
            let of_json = findings(&qualified, Some("json"), true);
            assert_eq!(of_json, findings(&bare, Some("json"), true), "{qualified}");
            assert_ne!(of_json, unheard, "{qualified}");
        }
    }

    /// A `Value` typed at the prompt is the root package's to the runtime, so
    /// `app@Late subclass: X` must be compiled as a value.
    #[test]
    fn a_superclass_with_no_package_keeps_its_kind() {
        let infos = ClassHierarchy::extract_class_infos(&parse_bt("Value subclass: Late\n"));
        let context = crate::semantic_analysis::PackageContext::new().with_classes(infos);
        let result = crate::semantic_analysis::analyse_full(
            &parse_bt("app@Late subclass: X\n"),
            crate::semantic_analysis::AnalysisContext::default()
                .with_current_package("app")
                .with_package(&context),
        );
        assert_eq!(
            result.class_hierarchy.resolve_class_kind("X"),
            crate::ast::ClassKind::Value
        );
        assert_eq!(result.diagnostics.len(), 0, "{:?}", result.diagnostics);
    }

    /// The classes of the file have their package only after the first check.
    #[test]
    fn a_sealed_superclass_of_the_same_file_is_reported_when_written_with_its_package() {
        let result = crate::semantic_analysis::analyse_full(
            &parse_bt("sealed Object subclass: Late\napp@Late subclass: X\n"),
            crate::semantic_analysis::AnalysisContext::default().with_current_package("app"),
        );
        let sealed: Vec<_> = result
            .diagnostics
            .iter()
            .filter(|d| d.message.contains("sealed"))
            .map(|d| &d.message)
            .collect();
        assert_eq!(sealed, ["Cannot subclass sealed class `Late`"]);
    }

    #[test]
    fn a_class_below_an_unlinked_one_keeps_no_error_of_the_other_package() {
        let mut infos = ClassHierarchy::extract_class_infos(&parse_bt(
            "Object subclass: Open\n  sealed k => 1\n",
        ));
        ClassHierarchy::stamp_package_on_infos(&mut infos, "dep");
        let context = crate::semantic_analysis::PackageContext::new().with_classes(infos);
        let result = crate::semantic_analysis::analyse_full(
            &parse_bt("json@Open subclass: X\nX subclass: Y\n  k => 2\n"),
            crate::semantic_analysis::AnalysisContext::default()
                .with_current_package("app")
                .with_package(&context),
        );
        assert!(
            !result
                .diagnostics
                .iter()
                .any(|d| d.message.contains("sealed")),
            "{:?}",
            result.diagnostics
        );
    }

    #[test]
    fn an_unlinked_class_keeps_no_error_of_a_shadowed_name() {
        let mut infos = ClassHierarchy::extract_class_infos(&parse_bt("Object subclass: Open\n"));
        ClassHierarchy::stamp_package_on_infos(&mut infos, "json");
        let context = crate::semantic_analysis::PackageContext::new().with_classes(infos);
        let result = crate::semantic_analysis::analyse_full(
            &parse_bt("Object subclass: Open\n  sealed k => 1\njson@Open subclass: X\n  k => 2\n"),
            crate::semantic_analysis::AnalysisContext::default()
                .with_current_package("app")
                .with_package(&context),
        );
        assert!(
            !result
                .diagnostics
                .iter()
                .any(|d| d.message.contains("sealed")),
            "{:?}",
            result.diagnostics
        );
    }

    /// The same for a superclass the compiler has from the start.
    #[test]
    fn a_builtin_is_not_the_superclass_of_another_package() {
        let errors = |src: &str| {
            crate::semantic_analysis::analyse(&parse_bt(src))
                .diagnostics
                .iter()
                .filter(|d| d.severity == Severity::Error)
                .map(|d| d.message.to_string())
                .collect::<Vec<_>>()
        };
        assert_eq!(errors("stdlib@Integer subclass: X").len(), 1);
        assert_eq!(
            errors("json@Integer subclass: X"),
            ["No class is called `json@Integer`."]
        );
    }

    #[test]
    fn the_hint_names_the_package_the_class_is_from() {
        let mut diags = Vec::new();
        check(
            &parse_bt("json@Integer"),
            &crate::semantic_analysis::known_qualifier_packages(None, ["json"]),
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );
        assert_eq!(
            diags[0].hint.as_deref(),
            Some(
                "The class Integer is from package 'stdlib', not 'json'. \
                 Write Integer or stdlib@Integer for it"
            )
        );
    }

    #[test]
    fn qualified_superclass_unknown_package() {
        let module = parse_bt("xml@Parser subclass: LenientParser\n  parse => 42");
        let mut known = HashSet::new();
        known.insert("json".to_string());
        let mut diags = Vec::new();
        check(
            &module,
            &known,
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );

        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("Unknown package 'xml'")
                    && d.message.contains("superclass")),
            "Expected unknown package error in superclass, got: {diags:?}"
        );
    }

    #[test]
    fn qualified_in_class_side_method_body() {
        let module =
            parse_bt("Object subclass: Foo\n  class bar => xml@Parser parse: 1\n  baz => 42");
        let mut known = HashSet::new();
        known.insert("json".to_string());
        let mut diags = Vec::new();
        check(
            &module,
            &known,
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );

        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("Unknown package 'xml'")),
            "Expected unknown package error in class-side method body, got: {diags:?}"
        );
    }

    #[test]
    fn unqualified_standalone_method_target_body_still_checked() {
        // `Foo` has no package qualifier, so `method_def.package` is `None` —
        // only the body should be checked, and no "extension target" error
        // should be raised for the (absent) target qualifier.
        let module = parse_bt("Foo >> bar => xml@Parser parse: 1");
        let mut known = HashSet::new();
        known.insert("json".to_string());
        let mut diags = Vec::new();
        check(
            &module,
            &known,
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );

        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("Unknown package 'xml'")
                    && d.message.contains("qualified reference")),
            "Expected unknown package error from body, got: {diags:?}"
        );
        assert!(
            !diags.iter().any(|d| d.message.contains("extension target")),
            "Did not expect an extension-target error for an unqualified target, got: {diags:?}"
        );
    }

    #[test]
    fn qualified_in_return_expression() {
        let module = parse_bt(
            "Object subclass: Foo\n  bar =>\n    true ifTrue: [^xml@Parser parse: 1]\n    2",
        );
        let mut known = HashSet::new();
        known.insert("json".to_string());
        let mut diags = Vec::new();
        check(
            &module,
            &known,
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );

        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("Unknown package 'xml'")),
            "Expected unknown package error in return expression, got: {diags:?}"
        );
    }

    #[test]
    fn qualified_in_cascade_receiver_and_argument() {
        let module = parse_bt("xml@Parser new; bar: (yaml@Loader load: 1)");
        let mut known = HashSet::new();
        known.insert("json".to_string());
        let mut diags = Vec::new();
        check(
            &module,
            &known,
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );

        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("Unknown package 'xml'")),
            "Expected unknown package error for cascade receiver, got: {diags:?}"
        );
        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("Unknown package 'yaml'")),
            "Expected unknown package error for cascade message argument, got: {diags:?}"
        );
    }

    #[test]
    fn qualified_in_match_arm_body_and_guard() {
        let module =
            parse_bt("x match: [n when: [xml@Parser parse: n] -> yaml@Loader load: n; _ -> 0]");
        let mut known = HashSet::new();
        known.insert("json".to_string());
        let mut diags = Vec::new();
        check(
            &module,
            &known,
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );

        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("Unknown package 'xml'")),
            "Expected unknown package error in match guard, got: {diags:?}"
        );
        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("Unknown package 'yaml'")),
            "Expected unknown package error in match arm body, got: {diags:?}"
        );
    }

    #[test]
    fn known_qualifier_packages_has_dependencies_current_package_and_stdlib() {
        let known =
            crate::semantic_analysis::known_qualifier_packages(Some("app"), ["json", "http"]);
        let expected: HashSet<String> = ["json", "http", "app", "stdlib"]
            .into_iter()
            .map(String::from)
            .collect();
        assert_eq!(known, expected);

        // No package: still the stdlib, so the set is never empty.
        let known = crate::semantic_analysis::known_qualifier_packages(None, std::iter::empty());
        assert_eq!(known, HashSet::from(["stdlib".to_string()]));
    }

    fn unknown_package_errors(source: &str, known: &[&str]) -> Vec<String> {
        let module = parse_bt(source);
        let known: HashSet<String> = known.iter().map(|k| (*k).to_string()).collect();
        let mut diags = Vec::new();
        check(
            &module,
            &known,
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );
        diags
            .into_iter()
            .filter(|d| d.severity == Severity::Error)
            .map(|d| d.message.to_string())
            .collect()
    }

    /// BT-4929: `uses: pkg@Proto` names a package, so an undeclared one is
    /// an unknown package like any other qualifier.
    #[test]
    fn uses_unknown_package_qualifier_produces_error() {
        let errors = unknown_package_errors(
            "Object subclass: Widget\n  uses: nosuchpkg@Foo\n  name -> String => \"w\"\n",
            &["json"],
        );
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(
            errors[0].contains("Unknown package 'nosuchpkg'")
                && errors[0].contains("nosuchpkg@Foo"),
            "{errors:?}"
        );
    }

    #[test]
    fn uses_known_package_qualifier_no_error() {
        let errors = unknown_package_errors(
            "Object subclass: Widget\n  uses: json@Foo\n  name -> String => \"w\"\n",
            &["json"],
        );
        assert!(errors.is_empty(), "{errors:?}");
    }

    #[test]
    fn uses_unqualified_protocol_no_error() {
        let errors = unknown_package_errors(
            "Object subclass: Widget\n  uses: Foo\n  name -> String => \"w\"\n",
            &["json"],
        );
        assert!(errors.is_empty(), "{errors:?}");
    }

    /// Each `uses:` line is checked, not just the first.
    #[test]
    fn uses_every_line_is_checked() {
        let errors = unknown_package_errors(
            "Object subclass: Widget\n  uses: aaa@Foo\n  uses: json@Bar\n  uses: bbb@Baz\n  name -> String => \"w\"\n",
            &["json"],
        );
        assert_eq!(errors.len(), 2, "{errors:?}");
    }

    /// BT-4929: a protocol's provided-method bodies live in
    /// `module.protocols`, which the walk did not visit.
    #[test]
    fn protocol_provided_method_body_unknown_package_produces_error() {
        let errors = unknown_package_errors(
            "Protocol define: Greets\n  name -> String\n\n  greet -> Object => nosuchpkg@Widget new\n",
            &["json"],
        );
        assert_eq!(errors.len(), 1, "{errors:?}");
        assert!(
            errors[0].contains("Unknown package 'nosuchpkg'"),
            "{errors:?}"
        );
    }

    #[test]
    fn protocol_provided_method_body_known_package_no_error() {
        let errors = unknown_package_errors(
            "Protocol define: Greets\n  name -> String\n\n  greet -> Object => json@Widget new\n",
            &["json"],
        );
        assert!(errors.is_empty(), "{errors:?}");
    }

    /// BT-4929: the flattener already fails an unresolvable `uses: pkg@Proto`
    /// ("no source available …"). For an unknown `pkg` that is the same
    /// mistake as "Unknown package", so only the latter is reported.
    #[test]
    fn uses_unknown_package_supersedes_the_flatteners_no_source_error() {
        let module = parse_bt(
            "Object subclass: Widget\n  uses: nosuchpkg@Foo\n  uses: json@Bar\n  name -> String => \"w\"\n",
        );
        let known: HashSet<String> = HashSet::from(["json".to_string()]);
        let use_of = |pkg: &str| {
            module.classes[0]
                .uses
                .iter()
                .find(|u| u.package.as_ref().is_some_and(|p| p.name == pkg))
                .unwrap()
        };
        let mut diags = vec![
            missing_protocol_diagnostic(use_of("nosuchpkg")),
            missing_protocol_diagnostic(use_of("json")),
        ];
        check(
            &module,
            &known,
            &ClassHierarchy::with_builtins(),
            &mut diags,
        );

        let messages: Vec<_> = diags.iter().map(|d| d.message.to_string()).collect();
        assert_eq!(messages.len(), 2, "{messages:?}");
        assert!(
            messages
                .iter()
                .any(|m| m.contains("Unknown package 'nosuchpkg'")),
            "{messages:?}"
        );
        // A known package's missing source is a different problem: kept.
        assert!(
            messages
                .iter()
                .any(|m| m.contains("no source available") && m.contains("json@Bar")),
            "{messages:?}"
        );
        assert!(
            !messages
                .iter()
                .any(|m| m.contains("no source available") && m.contains("nosuchpkg")),
            "{messages:?}"
        );
    }
}
