// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7391 (ADR 0071, "Amendment: Internal Fields"): what a package may do
//! with an `internal` field of a class in another package, and in its own.

use super::common::*;
use crate::semantic_analysis::class_hierarchy::ClassInfo;
use crate::semantic_analysis::{AnalysisContext, PackageContext, analyse_full};
use crate::source_analysis::Severity;

/// The package `lib`.
const LIB: &str = "\
internal Value subclass: TplNode
  field: text :: String = \"\"

typed Value subclass: Template
  field: name :: String = \"none\"
  internal field: nodes :: List(TplNode) = #()
  size -> Integer => self.nodes size
  class parse: source :: String -> Template => self name: source nodes: #()

typed Value subclass: Strict
  field: name :: String = \"none\"
  internal field: token :: String
  class make: name :: String -> Strict => Strict name: name token: \"t\"

typed Strict subclass: StrictPlainSub
  field: label :: String = \"l\"

typed Strict subclass: StrictSub
  field: label :: String = \"l\"
  internal field: extra :: Integer = 1

typed Strict subclass: StrictOwnSub
  field: label :: String = \"l\"
  class label: label :: String -> StrictOwnSub =>
    self new: #{#label => label, #token => \"t\"}

typed Value subclass: Hidden
  internal field: secret :: Integer = 0

typed Value subclass: Own
  field: name :: String = \"none\"
  internal field: nodes :: List(TplNode) = #()
  nodes -> Integer => self.nodes size
  class name: name :: String -> Own => self name: name nodes: #()

typed Actor subclass: Machine
  state: speed :: Integer = 0
  internal late state: engine :: String
  internal state: oil :: Integer
  initialize => self.oil := 1
  speed -> Integer => self.speed
";

/// The diagnostics of `source` in the package `package`, which uses `classes`.
fn diagnostics_with(package: &str, source: &str, classes: Vec<ClassInfo>) -> Vec<Diagnostic> {
    let context = PackageContext::new().with_classes(classes);
    analyse_full(
        &parse_ok(source),
        AnalysisContext::default()
            .with_package(&context)
            .with_current_package(package),
    )
    .result
    .diagnostics
}

/// The errors and warnings of `source` in the package `package`, which uses `lib`, as
/// `line: message`, sorted. Missing annotations are left out: every subclass of a
/// `typed` class needs them.
fn findings(package: &str, source: &str) -> Vec<String> {
    let mut classes = ClassHierarchy::extract_class_infos(&parse_ok(LIB));
    for class in &mut classes {
        class.package = Some("lib".into());
    }
    let mut found: Vec<(usize, String)> = diagnostics_with(package, source, classes)
        .into_iter()
        .filter(|d| {
            d.severity != Severity::Hint && d.category != Some(DiagnosticCategory::TypeAnnotation)
        })
        .map(|d| {
            let line = source[..d.span.start() as usize].matches('\n').count() + 1;
            (line, d.message.to_string())
        })
        .collect();
    found.sort();
    found
        .into_iter()
        .map(|(line, message)| format!("{line}: {message}"))
        .collect()
}

/// `source` compiles in `lib` itself without a finding, and in `app` with exactly
/// `expected`.
fn only_outside(source: &str, expected: &[&str]) {
    assert_eq!(findings("lib", source), [""; 0], "in the package itself");
    assert_eq!(findings("app", source), expected);
}

#[test]
fn generated_methods_of_an_internal_field_are_internal() {
    only_outside(
        "Object subclass: Use
  class read: t :: Template => t nodes
  class copy: t :: Template => t withNodes: #()
  class create => Template name: \"x\" nodes: #()
  class create: aClass :: Template class => aClass name: \"x\" nodes: #()
",
        &[
            "2: Method 'nodes' is internal to package 'lib' and cannot be called from 'app'",
            "3: Method 'withNodes:' is internal to package 'lib' and cannot be called from 'app'",
            "4: Method 'name:nodes:' is internal to package 'lib' and cannot be called from 'app'",
            "5: Method 'name:nodes:' is internal to package 'lib' and cannot be called from 'app'",
        ],
    );
}

#[test]
fn the_public_side_of_a_class_with_internal_fields_stays_usable() {
    let source = "Object subclass: Use
  class a -> String => (Template name: \"x\") name
  class b -> Template => Template new
  class c -> Template => Template new: #{#name => \"x\"}
  class d -> Integer => ((Template parse: \"x\") withName: \"y\") size
  class e -> Strict => (Strict make: \"x\") withName: \"y\"
  class f -> Hidden => Hidden new
  class g -> Integer => (Own name: \"x\") nodes
  class h => Machine spawnWith: #{#speed => 3}
  class i => Machine spawn
  class j => StrictOwnSub label: \"x\"
";
    only_outside(source, &[]);
}

#[test]
fn an_internal_field_is_named_by_no_key_and_no_self_access_from_outside() {
    only_outside(
        "Object subclass: Use
  class a => Template new: #{#name => \"x\", #nodes => #()}
  class b => Machine spawnWith: #{#speed => 3, #oil => 2}
  class c => Machine spawnWith: #{#oil => 2} as: #m
  class d => Machine spawnMonitoredWith: #{#oil => 2}
  class e => Machine spawnMonitoredAsyncWith: #{#oil => 2}
",
        &[
            "2: Field 'nodes' is internal to package 'lib' and cannot be used from 'app'",
            "3: Field 'oil' is internal to package 'lib' and cannot be used from 'app'",
            "4: Field 'oil' is internal to package 'lib' and cannot be used from 'app'",
            "5: Field 'oil' is internal to package 'lib' and cannot be used from 'app'",
            "6: Field 'oil' is internal to package 'lib' and cannot be used from 'app'",
        ],
    );
    only_outside(
        "Template subclass: Mine
  read => self.nodes
  bump => self getter
  getter => self name
",
        &["2: Field 'nodes' is internal to package 'lib' and cannot be used from 'app'"],
    );
    only_outside(
        "Machine subclass: Mine
  start => self.engine := \"v8\"
  look => [:x :: Integer | x + self.oil] value: 1
",
        &[
            "2: Field 'engine' is internal to package 'lib' and cannot be used from 'app'",
            "3: Field 'oil' is internal to package 'lib' and cannot be used from 'app'",
        ],
    );
    only_outside(
        "Template >> peek => self.nodes\n",
        &["1: Field 'nodes' is internal to package 'lib' and cannot be used from 'app'"],
    );
}

#[test]
fn a_map_pattern_names_no_internal_field_from_outside() {
    let message = |line: usize| {
        format!("{line}: Field 'nodes' is internal to package 'lib' and cannot be used from 'app'")
    };
    let source = "Object subclass: Use
  class a: t :: Template =>
    #{#nodes => n} := t
    n
  class b: t :: Template | Integer =>
    t match: [#{#nodes => n} -> n; _ -> nil]
  class c: l :: List(Template) =>
    l match: [#(#{#nodes => n}) -> n; _ -> nil]
  class d: t :: Template =>
    #{#name => s} := t
    s
  class e: d :: Dictionary(Symbol, Object) =>
    #{#nodes => n} := d
    n
";
    assert_eq!(findings("lib", source), [""; 0], "in the package itself");
    assert_eq!(
        findings("app", source),
        [message(3), message(6), message(8)]
    );
}

#[test]
fn an_internal_field_without_a_default_blocks_construction_from_outside() {
    let message = |line: usize, class: &str, selector: &str| {
        format!(
            "{line}: '{class}' cannot be created from 'app' with '{selector}': its field \
             'token' is internal to package 'lib' and has no default"
        )
    };
    let source = "Object subclass: Use
  class a => Strict new
  class b => Strict new: #{#name => \"x\"}
  class c => Strict name: \"x\"
  class d => StrictPlainSub label: \"x\"
  class e => StrictSub label: \"x\"
";
    assert_eq!(
        findings("app", source),
        [
            message(2, "Strict", "new"),
            message(3, "Strict", "new:"),
            message(4, "Strict", "name:"),
            message(5, "StrictPlainSub", "label:"),
            message(6, "StrictSub", "label:"),
        ]
    );
    // A subclass in `app` with an internal field of its own: `app` may send both its
    // constructors, and neither sets `token`.
    let source = "typed Strict subclass: Mine
  field: label :: String = \"l\"
  internal field: extra :: Integer = 1
  class a -> Mine => Mine label: \"x\"
  class b -> Mine => Mine label: \"x\" extra: 2
";
    assert_eq!(
        findings("app", source),
        [
            message(4, "Mine", "label:"),
            message(5, "Mine", "label:extra:"),
        ]
    );
}

#[test]
fn an_own_constructor_wins_over_the_generated_one_without_a_warning() {
    let class = |more: &str| {
        format!(
            "typed Value subclass: Page
  field: name :: String = \"none\"
{more}  internal field: size :: Integer = 0
  class name: name :: String -> Page => self new: #{{#name => name, #size => 9}}
"
        )
    };
    let uses = |selectors: &str| format!("{}  class use => Page {selectors}\n", class(""));
    assert_eq!(findings("lib", &uses("name: \"x\"")), [""; 0]);

    // The own constructor stays when a public field is added; the generated
    // one then has another selector, as for a class without internal fields.
    let public = |source: &str| {
        let infos = ClassHierarchy::extract_class_infos(&parse_ok(source));
        let page = infos.iter().find(|info| info.name == "Page").unwrap();
        let mut names: Vec<_> = page
            .class_methods
            .iter()
            .filter(|method| !method.is_internal)
            .map(|method| method.selector.to_string())
            .collect();
        names.sort_unstable();
        names
    };
    assert_eq!(public(&class("")), ["name:"]);
    assert_eq!(
        public(&class("  field: title :: String = \"\"\n")),
        ["name:", "name:title:"]
    );
}

#[test]
fn an_internal_state_that_nothing_sets_is_named_at_spawn() {
    let mut classes = ClassHierarchy::extract_class_infos(&parse_ok(
        "typed Actor subclass: Pump\n  internal state: oil :: Integer\n",
    ));
    for class in &mut classes {
        class.package = Some("lib".into());
    }
    let found = diagnostics_with(
        "app",
        "Object subclass: Use\n  class a => Pump spawn\n",
        classes,
    );
    let hints: Vec<_> = found.iter().filter_map(|d| d.hint.as_deref()).collect();
    assert_eq!(
        hints,
        [
            "`oil` is internal to another package, which has to give it a default value or assign it in `initialize`"
        ]
    );
}

#[test]
fn a_public_field_cannot_become_internal_in_a_subclass() {
    for package in ["lib", "app"] {
        assert_eq!(
            findings(
                package,
                "Template subclass: Mine
  internal field: name :: String = \"x\"
"
            ),
            ["2: Field 'name' of 'Mine' can't be 'internal': it is public in 'Template'"]
        );
    }
}

#[test]
fn a_subclass_elsewhere_cannot_declare_a_field_of_the_same_name() {
    let source = "Template subclass: Mine
  field: nodes :: List(String) = #()
";
    let found = findings("app", source);
    assert!(
        found.contains(
            &"2: Field 'nodes' of 'Mine' has the name of a field that 'Template' declares \
              'internal' to package 'lib'"
                .to_string()
        ),
        "{found:?}"
    );
}

#[test]
fn the_type_of_an_internal_field_may_be_internal() {
    let class = |modifier: &str| {
        format!(
            "typed Value subclass: Page
  {modifier}field: node :: TplNode = TplNode new
"
        )
    };
    assert_eq!(findings("lib", &class("internal ")), [""; 0]);
    let public = findings("lib", &class(""));
    assert!(!public.is_empty(), "a public field still leaks the class");
    assert!(
        public
            .iter()
            .all(|f| f.contains("Internal class 'TplNode'")),
        "{public:?}"
    );
}

#[test]
fn a_method_that_replaces_a_generated_one_of_an_internal_field_warns_from_outside() {
    let found = findings(
        "app",
        "Template subclass: Mine
  nodes => 3
",
    );
    assert_eq!(found.len(), 1, "{found:?}");
    assert!(
        found[0].contains("nodes") && found[0].contains("internal"),
        "{found:?}"
    );
}

#[test]
fn nothing_is_checked_where_no_package_is_known() {
    let mut classes = ClassHierarchy::extract_class_infos(&parse_ok(LIB));
    for class in &mut classes {
        class.package = Some("lib".into());
    }
    let context = PackageContext::new().with_classes(classes);
    let diagnostics = analyse_full(
        &parse_ok("(Template name: \"x\" nodes: #()) nodes"),
        AnalysisContext::default().with_package(&context),
    )
    .result
    .diagnostics;
    assert!(
        diagnostics
            .iter()
            .all(|d| d.category != Some(DiagnosticCategory::Visibility)),
        "{diagnostics:?}"
    );
}
