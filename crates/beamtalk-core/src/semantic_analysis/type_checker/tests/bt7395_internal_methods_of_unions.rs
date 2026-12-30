// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7395 (ADR 0071, E0403): a send to a union is refused when one of its
//! members answers with a method that is internal to another package.

use super::common::*;
use crate::semantic_analysis::{AnalysisContext, PackageContext, analyse_full};
use crate::source_analysis::Severity;

/// The package `lib`.
const LIB: &str = "\
typed Value subclass: Template
  field: name :: String = \"none\"
  internal field: nodes :: List(String) = #()
  internal render -> String => \"r\"
  size -> Integer => 1
  internal class build -> Template => self new

typed Template subclass: Page
  title -> String => \"t\"

typed Value subclass: Plain
  render -> String => \"p\"
  size -> Integer => 2
  class build -> Plain => self new

typed Value subclass: Strict
  field: name :: String = \"none\"
  internal field: token :: String

typed Value subclass: Box(T)
  field: item :: T | Nil = nil
  open -> T | Nil => self.item

type Any = Template | Plain
";

/// The errors and warnings of `source` in the package `package`, which uses
/// `lib`, as `line: message`.
fn findings(package: &str, source: &str) -> Vec<String> {
    let mut classes = ClassHierarchy::extract_class_infos(&parse_ok(LIB));
    for class in &mut classes {
        class.package = Some("lib".into());
    }
    let context = PackageContext::new().with_classes(classes);
    let mut found: Vec<(usize, String)> = analyse_full(
        &parse_ok(source),
        AnalysisContext::default()
            .with_package(&context)
            .with_current_package(package),
    )
    .result
    .diagnostics
    .into_iter()
    .filter(|d| d.severity != Severity::Hint)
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

/// `source` has no finding in `lib` itself. In `app` it has exactly one E0403
/// for each of `expected`: the line, the method and the class it names.
fn refused_outside(source: &str, expected: &[(usize, &str, &str)]) {
    assert_eq!(findings("lib", source), [""; 0], "in the package itself");
    let expected: Vec<String> = expected
        .iter()
        .map(|(line, method, class)| {
            format!(
                "{line}: Method '{method}' of '{class}' is internal to package 'lib' and cannot be called from 'app'"
            )
        })
        .collect();
    assert_eq!(findings("app", source), expected);
}

#[test]
fn a_member_with_an_internal_method_refuses_the_send() {
    refused_outside(
        "Object subclass: Use
  class a: t :: Template | Nil => t render
  class b: t :: Plain | Template => t render
  class c: t :: Page | Nil => t render
  class d: t :: Template | Nil => t nodes
  class e: t :: Template | Nil => t withNodes: #()
  class f: t :: Page | Template => t render
",
        &[
            (2, "render", "Template"),
            (3, "render", "Template"),
            (4, "render", "Page"),
            (5, "nodes", "Template"),
            (6, "withNodes:", "Template"),
            (7, "render", "Page"),
        ],
    );
}

#[test]
fn public_methods_and_unions_without_an_internal_one_stay_allowed() {
    refused_outside(
        "Object subclass: Use
  class a: t :: Template | Nil => t size
  class b: t :: Plain | Template => t size
  class c: t :: Plain | Nil => t render
  class d: t :: Template | Nil => t isNil
  class e: t :: Template | Nil => t =:= nil
",
        &[],
    );
}

#[test]
fn each_message_of_a_cascade_is_checked_once() {
    refused_outside(
        "Object subclass: Use
  class a: t :: Template | Nil =>
    t size;
      render;
      nodes
",
        &[(4, "render", "Template"), (5, "nodes", "Template")],
    );
}

#[test]
fn a_union_from_an_alias_a_type_parameter_or_a_variable_is_checked() {
    refused_outside(
        "type Doc = Template | Plain
Object subclass: Use
  class a: t :: Doc => t render
  class b: b :: Box(Template) => b open render
  class c: flag :: Boolean =>
    x := flag ifTrue: [Template new] ifFalse: [Plain new]
    x render
  class d: l :: List(Template | Plain) => l collect: [:t | t render]
",
        &[
            (3, "render", "Template"),
            (4, "render", "Template"),
            (7, "render", "Template"),
            (8, "render", "Template"),
        ],
    );
}

#[test]
fn a_narrowed_union_is_judged_as_what_is_left() {
    let source = "Object subclass: Use
  class a: t :: Plain | Template => t match: [p :: Plain -> p render; _ -> \"\"]
  class b: t :: Plain | Nil => t isNil ifTrue: [\"\"] ifFalse: [t render]
  class c: t :: Template | Nil => t isNil ifTrue: [\"\"] ifFalse: [t render]
  class d: t :: Template | Plain => t match: [p :: Template -> p render; _ -> \"\"]
";
    let bare = |line: usize| {
        format!(
            "{line}: Method 'render' is internal to package 'lib' and cannot be called from 'app'"
        )
    };
    assert_eq!(findings("lib", source), [""; 0]);
    assert_eq!(findings("app", source), [bare(4), bare(5)]);
}

#[test]
fn a_class_object_in_a_union_is_checked() {
    refused_outside(
        "Object subclass: Use
  class a: c :: Template class | Nil => c build
  class b: c :: Plain class | Nil => c build
",
        &[(2, "build", "Template class")],
    );
}

#[test]
fn a_class_object_in_a_union_creates_no_instance_with_an_internal_field() {
    let source = "Object subclass: Use
  class a: c :: Template class | Nil => c new: #{#nodes => #()}
  class b: c :: Strict class | Nil => c name: \"x\"
  class c: c :: Template class | Nil => c name: \"x\"
";
    assert_eq!(
        findings("app", source),
        [
            "2: Field 'nodes' is internal to package 'lib' and cannot be used from 'app'",
            "3: 'Strict' cannot be created from 'app' with 'name:': its field 'token' is internal to package 'lib' and has no default",
        ]
    );
}

/// A map shape answers as a `Dictionary` and `#foo` as a `Symbol`. A union with
/// `nil` is judged by its other members.
#[test]
fn shapes_and_symbols_are_checked_as_their_class_and_nil_is_skipped() {
    let send = "rejectArgument: 1 selector: #a position: 1 parameter: #b expected: #c";
    let source = format!(
        "typed Value subclass: Own
  {}
Object subclass: Use
  class a: t :: #{{#a => Integer}} | Nil => t {send}
  class b: t :: #foo | #bar => t {send}
  class c: t :: Own | Nil => t {send}
",
        "rejectArgument: a selector: b position: c parameter: d expected: e => 1"
    );
    let refused = |line: usize, class: &str| {
        format!(
            "{line}: Method 'rejectArgument:selector:position:parameter:expected:' of '{class}' is internal to package 'stdlib' and cannot be called from 'app'"
        )
    };
    let e0403: Vec<_> = findings("app", &source)
        .into_iter()
        .filter(|f| f.contains("is internal to"))
        .collect();
    assert_eq!(e0403, [refused(4, "Dictionary"), refused(5, "Symbol")]);
}

#[test]
fn members_without_a_known_class_are_not_checked() {
    refused_outside(
        "Object subclass: Use
  class a: t => t render
",
        &[],
    );
}

/// BT-7418: values whose class got lost on the way to the send, in the forms
/// of `bt7418_class_of_a_value`.
#[test]
fn a_value_that_kept_its_class_is_checked() {
    let uses = "Object subclass: Use
  class a: b :: Block(Template) | Nil => b value render
  class b: l :: List(Template) | List(Plain) => l do: [:x | x render]
  class c: l :: List(Template) =>
    #(_, ...rest) := l
    rest do: [:x | x render]
  class d: t :: Template => (t respondsTo: #render) ifTrue: [t render]
  class e: t :: Template =>
    v := [t] ensure: [nil]
    v render
  class f: t :: Template =>
    v := [t] on: Exception do: [:_e | t]
    v render
";
    let one = "Method 'render' is internal to package 'lib' and cannot be called from 'app'";
    let of_union = one.replace("'render'", "'render' of 'Template'");
    assert_eq!(findings("lib", uses), [""; 0]);
    assert_eq!(
        findings("app", uses),
        [
            format!("2: {one}"),
            format!("3: {of_union}"),
            format!("6: {one}"),
            format!("7: {one}"),
            format!("10: {one}"),
            format!("13: {one}"),
        ]
    );
    let field = "Box(Template) subclass: Mine\n  go -> String | Nil => self.item render\n";
    assert_eq!(findings("lib", field), [""; 0]);
    assert_eq!(findings("app", field), [format!("2: {of_union}")]);
}
