// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7306: the values of a literal `Cls new: #{...}` are checked against the
//! declared types of the fields, with the verdict, severity and wording of the
//! keyword constructor's arguments.

use super::common::*;
use crate::source_analysis::{DiagnosticCategory, Severity};

/// `Mouse new: #{#name => value}` and `Mouse name: value`, for a field
/// `name :: declared` and `v :: given` in scope.
fn both_forms(declared: &str, given: &str, value: &str) -> [Vec<(Severity, String)>; 2] {
    let run = |construct: String| {
        let source = format!(
            "Protocol define: Zzquacks\n  zzquack -> String\n\n\
             Object subclass: Zzduck\n  zzquack -> String => \"q\"\n\n\
             type Zzside = #left | #right\n\n\
             typed Value subclass: Zzmouse\n  field: name :: {declared}\n\n\
             typed Object subclass: Zzuser\n  \
             class run: v :: {given} -> Zzmouse => {construct}\n"
        );
        analyse_diags(&source)
            .into_iter()
            .filter(|d| d.category == Some(DiagnosticCategory::Type))
            .map(|d| (d.severity, d.message.to_string()))
            .collect::<Vec<_>>()
    };
    [
        run(format!("Zzmouse new: #{{#name => {value}}}")),
        run(format!("Zzmouse name: {value}")),
    ]
}

/// Both forms agree, and answer what the map form reports.
fn agreed(declared: &str, given: &str, value: &str) -> Vec<(Severity, String)> {
    let [map, keyword] = both_forms(declared, given, value);
    let expected: Vec<_> = keyword
        .iter()
        .map(|(severity, message)| {
            let message = message
                .replace("Argument 1 of 'name:'", "Field 'name' of 'new:'")
                .replace("argument 1 of 'name:'", "field 'name' of 'new:'");
            (*severity, message)
        })
        .collect();
    assert_eq!(map, expected, "`{declared}`, `{given}`, `{value}`");
    map
}

#[test]
fn a_wrong_value_is_reported_like_the_keyword_form() {
    assert_eq!(
        agreed("String", "String", "5"),
        [(
            Severity::Warning,
            "Field 'name' of 'new:' on Zzmouse expects String, got Integer".to_string()
        )]
    );
}

#[test]
fn the_same_values_are_wrong_as_in_the_keyword_form() {
    for (declared, given, value) in [
        ("String", "String", "nil"),
        ("String", "Integer", "v"),
        ("Integer | Nil", "String", "v"),
        ("Zzside", "String", "#up"),
        ("Zzside", "String", "v"),
        ("List(Integer)", "String", "#(1, v)"),
        ("List(Integer)", "List(String)", "v"),
        ("#{#a => Integer}", "String", "#{#a => v}"),
        ("Zzquacks", "Integer", "v"),
        ("Symbol \\ #a", "String", "#a"),
        ("Integer", "Object", "String"),
        ("Block(Integer)", "String", "v"),
        ("Zzduck", "String | Symbol", "v"),
    ] {
        let found = agreed(declared, given, value);
        assert_eq!(found.len(), 1, "`{declared}`, `{value}`: {found:?}");
        assert_eq!(found[0].0, Severity::Warning, "{found:?}");
    }
}

#[test]
fn a_union_that_fits_in_part_is_a_hint() {
    let found = agreed("String", "String | Nil", "v");
    assert!(
        matches!(found.as_slice(), [(Severity::Hint, _)]),
        "{found:?}"
    );
}

#[test]
fn values_that_fit_are_silent() {
    for (declared, given, value) in [
        ("String", "String", "v"),
        ("String", "Dynamic", "v"),
        ("Object", "Integer", "v"),
        ("String | Nil", "Integer", "nil"),
        ("Integer | #infinity", "Integer", "#infinity"),
        ("Zzside", "String", "#left"),
        ("List(Integer)", "String", "#()"),
        ("List(Integer)", "Integer", "#(1, v)"),
        ("Number", "Integer", "v"),
        ("Zzquacks", "Zzduck", "v"),
        ("Class", "Integer", "String"),
        ("#{#a => Integer}", "Integer", "#{#a => v}"),
    ] {
        let found = agreed(declared, given, value);
        assert!(found.is_empty(), "`{declared}`, `{value}`: {found:?}");
    }
}

const MOUSE: &str = "typed Value subclass: Zzmouse\n  field: name :: String\n  \
                     field: age :: Integer = 0\n  field: tag :: Symbol = #a\n";

#[test]
fn every_wrong_value_is_reported_at_the_value() {
    let source = format!(
        "{MOUSE}\nObject subclass: Zzuser\n  run => Zzmouse new: #{{#name => 5, #age => \"x\", #tag => #b}}\n"
    );
    let found: Vec<_> = type_diags(&source)
        .iter()
        .map(|d| source[d.span.start() as usize..d.span.end() as usize].to_string())
        .collect();
    assert_eq!(found, ["5", "\"x\""]);
}

#[test]
fn other_receivers_of_the_same_class_are_checked() {
    let found = type_messages(&format!(
        "{MOUSE}\n  class make => self new: #{{#name => 1}}\n\n\
         Zzmouse subclass: Zzfieldmouse\n\n\
         Object subclass: Zzuser\n  \
         sub => Zzfieldmouse new: #{{#name => 2}}\n  \
         held: aClass :: Zzmouse class => aClass new: #{{#name => 3}}\n"
    ));
    assert_eq!(
        found,
        [
            "Field 'name' of 'new:' on Zzmouse expects String, got Integer",
            "Field 'name' of 'new:' on Zzfieldmouse expects String, got Integer",
            "Field 'name' of 'new:' on Zzmouse expects String, got Integer",
        ]
    );
}

#[test]
fn a_type_parameter_accepts_any_value() {
    let found = type_messages(
        "typed Value subclass: Zzbox(T)\n  field: item :: T\n\n\
         Object subclass: Zzuser\n  run => Zzbox new: #{#item => 5}\n",
    );
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn a_type_parameter_a_superclass_argument_fixes_is_checked() {
    let boxes = "typed Value subclass: Zzbox(T)\n  field: item :: T\n\n\
                 Zzbox(String) subclass: Zznamebox\n\n\
                 Zzbox(Symbol) subclass: Zztagbox\n\n\
                 Zznamebox subclass: Zzlongnamebox\n\n";
    for (construct, wrong) in [
        ("Zznamebox new: #{#item => 5}", true),
        ("Zznamebox item: 5", true),
        ("Zzlongnamebox new: #{#item => 5}", true),
        ("Zznamebox new: #{#item => \"n\"}", false),
        ("Zztagbox new: #{#item => #a}", false),
    ] {
        let found = type_messages(&format!(
            "{boxes}Object subclass: Zzuser\n  run => {construct}\n"
        ));
        assert_eq!(found.len(), usize::from(wrong), "{construct}: {found:?}");
        assert!(
            found
                .iter()
                .all(|m| m.ends_with("expects String, got Integer")),
            "{construct}: {found:?}"
        );
    }
}

#[test]
fn a_map_that_is_not_a_literal_is_not_checked() {
    let found = type_messages(&format!(
        "{MOUSE}\nObject subclass: Zzuser\n  run =>\n    m := #{{#name => 5}}\n    Zzmouse new: m\n"
    ));
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn a_class_with_its_own_new_is_not_checked() {
    let found = type_messages(
        "Value subclass: Zzown\n  field: name :: String = \"\"\n  \
         class new: parts => self name: \"n\"\n\n\
         Object subclass: Zzuser\n  run => Zzown new: #{#name => 5}\n",
    );
    assert!(found.is_empty(), "{found:?}");
}

#[test]
fn expect_type_silences_it() {
    let found = diags_with_expect(&format!(
        "{MOUSE}\nObject subclass: Zzuser\n  run =>\n    @expect type\n    Zzmouse new: #{{\n      #name => 5\n    }}\n"
    ));
    assert_clean_diags(&found, "@expect type covers the values of the map");
}
