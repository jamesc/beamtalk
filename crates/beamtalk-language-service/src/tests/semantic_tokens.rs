// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `textDocument/semanticTokens/full` through `SimpleLanguageService`
//! (BT-6568).

use super::common::*;

/// `source`'s tokens as `line:text type`, with `!` for a declaration and `*`
/// for a standard-library name.
fn tokens_in(service: &SimpleLanguageService, file: &Utf8PathBuf, source: &str) -> Vec<String> {
    let mut end = 0;
    service
        .semantic_tokens(file)
        .iter()
        .map(|token| {
            assert!(token.span.start() >= end, "sorted, without overlaps");
            end = token.span.end();
            let line = source[..token.span.start() as usize].matches('\n').count();
            format!(
                "{line}:{} {}{}{}",
                &source[token.span.as_range()],
                token.kind.lsp_name(),
                if token.is_declaration { "!" } else { "" },
                if token.is_default_library { "*" } else { "" },
            )
        })
        .collect()
}

fn tokens(source: &str) -> Vec<String> {
    let file = Utf8PathBuf::from("main.bt");
    let mut service = SimpleLanguageService::new();
    service.update_file(file.clone(), source.to_string());
    tokens_in(&service, &file, source)
}

#[test]
fn alias_parameters_are_type_parameters() {
    assert_eq!(
        tokens("type Table(Key, V) = Dictionary(Key, List(V))\n"),
        [
            "0:Table type!",
            "0:Key typeParameter!",
            "0:V typeParameter!",
            "0:Dictionary class*",
            "0:Key typeParameter",
            "0:List class*",
            "0:V typeParameter",
        ]
    );
}

#[test]
fn a_type_parameter_hides_a_class_of_the_same_name() {
    assert_eq!(
        tokens("type Box(String) = List(String)\ntype Other = String\n"),
        [
            "0:Box type!",
            "0:String typeParameter!",
            "0:List class*",
            "0:String typeParameter",
            "1:Other type!",
            "1:String class*",
        ]
    );
}

#[test]
fn generic_class_parameters_fields_and_method_types() {
    let source = "\
Value subclass: Box(T)
  field: item :: T = nil

  swap: other :: T -> Box(T) =>
    old := self.item
    copy :: Box(T) := self withItem: other
    copy add: old
    item
";
    assert_eq!(
        tokens(source),
        [
            "0:Value class*",
            "0:Box class!",
            "0:T typeParameter!",
            "1:item property!",
            "1:T typeParameter",
            "3:other parameter!",
            "3:T typeParameter",
            "3:Box class",
            "3:T typeParameter",
            "4:old variable!",
            "4:item property",
            "5:copy variable!",
            "5:Box class",
            "5:T typeParameter",
            "5:other parameter",
            "6:copy variable",
            "6:old variable",
            "7:item property",
        ]
    );
}

#[test]
fn a_protocol_is_an_interface() {
    let source = "\
Protocol define: Shape
  area: scale :: Integer -> Integer

Object subclass: Drawer
  draw: s :: Shape => s area: 1
  show: p :: Printable => p
";
    assert_eq!(
        tokens(source),
        [
            "0:Shape interface!",
            "1:scale parameter!",
            "1:Integer class*",
            "1:Integer class*",
            "3:Object class*",
            "3:Drawer class!",
            "4:s parameter!",
            "4:Shape interface",
            "4:s parameter",
            "5:p parameter!",
            "5:Printable interface*",
            "5:p parameter",
        ]
    );
}

/// `Nil` names the class `UndefinedObject`; `Never` and `Dynamic` name no
/// class, and `nil` is spelled like the literal.
#[test]
fn type_keywords() {
    let source = "\
Object subclass: Foo
  a: x :: Integer | Nil -> Nil => nil
  b: x :: Dynamic -> Never => x
  c: x :: Integer | nil => x
  d: x => x match: [n :: Nil -> n; s :: String -> s]
";
    assert_eq!(
        tokens(source),
        [
            "0:Object class*",
            "0:Foo class!",
            "1:x parameter!",
            "1:Integer class*",
            "1:Nil class*",
            "1:Nil class*",
            "2:x parameter!",
            "2:x parameter",
            "3:x parameter!",
            "3:Integer class*",
            "3:x parameter",
            "4:x parameter!",
            "4:x parameter",
            "4:n variable!",
            "4:Nil class*",
            "4:n variable",
            "4:s variable!",
            "4:String class*",
            "4:s variable",
        ]
    );
}

/// No standard-library source is indexed here.
#[test]
fn a_standard_library_alias() {
    assert_eq!(
        tokens("type Wait = Timeout\n"),
        ["0:Wait type!", "0:Timeout type*"]
    );
}

#[test]
fn blocks_patterns_and_interpolations() {
    let source = "\
Object subclass: Foo
  run: xs =>
    xs do: [:x | Transcript show: \"{x} of {xs}\"]
    xs match: [{#ok, v} -> v; _ -> xs]
";
    assert_eq!(
        tokens(source),
        [
            "0:Object class*",
            "0:Foo class!",
            "1:xs parameter!",
            "2:xs parameter",
            "2:x parameter!",
            "2:Transcript class*",
            "2:x parameter",
            "2:xs parameter",
            "3:xs parameter",
            "3:v variable!",
            "3:v variable",
            "3:xs parameter",
        ]
    );
}

/// An extension's target gets a token whether or not the class is in the same
/// file, where the extension is folded into the class.
#[test]
fn extension_targets() {
    let source = "\
Object subclass: Foo
  one => 1

Foo >> two => 2

String >> shout: n => n
";
    assert_eq!(
        tokens(source),
        [
            "0:Object class*",
            "0:Foo class!",
            "3:Foo class",
            "5:String class*",
            "5:n parameter!",
            "5:n parameter",
        ]
    );
}

#[test]
fn names_that_resolve_to_nothing_get_no_token() {
    let source = "\
Object subclass: Foo
  run -> Never => Missing new: unknown
  me => self
";
    assert_eq!(tokens(source), ["0:Object class*", "0:Foo class!"]);
}

/// The answer for a file follows what the other files declare.
#[test]
fn names_from_other_files() {
    let source = "Object subclass: User\n  a: s :: Thing => s\n";
    let user = Utf8PathBuf::from("user.bt");
    let thing = Utf8PathBuf::from("thing.bt");
    let mut service = SimpleLanguageService::new();
    service.update_file(user.clone(), source.to_string());
    let thing_token = |service: &SimpleLanguageService| {
        tokens_in(service, &user, source)
            .into_iter()
            .find(|t| t.contains("Thing"))
    };
    assert_eq!(thing_token(&service), None);
    for (declaration, expected) in [
        ("Object subclass: Thing\n", "1:Thing class"),
        (
            "Protocol define: Thing\n  go -> Integer\n",
            "1:Thing interface",
        ),
        ("type Thing = Integer\n", "1:Thing type"),
    ] {
        service.update_file(thing.clone(), declaration.to_string());
        assert_eq!(thing_token(&service).as_deref(), Some(expected));
    }
}

/// Spans are byte offsets of whole names, whatever precedes them.
#[test]
fn text_outside_ascii() {
    let source = "\
Object subclass: Foo
  // 🎉 naïve
  run: a => \"héé 🎉 {a}\" ++ a
";
    assert_eq!(
        tokens(source),
        [
            "0:Object class*",
            "0:Foo class!",
            "2:a parameter!",
            "2:a parameter",
            "2:a parameter",
        ]
    );
}

#[test]
fn a_file_with_syntax_errors_keeps_the_tokens_of_what_parses() {
    let source = "\
Object subclass: Foo
  broken: a => a foo: (
  good: b => b

Object subclass: Bar
  fine: c :: Integer => c

type Table(K, V) = Dictionary(K,
";
    let found = tokens(source);
    for expected in [
        "0:Foo class!",
        "1:a parameter!",
        "4:Bar class!",
        "5:c parameter!",
        "5:Integer class*",
        "7:Table type!",
        "7:K typeParameter!",
        "7:K typeParameter",
    ] {
        assert!(found.iter().any(|t| t == expected), "{expected}: {found:?}");
    }
}

/// Error recovery may invent names; no cut of a file may yield a token whose
/// text is not a name, or two that overlap (`tokens` checks the latter).
#[test]
fn every_prefix_of_a_file_yields_whole_names() {
    let source = "\
Value subclass: Box(T)
  field: item :: T = nil
  swap: é :: Box(T) -> T => é match: [{#a, v} -> \"{v}\"; _ -> self.item]

type Table(K, V) = Dictionary(K, List(V)) | Nil
";
    for (cut, _) in source.char_indices() {
        for token in tokens(&source[..cut]) {
            let name = token.split([':', ' ']).nth(1).unwrap();
            assert!(
                name.chars().all(|c| c.is_alphanumeric() || c == '_'),
                "cut at {cut}: {token}"
            );
        }
    }
}

/// An edit that changes no name moves the tokens but not what they say.
#[test]
fn stable_across_edits_that_change_no_name() {
    let before = "\
type Pair(A) = List(A)

Object subclass: Foo
  run: a :: Pair(Integer) =>
    b := a
    b add: 1
";
    let after = "\
// A comment, é.

type Pair(A) = List(A)


Object subclass: Foo
  /// Runs.
  run: a :: Pair(Integer) =>
    b := a

    b remove: 2 + 3
";
    let texts = |source| {
        tokens(source)
            .iter()
            .map(|t| t.split_once(':').unwrap().1.to_string())
            .collect::<Vec<_>>()
    };
    assert_eq!(texts(before), texts(after));
    assert_eq!(tokens(before), tokens(before));
}

#[test]
fn an_unknown_file_has_no_tokens() {
    let service = SimpleLanguageService::new();
    assert!(
        service
            .semantic_tokens(&Utf8PathBuf::from("absent.bt"))
            .is_empty()
    );
}
