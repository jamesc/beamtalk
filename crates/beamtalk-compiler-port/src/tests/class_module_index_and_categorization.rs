// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `build_class_module_index_in_source`, and `categorize_methods` divider grouping.

use super::*;

// --- build_class_module_index_in_source tests ---

#[test]
fn build_class_module_index_in_source_root_file() {
    let request = Map::from([
        (atom("command"), atom("build_class_module_index_in_source")),
        (
            atom("source"),
            binary("Object subclass: HttpResponse\n  ok -> Boolean => true\n"),
        ),
        (atom("relative_path"), binary("HttpResponse.bt")),
        (atom("package_name"), binary("web")),
    ]);
    let response = handle_build_class_module_index_in_source(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    assert_eq!(
        map_get(m, "module_name").and_then(term_to_string),
        Some("bt@web@http_response".to_string()),
        "{response:?}"
    );
    assert_eq!(
        map_get(m, "classes").and_then(term_to_string_list),
        Some(vec!["HttpResponse".to_string()]),
        "{response:?}"
    );
}

#[test]
fn build_class_module_index_in_source_subdirectory_and_multiple_classes() {
    // Exercises the exact bug shape a regex scanner would risk: a
    // subdirectory path segment and more than one
    // class declared in the same file.
    let request = Map::from([
        (atom("command"), atom("build_class_module_index_in_source")),
        (
            atom("source"),
            binary("Object subclass: Alpha\n\nActor subclass: Beta\n  state: x = 0\n"),
        ),
        (atom("relative_path"), binary("util/multi.bt")),
        (atom("package_name"), binary("web")),
    ]);
    let response = handle_build_class_module_index_in_source(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    assert_eq!(
        map_get(m, "module_name").and_then(term_to_string),
        Some("bt@web@util@multi".to_string()),
        "{response:?}"
    );
    assert_eq!(
        map_get(m, "classes").and_then(term_to_string_list),
        Some(vec!["Alpha".to_string(), "Beta".to_string()]),
        "{response:?}"
    );
}

#[test]
fn build_class_module_index_in_source_invalid_path_segment_is_structured_error() {
    let request = Map::from([
        (atom("command"), atom("build_class_module_index_in_source")),
        (atom("source"), binary("Object subclass: Foo\n")),
        (atom("relative_path"), binary("bad-segment.bt")),
        (atom("package_name"), binary("web")),
    ]);
    let response = handle_build_class_module_index_in_source(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
    assert_eq!(
        map_get(m, "reason"),
        Some(&atom("invalid_path_segment")),
        "{response:?}"
    );
}

#[test]
fn build_class_module_index_in_source_missing_field_is_error() {
    let request = Map::from([
        (atom("command"), atom("build_class_module_index_in_source")),
        (atom("relative_path"), binary("foo.bt")),
        (atom("package_name"), binary("web")),
    ]);
    let response = handle_build_class_module_index_in_source(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
}

// --- categorize_methods tests ---

const CATEGORY_FIXTURE: &str = "\
Object subclass: Counter
  // === Construction ===
  class new => self basicNew

  // === Arithmetic ===
  increment => self.value := self.value + 1
  decrement => self.value := self.value - 1
";

const DIVIDER_FIXTURE: &str = "\
Object subclass: Counter

  foo => 1

  // === Section ===

  class bar => 2
";

#[test]
fn categorize_methods_groups_by_divider() {
    let request = Map::from([
        (atom("command"), atom("categorize_methods")),
        (atom("source"), binary(CATEGORY_FIXTURE)),
        (atom("class_name"), binary("Counter")),
    ]);
    let response = handle_categorize_methods(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let Some(Term::List(categories)) = map_get(m, "categories") else {
        panic!("categories should be a list: {response:?}");
    };
    assert_eq!(categories.elements.len(), 2);

    let Term::Map(first) = &categories.elements[0] else {
        panic!("category should be a map");
    };
    assert_eq!(
        map_get(first, "name").and_then(term_to_string).as_deref(),
        Some("Construction")
    );
    let Some(Term::List(first_methods)) = map_get(first, "methods") else {
        panic!("methods should be a list");
    };
    assert_eq!(first_methods.elements.len(), 1);
    let Term::Map(first_method) = &first_methods.elements[0] else {
        panic!("method should be a map");
    };
    assert_eq!(
        map_get(first_method, "selector")
            .and_then(term_to_string)
            .as_deref(),
        Some("new")
    );
    assert_eq!(map_get(first_method, "side"), Some(&atom("class")));

    let Term::Map(second) = &categories.elements[1] else {
        panic!("category should be a map");
    };
    assert_eq!(
        map_get(second, "name").and_then(term_to_string).as_deref(),
        Some("Arithmetic")
    );
    let Some(Term::List(second_methods)) = map_get(second, "methods") else {
        panic!("methods should be a list");
    };
    assert_eq!(second_methods.elements.len(), 2);
}

// `divider_span`/method `span` extend the original
// `name`/`selector`/`side`-only shape — the Cockpit's `save-section`
// write path needs the divider's own byte span to splice a rename.
#[test]
fn categorize_methods_groups_by_divider_includes_spans() {
    let request = Map::from([
        (atom("command"), atom("categorize_methods")),
        (atom("source"), binary(DIVIDER_FIXTURE)),
        (atom("class_name"), binary("Counter")),
    ]);
    let response = handle_categorize_methods(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let Some(Term::List(categories)) = map_get(m, "categories") else {
        panic!("categories should be a list: {response:?}");
    };
    assert_eq!(categories.elements.len(), 2, "{response:?}");

    let Term::Map(ref leading) = categories.elements[0] else {
        panic!("category should be a map");
    };
    assert_eq!(map_get(leading, "name"), Some(&atom("undefined")));
    let Some(Term::List(leading_methods)) = map_get(leading, "methods") else {
        panic!("methods should be a list");
    };
    assert_eq!(leading_methods.elements.len(), 1);

    let Term::Map(ref section) = categories.elements[1] else {
        panic!("category should be a map");
    };
    assert_eq!(
        map_get(section, "name").and_then(term_to_string),
        Some("Section".to_string())
    );
    assert!(
        matches!(map_get(section, "divider_span"), Some(Term::Map(_))),
        "{response:?}"
    );
    let Some(Term::List(section_methods)) = map_get(section, "methods") else {
        panic!("methods should be a list");
    };
    assert_eq!(section_methods.elements.len(), 1);
    let Term::Map(ref bar) = section_methods.elements[0] else {
        panic!("method should be a map");
    };
    assert_eq!(
        map_get(bar, "selector").and_then(term_to_string),
        Some("bar".to_string())
    );
    assert_eq!(map_get(bar, "side"), Some(&atom("class")));
    assert!(
        matches!(map_get(bar, "span"), Some(Term::Map(_))),
        "{response:?}"
    );
}

#[test]
fn categorize_methods_no_dividers_is_single_unnamed_category() {
    let request = Map::from([
        (atom("command"), atom("categorize_methods")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
    ]);
    let response = handle_categorize_methods(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let Some(Term::List(categories)) = map_get(m, "categories") else {
        panic!("categories should be a list: {response:?}");
    };
    assert_eq!(categories.elements.len(), 1, "{response:?}");
    let Term::Map(ref category) = categories.elements[0] else {
        panic!("category should be a map");
    };
    // `name` is always present, using the atom `undefined` as
    // the "absent" sentinel — see `handle_categorize_methods`'s doc for
    // why this supersedes the original omitted-key convention.
    assert_eq!(map_get(category, "name"), Some(&atom("undefined")));
}

#[test]
fn categorize_methods_class_not_found_is_structured_error() {
    let request = Map::from([
        (atom("command"), atom("categorize_methods")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("NoSuchClass")),
    ]);
    let response = handle_categorize_methods(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
    assert_eq!(map_get(m, "reason"), Some(&atom("class_not_found")));
}

#[test]
fn categorize_methods_missing_source_field_is_error() {
    let request = Map::from([
        (atom("command"), atom("categorize_methods")),
        (atom("class_name"), binary("Counter")),
    ]);
    let response = handle_categorize_methods(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
}

// --- module_name_for_path tests (BT-4868) ---

/// Conformance: the shared module-naming corpus. The Erlang side runs the same
/// cases through the real port in `beamtalk_compiler_tests`
/// (`module_naming_corpus_matches_rust_test`), and `beamtalk_core`'s
/// `module_name_for_path` is what both build on.
#[test]
fn module_name_for_path_matches_shared_corpus() {
    let path = beamtalk_workspace::cargo_workspace_root!()
        .join("runtime/apps/beamtalk_compiler/test/fixtures/module_naming_corpus.json");
    let raw = std::fs::read_to_string(&path)
        .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
    let corpus: Vec<serde_json::Value> = serde_json::from_str(&raw).expect("corpus is JSON array");
    assert!(
        corpus.len() >= 10,
        "corpus must cover src/test/none/invalid"
    );

    for case in &corpus {
        let field = |k: &str| case[k].as_str().unwrap_or_else(|| panic!("{case}: no {k}"));
        let request = Map::from([
            (atom("command"), atom("module_name_for_path")),
            (atom("path"), binary(field("path"))),
            (atom("package_name"), binary(field("package"))),
            (atom("root_kind"), binary(field("root"))),
        ]);
        let response = handle_module_name_for_path(&request);
        let Term::Map(ref m) = response else {
            panic!("{case}: expected map response, got {response:?}");
        };
        if let Some(expected) = case["module"].as_str() {
            assert_eq!(
                map_get(m, "status"),
                Some(&atom("ok")),
                "{case}: {response:?}"
            );
            assert_eq!(
                map_get(m, "module_name").and_then(term_to_string),
                Some(expected.to_string()),
                "{case}"
            );
        } else {
            assert_eq!(
                map_get(m, "status"),
                Some(&atom("error")),
                "{case}: {response:?}"
            );
            assert_eq!(
                map_get(m, "reason"),
                Some(&atom(case["error"].as_str().unwrap())),
                "{case}"
            );
        }
    }
}

#[test]
fn module_name_for_path_rejects_unknown_root_kind() {
    let request = Map::from([
        (atom("command"), atom("module_name_for_path")),
        (atom("path"), binary("a.bt")),
        (atom("package_name"), binary("web")),
        (atom("root_kind"), binary("lib")),
    ]);
    let response = handle_module_name_for_path(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_ne!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
}

// --- outline_source tests (BT-7374) ---

fn outline(source: &str) -> (bool, Vec<Map>) {
    let answer = handle_outline_source(&Map::from([
        (atom("command"), atom("outline_source")),
        (atom("source"), binary(source)),
    ]));
    let Term::Map(m) = answer else {
        panic!("Expected map response, got: {answer:?}");
    };
    assert_eq!(map_get(&m, "status"), Some(&atom("ok")), "{m:?}");
    let complete = map_get(&m, "complete").and_then(term_to_bool).unwrap();
    (complete, maps(&m, "classes"))
}

#[test]
fn outline_source_has_methods_outside_of_the_class_and_a_superclass_with_its_package() {
    let (complete, classes) = outline(
        "stdlib@TestCase subclass: ATest\n  one => 1\n\n\
         /// Two.\nATest >> testTwo => Helper new go\n\n\
         ATest class >> make => self new\n",
    );
    assert!(complete);
    let class = &classes[0];
    assert_eq!(
        map_get(class, "superclass"),
        Some(&binary("TestCase")),
        "{class:?}"
    );
    assert_eq!(
        map_get(class, "references"),
        Some(&Term::from(List::from(vec![binary("Helper")])))
    );
    let methods = maps(class, "methods");
    let names: Vec<_> = methods
        .iter()
        .map(|m| (map_get(m, "selector"), map_get(m, "class_side")))
        .collect();
    assert_eq!(
        names,
        [
            (Some(&binary("one")), Some(&atom("false"))),
            (Some(&binary("testTwo")), Some(&atom("false"))),
            (Some(&binary("make")), Some(&atom("true"))),
        ]
    );
    assert_eq!(
        map_get(&methods[1], "line"),
        Some(&beamtalk_etf::int_term(5))
    );
    assert_eq!(
        map_get(&methods[1], "source"),
        Some(&binary("/// Two.\nATest >> testTwo => Helper new go\n"))
    );
    let sends = maps(&methods[1], "sends");
    assert_eq!(sends.len(), 2, "{sends:?}");
    assert!(
        sends
            .iter()
            .all(|s| map_get(s, "line") == Some(&beamtalk_etf::int_term(5)))
    );
}

#[test]
fn outline_source_says_what_other_files_can_need() {
    let answer = |source: &str| {
        let Term::Map(m) = handle_outline_source(&Map::from([(atom("source"), binary(source))]))
        else {
            panic!("not a map");
        };
        m
    };
    let shared = |source: &str| {
        map_get(&answer(source), "shared")
            .and_then(term_to_bool)
            .unwrap()
    };
    assert!(!shared("Object subclass: Helper\n  go => 1\n"));
    assert!(shared("type Kind = #a | #b\n"));
    assert_eq!(
        map_get(
            &answer(
                "type Kind = Left | Right\n\n\
                 Protocol define: Makes\n  made: a :: Part -> Whole\n  make => Helper new\n"
            ),
            "references"
        ),
        Some(&Term::from(List::from(
            ["Helper", "Left", "Part", "Right", "Whole"]
                .map(binary)
                .to_vec()
        )))
    );
}

#[test]
fn outline_source_has_the_classes_that_a_field_names() {
    let (_, classes) = outline("TestCase subclass: ATest\n  field: h = Helper new\n");
    assert_eq!(
        map_get(&classes[0], "references"),
        Some(&Term::from(List::from(vec![binary("Helper")])))
    );
    let (_, classes) = outline("Base(Part) subclass: ATest\n  uses: Makes(Whole)\n");
    assert_eq!(
        map_get(&classes[0], "references"),
        Some(&Term::from(List::from(vec![
            binary("Part"),
            binary("Whole")
        ])))
    );
}

fn maps(of: &Map, key: &str) -> Vec<Map> {
    let Some(Term::List(list)) = map_get(of, key) else {
        panic!("missing {key}: {of:?}");
    };
    list.elements
        .iter()
        .map(|t| match t {
            Term::Map(m) => m.clone(),
            _ => panic!("not a map: {t:?}"),
        })
        .collect()
}

fn text(of: &Map, key: &str) -> String {
    map_get(of, key).and_then(term_to_string).unwrap()
}

fn number(of: &Map, key: &str) -> usize {
    map_get(of, key).and_then(term_to_usize).unwrap()
}

#[test]
fn outline_source_has_the_classes_and_methods_of_the_file() {
    let source = "// A file.\n\n/// Checks the counter.\nTestCase subclass: CounterTest\n  field: \
                  counter = nil\n\n  /// It counts.\n  testUp =>\n    c := Counter new\n    c up; up\n\n  \
                  class help -> Printer => Printer new\n\nabstract Object subclass: Helper\n";
    let (complete, classes) = outline(source);
    assert!(complete);
    assert_eq!(classes.len(), 2);

    let test = &classes[0];
    assert_eq!(text(test, "name"), "CounterTest");
    assert_eq!(text(test, "superclass"), "TestCase");
    assert_eq!(number(test, "line"), 4);
    assert_eq!(text(test, "comment").trim(), "Checks the counter.");
    assert_eq!(
        text(test, "definition"),
        "TestCase subclass: CounterTest\n  field: counter = nil"
    );
    assert_eq!(
        map_get(test, "references"),
        Some(&Term::from(List::from(vec![
            binary("Counter"),
            binary("Printer")
        ])))
    );

    let methods = maps(test, "methods");
    let up = &methods[0];
    assert_eq!(text(up, "selector"), "testUp");
    assert_eq!(number(up, "line"), 8);
    assert_eq!(
        text(up, "source"),
        "  /// It counts.\n  testUp =>\n    c := Counter new\n    c up; up\n"
    );
    let sends: Vec<_> = maps(up, "sends")
        .iter()
        .map(|send| (text(send, "selector"), number(send, "line")))
        .collect();
    assert_eq!(
        sends,
        [("new".into(), 9), ("up".into(), 10), ("up".into(), 10)]
    );
    assert_eq!(map_get(&methods[1], "class_side"), Some(&atom("true")));

    assert_eq!(map_get(&classes[1], "abstract"), Some(&atom("true")));
    assert_eq!(text(&classes[1], "comment"), "");
}

/// What is there still counts, and the answer says that it may not be all.
#[test]
fn outline_source_says_when_the_file_has_an_error() {
    let (complete, classes) =
        outline("TestCase subclass: BrokenTest\n  testOne => 1\n  testTwo => (1 +\n");
    assert!(!complete);
    assert_eq!(text(&classes[0], "name"), "BrokenTest");
}

// --- scan_source_dependencies tests (BT-4861) ---

fn scan_source_dependencies(source: &str) -> Map {
    let request = Map::from([
        (atom("command"), atom("scan_source_dependencies")),
        (atom("source"), binary(source)),
    ]);
    let response = handle_scan_source_dependencies(&request);
    let Term::Map(m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(&m, "status"), Some(&atom("ok")), "{m:?}");
    m
}

fn scan_class_pairs(m: &Map) -> Vec<(String, Option<String>)> {
    let Some(Term::List(list)) = map_get(m, "classes") else {
        panic!("missing classes: {m:?}");
    };
    list.elements
        .iter()
        .map(|t| {
            let Term::Map(c) = t else {
                panic!("class entry not a map: {t:?}");
            };
            (
                map_get(c, "name").and_then(term_to_string).unwrap(),
                map_get(c, "superclass").and_then(term_to_string),
            )
        })
        .collect()
}

#[test]
fn scan_source_dependencies_ignores_doc_comment_and_finds_all_classes() {
    let m = scan_source_dependencies(
        "/// Example:\n/// Actor subclass: MyDelegate\nObject subclass: Base\n\nBase subclass: Derived\n",
    );
    assert_eq!(
        scan_class_pairs(&m),
        vec![
            ("Base".to_string(), Some("Object".to_string())),
            ("Derived".to_string(), Some("Base".to_string())),
        ]
    );
}

#[test]
fn scan_source_dependencies_package_qualified_superclass_is_omitted() {
    let m = scan_source_dependencies("json@Parser subclass: Lenient\n");
    assert_eq!(scan_class_pairs(&m), vec![("Lenient".to_string(), None)]);
}

#[test]
fn scan_source_dependencies_lists_the_declared_protocols() {
    let m = scan_source_dependencies(
        "/// Protocol define: Quoted\nProtocol define: Greets\n  greeting -> String\n\n\
         Protocol define: Waves\n  wave -> String\n",
    );
    assert_eq!(
        map_get(&m, "protocols").and_then(term_to_string_list),
        Some(vec!["Greets".to_string(), "Waves".to_string()])
    );
}

/// BT-6964: a class is loaded after the protocols it uses. A qualified one is another
/// package's.
#[test]
fn scan_source_dependencies_lists_the_protocols_a_class_uses() {
    let m = scan_source_dependencies(
        "Object subclass: Foo\n  uses: Greets\n  uses: json@Parser\n  uses: Waves\n",
    );
    let Some(Term::List(classes)) = map_get(&m, "classes") else {
        panic!("no classes: {m:?}");
    };
    let Term::Map(class) = &classes.elements[0] else {
        panic!("not a map: {classes:?}");
    };
    assert_eq!(
        map_get(class, "uses").and_then(term_to_string_list),
        Some(vec!["Greets".to_string(), "Waves".to_string()])
    );
}

/// BT-7303: the classes that must be there when the code runs.
#[test]
fn scan_source_dependencies_lists_the_classes_the_code_refers_to() {
    let m = scan_source_dependencies(
        "/// Commented new\nActor subclass: Foo\n  state: a = InState new\n  \
         state: b :: InType = nil\n  \
         bar: x :: InType -> InType => #(1) collect: [:e | InBlock new: \"InString\"]\n  \
         baz => json@Parser new\n  \
         class qux => InClass a; b\n",
    );
    assert_eq!(
        map_get(&m, "class_refs").and_then(term_to_string_list),
        Some(vec![
            "InBlock".to_string(),
            "InClass".to_string(),
            "InState".to_string()
        ]),
        "{m:?}"
    );
}

#[test]
fn scan_source_dependencies_native_refs_skip_comments_and_strings() {
    let m = scan_source_dependencies(
        "// (Erlang commented_out) native: also_commented\n\
         Object subclass: Foo native: real_backing\n  \
         bar => (Erlang lists) reverse: #(1)\n  \
         baz => 'Erlang in_string'\n  \
         qux => 'native: in_string'\n  \
         dup => Erlang lists sort: #(2)\n",
    );
    assert_eq!(
        map_get(&m, "native_refs").and_then(term_to_string_list),
        Some(vec!["lists".to_string(), "real_backing".to_string()]),
        "{m:?}"
    );
}
