// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7059: what a saved method or a compiled class warns about.

use super::*;

/// The messages of the warnings of a successful `response`.
fn messages(response: &Term) -> Vec<String> {
    assert_eq!(
        response_status(response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    response_warnings(response)
        .into_iter()
        .map(|w| w.message)
        .collect()
}

/// The warnings of saving `method` into `class_source`.
fn save(class_source: &str, method: &str) -> Vec<String> {
    messages(&handle_request(&Term::from(Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(class_source)),
        (atom("method_source"), binary(method)),
        (atom("is_class_method"), atom("false")),
    ]))))
}

const UNSAVED: &str = "of `run` is not part of the method, so it is not saved";

#[test]
fn a_comment_above_a_saved_header_is_named() {
    for class in ["Object subclass: C\n", "Object subclass: C\n  run => 0\n"] {
        let warnings = save(class, "// why\nrun => 1");
        assert_eq!(warnings.len(), 1, "{class:?}: {warnings:?}");
        assert!(warnings[0].contains("`// why`"), "{warnings:?}");
        assert!(warnings[0].contains(UNSAVED), "{warnings:?}");
    }
}

#[test]
fn a_comment_standing_above_the_method_is_not_reported() {
    let class = "Object subclass: C\n  // why\n  run => 0\n";
    assert_eq!(save(class, "// why\nrun => 1"), Vec::<String>::new());
}

#[test]
fn doc_comments_and_body_comments_are_not_reported() {
    let method = "/// Runs.\nrun =>\n  // why\n  1\n  // done";
    assert_eq!(save("Object subclass: C\n", method), Vec::<String>::new());
}

#[test]
fn a_doc_comment_after_the_body_is_named() {
    let warnings = save(
        "Object subclass: C\n",
        "run =>\n  1\n  /// later\n  // and more",
    );
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    for (warning, comment) in warnings.iter().zip(["`/// later`", "`// and more`"]) {
        assert!(warning.contains(comment), "{warnings:?}");
        assert!(warning.contains(UNSAVED), "{warnings:?}");
    }
}

/// A comment the layout has no place for stays in the method, which is saved as typed, in
/// its class too, also when another method is saved after it (BT-7486).
#[test]
fn a_method_whose_comment_has_no_place_is_saved_as_typed() {
    let save = |class: &str, method: &str| {
        handle_request(&Term::from(Map::from([
            (atom("command"), atom("compile_method")),
            (atom("class_source"), binary(class)),
            (atom("method_source"), binary(method)),
            (atom("is_class_method"), atom("false")),
        ])))
    };
    for (typed, saved, in_class) in [
        (
            "run   =>\n  \"a{1 // why\n}b\"\n  // done",
            "run =>\n    \"a{1 // why\n  }b\"\n    // done",
            "  run =>\n      \"a{1 // why\n    }b\"\n      // done\n",
        ),
        (
            "/// Runs.\nrun => \"a{1 // why\n}b\"",
            "/// Runs.\nrun => \"a{1 // why\n  }b\"",
            "  /// Runs.\n  run => \"a{1 // why\n    }b\"\n",
        ),
    ] {
        let response = save("Object subclass: C\n", typed);
        let warnings = messages(&response);
        assert_eq!(warnings.len(), 1, "{warnings:?}");
        assert!(
            warnings[0].contains("saved as you typed it") && warnings[0].contains("`// why`"),
            "{warnings:?}"
        );
        let field = |response: &Term, key: &str| response_field_str(response, key).unwrap();
        assert_eq!(field(&response, "method_source"), saved);
        let class = field(&response, "merged_class_source");
        assert_eq!(class, format!("Object subclass: C\n\n{in_class}"));

        let response = save(&class, "other=>2");
        assert_eq!(messages(&response), Vec::<String>::new());
        assert_eq!(
            field(&response, "merged_class_source"),
            format!("{class}\n  other => 2\n")
        );
        // Saved again as it is, it is the same text.
        assert_eq!(field(&save(&class, saved), "method_source"), saved);
    }
}

/// What another save finds in the class keeps its comments: each definition is compared with
/// its own text, so an equal comment elsewhere in the class hides nothing (BT-7486).
#[test]
fn another_save_keeps_every_comment_that_has_no_place() {
    let save = |class: &str, method: &str| {
        let response = handle_request(&Term::from(Map::from([
            (atom("command"), atom("compile_method")),
            (atom("class_source"), binary(class)),
            (atom("method_source"), binary(method)),
            (atom("is_class_method"), atom("false")),
        ])));
        response_field_str(&response, "merged_class_source").unwrap()
    };
    let header = "Value subclass: C\n";
    let field = "  field: a = \"a{1 // why\n  }b\"\n";
    let one = "\n  one => \"a{1 // why\n    }b\"\n";
    let two = "\n  two => \"a{2 // why\n    }b\"\n";
    let placed = "\n  // why\n  placed => 3  // why\n";
    let both = "\n  // why\n  both => \"a{4 // why\n    }b\"\n";
    let outside = "\nC >> outside => \"a{5 // why\n  }b\"\n";
    let new = "\n  new => 9\n";
    for members in [
        vec![one, two],
        vec![placed, one],
        vec![both],
        vec![field, "\n  one => 1\n"],
        vec![field, one, two, placed],
    ] {
        let class = format!("{header}{}", members.concat());
        assert_eq!(save(&class, "new=>9"), format!("{class}{new}"));
    }
    // A method outside the class body goes into it, with its comment.
    let inside = "\n  outside => \"a{5 // why\n    }b\"\n";
    assert_eq!(
        save(&format!("{header}{one}{outside}"), "new=>9"),
        format!("{header}{one}{inside}{new}")
    );
    // The saved method brings the comment that is equal.
    assert_eq!(
        save(&format!("{header}{one}"), "placed=>3 // why"),
        format!("{header}{one}\n  placed => 3  // why\n")
    );
}

/// A comment the parser attaches to nothing is named whatever position it is in.
#[test]
fn a_comment_the_rewrite_cannot_place_is_named() {
    let response =
        handle_compile_expression(&compile_expression_request("C >>  // where\n  run => 1"));
    let warnings = messages(&response);
    assert!(
        warnings.iter().any(|w| w.contains("`// where`")),
        "{warnings:?}"
    );
}

/// A comment after a statement's `.` belongs to the statement.
#[test]
fn a_comment_after_a_period_is_saved() {
    for method in [
        "run =>\n  self a.  // one\n  self b.  // two",
        "run =>\n  [\n    self a.  // one\n  ] value",
    ] {
        let warnings = save("Object subclass: C\n", method);
        assert!(
            !warnings.iter().any(|w| w.contains("is not saved")),
            "{method:?}: {warnings:?}"
        );
    }
}

/// `C >> run => ...` hands the install the comments above the header; the
/// install has the class source, so it names only a comment not in the file.
#[test]
fn a_standalone_definition_leaves_the_header_comments_to_the_install() {
    let response = handle_compile_expression(&compile_expression_request("// why\nC >> run => 1"));
    assert!(messages(&response).iter().all(|w| !w.contains(UNSAVED)));
    let commented = response_field_str(&response, "commented_method_source").unwrap();
    let new = save("Object subclass: C\n", &commented);
    assert!(new.iter().any(|w| w.contains(UNSAVED)), "{new:?}");
    let standing = save("Object subclass: C\n  // why\n  run => 0\n", &commented);
    assert!(
        standing.iter().all(|w| !w.contains(UNSAVED)),
        "{standing:?}"
    );
}

/// A line that is not written takes no words from a later one that is.
#[test]
fn an_unsaved_doc_line_does_not_implicate_a_saved_one() {
    let warnings = save(
        "Object subclass: C\n",
        "/// The old text of the run.\n\n/// The run.\nrun => 1",
    );
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(warnings[0].contains("on line 1"), "{warnings:?}");
}

#[test]
fn a_near_miss_divider_is_reported_by_every_compile_path() {
    let class = "Object subclass: C\n  // == Running ==\n  run => 1\n";
    for warnings in [
        messages(&handle_compile(&compile_request(class))),
        messages(&handle_compile_expression(&compile_expression_request(
            class,
        ))),
        save("Object subclass: C\n", "run =>\n  // == Running ==\n  1"),
    ] {
        let near_misses = warnings
            .iter()
            .filter(|w| w.contains("section divider"))
            .count();
        assert_eq!(near_misses, 1, "{warnings:?}");
    }
}

#[test]
fn a_save_marks_the_warnings_of_the_other_methods() {
    let class = "Object subclass: C\n  old => \"abc\" zzqxwv\n";
    let warnings = save(class, "run => \"abc\" qqjkvw");
    let about = |selector: &str| {
        warnings
            .iter()
            .find(|w| w.contains(selector))
            .unwrap_or_else(|| panic!("no warning about {selector}: {warnings:?}"))
    };
    assert!(
        about("zzqxwv").starts_with("Elsewhere in `C`, not in the saved method: "),
        "{warnings:?}"
    );
    assert!(!about("qqjkvw").contains("Elsewhere"), "{warnings:?}");
}

/// `C >> run => ...` is compiled here and then installed by `compile_method`,
/// which reports the dividers of the method: not twice.
#[test]
fn a_standalone_definition_leaves_its_dividers_to_the_install() {
    let response = handle_compile_expression(&compile_expression_request(
        "C >> run =>\n  // == Running ==\n  1",
    ));
    let warnings = messages(&response);
    assert!(
        !warnings.iter().any(|w| w.contains("section divider")),
        "{warnings:?}"
    );
}

/// The comments that open a bare body are written in the body, so they are
/// saved there, under the `///` block that documents the method.
#[test]
fn a_comment_opening_a_bare_body_is_saved_in_it() {
    for (body, saved) in [
        ("// why\nself run", "run =>\n  // why\n  self run"),
        (
            "  // why\n\n  // how\n  1",
            "run =>\n  // why\n\n  // how\n  1",
        ),
        ("/// Runs.\n// why\n1", "/// Runs.\nrun =>\n  // why\n  1"),
        // `////` is a line comment, not a doc comment.
        ("// why\n//// ----\n1", "run =>\n  // why\n  //// ----\n  1"),
    ] {
        let response = handle_request(&Term::from(Map::from([
            (atom("command"), atom("compile_method")),
            (atom("class_source"), binary("Object subclass: C\n")),
            (atom("method_source"), binary(body)),
            (atom("selector"), binary("run")),
            (atom("is_class_method"), atom("false")),
        ])));
        assert_eq!(
            response_field_str(&response, "method_source").as_deref(),
            Some(saved),
            "{body:?}"
        );
        let warnings = messages(&response);
        assert!(
            !warnings.iter().any(|w| w.contains("is not saved")),
            "{warnings:?}"
        );
    }
}

#[test]
fn a_file_compile_says_the_line_of_a_near_miss_divider() {
    let class = "Object subclass: C\n  // == Running ==\n  run => 1\n";
    let response = handle_compile(&compile_request(class));
    let lines: Vec<_> = response_warnings(&response)
        .into_iter()
        .map(|w| w.line)
        .collect();
    assert_eq!(lines, [Some(2)]);
}

/// A save re-wraps a long `///` paragraph; its words are all written, so it is
/// not named. A word that is not written still is.
#[test]
fn a_reflowed_doc_comment_is_not_reported() {
    let long = "word ".repeat(30);
    for method in [
        format!("/// {long}\nrun => 1"),
        format!("/// {long}\n/// and more\n///\n/// last\nrun => 1"),
    ] {
        let warnings = save("Object subclass: C\n", &method);
        assert!(
            !warnings.iter().any(|w| w.contains("is not saved")),
            "{method:?}: {warnings:?}"
        );
    }
    let warnings = save("Object subclass: C\n", &format!("run => 1\n  /// {long}"));
    assert_eq!(warnings.len(), 1, "{warnings:?}");
}

/// The install reports no divider above the header, so this compile does.
#[test]
fn a_divider_above_a_standalone_header_is_reported() {
    let response = handle_compile_expression(&compile_expression_request(
        "// == Running ==\nC >> run => 1",
    ));
    let warnings = messages(&response);
    let dividers = warnings.iter().filter(|w| w.contains("section divider"));
    assert_eq!(dividers.count(), 1, "{warnings:?}");
}
