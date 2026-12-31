// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7491: an edit through `beamtalk-mcp` answers with what `beamtalk lint` finds in the code
//! that it brought, before it is in a file. On the real server with a workspace of its own.

mod project;

use project::{Project, cli};
use serde_json::{Value, json};

/// A finding that only lint has: the compiler doesn't warn about it.
const PARENS: &str = "unnecessary parentheses\nHint: Remove the parentheses";

fn method(selector: &str, body: &str) -> Value {
    json!({"class": "Sample", "selector": selector, "body": body})
}

/// One workspace for all the tools: starting one is most of the time.
#[tokio::test]
#[ignore = "integration test"]
async fn every_tool_that_takes_code_says_what_lint_finds_in_it() {
    let project = Project::start().await;

    let answer = project
        .call(
            "save_class",
            json!({
                "source": "Value subclass: Sample\n\n  sealed one => (1)\n",
                "path": "src/sample.bt"
            }),
        )
        .await;
    assert!(
        answer.contains(&format!("Lint, line 3 of the class: {PARENS}")),
        "{answer}"
    );

    // The class has one already. Only what the edit brought is named, by its line.
    let answer = project
        .call("save_method", method("two", "two => (2)"))
        .await;
    assert_eq!(answer.matches("Lint").count(), 1, "{answer}");
    assert!(
        answer.contains(&format!("Lint, line 1 of the method: {PARENS}")),
        "{answer}"
    );
    let answer = project
        .call("save_method", method("two", "two =>\n  3\n  (2)"))
        .await;
    assert!(
        answer.contains("Lint, line 2 of the method: this literal has no effect"),
        "{answer}"
    );
    assert!(
        answer.contains("Lint: the method has 1 finding from before this edit."),
        "{answer}"
    );
    let answer = project.call("save_method", method("two", "two => 2")).await;
    assert!(!answer.contains("Lint"), "{answer}");

    let answer = project
        .call("try_method", method("three", "three => (3)"))
        .await;
    assert!(
        answer.contains(&format!("Lint, line 1 of the method: {PARENS}")),
        "{answer}"
    );

    for code in [
        "Sample >> four => (4)",
        "Sample compile: #five source: \"five => (5)\"",
        "Workspace newClass: \"Value subclass: SampleToo\n\n  one => (1)\n\" at: \"src/sample_too.bt\"",
    ] {
        let answer = project.call("evaluate", json!({"code": code})).await;
        assert!(answer.contains(PARENS), "{answer}");
    }
    // `lint` can't see a class without a file, so only this answer has its findings.
    let code = "Value subclass: Loose\n\n  one => (1)\n";
    let answer = project.call("evaluate", json!({"code": code})).await;
    assert!(
        answer.contains(&format!("Lint, line 3 of the class: {PARENS}")),
        "{answer}"
    );
    // The comment and the definition, without the methods: it makes a method's `sealed` needless.
    let code = "/// Counts.\nsealed Value subclass: Sample";
    let answer = project.call("evaluate", json!({"code": code})).await;
    assert!(
        answer.contains("Lint, line 4 of the class: ") && answer.contains("`sealed`"),
        "{answer}"
    );
    assert!(
        answer.contains("Lint: the class has 4 findings from before this edit."),
        "{answer}"
    );

    let read = project.call("read_class", json!({"class": "Sample"})).await;
    let version = read
        .split("Comment version: ")
        .nth(1)
        .and_then(|rest| rest.split_whitespace().next())
        .unwrap_or_else(|| panic!("{read}"));
    let comment = "Counts, with more words than one line of this project has room for.";
    let answer = project
        .call(
            "change_class_comment",
            json!({"class": "Sample", "comment": comment, "base_version": version}),
        )
        .await;
    // The flush breaks the long line, so it isn't one.
    assert!(!answer.contains("LongLine"), "{answer}");
    assert!(
        answer.contains("Lint: the class has 5 findings from before this edit."),
        "{answer}"
    );

    lint_sees_unsaved_edits(&project).await;
}

/// `lint` finds in the unsaved edits what it finds in the files once they are written.
async fn lint_sees_unsaved_edits(project: &Project) {
    assert!(!project.file("sample.bt").exists());
    let (none, is_error) = project.answer("lint", json!({"path": "src"})).await;
    assert!(
        is_error && none.contains("No .bt or .erl source files found"),
        "{none}"
    );
    let unsaved = project
        .call("lint", json!({"path": "src", "unsaved": true}))
        .await;
    assert_eq!(
        unsaved.matches("unnecessary parentheses").count(),
        4,
        "{unsaved}"
    );
    assert!(unsaved.contains("sample_too.bt"), "{unsaved}");
    let one = project
        .call(
            "lint",
            json!({"path": "src/sample_too.bt", "unsaved": true}),
        )
        .await;
    assert_eq!(one.matches("unnecessary parentheses").count(), 1, "{one}");

    // A folder that isn't on disk yet, until the flush.
    let new_folder = json!({
        "source": "Value subclass: Circle\n\n  one => 1\n\n  two => (2)\n",
        "path": "src/shapes/circle.bt"
    });
    project.call("save_class", new_folder).await;
    let folder = project
        .call("lint", json!({"path": "src/shapes", "unsaved": true}))
        .await;
    assert_eq!(
        folder.matches("unnecessary parentheses").count(),
        1,
        "{folder}"
    );

    // What the workspace said is what `beamtalk lint` says of the files, also of one that
    // moves with its class.
    project
        .call("flush", json!({"confirm_destructive": true}))
        .await;
    project
        .call(
            "rename_class",
            json!({"class": "SampleToo", "new_name": "Moved"}),
        )
        .await;
    let unsaved = project
        .call("lint", json!({"path": "src", "unsaved": true}))
        .await;
    assert!(unsaved.contains("moved.bt"), "{unsaved}");
    assert!(!unsaved.contains("sample_too.bt"), "{unsaved}");
    project
        .call("flush", json!({"confirm_destructive": true}))
        .await;
    let written = project.call("lint", json!({"path": "src"})).await;
    assert_eq!(written, unsaved);
    let out = cli()
        .args(["lint", "--format", "json", "src"])
        .current_dir(project.root.path())
        .output()
        .expect("run lint");
    let out = String::from_utf8_lossy(&out.stdout);
    assert_eq!(
        out.matches("\"unnecessary parentheses\"").count(),
        5,
        "{out}"
    );
}
