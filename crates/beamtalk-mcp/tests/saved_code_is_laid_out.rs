// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7486: what an agent writes through `beamtalk-mcp` is laid out as `beamtalk fmt` does
//! it, and the answer has the text as it was recorded. One case for each tool that takes or
//! changes code, on the real server with a workspace of its own.

use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

use rmcp::model::{CallToolRequestParams, ContentBlock};
use rmcp::service::RunningService;
use rmcp::{RoleClient, ServiceExt};
use serde_json::{Value, json};

const LAID_OUT: &str = "The recorded text is laid out differently:\n";

struct Project {
    root: tempfile::TempDir,
    client: RunningService<RoleClient, ()>,
    _server: tokio::process::Child,
}

fn cli() -> Command {
    let bin = beamtalk_workspace::resolve_sibling_binary("beamtalk").expect("build beamtalk");
    let mut command = Command::new(bin);
    command.stdin(Stdio::null()).env("NO_COLOR", "1");
    command
}

impl Project {
    async fn start() -> Self {
        let root = tempfile::tempdir().expect("tempdir");
        std::fs::write(
            root.path().join("beamtalk.toml"),
            "[package]\nname = \"laid_out\"\nversion = \"0.1.0\"\n\n[format]\nline-length = 60\n",
        )
        .expect("manifest");
        std::fs::create_dir(root.path().join("src")).expect("src");
        let mut server = tokio::process::Command::new(env!("CARGO_BIN_EXE_beamtalk-mcp"))
            .arg("-C")
            .arg(root.path())
            .arg("--start")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .kill_on_drop(true)
            .spawn()
            .expect("start beamtalk-mcp");
        let io = (server.stdout.take().unwrap(), server.stdin.take().unwrap());
        let client = ().serve(io).await.expect("MCP handshake");
        Self {
            root,
            client,
            _server: server,
        }
    }

    /// The text that `tool` answers.
    async fn call(&self, tool: &'static str, arguments: Value) -> String {
        let call = CallToolRequestParams::new(tool)
            .with_arguments(arguments.as_object().expect("an object").clone());
        let result = self.client.call_tool(call).await.expect(tool);
        let text = result
            .content
            .iter()
            .filter_map(ContentBlock::as_text)
            .map(|t| t.text.as_str())
            .collect::<Vec<_>>()
            .join("\n");
        assert_ne!(result.is_error, Some(true), "{tool}: {text}");
        text
    }

    fn file(&self, name: &str) -> PathBuf {
        self.root.path().join("src").join(name)
    }

    /// Write what is pending, and check the project as `beamtalk fmt-check` does.
    async fn saved_and_formatted(&self) {
        self.call("flush", json!({"confirm_destructive": true}))
            .await;
        let out = cli()
            .args(["fmt-check", "src"])
            .current_dir(self.root.path())
            .output()
            .expect("run fmt-check");
        assert!(
            out.status.success(),
            "{}{}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = cli()
            .args(["workspace", "stop"])
            .current_dir(self.root.path())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .status();
    }
}

fn read(path: &Path) -> String {
    std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{}: {e}", path.display()))
}

fn assert_recorded(answer: &str, text: &str) {
    assert!(answer.contains(&format!("{LAID_OUT}{text}")), "{answer}");
}

/// One workspace for all the tools: starting one is most of the time.
#[tokio::test]
#[ignore = "integration test"]
async fn every_tool_that_takes_code_records_it_laid_out() {
    let project = Project::start().await;

    // save_class
    let answer = project
        .call(
            "save_class",
            json!({
                "source": "Value subclass: LaidOut\n    field: size::Integer=1\n    one=>1\n",
                "path": "src/laid_out.bt"
            }),
        )
        .await;
    let class = "Value subclass: LaidOut\n  field: size :: Integer = 1\n\n  one => 1";
    assert_recorded(&answer, class);
    project.saved_and_formatted().await;
    assert_eq!(read(&project.file("laid_out.bt")), format!("{class}\n"));

    // save_method: the version in the answer is that of the text in the answer.
    let method = |body: &str| json!({"class": "LaidOut", "selector": "two", "body": body});
    let answer = project
        .call("save_method", method("two=>\n\n      2"))
        .await;
    assert_recorded(&answer, "two => 2");
    let version = answer
        .lines()
        .find_map(|line| line.strip_prefix("Version: "))
        .expect("a version")
        .to_string();
    let mut next = method("two => 22");
    next["base_version"] = json!(version);
    let answer = project.call("save_method", next).await;
    assert!(!answer.contains(LAID_OUT), "{answer}");
    project.saved_and_formatted().await;

    // try_method
    let answer = project.call("try_method", method("two=>\n      3")).await;
    assert_recorded(&answer, "two => 3");
    project.call("save_method", method("two => 22")).await;

    // evaluate: a method, a definition with a class comment, and the messages for both.
    for (code, recorded) in [
        ("LaidOut >> three=>\n\n     3", "three => 3"),
        (
            "/// Laid out.\nValue   subclass: LaidOut\nfield: size::Integer=2",
            "/// Laid out.\nValue subclass: LaidOut\n  field: size :: Integer = 2",
        ),
        ("LaidOut compile: #four source: \"four=>  4\"", "four => 4"),
        (
            "Workspace newClass: \"Value subclass: LaidOutToo\\n    one=>1\\n\" at: \"src/laid_out_too.bt\"",
            "Value subclass: LaidOutToo\n\n  one => 1",
        ),
    ] {
        let answer = project.call("evaluate", json!({"code": code})).await;
        assert_recorded(&answer, recorded);
        project.saved_and_formatted().await;
    }
    for laid_out in [
        "LaidOut >> three => 33",
        "LaidOut >> three => \"é → 3\"",
        "/// Größe.\nValue subclass: LaidOut\n  field: size :: Integer = 2",
        "LaidOut compile: #four source: \"four => 4  // é\"",
    ] {
        let answer = project.call("evaluate", json!({"code": laid_out})).await;
        assert!(!answer.contains(LAID_OUT), "{answer}");
    }

    // rename_method and rename_class: a longer name moves the line breaks.
    let sum = json!({
        "class": "LaidOut", "selector": "sum",
        "body": "sum => self one + self one + self one + self one"
    });
    project.call("save_method", sum).await;
    project.saved_and_formatted().await;
    project
        .call(
            "rename_method",
            json!({"class": "LaidOut", "selector": "one", "new_selector": "aLongerNameThanBefore"}),
        )
        .await;
    project.saved_and_formatted().await;
    project
        .call(
            "rename_class",
            json!({"class": "LaidOut", "new_name": "LaidOutWithALongerName"}),
        )
        .await;
    project.saved_and_formatted().await;

    // remove_method
    project
        .call(
            "remove_method",
            json!({"class": "LaidOutWithALongerName", "selector": "two"}),
        )
        .await;
    project.saved_and_formatted().await;
}

/// Code that parses is never refused for its layout: where the formatter has no place for a
/// comment, the text is recorded as it was sent and the answer says so.
#[tokio::test]
#[ignore = "integration test"]
async fn code_that_the_formatter_refuses_is_recorded_as_sent() {
    let project = Project::start().await;
    let source = "Value subclass: AsSent\n    one=>\n      \"a{1 // why\n}b\"\n";
    let answer = project
        .call(
            "save_class",
            json!({"source": source, "path": "src/as_sent.bt"}),
        )
        .await;
    assert!(
        answer.contains("The new class is not laid out as `beamtalk fmt` does"),
        "{answer}"
    );
    let answer = project
        .call(
            "save_method",
            json!({"class": "AsSent", "selector": "two", "body": "two=>\n  \"a{2 // why\n}b\""}),
        )
        .await;
    assert!(
        answer.contains("`two` is saved as you typed it"),
        "{answer}"
    );
    project
        .call("flush", json!({"confirm_destructive": true}))
        .await;
    let text = read(&project.file("as_sent.bt"));
    assert_eq!(text.matches("// why").count(), 2, "{text}");
}
