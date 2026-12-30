// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A project with a workspace of its own and the real `beamtalk-mcp` on it.

use std::path::PathBuf;
use std::process::{Command, Stdio};

use rmcp::model::{CallToolRequestParams, ContentBlock};
use rmcp::service::RunningService;
use rmcp::{RoleClient, ServiceExt};
use serde_json::Value;

pub struct Project {
    pub root: tempfile::TempDir,
    client: RunningService<RoleClient, ()>,
    _server: tokio::process::Child,
}

pub fn cli() -> Command {
    let bin = beamtalk_workspace::resolve_sibling_binary("beamtalk").expect("build beamtalk");
    let mut command = Command::new(bin);
    command.stdin(Stdio::null()).env("NO_COLOR", "1");
    command
}

impl Project {
    pub async fn start() -> Self {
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

    /// The text that `tool` answers, which is not an error.
    pub async fn call(&self, tool: &'static str, arguments: Value) -> String {
        let (text, is_error) = self.answer(tool, arguments).await;
        assert!(!is_error, "{tool}: {text}");
        text
    }

    /// The text that `tool` answers, and whether it is an error.
    pub async fn answer(&self, tool: &'static str, arguments: Value) -> (String, bool) {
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
        (text, result.is_error == Some(true))
    }

    pub fn file(&self, name: &str) -> PathBuf {
        self.root.path().join("src").join(name)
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
