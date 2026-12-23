// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `textDocument/semanticTokens/full` (BT-6568): the announced legend, the
//! relative UTF-16 encoding, and the refresh request.

use super::*;
use futures_util::StreamExt;
use tower_lsp::lsp_types::{
    PartialResultParams, SemanticTokensFullOptions, SemanticTokensLegend, SemanticTokensResult,
    SemanticTokensServerCapabilities, TextDocumentIdentifier, WorkDoneProgressParams,
};

async fn announced_legend(backend: &Backend) -> SemanticTokensLegend {
    let provider = backend
        .initialize(InitializeParams::default())
        .await
        .expect("initialize ok")
        .capabilities
        .semantic_tokens_provider;
    let Some(SemanticTokensServerCapabilities::SemanticTokensOptions(options)) = provider else {
        panic!("expected semantic token options, got {provider:?}");
    };
    assert_eq!(options.full, Some(SemanticTokensFullOptions::Bool(true)));
    assert_eq!(options.range, None);
    options.legend
}

async fn request(backend: &Backend, uri: Url) -> Option<Vec<tower_lsp::lsp_types::SemanticToken>> {
    let answer = backend
        .semantic_tokens_full(SemanticTokensParams {
            text_document: TextDocumentIdentifier { uri },
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .expect("semantic tokens ok")?;
    match answer {
        SemanticTokensResult::Tokens(tokens) => Some(tokens.data),
        SemanticTokensResult::Partial(partial) => panic!("not a full answer: {partial:?}"),
    }
}

/// The answer for `source`, decoded the way a client does it: absolute
/// positions, text cut out of the line's UTF-16 code units, and names from
/// the legend.
async fn decoded(source: &str) -> Vec<String> {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend = service.inner();
    let legend = announced_legend(backend).await;
    let path = Utf8PathBuf::from_path_buf(std::env::temp_dir().join("bt_semantic_tokens.bt"))
        .expect("utf-8 temp dir");
    let uri = open_test_file(backend, &path, source);
    let lines: Vec<Vec<u16>> = source.lines().map(|l| l.encode_utf16().collect()).collect();
    let (mut line, mut start) = (0, 0);
    request(backend, uri)
        .await
        .expect("an open file has an answer")
        .into_iter()
        .map(|token| {
            if token.delta_line > 0 {
                start = 0;
            }
            line += token.delta_line;
            start += token.delta_start;
            let units = &lines[line as usize][start as usize..][..token.length as usize];
            let mut text = format!(
                "{line}:{start} {} {}",
                String::from_utf16(units).expect("whole characters"),
                legend.token_types[token.token_type as usize].as_str()
            );
            for (bit, modifier) in legend.token_modifiers.iter().enumerate() {
                if token.token_modifiers_bitset & (1 << bit) != 0 {
                    text.push(' ');
                    text.push_str(modifier.as_str());
                }
            }
            text
        })
        .collect()
}

#[tokio::test]
async fn every_token_type_and_modifier_reaches_the_client() {
    let source = "\
type Pair(A) = List(A)
Protocol define: Shape
  area -> Integer
Value subclass: Box
  field: item = 1
  run: p :: Shape => v := self.item
";
    assert_eq!(
        decoded(source).await,
        [
            "0:5 Pair type declaration",
            "0:10 A typeParameter declaration",
            "0:15 List class defaultLibrary",
            "0:20 A typeParameter",
            "1:17 Shape interface declaration",
            "2:10 Integer class defaultLibrary",
            "3:0 Value class defaultLibrary",
            "3:16 Box class declaration",
            "4:9 item property declaration",
            "5:7 p parameter declaration",
            "5:12 Shape interface",
            "5:21 v variable declaration",
            "5:31 item property",
        ]
    );
}

/// `é` is two bytes and one UTF-16 unit; `🎉` is four bytes and two units.
#[tokio::test]
async fn positions_count_utf16_code_units() {
    let source = "\
Object subclass: Foo
  run: a => \"é🎉\" ++ a ++ \"🎉{a}\" ++ a
";
    assert_eq!(
        decoded(source).await,
        [
            "0:0 Object class defaultLibrary",
            "0:17 Foo class declaration",
            "1:7 a parameter declaration",
            "1:21 a parameter",
            "1:30 a parameter",
            "1:37 a parameter",
        ]
    );
}

#[tokio::test]
async fn a_file_with_a_syntax_error_is_still_answered() {
    let found = decoded("Object subclass: Foo\n  run: a => a foo: (\n  ok: b => b\n").await;
    assert!(
        found.contains(&"0:17 Foo class declaration".to_string()),
        "{found:?}"
    );
}

#[tokio::test]
async fn a_file_the_server_does_not_know_has_no_answer() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let missing = std::env::temp_dir().join("bt_semantic_tokens_missing.bt");
    let uri = Url::from_file_path(missing).expect("path → uri");
    assert_eq!(request(service.inner(), uri).await, None);
}

/// The methods of what the server sends for a republish pass with no file
/// open, when the client's capabilities are `capabilities`. A `logMessage`
/// sent last marks the end.
async fn sent_by_republish(capabilities: serde_json::Value) -> Vec<String> {
    let (mut service, mut socket) = tower_lsp::LspService::new(Backend::new);
    let root = unique_temp_dir("semantic_tokens_refresh");
    initialize_service_with(&mut service, root.as_ref(), capabilities).await;
    let backend = service.inner();
    let republish = async {
        backend.republish_open_diagnostics().await;
        // Lets the spawned refresh request run before the marker.
        tokio::task::yield_now().await;
        backend
            .client
            .log_message(tower_lsp::lsp_types::MessageType::LOG, "end")
            .await;
    };
    let read = async {
        let mut methods = Vec::new();
        loop {
            let message = socket.next().await.expect("the socket stays open");
            if message.method() == "window/logMessage" {
                return methods;
            }
            methods.push(message.method().to_string());
        }
    };
    let ((), methods) = tokio::join!(republish, read);
    methods
}

/// Tokens depend on the other indexed files, so a republish pass asks the
/// client to request them again, if it can.
#[tokio::test]
async fn a_republish_pass_refreshes_the_tokens() {
    let able = serde_json::json!({"workspace": {"semanticTokens": {"refreshSupport": true}}});
    assert_eq!(
        sent_by_republish(able).await,
        ["workspace/semanticTokens/refresh"]
    );
    assert_eq!(
        sent_by_republish(serde_json::json!({})).await,
        Vec::<String>::new()
    );
}
