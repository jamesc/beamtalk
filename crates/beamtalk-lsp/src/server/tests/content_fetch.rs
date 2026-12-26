// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `load_type_cache` and `fetch_content` tests: live type-cache extraction on a cold cache, and the stdlib content-fetch error/success paths (unsupported scheme, malformed/authority-bearing/query-bearing URIs, ambiguous and registered filenames).

use super::*;

/// `load_type_cache` extracts live from OTP `.beam` files for a
/// workspace root with no prior `beamtalk build` — analogous to
/// `beamtalk-cli`'s `lint_extracts_type_specs_live_on_cold_cache_bt_2851`
/// and `beamtalk-mcp`'s `lint_type_registry_extracts_live_on_cold_cache`.
/// Otherwise the LSP only reads `_build/type_cache/`
/// JSON files directly, so a workspace opened before any build gets an
/// empty registry for the rest of the session.
#[tokio::test]
async fn load_type_cache_extracts_live_on_cold_cache() {
    let temp = tempfile::TempDir::new().unwrap();
    let root = temp.path().to_path_buf();
    // No `_build/` directory exists yet — the cold-cache case.
    assert!(!root.join("_build").exists());

    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    backend.load_type_cache(std::slice::from_ref(&root)).await;

    let svc = backend.service.read_recover();
    let Some(registry) = svc.native_types() else {
        eprintln!(
            "skipping load_type_cache_extracts_live_on_cold_cache: \
                 no OTP .beam files discovered in this environment"
        );
        return;
    };
    assert!(
        registry.lookup("lists", "reverse", 1).is_some(),
        "live extraction with no prior build must still find lists:reverse/1"
    );
    // The extractor writes the same cache a `beamtalk build`/`beamtalk
    // lint` run would.
    assert!(root.join("_build").join("type_cache").exists());
}

/// BT-4022: the same `load_type_cache` walk installs the workspace's
/// project-known Erlang modules (a hex dep's `.beam`, own `native/*.erl`)
/// for the `unresolved_ffi` check — no `beamtalk build` needed for the
/// `native/` tier, and only the `.beam` stem is ever read for the ebin
/// tier, never its content.
#[tokio::test]
async fn load_type_cache_collects_project_known_erlang_modules() {
    let temp = tempfile::TempDir::new().unwrap();
    let root = temp.path().to_path_buf();

    let hex_ebin = root.join("_build/dev/native/default/lib/fakelib/ebin");
    std::fs::create_dir_all(&hex_ebin).unwrap();
    std::fs::write(hex_ebin.join("fakelib.beam"), b"not a real beam").unwrap();
    std::fs::create_dir_all(root.join("native")).unwrap();
    std::fs::write(root.join("native/my_nif.erl"), b"-module(my_nif).\n").unwrap();

    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    backend.load_type_cache(std::slice::from_ref(&root)).await;

    let svc = backend.service.read_recover();
    let known = svc.known_erlang_modules();
    assert!(
        known.contains("fakelib"),
        "hex-dep .beam stem should be known: {known:?}"
    );
    assert!(
        known.contains("my_nif"),
        "own native/*.erl stem should be known: {known:?}"
    );
}

/// BT-4777: the LSP resolves FFI types through `beamtalk-package`'s chain, as
/// `beamtalk lint` does, so a project-local `stubs/` declaration reaches the
/// registry — the auto-extracting walk alone never read stub tiers.
#[tokio::test]
async fn load_type_cache_applies_project_stubs() {
    let temp =
        package_with_stub("declare native: my_ffi_module\n\n  frob: x :: Integer -> Integer\n");
    let root = temp.path().to_path_buf();
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    *backend.type_cache_outcome.lock().unwrap() = Some(extracted_type_specs(true));
    backend.load_type_cache(std::slice::from_ref(&root)).await;

    let svc = backend.service.read_recover();
    let registry = svc
        .native_types()
        .expect("a stub-declared module installs a registry");
    assert!(
        registry.lookup("my_ffi_module", "frob", 1).is_some(),
        "the project stub tier must be applied"
    );
}

/// A package whose `stubs/` holds the one file `stub`.
fn package_with_stub(stub: &str) -> tempfile::TempDir {
    let temp = tempfile::TempDir::new().unwrap();
    let root = temp.path();
    std::fs::write(
        root.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::create_dir_all(root.join("stubs")).unwrap();
    std::fs::write(root.join("stubs/my_ffi.bt"), stub).unwrap();
    temp
}

/// A stub of one function in a module whose types could not be read is used
/// until they can, and does not hide the rest of the module after that.
#[tokio::test]
async fn load_type_cache_completes_a_stubbed_module_on_the_retry() {
    use beamtalk_core::semantic_analysis::InferredType;
    use beamtalk_core::semantic_analysis::type_checker::{FunctionSignature, TypeProvenance};

    let temp = package_with_stub("declare native: my_ffi\n\n  frob: x :: Integer -> Integer\n");
    let root = temp.path().to_path_buf();
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let known = |function: &str| {
        let svc = backend.service.read_recover();
        svc.native_types()
            .is_some_and(|types| types.lookup("my_ffi", function, 1).is_some())
    };

    *backend.type_cache_outcome.lock().unwrap() = Some(extracted_type_specs(false));
    backend.load_type_cache(std::slice::from_ref(&root)).await;
    assert!(known("frob"), "the stub is used meanwhile");
    assert!(!known("other"));

    let mut read = extracted_type_specs(true);
    let signature = |name: &str| FunctionSignature {
        name: name.to_string(),
        arity: 1,
        params: vec![],
        return_type: InferredType::known("Integer"),
        provenance: TypeProvenance::Extracted,
        line: None,
        declared: None,
    };
    read.registry
        .as_mut()
        .unwrap()
        .register_module("my_ffi", vec![signature("frob"), signature("other")]);
    *backend.type_cache_outcome.lock().unwrap() = Some(read);
    backend.load_type_cache(std::slice::from_ref(&root)).await;
    assert!(known("frob"));
    assert!(
        known("other"),
        "the stub alone must not win over the module read in full"
    );
}

/// Diagnostics without some types can be wrong, so the user is told, once, and
/// the root is read again on the next load.
#[tokio::test]
async fn load_type_cache_tells_of_missing_types_once() {
    use futures_util::{FutureExt as _, StreamExt as _};

    let temp = tempfile::TempDir::new().unwrap();
    let root = temp.path().to_path_buf();
    let (service, mut socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    *backend.type_cache_outcome.lock().unwrap() = Some(extracted_type_specs(false));

    backend.load_type_cache(std::slice::from_ref(&root)).await;
    let message = socket.next().await.expect("a message");
    assert_eq!(message.method(), "window/showMessage");
    let text = message.params().expect("params")["message"].to_string();
    assert!(text.contains("types of some Erlang functions"), "{text}");

    backend.load_type_cache(std::slice::from_ref(&root)).await;
    assert!(socket.next().now_or_never().is_none(), "told twice");
    assert_eq!(backend.type_cache_extractions.lock().unwrap().len(), 2);
}

#[tokio::test]
async fn fetch_content_returns_error_for_unsupported_scheme() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let result: tower_lsp::jsonrpc::Result<FetchContentResult> = backend
        .fetch_content(FetchContentParams {
            uri: "file:///some/file.bt".to_string(),
        })
        .await;
    assert!(result.is_err());
    let err = result.unwrap_err();
    assert!(err.message.contains("unsupported URI scheme"));
}

#[tokio::test]
async fn fetch_content_returns_error_for_missing_stdlib_file() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let result: tower_lsp::jsonrpc::Result<FetchContentResult> = backend
        .fetch_content(FetchContentParams {
            uri: "beamtalk-stdlib:///NonExistent.bt".to_string(),
        })
        .await;
    assert!(result.is_err());
    let err = result.unwrap_err();
    assert!(err.message.contains("stdlib source not available"));
    assert!(err.message.contains("NonExistent.bt"));
}

#[tokio::test]
async fn fetch_content_rejects_malformed_stdlib_uri_path() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();

    for bad_uri in &[
        "beamtalk-stdlib:///",
        "beamtalk-stdlib:///sub/integer.bt",
        "beamtalk-stdlib:///Integer.erl",
    ] {
        let result: tower_lsp::jsonrpc::Result<FetchContentResult> = backend
            .fetch_content(FetchContentParams {
                uri: bad_uri.to_string(),
            })
            .await;
        assert!(result.is_err(), "expected error for {bad_uri}");
        let err = result.unwrap_err();
        assert!(
            err.message.contains("invalid stdlib URI path"),
            "expected 'invalid stdlib URI path' in error for {bad_uri}, got: {}",
            err.message
        );
    }
}

#[tokio::test]
async fn fetch_content_rejects_authority_bearing_stdlib_uri() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let result: tower_lsp::jsonrpc::Result<FetchContentResult> = backend
        .fetch_content(FetchContentParams {
            uri: "beamtalk-stdlib://host/integer.bt".to_string(),
        })
        .await;
    assert!(result.is_err());
    let err = result.unwrap_err();
    assert!(
        err.message.contains("invalid stdlib URI"),
        "expected 'invalid stdlib URI' but got: {}",
        err.message
    );
}

#[tokio::test]
async fn fetch_content_rejects_stdlib_uri_with_query_or_fragment() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();

    for bad_uri in &[
        "beamtalk-stdlib:///integer.bt?x=1",
        "beamtalk-stdlib:///integer.bt#section",
    ] {
        let result: tower_lsp::jsonrpc::Result<FetchContentResult> = backend
            .fetch_content(FetchContentParams {
                uri: bad_uri.to_string(),
            })
            .await;
        assert!(result.is_err(), "expected error for {bad_uri}");
        let err = result.unwrap_err();
        assert!(
            err.message.contains("invalid stdlib URI"),
            "expected 'invalid stdlib URI' for {bad_uri}, got: {}",
            err.message
        );
    }
}

#[tokio::test]
async fn fetch_content_returns_error_for_ambiguous_stdlib_filename() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();

    let path1 = Utf8PathBuf::from("/fake/stdlib/a/integer.bt");
    let path2 = Utf8PathBuf::from("/fake/stdlib/b/integer.bt");
    let content = "Object subclass: Integer".to_string();

    {
        let mut stdlib_paths = backend.stdlib_paths.lock_recover();
        stdlib_paths.insert(path1.clone());
        stdlib_paths.insert(path2.clone());
    }
    {
        let mut svc = backend.service.write_recover();
        svc.update_file(path1, content.clone());
        svc.update_file(path2, content);
    }

    let result: tower_lsp::jsonrpc::Result<FetchContentResult> = backend
        .fetch_content(FetchContentParams {
            uri: "beamtalk-stdlib:///integer.bt".to_string(),
        })
        .await;
    assert!(result.is_err());
    let err = result.unwrap_err();
    assert!(
        err.message.contains("ambiguous"),
        "expected 'ambiguous' but got: {}",
        err.message
    );
}

#[tokio::test]
async fn fetch_content_returns_content_for_registered_stdlib_file() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();

    let stdlib_path = Utf8PathBuf::from("/fake/stdlib/integer.bt");
    let content = "Object subclass: Integer\n  + other => 0".to_string();

    {
        let mut stdlib_paths = backend.stdlib_paths.lock_recover();
        stdlib_paths.insert(stdlib_path.clone());
    }
    {
        let mut svc = backend.service.write_recover();
        svc.update_file(stdlib_path, content.clone());
    }

    let result: FetchContentResult = backend
        .fetch_content(FetchContentParams {
            uri: "beamtalk-stdlib:///integer.bt".to_string(),
        })
        .await
        .expect("should return content");
    assert_eq!(result.content, content);
}

/// BT-5251: `native/test/` helpers count as known Erlang modules for files
/// under `test/` only; a `src/` file calling one is still flagged.
#[tokio::test]
async fn test_helpers_known_to_test_files_only() {
    let temp = tempfile::TempDir::new().unwrap();
    let root = temp.path().to_path_buf();
    std::fs::create_dir_all(root.join("native/test")).unwrap();
    std::fs::write(
        root.join("native/test/bt5251_helper.erl"),
        b"-module(bt5251_helper).\n",
    )
    .unwrap();

    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    backend.load_type_cache(std::slice::from_ref(&root)).await;

    let mut svc = backend.service.write_recover();
    if !svc.known_erlang_modules().check_enabled() {
        return; // no OTP: the unresolved_ffi check is off
    }
    let call = "Object subclass: Probe\n  run => (Erlang bt5251_helper) ping\n";
    let utf8 = |p: PathBuf| Utf8PathBuf::from_path_buf(p).unwrap();
    let src = utf8(root.join("src/probe.bt"));
    let test = utf8(root.join("test/probe_test.bt"));
    svc.update_files([
        (src.clone(), call.to_string()),
        (test.clone(), call.to_string()),
    ]);
    let flagged = |f: &Utf8PathBuf| {
        svc.diagnostics(f)
            .iter()
            .any(|d| d.message.contains("bt5251_helper"))
    };
    assert!(flagged(&src), "src/ must not see test helpers");
    assert!(!flagged(&test), "test/ must see native/test helpers");
}
