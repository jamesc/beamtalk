// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `protocol_sources` wire field (ADR 0127 §10a / BT-3593): a `compile`
//! request carrying a cross-file protocol's full `.bt` source lets `uses:`
//! flatten that protocol's provisions, the same way
//! `beamtalk_repl_loader`'s two-stage protocol-reload fan-out feeds each
//! user's own recompile the just-edited protocol's source. Mirrors
//! `trait_expansion::tests::uses_resolves_against_an_externally_carried_protocol`
//! (same fixture), but exercised through the wire (`handle_compile`) instead
//! of calling `expand_module` directly, so this covers the decode +
//! `pre_loaded_protocol_defs` threading this issue actually added.

use super::*;

const RANKED_SOURCE: &str = "Protocol define: Ranked\n\
     \x20 < other :: Self -> Boolean\n\n\
     \x20 max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]";

const VERSION_SOURCE: &str = "Value subclass: Version\n\
     \x20 uses: Ranked\n\
     \x20 field: major :: Integer = 0\n\n\
     \x20 < other :: Version -> Boolean => self.major < other major";

/// Negative control: without `protocol_sources`, `Version`'s `uses:
/// Ranked` cannot resolve — `Ranked` is defined in neither this
/// request's own source nor any external map — so `compile` reports the
/// "unknown protocol" diagnostic `trait_expansion::expand_module` documents,
/// not a successful compile.
#[test]
fn compile_without_protocol_sources_reports_unknown_protocol() {
    let request = Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary(VERSION_SOURCE)),
        (atom("module_name"), binary("bt@version")),
    ]);

    let response = handle_compile(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("error"),
        "expected an unresolved `uses: Ranked` to fail compilation: {response:?}"
    );
}

/// Positive case: `protocol_sources => #{"Ranked" => <its .bt source>}`
/// lets `Version`'s `uses: Ranked` flatten `max:` in from the
/// wire-carried protocol source, exactly as a real protocol-reload fan-out
/// recompile would supply it.
#[test]
fn compile_with_protocol_sources_flattens_cross_file_uses() {
    let protocol_sources = Term::from(Map::from([(binary("Ranked"), binary(RANKED_SOURCE))]));
    let request = Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary(VERSION_SOURCE)),
        (atom("module_name"), binary("bt@version")),
        (atom("protocol_sources"), protocol_sources),
    ]);

    let response = handle_compile(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "expected `protocol_sources` to resolve `uses: Ranked`: {response:?}"
    );
    let core_erlang =
        response_field_str(&response, "core_erlang").expect("compile response has core_erlang");
    assert!(
        core_erlang.contains("max"),
        "flattened `max:` should appear in the generated Core Erlang: {core_erlang}"
    );
}

/// A `protocol_sources` entry whose source doesn't actually parse to a
/// protocol named after its own key (a malformed/stale entry) degrades
/// gracefully — `Version` still fails to resolve `uses: Ranked`, exactly
/// as if `protocol_sources` had been omitted, rather than the whole request
/// erroring over one unrelated bad entry.
#[test]
fn compile_with_unparseable_protocol_source_degrades_to_unknown_protocol() {
    let protocol_sources = Term::from(Map::from([(
        binary("Ranked"),
        binary("this is not valid beamtalk source :::"),
    )]));
    let request = Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary(VERSION_SOURCE)),
        (atom("module_name"), binary("bt@version")),
        (atom("protocol_sources"), protocol_sources),
    ]);

    let response = handle_compile(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("error"),
        "a malformed protocol_sources entry must not silently succeed: {response:?}"
    );
}

/// BT-3915: the REPL/workspace path resolves the stdlib's own `Comparable`
/// with no `protocol_sources` at all — the stdlib's provision-bearing
/// protocols are the last tier of `uses:` resolution on every surface.
#[test]
fn compile_flattens_a_stdlib_protocol_without_protocol_sources() {
    let source = "Value subclass: Version\n\
         \x20 uses: Comparable\n\
         \x20 field: major :: Integer = 0\n\n\
         \x20 < other :: Version -> Boolean => self.major < other major";
    let request = Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary(source)),
        (atom("module_name"), binary("bt@version")),
    ]);

    let response = handle_compile(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "expected `uses: Comparable` to resolve to the stdlib protocol: {response:?}"
    );
    let core_erlang =
        response_field_str(&response, "core_erlang").expect("compile response has core_erlang");
    assert!(
        core_erlang.contains("between:and:"),
        "the stdlib's `between:and:` provision should be flattened in: {core_erlang}"
    );
}

/// BT-3915: the workspace's own requirements-only `Comparable`, carried on
/// the wire, shadows the stdlib's for a bare `uses: Comparable` — none of the
/// stdlib's provisions are flattened in.
#[test]
fn compile_carried_requirements_only_protocol_shadows_the_stdlib_one() {
    let user_comparable = "Protocol define: Comparable\n\
         \x20 < other :: Self -> Boolean";
    let request = Map::from([
        (atom("command"), atom("compile")),
        (
            atom("source"),
            binary(VERSION_SOURCE.replace("Ranked", "Comparable").as_str()),
        ),
        (atom("module_name"), binary("bt@version")),
        (
            atom("protocol_sources"),
            Term::from(Map::from([(binary("Comparable"), binary(user_comparable))])),
        ),
    ]);

    let response = handle_compile(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    let core_erlang =
        response_field_str(&response, "core_erlang").expect("compile response has core_erlang");
    assert!(
        !core_erlang.contains("between:and:"),
        "the carried Comparable must shadow the stdlib's provisions: {core_erlang}"
    );
}

/// BT-3915: on the REPL/workspace path (no package identity), a
/// `uses: stdlib@Comparable` resolves to the stdlib's protocol even when the
/// workspace carries its own `Comparable` on the wire — as `beamtalk build`
/// resolves it.
#[test]
fn compile_resolves_qualified_stdlib_use_beside_a_carried_namesake() {
    let user_comparable = "Protocol define: Comparable\n\
         \x20 < other :: Self -> Boolean\n\n\
         \x20 localOnly -> Integer => 1";
    let source = "Value subclass: Version\n\
         \x20 uses: stdlib@Comparable\n\
         \x20 field: major :: Integer = 0\n\n\
         \x20 < other :: Version -> Boolean => self.major < other major";
    let request = Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary(source)),
        (atom("module_name"), binary("bt@version")),
        (
            atom("protocol_sources"),
            Term::from(Map::from([(binary("Comparable"), binary(user_comparable))])),
        ),
    ]);

    let response = handle_compile(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    let core_erlang =
        response_field_str(&response, "core_erlang").expect("compile response has core_erlang");
    assert!(
        core_erlang.contains("between:and:") && !core_erlang.contains("localOnly"),
        "expected the stdlib's provisions, not the carried Comparable's: {core_erlang}"
    );
}

/// BT-4828: `protocol_source_paths` rides beside `protocol_sources` so the
/// per-file `'__beamtalk_method_lines'/0` table covers an actor method that a
/// protocol in *another* file provides, with the protocol's file and line.
/// Without the path the flattened method has no row (REPL/workspace loads
/// rendered it as `Class>>dispatch`).
#[test]
fn compile_with_protocol_source_paths_gives_cross_file_provision_a_method_lines_row() {
    const PROTOCOL: &str = "// header\n\n\
         Protocol define: Describable\n\
         \x20 describe -> String => 1 printString\n";
    const ACTOR: &str = "Actor subclass: Report\n  uses: Describable\n\n  bump => 1\n";
    let compile = |with_paths: bool| {
        let mut request = Map::from([
            (atom("command"), atom("compile")),
            (atom("source"), binary(ACTOR)),
            (atom("source_path"), binary("a.bt")),
            (atom("module_name"), binary("bt@report")),
            (
                atom("protocol_sources"),
                Term::from(Map::from([(binary("Describable"), binary(PROTOCOL))])),
            ),
        ]);
        if with_paths {
            request.map.insert(
                atom("protocol_source_paths"),
                Term::from(Map::from([(binary("Describable"), binary("b.bt"))])),
            );
        }
        let response = handle_compile(&request);
        assert_eq!(
            response_status(&response).as_deref(),
            Some("ok"),
            "{response:?}"
        );
        response_field_str(&response, "core_erlang").expect("core_erlang")
    };

    let table_of = |code: &str| -> String {
        code.split("'__beamtalk_method_lines'/0 = fun")
            .nth(1)
            .and_then(|rest| rest.split("'has_method'/1 = fun").next())
            .unwrap_or_else(|| panic!("expected a method-lines table, got:\n{code}"))
            .to_string()
    };

    let without = compile(false);
    let table = table_of(&without);
    assert!(
        table.contains("'bump'") && !table.contains("'describe'"),
        "without a protocol path the provision has no row, got:\n{table}"
    );

    let with = compile(true);
    let table = table_of(&with);
    assert!(
        table.contains("'bump'") && table.contains("'describe'"),
        "with the protocol path the provision has a row, got:\n{table}"
    );
    // Each row is `{<<file bytes>>, {Line, Selector}}`; the file is a binary
    // literal, printed byte by byte.
    let row_of = |selector: &str| -> String {
        let marker = format!("{{4, '{selector}'}}");
        let end = table
            .find(&marker)
            .unwrap_or_else(|| panic!("no row for {selector}: {table}"));
        let start = table[..end].rfind("#{").expect("row start");
        table[start..end].to_string()
    };
    let file_bytes = |file: &str| -> String {
        file.bytes()
            .map(|b| format!("#<{b}>(8,1,'integer',['unsigned'|['big']])"))
            .collect::<Vec<_>>()
            .join(",")
    };
    // `describe` is on line 4 of the protocol's file `b.bt`; `bump` is on
    // line 4 of the actor's own `a.bt`.
    assert!(
        row_of("describe").contains(&file_bytes("b.bt")),
        "the provision's row is under the protocol's file and line, got:\n{table}"
    );
    assert!(
        row_of("bump").contains(&file_bytes("a.bt")),
        "the actor's own row stays under its own file, got:\n{table}"
    );
}

// ---------------------------------------------------------------------------
// BT-6924: every command that compiles or checks a class knows the protocols
// the request carries, not only `compile`.
// ---------------------------------------------------------------------------

/// A protocol's name, the text of the file that declares it, and that file.
type CarriedProtocol<'a> = (&'a str, &'a str, &'a std::path::Path);

/// `request` with the wire fields that carry `protocols`.
fn with_protocols(mut request: Map, protocols: &[CarriedProtocol<'_>]) -> Map {
    let texts: std::collections::HashMap<_, _> = protocols
        .iter()
        .map(|(name, text, _)| (binary(name), binary(text)))
        .collect();
    let paths: std::collections::HashMap<_, _> = protocols
        .iter()
        .map(|(name, _, path)| (binary(name), binary(&path.to_string_lossy())))
        .collect();
    request
        .map
        .insert(atom("protocol_sources"), Term::from(Map::from(texts)));
    request
        .map
        .insert(atom("protocol_source_paths"), Term::from(Map::from(paths)));
    request
}

/// A `compile_method` request that saves `method` on the class in `class_source`.
fn save_method_request(class_source: &str, method: &str) -> Map {
    Map::from([
        (atom("command"), atom("compile_method")),
        (atom("class_source"), binary(class_source)),
        (atom("method_source"), binary(method)),
        (atom("is_class_method"), atom("false")),
    ])
}

/// The messages of an error response, with their lines.
fn error_messages(response: &Term) -> Vec<(String, i32)> {
    assert_eq!(
        response_status(response).as_deref(),
        Some("error"),
        "{response:?}"
    );
    response_diagnostics(response)
        .expect("diagnostics")
        .elements
        .iter()
        .map(|entry| {
            let Term::Map(entry) = entry else {
                panic!("expected a diagnostic map: {entry:?}");
            };
            let Some(Term::FixInteger(line)) = map_get(entry, "line") else {
                panic!("expected a line: {entry:?}");
            };
            (
                map_get(entry, "message")
                    .and_then(term_to_string)
                    .expect("message"),
                line.value,
            )
        })
        .collect()
}

/// The message of every finding a `diagnostics` request reports.
fn findings(response: &Term) -> Vec<String> {
    assert_eq!(
        response_status(response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    response_diagnostics(response)
        .expect("diagnostics")
        .elements
        .iter()
        .map(|entry| {
            let Term::Map(entry) = entry else {
                panic!("expected a diagnostic map: {entry:?}");
            };
            map_get(entry, "message")
                .and_then(term_to_string)
                .expect("message")
        })
        .collect()
}

/// A method saved on a class that uses a protocol of another file compiles, and
/// the class keeps the methods that the protocol provides.
#[test]
fn compile_method_flattens_a_carried_protocol() {
    let request = with_protocols(
        save_method_request(VERSION_SOURCE, "next -> Integer => self.major + 1"),
        &[("Ranked", RANKED_SOURCE, std::path::Path::new("ranked.bt"))],
    );
    let response = handle_request(&Term::from(request));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    let core = response_field_str(&response, "core_erlang").expect("core_erlang");
    assert!(core.contains("'next'"), "the saved method: {core}");
    assert!(core.contains("'max:'"), "the provided method: {core}");
}

/// The stdlib's protocols are known without any wire field.
#[test]
fn compile_method_flattens_a_stdlib_protocol() {
    let request = save_method_request(
        &VERSION_SOURCE.replace("Ranked", "Comparable"),
        "next -> Integer => self.major + 1",
    );
    let response = handle_request(&Term::from(request));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    let core = response_field_str(&response, "core_erlang").expect("core_erlang");
    assert!(core.contains("'between:and:'"), "{core}");
}

/// A protocol that nothing declares is still an error, also when the request
/// carries others.
#[test]
fn compile_method_reports_a_protocol_that_does_not_exist() {
    let request = with_protocols(
        save_method_request(
            &VERSION_SOURCE.replace("Ranked", "NoSuchProtocol"),
            "next -> Integer => self.major + 1",
        ),
        &[("Ranked", RANKED_SOURCE, std::path::Path::new("ranked.bt"))],
    );
    let messages = error_messages(&handle_request(&Term::from(request)));
    assert!(
        messages
            .iter()
            .any(|(m, _)| m.contains("unknown protocol") && m.contains("NoSuchProtocol")),
        "{messages:?}"
    );
}

/// A project on disk with a class and a dependency that declares `Ranked`.
fn project_with_dependency() -> (tempfile::TempDir, std::path::PathBuf, std::path::PathBuf) {
    let dir = tempfile::tempdir().expect("tempdir");
    let root = dir.path();
    let dep = root.join("_build/deps/rankdep");
    std::fs::create_dir_all(root.join("src")).expect("src");
    std::fs::create_dir_all(dep.join("src")).expect("dependency src");
    std::fs::write(
        root.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\n\
         rankdep = { git = \"https://example.test/rankdep\", tag = \"v0.1.0\" }\n",
    )
    .expect("manifest");
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"rankdep\"\nversion = \"0.1.0\"\n",
    )
    .expect("dependency manifest");
    let class_path = root.join("src/version.bt");
    let protocol_path = dep.join("src/ranked.bt");
    std::fs::write(&class_path, VERSION_SOURCE).expect("class");
    std::fs::write(&protocol_path, RANKED_SOURCE).expect("protocol");
    (dir, class_path, protocol_path)
}

/// A dependency's protocol is found by its bare name and by `rankdep@Ranked`, but
/// not under the name of a package that does not declare it.
#[test]
fn compile_method_knows_which_package_a_carried_protocol_is_from() {
    let (_dir, class_path, protocol_path) = project_with_dependency();
    let save = |used: &str| {
        let mut request = with_protocols(
            save_method_request(
                &VERSION_SOURCE.replace("uses: Ranked", &format!("uses: {used}")),
                "next -> Integer => self.major + 1",
            ),
            &[("Ranked", RANKED_SOURCE, &protocol_path)],
        );
        request
            .map
            .insert(atom("source_path"), binary(&class_path.to_string_lossy()));
        handle_request(&Term::from(request))
    };
    for used in ["Ranked", "rankdep@Ranked"] {
        let response = save(used);
        assert_eq!(
            response_status(&response).as_deref(),
            Some("ok"),
            "{used}: {response:?}"
        );
    }
    let messages = error_messages(&save("app@Ranked"));
    assert!(
        messages.iter().any(|(m, _)| m.contains("Ranked")),
        "{messages:?}"
    );
}

/// An error in a method that the protocol provides names the protocol's file and
/// the line there: the saved method and its class do not contain it. A project
/// whose `[diagnostics]` table makes type findings errors can have one.
#[test]
fn compile_method_places_an_error_in_a_provided_method_in_the_protocols_file() {
    const BROKEN: &str = "// header\n\nProtocol define: Ranked\n\
         \x20 < other :: Self -> Boolean\n\n\
         \x20 broken -> Integer => \"text\"\n";
    let (dir, class_path, _) = project_with_dependency();
    std::fs::write(
        dir.path().join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[diagnostics]\ntype = \"error\"\n",
    )
    .expect("manifest");
    let mut request = with_protocols(
        save_method_request(
            &format!("typed {VERSION_SOURCE}"),
            "next -> Integer => self.major + 1",
        ),
        &[("Ranked", BROKEN, &dir.path().join("src/ranked.bt"))],
    );
    request
        .map
        .insert(atom("source_path"), binary(&class_path.to_string_lossy()));
    let messages = error_messages(&handle_request(&Term::from(request)));
    assert!(
        messages
            .iter()
            .any(|(m, line)| m.contains("broken") && m.contains("ranked.bt") && *line == 6),
        "{messages:?}"
    );
}

/// A class typed at the REPL prompt goes through `compile_expression`.
#[test]
fn inline_class_flattens_a_carried_protocol() {
    let carried = with_protocols(
        compile_expression_request(VERSION_SOURCE),
        &[("Ranked", RANKED_SOURCE, std::path::Path::new("ranked.bt"))],
    );
    let response = handle_request(&Term::from(carried));
    assert_ne!(
        response_status(&response).as_deref(),
        Some("error"),
        "{response:?}"
    );
    let missing = handle_request(&Term::from(compile_expression_request(VERSION_SOURCE)));
    let messages = error_messages(&missing);
    assert!(
        messages.iter().any(|(m, _)| m.contains("unknown protocol")),
        "{messages:?}"
    );
}

/// The live check of an editor buffer reports an unknown protocol only when it is
/// unknown, and leaves out findings that lie in the protocol's file.
#[test]
fn diagnostics_know_a_carried_protocol() {
    let request = |source: &str| {
        Map::from([
            (atom("command"), atom("diagnostics")),
            (atom("source"), binary(source)),
        ])
    };
    let check = |protocol: &str| {
        let request = with_protocols(
            request(VERSION_SOURCE),
            &[("Ranked", protocol, std::path::Path::new("ranked.bt"))],
        );
        findings(&handle_request(&Term::from(request)))
    };
    assert_eq!(check(RANKED_SOURCE), Vec::<String>::new());
    assert_eq!(
        check(&format!(
            "{RANKED_SOURCE}\n\n  broken -> Integer => \"text\"\n"
        )),
        Vec::<String>::new(),
        "the position of this error is in the protocol's file"
    );
    let missing = findings(&handle_request(&Term::from(request(VERSION_SOURCE))));
    assert!(
        missing.iter().any(|m| m.contains("unknown protocol")),
        "{missing:?}"
    );
}
