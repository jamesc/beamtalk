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

/// The `protocol_sources` field: each protocol's name, the text of its file and the
/// file's path.
fn protocol_source_list(entries: &[(&str, &str, Option<&str>)]) -> Term {
    let entries: Vec<Term> = entries
        .iter()
        .map(|(name, text, path)| {
            let mut entry = Map::from([(atom("name"), binary(name)), (atom("text"), binary(text))]);
            if let Some(path) = path {
                entry.map.insert(atom("path"), binary(path));
            }
            Term::from(entry)
        })
        .collect();
    Term::from(eetf::List::from(entries))
}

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
    let protocol_sources = protocol_source_list(&[("Ranked", RANKED_SOURCE, None)]);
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
/// protocol of its name (a malformed/stale entry) degrades
/// gracefully — `Version` still fails to resolve `uses: Ranked`, exactly
/// as if `protocol_sources` had been omitted, rather than the whole request
/// erroring over one unrelated bad entry.
#[test]
fn compile_with_unparseable_protocol_source_degrades_to_unknown_protocol() {
    let protocol_sources =
        protocol_source_list(&[("Ranked", "this is not valid beamtalk source :::", None)]);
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
            protocol_source_list(&[("Comparable", user_comparable, None)]),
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
            protocol_source_list(&[("Comparable", user_comparable, None)]),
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

/// BT-4828: a protocol's path rides beside its text, so an actor method that a
/// protocol in *another* file provides carries the protocol's file and line,
/// not a bare line.
#[test]
fn compile_with_a_protocol_path_gives_cross_file_provision_its_file() {
    const PROTOCOL: &str = "// header\n\n\
         Protocol define: Describable\n\
         \x20 describe -> String => 1 printString\n";
    const ACTOR: &str = "Actor subclass: Report\n  uses: Describable\n\n  bump => 1\n";
    let compile = |path: Option<&str>| {
        let request = Map::from([
            (atom("command"), atom("compile")),
            (atom("source"), binary(ACTOR)),
            (atom("source_path"), binary("a.bt")),
            (atom("module_name"), binary("bt@report")),
            (
                atom("protocol_sources"),
                protocol_source_list(&[("Describable", PROTOCOL, path)]),
            ),
        ]);
        let response = handle_compile(&request);
        assert_eq!(
            response_status(&response).as_deref(),
            Some("ok"),
            "{response:?}"
        );
        response_field_str(&response, "core_erlang").expect("core_erlang")
    };

    let function_of = |code: &str, selector: &str| -> String {
        code.split(&format!("\n'__method_{selector}'/2 = "))
            .nth(1)
            .and_then(|rest| rest.split("\n\n").next())
            .unwrap_or_else(|| panic!("no function for {selector}, got:\n{code}"))
            .to_string()
    };
    // `describe` is on line 4 of the protocol's file `b.bt`; `bump` is on
    // line 4 of the actor's own `a.bt`.
    for (path, describe) in [
        (None, "-| [4] )"),
        (Some("b.bt"), "-| [4, {'file', \"b.bt\"}] )"),
    ] {
        let code = compile(path);
        let function = function_of(&code, "describe");
        assert!(function.ends_with(describe), "{path:?}, got:\n{function}");
        let function = function_of(&code, "bump");
        assert!(
            function.ends_with("-| [4, {'file', \"a.bt\"}] )"),
            "{path:?}, got:\n{function}"
        );
    }
}

// ---------------------------------------------------------------------------
// BT-6924: every command that compiles or checks a class knows the protocols
// the request carries, not only `compile`.
// ---------------------------------------------------------------------------

/// A protocol's name, the text of the file that declares it, and that file.
type CarriedProtocol<'a> = (&'a str, &'a str, &'a std::path::Path);

/// `request` with the wire field that carries `protocols`.
fn with_protocols(mut request: Map, protocols: &[CarriedProtocol<'_>]) -> Map {
    let entries: Vec<_> = protocols
        .iter()
        .map(|(name, text, path)| (*name, *text, path.to_str()))
        .collect();
    request
        .map
        .insert(atom("protocol_sources"), protocol_source_list(&entries));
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

/// BT-6949: two dependencies with a protocol of the same name. `uses: dep@Ranked`
/// takes that package's, and a plain name takes the file's own package's, else the
/// one of the dependency that `beamtalk build` compiles first, in whatever order the
/// request carries them. The prompt and a class of the project resolve alike.
#[test]
fn a_protocol_name_of_two_packages_resolves_as_in_a_build() {
    let dir = tempfile::tempdir().expect("tempdir");
    let package = |name: &str, dependencies: &str| {
        let root = dir.path().join(name);
        std::fs::create_dir_all(root.join("src")).expect("src");
        std::fs::write(
            root.join("beamtalk.toml"),
            format!(
                "[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n\
                 [dependencies]\n{dependencies}"
            ),
        )
        .expect("manifest");
        std::fs::write(root.join("src/version.bt"), "// see `provided`").expect("class");
        root
    };
    let app = package(
        "app",
        "one = { path = \"../one\" }\ntwo = { path = \"../two\" }\n",
    );
    // `two` depends on `one`, so the build compiles `one` first.
    let one = package("one", "");
    let two = package("two", "one = { path = \"../one\" }\n");
    let ranked = |word: &str| format!("{RANKED_SOURCE}\n\n  {word} -> String => \"{word}\"\n");
    let (from_one, from_two) = (ranked("fromOne"), ranked("fromTwo"));
    let (path_one, path_two) = (one.join("src/ranked.bt"), two.join("src/ranked.bt"));
    let mut carried: Vec<CarriedProtocol<'_>> = vec![
        ("Ranked", &from_one, &path_one),
        ("Ranked", &from_two, &path_two),
    ];

    let provided = |used: &str, home: Option<&std::path::Path>, carried: &[CarriedProtocol<'_>]| {
        let source = VERSION_SOURCE.replace("uses: Ranked", &format!("uses: {used}"));
        let mut request = match home {
            Some(_) => Map::from([
                (atom("command"), atom("compile")),
                (atom("source"), binary(source.as_str())),
                (atom("module_name"), binary("bt@version")),
            ]),
            None => compile_expression_request(&source),
        };
        if let Some(home) = home {
            let path = home.join("src/version.bt");
            request
                .map
                .insert(atom("source_path"), binary(&path.to_string_lossy()));
        }
        request
            .map
            .insert(atom("project_root"), binary(&app.to_string_lossy()));
        let response = handle_request(&Term::from(with_protocols(request, carried)));
        let core = response_field_str(&response, "core_erlang")
            .unwrap_or_else(|| panic!("{used}: {response:?}"));
        ["fromOne", "fromTwo"]
            .into_iter()
            .filter(|word| core.contains(&format!("'{word}'")))
            .collect::<Vec<_>>()
    };
    for _ in 0..2 {
        for home in [Some(app.as_path()), None] {
            assert_eq!(provided("one@Ranked", home, &carried), ["fromOne"]);
            assert_eq!(provided("two@Ranked", home, &carried), ["fromTwo"]);
            assert_eq!(provided("Ranked", home, &carried), ["fromOne"]);
        }
        assert_eq!(provided("Ranked", Some(&two), &carried), ["fromTwo"]);
        carried.reverse();
    }
}

/// A dependency's protocol comes with the dependency's name, which holds when its
/// directory is gone.
#[test]
fn a_carried_protocol_belongs_to_the_package_it_names() {
    let (_dir, class_path, _) = project_with_dependency();
    let compile = |used: &str| {
        let entry = Map::from([
            (atom("name"), binary("Ranked")),
            (atom("text"), binary(RANKED_SOURCE)),
            (atom("path"), binary("/gone/src/ranked.bt")),
            (atom("package"), binary("elsewhere")),
        ]);
        let source = VERSION_SOURCE.replace("uses: Ranked", &format!("uses: {used}"));
        handle_compile(&Map::from([
            (atom("command"), atom("compile")),
            (atom("source"), binary(source.as_str())),
            (atom("module_name"), binary("bt@version")),
            (atom("source_path"), binary(&class_path.to_string_lossy())),
            (
                atom("protocol_sources"),
                Term::from(eetf::List::from(vec![Term::from(entry)])),
            ),
        ]))
    };
    for (used, status) in [("elsewhere@Ranked", "ok"), ("other@Ranked", "error")] {
        let response = compile(used);
        assert_eq!(
            response_status(&response).as_deref(),
            Some(status),
            "{used}: {response:?}"
        );
    }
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

/// A file's warning in a method that the protocol provides names the protocol's
/// file and the line there too (BT-6983).
#[test]
fn compile_places_a_warning_in_a_provided_method_in_the_protocols_file() {
    let ranked = format!("{RANKED_SOURCE}\n\n  odd -> Integer => 3 zzqxwv");
    let request = Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary(VERSION_SOURCE)),
        (atom("module_name"), binary("bt@version")),
        (
            atom("protocol_sources"),
            protocol_source_list(&[("Ranked", &ranked, Some("src/ranked.bt"))]),
        ),
    ]);
    let warnings = response_warnings(&handle_compile(&request));
    let found = warnings
        .iter()
        .find(|w| w.message.contains("zzqxwv"))
        .unwrap_or_else(|| panic!("no such warning: {warnings:?}"));
    assert_eq!(
        (found.file.as_deref(), found.line),
        (Some("src/ranked.bt"), Some(6))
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
/// unknown, and names the protocol's file for a finding that lies there.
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
    let found = check(&format!(
        "{RANKED_SOURCE}\n\n  broken -> Integer => \"text\"\n"
    ));
    assert!(
        found
            .iter()
            .any(|finding| finding.contains("(in protocol Ranked, ranked.bt:")),
        "{found:?}"
    );
    let missing = findings(&handle_request(&Term::from(request(VERSION_SOURCE))));
    assert!(
        missing.iter().any(|m| m.contains("unknown protocol")),
        "{missing:?}"
    );
}

/// A finding in a method the buffer's class gets from another file's protocol
/// is reported on the `uses:` clause, naming the place in that file.
#[test]
fn diagnostics_reports_a_finding_in_a_provided_method() {
    let protocol = "Protocol define: Probing\n  shout => nowhere\n";
    let source = "Object subclass: Alpha\n  uses: Probing\n";
    let request = Map::from([
        (atom("command"), atom("diagnostics")),
        (atom("source"), binary(source)),
        (
            atom("protocol_sources"),
            protocol_source_list(&[("Probing", protocol, Some("src/probing.bt"))]),
        ),
    ]);

    let response = handle_diagnostics(&request);
    let messages = diagnostic_messages(&response);
    let expected = "Undefined variable: nowhere (in protocol Probing, src/probing.bt:2:12)";
    assert!(messages.iter().any(|m| m == expected), "{messages:?}");
}

/// An `@expect` in the protocol's method covers the finding in every user, as in
/// `beamtalk build`.
#[test]
fn diagnostics_honours_an_expect_in_a_provided_method() {
    let protocol =
        "Protocol define: Probing\n  shout => [\n    @expect dnu\n    3 bogus\n  ] value\n";
    let request = Map::from([
        (atom("command"), atom("diagnostics")),
        (
            atom("source"),
            binary("Object subclass: Alpha\n  uses: Probing\n"),
        ),
        (
            atom("protocol_sources"),
            protocol_source_list(&[("Probing", protocol, Some("src/probing.bt"))]),
        ),
    ]);

    let messages = diagnostic_messages(&handle_diagnostics(&request));
    assert!(
        !messages.iter().any(|m| m.contains("bogus")),
        "{messages:?}"
    );
}

/// BT-7365: the live image knows only the selectors of a protocol. What its methods answer
/// is in the source, which the request has too: without it `state` was sent to `Dynamic`,
/// and a file that builds did not load alone.
#[test]
fn compile_knows_the_types_of_a_protocol_that_is_already_loaded() {
    let selector = Map::from([
        (atom("selector"), atom("state")),
        (atom("arity"), Term::from(eetf::FixInteger::from(0))),
    ]);
    let methods = Term::from(eetf::List::from(vec![Term::from(selector)]));
    let registered = Map::from([(atom("required_methods"), methods)]);
    let request = Map::from([
        (atom("command"), atom("compile")),
        (
            atom("source"),
            binary(
                "typed Object subclass: Look\n\n  class at: door :: Door -> Integer =>\n    \
                 door state matchExhaustive: [\n      #open -> 1;\n      #closed -> 2\n    ]\n",
            ),
        ),
        (atom("module_name"), binary("bt@look")),
        (
            atom("protocol_registry"),
            Term::from(Map::from([(atom("Door"), Term::from(registered))])),
        ),
        (
            atom("protocol_sources"),
            protocol_source_list(&[(
                "Door",
                "Protocol define: Door\n  state -> #open | #closed\n",
                None,
            )]),
        ),
    ]);
    let response = handle_compile(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
}
