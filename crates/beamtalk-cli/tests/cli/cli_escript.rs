// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk build --escript` (ADR 0099 §4, BT-6911):
//! the escript holds every dependency, and runs with only Erlang on `PATH`.
//!
//! Every package but `hackney` is built here (paths, `file://` git
//! repositories, a local registry index), so nothing else touches the network. The
//! hex kind is in `cli_native_deps`, next to its local hex repository.
//!
//! Unix-only: `file://` git URLs and running the escript by its shebang.

#![cfg(unix)]

use crate::cli_common::registry::Registry;
use crate::cli_common::{self, manifest, write_files};

use predicates::prelude::PredicateBooleanExt as _;
use predicates::str::contains;
use std::path::Path;
use std::process::Output;

/// `dir` as a git repository with one commit; returns its `file://` URL.
fn git_repo(dir: &Path) -> String {
    cli_common::git(dir, &["init", "-q", "-b", "main"]);
    cli_common::git(dir, &["add", "-A"]);
    cli_common::git(dir, &["commit", "-q", "-m", "fixture"]);
    cli_common::file_url(dir)
}

fn build_command(project: &Path) -> assert_cmd::Command {
    let mut cmd = cli_common::beamtalk();
    cmd.current_dir(project)
        .args(["build", "--escript", "--entry", "Cli main:", "-o", "out"]);
    cmd
}

/// Copy `project`'s escript to an empty directory and run it there with only
/// Erlang and the system's own programs on `PATH`, and no variable that leads
/// to a Beamtalk install.
pub(crate) fn run_escript(project: &Path, args: &[&str]) -> Output {
    let away = tempfile::tempdir().expect("tempdir");
    let program = away.path().join("out");
    std::fs::copy(project.join("out"), &program).expect("copy the escript");

    std::process::Command::new(&program)
        .args(args)
        .current_dir(away.path())
        .env_clear()
        .env(
            "PATH",
            format!("{}:/usr/bin:/bin", cli_common::erlang_bin().display()),
        )
        .env("HOME", away.path())
        .output()
        .expect("run the escript")
}

/// Unpack `project`'s escript and run its main module from the files, as a program does
/// that starts many nodes at once: each then has nothing to decompress.
fn run_unpacked_escript(project: &Path, args: &[&str]) -> Output {
    let away = tempfile::tempdir().expect("tempdir");
    let unpacked =
        beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
            .into_command()
            .args([
                "-noshell",
                "-eval",
                "[Escript, Dir] = init:get_plain_arguments(), \
                 {ok, Sections} = escript:extract(Escript, []), \
                 {ok, _} = zip:unzip(proplists:get_value(archive, Sections), [{cwd, Dir}]), \
                 halt().",
                "-extra",
            ])
            .arg(project.join("out"))
            .arg(away.path())
            .status()
            .expect("unpack the escript");
    assert!(unpacked.success());

    std::process::Command::new(cli_common::erlang_bin().join("escript"))
        .arg(away.path().join("out_escript.beam"))
        .args(args)
        .current_dir(away.path())
        .env("ERL_LIBS", away.path())
        .output()
        .expect("run the unpacked escript")
}

pub(crate) fn assert_prints(output: &Output, expected: &str) {
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success() && stdout == expected,
        "status {:?}\nstdout:\n{stdout}\nstderr:\n{stderr}",
        output.status
    );
}

/// BT-6934: an escript's log is stderr, as under `beamtalk run`.
#[test]
fn escript_logs_warnings_and_errors_to_stderr_bt_6934() {
    let project = cli_common::fixture_project();
    cli_common::add_log_main_class(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["build", "--escript", "--entry", "LogMain go", "-o", "out"])
        .assert()
        .success();
    cli_common::assert_log_main_output(&run_escript(project.path(), &[]));

    // BT-6954
    cli_common::beamtalk()
        .current_dir(project.path())
        .args([
            "build",
            "--escript",
            "--entry",
            "LogMain goTraced",
            "-o",
            "out",
        ])
        .assert()
        .success();
    cli_common::assert_log_main_traced(&run_escript(project.path(), &[]));
}

/// BT-7140: as under `beamtalk run`.
#[test]
fn escript_prints_every_transcript_line_bt_7140() {
    let project = cli_common::fixture_project();
    cli_common::add_many_lines_class(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["build", "--escript", "--entry", "ManyLines go", "-o", "out"])
        .assert()
        .success();
    cli_common::assert_many_lines(&run_escript(project.path(), &[]));
}

/// A path dependency, the one it depends on in turn, and the `native/*.erl`
/// of the project and of a dependency. `Greeting` inherits from a class of
/// the transitive package, so registration must order classes across packages.
#[test]
fn escript_bundles_path_dependencies_and_native_modules_bt_6911() {
    let root = tempfile::tempdir().expect("tempdir");
    write_files(
        root.path(),
        &[
            ("words/beamtalk.toml", &manifest("words", "")),
            (
                "words/src/Words.bt",
                "Object subclass: Words\n\n  class word -> String => \"hi\"\n",
            ),
            (
                "lib/beamtalk.toml",
                &manifest(
                    "greeting",
                    "[dependencies]\nwords = { path = \"../words\" }\n",
                ),
            ),
            (
                "lib/src/Greeting.bt",
                "Words subclass: Greeting\n\n  \
                 class text -> String => self word ++ \" from a dependency\"\n  \
                 class native -> Integer => (Erlang greeting_native) answer\n",
            ),
            (
                "lib/native/greeting_native.erl",
                "-module(greeting_native).\n-export([answer/0]).\nanswer() -> 42.\n",
            ),
            ("lib/README.md", "# Greeting\n"),
            (
                "app/beamtalk.toml",
                &manifest(
                    "withpath",
                    "[dependencies]\ngreeting = { path = \"../lib\" }\n",
                ),
            ),
            (
                "app/src/Cli.bt",
                "Object subclass: Cli\n\n  class main: args :: List(String) -> Nil =>\n    \
                 Console printLine: Greeting text\n    \
                 Console printLine: Greeting native printString\n    \
                 Console printLine: (Erlang cli_native) answer printString\n    \
                 Console printLine: args first\n    \
                 Console printLine: (Package named: \"greeting\") version\n    \
                 Console printLine: (Package named: \"greeting\") readme printString\n",
            ),
            (
                "app/native/cli_native.erl",
                "-module(cli_native).\n-export([answer/0]).\nanswer() -> 7.\n",
            ),
        ],
    );
    let app = root.path().join("app");

    build_command(&app).assert().success();
    // It is not in the archive (BT-7474).
    assert!(app.join("_build/deps/greeting/ebin/README.md").is_file());
    let printed = "hi from a dependency\n42\n7\nalice\n0.1.0\nnil\n";
    assert_prints(&run_escript(&app, &["alice"]), printed);
    assert_prints(&run_unpacked_escript(&app, &["alice"]), printed);
}

/// The Erlang modules that a start uses are loaded together, under the names they have
/// when Erlang finds them itself: loading one of them again works, and Erlang sees none
/// of them as changed. An error still tells the line it happened on. A module that the
/// project has too (`telemetry_app`) is left to Erlang.
#[test]
fn escript_loads_the_modules_of_its_start_together_bt_7054() {
    let project = tempfile::tempdir().expect("tempdir");
    write_files(
        project.path(),
        &[
            ("beamtalk.toml", &manifest("batch", "")),
            (
                "src/Cli.bt",
                "Object subclass: Cli\n\n  class main: _args :: List(String) -> Nil =>\n    \
                 Console printLine: (Erlang start_modules) check printString\n    \
                 Console printLine: (Erlang start_modules) line printString\n",
            ),
            (
                "native/telemetry_app.erl",
                "-module(telemetry_app).\n-behaviour(application).\n-export([start/2, stop/1]).\n\
                 start(_, _) -> telemetry_sup:start_link().\nstop(_) -> ok.\n",
            ),
            (
                "native/start_modules.erl",
                r#"-module(start_modules).
-export([check/0, line/0]).
check() ->
    Escript = filename:absname(escript:script_name()),
    {ok, Sections} = escript:extract(Escript, []),
    {archive, Archive} = lists:keyfind(archive, 1, Sections),
    {ok, [{_, List}]} = zip:extract(Archive, [memory, {file_list, ["start.modules"]}]),
    Modules = [{list_to_atom(filename:basename(P, ".beam")), filename:join(Escript, P)}
               || P <- binary_to_term(List)],
    true = length(Modules) > 50,
    {_, _} = lists:keyfind(beamtalk_class_registry, 1, Modules),
    false = lists:keyfind(telemetry_app, 1, Modules),
    {file, _} = code:is_loaded(telemetry_app),
    [] = [M || {M, File} <- Modules, code:is_loaded(M) =/= {file, File}],
    [] = [M || M <- code:modified_modules(), lists:keymember(M, 1, Modules)],
    {module, _} = code:load_file(beamtalk_class_registry),
    loaded.
line() ->
    try
        error(here)
    catch
        error:here:Stack ->
            {_, _, _, Where} = hd(Stack),
            proplists:get_value(line, Where)
    end.
"#,
            ),
        ],
    );
    build_command(project.path()).assert().success();
    assert_prints(&run_escript(project.path(), &[]), "#loaded\n20\n");
}

/// A registry package that depends on a git package, which brings a native
/// (rebar3) application with a supervision tree and one more it includes. Each
/// is started as `beamtalk run` starts it. An optional application that is not
/// there is no error, as for `application:start/1`.
#[test]
#[expect(clippy::too_many_lines, reason = "four packages written out as files")]
fn escript_bundles_registry_git_and_native_dependencies_bt_6911() {
    let root = tempfile::tempdir().expect("tempdir");
    let dir = |name: &str| root.path().join(name);
    write_files(
        root.path(),
        &[
            ("bar/rebar.config", "{deps, []}.\n"),
            (
                "bar/src/bar.app.src",
                "{application, bar, [{vsn, \"0.1.0\"}, {applications, [kernel, stdlib]}]}.\n",
            ),
            (
                "bar/src/bar.erl",
                "-module(bar).\n-export([text/0]).\ntext() -> <<\"included\">>.\n",
            ),
            // Erlang keeps its own `erl_signal_handler`, also when a dependency brings one.
            (
                "bar/src/erl_signal_handler.erl",
                "-module(erl_signal_handler).\n-export([text/0]).\ntext() -> unused.\n",
            ),
        ],
    );
    let bar = git_repo(&dir("bar"));
    write_files(
        root.path(),
        &[
            (
                "foo/rebar.config",
                &format!("{{deps, [{{bar, {{git, \"{bar}\", {{branch, \"main\"}}}}}}]}}.\n"),
            ),
            (
                "foo/src/foo.app.src",
                "{application, foo, [{vsn, \"0.1.0\"}, {mod, {foo, []}},\n  \
                 {applications, [kernel, stdlib, not_installed]},\n  \
                 {optional_applications, [not_installed]}, {included_applications, [bar]}]}.\n",
            ),
            (
                "foo/src/foo.erl",
                "-module(foo).\n-behaviour(application).\n-behaviour(supervisor).\n\
                 -export([start/2, stop/1, init/1, text/0]).\n\
                 start(_Type, _Args) -> supervisor:start_link({local, ?MODULE}, ?MODULE, []).\n\
                 stop(_State) -> ok.\n\
                 init([]) -> {ok, {#{}, []}}.\n\
                 text() -> true = is_pid(whereis(?MODULE)), <<(bar:text())/binary, \" and started\">>.\n",
            ),
        ],
    );
    let foo = git_repo(&dir("foo"));
    write_files(
        root.path(),
        &[
            (
                "gitpkg/beamtalk.toml",
                &manifest(
                    "gitpkg",
                    &format!(
                        "[native.dependencies]\nfoo = {{ git = \"{foo}\", branch = \"main\" }}\n"
                    ),
                ),
            ),
            (
                "gitpkg/src/FromGit.bt",
                "Object subclass: FromGit\n\n  class text => (Erlang foo) text\n",
            ),
        ],
    );
    let gitpkg = git_repo(&dir("gitpkg"));
    write_files(
        root.path(),
        &[
            (
                "regpkg/beamtalk.toml",
                &manifest(
                    "regpkg",
                    &format!(
                        "[dependencies]\ngitpkg = {{ git = \"{gitpkg}\", branch = \"main\" }}\n"
                    ),
                ),
            ),
            (
                "regpkg/src/FromRegistry.bt",
                "Object subclass: FromRegistry\n\n  class text => FromGit text\n",
            ),
        ],
    );
    let regpkg = git_repo(&dir("regpkg"));
    cli_common::git(&dir("regpkg"), &["tag", "v0.1.0"]);
    write_files(
        root.path(),
        &[
            (
                "index/packages/regpkg.toml",
                &format!(
                    "name = \"regpkg\"\n\n[[versions]]\nversion = \"0.1.0\"\ngit = \"{regpkg}\"\n"
                ),
            ),
            (
                "app/beamtalk.toml",
                &manifest(
                    "app",
                    &format!(
                        "[dependencies]\nregpkg = \"0.1.0\"\n\n[registry]\nurl = '{}'\n",
                        dir("index").display()
                    ),
                ),
            ),
            (
                "app/src/Cli.bt",
                "Object subclass: Cli\n\n  class main: _args :: List(String) -> Nil =>\n    \
                 Console printLine: FromRegistry text\n",
            ),
        ],
    );

    build_command(&dir("app")).assert().success();
    assert_prints(&run_escript(&dir("app"), &[]), "included and started\n");
}

/// A NIF cannot be loaded from inside the archive: the build fails and names
/// the package, and leaves no escript behind.
#[test]
fn escript_build_fails_for_a_dependency_with_a_nif_bt_6911() {
    let root = tempfile::tempdir().expect("tempdir");
    write_files(
        root.path(),
        &[
            ("nif/beamtalk.toml", &manifest("fastmath", "")),
            (
                "nif/src/FastMath.bt",
                "Object subclass: FastMath\n\n  class one => 1\n",
            ),
            ("nif/priv/fastmath_nif.so", "not really"),
            (
                "app/beamtalk.toml",
                &manifest("app", "[dependencies]\nfastmath = { path = \"../nif\" }\n"),
            ),
            (
                "app/src/Cli.bt",
                "Object subclass: Cli\n\n  class main: _args :: List(String) -> Nil =>\n    \
                 Console printLine: FastMath one printString\n",
            ),
        ],
    );
    let app = root.path().join("app");

    build_command(&app)
        .assert()
        .failure()
        .stderr(contains("  fastmath:\n"))
        .stderr(contains("fastmath_nif.so"));
    assert!(!app.join("out").exists(), "no escript is written");
}

/// A native application that needs one which was not built and is not part of
/// Erlang/OTP: the build fails and names both, instead of the escript failing
/// when it starts.
#[test]
fn escript_build_fails_for_an_application_that_is_not_there_bt_6911() {
    let root = tempfile::tempdir().expect("tempdir");
    write_files(
        root.path(),
        &[
            ("foo/rebar.config", "{deps, []}.\n"),
            (
                "foo/src/foo.app.src",
                "{application, foo, [{vsn, \"0.1.0\"}, {applications, [kernel, stdlib, ftp, not_built]}]}.\n",
            ),
            ("foo/src/foo.erl", "-module(foo).\n"),
        ],
    );
    let foo = git_repo(&root.path().join("foo"));
    let app = root.path().join("app");
    write_files(
        &app,
        &[
            (
                "beamtalk.toml",
                &manifest(
                    "app",
                    &format!(
                        "[native.dependencies]\nfoo = {{ git = \"{foo}\", branch = \"main\" }}\n"
                    ),
                ),
            ),
            (
                "src/Cli.bt",
                "Object subclass: Cli\n\n  class main: _args :: List(String) -> Nil => nil\n",
            ),
        ],
    );

    // One that only this machine's ERL_LIBS reaches does not count, and a copy
    // there of one that is part of Erlang/OTP does not hide it.
    let libs = root.path().join("libs");
    write_files(
        &libs,
        &[
            (
                "not_built/ebin/not_built.app",
                "{application, not_built, [{vsn, \"1\"}, {applications, []}]}.\n",
            ),
            (
                "ftp/ebin/ftp.app",
                "{application, ftp, [{vsn, \"1\"}, {applications, []}]}.\n",
            ),
        ],
    );

    build_command(&app)
        .env("ERL_LIBS", &libs)
        .assert()
        .failure()
        .stderr(contains("application 'foo' needs 'not_built'"))
        .stderr(contains("needs 'ftp'").not());
    assert!(!app.join("out").exists(), "no escript is written");
}

/// Data files in `priv/`, a dependency's and the project's own: a warning that
/// names both, and an escript that runs; an error with `--warnings-as-errors`.
#[test]
fn escript_build_warns_about_priv_data_files_bt_6911() {
    let root = tempfile::tempdir().expect("tempdir");
    write_files(
        root.path(),
        &[
            ("lib/beamtalk.toml", &manifest("certs", "")),
            (
                "lib/src/Certs.bt",
                "Object subclass: Certs\n\n  class count -> Integer => 3\n",
            ),
            ("lib/priv/cacerts.pem", "certificates"),
            (
                "app/beamtalk.toml",
                &manifest("app", "[dependencies]\ncerts = { path = \"../lib\" }\n"),
            ),
            ("app/priv/own.txt", "data"),
            (
                "app/src/Cli.bt",
                "Object subclass: Cli\n\n  class main: _args :: List(String) -> Nil =>\n    \
                 Console printLine: Certs count printString\n",
            ),
        ],
    );
    let app = root.path().join("app");

    build_command(&app)
        .arg("--warnings-as-errors")
        .assert()
        .failure()
        .stderr(contains("cacerts.pem"));
    assert!(!app.join("out").exists(), "no escript is written");

    build_command(&app)
        .assert()
        .success()
        .stderr(contains("warning: these packages have files in priv/"))
        .stderr(contains("  certs:\n    priv/cacerts.pem\n"))
        .stderr(contains("  app:\n    priv/own.txt\n"));
    assert_prints(&run_escript(&app, &[]), "3\n");
}

/// BT-6927: `beamtalk-exec` is not in the archive. The build names the places that
/// need it, in the project and in a dependency, and the program says what is missing.
/// `OS run:` works without it and is not named.
#[test]
fn escript_that_starts_programs_says_what_it_needs_bt_6927() {
    let root = tempfile::tempdir().expect("tempdir");
    write_files(
        root.path(),
        &[
            ("lib/beamtalk.toml", &manifest("runner", "")),
            (
                "lib/src/Runner.bt",
                "Object subclass: Runner\n\n  class go =>\n    \
                 Subprocess open: \"echo\" args: #(\"x\")\n",
            ),
            (
                "app/beamtalk.toml",
                &manifest("app", "[dependencies]\nrunner = { path = \"../lib\" }\n"),
            ),
            (
                "app/src/Sink.bt",
                "Actor subclass: Sink\n\n  stdoutLine: _line => nil\n",
            ),
            (
                "app/src/Cli.bt",
                "Object subclass: Cli\n\n  class main: _args :: List(String) -> Nil =>\n    \
                 Console printLine: (OS run: \"echo shell\")\n    \
                 Console printLine: Runner go printString\n    \
                 opened := ReactiveSubprocess open: \"echo\" args: #(\"x\") notify: Sink spawn\n    \
                 Console printLine: opened printString\n",
            ),
        ],
    );
    let app = root.path().join("app");

    build_command(&app)
        .assert()
        .success()
        .stderr(contains("not in the escript"))
        .stderr(contains("`OS run:` works in an escript"))
        .stderr(contains(
            "  app:\n    src/Cli.bt:6\n  runner:\n    src/Runner.bt:4\n",
        ));

    let output = run_escript(&app, &[]);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stdout.starts_with("shell\n"), "{stdout}{stderr}");
    let refused = stdout.matches("needs Beamtalk on this machine").count();
    assert_eq!(refused, 2, "{stdout}{stderr}");
    assert_eq!(stderr, "", "no crash report");
}

/// Accept one HTTP request on a free loopback port and answer it with `body`.
/// Returns the port.
fn serve_once(body: &'static str) -> u16 {
    use std::io::{BufRead, BufReader, Write};

    let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind");
    let port = listener.local_addr().expect("addr").port();
    std::thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("accept");
        let mut reader = BufReader::new(stream.try_clone().expect("clone"));
        let mut line = String::new();
        while reader.read_line(&mut line).expect("read") > 2 {
            line.clear();
        }
        write!(
            stream,
            "HTTP/1.1 200 OK\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
            body.len()
        )
        .expect("write");
    });
    port
}

/// The real `hackney` from hex.pm, against a local server. It needs `certifi`,
/// which ships a `priv/cacerts.pem` it does not read at run time. In the slow
/// tier (`slow_cli_test_names` in the Justfile), because it needs hex.pm to build.
#[test]
fn escript_hackney_request_bt_6911() {
    let project = tempfile::tempdir().expect("tempdir");
    write_files(
        project.path(),
        &[
            (
                "beamtalk.toml",
                &manifest("fetch", "[native.dependencies]\nhackney = \"~> 1.20\"\n"),
            ),
            (
                "native/fetch_native.erl",
                "-module(fetch_native).\n-export([body/1]).\n\
                 body(Url) ->\n    \
                 true = length(certifi:cacerts()) > 0,\n    \
                 {ok, 200, _, Ref} = hackney:request(get, Url),\n    \
                 {ok, Body} = hackney:body(Ref),\n    Body.\n",
            ),
            (
                "src/Cli.bt",
                "Object subclass: Cli\n\n  class main: args :: List(String) -> Nil =>\n    \
                 Console printLine: ((Erlang fetch_native) body: args first)\n",
            ),
        ],
    );
    build_command(project.path())
        .assert()
        .success()
        .stderr(contains("  certifi:\n"));

    let port = serve_once("from a local");
    let output = run_escript(project.path(), &[&format!("http://127.0.0.1:{port}/")]);
    assert_prints(&output, "from a local\n");
}

/// Publish `http`, a small client over the package `mint`, to a local registry. The
/// two are built like the packages of the same names in the public registry: the
/// client is an actor class whose one-shot request is a class method, and answers a
/// `Result` of a value; the connection is a value over `gen_tcp`, in Beamtalk alone.
fn registry_with_http_client() -> Registry {
    let mut registry = Registry::with_releases(&[]);
    registry.publish_files(
        "mint",
        "0.2.0",
        "",
        &[
            (
                "src/MintSocket.bt",
                "Protocol define: MintSocket\n  \
                 send: bytes :: String -> Result(Nil, Exception)\n  \
                 recv: ms :: Integer -> Result(Binary, Exception)\n  \
                 close -> Result(Nil, Exception)\n",
            ),
            (
                "src/MintTcpSocket.bt",
                "sealed typed Value subclass: MintTcpSocket\n  \
                 field: handle :: Object\n\n  \
                 class host: host :: String port: port :: Integer -> Result(MintTcpSocket, Exception) =>\n    \
                 ip := ((Erlang inet) parse_address: host asCharlist) unwrap\n    \
                 opts := #(#binary, {#packet, #raw}, {#active, false})\n    \
                 opened := (Erlang gen_tcp) connect: ip port: port opts: opts timeout: 5000\n    \
                 opened map: [:handle | MintTcpSocket handle: handle]\n\n  \
                 send: bytes :: String -> Result(Nil, Exception) =>\n    \
                 (Erlang gen_tcp) send: self handle with: bytes\n\n  \
                 recv: ms :: Integer -> Result(Binary, Exception) =>\n    \
                 (Erlang gen_tcp) recv: self handle with: 0 with: ms\n\n  \
                 close -> Result(Nil, Exception) =>\n    \
                 (Erlang gen_tcp) close: self handle\n    \
                 Result ok: nil\n",
            ),
            (
                "src/MintHTTP1.bt",
                "sealed typed Value subclass: MintHTTP1\n  \
                 field: socket :: MintSocket\n\n  \
                 /// The whole answer to a GET, up to the server's close.\n  \
                 get: target :: String host: host :: String -> String =>\n    \
                 (self socket send: \"GET {target} HTTP/1.1\\r\\nHost: {host}\\r\\n\\r\\n\") unwrap\n    \
                 answer := self readAfter: \"\"\n    \
                 self socket close\n    \
                 answer\n\n  \
                 internal readAfter: text :: String -> String =>\n    \
                 part := self socket recv: 5000\n    \
                 part isError ifTrue: [^text]\n    \
                 self readAfter: text ++ part value asString unwrap\n",
            ),
        ],
    );
    registry.publish_files(
        "http",
        "0.3.0",
        "mint = \"0.2.0\"",
        &[
            (
                "src/HTTPResponse.bt",
                "sealed typed Value subclass: HTTPResponse\n  \
                 field: status :: Integer = 0\n  \
                 field: body :: String = \"\"\n",
            ),
            (
                "src/HTTPClient.bt",
                "typed Actor subclass: HTTPClient\n  \
                 state: baseUrl :: String = \"\"\n\n  \
                 class get: url :: String -> Result(HTTPResponse, Exception) =>\n    \
                 Result tryDo: [self request: url]\n\n  \
                 internal class request: url :: String -> HTTPResponse =>\n    \
                 parts := (Erlang uri_string) parse: url\n    \
                 host := (parts at: #host) asString unwrap\n    \
                 socket := (MintTcpSocket host: host port: (parts at: #port)) unwrap\n    \
                 answer := (MintHTTP1 socket: socket) get: (parts at: #path) asString unwrap host: host\n    \
                 halves := answer split: \"\\r\\n\\r\\n\"\n    \
                 status := ((halves at: 1) split: \" \") at: 2\n    \
                 HTTPResponse status: status asInteger body: (halves at: 2)\n",
            ),
        ],
    );
    registry
}

/// `HTTPClient` from a registry package, against a local server.
///
/// The registry is a local one (BT-7262), so this shows that an escript can make a
/// request through a client written in Beamtalk, not that the published `http` works:
/// beamtalk-uat's J9 builds and tests every package of the public registry.
#[test]
fn escript_http_client_request_bt_6911() {
    let registry = registry_with_http_client();
    let project = registry.project("http = \"0.3.0\"");
    write_files(
        project.path(),
        &[(
            "src/Cli.bt",
            "Object subclass: Cli\n\n  class main: args :: List(String) -> Nil =>\n    \
             Console printLine: (HTTPClient get: args first) unwrap body\n",
        )],
    );
    build_command(project.path()).assert().success();

    let port = serve_once("from a local");
    let output = run_escript(project.path(), &[&format!("http://127.0.0.1:{port}/")]);
    assert_prints(&output, "from a local\n");
}

#[test]
fn escript_without_a_manifest_says_so() {
    let dir = tempfile::tempdir().expect("tempdir");
    build_command(dir.path())
        .assert()
        .failure()
        .stderr(contains("No 'beamtalk.toml' found"));
}
