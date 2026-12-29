// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Create new beamtalk projects.

use beamtalk_core::semantic_analysis::ClassHierarchy;
use beamtalk_core::unparse::format_source;
use beamtalk_process::outln;
use beamtalk_project::min_beamtalk::release;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use std::fmt::Write as _;
use std::fs;

use beamtalk_package::manifest::{format_name_error, validate_package_name, web_address_of_remote};

use super::build_stamp::current_beamtalk_version;
use super::git_exec;

/// Whether the project is a library or an application.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProjectKind {
    Library,
    Application,
}

/// Create a new beamtalk project.
pub fn new_project(name: &str, app: bool) -> Result<()> {
    // Validate package name before creating anything
    if let Err(e) = validate_package_name(name) {
        miette::bail!("{}", format_name_error(name, &e));
    }

    // The package name becomes a class name; one that shadows a stdlib class
    // (`set`, `list`, `object`, `string`, ...) yields a project that does not build.
    for suffix in ["", "AppSup"] {
        let class_name = to_class_name(name, suffix);
        if ClassHierarchy::is_builtin_class(&class_name) {
            miette::bail!(
                "Package name '{name}' would generate the class '{class_name}', which shadows \
                 a built-in class. Choose a different name (e.g. '{name}_app' or 'my_{name}')."
            );
        }
    }

    let project_path = Utf8PathBuf::from(name);

    // Check if directory already exists
    if project_path.exists() {
        miette::bail!("Directory '{}' already exists", name);
    }

    let kind = if app {
        ProjectKind::Application
    } else {
        ProjectKind::Library
    };

    // Create project directory structure
    cleanup_failed_project(
        &project_path,
        create_project_structure(&project_path, name, kind),
    )
    .wrap_err_with(|| format!("Failed to create project '{name}'"))?;

    let kind_label = match kind {
        ProjectKind::Library => "library",
        ProjectKind::Application => "application",
    };
    outln!("Created {kind_label} package '{name}'");
    outln!();
    outln!("Next steps:");
    outln!("  cd {name}");
    outln!("  just build");
    outln!("  just test");
    if kind == ProjectKind::Application {
        outln!("  just run");
    }

    Ok(())
}

/// Remove `path` if `result` is an error, then pass `result` through.
///
/// `new_project` only calls this for a directory it just created (it refuses
/// an existing one), so removing it cannot destroy user data; a half-created
/// project is worse than none.
fn cleanup_failed_project(path: &Utf8Path, result: Result<()>) -> Result<()> {
    if result.is_err() {
        let _ = fs::remove_dir_all(path);
    }
    result
}

/// Create the project directory structure with template files.
fn create_project_structure(path: &Utf8Path, name: &str, kind: ProjectKind) -> Result<()> {
    // Create directories
    fs::create_dir_all(path.join("src"))
        .into_diagnostic()
        .wrap_err("Failed to create src directory")?;

    fs::create_dir_all(path.join("test"))
        .into_diagnostic()
        .wrap_err("Failed to create test directory")?;

    fs::create_dir_all(path.join(".github").join("workflows"))
        .into_diagnostic()
        .wrap_err("Failed to create .github/workflows directory")?;

    // Create beamtalk.toml
    write_beamtalk_toml(path, name, kind)?;

    // Create source files
    match kind {
        ProjectKind::Library => write_library_sources(path, name)?,
        ProjectKind::Application => write_application_sources(path, name)?,
    }

    // Create test file
    write_sample_test(path, name, kind)?;

    // Create README.md
    write_readme(path, name, kind)?;

    // Create .gitignore
    write_gitignore(path)?;

    // Create Justfile
    write_justfile(path, name, kind)?;

    // Create CI workflow
    write_ci_workflow(path, name)?;

    // Create AGENTS.md
    write_agents_md(path, name)?;

    // Create .github/copilot-instructions.md
    write_copilot_instructions(path, name)?;

    // Create .mcp.json
    write_mcp_json(path)?;

    Ok(())
}

fn write_beamtalk_toml(path: &Utf8Path, name: &str, kind: ProjectKind) -> Result<()> {
    // The only Beamtalk this package is known to work with (BT-7249).
    let min_beamtalk = release(current_beamtalk_version());
    let mut content = format!(
        r#"# Copyright 2026 {name} authors
# SPDX-License-Identifier: Apache-2.0

[package]
name = "{name}"
version = "0.1.0"
# The oldest Beamtalk that can build this package: at first, the one that made
# it. Raise it when you use something newer. Lower it only after you have run
# the tests with that older version.
min-beamtalk = "{min_beamtalk}"
"#
    );

    if let Some(repository) = repository_of(path) {
        writeln!(content, "repository = \"{repository}\"").unwrap();
    }

    if kind == ProjectKind::Application {
        let supervisor = to_class_name(name, "AppSup");
        write!(content, "\n[application]\nsupervisor = \"{supervisor}\"\n").unwrap();
    }

    content.push_str("\n[dependencies]\n");

    fs::write(path.join("beamtalk.toml"), content)
        .into_diagnostic()
        .wrap_err("Failed to create beamtalk.toml")
}

/// The page of the Git repository that the new project is in: that of its
/// `origin`, if a browser can open it. `None` outside of a repository, and
/// without Git.
fn repository_of(path: &Utf8Path) -> Option<String> {
    let args = ["remote", "get-url", "origin"];
    let output = git_exec::run_local_unchecked(&args, path.as_std_path()).ok()?;
    output
        .success
        .then(|| web_address_of_remote(output.stdout_trimmed()))?
}

/// Render scaffolded Beamtalk source in its canonical formatted form.
///
/// Hand-written templates can drift from the formatter's layout — a
/// single-statement method, for instance, is collapsed onto one line by the
/// formatter unless it exceeds the line-width budget, in which case it stays
/// multi-line. Running each generated `.bt` file through the same formatter
/// `beamtalk fmt` uses guarantees a freshly scaffolded project passes its own
/// `fmt-check` out of the box, regardless of package-name length.
///
/// Falls back to the raw template if formatting fails (it should not for our
/// templates, which are always syntactically valid).
fn canonical_bt(content: &str) -> String {
    format_source(content).unwrap_or_else(|_| content.to_string())
}

fn write_library_sources(path: &Utf8Path, name: &str) -> Result<()> {
    let class_name = to_class_name(name, "");
    let content = format!(
        r#"// Copyright 2026 {name} authors
// SPDX-License-Identifier: Apache-2.0

/// {class_name} — main class for the {name} library.
Object subclass: {class_name}

  /// Return a greeting string.
  class greet => "Hello from {name}!"
"#
    );
    fs::write(
        path.join("src").join(source_file_name(&class_name)),
        canonical_bt(&content),
    )
    .into_diagnostic()
    .wrap_err("Failed to create library source file")
}

fn write_application_sources(path: &Utf8Path, name: &str) -> Result<()> {
    let sup_name = to_class_name(name, "AppSup");
    let main_name = "Main";

    // Write supervisor
    let sup_content = format!(
        r"// Copyright 2026 {name} authors
// SPDX-License-Identifier: Apache-2.0

/// {sup_name} — root supervisor for {name}.
///
/// Referenced in beamtalk.toml [application] supervisor.
/// `beamtalk run` starts this automatically as an OTP application.
Supervisor subclass: {sup_name}

  strategy -> SupervisionStrategy => #oneForOne

  childSpecs => #()
"
    );
    fs::write(
        path.join("src").join(source_file_name(&sup_name)),
        canonical_bt(&sup_content),
    )
    .into_diagnostic()
    .wrap_err("Failed to create supervisor")?;

    // Write Main entry point
    let main_content = format!(
        r#"// Copyright 2026 {name} authors
// SPDX-License-Identifier: Apache-2.0

/// Main entry point for {name}.
/// Run with: beamtalk run Main run
Object subclass: {main_name}

  class run => Console printLine: "Hello from {name}!"
"#
    );
    fs::write(
        path.join("src").join(source_file_name("Main")),
        canonical_bt(&main_content),
    )
    .into_diagnostic()
    .wrap_err("Failed to create main.bt")
}

fn write_sample_test(path: &Utf8Path, name: &str, kind: ProjectKind) -> Result<()> {
    let (class_name, assertion) = match kind {
        ProjectKind::Library => {
            let cn = to_class_name(name, "");
            let assertion = format!("self assert: ({cn} greet) equals: \"Hello from {name}!\"");
            (format!("{cn}Test"), assertion)
        }
        ProjectKind::Application => {
            // `Main` is an `Object subclass:` with a class-side entry point,
            // so it is not instantiable (BT-5370): check the class side.
            let assertion = "self assert: (Main respondsTo: #run)".to_string();
            ("MainTest".to_string(), assertion)
        }
    };

    let content = format!(
        r"// Copyright 2026 {name} authors
// SPDX-License-Identifier: Apache-2.0

TestCase subclass: {class_name}

  testBasic =>
    {assertion}
"
    );
    fs::write(
        path.join("test").join(source_file_name(&class_name)),
        canonical_bt(&content),
    )
    .into_diagnostic()
    .wrap_err("Failed to create test file")
}

fn write_readme(path: &Utf8Path, name: &str, kind: ProjectKind) -> Result<()> {
    let kind_label = match kind {
        ProjectKind::Library => "library",
        ProjectKind::Application => "application",
    };

    let mut content = format!(
        r"# {name}

A Beamtalk {kind_label}.

## Building

```bash
just build
```

## Testing

```bash
just test
```
"
    );

    if kind == ProjectKind::Application {
        content.push_str(
            r"
## Running

```bash
just run
```
",
        );
    }

    fs::write(path.join("README.md"), content)
        .into_diagnostic()
        .wrap_err("Failed to create README.md")
}

fn write_gitignore(path: &Utf8Path) -> Result<()> {
    let content = r"# Build outputs
/_build/
*.beam
*.core

# IDE
.vscode/
.idea/
*.swp
*.swo
";
    fs::write(path.join(".gitignore"), content)
        .into_diagnostic()
        .wrap_err("Failed to create .gitignore")
}

fn write_justfile(path: &Utf8Path, name: &str, kind: ProjectKind) -> Result<()> {
    let mut content = include_str!("../../templates/Justfile").replace("{{project_name}}", name);

    if kind == ProjectKind::Application {
        content.push_str("\n# Run the application\nrun:\n    beamtalk run\n");
    }

    fs::write(path.join("Justfile"), content)
        .into_diagnostic()
        .wrap_err("Failed to create Justfile")
}

fn write_ci_workflow(path: &Utf8Path, name: &str) -> Result<()> {
    // Target the newest supported OTP major. The toolchain is built on the
    // window's min-major (ADR 0125 §3.1), so it loads on every major in the
    // window; the newest one is what a new project should test against.
    let otp_major = beamtalk_cli::otp_support::window().max_major.to_string();
    let content = include_str!("../../templates/ci.yml")
        .replace("{{project_name}}", name)
        .replace("{{otp_major}}", &otp_major);
    fs::write(
        path.join(".github").join("workflows").join("ci.yml"),
        content,
    )
    .into_diagnostic()
    .wrap_err("Failed to create CI workflow")
}

/// The `AGENTS.md` that `beamtalk new` writes for a project called `name`.
pub(crate) fn render_agents_md(name: &str) -> String {
    include_str!("../../templates/agents.md").replace("{{project_name}}", name)
}

/// The `.github/copilot-instructions.md` that `beamtalk new` writes.
pub(crate) fn render_copilot_instructions(name: &str) -> String {
    include_str!("../../templates/copilot-instructions.md").replace("{{project_name}}", name)
}

fn write_agents_md(path: &Utf8Path, name: &str) -> Result<()> {
    let content = render_agents_md(name);
    fs::write(path.join("AGENTS.md"), content)
        .into_diagnostic()
        .wrap_err("Failed to create AGENTS.md")
}

fn write_copilot_instructions(path: &Utf8Path, name: &str) -> Result<()> {
    let content = render_copilot_instructions(name);
    fs::write(
        path.join(".github").join("copilot-instructions.md"),
        content,
    )
    .into_diagnostic()
    .wrap_err("Failed to create .github/copilot-instructions.md")
}

fn write_mcp_json(path: &Utf8Path) -> Result<()> {
    let content = r#"{
  "mcpServers": {
    "beamtalk": {
      "command": "beamtalk-mcp",
      "args": ["--start"]
    }
  }
}
"#;
    fs::write(path.join(".mcp.json"), content)
        .into_diagnostic()
        .wrap_err("Failed to create .mcp.json")
}

/// Convert a `snake_case` package name to a `PascalCase` class name.
/// If `suffix` is non-empty, it is appended.
/// The `.bt` file for a class: its `snake_case` module name, the same folding
/// the file/class agreement check applies (`MyLibTest` → `my_lib_test.bt`).
fn source_file_name(class_name: &str) -> String {
    format!("{}.bt", beamtalk_core::ast::to_module_name(class_name))
}

fn to_class_name(name: &str, suffix: &str) -> String {
    let mut result = String::new();
    let mut capitalize_next = true;
    for ch in name.chars() {
        if ch == '_' {
            capitalize_next = true;
        } else if capitalize_next {
            result.push(ch.to_uppercase().next().unwrap());
            capitalize_next = false;
        } else {
            result.push(ch);
        }
    }
    result.push_str(suffix);
    result
}

#[cfg(test)]
mod tests {
    use super::*;
    use serial_test::serial;
    use tempfile::TempDir;

    /// Helper: create a project in a temp dir and return the temp dir.
    ///
    /// `new_project` creates the project relative to the process cwd, so this
    /// (and the `CwdGuard::enter` calls below) mutate process-global
    /// state: every caller must be `#[serial(cwd)]`. That only orders them
    /// against each other — code exercised by unannotated parallel tests must
    /// not depend on the process cwd (BT-4016).
    fn create_test_project(project_name: &str, app: bool) -> (TempDir, std::path::PathBuf) {
        let temp = TempDir::new().unwrap();
        beamtalk_workspace::test_cwd::with_cwd(temp.path(), || {
            new_project(project_name, app).unwrap();
        });

        let project_path = temp.path().join(project_name);
        (temp, project_path)
    }

    #[test]
    #[serial(cwd)]
    fn test_new_refuses_name_whose_class_shadows_a_stdlib_class() {
        let temp = TempDir::new().unwrap();
        for name in ["set", "list", "object", "string"] {
            let err = beamtalk_workspace::test_cwd::with_cwd(temp.path(), || {
                new_project(name, false).unwrap_err()
            });
            assert!(format!("{err:?}").contains("shadows"), "{name}: {err:?}");
            assert!(!temp.path().join(name).exists(), "{name} left a directory");
        }
    }

    #[test]
    fn test_failed_creation_removes_the_half_made_directory() {
        let temp = TempDir::new().unwrap();
        let path = Utf8PathBuf::from_path_buf(temp.path().join("half_made")).unwrap();
        fs::create_dir_all(path.join("src")).unwrap();
        fs::write(path.join("beamtalk.toml"), "x").unwrap();

        let err = cleanup_failed_project(&path, Err(miette::miette!("boom"))).unwrap_err();
        assert!(format!("{err:?}").contains("boom"));
        assert!(!path.exists(), "half-created project must be removed");

        // A successful creation is left alone.
        fs::create_dir_all(&path).unwrap();
        cleanup_failed_project(&path, Ok(())).unwrap();
        assert!(path.exists());
    }

    #[test]
    fn test_to_class_name() {
        assert_eq!(to_class_name("foo", ""), "Foo");
        assert_eq!(to_class_name("my_cool_app", ""), "MyCoolApp");
        assert_eq!(to_class_name("my_app", "AppSup"), "MyAppAppSup");
        assert_eq!(to_class_name("http", "AppSup"), "HttpAppSup");
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_creates_directory() {
        let (_temp, project_path) = create_test_project("test_lib_dir", false);
        assert!(project_path.exists());
        assert!(project_path.is_dir());
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_creates_src_directory() {
        let (_temp, project_path) = create_test_project("test_lib_src", false);
        assert!(project_path.join("src").exists());
        assert!(project_path.join("src").is_dir());
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_creates_test_directory() {
        let (_temp, project_path) = create_test_project("test_lib_testdir", false);
        assert!(project_path.join("test").exists());
        assert!(project_path.join("test").is_dir());
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_creates_beamtalk_toml() {
        let (_temp, project_path) = create_test_project("test_lib_toml", false);
        let content = fs::read_to_string(project_path.join("beamtalk.toml")).unwrap();
        assert!(content.contains("[package]"));
        assert!(content.contains("name = \"test_lib_toml\""));
        assert!(content.contains("version = \"0.1.0\""));
        assert!(
            !content.contains("[application]"),
            "library should not contain [application] section"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_new_writes_the_repository_of_the_git_remote() {
        let manifest = |remote: Option<&str>| {
            let temp = TempDir::new().unwrap();
            let git = |args: &[&str]| {
                let done = git_exec::run_local_unchecked(args, temp.path()).unwrap();
                assert!(done.success, "{args:?}: {}", done.stderr);
            };
            git(&["init", "--quiet"]);
            if let Some(remote) = remote {
                git(&["remote", "add", "origin", remote]);
            }
            beamtalk_workspace::test_cwd::with_cwd(temp.path(), || {
                new_project("my_lib", true).unwrap();
            });
            let path = Utf8PathBuf::from_path_buf(temp.path().join("my_lib")).unwrap();
            // What is written is a manifest that Beamtalk accepts.
            beamtalk_package::manifest::parse_manifest(&path.join("beamtalk.toml")).unwrap()
        };
        assert_eq!(
            manifest(Some("git@github.com:me/my_lib.git"))
                .repository
                .as_deref(),
            Some("https://github.com/me/my_lib")
        );
        for remote in [None, Some("/srv/git/my_lib.git")] {
            assert_eq!(manifest(remote).repository, None, "{remote:?}");
        }
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_creates_class_file() {
        let (_temp, project_path) = create_test_project("my_lib", false);
        let class_path = project_path.join("src").join("my_lib.bt");
        assert!(class_path.exists(), "library class file should exist");

        let content = fs::read_to_string(class_path).unwrap();
        assert!(content.contains("Object subclass: MyLib"));
        assert!(content.contains("class greet"));
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_creates_test_file() {
        let (_temp, project_path) = create_test_project("my_lib", false);
        let test_path = project_path.join("test").join("my_lib_test.bt");
        assert!(test_path.exists(), "library test file should exist");

        let content = fs::read_to_string(test_path).unwrap();
        assert!(content.contains("TestCase subclass: MyLibTest"));
        assert!(content.contains("MyLib greet"));
        assert!(
            content.contains("assert:"),
            "test should use assert: method"
        );
        assert!(
            content.contains("equals:"),
            "test should use equals: assertion"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_has_no_main() {
        let (_temp, project_path) = create_test_project("test_lib_nomain", false);
        assert!(
            !project_path.join("src").join("main.bt").exists(),
            "library should not have main.bt"
        );
        assert!(
            !project_path.join("src").join("Main.bt").exists(),
            "library should not have Main.bt"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_new_app_creates_beamtalk_toml_with_application() {
        let (_temp, project_path) = create_test_project("test_app_toml", true);
        let content = fs::read_to_string(project_path.join("beamtalk.toml")).unwrap();
        assert!(content.contains("[package]"));
        assert!(content.contains("name = \"test_app_toml\""));
        assert!(
            content.contains("[application]"),
            "app should contain [application] section"
        );
        assert!(
            content.contains("supervisor = \"TestAppTomlAppSup\""),
            "app should reference supervisor class: {content}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_new_app_creates_supervisor() {
        let (_temp, project_path) = create_test_project("my_app", true);
        let sup_path = project_path.join("src").join("my_app_app_sup.bt");
        assert!(sup_path.exists(), "supervisor file should exist");

        let content = fs::read_to_string(sup_path).unwrap();
        assert!(content.contains("Supervisor subclass: MyAppAppSup"));
        assert!(content.contains("childSpecs"));
    }

    #[test]
    #[serial(cwd)]
    fn test_new_app_creates_main() {
        let (_temp, project_path) = create_test_project("my_app", true);
        let main_path = project_path.join("src").join("main.bt");
        assert!(main_path.exists(), "main.bt should exist for app");

        let content = fs::read_to_string(main_path).unwrap();
        assert!(content.contains("Object subclass: Main"));
        assert!(content.contains("Console printLine:"));
        assert!(
            !content.contains("self new"),
            "Main is a class-side entry point; Object subclasses are not instantiable"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_creates_justfile() {
        let (_temp, project_path) = create_test_project("test_lib_just", false);
        let content = fs::read_to_string(project_path.join("Justfile")).unwrap();
        assert!(
            content.contains("Copyright 2026 test_lib_just authors"),
            "Justfile should have license header with project name"
        );
        assert!(content.contains("build:"));
        assert!(content.contains("test:"));
        assert!(content.contains("fmt:"));
        assert!(content.contains("lint:"));
        assert!(content.contains("clean:"));
        assert!(content.contains("ci: fmt lint build test"));
        assert!(content.contains("release:"));
        assert!(content.contains("publish:"));
        assert!(
            !content.contains("run:"),
            "library Justfile should not have run target"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_new_app_creates_justfile_with_run() {
        let (_temp, project_path) = create_test_project("test_app_just", true);
        let content = fs::read_to_string(project_path.join("Justfile")).unwrap();
        assert!(content.contains("build:"));
        assert!(content.contains("test:"));
        assert!(
            content.contains("run:"),
            "app Justfile should have run target"
        );
        assert!(content.contains("beamtalk run"));
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_creates_ci_workflow() {
        let (_temp, project_path) = create_test_project("test_ci_wf", false);
        let ci_path = project_path
            .join(".github")
            .join("workflows")
            .join("ci.yml");
        assert!(ci_path.exists(), "CI workflow should exist");

        let content = fs::read_to_string(ci_path).unwrap();
        assert!(content.contains("erlef/setup-beam"));
        let otp_major = beamtalk_cli::otp_support::window().max_major;
        assert!(
            content.contains(&format!("otp-version: \"{otp_major}\"")),
            "CI workflow should target the newest supported OTP major"
        );
        assert!(!content.contains("{{"), "no unsubstituted placeholders");
        assert!(content.contains("beamtalk.dev/install.sh"));
        assert!(
            content.contains("Copyright 2026 test_ci_wf authors"),
            "CI workflow should have license header with project name"
        );
        assert!(content.contains("setup-just@v3"));
        assert!(content.contains("just fmt"));
        assert!(content.contains("just lint"));
        assert!(content.contains("just build"));
        assert!(content.contains("just test"));
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_creates_readme() {
        let (_temp, project_path) = create_test_project("test_readme", false);
        let content = fs::read_to_string(project_path.join("README.md")).unwrap();
        assert!(content.contains("# test_readme"));
        assert!(content.contains("library"));
    }

    #[test]
    #[serial(cwd)]
    fn test_new_app_creates_readme_with_run() {
        let (_temp, project_path) = create_test_project("test_readme_app", true);
        let content = fs::read_to_string(project_path.join("README.md")).unwrap();
        assert!(content.contains("# test_readme_app"));
        assert!(content.contains("application"));
        assert!(content.contains("just run"));
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_creates_gitignore() {
        let (_temp, project_path) = create_test_project("test_gitignore", false);
        let content = fs::read_to_string(project_path.join(".gitignore")).unwrap();
        assert!(content.contains("/_build/"));
        assert!(
            !content.contains("/build/"),
            ".gitignore should not contain /build/"
        );
        assert!(content.contains("*.beam"));
        assert!(content.contains("*.core"));
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_fails_if_directory_exists() {
        let temp = TempDir::new().unwrap();
        let project_name = "test_exists";

        let _cwd = beamtalk_workspace::test_cwd::CwdGuard::enter(temp.path());

        new_project(project_name, false).unwrap();

        // Try to create again - should fail
        let result = new_project(project_name, false);
        assert!(result.is_err());
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_with_underscores_and_digits() {
        let (_temp, project_path) = create_test_project("my_cool_project123", false);
        assert!(project_path.exists());
        // Class MyCoolProject123 lives in the snake_case my_cool_project123.bt
        assert!(
            project_path
                .join("src")
                .join("my_cool_project123.bt")
                .exists()
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_rejects_invalid_name() {
        let temp = TempDir::new().unwrap();

        let _cwd = beamtalk_workspace::test_cwd::CwdGuard::enter(temp.path());

        // Dashes are invalid
        let result = new_project("my-cool-app", false);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Invalid"),
            "error should mention invalid: {err}"
        );

        // CamelCase is invalid
        let result = new_project("MyApp", false);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("my_app"), "error should suggest my_app: {err}");

        // Reserved name
        let result = new_project("stdlib", false);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("reserved"),
            "error should mention reserved: {err}"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_creates_agents_md() {
        let (_temp, project_path) = create_test_project("test_agents", false);
        let content = fs::read_to_string(project_path.join("AGENTS.md")).unwrap();
        assert!(content.contains("test_agents"));
        assert!(content.contains("beamtalk build"));
        assert!(content.contains("| repl |"));
        assert!(content.contains("## Not Smalltalk"));
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_creates_copilot_instructions() {
        let (_temp, project_path) = create_test_project("test_copilot", false);
        let copilot_path = project_path.join(".github").join("copilot-instructions.md");
        assert!(copilot_path.exists());

        let content = fs::read_to_string(copilot_path).unwrap();
        assert!(content.contains("test_copilot"));
        assert!(content.contains("Beamtalk"));
        assert!(content.contains("beamtalk build"));
    }

    /// Collect every generated `.bt` file in a scaffolded project.
    fn collect_bt_files(root: &std::path::Path) -> Vec<std::path::PathBuf> {
        let mut out = Vec::new();
        for sub in ["src", "test"] {
            let dir = root.join(sub);
            if let Ok(entries) = fs::read_dir(&dir) {
                for entry in entries.flatten() {
                    let p = entry.path();
                    if p.extension().and_then(|e| e.to_str()) == Some("bt") {
                        out.push(p);
                    }
                }
            }
        }
        out
    }

    /// Regression guard: a freshly scaffolded project must be
    /// fmt-clean, so `beamtalk fmt-check` exits 0 (and the scaffolded CI's
    /// formatting gate passes) the moment the project is created. We assert
    /// every generated `.bt` file is already in canonical form by checking it
    /// is a fixed point of the formatter — the same parse/unparse pass
    /// `fmt-check` runs.
    fn assert_scaffold_is_fmt_clean(app: bool) {
        let name = if app {
            "fmt_clean_app"
        } else {
            "fmt_clean_lib"
        };
        let (_temp, project_path) = create_test_project(name, app);

        let bt_files = collect_bt_files(&project_path);
        assert!(
            !bt_files.is_empty(),
            "scaffold should generate at least one .bt file"
        );
        for file in bt_files {
            let content = fs::read_to_string(&file).unwrap();
            let formatted = beamtalk_core::unparse::format_source(&content)
                .unwrap_or_else(|e| panic!("{} should format: {e}", file.display()));
            assert_eq!(
                content,
                formatted,
                "{} is not fmt-clean; `beamtalk fmt-check` would fail on a fresh project",
                file.display()
            );
        }
    }

    #[test]
    #[serial(cwd)]
    fn test_new_library_scaffold_is_fmt_clean() {
        assert_scaffold_is_fmt_clean(false);
    }

    #[test]
    #[serial(cwd)]
    fn test_new_app_scaffold_is_fmt_clean() {
        assert_scaffold_is_fmt_clean(true);
    }

    #[test]
    #[serial(cwd)]
    fn test_new_project_creates_mcp_json() {
        let (_temp, project_path) = create_test_project("test_mcp", false);
        let content = fs::read_to_string(project_path.join(".mcp.json")).unwrap();
        assert!(content.contains("mcpServers"));
        assert!(content.contains("beamtalk-mcp"));
        assert!(content.contains("--start"));
    }

    /// Every ```beamtalk block in the scaffolded agent docs must parse and
    /// pass semantic analysis. These files are copied into every new project
    /// and read by coding agents as ground truth, so an example that no longer
    /// compiles (a `state:` on an `Object`, a bare `=`) teaches the wrong
    /// language. Blocks fenced as ```text are exempt (deliberately wrong code).
    #[test]
    fn test_scaffold_agent_docs_beamtalk_snippets_compile() {
        use beamtalk_core::semantic_analysis::analyse;
        use beamtalk_core::source_analysis::{Severity, lex_with_eof, parse};
        use pulldown_cmark::{CodeBlockKind, Event, Parser, Tag, TagEnd};

        let templates = [
            ("agents.md", include_str!("../../templates/agents.md")),
            (
                "copilot-instructions.md",
                include_str!("../../templates/copilot-instructions.md"),
            ),
        ];
        let mut failures = Vec::new();
        let mut checked = 0;
        for (file, markdown) in templates {
            let mut in_beamtalk = false;
            let mut snippet = String::new();
            for event in Parser::new(markdown) {
                match event {
                    Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(lang))) => {
                        in_beamtalk = lang.as_ref() == "beamtalk";
                        snippet.clear();
                    }
                    Event::Text(text) if in_beamtalk => snippet.push_str(&text),
                    Event::End(TagEnd::CodeBlock) if in_beamtalk => {
                        in_beamtalk = false;
                        checked += 1;
                        let (module, mut diags) = parse(lex_with_eof(&snippet));
                        diags.extend(analyse(&module).result.diagnostics);
                        for d in diags.iter().filter(|d| d.severity == Severity::Error) {
                            failures.push(format!("{file}: {}\n---\n{snippet}---", d.message));
                        }
                    }
                    _ => {}
                }
            }
        }
        assert!(checked > 0, "no ```beamtalk blocks found in the templates");
        assert!(
            failures.is_empty(),
            "scaffold template snippets fail to compile:\n{}",
            failures.join("\n\n")
        );
    }
}
