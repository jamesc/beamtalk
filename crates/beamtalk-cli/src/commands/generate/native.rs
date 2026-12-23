// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Generate a skeleton Erlang `gen_server` module from a `native:` Actor class.
//!
//! Reads a `.bt` file, extracts the `native:` module declaration and all
//! `self delegate` methods, and writes a skeleton `.erl` file with matching
//! `handle_call/3` clauses.

use beamtalk_codegen::core_erlang::escape_atom_chars;
use beamtalk_core::ast::{ClassDefinition, MessageSelector, MethodDefinition};
use beamtalk_process::{errln, outln};
use camino::Utf8PathBuf;
use miette::{Context, Result};
use std::fmt::Write as _;
use std::fs;

/// Run the `generate native` command: parse a `.bt` file and generate a skeleton `.erl` file.
pub fn run(class_name: &str, force: bool) -> Result<()> {
    // Find the .bt file for the given class name
    let bt_path = find_bt_file(class_name)?;

    let source = fs::read_to_string(bt_path.as_std_path())
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read '{bt_path}'"))?;

    let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
    let (module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);

    // Report parse errors
    let has_errors = diagnostics
        .iter()
        .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error);
    if has_errors {
        let errors: Vec<String> = diagnostics
            .iter()
            .filter(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
            .map(|d| d.message.to_string())
            .collect();
        miette::bail!("Parse errors in '{bt_path}':\n{}", errors.join("\n"));
    }

    // Find the class matching the requested name
    let class = module
        .classes
        .iter()
        .find(|c| c.name.name.as_str() == class_name)
        .ok_or_else(|| miette::miette!("Class '{class_name}' not found in '{bt_path}'"))?;

    // Ensure the class has a native: declaration
    let backing_module = class.backing_module.as_ref().ok_or_else(|| {
        miette::miette!(
            "Class '{class_name}' has no `native:` declaration. \
                 Only native Actor classes can generate Erlang stubs.\n\
                 Expected: Actor subclass: {class_name} native: <module_name>"
        )
    })?;

    let module_name = backing_module.name.as_str();

    // Collect delegate methods (instance methods with `self delegate` body)
    let delegate_methods: Vec<&MethodDefinition> = class
        .methods
        .iter()
        .filter(|m| m.is_self_delegate())
        .collect();

    if delegate_methods.is_empty() {
        errln!(
            "warning: Class '{class_name}' has native: declaration but no `self delegate` methods"
        );
    }

    // Generate the Erlang source
    let erlang_source = generate_erlang_stub(class, module_name, &delegate_methods);

    // Write the output file
    let output_path = Utf8PathBuf::from(format!("{module_name}.erl"));

    if force {
        fs::write(output_path.as_std_path(), &erlang_source)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to write '{output_path}'"))?;
    } else {
        // Use create_new to atomically fail if the file already exists (no TOCTOU race)
        use std::io::Write;
        let mut file = fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(output_path.as_std_path())
            .map_err(|e| {
                if e.kind() == std::io::ErrorKind::AlreadyExists {
                    miette::miette!(
                        "File '{output_path}' already exists. Use --force to overwrite."
                    )
                } else {
                    miette::miette!("Failed to write '{output_path}': {e}")
                }
            })?;
        file.write_all(erlang_source.as_bytes())
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to write '{output_path}'"))?;
    }

    outln!("Generated {output_path} from {bt_path}");
    outln!(
        "  {} handle_call/3 clause(s) for delegate methods",
        delegate_methods.len()
    );

    Ok(())
}

/// Find the `.bt` file for the given class name.
///
/// Searches the current directory, `src/` and `lib/`, for the conventional
/// `snake_case` file name (`DatabasePool` → `database_pool.bt`) and then the
/// class name as written (`DatabasePool.bt`).
fn find_bt_file(class_name: &str) -> Result<Utf8PathBuf> {
    let snake = beamtalk_core::ast::to_module_name(class_name);
    let candidates: Vec<Utf8PathBuf> = ["", "src/", "lib/"]
        .iter()
        .flat_map(|dir| {
            [
                Utf8PathBuf::from(format!("{dir}{snake}.bt")),
                Utf8PathBuf::from(format!("{dir}{class_name}.bt")),
            ]
        })
        .collect();

    if let Some(found) = candidates.iter().find(|c| c.exists()) {
        return Ok(found.clone());
    }

    let searched: Vec<String> = candidates.iter().map(|c| format!("  {c}")).collect();
    miette::bail!(
        "Cannot find the source file for '{class_name}'. Searched:\n{}",
        searched.join("\n")
    );
}

/// Generate the Erlang `gen_server` skeleton source.
fn generate_erlang_stub(
    class: &ClassDefinition,
    module_name: &str,
    delegate_methods: &[&MethodDefinition],
) -> String {
    let class_name = class.name.name.as_str();
    let mut out = String::new();

    // Header comment
    writeln!(
        out,
        "%% Generated from {class_name}.bt — fill in implementations"
    )
    .unwrap();
    writeln!(out).unwrap();

    // Module declaration
    writeln!(out, "-module({module_name}).").unwrap();
    writeln!(out, "-behaviour(gen_server).").unwrap();
    writeln!(out).unwrap();

    // EEP-59 module doc
    writeln!(
        out,
        "-moduledoc \"Backing gen_server for the {class_name} native Actor.\"."
    )
    .unwrap();
    writeln!(out).unwrap();

    // Exports
    writeln!(out, "-export([start_link/1, start_link/2]).").unwrap();
    writeln!(
        out,
        "-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2])."
    )
    .unwrap();
    writeln!(out).unwrap();

    // Type spec and start_link
    writeln!(out, "-doc \"Start and link the {class_name} gen_server.\".").unwrap();
    writeln!(
        out,
        "-spec start_link(map()) -> {{ok, pid()}} | {{error, term()}}."
    )
    .unwrap();
    writeln!(out, "start_link(Config) ->").unwrap();
    writeln!(out, "    start_link(Config, []).").unwrap();
    writeln!(out).unwrap();
    // The runtime calls start_link/2 for a class that declares or inherits
    // `class hibernateAfter` (BT-6858), and refuses the start without it.
    writeln!(
        out,
        "-doc \"Start with gen_server start options; used when {class_name} sets hibernateAfter.\"."
    )
    .unwrap();
    writeln!(
        out,
        "-spec start_link(map(), [gen_server:start_opt()]) -> {{ok, pid()}} | {{error, term()}}."
    )
    .unwrap();
    writeln!(out, "start_link(Config, Options) ->").unwrap();
    writeln!(out, "    gen_server:start_link(?MODULE, Config, Options).").unwrap();
    writeln!(out).unwrap();

    // init/1
    writeln!(out, "-doc \"Initialise the server state from Config.\".").unwrap();
    writeln!(out, "-spec init(map()) -> {{ok, map()}}.").unwrap();
    writeln!(out, "init(_Config) ->").unwrap();
    writeln!(out, "    %% TODO: initialise state from Config").unwrap();
    writeln!(out, "    {{ok, #{{}}}}.").unwrap();
    writeln!(out).unwrap();

    // handle_call/3 clauses
    writeln!(
        out,
        "-doc \"Handle synchronous calls delegated from {class_name}.\"."
    )
    .unwrap();
    // The runtime sends every delegate call as `{Selector, Args, PropCtx}`
    // (`beamtalk_actor_send:wire_sync_call/5`, ADR 0069 Phase 2b), so this
    // clause must precede the `{Selector, Args}` clauses below or every call
    // falls through to the `not_implemented` catch-all.
    writeln!(
        out,
        "%% Strip propagated context (ADR 0069 Phase 2b) — required boilerplate"
    )
    .unwrap();
    writeln!(
        out,
        "handle_call({{Selector, Args, PropCtx}}, From, State) when is_map(PropCtx) ->"
    )
    .unwrap();
    writeln!(out, "    beamtalk_actor:restore_propagated_ctx(PropCtx),").unwrap();
    writeln!(out, "    handle_call({{Selector, Args}}, From, State);").unwrap();
    writeln!(out).unwrap();
    writeln!(out, "%% --- Delegate methods from {class_name}.bt ---").unwrap();
    writeln!(out).unwrap();

    if delegate_methods.is_empty() {
        writeln!(out, "handle_call(_Request, _From, State) ->").unwrap();
        writeln!(out, "    {{reply, {{error, not_implemented}}, State}}.").unwrap();
    } else {
        for method in delegate_methods {
            write_handle_call_clause(&mut out, method);
        }
        // Catch-all clause
        writeln!(out).unwrap();
        writeln!(out, "handle_call(_Request, _From, State) ->").unwrap();
        writeln!(out, "    {{reply, {{error, not_implemented}}, State}}.").unwrap();
    }
    writeln!(out).unwrap();

    // handle_cast/2
    writeln!(out, "-doc \"Handle asynchronous casts.\".").unwrap();
    writeln!(out, "handle_cast(_Msg, State) ->").unwrap();
    writeln!(out, "    {{noreply, State}}.").unwrap();
    writeln!(out).unwrap();

    // handle_info/2
    writeln!(out, "-doc \"Handle out-of-band messages.\".").unwrap();
    writeln!(out, "handle_info(_Info, State) ->").unwrap();
    writeln!(out, "    {{noreply, State}}.").unwrap();
    writeln!(out).unwrap();

    // terminate/2
    writeln!(out, "-doc \"Clean up on server termination.\".").unwrap();
    writeln!(out, "terminate(_Reason, _State) ->").unwrap();
    writeln!(out, "    ok.").unwrap();

    out
}

/// Write a single `handle_call/3` clause for a delegate method.
///
/// All delegate clauses end with `;` because a catch-all clause always follows.
fn write_handle_call_clause(out: &mut String, method: &MethodDefinition) {
    let selector_name = method.selector.name();

    // Build the argument pattern
    let arg_vars = build_arg_variables(method);
    let args_pattern = if arg_vars.is_empty() {
        "[]".to_string()
    } else {
        format!("[{}]", arg_vars.join(", "))
    };

    let atom = format!("'{}'", escape_atom_chars(&selector_name));

    // Add return type comment for this clause
    if let Some(ref ret_type) = method.return_type {
        let type_str = beamtalk_core::unparse::unparse_type_annotation_display(ret_type);
        writeln!(out, "%% {selector_name} -> {type_str}").unwrap();
    }

    writeln!(
        out,
        "handle_call({{{atom}, {args_pattern}}}, _From, State) ->"
    )
    .unwrap();

    writeln!(out, "    %% TODO: implement {selector_name}").unwrap();
    writeln!(out, "    {{reply, {{ok, todo}}, State}};").unwrap();
}

/// Build Erlang variable names from method parameters.
fn build_arg_variables(method: &MethodDefinition) -> Vec<String> {
    match &method.selector {
        MessageSelector::Unary(_) => vec![],
        MessageSelector::Binary(_) => {
            // Binary methods have one parameter
            if let Some(param) = method.parameters.first() {
                vec![capitalize_erlang_var(&param.name.name)]
            } else {
                vec!["_Arg".to_string()]
            }
        }
        MessageSelector::Keyword(parts) => {
            // Use parameter names if available, else derive from keyword parts
            if method.parameters.len() == parts.len() {
                method
                    .parameters
                    .iter()
                    .map(|p| capitalize_erlang_var(&p.name.name))
                    .collect()
            } else {
                parts
                    .iter()
                    .map(|kw| {
                        let name = kw.keyword.trim_end_matches(':');
                        capitalize_erlang_var(name)
                    })
                    .collect()
            }
        }
    }
}

/// Capitalize first letter to make a valid Erlang variable name.
fn capitalize_erlang_var(name: &str) -> String {
    let mut chars = name.chars();
    match chars.next() {
        None => "_Arg".to_string(),
        Some(first) => {
            let upper: String = first.to_uppercase().collect();
            format!("{upper}{}", chars.as_str())
        }
    }
}

use miette::IntoDiagnostic;

#[cfg(test)]
mod tests {
    use super::*;

    /// Parse a `.bt` source string and return the first class.
    fn parse_class(source: &str) -> beamtalk_core::ast::ClassDefinition {
        let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        module.classes.into_iter().next().expect("no class found")
    }

    #[test]
    fn generates_module_and_behaviour() {
        let source = r"
Actor subclass: MyActor native: my_actor
  getValue -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        assert!(output.contains("-module(my_actor)."));
        assert!(output.contains("-behaviour(gen_server)."));
    }

    #[test]
    fn generates_start_link_and_init() {
        let source = r"
Actor subclass: MyActor native: my_actor
  getValue -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        assert!(output.contains("start_link(Config) ->"));
        assert!(output.contains("    start_link(Config, [])."));
        assert!(output.contains("-export([start_link/1, start_link/2])."));
        assert!(output.contains(
            "start_link(Config, Options) ->\n    gen_server:start_link(?MODULE, Config, Options)."
        ));
        assert!(output.contains("init(_Config) ->"));
    }

    #[test]
    fn generates_handle_call_for_unary_delegate() {
        let source = r"
Actor subclass: MyActor native: my_actor
  status -> String => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        assert!(output.contains("handle_call({'status', []}, _From, State) ->"));
        assert!(output.contains("{reply, {ok, todo}, State};"));
        assert!(output.contains("%% TODO: implement status"));
    }

    #[test]
    fn generates_handle_call_for_keyword_delegate() {
        let source = r"
Actor subclass: MyActor native: my_actor
  writeLine: data -> Nil => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        assert!(
            output.contains("handle_call({'writeLine:', [Data]}, _From, State) ->"),
            "Got:\n{output}"
        );
    }

    #[test]
    fn generates_handle_call_for_multi_keyword_delegate() {
        let source = r"
Actor subclass: MyActor native: my_actor
  at: index put: value -> Nil => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        assert!(
            output.contains("handle_call({'at:put:', [Index, Value]}, _From, State) ->"),
            "Got:\n{output}"
        );
    }

    #[test]
    fn skips_non_delegate_methods() {
        let source = r"
Actor subclass: MyActor native: my_actor
  class create => self spawnWith: #{}
  getValue -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        // Should have getValue but not create
        assert!(output.contains("handle_call({'getValue', []}, _From, State) ->"));
        assert!(!output.contains("create"));
    }

    #[test]
    fn includes_return_type_comments() {
        let source = r"
Actor subclass: MyActor native: my_actor
  status -> String => self delegate
  count -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        assert!(output.contains("%% status -> String"));
        assert!(output.contains("%% count -> Integer"));
    }

    /// BT-6183: the runtime sends `{Selector, Args, PropCtx}`; the strip clause
    /// must exist and come before every delegate clause.
    #[test]
    fn strips_propagated_context_before_delegate_clauses() {
        let source = r"
Actor subclass: MyActor native: my_actor
  getValue -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        let strip = output
            .find("handle_call({Selector, Args, PropCtx}, From, State) when is_map(PropCtx) ->")
            .expect("strip clause present");
        assert!(output.contains("beamtalk_actor:restore_propagated_ctx(PropCtx),"));
        assert!(output.contains("handle_call({Selector, Args}, From, State);"));
        let first_delegate = output
            .find("handle_call({'getValue', []}, _From, State) ->")
            .expect("delegate clause present");
        assert!(
            strip < first_delegate,
            "strip clause must precede delegates"
        );
    }

    #[test]
    fn generates_catch_all_clause() {
        let source = r"
Actor subclass: MyActor native: my_actor
  getValue -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        assert!(output.contains("handle_call(_Request, _From, State) ->"));
        assert!(output.contains("{reply, {error, not_implemented}, State}."));
    }

    #[test]
    fn generates_ok_wrapped_replies() {
        let source = r"
Actor subclass: MyActor native: my_actor
  getValue -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        // Delegate clauses use {ok, todo} wrapping
        assert!(output.contains("{reply, {ok, todo}, State}"));
    }

    #[test]
    fn capitalize_erlang_var_works() {
        assert_eq!(capitalize_erlang_var("data"), "Data");
        assert_eq!(capitalize_erlang_var("timeout"), "Timeout");
        assert_eq!(capitalize_erlang_var("x"), "X");
        assert_eq!(capitalize_erlang_var(""), "_Arg");
    }

    #[test]
    fn header_mentions_class_name() {
        let source = r"
Actor subclass: MyActor native: my_actor
  getValue -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        assert!(output.contains("Generated from MyActor.bt"));
        assert!(
            output.contains("-moduledoc \"Backing gen_server for the MyActor native Actor.\"."),
            "Expected -moduledoc attribute, got:\n{output}"
        );
    }

    #[test]
    fn generates_eep59_doc_attributes() {
        let source = r"
Actor subclass: MyActor native: my_actor
  getValue -> Integer => self delegate
";
        let class = parse_class(source);
        let delegates: Vec<&MethodDefinition> = class
            .methods
            .iter()
            .filter(|m| m.is_self_delegate())
            .collect();
        let output = generate_erlang_stub(&class, "my_actor", &delegates);

        // EEP-59 attributes on exported functions
        assert!(
            output.contains("-doc \"Start and link the MyActor gen_server.\"."),
            "Expected -doc for start_link, got:\n{output}"
        );
        assert!(
            output.contains("-doc \"Initialise the server state from Config.\"."),
            "Expected -doc for init, got:\n{output}"
        );
        assert!(
            output.contains("-doc \"Handle synchronous calls delegated from MyActor.\"."),
            "Expected -doc for handle_call, got:\n{output}"
        );
        assert!(
            output.contains("-doc \"Handle asynchronous casts.\"."),
            "Expected -doc for handle_cast, got:\n{output}"
        );
        assert!(
            output.contains("-doc \"Handle out-of-band messages.\"."),
            "Expected -doc for handle_info, got:\n{output}"
        );
        assert!(
            output.contains("-doc \"Clean up on server termination.\"."),
            "Expected -doc for terminate, got:\n{output}"
        );
        // No EDoc comments
        assert!(
            !output.contains("@doc"),
            "Should not contain EDoc @doc comments"
        );
    }

    /// `find_bt_file` finds the conventional `snake_case` file, then the
    /// class name as written.
    ///
    /// Serialized on `cwd`: `find_bt_file` searches `src/` relative to the
    /// process working directory, which this test temporarily changes.
    #[test]
    #[serial_test::serial(cwd)]
    fn test_find_bt_file_snake_case_then_class_name() {
        let temp = tempfile::TempDir::new().unwrap();
        let (snake, camel, missing) = beamtalk_workspace::test_cwd::with_cwd(temp.path(), || {
            std::fs::create_dir("src").unwrap();
            std::fs::write("src/database_pool.bt", "").unwrap();
            std::fs::write("src/LegacyName.bt", "").unwrap();
            (
                find_bt_file("DatabasePool"),
                find_bt_file("LegacyName"),
                find_bt_file("Nowhere"),
            )
        });

        assert_eq!(snake.unwrap(), Utf8PathBuf::from("src/database_pool.bt"));
        assert_eq!(camel.unwrap(), Utf8PathBuf::from("src/LegacyName.bt"));
        let err = format!("{:?}", missing.unwrap_err());
        assert!(err.contains("src/nowhere.bt"), "{err}");
    }
}
