// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Test suite for Core Erlang code generation.
//!
//! Tests are organized into domain-focused sub-modules:
//! - [`expressions`] — literals, binary ops, maps, string interpolation
//! - [`dispatch`] — message sends, spawn, erlang interop, cascades
//! - [`control_flow`] — loops, stored closures, if-true/false conditionals
//! - [`gen_server`] — module/class codegen, REPL modules, value subclasses
//! - [`primitives`] — primitive selector and intrinsic codegen
//! - [`branch_context`] — `with_branch_context`'s per-prefix
//!   save/reset/restore discipline (state/self)
//! - [`late_reconcile_conformance`] — ADR 0124 §8/B9 (BT-3556): the
//!   cross-boundary `late`-slot reconcile decision-table fixture, asserted
//!   against `beamtalk_shape_migration_tests.erl`
//! - [`recv_type`] — ADR 0115 Phase 2: the xref `recv_type`
//!   write-path fixture matrix (typed/protocol/dynamic/union/native/alias
//!   locals, `Meta{C}`, self-send, FFI receiver)
//! - [`trait_flattening`] — ADR 0127 §3/§10 (BT-3590): a `uses:` class's
//!   flattened provisions reaching compiled output through both the
//!   self-sufficient and driver-handoff codegen entry points
//! - [`value_immutable_slot_hint_conformance`] — BT-4273: the Value
//!   `immutable_value` slot hint fixture, asserted against
//!   `beamtalk_primitive_tests.erl`
//! - [`typed_protocol`] — BT-4486: sends to protocol-typed receivers become
//!   multi-arm class-tag guards over the protocol's known conformers
//! - [`typed_sealed`] — BT-4069: sends to sealed-Value-typed receivers
//!   compiling to a guarded direct `Module:dispatch/3` call

pub use super::*;
pub use beamtalk_core::ast::*;
pub use beamtalk_core::source_analysis::Span;

pub(crate) use beamtalk_core::test_helpers::test_support::{bare, empty_module};

/// Asserts that the given Core Erlang source compiles successfully through `erlc`.
///
/// A one-row [`assert_all_compile_through_erlc`]: an isolated temp directory
/// per invocation, so parallel tests never collide, removed afterwards. Use the
/// batch form when compiling several rows in a loop.
///
/// If `erlc` is not found in PATH, prints a skip notice and returns without
/// failing.
///
/// ADR 0117 Decision step 5: relocated here from
/// `beamtalk_core::test_helpers` — every caller (`control_flow`,
/// `expressions`, `gen_server` below) now lives in this crate, and
/// `#[cfg(test)]` in `beamtalk-core` only applies to that crate's own build,
/// not to a dependent crate's tests, so keeping it there would have meant
/// widening its gate to `#[cfg(any(test, feature = "test"))]` and promoting
/// `tempfile` from a dev-dependency to a `test`-feature-gated regular
/// dependency purely to serve a helper nothing in `beamtalk-core` itself
/// calls any more. Relocating avoids both, per the "No duplicate
/// implementations" rule.
///
/// # Panics
///
/// Panics if `erlc` exits with a non-zero status, including the full Core
/// Erlang source in the panic message to aid debugging.
pub(crate) fn assert_compiles_through_erlc(module_name: &str, core_erlang: &str) {
    assert_all_compile_through_erlc(&[(module_name, core_erlang)]);
}

/// BT-6111: the `index`th of `of` contiguous, deterministic chunks of a generated corpus.
///
/// A corpus proof that takes over a minute on a CI runner (the Linux nextest limit is 120 s,
/// ADR 0159 decision 4) is one test per chunk, each over `chunk(&rows, i, CHUNKS)`. The chunks
/// partition `items` in order: chunk `i` is `items[i * n / of .. (i + 1) * n / of]`.
/// [`assert_chunks_cover`] is the check that no program is lost or run twice.
pub(crate) fn chunk<T>(items: &[T], index: usize, of: usize) -> &[T] {
    assert!(index < of, "chunk {index} of {of}");
    let n = items.len();
    &items[index * n / of..(index + 1) * n / of]
}

/// BT-6111: the chunks of a generated corpus are exactly the corpus.
///
/// Each chunk test runs in its own nextest process and regenerates the corpus there, so the
/// split is only sound if the generator is deterministic: `generate` is called twice and the two
/// corpora must be identical (a `HashMap` iteration order, or any other per-process state, would
/// fail here, since every map instance seeds its own order). Then the chunks' concatenation must
/// equal the corpus (same programs, same order), their lengths must add up to its length, and
/// none may be empty. Every split corpus proof has a test calling this with its generator.
pub(crate) fn assert_chunks_cover<T: PartialEq + std::fmt::Debug>(
    what: &str,
    generate: impl Fn() -> Vec<T>,
    of: usize,
) {
    let items = generate();
    assert!(
        items == generate(),
        "{what}: the corpus generator is not deterministic, so chunks run in separate processes \
         could overlap or drop programs"
    );
    let chunks: Vec<&[T]> = (0..of).map(|i| chunk(&items, i, of)).collect();
    let counted: usize = chunks.iter().map(|c| c.len()).sum();
    assert_eq!(
        counted,
        items.len(),
        "{what}: the {of} chunks hold {counted} programs, the corpus {}",
        items.len()
    );
    assert!(
        chunks.iter().all(|c| !c.is_empty()),
        "{what}: a chunk of {of} is empty ({} programs)",
        items.len()
    );
    let union: Vec<&T> = chunks.iter().flat_map(|c| c.iter()).collect();
    assert!(
        union.iter().copied().eq(items.iter()),
        "{what}: the chunks' union is not the full corpus"
    );
}

/// BT-6111: one `#[test]` per chunk of a split corpus proof, and the chunk count they imply.
///
/// `chunk_tests!(COUNT, run; name0 = 0, name1 = 1, ...)` defines `const COUNT` as the number
/// of tests listed (so the count a `chunk(&rows, i, COUNT)` divides by cannot differ from the
/// tests that run), checks at compile time that the indices are `0, 1, 2, ...` in order, and
/// makes each `name_i` call `run(i)`.
macro_rules! chunk_tests {
    ($count:ident, $run:ident; $($name:ident = $i:literal),+ $(,)?) => {
        const $count: usize = [$($i),+].len();
        const _: () = {
            let indices = [$($i),+];
            let mut k = 0;
            while k < indices.len() {
                assert!(indices[k] == k, "chunk_tests! indices must be 0, 1, 2, ...");
                k += 1;
            }
        };
        $(
            #[test]
            fn $name() {
                $run($i);
            }
        )+
    };
}

/// Compiles every `(row name, Core Erlang)` pair through `erlc +from_core` in
/// one batched invocation (BT-4886), instead of one tempdir + `erlc` spawn per
/// row, and panics if any row is rejected.
///
/// The panic names each rejected row (its name is the `.core` file name `erlc`
/// reports against) and includes that row's generated Core Erlang. Skips, like
/// [`assert_compiles_through_erlc`], when `erlc` is not installed.
///
/// # Panics
///
/// Panics if `erlc` rejects any row.
pub(crate) fn assert_all_compile_through_erlc<N: AsRef<str>, C: AsRef<str>>(rows: &[(N, C)]) {
    if let Err((rejected, output)) = erlc_rejected_rows(rows) {
        let shown: Vec<String> = rejected
            .iter()
            .map(|&i| {
                format!(
                    "--- row '{}' ---\n{}",
                    rows[i].0.as_ref(),
                    rows[i].1.as_ref()
                )
            })
            .collect();
        panic!(
            "erlc compilation failed for {} of {} row(s):\n{output}\n\nGenerated Core Erlang of the rejected row(s):\n{}",
            rejected.len(),
            rows.len(),
            shown.join("\n")
        );
    }
}

/// The non-panicking core of [`assert_all_compile_through_erlc`], for callers
/// that classify rejected rows themselves rather than failing on the first
/// (BT-4886): one batched `erlc` run over `rows`, `Ok(())` when every row
/// compiles or `erlc` is not installed, otherwise `Err((indices of the
/// rejected rows, erlc's combined output))`.
///
/// On a batch failure each row is recompiled alone to find exactly which are
/// rejected; if none fails alone every row is reported, so a failure is never
/// silently narrowed to nothing.
pub(crate) fn erlc_rejected_rows<N: AsRef<str>, C: AsRef<str>>(
    rows: &[(N, C)],
) -> std::result::Result<(), (Vec<usize>, String)> {
    use beamtalk_core::test_helpers::test_support::{ERLC_BATCH, erlc_batched_in_temp_dir};
    if rows.is_empty() {
        return Ok(());
    }
    if !erlc_available() {
        println!("Skipping erlc compilation test - erlc not in PATH");
        return Ok(());
    }
    // Index-prefix and sanitise the file name so row labels with spaces or
    // punctuation (or duplicates) still map to distinct files.
    let modules: Vec<(String, String)> = rows
        .iter()
        .enumerate()
        .map(|(i, (name, code))| {
            let safe: String = name
                .as_ref()
                .chars()
                .take(40) // the `row{i}_` prefix keeps it unique; stay under path limits
                .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
                .collect();
            // `erlc +from_core` requires the file stem to equal the module
            // name, and rows commonly share one (`test`), so each row gets its
            // own directory; the path in `erlc`'s output then names the row.
            let module = code
                .as_ref()
                .split_once("module '")
                .and_then(|(_, rest)| rest.split_once('\''))
                .map_or("test", |(name, _)| name);
            (format!("row{i}_{safe}/{module}"), code.as_ref().to_string())
        })
        .collect();
    let Err(batch) = erlc_batched_in_temp_dir("codegen_erlc_rows", &modules) else {
        return Ok(());
    };
    // `erlc` stops at the first failing file of an invocation and prints
    // warnings for files that compile, so its batch output cannot say which
    // rows are rejected. Recompile one row at a time (the failing path only)
    // for the exact list.
    let mut rejected = Vec::new();
    let mut output = String::new();
    // Only the chunks (of `ERLC_BATCH`) that fail need the row-by-row pass.
    for (c, chunk) in modules.chunks(ERLC_BATCH).enumerate() {
        if erlc_batched_in_temp_dir("codegen_erlc_chunk", chunk).is_ok() {
            continue;
        }
        for (j, module) in chunk.iter().enumerate() {
            if let Err(why) =
                erlc_batched_in_temp_dir("codegen_erlc_row", std::slice::from_ref(module))
            {
                rejected.push(c * ERLC_BATCH + j);
                output.push_str(&why);
                output.push('\n');
            }
        }
    }
    if rejected.is_empty() {
        // The batch failed but no row fails alone (e.g. a spawn failure):
        // never narrow a failure to nothing.
        rejected = (0..rows.len()).collect();
        output = format!("the batched erlc run failed, but every row compiles alone:\n{batch}");
    }
    Err((rejected, output))
}

/// Whether `erlc` can be invoked. [`assert_compiles_through_erlc`] silently passes without
/// it, so a test whose verdict depends on `erlc` rejecting generated code must check this
/// before asserting that a case which only fails at `erlc` is still failing.
///
/// The one shared probe lives in `beamtalk_core::test_helpers::test_support` (BT-4678).
pub(crate) use beamtalk_core::test_helpers::test_support::{erlang_available, erlc_available};

/// The repository root, derived from this crate's own manifest directory
/// rather than the test process's current directory (which `cargo test`
/// does not guarantee is the workspace root).
pub(crate) fn repo_root() -> std::path::PathBuf {
    beamtalk_workspace::cargo_workspace_root!()
}

/// Collects every `.bt` / `.btscript` file under each of `dirs` (relative to
/// `root`) into one sorted vec.  Panics if any directory cannot be walked —
/// all corpus directories exist in the repo, so a walk error means something
/// unexpected went wrong and the test should not silently pass with fewer
/// files than expected.
pub(crate) fn corpus_files(root: &std::path::Path, dirs: &[&str]) -> Vec<std::path::PathBuf> {
    let mut files: Vec<std::path::PathBuf> = Vec::new();
    for dir in dirs {
        files.extend(
            // Every `.bt`/`.btscript` file, whatever `.gitignore` says:
            // what the corpus proofs cover must not depend on it (BT-4135).
            beamtalk_core::file_walker::FileWalker::format_files()
                .respect_gitignore(false)
                .walk_pathbuf(&root.join(dir))
                .unwrap_or_else(|e| panic!("walking corpus dir {dir}: {e:?}")),
        );
    }
    files
}

/// Parses `src` and normalises it the way analysis and codegen see it: with
/// redundant send-operand parentheses peeled (`ast::normalize`, BT-4059).
///
/// For the agreement harnesses that apply a core rule to the parsed tree
/// directly and compare it with what codegen lowered: both sides must read
/// the same canonical tree, as `analyse_full` and codegen do.
pub(crate) fn parse_normalised(
    src: &str,
) -> (
    beamtalk_core::ast::Module,
    Vec<beamtalk_core::source_analysis::Diagnostic>,
) {
    let (mut module, diagnostics) =
        beamtalk_core::source_analysis::parse(beamtalk_core::source_analysis::lex_with_eof(src));
    beamtalk_core::ast::normalize::peel_operand_parens(&mut module);
    (module, diagnostics)
}

/// Parse `src` as a single-class Beamtalk module and run codegen with an explicit module name.
///
/// Use this when the generated module name matters (e.g. supervisor tests that assert on
/// `'bt@leaf'` or actor tests that use a name like `"stopper"`).  For tests that do not
/// care about the module name, prefer [`codegen`], which hard-codes `"test"`.
pub(crate) fn codegen_named(src: &str, module_name: &str) -> String {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new(module_name),
    )
    .map(|code| elide_embedded_text(&code))
    .expect("codegen should succeed")
}

/// `code` with every `leaf::embedded_text` emptied but a `String`'s: the module
/// still compiles, and its methods still answer what they did.
///
/// A string literal is written the same way (BT-7327), inside its
/// `leaf::tag_string` tuple. It is code, so it stays: a test that runs the module
/// would otherwise compare empty strings.
///
/// A module carries its Beamtalk source as readable text, so a test that looks
/// for a marker of its own source (a literal, a variable name) in the generated
/// code would find it there too. The shared helpers below return elided code; a
/// test of the embedded text itself calls `generate_module` directly.
pub(crate) fn elide_embedded_text(code: &str) -> String {
    let tagged =
        beamtalk_cerl_doc::leaf::tag_string(beamtalk_cerl_doc::Document::Nil).to_pretty_string();
    let tag = tagged.strip_suffix('}').expect("a tuple");
    elide_embedded_text_unless(code, |before| before.ends_with(tag))
}

/// `code` with every `leaf::embedded_text` emptied, but for those where `keep`
/// holds for the code in front of it.
pub(crate) fn elide_embedded_text_unless(code: &str, keep: impl Fn(&str) -> bool) -> String {
    let empty = beamtalk_cerl_doc::leaf::embedded_text("").to_pretty_string();
    let open = empty.strip_suffix("\")").expect("a string argument");
    let mut elided = String::with_capacity(code.len());
    let mut parts = code.split(open);
    elided.push_str(parts.next().unwrap_or_default());
    for part in parts {
        // The text ends at the first quote that is not escaped.
        let bytes = part.as_bytes();
        let mut end = 0;
        while bytes[end] != b'"' {
            end += if bytes[end] == b'\\' { 2 } else { 1 };
        }
        let kept = if keep(&elided) { 0 } else { end };
        elided.push_str(open);
        elided.push_str(&part[kept..]);
    }
    elided
}

#[test]
fn elided_code_keeps_everything_but_the_embedded_text() {
    let text = |s: &str| beamtalk_cerl_doc::leaf::embedded_text(s).to_pretty_string();
    let code = format!("a {} b {} c", text("x \\\"y\") é\\"), text(""));
    assert_eq!(
        elide_embedded_text(&code),
        format!("a {} b {} c", text(""), text(""))
    );
    let string = beamtalk_cerl_doc::leaf::tagged_string_expr("say \"y\"").to_pretty_string();
    let code = format!("{string} {} {string}", text("x"));
    assert_eq!(
        elide_embedded_text(&code),
        format!("{string} {} {string}", text(""))
    );
}

/// BT-6053: [`codegen`]'s stricter sibling. Differs on purpose: parses with
/// operand-paren normalisation ([`parse_normalised`]), rejects a source with a
/// parse **Error**, passes `src` to codegen (`with_source`), and checks the
/// output through `erlc` under `module_name`.
pub(crate) fn codegen_checked(src: &str, module_name: &str) -> String {
    let (module, diagnostics) = parse_normalised(src);
    assert!(
        diagnostics
            .iter()
            .all(|d| d.severity != beamtalk_core::source_analysis::Severity::Error),
        "fixture failed to parse: {diagnostics:?}"
    );
    let code = crate::core_erlang::generate_module(
        &module,
        crate::core_erlang::CodegenOptions::new(module_name).with_source(src),
    )
    .expect("codegen should succeed");
    assert_compiles_through_erlc(module_name, &code);
    elide_embedded_text(&code)
}

/// `analyse_full` + `generate_analysed_module` over an already parsed
/// `module`: the only path that sees protocols/aliases declared in the same
/// module (the self-sufficient path has no such registry).
fn codegen_module_with_full_analysis(module: &beamtalk_core::ast::Module) -> String {
    let analysis = beamtalk_core::semantic_analysis::analyse_full(
        module,
        beamtalk_core::semantic_analysis::AnalysisContext::default(),
    );
    crate::core_erlang::generate_analysed_module(
        analysis,
        crate::core_erlang::CodegenOptions::new("test"),
    )
    .map(|code| elide_embedded_text(&code))
    .expect("codegen should succeed")
}

/// BT-6053: full-analysis codegen of `src`, parsed with operand-paren
/// normalisation ([`parse_normalised`]) and rejecting only parse **Errors**.
/// [`codegen_with_full_analysis_strict_parse`] differs on purpose in the parse.
pub(crate) fn codegen_with_full_analysis(src: &str) -> String {
    let (module, diagnostics) = parse_normalised(src);
    assert!(
        diagnostics
            .iter()
            .all(|d| d.severity != beamtalk_core::source_analysis::Severity::Error),
        "fixture failed to parse: {diagnostics:?}"
    );
    codegen_module_with_full_analysis(&module)
}

/// BT-6053: full-analysis codegen of `src`, parsed with
/// `test_support::parse_ok` (no operand-paren normalisation; rejects parse
/// Errors and Warnings). [`codegen_with_full_analysis`] differs on purpose in
/// the parse.
pub(crate) fn codegen_with_full_analysis_strict_parse(src: &str) -> String {
    codegen_module_with_full_analysis(&beamtalk_core::test_helpers::test_support::parse_ok(src))
}

/// BT-6034: parses `src` and runs codegen, answering the error it refuses with
/// (`None` if it compiles). The refusal tests of a `sort:` comparator that
/// writes an outer local, which semantic analysis rejects before codegen.
pub(crate) fn codegen_error(src: &str) -> Option<crate::core_erlang::CodeGenError> {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    crate::core_erlang::generate_module(&module, crate::core_erlang::CodegenOptions::new("test"))
        .err()
}

/// BT-6034: asserts codegen refuses `src` because a `sort:` comparator assigns a
/// captured variable (never lowering it, never dropping the write).
pub(crate) fn assert_sort_comparator_write_refused(label: &str, src: &str) {
    match codegen_error(src) {
        Some(crate::core_erlang::CodeGenError::UnsupportedFeature { feature, .. }) => assert!(
            feature.contains("`sort:` comparator that assigns a captured variable"),
            "[{label}] wrong refusal: {feature}"
        ),
        other => panic!("[{label}] expected the sort: comparator refusal, got {other:?}:\n{src}"),
    }
}

/// Asserts that `src` parses with no diagnostics at all.
///
/// [`codegen_named`] discards parse diagnostics and emits whatever survived
/// error recovery, so a source typo (`=` is not an operator; `=:=` is) silently
/// drops statements and lets agreement/corpus tests pass vacuously. Corpus and
/// agreement tests call this on every generated program first. The rule is
/// "any diagnostic" (warnings included): generated rows are meant to be
/// well-formed, so anything the parser flags is a generator slip.
pub(crate) fn assert_parses(src: &str) {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (_, diags) = beamtalk_core::source_analysis::parse(tokens);
    assert!(
        diags.is_empty(),
        "program has parse diagnostics {:?}:\n{src}",
        diags
            .iter()
            .map(|d| d.message.to_string())
            .collect::<Vec<_>>()
    );
}

/// `superclass_chain_atom` of a direct subclass of `Actor`, and of `Supervisor`.
pub(crate) const ACTOR_CHAIN: &str = "Actor<Object<ProtoObject";
pub(crate) const SUPERVISOR_CHAIN: &str = "Supervisor<Object<ProtoObject";

/// A spawn of `class` as the code of a class compiles it, up to the direct call: `module` while the
/// class is in it (BT-7099) and has the superclasses that make it an actor or a supervisor
/// (BT-7240), which its guard says first (BT-7120).
pub(crate) fn guarded_spawn(class: &str, module: &str, chain: &str) -> String {
    format!(
        "case case call 'bt_class_guard@{class}':'changed'() of \
         <'false'> when 'true' -> '{module}' <_> when 'true' -> \
         case call 'persistent_term':'get'({{'beamtalk_superclass_chain', '{class}'}}, 'undefined') of \
         <'{chain}'> when 'true' -> \
         call 'persistent_term':'get'('$bt_superclass_module:{class}', '{module}') \
         <_> when 'true' -> 'undefined' end end of \
         <'{module}'> when 'true' -> "
    )
}

/// [`guarded_spawn`] in code that has no `-on_load` to say what it relies on, and knows no
/// superclasses.
pub(crate) fn spawn_in_module(class: &str, module: &str) -> String {
    spawn_of_kind(class, module, "actor")
}

/// [`spawn_in_module`] for the `kind` that the runtime must say the class is of (BT-7240).
pub(crate) fn spawn_of_kind(class: &str, module: &str, kind: &str) -> String {
    format!(
        "case case call 'persistent_term':'get'('$bt_superclass_module:{class}', '{module}') of \
         <'{module}'> when 'true' -> call 'beamtalk_supervisor':'spawn_kind'('{class}') \
         <_> when 'true' -> 'undefined' end of <'{kind}'> when 'true' -> "
    )
}

/// What a spawn of `class` does instead when the class has changed (BT-7240).
pub(crate) fn changed_spawn(class: &str, selector: &str) -> String {
    format!(
        " <_> when 'true' -> call 'beamtalk_class_dispatch':'class_send'('{class}', '{selector}', "
    )
}

/// BT-4679: asserts every needle occurs in `code`. A failure names the table row
/// (`label`) and prints the full generated code after "Got:".
pub(crate) fn assert_has(label: &str, code: &str, needles: &[&str]) {
    for needle in needles {
        assert!(
            code.contains(needle),
            "[{label}] expected output to contain {needle:?}. Got:\n{code}"
        );
    }
}

/// BT-4679: asserts no needle occurs in `code`; the counterpart of [`assert_has`].
pub(crate) fn assert_lacks(label: &str, code: &str, needles: &[&str]) {
    for needle in needles {
        assert!(
            !code.contains(needle),
            "[{label}] expected output NOT to contain {needle:?}. Got:\n{code}"
        );
    }
}

/// Parse `src` as a single-class Beamtalk module and run codegen in workspace mode.
///
/// Shared by control-flow and dispatch test modules to avoid copy-pasting this
/// boilerplate across every sub-module.
pub(crate) fn codegen(src: &str) -> String {
    codegen_named(src, "test")
}

/// The function name of `name` in a class module that is not a sealed actor's: a
/// class method's (`class_<selector>`) as given, an instance method's selector
/// as `__method_<selector>`.
pub(crate) fn method_function(name: &str) -> String {
    if name.starts_with("class_") {
        name.to_string()
    } else {
        super::selector_mangler::method_fn_name(name)
    }
}

/// The function of the actor instance method `selector` in `code`, from its
/// name to the next function (BT-7056: `__method_<selector>`, or
/// `__sealed_<selector>` in a sealed class).
#[track_caller]
pub(crate) fn actor_method_fn<'a>(code: &'a str, selector: &str) -> &'a str {
    let start = ["__method_", "__sealed_"]
        .iter()
        .find_map(|prefix| {
            let name = format!("\n'{prefix}{selector}'/");
            code.match_indices(&name)
                .map(|(at, _)| at + 1)
                .find(|&at| code[at..].lines().next().is_some_and(|l| l.contains(" = ")))
        })
        .unwrap_or_else(|| panic!("no function for {selector}:\n{code}"));
    let rest = &code[start..];
    &rest[..rest.find("\n\n'").unwrap_or(rest.len())]
}

/// BT-4244: asserts that every runtime send of `selector` in `code` (outside the
/// `methodXref` metadata line) is an inline boolean conditional's non-Boolean
/// fallback: the body of its `CondNoMatch` wildcard clause, sent to the
/// scrutinised `Cond` variable. The `<'true'>`/`<'false'>` arms stay inline.
pub(crate) fn assert_selector_sent_only_by_fallback(code: &str, selector: &str) {
    let needle = format!("'{selector}', [");
    for line in code.lines().filter(|line| !line.contains("'methodXref'")) {
        for (at, _) in line.match_indices(&needle) {
            let before = &line[..at];
            let Some(start) = before.rfind("CondNoMatch") else {
                panic!("`{selector}` sent outside a CondNoMatch clause:\n{code}")
            };
            let clause = &before[start..];
            assert!(
                !clause.contains("<'true'>") && !clause.contains("<'false'>"),
                "`{selector}` sent from a Boolean arm, not the CondNoMatch fallback:\n{code}"
            );
            assert!(
                clause.contains("'beamtalk_message_dispatch':'send'(_Cond@"),
                "the CondNoMatch fallback should send `{selector}` to the Cond var:\n{code}"
            );
        }
    }
}

/// Parse `src` as a Beamtalk module and run codegen, answering the codegen error's message
/// instead of panicking (for the corpora that assert a shape is a compile error).
pub(crate) fn compile(src: &str) -> std::result::Result<String, String> {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    crate::core_erlang::generate_module(&module, crate::core_erlang::CodegenOptions::new("test"))
        .map(|code| elide_embedded_text(&code))
        .map_err(|e| e.to_string())
}

/// The debug-build panic message of compiling `src` with `fault` active (for a verifier
/// finding, `report_threaded_ir_verify_errors`'s), or `None` when the compile succeeds.
///
/// Shared by the verifier corpora that prove a check fires under fault injection.
pub(crate) fn verifier_report(
    src: &str,
    fault: Option<crate::core_erlang::fault::Fault>,
) -> Option<String> {
    let compile = || std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| codegen(src)));
    let result = match fault {
        Some(fault) => crate::core_erlang::fault::with(fault, compile),
        None => compile(),
    };
    result.err().map(|payload| {
        payload
            .downcast_ref::<String>()
            .cloned()
            .or_else(|| payload.downcast_ref::<&str>().map(|s| (*s).to_string()))
            .unwrap_or_default()
    })
}

/// Whether a fault's report is the check named `finding`, or the error of the carrier's type
/// that stops the same lowering before the verifier sees it (BT-7162): a construct's tuple
/// where a value is read.
pub(crate) fn reports_or_refuses_carrier(report: &str, finding: &str) -> bool {
    report.contains(finding)
        || report.contains(crate::core_erlang::carrier::CARRIER_IN_VALUE_POSITION)
}

/// Builds a Module with a `Value subclass: Point` with x and y slots.
pub(crate) fn make_value_subclass_point() -> Module {
    let class = ClassDefinition {
        state: vec![
            StateDeclaration {
                default_value: Some(Expression::Literal(Literal::Integer(0), Span::new(0, 0))),
                slot_kind: beamtalk_core::ast::SlotKind::default(),
                is_internal: false,
                ..StateDeclaration::test("x")
            },
            StateDeclaration {
                default_value: Some(Expression::Literal(Literal::Integer(0), Span::new(0, 0))),
                slot_kind: beamtalk_core::ast::SlotKind::default(),
                is_internal: false,
                ..StateDeclaration::test("y")
            },
        ],
        ..ClassDefinition::test("Point", Some("Value"), ClassKind::Value)
    };
    Module {
        pipeline_sends: beamtalk_core::ast::PipelineSends::default(),
        literal_comments: beamtalk_core::ast::LiteralComments::default(),
        classes: vec![class],
        ..empty_module()
    }
}

mod abstract_method_raise;
mod actor_cell_mode;
mod actor_cell_mode_reduced;
mod actor_warnings_as_errors;
mod analysis_handoff;
mod argument_guard_agreement;
mod arm_local_slot_verifier_corpus;
mod arm_operand_carrier_corpus;
mod binary_construction;
mod block_value_arity_agreement;
mod block_variable_construct_corpus;
mod branch_context;
mod call_site_lines;
mod carrier_value_corpus;
mod cascade_operand_state_corpus;
mod class_assumptions;
mod class_literal_signal;
mod class_side_operand_producer_corpus;
mod closed_fun_state_version;
mod closed_operand_version_corpus;
mod closure_self_send_state_guard_corpus;
mod conditional_step_corpus;
mod constant_class_methods;
mod constructor_check;
mod control_flow;
mod cross_file_abstract;
mod cross_file_self_delegate;
mod dispatch;
mod duplicate_methods;
mod dynamic_site_report;
mod ensure_relay_corpus;
mod evaluated_block_arg_local_producer;
mod evaluated_block_grid_corpus;
mod evaluated_block_producer;
mod expect_directive_statement;
mod expressions;
mod ffi_conditional_selector_corpus;
mod ffi_delegate_direct_call;
mod ffi_direct_call;
mod field_assignment_value_position;
mod field_rebind_in_loop_corpus;
mod fold_acc_shape_agreement;
mod fold_locals_carried_corpus;
mod fresh_temp_namespace;
mod gen_server;
mod guard_return_locals;
mod guard_returns;
mod inline_block_local_in_loop_corpus;
mod inlined_loop_cell_corpus;
mod keyed_fold_corpus;
mod large_text_literals;
mod late_field_operand_order;
mod late_field_operand_order_corpus;
mod late_reconcile_conformance;
mod later_sends;
mod list_pattern_corpus;
mod local_assignment_producer;
mod local_producer_agreement;
mod local_producer_agreement_conditional;
mod local_producer_agreement_exception;
mod local_producer_agreement_lookup;
mod local_producer_agreement_repl;
mod local_rebind_verifier_corpus;
mod loop_body_conditional_receiver_corpus;
mod loop_body_self_send_operand_corpus;
mod loop_cell_mode;
mod loop_operand_assignment_corpus;
mod match_arm_runs;
mod match_fallthrough_goto;
mod match_fallthrough_sharing;
mod match_repeated_string;
mod match_scrutinee_frame_corpus;
mod match_scrutinee_state_corpus;
mod module_info;
mod nested_counted_loop_lift_corpus;
mod nlr;
mod nlr_closure_call_corpus;
mod nlr_in_field_writing_loop_corpus;
mod no_state_acc_corpus;
mod number_comparison_right_operand;
mod number_comparison_right_operand_corpus;
mod on_do_emission;
mod open_reach;
mod operand_evaluation_order;
mod ordinary_block_send_corpus;
mod paren_arm_statements;
mod paren_peel_guard;
mod paren_transparency;
mod pipeline;
mod plain_arm_nested_construct_corpus;
mod primitives;
mod protocol_registration_conformance;
mod racing_operand_corpus;
mod recv_type;
mod refusals;
mod repl_block_captures;
mod repl_cached_binding_corpus;
mod residual_dynamic_sends;
mod return_threading_construct;
mod sealed_self_dispatch;
mod shadowed_class_direct_calls;
mod sibling_snapshot;
mod string_symbol_comparison_right_operand;
mod super_send_value_position_corpus;
mod supervisor;
mod threaded_locals;
mod threaded_locals_agreement;
mod tier2_dead_corpus;
mod trait_flattening;
mod tuple_acc_state_read_corpus;
mod typed_element_sends;
mod typed_protocol;
mod typed_sealed;
mod undefined_function_handler;
mod unproven_receiver_corpus;
mod value_immutable_slot_hint_conformance;
mod value_inherited_target;
mod value_position_assignment_agreement;
mod value_slot_reads;
mod value_type_conditional_family_verifier_corpus;
mod value_type_field_write_kept_corpus;
mod value_type_fold_family_corpus;
mod value_type_letrec_self_corpus;
mod value_type_self_only_corpus;
mod verifier_surfacing;
mod while_condition_binding_corpus;
mod while_condition_carrier_corpus;
mod while_condition_match_tail;

#[test]
fn erlc_rejected_rows_names_exactly_the_bad_rows() {
    if !erlc_available() {
        return;
    }
    let good = "module 'm' [] attributes []\nend\n";
    let bad = "module 'm' [] attributes []\n'f'/0 = fun () -> Unbound\nend\n";
    // A good row after the first bad one is never reached by a batched
    // `erlc` (it stops at the first failure), and the rows share a module name.
    let rows = [("a", good), ("b", bad), ("c", good), ("d", bad)];
    let (rejected, _) = erlc_rejected_rows(&rows).expect_err("rows b and d are invalid");
    assert_eq!(rejected, vec![1, 3]);
    assert!(erlc_rejected_rows(&[("a", good), ("c", good)]).is_ok());
}

mod generated_sources;
