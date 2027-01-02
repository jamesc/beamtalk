// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared test helpers for use in beamtalk-core and dependent crate tests.

use std::path::PathBuf;
use std::time::{SystemTime, UNIX_EPOCH};

/// Creates a unique temporary directory path (does not create it on disk).
/// Uses PID + nanosecond timestamp to avoid collisions between parallel tests.
///
/// # Panics
///
/// Panics if the system clock is set before the Unix epoch.
pub fn unique_temp_dir(prefix: &str) -> PathBuf {
    // The counter keeps names unique between threads of one process that read
    // the same clock tick (coarse clocks on Windows/macOS).
    static COUNTER: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("system time")
        .as_nanos();
    let n = COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    std::env::temp_dir().join(format!("{prefix}_{}_{}_{n}", std::process::id(), nanos))
}

// BT-3841 (ADR 0131): the statement-position probe matrix, shared by the
// Phase 0 pin tests and the BEAM measurement harness in `beamtalk-cli`.
#[cfg(any(test, feature = "test"))]
pub mod statement_probes;

// BT-3888: one `#[test]` per family of a shared corpus list
// (`per_family_tests!`), shared by the `beamtalk-codegen` and `beamtalk-repl`
// corpus proofs.
#[cfg(any(test, feature = "test"))]
pub mod corpus_families;

// BT-4274: the generated BT-3981 evaluated-block grid and its probe contexts,
// shared by the ADR 0131 validator test in this crate and the verified-codegen
// + `erlc` corpus in `beamtalk-codegen`.
#[cfg(any(test, feature = "test"))]
pub mod evaluated_block_grid;

/// Test-only helpers: parsing, codegen assertions, and AST builders.
///
/// Gated on `#[cfg(any(test, feature = "test"))]` to avoid prod binary
/// bloat while allowing dependent crates to opt in via the `test` Cargo
/// feature in their `[dev-dependencies]`.
#[cfg(any(test, feature = "test"))]
pub mod test_support {
    use crate::ast::{
        Block, BlockParameter, ClassDefinition, ClassModifiers, Expression, ExpressionStatement,
        Identifier, KeywordPart, Literal, MatchArm, MessageSelector, MethodDefinition, Module,
        Pattern,
    };
    use crate::semantic_analysis::class_hierarchy::DeclaredType;
    use crate::source_analysis::{Severity, Span, lex_with_eof, parse};

    /// The one parse-and-assert implementation behind [`parse_bt`] and
    /// [`parse_ok`]: parses `source` and panics, listing every diagnostic and
    /// the source, if any diagnostic satisfies `rejects`.
    fn parse_rejecting(
        helper: &str,
        source: &str,
        rejects: impl Fn(&crate::source_analysis::Diagnostic) -> bool,
    ) -> Module {
        let (module, diagnostics) = parse(lex_with_eof(source));
        let rejected = diagnostics.iter().filter(|d| rejects(d)).count();
        assert!(
            rejected == 0,
            "{helper}: source produced {rejected} rejected parse diagnostic(s):\n  {}\n\nSource:\n{source}",
            diagnostics
                .iter()
                .map(|d| format!("{d:?}"))
                .collect::<Vec<_>>()
                .join("\n  ")
        );
        module
    }

    /// Parses `source` and returns the [`Module`] AST, panicking on any
    /// **Error** diagnostic.
    ///
    /// Strictness: Errors rejected; Warnings and Lints accepted. Use this when
    /// the fixture may legitimately draw parse warnings (e.g. a redundant `.`)
    /// that the test is not about. [`parse_ok`] is the stricter sibling.
    ///
    /// # Panics
    ///
    /// Panics if the source contains parse errors.
    pub fn parse_bt(source: &str) -> Module {
        parse_rejecting("parse_bt", source, |d| d.severity == Severity::Error)
    }

    /// Parses `source` and returns the [`Module`] AST, panicking on any
    /// **Error or Warning** diagnostic.
    ///
    /// Strictness: Errors and Warnings rejected; Lints accepted (they do not
    /// block compilation). [`parse_bt`] is the looser sibling that also accepts
    /// Warnings.
    ///
    /// Shared across `beamtalk-core`'s parser tests and dependent crates'
    /// integration tests (e.g. `beamtalk-repl/tests/repl_codegen_smoke.rs`).
    ///
    /// # Panics
    ///
    /// Panics if `source` produces any Error or Warning diagnostics.
    pub fn parse_ok(source: &str) -> Module {
        parse_rejecting("parse_ok", source, |d| d.severity != Severity::Lint)
    }

    /// Parses `source` and returns the [`Module`] AST, panicking on **any**
    /// diagnostic (Lint included).
    ///
    /// Strictness: stricter than [`parse_ok`], which accepts Lints. For
    /// fixtures that must parse completely clean.
    ///
    /// # Panics
    ///
    /// Panics if `source` produces any diagnostic.
    pub fn parse_clean(source: &str) -> Module {
        parse_rejecting("parse_clean", source, |_| true)
    }

    /// Parses `source` with [`parse_clean`] strictness (any diagnostic panics)
    /// and returns its first top-level expression.
    ///
    /// # Panics
    ///
    /// Panics if `source` produces any diagnostic, or has no expression.
    pub fn parse_first_expr(source: &str) -> Expression {
        parse_clean(source)
            .expressions
            .into_iter()
            .next()
            .expect("one expression")
            .expression
    }

    /// Parses `source` and returns the [`Module`] AST together with every
    /// parse diagnostic, asserting nothing. For tests that inspect the
    /// diagnostics themselves; [`parse_source`] is the variant that discards
    /// them.
    pub fn parse_with_diagnostics(
        source: &str,
    ) -> (Module, Vec<crate::source_analysis::Diagnostic>) {
        parse(lex_with_eof(source))
    }

    /// `value`'s `Debug` form with every span erased, so two trees that
    /// differ only in source positions compare equal. Shares the
    /// formatter's round-trip span eraser (BT-5183).
    pub fn without_spans(value: &impl std::fmt::Debug) -> String {
        crate::unparse::debug_without_layout(value, &[])
    }

    /// Parses `source` and returns the [`Module`] AST, discarding all
    /// diagnostics without assertion.
    ///
    /// For robustness property tests that deliberately supply arbitrary or
    /// invalid input — the test verifies that codegen does not panic, not that
    /// the source is well-formed.
    pub fn parse_source(source: &str) -> Module {
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);
        module
    }

    /// Asserts that `output` contains `fragment`, panicking with a clear diff
    /// message on failure.
    ///
    /// # Panics
    ///
    /// Panics if `output` does not contain `fragment`.
    pub fn assert_codegen_contains(output: &str, fragment: &str) {
        assert!(
            output.contains(fragment),
            "assert_codegen_contains failed.\n\nExpected fragment:\n  {fragment}\n\nActual output:\n{output}"
        );
    }

    /// Builds the [`ClassHierarchy`](crate::semantic_analysis::ClassHierarchy)
    /// of `module` and returns it, panicking if the build reports any Error
    /// diagnostic. The one strict hierarchy builder for `beamtalk-core` tests.
    ///
    /// # Panics
    ///
    /// Panics if the hierarchy build produces an Error diagnostic.
    #[must_use]
    pub fn build_hierarchy_ok(module: &Module) -> crate::semantic_analysis::ClassHierarchy {
        let (hierarchy, diagnostics) = crate::semantic_analysis::ClassHierarchy::build(module);
        assert!(
            diagnostics.iter().all(|d| d.severity != Severity::Error),
            "Hierarchy build produced errors: {diagnostics:?}"
        );
        hierarchy
    }

    /// Returns a zero-length [`Span`] suitable for test AST nodes.
    #[must_use]
    pub fn test_span() -> Span {
        Span::new(0, 0)
    }

    /// Builds an [`AliasRegistry`](crate::semantic_analysis::AliasRegistry)
    /// holding the single alias `name = annotation` (ADR 0108), registered
    /// through `register_test_alias` at the zero-length [`test_span`]. The one
    /// single-alias registry builder for tests across `beamtalk-core` and
    /// `beamtalk-codegen`.
    #[must_use]
    pub fn alias_registry_with(
        name: &str,
        annotation: crate::ast::TypeAnnotation,
    ) -> crate::semantic_analysis::AliasRegistry {
        let mut registry = crate::semantic_analysis::AliasRegistry::new();
        registry.register_test_alias(crate::semantic_analysis::AliasInfo {
            name: name.into(),
            params: vec![],
            annotation,
            is_internal: false,
            package: None,
            span: test_span(),
            file: None,
        });
        registry
    }

    /// Returns an empty [`Module`] (no classes, methods or expressions) at the
    /// zero-length [`test_span`]. The one `empty_module` for tests that start from
    /// nothing and fill in the field they exercise with struct-update syntax.
    #[must_use]
    pub fn empty_module() -> crate::ast::Module {
        crate::ast::Module::new(vec![], test_span())
    }

    /// Returns a [`Module`] holding just `classes` (nothing else) at the
    /// zero-length [`test_span`]. Tests that need more than classes use
    /// struct-update syntax over [`empty_module`] instead.
    #[must_use]
    pub fn module_with_classes(classes: Vec<ClassDefinition>) -> Module {
        Module::with_classes(classes, test_span())
    }

    /// Returns the one-byte [`Span`] `0..1`, for tests whose assertions need a
    /// non-empty span (a zero-length span can be mistaken for "no span").
    #[must_use]
    pub fn unit_span() -> Span {
        Span::new(0, 1)
    }

    /// Builds an [`Identifier`] named `name` with [`test_span`].
    #[must_use]
    pub fn ident(name: impl Into<ecow::EcoString>) -> Identifier {
        Identifier::new(name, test_span())
    }

    /// Builds an [`Identifier`] named `name` with [`unit_span`].
    #[must_use]
    pub fn unit_ident(name: &str) -> Identifier {
        Identifier::new(name, unit_span())
    }

    /// Builds an identifier [`Expression`] named `name` with [`test_span`].
    #[must_use]
    pub fn ident_expr(name: &str) -> Expression {
        Expression::Identifier(ident(name))
    }

    /// Builds a minimal [`ClassDefinition`] with the given name, no superclass,
    /// no state, and no methods.
    #[must_use]
    pub fn make_class(name: &str) -> ClassDefinition {
        let span = test_span();
        ClassDefinition::with_modifiers(
            Identifier::new(name, span),
            None,
            ClassModifiers::default(),
            Vec::new(),
            Vec::new(),
            span,
        )
    }

    /// Builds a minimal Actor [`ClassDefinition`] with the given name, no state, and no methods.
    ///
    /// Equivalent to `Actor subclass: <name>` with no declarations — the standard fixture for
    /// codegen tests that need an actor class but don't care about its shape.
    #[must_use]
    pub fn make_actor_class(name: &str) -> ClassDefinition {
        let span = test_span();
        ClassDefinition::new(
            Identifier::new(name, span),
            Identifier::new("Actor", span),
            Vec::new(),
            Vec::new(),
            span,
        )
    }

    /// Builds a minimal [`MethodDefinition`] with a unary selector and empty body.
    #[must_use]
    pub fn make_method(selector: &str) -> MethodDefinition {
        let span = test_span();
        MethodDefinition::new(
            MessageSelector::Unary(selector.into()),
            Vec::new(),
            Vec::new(),
            span,
        )
    }

    /// Builds an [`Expression::MessageSend`] representing a unary message send.
    ///
    /// `receiver` is an identifier expression; `selector` is the unary method name.
    #[must_use]
    pub fn make_unary_send(receiver: &str, selector: &str) -> Expression {
        let span = test_span();
        Expression::MessageSend {
            receiver: Box::new(Expression::Identifier(Identifier::new(receiver, span))),
            selector: MessageSelector::Unary(selector.into()),
            arguments: Vec::new(),
            is_cast: false,
            span,
        }
    }

    /// Builds an unguarded wildcard `_ -> body` [`MatchArm`] (full coverage)
    /// with [`test_span`] spans.
    #[must_use]
    pub fn wildcard_arm(body: Expression) -> MatchArm {
        MatchArm::new(Pattern::Wildcard(test_span()), body, test_span())
    }

    /// Wraps an [`Expression`] in a bare [`ExpressionStatement`].
    #[must_use]
    pub fn bare(expr: Expression) -> ExpressionStatement {
        ExpressionStatement::bare(expr)
    }

    /// Arbitrary [`DeclaredType`] values, recursively covering every
    /// grouping shape the type-string fidelity properties exercise:
    /// union, generic, difference, intersection, and
    /// the `Self`-family leaves (`Self`, `Self class`, `<Name> class`).
    ///
    /// Shared by `declared_type.rs`'s own `parse`/`Display` fixed-point
    /// property tests and `beamtalk-compiler-port`'s wire-fidelity property
    /// test (ETF encode/decode round trip) — both boundaries need the exact
    /// same generated shape space, so it lives here once rather than being
    /// copied into both crates (this repo's "No duplicate implementations"
    /// rule).
    pub fn arb_declared_type() -> impl proptest::strategy::Strategy<Value = DeclaredType> {
        use proptest::prelude::*;

        let leaf = prop_oneof![
            "[A-Za-z][A-Za-z0-9]{0,4}".prop_map(DeclaredType::simple),
            "[a-z][a-z0-9]{0,4}".prop_map(DeclaredType::singleton),
            Just(DeclaredType::SelfType),
            Just(DeclaredType::SelfClass),
            "[A-Za-z][A-Za-z0-9]{0,4}".prop_map(|n| DeclaredType::ClassOf(n.into())),
        ];

        leaf.prop_recursive(4, 32, 4, |inner| {
            prop_oneof![
                prop::collection::vec(inner.clone(), 2..4).prop_map(DeclaredType::Union),
                (
                    "[A-Za-z][A-Za-z0-9]{0,4}",
                    prop::collection::vec(inner.clone(), 1..3),
                )
                    .prop_map(|(base, params)| DeclaredType::generic(base, params)),
                (inner.clone(), inner.clone()).prop_map(|(base, excluded)| {
                    DeclaredType::Difference {
                        base: Box::new(base),
                        excluded: Box::new(excluded),
                    }
                }),
                (inner.clone(), inner.clone()).prop_map(|(left, right)| {
                    DeclaredType::Intersection {
                        left: Box::new(left),
                        right: Box::new(right),
                    }
                }),
            ]
        })
    }

    /// [`arb_declared_type`] restricted to canonical values — the ones
    /// `DeclaredType::parse(t.to_string()) == t` must hold for: no union
    /// directly inside a union (the parser splices a grouped union into its
    /// parent) and no plain name `Self` (it reads back as `SelfType`).
    pub fn arb_canonical_declared_type() -> impl proptest::strategy::Strategy<Value = DeclaredType>
    {
        use proptest::prelude::*;

        fn canonical(dt: &DeclaredType) -> bool {
            match dt {
                DeclaredType::Simple(n) | DeclaredType::ClassOf(n) => n != "Self",
                DeclaredType::Union(members) => members
                    .iter()
                    .all(|m| !matches!(m, DeclaredType::Union(_)) && canonical(m)),
                DeclaredType::Generic { parameters, .. } => parameters.iter().all(canonical),
                DeclaredType::Difference { base, excluded } => {
                    canonical(base) && canonical(excluded)
                }
                DeclaredType::Intersection { left, right } => canonical(left) && canonical(right),
                _ => true,
            }
        }
        arb_declared_type().prop_filter("canonical", canonical)
    }

    // ========================================================================
    // Near-valid Beamtalk fragment generator
    // ========================================================================
    //
    // A small, fast "fuzz-adjacent robustness" generator: near-valid source
    // snippets built from a hand-curated fragment list plus truncation and
    // concatenation. Shared by `beamtalk-core`'s and `beamtalk-repl`'s own
    // `tests/codegen_property_tests.rs` (both need the exact same "never
    // panics on near-valid input" properties, one for `generate_module`, one
    // for `generate_repl_expression`) via this crate's `test` feature, the
    // same mechanism [`arb_declared_type`] uses — see
    // `beamtalk-core/Cargo.toml`'s `[features] test` entry for how a
    // dependent crate opts in from its own `[dev-dependencies]`.
    //
    // Deliberately *not* what [`arb_program`] below exists for: `arb_program`
    // explores the semantic space (nested blocks, `^`, state threading) that
    // this flat fragment list can't reach. This generator is for properties
    // that only need cheap, varied "probably still tokenizes/mostly parses"
    // input, not grammar-driven coverage.

    /// Near-valid Beamtalk fragments for property-test seed generation.
    const NEAR_VALID_BEAMTALK_FRAGMENTS: &[&str] = &[
        "42",
        "\"hello\"",
        "true",
        "false",
        "nil",
        "x := 42",
        "x + y",
        "[:x | x + 1]",
        "Object subclass: Foo\n  state: x = 0\n  bar => x",
        "Actor subclass: Counter\n  state: count = 0\n  increment => count := count + 1",
        "#(1, 2, 3)",
        "#{#a => 1}",
        "self",
        "^42",
        "3 timesRepeat: [x := x + 1]",
        "#[first, ...rest] := #[1, 2, 3]",
        "[1] ensure: [nil]",
        "x match: { 1 => \"one\", _ => \"other\" }",
    ];

    /// A strategy that picks one of `fragments`.
    ///
    /// The fragment list is a parameter because each property-test module seeds
    /// the generator with the syntax its subsystem cares about (BT-4678).
    pub fn fragment_from(
        fragments: &'static [&'static str],
    ) -> impl Strategy<Value = String> + Clone {
        prop::sample::select(fragments).prop_map(std::string::ToString::to_string)
    }

    /// A strategy that picks one of `fragments` and truncates it at a random
    /// (char-boundary-safe) point.
    ///
    /// A cut that floors to 0 (a fragment starting with a multi-byte char)
    /// yields the empty string; the per-module copies this replaced returned
    /// the whole fragment in that case. Empty input is still a valid
    /// "never panics" case.
    pub fn truncated_from(
        fragments: &'static [&'static str],
    ) -> impl Strategy<Value = String> + Clone {
        fragment_from(fragments).prop_flat_map(|s| {
            let len = s.len();
            if len <= 1 {
                Just(s).boxed()
            } else {
                (1..len)
                    .prop_map(move |cut| {
                        // MSRV-1.85-compatible stand-in for
                        // `str::floor_char_boundary` (stable since 1.91,
                        // past this crate's pinned MSRV). Always floors
                        // to a valid boundary, including 0 (an empty
                        // prefix) -- no special-casing needed.
                        let mut safe_cut = cut;
                        while safe_cut > 0 && !s.is_char_boundary(safe_cut) {
                            safe_cut -= 1;
                        }
                        s[..safe_cut].to_string()
                    })
                    .boxed()
            }
        })
    }

    /// A strategy that picks one of `fragments` and swaps its bracket kinds
    /// (`[` -> `(`, `]` -> `}`, `(` -> `[`) to exercise error recovery.
    pub fn mismatched_brackets_from(
        fragments: &'static [&'static str],
    ) -> impl Strategy<Value = String> + Clone {
        fragment_from(fragments).prop_map(|s| {
            s.chars()
                .map(|ch| match ch {
                    '[' => '(',
                    ']' => '}',
                    '(' => '[',
                    _ => ch,
                })
                .collect()
        })
    }

    /// Near-valid Beamtalk source built from `fragments`: a fragment, a
    /// fragment truncated at a random point, or two fragments concatenated
    /// on separate lines.
    pub fn near_valid_from(fragments: &'static [&'static str]) -> impl Strategy<Value = String> {
        prop_oneof![
            fragment_from(fragments),
            truncated_from(fragments),
            (fragment_from(fragments), fragment_from(fragments))
                .prop_map(|(a, b)| format!("{a}\n{b}")),
        ]
    }

    /// Near-valid Beamtalk source over the default fragment list
    /// ([`NEAR_VALID_BEAMTALK_FRAGMENTS`]).
    pub fn near_valid_beamtalk() -> impl Strategy<Value = String> {
        near_valid_from(NEAR_VALID_BEAMTALK_FRAGMENTS)
    }

    /// Environment variable that makes a missing Erlang toolchain a test
    /// failure instead of a skip (BT-5034). `CI` being set has the same effect.
    pub const REQUIRE_ERLANG_VAR: &str = "BEAMTALK_REQUIRE_ERLANG";

    /// Whether a missing `erlc` / `erl` must fail the test run rather than
    /// skip: `CI` or [`REQUIRE_ERLANG_VAR`] set to anything but empty, `0` or
    /// `false`. A CI image that lost its Erlang install would otherwise stay
    /// green with every compile check silently skipped.
    #[must_use]
    pub fn erlang_required() -> bool {
        required_by(|var| std::env::var(var).ok())
    }

    /// [`erlang_required`] over an injectable environment lookup, so the rule
    /// is testable without mutating the process environment.
    pub(super) fn required_by(lookup: impl Fn(&str) -> Option<String>) -> bool {
        [REQUIRE_ERLANG_VAR, "CI"].iter().any(|var| {
            lookup(var).is_some_and(|v| {
                let v = v.trim();
                !(v.is_empty() || v == "0" || v.eq_ignore_ascii_case("false"))
            })
        })
    }

    /// The one skip-or-fail decision for a missing Erlang tool (BT-5034).
    ///
    /// Panics when [`erlang_required`], naming `what` and how to opt out;
    /// otherwise prints a skip notice. Callers that cannot go through
    /// [`erlc_available`] / [`erlang_available`] (e.g. OTP discovery) call it
    /// directly and `return` afterwards.
    ///
    /// # Panics
    ///
    /// Panics when the Erlang toolchain is required (see [`erlang_required`]).
    pub fn skip_or_fail(what: &str) {
        assert!(
            !erlang_required(),
            "{what} unavailable, but CI or {REQUIRE_ERLANG_VAR} requires the Erlang toolchain \
             (install Erlang/OTP, or unset both to skip these tests locally)"
        );
        eprintln!("skipping: {what} unavailable");
    }

    /// Whether `erlc` can be invoked. One probe, one flag, for every test that
    /// compiles generated Core Erlang (BT-4678).
    ///
    /// Any error other than "not found" (e.g. a permissions failure) counts as
    /// available, so the failure surfaces in the test's own `erlc` invocation
    /// instead of silently skipping it. When `erlc` is missing this returns
    /// `false` (skip) locally and panics under [`erlang_required`] (BT-5034),
    /// so every `if !erlc_available() { return }` site is skip-or-fail.
    ///
    /// # Panics
    ///
    /// Panics when `erlc` is missing and the toolchain is required.
    #[must_use]
    pub fn erlc_available() -> bool {
        // `erlc -v` boots the Erlang VM; probe once per test process, not per
        // call (hundreds of tests ask).
        static ERLC: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        let found = *ERLC.get_or_init(|| tool_available("erlc", "-v"));
        if !found {
            skip_or_fail("`erlc`");
        }
        found
    }

    /// Whether both `erlc` and `erl` can be invoked; skip-or-fail as
    /// [`erlc_available`].
    ///
    /// # Panics
    ///
    /// Panics when either tool is missing and the toolchain is required.
    #[must_use]
    pub fn erlang_available() -> bool {
        // Cached like `erlc_available`: `erl -version` boots a VM too.
        static ERL: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        let found = erlc_available() && *ERL.get_or_init(|| tool_available("erl", "-version"));
        if !found {
            skip_or_fail("`erl`");
        }
        found
    }

    /// The installed OTP major release (e.g. `"28"`), or `None` when no working
    /// `erl` can run here. One probe per test process: every test that gates on
    /// the OTP release shares it instead of booting its own VM. `None` panics
    /// under [`erlang_required`], as [`erlc_available`].
    ///
    /// # Panics
    ///
    /// Panics when no working `erl` exists and the toolchain is required.
    #[must_use]
    pub fn installed_otp_release() -> Option<&'static str> {
        static OTP: std::sync::OnceLock<Option<String>> = std::sync::OnceLock::new();
        let release = OTP
            .get_or_init(|| {
                let out = beamtalk_process::erl::ErlCommand::probe(
                    &beamtalk_process::erl::Env::from_process(),
                )
                .args([
                    "-noshell",
                    "-eval",
                    "io:put_chars(erlang:system_info(otp_release)), halt().",
                ])
                .output()
                .ok()?;
                let release = String::from_utf8_lossy(&out.stdout).trim().to_string();
                (out.status.success() && !release.is_empty()).then_some(release)
            })
            .as_deref();
        if release.is_none() {
            skip_or_fail("a working `erl`");
        }
        release
    }

    /// Modules per `erlc` invocation. Windows caps a command line at ~32K
    /// characters and these corpora are hundreds of modules, so one `erlc`
    /// call with every path overflows it (`Os { code: 206 }`, BT-4224).
    /// Batches of 32 keep every invocation to a few kilobytes on every platform.
    pub const ERLC_BATCH: usize = 32;

    /// Compiles `modules` (`(module name, Core Erlang source)`) with
    /// `erlc +from_core` into `dir`, in batches of [`ERLC_BATCH`].
    ///
    /// `Ok(())` when `erlc` accepts every module, or when `erlc` is not
    /// installed and the toolchain is not required (`NotFound` only — any
    /// other spawn failure, such as the Windows command-line overflow that
    /// motivated the batching, is an `Err`, never a silent pass). When
    /// [`erlang_required`] a missing `erlc` is an `Err` too (BT-5034). Every batch runs even after one fails, and
    /// the `Err` carries the output of every failing batch (BT-4379). `erlc`
    /// prefixes each diagnostic with the failing `<module name>.core` path, so
    /// the `Err` names the offending rows. A module name may carry a
    /// sub-directory (`row3/mymod`) so that rows sharing a module name can sit
    /// side by side; `erlc` requires the `.core` file stem to equal the module
    /// name.
    ///
    /// # Errors
    ///
    /// Returns the combined `erlc` output when any module is rejected or
    /// `erlc` cannot be spawned.
    ///
    /// # Panics
    ///
    /// Panics if a `.core` file cannot be written into `dir`.
    pub fn erlc_batched(dir: &std::path::Path, modules: &[(String, String)]) -> Result<(), String> {
        let mut files = Vec::new();
        for (name, code) in modules {
            let file = dir.join(format!("{name}.core"));
            // A name may carry a sub-directory (`row3/mymod`): `erlc +from_core`
            // requires the file stem to equal the module name, so rows that
            // share a module name need a directory each.
            if let Some(parent) = file.parent() {
                std::fs::create_dir_all(parent).expect("create core dir");
            }
            std::fs::write(&file, code).expect("write core");
            files.push(file);
        }
        let mut errors = Vec::new();
        for chunk in files.chunks(ERLC_BATCH) {
            let output = std::process::Command::new("erlc")
                .arg("+from_core")
                .arg("-o")
                .arg(dir)
                .args(chunk)
                .output();
            match output {
                Err(e) if e.kind() == std::io::ErrorKind::NotFound && !erlang_required() => {
                    return Ok(());
                }
                Err(e) => errors.push(format!("failed to invoke erlc: {e}")),
                Ok(o) if o.status.success() => {}
                Ok(o) => errors.push(format!(
                    "{}{}",
                    String::from_utf8_lossy(&o.stdout),
                    String::from_utf8_lossy(&o.stderr)
                )),
            }
        }
        if errors.is_empty() {
            Ok(())
        } else {
            Err(errors.join("\n"))
        }
    }

    /// [`erlc_batched`] into a fresh temporary directory (named after
    /// `prefix`), removed afterwards — for callers that only need the verdict,
    /// not the `.beam` files.
    ///
    /// # Errors
    ///
    /// As [`erlc_batched`].
    ///
    /// # Panics
    ///
    /// Panics if the temporary directory cannot be created.
    pub fn erlc_batched_in_temp_dir(
        prefix: &str,
        modules: &[(String, String)],
    ) -> Result<(), String> {
        let dir = super::unique_temp_dir(prefix);
        std::fs::create_dir_all(&dir).expect("temp dir");
        let result = erlc_batched(&dir, modules);
        let _ = std::fs::remove_dir_all(&dir);
        result
    }

    /// The warnings `erlc +from_core` prints for `modules`, compiled into a
    /// fresh temporary directory (BT-6560). `Ok(Some(""))` means no warning;
    /// `Ok(None)` when `erlc` is absent and not required.
    ///
    /// This is the check a "compiles with `+warnings_as_errors`" test needs, and
    /// `+warnings_as_errors` itself cannot make it: OTP's `core_lint` returns
    /// `{ok, [{File, []}]}` for every Core Erlang file, a non-empty list holding
    /// no warning, and `compile` counts the list, not the messages, so
    /// `erlc +from_core +warnings_as_errors` fails (silently) on any module,
    /// even a hand-written `'f'/0 = fun () -> 'ok'`. The printed warnings are
    /// the real ones (`sys_core_fold`: a clause that can never match, ...).
    ///
    /// # Errors
    ///
    /// The `erlc` output when a module does not compile, or when `erlc` cannot
    /// be spawned.
    ///
    /// # Panics
    ///
    /// Panics if the temporary directory or a `.core` file cannot be written.
    pub fn erlc_warnings_in_temp_dir(
        prefix: &str,
        modules: &[(String, String)],
    ) -> Result<Option<String>, String> {
        let dir = super::unique_temp_dir(prefix);
        std::fs::create_dir_all(&dir).expect("temp dir");
        let mut warnings = String::new();
        let mut result = Ok(true);
        for (name, code) in modules {
            let file = dir.join(format!("{name}.core"));
            std::fs::write(&file, code).expect("write core");
            let output = std::process::Command::new("erlc")
                .arg("+from_core")
                .arg("-o")
                .arg(&dir)
                .arg(&file)
                .output();
            match output {
                Err(e) if e.kind() == std::io::ErrorKind::NotFound && !erlang_required() => {
                    result = Ok(false);
                    break;
                }
                Err(e) => {
                    result = Err(format!("failed to invoke erlc: {e}"));
                    break;
                }
                Ok(o) => {
                    let text = format!(
                        "{}{}",
                        String::from_utf8_lossy(&o.stdout),
                        String::from_utf8_lossy(&o.stderr)
                    );
                    if o.status.success() {
                        warnings.push_str(&text);
                    } else {
                        result = Err(text);
                        break;
                    }
                }
            }
        }
        let _ = std::fs::remove_dir_all(&dir);
        result.map(|ran| ran.then_some(warnings))
    }

    fn tool_available(tool: &str, flag: &str) -> bool {
        match std::process::Command::new(tool).arg(flag).output() {
            Ok(_) => true,
            Err(e) => e.kind() != std::io::ErrorKind::NotFound,
        }
    }

    // ========================================================================
    // Grammar-driven Beamtalk program generator
    // ========================================================================
    //
    // Every proptest in the compiler previously built inputs from a
    // hardcoded FRAGMENTS array of near-valid snippets (see
    // `core_erlang_validity_tests.rs`) or raw regex strategies -- "fuzz-
    // adjacent robustness" that can't explore the semantic space where real
    // bugs live: nested blocks with captures, `^` inside nested closures,
    // multi-statement bodies threading local state. This generator builds
    // well-formed Beamtalk **method bodies** directly as typed AST values
    // (so proptest's shrinking works structurally on the tree, not by
    // truncating strings), then renders them via `unparse`.
    //
    // Design: every generated program is a single `run` method on an
    // `Object subclass: <NAME>` (see [`arb_program`]) -- wrapping the
    // generated expression tree in a real method body, rather than a bare
    // top-level script expression, is what makes `^` (non-local return) a
    // *legal* construct to generate at all: `^` only means something
    // relative to an enclosing method.
    //
    // Scoping: identifiers are only ever generated as references to a name
    // *known to be in scope* -- either an outer scope entry threaded in by
    // the caller (block/method parameters) or a `name := value` binding
    // introduced earlier in the same body ([`arb_body`]'s staged
    // prelude-then-tail shape). There is no free-variable generation, so a
    // successfully-generated program never contains an undefined-variable
    // reference by construction.
    use proptest::prelude::*;

    /// Depth budget for recursive expression generation. Matches the
    /// `arb_declared_type` precedent above: small enough that generation
    /// stays fast and shrinking stays fast, large enough to reach nested
    /// blocks-within-blocks and `ifTrue:ifFalse:`-within-a-block shapes.
    const PROGRAM_GEN_MAX_DEPTH: u32 = 3;

    /// A leaf expression: an integer/string literal, or (once `scope` is
    /// non-empty) a reference to one of its names -- including the
    /// reserved-word identifiers `true`/`false`/`nil`, which Beamtalk parses
    /// as plain identifiers rather than dedicated literal nodes.
    fn arb_leaf_expr(scope: Vec<EcoStr>) -> BoxedStrategy<Expression> {
        let literals = prop_oneof![
            any::<i32>()
                .prop_map(|n| Expression::Literal(Literal::Integer(i64::from(n)), test_span())),
            "[a-zA-Z0-9 ]{0,8}"
                .prop_map(|s| Expression::Literal(Literal::String(s.into()), test_span())),
            Just(Expression::Identifier(ident("true"))),
            Just(Expression::Identifier(ident("false"))),
            Just(Expression::Identifier(ident("nil"))),
        ];
        if scope.is_empty() {
            literals.boxed()
        } else {
            let scope_ref = prop::sample::select(scope)
                .prop_map(|name| Expression::Identifier(ident(name.as_str())));
            prop_oneof![3 => literals, 2 => scope_ref].boxed()
        }
    }

    /// `receiver unarySelector` for a small representative set of unary
    /// selectors. Codegen doesn't type-check message sends (an unrecognised
    /// selector is a *runtime* `does_not_understand`, not a compile error —
    /// see `docs/guide-messages.md` § Message Sends), so the exact
    /// selector choice only needs to be syntactically valid, not
    /// type-correct for whatever the receiver turns out to be.
    fn arb_unary_send(depth: u32, scope: Vec<EcoStr>) -> BoxedStrategy<Expression> {
        (
            arb_expr(depth - 1, scope),
            prop_oneof![
                Just(EcoStr::from("printString")),
                Just(EcoStr::from("class")),
                Just(EcoStr::from("isNil")),
                Just(EcoStr::from("negated")),
                Just(EcoStr::from("size")),
            ],
        )
            .prop_map(|(receiver, selector)| Expression::MessageSend {
                receiver: Box::new(receiver),
                selector: MessageSelector::Unary(selector),
                arguments: vec![],
                is_cast: false,
                span: test_span(),
            })
            .boxed()
    }

    /// `left binOp right` for a small set of binary selectors.
    fn arb_binary_send(depth: u32, scope: Vec<EcoStr>) -> BoxedStrategy<Expression> {
        (
            arb_expr(depth - 1, scope.clone()),
            prop_oneof![
                Just(EcoStr::from("+")),
                Just(EcoStr::from("-")),
                Just(EcoStr::from("*")),
                Just(EcoStr::from("=:=")),
                Just(EcoStr::from("<")),
            ],
            arb_expr(depth - 1, scope),
        )
            .prop_map(|(left, selector, right)| Expression::MessageSend {
                receiver: Box::new(left),
                selector: MessageSelector::Binary(selector),
                arguments: vec![right],
                is_cast: false,
                span: test_span(),
            })
            .boxed()
    }

    /// `receiver at: arg` or `receiver at: arg1 put: arg2` -- representative
    /// one- and two-part keyword sends.
    fn arb_keyword_send(depth: u32, scope: Vec<EcoStr>) -> BoxedStrategy<Expression> {
        let one_part = (
            arb_expr(depth - 1, scope.clone()),
            arb_expr(depth - 1, scope.clone()),
        )
            .prop_map(|(receiver, arg)| Expression::MessageSend {
                receiver: Box::new(receiver),
                selector: MessageSelector::Keyword(vec![KeywordPart::new("at:", test_span())]),
                arguments: vec![arg],
                is_cast: false,
                span: test_span(),
            });
        let two_part = (
            arb_expr(depth - 1, scope.clone()),
            arb_expr(depth - 1, scope.clone()),
            arb_expr(depth - 1, scope),
        )
            .prop_map(|(receiver, arg1, arg2)| Expression::MessageSend {
                receiver: Box::new(receiver),
                selector: MessageSelector::Keyword(vec![
                    KeywordPart::new("at:", test_span()),
                    KeywordPart::new("put:", test_span()),
                ]),
                arguments: vec![arg1, arg2],
                is_cast: false,
                span: test_span(),
            });
        prop_oneof![one_part, two_part].boxed()
    }

    /// `cond ifTrue: [thenBody] ifFalse: [elseBody]`. The two branch blocks
    /// are zero-parameter (`ifTrue:ifFalse:` blocks never take arguments in
    /// Beamtalk) and may themselves contain `^` -- non-local return through
    /// a conditional's branch block is exactly the "fragile machinery"
    /// (state threading + control flow) this generator exists to probe.
    fn arb_if_true_if_false(depth: u32, scope: Vec<EcoStr>) -> BoxedStrategy<Expression> {
        (
            arb_expr(depth - 1, scope.clone()),
            arb_body(depth - 1, scope.clone(), true),
            arb_body(depth - 1, scope, true),
        )
            .prop_map(|(cond, then_body, else_body)| Expression::MessageSend {
                receiver: Box::new(cond),
                selector: MessageSelector::Keyword(vec![
                    KeywordPart::new("ifTrue:", test_span()),
                    KeywordPart::new("ifFalse:", test_span()),
                ]),
                arguments: vec![
                    Expression::Block(Block::new(vec![], then_body, test_span())),
                    Expression::Block(Block::new(vec![], else_body, test_span())),
                ],
                is_cast: false,
                span: test_span(),
            })
            .boxed()
    }

    /// A block taking 0-2 parameters, immediately invoked via
    /// `value`/`value:`/`value:value:` -- the block body can reference both
    /// its own parameters and everything already in `scope`, so this is the
    /// generator's primary source of **captured** variables (a closure
    /// reading/mutating a name bound outside itself).
    fn arb_block_value_call(depth: u32, scope: Vec<EcoStr>) -> BoxedStrategy<Expression> {
        (0usize..=2)
            .prop_flat_map(move |arity| {
                let param_names: Vec<EcoStr> =
                    (0..arity).map(|i| EcoStr::from(format!("p{i}"))).collect();
                let params: Vec<BlockParameter> = param_names
                    .iter()
                    .map(|n| BlockParameter::new(n.as_str(), test_span()))
                    .collect();
                let block_scope: Vec<EcoStr> =
                    scope.iter().cloned().chain(param_names.clone()).collect();
                let args_scope = scope.clone();
                (
                    arb_body(depth - 1, block_scope, true),
                    prop::collection::vec(arb_expr(depth - 1, args_scope), arity),
                )
                    .prop_map(move |(body, call_args)| {
                        let block =
                            Expression::Block(Block::new(params.clone(), body, test_span()));
                        let selector = match arity {
                            0 => MessageSelector::Unary("value".into()),
                            1 => MessageSelector::Keyword(vec![KeywordPart::new(
                                "value:",
                                test_span(),
                            )]),
                            _ => MessageSelector::Keyword(vec![
                                KeywordPart::new("value:", test_span()),
                                KeywordPart::new("value:", test_span()),
                            ]),
                        };
                        Expression::MessageSend {
                            receiver: Box::new(block),
                            selector,
                            arguments: call_args,
                            is_cast: false,
                            span: test_span(),
                        }
                    })
            })
            .boxed()
    }

    /// `self <selector>`: a unary self-send. The selector need not exist
    /// (an unknown one is a runtime `does_not_understand`, see
    /// [`arb_unary_send`]); what matters to codegen is that it is a send to
    /// `self`, which counts as a state effect in a loop condition.
    fn arb_self_send() -> BoxedStrategy<Expression> {
        prop_oneof![
            Just(EcoStr::from("done")),
            Just(EcoStr::from("isEmpty")),
            Just(EcoStr::from("printString")),
        ]
        .prop_map(|selector| Expression::MessageSend {
            receiver: Box::new(Expression::Identifier(ident("self"))),
            selector: MessageSelector::Unary(selector),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        })
        .boxed()
    }

    /// BT-3999: `[cond] whileTrue: [body]` / `[cond] whileFalse: [body]`.
    /// The condition is a self-send, a self-send `and:` a block, or any
    /// expression; the body is a statement sequence that may assign an outer
    /// local (a prelude `locN :=` whose name is already in scope) and `^`.
    /// The condition is a single expression (a condition that writes an outer
    /// local is `while_condition_binding_corpus.rs`'s, BT-4602).
    fn arb_while_loop(depth: u32, scope: Vec<EcoStr>) -> BoxedStrategy<Expression> {
        let self_send_and =
            (arb_self_send(), arb_expr(depth - 1, scope.clone())).prop_map(|(send, rhs)| {
                Expression::MessageSend {
                    receiver: Box::new(Expression::Parenthesized {
                        expression: Box::new(send),
                        span: test_span(),
                    }),
                    selector: MessageSelector::Keyword(vec![KeywordPart::new("and:", test_span())]),
                    arguments: vec![Expression::Block(Block::new(
                        vec![],
                        vec![ExpressionStatement::bare(rhs)],
                        test_span(),
                    ))],
                    is_cast: false,
                    span: test_span(),
                }
            });
        let condition = prop_oneof![
            2 => arb_self_send(),
            1 => self_send_and,
            1 => arb_expr(depth - 1, scope.clone()),
        ];
        (
            condition,
            prop_oneof![Just("whileTrue:"), Just("whileFalse:")],
            arb_body(depth - 1, scope, true),
        )
            .prop_map(|(cond, keyword, body)| Expression::MessageSend {
                receiver: Box::new(Expression::Block(Block::new(
                    vec![],
                    vec![ExpressionStatement::bare(cond)],
                    test_span(),
                ))),
                selector: MessageSelector::Keyword(vec![KeywordPart::new(keyword, test_span())]),
                arguments: vec![Expression::Block(Block::new(vec![], body, test_span()))],
                is_cast: false,
                span: test_span(),
            })
            .boxed()
    }

    /// The core expression grammar (tier 1): literals/identifiers,
    /// unary/binary/keyword sends, `ifTrue:ifFalse:`, self-invoking
    /// blocks and `whileTrue:`/`whileFalse:` loops (BT-3999) -- recursing
    /// with a shrinking `depth` budget so generation always terminates.
    fn arb_expr(depth: u32, scope: Vec<EcoStr>) -> BoxedStrategy<Expression> {
        if depth == 0 {
            return arb_leaf_expr(scope);
        }
        prop_oneof![
            3 => arb_leaf_expr(scope.clone()),
            2 => arb_unary_send(depth, scope.clone()),
            2 => arb_binary_send(depth, scope.clone()),
            2 => arb_keyword_send(depth, scope.clone()),
            1 => arb_if_true_if_false(depth, scope.clone()),
            1 => arb_block_value_call(depth, scope.clone()),
            1 => arb_while_loop(depth, scope),
        ]
        .boxed()
    }

    /// The final statement of a body: usually a plain expression, but
    /// (when `allow_return`) sometimes `^expr` -- legal here because every
    /// generated body ultimately lives inside [`arb_program`]'s method.
    fn arb_tail_statement(
        depth: u32,
        scope: Vec<EcoStr>,
        allow_return: bool,
    ) -> BoxedStrategy<ExpressionStatement> {
        let plain = arb_expr(depth, scope.clone()).prop_map(ExpressionStatement::bare);
        if !allow_return {
            return plain.boxed();
        }
        let ret = arb_expr(depth, scope).prop_map(|value| {
            ExpressionStatement::bare(Expression::Return {
                value: Box::new(value),
                span: test_span(),
            })
        });
        prop_oneof![4 => plain, 1 => ret].boxed()
    }

    /// A statement sequence (block/method body): 0-2 `locN := value`
    /// prelude assignments (each using only the scope from *before* this
    /// body started, so they can be generated independently/in parallel —
    /// no prelude statement can reference another prelude statement's
    /// binding), followed by one tail statement that sees the full
    /// prelude-extended scope. This is the generator's primary source of
    /// **state threading** (a local introduced by one statement, read or
    /// mutated by a later one) without needing fully general sequential
    /// dependent generation.
    fn arb_body(
        depth: u32,
        scope: Vec<EcoStr>,
        allow_return: bool,
    ) -> BoxedStrategy<Vec<ExpressionStatement>> {
        if depth == 0 {
            return arb_tail_statement(0, scope, allow_return)
                .prop_map(|stmt| vec![stmt])
                .boxed();
        }
        let prelude_scope = scope.clone();
        prop::collection::vec(arb_expr(depth - 1, prelude_scope), 0..=2)
            .prop_flat_map(move |prelude_values| {
                let scope = scope.clone();
                let prelude_names: Vec<EcoStr> = (0..prelude_values.len())
                    .map(|i| EcoStr::from(format!("loc{i}")))
                    .collect();
                let prelude_stmts: Vec<ExpressionStatement> = prelude_names
                    .iter()
                    .zip(prelude_values)
                    .map(|(name, value)| {
                        ExpressionStatement::bare(Expression::Assignment {
                            target: Box::new(Expression::Identifier(ident(name.as_str()))),
                            value: Box::new(value),
                            type_annotation: None,
                            span: test_span(),
                        })
                    })
                    .collect();
                let extended_scope: Vec<EcoStr> = scope.into_iter().chain(prelude_names).collect();
                arb_tail_statement(depth - 1, extended_scope, allow_return).prop_map(move |tail| {
                    let mut stmts = prelude_stmts.clone();
                    stmts.push(tail);
                    stmts
                })
            })
            .boxed()
    }

    /// Generates a complete, well-formed Beamtalk **program**: an
    /// `Object subclass: <name>` with a single unary `run` method whose
    /// body is a grammar-driven statement sequence.
    ///
    /// Render with [`crate::unparse::unparse_module`] to get source text
    /// guaranteed to parse back with zero diagnostics — see
    /// `core_erlang_validity_tests.rs`'s `program_gen_round_trip` /
    /// `program_gen_codegen_validity` properties for the properties this
    /// guarantee is checked against.
    pub fn arb_program(class_name: &'static str) -> impl Strategy<Value = Module> {
        arb_body(PROGRAM_GEN_MAX_DEPTH, Vec::new(), true).prop_map(move |body| {
            let method = MethodDefinition::new(
                MessageSelector::Unary("run".into()),
                vec![],
                body,
                test_span(),
            );
            let class = ClassDefinition::new(
                ident(class_name),
                ident("Object"),
                vec![],
                vec![method],
                test_span(),
            );
            let mut module = Module::new(vec![], test_span());
            module.classes.push(class);
            module
        })
    }

    /// Draws `n` programs from [`arb_program`] with a fixed RNG, so a case
    /// budget is the same corpus on every run and every machine. Every program
    /// is one `run` method on an `Object subclass: <class_name>`.
    ///
    /// # Panics
    ///
    /// Panics if the strategy cannot produce a value (it never fails).
    #[must_use]
    pub fn draw_programs(class_name: &'static str, n: usize) -> Vec<Module> {
        use proptest::strategy::ValueTree;
        use proptest::test_runner::{Config, RngAlgorithm, TestRng, TestRunner};

        let mut runner = TestRunner::new_with_rng(
            Config::default(),
            TestRng::deterministic_rng(RngAlgorithm::ChaCha),
        );
        let strategy = arb_program(class_name);
        (0..n)
            .map(|_| {
                strategy
                    .new_tree(&mut runner)
                    .expect("strategy draws a value")
                    .current()
            })
            .collect()
    }

    /// BT-4002: [`draw_programs`] with a field `f` on the class and a field
    /// write `self.f := self.f + 1` as the first statement of every
    /// `whileTrue:`/`whileFalse:` condition the generator produced, so each
    /// loop's condition produces the value-type `SelfVt` family (in a
    /// value-type or `TestCase` class) or the actor `State` (in an actor).
    /// A deterministic rewrite of the same corpus rather than a second
    /// generator: the shapes around the loops are [`arb_program`]'s.
    ///
    /// The field is declared with `field:`; a caller compiling the programs
    /// under `Actor` swaps it for `state:`.
    ///
    /// # Panics
    ///
    /// Panics if the strategy cannot produce a value (it never fails).
    #[must_use]
    pub fn draw_programs_with_field_writing_conditions(
        class_name: &'static str,
        n: usize,
    ) -> Vec<Module> {
        let mut programs = draw_programs(class_name, n);
        for module in &mut programs {
            for class in &mut module.classes {
                let mut field = crate::ast::StateDeclaration::new(ident("f"), test_span());
                field.default_value = Some(Expression::Literal(Literal::Integer(0), test_span()));
                field.declared_keyword = crate::ast::DeclaredKeyword::Field;
                class.state.push(field);
                for method in &mut class.methods {
                    for stmt in &mut method.body {
                        prepend_condition_field_write(&mut stmt.expression);
                    }
                }
            }
        }
        programs
    }

    /// `self.f := self.f + 1`.
    fn field_increment() -> Expression {
        let field = || Expression::FieldAccess {
            receiver: Box::new(Expression::Identifier(ident("self"))),
            field: ident("f"),
            span: test_span(),
        };
        Expression::Assignment {
            target: Box::new(field()),
            value: Box::new(Expression::MessageSend {
                receiver: Box::new(field()),
                selector: MessageSelector::Binary("+".into()),
                arguments: vec![Expression::Literal(Literal::Integer(1), test_span())],
                is_cast: false,
                span: test_span(),
            }),
            type_annotation: None,
            span: test_span(),
        }
    }

    /// Walks the expression shapes [`arb_expr`] generates, prepending
    /// [`field_increment`] to every `whileTrue:`/`whileFalse:` condition block.
    fn prepend_condition_field_write(expr: &mut Expression) {
        match expr {
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                ..
            } => {
                let is_while = matches!(
                    selector,
                    MessageSelector::Keyword(parts)
                        if parts.len() == 1
                            && matches!(parts[0].keyword.as_str(), "whileTrue:" | "whileFalse:")
                );
                prepend_condition_field_write(receiver);
                for arg in arguments.iter_mut() {
                    prepend_condition_field_write(arg);
                }
                if is_while && let Expression::Block(cond) = receiver.as_mut() {
                    cond.body
                        .insert(0, ExpressionStatement::bare(field_increment()));
                }
            }
            Expression::Block(block) => {
                for stmt in &mut block.body {
                    prepend_condition_field_write(&mut stmt.expression);
                }
            }
            Expression::Assignment { value, .. } | Expression::Return { value, .. } => {
                prepend_condition_field_write(value);
            }
            Expression::Parenthesized { expression, .. } => {
                prepend_condition_field_write(expression);
            }
            _ => {}
        }
    }

    /// `EcoString` alias local to this generator: proptest's `Strategy`
    /// trait needs `Clone + Debug` values threaded through closures a lot
    /// here, and the crate's `ecow::EcoString` already satisfies that
    /// cheaply (cheap `.clone()`, small-string-optimised) -- reused rather
    /// than plain `String` to match every other identifier field in the AST.
    type EcoStr = ecow::EcoString;

    /// Patterns that should never appear in valid Core Erlang output — Rust
    /// Debug/Display leaks. Checked by [`core_erlang_format_artifacts`].
    const CORE_ERLANG_FORMAT_ARTIFACT_PATTERNS: &[&str] = &[
        "{:?}",
        "Document::",
        "BinaryOp(",
        "Expression::",
        "Literal::",
        "MessageSelector::",
        "Pattern::",
        "TokenKind::",
    ];

    /// The code of a Core Erlang text: `output` with the contents of quoted
    /// atom/string literals and `%` comments removed, plus whether every
    /// literal was closed. Both hold user text (method source, doc comments),
    /// which must not count as generated code (BT-6816).
    fn core_erlang_code_only(output: &str) -> (String, bool) {
        let mut code = String::with_capacity(output.len());
        let mut chars = output.chars();
        let mut quote = None;

        while let Some(ch) = chars.next() {
            match quote {
                Some(open) if ch == open => {
                    quote = None;
                    code.push(ch);
                }
                // Skip the escaped character, which may be the quote itself.
                Some(_) if ch == '\\' => {
                    chars.next();
                }
                Some(_) => {}
                None if ch == '%' => {
                    if chars.by_ref().any(|c| c == '\n') {
                        code.push('\n');
                    }
                }
                None => {
                    if ch == '\'' || ch == '"' {
                        quote = Some(ch);
                    }
                    code.push(ch);
                }
            }
        }
        (code, quote.is_none())
    }

    /// Checks that parentheses, brackets, and braces are balanced in Core
    /// Erlang output, ignoring quoted literals and comments (which may
    /// themselves contain unbalanced delimiter characters), and that every
    /// literal is closed.
    ///
    /// Shared by `core_erlang_validity_tests.rs`'s proptest suite and the
    /// `compile_pipeline` fuzz target so the two never drift.
    #[must_use]
    pub fn core_erlang_has_balanced_delimiters(s: &str) -> bool {
        let (code, literals_closed) = core_erlang_code_only(s);
        let mut stack = Vec::new();
        for ch in code.chars() {
            match ch {
                '(' => stack.push(')'),
                '[' => stack.push(']'),
                '{' => stack.push('}'),
                ')' | ']' | '}' if stack.pop() != Some(ch) => {
                    return false;
                }
                _ => {}
            }
        }
        stack.is_empty() && literals_closed
    }

    /// The [`CORE_ERLANG_FORMAT_ARTIFACT_PATTERNS`] found in the code of
    /// `output`, outside quoted literals and comments.
    ///
    /// Shared by `core_erlang_validity_tests.rs`'s proptest suite and the
    /// `compile_pipeline` fuzz target so the two never drift.
    #[must_use]
    pub fn core_erlang_format_artifacts(output: &str) -> Vec<&'static str> {
        let (code, _) = core_erlang_code_only(output);
        CORE_ERLANG_FORMAT_ARTIFACT_PATTERNS
            .iter()
            .copied()
            .filter(|pattern| code.contains(pattern))
            .collect()
    }

    /// Checks the structural-validity properties `generate_module`'s output
    /// must satisfy whenever it returns `Ok`: starts with `module`, ends
    /// with `end`, has balanced delimiters, and has no Rust format artifacts
    /// in its code. Returns a list of human-readable violation descriptions —
    /// empty means the output is structurally valid.
    ///
    /// Shared by `core_erlang_validity_tests.rs`'s proptest suite and the
    /// `compile_pipeline` fuzz target so the two never drift.
    #[must_use]
    pub fn core_erlang_structural_issues(output: &str) -> Vec<String> {
        let mut issues = Vec::new();
        let trimmed = output.trim();

        if !trimmed.starts_with("module") {
            issues.push(format!(
                "does not start with 'module':\n{}",
                char_prefix(trimmed, 200)
            ));
        }
        if !trimmed.ends_with("end") {
            issues.push(format!(
                "does not end with 'end':\n...{}",
                char_suffix(trimmed, 200)
            ));
        }
        if !core_erlang_has_balanced_delimiters(output) {
            issues.push("has unbalanced delimiters".to_string());
        }
        for pattern in core_erlang_format_artifacts(output) {
            issues.push(format!("contains format artifact {pattern:?}"));
        }

        issues
    }

    /// Returns the first `max_chars` characters of `s` (fewer if shorter),
    /// respecting UTF-8 boundaries. A hand-rolled, MSRV-1.85-compatible
    /// stand-in for the standard library's `floor_char_boundary` (stable
    /// since 1.91, past this crate's pinned MSRV).
    fn char_prefix(s: &str, max_chars: usize) -> &str {
        match s.char_indices().nth(max_chars) {
            Some((byte_idx, _)) => &s[..byte_idx],
            None => s,
        }
    }

    /// Returns the last `max_chars` characters of `s` (fewer if shorter),
    /// respecting UTF-8 boundaries. A hand-rolled, MSRV-1.85-compatible
    /// stand-in for the standard library's `ceil_char_boundary` (stable
    /// since 1.91, past this crate's pinned MSRV).
    fn char_suffix(s: &str, max_chars: usize) -> &str {
        let char_count = s.chars().count();
        let skip = char_count.saturating_sub(max_chars);
        match s.char_indices().nth(skip) {
            Some((byte_idx, _)) => &s[byte_idx..],
            None => "",
        }
    }

    /// Fixed RNG seed for proptest runs that are not asked to explore (BT-6464).
    pub const PROPTEST_FIXED_SEED: u64 = 0x00B7_A30C_6464;

    /// Environment variable that opts out of [`PROPTEST_FIXED_SEED`] and makes
    /// proptest draw a fresh random seed each run. The nightly extended run
    /// (`fuzz.yml`, `PROPTEST_CASES=10000`) sets it so it keeps exploring.
    pub const PROPTEST_RANDOM_ENV: &str = "BEAMTALK_PROPTEST_RANDOM";

    /// Pins `config.rng_seed` to [`PROPTEST_FIXED_SEED`] unless the caller opted
    /// out (`random`) or already chose a seed (`PROPTEST_RNG_SEED`, which
    /// `ProptestConfig::default()` has read into `config`).
    fn with_fixed_seed(
        mut config: proptest::prelude::ProptestConfig,
        random: bool,
    ) -> proptest::prelude::ProptestConfig {
        if !random && matches!(config.rng_seed, proptest::test_runner::RngSeed::Random) {
            config.rng_seed = proptest::test_runner::RngSeed::Fixed(PROPTEST_FIXED_SEED);
        }
        config
    }

    /// Returns the standard proptest configuration used across beamtalk-core property tests.
    ///
    /// Sets `cases` to at least 512 (overridable via `PROPTEST_CASES` env var).
    ///
    /// The RNG seed is fixed ([`PROPTEST_FIXED_SEED`]) so a given commit generates
    /// the same cases on every run: a pull request cannot go red from a case the
    /// last run on the same code never drew (BT-6464). Exploration is the nightly
    /// run's job: set `BEAMTALK_PROPTEST_RANDOM=1` for a random seed, or
    /// `PROPTEST_RNG_SEED=<u64>` to pick one.
    ///
    /// Available to dependent crates the same way as [`arb_declared_type`] and
    /// [`near_valid_beamtalk`]: enable this crate's `test` feature (which pulls
    /// in `proptest` as a normal, non-dev dependency via `dep:proptest`) rather
    /// than `#[cfg(test)]`-only, which would make it invisible to a dependent
    /// crate's own integration tests.
    #[must_use]
    pub fn proptest_config_default() -> proptest::prelude::ProptestConfig {
        let default = proptest::prelude::ProptestConfig::default();
        let config = proptest::prelude::ProptestConfig {
            cases: default.cases.max(512),
            ..default
        };
        with_fixed_seed(config, std::env::var_os(PROPTEST_RANDOM_ENV).is_some())
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        /// First `n` values a fresh runner built from `config` draws.
        fn draw(config: proptest::prelude::ProptestConfig, n: usize) -> Vec<u64> {
            use proptest::strategy::{Strategy, ValueTree};
            let mut runner = proptest::test_runner::TestRunner::new(config);
            (0..n)
                .map(|_| {
                    proptest::prelude::any::<u64>()
                        .new_tree(&mut runner)
                        .expect("tree")
                        .current()
                })
                .collect()
        }

        #[test]
        fn fixed_seed_draws_identical_cases_across_runs() {
            let cfg = || with_fixed_seed(proptest::prelude::ProptestConfig::default(), false);
            assert_eq!(draw(cfg(), 64), draw(cfg(), 64));
        }

        #[test]
        fn random_opt_out_keeps_exploring() {
            let cfg = || with_fixed_seed(proptest::prelude::ProptestConfig::default(), true);
            assert!(matches!(
                cfg().rng_seed,
                proptest::test_runner::RngSeed::Random
            ));
            assert_ne!(draw(cfg(), 64), draw(cfg(), 64));
        }

        #[test]
        fn explicit_seed_is_not_overridden() {
            let config = proptest::prelude::ProptestConfig {
                rng_seed: proptest::test_runner::RngSeed::Fixed(7),
                ..proptest::prelude::ProptestConfig::default()
            };
            let config = with_fixed_seed(config, false);
            assert!(matches!(
                config.rng_seed,
                proptest::test_runner::RngSeed::Fixed(7)
            ));
        }

        /// BT-6816: user text in a literal or comment is not a codegen leak.
        #[test]
        fn structural_issues_ignore_literals_and_comments() {
            let output = concat!(
                "module 'm' ['f'/0] attributes []\n",
                "% Expression:: ( in a comment\n",
                "'f'/0 = fun () -> {'Literal::', \"// `Pattern::Type` arm (\\\" {:?}\", 37}\n",
                "end",
            );
            assert_eq!(core_erlang_structural_issues(output), Vec::<String>::new());
        }

        #[test]
        fn structural_issues_report_artifact_in_code() {
            // The `%` and the escaped quote sit inside literals, so the leak
            // after them is still code.
            let output = "module 'm' ['%\\''/0] \"%\" Pattern::Wildcard end";
            assert_eq!(
                core_erlang_structural_issues(output),
                vec![r#"contains format artifact "Pattern::""#.to_string()]
            );
        }

        #[test]
        fn delimiters_ignore_comments_and_reject_open_literal() {
            assert!(core_erlang_has_balanced_delimiters("{1} % ) \"'\n"));
            assert!(!core_erlang_has_balanced_delimiters("{'open}"));
        }

        #[test]
        fn parse_bt_parses_class() {
            let module = parse_bt("Object subclass: Foo\n  greet => 42\n");
            assert_eq!(module.classes.len(), 1);
            assert_eq!(module.classes[0].name.name.as_str(), "Foo");
        }

        #[test]
        #[should_panic(expected = "parse_bt: source produced")]
        fn parse_bt_panics_on_invalid_source() {
            parse_bt("Object subclass:");
        }

        #[test]
        fn assert_codegen_contains_passes_on_match() {
            assert_codegen_contains("call 'erlang':'+'(1, 2)", "erlang");
        }

        #[test]
        #[should_panic(expected = "assert_codegen_contains failed")]
        fn assert_codegen_contains_fails_on_mismatch() {
            assert_codegen_contains("hello world", "missing");
        }

        #[test]
        fn make_class_builds_minimal_class() {
            let class = make_class("Counter");
            assert_eq!(class.name.name.as_str(), "Counter");
            assert!(class.superclass.is_none());
            assert!(class.methods.is_empty());
            assert!(class.state.is_empty());
        }

        #[test]
        fn make_actor_class_builds_minimal_actor_class() {
            let class = make_actor_class("CounterActor");
            assert_eq!(class.name.name.as_str(), "CounterActor");
            assert_eq!(
                class
                    .superclass
                    .as_ref()
                    .map(|superclass| superclass.name.as_str()),
                Some("Actor")
            );
            assert_eq!(class.class_kind, crate::ast::ClassKind::Actor);
            assert!(class.methods.is_empty());
            assert!(class.state.is_empty());
        }

        #[test]
        fn make_method_builds_unary_method() {
            let method = make_method("increment");
            assert_eq!(method.selector, MessageSelector::Unary("increment".into()));
            assert!(method.parameters.is_empty());
            assert!(method.body.is_empty());
        }

        #[test]
        fn make_unary_send_builds_message_send() {
            let expr = make_unary_send("obj", "size");
            match &expr {
                Expression::MessageSend {
                    selector,
                    arguments,
                    is_cast,
                    ..
                } => {
                    assert_eq!(*selector, MessageSelector::Unary("size".into()));
                    assert!(arguments.is_empty());
                    assert!(!is_cast);
                }
                other => panic!("expected MessageSend, got {other:?}"),
            }
        }
    }
}

#[cfg(test)]
mod erlang_required_tests {
    use super::test_support::{REQUIRE_ERLANG_VAR, required_by};

    fn env(pairs: &'static [(&'static str, &'static str)]) -> impl Fn(&str) -> Option<String> {
        move |var| {
            pairs
                .iter()
                .find(|(k, _)| *k == var)
                .map(|(_, v)| (*v).to_string())
        }
    }

    #[test]
    fn neither_variable_set_skips() {
        assert!(!required_by(env(&[])));
    }

    #[test]
    fn ci_or_the_explicit_variable_requires_erlang() {
        assert!(required_by(env(&[("CI", "true")])));
        assert!(required_by(env(&[("CI", "1")])));
        assert!(required_by(env(&[(REQUIRE_ERLANG_VAR, "1")])));
    }

    #[test]
    fn empty_zero_and_false_do_not_require_erlang() {
        for off in ["", "0", "false", "FALSE", "  "] {
            let pairs: &'static [(&'static str, &'static str)] =
                Box::leak(Box::new([("CI", off), (REQUIRE_ERLANG_VAR, off)]));
            assert!(!required_by(env(pairs)), "{off:?} must not require Erlang");
        }
    }

    #[test]
    fn the_explicit_variable_wins_over_a_falsy_ci() {
        assert!(required_by(env(&[
            ("CI", "false"),
            (REQUIRE_ERLANG_VAR, "1")
        ])));
    }
}
