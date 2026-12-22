// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `format_source` must not lose or change source (BT-5183).
//!
//! One test per reported loss: symbols the lexer cannot read back, radix and
//! exponent literals rewritten as decimal, mixed line endings in CRLF files,
//! raw multi-line strings re-indented by the per-method fallback, and
//! comments in positions the parser does not attach. Each test reproduces
//! the loss through the public entry point and asserts that the source
//! survives, or (for losses not fixed here) that the safety net refuses
//! the output instead of writing it.

use super::super::round_trip::verify_round_trip;
use super::common::*;

/// `format_source` with the error discarded, so each assertion reads as
/// "this is the text `fmt` writes" (`None`: `fmt` writes nothing).
fn fmt(source: &str) -> Option<String> {
    format_source(source).ok()
}

/// Asserts that `source` is already canonical and survives `fmt` unchanged.
#[track_caller]
fn assert_kept(source: &str) {
    assert_eq!(
        fmt(source).as_deref(),
        Some(source),
        "fmt changed {source:?}"
    );
}

// --- Safety net ---

fn verify(source: &str, formatted: &str) -> Result<(), FormatError> {
    let (module, diags) = crate::source_analysis::parse(lex_with_eof(source));
    assert!(diags.is_empty(), "fixture must parse: {diags:?}");
    verify_round_trip(source, &module, formatted)
}

#[test]
fn safety_net_rejects_a_lost_comment() {
    assert_eq!(
        verify("x := 1 // keep me\n", "x := 1\n"),
        Err(FormatError::CommentsChanged {
            missing: vec!["// keep me".to_string()],
            lines: vec![1],
            added: Vec::new(),
        })
    );
}

#[test]
fn safety_net_rejects_an_added_comment() {
    assert!(matches!(
        verify("x := 1\n", "x := 1 // new\n"),
        Err(FormatError::CommentsChanged { missing, added, .. })
            if missing.is_empty() && added == ["// new"]
    ));
}

#[test]
fn safety_net_rejects_a_respelled_number() {
    assert_eq!(
        verify("x := 16rFF\n", "x := 255\n"),
        Err(FormatError::NumberSpellingChanged {
            missing: vec!["16rFF".to_string()],
            added: vec!["255".to_string()],
        })
    );
}

#[test]
fn safety_net_rejects_a_changed_program() {
    assert!(matches!(
        verify("x := 1 + 2\n", "x := 1 - 2\n"),
        Err(FormatError::AstChanged { .. })
    ));
    assert!(matches!(
        verify("x := #(1, 2)\n", "x := #(2, 1)\n"),
        Err(FormatError::AstChanged { .. })
    ));
}

#[test]
fn safety_net_rejects_output_that_does_not_parse() {
    assert_eq!(
        verify("x := #'café'\n", "x := #café\n"),
        Err(FormatError::OutputDoesNotParse)
    );
}

#[test]
fn safety_net_accepts_layout_only_changes() {
    assert_eq!(verify("x   :=   1   //c\n", "x := 1  // c\n"), Ok(()));
    assert_eq!(
        verify("x := 1\n//   a\ny := 2\n", "x := 1\n// a\ny := 2\n"),
        Ok(())
    );
}

#[test]
fn format_error_messages_say_the_file_was_left_unchanged() {
    let err = FormatError::CommentsChanged {
        missing: vec!["// a".to_string(), "// b".to_string()],
        lines: vec![3],
        added: Vec::new(),
    };
    let text = err.to_string();
    assert!(text.contains("left unchanged"), "{text}");
    assert!(text.contains("// a on line 3 and 1 more"), "{text}");
}

// --- Symbols ---

#[test]
fn symbol_outside_the_lexers_ascii_identifiers_stays_quoted() {
    // The lexer's bare symbols are ASCII-only: `#café` does not re-lex.
    assert_kept("x := #'café'\n");
    assert_kept("x := #'ñ'\n");
    assert_kept("x := #'a::b'\n");
    assert_kept("x := #'a:='\n");
    assert_kept("x := #'1abc'\n");
}

#[test]
fn quoted_symbol_quotes_are_re_escaped() {
    assert_kept("x := #'it''s'\n");
    assert_kept("x := #''''\n");
}

#[test]
fn identifier_and_keyword_symbols_print_bare() {
    assert_eq!(fmt("x := #'foo'\n").as_deref(), Some("x := #foo\n"));
    assert_eq!(fmt("x := #'at:put:'\n").as_deref(), Some("x := #at:put:\n"));
    // The lexer reads `#a:b` back as the one symbol `a:b`.
    assert_eq!(fmt("x := #'a:b'\n").as_deref(), Some("x := #a:b\n"));
    assert_kept("x := #'+'\n");
}

#[test]
fn binary_selector_symbols_keep_their_spelling() {
    // BT-5781: a binary-selector symbol is written bare or quoted, and fmt
    // keeps whichever the source used.
    assert_kept("x := #+\n");
    assert_kept("x := #<=\n");
    assert_kept("x := #'<='\n");
    assert_kept("x := #(#foo:bar:, #'a b', #+)\n");
    assert_kept("x := #(#'+', #'-', #>=)\n");
    assert_kept("x := {#'+', #-}\n");
    assert_kept("x := #[#'*', #/]\n");
    assert_kept("x := #{#a => #'+', #b => #-}\n");
    assert_kept("x := y match: [\n  #+ -> 1;\n  #'-' -> 2;\n  _ -> 3\n]\n");
    assert_kept("x match: [\n  #{?#op => o = #+} -> o;\n  _ -> 0\n]\n");
    assert_kept("x := y foo: #+; bar: #-\n");
    assert_kept("x := #+ + #-\ny := #*\n");
}

#[test]
fn bare_binary_symbol_before_a_comma_is_quoted() {
    // BT-5781: `#+,` lexes as the one symbol `+,`, so a bare binary
    // symbol written before a `,` (necessarily with a space) prints quoted.
    assert_eq!(
        fmt("x := #(#+ , #- , #*)\n").as_deref(),
        Some("x := #(#'+', #'-', #*)\n")
    );
    assert_eq!(fmt("x := {#+ , 1}\n").as_deref(), Some("x := {#'+', 1}\n"));
    assert_eq!(
        fmt("x := #[#+ , 1]\n").as_deref(),
        Some("x := #[#'+', 1]\n")
    );
    assert_eq!(
        fmt("x := #{#a => #+ , #b => #-}\n").as_deref(),
        Some("x := #{#a => #'+', #b => #-}\n")
    );
    assert_eq!(
        fmt("x := y match: [{#+ , z} -> 1; #(#+ , z) -> 2; #[#+ , ...r] -> 3; _ -> 4]\n")
            .as_deref(),
        Some(
            "x := y match: [\n  {#'+', z} -> 1;\n  #(#'+', z) -> 2;\n  #[#'+', ...r] -> 3;\n  _ -> 4\n]\n"
        )
    );
    assert_eq!(
        fmt("x match: [#{#a => #+ , ?#b => q = #- , #c => r} -> 1; _ -> 0]\n").as_deref(),
        Some("x match: [\n  #{#a => #'+', ?#b => q = #'-', #c => r} -> 1;\n  _ -> 0\n]\n")
    );
    // A bare symbol that ends a larger element is the token before the `,`.
    assert_eq!(
        fmt("x := #(#a -> #+ , #b -> #-)\n").as_deref(),
        Some("x := #(#a -> #'+', #b -> #-)\n")
    );
    // The last operand of a `++` chain is a fill part of its own.
    assert_eq!(
        fmt("x := {y ++ #+ , 1}\n").as_deref(),
        Some("x := {y ++ #'+', 1}\n")
    );
    assert_eq!(
        fmt("x := {y foo: #+ , 1}\n").as_deref(),
        Some("x := {y foo: #'+', 1}\n")
    );
    assert_eq!(
        fmt("x := #{#a => y -> #+ , #b => 1}\n").as_deref(),
        Some("x := #{#a => y -> #'+', #b => 1}\n")
    );
    assert_eq!(
        fmt("x match: [{Point x: #+ , z} -> 1; _ -> 0]\n").as_deref(),
        Some("x match: [\n  {Point x: #'+', z} -> 1;\n  _ -> 0\n]\n")
    );
    // A bare name ending in `\` always prints quoted: in an interpolation
    // `#\}` would read as the escape `\}`, at any depth.
    assert_eq!(
        fmt("x := \"a{#\\ }b\"\n").as_deref(),
        Some("x := \"a{#'\\'}b\"\n")
    );
    assert_eq!(
        fmt("x := \"a{y foo: {1, #\\ }}b\"\n").as_deref(),
        Some("x := \"a{y foo: {1, #'\\'}}b\"\n")
    );
    assert_eq!(fmt("x := #\\\n").as_deref(), Some("x := #'\\'\n"));
    assert_kept("x := \"a{#+}b\"\n");
    assert_eq!(
        fmt("x := #(#+ , // why\n  1)\n").as_deref(),
        Some("x := #(\n  #'+',  // why\n  1\n)\n")
    );
}

#[test]
fn symbol_display_matches_the_lexer() {
    // `unparse_literal_display` feeds doc comments and hover: same rules.
    assert_eq!(
        unparse_literal_display(&Literal::Symbol("it's".into())),
        "#'it''s'"
    );
    assert_eq!(
        unparse_literal_display(&Literal::Symbol("café".into())),
        "#'café'"
    );
}

// --- Number spellings ---

#[test]
fn radix_integers_keep_their_spelling() {
    assert_kept("x := 16rFF\n");
    assert_kept("x := 2r1010\n");
    assert_kept("x := 36rZZ\n");
    assert_kept("x := 16rff\n");
}

#[test]
fn float_exponents_keep_their_spelling() {
    assert_kept("x := 1e10\n");
    assert_kept("x := 2.5e-3\n");
    assert_kept("x := 1.50\n");
    assert_kept("x := -1.5e3\n");
}

#[test]
fn map_pattern_defaults_keep_their_spelling() {
    // BT-5726: the default was respelled (`16r50` became `80`), so the
    // safety net refused the output and `fmt` failed on a valid file.
    assert_kept("x match: [\n  #{?#port => port = 16r50} -> port;\n  _ -> 0\n]\n");
    assert_kept("x match: [\n  #{?#a => a = 1.50, ?#b => b = 1e3} -> a;\n  _ -> 0\n]\n");
    assert_kept("x match: [\n  #{?#a => a = -16r50} -> a;\n  _ -> 0\n]\n");
}

/// Every place in the AST that stores a number the source spells, each with
/// sources writing a number there in a non-canonical spelling.
/// [`every_ast_number_position_is_covered`] reads the AST type definitions
/// and fails when a field or variant holding a `Literal` or a number has no
/// row here (or in [`NOT_SOURCE_NUMBERS`]), so a new position cannot be
/// added without a fidelity sample (BT-5726).
const NUMBER_POSITIONS: &[(&str, &[&str])] = &[
    (
        "Expression::Literal",
        &[
            "x := 16rFF + 1e3\n",
            "x foo: 16rFF bar: 2r1\n",
            "x := #(16rFF, 1e3, -1.5e3)\n",
            "x := #[16rFF, 1e3]\n",
            "x := {16rFF, 1e3}\n",
            "x := #{#a => 16rFF}\n",
            "x := <<16rFF:8, 1e3/float>>\n",
        ],
    ),
    (
        "Pattern::Literal",
        &[
            "x match: [\n  16rFF -> 1;\n  -1e3 -> 2;\n  _ -> 0\n]\n",
            "x match: [\n  {16rFF, 1.50} -> 1;\n  _ -> 0\n]\n",
            "x match: [\n  <<16rFF:8>> -> 1;\n  _ -> 0\n]\n",
        ],
    ),
    (
        "MapPatternDefault::Literal",
        &["x match: [\n  #{?#port => port = 16r50} -> port;\n  _ -> 0\n]\n"],
    ),
    ("BinarySegment::unit", &["x := <<y:2/unit:16r8>>\n"]),
    (
        "ShapeVersionDeclaration::version",
        &["Object subclass: Foo\n  shapeVersion: 16r2\n\n  bar => 1\n"],
    ),
];

/// AST members the scan finds that hold no source-spelled number of their
/// own, with the reason.
const NOT_SOURCE_NUMBERS: &[(&str, &str)] = &[
    (
        "Literal::Integer",
        "the number itself; its positions are listed",
    ),
    (
        "Literal::Float",
        "the number itself; its positions are listed",
    ),
    (
        "Literal::List",
        "the parser builds one only for the empty `#()` map-pattern default",
    ),
    (
        "ConstantValue::Integer",
        "derived from a `Literal`, never printed",
    ),
    (
        "ConstantValue::Float",
        "derived from a `Literal`, never printed",
    ),
    ("BlockId", "a compiler-assigned id"),
    ("LiteralComments::literals", "a span-keyed side table"),
    ("LiteralComments::spellings", "a span-keyed side table"),
    ("LiteralComments::gaps", "a span-keyed side table"),
    ("PipelineSends::sends", "a span-keyed side table"),
];

/// The AST type definitions, read as text.
const AST_SOURCES: &[(&str, &str)] = &[
    (
        "builder_cascade.rs",
        include_str!("../../ast/builder_cascade.rs"),
    ),
    ("class.rs", include_str!("../../ast/class.rs")),
    ("expression.rs", include_str!("../../ast/expression.rs")),
    (
        "literal_comments.rs",
        include_str!("../../ast/literal_comments.rs"),
    ),
    ("method.rs", include_str!("../../ast/method.rs")),
    ("mod.rs", include_str!("../../ast/mod.rs")),
    ("pattern.rs", include_str!("../../ast/pattern.rs")),
    ("pipeline.rs", include_str!("../../ast/pipeline.rs")),
    ("span_table.rs", include_str!("../../ast/span_table.rs")),
    ("visitor.rs", include_str!("../../ast/visitor.rs")),
    ("well_known.rs", include_str!("../../ast/well_known.rs")),
    ("normalize.rs", include_str!("../../ast/normalize.rs")),
];

/// `true` if the type text `ty` names `Literal` or a primitive number type.
fn holds_number(ty: &str) -> bool {
    ty.split(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
        .any(|word| {
            matches!(
                word,
                "Literal"
                    | "i8"
                    | "i16"
                    | "i32"
                    | "i64"
                    | "i128"
                    | "u8"
                    | "u16"
                    | "u32"
                    | "u64"
                    | "u128"
                    | "usize"
                    | "isize"
                    | "f32"
                    | "f64"
            )
        })
}

/// `Owner::member` for every line of a top-level struct or enum in
/// `source` whose text holds a number type (see [`holds_number`]). An item
/// starts at its column-0 `struct` / `enum` line and ends at the next
/// column-0 `}`. The declaration line itself reports `Owner` (a tuple
/// struct, `pub struct BlockId(u64);`, or a one-line braced item); a body
/// line reports `Owner::name` with `name` its first word (the field, or the
/// variant of `Variant(i64),` and `Variant { n: i64 },`; a field of a
/// multi-line struct variant reports as `Enum::field`). Line-based on
/// purpose: any body line naming a number type is reported, whatever its
/// shape, so a new position cannot slip past a parser that misreads it.
fn number_members(source: &str) -> Vec<String> {
    const ITEM_PREFIXES: &[&str] = &[
        "pub struct ",
        "pub enum ",
        "pub(crate) struct ",
        "pub(crate) enum ",
        "pub(super) struct ",
        "pub(super) enum ",
        "struct ",
        "enum ",
    ];
    fn first_word(s: &str) -> &str {
        let end = s
            .find(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
            .unwrap_or(s.len());
        &s[..end]
    }
    let mut out = Vec::new();
    let mut owner: Option<&str> = None;
    for line in source.lines() {
        if let Some(decl) = ITEM_PREFIXES.iter().find_map(|p| line.strip_prefix(p)) {
            let name = first_word(decl);
            if holds_number(&decl[name.len()..]) {
                out.push(name.to_string());
            }
            // An item whose body continues on later lines.
            owner = (!decl.trim_end().ends_with(';') && !decl.trim_end().ends_with('}'))
                .then_some(name);
            continue;
        }
        if line.starts_with('}') {
            owner = None;
            continue;
        }
        let Some(owner) = owner else { continue };
        let trimmed = line.trim_start();
        if trimmed.starts_with("//") || trimmed.starts_with('#') {
            continue;
        }
        let member = ["pub ", "pub(crate) ", "pub(super) "]
            .iter()
            .find_map(|p| trimmed.strip_prefix(p))
            .unwrap_or(trimmed);
        let name = first_word(member);
        // The member's own name (the `Literal` of `StringSegment::Literal`)
        // is not its type.
        if !holds_number(&member[name.len()..]) {
            continue;
        }
        assert!(
            !name.is_empty(),
            "cannot name the member on {line:?} of {owner}"
        );
        out.push(format!("{owner}::{name}"));
    }
    out
}

#[test]
fn number_member_scan_sees_every_declaration_shape() {
    let source = "pub enum E {\n    Radix { base: u32, digits: EcoString },\n    Lit(Literal, Span),\n    \
                  Text(EcoString),\n    Shape {\n        width: usize,\n    },\n}\n\
                  pub struct One { pub n: u32 }\n\
                  pub struct Id<T>(u64, PhantomData<T>);\n\
                  pub struct S {\n    pub(crate) count: Option<i64>,\n    name: EcoString,\n}\n";
    assert_eq!(
        number_members(source),
        ["E::Radix", "E::Lit", "E::width", "One", "Id", "S::count"]
    );
}

#[test]
fn every_ast_number_position_is_covered() {
    let ast_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("src/ast");
    let mut on_disk: Vec<String> = std::fs::read_dir(&ast_dir)
        .expect("read src/ast")
        .filter_map(|entry| entry.ok()?.file_name().into_string().ok())
        .filter(|name| {
            std::path::Path::new(name)
                .extension()
                .is_some_and(|ext| ext == "rs")
        })
        .collect();
    on_disk.sort();
    let subdirectories: Vec<_> = std::fs::read_dir(&ast_dir)
        .expect("read src/ast")
        .filter_map(|entry| entry.ok().filter(|e| e.path().is_dir()))
        .map(|entry| entry.file_name())
        .collect();
    assert!(
        subdirectories.is_empty(),
        "the scan reads only src/ast/*.rs; list the files of {subdirectories:?} too"
    );
    let mut scanned: Vec<String> = AST_SOURCES
        .iter()
        .map(|(name, _)| (*name).to_string())
        .collect();
    scanned.sort();
    assert_eq!(
        scanned, on_disk,
        "AST_SOURCES must list every file in src/ast"
    );
    let mut found: Vec<String> = AST_SOURCES
        .iter()
        .flat_map(|(_, source)| number_members(source))
        .collect();
    found.sort();
    found.dedup();
    let listed: Vec<&str> = NUMBER_POSITIONS
        .iter()
        .map(|(position, _)| *position)
        .chain(NOT_SOURCE_NUMBERS.iter().map(|(member, _)| *member))
        .collect();
    let missing: Vec<&String> = found
        .iter()
        .filter(|member| !listed.contains(&member.as_str()))
        .collect();
    assert!(
        missing.is_empty(),
        "AST members holding a number with no fidelity sample: {missing:?}; \
         add a row to NUMBER_POSITIONS (or NOT_SOURCE_NUMBERS with a reason)"
    );
    let stale: Vec<&&str> = listed
        .iter()
        .filter(|member| !found.iter().any(|f| f == *member))
        .collect();
    assert!(stale.is_empty(), "rows naming no AST member: {stale:?}");
}

#[test]
fn number_spellings_survive_in_every_ast_position() {
    for (position, samples) in NUMBER_POSITIONS {
        assert!(!samples.is_empty(), "{position} has no sample");
        for sample in *samples {
            assert_eq!(
                fmt(sample).as_deref(),
                Some(*sample),
                "fmt changed the number spelling at {position}"
            );
        }
    }
}

#[test]
fn negated_pattern_numbers_keep_their_spelling() {
    assert_kept("x match: [\n  16rFF -> 1;\n  1e3 -> 2;\n  _ -> 0\n]\n");
    // `-16rFF` is one literal (BT-5182), so a negated radix joins its `-`
    // like any other negated number.
    assert_kept("x match: [\n  -16rFF -> 1;\n  _ -> 0\n]\n");
    assert_eq!(
        fmt("x match: [- 16rFF -> 1; _ -> 0]\n").as_deref(),
        Some("x match: [\n  -16rFF -> 1;\n  _ -> 0\n]\n")
    );
    assert_kept("x := <<-16rFF:8>>\n");
    assert_eq!(
        fmt("x := <<- 16rFF:8>>\n").as_deref(),
        Some("x := <<-16rFF:8>>\n")
    );
    assert_eq!(
        fmt("x match: [- 5 -> 1; - 1e3 -> 2; _ -> 0]\n").as_deref(),
        Some("x match: [\n  -5 -> 1;\n  -1e3 -> 2;\n  _ -> 0\n]\n")
    );
}

#[test]
fn big_integer_numbers_keep_their_spelling() {
    // BT-5182: literals past `i64` are `Literal::BigInteger`; their radix
    // spelling survives like any other number's.
    assert_kept("x := 16rFFFFFFFFFFFFFFFFFF\n");
    assert_kept("x := -36rZZZZZZZZZZZZZZZZ + 100000000000000000000\n");
    assert_kept("x match: [\n  -16rFFFFFFFFFFFFFFFFFF -> 1;\n  _ -> 0\n]\n");
}

#[test]
fn binary_unit_keeps_its_spelling() {
    assert_kept("x := <<y:2/unit:16r8>>\n");
    assert_kept("x := <<y:16r2/integer-unit:2r1000>>\n");
    assert_kept("x match: [\n  <<a:2/unit:16r8>> -> a;\n  _ -> 0\n]\n");
}

#[test]
fn shape_version_keeps_its_spelling() {
    assert_kept("Object subclass: Foo\n  shapeVersion: 16r2\n\n  bar => 1\n");
}

#[test]
fn method_source_keeps_number_spellings() {
    // `unparse_method` builds `CompiledMethod.source` and the live-edit
    // stored source: it must not respell either.
    let module = parse_source("Object subclass: Foo\n  bar => 16rFF + 1e3\n");
    let method = &module.classes[0].methods[0];
    assert_eq!(unparse_method(method), "bar => 16rFF + 1e3");
}

// --- Line endings ---

#[test]
fn crlf_file_keeps_crlf_line_endings() {
    let source = "// head\r\nx := 1  // c\r\n\r\ny := \"a\r\nb\"\r\n";
    let out = fmt(source).expect("CRLF source formats");
    assert!(
        !out.replace("\r\n", "").contains('\n'),
        "mixed line endings: {out:?}"
    );
    assert!(!out.replace("\r\n", "").contains('\r'), "stray CR: {out:?}");
    assert_eq!(out, "// head\r\nx := 1  // c\r\n\r\ny := \"a\\r\\nb\"\r\n");
    assert_eq!(fmt(&out).as_deref(), Some(out.as_str()), "not idempotent");
}

#[test]
fn line_break_inside_a_quoted_symbol_is_part_of_its_value() {
    // The symbol's raw line break is its value, not layout: it is kept as
    // written whatever the file's line endings are.
    assert_kept("x := #'a\r\nb'\n");
    assert_kept("x := #'a\nb'\r\ny := 1\r\n");
}

#[test]
fn lf_file_keeps_lf_line_endings() {
    let out = fmt("x := 1  // c\ny := 2\n").expect("formats");
    assert!(!out.contains('\r'), "{out:?}");
}

// --- Byte order mark ---

/// BT-5788: a UTF-8 BOM is kept, like CRLF line endings, so formatting
/// never changes a file's leading bytes without saying so.
#[test]
fn bom_is_kept() {
    assert_kept("\u{FEFF}x := 1\n");
    assert_kept("\u{FEFF}// head\r\nObject subclass: Foo\r\n\r\n  bar => 1\r\n");
    assert_eq!(
        fmt("\u{FEFF}x:=1").as_deref(),
        Some("\u{FEFF}x := 1\n"),
        "the rest of the file is still formatted"
    );
    assert_eq!(
        fmt("\u{FEFF}").as_deref(),
        Some("\u{FEFF}"),
        "a BOM-only file"
    );
}

#[test]
fn no_bom_is_added() {
    assert!(!fmt("x := 1\n").expect("formats").starts_with('\u{FEFF}'));
}

// --- Per-method re-indent fallback ---

#[test]
fn reindent_fallback_leaves_raw_multi_line_strings_alone() {
    // Does not parse as a method (unclosed paren), so the fallback shift
    // runs. The string's continuation lines are part of its value.
    let source = "foo =>\n  x := \"line one\n    line two\n  line three\"\n  (\n";
    let out = reindent_method_source("    ", source);
    assert!(
        out.contains("\"line one\n    line two\n  line three\""),
        "string value changed: {out:?}"
    );
}

#[test]
fn reindent_fallback_still_indents_code_after_an_unterminated_string() {
    // A half-edited body: the stray `"` lexes as an error token running to
    // the end, but the lines after it are still code.
    let source = "foo =>\n  x := \"abc\n  y bar\n  z baz";
    assert_eq!(
        reindent_method_source("  ", source),
        "  foo =>\n    x := \"abc\n    y bar\n    z baz"
    );
}

#[test]
fn reindent_fallback_treats_crlf_blank_lines_as_blank() {
    let source = "foo =>\r\n  1\r\n\r\n  (\r\n";
    let out = reindent_method_source("  ", source);
    assert_eq!(out, "  foo =>\r\n    1\r\n\r\n    (\r\n");
}

// --- Comments between an expression's tokens ---
//
// Each of these positions lost its comment before BT-5183: the parser read
// comments only at statement, pipeline, match-arm and literal-item
// positions. Each must now come back where it was written, and the output
// must be canonical (formatting it again changes nothing).

/// Asserts `fmt(source) == expected` and that `expected` is canonical.
#[track_caller]
fn assert_formats_to(source: &str, expected: &str) {
    assert_eq!(fmt(source).as_deref(), Some(expected), "fmt of {source:?}");
    assert_kept(expected);
}

#[test]
fn comment_between_keyword_parts_is_kept() {
    assert_formats_to("x foo: 1 // c\n  bar: 2\n", "x\n  foo: 1  // c\n  bar: 2\n");
    assert_formats_to(
        "x foo: 1\n  // own line\n  bar: 2\n",
        "x\n  foo: 1\n  // own line\n  bar: 2\n",
    );
    assert_formats_to("x // r\n  foo: 1\n", "x  // r\n  foo: 1\n");
    assert_formats_to(
        "Object subclass: Foo\n  bar => x foo: 1 // c\n    bar: 2\n",
        "Object subclass: Foo\n\n  bar =>\n    x\n      foo: 1  // c\n      bar: 2\n",
    );
    assert_kept("x := y\n  |> foo: 1  // c\n     bar: 2\n");
}

#[test]
fn comment_around_a_cascade_semicolon_is_kept() {
    assert_formats_to("x foo; // c\n  bar\n", "x foo;  // c\n  bar\n");
    assert_formats_to("x foo // before\n  ; bar\n", "x foo;  // before\n  bar\n");
    assert_formats_to("x foo; bar; // c\n  baz\n", "x foo;\n  bar;  // c\n  baz\n");
    assert_formats_to(
        "x foo; at: 1 // c\n  put: 2\n",
        "x foo; at: 1  // c\n  put: 2\n",
    );
}

#[test]
fn comment_inside_parentheses_is_kept() {
    assert_formats_to("x := (1 // c\n  + 2)\n", "x := (1  // c\n  + 2\n)\n");
    assert_formats_to("x := ( // open\n  1 + 2)\n", "x := (  // open\n 1 + 2)\n");
    // The `)` after a close comment goes back to the enclosing indentation.
    assert_formats_to("x := (1 + 2 // close\n)\n", "x := (1 + 2  // close\n)\n");
    assert_formats_to(
        "x := 1 + // after op\n  2\n",
        "x := 1  // after op\n  + 2\n",
    );
}

#[test]
fn comment_between_block_parameters_and_bar_is_kept() {
    assert_formats_to("x := [:a // c\n  | a]\n", "x := [:a  // c\n  |\n  a\n]\n");
}

#[test]
fn own_line_comment_before_block_close_is_kept() {
    assert_formats_to("x := [:a | a\n  // c\n]\n", "x := [:a |\n  a\n  // c\n]\n");
    assert_formats_to(
        "Object subclass: Foo\n  bar => [:a | a\n    // c\n  ]\n",
        "Object subclass: Foo\n\n  bar =>\n    [:a |\n      a\n      // c\n    ]\n",
    );
    assert_formats_to("x := [ // c\n]\n", "x := [  // c\n]\n");
}

#[test]
fn comment_after_block_opener_is_kept() {
    assert_formats_to("x := [ // c\n  a]\n", "x := [  // c\n  a\n]\n");
    assert_formats_to("x := [:a | // c\n  a]\n", "x := [:a |  // c\n  a\n]\n");
}

#[test]
fn trailing_doc_comment_after_code_is_kept() {
    assert_formats_to("x := 1 /// d\n", "x := 1  /// d\n");
}

#[test]
fn comment_after_assignment_or_return_is_kept() {
    assert_formats_to("x := // c\n  1\n", "x :=  // c\n  1\n");
    assert_formats_to("^ // c\n  1\n", "^  // c\n  1\n");
}

#[test]
fn gap_comments_survive_per_method_source() {
    // `unparse_method` (CompiledMethod.source, live edits) reads the same
    // per-method table.
    let module = parse_source("Object subclass: Foo\n  bar => x foo: 1 // c\n    bar: 2\n");
    let method = &module.classes[0].methods[0];
    assert_eq!(
        unparse_method(method),
        "bar =>\n  x\n    foo: 1  // c\n    bar: 2"
    );
}

#[test]
fn line_comments_on_both_sides_of_an_operator_stay_on_their_own_lines() {
    // Two `//` comments must never be joined onto one line.
    assert_formats_to(
        "x := 1 // a\n  + // b\n  2\n",
        "x := 1  // a\n  // b\n  + 2\n",
    );
    assert_formats_to(
        "x foo // a\n  ; // b\n  bar\n",
        "x foo;  // a\n  // b\n  bar\n",
    );
}

#[test]
fn trailing_doc_comment_in_a_one_statement_block_does_not_swallow_the_bracket() {
    assert_formats_to("x := [:a | a /// d\n]\n", "x := [:a |\n  a  /// d\n]\n");
    assert_formats_to(
        "x foo: [a /// d\n] bar: 1\n",
        "x\n  foo: [\n    a  /// d\n  ]\n  bar: 1\n",
    );
}

#[test]
fn comment_around_a_concatenation_is_kept() {
    assert_formats_to(
        "x := \"a\" ++ // c\n  \"b\" ++ \"c\"\n",
        "x := \"a\"  // c\n  ++ \"b\"\n  ++ \"c\"\n",
    );
    assert_formats_to(
        "x := \"a\" // c\n  ++ \"b\"\n",
        "x := \"a\"  // c\n  ++ \"b\"\n",
    );
}

#[test]
fn comment_around_a_binary_cascade_message_is_kept() {
    assert_formats_to("x foo; + // c\n  2\n", "x foo; +  // c\n  2\n");
    // A comment after the `;` belongs to the cascade gap only; reading it
    // again at the operator would print it twice.
    assert_formats_to("x foo; // c\n  + 2\n", "x foo;  // c\n  + 2\n");
    assert_formats_to("x foo // c\n  ; + 2\n", "x foo;  // c\n  + 2\n");
}

#[test]
fn comment_after_destructure_or_state_default_is_kept() {
    assert_formats_to("{a, b} := // c\n  foo\n", "{a, b} :=  // c\n  foo\n");
    assert_formats_to("#[a, b] := // c\n  foo\n", "#[a, b] :=  // c\n  foo\n");
    assert_formats_to(
        "#{#k => v} := // c\n  foo\n",
        "#{#k => v} :=  // c\n  foo\n",
    );
    assert_formats_to(
        "Object subclass: Foo\n  state: x = // c\n    1\n",
        "Object subclass: Foo\n  state: x =  // c\n    1\n",
    );
}

#[test]
fn comment_between_keyword_and_argument_is_kept() {
    assert_formats_to("x foo: // c\n  1\n", "x\n  foo:  // c\n    1\n");
    assert_formats_to(
        "x foo: 1 bar: // c\n  2\n",
        "x\n  foo: 1\n  bar:  // c\n    2\n",
    );
    assert_formats_to(
        "x foo; at: // c\n  1 put: 2\n",
        "x foo; at:  // c\n  1 put: 2\n",
    );
}

#[test]
fn comments_around_match_arms_are_kept() {
    assert_formats_to(
        "y := x // c\n  match: [1 -> 2]\n",
        "y := x  // c\n  match: [\n    1 -> 2\n  ]\n",
    );
    assert_formats_to(
        "x match: [1 -> 2 /// d\n ; _ -> 3]\n",
        "x match: [\n  1 -> 2;  /// d\n  _ -> 3\n]\n",
    );
    assert_formats_to(
        "x match: [\n  1 -> 2  // d\n  _ -> 3  // e\n  // f\n]\n",
        "x match: [\n  1 -> 2;  // d\n  _ -> 3  // e\n  // f\n]\n",
    );
    assert_formats_to(
        "x match: [1 -> 2 // d\n]\n",
        "x match: [\n  1 -> 2  // d\n]\n",
    );
}

#[test]
fn value_after_a_gap_comment_indents_its_own_continuation_lines() {
    assert_formats_to(
        "^ // c\n  x foo: 1 // d\n    bar: 2\n",
        "^  // c\n  x\n    foo: 1  // d\n    bar: 2\n",
    );
}

#[test]
fn blank_line_before_a_gap_comment_is_kept() {
    assert_formats_to(
        "x := [:a | a\n\n  // c\n]\n",
        "x := [:a |\n  a\n\n  // c\n]\n",
    );
}

#[test]
fn comment_in_an_empty_block_has_no_stray_spaces() {
    assert_formats_to("x := [:a | // c\n]\n", "x := [:a |  // c\n]\n");
}

#[test]
fn comment_before_a_block_parameter_is_kept() {
    assert_formats_to(
        "x := [:a // c\n  :b | a]\n",
        "x := [:a  // c\n  :b |\n  a\n]\n",
    );
    assert_formats_to("x := [ // c\n  :a | a]\n", "x := [  // c\n  :a |\n  a\n]\n");
}

#[test]
fn comment_before_the_next_statement_is_not_taken_by_a_missing_argument() {
    // `bar:` has no argument: the `at:` on the next line cannot be one. The
    // comment before it leads that next statement and must not also be
    // filed as `bar:`'s argument gap.
    let source = "object foo: 1 bar:\n\n// next\nat: 42\n";
    let module = parse_source(source);
    let anchor = u32::try_from(source.find("at:").expect("at:")).expect("offset");
    assert_eq!(
        module
            .literal_comments
            .gap(anchor, crate::ast::GapSlot::AfterKeyword),
        None
    );
}

// --- Comment prefixes (BT-5726) ---

#[test]
fn comment_prefix_is_kept_exactly() {
    // `//// banner` printed as `// // banner`, and the safety net
    // normalised both to the same text.
    assert_kept("//// banner\nx := 1\n");
    assert_kept("//! note\nx := 1\n");
    assert_kept("//-----\nx := 1  //---- trailing\n");
    assert_kept("x := 1\n\n//// banner\n");
    assert_kept("Object subclass: Foo\n\n  //// section\n  bar => 1  //-- why\n");
}

#[test]
fn space_after_comment_marker_is_still_normalised() {
    // A letter right after `//` still gets the canonical space.
    assert_eq!(
        fmt("//note\nx := 1\n").as_deref(),
        Some("// note\nx := 1\n")
    );
    // `//=>` is still repaired to the assertion spelling test runners read.
    assert_eq!(
        fmt("x := 1\n//=> 1\n").as_deref(),
        Some("x := 1\n// => 1\n")
    );
}

#[test]
fn safety_net_rejects_a_changed_comment_prefix() {
    assert!(matches!(
        verify("//// banner\nx := 1\n", "// // banner\nx := 1\n"),
        Err(FormatError::CommentsChanged { .. })
    ));
    assert!(matches!(
        verify("// !x\nx := 1\n", "//!x\nx := 1\n"),
        Err(FormatError::CommentsChanged { .. })
    ));
}
