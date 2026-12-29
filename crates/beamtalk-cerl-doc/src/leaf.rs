// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Typed Core Erlang leaf constructors (ADR 0089 Phase 1).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Historically the open `Document::String(arbitrary_string)` leaf let any
//! author stuff an unquoted atom, a misformatted variable name, or a
//! hand-rendered `format!()` fragment into a leaf and the compiler accepted
//! it. This module replaces that open leaf with
//! a small set of *typed* leaf constructors — "what kind of leaf is this?" —
//! that do the Core Erlang punctuation and escaping for you.
//!
//! Each helper returns a `Document<'static>` directly: typed leaves live inside
//! the existing [`Document`] pretty-printer rather than building a separate
//! Core Erlang AST. After ADR 0089 Phase 3 (the flag-day removal), the public
//! `Document::String` / `Document::Eco` variants no longer exist; these helpers
//! are the only sanctioned way to introduce a runtime-derived leaf, wrapping
//! the crate-internal [`Document::Owned`] backing variant.
//!
//! # Helper map
//!
//! | Helper           | Renders                    | Replaces call sites that build…           |
//! |------------------|----------------------------|-------------------------------------------|
//! | [`atom`]         | `'escaped_name'`           | `docvec!["'", Document::String(a), "'"]`  |
//! | [`var`]          | `VarName`                  | `Document::String(var_name)`              |
//! | [`string_lit`]   | `"escaped string"`         | `docvec!["\"", Document::String(e), "\""]`|
//! | [`int_lit`]      | `42`                       | `Document::String(n.to_string())`         |
//! | [`float_lit`]    | `3.14` / `5.0`             | the `Literal::Float` arm of codegen       |
//! | [`bigint_lit`]   | `26729` (any width)        | the folded string value of a binary segment |
//! | [`fname`]        | `'escaped_name'/arity`     | `docvec!["'", Document::String(f), "'/", …]` |
//! | [`binary_lit`]   | `#{#<…>(…), …}#`            | `Document::String(Self::binary_string_literal(s))` |
//! | [`embedded_text`] | `call 'erlang':'list_to_binary'("…")` | [`binary_lit`] of a source, doc or signature |
//! | [`expression_binary_lit`] | [`embedded_text`] (`#{}#` when empty) | [`binary_lit`] of user text in an expression |
//! | [`annotated`]    | `( Expr -\| [Line, {'file', F}] )` | hand-rolled `-\|` annotation docvecs |

use crate::Document;
use crate::binary::{binary_byte_segments, binary_string_literal, byte_segments};
use crate::docvec;
use crate::escape::{escape_atom_chars, escape_core_erlang_bytes, escape_core_erlang_string};

/// `'escaped_name'` — a quoted Core Erlang atom.
///
/// The atom name is escaped via
/// [`escape_atom_chars`]
/// (apostrophes and backslashes), then wrapped in single quotes — the
/// atom-quote punctuation that a hand-rolled leaf could otherwise get wrong.
///
/// Replaces hand-rolled `docvec!["'", Document::String(name), "'"]` call sites
/// — symbol literals, class/selector atoms, `maps:put` keys, logger metadata
/// keys, and module/function atoms throughout codegen.
///
/// ```text
/// atom("foo")  => 'foo'
/// atom("it's") => 'it\'s'
/// ```
#[must_use]
pub fn atom(name: impl Into<String>) -> Document<'static> {
    let escaped = escape_atom_chars(&name.into());
    docvec!["'", Document::Owned(escaped), "'"]
}

/// `VarName` — a bare Core Erlang variable name.
///
/// No escaping is applied: Core Erlang variable names are unquoted identifiers
/// that codegen already produces in valid form (capitalised, mangled). The
/// typed `var()` helper makes the intent explicit so authors no longer reach
/// for `Document::String(...)` directly for variables.
///
/// Replaces `Document::String(var_name)` call sites — `let`-bound temporaries,
/// threaded state variables, and function parameters.
///
/// ```text
/// var("State")   => State
/// var("Packed1") => Packed1
/// ```
#[must_use]
pub fn var(name: impl Into<String>) -> Document<'static> {
    Document::Owned(name.into())
}

/// `"escaped string"` — a Core Erlang double-quoted string literal.
///
/// The contents are escaped via `escape::escape_core_erlang_string`
/// (backslashes and double quotes), then wrapped in double quotes.
///
/// Replaces hand-rolled `docvec!["\"", Document::String(escaped), "\""]` call
/// sites — `'file'` module attributes and other quoted-string fragments. Note
/// this is the Core Erlang *char-list* string syntax; for Beamtalk `String`
/// values (binaries) use [`binary_lit`].
///
/// ```text
/// string_lit("hello")       => "hello"
/// string_lit("hello\"world") => "hello\"world"
/// ```
#[must_use]
pub fn string_lit(s: impl AsRef<str>) -> Document<'static> {
    let escaped = escape_core_erlang_string(s.as_ref());
    docvec!["\"", Document::Owned(escaped), "\""]
}

/// `42` — a Core Erlang integer literal.
///
/// Replaces `Document::String(n.to_string())` call sites — the
/// `Literal::Integer` and `Literal::Character` arms of expression codegen and
/// any inline integer (arities are handled by [`fname`]).
///
/// ```text
/// int_lit(42)  => 42
/// int_lit(-7)  => -7
/// ```
#[must_use]
pub fn int_lit(i: i64) -> Document<'static> {
    Document::Owned(i.to_string())
}

/// `100000000000000000000` — a Core Erlang integer literal too large for
/// `i64` (a BEAM bignum, BT-5182).
///
/// `digits` is the canonical decimal spelling the parser stores in
/// `Literal::BigInteger`: an optional `-` then ASCII digits. Core Erlang
/// integer literals have no size limit, so it renders verbatim.
///
/// ```text
/// big_int_lit("100000000000000000000")  => 100000000000000000000
/// big_int_lit("-9223372036854775809")   => -9223372036854775809
/// ```
#[must_use]
pub fn big_int_lit(digits: &str) -> Document<'static> {
    debug_assert!(
        {
            let unsigned = digits.strip_prefix('-').unwrap_or(digits);
            !unsigned.is_empty() && unsigned.bytes().all(|b| b.is_ascii_digit())
        },
        "big_int_lit expects canonical decimal digits, got {digits:?}"
    );
    Document::Owned(digits.to_string())
}

/// `3.14` / `5.0` — a Core Erlang float literal.
///
/// Always renders a decimal point: Core Erlang interprets a bare `5` as an
/// integer, so a value like `5.0` whose `to_string()` is `"5"` is rendered as
/// `5.0`. Mirrors the `Literal::Float` arm of expression codegen.
///
/// Replaces the inline float-formatting logic in expression codegen.
///
/// ```text
/// float_lit(2.5) => 2.5
/// float_lit(5.0) => 5.0
/// ```
#[must_use]
pub fn float_lit(f: f64) -> Document<'static> {
    let s = f.to_string();
    // Ensure Core Erlang float literals always contain a decimal point,
    // otherwise Erlang interprets them as integers (e.g. 5.0 -> "5" -> int 5).
    if s.contains('.') || s.contains('e') || s.contains('E') {
        Document::Owned(s)
    } else {
        docvec![Document::Owned(s), ".0"]
    }
}

/// `26729` — the non-negative Core Erlang integer whose big-endian bytes are
/// `be_bytes`, rendered in decimal at any width.
///
/// Core Erlang integers are bignums, so this is not bounded by `i64`/`u64`:
/// a base-10^9 limb fold handles any number of bytes. Used for the folded
/// value of a string literal in a binary pattern segment (`<<"hi">>` is
/// `#<26729>(16,1,'integer',…)`). An empty slice renders `0`.
///
/// ```text
/// bigint_lit(b"hi")                        => 26729
/// bigint_lit(&[1, 0, 0, 0, 0, 0, 0, 0, 0]) => 18446744073709551616
/// ```
#[must_use]
pub fn bigint_lit(be_bytes: &[u8]) -> Document<'static> {
    use std::fmt::Write as _;
    const BASE: u32 = 1_000_000_000;
    // Little-endian base-10^9 limbs, each `< BASE`.
    let mut limbs: Vec<u32> = vec![0];
    for &b in be_bytes {
        let mut carry = u64::from(b);
        for limb in &mut limbs {
            let cur = u64::from(*limb) * 256 + carry;
            (*limb, carry) = split_limb(cur, BASE);
        }
        while carry > 0 {
            let (low, high) = split_limb(carry, BASE);
            limbs.push(low);
            carry = high;
        }
    }
    let mut out = String::new();
    let mut limbs = limbs.iter().rev();
    // The most significant limb renders unpadded; the rest are 9 digits each.
    if let Some(top) = limbs.next() {
        let _ = write!(out, "{top}");
    }
    for limb in limbs {
        let _ = write!(out, "{limb:09}");
    }
    Document::Owned(out)
}

/// Splits `n` into `(n % base, n / base)`, the low part narrowed to `u32`
/// (lossless: it is `< base`).
fn split_limb(n: u64, base: u32) -> (u32, u64) {
    let base = u64::from(base);
    let low = u32::try_from(n % base).unwrap_or_default();
    (low, n / base)
}

/// `'escaped_name'/arity` — a Core Erlang function name (atom plus arity).
///
/// The function name is escaped exactly like [`atom`] and suffixed with
/// `/arity`. Replaces hand-rolled `docvec!["'", Document::String(name),
/// "'/", Document::String(arity.to_string())]` call sites — function
/// definitions, exports, and `fun` references.
///
/// ```text
/// fname("foo", 2)  => 'foo'/2
/// fname("init", 1) => 'init'/1
/// ```
#[must_use]
pub fn fname(name: impl Into<String>, arity: usize) -> Document<'static> {
    let escaped = escape_atom_chars(&name.into());
    docvec![
        "'",
        Document::Owned(escaped),
        "'/",
        Document::Owned(arity.to_string())
    ]
}

/// `#{#<byte>(8,1,'integer',['unsigned'|['big']]), …}#` — a Core Erlang binary
/// literal holding the UTF-8 bytes of `s`.
///
/// This is the wire form for Beamtalk `String` values. The bytes are rendered
/// by the canonical [`binary_string_literal`] builder, so the output is
/// byte-for-byte identical to the call sites it replaces.
///
/// Replaces `Document::String(Self::binary_string_literal(s))` call sites —
/// string-literal codegen, error hints, and REPL source binaries.
///
/// ```text
/// binary_lit("hi") => #{#<104>(8,1,'integer',['unsigned'|['big']]),#<105>(...)}#
/// ```
#[must_use]
pub fn binary_lit(s: impl AsRef<str>) -> Document<'static> {
    Document::Owned(binary_string_literal(s.as_ref()))
}

/// `call 'erlang':'list_to_binary'("…")` — a binary holding the UTF-8 bytes of
/// a text the module carries as data: a method's source, a doc comment, a
/// signature (BT-6764).
///
/// The same value as [`binary_lit`], and the same BEAM code: erlc folds the call
/// to a binary literal. The difference is what it costs to compile.
/// [`binary_lit`] writes one segment per byte, which is about 48 characters of
/// `.core` and 20 scanner tokens; here the text is one string token. A class
/// carries all its source, so with [`binary_lit`] the scan of a 50 KB class
/// needed over 500 MB.
///
/// It is a call until erlc folds it, so use it in expressions only: not in a
/// pattern, a map-pattern key or a guard, and not in `'__beamtalk_meta'/0`,
/// which readers take as a constant straight from the parsed `.core`.
///
/// ```text
/// embedded_text("hi") => call 'erlang':'list_to_binary'("hi")
/// ```
#[must_use]
pub fn embedded_text(s: impl AsRef<str>) -> Document<'static> {
    embedded_bytes(s.as_ref().as_bytes())
}

/// [`embedded_text`] of raw `bytes`, which need not be UTF-8: a string literal
/// encoded for a `utf16` or `utf32` segment.
#[must_use]
pub fn embedded_bytes(bytes: &[u8]) -> Document<'static> {
    docvec![
        "call 'erlang':'list_to_binary'(\"",
        Document::Owned(escape_core_erlang_bytes(bytes)),
        "\")"
    ]
}

/// The size from which a text is too large for a place that holds it a segment
/// per byte (BT-6786): the module's metadata, a guard, the literal parts of an
/// interpolation or a binary construction. An expression that is a string has
/// no such limit ([`expression_binary_lit`]).
pub const LARGE_TEXT_BYTES: usize = 256;

/// The binary of a user's text in an **expression**: a string literal, a REPL
/// input's source. [`embedded_text`], whatever the size (BT-7327); erlc folds it
/// to the same BEAM literal as [`binary_lit`], which is about ten times as much
/// `.core` to scan and parse. The empty text is the shorter `#{}#`.
///
/// It is a call until erlc folds it, so a pattern, a map-pattern
/// key and `'__beamtalk_meta'/0` take [`binary_lit`] at every size, and a guard
/// takes [`binary_lit`] or names a variable bound to this.
///
/// ```text
/// expression_binary_lit("hi") => call 'erlang':'list_to_binary'("hi")
/// expression_binary_lit("")   => #{}#
/// ```
#[must_use]
pub fn expression_binary_lit(s: impl AsRef<str>) -> Document<'static> {
    if s.as_ref().is_empty() {
        binary_lit(s)
    } else {
        embedded_text(s)
    }
}

/// `{'beamtalk_string', #{…}#}` — a Beamtalk `String` value (BT-4170).
///
/// Class is construction type: a `String` is the tagged term
/// `{beamtalk_string, Bin}` (see
/// `beamtalk_primitive:string_from_binary/1`), while a bare `binary()`
/// is a `Binary`. String literals, string patterns, and interpolated
/// strings lower through here; byte-level sites (error hints, embedded
/// sources, REPL source binaries) keep [`binary_lit`].
///
/// ```text
/// tagged_string_lit("hi") => {'beamtalk_string', #{#<104>(…),#<105>(…)}#}
/// ```
#[must_use]
pub fn tagged_string_lit(s: impl AsRef<str>) -> Document<'static> {
    docvec!["{'beamtalk_string', ", binary_lit(s), "}"]
}

/// [`tagged_string_lit`] for a string in an expression, over
/// [`expression_binary_lit`] (BT-6786). Never for a pattern or a guard.
#[must_use]
pub fn tagged_string_expr(s: impl AsRef<str>) -> Document<'static> {
    tag_string(expression_binary_lit(s))
}

/// `{'beamtalk_string', <binary>}` — tag an already-built binary document.
///
/// Same representation as [`tagged_string_lit`], for sites that assemble
/// the binary construction themselves (string interpolation splices
/// literal and expression segments into one enclosing `#{…}#`).
#[must_use]
pub fn tag_string(binary: Document<'static>) -> Document<'static> {
    docvec!["{'beamtalk_string', ", binary, "}"]
}

/// `#<Name>('all',8,'binary',['unsigned'|['big']])` — one segment that splices
/// the whole binary bound to the variable `name` into an enclosing `#{…}#`.
///
/// The variable must hold a binary (a bitstring whose size is a multiple of
/// 8); construction raises `badarg` otherwise. String interpolation and String
/// `++` (BT-6580) splice their parts through here.
///
/// ```text
/// binary_var_segment("B") => #<B>('all',8,'binary',['unsigned'|['big']])
/// ```
#[must_use]
pub fn binary_var_segment(name: impl Into<String>) -> Document<'static> {
    docvec!["#<", var(name), ">('all',8,'binary',['unsigned'|['big']])"]
}

/// `#{S1,S2,…}#` — a binary construction of the given segments, in order.
///
/// ```text
/// binary_construction([binary_var_segment("A"), binary_var_segment("B")])
///   => #{#<A>('all',8,'binary',['unsigned'|['big']]),#<B>('all',8,'binary',['unsigned'|['big']])}#
/// ```
#[must_use]
pub fn binary_construction(
    segments: impl IntoIterator<Item = Document<'static>>,
) -> Document<'static> {
    let mut parts: Vec<Document<'static>> = vec![Document::Str("#{")];
    for (i, segment) in segments.into_iter().enumerate() {
        if i > 0 {
            parts.push(Document::Str(","));
        }
        parts.push(segment);
    }
    parts.push(Document::Str("}#"));
    Document::Vec(parts)
}

/// `#<104>(8,1,'integer',['unsigned'|['big']]),#<105>(…)` — the *unwrapped*
/// inner byte segments of a Core Erlang binary literal, with **no** surrounding
/// `#{…}#`.
///
/// Used by string-interpolation codegen, where literal segments are spliced
/// between interpolated expression segments inside a single enclosing `#{…}#`.
/// [`binary_lit`] would add its own wrapper and corrupt that construction, so
/// this helper is the typed-leaf entry point for the unwrapped form. The bytes
/// are rendered by the canonical [`binary_byte_segments`] builder, so the
/// output is byte-for-byte identical to the call site it replaces.
///
/// ```text
/// binary_segments("hi") => #<104>(8,1,'integer',['unsigned'|['big']]),#<105>(...)
/// ```
#[must_use]
pub fn binary_segments(s: impl AsRef<str>) -> Document<'static> {
    Document::Owned(binary_byte_segments(s.as_ref()))
}

/// `#<63>(8,1,'integer',['unsigned'|['big']]),#<248>(…)` — the *unwrapped*
/// segments of raw `bytes`, one 8-bit segment each, like
/// [`binary_segments`] but for bytes that need not be UTF-8 (a constant
/// float folded to its encoding, as `erlc` folds it).
#[must_use]
pub fn byte_segments_lit(bytes: &[u8]) -> Document<'static> {
    Document::Owned(byte_segments(bytes))
}

/// A `.bt` source position: the file it came from and its 1-based line number.
///
/// Built by generator code from a byte-offset `Span` (via
/// `CoreErlangGenerator::span_to_line`) plus the compilation's source path,
/// then passed to [`annotated`] to attach the position to a Core Erlang node.
///
/// Borrows the file path rather than owning it: `annotate_with_line` calls
/// this once per function head *and* once per message send during codegen,
/// so a large `.bt` file would otherwise clone the same source path string
/// hundreds or thousands of times per compilation for no reason — `annotated`
/// copies the bytes into the owned `Document` it returns, so the borrow only
/// needs to outlive the `annotated` call itself.
#[derive(Debug, Clone, Copy)]
pub struct BtSpan<'a> {
    /// The `.bt` source file path, as recorded by the compilation unit.
    pub file: &'a str,
    /// 1-based source line number.
    pub line: u32,
}

impl<'a> BtSpan<'a> {
    /// Creates a new `BtSpan` from a file path and 1-based line number.
    #[must_use]
    pub fn new(file: &'a str, line: u32) -> Self {
        Self { file, line }
    }
}

/// `( Expr -| [Line, {'file', Filename}] )` — attach a `.bt` source position to
/// a Core Erlang node so it survives `core_scan`/`core_parse` into the BEAM
/// `Line` chunk and runtime stack traces.
///
/// The annotation list shape is load-bearing: it must be a bare integer line
/// number *first*, followed by a `{'file', Filename}` tuple — this is the
/// exact shape `v3_core.erl` itself emits for real `.erl` source. The
/// `[{'file',...},{'line',...}]` shape (atom-tagged tuples for both) also
/// parses as valid Core Erlang but is *silently ignored* by the OTP compiler
/// frontend: `sys_core_fold:get_line/1` and `beam_core_to_ssa:line_anno/1`
/// only recognize a leading bare integer or `{Line,Column}` pair as the line
/// number, so that shape carries no location meaning at all. The regression
/// test below pins the correct shape so this can't silently regress.
///
/// ```text
/// annotated(var("X"), &BtSpan::new("foo.bt", 42)) => ( X -| [42, {'file', "foo.bt"}] )
/// ```
#[must_use]
pub fn annotated(expr: Document<'static>, span: &BtSpan<'_>) -> Document<'static> {
    Document::Annotated(Box::new(docvec![
        "( ",
        expr,
        " -| [",
        int_lit(i64::from(span.line)),
        ", {'file', ",
        string_lit(span.file),
        "}] )"
    ]))
}

/// `( Expr -| [Line] )` — [`annotated`] for a node with no backing source file
/// (compiling from a string): a bare line number, no `{'file', _}` entry.
///
/// ```text
/// annotated_bare(var("X"), 42) => ( X -| [42] )
/// ```
#[must_use]
pub fn annotated_bare(expr: Document<'static>, line: u32) -> Document<'static> {
    Document::Annotated(Box::new(docvec![
        "( ",
        expr,
        " -| [",
        int_lit(i64::from(line)),
        "] )"
    ]))
}

/// `( Expr -| ['compiler_generated'] )` — a call the compiler makes for itself,
/// whose result may turn out unused. Without the annotation erlc warns "the
/// result of calling element/2 is ignored", which nobody can act on; the code
/// it generates is the same. A `case` clause takes the annotation too: no warning
/// that it cannot match.
///
/// ```text
/// compiler_generated(call("maps", "get", …)) =>
///   ( call 'maps':'get'(…) -| ['compiler_generated'] )
/// ```
#[must_use]
pub fn compiler_generated(expr: Document<'static>) -> Document<'static> {
    Document::Annotated(Box::new(docvec![
        "( ",
        expr,
        " -| ['compiler_generated'] )"
    ]))
}

/// [`compiler_generated`] for a call that can raise, with its position as [`annotated`]
/// writes it: a node takes one annotation only.
///
/// ```text
/// compiler_generated_at(call("erlang", "map_get", …), Some("foo.bt"), 42) =>
///   ( call 'erlang':'map_get'(…) -| [42, {'file', "foo.bt"}, 'compiler_generated'] )
/// ```
#[must_use]
pub fn compiler_generated_at(
    expr: Document<'static>,
    file: Option<&str>,
    line: u32,
) -> Document<'static> {
    let file = file.map_or(Document::Nil, |file| {
        docvec![", {'file', ", string_lit(file), "}"]
    });
    Document::Annotated(Box::new(docvec![
        "( ",
        expr,
        " -| [",
        int_lit(i64::from(line)),
        file,
        ", 'compiler_generated'] )"
    ]))
}

/// `count` literal space characters — a run of pretty-printer indentation.
///
/// No escaping is meaningful: spaces are always safe Core Erlang text. The
/// helper exists so runtime-computed indentation has an intent-declaring path
/// to a leaf instead of smuggling whitespace through [`var`] (which is reserved
/// for variable *names*). Used where the column of the first line must be set
/// explicitly because the pretty-printer does not track the current column —
/// the leading run pairs with a [`nest`](crate::nest) that indents the
/// continuation lines.
///
/// ```text
/// whitespace(4) => "    " (four spaces)
/// whitespace(0) => "" (empty)
/// ```
#[must_use]
pub fn whitespace(count: usize) -> Document<'static> {
    Document::Owned(" ".repeat(count))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn binary_construction_of_var_segments() {
        assert_eq!(
            binary_construction([binary_var_segment("A"), binary_var_segment("B")])
                .to_pretty_string(),
            "#{#<A>('all',8,'binary',['unsigned'|['big']]),#<B>('all',8,'binary',['unsigned'|['big']])}#"
        );
        assert_eq!(binary_construction([]).to_pretty_string(), "#{}#");
    }

    #[test]
    fn atom_trivial() {
        assert_eq!(atom("foo").to_pretty_string(), "'foo'");
    }

    #[test]
    fn atom_escapes_apostrophe() {
        // 'it\'s' — the apostrophe is backslash-escaped inside the quotes.
        assert_eq!(atom("it's").to_pretty_string(), "'it\\'s'");
    }

    #[test]
    fn atom_escapes_backslash() {
        // 'a\\b' — a literal backslash is doubled inside the quotes.
        assert_eq!(atom("a\\b").to_pretty_string(), "'a\\\\b'");
    }

    #[test]
    fn var_is_bare() {
        assert_eq!(var("State").to_pretty_string(), "State");
        assert_eq!(var("Packed1").to_pretty_string(), "Packed1");
    }

    #[test]
    fn string_lit_trivial() {
        assert_eq!(string_lit("hello").to_pretty_string(), "\"hello\"");
    }

    #[test]
    fn string_lit_escapes_double_quote() {
        // "hello\"world" — the embedded double quote is backslash-escaped.
        assert_eq!(
            string_lit("hello\"world").to_pretty_string(),
            "\"hello\\\"world\""
        );
    }

    #[test]
    fn string_lit_escapes_backslash() {
        assert_eq!(string_lit("a\\b").to_pretty_string(), "\"a\\\\b\"");
    }

    #[test]
    fn int_lit_renders() {
        assert_eq!(int_lit(42).to_pretty_string(), "42");
        assert_eq!(int_lit(-7).to_pretty_string(), "-7");
        assert_eq!(int_lit(0).to_pretty_string(), "0");
    }

    #[test]
    fn float_lit_with_decimal() {
        assert_eq!(float_lit(2.5).to_pretty_string(), "2.5");
        assert_eq!(float_lit(0.125).to_pretty_string(), "0.125");
    }

    #[test]
    fn float_lit_whole_number_gets_decimal_point() {
        // 5.0.to_string() is "5"; Core Erlang needs the decimal point.
        assert_eq!(float_lit(5.0).to_pretty_string(), "5.0");
    }

    #[test]
    fn bigint_lit_small_values() {
        assert_eq!(bigint_lit(&[]).to_pretty_string(), "0");
        assert_eq!(bigint_lit(&[0]).to_pretty_string(), "0");
        assert_eq!(bigint_lit(b"hi").to_pretty_string(), "26729");
        assert_eq!(bigint_lit(&[0xff, 0xff]).to_pretty_string(), "65535");
    }

    #[test]
    fn bigint_lit_crosses_limb_and_u64_boundaries() {
        // 10^9 exactly: the low limb must render zero-padded.
        assert_eq!(
            bigint_lit(&1_000_000_000u64.to_be_bytes()).to_pretty_string(),
            "1000000000"
        );
        assert_eq!(
            bigint_lit(&u64::MAX.to_be_bytes()).to_pretty_string(),
            u64::MAX.to_string()
        );
        // 2^64 — one past the u64 ceiling.
        assert_eq!(
            bigint_lit(&[1, 0, 0, 0, 0, 0, 0, 0, 0]).to_pretty_string(),
            "18446744073709551616"
        );
        let wide = u128::MAX - 12345;
        assert_eq!(
            bigint_lit(&wide.to_be_bytes()).to_pretty_string(),
            wide.to_string()
        );
    }

    #[test]
    fn fname_renders_name_and_arity() {
        assert_eq!(fname("foo", 2).to_pretty_string(), "'foo'/2");
        assert_eq!(fname("init", 1).to_pretty_string(), "'init'/1");
    }

    #[test]
    fn fname_escapes_name() {
        assert_eq!(fname("it's", 0).to_pretty_string(), "'it\\'s'/0");
    }

    #[test]
    fn binary_lit_matches_canonical_builder() {
        // Byte-equivalent to the existing binary_string_literal builder.
        let expected = binary_string_literal("hi");
        assert_eq!(binary_lit("hi").to_pretty_string(), expected);
    }

    #[test]
    fn binary_lit_empty_string() {
        let expected = binary_string_literal("");
        assert_eq!(binary_lit("").to_pretty_string(), expected);
    }

    #[test]
    fn embedded_text_renders_one_string_literal() {
        assert_eq!(
            embedded_text("say: \"é\"\n").to_pretty_string(),
            r#"call 'erlang':'list_to_binary'("say: \"\303\251\"\n")"#
        );
        assert_eq!(
            embedded_text("").to_pretty_string(),
            r#"call 'erlang':'list_to_binary'("")"#
        );
    }

    #[test]
    fn expression_binary_lit_is_one_string_at_every_size() {
        for text in [
            "a".to_string(),
            "é\"\\".to_string(),
            "a".repeat(LARGE_TEXT_BYTES),
        ] {
            assert_eq!(
                expression_binary_lit(&text).to_pretty_string(),
                embedded_text(&text).to_pretty_string()
            );
        }
        assert_eq!(expression_binary_lit("").to_pretty_string(), "#{}#");
    }

    #[test]
    fn whitespace_renders_spaces() {
        assert_eq!(whitespace(4).to_pretty_string(), "    ");
        assert_eq!(whitespace(0).to_pretty_string(), "");
        assert_eq!(whitespace(1).to_pretty_string(), " ");
    }

    #[test]
    fn annotated_renders_bare_line_then_file_tuple() {
        // The shape MUST be [Line, {'file', Filename}] — a bare
        // integer first, then the file tuple. The [{'file',...},{'line',...}]
        // shape (atom-tagged tuples for both) also parses as Core Erlang but is
        // silently ignored by sys_core_fold:get_line/1 and
        // beam_core_to_ssa:line_anno/1, which only recognize a leading bare
        // integer or {Line,Column} pair. This test pins the working shape so
        // that silent-inert-annotation regression can't reappear.
        let doc = annotated(var("X"), &BtSpan::new("foo.bt", 42));
        assert_eq!(
            doc.to_pretty_string(),
            "( X -| [42, {'file', \"foo.bt\"}] )"
        );
    }

    /// BT-4392: "already annotated" is a typed fact, not a leaf-layout guess:
    /// it survives a `docvec!` built around an annotation and is false for a
    /// look-alike plain document.
    #[test]
    fn annotated_is_a_typed_marker_not_a_text_shape() {
        let span = BtSpan::new("foo.bt", 7);
        assert!(annotated(var("X"), &span).is_annotated());
        assert!(annotated_bare(var("X"), 7).is_annotated());
        let inner = annotated(var("X"), &span);
        let outer = annotated(docvec![inner.clone(), " + ", var("Y")], &span);
        assert!(outer.is_annotated());
        // An unannotated document with the same text is not an annotation.
        let lookalike = docvec![
            "( ",
            var("X"),
            " -| [",
            int_lit(7),
            ", {'file', \"foo.bt\"}] )"
        ];
        assert_eq!(
            lookalike.to_pretty_string(),
            annotated(var("X"), &span).to_pretty_string()
        );
        assert!(!lookalike.is_annotated());
        // A sequence led by an annotation is not itself an annotation.
        assert!(!docvec![inner, " in "].is_annotated());
    }

    #[test]
    fn compiler_generated_at_has_the_position_first() {
        let doc = compiler_generated_at(var("X"), Some("foo.bt"), 7);
        assert!(doc.is_annotated());
        assert_eq!(
            doc.to_pretty_string(),
            "( X -| [7, {'file', \"foo.bt\"}, 'compiler_generated'] )"
        );
        assert_eq!(
            compiler_generated_at(var("X"), None, 7).to_pretty_string(),
            "( X -| [7, 'compiler_generated'] )"
        );
    }

    #[test]
    fn annotated_escapes_file_path() {
        let doc = annotated(var("X"), &BtSpan::new("has\"quote.bt", 1));
        assert_eq!(
            doc.to_pretty_string(),
            "( X -| [1, {'file', \"has\\\"quote.bt\"}] )"
        );
    }
}
