// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Structural Core Erlang constructors: `let`, `let <…>`, `fun`, `letrec`,
//! `case`, `try`, `call`, `primop` and `do` (BT-4685, BT-4874).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! [`leaf`](crate::leaf) types the *leaves* of the output (atoms, variables,
//! literals). This module types its *structure*: the handful of Core Erlang
//! forms that codegen otherwise writes as `"let "`, `" in "`, `"case "`,
//! `" of "`, `"catch <"`, `"call "` and `"primop "` string literals inside
//! `docvec!`.
//!
//! # The rule for new code
//!
//! **Structure goes through these constructors, not string literals.** A new
//! `let`, `case`, `try`, `do`, `call` or `primop` is built with
//! [`let_in`] / [`let_header`] / [`let_prefix`] / [`let_values`], [`fun_of`] / [`fun_def`], [`letrec`], [`tuple`] / [`values`], [`case_of`] /
//! [`clause`], [`try_of_catch`], [`seq`], [`call`] or [`primop`]; never with a
//! `"let "` / `" in "` / `"fun ("` / `"letrec "` / `"catch <"` fragment.
//! Existing literal sites move to the constructors as their files are
//! touched. This is a typed-*document* API, not a Core Erlang AST (ADR 0089):
//! operands are ordinary [`Document`]s.
//!
//! # Layout
//!
//! Each constructor owns its own layout and takes a [`Layout`]:
//!
//! * [`Layout::Flat`] puts the whole form on one line, single-space
//!   separated. This is exactly the text the historical string literals
//!   produced, so a flat migration is byte-identical.
//! * [`Layout::Block`] puts each part on its own line, indented by
//!   [`INDENT`](crate::INDENT) through `nest` / `line`, so the surrounding
//!   `nest` decides the indentation and no caller hard-codes spaces.
//!
//! [`call`] and [`primop`] have no layout choice: they are always one line.
//!
//! ```
//! use beamtalk_cerl_doc::form::{self, Layout};
//! use beamtalk_cerl_doc::leaf;
//!
//! let doc = form::let_in(
//!     leaf::var("X"),
//!     form::call("erlang", "self", []),
//!     leaf::var("X"),
//!     Layout::Flat,
//! );
//! assert_eq!(doc.to_pretty_string(), "let X = call 'erlang':'self'() in X");
//! ```

use crate::{Document, INDENT, docvec, leaf, line, nest};

/// How a structural form lays out its parts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Layout {
    /// Everything on one line, single-space separated.
    Flat,
    /// One part per line, nested with `nest` / `line`.
    Block,
}

/// `item, item, item` — comma-space separated, empty for no items.
fn comma_separated<'a>(items: impl IntoIterator<Item = Document<'a>>) -> Document<'a> {
    crate::join(items, &Document::Str(", "))
}

/// `<A, B>` — the angle-bracketed tuple of patterns / variables that opens a
/// clause, an `of` branch or a `catch` branch.
fn angle<'a>(items: impl IntoIterator<Item = Document<'a>>) -> Document<'a> {
    docvec!["<", comma_separated(items), ">"]
}

/// `{A, B}` — a Core Erlang tuple of already-built documents.
#[must_use]
pub fn tuple<'a>(items: impl IntoIterator<Item = Document<'a>>) -> Document<'a> {
    docvec!["{", comma_separated(items), "}"]
}

/// `~{K => V, …}~`: a new map built in one expression. It means what
/// `maps:put(K, V, …)` chained over `maps:new()` means, but compiles to a
/// single map instruction whatever optimisation passes run, where each
/// `maps:put` is a remote call unless `erlc` folds it (BT-6581).
///
/// There is deliberately no `~{… | Base}~` update form here: `erlc` accepts
/// one only where `Base` is known to be a map (the Erlang front end inserts
/// that check; hand-written Core Erlang does not), so an update of an
/// arbitrary variable fails the BEAM validator. Extend a map with `maps:put`.
#[must_use]
pub fn map_literal<'a>(
    entries: impl IntoIterator<Item = (Document<'a>, Document<'a>)>,
) -> Document<'a> {
    let pairs = entries
        .into_iter()
        .map(|(key, value)| docvec![key, " => ", value]);
    docvec!["~{", comma_separated(pairs), "}~"]
}

/// `<A, B>` — a multi-value expression, as in the result of a `case` clause
/// that feeds a [`let_values`], or a clause's pattern list.
#[must_use]
pub fn values<'a>(items: impl IntoIterator<Item = Document<'a>>) -> Document<'a> {
    angle(items)
}

/// `call 'module':'function'(arg, …)`.
///
/// Module and function are atom names; arguments are already-built documents.
/// Use [`call_atoms`] when the module / function atoms are already documents.
#[must_use]
pub fn call<'a>(
    module: impl Into<String>,
    function: impl Into<String>,
    args: impl IntoIterator<Item = Document<'a>>,
) -> Document<'a> {
    call_atoms(leaf::atom(module), leaf::atom(function), args)
}

/// [`call`] for a module and function that are already atom documents
/// ([`leaf::atom`]), e.g. an FFI target resolved earlier in codegen.
#[must_use]
pub fn call_atoms<'a>(
    module: Document<'a>,
    function: Document<'a>,
    args: impl IntoIterator<Item = Document<'a>>,
) -> Document<'a> {
    docvec![
        "call ",
        module,
        ":",
        function,
        "(",
        comma_separated(args),
        ")",
    ]
}

/// `apply 'f'/N(args…)`: a call of a function of the same module; `function` is
/// its [`leaf::fname`].
#[must_use]
pub fn apply<'a>(
    function: Document<'a>,
    args: impl IntoIterator<Item = Document<'a>>,
) -> Document<'a> {
    docvec!["apply ", function, "(", comma_separated(args), ")"]
}

/// `primop 'name'(arg, …)`.
#[must_use]
pub fn primop<'a>(
    name: impl Into<String>,
    args: impl IntoIterator<Item = Document<'a>>,
) -> Document<'a> {
    docvec!["primop ", leaf::atom(name), "(", comma_separated(args), ")",]
}

/// `let var = value in body`.
///
/// `var` is a variable document ([`leaf::var`]). `Flat` renders
/// `let V = value in body`; `Block` renders `let V = value in`, a line break,
/// then `body` at the same indentation (a chain of lets reads as a column).
#[must_use]
pub fn let_in<'a>(
    var: Document<'a>,
    value: Document<'a>,
    body: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    let sep = match layout {
        Layout::Flat => Document::Str(" "),
        Layout::Block => line(),
    };
    docvec!["let ", var, " = ", value, " in", sep, body]
}

/// `let var = value in` — a binding header with no trailing space, for a
/// sequence whose next part supplies its own separator.
#[must_use]
pub fn let_header<'a>(var: Document<'a>, value: Document<'a>) -> Document<'a> {
    docvec!["let ", var, " = ", value, " in"]
}

/// `let var = value in ` — the open binding of a statement sequence.
///
/// Flat, and it ends with the space after `in`: the body is whatever the
/// caller appends next (the following statements of the sequence). This is
/// [`let_in`] with an empty body.
#[must_use]
pub fn let_prefix<'a>(var: Document<'a>, value: Document<'a>) -> Document<'a> {
    let_in(var, value, Document::Nil, Layout::Flat)
}

/// `let _ = value in ` — [`let_prefix`] for a value kept only for its effect.
#[must_use]
pub fn let_discard(value: Document<'_>) -> Document<'_> {
    let_prefix(leaf::var("_"), value)
}

/// `call 'erlang':'element'(index, tuple)` — the 1-based element of a tuple.
#[must_use]
pub fn element(index: usize, tuple: Document<'_>) -> Document<'_> {
    call(
        "erlang",
        "element",
        [
            leaf::int_lit(i64::try_from(index).unwrap_or(i64::MAX)),
            tuple,
        ],
    )
}

/// [`element`] for unpacking a tuple the compiler built itself (a construct's
/// answer, a fold's accumulator), marked [`leaf::compiler_generated`]: whether
/// the code after it reads the slot is not known here (BT-6666).
#[must_use]
pub fn slot(index: usize, tuple: Document<'static>) -> Document<'static> {
    leaf::compiler_generated(element(index, tuple))
}

/// `let <A, B> = value in body` — the multi-value `let`, binding each of
/// `vars` (variable documents) to the corresponding value of a multi-value
/// `value` (e.g. a `values`-returning call or a `<A, B>` tuple of results).
///
/// Layouts follow [`let_in`].
#[must_use]
pub fn let_values<'a>(
    vars: impl IntoIterator<Item = Document<'a>>,
    value: Document<'a>,
    body: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    let sep = match layout {
        Layout::Flat => Document::Str(" "),
        Layout::Block => line(),
    };
    docvec!["let ", angle(vars), " = ", value, " in", sep, body]
}

/// `fun (A, B) -> body`.
///
/// `Flat` renders `fun (A, B) -> body`; `Block` renders `fun (A, B) ->` and
/// nests `body` on the next line.
#[must_use]
pub fn fun_of<'a>(
    params: impl IntoIterator<Item = Document<'a>>,
    body: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    let head = docvec!["fun (", comma_separated(params), ") ->"];
    match layout {
        Layout::Flat => docvec![head, " ", body],
        Layout::Block => docvec![head, nest(INDENT, docvec![line(), body])],
    }
}

/// `'name'/arity = fun (A, B) -> body`: a module-level function definition.
///
/// The arity is the number of `params`, so the name and the parameter list
/// cannot disagree. `layout` is [`fun_of`]'s.
#[must_use]
pub fn fun_def<'a>(
    name: impl Into<String>,
    params: impl IntoIterator<Item = Document<'a>>,
    body: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    let params: Vec<Document<'a>> = params.into_iter().collect();
    docvec![
        leaf::fname(name, params.len()),
        " = ",
        fun_of(params, body, layout)
    ]
}

/// `letrec 'name'/arity = fun (…) -> … in body`.
///
/// `name` is a function-name document ([`leaf::fname`]) and `fun` a [`fun_of`]
/// (or any `fun` document). `Flat` renders the whole form on one line;
/// `Block` renders `letrec name = fun in` and puts `body` on the next line
/// at the same indentation, like a chain of [`let_in`]s.
#[must_use]
pub fn letrec<'a>(
    name: Document<'a>,
    fun: Document<'a>,
    body: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    let sep = match layout {
        Layout::Flat => Document::Str(" "),
        Layout::Block => line(),
    };
    docvec!["letrec ", name, " = ", fun, " in", sep, body]
}

/// `do first second` — evaluate `first` for effect, then `second`.
#[must_use]
pub fn seq<'a>(first: Document<'a>, second: Document<'a>, layout: Layout) -> Document<'a> {
    let sep = match layout {
        Layout::Flat => Document::Str(" "),
        Layout::Block => line(),
    };
    docvec!["do ", first, sep, second]
}

/// `do first ` — [`seq`] with the second part left to the caller: ends with
/// the space after `first`, like [`let_prefix`] for a `let`.
#[must_use]
pub fn do_prefix(first: Document<'_>) -> Document<'_> {
    docvec!["do ", first, " "]
}

/// One `<patterns> when guard -> body` clause of a [`case_of`].
///
/// `guard` of `None` is the always-true guard `'true'`. `Flat` renders
/// `<P> when G -> body`; `Block` renders `<P> when G ->` and nests `body` on
/// the next line.
#[must_use]
pub fn clause<'a>(
    patterns: impl IntoIterator<Item = Document<'a>>,
    guard: Option<Document<'a>>,
    body: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    clause_with_head(angle(patterns), guard, body, layout)
}

/// [`clause`] for a single pattern written without the angle brackets:
/// `'true' when 'true' -> body`.
///
/// Core Erlang accepts both spellings; some historical emission sites use the
/// bare one, and migrating them with [`clause`] would change the generated
/// text. Prefer [`clause`] in new code.
#[must_use]
pub fn clause_bare<'a>(
    pattern: Document<'a>,
    guard: Option<Document<'a>>,
    body: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    clause_with_head(pattern, guard, body, layout)
}

fn clause_with_head<'a>(
    pattern_head: Document<'a>,
    guard: Option<Document<'a>>,
    body: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    let head = docvec![
        pattern_head,
        " when ",
        guard.unwrap_or_else(|| leaf::atom("true")),
        " ->",
    ];
    match layout {
        Layout::Flat => docvec![head, " ", body],
        Layout::Block => docvec![head, nest(INDENT, docvec![line(), body])],
    }
}

/// `case scrutinee of clause … end`.
///
/// Build each clause with [`clause`] using the same `layout`. `Flat` joins the
/// clauses with single spaces; `Block` nests them one per line between
/// `of` and `end`.
#[must_use]
pub fn case_of<'a>(
    scrutinee: Document<'a>,
    clauses: impl IntoIterator<Item = Document<'a>>,
    layout: Layout,
) -> Document<'a> {
    match layout {
        Layout::Flat => docvec![
            "case ",
            scrutinee,
            " of ",
            crate::join(clauses, &Document::Str(" ")),
            " end",
        ],
        Layout::Block => docvec![
            "case ",
            scrutinee,
            " of",
            nest(INDENT, docvec![line(), crate::join(clauses, &line())],),
            line(),
            "end",
        ],
    }
}

/// `try expr of <ok_vars> -> ok_body catch <class, reason, stack> -> handler`.
///
/// Core Erlang's `try` has no closing `end`. `Flat` renders the whole form on
/// one line; `Block` puts `try`, `of` and `catch` on their own lines with each
/// body nested beneath.
#[must_use]
pub fn try_of_catch<'a>(
    expr: Document<'a>,
    ok_vars: impl IntoIterator<Item = Document<'a>>,
    ok_body: Document<'a>,
    catch_vars: [Document<'a>; 3],
    handler: Document<'a>,
    layout: Layout,
) -> Document<'a> {
    let ok_head = docvec!["of ", angle(ok_vars), " ->"];
    let catch_head = docvec!["catch ", angle(catch_vars), " ->"];
    match layout {
        Layout::Flat => docvec![
            "try ", expr, " ", ok_head, " ", ok_body, " ", catch_head, " ", handler,
        ],
        Layout::Block => docvec![
            "try",
            nest(INDENT, docvec![line(), expr]),
            line(),
            ok_head,
            nest(INDENT, docvec![line(), ok_body]),
            line(),
            catch_head,
            nest(INDENT, docvec![line(), handler]),
        ],
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn v(n: &str) -> Document<'static> {
        leaf::var(n)
    }

    #[test]
    fn calls_and_primops_are_single_line() {
        assert_eq!(
            apply(leaf::fname("$f", 2), [v("A"), v("B")]).to_pretty_string(),
            "apply '$f'/2(A, B)"
        );
        assert_eq!(
            call("m", "f", [v("A"), v("B")]).to_pretty_string(),
            "call 'm':'f'(A, B)"
        );
        assert_eq!(call("m", "f", []).to_pretty_string(), "call 'm':'f'()");
        assert_eq!(
            primop("raw_raise", [v("T"), v("E"), v("S")]).to_pretty_string(),
            "primop 'raw_raise'(T, E, S)"
        );
    }

    #[test]
    fn map_literal_builds_a_map() {
        assert_eq!(
            map_literal([(leaf::atom("a"), v("A")), (leaf::atom("b"), v("B"))]).to_pretty_string(),
            "~{'a' => A, 'b' => B}~"
        );
        assert_eq!(map_literal([]).to_pretty_string(), "~{}~");
    }

    #[test]
    fn let_in_layouts() {
        let flat = let_in(v("X"), v("Y"), v("X"), Layout::Flat);
        assert_eq!(flat.to_pretty_string(), "let X = Y in X");
        let block = nest(
            4,
            docvec![line(), let_in(v("X"), v("Y"), v("X"), Layout::Block)],
        );
        assert_eq!(block.to_pretty_string(), "\n    let X = Y in\n    X");
    }

    #[test]
    fn tuple_and_values_literals() {
        assert_eq!(tuple([v("A"), v("B")]).to_pretty_string(), "{A, B}");
        assert_eq!(tuple([]).to_pretty_string(), "{}");
        assert_eq!(values([v("A"), v("B")]).to_pretty_string(), "<A, B>");
        assert_eq!(values([v("A")]).to_pretty_string(), "<A>");
    }

    #[test]
    fn let_header_has_no_trailing_space() {
        assert_eq!(
            let_header(v("X"), v("Y")).to_pretty_string(),
            "let X = Y in"
        );
    }

    #[test]
    fn let_prefix_ends_with_the_space_after_in() {
        assert_eq!(
            let_prefix(v("X"), v("Y")).to_pretty_string(),
            "let X = Y in "
        );
    }

    #[test]
    fn let_discard_binds_the_wildcard() {
        assert_eq!(let_discard(v("Y")).to_pretty_string(), "let _ = Y in ");
    }

    #[test]
    fn element_is_a_one_based_erlang_element_call() {
        assert_eq!(
            element(2, v("T")).to_pretty_string(),
            "call 'erlang':'element'(2, T)"
        );
    }

    #[test]
    fn slot_is_an_element_call_erlc_does_not_warn_about() {
        let doc = slot(2, v("T"));
        assert!(doc.is_annotated());
        assert_eq!(
            doc.to_pretty_string(),
            "( call 'erlang':'element'(2, T) -| ['compiler_generated'] )"
        );
    }

    #[test]
    fn let_values_layouts() {
        let flat = let_values([v("A"), v("B")], v("P"), v("A"), Layout::Flat);
        assert_eq!(flat.to_pretty_string(), "let <A, B> = P in A");
        let block = nest(
            4,
            docvec![
                line(),
                let_values([v("A"), v("B")], v("P"), v("A"), Layout::Block)
            ],
        );
        assert_eq!(block.to_pretty_string(), "\n    let <A, B> = P in\n    A");
        // A single variable keeps its angle brackets.
        assert_eq!(
            let_values([v("A")], v("P"), v("A"), Layout::Flat).to_pretty_string(),
            "let <A> = P in A"
        );
    }

    #[test]
    fn fun_layouts() {
        assert_eq!(
            fun_of([v("A"), v("B")], v("A"), Layout::Flat).to_pretty_string(),
            "fun (A, B) -> A"
        );
        assert_eq!(
            fun_of([], v("A"), Layout::Flat).to_pretty_string(),
            "fun () -> A"
        );
        assert_eq!(
            fun_of([v("A")], v("A"), Layout::Block).to_pretty_string(),
            "fun (A) ->\n    A"
        );
    }

    #[test]
    fn fun_def_derives_arity_from_params() {
        assert_eq!(
            fun_def("init", [v("A"), v("B")], v("A"), Layout::Block).to_pretty_string(),
            "'init'/2 = fun (A, B) ->\n    A"
        );
        assert_eq!(
            fun_def("f", [], v("A"), Layout::Flat).to_pretty_string(),
            "'f'/0 = fun () -> A"
        );
    }

    #[test]
    fn letrec_layouts() {
        let mk = |layout| {
            letrec(
                leaf::fname("loop", 1),
                fun_of([v("N")], call("m", "f", [v("N")]), layout),
                docvec!["apply ", leaf::fname("loop", 1), " (X)"],
                layout,
            )
        };
        assert_eq!(
            mk(Layout::Flat).to_pretty_string(),
            "letrec 'loop'/1 = fun (N) -> call 'm':'f'(N) in apply 'loop'/1 (X)"
        );
        assert_eq!(
            mk(Layout::Block).to_pretty_string(),
            "letrec 'loop'/1 = fun (N) ->\n    call 'm':'f'(N) in\napply 'loop'/1 (X)"
        );
    }

    #[test]
    fn do_prefix_is_seq_without_the_second_part() {
        assert_eq!(do_prefix(v("A")).to_pretty_string(), "do A ");
        assert_eq!(
            docvec![do_prefix(v("A")), v("B")].to_pretty_string(),
            seq(v("A"), v("B"), Layout::Flat).to_pretty_string()
        );
    }

    #[test]
    fn seq_layouts() {
        assert_eq!(
            seq(v("A"), v("B"), Layout::Flat).to_pretty_string(),
            "do A B"
        );
        assert_eq!(
            seq(v("A"), v("B"), Layout::Block).to_pretty_string(),
            "do A\nB"
        );
    }

    #[test]
    fn case_flat_matches_historical_literal() {
        let doc = case_of(
            v("M"),
            [
                clause([leaf::atom("true")], None, v("A"), Layout::Flat),
                clause(
                    [leaf::atom("false")],
                    Some(leaf::atom("true")),
                    v("B"),
                    Layout::Flat,
                ),
            ],
            Layout::Flat,
        );
        assert_eq!(
            doc.to_pretty_string(),
            "case M of <'true'> when 'true' -> A <'false'> when 'true' -> B end"
        );
    }

    #[test]
    fn case_block_nests_clauses() {
        let doc = case_of(
            v("M"),
            [
                clause([leaf::atom("a")], None, v("A"), Layout::Block),
                clause([leaf::atom("b")], Some(v("G")), v("B"), Layout::Block),
            ],
            Layout::Block,
        );
        assert_eq!(
            doc.to_pretty_string(),
            "case M of\n    <'a'> when 'true' ->\n        A\n    <'b'> when G ->\n        B\nend"
        );
    }

    #[test]
    fn bare_clause_has_no_angle_brackets() {
        let doc = clause_bare(leaf::atom("true"), None, v("A"), Layout::Flat);
        assert_eq!(doc.to_pretty_string(), "'true' when 'true' -> A");
    }

    #[test]
    fn multi_pattern_clause() {
        let doc = clause([v("A"), v("B")], None, v("C"), Layout::Flat);
        assert_eq!(doc.to_pretty_string(), "<A, B> when 'true' -> C");
    }

    #[test]
    fn try_layouts() {
        let mk = |layout| {
            try_of_catch(
                v("E"),
                [v("R")],
                v("R"),
                [v("C"), v("X"), v("S")],
                v("H"),
                layout,
            )
        };
        assert_eq!(
            mk(Layout::Flat).to_pretty_string(),
            "try E of <R> -> R catch <C, X, S> -> H"
        );
        assert_eq!(
            mk(Layout::Block).to_pretty_string(),
            "try\n    E\nof <R> ->\n    R\ncatch <C, X, S> ->\n    H"
        );
    }
}
