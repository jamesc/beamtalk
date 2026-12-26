// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Random valid programs parse to the same tree, and format to the same text,
//! wherever their lines break (BT-7122, BT-7123).
//!
//! Each program is written twice from the same parts: compactly, and with line
//! breaks and indentation added where they mean nothing. Both must parse
//! without an error, to the same [`ast_fingerprint`], and both must format
//! (which proves the formatted text is the same program) to a text that
//! formats to itself.
//!
//! A program is built from a list of choices, so proptest shrinks a failure to
//! the smallest program: choice 0, which is also what an exhausted list gives,
//! is always the simplest one. The nightly fuzz workflow runs this with random
//! seeds, as it does every `property_tests` module; the failure names the seed,
//! and `PROPTEST_RNG_SEED=<seed>` repeats the run.

use proptest::prelude::*;
use proptest::test_runner::{RngSeed, TestCaseError, TestRunner};

use crate::source_analysis::{Severity, lex_with_eof, parse};
use crate::test_helpers::test_support::proptest_config_default;
use crate::unparse::format_source;
use crate::unparse::round_trip::ast_fingerprint;

/// One part of a program.
enum Item {
    Token(String),
    /// A line break the program needs, and the indentation after it.
    Line(usize),
    /// The end of one statement of a body and the start of the next.
    Next(usize),
}

struct Gen {
    choices: Vec<u32>,
    used: usize,
    items: Vec<Item>,
    /// The last declaration was a class, protocol or type alias, which is
    /// still open: it takes an `@expect` or a statement below it as its own,
    /// even at column 0 (`type N = String` takes a `(` there).
    open_body: bool,
}

const CLASSES: &[&str] = &[
    "Integer", "String", "Foo", "List", "Object", "Protocol", "Actor", "Value",
];
const VARIABLES: &[&str] = &[
    "x", "state", "type", "field", "sealed", "native", "class", "internal", "typed", "uses",
];
const LITERALS: &[&str] = &["1", "2.5", "\"s\"", "#a", "nil", "true", "$c"];
const BINARY: &[&str] = &["+", "-", "=:=", "++", ">>", "<", "%", "*"];
const KEYWORDS: &[&str] = &["foo:", "at:", "put:", "state:", "field:"];
const UNARY: &[&str] = &["size", "class", "foo"];

impl Gen {
    fn pick(&mut self, n: usize) -> usize {
        let choice = self.choices.get(self.used).copied().unwrap_or(0);
        self.used += 1;
        choice as usize % n
    }

    fn one_of(&mut self, words: &[&str]) {
        let word = words[self.pick(words.len())];
        self.t(word);
    }

    fn t(&mut self, token: impl Into<String>) {
        self.items.push(Item::Token(token.into()));
    }

    fn all(&mut self, tokens: &[&str]) {
        for token in tokens {
            self.t(*token);
        }
    }

    /// `count` elements, separated by commas, between `open` and `close`.
    fn list(&mut self, open: &str, close: &str, count: usize, element: fn(&mut Self, u32), d: u32) {
        self.t(open);
        for i in 0..count {
            if i > 0 {
                self.t(",");
            }
            element(self, d);
        }
        self.t(close);
    }

    fn atom(&mut self, d: u32) {
        match if d == 0 { self.pick(4) } else { self.pick(12) } {
            0 => self.t("n"),
            1 => self.one_of(LITERALS),
            2 => self.one_of(CLASSES),
            3 => self.t("self"),
            // A definition is one only where a statement starts.
            4 if self.pick(4) == 3 => {
                self.t("(");
                match self.pick(2) {
                    0 => self.all(&["Object", "subclass:", "Foo"]),
                    _ => self.all(&["Protocol", "define:", "P"]),
                }
                self.t(")");
            }
            4 => {
                self.t("(");
                self.expr(d - 1);
                self.t(")");
            }
            5..=7 => self.map(d),
            8 => {
                let count = self.pick(4);
                self.list("#(", ")", count, Self::unit, d - 1);
            }
            9 => {
                let count = 1 + self.pick(3);
                self.list("{", "}", count, Self::unit, d - 1);
            }
            10 => {
                let count = self.pick(3);
                self.list("#[", "]", count, Self::unit, d - 1);
            }
            _ => self.block(d),
        }
    }

    fn key(&mut self, d: u32) {
        match self.pick(8) {
            0..=3 => self.one_of(CLASSES),
            4 => {
                self.one_of(CLASSES);
                self.one_of(&["class", "new", "name"]);
            }
            5 if d > 0 => {
                self.t("(");
                self.expr(d - 1);
                self.t(")");
            }
            6 if d > 0 => self.list("#(", ")", 1, Self::unit, d - 1),
            _ => self.one_of(&["#a", "1", "\"k\""]),
        }
    }

    fn map(&mut self, d: u32) {
        self.t("#{");
        for i in 0..self.pick(4) {
            if i > 0 {
                self.t(",");
            }
            self.key(d - 1);
            self.t("=>");
            self.expr(d - 1);
        }
        self.t("}");
    }

    fn unit(&mut self, d: u32) {
        self.atom(d);
        if self.pick(4) == 3 {
            self.one_of(UNARY);
        }
    }

    fn binary(&mut self, d: u32) {
        self.unit(d);
        while self.pick(3) == 2 {
            self.one_of(BINARY);
            self.unit(d);
        }
    }

    fn expr(&mut self, d: u32) {
        let kind = self.pick(10);
        if kind < 5 || d == 0 {
            self.binary(d);
        } else if kind < 8 {
            self.binary(d);
            for _ in 0..=self.pick(2) {
                self.one_of(KEYWORDS);
                self.binary(d - 1);
            }
        } else if kind == 8 {
            self.all(&["n", "match:", "["]);
            for _ in 0..=self.pick(2) {
                self.one_of(&["1", "#a", "nil"]);
                self.t("->");
                self.expr(d - 1);
                self.t(";");
            }
            self.all(&["_", "->"]);
            self.expr(d - 1);
            self.t("]");
        } else {
            self.all(&["(", "n", "foo", ";", "bar", ";", "at:"]);
            self.binary(d - 1);
            self.t(")");
        }
    }

    fn block(&mut self, d: u32) {
        self.t("[");
        if self.pick(2) == 1 {
            self.t(":y");
            match self.pick(4) {
                1 => self.all(&["::", "Integer"]),
                2 => self.all(&["::", "(", "Integer", "|", "String", ")"]),
                3 => self.all(&["::", "List", "(", "Integer", ")"]),
                _ => {}
            }
            self.t("|");
        }
        for i in 0..=self.pick(2) {
            if i > 0 {
                self.t(".");
            }
            self.statement(d - 1);
        }
        self.t("]");
    }

    fn statement(&mut self, d: u32) {
        match self.pick(4) {
            1 => self.all(&["z", ":="]),
            2 => {
                self.one_of(VARIABLES);
                self.t(":=");
            }
            3 => self.t("^"),
            _ => {}
        }
        self.expr(d);
    }

    fn depth(&mut self) -> u32 {
        2 + u32::try_from(self.pick(3)).unwrap_or(0)
    }

    /// Doc comment and `@expect` lines above what starts at `indent`.
    fn above(&mut self, indent: usize) {
        let mut kind = self.pick(8);
        if indent == 0 && self.open_body && matches!(kind, 2..=4) {
            kind = 0;
        }
        if kind == 1 || kind == 3 {
            self.t("/// d");
            self.items.push(Item::Line(indent));
        }
        match kind {
            2 | 3 => self.t("@expect type"),
            4 => self.all(&["@expect", "type", ",", "dnu", "\"why\""]),
            5 => self.t("// c"),
            _ => return,
        }
        self.items.push(Item::Line(indent));
    }

    fn body(&mut self, indent: usize) {
        for i in 0..=self.pick(3) {
            let kind = self.pick(8);
            // A class body rejects an `@expect` on the method's header line,
            // so one starts a line.
            if matches!(kind, 1 | 2) {
                self.items.push(Item::Line(indent));
            } else if i > 0 {
                self.items.push(Item::Next(indent));
            }
            match kind {
                1 => {
                    self.t("@expect type");
                    self.items.push(Item::Line(indent));
                }
                2 => self.t("@expect type."),
                _ => {}
            }
            let d = self.depth();
            self.statement(d);
        }
    }

    fn method(&mut self) {
        match self.pick(3) {
            0 => self.t("a"),
            1 => self.all(&["b:", "n"]),
            _ => self.all(&["+", "n"]),
        }
        self.t("=>");
        self.body(4);
    }

    fn member(&mut self) {
        self.above(2);
        match self.pick(8) {
            1 => self.t("class"),
            2 => self.t("sealed"),
            3 => return self.all(&["state:", "s", "::", "Integer", "=", "0"]),
            4 => return self.all(&["field:", "f", "=", "1"]),
            _ => {}
        }
        self.method();
    }

    fn declaration(&mut self) {
        self.above(0);
        let kind = self.pick(8);
        let after_open_body = self.open_body;
        self.open_body = matches!(kind, 0 | 3 | 4 | 6..) || (kind == 5 && after_open_body);
        match kind {
            1 | 2 => {
                if self.pick(2) == 1 && !after_open_body {
                    self.t("@expect type.");
                }
                self.t("Foo");
                if self.pick(2) == 1 {
                    self.t("class");
                }
                self.t(">>");
                self.method();
            }
            3 => {
                self.all(&["Protocol", "define:", "P"]);
                for i in 0..=self.pick(2) {
                    self.items.push(Item::Line(2));
                    let selector = ["one", "two", "three"][i];
                    if self.pick(2) == 1 {
                        self.above(2);
                        self.all(&[selector, "=>", "2"]);
                    } else {
                        self.all(&[selector, "->", "Integer"]);
                    }
                }
            }
            4 => self.all(&["type", "Num", "=", "Integer", "|", "String"]),
            5 if !after_open_body => {
                let d = self.depth();
                self.statement(d);
            }
            _ => {
                self.one_of(&["Object", "Actor"]);
                self.all(&["subclass:", "Foo"]);
                if self.pick(4) == 3 {
                    self.items.push(Item::Line(2));
                    self.above(2);
                    self.all(&["uses:", "P"]);
                }
                for _ in 0..self.pick(5) {
                    self.items.push(Item::Line(2));
                    self.member();
                }
            }
        }
    }

    fn program(mut self) -> Vec<Item> {
        for i in 0..=self.pick(4) {
            if i > 0 {
                self.items.push(Item::Line(0));
                self.items.push(Item::Line(0));
            }
            self.declaration();
        }
        self.items
    }
}

/// The text of `items`. `breaks` says where to add line breaks and comments
/// that mean nothing; with no choices left, none are added. The flag says
/// whether a blank line was added, which the formatter may keep.
fn layout(items: &[Item], breaks: &[u32]) -> (String, bool) {
    let mut blank = false;
    let mut breaks = breaks.iter().copied();
    let mut pick = move |n: u32| breaks.next().unwrap_or(0) % n;
    let mut out = String::new();
    let mut depth = 0i32;
    let mut previous = "";
    for item in items {
        match item {
            Item::Line(indent) => {
                out.push('\n');
                out.push_str(&" ".repeat(*indent));
                previous = "";
            }
            Item::Next(indent) => {
                out.push_str(match pick(3) {
                    0 => ". ",
                    1 => ".\n",
                    _ => "\n",
                });
                if out.ends_with('\n') {
                    out.push_str(&" ".repeat(*indent));
                }
                previous = "";
            }
            Item::Token(token) => {
                let token = token.as_str();
                let closes = matches!(token, ")" | "]" | "}");
                depth -= i32::from(closes);
                if !previous.is_empty() {
                    let glued = closes
                        || matches!(token, "." | "," | ";")
                        || matches!(previous, "(" | "#(" | "#{" | "{" | "[" | "#[");
                    // Inside brackets a line ends nothing, except before a
                    // keyword and, mostly, before a unary message.
                    let unbreakable = UNARY.contains(&token)
                        || matches!(token, "new" | "name")
                        || (token.ends_with(':') && token.starts_with(char::is_alphabetic));
                    let free = (depth + i32::from(closes) > 0 && !unbreakable)
                        // Outside them, a line that ends in one of these
                        // goes on.
                        || matches!(previous, "=>" | ":=")
                        || BINARY.contains(&previous)
                        || KEYWORDS.contains(&previous);
                    let line = if free { pick(8) } else { 0 };
                    match line {
                        1 => out.push('\n'),
                        2 => {
                            out.push_str("\n\n");
                            blank = true;
                        }
                        3 if depth > 0 => out.push_str(" // c\n"),
                        _ => {
                            if !glued {
                                out.push(' ');
                            }
                        }
                    }
                    if out.ends_with('\n') {
                        // Deeper than a member, or (in brackets) any column.
                        let columns = [6, 8, 0, 2, 4];
                        let choices = if depth > 0 { 5 } else { 2 };
                        out.push_str(&" ".repeat(columns[pick(choices) as usize]));
                    }
                }
                out.push_str(token);
                depth += i32::from(token.ends_with(['(', '[', '{']));
                previous = token;
            }
        }
    }
    out.push('\n');
    (out, blank)
}

fn check(choices: Vec<u32>, breaks: &[u32]) -> Result<(), TestCaseError> {
    let items = Gen {
        choices,
        used: 0,
        items: Vec::new(),
        open_body: false,
    }
    .program();
    let (compact, _) = layout(&items, &[]);
    let (broken, added_blank) = layout(&items, breaks);
    let mut trees = Vec::new();
    let mut formatted = Vec::new();
    for source in [&compact, &broken] {
        let (module, diagnostics) = parse(lex_with_eof(source));
        let error = diagnostics.iter().find(|d| d.severity == Severity::Error);
        prop_assert!(
            error.is_none(),
            "does not parse ({}):\n{source}",
            error.map(|d| d.message.as_str()).unwrap_or_default()
        );
        trees.push(ast_fingerprint(&module));
        // The formatter has no place for a comment inside an expression, and
        // says so rather than drop it.
        if source.contains(" // c") {
            continue;
        }
        let once =
            format_source(source).map_err(|e| TestCaseError::fail(format!("{e}:\n{source}")))?;
        let twice =
            format_source(&once).map_err(|e| TestCaseError::fail(format!("{e}:\n{once}")))?;
        prop_assert_eq!(&once, &twice, "formatting is not stable:\n{}", source);
        formatted.push(once);
    }
    prop_assert!(
        trees[0] == trees[1],
        "line breaks change the program:\n{compact}\n--- and ---\n{broken}"
    );
    if let [a, b] = formatted.as_slice()
        && !added_blank
    {
        prop_assert_eq!(
            a,
            b,
            "line breaks change the format:\n{}\n{}",
            compact,
            broken
        );
    }
    Ok(())
}

#[test]
fn line_breaks_change_neither_the_tree_nor_the_format() {
    let mut config = proptest_config_default();
    if std::env::var_os("PROPTEST_CASES").is_none() {
        config.cases = 256;
    }
    // A seed that the failure can name, in a random run too.
    let seed = match config.rng_seed {
        RngSeed::Fixed(seed) => seed,
        RngSeed::Random => std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map_or(0, |d| u64::from(d.subsec_nanos()) ^ d.as_secs()),
    };
    config.rng_seed = RngSeed::Fixed(seed);
    config.failure_persistence = None;
    config.max_shrink_iters = 100_000;
    let choices = || proptest::collection::vec(any::<u32>(), 0..600);
    if let Err(failure) =
        TestRunner::new(config).run(&(choices(), choices()), |(c, b)| check(c, &b))
    {
        panic!("PROPTEST_RNG_SEED={seed}\n{failure}");
    }
}
