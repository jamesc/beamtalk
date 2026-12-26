// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7117: guards in methods whose branches and later statements assign locals
//! of the same name.
//!
//! [`rewritten_guards_answer_what_the_frame_answers`] generates such methods and
//! runs each twice: as compiled, and with a `^` in a real block added, which
//! makes the method keep its non-local-return frame and be compiled as written.

use std::collections::BTreeSet;
use std::fmt::Write as _;

use super::codegen;
use super::match_fallthrough_goto::probe_results;

/// Never runs, and holds a `^` the rewrite cannot remove.
const KEEPS_THE_FRAME: &str = "x =:= #never ifTrue: [#(1) do: [:zz | ^zz]]";

const LOCALS: [&str; 3] = ["a", "b", "c"];

struct Generator {
    seed: u32,
    /// Numbers the `^`s, so that an answer names the exit taken.
    exits: usize,
}

impl Generator {
    /// Numerical Recipes' LCG: the same methods on every run.
    fn pick(&mut self, n: usize) -> usize {
        self.seed = self
            .seed
            .wrapping_mul(1_664_525)
            .wrapping_add(1_013_904_223);
        (self.seed >> 16) as usize % n
    }

    fn operand(&mut self, bound: &BTreeSet<&str>) -> String {
        let names: Vec<&str> = ["x", "y"]
            .into_iter()
            .chain(bound.iter().copied())
            .collect();
        names[self.pick(names.len())].to_string()
    }

    fn condition(&mut self, bound: &BTreeSet<&str>) -> String {
        let left = self.operand(bound);
        let op = ["=:=", "=/="][self.pick(2)];
        format!("{left} {op} {}", self.pick(4))
    }

    fn assignment(&mut self, bound: &mut BTreeSet<&'static str>) -> String {
        let name = LOCALS[self.pick(LOCALS.len())];
        let value = format!("{{{}, {}}}", self.operand(bound), self.pick(4));
        bound.insert(name);
        format!("{name} := {value}")
    }

    /// `^` with everything bound here.
    fn exit(&mut self, bound: &BTreeSet<&str>) -> String {
        self.exits += 1;
        let values: Vec<&str> = bound.iter().copied().collect();
        format!("^{{{}, #({})}}", self.exits, values.join(", "))
    }

    /// The statements of a returning block, which sees `bound`.
    fn returning(&mut self, bound: &BTreeSet<&'static str>, depth: usize) -> String {
        let mut bound = bound.clone();
        let mut body = self.statements(&mut bound, depth);
        body.push(self.exit(&bound));
        body.join(". ")
    }

    fn statements(&mut self, bound: &mut BTreeSet<&'static str>, depth: usize) -> Vec<String> {
        let mut out = Vec::new();
        for _ in 0..self.pick(4) {
            out.push(match self.pick(if depth == 0 { 4 } else { 8 }) {
                0..=2 => self.assignment(bound),
                // A conditional that rebinds what is bound outside it.
                3 => {
                    let condition = self.condition(bound);
                    let block = self.assignment(&mut bound.clone());
                    format!("{condition} ifTrue: [{block}]")
                }
                kind => {
                    let condition = self.condition(bound);
                    let leave = self.returning(bound, depth - 1);
                    let nilable = self.operand(bound);
                    let stay = self.assignment(&mut bound.clone());
                    match kind {
                        4 => format!("{condition} ifFalse: [{leave}]"),
                        5 => format!("{nilable} ifNil: [{leave}]"),
                        6 => format!("{condition} ifTrue: [{leave}] ifFalse: [{stay}]"),
                        _ => format!("{condition} ifTrue: [{leave}]"),
                    }
                }
            });
        }
        out
    }
}

#[test]
fn rewritten_guards_answer_what_the_frame_answers() {
    const METHODS: usize = 150;
    const VALUES: [&str; 5] = ["0", "1", "2", "3", "nil"];
    let mut generator = Generator {
        seed: 7117,
        exits: 0,
    };
    let mut src = "Object subclass: Foo\n".to_string();
    for m in 0..METHODS {
        let mut bound = BTreeSet::new();
        let mut body = generator.statements(&mut bound, 2);
        // At least one guard, with statements after it.
        let condition = generator.condition(&bound);
        let leave = generator.returning(&bound, 1);
        body.push(format!("{condition} ifTrue: [{leave}]"));
        body.extend(generator.statements(&mut bound, 2));
        let last = generator.exit(&bound);
        body.push(last.trim_start_matches('^').to_string());
        let body = body.join("\n    ");
        writeln!(src, "\n  plain{m}: x and: y =>\n    {body}").expect("write to String");
        writeln!(
            src,
            "\n  frame{m}: x and: y =>\n    {KEEPS_THE_FRAME}\n    {body}"
        )
        .expect("write to String");
    }
    let core = codegen(&src);
    let has_frame = |name: &str| {
        let at = core
            .find(&format!("'__method_{name}:and:'/3 = "))
            .unwrap_or_else(|| panic!("{name} is generated"));
        let rest = &core[at..];
        rest[..rest.find("\n\n").unwrap_or(rest.len())].contains("make_ref")
    };
    let rewritten = (0..METHODS)
        .filter(|m| !has_frame(&format!("plain{m}")))
        .count();
    assert!((0..METHODS).all(|m| has_frame(&format!("frame{m}"))));
    assert!(
        rewritten > METHODS / 4 && rewritten < METHODS,
        "{rewritten} of {METHODS} methods have no frame"
    );

    let names: Vec<(String, String)> = ["plain", "frame"]
        .iter()
        .flat_map(|name| {
            (0..METHODS).flat_map(move |m| {
                VALUES.iter().flat_map(move |x| {
                    VALUES.iter().map(move |y| {
                        (
                            format!("__method_{name}{m}:and:"),
                            format!("[#{{}}, {x}, {y}]"),
                        )
                    })
                })
            })
        })
        .collect();
    let probes: Vec<(&str, String)> = names
        .iter()
        .map(|(name, args)| (name.as_str(), args.clone()))
        .collect();
    let Some(results) = probe_results("test", &core, &probes) else {
        return;
    };
    let (plain, frame) = results.split_at(results.len() / 2);
    let mut answers = BTreeSet::new();
    for (i, (one, other)) in plain.iter().zip(frame).enumerate() {
        assert_eq!(one, other, "{} {}\n{src}", names[i].0, names[i].1);
        assert!(
            !one.contains("EXIT"),
            "{} {}: {one}",
            names[i].0,
            names[i].1
        );
        answers.insert(one);
    }
    assert!(answers.len() > 300, "too few exits: {}", answers.len());
}
