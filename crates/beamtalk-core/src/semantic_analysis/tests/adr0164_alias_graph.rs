// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0164 phase 3: the alias reference graph's components and the §3
//! checks on recursive aliases (guardedness, regularity, restricted
//! operators), with the messages of § Error examples. Since phase 4b, a
//! recursive alias the checks accept is accepted unless its component has
//! parameters (phase 7).
//!
//! The property test at the end generates random alias graphs and checks the
//! verdicts against an oracle that does not share the checker's code: it
//! unfolds references by substitution to decide guardedness, and judges
//! regularity on the written references.

use super::*;
use crate::semantic_analysis::alias_graph::{AliasGraph, AliasProblem, check_alias_infos};
use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::consulted::ConsultedScope;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::Severity;

fn parse_module(src: &str) -> crate::ast::Module {
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, diagnostics) = crate::source_analysis::parse(tokens);
    assert!(diagnostics.is_empty(), "parse diagnostics: {diagnostics:?}");
    module
}

fn errors(src: &str) -> Vec<String> {
    analyse(&parse_module(src))
        .diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .map(|d| d.message.to_string())
        .collect()
}

const NOT_YET: &str = "recursive type aliases with parameters are not supported yet";

fn not_yet(chain: &str) -> String {
    format!("type alias cycle: {chain}: {NOT_YET}")
}

// --- 3a: guardedness ----------------------------------------------------

#[test]
fn unguarded_self_reference_shows_the_path() {
    assert_eq!(
        errors("type Loop = Loop | Integer\n"),
        vec!["type alias cycle: `Loop` \u{2192} `Loop` is not guarded by a type constructor"]
    );
}

#[test]
fn unguarded_error_carries_the_hint() {
    let module = parse_module("type Loop = Loop | Integer\n");
    let diags = analyse(&module).diagnostics.clone();
    let hint = diags[0].hint.as_deref().unwrap_or_default().to_string();
    assert_eq!(
        hint,
        "put the recursive reference inside a generic type, e.g. `List(Loop)`"
    );
}

#[test]
fn a_parametric_alias_does_not_guard() {
    assert_eq!(
        errors(
            "type Option(T) = T | Nil\n\
             type Ab = Bc | Integer\n\
             type Bc = Option(Ab)\n"
        ),
        vec![
            "type alias cycle: `Ab` \u{2192} `Bc` \u{2192} `Ab` is not guarded by a type \
             constructor (`Option` is an alias, so it does not guard)"
        ]
    );
}

#[test]
fn checks_run_after_non_recursive_expansion() {
    // `type A = Option(A)` is checked as `A | Nil`.
    assert_eq!(
        errors("type Option(T) = T | Nil\ntype Ax = Option(Ax)\n"),
        vec![
            "type alias cycle: `Ax` \u{2192} `Ax` is not guarded by a type constructor \
             (`Option` is an alias, so it does not guard)"
        ]
    );
    // A non-recursive alias whose body is a constructor does guard.
    assert_eq!(
        errors("type Wrap(T) = List(T)\ntype Ax = Integer | Wrap(Ax)\n"),
        Vec::<String>::new()
    );
}

#[test]
fn guarded_recursion_without_parameters_is_accepted() {
    for src in [
        "type Ok = Integer | List(Ok)\n",
        "type JsonTree = Nil | Integer | List(JsonTree) | Dictionary(String, JsonTree)\n",
        "type Tnode = #{#children => List(Tnode)}\n",
        "type Linked = #{#next => Linked | Nil}\n",
        "type Kx = Integer | (List(Kx) & Printable)\n",
    ] {
        assert_eq!(errors(src), Vec::<String>::new(), "{src}");
    }
}

#[test]
fn recursion_through_block_is_guarded() {
    // ADR 0164 §5: the SICP component, whose only cycle passes through Block.
    let src = "type SchemeExpr = Symbol | List(SchemeExpr) | Integer | Nil\n\
               type SchemePrimitive = Block(List(SchemeValue), SchemeValue)\n\
               type SchemeValue = SchemeExpr | String | SchemePrimitive\n";
    assert_eq!(errors(src), Vec::<String>::new());
}

#[test]
fn another_components_alias_is_judged_by_where_it_puts_its_parameter() {
    // `Other` exposes its parameter, so `Ax = Other(Ax)` unfolds to
    // `Ax | List(Other(Ax))`: unguarded.
    assert_eq!(
        errors(
            "type Other(T) = T | List(Other(T))\n\
             type Ax = Other(Ax)\n"
        ),
        vec![
            not_yet("`Other` \u{2192} `Other`"),
            "type alias cycle: `Ax` \u{2192} `Ax` is not guarded by a type constructor \
             (`Other` is an alias, so it does not guard)"
                .to_string(),
        ]
    );
    // Here `Other` keeps its parameter inside `List`: guarded.
    assert_eq!(
        errors(
            "type Other(T) = Integer | List(T) | List(Other(T))\n\
             type Ax = Other(Ax)\n"
        ),
        vec![not_yet("`Other` \u{2192} `Other`")]
    );
}

// --- 3b: regularity -----------------------------------------------------

#[test]
fn regular_recursion_is_accepted() {
    for (src, chain) in [
        (
            "type Tree(T) = T | List(Tree(T))\n",
            "`Tree` \u{2192} `Tree`",
        ),
        (
            "type Swap(A, B) = Tuple(A, B) | List(Swap(B, A))\n",
            "`Swap` \u{2192} `Swap`",
        ),
        (
            "type Same(A, B) = Tuple(A, B) | List(Same(A, A))\n",
            "`Same` \u{2192} `Same`",
        ),
        (
            "type Id(X) = X\ntype Tree(T) = T | List(Tree(Id(T)))\n",
            "`Tree` \u{2192} `Tree`",
        ),
    ] {
        assert_eq!(errors(src), vec![not_yet(chain)], "{src}");
    }
}

#[test]
fn a_growing_argument_is_rejected() {
    // `Nest(List(T))` is also on the spine, so it is unguarded as well.
    assert_eq!(
        errors("type Nest(T) = T | Nest(List(T))\n"),
        vec![
            "type alias cycle: `Nest` \u{2192} `Nest` is not guarded by a type constructor",
            "recursive reference `Nest(List(T))`: each argument must be a parameter of \
             `Nest`, written bare (`List(T)` is not); for example `Nest(T)`",
        ]
    );
    assert_eq!(
        errors("type Nest(T) = T | List(Nest(List(T)))\n"),
        vec![
            "recursive reference `Nest(List(T))`: each argument must be a parameter of \
             `Nest`, written bare (`List(T)` is not); for example `Nest(T)`"
        ]
    );
}

#[test]
fn a_class_argument_is_rejected() {
    assert_eq!(
        errors("type Tree(T) = T | List(Tree(Integer))\n"),
        vec![
            "recursive reference `Tree(Integer)`: each argument must be a parameter of \
             `Tree`, written bare (`Integer` is not); for example `Tree(T)`"
        ]
    );
}

#[test]
fn a_reference_missing_its_arguments_is_rejected() {
    assert_eq!(
        errors("type Tree2(T) = T | List(Tree2)\n"),
        vec![
            "recursive reference `Tree2` needs 1 argument, a parameter of `Tree2` written \
             bare: `Tree2(T)`"
        ]
    );
    assert_eq!(
        errors("type Pair(A, B) = Tuple(A, B) | List(Pair(A))\n"),
        vec![
            "recursive reference `Pair(A)` needs 2 arguments, each a parameter of `Pair` \
             written bare: `Pair(A, B)`"
        ]
    );
}

#[test]
fn arguments_to_an_alias_without_parameters_are_rejected() {
    assert_eq!(
        errors("type Tree = Integer | List(Tree(Integer))\n"),
        vec!["recursive reference `Tree(Integer)` takes no arguments: `Tree`"]
    );
}

#[test]
fn a_member_without_parameters_cannot_pass_one_on() {
    assert_eq!(
        errors(
            "type Ax = Integer | List(Bx)\n\
             type Bx(T) = T | List(Ax)\n"
        ),
        vec![
            "recursive reference `Bx` needs 1 argument, a parameter of `Ax` written bare, \
             and `Ax` has no type parameters"
        ]
    );
    assert_eq!(
        errors(
            "type Ax = Integer | List(Bx(Integer))\n\
             type Bx(T) = T | List(Ax)\n"
        ),
        vec![
            "recursive reference `Bx(Integer)`: each argument must be a parameter of `Ax`, \
             written bare (`Integer` is not)"
        ]
    );
}

// --- 3c: restricted operators and forms ---------------------------------

#[test]
fn a_member_on_the_right_of_difference_is_rejected() {
    assert_eq!(
        errors("type NotList = Object \\ List(NotList)\n"),
        vec!["a recursive alias cannot appear on the right of `\\` (in `NotList`)"]
    );
}

#[test]
fn a_member_as_a_direct_set_operand_is_rejected() {
    // `Both & Printable` is also on the spine, so it is unguarded as well.
    assert_eq!(
        errors("type Both = List(Both) | (Both & Printable)\n"),
        vec![
            "type alias cycle: `Both` \u{2192} `Both` is not guarded by a type constructor",
            "`Both` is used directly as an operand of `&` in its own definition; put it \
             inside a generic type",
        ]
    );
    assert_eq!(
        errors("type Minus = Integer | (List(Minus) \\ Nil) | ((Minus | Nil) \\ Nil)\n"),
        vec![
            "type alias cycle: `Minus` \u{2192} `Minus` is not guarded by a type constructor",
            "`Minus` is used directly as an operand of `\\` in its own definition; put it \
             inside a generic type",
        ]
    );
}

#[test]
fn self_in_a_recursive_body_is_rejected() {
    assert_eq!(
        errors("type Chain = Self | List(Chain)\n"),
        vec!["`Self` cannot be used in the recursive type alias `Chain`"]
    );
}

// --- Entry points and the consulted closure -----------------------------

fn alias_info(src: &str) -> AliasInfo {
    AliasRegistry::from_source_text(src).expect("an alias declaration")
}

#[test]
fn seeding_runs_the_checks() {
    let mut registry = AliasRegistry::new();
    let diags = registry.add_pre_loaded(
        vec![
            alias_info("type Ab = Bc | Integer"),
            alias_info("type Bc = Ab | Symbol"),
        ],
        &ClassHierarchy::with_builtins(),
        &ProtocolRegistry::new(),
        None,
    );
    let messages: Vec<_> = diags.iter().map(|d| d.message.to_string()).collect();
    assert_eq!(
        messages,
        vec![
            "type alias cycle: `Ab` \u{2192} `Bc` \u{2192} `Ab` is not guarded by a type constructor"
        ]
    );
}

#[test]
fn a_seeded_single_alias_problem_names_its_file() {
    let mut chain = alias_info("type Chain = Self | List(Chain)");
    chain.file = Some("src/chain.bt".into());
    let mut loop_ = alias_info("type Loop = Loop | Integer");
    loop_.file = Some("src/loop.bt".into());
    let mut registry = AliasRegistry::new();
    let seeded = registry.add_pre_loaded_attributed(
        vec![std::sync::Arc::new(chain), std::sync::Arc::new(loop_)],
        &ClassHierarchy::with_builtins(),
        &ProtocolRegistry::new(),
        None,
    );
    let attributed: Vec<(Option<&str>, Option<&str>)> = seeded
        .iter()
        .map(|s| (s.alias.as_deref(), s.file.as_deref()))
        .collect();
    // `Chain`'s `Self` is about `Chain`; the unguarded cycle names a path, and
    // is reported where that path starts.
    assert!(
        attributed.contains(&(Some("Chain"), Some("src/chain.bt"))),
        "{seeded:?}"
    );
    assert!(
        attributed.contains(&(None, Some("src/loop.bt"))),
        "{seeded:?}"
    );
    assert_eq!(attributed.len(), 2, "{seeded:?}");
}

#[test]
fn redefinition_runs_the_checks_and_keeps_the_old_binding() {
    let hierarchy = ClassHierarchy::with_builtins();
    let protocols = ProtocolRegistry::new();
    let mut registry = AliasRegistry::new();
    let _ = registry.register_module(
        &parse_module("type Chain = Integer\n"),
        &hierarchy,
        &protocols,
    );
    let module = parse_module("type Chain = Self | List(Chain)\n");
    let diags = registry.redefine_alias(&module.type_aliases[0], &hierarchy, &protocols);
    let messages: Vec<_> = diags.iter().map(|d| d.message.to_string()).collect();
    assert_eq!(
        messages,
        vec!["`Self` cannot be used in the recursive type alias `Chain`"]
    );
    assert_eq!(
        crate::semantic_analysis::class_hierarchy::DeclaredType::from(
            &registry.get("Chain").expect("kept").annotation
        )
        .to_string(),
        "Integer"
    );
}

#[test]
fn deciding_recursion_records_the_whole_reference_closure() {
    let mut registry = AliasRegistry::new();
    for src in [
        "type Ax = Bx | Integer",
        "type Bx = List(Cx)",
        "type Cx = Integer",
        "type Dx = Integer",
        "type Ex = List(Ex)",
    ] {
        registry.register_test_alias(alias_info(src));
    }
    let scope = ConsultedScope::begin();
    assert!(!registry.is_recursive("Ax"));
    let surface = scope.finish();
    for name in ["Ax", "Bx", "Cx"] {
        assert!(surface.names.contains(name), "{name}: {:?}", surface.names);
    }
    assert!(!surface.names.contains("Dx"), "{:?}", surface.names);
    assert!(!surface.names.contains("Ex"), "{:?}", surface.names);
    assert!(registry.is_recursive("Ex"));
}

#[test]
fn a_cached_recursion_answer_records_the_same_closure() {
    // The answer is computed once per table (handover: building the graph
    // on every expansion step was quadratic), but every analysis that asks
    // must still record the closure the decision read.
    let mut registry = AliasRegistry::new();
    for src in [
        "type Ax = Bx | Integer",
        "type Bx = List(Cx)",
        "type Cx = Integer",
    ] {
        registry.register_test_alias(alias_info(src));
    }
    let first = ConsultedScope::begin();
    assert!(!registry.is_recursive("Ax"));
    let first = first.finish();
    let second = ConsultedScope::begin();
    assert!(!registry.is_recursive("Ax"));
    let second = second.finish();
    assert_eq!(first.names, second.names);
    assert!(second.names.contains("Cx"), "{:?}", second.names);

    // A change to the table drops the cached answer.
    registry.register_test_alias(alias_info("type Cx = List(Ax)"));
    assert!(registry.is_recursive("Ax"));
}

#[test]
fn an_expansion_too_large_to_check_is_rejected_not_passed() {
    // `Dn` names `Dn-1` twice, so expanding `D17` visits 2^17 references:
    // past the walk's budget. The unguarded `Rx` cycle sits behind it, so a
    // walk that gave up silently would see no problem at all.
    let mut infos = vec![alias_info("type D0 = Integer")];
    for i in 1..=17 {
        infos.push(alias_info(&format!(
            "type D{i} = D{} | List(D{})",
            i - 1,
            i - 1
        )));
    }
    infos.push(alias_info("type Rx = D17 | Rx"));
    let (_, reports) = check_alias_infos(&infos);
    assert_eq!(reports.len(), 1, "{reports:?}");
    assert_eq!(
        reports[0].problems,
        vec![AliasProblem::TooLarge { alias: "Rx".into() }]
    );
}

#[test]
fn a_component_reading_an_unfinished_summary_is_too_large_too() {
    // `Big(T)` exposes `T`, but its summary never finishes: `D17` exhausts
    // the walk first. `Ux = Big(Ux)` is unguarded through it, and must not be
    // judged against the unfinished (empty) summary.
    let mut infos = vec![alias_info("type D0 = Integer")];
    for i in 1..=17 {
        infos.push(alias_info(&format!(
            "type D{i} = D{} | List(D{})",
            i - 1,
            i - 1
        )));
    }
    infos.push(alias_info("type Big(T) = D17 | T | List(Big(T))"));
    infos.push(alias_info("type Ux = Big(Ux)"));
    let (_, reports) = check_alias_infos(&infos);
    let problems: Vec<_> = reports.iter().map(|r| r.problems.clone()).collect();
    assert_eq!(
        problems,
        vec![
            vec![AliasProblem::TooLarge {
                alias: "Big".into()
            }],
            vec![AliasProblem::TooLarge { alias: "Ux".into() }],
        ]
    );
}

#[test]
fn naming_an_unfinished_alias_without_arguments_keeps_the_real_verdict() {
    // `Big` takes no parameters, so `Node2` never reads its unfinished
    // summary: `Node2` gets its own verdict (accepted by §3), not TooLarge.
    let mut infos = vec![alias_info("type D0 = Integer")];
    for i in 1..=17 {
        infos.push(alias_info(&format!(
            "type D{i} = D{} | List(D{})",
            i - 1,
            i - 1
        )));
    }
    infos.push(alias_info("type Big = D17 | List(Big)"));
    infos.push(alias_info("type Node2 = Integer | List(Node2) | Big"));
    let (_, reports) = check_alias_infos(&infos);
    let problems: Vec<_> = reports.iter().map(|r| r.problems.clone()).collect();
    assert_eq!(
        problems,
        vec![
            vec![AliasProblem::TooLarge {
                alias: "Big".into()
            }],
            vec![]
        ]
    );
}

#[test]
fn non_recursive_aliases_are_untouched() {
    assert_eq!(
        errors(
            "type Option(T) = T | Nil\n\
             type Table(V) = Dictionary(String, V)\n\
             type Deep = Option(Table(Option(Integer)))\n\
             type Mixed = (Integer | String) & Printable\n"
        ),
        Vec::<String>::new()
    );
}

/// A package with a very long chain of aliases must not overflow the stack
/// while the graph is walked, and the components still come dependencies
/// first (the chain's tail first).
#[test]
fn a_very_deep_alias_chain_does_not_overflow_the_stack() {
    const DEPTH: usize = 100_000;
    let aliases: Vec<AliasInfo> = (0..DEPTH)
        .map(|i| {
            let rhs = if i + 1 == DEPTH {
                "Integer".to_string()
            } else {
                format!("A{}", i + 1)
            };
            alias_info(&format!("type A{i} = {rhs}\n"))
        })
        .collect();
    let (graph, reports) = check_alias_infos(&aliases);
    assert!(reports.is_empty(), "no alias of a chain is recursive");
    let components = graph.components();
    assert_eq!(components.len(), DEPTH);
    assert!(components.iter().all(|c| !c.recursive));
    let order: Vec<String> = components
        .iter()
        .map(|c| c.members[0].to_string())
        .collect();
    let expected: Vec<String> = (0..DEPTH).rev().map(|i| format!("A{i}")).collect();
    assert_eq!(order, expected);
}

/// A recursive alias over a very long chain of non-recursive aliases must
/// not overflow the stack in the position or regularity walks: they expand
/// the chain one alias per level, so they fail closed with `TooLarge` once
/// the nesting passes their depth limit.
#[test]
fn a_recursive_alias_over_a_very_deep_chain_does_not_overflow_the_stack() {
    const DEPTH: usize = 100_000;
    let mut aliases: Vec<AliasInfo> = vec![alias_info("type R = A0 | Array(R)\n")];
    aliases.extend((0..DEPTH).map(|i| {
        let rhs = if i + 1 == DEPTH {
            "Integer".to_string()
        } else {
            format!("A{}", i + 1)
        };
        alias_info(&format!("type A{i} = {rhs}\n"))
    }));
    let (_graph, reports) = check_alias_infos(&aliases);
    assert!(
        reports
            .iter()
            .flat_map(|r| &r.problems)
            .any(|p| matches!(p, AliasProblem::TooLarge { .. })),
        "the walk past the depth limit is rejected as too large: {reports:?}"
    );
}

/// `A0 -> A1 -> ... -> Integer`, `len` aliases long, after `head`.
fn chain_of(head: &str, len: usize) -> Vec<AliasInfo> {
    let mut aliases = vec![alias_info(head)];
    aliases.extend((0..len).map(|i| {
        let rhs = if i + 1 == len {
            "Integer".to_string()
        } else {
            format!("A{}", i + 1)
        };
        alias_info(&format!("type A{i} = {rhs}\n"))
    }));
    aliases
}

fn too_large(reports: &[crate::semantic_analysis::alias_graph::ComponentReport]) -> bool {
    reports
        .iter()
        .flat_map(|r| &r.problems)
        .any(|p| matches!(p, AliasProblem::TooLarge { .. }))
}

/// A chain just under the depth limit is still checked and accepted; one
/// well past it is not. Pins the limit against off-by-one changes.
#[test]
fn a_chain_just_under_the_depth_limit_is_accepted() {
    let (_g, reports) = check_alias_infos(&chain_of("type R = A0 | Array(R)\n", 200));
    assert!(!too_large(&reports), "{reports:?}");
    assert!(reports.iter().all(|r| r.problems.is_empty()), "{reports:?}");
}

/// The regularity walk's own guards: `R`'s parameter is unused, so the
/// position walk never reads the argument `A0`, but the bare-parameter test
/// of the regularity walk expands its whole chain.
#[test]
fn the_regularity_walk_fails_closed_on_a_deep_argument_chain() {
    let (_g, reports) = check_alias_infos(&chain_of("type R(T) = Array(R(A0))\n", 100_000));
    assert!(too_large(&reports), "{reports:?}");
}

// --- Property test: §3 accepts exactly the guarded, regular graphs ------

mod generated {
    use std::collections::HashSet;
    use std::fmt::Write as _;

    use proptest::prelude::*;

    use super::*;

    /// The non-recursive helpers every generated graph can use.
    const HELPERS: &str = "type Idw(X) = X\ntype Wrap(X) = List(X)\ntype Opt(X) = X | Nil\n";
    const NAMES: [&str; 4] = ["Ga", "Gb", "Gc", "Gd"];
    const PARAMS: [&str; 2] = ["T", "U"];

    #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
    enum Helper {
        Idw,
        Wrap,
        Opt,
    }

    /// A right-hand side, in the oracle's own representation.
    #[derive(Debug, Clone, PartialEq, Eq, Hash)]
    enum G {
        Class(&'static str),
        /// A parameter of the alias whose body this is.
        Param(usize),
        /// An argument of the root reference the oracle starts from.
        Hole(usize),
        List(Box<G>),
        Dict(Box<G>),
        Shape(Box<G>),
        Union(Vec<G>),
        /// A generated alias with arguments (none: the bare name).
        Ref(usize, Vec<G>),
        Help(Helper, Box<G>),
    }

    fn render(g: &G, nested: bool) -> String {
        match g {
            G::Class(c) => (*c).to_string(),
            G::Param(i) => PARAMS[*i].to_string(),
            G::Hole(_) => unreachable!("holes are never rendered"),
            G::List(x) => format!("List({})", render(x, false)),
            G::Dict(x) => format!("Dictionary(String, {})", render(x, false)),
            G::Shape(x) => format!("#{{#k => {}}}", render(x, false)),
            G::Union(ms) => {
                let inner = ms
                    .iter()
                    .map(|m| render(m, true))
                    .collect::<Vec<_>>()
                    .join(" | ");
                if nested { format!("({inner})") } else { inner }
            }
            G::Ref(j, args) if args.is_empty() => NAMES[*j].to_string(),
            G::Ref(j, args) => format!(
                "{}({})",
                NAMES[*j],
                args.iter()
                    .map(|a| render(a, false))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            G::Help(h, x) => format!("{h:?}({})", render(x, false)),
        }
    }

    #[derive(Debug, Clone)]
    struct Graph {
        params: Vec<usize>,
        bodies: Vec<G>,
    }

    impl Graph {
        fn source(&self) -> String {
            let mut src = HELPERS.to_string();
            for (i, body) in self.bodies.iter().enumerate() {
                let params = if self.params[i] == 0 {
                    String::new()
                } else {
                    format!("({})", PARAMS[..self.params[i]].join(", "))
                };
                let _ = writeln!(src, "type {}{params} = {}", NAMES[i], render(body, false));
            }
            src
        }
    }

    fn term(params: usize, arities: Vec<usize>) -> impl Strategy<Value = G> {
        let n = arities.len();
        let mut leaves: Vec<BoxedStrategy<G>> = vec![
            prop_oneof![Just(G::Class("Integer")), Just(G::Class("String"))].boxed(),
            (0..n).prop_map(|j| G::Ref(j, vec![])).boxed(),
        ];
        if params > 0 {
            leaves.push((0..params).prop_map(G::Param).boxed());
            leaves.push((0..params).prop_map(G::Param).boxed());
        }
        let leaf = proptest::strategy::Union::new(leaves);
        leaf.prop_recursive(3, 24, 3, move |inner| {
            let arities = arities.clone();
            let reference = (0..arities.len()).prop_flat_map(move |j| {
                let arity = arities[j];
                let count = prop_oneof![4 => Just(arity), 1 => 0..=2usize];
                (Just(j), count)
            });
            prop_oneof![
                1 => inner.clone().prop_map(|x| G::List(Box::new(x))),
                1 => inner.clone().prop_map(|x| G::Dict(Box::new(x))),
                1 => inner.clone().prop_map(|x| G::Shape(Box::new(x))),
                1 => prop::collection::vec(inner.clone(), 2..=3).prop_map(G::Union),
                1 => (
                    prop_oneof![Just(Helper::Idw), Just(Helper::Wrap), Just(Helper::Opt)],
                    inner.clone()
                )
                    .prop_map(|(h, x)| G::Help(h, Box::new(x))),
                3 => (reference, prop::collection::vec(inner, 2))
                    .prop_map(|((j, count), args)| {
                        let args = (0..count).map(|k| args[k % 2].clone()).collect();
                        G::Ref(j, args)
                    }),
            ]
        })
    }

    fn graph() -> impl Strategy<Value = Graph> {
        prop::collection::vec(0..=2usize, 1..=NAMES.len()).prop_flat_map(|params| {
            let bodies: Vec<_> = params.iter().map(|&p| term(p, params.clone())).collect();
            (Just(params), bodies).prop_map(|(params, bodies)| Graph { params, bodies })
        })
    }

    // --- The oracle --------------------------------------------------------

    fn subst(g: &G, args: &[G]) -> G {
        match g {
            G::Param(i) => args.get(*i).cloned().unwrap_or(G::Class("Dynamic")),
            G::Class(_) | G::Hole(_) => g.clone(),
            G::List(x) => G::List(Box::new(subst(x, args))),
            G::Dict(x) => G::Dict(Box::new(subst(x, args))),
            G::Shape(x) => G::Shape(Box::new(subst(x, args))),
            G::Union(ms) => G::Union(ms.iter().map(|m| subst(m, args)).collect()),
            G::Ref(j, xs) => G::Ref(*j, xs.iter().map(|x| subst(x, args)).collect()),
            G::Help(h, x) => G::Help(*h, Box::new(subst(x, args))),
        }
    }

    fn unfold(graph: &Graph, g: &G) -> G {
        match g {
            G::Ref(j, args) => subst(&graph.bodies[*j], args),
            G::Help(Helper::Idw, x) => (**x).clone(),
            G::Help(Helper::Wrap, x) => G::List(x.clone()),
            G::Help(Helper::Opt, x) => G::Union(vec![(**x).clone(), G::Class("Nil")]),
            other => other.clone(),
        }
    }

    /// The alias references at the top of `g`, outside every constructor.
    fn spine(g: &G, out: &mut Vec<G>) {
        match g {
            G::Union(ms) => ms.iter().for_each(|m| spine(m, out)),
            G::Ref(..) | G::Help(..) => out.push(g.clone()),
            _ => {}
        }
    }

    fn size(g: &G) -> usize {
        1 + match g {
            G::List(x) | G::Dict(x) | G::Shape(x) | G::Help(_, x) => size(x),
            G::Union(xs) | G::Ref(_, xs) => xs.iter().map(size).sum(),
            G::Class(_) | G::Param(_) | G::Hole(_) => 0,
        }
    }

    /// Whether unfolding `Ga(holes...)` at the top ever stops meeting alias
    /// references: the head-normal form of ADR 0164 §4 exists. A guarded
    /// graph gets there in a few rounds with small terms; an unfolding that
    /// is still going after 64 rounds, or whose frontier or terms keep
    /// growing (an irregular unguarded reference doubles its arguments each
    /// round), never does.
    fn unfolds_to_a_constructor(graph: &Graph, alias: usize) -> bool {
        let root = G::Ref(alias, (0..graph.params[alias]).map(G::Hole).collect());
        let mut frontier = vec![root];
        for _ in 0..64 {
            let mut next = Vec::new();
            let mut seen = HashSet::new();
            for r in &frontier {
                let mut found = Vec::new();
                spine(&unfold(graph, r), &mut found);
                for f in found {
                    if size(&f) > 2000 {
                        return false;
                    }
                    if seen.insert(f.clone()) {
                        next.push(f);
                    }
                }
            }
            if next.is_empty() {
                return true;
            }
            if next.len() > 4096 {
                return false;
            }
            frontier = next;
        }
        false
    }

    fn named(g: &G, out: &mut Vec<usize>) {
        match g {
            G::Ref(j, args) => {
                out.push(*j);
                for a in args {
                    named(a, out);
                }
            }
            G::List(x) | G::Dict(x) | G::Shape(x) | G::Help(_, x) => named(x, out),
            G::Union(ms) => ms.iter().for_each(|m| named(m, out)),
            G::Class(_) | G::Param(_) | G::Hole(_) => {}
        }
    }

    /// `reach[i][j]`: a path of one or more references leads from `i` to `j`.
    fn reachability(graph: &Graph) -> Vec<Vec<bool>> {
        let n = graph.bodies.len();
        let mut reach = vec![vec![false; n]; n];
        for (i, body) in graph.bodies.iter().enumerate() {
            let mut out = Vec::new();
            named(body, &mut out);
            for j in out {
                reach[i][j] = true;
            }
        }
        for k in 0..n {
            for i in 0..n {
                for j in 0..n {
                    if reach[i][k] && reach[k][j] {
                        reach[i][j] = true;
                    }
                }
            }
        }
        reach
    }

    struct Regularity<'g> {
        graph: &'g Graph,
        reach: &'g [Vec<bool>],
        alias: usize,
    }

    impl Regularity<'_> {
        fn recursive(&self, j: usize) -> bool {
            self.reach[j][j]
        }

        fn same(&self, j: usize) -> bool {
            self.reach[self.alias][j] && self.reach[j][self.alias]
        }

        fn bare(&self, g: &G) -> bool {
            match g {
                G::Param(_) => true,
                G::Help(Helper::Idw, x) => self.bare(x),
                G::Ref(j, args) if !self.recursive(*j) => {
                    self.bare(&subst(&self.graph.bodies[*j], args))
                }
                _ => false,
            }
        }

        /// Whether every same-component reference in `g`, with the
        /// non-recursive aliases expanded, passes bare parameters, all of them.
        fn regular(&self, g: &G) -> bool {
            match g {
                G::Ref(j, args) if self.same(*j) => {
                    args.len() == self.graph.params[*j] && args.iter().all(|a| self.bare(a))
                }
                G::Ref(j, args) if self.recursive(*j) => args.iter().all(|a| self.regular(a)),
                G::Ref(j, args) => self.regular(&subst(&self.graph.bodies[*j], args)),
                G::List(x) | G::Dict(x) | G::Shape(x) | G::Help(_, x) => self.regular(x),
                G::Union(ms) => ms.iter().all(|m| self.regular(m)),
                G::Class(_) | G::Param(_) | G::Hole(_) => true,
            }
        }
    }

    /// The oracle's verdict on a graph: (has a recursive alias, unguarded,
    /// irregular, has a recursive alias with parameters).
    fn verdict(graph: &Graph) -> (bool, bool, bool, bool) {
        let reach = reachability(graph);
        let n = graph.bodies.len();
        let recursive = (0..n).any(|i| reach[i][i]);
        let unguarded = (0..n).any(|i| !unfolds_to_a_constructor(graph, i));
        let irregular = (0..n).any(|i| {
            reach[i][i]
                && !Regularity {
                    graph,
                    reach: &reach,
                    alias: i,
                }
                .regular(&graph.bodies[i])
        });
        let parametric = (0..n).any(|i| reach[i][i] && graph.params[i] > 0);
        (recursive, unguarded, irregular, parametric)
    }

    #[test]
    fn the_generator_covers_every_verdict() {
        use proptest::strategy::ValueTree;
        use proptest::test_runner::TestRunner;
        let mut runner = TestRunner::deterministic();
        let strategy = graph();
        let mut seen: HashSet<&str> = HashSet::new();
        for _ in 0..500 {
            let graph = strategy.new_tree(&mut runner).expect("a graph").current();
            let (recursive, unguarded, irregular, parametric) = verdict(&graph);
            seen.insert(match (recursive, unguarded, irregular) {
                (false, _, _) => "no recursion",
                (true, false, false) if parametric => "accepted, with parameters",
                (true, false, false) => "accepted, without parameters",
                (true, true, false) => "unguarded only",
                (true, false, true) => "irregular only",
                (true, true, true) => "unguarded and irregular",
            });
        }
        for expected in [
            "no recursion",
            "accepted, with parameters",
            "accepted, without parameters",
            "unguarded only",
            "irregular only",
            "unguarded and irregular",
        ] {
            assert!(
                seen.contains(expected),
                "never generated {expected}: {seen:?}"
            );
        }
    }

    fn check(graph: &Graph) -> Result<(), TestCaseError> {
        let src = graph.source();
        let module = parse_module(&src);
        let infos = AliasRegistry::extract_alias_infos(&module);
        let (alias_graph, reports) = check_alias_infos(&infos);

        let reach = reachability(graph);
        let n = graph.bodies.len();

        // Which aliases are recursive.
        for (i, name) in NAMES.iter().enumerate().take(n) {
            prop_assert_eq!(
                alias_graph.is_recursive(name),
                reach[i][i],
                "recursive {}\n{}",
                name,
                src
            );
        }

        let (recursive, unguarded, irregular, parametric) = verdict(graph);

        // 3a: some alias never reaches a constructor iff a cycle is unguarded.
        let reported_unguarded = reports.iter().any(|r| {
            r.problems
                .iter()
                .any(|p| matches!(p, AliasProblem::Unguarded { .. }))
        });
        prop_assert_eq!(
            reported_unguarded,
            unguarded,
            "guardedness\n{}\n{:?}",
            src,
            reports
        );
        // Every reported cycle really does not unfold to a constructor.
        for report in &reports {
            for problem in &report.problems {
                if let AliasProblem::Unguarded { cycle, .. } = problem {
                    let i = NAMES.iter().position(|n| *n == cycle[0].as_str()).unwrap();
                    prop_assert!(
                        !unfolds_to_a_constructor(graph, i),
                        "{} reported unguarded\n{}",
                        cycle[0],
                        src
                    );
                }
            }
        }

        // 3b: some recursive body has an irregular same-component reference.
        let reported_irregular = reports.iter().any(|r| {
            r.problems.iter().any(|p| {
                matches!(
                    p,
                    AliasProblem::WrongArity { .. } | AliasProblem::NotBare { .. }
                )
            })
        });
        prop_assert_eq!(
            reported_irregular,
            irregular,
            "regularity\n{}\n{:?}",
            src,
            reports
        );

        // No `&`, `\` or `Self` is generated, so 3c never fires.
        let only_3a_3b = reports.iter().all(|r| {
            r.problems.iter().all(|p| {
                matches!(
                    p,
                    AliasProblem::Unguarded { .. }
                        | AliasProblem::WrongArity { .. }
                        | AliasProblem::NotBare { .. }
                )
            })
        });
        prop_assert!(only_3a_3b, "3c fired\n{}\n{:?}", src, reports);

        // Phase 4b rejects a recursive alias only when §3 does or when it has
        // parameters (phase 7), and nothing else.
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(
            &module,
            &ClassHierarchy::with_builtins(),
            &ProtocolRegistry::new(),
        );
        let rejected = diags.iter().any(|d| {
            d.severity == Severity::Error
                && (d.message.starts_with("type alias cycle")
                    || d.message.starts_with("recursive reference"))
        });
        prop_assert_eq!(
            rejected,
            recursive && (unguarded || irregular || parametric),
            "rejection\n{}\n{:?}",
            src,
            diags
        );

        // §4: every judgement that reads a reference ends on what was
        // accepted, within the computed bound.
        let probe = crate::semantic_analysis::type_checker::recursive_alias_probe::probe(
            &registry,
            &NAMES[..n],
        );
        prop_assert!(!probe.exceeded, "unfold bound exceeded\n{}", src);
        if recursive && !rejected {
            prop_assert!(probe.references > 0, "no lazy reference\n{}", src);
        }

        // The leakage walk ends too, and blames only recursive aliases.
        if !rejected {
            check_leakage(graph, &alias_graph)?;
        }
        Ok(())
    }

    /// The `internal` leakage checks over `graph` with every generated alias
    /// `internal`, named in an internal signature and by a public alias.
    fn check_leakage(graph: &Graph, alias_graph: &AliasGraph) -> Result<(), TestCaseError> {
        use crate::semantic_analysis::validators::{
            check_alias_leaked_visibility, check_class_visibility,
            check_internal_recursive_alias_exports,
        };
        let n = graph.bodies.len();
        let mut src = graph.source().replace("\ntype G", "\ninternal type G");
        let _ = writeln!(src, "type Pub = {}", NAMES[..n].join(" | "));
        src.push_str("Object subclass: Probe\n");
        for name in &NAMES[..n] {
            let _ = writeln!(src, "  internal take{name}: x :: {name} => nil");
        }
        let module = parse_module(&src);
        let (mut hierarchy, _) = ClassHierarchy::build(&module);
        hierarchy.stamp_package("pkg");
        let mut registry = AliasRegistry::new();
        let _ = registry.register_module(&module, &hierarchy, &ProtocolRegistry::new());
        let mut diags = Vec::new();
        check_class_visibility(
            &module,
            &hierarchy,
            &registry,
            Some("pkg"),
            false,
            &std::collections::HashMap::new(),
            &mut diags,
        );
        check_internal_recursive_alias_exports(
            &module,
            &hierarchy,
            &registry,
            Some("pkg"),
            &mut diags,
        );
        check_alias_leaked_visibility(&module, &hierarchy, &registry, Some("pkg"), &mut diags);
        for d in &diags {
            if let Some(rest) = d.message.strip_prefix("Internal recursive type alias '") {
                let name = rest.split('\'').next().unwrap_or_default();
                prop_assert!(
                    alias_graph.is_recursive(name),
                    "{} blamed but not recursive\n{}",
                    name,
                    src
                );
            }
        }
        Ok(())
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(512))]

        #[test]
        fn section_3_accepts_exactly_the_guarded_regular_graphs(graph in graph()) {
            check(&graph)?;
        }
    }
}

/// ADR 0164 §4: a protocol's provided method that names an internal
/// recursive alias is reported once, at the protocol, even when a class of
/// the same file and package flattens it in (`uses:`): the flattened copy
/// is the same method, not a second exported signature.
#[test]
fn a_provision_naming_an_internal_recursive_alias_is_reported_once() {
    let src = "internal type Tree = Integer | List(Tree)\n\n\
               Protocol define: Walkable\n  size -> Integer\n  walk: t :: Tree => nil\n\n\
               internal Object subclass: Walker\n  uses: Walkable\n  size => 0\n";
    let ctx = crate::semantic_analysis::AnalysisContext::default().with_current_package("pkg");
    let messages: Vec<String> = crate::semantic_analysis::analyse_full(&parse_module(src), ctx)
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("Internal recursive type alias"))
        .map(|d| d.message.to_string())
        .collect();
    assert_eq!(
        messages,
        [
            "Internal recursive type alias 'Tree' appears in the exported signature of 'Walkable >> walk:'"
        ]
    );
}

/// BT-7390: no other package can use a signature of a test source, so an
/// internal recursive alias may appear in every one of them, as an internal
/// class may.
#[test]
fn a_test_source_may_name_an_internal_recursive_alias_in_any_signature() {
    let src = "internal type Tree = Integer | List(Tree)\n\n\
               Protocol define: Walkable\n  size -> Integer\n  walk: t :: Tree => nil\n\n\
               internal Object subclass: Helper\n  show: t :: Tree => nil\n\n\
               Object subclass: TreeTest\n  walk: t :: Tree => nil\n  internal step: t :: Tree => nil\n";
    let leaks = |is_test_source| {
        let options = crate::CompilerOptions {
            is_test_source,
            ..Default::default()
        };
        let ctx = crate::semantic_analysis::AnalysisContext::default()
            .with_options(&options)
            .with_current_package("pkg");
        crate::semantic_analysis::analyse_full(&parse_module(src), ctx)
            .diagnostics
            .iter()
            .filter(|d| d.message.contains("'Tree' appears"))
            .count()
    };
    assert_eq!(leaks(false), 4);
    assert_eq!(leaks(true), 0);
}
