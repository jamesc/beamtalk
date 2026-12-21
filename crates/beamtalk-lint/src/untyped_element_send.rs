// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Lint: `untyped-element-send` — sends on the elements of a bare generic
//! (ADR 0166 §3a).
//!
//! **DDD Context:** Compilation
//!
//! ```text
//! // Flagged — `bodies :: List` declares no element type, so `o mass` is a
//! // dynamic send
//! pulledBy: bodies :: List => bodies do: [:o | o mass]
//!
//! // Good — the element type is declared; `o mass` can compile to a guarded
//! // direct call
//! pulledBy: bodies :: List(Body) => bodies do: [:o | o mass]
//!
//! // Good — the elements are deliberately any type, sent dynamically
//! drain: jobs :: List(Dynamic) => jobs do: [:j | j run]
//! ```
//!
//! The type checker records which bare-generic declaration an element came
//! from (`TypeMap::bare_generic_element`): a collection block's parameter, a
//! `first`/`last`/`at:`/`detect:` result, or a local assigned from one. This
//! pass reads that provenance and reports each declaration once, at its
//! annotation, with the number of sends it affects. It does not consult
//! codegen, so it also fires where the annotation would gain nothing
//! (heterogeneous, abstract-typed or actor elements); there the opt-out is
//! the explicit element type `Dynamic`.

use crate::{LintContext, LintPass};
use beamtalk_core::ast::{Expression, Module};
use beamtalk_core::ast_walker::{for_each_root_expr, walk_expression};
use beamtalk_core::semantic_analysis::type_checker::BareGenericDeclaration;
use beamtalk_core::source_analysis::{Diagnostic, Span};

/// How many of a declaration's sends are pointed at by a note.
const NOTED_SENDS: usize = 3;

/// Lint pass for sends on the elements of a bare generic.
pub(crate) struct UntypedElementSendPass;

/// One flagged declaration and the dynamic sends on its elements, in source
/// order.
struct Finding<'m> {
    declaration: &'m BareGenericDeclaration,
    sends: Vec<(String, Span)>,
}

impl LintPass for UntypedElementSendPass {
    fn check(&self, module: &Module, ctx: &LintContext<'_>, diagnostics: &mut Vec<Diagnostic>) {
        let type_map = ctx.type_map;
        let mut findings: Vec<Finding<'_>> = Vec::new();
        let mut note = |receiver: &Expression, selector: String, span: Span| {
            let Some(declaration) = type_map.bare_generic_element(receiver.span()) else {
                return;
            };
            match findings.iter_mut().find(|f| f.declaration == declaration) {
                Some(finding) => finding.sends.push((selector, span)),
                None => findings.push(Finding {
                    declaration,
                    sends: vec![(selector, span)],
                }),
            }
        };
        for_each_root_expr(module, |root| {
            walk_expression(root, &mut |expr| match expr {
                Expression::MessageSend {
                    receiver,
                    selector,
                    span,
                    ..
                } => note(receiver, selector.name().to_string(), *span),
                // Every message after the first goes to the first send's
                // receiver; the first send is walked as a `MessageSend`.
                Expression::Cascade {
                    receiver, messages, ..
                } => {
                    if let Expression::MessageSend {
                        receiver: underlying,
                        ..
                    } = receiver.as_ref()
                    {
                        for message in messages {
                            note(
                                underlying,
                                message.selector.name().to_string(),
                                message.span,
                            );
                        }
                    }
                }
                _ => {}
            });
        });
        findings.sort_by_key(|f| f.declaration.annotation_span.start());
        diagnostics.extend(findings.into_iter().map(diagnostic));
    }
}

/// The finding for one declaration.
fn diagnostic(finding: Finding<'_>) -> Diagnostic {
    let Finding {
        declaration,
        mut sends,
    } = finding;
    sends.sort_by_key(|(_, span)| span.start());
    sends.dedup_by_key(|(_, span)| *span);
    let count = sends.len();
    let mut selectors: Vec<&str> = Vec::new();
    for (selector, _) in &sends {
        if !selectors.contains(&selector.as_str()) {
            selectors.push(selector);
        }
    }
    let shown: Vec<String> = selectors
        .iter()
        .take(NOTED_SENDS)
        .map(|s| format!("'{s}'"))
        .collect();
    let more = if selectors.len() > NOTED_SENDS {
        format!(" and {} more", selectors.len() - NOTED_SENDS)
    } else {
        String::new()
    };
    let (sends_word, verb) = if count == 1 {
        ("send", "is a dynamic send")
    } else {
        ("sends", "are dynamic sends")
    };
    let label = &declaration.label;
    let message = format!(
        "untyped-element-send: {count} {sends_word} ({}{more}) on elements of `{label}` {verb}",
        shown.join(", ")
    );
    let mut diagnostic =
        Diagnostic::lint(message, declaration.annotation_span).with_hint(hint(declaration));
    for (selector, span) in sends.iter().take(NOTED_SENDS) {
        diagnostic = diagnostic.with_note(format!("'{selector}' is a dynamic send"), Some(*span));
    }
    diagnostic
}

/// The help text: name the element type, or opt out with `Dynamic`.
fn hint(declaration: &BareGenericDeclaration) -> String {
    let label = declaration.label.as_str();
    let class = declaration.class_name.as_str();
    let prefix = label.strip_suffix(class).unwrap_or(label);
    let arity = declaration.parameterised.matches(',').count() + 1;
    let dynamic = vec!["Dynamic"; arity].join(", ");
    let example = if arity == 1 {
        format!(" (e.g. `{class}(Body)`)")
    } else {
        String::new()
    };
    format!(
        "declare `{prefix}{}` with the element classes{example} so sends on its elements can \
         compile to guarded direct calls, or `{prefix}{class}({dynamic})` to keep them dynamic \
         on purpose",
        declaration.parameterised,
    )
}

#[cfg(test)]
mod tests {
    use crate::run_lint_passes;
    use beamtalk_core::source_analysis::{Diagnostic, lex_with_eof, parse};

    fn lint(source: &str) -> Vec<Diagnostic> {
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        assert!(
            parse_diags.is_empty(),
            "parse errors: {:?}",
            parse_diags.iter().map(|d| &d.message).collect::<Vec<_>>()
        );
        run_lint_passes(&module)
            .into_iter()
            .filter(|d| d.message.starts_with("untyped-element-send"))
            .collect()
    }

    fn annotated(source: &str, diag: &Diagnostic) -> String {
        source[diag.span.start() as usize..diag.span.end() as usize].to_string()
    }

    const BODY: &str = "Value subclass: Body\n  field: mass :: Float = 0.0\n\n";

    #[test]
    fn fires_on_block_parameter_of_a_bare_list() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  total: bodies :: List -> Float =>\n    \
             sum := 0.0\n    bodies do: [:o | sum := sum + o mass]\n    sum\n"
        );
        let diags = lint(&source);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(annotated(&source, &diags[0]), "List");
        assert!(
            diags[0]
                .message
                .contains("1 send ('mass') on elements of `bodies :: List`"),
            "{}",
            diags[0].message
        );
        let hint = diags[0].hint.as_deref().unwrap_or_default();
        assert!(hint.contains("bodies :: List(E)"), "{hint}");
        assert!(hint.contains("bodies :: List(Dynamic)"), "{hint}");
    }

    #[test]
    fn reports_each_annotation_once_with_the_send_count() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  check: bodies :: List =>\n    \
             bodies do: [:o |\n      o mass\n      o printString\n    ]\n    bodies collect: [:o | o mass]\n"
        );
        let diags = lint(&source);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert!(
            diags[0]
                .message
                .starts_with("untyped-element-send: 3 sends ('mass', 'printString')"),
            "{}",
            diags[0].message
        );
    }

    #[test]
    fn fires_on_first_and_a_local_assigned_from_it() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  head: bodies :: List -> Float =>\n    \
             b := bodies first\n    b mass + (bodies last mass)\n"
        );
        let diags = lint(&source);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert!(diags[0].message.contains("2 sends"), "{}", diags[0].message);
    }

    #[test]
    fn fires_on_a_local_assigned_from_a_parenthesised_element() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  head: bodies :: List -> Float =>\n    \
             b := (bodies first)\n    b mass\n"
        );
        let diags = lint(&source);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert!(
            diags[0].message.contains("1 send ('mass')"),
            "{}",
            diags[0].message
        );
    }

    #[test]
    fn fires_on_a_bare_field_and_a_bare_return() {
        let source = format!(
            "{BODY}Value subclass: Sim\n  field: bodies :: List = #()\n\n  \
             all -> List => self bodies\n\n  \
             a => self bodies do: [:o | o mass]\n\n  \
             b => self all do: [:o | o mass]\n"
        );
        let diags = lint(&source);
        let labels: Vec<_> = diags.iter().map(|d| annotated(&source, d)).collect();
        assert_eq!(diags.len(), 2, "{diags:?}");
        assert_eq!(labels, ["List", "List"]);
        assert!(
            diags[0].message.contains("`bodies :: List`"),
            "{}",
            diags[0].message
        );
        assert!(
            diags[1].message.contains("`all -> List`"),
            "{}",
            diags[1].message
        );
    }

    #[test]
    fn fires_on_dictionary_values() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  total: masses :: Dictionary =>\n    \
             masses keysAndValuesDo: [:k :v | v mass]\n"
        );
        let diags = lint(&source);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert!(
            diags[0]
                .hint
                .as_deref()
                .unwrap_or_default()
                .contains("Dictionary(K, V)"),
            "{:?}",
            diags[0].hint
        );
    }

    #[test]
    fn silent_on_explicit_dynamic_elements() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  check: bodies :: List(Dynamic) =>\n    \
             bodies do: [:o | o mass]\n    bodies first mass\n"
        );
        assert!(lint(&source).is_empty());
    }

    #[test]
    fn silent_on_typed_generics() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  check: bodies :: List(Body) =>\n    \
             bodies do: [:o | o mass]\n    bodies first mass\n"
        );
        assert!(lint(&source).is_empty());
    }

    #[test]
    fn silent_on_bare_generics_whose_elements_receive_no_sends() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  check: bodies :: List -> Integer =>\n    \
             bodies do: [:o | Transcript show: o]\n    bodies size\n"
        );
        assert!(lint(&source).is_empty());
    }

    #[test]
    fn silent_once_the_element_is_annotated_or_rebound() {
        let source = format!(
            "{BODY}Object subclass: Sim\n  check: bodies :: List =>\n    \
             bodies do: [:o :: Body | o mass]\n    b := bodies first\n    b := Body new\n    b mass\n"
        );
        assert!(lint(&source).is_empty(), "{:?}", lint(&source));
    }
}
