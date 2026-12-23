// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Uses of a class or a selector in a class's declaration, outside its methods.
//!
//! **DDD Context:** Language Service
//!
//! The runtime's renames (ADR 0114) find uses in method bodies through the xref
//! index, which knows methods only. A declaration names classes and sends messages
//! too: `Collection(Maker) subclass: Shelf`, `field: m :: Maker = Maker one`. These
//! queries answer those uses for one class (BT-6990). They share the walks of
//! find-references and of the editor's rename.

use beamtalk_core::ast_walker::walk_sends;
use beamtalk_core::source_analysis::{
    ClassSpanResolveError, Severity, Span, class_declaration_start, find_class_definition,
    lex_with_eof, parse,
};
use camino::Utf8PathBuf;

use super::references_provider::{
    collect_alias_definition_refs, collect_class_declaration_refs, collect_class_refs,
    collect_method_signature_refs, collect_protocol_definition_refs, whole_word_offset,
    whole_word_offsets,
};

/// The uses found in one class's declaration.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeclarationUses {
    /// Where the declaration starts, as `resolve_class_span` reports it.
    pub start: u32,
    /// Byte spans in the source, in source order.
    pub spans: Vec<Span>,
}

/// Why the uses in a declaration could not be listed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeclarationUsesError {
    /// The class is not in the source, or is there more than once.
    Class(ClassSpanResolveError),
    /// The source does not parse and mentions the name, so "no uses" would be a
    /// guess. Holds the parser's first message.
    Unparsed(String),
}

/// Every reference to the class `referenced` in the declaration of `class`: its
/// superclass and the type arguments, `uses:` lines, and the types and default values
/// of its fields. Each span covers the bare name. The name `class` declares is not a
/// reference.
///
/// # Errors
///
/// See [`DeclarationUsesError`].
pub fn find_declaration_references(
    source: &str,
    class: &str,
    referenced: &str,
) -> Result<DeclarationUses, DeclarationUsesError> {
    let (module, diagnostics) = parse(lex_with_eof(source));
    if let Some(error) = diagnostics.iter().find(|d| d.severity == Severity::Error)
        && whole_word_offsets(source, referenced).next().is_some()
    {
        return Err(DeclarationUsesError::Unparsed(error.message.to_string()));
    }
    let definition = find_class_definition(&module, class).map_err(DeclarationUsesError::Class)?;
    let path = Utf8PathBuf::from("<class>");
    let mut found = Vec::new();
    collect_class_declaration_refs(definition, referenced, &path, &mut found);
    for default in definition.state_default_exprs() {
        collect_class_refs(default, referenced, &path, &mut found);
    }
    let mut spans: Vec<Span> = found
        .into_iter()
        .filter_map(|location| {
            // `pkg@Name` spans more than the name.
            let (start, end) = (location.span.start(), location.span.end());
            let text = source.get(start as usize..end as usize)?;
            let bare = start + u32::try_from(whole_word_offset(text, referenced)?).ok()?;
            Some(Span::new(
                bare,
                bare + u32::try_from(referenced.len()).ok()?,
            ))
        })
        .collect();
    spans.sort_by_key(|span| (span.start(), span.end()));
    spans.dedup();
    Ok(DeclarationUses {
        start: class_declaration_start(source, definition),
        spans,
    })
}

/// The protocols and type aliases in `source` that refer to the class `referenced`, for a
/// message: `protocol Makeable`, `type MaybeMaker`. A live rename cannot rewrite these.
///
/// # Errors
///
/// The parser's first message, for a source that does not parse and mentions the name.
pub fn find_uses_outside_classes(source: &str, referenced: &str) -> Result<Vec<String>, String> {
    let (module, diagnostics) = parse(lex_with_eof(source));
    if let Some(error) = diagnostics.iter().find(|d| d.severity == Severity::Error)
        && whole_word_offsets(source, referenced).next().is_some()
    {
        return Err(error.message.to_string());
    }
    let path = Utf8PathBuf::from("<source>");
    let mut uses = Vec::new();
    for protocol in &module.protocols {
        let mut found = Vec::new();
        collect_protocol_definition_refs(protocol, referenced, &path, &mut found);
        for method in &protocol.provided_methods {
            collect_method_signature_refs(method, referenced, &path, &mut found);
            for statement in &method.body {
                collect_class_refs(&statement.expression, referenced, &path, &mut found);
            }
        }
        if !found.is_empty() {
            uses.push(format!("protocol {}", protocol.name.name));
        }
    }
    for alias in &module.type_aliases {
        let mut found = Vec::new();
        collect_alias_definition_refs(alias, referenced, &path, &mut found);
        if !found.is_empty() {
            uses.push(format!("type {}", alias.name.name));
        }
    }
    Ok(uses)
}

/// The field declarations of `class` whose default value sends `selector`. Each span
/// covers the whole declaration. A default has no `self`, so whose method such a send
/// reaches cannot be told from the text.
///
/// # Errors
///
/// [`DeclarationUsesError::Class`]. A source that does not parse answers what was read:
/// the result is only shown for review.
pub fn find_declaration_sends(
    source: &str,
    class: &str,
    selector: &str,
) -> Result<DeclarationUses, DeclarationUsesError> {
    let (module, _) = parse(lex_with_eof(source));
    let definition = find_class_definition(&module, class).map_err(DeclarationUsesError::Class)?;
    let spans = definition
        .state
        .iter()
        .filter(|field| {
            let mut sends = false;
            if let Some(default) = &field.default_value {
                walk_sends(default, &mut |send| {
                    sends |= send.selector.name() == selector;
                });
            }
            sends
        })
        .map(|field| field.span)
        .collect();
    Ok(DeclarationUses {
        start: class_declaration_start(source, definition),
        spans,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn texts(source: &str, uses: &DeclarationUses) -> Vec<String> {
        uses.spans
            .iter()
            .map(|s| source[s.start() as usize..s.end() as usize].to_string())
            .collect()
    }

    const SHELF: &str = "\
/// A Maker shelf.
Collection(Maker) subclass: Shelf
  // Maker
  field: m :: Maker = Maker one
  field: all :: List(Maker) = #(Maker new, #Maker, \"Maker\")
  field: later = [:x :: Maker | x two]
  field: other :: MakerShop = 1

  make -> Maker => Maker one
";

    #[test]
    fn references_in_a_declaration_and_not_in_methods_or_text() {
        let uses = find_declaration_references(SHELF, "Shelf", "Maker").expect("parses");
        assert_eq!(texts(SHELF, &uses), vec!["Maker"; 6]);
        assert_eq!(uses.start as usize, SHELF.find("Collection").unwrap());
        let after = SHELF.find("field: other").unwrap();
        assert!(uses.spans.iter().all(|s| (s.end() as usize) < after));
    }

    #[test]
    fn superclass_is_a_reference_and_the_own_name_is_not() {
        let source = "Maker subclass: Sub\n\nMaker subclass: Maker2\n  field: next :: Maker2\n";
        let sub = find_declaration_references(source, "Sub", "Maker").unwrap();
        assert_eq!(sub.spans, vec![Span::new(0, 5)]);
        let own = find_declaration_references(source, "Maker2", "Maker2").unwrap();
        assert_eq!(own.spans.len(), 1);
        assert!(own.spans[0].start() as usize > source.find("field:").unwrap());
    }

    #[test]
    fn sends_give_the_whole_field() {
        let uses = find_declaration_sends(SHELF, "Shelf", "one").unwrap();
        assert_eq!(texts(SHELF, &uses), ["field: m :: Maker = Maker one"]);
        let uses = find_declaration_sends(SHELF, "Shelf", "two").unwrap();
        assert_eq!(
            texts(SHELF, &uses),
            ["field: later = [:x :: Maker | x two]"]
        );
        let none = find_declaration_sends(SHELF, "Shelf", "three").unwrap();
        assert!(none.spans.is_empty());
    }

    #[test]
    fn protocols_and_aliases_that_use_a_class() {
        let source = "\
type MaybeMaker = Maker | Nil

type Other = MakerShop | Nil

Protocol define: Signature
  make -> Maker

Protocol define: Provided
  /// Maker
  fresh -> Object => Maker one

Protocol define: Typed
  same: m :: Maker -> Object => m

Protocol define: Unrelated
  name -> Object => #Maker

Value subclass: User
  field: m :: Maker = Maker one
";
        assert_eq!(
            find_uses_outside_classes(source, "Maker").unwrap(),
            [
                "protocol Signature",
                "protocol Provided",
                "protocol Typed",
                "type MaybeMaker"
            ]
        );
        assert!(
            find_uses_outside_classes(source, "User")
                .unwrap()
                .is_empty()
        );
        assert!(find_uses_outside_classes("type A = Maker | (", "Maker").is_err());
    }

    #[test]
    fn failures_are_not_no_uses() {
        assert!(matches!(
            find_declaration_references("Value subclass: A\n  field: x = (Maker\n", "A", "Maker"),
            Err(DeclarationUsesError::Unparsed(_))
        ));
        assert!(matches!(
            find_declaration_references(SHELF, "Missing", "Maker"),
            Err(DeclarationUsesError::Class(
                ClassSpanResolveError::ClassNotFound { .. }
            ))
        ));
    }
}
