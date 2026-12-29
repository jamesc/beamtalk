// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Declaration unparsing: classes, methods, protocols, type aliases, native declarations and `@expect` categories.
//! Split from `mod.rs`; see the module docs there.

use ecow::EcoString;

use super::layout::{joined_body_limit, render, render_flat};
use super::{
    ClassDefinition, Document, ExpectCategory, Expression, ExpressionStatement, Identifier,
    KeywordPart, Literal, LiteralCommentScope, MethodDefinition, Module, NativeDeclaration,
    PipelineScope, ProtocolDefinition, ProtocolMethodSignature, ProtocolUse, SlotKind,
    StandaloneMethodDefinition, StateDeclaration, TypeAliasDefinition, TypeAnnotation,
    TypeParamDecl, break_, concat, docvec, fill, fits_within, group, if_broken, join_docs,
    leading_ends_with_orphaned_doc_comment, leaf, line, nest, nil, signature_parts,
    statement_expression_docs, unparse_comment, unparse_comment_attachment_leading,
    unparse_declaration_signature, unparse_doc_comment, unparse_expression,
    unparse_expression_statement, unparse_literal, unparse_literal_at,
    unparse_type_annotation_wrapping, value_with_separator,
};

/// One item at the top level of a [`Module`]: a declaration or a statement.
///
/// Used only by [`unparse_module_doc`] to interleave them back into their
/// original source order rather than grouping them by kind.
enum TopLevelDecl<'a> {
    Class(&'a ClassDefinition),
    Protocol(&'a ProtocolDefinition),
    TypeAlias(&'a TypeAliasDefinition),
    Native(&'a NativeDeclaration),
    Method(&'a StandaloneMethodDefinition),
    Statement(&'a ExpressionStatement),
}

impl TopLevelDecl<'_> {
    /// Whether a blank line preceded this declaration in the source.
    fn preceding_blank_line(&self) -> bool {
        match self {
            Self::Class(class) => class.comments.leading_blank_line,
            Self::Protocol(protocol) => protocol.comments.leading_blank_line,
            Self::TypeAlias(type_alias) => type_alias.comments.leading_blank_line,
            Self::Native(native) => native.comments.leading_blank_line,
            Self::Method(smd) => smd.method.comments.leading_blank_line,
            Self::Statement(stmt) => stmt.preceding_blank_line,
        }
    }

    /// Source offset where this declaration starts.
    fn start(&self) -> u32 {
        match self {
            Self::Class(class) => class.span.start(),
            Self::Protocol(protocol) => protocol.span.start(),
            Self::TypeAlias(type_alias) => type_alias.span.start(),
            Self::Native(native) => native.span.start(),
            Self::Method(smd) => smd.span.start(),
            Self::Statement(stmt) => stmt.expression.span().start(),
        }
    }
}

/// A top-level statement with a `Class >> selector` definition next below it.
///
/// An `@expect` alone on its line there belongs to the method (BT-7103), so a
/// directive that is a statement keeps the `.` that says so.
fn unparse_statement_above_method(stmt: &ExpressionStatement) -> Document<'static> {
    if !matches!(stmt.expression, Expression::ExpectDirective { .. }) {
        return unparse_expression_statement(stmt);
    }
    let mut stmt = stmt.clone();
    let trailing = stmt.comments.trailing.take();
    let mut docs = vec![unparse_expression_statement(&stmt), Document::Str(".")];
    if let Some(comment) = trailing {
        docs.push(Document::Str("  "));
        docs.push(unparse_comment(&comment));
    }
    concat(docs)
}

/// Builds a [`Document`] for a [`Module`].
#[must_use]
pub(crate) fn unparse_module_doc(module: &Module) -> Document<'static> {
    // Code outside any method re-sugars from the module's own `|>` record;
    // each method replaces it with its own (ADR 0145).
    let _pipeline_scope = PipelineScope::enter(&module.pipeline_sends);
    let _literal_scope = LiteralCommentScope::enter(&module.literal_comments);
    let mut docs: Vec<Document<'static>> = Vec::new();

    // File-level leading comments (empty module edge case — ADR 0044)
    for comment in &module.file_leading_comments {
        docs.push(unparse_comment(comment));
        docs.push(line());
    }

    // Classes, protocols, type aliases, native declarations (ADR 0068
    // Phase 2a, ADR 0108 Phase 1), standalone/extension methods and top-level
    // statements are interleaved back into their original source order rather
    // than grouped by kind — a `type` alias declared after a class must stay
    // after that class, a leading `Port >> foo` extension (with the license
    // header attached to it) must stay ahead of the class that follows it
    // (BT-4488), and an `@expect` above a definition must stay above it: after
    // a class it would be read as part of the class body (BT-7123).
    // `sort_by_key` is a stable sort, so items that share a start offset (a
    // synthesized module) keep this append order.
    let mut items: Vec<TopLevelDecl<'_>> = Vec::new();
    items.extend(module.classes.iter().map(TopLevelDecl::Class));
    items.extend(module.protocols.iter().map(TopLevelDecl::Protocol));
    items.extend(module.type_aliases.iter().map(TopLevelDecl::TypeAlias));
    items.extend(module.native_declarations.iter().map(TopLevelDecl::Native));
    items.extend(module.method_definitions.iter().map(TopLevelDecl::Method));
    items.extend(module.expressions.iter().map(TopLevelDecl::Statement));
    items.sort_by_key(TopLevelDecl::start);

    // A declaration ends its own line; a statement leaves that to what follows.
    let mut after_statement = false;
    let mut items = items.into_iter().peekable();
    while let Some(item) = items.next() {
        if after_statement {
            docs.push(line());
        }
        // Re-emit the blank line the author placed between this item and
        // whatever precedes it. Dropped when nothing precedes it — a blank
        // line before the very first item is not preserved; we only preserve
        // inter-item gaps.
        if !docs.is_empty() && item.preceding_blank_line() {
            docs.push(line());
        }
        after_statement = matches!(item, TopLevelDecl::Statement(_));
        match item {
            TopLevelDecl::Class(class) => docs.push(unparse_class_definition(class)),
            TopLevelDecl::Protocol(protocol) => docs.push(unparse_protocol_definition(protocol)),
            TopLevelDecl::TypeAlias(type_alias) => {
                docs.push(unparse_type_alias_definition(type_alias));
            }
            TopLevelDecl::Native(native) => {
                docs.push(unparse_native_declaration(native));
            }
            TopLevelDecl::Method(smd) => {
                docs.push(unparse_standalone_method_definition(smd));
            }
            TopLevelDecl::Statement(stmt) => {
                docs.push(if matches!(items.peek(), Some(TopLevelDecl::Method(_))) {
                    unparse_statement_above_method(stmt)
                } else {
                    unparse_expression_statement(stmt)
                });
            }
        }
        if !after_statement {
            docs.push(line());
        }
    }

    // File-level trailing comments (after the last class/method/expression)
    for (i, comment) in module.file_trailing_comments.iter().enumerate() {
        // Top-level expressions end without a line break, so the first
        // trailing comment must start on a fresh line rather than being
        // glued onto the last statement's own trailing comment (BT-4790).
        if i == 0 && after_statement {
            docs.push(line());
        }
        if comment.preceding_blank_line {
            docs.push(line());
        }
        docs.push(unparse_comment(comment));
        docs.push(line());
    }

    concat(docs)
}

/// Builds a [`Document`] for a [`ClassDefinition`].
///
/// Emits non-doc comments, then the optional doc comment, then the class header,
/// state declarations, and methods.
#[must_use]
#[allow(clippy::too_many_lines)]
pub(crate) fn unparse_class_definition(class: &ClassDefinition) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Non-doc leading comments
    docs.extend(unparse_comment_attachment_leading(&class.comments));

    // Blank line between leading comments (e.g. license block) and doc/header:
    // either because the source actually had one there, or because
    // the last leading entry is an orphaned `///` block that must, by
    // construction, always be separated from what follows — see
    // `leading_ends_with_orphaned_doc_comment`.
    if leading_ends_with_orphaned_doc_comment(&class.comments)
        || class.comments.blank_line_after_comments
    {
        docs.push(line());
    }

    // Doc comment — emit `///` for empty lines (no trailing space)
    if let Some(doc) = &class.doc_comment {
        docs.extend(unparse_doc_comment(doc, 0));
    }

    // Class header: `Superclass subclass: ClassName`
    let superclass = class
        .superclass
        .as_ref()
        .map_or_else(|| "nil".to_string(), |s| s.name.to_string());

    let mut modifiers: Vec<Document<'static>> = Vec::new();
    if class.is_internal {
        modifiers.push(Document::Str("internal "));
    }
    if class.is_abstract {
        modifiers.push(Document::Str("abstract "));
    }
    if class.is_sealed {
        modifiers.push(Document::Str("sealed "));
    }
    if class.is_typed {
        modifiers.push(Document::Str("typed "));
    }

    let class_name_doc = docvec![
        leaf::ident(&class.name.name),
        unparse_type_params(&class.type_params)
    ];

    // Emit superclass type args: `Collection(E)` or `Collection(Integer)`
    // A package-qualified superclass (ADR 0070) keeps its `package@` prefix, so
    // `beamtalk fmt` does not change which class is inherited.
    let superclass_name_doc = match &class.superclass_package {
        Some(package) if class.superclass.is_some() => {
            docvec![leaf::ident(&package.name), "@", leaf::ident(&superclass)]
        }
        _ => leaf::ident(&superclass),
    };
    let superclass_with_type_args = if class.superclass_type_args.is_empty() {
        superclass_name_doc
    } else {
        let mut parts = vec![superclass_name_doc, Document::Str("(")];
        for (i, ta) in class.superclass_type_args.iter().enumerate() {
            if i > 0 {
                parts.push(Document::Str(", "));
            }
            parts.push(leaf::ident(ta.type_name()));
        }
        parts.push(Document::Str(")"));
        concat(parts)
    };

    let class_header = docvec![
        concat(modifiers),
        superclass_with_type_args,
        " subclass: ",
        class_name_doc,
    ];

    let header = if let Some(module) = &class.backing_module {
        docvec![class_header, " native: ", leaf::ident(&module.name)]
    } else {
        class_header
    };

    let header = if let Some(trail) = &class.comments.trailing {
        docvec![header, "  ", unparse_comment(trail)]
    } else {
        header
    };

    // `handleScope: #symbol` (ADR 0103) — canonical style puts it on its own
    // indented line following the class header (and its trailing comment, if
    // any), mirroring `docs/ADR/0103-sendability-typing-from-class-kinds.md`.
    let header = if let Some(hs) = &class.handle_scope {
        docvec![
            header,
            nest(2, docvec![line(), "handleScope: #", leaf::ident(&hs.name)])
        ]
    } else {
        header
    };

    // `shapeVersion: N` (ADR 0123 §1) — same canonical placement as
    // `handleScope:` above: its own indented line following the class
    // header (and any earlier header clause).
    let header = if let Some(sv) = &class.shape_version {
        docvec![
            header,
            nest(
                2,
                docvec![
                    line(),
                    "shapeVersion: ",
                    unparse_literal_at(&Literal::Integer(i64::from(sv.version)), sv.span)
                ]
            )
        ]
    } else {
        header
    };

    docs.push(header);

    // `uses:` lines (ADR 0127 §2) — one per line, immediately after the
    // header and before any state/method, matching where the
    // parser requires them.
    for use_line in &class.uses {
        docs.push(nest(2, docvec![line(), unparse_protocol_use(use_line)]));
    }

    // State declarations — use nest(2, ...) so that leading comments and
    // doc-comment lines inside the declaration are also indented at column 2,
    // matching the `line()` inside nest() pattern used for instance methods.
    for (i, state) in class.state.iter().enumerate() {
        // One blank line between groups of declarations is kept (BT-6310);
        // several blank lines collapse to one.
        if i > 0 && state.comments.leading_blank_line {
            docs.push(line());
        }
        docs.push(nest(2, docvec![line(), unparse_state_declaration(state)]));
    }

    // Blank line before first method (always, regardless of whether state is present)
    if !class.methods.is_empty() || !class.class_methods.is_empty() {
        docs.push(line());
    }

    // Class-side methods (before instance methods)
    for (i, method) in class.class_methods.iter().enumerate() {
        if i > 0 {
            // Blank line between consecutive class-side methods
            docs.push(line());
        }
        docs.push(nest(
            2,
            docvec![
                line(),
                unparse_method_definition_with_prefix(method, Document::Str("class "))
            ],
        ));
    }

    // Blank line between last class-side method and first instance method
    if !class.methods.is_empty() && !class.class_methods.is_empty() {
        docs.push(line());
    }

    // Instance methods — the line() is placed INSIDE nest(2, ...) so it renders
    // at indent=2, giving the leading comment and method signature their correct
    // 2-space indentation.  A leading comment's trailing line() also runs at
    // indent=2, so the signature is never shifted to column 0.
    for (i, method) in class.methods.iter().enumerate() {
        if i > 0 {
            // Blank line between consecutive methods
            docs.push(line());
        }
        docs.push(nest(2, docvec![line(), unparse_method_definition(method)]));
    }

    concat(docs)
}

/// Builds a [`Document`] for a [`StandaloneMethodDefinition`].
///
/// Example: `Counter >> increment => self.value := self.value + 1`
#[must_use]
pub(crate) fn unparse_standalone_method_definition(
    smd: &StandaloneMethodDefinition,
) -> Document<'static> {
    // The target goes on the signature line, after the method's leading
    // comments and doc comment — not in front of them (BT-4253).
    // A standalone method is a top-level declaration, so — like a class,
    // protocol, type alias or native declaration — it keeps the blank line
    // the author left between its leading comments (e.g. a license header)
    // and the method itself (BT-4488).
    unparse_method_definition_inner(
        &smd.method,
        standalone_method_prefix(smd),
        EmitLeadingComments::YesKeepingTrailingGap,
    )
}

/// The target in front of a standalone method's selector: `Counter >> ` or
/// `Counter class >> `.
pub(super) fn standalone_method_prefix(smd: &StandaloneMethodDefinition) -> Document<'static> {
    let class = leaf::ident(&smd.class_name.name);
    let separator = if smd.is_class_method {
        Document::Str(" class >> ")
    } else {
        Document::Str(" >> ")
    };
    docvec![class, separator]
}

/// Builds a [`Document`] for a [`TypeAliasDefinition`] (ADR 0108 Phase 1).
///
/// Emits the optional doc comment followed by the declaration header
/// (`type Name = <TypeAnnotation>`).
#[must_use]
fn unparse_type_alias_definition(type_alias: &TypeAliasDefinition) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Non-doc leading comments
    docs.extend(unparse_comment_attachment_leading(&type_alias.comments));

    // Blank line between this alias's leading comments and its own doc
    // comment/header: either because the source actually had one there,
    // or because the last leading entry is a preserved, earlier
    // `///` block that broke away from a different declaration —
    // see `leading_ends_with_orphaned_doc_comment`.
    if leading_ends_with_orphaned_doc_comment(&type_alias.comments)
        || type_alias.comments.blank_line_after_comments
    {
        docs.push(line());
    }

    // Doc comment
    if let Some(doc) = &type_alias.doc_comment {
        docs.extend(unparse_doc_comment(doc, 0));
    }

    // `(internal )?type Name(Params)? = <TypeAnnotation>`
    let internal_prefix = if type_alias.is_internal {
        Document::Str("internal ")
    } else {
        Document::Nil
    };
    let header = docvec![
        internal_prefix,
        "type ",
        leaf::ident(&type_alias.name.name),
        unparse_type_params(&type_alias.params),
        " =",
        unparse_alias_target(&type_alias.annotation),
    ];

    // Trailing end-of-line comment on the declaration line, e.g.
    // `type Port = Integer // comment`.
    let header = if let Some(trail) = &type_alias.comments.trailing {
        docvec![header, "  ", unparse_comment(trail)]
    } else {
        header
    };

    docs.push(header);

    concat(docs)
}

/// A declaration's type parameter list, `(K, V)`, shared by classes,
/// protocols and type aliases (ADR 0164 §1); nothing when there are none.
fn unparse_type_params(params: &[TypeParamDecl]) -> Document<'static> {
    if params.is_empty() {
        return Document::Nil;
    }
    let names: Vec<Document<'static>> = params.iter().map(|p| leaf::ident(&p.name.name)).collect();
    docvec!["(", join_docs(names, ", "), ")"]
}

/// What follows `type Name =` (BT-6375 rule 5): ` target` for most
/// annotations. A union that fits stays on the line; one that does not puts
/// `type Name =` alone on its line and the members under it, each led by
/// `| `. Members that are all one name or symbol fill the lines, the others
/// get one line each.
fn unparse_alias_target(annotation: &TypeAnnotation) -> Document<'static> {
    let TypeAnnotation::Union { types, .. } = annotation else {
        return docvec![" ", unparse_type_annotation_wrapping(annotation)];
    };
    let atomic = types.iter().all(|t| {
        matches!(
            t,
            TypeAnnotation::Simple(_) | TypeAnnotation::Singleton { .. }
        )
    });
    let mut members: Vec<Document<'static>> = Vec::new();
    for (i, member) in types.iter().enumerate() {
        let member_doc = unparse_type_annotation_wrapping(member);
        if i == 0 {
            members.push(docvec![if_broken(Document::Str("| "), nil()), member_doc]);
        } else if atomic {
            members.push(fill(docvec![break_("", " "), "| ", member_doc]));
        } else {
            members.push(docvec![break_("", " "), "| ", member_doc]);
        }
    }
    group(nest(2, docvec![break_("", " "), concat(members)]))
}

/// Builds a [`Document`] for a [`ProtocolDefinition`] (ADR 0068 Phase 2a).
///
/// Emits the protocol header (`Protocol define: Name`) followed by
/// optional type parameters and method signatures.
#[must_use]
fn unparse_protocol_definition(protocol: &ProtocolDefinition) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Non-doc leading comments
    docs.extend(unparse_comment_attachment_leading(&protocol.comments));

    // Blank line between this protocol's leading comments and its own doc
    // comment/header: either because the source actually had one there,
    // or because the last leading entry is a preserved, earlier
    // `///` block that broke away from a different declaration —
    // see `leading_ends_with_orphaned_doc_comment`.
    if leading_ends_with_orphaned_doc_comment(&protocol.comments)
        || protocol.comments.blank_line_after_comments
    {
        docs.push(line());
    }

    // Doc comment
    if let Some(doc) = &protocol.doc_comment {
        docs.extend(unparse_doc_comment(doc, 0));
    }

    // Protocol header: `Protocol define: Name`
    let mut header: Vec<Document<'static>> = vec![
        Document::Str("Protocol define: "),
        leaf::ident(&protocol.name.name),
    ];

    // Type parameters: `(E)`, `(K, V)`
    header.push(unparse_type_params(&protocol.type_params));

    docs.push(Document::Vec(header));

    // Trailing end-of-line comment on the declaration header line, e.g.
    // `Protocol define: Sortable // comment`. Emitted right after
    // the header, matching where the parser collects it — before
    // the body, which starts on its own indented lines.
    if let Some(trail) = &protocol.comments.trailing {
        docs.push(Document::Str("  "));
        docs.push(unparse_comment(trail));
    }

    // Instance and class method signatures (indented by 2 spaces). Tracked
    // across both lists with a single `first_signature` flag so a blank
    // line is preserved at the instance/class boundary too (a `class`
    // signature immediately after an instance signature is just as much
    // an "inter-signature gap" as two instance signatures).
    let mut first_signature = true;
    for sig in &protocol.method_signatures {
        docs.push(nest(
            2,
            unparse_protocol_signature_entry(sig, None, &mut first_signature),
        ));
    }

    // Class method signatures (indented by 2 spaces, prefixed with `class`)
    for sig in &protocol.class_method_signatures {
        docs.push(nest(
            2,
            unparse_protocol_signature_entry(sig, Some("class "), &mut first_signature),
        ));
    }

    // Provided (instance-side) methods — `=>` bodies (ADR 0127 §1). Reuses
    // the same `first_signature` optional-blank-line-preservation flag as
    // the signature lists above (rather than the class body's own
    // always-blank-line-between-methods rule), matching the ADR's own
    // `comparable.bt` example where consecutive short provisions
    // (`>`, `<=`, `>=`) have no blank line between them. `unparse_method_definition`
    // already emits the method's own leading comments/doc comment, so only
    // the separating blank line is added here.
    for method in &protocol.provided_methods {
        if !first_signature && method.comments.leading_blank_line {
            docs.push(line());
        }
        docs.push(nest(2, docvec![line(), unparse_method_definition(method)]));
        first_signature = false;
    }

    concat(docs)
}

/// Builds a [`Document`] for a [`NativeDeclaration`] (ADR 0075 Phase 2).
///
/// Emits the header (`declare native: <module>`) followed by the typed
/// method signatures. Structurally a slimmed-down
/// [`unparse_protocol_definition`]: no type parameters, no class-side signatures, no provided methods — signature
/// entries (including their doc comments and inter-signature blank lines)
/// reuse [`unparse_protocol_signature_entry`] directly.
#[must_use]
fn unparse_native_declaration(native: &NativeDeclaration) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Non-doc leading comments
    docs.extend(unparse_comment_attachment_leading(&native.comments));

    // Blank line between this declaration's leading comments and its own
    // doc comment/header — mirrors the protocol handling above.
    if leading_ends_with_orphaned_doc_comment(&native.comments)
        || native.comments.blank_line_after_comments
    {
        docs.push(line());
    }

    // Doc comment
    if let Some(doc) = &native.doc_comment {
        docs.extend(unparse_doc_comment(doc, 0));
    }

    // Header: `declare native: <module>`
    docs.push(docvec![
        "declare native: ",
        leaf::ident(&native.module.name),
    ]);

    // Trailing end-of-line comment on the header line, e.g.
    // `declare native: lists // comment`.
    if let Some(trail) = &native.comments.trailing {
        docs.push(Document::Str("  "));
        docs.push(unparse_comment(trail));
    }

    // Method signatures (indented by 2 spaces), reusing the protocol
    // signature-entry renderer for inter-signature blank lines.
    let mut first_signature = true;
    for sig in &native.method_signatures {
        docs.push(nest(
            2,
            unparse_protocol_signature_entry(sig, None, &mut first_signature),
        ));
    }

    concat(docs)
}

/// Builds the `Document` for a single protocol method signature entry
/// within `unparse_protocol_definition`'s signature list — the separating
/// `line()` before it, plus an extra blank line re-emitted when
/// the signature had one before it in the source. Skipped for the very
/// first signature in the body — a blank line there (between the header
/// and the first signature) is dropped, same as
/// pre-existing behaviour and mirroring the top-level-declaration
/// handling; only inter-signature gaps are preserved.
fn unparse_protocol_signature_entry(
    sig: &ProtocolMethodSignature,
    prefix: Option<&'static str>,
    first_signature: &mut bool,
) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();
    if !*first_signature && sig.comments.leading_blank_line {
        docs.push(line());
    }
    docs.push(line());
    docs.push(unparse_protocol_method_signature(sig, prefix));
    *first_signature = false;
    concat(docs)
}

/// Builds a [`Document`] for a [`ProtocolMethodSignature`].
///
/// Protocol method signatures look like method definitions without `=>` and body:
/// `asString -> String`, `do: block :: Block(E, Object)`
///
/// An optional `prefix` (e.g. `"class "`) is inserted after any doc comment lines
/// but before the selector, so doc comments appear above the signature line.
fn unparse_protocol_method_signature(
    sig: &ProtocolMethodSignature,
    prefix: Option<&'static str>,
) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Non-doc leading comments
    docs.extend(unparse_comment_attachment_leading(&sig.comments));

    // Blank line between a preserved, earlier `///` block that broke away
    // from a different declaration and this signature's own doc
    // comment — see `leading_ends_with_orphaned_doc_comment`.
    if leading_ends_with_orphaned_doc_comment(&sig.comments) {
        docs.push(line());
    }

    // Doc comment
    if let Some(doc) = &sig.doc_comment {
        docs.extend(unparse_doc_comment(doc, 2));
    }

    // The signature itself (BT-6372): like a method header, the keyword parts
    // are separated by a break and the later ones are indented two levels
    // (BT-6374), so a signature that does not fit puts each part on its own
    // line with the return type after the last, or below it (BT-6668). The optional prefix (e.g. `class `) appears
    // on the signature line, after doc comments, and counts toward the width.
    let prefix_doc = prefix.map_or_else(nil, Document::Str);
    let signature = unparse_declaration_signature(
        &sig.selector,
        &sig.parameters,
        sig.return_type.as_ref(),
        METHOD_HEADER_CONTINUATION_INDENT,
    );
    docs.push(group(docvec![prefix_doc, signature]));

    concat(docs)
}

/// Builds a [`Document`] for a [`MethodDefinition`].
///
/// Emits:
/// 1. Non-doc leading comments (one per line)
/// 2. Doc comment lines (one per line)
/// 3. Method signature (`selector param =>`)
/// 4. Method body — single-expression (no leading comments) goes on the same
///    line; multi-expression bodies or bodies with leading comments go on new lines.
#[must_use]
pub(crate) fn unparse_method_definition(method: &MethodDefinition) -> Document<'static> {
    unparse_method_definition_with_prefix(method, nil())
}

/// Builds a method definition document with an optional prefix before the signature.
///
/// The prefix (e.g. `"class "`) is inserted between the comments/doc-comment and the
/// method signature, so that `class` appears on the signature line, not before the comments.
fn unparse_method_definition_with_prefix(
    method: &MethodDefinition,
    prefix: Document<'static>,
) -> Document<'static> {
    unparse_method_definition_inner(method, prefix, EmitLeadingComments::Yes)
}

/// Whether to emit a method's leading non-doc comments. Whole-file unparse keeps
/// them (file fidelity); the per-method [`unparse_method`] drops them so the
/// per-method source matches its byte span (see `unparse_method`).
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum EmitLeadingComments {
    Yes,
    /// Like [`Self::Yes`], and also re-emit a blank line the source had
    /// between the leading comments and the method (its
    /// `blank_line_after_comments`). Used for top-level standalone methods,
    /// matching the other top-level declarations.
    YesKeepingTrailingGap,
    No,
    /// Like [`Self::No`], for a standalone method, which sits at column 0.
    NoStandalone,
}

/// A method's [`MethodDefinition::end_comments`], each on a line of its own.
fn unparse_end_comments(method: &MethodDefinition) -> Vec<Document<'static>> {
    let mut docs: Vec<Document<'static>> = Vec::new();
    for comment in &method.end_comments {
        if comment.preceding_blank_line {
            docs.push(line());
        }
        docs.push(line());
        docs.push(unparse_comment(comment));
    }
    docs
}

pub(super) fn unparse_method_definition_inner(
    method: &MethodDefinition,
    prefix: Document<'static>,
    emit_leading: EmitLeadingComments,
) -> Document<'static> {
    // The body re-sugars from the method's own `|>` record (ADR 0145).
    let _pipeline_scope = PipelineScope::enter(&method.pipeline_sends);
    let _literal_scope = LiteralCommentScope::enter(&method.literal_comments);
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Non-doc leading comments (section dividers etc.) — emitted only on the
    // whole-file path; the per-method edit unit excludes them.
    let keep_trailing_gap = emit_leading == EmitLeadingComments::YesKeepingTrailingGap;
    // A standalone method sits at column 0, a class member at column 2: the
    // column its doc comment is reflowed at under `next` (BT-6345).
    let standalone = keep_trailing_gap || emit_leading == EmitLeadingComments::NoStandalone;
    let doc_indent = if standalone { 0 } else { 2 };
    let emit_leading = matches!(
        emit_leading,
        EmitLeadingComments::Yes | EmitLeadingComments::YesKeepingTrailingGap
    );
    if emit_leading {
        docs.extend(unparse_comment_attachment_leading(&method.comments));
    }

    // A method with no doc comment of its own still needs a separator after
    // a preserved, earlier `///` block that broke away from a different
    // declaration — otherwise the orphaned block re-attaches to
    // this method as its doc comment on the next parse. When the method
    // *does* have its own doc comment, the blank-line push inside the `if
    // let Some(doc)` block below already covers this (it fires for any
    // non-empty leading comments, orphaned or not) — do not also push here,
    // or the separator doubles up.
    if method.doc_comment.is_none()
        && emit_leading
        && (leading_ends_with_orphaned_doc_comment(&method.comments)
            || (keep_trailing_gap && method.comments.blank_line_after_comments))
    {
        docs.push(line());
    }

    // Doc comment — emit `///` for empty lines (no trailing space)
    if let Some(doc) = &method.doc_comment {
        // Blank line between leading comments and doc comment (e.g. section separators)
        if emit_leading && !method.comments.leading.is_empty() {
            docs.push(line());
        }
        docs.extend(unparse_doc_comment(doc, doc_indent));
    }

    // Emit @expect directive before the method declaration
    if let Some((ref cats, ref reason, _)) = method.expect {
        docs.push(unparse_declaration_expect(cats, reason.as_ref()));
    }

    // Optional prefix (e.g. "class ") then method signature. The signature
    // and the body form one group (BT-6288): when the whole
    // method does not fit on a line, the header is measured alone, so it
    // stays on one line when it fits and the body moves to the next line,
    // and wraps one keyword per line when it does not.
    let mut header_and_body: Vec<Document<'static>> = Vec::new();
    header_and_body.push(prefix);
    header_and_body.push(group(unparse_method_signature(method)));

    // Body — single expression with no leading comments goes on the same line;
    // multi-expression bodies (or expressions with leading comments) go on new lines.
    match method.body.as_slice() {
        [] => {
            // Empty body — just the signature
            if let Some(trail) = &method.comments.trailing {
                header_and_body.push(Document::Str("  "));
                header_and_body.push(unparse_comment(trail));
            }
            header_and_body.push(nest(2, concat(unparse_end_comments(method))));
        }
        // A comment after the `=>` forces the multi-line shape below, which
        // prints it right after the arrow (BT-6302).
        [single]
            if single.comments.leading.is_empty()
                && method.comments.trailing.is_none()
                && method.header_comments.is_empty()
                && method.end_comments.is_empty() =>
        {
            // Single expression with no leading comments — try inline,
            // break to indented next line if too wide or if body is multi-line.
            let body = unparse_expression(&single.expression);
            let trail_doc = if let Some(trail) = &single.comments.trailing {
                docvec!["  ", unparse_comment(trail)]
            } else {
                nil()
            };
            // If the body renders as multi-line, always break to next line
            // to avoid half the expression dangling on the signature line.
            let body_str = render(&body);
            if body_str.contains('\n') {
                header_and_body.push(nest(2, docvec![line(), body, trail_doc]));
            } else if is_atomic_body(&single.expression) {
                // The break belongs to the method's own group, so the header
                // is measured on its own (see above).
                header_and_body.push(nest(2, docvec![break_("", " "), body, trail_doc]));
            } else {
                let signature = group(unparse_method_signature(method));
                let prefix = header_and_body.remove(0);
                header_and_body.clear();
                header_and_body.push(joined_or_below(prefix, signature, body, trail_doc));
            }
        }
        stmts => {
            // Multiple expressions, or single with leading comments — emit on new lines
            if let Some(trail) = &method.comments.trailing {
                header_and_body.push(Document::Str("  "));
                header_and_body.push(unparse_comment(trail));
            }
            let mut body_docs: Vec<Document<'static>> = Vec::new();
            let expressions = statement_expression_docs(stmts);
            for (stmt, expression) in stmts.iter().zip(expressions) {
                // Emit an extra blank line before statements that had one in source
                if stmt.preceding_blank_line {
                    // Use a raw newline for blank lines to avoid trailing whitespace
                    // from indentation on empty lines.
                    body_docs.push(line());
                }
                body_docs.push(line());
                body_docs.extend(unparse_comment_attachment_leading(&stmt.comments));
                body_docs.push(expression);
                if let Some(trail) = &stmt.comments.trailing {
                    body_docs.push(Document::Str("  "));
                    body_docs.push(unparse_comment(trail));
                }
            }
            body_docs.extend(unparse_end_comments(method));
            header_and_body.push(nest(2, concat(body_docs)));
        }
    }

    let header_and_body = concat(header_and_body);
    docs.push(group(header_and_body));

    concat(docs)
}

/// `header => body` on one line only when the whole joined line, with the
/// body's trailing comment, fits within four fifths of the line length (80
/// columns at the default), measured from where the method starts (BT-6375
/// rule 8). A header that wraps puts its body below.
fn joined_or_below(
    prefix: Document<'static>,
    signature: Document<'static>,
    body: Document<'static>,
    trail_doc: Document<'static>,
) -> Document<'static> {
    let joined = render_flat(&docvec![
        prefix.clone(),
        signature.clone(),
        " ",
        body.clone(),
        trail_doc.clone()
    ]);
    fits_within(
        isize::try_from(joined_body_limit()).unwrap_or(isize::MAX),
        leaf::raw_text(joined),
        docvec![
            prefix.clone(),
            signature.clone(),
            nest(2, docvec![" ", body.clone(), trail_doc.clone()])
        ],
        docvec![prefix, signature, nest(2, docvec![line(), body, trail_doc])],
    )
}

/// A body that never reads badly beside its header: `@primitive`, a name, a
/// literal, or a unary send to `self` (`self delegate`) (BT-6375 rule 8).
fn is_atomic_body(expr: &crate::ast::Expression) -> bool {
    use crate::ast::{Expression, MessageSelector};
    match expr {
        Expression::Primitive { .. } | Expression::Identifier(..) | Expression::Literal(..) => true,
        Expression::MessageSend {
            receiver,
            selector: MessageSelector::Unary(_),
            is_cast: false,
            ..
        } => receiver.is_self(),
        _ => false,
    }
}

/// Indent of a wrapped method header's or protocol signature's later keyword
/// parts, relative to the header's first line (BT-6374): one level deeper
/// than the body, so the header and the body read as separate.
const METHOD_HEADER_CONTINUATION_INDENT: isize = 4;

/// Builds the method signature (selector + parameters + return type + arrow).
///
/// Delegates the selector/parameters/return-type portion to
/// [`unparse_declaration_signature`] and adds the declaration-only
/// wrapping: `sealed `/`internal ` prefixes and the trailing ` =>`.
fn unparse_method_signature(method: &MethodDefinition) -> Document<'static> {
    let sealed = if method.is_sealed {
        Document::Str("sealed ")
    } else {
        nil()
    };

    let internal = if method.is_internal {
        Document::Str("internal ")
    } else {
        nil()
    };

    if !method.header_comments.is_empty() {
        return docvec![internal, sealed, unparse_commented_header(method)];
    }

    // BT-6288: the keyword parts are separated by a break, and the later
    // parts are indented two levels under the method, so a header that does
    // not fit puts each part on its own line, `=>` ending the last. The
    // enclosing group (see `unparse_method_definition_inner`) decides.
    let signature = unparse_declaration_signature(
        &method.selector,
        &method.parameters,
        method.return_type.as_ref(),
        METHOD_HEADER_CONTINUATION_INDENT,
    );

    docvec![
        internal,
        sealed,
        signature,
        unparse_unchecked_markers(method),
        " =>"
    ]
}

/// The selector, parameters, return type and `=>` of a header with comments in
/// it: one keyword part per line, each followed by the comments of its gap,
/// since a `//` comment ends the line it is on (BT-7059).
fn unparse_commented_header(method: &MethodDefinition) -> Document<'static> {
    let parts = signature_parts(
        &method.selector,
        &method.parameters,
        unparse_type_annotation_wrapping,
    );
    let last = parts.len().saturating_sub(1);
    let mut docs: Vec<Document<'static>> = Vec::new();
    for (i, part) in parts.into_iter().enumerate() {
        if i > 0 {
            docs.push(line());
        }
        docs.push(part);
        if i == last {
            if let Some(ret) = &method.return_type {
                docs.push(docvec![" -> ", unparse_type_annotation_wrapping(ret)]);
            }
            docs.push(unparse_unchecked_markers(method));
        }
        let Some(gap) = method.header_comments.get(i) else {
            continue;
        };
        for comment in &gap.same_line {
            docs.push(docvec!["  ", unparse_comment(comment)]);
        }
        for comment in &gap.own_line {
            docs.push(line());
            docs.push(unparse_comment(comment));
        }
    }
    let ends_in_comment = method
        .header_comments
        .get(last)
        .is_some_and(|gap| !gap.is_empty());
    let arrow = if ends_in_comment {
        docvec![line(), "=>"]
    } else {
        Document::Str(" =>")
    };
    nest(
        METHOD_HEADER_CONTINUATION_INDENT,
        docvec![concat(docs), arrow],
    )
}

/// ` @unchecked(p)` for each unchecked parameter (ADR 0160 §9), in source order.
fn unparse_unchecked_markers(method: &MethodDefinition) -> Document<'static> {
    let markers: Vec<Document<'static>> = method
        .unchecked_params
        .iter()
        .map(|param| docvec![" @unchecked(", leaf::ident(&param.name), ")"])
        .collect();
    concat(markers)
}

pub(super) fn unparse_keyword_part(part: &KeywordPart) -> Document<'static> {
    leaf::ident(&part.keyword)
}

/// Builds a [`Document`] for a [`StateDeclaration`].
///
/// Emits non-doc comments, doc comment, then
/// `[internal] [late] state: name [:: Type] [= default]`.
#[must_use]
pub(crate) fn unparse_state_declaration(state: &StateDeclaration) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Non-doc leading comments
    docs.extend(unparse_comment_attachment_leading(&state.comments));

    // Blank line between a preserved, earlier `///` block that broke away
    // from a different declaration and this field's own doc
    // comment — see `leading_ends_with_orphaned_doc_comment`.
    if leading_ends_with_orphaned_doc_comment(&state.comments) {
        docs.push(line());
    }

    // Doc comment — emit `///` for empty lines (no trailing space)
    if let Some(doc) = &state.doc_comment {
        docs.extend(unparse_doc_comment(doc, 2));
    }

    // Emit @expect directive before the declaration
    if let Some((ref cats, ref reason, _)) = state.expect {
        docs.push(unparse_declaration_expect(cats, reason.as_ref()));
    }

    let keyword = state.declared_keyword.as_str();
    let mut decl: Vec<Document<'static>> = Vec::new();
    // `internal` (ADR 0071), then `late` (ADR 0124 §1), precede the declaration
    // keyword, matching the class-header modifier position.
    if state.is_internal {
        decl.push(Document::Str("internal "));
    }
    if state.slot_kind == SlotKind::Late {
        decl.push(Document::Str("late "));
    }
    decl.push(Document::Str(keyword));
    decl.push(leaf::ident(&state.name.name));

    if let Some(ty) = &state.type_annotation {
        decl.push(Document::Str(" :: "));
        decl.push(group(unparse_type_annotation_wrapping(ty)));
    }

    if let Some(default) = &state.default_value {
        decl.push(Document::Str(" ="));
        decl.push(value_with_separator(default, " "));
    }

    // Trailing comment
    if let Some(trail) = &state.comments.trailing {
        decl.push(Document::Str("  "));
        decl.push(unparse_comment(trail));
    }

    docs.push(concat(decl));
    concat(docs)
}

/// Builds a [`Document`] for a [`ProtocolUse`] — a `uses:` line in a class
/// body (ADR 0127 §2).
///
/// `uses: [package@]ProtocolName[(TypeArgs)] [excluding: #(#sel, …)]
/// [overriding: #(#sel, …)]`. No `aliasing:` clause yet — it is reserved
/// but not stored on this node (not yet supported in v1).
fn unparse_protocol_use(use_line: &ProtocolUse) -> Document<'static> {
    let mut decl: Vec<Document<'static>> = unparse_comment_attachment_leading(&use_line.comments);
    if let Some((ref cats, ref reason, _)) = use_line.expect {
        decl.push(unparse_declaration_expect(cats, reason.as_ref()));
    }
    decl.push(Document::Str("uses: "));

    if let Some(pkg) = &use_line.package {
        decl.push(leaf::ident(&pkg.name));
        decl.push(Document::Str("@"));
    }
    decl.push(leaf::ident(&use_line.protocol.name));

    if !use_line.type_args.is_empty() {
        decl.push(Document::Str("("));
        for (i, ta) in use_line.type_args.iter().enumerate() {
            if i > 0 {
                decl.push(Document::Str(", "));
            }
            decl.push(unparse_type_annotation_wrapping(ta));
        }
        decl.push(Document::Str(")"));
    }

    if !use_line.excluding.is_empty() {
        decl.push(Document::Str(" excluding: "));
        decl.push(unparse_selector_symbol_list(&use_line.excluding));
    }

    if !use_line.overriding.is_empty() {
        decl.push(Document::Str(" overriding: "));
        decl.push(unparse_selector_symbol_list(&use_line.overriding));
    }

    if let Some(trail) = &use_line.comments.trailing {
        decl.push(Document::Str("  "));
        decl.push(unparse_comment(trail));
    }

    concat(decl)
}

/// Builds a [`Document`] for a `#(#sel, #sel2, …)` selector-symbol list —
/// a `uses:` line's `excluding:`/`overriding:` argument (ADR 0127 §2).
///
/// Delegates each entry to [`unparse_literal`] (as `Literal::Symbol`) so the
/// same quoting rule (`#'sel with space'`) applies here as everywhere else a
/// symbol is printed, rather than re-deriving it.
fn unparse_selector_symbol_list(selectors: &[Identifier]) -> Document<'static> {
    let mut parts: Vec<Document<'static>> = vec![Document::Str("#(")];
    for (i, sel) in selectors.iter().enumerate() {
        if i > 0 {
            parts.push(Document::Str(", "));
        }
        parts.push(unparse_literal(&Literal::Symbol(sel.name.clone())));
    }
    parts.push(Document::Str(")"));
    concat(parts)
}

// --- Expect category unparsing ---

/// The `@expect` line above a declaration, with its line break.
fn unparse_declaration_expect(
    cats: &[ExpectCategory],
    reason: Option<&EcoString>,
) -> Document<'static> {
    let mut docs = vec![Document::Str("@expect "), unparse_expect_categories(cats)];
    if let Some(reason) = reason {
        docs.push(docvec![" \"", leaf::string_content(reason), "\""]);
    }
    docs.push(line());
    concat(docs)
}

fn unparse_expect_category(cat: ExpectCategory) -> Document<'static> {
    Document::Str(cat.as_str())
}

/// Unparses a (possibly multi-category) `@expect` category list as
/// `cat1, cat2, ...`.
pub(super) fn unparse_expect_categories(cats: &[ExpectCategory]) -> Document<'static> {
    let docs: Vec<Document<'static>> = cats.iter().copied().map(unparse_expect_category).collect();
    join_docs(docs, ", ")
}
