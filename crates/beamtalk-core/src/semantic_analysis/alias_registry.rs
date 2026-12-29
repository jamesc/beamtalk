// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Type alias registry (ADR 0108 Phases 2–3).
//!
//! **DDD Context:** Semantic Analysis
//!
//! Mirrors [`ProtocolRegistry`](crate::semantic_analysis::protocol_registry::ProtocolRegistry)'s
//! shape: a name → metadata map built once per compile from `Module::type_aliases`,
//! consulted by [`resolve_type_annotation`](crate::semantic_analysis::type_checker::resolve_type_annotation)
//! at annotation-resolution time (ADR 0108 Semantics: `subst` → alias table →
//! nominal class).
//!
//! **Batch registration order** (ADR 0108 Semantics/Implementation):
//! classes, then protocols (today's order), then aliases last — so
//! [`register_module`](AliasRegistry::register_module) assumes the
//! [`ClassHierarchy`] and [`ProtocolRegistry`] it is given are already fully
//! built for the current module. An alias colliding with either a class or a
//! protocol always has a fully-formed registry to check against, giving
//! bidirectional collision detection *within a single batch compile* for
//! free: since the whole module is parsed up front, a class or protocol that
//! textually follows a `type` declaration in source is still registered
//! first in *processing* order, so the alias side always sees it. A live
//! REPL/hot-reload session can arrive in the opposite order — a `type Foo`
//! declared in one turn, then a live `class Foo` redefinition in a later
//! turn — which this module's own registration order cannot see across
//! turns. That gap is closed not with new logic here, but by
//! the compiler-port wiring (`beamtalk-compiler-port/src/main.rs`'s
//! `handle_compile`/`handle_compile_method`) to thread session
//! carried-over aliases (`known_type_aliases`) into every class/protocol-
//! defining compile, not just `compile_expression` — once
//! [`add_pre_loaded`](AliasRegistry::add_pre_loaded) actually sees the
//! earlier-turn alias, its existing `hierarchy.has_class`/
//! `protocol_registry.has_protocol` check already catches the collision.
//!
//! **Recursive aliases** (ADR 0164 §2, §3):
//! [`register_module`](AliasRegistry::register_module),
//! [`add_pre_loaded`](AliasRegistry::add_pre_loaded), and
//! [`redefine_alias`](AliasRegistry::redefine_alias) all compute the
//! strongly connected components of the alias reference graph — edges are
//! RHS references to other registered alias names — and run the §3 checks
//! (guardedness, regularity, restricted operators) on every recursive one
//! ([`AliasGraph`]). A recursive alias the checks accept is rejected only
//! when its component has parameters (ADR 0164 phase 7). A batch-time rejection (via `register_module`
//! or `add_pre_loaded`) is a non-fatal diagnostic (the alias still
//! registers); a live redefinition that would introduce one is rejected
//! outright, leaving the alias table unchanged.
//!
//! **References:**
//! - `docs/ADR/0108-named-union-type-aliases.md` — Semantics (Namespace,
//!   Single-letter names, No recursion), Implementation
//! - `docs/ADR/0068-parametric-types-and-protocols.md` — the namespace and
//!   `TypeAnnotation` machinery this extends

use std::collections::HashMap;
use std::sync::Arc;

use ecow::{EcoString, eco_format};

use crate::ast::{Identifier, Module, TypeAliasDefinition, TypeAnnotation, to_module_name};
use crate::ast_walker::for_each_type_child;
use crate::semantic_analysis::alias_graph::AliasGraph;
#[cfg(doc)]
use crate::semantic_analysis::alias_graph::ComponentReport;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::class_hierarchy::DeclaredType;
use crate::semantic_analysis::namespace_collision::{
    Declared, Existing, Origin, namespace_collision,
};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::type_checker::{
    AliasDeps, InferredType, ResolutionContext, resolve_bare_declared_name, resolve_type_annotation,
};
use crate::semantic_analysis::walk_steps;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, DiagnosticSubject, Span};

/// A diagnostic from seeding pre-loaded aliases, with the file it is reported
/// in (`None` when that is unknown) and the alias it is about.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SeededDiagnostic {
    /// The diagnostic; its span lies in `file`.
    pub diagnostic: Diagnostic,
    /// The file whose alias declaration the diagnostic is reported at.
    pub file: Option<EcoString>,
    /// The name of the alias the diagnostic is about; `None` for a
    /// recursive-alias cycle, which names several.
    pub alias: Option<EcoString>,
    /// Set for an error about a recursive alias (ADR 0164 §3): the name of the
    /// alias at whose declaration it is reported.
    pub recursive: Option<EcoString>,
}

/// The identity of one alias declaration (ADR 0164 §4, §7): what an
/// [`InferredType::AliasRef`](crate::semantic_analysis::type_checker::InferredType::AliasRef)
/// names besides the alias's name.
///
/// It shares the registry's own [`AliasInfo`], so equality is "the same
/// declaration": the same name, parameters, body, file, span and package. Two
/// declarations of one name (a REPL turn redefining it, a file edited) are
/// never equal, which is what lets a stale reference be told apart from the
/// current one. Nothing resolved is stored here (ADR 0108): the body is the
/// declared annotation, re-resolved on every unfold.
#[derive(Debug, Clone)]
pub struct AliasDecl(Arc<AliasInfo>);

impl AliasDecl {
    /// The declaration this identifies.
    #[must_use]
    pub fn info(&self) -> &AliasInfo {
        &self.0
    }
}

impl PartialEq for AliasDecl {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0) || self.0 == other.0
    }
}

impl Eq for AliasDecl {}

/// Information about a type alias in the registry.
///
/// **DDD Context:** Semantic Analysis — Value Object
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AliasInfo {
    /// The alias name (e.g., `RestartStrategy`).
    pub name: EcoString,
    /// The declared type parameter names, in order (`["T"]` for `type
    /// Option(T) = T | Nil`; ADR 0164 §1, §7). Empty for a non-parametric
    /// alias. Every alias source this is built from (a parsed file, the
    /// stdlib's generated alias sources, a REPL turn's carried-over
    /// declaration, a dependency's re-parsed source) is the declaration's
    /// text, so text written before parameters existed has no parameter
    /// list and reads as none.
    pub params: Vec<EcoString>,
    /// The declared right-hand-side annotation — stored unresolved (ADR
    /// 0108: eager expansion happens at *reference* resolution time, not at
    /// registration time, so a chain of aliases referencing each other
    /// still resolves through the same `resolve_type_annotation` recursion
    /// used for every other annotation).
    pub annotation: TypeAnnotation,
    /// Whether this alias is package-private (ADR 0071 `internal` modifier,
    /// ADR 0108 Phase 5): `internal type Foo = ...`.
    ///
    /// An internal alias declared in a *different* package than the current
    /// compilation is never seeded into the consumer's alias table at all
    /// ([`AliasRegistry::add_pre_loaded`] excludes it at the seeding
    /// boundary) — so by the time an `AliasInfo` with `is_internal: true` is
    /// visible in *any* registry, it is guaranteed to belong to the current
    /// package. Leakage checks therefore don't need to re-derive "current
    /// package" from `package` themselves the way
    /// [`crate::semantic_analysis::class_hierarchy::ClassInfo`]'s checks do
    /// — but `add_pre_loaded` itself still needs `package` to tell a
    /// same-package cross-file alias (must stay visible — ADR 0108: internal
    /// aliases are usable in `internal` signatures *within their declaring
    /// package*, not just their declaring file) apart from a dependency's
    /// internal alias (must never be seeded).
    pub is_internal: bool,
    /// Package that declares this alias (ADR 0070/0071), mirroring
    /// [`crate::semantic_analysis::class_hierarchy::ClassInfo::package`].
    /// `None` for `extract_alias_infos`'s raw output — populated by the
    /// caller (build pipeline) before merging into `pre_loaded_aliases`, the
    /// same way `ClassInfo::package` is populated downstream of
    /// `ClassHierarchy::extract_class_infos`.
    pub package: Option<EcoString>,
    /// Source span of the `type Name = ...` declaration (for diagnostics).
    pub span: Span,
    /// Path of the file that declares this alias, when its caller knows it
    /// (`None` for the baked stdlib snapshot, a REPL turn and
    /// [`Self::from_definition`]'s raw output). [`span`](Self::span) is an
    /// offset into *this* file, so a diagnostic about the alias is reported
    /// against it — see [`PackageContext::alias_collisions`]. Part of the
    /// alias's identity: two declarations in different files are never "the
    /// same declaration" to [`AliasRegistry::add_pre_loaded`].
    ///
    /// [`PackageContext::alias_collisions`]: crate::semantic_analysis::PackageContext::alias_collisions
    pub file: Option<EcoString>,
}

/// One declared `type` alias as a tool shows it (ADR 0164): the row the
/// `.app` file's `{type_aliases, ...}` key, `browse-type-aliases` and
/// `:help <Alias>` all render from. Built by [`alias_declarations`], the one
/// place the display fields are derived, so no surface keeps its own copy.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AliasDeclaration {
    /// The alias name.
    pub name: String,
    /// The declared type parameter names, empty for none.
    pub params: Vec<String>,
    /// In a cycle of the alias reference graph (a self-reference included).
    pub recursive: bool,
    /// The right-hand side in Beamtalk display form.
    pub expansion: String,
    /// The `///` doc comment, if any.
    pub doc: Option<String>,
    /// The caller's label for the file that declares it.
    pub source_file: String,
    /// Declared `internal type`.
    pub internal: bool,
}

/// The declarations of every `type` alias in `files` (a label for each file
/// and its parsed module), in file order. `recursive` is decided over the
/// whole set, since a cycle can span files of one package.
#[must_use]
pub fn alias_declarations<'a>(
    files: impl IntoIterator<Item = (String, &'a Module)>,
) -> Vec<AliasDeclaration> {
    let mut result = Vec::new();
    let mut infos = Vec::new();
    for (label, module) in files {
        infos.extend(AliasRegistry::extract_alias_infos(module));
        for def in &module.type_aliases {
            result.push(AliasDeclaration {
                name: def.name.name.to_string(),
                params: def.params.iter().map(|p| p.name.name.to_string()).collect(),
                recursive: false,
                expansion: crate::unparse::unparse_type_annotation_display(&def.annotation),
                doc: def.doc_comment.clone(),
                source_file: label.clone(),
                internal: def.is_internal,
            });
        }
    }
    let registry = AliasRegistry::from_module_declarations_with_pre_loaded(
        &Module::new(Vec::new(), crate::source_analysis::Span::default()),
        &infos,
    );
    for decl in &mut result {
        decl.recursive = registry.is_recursive(&decl.name);
    }
    result
}

/// [`alias_declarations`] over source files on disk: each file is read and
/// parsed (an unreadable file contributes nothing, a file with parse errors
/// whatever parsed), and labelled by its path relative to `root` with `/`
/// separators — the `source_file` every surface shows (`.app` file,
/// `browse-type-aliases`, `:help`). The one place that rule lives.
#[must_use]
pub fn alias_declarations_in_files(
    files: &[camino::Utf8PathBuf],
    root: Option<&camino::Utf8Path>,
) -> Vec<AliasDeclaration> {
    let modules: Vec<(String, Module)> = files
        .iter()
        .filter_map(|file| {
            let source = std::fs::read_to_string(file.as_std_path()).ok()?;
            let tokens = crate::source_analysis::lex_with_eof(&source);
            let (module, _diagnostics) = crate::source_analysis::parse(tokens);
            let label = root
                .and_then(|root| file.strip_prefix(root).ok())
                .unwrap_or(file)
                .as_str()
                .replace('\\', "/");
            Some((label, module))
        })
        .collect();
    alias_declarations(
        modules
            .iter()
            .map(|(label, module)| (label.clone(), module)),
    )
}

impl AliasInfo {
    /// Builds an [`AliasInfo`] from a parsed [`TypeAliasDefinition`].
    ///
    /// `pub` (ADR 0108 Phase 8): the REPL's cross-turn alias
    /// persistence re-parses each previously-declared `type Name = ...` line
    /// standalone (the session has no live BEAM artifact to recover an
    /// alias from, unlike a class — see `AliasRegistry::add_pre_loaded`) and
    /// needs this constructor to turn the result into an `AliasInfo` without
    /// going through a full `Module`/`register_module` batch.
    #[must_use]
    pub fn from_definition(def: &TypeAliasDefinition) -> Self {
        Self {
            name: def.name.name.clone(),
            params: def.params.iter().map(|p| p.name.name.clone()).collect(),
            annotation: def.annotation.clone(),
            is_internal: def.is_internal,
            package: None,
            span: def.span,
            file: None,
        }
    }
}

impl AliasInfo {
    /// The declared right-hand side as a [`DeclaredType`], each parameter
    /// bound to `Dynamic` (ADR 0164 §5: a bare parametric alias gets
    /// `Dynamic` for every argument). The same as
    /// [`instantiate`](Self::instantiate) with no arguments.
    #[must_use]
    pub fn declared_body(&self) -> DeclaredType {
        self.instantiate(&[])
    }

    /// The declared right-hand side with `args` substituted for the
    /// parameters (ADR 0164 §5): `Option(T) = T | Nil` instantiated with
    /// `Integer` is `Integer | Nil`. Substitution is simultaneous, so an
    /// argument that mentions a name that is also a parameter (the caller's
    /// own `T`) is never rewritten. A missing argument is `Dynamic`, and an
    /// extra one is ignored; the use-site count warning reports both. The one
    /// place an alias body becomes a type, for the resolver and every alias
    /// expander.
    #[must_use]
    pub fn instantiate(&self, args: &[DeclaredType]) -> DeclaredType {
        substitute_params(&self.declared_annotation(), &self.params, args)
    }

    /// The declared right-hand side as a [`DeclaredType`], parameters
    /// unbound. Only for an expander that substitutes the arguments itself
    /// after expanding the body ([`substitute_params`]); everything else
    /// reads [`instantiate`](Self::instantiate).
    #[must_use]
    pub fn declared_annotation(&self) -> DeclaredType {
        DeclaredType::from(&self.annotation)
    }

    /// Whether the alias declares type parameters (`type Option(T) = ...`).
    /// A reference to it with arguments (`Option(Integer)`) is an
    /// instantiation of the alias, never a nominal class named after it.
    #[must_use]
    pub fn is_parametric(&self) -> bool {
        !self.params.is_empty()
    }
}

/// `body` with `args` substituted for `params`, simultaneously (ADR 0164
/// §5): a missing argument is `Dynamic` and an extra one is ignored. A union
/// an argument brings into a union is flattened into it and a member it
/// repeats is dropped, so `Opt(Nil)` of `type Opt(T) = T | Nil` reads `Nil`,
/// not `Nil | Nil`. The one rule for binding an alias's arguments, shared by
/// [`AliasInfo::instantiate`] and the export-time internal-alias expander.
#[must_use]
pub fn substitute_params(
    body: &DeclaredType,
    params: &[EcoString],
    args: &[DeclaredType],
) -> DeclaredType {
    let bindings: Vec<(EcoString, DeclaredType)> = params
        .iter()
        .enumerate()
        .map(|(i, p)| {
            let arg = args
                .get(i)
                .cloned()
                .unwrap_or_else(|| DeclaredType::simple("Dynamic"));
            (p.clone(), arg)
        })
        .collect();
    flatten_unions(body.substitute(&bindings))
}

/// `ty` with every union's nested unions flattened into it and its repeated
/// members dropped; a union left with one member is that member.
fn flatten_unions(ty: DeclaredType) -> DeclaredType {
    match ty {
        DeclaredType::Union(members) => {
            let mut flat: Vec<DeclaredType> = Vec::with_capacity(members.len());
            for member in members {
                let member = flatten_unions(member);
                let parts = match member {
                    DeclaredType::Union(inner) => inner,
                    other => vec![other],
                };
                for part in parts {
                    if !flat.contains(&part) {
                        flat.push(part);
                    }
                }
            }
            if flat.len() == 1 {
                flat.pop().unwrap_or(DeclaredType::Union(Vec::new()))
            } else {
                DeclaredType::Union(flat)
            }
        }
        DeclaredType::Generic { base, parameters } => DeclaredType::Generic {
            base,
            parameters: parameters.into_iter().map(flatten_unions).collect(),
        },
        DeclaredType::Difference { base, excluded } => DeclaredType::Difference {
            base: Box::new(flatten_unions(*base)),
            excluded: Box::new(flatten_unions(*excluded)),
        },
        DeclaredType::Intersection { left, right } => DeclaredType::Intersection {
            left: Box::new(flatten_unions(*left)),
            right: Box::new(flatten_unions(*right)),
        },
        other => other,
    }
}

/// Registry of type alias declarations for compile-time annotation
/// resolution (ADR 0108 Phase 2).
///
/// **DDD Context:** Semantic Analysis — Domain Service
///
/// Maps alias names to the [`TypeAnnotation`] they name. Built during
/// semantic analysis alongside the [`ClassHierarchy`] and [`ProtocolRegistry`]
/// — see module docs for the required batch registration order.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct AliasRegistry {
    aliases: HashMap<EcoString, Arc<AliasInfo>>,
    /// Keys (see [`ComponentReport::key`]) of the recursive components
    /// already reported by [`register_module`](Self::register_module) and
    /// [`add_pre_loaded`](Self::add_pre_loaded) — those methods
    /// re-scans the *whole* accumulated `aliases` map on every
    /// call (see its doc), so a package-wide caller seeding this registry
    /// across several `register_module` calls (one per file) would
    /// otherwise see the same still-rejected component re-reported on every
    /// subsequent call. Never *consulted* by
    /// [`redefine_alias`](Self::redefine_alias) — a live redefinition's
    /// diagnostics are always a fresh, one-off judgement of that single
    /// trial, never deduplicated against history — but a *successful*
    /// redefinition clears this set entirely: it just proved (by committing)
    /// that the new table has no rejected recursive alias, so any key left
    /// over from before describes a problem that no longer exists and must
    /// not silently suppress a later `register_module` call that
    /// reintroduces it from scratch.
    reported_components: std::collections::HashSet<Vec<EcoString>>,
    /// What [`is_recursive`](Self::is_recursive) has decided for this table
    /// (see [`RecursionCache`]). Cleared by every change to `aliases`.
    recursion: RecursionCache,
}

/// The answers [`AliasRegistry::is_recursive`] has computed for one alias
/// table, each with the names deciding it read.
///
/// Deciding whether an alias is recursive builds its reference graph, which
/// reads its whole reference closure; asked once per expansion step, that is
/// quadratic. The answer depends on the table alone, so it is kept with the
/// table and dropped whenever the table changes. What the decision read
/// depends on nothing else either, so a cached answer replays exactly those
/// names as consulted (ADR 0164 §7): every analysis that asks records the
/// same dependencies, whether it computed the answer or found it here.
///
/// Not part of the registry's value: a clone starts empty and equality
/// ignores it.
#[derive(Debug, Default)]
struct RecursionCache(std::sync::Mutex<HashMap<EcoString, Arc<RecursionFact>>>);

/// One cached answer of [`AliasRegistry::is_recursive`] and
/// [`AliasRegistry::lazy_reference`].
#[derive(Debug)]
struct RecursionFact {
    recursive: bool,
    /// The alias is recursive, its component passes ADR 0164 §3, and no
    /// member of the component has parameters: a reference to it resolves
    /// to a lazy `AliasRef` (phase 4b accepts these; recursive aliases with
    /// parameters wait for phase 7).
    lazy: bool,
    /// The alias's reference closure, sorted: what a reference to it depends
    /// on (ADR 0164 §7).
    closure: Vec<EcoString>,
    /// Every name the decision recorded as consulted.
    consulted: Vec<EcoString>,
}

impl RecursionCache {
    fn clear(&mut self) {
        self.0
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear();
    }

    /// The fact for `name`, computed by `decide` (which returns the answer
    /// and the names it consulted) on a miss.
    fn get_or_insert(
        &self,
        name: &str,
        decide: impl FnOnce() -> RecursionFact,
    ) -> Arc<RecursionFact> {
        let cached = self
            .0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(name)
            .cloned();
        if let Some(fact) = cached {
            return fact;
        }
        let fact = Arc::new(decide());
        self.0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(EcoString::from(name), Arc::clone(&fact));
        fact
    }
}

impl Clone for RecursionCache {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl PartialEq for RecursionCache {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl Eq for RecursionCache {}

/// Converts an alias name to its generated Erlang `-type` name.
///
/// Mirrors [`to_module_name`]'s `CamelCase` → `snake_case` convention (e.g.
/// `RestartStrategy` → `restart_strategy`) so the emitted `-type` reads as
/// idiomatic Erlang, matching the ADR 0108 goal of a more idiomatic FFI
/// boundary for Erlang/Elixir consumers.
///
/// A name that `erl_lint` treats as a built-in type (`Timeout` → `timeout()`)
/// cannot be redefined, so it gets a `bt__` prefix (`bt__timeout`). Only
/// clashing names are mangled; every other alias keeps its plain `snake_case`
/// name. Both the definition and every reference go through this function,
/// so they always agree.
pub fn alias_erlang_type_name(alias_name: &str) -> String {
    let name = to_module_name(alias_name);
    if ERLANG_BUILTIN_TYPE_NAMES.contains(&name.as_str()) {
        format!("bt__{name}")
    } else {
        name
    }
}

/// Names (any arity) of Erlang's built-in types, which `-type` may not
/// redefine (`erl_internal:is_type/2` plus the type-system keywords).
pub const ERLANG_BUILTIN_TYPE_NAMES: &[&str] = &[
    "any",
    "arity",
    "atom",
    "binary",
    "bitstring",
    "bool",
    "boolean",
    "byte",
    "char",
    "dynamic",
    "float",
    "fun",
    "function",
    "identifier",
    "integer",
    "iodata",
    "iolist",
    "list",
    "map",
    "maybe_improper_list",
    "mfa",
    "module",
    "neg_integer",
    "nil",
    "no_return",
    "node",
    "non_neg_integer",
    "none",
    "nonempty_binary",
    "nonempty_bitstring",
    "nonempty_improper_list",
    "nonempty_list",
    "nonempty_maybe_improper_list",
    "nonempty_string",
    "number",
    "pid",
    "port",
    "pos_integer",
    "reference",
    "string",
    "term",
    "timeout",
    "tuple",
];

/// What to do about two aliases with one Erlang `-type`, for the hint of every
/// diagnostic that reports it.
pub const ERLANG_TYPE_COLLISION_HINT: &str = "Rename one of the two aliases: an alias's Erlang type is \
     its name in snake_case, so names that differ only in capitals and underscores become one type";

/// The error for `alias`, declared at `span`, having the Erlang `-type` of
/// `other`.
fn erlang_type_collision(alias: &AliasInfo, other: &AliasInfo, span: Span) -> Diagnostic {
    Diagnostic::error(
        format!(
            "type alias `{}` maps to the same Erlang type name `{}()` as {}; rename one",
            alias.name,
            alias_erlang_type_name(&alias.name),
            other.name_and_file(),
        ),
        span,
    )
    .with_hint(ERLANG_TYPE_COLLISION_HINT)
    .with_category(DiagnosticCategory::Type)
}

impl AliasInfo {
    /// Whether this alias and `other` generate one Erlang `-type`
    /// (`MyType`/`My_type`, `BT__Timeout`/`Timeout`), which a module may not
    /// define twice. Erlang tells types apart by name and arity, so aliases
    /// with different numbers of parameters never collide.
    #[must_use]
    pub fn same_erlang_type(&self, other: &Self) -> bool {
        self.params.len() == other.params.len()
            && alias_erlang_type_name(&self.name) == alias_erlang_type_name(&other.name)
    }

    /// The alias's name in backquotes, with the file that declares it when that
    /// is known.
    #[must_use]
    pub fn name_and_file(&self) -> String {
        match &self.file {
            Some(file) => format!("`{}` ({file})", self.name),
            None => format!("`{}`", self.name),
        }
    }
}

impl AliasRegistry {
    /// Creates an empty alias registry.
    #[must_use]
    pub fn new() -> Self {
        Self {
            aliases: HashMap::new(),
            reported_components: std::collections::HashSet::new(),
            recursion: RecursionCache::default(),
        }
    }

    /// Registers type aliases from a parsed module.
    ///
    /// Must be called *after* `hierarchy` and `protocol_registry` are fully
    /// populated for the current module (ADR 0108: classes → protocols →
    /// aliases) — see module docs.
    ///
    /// Returns diagnostics for:
    /// - Namespace collisions (alias name matches an existing class or
    ///   protocol name — ADR 0108 Semantics: aliases share the single
    ///   class/protocol namespace)
    /// - Duplicate alias definitions
    /// - Two aliases of this module with one generated Erlang `-type`
    ///   ([`AliasInfo::same_erlang_type`]). A collision with an alias of
    ///   another file is not reported here: it matters only to a module that
    ///   uses both, so codegen reports it there.
    /// - Unbound single-letter type variables on the RHS (ADR 0108: a bare
    ///   unbound single letter on an alias RHS, e.g. `type Timeout = Integer
    ///   | T`, is a declaration error rather than a phantom class named `T`
    ///   — checked via its own pass, since a top-level `type` declaration
    ///   has no enclosing method and `subst` is always empty there). A
    ///   declared parameter (`type Timeout(T) = ...`, ADR 0164) is bound.
    /// - The alias's own parameters (ADR 0164 §5): a duplicate, a parameter
    ///   with the name of a class, protocol or alias, and a parameter given
    ///   type arguments are errors; an unused parameter is a warning.
    ///
    /// A colliding or duplicate name is skipped entirely (not inserted), so
    /// later resolution cannot pick it up — mirroring
    /// [`ProtocolRegistry::register_module`]'s skip-on-collision behaviour.
    /// An unbound-type-variable error is non-fatal: the alias still
    /// registers so the rest of the declaration (and any following
    /// declarations) still get checked.
    pub fn register_module(
        &mut self,
        module: &Module,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) -> Vec<Diagnostic> {
        let mut diagnostics = Vec::new();
        // The declarations this call inserted: a colliding or duplicate one is
        // skipped whole, its parameters included.
        let mut registered: Vec<&TypeAliasDefinition> = Vec::new();

        for alias_def in &module.type_aliases {
            let name = &alias_def.name.name;

            // Namespace collision: alias name matches a class or protocol name.
            if let Some(diag) = namespace_collision_diagnostic(
                name,
                alias_def.name.span,
                hierarchy,
                protocol_registry,
            ) {
                diagnostics.push(diag);
                continue;
            }

            // Duplicate alias definition (may collide with a pre-loaded alias
            // from another file, so this read is a consulted dependency).
            crate::semantic_analysis::consulted::record_name(name);
            if self.aliases.contains_key(name) {
                diagnostics.push(
                    Diagnostic::error(
                        format!("Duplicate type alias definition: `{name}`"),
                        alias_def.name.span,
                    )
                    .with_hint(
                        "Remove the duplicate definition — each type alias can only be \
                         defined once",
                    )
                    .with_category(DiagnosticCategory::Type),
                );
                continue;
            }

            // Two aliases of this module with one Erlang `-type` would emit it
            // twice: report it, never rename silently.
            let info = AliasInfo::from_definition(alias_def);
            if let Some(first) = registered
                .iter()
                .filter_map(|r| self.aliases.get(&r.name.name))
                .find(|first| first.same_erlang_type(&info))
            {
                diagnostics.push(erlang_type_collision(&info, first, alias_def.name.span));
                continue;
            }

            // ADR 0108 Semantics / Implementation: unbound single-letter
            // type-variable check on the RHS, its own validation pass run
            // alongside (not as a byproduct of) `resolve_type_annotation`.
            check_unbound_type_vars(alias_def, hierarchy, &mut diagnostics);

            self.aliases.insert(name.clone(), Arc::new(info));
            self.recursion.clear();
            registered.push(alias_def);
        }

        // ADR 0164 §5: the checks on each alias's own parameters. Run after
        // every alias of the module is in the table, so a parameter named like
        // an alias declared further down the file is still caught.
        for alias_def in registered {
            check_alias_params(
                alias_def,
                hierarchy,
                protocol_registry,
                |n| {
                    crate::semantic_analysis::consulted::record_name(n);
                    self.aliases.contains_key(n)
                },
                &mut diagnostics,
            );
        }

        // ADR 0164 §3: the strongly connected components of the alias
        // reference graph, and the declaration checks on every recursive one.
        // The walk is rooted at this module's own aliases but follows
        // references through the whole accumulated `self.aliases`, so a
        // component spanning names declared in different `register_module`
        // calls is still found. Only the components reachable from this
        // module's own aliases can be new here: `add_pre_loaded` already
        // reported every one among the aliases seeded before it. The walk
        // records each alias it reaches, so the file depends on that
        // reference closure and on no other alias (BT-4791, ADR 0164 §7).
        //
        // Non-fatal: a rejected alias still registers (its `TypeAnnotation`
        // is stored either way), relying on `resolve_type_annotation`'s
        // `expanding` guard to keep expansion safe if something resolves
        // through it — rejecting it outright would cascade into spurious
        // "unknown type" diagnostics at every reference site instead of the
        // one precise diagnostic here. Deduplicated against
        // `self.reported_components` (see its doc).
        let roots: Vec<EcoString> = module
            .type_aliases
            .iter()
            .map(|a| a.name.name.clone())
            .filter(|name| self.aliases.contains_key(name))
            .collect();
        let graph = AliasGraph::build(&self.aliases, Some(roots), true);
        for report in graph.check(&self.aliases) {
            let report_diagnostics = report.diagnostics(&self.aliases);
            if self
                .reported_components
                .insert(report.key(&report_diagnostics))
            {
                diagnostics.extend(report_diagnostics);
            }
        }

        diagnostics
    }

    /// (Re)defines a single alias in a live/REPL session (ADR 0108 "No
    /// recursion").
    ///
    /// Unlike [`register_module`](Self::register_module), redefining an
    /// existing name is the whole point here (no "duplicate" check), but
    /// every declaration-time check — namespace collision, a collision of
    /// Erlang `-type` names with a loaded alias, unbound
    /// type-variable, the parameter checks (ADR 0164 §5), and (package-wide)
    /// cycle detection — re-runs against a *trial* copy of the alias table
    /// that includes the candidate redefinition. If that trial has no error,
    /// the redefinition commits, i.e. replaces the existing entry (or inserts
    /// a brand-new one, for a name not previously registered); a warning (an
    /// unused parameter) is returned but does not block it. If any error
    /// fires — a cycle the redefinition would introduce, or any other
    /// declaration-time error — nothing commits: `self.aliases` is left exactly as it was, so the
    /// previous binding (if any) stays in effect and no dependent annotation
    /// is ever left resolving against a missing or broken alias.
    ///
    /// This is the alias-table-consistency half of ADR 0108's hot-reload
    /// story. It does not, by itself, re-check other code that references
    /// the redefined name — that dependent-site re-check trigger is a
    /// separate concern building on this one.
    pub fn redefine_alias(
        &mut self,
        alias_def: &TypeAliasDefinition,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) -> Vec<Diagnostic> {
        let name = &alias_def.name.name;
        let mut diagnostics = Vec::new();

        if let Some(diag) =
            namespace_collision_diagnostic(name, alias_def.name.span, hierarchy, protocol_registry)
        {
            diagnostics.push(diag);
        }

        let info = AliasInfo::from_definition(alias_def);
        diagnostics.extend(self.loaded_erlang_type_collision(&info, alias_def.name.span));

        check_unbound_type_vars(alias_def, hierarchy, &mut diagnostics);

        let mut candidate = self.aliases.clone();
        candidate.insert(name.clone(), Arc::new(info));
        check_alias_params(
            alias_def,
            hierarchy,
            protocol_registry,
            |n| {
                crate::semantic_analysis::consulted::record_name(n);
                candidate.contains_key(n)
            },
            &mut diagnostics,
        );
        // Always a fresh judgement of this one trial, over the whole
        // package graph — never deduplicated against
        // `self.reported_components` (see its doc): a live redefinition must
        // be re-flagged every time it (re)introduces a rejected recursive
        // alias, even if that exact one was already reported once during
        // batch registration.
        let graph = AliasGraph::build(&candidate, None, false);
        for report in graph.check(&candidate) {
            diagnostics.extend(report.diagnostics(&candidate));
        }

        // All-or-nothing: any declaration-time error (namespace collision,
        // unbound type variable, a bad parameter, or an introduced cycle)
        // rejects the whole redefinition — the alias table stays exactly as
        // it was. A warning (an unused parameter, ADR 0164 §5) does not.
        if !diagnostics
            .iter()
            .any(|d| d.severity == crate::source_analysis::Severity::Error)
        {
            self.aliases = candidate;
            self.recursion.clear();
            // A successful commit means the check above rejected nothing —
            // the new table has no rejected recursive alias.
            // `self.reported_components` may still hold keys for components
            // of the *old* table (this redefinition could be exactly what
            // broke one); none of them describe the committed state any
            // more, so clearing here keeps `register_module`'s cross-call
            // dedup from staying stale and silently swallowing a genuinely
            // new occurrence of the same problem in a later call.
            self.reported_components.clear();
        }

        diagnostics
    }

    /// The error for declaring `info` live (at `span`) next to an alias of this
    /// registry with another name and the same Erlang `-type`, if there is one.
    ///
    /// A live session has no later point that sees the whole program, so a
    /// declaration is checked against every loaded alias. A file's is not (see
    /// [`register_module`](Self::register_module)).
    #[must_use]
    pub fn loaded_erlang_type_collision(&self, info: &AliasInfo, span: Span) -> Option<Diagnostic> {
        self.aliases
            .values()
            .filter(|loaded| loaded.name != info.name && loaded.same_erlang_type(info))
            .min_by(|a, b| a.name.cmp(&b.name))
            .map(|loaded| erlang_type_collision(info, loaded, span))
    }

    /// Builds an alias registry directly from a module's parsed type-alias
    /// declarations, with no validation (ADR 0108).
    ///
    /// Unlike [`register_module`](Self::register_module), this constructor
    /// does not check for namespace collisions, duplicate definitions,
    /// unbound type variables, or reference cycles — it is for **codegen**
    /// consumption only. By the time a module reaches codegen it has already
    /// passed semantic analysis (including `register_module`'s diagnostics),
    /// so codegen only needs the name → annotation map to resolve
    /// [`TypeAnnotation::Simple`] references to `user_type` forms (see
    /// `codegen::core_erlang::spec_codegen::type_annotation_to_spec`); it
    /// does not need to re-run those checks.
    ///
    /// A duplicate name in `module.type_aliases` (which should be
    /// unreachable post-semantic-analysis, since `register_module` would
    /// have already rejected it) keeps the first definition, mirroring
    /// `register_module`'s "first definition wins" behaviour.
    #[must_use]
    pub fn from_module_declarations(module: &Module) -> Self {
        let mut aliases = HashMap::new();
        for alias_def in &module.type_aliases {
            aliases
                .entry(alias_def.name.name.clone())
                .or_insert_with(|| Arc::new(AliasInfo::from_definition(alias_def)));
        }
        Self {
            aliases,
            reported_components: std::collections::HashSet::new(),
            recursion: RecursionCache::default(),
        }
    }

    /// Builds an alias registry from a module's own declarations, extended
    /// with pre-loaded aliases from other modules in the same compilation
    /// unit (ADR 0108) — the **codegen**-only counterpart of
    /// [`Self::add_pre_loaded`].
    ///
    /// Like [`Self::from_module_declarations`], this constructor runs no
    /// validation (no namespace-collision, duplicate-name, or
    /// package-boundary `internal`-visibility checks): by the time a module
    /// reaches codegen, semantic analysis has already run
    /// [`Self::register_module`] and [`Self::add_pre_loaded`] against the
    /// full package (which *do* run those checks), so any name that
    /// survived to codegen is already known-good — codegen only needs the
    /// name → annotation map to resolve [`TypeAnnotation::Simple`]
    /// references to `user_type` forms (see
    /// `codegen::core_erlang::spec_codegen::type_annotation_to_spec`).
    ///
    /// A pre-loaded alias never overrides a same-named module-local
    /// declaration — mirrors `add_pre_loaded`'s `entry(..).or_insert(..)`
    /// "first (module-local) definition wins" behaviour. This matters
    /// because callers (e.g. `ClassHierarchyContext::pre_loaded_aliases`)
    /// typically populate `pre_loaded_aliases` from *every* source file in
    /// the compilation unit, including the one currently being compiled —
    /// so the module's own duplicate entry in that list is a silent no-op
    /// rather than something the caller needs to filter out first.
    #[must_use]
    pub fn from_module_declarations_with_pre_loaded(
        module: &Module,
        pre_loaded_aliases: &[AliasInfo],
    ) -> Self {
        let shared: Vec<Arc<AliasInfo>> =
            pre_loaded_aliases.iter().cloned().map(Arc::new).collect();
        Self::from_module_declarations_with_shared_pre_loaded(module, &shared)
    }

    /// [`Self::from_module_declarations_with_pre_loaded`] for aliases that are
    /// already shared (a [`PackageContext`](crate::semantic_analysis::PackageContext)'s):
    /// the registry holds another pointer to each, never a copy.
    #[must_use]
    pub fn from_module_declarations_with_shared_pre_loaded(
        module: &Module,
        pre_loaded_aliases: &[Arc<AliasInfo>],
    ) -> Self {
        let mut registry = Self::from_module_declarations(module);
        for info in pre_loaded_aliases {
            registry
                .aliases
                .entry(info.name.clone())
                .or_insert_with(|| Arc::clone(info));
        }
        registry
    }

    /// Extract `AliasInfo` entries from a parsed module without registering them.
    ///
    /// Mirrors `ProtocolRegistry::extract_protocol_infos` /
    /// `ClassHierarchy::extract_class_infos` — used to collect alias metadata
    /// from a package's compiled sources ahead of compiling a downstream
    /// module that references those alias names (ADR 0108 Semantics:
    /// "Aliases are exported, like classes and protocols").
    ///
    /// Includes `internal` aliases — the seeding-boundary exclusion happens
    /// in [`Self::add_pre_loaded`], not here, so this function stays a
    /// faithful, unfiltered snapshot of the module's declarations (useful
    /// for same-package callers that *do* want to see internal aliases,
    /// e.g. a future same-package System Browser query).
    #[must_use]
    pub fn extract_alias_infos(module: &Module) -> Vec<AliasInfo> {
        module
            .type_aliases
            .iter()
            .map(AliasInfo::from_definition)
            .collect()
    }

    /// [`Self::extract_alias_infos`], with each entry's
    /// [`AliasInfo::package`] stamped as `package` (left `None` when
    /// `package` is `None`).
    ///
    /// The one "extract then stamp the owning package" step every package
    /// scan shares — the build's project and dependency scans, `beamtalk
    /// lint`, and the compiler port's project scope (BT-4378) — so the
    /// `uses:`/`internal` seeding boundary in [`Self::add_pre_loaded`] sees
    /// the same package on every surface.
    ///
    /// `file` is the path of the file `module` was parsed from, stamped as
    /// [`AliasInfo::file`] so a diagnostic about an alias is reported against
    /// the file that declares it (`None` when the caller has no path).
    #[must_use]
    pub fn extract_package_alias_infos(
        module: &Module,
        package: Option<&str>,
        file: Option<&str>,
    ) -> Vec<AliasInfo> {
        Self::in_package(Self::extract_alias_infos(module), package, file)
    }

    /// The stamping step of [`Self::extract_package_alias_infos`], for the infos of a file that was
    /// parsed before.
    #[must_use]
    pub fn in_package(
        mut infos: Vec<AliasInfo>,
        package: Option<&str>,
        file: Option<&str>,
    ) -> Vec<AliasInfo> {
        for info in &mut infos {
            if let Some(package) = package {
                info.package = Some(package.into());
            }
            info.file = file.map(EcoString::from);
        }
        infos
    }

    /// Reconstructs a single [`AliasInfo`] from a standalone declaration
    /// string (e.g. `"type RestartStrategy = #temporary | #transient |
    /// #permanent"` or `"internal type Foo = Integer"`).
    ///
    /// Lexes and parses `text` as its own tiny module and delegates to
    /// [`Self::extract_alias_infos`], returning the first (and expected only)
    /// entry. This is the read-side counterpart of `build_stdlib.rs`'s
    /// generator, which persists each stdlib alias as exactly this kind of
    /// verbatim declaration text into `generated_builtins.rs` — see that
    /// generator's module doc for why source text (re-parsed here with the
    /// same lexer/parser every other caller already trusts) was chosen over
    /// adding `serde` derives to the recursive [`TypeAnnotation`] AST or
    /// hand-rolling a literal-Rust-construction emitter for it.
    ///
    /// Returns `None` if `text` contains no parseable `type Name = ...`
    /// declaration (e.g. empty input, or a caller passing malformed text) —
    /// non-fatal by design, mirroring [`Self::extract_alias_infos`]'s own
    /// "always returns whatever was found, however much that is" contract.
    /// The returned `AliasInfo`'s `span` describes an offset into `text`
    /// alone, not any original file — fine for a pre-loaded alias, whose
    /// span is already "foreign" to the module currently being compiled (see
    /// [`Self::add_pre_loaded`]'s doc).
    #[must_use]
    pub fn from_source_text(text: &str) -> Option<AliasInfo> {
        let tokens = crate::source_analysis::lex_with_eof(text);
        let (module, _diagnostics) = crate::source_analysis::parse(tokens);
        Self::extract_alias_infos(&module).into_iter().next()
    }

    /// Seed the registry with aliases pre-compiled from other source files or
    /// packages, or carried over from earlier turns of the same REPL session.
    ///
    /// Mirrors `ProtocolRegistry::add_pre_loaded`. Skips
    /// entries whose names are already registered (current-module
    /// definitions win) and reports diagnostics for namespace collisions —
    /// a pre-loaded alias name that matches a class, protocol, or another
    /// already-seeded alias (e.g. two dependencies each exporting `type Id
    /// = ...`; ADR 0108 Semantics: "Cross-package collisions ... are
    /// diagnosed at seeding time").
    ///
    /// Also used for REPL cross-turn continuity (ADR 0108 Phase 8):
    /// callers pass previously-declared `type Name = ...` lines re-parsed
    /// standalone each turn (aliases erase to nothing at runtime, so unlike
    /// `pre_loaded_classes` there is no live BEAM artifact to recover them
    /// from). Those entries were already validated once when first declared;
    /// the collision checks below are harmless in that context since a
    /// caller is expected to have already filtered out any name the current
    /// turn itself redeclares (current turn wins — see
    /// `PackageContext::aliases`), and `current_package` is
    /// `None` for a REPL/script session, which — per the seeding-boundary
    /// rule below — makes every carried-over `internal` alias visible again
    /// (there is no package boundary to enforce in an open-world REPL).
    ///
    /// **Seeding-boundary exclusion** (ADR 0108 Semantics / Implementation):
    /// an `internal` alias declared in a *different* package than
    /// `current_package` is *never* seeded — it is filtered out before the
    /// collision check even runs, so it is entirely absent from the
    /// consumer's alias table (and thus from every subsequent error path,
    /// resolution, or browse query), not merely hidden by a query-time
    /// filter layered on top. An internal alias from the *same* package
    /// (e.g. another file in a same-package multi-file compilation) is still
    /// seeded — ADR 0108: an internal alias is "usable in `internal`
    /// signatures within its declaring package", not just its declaring
    /// file. An entry whose `package` is unknown (`None`, e.g. a caller that
    /// hasn't populated it yet) is conservatively treated as foreign and
    /// excluded, unless `current_package` is also `None` (REPL/script
    /// open-world context, where there is no package boundary to enforce at
    /// all — mirrors [`crate::semantic_analysis::class_hierarchy::ClassHierarchy::add_from_beam_meta`]'s
    /// unconditional accept in that context).
    ///
    /// **Cross-batch recursive-alias checks** (ADR 0164 §3, §7):
    /// like [`Self::register_module`], this method finishes by
    /// running the component analysis ([`AliasGraph`]) over the *whole*
    /// accumulated `self.aliases` map (module-local declarations already
    /// registered, plus every pre-loaded batch seeded so far, including this
    /// one) and reporting every rejected recursive component, deduplicated
    /// against [`Self::reported_components`] the same way `register_module`
    /// is. Without this, a recursive alias spanning two separately-compiled
    /// files — each half only visible to the other via
    /// `pre_loaded_aliases` — could go entirely unreported: relying on a
    /// *later* `register_module` call to re-scan the merged map doesn't
    /// cover every caller, since `register_module` only runs when the
    /// current module declares at least one alias of its own (see
    /// `semantic_analysis::mod.rs`'s `analyse_full`), and some callers (e.g.
    /// `project_index.rs`, `lint.rs`) call `add_pre_loaded` without ever
    /// calling `register_module` on that registry at all. Non-fatal, exactly
    /// like `register_module`'s check: a rejected recursive alias still
    /// seeds into the table (`resolve_type_annotation`'s `expanding` guard keeps
    /// expansion safe either way).
    pub fn add_pre_loaded(
        &mut self,
        aliases: Vec<AliasInfo>,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
        current_package: Option<&str>,
    ) -> Vec<Diagnostic> {
        self.add_pre_loaded_shared(
            aliases.into_iter().map(Arc::new),
            hierarchy,
            protocol_registry,
            current_package,
        )
    }

    /// [`Self::add_pre_loaded`] for aliases that are already shared (a
    /// [`PackageContext`](crate::semantic_analysis::PackageContext)'s): the
    /// registry holds another pointer to each `AliasInfo`, never a copy. All
    /// of [`Self::add_pre_loaded`]'s rules apply.
    pub fn add_pre_loaded_shared(
        &mut self,
        aliases: impl IntoIterator<Item = Arc<AliasInfo>>,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
        current_package: Option<&str>,
    ) -> Vec<Diagnostic> {
        self.add_pre_loaded_attributed(aliases, hierarchy, protocol_registry, current_package)
            .into_iter()
            .map(|seeded| seeded.diagnostic)
            .collect()
    }

    /// [`Self::add_pre_loaded_shared`], pairing each diagnostic with the file
    /// its span lies in: the [`AliasInfo::file`] of the alias it is reported at
    /// (`None` for an alias whose file is unknown). All of
    /// [`Self::add_pre_loaded`]'s rules apply.
    pub fn add_pre_loaded_attributed(
        &mut self,
        aliases: impl IntoIterator<Item = Arc<AliasInfo>>,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
        current_package: Option<&str>,
    ) -> Vec<SeededDiagnostic> {
        let mut diagnostics: Vec<SeededDiagnostic> = Vec::new();
        for info in aliases {
            // Seeding-boundary exclusion: an internal alias is seeded only
            // when it belongs to the package currently being compiled (or
            // there is no package context at all, e.g. REPL/script). An
            // internal alias from any other package — including one whose
            // `package` hasn't been populated (`None`) while `current_package`
            // is `Some` — is never seeded.
            if info.is_internal
                && current_package.is_some()
                && info.package.as_deref() != current_package
            {
                continue;
            }

            // Unrecorded: collisions are keyed through the alias-seeding
            // marker below, not through every pre-loaded alias name (BT-4791).
            if hierarchy.has_class_unrecorded(&info.name) {
                diagnostics.push(SeededDiagnostic {
                    diagnostic: namespace_collision(
                        Declared::TypeAlias,
                        Existing::Class,
                        Origin::PreLoaded,
                        &info.name,
                        info.span,
                    ),
                    file: info.file.clone(),
                    alias: Some(info.name.clone()),
                    recursive: None,
                });
                continue;
            }

            if protocol_registry.has_protocol_unrecorded(&info.name) {
                diagnostics.push(SeededDiagnostic {
                    diagnostic: namespace_collision(
                        Declared::TypeAlias,
                        Existing::Protocol,
                        Origin::PreLoaded,
                        &info.name,
                        info.span,
                    ),
                    file: info.file.clone(),
                    alias: Some(info.name.clone()),
                    recursive: None,
                });
                continue;
            }

            if let Some(existing) = self.aliases.get(&info.name) {
                // A pre-loaded batch can legitimately contain the
                // *same* declaration more than once — e.g. a dependency
                // reachable via more than one path through the project's
                // merged class/protocol/alias info lists (callers like
                // `beamtalk lint`/`beamtalk build` simply concatenate
                // same-package and dependency-exported sources with no
                // dedup — see `collect_all_alias_infos`'s doc). Re-seeding
                // the identical declaration (same name, RHS, internal flag,
                // package, and source span) is idempotent, not a namespace
                // collision — only a *different* declaration of the same
                // name is a real collision worth diagnosing. Comparing the
                // whole `AliasInfo` (not just `name`) is deliberate: two
                // genuinely different aliases that happen to share a name
                // are extremely unlikely to also share every other field.
                // (`span` is a byte offset local to whichever file produced
                // it, so the comparison includes `AliasInfo::file`: two files
                // that coincidentally declare `Foo` with identical RHS text at
                // the same offset are still two declarations. A caller that
                // does not know the files leaves them `None` on both sides and
                // keeps the old, vanishingly unlikely, coalescing.)
                if **existing == *info {
                    continue;
                }

                let (host, message, hint) = alias_clash_report(existing, &info, current_package);
                diagnostics.push(SeededDiagnostic {
                    diagnostic: Diagnostic::error(message, host.span)
                        .with_hint(hint)
                        .with_category(DiagnosticCategory::Type)
                        .with_subject(DiagnosticSubject::PreLoadedAliasCollision),
                    file: host.file.clone(),
                    alias: Some(info.name.clone()),
                    recursive: None,
                });
                continue;
            }

            self.aliases.entry(info.name.clone()).or_insert(info);
            self.recursion.clear();
        }

        // ADR 0164 §3: the component analysis over the whole accumulated
        // `self.aliases` map, mirroring `register_module`'s (see its doc),
        // so a hand-edited or stale metadata file cannot bring in an
        // unguarded cycle (§7) — see
        // this method's doc for why `add_pre_loaded` cannot simply rely on a
        // later `register_module` call to do this instead. Deduplicated
        // against `self.reported_components`, the same set `register_module`
        // shares, so a component already reported here is not reported again
        // if a subsequent `register_module` (or `add_pre_loaded`) call
        // re-scans it unchanged.
        // Collisions, duplicates and the cycle check below cover every
        // pre-loaded alias and report against the current file. A file
        // therefore depends on the package's alias *problems*, not on each
        // alias: the build keys it on a digest of just those (BT-4791).
        crate::semantic_analysis::consulted::record_scan(
            crate::semantic_analysis::consulted::ScanKind::AliasSeeding,
        );
        let graph = AliasGraph::build(&self.aliases, None, false);
        for report in graph.check(&self.aliases) {
            let attributed = report.attributed_diagnostics(&self.aliases);
            let report_diagnostics: Vec<Diagnostic> =
                attributed.iter().map(|r| r.diagnostic.clone()).collect();
            if self
                .reported_components
                .insert(report.key(&report_diagnostics))
            {
                diagnostics.extend(attributed.into_iter().map(|reported| {
                    SeededDiagnostic {
                        diagnostic: reported.diagnostic,
                        file: self
                            .aliases
                            .get(&reported.reported_at)
                            .and_then(|info| info.file.clone()),
                        alias: reported.about,
                        recursive: Some(reported.reported_at),
                    }
                }));
            }
        }

        diagnostics
    }

    /// Whether this registry's entry for `name` is the very `AliasInfo`
    /// allocation `shared` points to — it was seeded by
    /// [`Self::add_pre_loaded_shared`] and not copied since. Records nothing.
    #[must_use]
    pub fn shares_alias_with(&self, name: &str, shared: &Arc<AliasInfo>) -> bool {
        self.aliases
            .get(name)
            .is_some_and(|own| Arc::ptr_eq(own, shared))
    }

    /// Looks up an alias by name.
    #[must_use]
    pub fn get(&self, name: &str) -> Option<&AliasInfo> {
        crate::semantic_analysis::consulted::record_name(name);
        self.aliases.get(name).map(|a| &**a)
    }

    /// The declaration identity of alias `name` (ADR 0164 §4), recorded as
    /// consulted like [`Self::get`].
    #[must_use]
    pub fn decl(&self, name: &str) -> Option<AliasDecl> {
        crate::semantic_analysis::consulted::record_name(name);
        self.aliases.get(name).cloned().map(AliasDecl)
    }

    /// The alias `ty` references and its instantiated right-hand side (ADR
    /// 0164 §5), or `None` when `ty` references no alias. A bare name
    /// (`Option`) instantiates with every parameter `Dynamic`; a parametric
    /// alias given arguments (`Option(Integer)`) substitutes them. A
    /// non-parametric alias given arguments (`JsonValue(Integer)`) is not an
    /// alias reference: it keeps reading as a generic of that name, which
    /// the use-site check warns about. The one statement of the rule: the
    /// resolver and every alias walker read a reference through it.
    #[must_use]
    pub fn instantiation(&self, ty: &DeclaredType) -> Option<(&AliasInfo, DeclaredType)> {
        match ty {
            DeclaredType::Simple(name) => {
                let info = self.get(name)?;
                Some((info, info.declared_body()))
            }
            DeclaredType::Generic { base, parameters } => {
                let info = self.get(base).filter(|info| info.is_parametric())?;
                Some((info, info.instantiate(parameters)))
            }
            _ => None,
        }
    }

    /// `ty` with every alias reachable through its `Simple` / `Union` /
    /// `Generic` structure replaced by its instantiated right-hand side
    /// ([`Self::instantiation`]), following chains, a union an alias expands
    /// to inside a union flattened into it. `is_type_var` names the bare names
    /// that are type variables of the signature being read, never looked up
    /// as aliases (the resolver substitutes type parameters before it
    /// consults the alias table). `on_expand` sees each alias expanded. Any
    /// other node (`\`, `&`, a shape) is left as written. A union keeps a
    /// repeated member once, and an alias reached along many paths is expanded
    /// once per depth, so the work does not double with every alias of a
    /// chain. A reference to a
    /// recursive alias (ADR 0164 §4) is not expanded: it stays as written, and
    /// the resolver reads it as the alias's lazy reference. The depth bound is
    /// a backstop only.
    ///
    /// The one structural expander for a callee's declared types: the block
    /// parameter push-down and method-local type-parameter inference (ADR
    /// 0164 §5) both read through it.
    pub fn expand_structural(
        &self,
        ty: &DeclaredType,
        is_type_var: &dyn Fn(&str) -> bool,
        on_expand: &mut dyn FnMut(&EcoString),
    ) -> DeclaredType {
        self.expand_structural_bounded(ty, is_type_var, on_expand, 16, &mut HashMap::new())
    }

    fn expand_structural_bounded(
        &self,
        ty: &DeclaredType,
        is_type_var: &dyn Fn(&str) -> bool,
        on_expand: &mut dyn FnMut(&EcoString),
        depth: u8,
        seen: &mut HashMap<(EcoString, u8), DeclaredType>,
    ) -> DeclaredType {
        if depth == 0 {
            return ty.clone();
        }
        if let DeclaredType::Simple(name) = ty
            && is_type_var(name)
        {
            return ty.clone();
        }
        if let Some((info, body)) = self.instantiation(ty) {
            on_expand(&info.name);
            if self.is_recursive(&info.name) {
                return ty.clone();
            }
            let key = (eco_format!("{ty}"), depth);
            if let Some(expanded) = seen.get(&key) {
                return expanded.clone();
            }
            walk_steps::step();
            let expanded =
                self.expand_structural_bounded(&body, is_type_var, on_expand, depth - 1, seen);
            seen.insert(key, expanded.clone());
            return expanded;
        }
        match ty {
            DeclaredType::Union(members) => {
                let mut flat = Vec::with_capacity(members.len());
                for member in members {
                    let parts = match self.expand_structural_bounded(
                        member,
                        is_type_var,
                        on_expand,
                        depth - 1,
                        seen,
                    ) {
                        DeclaredType::Union(inner) => inner,
                        other => vec![other],
                    };
                    for part in parts {
                        if !flat.contains(&part) {
                            flat.push(part);
                        }
                    }
                }
                DeclaredType::Union(flat)
            }
            DeclaredType::Generic { base, parameters } => DeclaredType::Generic {
                base: base.clone(),
                parameters: parameters
                    .iter()
                    .map(|p| {
                        self.expand_structural_bounded(p, is_type_var, on_expand, depth - 1, seen)
                    })
                    .collect(),
            },
            _ => ty.clone(),
        }
    }

    /// Best-effort alias-aware display for a bare type name pulled from
    /// [`ClassHierarchy`]'s pre-ADR-0108 `EcoString` storage (state field
    /// types via `state_field_type`, method parameter types via
    /// `MethodInfo::param_types`) — closes the gap `TypeProvenance::Aliased`
    /// leaves in diagnostic paths that never touch
    /// `InferredType` at all: `hover_provider.rs`'s `Expression::FieldAccess`
    /// branch, and `type_checker::validation`'s `check_field_assignment` /
    /// `check_argument_types`.
    ///
    /// Returns `Some("AliasName (expansion)")` when `name` is *exactly* a
    /// registered alias name — built by re-resolving a synthetic `Simple`
    /// reference to `name` through [`resolve_type_annotation`] with `self`
    /// as the alias registry, then
    /// [`InferredType::display_for_diagnostic`](crate::semantic_analysis::type_checker::InferredType::display_for_diagnostic).
    /// That is the exact same path production `InferredType`-based
    /// diagnostics already use (see `type_resolver.rs`'s
    /// `resolve_type_annotation_inner`, which tags the resolved value via
    /// `InferredType::tag_alias_expansion` on every alias reference), so the
    /// returned string is byte-identical to what hovering a parameter/local
    /// declared with the same alias type already renders.
    ///
    /// An instantiation of a parametric alias (`Option(Integer)`, ADR 0164
    /// §5) is read back from the text and displays the same way:
    /// `Option(Integer) (Integer | Nil)`.
    ///
    /// Returns `None` when `name` is not a registered alias name or an
    /// instantiation of one — including when `name` is a flattened
    /// multi-token annotation string
    /// (a union or generic, e.g. `"RestartStrategy | Foo"`) that merely
    /// *contains* an alias name as a substring: `ClassHierarchy`'s current
    /// storage is a single opaque `EcoString` per field/param with no
    /// re-parseable structure, so only the common bare-alias-reference case
    /// (`field :: AliasName`) is recognised. Callers should fall back to
    /// their existing plain-name display in that case.
    #[must_use]
    pub fn resolve_display_name(&self, name: &str) -> Option<EcoString> {
        crate::semantic_analysis::consulted::record_name(name);
        let reference = if let Some(info) = self.aliases.get(name) {
            TypeAnnotation::Simple(Identifier::new(info.name.clone(), info.span))
        } else {
            // ADR 0164 §5: an instantiation of a parametric alias
            // (`Option(Integer)`) displays as `Option(Integer) (Integer | Nil)`.
            let declared = DeclaredType::parse(name);
            let DeclaredType::Generic { base, .. } = &declared else {
                return None;
            };
            let info = self.get(base).filter(|info| info.is_parametric())?;
            declared.to_annotation(info.span)
        };
        let resolved = resolve_type_annotation(&reference, &HashMap::new(), None, Some(self));
        resolved.display_for_diagnostic()
    }

    /// Resolves a declared type to a structured [`InferredType`], expanding
    /// every alias it names (a shape alias becomes an [`InferredType::Shape`]
    /// tagged `Aliased`).
    ///
    /// For tooling that needs the expected type of a slot (the language
    /// service's map-literal key completion, ADR 0147): the checker's own
    /// resolver is crate-private, and this is the same call
    /// [`resolve_display_name`](Self::resolve_display_name) makes.
    ///
    /// Nothing rechecks from tooling, so the aliases the expansion touched are
    /// dropped here; [`Self::resolve_recording`] is the form that reports them.
    #[must_use]
    pub fn resolve_declared(&self, declared: &DeclaredType) -> InferredType {
        self.resolve_recording(declared, &AliasDeps::default())
    }

    /// [`resolve_declared`](Self::resolve_declared), recording every alias
    /// name the expansion touched (transitively) into `deps` (BT-6367).
    fn resolve_recording(&self, declared: &DeclaredType, deps: &AliasDeps) -> InferredType {
        ResolutionContext::new(Some(self), deps, None).resolve_declared_type(
            declared,
            &HashMap::new(),
            None,
            crate::semantic_analysis::type_checker::TypeStringContext::Declared,
        )
    }

    /// The names [`Self::resolve_recording`] records for `declared`, sorted.
    #[cfg(test)]
    pub(crate) fn resolve_declared_with_deps(
        &self,
        declared: &DeclaredType,
    ) -> (InferredType, Vec<EcoString>) {
        let deps = AliasDeps::default();
        let resolved = self.resolve_recording(declared, &deps);
        let mut names: Vec<EcoString> = deps.take().into_iter().collect();
        names.sort();
        (resolved, names)
    }

    /// Checks if an alias exists in the registry.
    #[must_use]
    pub fn has_alias(&self, name: &str) -> bool {
        crate::semantic_analysis::consulted::record_name(name);
        self.aliases.contains_key(name)
    }

    /// Whether `name` is a recursive alias: it is in a component of the
    /// alias reference graph with a cycle, a self-reference included (ADR
    /// 0164 §2). Deciding it reads the alias's whole reference closure, and
    /// every name in that closure is recorded as consulted (ADR 0164 §7): an
    /// edit in another file that makes the alias recursive, or stops it
    /// being, changes every file that asked.
    #[must_use]
    pub fn is_recursive(&self, name: &str) -> bool {
        self.recursion_fact(name).recursive
    }

    /// The reference closure of `name` when a reference to it resolves to a
    /// lazy [`InferredType::AliasRef`] (ADR 0164 §2): `name` is recursive,
    /// its component passes the §3 checks, and no alias of the component has
    /// parameters (those wait for ADR 0164 phase 7). `None` for every other
    /// alias, which expands eagerly. Records the closure as consulted, like
    /// [`Self::is_recursive`].
    #[must_use]
    pub fn lazy_reference(&self, name: &str) -> Option<Vec<EcoString>> {
        let fact = self.recursion_fact(name);
        fact.lazy.then(|| fact.closure.clone())
    }

    /// The cached [`RecursionFact`] for `name`, its consulted names
    /// replayed.
    fn recursion_fact(&self, name: &str) -> Arc<RecursionFact> {
        let fact = self.recursion.get_or_insert(name, || {
            let scope = crate::semantic_analysis::consulted::ConsultedScope::begin();
            let graph = AliasGraph::build(&self.aliases, Some(vec![EcoString::from(name)]), true);
            let consulted = scope.finish().names.into_iter().collect();
            let recursive = graph.is_recursive(name);
            let lazy = recursive
                && graph
                    .check(&self.aliases)
                    .iter()
                    .find(|report| report.members.iter().any(|m| m == name))
                    .is_some_and(|report| {
                        report.problems.is_empty()
                            && report
                                .members
                                .iter()
                                .all(|m| self.aliases.get(m).is_some_and(|i| i.params.is_empty()))
                    });
            RecursionFact {
                recursive,
                lazy,
                closure: graph.closure(),
                consulted,
            }
        });
        for consulted in &fact.consulted {
            crate::semantic_analysis::consulted::record_name(consulted);
        }
        fact
    }

    /// The number of aliases in the table: the bound on how many distinct
    /// recursive aliases one analysis can unfold (ADR 0164 §4). A recursive
    /// alias without parameters has one unfolding, and every reference
    /// closure lies inside the table. Not recorded as consulted: a size says
    /// nothing about any one name.
    #[must_use]
    pub fn len(&self) -> usize {
        self.aliases.len()
    }

    /// Whether the registry holds no alias at all.
    ///
    /// A cheap guard before work that only matters once an alias exists. A
    /// non-empty answer is not recorded as a dependency: what a file then does
    /// with the aliases reads them by name or scans them, both recorded, so the
    /// registry only becoming empty cannot change its result. An empty answer
    /// records a scan, because an alias added later would change the file.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        let empty = self.aliases.is_empty();
        if empty {
            crate::semantic_analysis::consulted::record_scan(
                crate::semantic_analysis::consulted::ScanKind::Aliases,
            );
        }
        empty
    }

    /// Returns an iterator over all alias names in the registry.
    pub fn alias_names(&self) -> impl Iterator<Item = &EcoString> {
        crate::semantic_analysis::consulted::record_scan(
            crate::semantic_analysis::consulted::ScanKind::Aliases,
        );
        self.aliases.keys()
    }

    /// Returns an iterator over all aliases in the registry.
    pub fn aliases(&self) -> impl Iterator<Item = (&EcoString, &AliasInfo)> {
        crate::semantic_analysis::consulted::record_scan(
            crate::semantic_analysis::consulted::ScanKind::Aliases,
        );
        self.aliases.iter().map(|(name, info)| (name, &**info))
    }

    /// Register an alias directly for testing purposes.
    ///
    /// Bypasses the module registration path — useful for unit tests (and
    /// [`resolve_type_annotation`](crate::semantic_analysis::type_checker::resolve_type_annotation)'s
    /// own tests) that need an alias table without constructing a full
    /// `Module` AST.
    ///
    /// The gate is `#[cfg(any(test, feature = "test"))]` (the same
    /// mechanism `test_helpers::test_support` uses), not plain
    /// `#[cfg(test)]`: `#[cfg(test)]` alone is per-compilation-unit and
    /// doesn't cross the crate boundary, so it would be invisible to
    /// `beamtalk-language-service`'s own `#[cfg(test)]` tests
    /// (`queries::completion_provider`), which link this crate's compiled
    /// (non-test) rlib from its own crate.
    #[cfg(any(test, feature = "test"))]
    pub fn register_test_alias(&mut self, info: AliasInfo) {
        self.aliases.insert(info.name.clone(), Arc::new(info));
        self.recursion.clear();
    }
}

/// Reports "unbound type parameter" for every bare single-letter identifier
/// on `def`'s right-hand side that is neither one of its declared parameters
/// (ADR 0164 §1) nor a class in `hierarchy` (ADR 0068's
/// reserved-for-type-parameters convention).
///
/// Checks the class hierarchy *first* — a class literally named `T` is
/// legal and resolves as a nominal class exactly as
/// [`resolve_type_annotation`](crate::semantic_analysis::type_checker::resolve_type_annotation)
/// would — only emitting the diagnostic when the name is not found there.
/// Mirrors `infer_method_local_params`'s existing
/// `!hierarchy.has_class(name)` guard (ADR 0108 Semantics).
///
/// Only [`TypeAnnotation::Simple`] positions are checked — a bare
/// single-letter identifier standing alone in type position is exactly
/// ADR 0068's implicit-type-parameter shape. A [`TypeAnnotation::Generic`]
/// base name (e.g. the `Result` in `Result(T, E)`) is always a concrete type
/// constructor, never a bare parameter reference, so it is not checked; its
/// `parameters` are walked recursively like every other nested position.
fn check_unbound_type_vars(
    def: &TypeAliasDefinition,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_simple_names(&def.annotation, &mut |type_id| {
        let name = &type_id.name;
        if def.params.iter().any(|p| &p.name.name == name) {
            return;
        }
        if matches!(
            resolve_bare_declared_name(name, hierarchy),
            InferredType::TypeVar { .. }
        ) {
            let declared = def
                .params
                .iter()
                .map(|p| p.name.name.as_str())
                .chain(std::iter::once(name.as_str()))
                .collect::<Vec<_>>()
                .join(", ");
            let alias_name = &def.name.name;
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "unbound type parameter `{name}` in type alias `{alias_name}`; \
                         declare it: `type {alias_name}({declared}) = ...`"
                    ),
                    type_id.span,
                )
                .with_category(DiagnosticCategory::Type),
            );
        }
    });
}

/// Calls `f` on every [`TypeAnnotation::Simple`] name in `ann`, at any depth.
fn walk_simple_names(ann: &TypeAnnotation, f: &mut dyn FnMut(&Identifier)) {
    if let TypeAnnotation::Simple(type_id) = ann {
        f(type_id);
    }
    for_each_type_child(ann, &mut |child| walk_simple_names(child, f));
}

/// The declaration checks on a type alias's own parameters (ADR 0164 §5 and
/// § Error examples), shared by [`AliasRegistry::register_module`] and
/// [`AliasRegistry::redefine_alias`]:
///
/// - a parameter declared twice is an error;
/// - a parameter with the name of a class, protocol or type alias is an
///   error (`is_alias` answers for the alias table the declaration is
///   checked against);
/// - a parameter given type arguments on the right-hand side (`F(T)`) is an
///   error: there are no higher kinds;
/// - a parameter the right-hand side never names is a warning: aliases are
///   transparent, so it could never make two instantiations differ.
fn check_alias_params(
    def: &TypeAliasDefinition,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    is_alias: impl Fn(&str) -> bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if def.params.is_empty() {
        return;
    }
    let alias_name = &def.name.name;

    let mut seen: Vec<&EcoString> = Vec::new();
    for param in &def.params {
        let name = &param.name.name;
        if seen.contains(&name) {
            diagnostics.push(
                Diagnostic::error(
                    format!("duplicate type parameter `{name}` in type alias `{alias_name}`"),
                    param.span,
                )
                .with_category(DiagnosticCategory::Type),
            );
            continue;
        }
        seen.push(name);
        let kind = if hierarchy.has_class(name) {
            Some("a class")
        } else if protocol_registry.has_protocol(name) {
            Some("a protocol")
        } else if is_alias(name) {
            Some("a type alias")
        } else {
            None
        };
        if let Some(kind) = kind {
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "type parameter `{name}` of `{alias_name}` has the name of {kind}; \
                         use a type parameter name such as `T`"
                    ),
                    param.span,
                )
                .with_category(DiagnosticCategory::Type),
            );
        }
    }

    let mut used: Vec<&EcoString> = Vec::new();
    collect_param_uses(&def.annotation, &seen, &mut used, diagnostics);

    for param in seen {
        if !used.contains(&param) {
            let span = def
                .params
                .iter()
                .find(|p| &p.name.name == param)
                .map_or(def.name.span, |p| p.span);
            diagnostics.push(
                Diagnostic::warning(
                    format!(
                        "type parameter `{param}` is not used in `{alias_name}`; \
                         aliases are transparent, so it has no effect"
                    ),
                    span,
                )
                .with_category(DiagnosticCategory::Type),
            );
        }
    }
}

/// Collects into `used` each of `params` that `ann` names, and reports a
/// parameter given type arguments (`F(T)`). A parameter written as a generic
/// base or as `F class` still counts as used, so it gets one diagnostic, not
/// two.
fn collect_param_uses<'p>(
    ann: &TypeAnnotation,
    params: &[&'p EcoString],
    used: &mut Vec<&'p EcoString>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let named = match ann {
        TypeAnnotation::Simple(id) | TypeAnnotation::ClassOf { class_name: id, .. } => Some(id),
        TypeAnnotation::Generic { base, .. } => {
            if params.contains(&&base.name) {
                diagnostics.push(
                    Diagnostic::error(
                        format!("type parameter `{}` cannot take type arguments", base.name),
                        base.span,
                    )
                    .with_category(DiagnosticCategory::Type),
                );
            }
            Some(base)
        }
        _ => None,
    };
    if let Some(id) = named
        && let Some(param) = params.iter().find(|p| ***p == id.name)
        && !used.contains(param)
    {
        used.push(param);
    }
    for_each_type_child(ann, &mut |child| {
        collect_param_uses(child, params, used, diagnostics);
    });
}

/// Namespace collision check shared by [`AliasRegistry::register_module`]
/// and [`AliasRegistry::redefine_alias`]: an alias name colliding with an
/// already-registered class or protocol name (ADR 0108 Semantics — aliases
/// share the class/protocol namespace).
fn namespace_collision_diagnostic(
    name: &EcoString,
    span: Span,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
) -> Option<Diagnostic> {
    let existing = if hierarchy.has_class(name) {
        Existing::Class
    } else if protocol_registry.has_protocol(name) {
        Existing::Protocol
    } else {
        return None;
    };
    Some(namespace_collision(
        Declared::TypeAlias,
        existing,
        Origin::Local,
        name,
        span,
    ))
}

/// Which alias a clash between two same-named pre-loaded aliases is reported
/// on, and what it says. A clash between the package's own alias and a
/// dependency's (or the stdlib's) is reported on the package's own
/// declaration — the file the user can edit — and names the other file.
/// Between two aliases of the same side, the one seeded second (`info`) is the
/// one reported.
fn alias_clash_report<'a>(
    existing: &'a AliasInfo,
    info: &'a AliasInfo,
    current_package: Option<&str>,
) -> (&'a AliasInfo, String, String) {
    let is_own = |alias: &AliasInfo| {
        current_package.is_some() && alias.package.as_deref() == current_package
    };
    if is_own(existing) == is_own(info) {
        return (
            info,
            format!(
                "Pre-loaded type alias `{}` collides with another type alias of the same name",
                info.name
            ),
            format!(
                "Rename one of the `{}` type aliases — cross-package alias name collisions \
                 always have a zero-cost workaround (write the expansion, or re-declare a \
                 local alias under a different name)",
                info.name
            ),
        );
    }
    let (host, other) = if is_own(existing) {
        (existing, info)
    } else {
        (info, existing)
    };
    let elsewhere = match (other.file.as_deref(), other.package.as_deref()) {
        (Some(file), _) => format!("`{file}`"),
        (None, Some(package)) => format!("package `{package}`"),
        (None, None) => "a dependency".to_string(),
    };
    (
        host,
        format!(
            "Type alias `{}` collides with a type alias of the same name declared in {elsewhere}",
            info.name
        ),
        format!(
            "Rename the `{}` type alias here, or write its expansion — a name declared by a \
             dependency or the stdlib cannot be renamed from this package",
            info.name
        ),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_helpers::test_support::empty_module;

    use crate::test_helpers::test_support::unit_span as span;

    use crate::test_helpers::test_support::unit_ident as ident;

    fn alias_def(name: &str, annotation: TypeAnnotation) -> TypeAliasDefinition {
        internal_alias_def(name, annotation, false)
    }

    fn internal_alias_def(
        name: &str,
        annotation: TypeAnnotation,
        is_internal: bool,
    ) -> TypeAliasDefinition {
        TypeAliasDefinition {
            name: ident(name),
            params: vec![],
            annotation,
            is_internal,
            comments: crate::ast::CommentAttachment::default(),
            doc_comment: None,
            span: span(),
        }
    }

    fn singleton_union(names: &[&str]) -> TypeAnnotation {
        TypeAnnotation::Union {
            types: names
                .iter()
                .map(|n| TypeAnnotation::Singleton {
                    name: (*n).into(),
                    span: span(),
                })
                .collect(),
            span: span(),
        }
    }

    // ---- Basic registration ----

    #[test]
    fn register_simple_alias() {
        let module = Module {
            type_aliases: vec![alias_def(
                "RestartStrategy",
                singleton_union(&["temporary", "transient", "permanent"]),
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        assert!(registry.has_alias("RestartStrategy"));
        let info = registry.get("RestartStrategy").unwrap();
        assert_eq!(info.name.as_str(), "RestartStrategy");
    }

    #[test]
    fn register_multiple_aliases() {
        let module = Module {
            type_aliases: vec![
                alias_def("TimeoutMs", TypeAnnotation::Simple(ident("Integer"))),
                alias_def("JsonKey", singleton_union(&["a", "b"])),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        assert!(registry.has_alias("TimeoutMs"));
        assert!(registry.has_alias("JsonKey"));
    }

    // ---- Namespace collision: alias vs. class / protocol (bidirectional) ----

    #[test]
    fn namespace_collision_alias_vs_builtin_class() {
        // `Integer` is a built-in class — an alias of the same name must be
        // rejected and must not shadow the class in resolution.
        let module = Module {
            type_aliases: vec![alias_def(
                "Integer",
                TypeAnnotation::Simple(ident("String")),
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("already defined as a class"));
        assert!(!registry.has_alias("Integer"));
    }

    #[test]
    fn namespace_collision_alias_vs_protocol() {
        // A protocol `Printable` already registered — an alias of the same
        // name must be rejected. This is the "new plumbing" direction the
        // pre-existing `protocol_registry.rs:296-334` check (class vs.
        // protocol only) cannot see.
        let printable = crate::ast::ProtocolDefinition {
            name: ident("Printable"),
            type_params: vec![],
            method_signatures: vec![],
            class_method_signatures: vec![],
            provided_methods: vec![],
            package: None,
            comments: crate::ast::CommentAttachment::default(),
            doc_comment: None,
            span: span(),
        };
        let proto_module = Module {
            protocols: vec![printable],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let mut protocol_registry = ProtocolRegistry::new();
        let proto_diags = protocol_registry.register_module(&proto_module, &hierarchy);
        assert!(proto_diags.is_empty());

        let module = Module {
            type_aliases: vec![alias_def(
                "Printable",
                TypeAnnotation::Simple(ident("String")),
            )],
            ..empty_module()
        };
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("already defined as a protocol"));
        assert!(!registry.has_alias("Printable"));
    }

    #[test]
    fn namespace_collision_is_order_independent_within_a_module() {
        // ADR 0108: batch registration order (classes → protocols →
        // aliases) means a class/protocol that *textually* follows a `type`
        // declaration in the same module still collides — the whole module
        // is parsed up front, so processing order (not textual order)
        // determines what the alias side sees. This demonstrates the
        // "vice versa" bidirectionality the AC calls for within a batch
        // compile: it doesn't matter that a user wrote `type Foo = ...`
        // above `Object subclass: Foo` in the source file.
        let module = Module {
            classes: vec![crate::ast::ClassDefinition::new(
                ident("Foo"),
                ident("Object"),
                vec![],
                vec![],
                span(),
            )],
            type_aliases: vec![alias_def("Foo", TypeAnnotation::Simple(ident("String")))],
            ..empty_module()
        };
        let (hierarchy, hierarchy_diags) = ClassHierarchy::build(&module);
        assert!(hierarchy_diags.is_empty());
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 1, "expected collision, got: {diags:?}");
        assert!(diags[0].message.contains("already defined as a class"));
        assert!(!registry.has_alias("Foo"));
    }

    // ---- Live-session namespace-collision ordering: class/protocol
    // vs. an already-registered alias ----
    //
    // The fix lives at the compiler-port boundary
    // (`beamtalk-compiler-port/src/main.rs`'s `handle_compile`/
    // `handle_compile_method`/`handle_diagnostics`), not here: a class- or
    // protocol-defining compile never threaded `known_type_aliases` through
    // to `compute_diagnostics_with_known_vars_and_classes`, so
    // `PackageContext::aliases` was always empty for that path
    // even when a session-local `type Foo = ...` existed from an earlier
    // REPL turn — meaning `AliasRegistry::add_pre_loaded`'s *existing*
    // `hierarchy.has_class`/`protocol_registry.has_protocol` collision check
    // (this file, above) never got a chance to run, not that it was missing
    // logic. `ClassHierarchy`/`ProtocolRegistry` are always fully built
    // *before* `AliasRegistry`'s Phase 0.6 seeding runs in `analyse_full`
    // (classes → protocols → aliases, this module's own doc), so once
    // `pre_loaded_aliases` is populated end-to-end, `add_pre_loaded`'s
    // pre-existing hierarchy/protocol check already produces the collision
    // diagnostic — see
    // `beamtalk_repl_alias_change_recheck_tests.erl`/the compiler-port test
    // suite for the end-to-end proof. A duplicate "class/protocol vs.
    // alias" check added directly to this module was found to be
    // unreachable dead code (every name `AliasRegistry` accepts has already
    // been checked against the current-compile `ClassHierarchy`/
    // `ProtocolRegistry` by `add_pre_loaded`/`register_module` before being
    // inserted) and was removed rather than shipped as inert defense.

    #[test]
    fn duplicate_alias_definition() {
        let module = Module {
            type_aliases: vec![
                alias_def("TimeoutMs", TypeAnnotation::Simple(ident("Integer"))),
                alias_def("TimeoutMs", TypeAnnotation::Simple(ident("String"))),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("Duplicate type alias"));
        // First definition wins.
        assert_eq!(
            registry.get("TimeoutMs").unwrap().annotation,
            TypeAnnotation::Simple(ident("Integer"))
        );
    }

    // ---- Unbound type-variable check on RHS ----

    #[test]
    fn unbound_single_letter_on_rhs_errors() {
        // `type Timeout = Integer | T` — ADR 0108 Error examples.
        let module = Module {
            type_aliases: vec![alias_def(
                "Timeout",
                TypeAnnotation::Union {
                    types: vec![
                        TypeAnnotation::Simple(ident("Integer")),
                        TypeAnnotation::Simple(ident("T")),
                    ],
                    span: span(),
                },
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 1, "expected one diagnostic, got: {diags:?}");
        assert!(diags[0].message.contains("unbound type parameter `T`"));
        assert!(diags[0].message.contains("Timeout"));
        // Non-fatal: the alias still registers.
        assert!(registry.has_alias("Timeout"));
    }

    #[test]
    fn single_letter_matching_real_class_is_not_unbound() {
        // A class literally named `T` is legal and must resolve as a
        // nominal class, not trigger the unbound-type-parameter error
        // (ADR 0108 Semantics — mirrors `infer_method_local_params`'s
        // `!hierarchy.has_class(name)` guard).
        let module = Module {
            classes: vec![crate::ast::ClassDefinition::new(
                ident("T"),
                ident("Object"),
                vec![],
                vec![],
                span(),
            )],
            type_aliases: vec![alias_def("Wrapper", TypeAnnotation::Simple(ident("T")))],
            ..empty_module()
        };
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        assert!(registry.has_alias("Wrapper"));
    }

    #[test]
    fn unbound_type_var_nested_in_intersection_and_difference() {
        // `type Weird = (A & String) \ B` — both nested positions must be
        // walked, not just the top-level annotation shape.
        let module = Module {
            type_aliases: vec![alias_def(
                "Weird",
                TypeAnnotation::difference(
                    TypeAnnotation::intersection(
                        TypeAnnotation::Simple(ident("A")),
                        TypeAnnotation::Simple(ident("String")),
                        span(),
                    ),
                    TypeAnnotation::Simple(ident("B")),
                    span(),
                ),
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 2, "expected A and B unbound, got: {diags:?}");
        assert!(diags.iter().any(|d| d.message.contains('A')));
        assert!(diags.iter().any(|d| d.message.contains('B')));
    }

    #[test]
    fn multi_letter_unknown_rhs_name_is_not_flagged_here() {
        // Multi-letter unknown names are unaffected by this check (ADR 0108)
        // — they fall through to ordinary `resolve_type_annotation` at
        // reference-resolution time, unrelated to this registration-time
        // pass.
        let module = Module {
            type_aliases: vec![alias_def(
                "Wrapper",
                TypeAnnotation::Simple(ident("TotallyUnknownClass")),
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    }

    // ---- Cycle detection + topological sort (ADR 0108 "No recursion") ----

    #[test]
    fn self_reference_alias_is_a_cycle() {
        // `type Loop = Loop | Integer` — a self-reference is a cycle of
        // length one. (Multi-letter name: ADR 0108 reserves bare single
        // uppercase letters for generic type parameters.)
        let module = Module {
            type_aliases: vec![alias_def(
                "Loop",
                TypeAnnotation::Union {
                    types: vec![
                        TypeAnnotation::Simple(ident("Loop")),
                        TypeAnnotation::Simple(ident("Integer")),
                    ],
                    span: span(),
                },
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 1, "expected one cycle diagnostic: {diags:?}");
        assert!(diags[0].message.contains("type alias cycle"));
        // ADR 0164 § Error examples: the path, then what is missing.
        assert!(
            diags[0]
                .message
                .contains("`Loop` \u{2192} `Loop` is not guarded by a type constructor"),
            "{diags:?}"
        );
        // Non-fatal: the alias still registers (see `register_module` doc) so
        // a slipped-through reference to it does not become a spurious
        // "unknown type" error on top of the cycle diagnostic.
        assert!(registry.has_alias("Loop"));
    }

    #[test]
    fn two_alias_cycle_is_detected() {
        // ADR 0108 Error examples, verbatim:
        //   type Ab = Bc | Integer
        //   type Bc = Ab | Symbol
        //   // Error: type alias cycle: `Ab` → `Bc` → `Ab`
        let module = Module {
            type_aliases: vec![
                alias_def(
                    "Ab",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Bc")),
                            TypeAnnotation::Simple(ident("Integer")),
                        ],
                        span: span(),
                    },
                ),
                alias_def(
                    "Bc",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Ab")),
                            TypeAnnotation::Simple(ident("Symbol")),
                        ],
                        span: span(),
                    },
                ),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 1, "expected one cycle diagnostic: {diags:?}");
        assert!(
            diags[0]
                .message
                .contains("type alias cycle: `Ab` \u{2192} `Bc` \u{2192} `Ab`"),
            "unexpected message: {}",
            diags[0].message
        );
        // Both aliases still register — see `self_reference_alias_is_a_cycle`.
        assert!(registry.has_alias("Ab"));
        assert!(registry.has_alias("Bc"));
    }

    #[test]
    fn three_alias_cycle_is_detected() {
        // type Xa = Yb, type Yb = Zc, type Zc = Xa | Integer
        let module = Module {
            type_aliases: vec![
                alias_def("Xa", TypeAnnotation::Simple(ident("Yb"))),
                alias_def("Yb", TypeAnnotation::Simple(ident("Zc"))),
                alias_def(
                    "Zc",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Xa")),
                            TypeAnnotation::Simple(ident("Integer")),
                        ],
                        span: span(),
                    },
                ),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(diags.len(), 1, "expected one cycle diagnostic: {diags:?}");
        assert!(
            diags[0]
                .message
                .contains("type alias cycle: `Xa` \u{2192} `Yb` \u{2192} `Zc` \u{2192} `Xa`"),
            "unexpected message: {}",
            diags[0].message
        );
    }

    #[test]
    fn non_cyclic_chain_produces_no_cycle_diagnostic() {
        // type Pa = Integer, type Qb = Pa, type Rc = Qb — a legal acyclic
        // chain must not be flagged.
        let module = Module {
            type_aliases: vec![
                alias_def("Pa", TypeAnnotation::Simple(ident("Integer"))),
                alias_def("Qb", TypeAnnotation::Simple(ident("Pa"))),
                alias_def("Rc", TypeAnnotation::Simple(ident("Qb"))),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    }

    #[test]
    fn components_come_dependencies_first() {
        // ADR 0164 §3: the component walk hands components over dependencies
        // first, which the §3 checks rely on (a component reads the parameter
        // summaries of the ones it refers to). type Pa = Integer, type Qb =
        // Pa, type Rc = Qb: `Pa` must come before `Qb`, which must come
        // before `Rc`.
        let mut aliases: HashMap<EcoString, AliasInfo> = HashMap::new();
        aliases.insert(
            EcoString::from("Pa"),
            AliasInfo {
                name: "Pa".into(),
                params: vec![],
                annotation: TypeAnnotation::Simple(ident("Integer")),
                is_internal: false,
                package: None,
                span: span(),

                file: None,
            },
        );
        aliases.insert(
            EcoString::from("Qb"),
            AliasInfo {
                name: "Qb".into(),
                params: vec![],
                annotation: TypeAnnotation::Simple(ident("Pa")),
                is_internal: false,
                package: None,
                span: span(),

                file: None,
            },
        );
        aliases.insert(
            EcoString::from("Rc"),
            AliasInfo {
                name: "Rc".into(),
                params: vec![],
                annotation: TypeAnnotation::Simple(ident("Qb")),
                is_internal: false,
                package: None,
                span: span(),

                file: None,
            },
        );

        let aliases: HashMap<EcoString, Arc<AliasInfo>> = aliases
            .into_iter()
            .map(|(name, info)| (name, Arc::new(info)))
            .collect();
        let graph = AliasGraph::build(&aliases, None, false);
        assert!(
            graph.components().iter().all(|c| !c.recursive),
            "unexpected recursion: {:?}",
            graph.components()
        );
        let order: Vec<EcoString> = graph
            .components()
            .iter()
            .flat_map(|c| c.members.iter().cloned())
            .collect();
        assert_eq!(
            order.len(),
            3,
            "expected all three names in the order: {order:?}"
        );
        let position = |n: &str| order.iter().position(|x| x == n).unwrap();
        assert!(
            position("Pa") < position("Qb"),
            "Pa must resolve before Qb: {order:?}"
        );
        assert!(
            position("Qb") < position("Rc"),
            "Qb must resolve before Rc: {order:?}"
        );
    }

    #[test]
    fn repeated_register_module_calls_report_the_same_cycle_only_once() {
        // `register_module` re-scans the *whole* accumulated
        // registry on every call (see its doc) so a package-wide caller
        // seeding aliases across several files — one `register_module` call
        // per file — still catches a cross-file cycle. But that means a
        // cycle already reported by an earlier call must not be re-reported
        // by a later call that merely adds unrelated aliases; `Ab`/`Bc`'s
        // cycle must be flagged exactly once across both calls below.
        let cyclic_file = Module {
            type_aliases: vec![
                alias_def(
                    "Ab",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Bc")),
                            TypeAnnotation::Simple(ident("Integer")),
                        ],
                        span: span(),
                    },
                ),
                alias_def(
                    "Bc",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Ab")),
                            TypeAnnotation::Simple(ident("Symbol")),
                        ],
                        span: span(),
                    },
                ),
            ],
            ..empty_module()
        };
        let unrelated_file = Module {
            type_aliases: vec![alias_def(
                "Unrelated",
                TypeAnnotation::Simple(ident("Integer")),
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let diags1 = registry.register_module(&cyclic_file, &hierarchy, &protocol_registry);
        assert_eq!(diags1.len(), 1, "expected one cycle diagnostic: {diags1:?}");

        let diags2 = registry.register_module(&unrelated_file, &hierarchy, &protocol_registry);
        assert!(
            diags2.is_empty(),
            "the already-reported Ab/Bc cycle must not resurface: {diags2:?}"
        );
        assert!(registry.has_alias("Unrelated"));
    }

    #[test]
    fn multi_file_forward_reference_resolves_without_cycle() {
        // ADR 0108 "No recursion": `type B = A | #z` and `type A =
        // #x | #y` declared in the same package but *different files* — `B`
        // registered (via its own `register_module` call, simulating file 1)
        // before `A` is even known (file 2's `register_module` call hasn't
        // happened yet). A naive single sequential pass would spuriously
        // report "unknown type `A`" here; the package-wide DFS must not,
        // because it only walks *declared* references and defers judgement
        // until the whole graph (both calls) is in.
        let file1 = Module {
            type_aliases: vec![alias_def(
                "Gb",
                TypeAnnotation::Union {
                    types: vec![
                        TypeAnnotation::Simple(ident("Fa")),
                        TypeAnnotation::Singleton {
                            name: "z".into(),
                            span: span(),
                        },
                    ],
                    span: span(),
                },
            )],
            ..empty_module()
        };
        let file2 = Module {
            type_aliases: vec![alias_def("Fa", singleton_union(&["x", "y"]))],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let diags1 = registry.register_module(&file1, &hierarchy, &protocol_registry);
        assert!(diags1.is_empty(), "unexpected diagnostics: {diags1:?}");
        let diags2 = registry.register_module(&file2, &hierarchy, &protocol_registry);
        assert!(diags2.is_empty(), "unexpected diagnostics: {diags2:?}");

        assert!(registry.has_alias("Fa"));
        assert!(registry.has_alias("Gb"));

        // `Gb` resolves all the way through to `Fa`'s expansion, exactly as
        // it would if both were declared in one file.
        let resolved = crate::semantic_analysis::type_checker::resolve_type_annotation(
            &TypeAnnotation::Simple(ident("Gb")),
            &HashMap::new(),
            None,
            Some(&registry),
        );
        let crate::semantic_analysis::type_checker::InferredType::Union { members, .. } = resolved
        else {
            panic!("expected Union, got {resolved:?}");
        };
        assert_eq!(members.len(), 3, "expected #x | #y | #z, got {members:?}");
    }

    // ---- Live redefinition (ADR 0108 "No recursion") ----

    #[test]
    fn clean_redefinition_commits() {
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "Timeout".into(),
            params: vec![],
            annotation: TypeAnnotation::Simple(ident("Integer")),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let diags = registry.redefine_alias(
            &alias_def("Timeout", TypeAnnotation::Simple(ident("Float"))),
            &hierarchy,
            &protocol_registry,
        );

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        assert_eq!(
            registry.get("Timeout").unwrap().annotation,
            TypeAnnotation::Simple(ident("Float"))
        );
    }

    #[test]
    fn live_redefinition_introducing_cycle_is_rejected() {
        // `type Ha = Integer`, `type Ib = Ha` — both legal at declaration
        // time. Live-redefining `Ha` to `type Ha = Ib` introduces a cycle the
        // one-shot declaration check already cleared (ADR 0108 "No
        // recursion") — it must be caught, not silently accepted.
        let module = Module {
            type_aliases: vec![
                alias_def("Ha", TypeAnnotation::Simple(ident("Integer"))),
                alias_def("Ib", TypeAnnotation::Simple(ident("Ha"))),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);
        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");

        let redefine_diags = registry.redefine_alias(
            &alias_def("Ha", TypeAnnotation::Simple(ident("Ib"))),
            &hierarchy,
            &protocol_registry,
        );

        assert_eq!(
            redefine_diags.len(),
            1,
            "expected one cycle diagnostic: {redefine_diags:?}"
        );
        assert!(redefine_diags[0].message.contains("type alias cycle"));
    }

    #[test]
    fn rejected_redefinition_preserves_old_binding() {
        // A rejected redefinition — whatever the reason — must leave the
        // alias table completely unchanged, so a failed live edit can never
        // strand a dependent annotation resolving against a missing alias
        // (ADR 0108 "No recursion").
        let module = Module {
            type_aliases: vec![
                alias_def("Ha", TypeAnnotation::Simple(ident("Integer"))),
                alias_def("Ib", TypeAnnotation::Simple(ident("Ha"))),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        registry.register_module(&module, &hierarchy, &protocol_registry);

        // Cycle-triggering redefinition — must be rejected.
        let diags = registry.redefine_alias(
            &alias_def("Ha", TypeAnnotation::Simple(ident("Ib"))),
            &hierarchy,
            &protocol_registry,
        );
        assert!(!diags.is_empty());

        // `Ha`'s original binding is untouched...
        assert_eq!(
            registry.get("Ha").unwrap().annotation,
            TypeAnnotation::Simple(ident("Integer"))
        );
        // ...so `Ib`, which depends on `Ha`, still resolves cleanly instead
        // of pointing at a missing or broken alias.
        let resolved = crate::semantic_analysis::type_checker::resolve_type_annotation(
            &TypeAnnotation::Simple(ident("Ib")),
            &HashMap::new(),
            None,
            Some(&registry),
        );
        assert_eq!(
            resolved,
            crate::semantic_analysis::type_checker::InferredType::known("Integer")
        );
    }

    #[test]
    fn redefinition_colliding_with_class_is_rejected_and_preserves_old_binding() {
        // A non-cycle declaration-time error (namespace collision) must also
        // roll back — "any other declaration-time error" per ADR 0108.
        let class_module = Module {
            classes: vec![crate::ast::ClassDefinition::new(
                ident("Foo"),
                ident("Object"),
                vec![],
                vec![],
                span(),
            )],
            ..empty_module()
        };
        let (hierarchy, _) = ClassHierarchy::build(&class_module);
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "Timeout".into(),
            params: vec![],
            annotation: TypeAnnotation::Simple(ident("Integer")),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let diags = registry.redefine_alias(
            &alias_def("Timeout", TypeAnnotation::Simple(ident("Foo"))),
            &hierarchy,
            &protocol_registry,
        );
        // This redefinition doesn't rename `Timeout` itself, so the
        // collision check (which only guards the *name being defined*, not
        // its RHS) doesn't fire here; assert the redefinition of `Timeout`
        // to reference `Foo` succeeds, then separately verify a redefinition
        // that collides on the name itself rolls back.
        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");

        let collision_diags = registry.redefine_alias(
            &alias_def("Foo", TypeAnnotation::Simple(ident("String"))),
            &hierarchy,
            &protocol_registry,
        );
        assert_eq!(collision_diags.len(), 1);
        assert!(
            collision_diags[0]
                .message
                .contains("already defined as a class")
        );
        assert!(!registry.has_alias("Foo"));
    }

    #[test]
    fn doubled_self_reference_reports_exactly_one_cycle_diagnostic() {
        // `type Loop = Loop | Loop` — `Loop` appears twice on the RHS, which
        // must still surface as *one* cycle, not two: a name referenced more
        // than once in a single RHS is one graph edge, not one per textual
        // occurrence. Checked through both `register_module` and
        // `redefine_alias`, since the two paths dedupe cycle diagnostics via
        // different mechanisms (cross-call `reported_components` vs. nothing —
        // both rely on `visit_alias` deduping the *edges* it walks).
        let module = Module {
            type_aliases: vec![alias_def(
                "Loop",
                TypeAnnotation::Union {
                    types: vec![
                        TypeAnnotation::Simple(ident("Loop")),
                        TypeAnnotation::Simple(ident("Loop")),
                    ],
                    span: span(),
                },
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);
        assert_eq!(
            diags.len(),
            1,
            "register_module: expected exactly one cycle diagnostic: {diags:?}"
        );

        // Redefining a fresh registry's `Loop` with the same doubled
        // self-reference must also report exactly one diagnostic.
        let mut fresh = AliasRegistry::new();
        let redefine_diags = fresh.redefine_alias(
            &alias_def(
                "Loop",
                TypeAnnotation::Union {
                    types: vec![
                        TypeAnnotation::Simple(ident("Loop")),
                        TypeAnnotation::Simple(ident("Loop")),
                    ],
                    span: span(),
                },
            ),
            &hierarchy,
            &protocol_registry,
        );
        assert_eq!(
            redefine_diags.len(),
            1,
            "redefine_alias: expected exactly one cycle diagnostic: {redefine_diags:?}"
        );
    }

    #[test]
    fn diamond_dependency_graph_has_no_false_cycle() {
        // type Top = Left | Right, type Left = Bottom, type Right = Bottom,
        // type Bottom = Integer — `Bottom` is reachable from `Top` via two
        // paths but is not part of a cycle; the DFS's `Done`-skip must
        // recognise the second path as already-resolved, not a back-edge.
        let module = Module {
            type_aliases: vec![
                alias_def(
                    "Top",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Left")),
                            TypeAnnotation::Simple(ident("Right")),
                        ],
                        span: span(),
                    },
                ),
                alias_def("Left", TypeAnnotation::Simple(ident("Bottom"))),
                alias_def("Right", TypeAnnotation::Simple(ident("Bottom"))),
                alias_def("Bottom", TypeAnnotation::Simple(ident("Integer"))),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    }

    #[test]
    fn two_disjoint_cycles_in_one_module_are_both_reported() {
        // Two unrelated 2-cycles declared in the same module: `Ab`/`Bc` and
        // `Xa`/`Yb`. Both must be reported — one problem must not mask the
        // other.
        let module = Module {
            type_aliases: vec![
                alias_def(
                    "Ab",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Bc")),
                            TypeAnnotation::Simple(ident("Integer")),
                        ],
                        span: span(),
                    },
                ),
                alias_def(
                    "Bc",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Ab")),
                            TypeAnnotation::Simple(ident("Symbol")),
                        ],
                        span: span(),
                    },
                ),
                alias_def(
                    "Xa",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Yb")),
                            TypeAnnotation::Simple(ident("Integer")),
                        ],
                        span: span(),
                    },
                ),
                alias_def(
                    "Yb",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Xa")),
                            TypeAnnotation::Simple(ident("Symbol")),
                        ],
                        span: span(),
                    },
                ),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert_eq!(
            diags.len(),
            2,
            "expected both disjoint cycles reported: {diags:?}"
        );
        assert!(diags.iter().any(|d| d.message.contains("`Ab`")));
        assert!(diags.iter().any(|d| d.message.contains("`Xa`")));
    }

    #[test]
    fn cycle_through_generic_base_name_is_detected() {
        // type Wrap = Container(Integer), type Container = Wrap — a cycle
        // formed through a `Generic` annotation's *base* name (not a bare
        // `Simple` reference) must still be caught.
        let module = Module {
            type_aliases: vec![
                alias_def(
                    "Wrap",
                    TypeAnnotation::Generic {
                        base: ident("Container"),
                        parameters: vec![TypeAnnotation::Simple(ident("Integer"))],
                        span: span(),
                    },
                ),
                alias_def("Container", TypeAnnotation::Simple(ident("Wrap"))),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        // ADR 0164 §3: the cycle is unguarded, and `Container(Integer)` also
        // gives arguments to a recursive alias that takes none (3b).
        let messages: Vec<&str> = diags.iter().map(|d| d.message.as_str()).collect();
        assert_eq!(
            messages,
            vec![
                "type alias cycle: `Container` \u{2192} `Wrap` \u{2192} `Container` is not \
                 guarded by a type constructor",
                "recursive reference `Container(Integer)` takes no arguments: `Container`",
            ]
        );
    }

    #[test]
    fn redefine_alias_defines_a_brand_new_name() {
        // `redefine_alias` is an upsert: a name with no prior binding is
        // simply defined, not just "redefined".
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        assert!(!registry.has_alias("Fresh"));

        let diags = registry.redefine_alias(
            &alias_def("Fresh", TypeAnnotation::Simple(ident("Integer"))),
            &hierarchy,
            &protocol_registry,
        );

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        assert_eq!(
            registry.get("Fresh").unwrap().annotation,
            TypeAnnotation::Simple(ident("Integer"))
        );
    }

    #[test]
    fn redefine_alias_with_identical_annotation_is_a_clean_no_op() {
        // Resubmitting the exact same annotation must commit cleanly, not
        // be mistaken for a self-cycle or rejected for any other reason.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "Timeout".into(),
            params: vec![],
            annotation: TypeAnnotation::Simple(ident("Integer")),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let diags = registry.redefine_alias(
            &alias_def("Timeout", TypeAnnotation::Simple(ident("Integer"))),
            &hierarchy,
            &protocol_registry,
        );

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        assert_eq!(
            registry.get("Timeout").unwrap().annotation,
            TypeAnnotation::Simple(ident("Integer"))
        );
    }

    #[test]
    fn successful_redefinition_clears_stale_reported_components() {
        // `register_module` remembers a
        // reported cycle's canonical key in `self.reported_components` so a
        // later `register_module` call doesn't re-report the same
        // still-unresolved cycle (see
        // `repeated_register_module_calls_report_the_same_cycle_only_once`).
        // But once a live `redefine_alias` call *breaks* that cycle, the
        // committed table is cycle-free by construction (the commit only
        // happens because `find_cycles` on the candidate found none) — so
        // nothing should be left in `reported_components` afterwards. A leftover
        // key would wrongly suppress a genuinely new occurrence of the same
        // cycle if it were reintroduced later (e.g. a subsequent file in a
        // package-wide compile).
        let module = Module {
            type_aliases: vec![
                alias_def(
                    "Ab",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Bc")),
                            TypeAnnotation::Simple(ident("Integer")),
                        ],
                        span: span(),
                    },
                ),
                alias_def(
                    "Bc",
                    TypeAnnotation::Union {
                        types: vec![
                            TypeAnnotation::Simple(ident("Ab")),
                            TypeAnnotation::Simple(ident("Symbol")),
                        ],
                        span: span(),
                    },
                ),
            ],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags1 = registry.register_module(&module, &hierarchy, &protocol_registry);
        assert_eq!(diags1.len(), 1, "expected the initial cycle: {diags1:?}");
        assert_eq!(
            registry.reported_components.len(),
            1,
            "the cycle should be remembered for cross-call dedup"
        );

        // Break the cycle live: `Bc` no longer references `Ab`.
        let break_diags = registry.redefine_alias(
            &alias_def("Bc", TypeAnnotation::Simple(ident("Symbol"))),
            &hierarchy,
            &protocol_registry,
        );
        assert!(
            break_diags.is_empty(),
            "unexpected diagnostics breaking the cycle: {break_diags:?}"
        );
        assert!(
            registry.reported_components.is_empty(),
            "a successful redefinition must clear stale cycle memory: {:?}",
            registry.reported_components
        );
    }

    // ---- `internal` modifier parsing (ADR 0071) ----

    #[test]
    fn internal_type_alias_definition_parses_as_internal() {
        let module = Module {
            type_aliases: vec![internal_alias_def(
                "ParserState",
                TypeAnnotation::Simple(ident("Integer")),
                true,
            )],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &hierarchy, &protocol_registry);

        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        let info = registry.get("ParserState").unwrap();
        assert!(
            info.is_internal,
            "expected the alias to register as internal"
        );
    }

    // ---- extract_alias_infos (pattern to mirror:
    //      ProtocolRegistry::extract_protocol_infos) ----

    #[test]
    fn extract_alias_infos_returns_all_declarations() {
        let module = Module {
            type_aliases: vec![
                alias_def("Public", TypeAnnotation::Simple(ident("String"))),
                internal_alias_def("Internal", TypeAnnotation::Simple(ident("Integer")), true),
            ],
            ..empty_module()
        };

        let infos = AliasRegistry::extract_alias_infos(&module);
        assert_eq!(infos.len(), 2);
        assert!(
            infos
                .iter()
                .any(|i| i.name.as_str() == "Public" && !i.is_internal)
        );
        assert!(
            infos
                .iter()
                .any(|i| i.name.as_str() == "Internal" && i.is_internal)
        );
    }

    // ---- from_source_text (build_stdlib.rs's generated-table
    //      read-side reparse) ----

    #[test]
    fn from_source_text_reconstructs_simple_alias() {
        let info = AliasRegistry::from_source_text("type TimeoutMs = Integer")
            .expect("should parse a simple alias declaration");
        assert_eq!(info.name.as_str(), "TimeoutMs");
        assert!(!info.is_internal);
        // Spans are relative to `text` alone (not any original file), so
        // compare structurally via `type_name()` rather than full `PartialEq`
        // (which would also compare the — necessarily different — spans).
        assert_eq!(info.annotation.type_name(), "Integer");
        assert!(matches!(info.annotation, TypeAnnotation::Simple(_)));
    }

    #[test]
    fn from_source_text_reconstructs_union_alias() {
        let info = AliasRegistry::from_source_text(
            "type RestartStrategy = #temporary | #transient | #permanent",
        )
        .expect("should parse a union alias declaration");
        assert_eq!(info.name.as_str(), "RestartStrategy");
        let TypeAnnotation::Union { types, .. } = &info.annotation else {
            panic!("expected a Union annotation, got: {:?}", info.annotation);
        };
        let names: Vec<&str> = types
            .iter()
            .map(|t| match t {
                TypeAnnotation::Singleton { name, .. } => name.as_str(),
                other => panic!("expected a Singleton member, got: {other:?}"),
            })
            .collect();
        assert_eq!(names, vec!["temporary", "transient", "permanent"]);
    }

    #[test]
    fn from_source_text_preserves_internal_modifier() {
        let info = AliasRegistry::from_source_text("internal type Scratch = Integer")
            .expect("should parse an internal alias declaration");
        assert!(info.is_internal);
    }

    #[test]
    fn from_source_text_returns_none_for_non_alias_text() {
        assert!(AliasRegistry::from_source_text("").is_none());
        assert!(AliasRegistry::from_source_text("Object subclass: Foo").is_none());
    }

    // ---- add_pre_loaded (pattern to mirror:
    //      ProtocolRegistry::add_pre_loaded) ----

    fn alias_info(name: &str, annotation: TypeAnnotation, is_internal: bool) -> AliasInfo {
        alias_info_with_package(name, annotation, is_internal, None)
    }

    fn alias_info_with_package(
        name: &str,
        annotation: TypeAnnotation,
        is_internal: bool,
        package: Option<&str>,
    ) -> AliasInfo {
        AliasInfo {
            name: name.into(),
            params: vec![],
            annotation,
            is_internal,
            package: package.map(EcoString::from),
            span: span(),
            file: None,
        }
    }

    #[test]
    fn add_pre_loaded_accepts_non_colliding_alias() {
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let alias = alias_info("Timeout", TypeAnnotation::Simple(ident("Integer")), false);
        let diags = registry.add_pre_loaded(vec![alias], &hierarchy, &protocol_registry, None);

        assert!(diags.is_empty());
        assert!(registry.has_alias("Timeout"));
    }

    #[test]
    fn add_pre_loaded_reports_collision_with_class() {
        // `Integer` is a built-in class — a pre-loaded alias of the same
        // name must be rejected and must not shadow the class.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let alias = alias_info("Integer", TypeAnnotation::Simple(ident("String")), false);
        let diags = registry.add_pre_loaded(vec![alias], &hierarchy, &protocol_registry, None);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("collides with class"));
        assert!(!registry.has_alias("Integer"));
    }

    #[test]
    fn add_pre_loaded_reports_collision_with_protocol() {
        let printable = crate::ast::ProtocolDefinition {
            name: ident("Printable"),
            type_params: vec![],
            method_signatures: vec![],
            class_method_signatures: vec![],
            provided_methods: vec![],
            package: None,
            comments: crate::ast::CommentAttachment::default(),
            doc_comment: None,
            span: span(),
        };
        let proto_module = Module {
            protocols: vec![printable],
            ..empty_module()
        };
        let hierarchy = ClassHierarchy::with_builtins();
        let mut protocol_registry = ProtocolRegistry::new();
        let proto_diags = protocol_registry.register_module(&proto_module, &hierarchy);
        assert!(proto_diags.is_empty());

        let mut registry = AliasRegistry::new();
        let alias = alias_info("Printable", TypeAnnotation::Simple(ident("String")), false);
        let diags = registry.add_pre_loaded(vec![alias], &hierarchy, &protocol_registry, None);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("collides with protocol"));
        assert!(!registry.has_alias("Printable"));
    }

    #[test]
    fn add_pre_loaded_reports_cross_package_alias_collision() {
        // Two dependencies each exporting `type Id = ...` — ADR 0108
        // Semantics: "Cross-package collisions ... are diagnosed at seeding
        // time." First entry wins; the second is reported and dropped.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let from_pkg_a = alias_info("Id", TypeAnnotation::Simple(ident("String")), false);
        let from_pkg_b = alias_info("Id", TypeAnnotation::Simple(ident("Integer")), false);
        let diags = registry.add_pre_loaded(
            vec![from_pkg_a, from_pkg_b],
            &hierarchy,
            &protocol_registry,
            None,
        );

        assert_eq!(
            diags.len(),
            1,
            "expected exactly one collision, got: {diags:?}"
        );
        assert!(
            diags[0]
                .message
                .contains("collides with another type alias")
        );
        // First entry (pkg_a's) wins.
        assert_eq!(
            registry.get("Id").unwrap().annotation,
            TypeAnnotation::Simple(ident("String"))
        );
    }

    #[test]
    fn add_pre_loaded_does_not_flag_a_duplicate_seed_of_the_same_declaration_as_a_collision() {
        // `beamtalk lint`/`beamtalk build` merge same-package and
        // dependency-exported alias infos via plain concatenation (see
        // `collect_all_alias_infos`'s doc in `build.rs`) with no dedup —
        // callers rely on `add_pre_loaded` itself to tell a namespace
        // collision (two *different* declarations of the same name) apart
        // from the *same* declaration reaching the seed list more than once
        // (e.g. a dependency reachable through more than one path). Only the
        // former is a real collision; re-seeding an identical `AliasInfo`
        // (same name, RHS, internal flag, package, and span) must be a
        // silent no-op.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let declared_once = alias_info_with_package(
            "HTTPHandlerLike",
            TypeAnnotation::Simple(ident("Block")),
            false,
            Some("http"),
        );
        let diags = registry.add_pre_loaded(
            vec![declared_once.clone(), declared_once],
            &hierarchy,
            &protocol_registry,
            Some("consumer"),
        );

        assert!(
            diags.is_empty(),
            "re-seeding the identical declaration must not be reported as a collision: {diags:?}"
        );
        assert!(registry.has_alias("HTTPHandlerLike"));
    }

    #[test]
    fn add_pre_loaded_detects_cross_file_cycle() {
        // Two separately-compiled files each declare one half of
        // the ADR 0108 Error-example cycle:
        //   file A: type Ab = Bc | Integer
        //   file B: type Bc = Ab | Symbol
        // Neither file's own `register_module` call ever sees the other
        // half, so the only place this cross-file cycle can be caught is
        // where the two are merged — `add_pre_loaded`, seeded from a second
        // file/package's collected `AliasInfo`s (mirrors
        // `repeated_register_module_calls_report_the_same_cycle_only_once`'s
        // two-call shape, but via `add_pre_loaded` instead of
        // `register_module`, since neither half is a module-local
        // declaration here).
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let ab = alias_info(
            "Ab",
            TypeAnnotation::Union {
                types: vec![
                    TypeAnnotation::Simple(ident("Bc")),
                    TypeAnnotation::Simple(ident("Integer")),
                ],
                span: span(),
            },
            false,
        );
        let bc = alias_info(
            "Bc",
            TypeAnnotation::Union {
                types: vec![
                    TypeAnnotation::Simple(ident("Ab")),
                    TypeAnnotation::Simple(ident("Symbol")),
                ],
                span: span(),
            },
            false,
        );

        // First batch: only `Ab` is known yet — `Bc` isn't registered, so
        // there is no back-edge to close a cycle on.
        let diags1 = registry.add_pre_loaded(vec![ab], &hierarchy, &protocol_registry, None);
        assert!(
            diags1.is_empty(),
            "no cycle possible before Bc is seeded: {diags1:?}"
        );

        // Second batch closes the cycle.
        let diags2 = registry.add_pre_loaded(vec![bc], &hierarchy, &protocol_registry, None);
        assert_eq!(
            diags2.len(),
            1,
            "expected exactly one cycle diagnostic: {diags2:?}"
        );
        assert!(
            diags2[0]
                .message
                .contains("type alias cycle: `Ab` \u{2192} `Bc` \u{2192} `Ab`"),
            "unexpected message: {}",
            diags2[0].message
        );
        // Both aliases still seed — non-fatal, mirroring
        // `two_alias_cycle_is_detected`'s same-file behaviour.
        assert!(registry.has_alias("Ab"));
        assert!(registry.has_alias("Bc"));
    }

    #[test]
    fn add_pre_loaded_cycle_is_not_double_reported_by_a_later_register_module_call() {
        // `add_pre_loaded` and `register_module` share
        // `reported_components` (see its doc) — a cycle already reported when
        // `add_pre_loaded` seeds the second half must not be re-reported
        // when a later `register_module` call re-scans the same
        // still-unresolved cycle over the merged map, mirroring
        // `repeated_register_module_calls_report_the_same_cycle_only_once`'s
        // existing same-file dedup guarantee — this is the cross-method
        // extension of that guarantee, not a new mechanism.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let ab = alias_info(
            "Ab",
            TypeAnnotation::Union {
                types: vec![
                    TypeAnnotation::Simple(ident("Bc")),
                    TypeAnnotation::Simple(ident("Integer")),
                ],
                span: span(),
            },
            false,
        );
        let bc = alias_info(
            "Bc",
            TypeAnnotation::Union {
                types: vec![
                    TypeAnnotation::Simple(ident("Ab")),
                    TypeAnnotation::Simple(ident("Symbol")),
                ],
                span: span(),
            },
            false,
        );

        let diags1 = registry.add_pre_loaded(vec![ab, bc], &hierarchy, &protocol_registry, None);
        assert_eq!(diags1.len(), 1, "expected one cycle diagnostic: {diags1:?}");

        // A later `register_module` call (e.g. registering an unrelated
        // module-local alias in the same compile) re-scans the whole
        // accumulated map — including the still-present Ab/Bc cycle — and
        // must not resurface it.
        let unrelated_file = Module {
            type_aliases: vec![alias_def(
                "Unrelated",
                TypeAnnotation::Simple(ident("Integer")),
            )],
            ..empty_module()
        };
        let diags2 = registry.register_module(&unrelated_file, &hierarchy, &protocol_registry);
        assert!(
            diags2.is_empty(),
            "the already-reported Ab/Bc cycle must not resurface: {diags2:?}"
        );
        assert!(registry.has_alias("Unrelated"));
    }

    #[test]
    fn add_pre_loaded_never_seeds_internal_alias_from_different_package() {
        // ADR 0108 Semantics: seeding-boundary exclusion — an `internal`
        // alias from a *different* package is never seeded into the
        // consumer's alias table at all, not merely hidden behind a
        // query-time filter.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let internal = alias_info_with_package(
            "ParserState",
            TypeAnnotation::Simple(ident("Integer")),
            true,
            Some("other_pkg"),
        );
        let diags =
            registry.add_pre_loaded(vec![internal], &hierarchy, &protocol_registry, Some("app"));

        assert!(
            diags.is_empty(),
            "an internal alias must not produce a collision diagnostic"
        );
        assert!(
            !registry.has_alias("ParserState"),
            "a different-package internal alias must never be visible in the consumer's table"
        );
    }

    #[test]
    fn add_pre_loaded_seeds_internal_alias_from_same_package() {
        // ADR 0108: `internal` scopes an alias to its *declaring package*,
        // not just its declaring file — another file in the same package
        // must still see it.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let internal = alias_info_with_package(
            "ParserState",
            TypeAnnotation::Simple(ident("Integer")),
            true,
            Some("json"),
        );
        let diags =
            registry.add_pre_loaded(vec![internal], &hierarchy, &protocol_registry, Some("json"));

        assert!(diags.is_empty());
        assert!(
            registry.has_alias("ParserState"),
            "a same-package internal alias from another file must remain visible"
        );
    }

    #[test]
    fn add_pre_loaded_never_seeds_internal_alias_with_unknown_package() {
        // An internal entry whose `package` hasn't been populated (`None`)
        // is conservatively treated as foreign when `current_package` is
        // `Some` — it must not be seeded just because we can't prove it's
        // foreign.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let internal = alias_info(
            "ParserState",
            TypeAnnotation::Simple(ident("Integer")),
            true,
        );
        let diags =
            registry.add_pre_loaded(vec![internal], &hierarchy, &protocol_registry, Some("app"));

        assert!(diags.is_empty());
        assert!(!registry.has_alias("ParserState"));
    }

    #[test]
    fn add_pre_loaded_seeds_internal_alias_when_no_package_context() {
        // REPL/script open-world context (`current_package: None`) — there
        // is no package boundary to enforce at all, mirroring
        // `ClassHierarchy::add_from_beam_meta`'s unconditional accept.
        let hierarchy = ClassHierarchy::with_builtins();
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();

        let internal = alias_info(
            "ParserState",
            TypeAnnotation::Simple(ident("Integer")),
            true,
        );
        let diags = registry.add_pre_loaded(vec![internal], &hierarchy, &protocol_registry, None);

        assert!(diags.is_empty());
        assert!(registry.has_alias("ParserState"));
    }

    // BT-6589: `alias_declarations` is the one derivation of the rows tools show.
    #[test]
    fn alias_declarations_carry_params_doc_and_cross_file_recursion() {
        fn parse(src: &str) -> Module {
            let tokens = crate::source_analysis::lex_with_eof(src);
            crate::source_analysis::parse(tokens).0
        }
        let a =
            parse("/// A pair.\ntype Pair(K, V) = Tuple(K, V)\ntype Even = Integer | List(Odd)\n");
        let b = parse("type Odd = String | List(Even)\ninternal type Plain = Integer\n");
        let rows = alias_declarations([("src/a.bt".to_string(), &a), ("src/b.bt".to_string(), &b)]);
        let by_name = |n: &str| rows.iter().find(|r| r.name == n).unwrap();

        let pair = by_name("Pair");
        assert_eq!(pair.params, ["K", "V"]);
        assert_eq!(pair.doc.as_deref(), Some("A pair."));
        assert_eq!(pair.expansion, "Tuple(K, V)");
        assert_eq!(pair.source_file, "src/a.bt");
        assert!(!pair.recursive && !pair.internal);

        // A cycle that spans two files is recursive for both members.
        assert!(by_name("Even").recursive && by_name("Odd").recursive);
        assert_eq!(by_name("Odd").source_file, "src/b.bt");
        assert!(by_name("Plain").internal && !by_name("Plain").recursive);
    }
}
