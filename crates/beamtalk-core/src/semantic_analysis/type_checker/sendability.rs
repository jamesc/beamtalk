// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Sendability tiers (ADR 0103).
//!
//! Derives a *sendability tier* for every inferred type from its class kind
//! (ADR 0067). The tier answers "will this value still mean what the sender
//! thinks after it is copied across a process boundary?" — actor message
//! arguments, `spawnWith:` maps, blocks handed to actors, and Announcement
//! payloads all copy the term on the BEAM.
//!
//! Advisory only (ADR 0100): findings are warnings/hints, never compile
//! blockers, and are silent whenever the checker lacks the knowledge to grade
//! them (`Dynamic`, unclassified `Object` kinds, `#node`-scoped sends in v1).
//!
//! This module is the **single source of truth** for tier derivation — the
//! Phase 2 message-argument / `spawnWith:` / Announcement checks and the
//! Phase 3 block-capture validator all call [`tier_of_recording`], so the tiers cannot
//! drift between boundaries (ADR 0103 Negative consequences).
//!
//! ## Phasing
//!
//! Phase 0 (this file's first cut) ships the builtin hazard table, the
//! primitive fallback, and the coarse class-kind fallback. The `Known` arm is
//! structured so that later phases slot in without touching the boundary
//! checks:
//!
//! * **Phase 1:** `Value` structural composition (weakest field
//!   tier), generic `type_args` (`List(Port)` → `HandleScoped`), and user
//!   `handleScope:` declarations.

use std::collections::HashMap;

use ecow::EcoString;

use crate::ast::ClassKind;
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::alias_registry::{AliasDecl, AliasRegistry};
use crate::semantic_analysis::walk_steps;

use super::type_resolver;
use super::{AliasDeps, InferredType, ResolutionContext};

/// The scope over which a `HandleScoped` value's backing handle stays valid.
///
/// The symbol set is deliberately **open** (ADR 0103): `#process` and `#node`
/// ship first, and any other user-declared symbol is carried through as
/// [`HandleScope::Other`]. Only `#process` produces a diagnostic in v1;
/// `#node` and other scopes are silent (no static remoteness knowledge — see
/// ADR 0079, deferred cluster-registration ADR).
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum HandleScope {
    /// Bound to its owning process (ports, file handles). Sends warn.
    Process,
    /// Node-local (e.g. an ETS-backed row). Silent in v1.
    Node,
    /// Any other user-declared scope symbol. Silent in v1.
    Other(EcoString),
}

impl HandleScope {
    /// Parse a declared `handleScope:` symbol into a scope. The stored symbol
    /// text has no leading `#` (symbols are interned as their bare name).
    #[must_use]
    pub(crate) fn from_symbol(sym: &str) -> Self {
        match sym {
            "process" => HandleScope::Process,
            "node" => HandleScope::Node,
            other => HandleScope::Other(EcoString::from(other)),
        }
    }

    /// The bare scope symbol text, for display (`process` / `node` / …).
    fn as_atom(&self) -> &str {
        match self {
            HandleScope::Process => "process",
            HandleScope::Node => "node",
            HandleScope::Other(sym) => sym.as_str(),
        }
    }

    /// How hazardous this scope is when composing two `HandleScoped` fields.
    /// `#process` is the tightest bound, so it wins a tie.
    fn hazard_rank(&self) -> u8 {
        match self {
            HandleScope::Process => 2,
            HandleScope::Node => 1,
            HandleScope::Other(_) => 0,
        }
    }
}

/// A value's sendability tier (ADR 0103 §Tiers).
///
/// Ordering for structural composition: `Sendable < SendableRef <
/// HandleScoped`, with `Unknown` outranking all three (an unclassified field
/// makes the whole thing unclassified, and therefore silent).
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Tier {
    /// Value kinds, primitives, symbols, opaque tokens with no owner
    /// (`Reference`). A copy is semantically free.
    Sendable,
    /// Pid-backed references: Actor kinds and the builtin `Pid`. The copy
    /// preserves reference identity; validity is tied to the process lifetime.
    /// No diagnostic rule consumes this tier in v1 — its sole consumer is
    /// hover (ADR 0103 §Tiers, "honest scoping note").
    SendableRef,
    /// Object kinds wrapping runtime-backed state whose validity is scoped.
    HandleScoped(HandleScope),
    /// Dynamic, untyped FFI results, or unclassified Object kinds. Silent.
    Unknown,
}

impl Tier {
    /// Structural rank used by [`join`](Self::join). Higher = weaker/less
    /// sendable; `Unknown` is highest so it dominates a composite.
    fn rank(&self) -> u8 {
        match self {
            Tier::Sendable => 0,
            Tier::SendableRef => 1,
            Tier::HandleScoped(_) => 2,
            Tier::Unknown => 3,
        }
    }

    /// Combine two tiers, taking the **weakest** (ADR 0103 §Tiers composition).
    ///
    /// Used for unions (a value may be any member) and — from Phase 1 — for
    /// `Value` field composition and generic `type_args`. When both operands
    /// are `HandleScoped` the more hazardous scope wins (`#process` over
    /// `#node`) so a composite carrying a process-bound handle still warns.
    #[must_use]
    pub(crate) fn join(self, other: Tier) -> Tier {
        use std::cmp::Ordering;
        match self.rank().cmp(&other.rank()) {
            Ordering::Less => other,
            Ordering::Greater => self,
            Ordering::Equal => match (&self, &other) {
                (Tier::HandleScoped(a), Tier::HandleScoped(b)) => {
                    if b.hazard_rank() > a.hazard_rank() {
                        other
                    } else {
                        self
                    }
                }
                _ => self,
            },
        }
    }
}

/// Builtin tier table (ADR 0103) — classified directly in the checker, not via
/// source annotations, because these are the canonical hazards and one of them
/// (`Pid`) breaks the naive kind→tier rule.
// Each arm documents a distinct builtin even where the resulting tier coincides.
#[allow(clippy::match_same_arms)]
fn builtin_tier(class_name: &str) -> Option<Tier> {
    let tier = match class_name {
        // Live process reference; valid across nodes.
        "Pid" => Tier::SendableRef,
        // Port dies with / is bound to its owner.
        "Port" => Tier::HandleScoped(HandleScope::Process),
        // Opaque comparison token, no owner, no hazard.
        "Reference" => Tier::Sendable,
        // Wraps a node-local ETS row.
        "Subscription" => Tier::HandleScoped(HandleScope::Node),
        // Approximation: true scope is dynamic extent; `#process` is the
        // conservative expressible bound (ADR 0103 Consequences).
        "FileHandle" => Tier::HandleScoped(HandleScope::Process),
        _ => return None,
    };
    Some(tier)
}

/// Scalar primitives that are always `Sendable` regardless of where they sit
/// in the class hierarchy. `Integer`/`Float`/`Boolean` also reach `Sendable`
/// via their `Value`-kind ancestry, but `String` (→ `Binary` → `Collection`)
/// and `Symbol` (→ `Object`) do not, so they are listed explicitly.
fn is_primitive_sendable(class_name: &str) -> bool {
    matches!(
        class_name,
        "Integer"
            | "Float"
            | "Number"
            | "String"
            | "Symbol"
            | "Boolean"
            | "Character"
            | "Nil"
            | "UndefinedObject"
            | "Binary"
            | "ByteArray"
    )
}

/// Recursion cap for structural composition — guards against Value types with
/// self-referential fields (`Value subclass: Tree` with a `Tree` field). At the
/// cap, composition contributes nothing (`Sendable`), biasing toward the
/// already-determined shallow tier rather than over-warning. The cap counts
/// from the root or from the latest recursive alias entered (ADR 0164 §4), and
/// each alias is entered once per walk, so a walk's stack is at most
/// `MAX_COMPOSE_DEPTH × (aliases reached + 1)` composition levels deep.
const MAX_COMPOSE_DEPTH: u8 = 12;

/// Derive the sendability tier of an inferred type. **The single source of
/// truth** — every boundary check calls this.
///
/// `alias_registry` (ADR 0108 follow-up) is threaded
/// through to the `Value` structural composition below so an alias-typed
/// field expands to its declared type's tier instead of falling back to
/// `Tier::Unknown` for the opaque alias name. Pass `None` when no registry
/// is available, in which case an alias-typed field falls back to
/// `Tier::Unknown` for the opaque alias name.
///
/// **Alias dependencies (BT-6367).** Expanding an alias-typed field reads the
/// alias, so every alias name expanded is recorded into `alias_deps`; the
/// caller carries that set into `referenced_aliases` (ADR 0108's hot-reload
/// re-check trigger). Without it a class whose only use of an alias is this
/// tiering is not rechecked when the alias is redefined.
#[must_use]
pub(in crate::semantic_analysis) fn tier_of_recording(
    ty: &InferredType,
    hierarchy: &ClassHierarchy,
    alias_registry: Option<&AliasRegistry>,
    alias_deps: &AliasDeps,
) -> Tier {
    TierWalk {
        hierarchy,
        alias_registry,
        alias_deps,
        aliases: Vec::new(),
        classes: HashMap::new(),
    }
    .tier_of(ty, 0)
}

/// [`tier_of_recording`] for a test that has no dependency set to carry out.
#[cfg(test)]
fn tier_of(
    ty: &InferredType,
    hierarchy: &ClassHierarchy,
    alias_registry: Option<&AliasRegistry>,
) -> Tier {
    tier_of_recording(ty, hierarchy, alias_registry, &AliasDeps::default())
}

/// One walk of [`tier_of_recording`] over everything a type reaches.
///
/// The tier is the [`Tier::join`] over every part reached, so a part that was
/// graded once has given its share: grading it again changes nothing. The walk
/// remembers what it has graded for its whole length, not only along the
/// current path; otherwise a group of types that refer to each other is graded
/// once per path through it.
struct TierWalk<'a> {
    hierarchy: &'a ClassHierarchy,
    alias_registry: Option<&'a AliasRegistry>,
    alias_deps: &'a AliasDeps,
    /// The recursive aliases whose bodies were entered.
    aliases: Vec<AliasDecl>,
    /// The `Value` classes whose fields were entered, each with the smallest
    /// depth it was entered at.
    classes: HashMap<EcoString, u8>,
}

impl TierWalk<'_> {
    // `Never` and `Meta` coincide at `Sendable` but describe distinct cases.
    #[allow(clippy::match_same_arms)]
    fn tier_of(&mut self, ty: &InferredType, depth: u8) -> Tier {
        if depth >= MAX_COMPOSE_DEPTH {
            return Tier::Sendable;
        }
        match ty {
            // Untyped FFI / Dynamic: no knowledge to grade on (ADR 0075, 0100).
            InferredType::Dynamic(_) => Tier::Unknown,
            // Uninhabited — no value ever crosses a boundary. Silent.
            InferredType::Never => Tier::Sendable,
            // An unbound type variable names no class: nothing to grade on.
            InferredType::TypeVar { .. } => Tier::Unknown,
            // Symbol singletons (`#foo`) are plain atoms.
            InferredType::Singleton { .. } => Tier::Sendable,
            // A class object is an atom-like reference (module name); free to copy.
            InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => Tier::Sendable,
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => self.tier_of_known(class_name, type_args, depth),
            // A union value may be *any* member — take the weakest so a hazardous
            // member is not masked by a sendable one. An intersection value
            // satisfies *every* member at once, so its runtime representation
            // embeds every member's hazard — one `HandleScoped` facet must pull
            // the whole type up, not be masked by a safer co-member. Same
            // weakest-wins rule.
            InferredType::Union { members, .. } | InferredType::Intersection { members, .. } => {
                members
                    .iter()
                    .map(|m| self.tier_of(m, depth + 1))
                    .reduce(Tier::join)
                    .unwrap_or(Tier::Unknown)
            }
            // A map shape (ADR 0147) is a dictionary at runtime: grade it as the
            // `Dictionary(K, V)` it behaves as, so its field values (or `Object`
            // when open) decide the tier exactly as a plain dictionary's would.
            InferredType::Shape { .. } => ty
                .dictionary_view()
                .map_or(Tier::Unknown, |view| self.tier_of(&view, depth)),
            // `A \ B` is still an `A`.
            InferredType::Negation { base, .. } => self.tier_of(base, depth),
            // A recursive alias reference (ADR 0164 §4) is graded through its
            // unfolding. Every composition here is a `join`, so the tier is the
            // join over every member the alias can reach, and each body needs
            // grading once per walk: a reference met again anywhere in the walk
            // answers `Sendable`, the identity of `join`, while the first visit's
            // tier already reaches the root. The body is graded from depth 0, so
            // `MAX_COMPOSE_DEPTH` never cuts that first visit short wherever it
            // happens; the walk stays finite because each alias is entered once.
            InferredType::AliasRef {
                name, args, decl, ..
            } => {
                if self.aliases.contains(decl) {
                    return Tier::Sendable;
                }
                let Some(aliases) = self.alias_registry else {
                    return Tier::Unknown;
                };
                // A stale declaration (§7), or arguments (phase 7): nothing to
                // grade on.
                if !args.is_empty() || aliases.decl(name).as_ref() != Some(decl) {
                    return Tier::Unknown;
                }
                self.aliases.push(decl.clone());
                self.alias_deps.insert(name.clone());
                walk_steps::step();
                let body = type_resolver::resolve_alias_body(
                    decl.info(),
                    aliases,
                    None,
                    Some(self.hierarchy),
                );
                self.tier_of(&body, 0)
            }
        }
    }

    fn tier_of_known(
        &mut self,
        class_name: &EcoString,
        type_args: &[InferredType],
        depth: u8,
    ) -> Tier {
        let name = class_name.as_str();
        // The builtin hazard table takes precedence over class kind: `Pid` is
        // Object-kind but behaves as `SendableRef`, and `Port`/`Subscription`/…
        // carry scoped handles that the coarse kind fallback would miss. Builtins
        // are non-generic, so no composition applies.
        if let Some(tier) = builtin_tier(name) {
            return tier;
        }
        if is_primitive_sendable(name) {
            return Tier::Sendable;
        }

        // Base tier from the class kind, then compose structurally. A user
        // `handleScope:` declaration classifies an otherwise-`Unknown` Object;
        // it is a no-op on Value/Actor kinds (see
        // `check_handle_scope_on_object`), which keep their structural tier — so
        // the scope is consulted only inside the `Object` arm, and an `Actor` with
        // a stray `handleScope:` stays `SendableRef`, not `HandleScoped`.
        let kind = self.hierarchy.resolve_class_kind(name);
        let mut tier = match kind {
            ClassKind::Value => Tier::Sendable,
            ClassKind::Actor => Tier::SendableRef,
            ClassKind::Object => match self.hierarchy.handle_scope(name) {
                Some(scope) => Tier::HandleScoped(HandleScope::from_symbol(scope.as_str())),
                // Unclassified Object with no declaration stays silent.
                None => Tier::Unknown,
            },
        };

        // Generic composition (ADR 0102 `type_args`): a container is as weak as its
        // weakest element — `List(Port)` (a `Collection` → `Value`) → `HandleScoped`.
        for arg in type_args {
            tier = tier.join(self.tier_of(arg, depth + 1));
        }

        if kind == ClassKind::Value && self.enters_fields_of(class_name, depth) {
            tier = tier.join(self.tier_of_fields(name, depth));
        }

        tier
    }

    /// Whether the fields of `class_name`, met at `depth`, still have to be
    /// graded. Once is not always enough because of [`MAX_COMPOSE_DEPTH`]: a
    /// class met nearer to the root than before is graded further down, so it
    /// is entered again. That makes at most `MAX_COMPOSE_DEPTH` entries per
    /// class, and the same tier as entering it every time. The fields are
    /// graded as declared, so the type arguments of the reference play no part.
    fn enters_fields_of(&mut self, class_name: &EcoString, depth: u8) -> bool {
        if self.classes.get(class_name).is_some_and(|&d| d <= depth) {
            return false;
        }
        self.classes.insert(class_name.clone(), depth);
        walk_steps::step();
        true
    }

    /// `Value` structural composition: a Value inherits the weakest tier of its
    /// declared fields — a `SendableRef` field makes it `SendableRef`, a
    /// `HandleScoped` field makes it `HandleScoped`, an untyped/`Unknown` field
    /// makes the composite `Unknown` (ADR 0103 §Tiers).
    fn tier_of_fields(&mut self, name: &str, depth: u8) -> Tier {
        let mut tier = Tier::Sendable;
        for field in self.hierarchy.all_state(name) {
            let field_tier = match self.hierarchy.inherited_field_type(name, &field) {
                // Resolve the stored `DeclaredType` through the shared
                // resolver so generic annotations keep their `type_args`:
                // `List(Port)` becomes `Known("List", [Known("Port")])`, not
                // an opaque `Known("List(Port)")`. Without this the whole
                // annotation would be treated as the class name,
                // `resolve_class_kind` would find no such class, and a
                // generic field would silently drop to `Unknown` instead of
                // composing its element tier.
                // `alias_registry` (threaded from the top-level
                // `tier_of` call) additionally expands an alias-typed field
                // to its declared type before tiering, instead of treating
                // the alias name as an unresolved nominal class.
                Some(field_ty) => {
                    let field_type = ResolutionContext::new(
                        self.alias_registry,
                        self.alias_deps,
                        Some(self.hierarchy),
                    )
                    .resolve_declared_type(
                        &field_ty,
                        &type_resolver::SubstitutionMap::new(),
                        None,
                        super::TypeStringContext::Declared,
                    );
                    self.tier_of(&field_type, depth + 1)
                }
                // An untyped field carries no static tier — treat as Unknown.
                None => Tier::Unknown,
            };
            tier = tier.join(field_tier);
        }
        tier
    }
}

/// Hover label for a value's tier, or `None` when nothing should be shown.
///
/// Hover is the sole v1 consumer of the tier lattice (ADR 0103 §Tiers). It
/// renders the meaningful tiers — `SendableRef` (Pid/Actor references) and
/// `HandleScoped(#scope)` (scoped handles, including tiers a `Value` inherited
/// structurally) — so a developer sees the send semantics truthfully. The two
/// silent tiers are deliberately not shown: `Sendable` is the unremarkable
/// default (rendering it on every `Integer` would be noise) and `Unknown`
/// means the checker has nothing to say.
/// `pub`, not `pub(crate)`: `queries::hover_provider`
/// (Language Service) reaches this from the standalone
/// `beamtalk-language-service` crate, so `pub(crate)` visibility is not
/// reachable.
#[must_use]
pub fn hover_tier_label(
    ty: &InferredType,
    hierarchy: &ClassHierarchy,
    alias_registry: Option<&AliasRegistry>,
) -> Option<String> {
    // Hover is tooling: nothing is rechecked from it, so the aliases the
    // tiering expands are not carried anywhere.
    match tier_of_recording(ty, hierarchy, alias_registry, &AliasDeps::default()) {
        Tier::SendableRef => Some("SendableRef".to_string()),
        Tier::HandleScoped(scope) => Some(format!("HandleScoped(#{})", scope.as_atom())),
        Tier::Sendable | Tier::Unknown => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn known(name: &str) -> InferredType {
        InferredType::known(EcoString::from(name))
    }

    fn hierarchy() -> ClassHierarchy {
        ClassHierarchy::with_builtins()
    }

    #[test]
    fn builtin_table_tiers() {
        let h = hierarchy();
        assert_eq!(tier_of(&known("Pid"), &h, None), Tier::SendableRef);
        assert_eq!(
            tier_of(&known("Port"), &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
        assert_eq!(tier_of(&known("Reference"), &h, None), Tier::Sendable);
        assert_eq!(
            tier_of(&known("Subscription"), &h, None),
            Tier::HandleScoped(HandleScope::Node)
        );
        assert_eq!(
            tier_of(&known("FileHandle"), &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    #[test]
    fn primitives_are_sendable() {
        let h = hierarchy();
        for p in ["Integer", "String", "Symbol", "Boolean", "Float"] {
            assert_eq!(tier_of(&known(p), &h, None), Tier::Sendable, "{p}");
        }
    }

    #[test]
    fn symbol_singleton_is_sendable() {
        let h = hierarchy();
        assert_eq!(
            tier_of(&InferredType::singleton("west"), &h, None),
            Tier::Sendable
        );
    }

    #[test]
    fn dynamic_is_unknown() {
        let h = hierarchy();
        assert_eq!(
            tier_of(
                &InferredType::Dynamic(super::super::DynamicReason::UntypedFfi),
                &h,
                None
            ),
            Tier::Unknown
        );
    }

    #[test]
    fn unclassified_object_is_unknown() {
        let h = hierarchy();
        // A bare user Object subclass with no classification is silent.
        assert_eq!(tier_of(&known("SomeRandomClass"), &h, None), Tier::Unknown);
    }

    #[test]
    fn hover_renders_meaningful_tiers() {
        let h = hierarchy();
        assert_eq!(
            hover_tier_label(&known("Pid"), &h, None).as_deref(),
            Some("SendableRef")
        );
        assert_eq!(
            hover_tier_label(&known("Port"), &h, None).as_deref(),
            Some("HandleScoped(#process)")
        );
        assert_eq!(
            hover_tier_label(&known("Subscription"), &h, None).as_deref(),
            Some("HandleScoped(#node)")
        );
        // Sendable and Unknown are the silent tiers — no hover label.
        assert_eq!(hover_tier_label(&known("Integer"), &h, None), None);
        assert_eq!(hover_tier_label(&known("SomeRandomClass"), &h, None), None);
    }

    #[test]
    fn generic_collection_composes_element_tier() {
        let h = hierarchy();
        // List(Port): List is a Collection → Value (base Sendable); the element
        // Port makes the whole collection HandleScoped(#process).
        let list_of_port = InferredType::known_with_args("List", vec![known("Port")]);
        assert_eq!(
            tier_of(&list_of_port, &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
        // List(Integer) stays Sendable.
        let list_of_int = InferredType::known_with_args("List", vec![known("Integer")]);
        assert_eq!(tier_of(&list_of_int, &h, None), Tier::Sendable);
    }

    #[test]
    fn dictionary_composes_value_tier() {
        let h = hierarchy();
        // Dictionary(String, Port) → HandleScoped via its value type arg.
        let dict =
            InferredType::known_with_args("Dictionary", vec![known("String"), known("Port")]);
        assert_eq!(
            tier_of(&dict, &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    #[test]
    fn user_handle_scope_classifies_object() {
        // A user Object subclass declaring handleScope: #process is HandleScoped.
        let tokens = crate::source_analysis::lex_with_eof(
            "typed Object subclass: PortBox native: pb\n  handleScope: #process",
        );
        let (module, _) = crate::source_analysis::parse(tokens);
        let h = ClassHierarchy::build(&module).0;
        assert_eq!(
            tier_of(&known("PortBox"), &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    #[test]
    fn actor_ignores_stray_handle_scope() {
        // A `handleScope:` on an Actor class is a no-op (advisory elsewhere);
        // the tier stays SendableRef, not HandleScoped.
        let tokens = crate::source_analysis::lex_with_eof(
            "Actor subclass: MyActor\n  handleScope: #process",
        );
        let (module, _) = crate::source_analysis::parse(tokens);
        let h = ClassHierarchy::build(&module).0;
        assert_eq!(tier_of(&known("MyActor"), &h, None), Tier::SendableRef);
    }

    #[test]
    fn intersection_takes_most_hazardous_member() {
        let h = hierarchy();
        // Pid & Port: the value embeds a process-bound handle, so the whole
        // intersection is HandleScoped(#process), not masked to SendableRef.
        let intersection = InferredType::Intersection {
            members: vec![known("Pid"), known("Port")],
            provenance: super::super::TypeProvenance::Extracted,
        };
        assert_eq!(
            tier_of(&intersection, &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    #[test]
    fn value_composition_inherits_weakest_field() {
        // A Value with a Port field inherits HandleScoped(#process).
        let tokens = crate::source_analysis::lex_with_eof(
            "typed Value subclass: Wrapper\n  field: p :: Port = nil",
        );
        let (module, _) = crate::source_analysis::parse(tokens);
        let h = ClassHierarchy::build(&module).0;
        assert_eq!(
            tier_of(&known("Wrapper"), &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    #[test]
    fn value_composition_inherits_generic_field_element_tier() {
        // A Value with a `List(Port)` field must compose to
        // HandleScoped(#process), matching the bare-`Port` field case. The
        // stored field type is the string "List(Port)"; it must parse back
        // into `Known("List", [Known("Port")])` so the element tier survives.
        let tokens = crate::source_analysis::lex_with_eof(
            "typed Value subclass: Wrapper\n  field: ports :: List(Port) = nil",
        );
        let (module, _) = crate::source_analysis::parse(tokens);
        let h = ClassHierarchy::build(&module).0;
        assert_eq!(
            tier_of(&known("Wrapper"), &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    #[test]
    fn value_composition_generic_sendable_field_stays_sendable() {
        // A `List(Integer)` field composes to Sendable — the generic parse must
        // not spuriously weaken a container of sendable elements.
        let tokens = crate::source_analysis::lex_with_eof(
            "typed Value subclass: IntBox\n  field: nums :: List(Integer) = nil",
        );
        let (module, _) = crate::source_analysis::parse(tokens);
        let h = ClassHierarchy::build(&module).0;
        assert_eq!(tier_of(&known("IntBox"), &h, None), Tier::Sendable);
    }

    #[test]
    fn value_composition_dictionary_value_field_is_handle_scoped() {
        // `Dictionary(String, Port)` field → HandleScoped(#process) via its
        // value type arg, confirming multi-arg generics survive the parse too.
        let tokens = crate::source_analysis::lex_with_eof(
            "typed Value subclass: PortMap\n  field: byName :: Dictionary(String, Port) = nil",
        );
        let (module, _) = crate::source_analysis::parse(tokens);
        let h = ClassHierarchy::build(&module).0;
        assert_eq!(
            tier_of(&known("PortMap"), &h, None),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    /// A `Value`'s alias-typed field composes the tier of the
    /// alias's *expansion* (here, `Port` → `HandleScoped(#process)`) when a
    /// registry is threaded through, instead of falling back to
    /// `Tier::Unknown` for the opaque alias name.
    #[test]
    fn value_composition_inherits_alias_typed_field_tier() {
        use crate::semantic_analysis::alias_registry::AliasRegistry;
        use crate::semantic_analysis::protocol_registry::ProtocolRegistry;

        let tokens = crate::source_analysis::lex_with_eof(
            "type PortAlias = Port\ntyped Value subclass: Wrapper\n  field: p :: PortAlias = nil",
        );
        let (module, parse_diags) = crate::source_analysis::parse(tokens);
        assert!(parse_diags.is_empty(), "parse failed: {parse_diags:?}");
        let h = ClassHierarchy::build(&module).0;
        let protocol_registry = ProtocolRegistry::new();
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(&module, &h, &protocol_registry);
        assert!(diags.is_empty(), "unexpected alias diagnostics: {diags:?}");

        assert_eq!(
            tier_of(&known("Wrapper"), &h, Some(&registry)),
            Tier::HandleScoped(HandleScope::Process)
        );
        // Without the registry, the alias name stays opaque — the
        // fallback this test guards against regressing back to.
        assert_eq!(tier_of(&known("Wrapper"), &h, None), Tier::Unknown);
    }

    /// The tier of the reference `name` under the aliases `decls`.
    fn tier_of_alias_ref(decls: &[&str], name: &str) -> Tier {
        let mut registry = AliasRegistry::new();
        for decl in decls {
            registry.register_test_alias(AliasRegistry::from_source_text(decl).expect("an alias"));
        }
        let reference = AliasRegistry::from_source_text(&format!("type Probe = {name}"))
            .expect("an annotation")
            .annotation;
        let ty = type_resolver::resolve_type_annotation_with_alias_deps_in(
            &reference,
            &std::collections::HashMap::new(),
            None,
            Some(&registry),
            None,
        )
        .0;
        assert!(matches!(ty, InferredType::AliasRef { .. }), "{ty:?}");
        tier_of(&ty, &hierarchy(), Some(&registry))
    }

    /// ADR 0164 §4: a recursive alias is graded through its unfolding, and a
    /// reference met again in the same walk is assumed sendable, so the walk
    /// ends and the tier is that of the members.
    #[test]
    fn a_recursive_alias_of_sendable_members_is_sendable() {
        assert_eq!(
            tier_of_alias_ref(&["type Tree = Nil | Integer | String | List(Tree)"], "Tree"),
            Tier::Sendable
        );
        assert_eq!(
            tier_of_alias_ref(
                &["type Doc = Nil | List(Item)", "type Item = Integer | Doc"],
                "Doc"
            ),
            Tier::Sendable
        );
    }

    /// An alias first met deep in an annotation is still graded in full, so
    /// a later, shallower visit answered from that walk hides nothing.
    #[test]
    fn a_deep_visit_does_not_hide_the_hazard_of_a_shallow_one() {
        // `Wire` first at depth 11 (ten `List`s under a union member), where
        // its `Port` member falls past the cap, then directly at depth 1.
        let deep = format!("{}Wire{}", "List(".repeat(10), ")".repeat(10));
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(
            AliasRegistry::from_source_text("type Wire = Port | List(Wire)").expect("an alias"),
        );
        let reference = AliasRegistry::from_source_text(&format!("type Probe = {deep} | Wire"))
            .expect("an annotation")
            .annotation;
        let ty = type_resolver::resolve_type_annotation_with_alias_deps_in(
            &reference,
            &std::collections::HashMap::new(),
            None,
            Some(&registry),
            None,
        )
        .0;
        assert_eq!(
            tier_of(&ty, &hierarchy(), Some(&registry)),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    /// Each alias body is walked once per top-level walk, not once per path:
    /// twenty mutually recursive aliases that each name all twenty would
    /// take some 28 million unfoldings if the walk revisited them per path.
    #[test]
    fn a_mutually_recursive_alias_group_is_walked_once_per_alias() {
        let names: Vec<String> = (1..=20).map(|i| format!("A{i}")).collect();
        let lists: Vec<String> = names.iter().map(|n| format!("List({n})")).collect();
        let decls: Vec<String> = names
            .iter()
            .enumerate()
            .map(|(i, n)| {
                let leaf = if i == names.len() - 1 {
                    "Port"
                } else {
                    "Integer"
                };
                format!("type {n} = {leaf} | {}", lists.join(" | "))
            })
            .collect();
        let decls: Vec<&str> = decls.iter().map(String::as_str).collect();
        assert_eq!(
            tier_of_alias_ref(&decls, "A1"),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    /// `Value` classes `N0`, `N1`, …, one per entry of `fields`: the types of
    /// its fields, where `Tree` is the union of all the classes. Returns the
    /// tier of `root`, graded in at most `limit` steps.
    fn tier_in_class_group(root: &str, fields: &[&[&str]], limit: usize) -> Tier {
        use std::fmt::Write as _;

        let names: Vec<String> = (0..fields.len()).map(|i| format!("N{i}")).collect();
        let mut source = format!("type Tree = {}\n", names.join(" | "));
        for (name, types) in names.iter().zip(fields) {
            writeln!(source, "typed Value subclass: {name}").unwrap();
            for (i, ty) in types.iter().enumerate() {
                writeln!(source, "  field: f{i} :: {ty}").unwrap();
            }
        }
        let (module, parse_diags) =
            crate::source_analysis::parse(crate::source_analysis::lex_with_eof(&source));
        assert!(parse_diags.is_empty(), "parse failed: {parse_diags:?}");
        let h = ClassHierarchy::build(&module).0;
        let mut registry = AliasRegistry::new();
        let diags = registry.register_module(
            &module,
            &h,
            &crate::semantic_analysis::protocol_registry::ProtocolRegistry::new(),
        );
        assert!(diags.is_empty(), "unexpected alias diagnostics: {diags:?}");
        let ty = ResolutionContext::new(Some(&registry), &AliasDeps::default(), Some(&h))
            .resolve_declared_type(
                &crate::semantic_analysis::class_hierarchy::DeclaredType::simple(root),
                &type_resolver::SubstitutionMap::new(),
                None,
                super::super::TypeStringContext::Declared,
            );
        walk_steps::within(limit, || tier_of(&ty, &h, Some(&registry)))
    }

    /// A syntax tree of `n` classes that all refer to each other through a
    /// union (Lox's `Expr`) is graded in a number of steps linear in `n`: the
    /// fields of a class are entered at most once per depth, not once per path.
    #[test]
    fn a_recursive_group_of_classes_is_graded_in_linear_steps() {
        for n in [4, 6, 40] {
            let limit = n * usize::from(MAX_COMPOSE_DEPTH);
            let mut fields: Vec<&[&str]> = vec![&["Tree", "Tree"]; n];
            assert_eq!(
                tier_in_class_group("Tree", &fields, limit),
                Tier::Sendable,
                "{n}"
            );
            // One class of the cycle holds a type that may not be sent.
            fields[n - 1] = &["Tree", "Port"];
            assert_eq!(
                tier_in_class_group("Tree", &fields, limit),
                Tier::HandleScoped(HandleScope::Process),
                "{n}"
            );
            fields[n - 1] = &["Tree", "Pid"];
            assert_eq!(
                tier_in_class_group("Tree", &fields, limit),
                Tier::SendableRef,
                "{n}"
            );
        }
    }

    /// A class first met just above the depth cap, where the cap hides its
    /// `Port`, is entered again when it is met nearer to the root.
    #[test]
    fn a_class_met_again_nearer_to_the_root_is_graded_again() {
        // `N0` reaches `N2` under nine `List`s, then as its own field; `N2`
        // holds its `Port` one class further down.
        let deep = format!("{}N2{}", "List(".repeat(9), ")".repeat(9));
        let fields: &[&[&str]] = &[&[&deep, "N2"], &["Port"], &["N1"]];
        // The three classes and `List`, each at most once per depth.
        let limit = 4 * usize::from(MAX_COMPOSE_DEPTH);
        assert_eq!(
            tier_in_class_group("N0", fields, limit),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    #[test]
    fn a_recursive_alias_with_a_hazardous_member_takes_its_tier() {
        assert_eq!(
            tier_of_alias_ref(&["type Wire = Port | List(Wire)"], "Wire"),
            Tier::HandleScoped(HandleScope::Process)
        );
    }

    /// BT-3542: this checker's kind-based fallback (the `match kind { ... }`
    /// in `tier_of_known`) necessarily re-derives the same core mapping the
    /// runtime's `beamtalk_shape_migration:field_tier/1`
    /// (`runtime/apps/beamtalk_runtime/src/beamtalk_shape_migration.erl`)
    /// already encodes for `pack/1`'s sendability walk — the two cannot
    /// literally share code across the Rust/Erlang boundary (ADR 0123
    /// commissions the runtime walk as new work, not a port of this
    /// lattice). This corpus is the single source of truth both are pinned
    /// to; the Erlang side asserts the identical cases in
    /// `beamtalk_shape_migration_tests:test_sendability_tier_conformance_matches_shared_corpus/0`.
    /// Each case's `source_fixture` is a real compiled runtime test
    /// fixture (not a fixture private to this test) — reading it here
    /// keeps the class declaration itself as the one shared source of
    /// truth, rather than a second, hand-copied Beamtalk snippet that
    /// could itself drift from what the Erlang side actually compiles.
    #[test]
    fn runtime_field_tier_kind_mapping_matches_compile_time_base_tier() {
        let repo_root = crate::source_analysis::corpus_test_support::repo_root();
        let corpus_path = repo_root
            .join("runtime/apps/beamtalk_runtime/test/fixtures/sendability_tier_conformance.json");
        let raw = std::fs::read_to_string(&corpus_path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", corpus_path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        for case in &cases {
            let class_name = case["class_name"].as_str().expect("case.class_name");
            let source_fixture = case["source_fixture"]
                .as_str()
                .expect("case.source_fixture");
            let expected_category = case["rust_tier"].as_str().expect("case.rust_tier");
            let why = case["why"].as_str().unwrap_or("");

            let fixture_path = repo_root.join(source_fixture);
            let source = std::fs::read_to_string(&fixture_path)
                .unwrap_or_else(|e| panic!("read fixture {}: {e}", fixture_path.display()));
            let tokens = crate::source_analysis::lex_with_eof(&source);
            let (module, parse_diags) = crate::source_analysis::parse(tokens);
            assert!(
                parse_diags.is_empty(),
                "fixture {source_fixture} failed to parse: {parse_diags:?}"
            );
            let hierarchy = ClassHierarchy::build(&module).0;

            let tier = tier_of(&known(class_name), &hierarchy, None);
            let actual_category = match tier {
                Tier::Sendable => "Sendable",
                Tier::SendableRef => "SendableRef",
                Tier::HandleScoped(_) => "HandleScoped",
                Tier::Unknown => "Unknown",
            };
            assert_eq!(
                actual_category, expected_category,
                "corpus mismatch for {class_name} ({why})"
            );
        }
    }

    #[test]
    fn join_takes_weakest() {
        assert_eq!(Tier::Sendable.join(Tier::SendableRef), Tier::SendableRef);
        assert_eq!(
            Tier::Sendable.join(Tier::HandleScoped(HandleScope::Process)),
            Tier::HandleScoped(HandleScope::Process)
        );
        assert_eq!(Tier::SendableRef.join(Tier::Unknown), Tier::Unknown);
        // process outranks node on a tie
        assert_eq!(
            Tier::HandleScoped(HandleScope::Node).join(Tier::HandleScoped(HandleScope::Process)),
            Tier::HandleScoped(HandleScope::Process)
        );
    }
}
