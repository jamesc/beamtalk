// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The type alias reference graph and the declaration checks on recursive
//! aliases (ADR 0164 §2, §3).
//!
//! **DDD Context:** Semantic Analysis
//!
//! The graph has an edge from alias `A` to every alias named anywhere on
//! `A`'s right-hand side. [`AliasGraph::build`] computes its strongly
//! connected components (Tarjan); an alias in a component with a cycle
//! (including a self-edge) is *recursive*, every other alias is not.
//! [`AliasGraph::check`] then runs the §3 checks over each recursive
//! component, on the right-hand sides *after* the non-recursive aliases in
//! them are expanded (`type Id(X) = X` is transparent, so
//! `type Tree(T) = T | List(Tree(Id(T)))` is checked as
//! `T | List(Tree(T))`):
//!
//! - **3a** every cycle passes through a type constructor (a generic class or
//!   protocol application, or a map-shape field);
//! - **3b** every reference to an alias of the same component gives it its
//!   full number of arguments, each a bare parameter of the referring alias;
//! - **3c** nothing of the component appears on the right of `\`, a
//!   reference of the component is not a direct operand of `&` or `\`, and
//!   the body has no `Self`.
//!
//! The expansion is never materialised: a walk carries an environment that
//! binds a non-recursive alias's parameters to the arguments of the
//! reference being expanded (each in the environment it was written in).
//! A reference to a recursive alias of *another* component is not unfolded;
//! its [`ParamSummary`] (computed when that component was checked, the
//! components arriving dependencies first) says at which positions each of
//! its parameters occurs, so an argument such as the `A` of `type A =
//! Other(A)` is judged where `Other`'s body puts it.
//!
//! A recursive component the checks accept is accepted when none of its
//! aliases has parameters (ADR 0164 phase 4b); one with parameters is still
//! rejected, with "recursive type aliases with parameters are not supported
//! yet", until phase 7 ([`ComponentReport::diagnostics`]).
//!
//! **References:** `docs/ADR/0164-recursive-and-parametric-type-aliases.md`
//! §2, §3, § Error examples; `docs/ADR/0108-named-union-type-aliases.md`
//! (the cycle error this replaces).

use std::collections::{BTreeSet, HashMap, HashSet, VecDeque};
use std::fmt::Write as _;
use std::rc::Rc;
use std::sync::Arc;

use ecow::EcoString;

use crate::ast::TypeAnnotation;
use crate::ast_walker::for_each_type_child;
use crate::semantic_analysis::alias_registry::AliasInfo;
use crate::semantic_analysis::class_hierarchy::DeclaredType;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};

/// The alias table the graph is built over: the registry's own map, or a
/// trial copy of it.
pub(crate) type AliasTable = HashMap<EcoString, Arc<AliasInfo>>;

/// How many alias references one walk may expand. Non-recursive aliases
/// form a DAG, so every walk ends without it; the bound only keeps a
/// pathological DAG (each alias naming the previous one twice) from taking
/// exponential time. A walk that runs out has not seen the whole body, so
/// its component is rejected ([`AliasProblem::TooLarge`]), never passed.
const EXPANSION_BUDGET: usize = 100_000;

/// How deeply one walk may nest alias expansions. The position and
/// regularity walks expand a non-recursive alias by recursing, once per
/// alias of a chain, so the budget (a count of steps, not of levels) does
/// not keep a very long chain from overflowing the stack. A walk that
/// reaches this depth fails closed like one that runs out of budget
/// ([`AliasProblem::TooLarge`]).
const EXPANSION_DEPTH_LIMIT: usize = 256;

/// One strongly connected component of the alias reference graph.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AliasComponent {
    /// The component's aliases, sorted.
    pub members: Vec<EcoString>,
    /// Whether the component has a cycle: more than one member, or a member
    /// that names itself.
    pub recursive: bool,
}

/// The alias reference graph's components, dependencies first.
#[derive(Debug, Clone)]
pub(crate) struct AliasGraph {
    components: Vec<AliasComponent>,
    edges: HashMap<EcoString, Vec<EcoString>>,
}

impl AliasGraph {
    /// The components of `aliases` reachable from `roots` (every alias when
    /// `None`), in an order where a component comes after every component it
    /// refers to. With `record`, every alias the walk reaches and every name
    /// it checks against the table is recorded as consulted, so deciding
    /// whether an alias is recursive depends on its whole reference closure
    /// (ADR 0164 §7).
    pub(crate) fn build(aliases: &AliasTable, roots: Option<Vec<EcoString>>, record: bool) -> Self {
        let mut roots = roots.unwrap_or_else(|| aliases.keys().cloned().collect());
        roots.sort();
        let mut tarjan = Tarjan {
            aliases,
            record,
            index: HashMap::new(),
            low: HashMap::new(),
            stack: Vec::new(),
            on_stack: HashSet::new(),
            next: 0,
            edges: HashMap::new(),
            components: Vec::new(),
        };
        for root in roots {
            if aliases.contains_key(&root) && !tarjan.index.contains_key(&root) {
                tarjan.connect(&root);
            }
        }
        Self {
            components: tarjan.components,
            edges: tarjan.edges,
        }
    }

    /// The components, dependencies first.
    #[cfg(test)]
    pub(crate) fn components(&self) -> &[AliasComponent] {
        &self.components
    }

    /// Every alias the graph reached: the reference closure of its roots,
    /// sorted.
    pub(crate) fn closure(&self) -> Vec<EcoString> {
        let mut names: Vec<EcoString> = self.edges.keys().cloned().collect();
        names.sort();
        names
    }

    /// Whether `name` is in a recursive component of this graph.
    pub(crate) fn is_recursive(&self, name: &str) -> bool {
        self.components
            .iter()
            .any(|c| c.recursive && c.members.iter().any(|m| m == name))
    }

    /// The §3 checks over every recursive component, dependencies first.
    pub(crate) fn check(&self, aliases: &AliasTable) -> Vec<ComponentReport> {
        let recursive: HashSet<EcoString> = self
            .components
            .iter()
            .filter(|c| c.recursive)
            .flat_map(|c| c.members.iter().cloned())
            .collect();
        if recursive.is_empty() {
            return Vec::new();
        }
        // Every alias a walk can read is in the graph: a component's walk
        // only follows references, and the graph holds their whole closure.
        let bodies: HashMap<EcoString, DeclaredType> = self
            .edges
            .keys()
            .filter_map(|name| {
                let info = aliases.get(name)?;
                Some((name.clone(), DeclaredType::from(&info.annotation)))
            })
            .collect();
        let mut summaries: HashMap<EcoString, ParamSummary> = HashMap::new();
        let mut unsummarised: HashSet<EcoString> = HashSet::new();
        let mut reports = Vec::new();
        for component in self.components.iter().filter(|c| c.recursive) {
            let members: HashSet<EcoString> = component.members.iter().cloned().collect();
            let ctx = CheckContext {
                aliases,
                bodies: &bodies,
                recursive: &recursive,
                component: &members,
                unsummarised: &unsummarised,
            };
            let summarised = summarise_component(&ctx, &component.members, &mut summaries);
            let checked = if summarised {
                check_component(&ctx, &component.members, &summaries)
            } else {
                None
            };
            let problems = checked.unwrap_or_else(|| {
                vec![AliasProblem::TooLarge {
                    alias: component.members[0].clone(),
                }]
            });
            if !summarised {
                unsummarised.extend(component.members.iter().cloned());
            }
            reports.push(ComponentReport {
                members: component.members.clone(),
                cycle: self.naming_cycle(&component.members),
                problems,
            });
        }
        reports
    }

    /// A shortest cycle of the reference graph through the component's
    /// smallest member, first and last element equal.
    fn naming_cycle(&self, members: &[EcoString]) -> Vec<EcoString> {
        let in_component: HashSet<&EcoString> = members.iter().collect();
        let start = &members[0];
        shortest_cycle(start, |n| {
            self.edges
                .get(n)
                .into_iter()
                .flatten()
                .filter(|m| in_component.contains(m))
                .cloned()
                .collect()
        })
        .unwrap_or_else(|| vec![start.clone(), start.clone()])
    }
}

/// Tarjan's strongly-connected-components walk over the alias table.
struct Tarjan<'a> {
    aliases: &'a AliasTable,
    record: bool,
    index: HashMap<EcoString, usize>,
    low: HashMap<EcoString, usize>,
    stack: Vec<EcoString>,
    on_stack: HashSet<EcoString>,
    next: usize,
    edges: HashMap<EcoString, Vec<EcoString>>,
    components: Vec<AliasComponent>,
}

impl Tarjan<'_> {
    /// Visits `root` and its descendants. Iterative, with an explicit frame
    /// stack, so a very long alias chain cannot overflow the thread stack.
    fn connect(&mut self, root: &EcoString) {
        let mut frames = vec![self.enter(root)];
        while let Some(frame) = frames.last_mut() {
            if let Some(succ) = frame.successors.get(frame.next_child).cloned() {
                frame.next_child += 1;
                let name = frame.name.clone();
                if !self.index.contains_key(&succ) {
                    let child = self.enter(&succ);
                    frames.push(child);
                } else if self.on_stack.contains(&succ) {
                    let low = self.low[&name].min(self.index[&succ]);
                    self.low.insert(name, low);
                }
                continue;
            }
            let Some(done) = frames.pop() else { break };
            self.finish(&done);
            if let Some(parent) = frames.last() {
                let low = self.low[&parent.name].min(self.low[&done.name]);
                self.low.insert(parent.name.clone(), low);
            }
        }
    }

    /// Numbers `name`, pushes it on the component stack and collects its
    /// distinct successors.
    fn enter(&mut self, name: &EcoString) -> VisitFrame {
        if self.record {
            crate::semantic_analysis::consulted::record_name(name);
        }
        self.index.insert(name.clone(), self.next);
        self.low.insert(name.clone(), self.next);
        self.next += 1;
        self.stack.push(name.clone());
        self.on_stack.insert(name.clone());

        let mut successors = Vec::new();
        if let Some(info) = self.aliases.get(name) {
            collect_alias_references(&info.annotation, self.aliases, &mut successors, self.record);
        }
        let mut seen = HashSet::new();
        successors.retain(|s| seen.insert(s.clone()));
        self.edges.insert(name.clone(), successors.clone());
        VisitFrame {
            name: name.clone(),
            successors,
            next_child: 0,
        }
    }

    /// Closes `frame`'s component when it is the component's root.
    fn finish(&mut self, frame: &VisitFrame) {
        let name = &frame.name;
        if self.low[name] == self.index[name] {
            let mut members = Vec::new();
            while let Some(member) = self.stack.pop() {
                self.on_stack.remove(&member);
                let done = member == *name;
                members.push(member);
                if done {
                    break;
                }
            }
            members.sort();
            let recursive = members.len() > 1 || frame.successors.contains(name);
            self.components.push(AliasComponent { members, recursive });
        }
    }
}

/// One pending visit in [`Tarjan::connect`]'s explicit stack.
struct VisitFrame {
    name: EcoString,
    successors: Vec<EcoString>,
    next_child: usize,
}

/// Collects the names, among `ann`'s referenced identifiers, that are
/// registered alias names in `aliases`: the graph edges out of the alias
/// whose right-hand side is `ann`. A name that is not an alias is a nominal
/// class reference, not an edge. With `record`, every name checked is
/// recorded as consulted: whether it is an alias decides the edge.
fn collect_alias_references(
    ann: &TypeAnnotation,
    aliases: &AliasTable,
    out: &mut Vec<EcoString>,
    record: bool,
) {
    let named = match ann {
        TypeAnnotation::Simple(id) => Some(id),
        TypeAnnotation::Generic { base, .. } => Some(base),
        _ => None,
    };
    if let Some(id) = named {
        if record {
            crate::semantic_analysis::consulted::record_name(&id.name);
        }
        if aliases.contains_key(&id.name) {
            out.push(id.name.clone());
        }
    }
    for_each_type_child(ann, &mut |child| {
        collect_alias_references(child, aliases, out, record);
    });
}

/// A shortest path from `start` back to itself over `successors`, as a
/// chain whose first and last elements are `start`. Successors are tried in
/// the order given, so the result is deterministic.
fn shortest_cycle(
    start: &EcoString,
    successors: impl Fn(&EcoString) -> Vec<EcoString>,
) -> Option<Vec<EcoString>> {
    let mut parent: HashMap<EcoString, EcoString> = HashMap::new();
    let mut queue: VecDeque<EcoString> = VecDeque::new();
    queue.push_back(start.clone());
    while let Some(node) = queue.pop_front() {
        for succ in successors(&node) {
            if succ == *start {
                let mut path = vec![node.clone()];
                while path.last() != Some(start) {
                    let prev = parent[path.last().expect("path is never empty")].clone();
                    path.push(prev);
                }
                path.reverse();
                path.push(start.clone());
                return Some(path);
            }
            if !parent.contains_key(&succ) {
                parent.insert(succ.clone(), node.clone());
                queue.push_back(succ);
            }
        }
    }
    None
}

/// Which set operator a reference sits under, outside any constructor.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum SetOperator {
    /// An operand of `&`.
    Intersection,
    /// The left operand of `\`.
    Difference,
}

impl SetOperator {
    fn symbol(self) -> &'static str {
        match self {
            Self::Intersection => "&",
            Self::Difference => "\\",
        }
    }
}

/// Where in a right-hand side an occurrence sits, as far as §3 cares.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct Position {
    /// Inside a type constructor (a generic class application's argument or
    /// a map-shape field's value).
    guarded: bool,
    /// The first set operator on the path that was met outside any
    /// constructor.
    set_operator: Option<SetOperator>,
    /// Anywhere on the right of a `\`.
    excluded: bool,
}

impl Position {
    const TOP: Self = Self {
        guarded: false,
        set_operator: None,
        excluded: false,
    };

    fn guarded(self) -> Self {
        Self {
            guarded: true,
            ..self
        }
    }

    fn operand_of(self, op: SetOperator) -> Self {
        if self.guarded || self.set_operator.is_some() {
            self
        } else {
            Self {
                set_operator: Some(op),
                ..self
            }
        }
    }

    fn excluded(self) -> Self {
        Self {
            excluded: true,
            ..self
        }
    }

    /// The position of something at `inner` inside something at `self`.
    fn then(self, inner: Self) -> Self {
        Self {
            guarded: self.guarded || inner.guarded,
            set_operator: self.set_operator.or(if self.guarded {
                None
            } else {
                inner.set_operator
            }),
            excluded: self.excluded || inner.excluded,
        }
    }
}

/// For each parameter of a recursive alias, every [`Position`] at which it
/// occurs in the alias's body once that body is unfolded as far as it goes.
type ParamSummary = Vec<BTreeSet<Position>>;

/// What the §3 walks read.
struct CheckContext<'a> {
    aliases: &'a AliasTable,
    bodies: &'a HashMap<EcoString, DeclaredType>,
    recursive: &'a HashSet<EcoString>,
    component: &'a HashSet<EcoString>,
    /// Members of earlier components whose summaries never finished
    /// ([`AliasProblem::TooLarge`]): reading one is as good as running out
    /// of budget, since the summary may miss positions.
    unsummarised: &'a HashSet<EcoString>,
}

/// A non-recursive alias being expanded: its parameters bound to the
/// arguments of the reference, which are read in `env`, the environment they
/// were written in. `None` is the root: the body of the alias under check.
struct Frame<'a> {
    params: &'a [EcoString],
    args: &'a [DeclaredType],
    env: Env<'a>,
}

type Env<'a> = Option<Rc<Frame<'a>>>;

/// What a name means where it is written.
enum Meaning<'a> {
    /// A parameter of an alias being expanded, bound to this argument
    /// (`None`: no argument was given, so `Dynamic`).
    Bound(Option<(&'a DeclaredType, Env<'a>)>),
    /// The `index`th parameter of the alias under check.
    RootParam(usize),
    /// Anything else: an alias, a class or a protocol name.
    Name,
}

fn meaning<'a>(name: &EcoString, env: &Env<'a>, root_params: &[EcoString]) -> Meaning<'a> {
    match env {
        Some(frame) => match frame.params.iter().position(|p| p == name) {
            Some(i) => Meaning::Bound(frame.args.get(i).map(|arg| (arg, frame.env.clone()))),
            None => Meaning::Name,
        },
        None => root_params
            .iter()
            .position(|p| p == name)
            .map_or(Meaning::Name, Meaning::RootParam),
    }
}

/// What the position walk saw.
#[derive(Debug)]
enum Event {
    /// A parameter of the alias under check.
    Param { index: usize, at: Position },
    /// A reference to an alias of the component under check, reached
    /// through the non-recursive and other-component aliases in `via`.
    Member {
        target: EcoString,
        at: Position,
        via: Vec<EcoString>,
    },
    /// `Self` or `Self class`.
    SelfType,
}

/// The position walk: every parameter occurrence, reference to a component
/// member, and `Self` in a body, each with its [`Position`].
struct PositionWalk<'a, 'c> {
    ctx: &'c CheckContext<'a>,
    summaries: &'c HashMap<EcoString, ParamSummary>,
    root_params: &'a [EcoString],
    budget: usize,
    depth: usize,
    exhausted: bool,
    via: Vec<EcoString>,
    events: Vec<Event>,
}

impl<'a> PositionWalk<'a, '_> {
    fn walk(&mut self, ty: &'a DeclaredType, env: &Env<'a>, at: Position) {
        match ty {
            DeclaredType::Simple(name) => match meaning(name, env, self.root_params) {
                Meaning::Bound(Some((arg, arg_env))) => self.walk(arg, &arg_env, at),
                Meaning::Bound(None) => {}
                Meaning::RootParam(index) => self.events.push(Event::Param { index, at }),
                Meaning::Name => self.reference(name, &[], env, at),
            },
            DeclaredType::Generic { base, parameters } => {
                if let Meaning::Name = meaning(base, env, self.root_params) {
                    self.reference(base, parameters, env, at);
                } else {
                    // A parameter given arguments (`F(T)`, reported by the
                    // parameter checks): read as a constructor.
                    for p in parameters {
                        self.walk(p, env, at.guarded());
                    }
                }
            }
            DeclaredType::Union(members) => {
                for m in members {
                    self.walk(m, env, at);
                }
            }
            DeclaredType::Intersection { left, right } => {
                let at = at.operand_of(SetOperator::Intersection);
                self.walk(left, env, at);
                self.walk(right, env, at);
            }
            DeclaredType::Difference { base, excluded } => {
                self.walk(base, env, at.operand_of(SetOperator::Difference));
                self.walk(excluded, env, at.excluded());
            }
            DeclaredType::Shape { fields, .. } => {
                for f in fields {
                    self.walk(&f.value, env, at.guarded());
                }
            }
            DeclaredType::SelfType | DeclaredType::SelfClass | DeclaredType::SelfApplied(_) => {
                self.events.push(Event::SelfType);
            }
            DeclaredType::Singleton(_) | DeclaredType::ClassOf(_) => {}
        }
    }

    fn reference(
        &mut self,
        name: &'a EcoString,
        args: &'a [DeclaredType],
        env: &Env<'a>,
        at: Position,
    ) {
        if self.budget == 0 {
            self.exhausted = true;
            return;
        }
        self.budget -= 1;
        let Some(info) = self.ctx.aliases.get(name) else {
            // A class or protocol: a type constructor.
            for arg in args {
                self.walk(arg, env, at.guarded());
            }
            return;
        };
        let is_member = self.ctx.component.contains(name);
        if is_member || self.ctx.recursive.contains(name) {
            if is_member {
                self.events.push(Event::Member {
                    target: name.clone(),
                    at,
                    via: self.via.clone(),
                });
            } else {
                self.via.push(name.clone());
            }
            // Only a reference with arguments reads the summary.
            if !args.is_empty() && self.ctx.unsummarised.contains(name) {
                self.exhausted = true;
                return;
            }
            // Each argument is wherever the alias's body puts the parameter
            // it is bound to; an argument for no parameter is dropped.
            let summary = self.summaries.get(name);
            for (i, arg) in args.iter().enumerate() {
                let positions: Vec<Position> = summary
                    .and_then(|s| s.get(i))
                    .map(|set| set.iter().copied().collect())
                    .unwrap_or_default();
                for inner in positions {
                    self.walk(arg, env, at.then(inner));
                }
            }
            if !is_member {
                self.via.pop();
            }
            return;
        }
        // A non-recursive alias: expanded in place.
        let Some(body) = self.ctx.bodies.get(name) else {
            return;
        };
        if self.depth >= EXPANSION_DEPTH_LIMIT {
            self.exhausted = true;
            return;
        }
        let frame = Rc::new(Frame {
            params: &info.params,
            args,
            env: env.clone(),
        });
        self.depth += 1;
        self.via.push(name.clone());
        self.walk(body, &Some(frame), at);
        self.via.pop();
        self.depth -= 1;
    }
}

/// Runs the position walk over `member`'s body; `None` when it ran out of
/// budget before seeing all of it.
fn position_events(
    ctx: &CheckContext<'_>,
    member: &EcoString,
    summaries: &HashMap<EcoString, ParamSummary>,
) -> Option<Vec<Event>> {
    let (Some(info), Some(body)) = (ctx.aliases.get(member), ctx.bodies.get(member)) else {
        return Some(Vec::new());
    };
    let mut walk = PositionWalk {
        ctx,
        summaries,
        root_params: &info.params,
        budget: EXPANSION_BUDGET,
        depth: 0,
        exhausted: false,
        via: Vec::new(),
        events: Vec::new(),
    };
    walk.walk(body, &None, Position::TOP);
    (!walk.exhausted).then_some(walk.events)
}

/// Computes the [`ParamSummary`] of every member of a component, as the
/// least fixpoint over the members' bodies (a member's summary depends on
/// the summaries of the members it refers to). Every summary it reads of
/// another component is already final. `false` when a walk ran out of
/// budget, so the summaries are incomplete.
fn summarise_component(
    ctx: &CheckContext<'_>,
    members: &[EcoString],
    summaries: &mut HashMap<EcoString, ParamSummary>,
) -> bool {
    for member in members {
        let arity = ctx.aliases.get(member).map_or(0, |i| i.params.len());
        summaries.insert(member.clone(), vec![BTreeSet::new(); arity]);
    }
    loop {
        let mut found: Vec<(EcoString, usize, Position)> = Vec::new();
        for member in members {
            let Some(events) = position_events(ctx, member, summaries) else {
                return false;
            };
            for event in events {
                if let Event::Param { index, at } = event {
                    found.push((member.clone(), index, at));
                }
            }
        }
        let mut changed = false;
        for (member, index, at) in found {
            if let Some(set) = summaries.get_mut(&member).and_then(|s| s.get_mut(index)) {
                changed |= set.insert(at);
            }
        }
        if !changed {
            return true;
        }
    }
}

/// A reason a recursive alias's right-hand side breaks ADR 0164 §3.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AliasProblem {
    /// 3a: a cycle with no type constructor on it. `cycle` starts and ends
    /// with the same alias; `via` lists the aliases expanded along it, which
    /// do not guard.
    Unguarded {
        cycle: Vec<EcoString>,
        via: Vec<EcoString>,
    },
    /// 3b: in `alias`'s body, `reference` to `target` (of the same
    /// component) gives the wrong number of arguments.
    WrongArity {
        alias: EcoString,
        reference: DeclaredType,
        target: EcoString,
        expected: usize,
    },
    /// 3b: in `alias`'s body, `reference` gives `argument`, which is not a
    /// bare parameter of `alias`.
    NotBare {
        alias: EcoString,
        reference: DeclaredType,
        argument: DeclaredType,
    },
    /// 3c: `alias`'s body has an alias of its component on the right of `\`.
    Excluded { alias: EcoString },
    /// 3c: `alias`'s body uses `target`, of its component, as a direct
    /// operand of `&` or `\`.
    SetOperand {
        alias: EcoString,
        target: EcoString,
        operator: SetOperator,
    },
    /// 3c: `alias`'s body has `Self`.
    SelfType { alias: EcoString },
    /// Expanding the aliases the component's bodies use took more than
    /// [`EXPANSION_BUDGET`] steps, or nested more than
    /// [`EXPANSION_DEPTH_LIMIT`] aliases deep, so the checks could not see
    /// all of it.
    /// `alias` is the component's smallest member.
    TooLarge { alias: EcoString },
}

/// The §3 verdict on one recursive component.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ComponentReport {
    /// The component's aliases, sorted.
    pub members: Vec<EcoString>,
    /// A cycle of the reference graph through the smallest member, first
    /// and last element equal, for the message.
    pub cycle: Vec<EcoString>,
    /// What §3 rejects; empty when the component passes.
    pub problems: Vec<AliasProblem>,
}

/// One error about a recursive component.
#[derive(Debug, Clone)]
pub(crate) struct ComponentDiagnostic {
    /// The alias at whose declaration the error is reported: its span lies in
    /// that alias's file.
    pub(crate) reported_at: EcoString,
    /// The one alias the error is about: `None` for a cycle (guarded or not),
    /// which names several. A [`AliasProblem::TooLarge`] is about the whole
    /// component too, but carries its smallest member.
    pub(crate) about: Option<EcoString>,
    pub(crate) diagnostic: Diagnostic,
}

impl ComponentReport {
    /// The errors to report for the component: one per problem. When §3
    /// accepts it, nothing, unless an alias of the component has parameters:
    /// then the one error saying recursive aliases with parameters are not
    /// supported yet (ADR 0164 phase 7 lifts it).
    pub(crate) fn diagnostics(&self, aliases: &AliasTable) -> Vec<Diagnostic> {
        self.attributed_diagnostics(aliases)
            .into_iter()
            .map(|reported| reported.diagnostic)
            .collect()
    }

    /// [`Self::diagnostics`], each with the alias it is reported at and the
    /// one it is about.
    pub(crate) fn attributed_diagnostics(&self, aliases: &AliasTable) -> Vec<ComponentDiagnostic> {
        let span_of = |name: &EcoString| aliases.get(name).map(|i| i.span).unwrap_or_default();
        if self.problems.is_empty() {
            let parametric = self
                .members
                .iter()
                .any(|m| aliases.get(m).is_some_and(|i| !i.params.is_empty()));
            if !parametric {
                return Vec::new();
            }
            return vec![ComponentDiagnostic {
                reported_at: self.cycle[0].clone(),
                about: None,
                diagnostic: Diagnostic::error(
                    format!(
                        "type alias cycle: {}: recursive type aliases with parameters are not \
                         supported yet",
                        chain(&self.cycle)
                    ),
                    span_of(&self.cycle[0]),
                )
                .with_hint(
                    "Break the cycle, or drop the type parameters: a recursive alias without \
                     parameters is supported",
                )
                .with_category(DiagnosticCategory::Type),
            }];
        }
        self.problems
            .iter()
            .map(|problem| {
                let alias = problem_alias(problem);
                let about = match problem {
                    AliasProblem::Unguarded { .. } => None,
                    _ => Some(alias.clone()),
                };
                ComponentDiagnostic {
                    reported_at: alias.clone(),
                    about,
                    diagnostic: problem_diagnostic(problem, aliases, span_of(alias)),
                }
            })
            .collect()
    }

    /// A key that changes whenever the component or what is reported about
    /// it changes: its members, then each message.
    pub(crate) fn key(&self, diagnostics: &[Diagnostic]) -> Vec<EcoString> {
        let mut key = self.members.clone();
        key.extend(diagnostics.iter().map(|d| d.message.clone()));
        key
    }
}

fn problem_alias(problem: &AliasProblem) -> &EcoString {
    match problem {
        AliasProblem::Unguarded { cycle, .. } => &cycle[0],
        AliasProblem::WrongArity { alias, .. }
        | AliasProblem::NotBare { alias, .. }
        | AliasProblem::Excluded { alias }
        | AliasProblem::SetOperand { alias, .. }
        | AliasProblem::SelfType { alias }
        | AliasProblem::TooLarge { alias } => alias,
    }
}

fn chain(cycle: &[EcoString]) -> String {
    cycle
        .iter()
        .map(|n| format!("`{n}`"))
        .collect::<Vec<_>>()
        .join(" \u{2192} ")
}

fn code_list(names: &[EcoString]) -> String {
    let quoted: Vec<String> = names.iter().map(|n| format!("`{n}`")).collect();
    match quoted.as_slice() {
        [] => String::new(),
        [one] => one.clone(),
        [init @ .., last] => format!("{} and {last}", init.join(", ")),
    }
}

/// `target` applied to `arity` of `alias`'s parameters, in order and
/// repeated as needed: a regular reference to suggest. `None` when `alias`
/// has no parameters to pass.
fn suggested_reference(
    target: &EcoString,
    arity: usize,
    alias_params: &[EcoString],
) -> Option<String> {
    if arity == 0 {
        return Some(target.to_string());
    }
    if alias_params.is_empty() {
        return None;
    }
    let args: Vec<&str> = (0..arity)
        .map(|i| alias_params[i % alias_params.len()].as_str())
        .collect();
    Some(format!("{target}({})", args.join(", ")))
}

/// The message for a 3b problem; `None` for any other.
fn regularity_message(problem: &AliasProblem, aliases: &AliasTable) -> Option<String> {
    let params_of = |name: &EcoString| -> Vec<EcoString> {
        aliases
            .get(name)
            .map(|i| i.params.clone())
            .unwrap_or_default()
    };
    match problem {
        AliasProblem::WrongArity {
            alias: _,
            reference,
            target,
            expected: 0,
        } => Some(format!(
            "recursive reference `{reference}` takes no arguments: `{target}`"
        )),
        AliasProblem::WrongArity {
            alias,
            reference,
            target,
            expected,
        } => {
            let each = if *expected == 1 {
                "1 argument, a parameter".to_string()
            } else {
                format!("{expected} arguments, each a parameter")
            };
            Some(
                match suggested_reference(target, *expected, &params_of(alias)) {
                    Some(suggestion) => format!(
                        "recursive reference `{reference}` needs {each} of `{alias}` written \
                     bare: `{suggestion}`"
                    ),
                    None => format!(
                        "recursive reference `{reference}` needs {each} of `{alias}` written \
                     bare, and `{alias}` has no type parameters"
                    ),
                },
            )
        }
        AliasProblem::NotBare {
            alias,
            reference,
            argument,
        } => {
            let mut message = format!(
                "recursive reference `{reference}`: each argument must be a parameter of \
                 `{alias}`, written bare (`{argument}` is not)"
            );
            let arity = match reference {
                DeclaredType::Generic { parameters, .. } => parameters.len(),
                _ => 0,
            };
            if let Some(base) = reference.base_name()
                && let Some(suggestion) = suggested_reference(base, arity, &params_of(alias))
            {
                let _ = write!(message, "; for example `{suggestion}`");
            }
            Some(message)
        }
        _ => None,
    }
}

fn problem_diagnostic(
    problem: &AliasProblem,
    aliases: &AliasTable,
    span: crate::source_analysis::Span,
) -> Diagnostic {
    let (message, hint) = match problem {
        AliasProblem::Unguarded { cycle, via } => {
            let mut message = format!(
                "type alias cycle: {} is not guarded by a type constructor",
                chain(cycle)
            );
            if !via.is_empty() {
                let verdict = if via.len() == 1 {
                    "is an alias, so it does not guard"
                } else {
                    "are aliases, so they do not guard"
                };
                let _ = write!(message, " ({} {verdict})", code_list(via));
            }
            let target = cycle.get(1).unwrap_or(&cycle[0]);
            (
                message,
                Some(format!(
                    "put the recursive reference inside a generic type, e.g. `List({target})`"
                )),
            )
        }
        AliasProblem::WrongArity { .. } | AliasProblem::NotBare { .. } => (
            regularity_message(problem, aliases).unwrap_or_default(),
            None,
        ),
        AliasProblem::Excluded { alias } => (
            format!("a recursive alias cannot appear on the right of `\\` (in `{alias}`)"),
            None,
        ),
        AliasProblem::SetOperand {
            alias,
            target,
            operator,
        } => {
            let op = operator.symbol();
            let message = if alias == target {
                format!(
                    "`{alias}` is used directly as an operand of `{op}` in its own definition; \
                     put it inside a generic type"
                )
            } else {
                format!(
                    "`{target}` is used directly as an operand of `{op}` in the definition of \
                     `{alias}`, which is in its recursive group; put it inside a generic type"
                )
            };
            (message, None)
        }
        AliasProblem::SelfType { alias } => (
            format!("`Self` cannot be used in the recursive type alias `{alias}`"),
            None,
        ),
        AliasProblem::TooLarge { alias } => (
            format!(
                "recursive type alias `{alias}` is too large to check: expanding the aliases \
                 it uses takes more than {EXPANSION_BUDGET} steps or nests more than \
                 {EXPANSION_DEPTH_LIMIT} aliases deep"
            ),
            Some(
                "simplify the non-recursive aliases it refers to, for example by naming a \
                 repeated part once or shortening a long chain of aliases"
                    .to_string(),
            ),
        ),
    };
    let diagnostic = Diagnostic::error(message, span).with_category(DiagnosticCategory::Type);
    match hint {
        Some(hint) => diagnostic.with_hint(hint),
        None => diagnostic,
    }
}

/// The §3 checks over one recursive component, its summaries computed;
/// `None` when a walk ran out of budget.
fn check_component(
    ctx: &CheckContext<'_>,
    members: &[EcoString],
    summaries: &HashMap<EcoString, ParamSummary>,
) -> Option<Vec<AliasProblem>> {
    // Unguarded edges, each with the aliases expanded along it.
    let mut unguarded: HashMap<EcoString, Vec<(EcoString, Vec<EcoString>)>> = HashMap::new();
    let mut operator_problems = Vec::new();
    let mut regularity_problems = Vec::new();
    for member in members {
        let mut seen_self = false;
        for event in position_events(ctx, member, summaries)? {
            match event {
                Event::Param { .. } => {}
                Event::SelfType => {
                    if !seen_self {
                        seen_self = true;
                        operator_problems.push(AliasProblem::SelfType {
                            alias: member.clone(),
                        });
                    }
                }
                Event::Member { target, at, via } => {
                    if !at.guarded {
                        let edges = unguarded.entry(member.clone()).or_default();
                        if !edges.iter().any(|(t, _)| *t == target) {
                            edges.push((target.clone(), via));
                        }
                    }
                    let problem = if at.excluded {
                        Some(AliasProblem::Excluded {
                            alias: member.clone(),
                        })
                    } else if let (false, Some(operator)) = (at.guarded, at.set_operator) {
                        Some(AliasProblem::SetOperand {
                            alias: member.clone(),
                            target,
                            operator,
                        })
                    } else {
                        None
                    };
                    if let Some(problem) = problem
                        && !operator_problems.contains(&problem)
                    {
                        operator_problems.push(problem);
                    }
                }
            }
        }
        regularity_problems.extend(regularity(ctx, member)?);
    }

    let mut problems = Vec::new();
    if let Some(cycle) = members.iter().find_map(|m| {
        shortest_cycle(m, |n| {
            unguarded
                .get(n)
                .into_iter()
                .flatten()
                .map(|(t, _)| t.clone())
                .collect()
        })
    }) {
        let mut via: Vec<EcoString> = Vec::new();
        for pair in cycle.windows(2) {
            if let Some((_, edge_via)) = unguarded
                .get(&pair[0])
                .and_then(|edges| edges.iter().find(|(t, _)| *t == pair[1]))
            {
                for name in edge_via {
                    if !via.contains(name) {
                        via.push(name.clone());
                    }
                }
            }
        }
        problems.push(AliasProblem::Unguarded { cycle, via });
    }
    problems.extend(regularity_problems);
    problems.extend(operator_problems);
    Some(problems)
}

/// 3b over `member`'s body: every reference to a member of the component,
/// after non-recursive aliases are expanded, gives the target its full
/// number of arguments, each a bare parameter of `member`. `None` when the
/// walk ran out of budget.
fn regularity(ctx: &CheckContext<'_>, member: &EcoString) -> Option<Vec<AliasProblem>> {
    let (Some(info), Some(body)) = (ctx.aliases.get(member), ctx.bodies.get(member)) else {
        return Some(Vec::new());
    };
    let mut walk = RegularityWalk {
        ctx,
        alias: member,
        root_params: &info.params,
        budget: EXPANSION_BUDGET,
        depth: 0,
        exhausted: false,
        problems: Vec::new(),
    };
    walk.walk(body, &None);
    (!walk.exhausted).then_some(walk.problems)
}

struct RegularityWalk<'a, 'c> {
    ctx: &'c CheckContext<'a>,
    alias: &'c EcoString,
    root_params: &'a [EcoString],
    budget: usize,
    depth: usize,
    exhausted: bool,
    problems: Vec<AliasProblem>,
}

impl<'a> RegularityWalk<'a, '_> {
    fn walk(&mut self, ty: &'a DeclaredType, env: &Env<'a>) {
        match ty {
            DeclaredType::Simple(name) => match meaning(name, env, self.root_params) {
                Meaning::Bound(Some((arg, arg_env))) => self.walk(arg, &arg_env),
                Meaning::Bound(None) | Meaning::RootParam(_) => {}
                Meaning::Name => self.reference(ty, name, &[], env),
            },
            DeclaredType::Generic { base, parameters } => {
                if let Meaning::Name = meaning(base, env, self.root_params) {
                    self.reference(ty, base, parameters, env);
                } else {
                    for p in parameters {
                        self.walk(p, env);
                    }
                }
            }
            DeclaredType::Union(members) => {
                for m in members {
                    self.walk(m, env);
                }
            }
            DeclaredType::Intersection { left, right } => {
                self.walk(left, env);
                self.walk(right, env);
            }
            DeclaredType::Difference { base, excluded } => {
                self.walk(base, env);
                self.walk(excluded, env);
            }
            DeclaredType::Shape { fields, .. } => {
                for f in fields {
                    self.walk(&f.value, env);
                }
            }
            DeclaredType::SelfType
            | DeclaredType::SelfClass
            | DeclaredType::SelfApplied(_)
            | DeclaredType::Singleton(_)
            | DeclaredType::ClassOf(_) => {}
        }
    }

    fn reference(
        &mut self,
        written: &'a DeclaredType,
        name: &'a EcoString,
        args: &'a [DeclaredType],
        env: &Env<'a>,
    ) {
        if self.budget == 0 {
            self.exhausted = true;
            return;
        }
        self.budget -= 1;
        let Some(info) = self.ctx.aliases.get(name) else {
            for arg in args {
                self.walk(arg, env);
            }
            return;
        };
        if self.ctx.component.contains(name) {
            let expected = info.params.len();
            if args.len() != expected {
                self.problems.push(AliasProblem::WrongArity {
                    alias: self.alias.clone(),
                    reference: written.clone(),
                    target: name.clone(),
                    expected,
                });
            } else if let Some(argument) = args.iter().find(|arg| !self.is_bare(arg, env)) {
                self.problems.push(AliasProblem::NotBare {
                    alias: self.alias.clone(),
                    reference: written.clone(),
                    argument: argument.clone(),
                });
            }
            return;
        }
        if self.ctx.recursive.contains(name) {
            // Another component's alias: not unfolded, but each argument is
            // part of this body.
            for arg in args {
                self.walk(arg, env);
            }
            return;
        }
        let Some(body) = self.ctx.bodies.get(name) else {
            return;
        };
        if self.depth >= EXPANSION_DEPTH_LIMIT {
            self.exhausted = true;
            return;
        }
        let frame = Rc::new(Frame {
            params: &info.params,
            args,
            env: env.clone(),
        });
        self.depth += 1;
        self.walk(body, &Some(frame));
        self.depth -= 1;
    }

    /// Whether `ty`, read in `env`, expands to a bare parameter of the alias
    /// under check.
    fn is_bare(&mut self, ty: &'a DeclaredType, env: &Env<'a>) -> bool {
        if self.budget == 0 {
            self.exhausted = true;
            return false;
        }
        self.budget -= 1;
        let (name, args): (&'a EcoString, &'a [DeclaredType]) = match ty {
            DeclaredType::Simple(name) => (name, &[]),
            DeclaredType::Generic { base, parameters } => (base, parameters),
            _ => return false,
        };
        match meaning(name, env, self.root_params) {
            Meaning::Bound(Some((arg, arg_env))) if args.is_empty() => self.is_bare(arg, &arg_env),
            Meaning::RootParam(_) => args.is_empty(),
            Meaning::Bound(_) => false,
            Meaning::Name => {
                let Some(info) = self.ctx.aliases.get(name) else {
                    return false;
                };
                if self.ctx.recursive.contains(name) {
                    return false;
                }
                let Some(body) = self.ctx.bodies.get(name) else {
                    return false;
                };
                if self.depth >= EXPANSION_DEPTH_LIMIT {
                    self.exhausted = true;
                    return false;
                }
                let frame = Rc::new(Frame {
                    params: &info.params,
                    args,
                    env: env.clone(),
                });
                self.depth += 1;
                let bare = self.is_bare(body, &Some(frame));
                self.depth -= 1;
                bare
            }
        }
    }
}

/// The §3 reports for every recursive component among `aliases`.
#[cfg(test)]
pub(crate) fn check_alias_infos(aliases: &[AliasInfo]) -> (AliasGraph, Vec<ComponentReport>) {
    let table: AliasTable = aliases
        .iter()
        .map(|a| (a.name.clone(), Arc::new(a.clone())))
        .collect();
    let graph = AliasGraph::build(&table, None, false);
    let reports = graph.check(&table);
    (graph, reports)
}

/// The keys (see [`ComponentReport::key`]) of every recursive component of
/// `aliases`, sorted. The incremental build digests these: alias seeding
/// reports them in every file, so a file depends on what is reported about
/// the package's recursive aliases (BT-4791).
#[must_use]
pub fn alias_component_keys(aliases: &[AliasInfo]) -> Vec<Vec<EcoString>> {
    let table: AliasTable = aliases
        .iter()
        .map(|a| (a.name.clone(), Arc::new(a.clone())))
        .collect();
    let graph = AliasGraph::build(&table, None, false);
    let mut keys: Vec<Vec<EcoString>> = graph
        .check(&table)
        .iter()
        .map(|report| report.key(&report.diagnostics(&table)))
        .collect();
    keys.sort();
    keys.dedup();
    keys
}
