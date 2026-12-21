// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Pre-codegen semantic facts computed in a single AST pass.
//!
//! **DDD Context:** Compilation — Semantic Analysis
//!
//! [`SemanticFacts`] is a side-car produced before code generation begins.
//! Codegen consumes it via hash-map lookup instead of re-deriving facts
//! inline at every call site.

use crate::ast::{Block, BlockId, Expression, ExpressionStatement, MessageSelector, Module};
use crate::ast_walker::for_each_child;
use crate::semantic_analysis::block_facts::{BlockMutationAnalysis, analyze_block};
use crate::source_analysis::Span;
use std::collections::{HashMap, HashSet};

/// Re-export `BlockMutationAnalysis` as `BlockProfile` for use in this module.
pub type BlockProfile = BlockMutationAnalysis;

/// Dispatch classification for a [`Expression::MessageSend`] node.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DispatchKind {
    /// Synchronous call to `self` (`self method`).
    ///
    /// No consumer names this variant. Its reader is the `_ => false` arm of
    /// `beamtalk-codegen`'s `tier2_value_calls.rs` classification: a
    /// `self`-receiver send is never `Unknown`, so it never reaches that
    /// match's selector-based fallback and is never treated as control flow,
    /// even when its selector is `ifTrue:` or `on:do:`. Folding it into
    /// [`Self::Unknown`] would change that.
    SelfSend,
    /// Fire-and-forget cast to `self` (`self method!`). Read the same way as
    /// [`Self::SelfSend`]: only through the `_ => false` arm in codegen.
    ActorCast,
    /// State-threading control flow selector (`whileTrue:`, `do:`, `collect:`, etc.).
    ControlFlow,
    /// Classification could not be determined without class hierarchy.
    Unknown,
}

/// Pre-computed facts for a single class definition.
///
/// Populated by [`compute_semantic_facts`] and stored in [`SemanticFacts::class_facts`].
/// Turns O(n) method scans in codegen into O(1) hash-map lookups.
#[derive(Debug, Clone, Default)]
pub struct ClassFacts {
    /// Whether the class has any selector-based `@primitive` instance method.
    ///
    /// A method is "primitive" when its body is a single quoted `@primitive` expression
    /// (e.g. `@primitive "show:"`).  Unquoted structural intrinsics are excluded.
    pub has_primitive_instance_methods: bool,
    /// Instance methods indexed by selector name → index into `class.methods`.
    pub instance_methods_by_selector: HashMap<String, usize>,
    /// Class methods indexed by selector name → index into `class.class_methods`.
    pub class_methods_by_selector: HashMap<String, usize>,
}

impl ClassFacts {
    #[cfg(test)]
    /// Returns `true` if the class has an instance method with the given selector.
    pub fn has_instance_method(&self, selector: &str) -> bool {
        self.instance_methods_by_selector.contains_key(selector)
    }

    /// Returns `true` if the class has a class method with the given selector.
    pub fn has_class_method(&self, selector: &str) -> bool {
        self.class_methods_by_selector.contains_key(selector)
    }

    /// Returns the index of the instance method with the given selector into `class.methods`.
    pub fn instance_method_index(&self, selector: &str) -> Option<usize> {
        self.instance_methods_by_selector.get(selector).copied()
    }

    /// Returns the index of the class method with the given selector into `class.class_methods`.
    pub fn class_method_index(&self, selector: &str) -> Option<usize> {
        self.class_methods_by_selector.get(selector).copied()
    }
}

/// Pre-computed semantic facts for a module, produced before code generation.
///
/// Built by [`compute_semantic_facts`] and consumed by [`CoreErlangGenerator`] via
/// lookup instead of inline re-derivation.
#[derive(Debug, Clone, Default)]
pub struct SemanticFacts {
    /// Block mutation/capture profile for every [`Block`] node, keyed by node
    /// identity ([`BlockId`]). A span key would alias a desugared block with
    /// its user's block: both carry the user span for diagnostics (BT-4122).
    pub block_profiles: HashMap<BlockId, BlockProfile>,
    /// Dispatch classification for every [`Expression::MessageSend`] node, keyed by message span.
    pub dispatch_kinds: HashMap<Span, DispatchKind>,
    /// Per-class method index, keyed by class name.
    pub class_facts: HashMap<String, ClassFacts>,
    /// Set of method (or legacy block) spans whose body contains a `^` inside a block.
    ///
    /// Populated by [`compute_semantic_facts`]. Codegen uses this for O(1) NLR detection
    /// instead of re-walking the AST at every call site.
    pub methods_with_block_nlr: HashSet<Span>,
    /// `true` once [`compute_semantic_facts`] has finished populating this struct.
    ///
    /// When `false` (e.g. `SemanticFacts::default()` in unit tests that construct
    /// [`CoreErlangGenerator`] directly), lookup methods fall back to local AST analysis
    /// rather than silently returning incorrect defaults.
    is_populated: bool,
}

impl SemanticFacts {
    /// Returns the block profile for the given node, or `None` if not found
    /// (a block built after [`compute_semantic_facts`] ran, e.g. a desugared
    /// fold: the caller analyzes it on the fly).
    pub fn block_profile(&self, id: BlockId) -> Option<&BlockProfile> {
        self.block_profiles.get(&id)
    }

    /// Returns the pre-computed facts for the class with the given name, or `None`.
    pub fn class_facts(&self, class_name: &str) -> Option<&ClassFacts> {
        self.class_facts.get(class_name)
    }

    /// Returns the dispatch kind for the given span, or `DispatchKind::Unknown`.
    pub fn dispatch_kind(&self, span: &Span) -> DispatchKind {
        self.dispatch_kinds
            .get(span)
            .copied()
            .unwrap_or(DispatchKind::Unknown)
    }

    /// Returns `true` if the method or block identified by `span` contains a `^` inside a block.
    pub fn has_block_nlr(&self, span: &Span) -> bool {
        self.methods_with_block_nlr.contains(span)
    }

    /// Returns `true` if the method contains `^` inside a block, with a fallback for when
    /// semantic facts have not been populated.
    ///
    /// When [`is_populated`] is `false` (e.g. in unit tests that construct
    /// [`CoreErlangGenerator`] directly via `new`), the pre-computed set is empty and
    /// `has_block_nlr` would silently return `false` for all methods, causing the NLR wrapper
    /// to be skipped. This method mirrors the `control_flow_has_mutations` pattern: if facts
    /// are not yet computed, fall back to an inline AST walk over `body_stmts`.
    pub fn has_block_nlr_or_walk(&self, span: &Span, body_stmts: &[ExpressionStatement]) -> bool {
        if self.is_populated {
            self.methods_with_block_nlr.contains(span)
        } else {
            body_has_block_nlr(body_stmts)
        }
    }
}

/// Whether a method body holds a non-local return: a `^` inside a block, or
/// inside a `match:` arm (arms compile to case arms that need the NLR catch).
/// The one recognizer codegen's NLR wrapper (`methods_with_block_nlr`) asks.
#[must_use]
pub fn body_has_block_nlr(body: &[ExpressionStatement]) -> bool {
    body.iter()
        .any(|stmt| expr_has_block_nlr(&stmt.expression, false))
}

/// Returns `true` if `expr` (or any sub-expression) contains a `^` (Return) inside a block.
///
/// `inside_block` is `true` when the caller is already within a block body. A `^` at method
/// level is a normal early return handled elsewhere; only `^` *inside* a block is an NLR.
fn expr_has_block_nlr(expr: &Expression, inside_block: bool) -> bool {
    match expr {
        Expression::Return { value, .. } => inside_block || expr_has_block_nlr(value, inside_block),
        Expression::Block(block) => block_has_nlr(block),
        Expression::Match { value, arms, .. } => {
            expr_has_block_nlr(value, inside_block)
                || arms.iter().any(|arm| {
                    arm.guard
                        .as_ref()
                        .is_some_and(|g| expr_has_block_nlr(g, inside_block))
                        // Force `inside_block = true`: match arm bodies compile
                        // to Core Erlang `case` arms, which (like block closures)
                        // cannot return directly — `^` needs the NLR throw/catch.
                        || expr_has_block_nlr(&arm.body, true)
                })
        }
        // Every other variant only fans out to its child expressions.
        _ => {
            let mut found = false;
            for_each_child(expr, &mut |child| {
                found = found || expr_has_block_nlr(child, inside_block);
            });
            found
        }
    }
}

/// Returns `true` if the block body contains a `^` (Return) expression anywhere inside it,
/// nested blocks included: running the block may end the enclosing method (or REPL eval).
/// The one recognizer codegen's loop-mode selection (BT-4523) and call bracketing (BT-4524)
/// ask, besides [`body_has_block_nlr`].
#[must_use]
pub fn block_has_nlr(block: &Block) -> bool {
    block
        .body
        .iter()
        .any(|s| expr_has_block_nlr(&s.expression, true))
}

#[cfg(any(test, feature = "test"))]
thread_local! {
    /// Test-only instrumentation: counts calls to
    /// [`compute_semantic_facts`]. Used by a codegen test to verify that a driver
    /// threading an `AnalysisResult` into codegen via `generate_analysed_module`
    /// doesn't trigger a second pass. `#[cfg(any(test, feature = "test"))]` —
    /// compiled out of plain release/production builds (ADR 0117
    /// Decision step 5): the `feature = "test"` half exists because the
    /// codegen test that reads this lives in the standalone
    /// `beamtalk-codegen` crate, whose own tests need it to see this
    /// (`#[cfg(test)]` alone only applies to this crate's own `--cfg test`
    /// build).
    ///
    /// Thread-local, not a shared global counter — see
    /// `type_checker::CHECK_MODULE_CALL_COUNT`'s doc for why a global counter's
    /// absolute value would be meaningless under `cargo test`'s concurrency.
    pub static COMPUTE_SEMANTIC_FACTS_CALL_COUNT: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

/// Compute semantic facts for all nodes in a module.
///
/// Performs a single top-level pass over the AST:
/// - Populates `block_profiles` by calling [`analyze_block`] for every [`Block`] node.
/// - Populates `dispatch_kinds` for every [`Expression::MessageSend`] node.
/// - Populates `methods_with_block_nlr` for methods whose body contains `^` inside a block.
pub fn compute_semantic_facts(module: &Module) -> SemanticFacts {
    // Test-only instrumentation — see `COMPUTE_SEMANTIC_FACTS_CALL_COUNT`'s doc.
    #[cfg(any(test, feature = "test"))]
    COMPUTE_SEMANTIC_FACTS_CALL_COUNT.with(|c| c.set(c.get() + 1));

    let mut facts = SemanticFacts::default();

    // Process module-level expressions
    for stmt in &module.expressions {
        // Detect expression-based method blocks — top-level `methodName := [:param | body]`
        // assignments in a script/workspace module, which the gen_server dispatch compiles
        // as the module's methods (a live mode, not dead code; see gen_server/dispatch.rs).
        // The block body is treated as method-level (inside_block=false): a ^ directly in the
        // block is a normal early return, not an NLR — only ^ inside a *nested* block is NLR.
        if let Expression::Assignment { value, .. } = &stmt.expression
            && let Expression::Block(block) = value.as_ref()
            && body_has_block_nlr(&block.body)
        {
            facts.methods_with_block_nlr.insert(block.span);
        }
        collect_expression_facts(&stmt.expression, &mut facts);
    }

    // Compute per-class method index facts
    for class in &module.classes {
        let mut cf = ClassFacts::default();
        for (i, method) in class.methods.iter().enumerate() {
            cf.instance_methods_by_selector
                .insert(method.selector.name().to_string(), i);
            if method.body.len() == 1
                && matches!(
                    &method.body[0].expression,
                    Expression::Primitive {
                        is_quoted: true,
                        ..
                    }
                )
            {
                cf.has_primitive_instance_methods = true;
            }
        }
        for (i, method) in class.class_methods.iter().enumerate() {
            cf.class_methods_by_selector
                .insert(method.selector.name().to_string(), i);
        }
        facts.class_facts.insert(class.name.name.to_string(), cf);
    }

    // Process every method: inline instance, inline class-side, then standalone
    // (Tonel-style) definitions.
    for (_, _, method) in module.methods_with_owner() {
        // Detect block NLR: ^ inside a block requires the NLR throw/catch mechanism.
        if body_has_block_nlr(&method.body) {
            facts.methods_with_block_nlr.insert(method.span);
        }

        for stmt in &method.body {
            collect_expression_facts(&stmt.expression, &mut facts);
        }
    }

    facts.is_populated = true;
    facts
}

/// Collect per-node facts (block profiles, dispatch kinds) from an expression
/// tree. The traversal is the shared [`crate::ast_walker::walk_expression`]; only
/// `Block` and `MessageSend` nodes carry facts.
fn collect_expression_facts(expr: &Expression, facts: &mut SemanticFacts) {
    crate::ast_walker::walk_expression(expr, &mut |e| match e {
        Expression::Block(block) => {
            facts.block_profiles.insert(block.id, analyze_block(block));
        }
        Expression::MessageSend {
            receiver,
            selector,
            is_cast,
            span,
            ..
        } => {
            facts
                .dispatch_kinds
                .insert(*span, classify_dispatch(receiver, selector, *is_cast));
        }
        _ => {}
    });
}

/// Classify a message send based on static AST information.
fn classify_dispatch(
    receiver: &Expression,
    selector: &MessageSelector,
    is_cast: bool,
) -> DispatchKind {
    // Self-send classification
    if receiver.is_self() {
        return if is_cast {
            DispatchKind::ActorCast
        } else {
            DispatchKind::SelfSend
        };
    }

    // Control flow classification
    let is_control_flow = match selector {
        // BT-6640: an ordinary send (`MessageSelector::is_ordinary_send`) to a
        // receiver that can never be a Block is no control flow.
        MessageSelector::Keyword(parts) => {
            let sel: String = parts.iter().map(|p| p.keyword.as_str()).collect();
            !selector.is_ordinary_send()
                && crate::state_threading_selectors::is_state_threading_keyword_selector(
                    sel.as_str(),
                )
        }
        // BT-4603: a unary loop on a parameterless literal block is the
        // keyword loop once normalised (`ast::normalize`); any other unary
        // `whileTrue`/`whileFalse`/`repeat` is an ordinary send to `Block`.
        MessageSelector::Unary(_) | MessageSelector::Binary(_) => false,
    };

    if is_control_flow {
        return DispatchKind::ControlFlow;
    }

    DispatchKind::Unknown
}

/// Whether `expr` touches the method's state: a synchronous `self` send or a
/// `self.field := …` write, seen through parentheses and into non-closure
/// sub-expressions.
///
/// The one reader is the local-threading validator (`touches_state` in
/// `validators/local_threading/walker.rs`). ADR 0118 decision 7 planned a
/// per-expression fact map for the code generator's gates to read; ADR 0156
/// removed the state threading those gates served, and the gates that remain
/// ask about local variables, value-type fields and loop carriers, which no
/// state-effect flag answers (see ADR 0118's "Outcome of decision 7"). So this
/// is a function, not a stored fact.
///
/// A `Block` argument at a message-send position that
/// [`crate::state_threading_selectors::is_state_threading_keyword_selector`]
/// does not recognize as an inline (state-threading) block argument is a
/// **closure boundary**: a self-send or field write inside a real closure does
/// not make the closure's *call site* state-effecting. A cast (`self bump!`)
/// is not an effect: it returns no new state to thread.
///
/// **Not the same question as
/// [`crate::state_threading_selectors::state_threaded_block_arg_indices`].**
/// That table answers which block-argument *position* has its outer-local
/// reassignments packed into the `StateAcc` map, a per-position question
/// (`detect:ifNone:`'s `ifNone:` handler is excluded from it). The closure
/// boundary here is per-selector: is the block compiled as inline code in the
/// same activation, or as a real `fun`. For `detect:ifNone:` codegen compiles
/// the handler as a branch arm once any mutation is detected, so a self-send
/// there does thread. Do not consult the arg-index table per position here.
#[must_use]
pub fn expr_touches_state(expr: &Expression) -> bool {
    match expr {
        Expression::Block(block) => block_touches_state(block),

        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            is_cast,
            ..
        } => {
            if (!is_cast && receiver.is_self()) || expr_touches_state(receiver) {
                return true;
            }
            let inline_block_arg = !selector.is_ordinary_send()
                && crate::state_threading_selectors::is_state_threading_keyword_selector(
                    selector.name().as_str(),
                );
            arguments.iter().any(|arg| match arg {
                Expression::Block(block) => inline_block_arg && block_touches_state(block),
                other => expr_touches_state(other),
            })
        }

        Expression::Assignment { target, value, .. } => {
            if expr_touches_state(value) {
                return true;
            }
            match target.as_ref() {
                Expression::FieldAccess { receiver, .. } => receiver.is_self(),
                other => expr_touches_state(other),
            }
        }

        Expression::Cascade {
            receiver, messages, ..
        } => {
            // The parser folds a cascade's FIRST message into `receiver` as a
            // whole `MessageSend` (so a self-send there is already captured by
            // the recursion); every cascaded message shares that same
            // underlying receiver (mirrors `block_analyzer`'s handling).
            let cascade_receiver = match receiver.as_ref() {
                Expression::MessageSend {
                    receiver: inner, ..
                } => inner.as_ref(),
                other => other,
            };
            expr_touches_state(receiver)
                || cascade_receiver.is_self()
                || messages
                    .iter()
                    .any(|msg| msg.arguments.iter().any(expr_touches_state))
        }

        // Every other variant (a leaf carries no effect) unions its children's.
        _ => {
            let mut touches = false;
            for_each_child(expr, &mut |child| {
                touches = touches || expr_touches_state(child);
            });
            touches
        }
    }
}

fn block_touches_state(block: &Block) -> bool {
    block
        .body
        .iter()
        .any(|stmt| expr_touches_state(&stmt.expression))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{
        Block, CascadeMessage, ClassDefinition, Expression, ExpressionStatement, Identifier,
        KeywordPart, Literal, MethodDefinition, Module, StandaloneMethodDefinition,
    };
    use crate::source_analysis::Span;

    use crate::test_helpers::test_support::test_span as ts;

    fn lit(n: i64) -> Expression {
        Expression::Literal(Literal::Integer(n), ts())
    }

    use crate::test_helpers::test_support::ident_expr as ident;

    fn ret(val: Expression) -> Expression {
        Expression::Return {
            value: Box::new(val),
            span: ts(),
        }
    }

    use crate::test_helpers::test_support::bare;

    fn empty_block(span: Span) -> Block {
        Block::new(vec![], vec![], span)
    }

    fn block_with(body: Vec<ExpressionStatement>, span: Span) -> Block {
        Block::new(vec![], body, span)
    }

    // ---------------------------------------------------------------
    // classify_dispatch — private function
    // ---------------------------------------------------------------

    #[test]
    fn classify_self_send() {
        let sel = MessageSelector::Unary("increment".into());
        assert_eq!(
            classify_dispatch(&ident("self"), &sel, false),
            DispatchKind::SelfSend
        );
    }

    #[test]
    fn classify_actor_cast() {
        let sel = MessageSelector::Unary("increment".into());
        assert_eq!(
            classify_dispatch(&ident("self"), &sel, true),
            DispatchKind::ActorCast
        );
    }

    #[test]
    fn classify_control_flow_keyword() {
        let sel = MessageSelector::Keyword(vec![KeywordPart::new("timesRepeat:", ts())]);
        assert_eq!(
            classify_dispatch(&lit(5), &sel, false),
            DispatchKind::ControlFlow
        );
    }

    /// BT-4603: a unary loop that reaches dispatch classification is never a
    /// loop: a literal parameterless receiver is the keyword loop once
    /// normalised, and anything else is an ordinary send to `Block`.
    #[test]
    fn a_unary_loop_send_is_not_control_flow() {
        for name in ["whileTrue", "whileFalse", "repeat"] {
            let sel = MessageSelector::Unary(name.into());
            assert_eq!(
                classify_dispatch(&ident("cond"), &sel, false),
                DispatchKind::Unknown,
                "{name}"
            );
        }
        // The canonical loop is.
        let sel = MessageSelector::Keyword(vec![KeywordPart::new("whileTrue:", ts())]);
        let block_expr = Expression::Block(empty_block(ts()));
        assert_eq!(
            classify_dispatch(&block_expr, &sel, false),
            DispatchKind::ControlFlow
        );
    }

    #[test]
    fn classify_unknown_non_self_receiver() {
        let sel = MessageSelector::Unary("size".into());
        assert_eq!(
            classify_dispatch(&ident("other"), &sel, false),
            DispatchKind::Unknown
        );
    }

    #[test]
    fn classify_binary_selector_is_unknown() {
        let sel = MessageSelector::Binary("+".into());
        assert_eq!(
            classify_dispatch(&lit(1), &sel, false),
            DispatchKind::Unknown
        );
    }

    // ---------------------------------------------------------------
    // expr_has_block_nlr — private recursive function
    // ---------------------------------------------------------------

    #[test]
    fn nlr_literal_leaf_is_false() {
        assert!(!expr_has_block_nlr(&lit(42), false));
        assert!(!expr_has_block_nlr(&lit(42), true));
    }

    #[test]
    fn nlr_return_at_method_level_is_false() {
        // ^ at top level (inside_block=false) is a normal early return, not NLR
        assert!(!expr_has_block_nlr(&ret(lit(1)), false));
    }

    #[test]
    fn nlr_return_inside_block_is_true() {
        let block_expr = Expression::Block(block_with(vec![bare(ret(lit(1)))], ts()));
        assert!(expr_has_block_nlr(&block_expr, false));
    }

    #[test]
    fn nlr_block_without_return_is_false() {
        let block_expr = Expression::Block(block_with(vec![bare(lit(42))], ts()));
        assert!(!expr_has_block_nlr(&block_expr, false));
    }

    #[test]
    fn nlr_return_in_message_arg_block() {
        // receiver with: [^1]  → NLR in block arg
        let arg_block = Expression::Block(block_with(vec![bare(ret(lit(1)))], ts()));
        let send = Expression::MessageSend {
            receiver: Box::new(ident("x")),
            selector: MessageSelector::Keyword(vec![KeywordPart::new("with:", ts())]),
            arguments: vec![arg_block],
            is_cast: false,
            span: ts(),
        };
        assert!(expr_has_block_nlr(&send, false));
    }

    #[test]
    fn nlr_message_send_without_return_is_false() {
        let send = Expression::MessageSend {
            receiver: Box::new(ident("x")),
            selector: MessageSelector::Unary("size".into()),
            arguments: vec![],
            is_cast: false,
            span: ts(),
        };
        assert!(!expr_has_block_nlr(&send, false));
    }

    #[test]
    fn nlr_nested_block_with_return_is_true() {
        // Outer block body: [inner block containing ^1]
        let inner = Expression::Block(block_with(vec![bare(ret(lit(1)))], ts()));
        let outer = Expression::Block(block_with(vec![bare(inner)], ts()));
        assert!(expr_has_block_nlr(&outer, false));
    }

    // ---------------------------------------------------------------
    // block_has_nlr — private function
    // ---------------------------------------------------------------

    #[test]
    fn block_has_nlr_true_when_body_has_return() {
        let b = block_with(vec![bare(ret(lit(0)))], ts());
        assert!(block_has_nlr(&b));
    }

    #[test]
    fn block_has_nlr_false_when_no_return() {
        let b = block_with(vec![bare(lit(0))], ts());
        assert!(!block_has_nlr(&b));
    }

    // ---------------------------------------------------------------
    // ClassFacts helper methods
    // ---------------------------------------------------------------

    fn make_class_facts() -> ClassFacts {
        let mut cf = ClassFacts::default();
        cf.instance_methods_by_selector
            .insert("getValue".to_string(), 0);
        cf.instance_methods_by_selector
            .insert("setValue:".to_string(), 1);
        cf.class_methods_by_selector.insert("new".to_string(), 0);
        cf
    }

    #[test]
    fn class_facts_has_instance_method_found() {
        let cf = make_class_facts();
        assert!(cf.has_instance_method("getValue"));
    }

    #[test]
    fn class_facts_has_instance_method_not_found() {
        let cf = make_class_facts();
        assert!(!cf.has_instance_method("missing"));
    }

    #[test]
    fn class_facts_has_class_method_found() {
        let cf = make_class_facts();
        assert!(cf.has_class_method("new"));
    }

    #[test]
    fn class_facts_has_class_method_not_found() {
        let cf = make_class_facts();
        assert!(!cf.has_class_method("missing"));
    }

    #[test]
    fn class_facts_instance_method_index_found() {
        let cf = make_class_facts();
        assert_eq!(cf.instance_method_index("getValue"), Some(0));
        assert_eq!(cf.instance_method_index("setValue:"), Some(1));
    }

    #[test]
    fn class_facts_instance_method_index_not_found() {
        let cf = make_class_facts();
        assert_eq!(cf.instance_method_index("missing"), None);
    }

    #[test]
    fn class_facts_class_method_index_found() {
        let cf = make_class_facts();
        assert_eq!(cf.class_method_index("new"), Some(0));
    }

    #[test]
    fn class_facts_class_method_index_not_found() {
        let cf = make_class_facts();
        assert_eq!(cf.class_method_index("missing"), None);
    }

    // ---------------------------------------------------------------
    // SemanticFacts default/accessor methods
    // ---------------------------------------------------------------

    #[test]
    fn semantic_facts_default_dispatch_kind_is_unknown() {
        let facts = SemanticFacts::default();
        assert_eq!(
            facts.dispatch_kind(&Span::new(0, 10)),
            DispatchKind::Unknown
        );
    }

    #[test]
    fn semantic_facts_default_block_profile_is_none() {
        let facts = SemanticFacts::default();
        let id = empty_block(Span::new(0, 10)).id;
        assert!(facts.block_profile(id).is_none());
    }

    #[test]
    fn semantic_facts_default_has_block_nlr_is_false() {
        let facts = SemanticFacts::default();
        assert!(!facts.has_block_nlr(&Span::new(0, 10)));
    }

    #[test]
    fn semantic_facts_default_class_facts_is_none() {
        let facts = SemanticFacts::default();
        assert!(facts.class_facts("MissingClass").is_none());
    }

    // ---------------------------------------------------------------
    // SemanticFacts::has_block_nlr_or_walk — is_populated fallback
    // ---------------------------------------------------------------

    #[test]
    fn has_block_nlr_or_walk_unpopulated_detects_nlr_via_ast_walk() {
        // is_populated=false (default): falls back to expr_has_block_nlr walk
        let facts = SemanticFacts::default();
        let body = vec![bare(Expression::Block(block_with(
            vec![bare(ret(lit(1)))],
            ts(),
        )))];
        assert!(facts.has_block_nlr_or_walk(&Span::new(0, 100), &body));
    }

    #[test]
    fn has_block_nlr_or_walk_unpopulated_no_nlr_returns_false() {
        let facts = SemanticFacts::default();
        let body = vec![bare(lit(42))];
        assert!(!facts.has_block_nlr_or_walk(&Span::new(0, 100), &body));
    }

    #[test]
    fn has_block_nlr_or_walk_populated_uses_set_not_walk() {
        // Populate facts via compute_semantic_facts with a method that has block NLR
        let method_span = Span::new(100, 200);
        let method = MethodDefinition::new(
            MessageSelector::Unary("test".into()),
            vec![],
            vec![bare(Expression::Block(block_with(
                vec![bare(ret(lit(42)))],
                ts(),
            )))],
            method_span,
        );
        let class = ClassDefinition::new(
            Identifier::new("MyClass", ts()),
            Identifier::new("Object", ts()),
            vec![],
            vec![method],
            ts(),
        );
        let facts = compute_semantic_facts(&Module::with_classes(vec![class], ts()));

        // Populated: method_span is in methods_with_block_nlr → true
        assert!(facts.has_block_nlr_or_walk(&method_span, &[]));
        // Populated: other span is NOT in set → false, even if body_stmts contain NLR
        let nlr_body = vec![bare(Expression::Block(block_with(
            vec![bare(ret(lit(1)))],
            ts(),
        )))];
        assert!(!facts.has_block_nlr_or_walk(&Span::new(999, 999), &nlr_body));
    }

    // ---------------------------------------------------------------
    // compute_semantic_facts — integration
    // ---------------------------------------------------------------

    #[test]
    fn compute_facts_empty_module_produces_empty_facts() {
        let facts = compute_semantic_facts(&Module::new(vec![], ts()));
        assert!(facts.block_profiles.is_empty());
        assert!(facts.dispatch_kinds.is_empty());
        assert!(facts.class_facts.is_empty());
        assert!(facts.methods_with_block_nlr.is_empty());
    }

    #[test]
    fn compute_facts_block_in_module_expr_populates_block_profiles() {
        let block_span = Span::new(5, 20);
        let b = block_with(vec![bare(lit(1))], block_span);
        let id = b.id;
        let module = Module::new(vec![bare(Expression::Block(b))], ts());
        let facts = compute_semantic_facts(&module);
        assert!(facts.block_profiles.contains_key(&id));
    }

    #[test]
    fn block_profiles_are_keyed_by_node_identity_not_span() {
        // BT-4122: a desugared fold reuses its user block's span. The two
        // nodes must not alias in the profile cache: the synthetic node
        // misses and is analyzed on the fly.
        let span = Span::new(5, 20);
        let user = block_with(vec![bare(lit(1))], span);
        let user_id = user.id;
        let module = Module::new(vec![bare(Expression::Block(user))], ts());
        let facts = compute_semantic_facts(&module);
        assert!(facts.block_profile(user_id).is_some());
        let synthetic = block_with(vec![bare(lit(2))], span);
        assert_ne!(synthetic.id, user_id);
        assert!(facts.block_profile(synthetic.id).is_none());
        // A clone keeps its source's id: identical content, identical profile.
        let module_block = match &module.expressions[0].expression {
            Expression::Block(b) => b.clone(),
            _ => unreachable!(),
        };
        assert_eq!(module_block.id, user_id);
        assert!(facts.block_profile(module_block.id).is_some());
    }

    #[test]
    fn compute_facts_self_send_classified_as_self_send() {
        let msg_span = Span::new(10, 20);
        let send = Expression::MessageSend {
            receiver: Box::new(ident("self")),
            selector: MessageSelector::Unary("increment".into()),
            arguments: vec![],
            is_cast: false,
            span: msg_span,
        };
        let facts = compute_semantic_facts(&Module::new(vec![bare(send)], ts()));
        assert_eq!(facts.dispatch_kind(&msg_span), DispatchKind::SelfSend);
    }

    #[test]
    fn compute_facts_control_flow_keyword_classified_as_control_flow() {
        let msg_span = Span::new(10, 30);
        let send = Expression::MessageSend {
            receiver: Box::new(lit(3)),
            selector: MessageSelector::Keyword(vec![KeywordPart::new("timesRepeat:", ts())]),
            arguments: vec![Expression::Block(empty_block(ts()))],
            is_cast: false,
            span: msg_span,
        };
        let facts = compute_semantic_facts(&Module::new(vec![bare(send)], ts()));
        assert_eq!(facts.dispatch_kind(&msg_span), DispatchKind::ControlFlow);
    }

    #[test]
    fn compute_facts_instance_methods_indexed_in_class_facts() {
        let method = MethodDefinition::new(
            MessageSelector::Unary("getValue".into()),
            vec![],
            vec![bare(lit(0))],
            ts(),
        );
        let class = ClassDefinition::new(
            Identifier::new("Counter", ts()),
            Identifier::new("Object", ts()),
            vec![],
            vec![method],
            ts(),
        );
        let facts = compute_semantic_facts(&Module::with_classes(vec![class], ts()));
        let cf = facts
            .class_facts("Counter")
            .expect("Counter should have class facts");
        assert!(cf.has_instance_method("getValue"));
        assert_eq!(cf.instance_method_index("getValue"), Some(0));
    }

    #[test]
    fn compute_facts_class_side_methods_indexed_in_class_facts() {
        // class_methods (class-side) indexing is a separate branch in compute_semantic_facts
        let class_method = MethodDefinition::new(
            MessageSelector::Unary("withDefault".into()),
            vec![],
            vec![bare(lit(0))],
            ts(),
        );
        let mut class = ClassDefinition::new(
            Identifier::new("Counter", ts()),
            Identifier::new("Object", ts()),
            vec![],
            vec![],
            ts(),
        );
        class.class_methods.push(class_method);
        let facts = compute_semantic_facts(&Module::with_classes(vec![class], ts()));
        let cf = facts
            .class_facts("Counter")
            .expect("Counter should have class facts");
        assert!(cf.has_class_method("withDefault"));
        assert_eq!(cf.class_method_index("withDefault"), Some(0));
        assert!(!cf.has_instance_method("withDefault"));
    }

    #[test]
    fn compute_facts_method_with_block_nlr_populates_nlr_set() {
        let method_span = Span::new(50, 150);
        let method = MethodDefinition::new(
            MessageSelector::Unary("withNlr".into()),
            vec![],
            vec![bare(Expression::Block(block_with(
                vec![bare(ret(lit(42)))],
                ts(),
            )))],
            method_span,
        );
        let class = ClassDefinition::new(
            Identifier::new("MyClass", ts()),
            Identifier::new("Object", ts()),
            vec![],
            vec![method],
            ts(),
        );
        let facts = compute_semantic_facts(&Module::with_classes(vec![class], ts()));
        assert!(
            facts.methods_with_block_nlr.contains(&method_span),
            "method with ^ inside block should be in methods_with_block_nlr"
        );
    }

    #[test]
    fn compute_facts_method_without_block_nlr_not_in_nlr_set() {
        let method_span = Span::new(50, 150);
        let method = MethodDefinition::new(
            MessageSelector::Unary("plain".into()),
            vec![],
            vec![bare(lit(0))],
            method_span,
        );
        let class = ClassDefinition::new(
            Identifier::new("MyClass", ts()),
            Identifier::new("Object", ts()),
            vec![],
            vec![method],
            ts(),
        );
        let facts = compute_semantic_facts(&Module::with_classes(vec![class], ts()));
        assert!(!facts.methods_with_block_nlr.contains(&method_span));
    }

    #[test]
    fn compute_facts_module_level_assignment_block_nlr() {
        // Legacy gen_server dispatch: myMethod := [:p | [^42]]
        // The outer block is treated as method-level (inside_block=false).
        // A ^ nested inside an inner block IS NLR — its span enters methods_with_block_nlr.
        let block_span = Span::new(5, 50);
        let inner = Expression::Block(block_with(vec![bare(ret(lit(42)))], ts()));
        let outer_block = block_with(vec![bare(inner)], block_span);
        let assignment = Expression::Assignment {
            target: Box::new(ident("myMethod")),
            value: Box::new(Expression::Block(outer_block)),
            type_annotation: None,
            span: ts(),
        };
        let module = Module::new(vec![bare(assignment)], ts());
        let facts = compute_semantic_facts(&module);
        assert!(facts.methods_with_block_nlr.contains(&block_span));
    }

    #[test]
    fn compute_facts_standalone_method_nlr() {
        // Standalone method: Counter >> withNlr => [^1]
        let method_span = Span::new(10, 100);
        let method = MethodDefinition::new(
            MessageSelector::Unary("withNlr".into()),
            vec![],
            vec![bare(Expression::Block(block_with(
                vec![bare(ret(lit(1)))],
                ts(),
            )))],
            method_span,
        );
        let standalone = StandaloneMethodDefinition {
            class_name: Identifier::new("Counter", ts()),
            is_class_method: false,
            method,
            span: ts(),
        };
        let mut module = Module::new(vec![], ts());
        module.method_definitions.push(standalone);
        let facts = compute_semantic_facts(&module);
        assert!(facts.methods_with_block_nlr.contains(&method_span));
    }

    // ---------------------------------------------------------------
    // expr_touches_state (ADR 0118 §7, outcome in the ADR)
    // ---------------------------------------------------------------

    fn self_send(name: &str, span: Span) -> Expression {
        Expression::MessageSend {
            receiver: Box::new(ident("self")),
            selector: MessageSelector::Unary(name.into()),
            arguments: vec![],
            is_cast: false,
            span,
        }
    }

    fn field_write(field: &str, value: Expression, span: Span) -> Expression {
        Expression::Assignment {
            target: Box::new(Expression::FieldAccess {
                receiver: Box::new(ident("self")),
                field: Identifier::new(field, ts()),
                span: ts(),
            }),
            value: Box::new(value),
            type_annotation: None,
            span,
        }
    }

    #[test]
    fn state_effects_pure_expression_has_no_effects() {
        assert!(!expr_touches_state(&lit(1)));
    }

    #[test]
    fn state_effects_self_send_touches_state() {
        assert!(expr_touches_state(&self_send("bump", ts())));
    }

    #[test]
    fn state_effects_actor_cast_is_not_a_self_send_effect() {
        // `self bump!` (fire-and-forget) doesn't return a new state to thread
        // through the current expression the way a synchronous self-send does.
        let expr = Expression::MessageSend {
            receiver: Box::new(ident("self")),
            selector: MessageSelector::Unary("bump".into()),
            arguments: vec![],
            is_cast: true,
            span: ts(),
        };
        assert!(!expr_touches_state(&expr));
    }

    #[test]
    fn state_effects_field_write_touches_state() {
        assert!(expr_touches_state(&field_write("count", lit(1), ts())));
    }

    #[test]
    fn state_effects_see_through_parentheses() {
        let expr = Expression::Parenthesized {
            expression: Box::new(self_send("bump", ts())),
            span: ts(),
        };
        assert!(expr_touches_state(&expr));
    }

    #[test]
    fn state_effects_propagate_from_binary_operand() {
        // `(self bump) + 1` — the self-send is the receiver of a nested
        // MessageSend, reached by recursing into non-closure sub-expressions.
        let expr = Expression::MessageSend {
            receiver: Box::new(self_send("bump", ts())),
            selector: MessageSelector::Binary("+".into()),
            arguments: vec![lit(1)],
            is_cast: false,
            span: ts(),
        };
        assert!(expr_touches_state(&expr));
    }

    #[test]
    fn state_effects_propagate_from_cascade_second_message() {
        // `self record: 1; record: 2` — both messages share the same `self`
        // receiver; a self-send effect is set even though only the FIRST
        // message is folded into `Cascade.receiver` by the parser.
        let expr = Expression::Cascade {
            receiver: Box::new(Expression::MessageSend {
                receiver: Box::new(ident("self")),
                selector: MessageSelector::Keyword(vec![KeywordPart::new("record:", ts())]),
                arguments: vec![lit(1)],
                is_cast: false,
                span: ts(),
            }),
            messages: vec![CascadeMessage::new(
                MessageSelector::Keyword(vec![KeywordPart::new("record:", ts())]),
                vec![lit(2)],
                ts(),
            )],
            span: ts(),
        };
        assert!(expr_touches_state(&expr));
    }

    #[test]
    fn state_effects_propagate_through_inline_conditional_block() {
        // `true ifTrue: [self bump]` — `ifTrue:` is a state-threading keyword
        // selector, so the block argument is NOT a closure boundary: its
        // self-send propagates to the enclosing `MessageSend`'s own fact.
        let expr = Expression::MessageSend {
            receiver: Box::new(ident("true")),
            selector: MessageSelector::Keyword(vec![KeywordPart::new("ifTrue:", ts())]),
            arguments: vec![Expression::Block(block_with(
                vec![bare(self_send("bump", ts()))],
                ts(),
            ))],
            is_cast: false,
            span: ts(),
        };
        assert!(expr_touches_state(&expr));
    }

    #[test]
    fn state_effects_closure_boundary_does_not_propagate() {
        // `foo customLoop: [self bump]` — `customLoop:` is not a recognized
        // state-threading selector, so the block argument is a real closure:
        // its self-send must NOT be folded into the enclosing send's own
        // answer, while the block's own body still reports it.
        let block_span = Span::new(10, 20);
        let block = block_with(vec![bare(self_send("bump", ts()))], block_span);
        let send_span = Span::new(0, 30);
        let expr = Expression::MessageSend {
            receiver: Box::new(ident("foo")),
            selector: MessageSelector::Keyword(vec![KeywordPart::new("customLoop:", ts())]),
            arguments: vec![Expression::Block(block)],
            is_cast: false,
            span: send_span,
        };

        assert!(
            !expr_touches_state(&expr),
            "a self-send inside a real closure must not propagate to the call site"
        );
        assert!(
            expr_touches_state(&Expression::Block(block_with(
                vec![bare(self_send("bump", ts()))],
                block_span,
            ))),
            "the block's own body still touches state"
        );
    }

    #[test]
    fn state_effects_detect_if_none_handler_self_send_is_not_a_closure_boundary() {
        // `items detect: [:item | item > 0] ifNone: [self bump]` — `detect:ifNone:`
        // IS a state-threading keyword selector (`is_state_threading_keyword_selector`
        // matches it directly, not per argument position), so BOTH block
        // arguments are inline, including the `ifNone:` handler at index 1.
        //
        // This deliberately differs from `state_threaded_block_arg_indices`,
        // which excludes index 1 for this selector — but that table answers
        // a narrower question (which position's outer-LOCAL-VARIABLE writes
        // get packed into the StateAcc map), not "is this a closure
        // boundary". Confirmed against real codegen: compiling this exact
        // shape produces a `safe_dispatch('bump', …)` call inside the
        // `ifNone:` branch whose `{Result, NewState}` is unpacked and
        // threaded into the method's own reply state — see
        // `expr_touches_state`'s doc comment for the full cross-reference. If this
        // test starts failing because someone "fixed" the closure-boundary
        // check to consult `state_threaded_block_arg_indices` per position,
        // that change is the regression, not this test.
        let handler_span = Span::new(10, 20);
        let handler = block_with(vec![bare(self_send("bump", ts()))], handler_span);
        let predicate = Expression::Block(block_with(
            vec![bare(Expression::MessageSend {
                receiver: Box::new(ident("item")),
                selector: MessageSelector::Binary(">".into()),
                arguments: vec![lit(0)],
                is_cast: false,
                span: ts(),
            })],
            ts(),
        ));
        let expr = Expression::MessageSend {
            receiver: Box::new(ident("items")),
            selector: MessageSelector::Keyword(vec![
                KeywordPart::new("detect:", ts()),
                KeywordPart::new("ifNone:", ts()),
            ]),
            arguments: vec![predicate, Expression::Block(handler)],
            is_cast: false,
            span: ts(),
        };
        assert!(
            expr_touches_state(&expr),
            "a self-send in detect:ifNone:'s ifNone: handler (arg index 1) must \
             propagate to the enclosing send — it is not a closure"
        );
    }
}
