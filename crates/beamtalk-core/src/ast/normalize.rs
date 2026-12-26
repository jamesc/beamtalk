// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Send-operand parenthesis normalisation (BT-4059).
//!
//! **DDD Context:** Source Analysis
//!
//! A redundant pair of parentheses around a send operand means nothing: the
//! tree already encodes precedence, so `(e) foo`, `x + (e)` and
//! `x at: (e)` are the same program as `e foo`, `x + e` and `x at: e`. The
//! parser nonetheless keeps the `( … )` as an [`Expression::Parenthesized`]
//! node (the formatter and the LSP need it), and every analysis or codegen
//! check that matched an operand without peeling it sent the parenthesised
//! form down a different, sometimes wrong, path.
//!
//! [`peel_operand_parens`] is the one place that removes those wrappers, so
//! analysis and codegen see a single canonical tree. It strips **every**
//! `Parenthesized` layer from:
//!
//! - a message send's receiver and each of its arguments, and
//! - each cascade message's arguments.
//!
//! A cascade's *shared* receiver is the receiver of its first (folded)
//! message, so it is a send receiver and peeled as such. The cascade's own
//! `receiver` field — that folded first send — is **not** an operand and is
//! left alone: `(a foo); bar` cascades onto the *result* of `a foo`, whereas
//! `a foo; bar` cascades onto `a`, so removing that wrapper would change the
//! program.
//!
//! Two further positions are deliberately untouched:
//!
//! - a `super` receiver: `(super) foo` is an ordinary send to the value of
//!   `super`, not a super send, so a wrapper whose innermost node is `super`
//!   is kept whole;
//! - statements, assignment right-hand sides and every other non-operand
//!   position: the parenthesised-statement rule of BT-3838 reads the
//!   statement-level wrapper (BT-4092 owns that decision).
//!
//! Removing a wrapper never changes a span of the node it wrapped, so
//! diagnostics and type-map entries keyed on the inner node land on the inner
//! span (narrower by the parentheses).
//!
//! # Recording and restoring
//!
//! The parentheses are meaningless to compiled code but not to the person who
//! wrote them: a method's reflected source (`methodSource`, xref, the IDE
//! method editor) is the text as written, which the workspace compares with
//! the file on disk. [`peel_operand_parens_recording`] therefore returns a
//! [`PeeledParens`] — for each peeled operand, keyed by its reflection unit
//! ([`PeelScope`]: the enclosing method, or the module level) and the inner
//! node's span, the wrapper layers removed from it, each with its own span —
//! and [`restore_operand_parens`] puts them back on a clone, so
//! `unparse_method` of the restored method is `unparse_method` of the method
//! as parsed. Peel and restore visit operands through the one shared walk
//! (`visit_operands_mut`), so they agree on every position, the skipped ones
//! included.
//!
//! The scope matters because a flattened module holds protocol provisions
//! spliced in from other files, whose byte offsets can coincide with the
//! class file's: keyed by span alone, a restore could wrap an operand that
//! was never parenthesised. Keyed by (method span, inner span), a collision
//! needs both to coincide across files.
//!
//! The pass runs where analysis and codegen take ownership of a module
//! (`analyse_full` on its own clone; `generate_module_with_warnings` and the
//! REPL codegen entries, recording, on theirs). Every other reader of
//! `semantic_analysis` that starts from a parsed module goes through
//! [`normalised`] (BT-4238): the type checker's module entries
//! (`TypeChecker::check_module`, so `infer_types` and the LSP's hover and
//! completion), `local_threading_diagnostics`, `beamtalk-lint`'s pass runner
//! and the FFI-site query. The formatter, the LSP's
//! position lookups, the `unnecessary_parens` lint, the raw parse and the
//! module a driver hands to codegen keep the parenthesised tree.
//! It is idempotent.
//!
//! # Unary loops (BT-4313)
//!
//! The same pass gives the unary loops one canonical form: `[c] whileTrue`
//! and `[c] whileFalse`, whose literal block receiver is both condition and
//! body, become `[c] whileTrue: []` and `[c] whileFalse: []` — the keyword loop
//! with an empty body ([`desugar_unary_loops`]). Analysis and codegen then
//! classify, thread and lower one loop shape, not two that must agree. The
//! body block the pass adds has a zero-width span at the end of the send,
//! which no parsed block has (a `[]` literal spans its brackets), so
//! [`restore_operand_parens`] recognises it ([`written_unary_loop`]) and puts
//! the unary send back without a record, and diagnostics name the selector as
//! written. Only a parameterless literal block receiver is rewritten: any
//! other receiver is an ordinary send of `whileTrue`/`whileFalse` (`Block`
//! defines both for those).
//!
//! `repeat` is the same loop with a condition that is always true (BT-4589):
//! `[b] repeat` becomes `[true] whileTrue: [b]`. The condition block the pass
//! adds is zero-width at the start of the send and holds only `true`, which no
//! parsed block is, so [`written_repeat`] recognises it and the restore puts
//! `[b] repeat` back. Before, codegen lowered `repeat` on its own path, which
//! no state-threading recognizer knew: a body that wrote a REPL binding was a
//! stateful block applied with no arguments (`arity_mismatch`).
//!
//! # `ifFalse:ifTrue:` (BT-4991)
//!
//! `c ifFalse: [a] ifTrue: b` with a literal block argument is
//! `c ifTrue: b ifFalse: [a]`: [`desugar_if_false_if_true`] swaps the
//! keywords and the arguments, so every analysis and codegen path that knows
//! `ifTrue:ifFalse:` (inlining, narrowing, state threading, `^` handling)
//! handles the reversed form with no code of its own. The pass marks the literal
//! arm blocks ([`Block::if_false_if_true_arm`]), and nothing else sets the mark:
//! the restore reads it to put the send back without a record
//! ([`written_if_false_if_true`]). So do the two places that deal with a
//! non-Boolean receiver, for which `ifFalse:ifTrue:` is an ordinary message it
//! may implement: codegen's fallback send, which sends it as written, and the
//! type checker, which resolves it under that selector
//! ([`as_written_if_false_if_true`]). A send built any other way, such as the
//! `ifTrue:ifFalse:` a guard rewrite synthesises with its arms in either
//! source order, never carries the mark. Making a literal block runs nothing, so
//! one literal argument is enough for the swap to change no evaluation order
//! (BT-7184: with a variable as the other argument, `c ifFalse: [^1] ifTrue: f`
//! was a plain send, whose `^` the prompt took for one in an escaping block).
//! Two arguments that are both no literal keep the plain send, which `Boolean`
//! answers: there is no block of the method in it.
//!
//! # A block value next to a writing block (BT-7062)
//!
//! `c ifTrue: [x := 1] ifFalse: b` must thread the write of `x`, and the
//! lowering that threads it inlines both blocks of the send or neither
//! ([`blocks_inline_as_a_pair`]), so it needs both as literals.
//! [`desugar_block_value_arms`] makes `b` one, only where the other block is a
//! literal that assigns a variable. The literal it adds runs the ordinary send
//! again, with the receiver that arm is for:
//!
//! ```text
//! c ifTrue: [x := 1] ifFalse: [false ifTrue: [nil] ifFalse: b]
//! s ifNil: [x := 1] ifNotNil: [:v | v ifNil: [nil] ifNotNil: b]
//! ```
//!
//! so `b` is run, checked and refused exactly as if nothing had been inlined:
//! a value that is no block, or a block of another arity, raises the same error.
//! A literal of another arity that itself assigns a variable is left as it is:
//! it can't be inlined, nor its write threaded, so it is an escaping block
//! ([`has_literal_of_another_arity`]).
//!
//! The send evaluates its receiver and then its arguments, once, before any
//! block runs. Reading a variable or a field when the arm runs is the same;
//! for anything else, and for every `do:separatedBy:` (its blocks run more than
//! once, and may assign the variable), the operands are the arguments of an
//! evaluated block literal, which is their hidden temporary:
//!
//! ```text
//! [:r :t | r ifTrue: [x := 1] ifFalse: [false ifTrue: [nil] ifFalse: t]]
//!   value: c value: (self handler)
//! [:r :t | #() do: t separatedBy: [nil]. r do: [:e | t value: e] separatedBy: [x := 1]]
//!   value: xs value: b
//! ```
//!
//! (The send to the empty list checks `t` before the loop, as the method does.)
//! The added blocks are zero-width, which no parsed block is, and hold sends no
//! one writes, so [`send_as_written`] recognises them: the restore, the
//! type checker and codegen's send to a non-Boolean receiver all see the send
//! as it was written.

use std::borrow::Cow;
use std::collections::hash_map::Entry;
use std::collections::{HashMap, HashSet};

use super::{
    Block, BlockParameter, Expression, ExpressionStatement, Identifier, KeywordPart,
    MessageSelector, MethodDefinition, Module,
};
use crate::ast_walker::{walk_expression, walk_expression_mut};
use crate::construct_descriptors::Construct;
use crate::span::Span;

/// The reflection unit a peeled operand belongs to: the method whose body
/// holds it (identified by the method's span), or the module level — module
/// statements (and so `ClassBuilder` block methods outside any method), the
/// REPL's expressions and variable initialisers.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PeelScope {
    /// Outside any method.
    Module,
    /// Inside the method with this span.
    Method(Span),
}

impl PeelScope {
    /// The scope of `method`'s body.
    #[must_use]
    pub fn of_method(method: &MethodDefinition) -> Self {
        Self::Method(method.span)
    }
}

/// The operand parentheses a [`peel_operand_parens_recording`] run removed:
/// for each peeled operand, keyed by its [`PeelScope`] and the span of the
/// node left in its place, the `Parenthesized` spans that wrapped it,
/// innermost first.
///
/// [`restore_operand_parens`] re-wraps those operands, so a method's text as
/// written can be recovered from the peeled tree codegen compiles.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct PeeledParens {
    layers: HashMap<(PeelScope, Span), Vec<Span>>,
}

impl PeeledParens {
    /// `true` if no operand wrapper was recorded: restoring changes nothing.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.layers.is_empty()
    }

    /// The number of peeled operands recorded.
    #[must_use]
    pub fn len(&self) -> usize {
        self.layers.len()
    }

    /// Adds the operands `other` recorded (a second peel of more of the same
    /// tree, e.g. provisions flattened in after the first). An entry already
    /// recorded is kept, never replaced (see [`Self::record`]).
    pub fn extend(&mut self, other: PeeledParens) {
        for (key, layers) in other.layers {
            self.record(key, layers);
        }
    }

    /// Records `layers` for `key`, never overwriting an existing entry. Within
    /// one scope two operands share an inner span only when they are the same
    /// node (e.g. a protocol's provision and its same-file flattened copy), so
    /// their layers agree; should they ever differ, the first record wins
    /// rather than one operand's wrappers silently replacing another's.
    fn record(&mut self, key: (PeelScope, Span), layers: Vec<Span>) {
        if let Entry::Vacant(slot) = self.layers.entry(key) {
            slot.insert(layers);
        }
    }

    fn layers_of(&self, scope: PeelScope, inner: Span) -> Option<&Vec<Span>> {
        self.layers.get(&(scope, inner))
    }
}

/// Calls `visit` on every send-operand position of `expr`'s tree, in the walk's
/// pre-order: a node's operands are visited before the walk descends into
/// them. The one definition of "operand position" for peel, restore and the
/// `has_*` scans; `$m` is `mut` for the mutable walk.
macro_rules! visit_operands_with {
    ($walk:path, $expr:expr, $visit:expr $(, $m:tt)?) => {
        $walk($expr, &mut |node| match node {
            Expression::MessageSend {
                receiver,
                arguments,
                ..
            } => {
                $visit(&$($m)? **receiver);
                for argument in arguments {
                    $visit(argument);
                }
            }
            // The cascade's `receiver` is the folded first send, not an
            // operand (its own receiver is reached as that send's operand).
            Expression::Cascade { messages, .. } => {
                for message in messages {
                    for argument in &$($m)? message.arguments {
                        $visit(argument);
                    }
                }
            }
            _ => {}
        })
    };
}

/// The shared-reference operand walk (see [`visit_operands_with`]).
fn visit_operands(expr: &Expression, visit: &mut dyn FnMut(&Expression)) {
    visit_operands_with!(walk_expression, expr, visit);
}

/// The mutable operand walk (see [`visit_operands_with`]) peel and restore
/// share. A visit may replace the operand; the walk then descends into the
/// replacement.
fn visit_operands_mut(expr: &mut Expression, visit: &mut dyn FnMut(&mut Expression)) {
    visit_operands_with!(walk_expression_mut, expr, visit, mut);
}

/// Strips redundant parentheses from every send operand in `module`, and
/// canonicalises its unary loops ([`desugar_unary_loops`]).
///
/// See the module documentation for exactly which positions are peeled.
/// Idempotent: a second run changes nothing.
pub fn peel_operand_parens(module: &mut Module) {
    let _ = peel_operand_parens_recording(module);
}

/// A module whose send operands are canonical: every redundant wrapper peeled
/// and every unary loop in its keyword form (BT-6043).
///
/// "Operands are normalised" used to be re-established by each consumer with
/// its own [`needs_normalising`] walk and a clone. A consumer that needs the
/// canonical tree takes this type instead, and the one way to get it is a
/// constructor below, so the walk happens once, where the tree is built:
///
/// - [`NormalisedModule::new`] for a module held by shared reference (one
///   scan; a peeled clone only when the scan finds something);
/// - [`NormalisedModule::prepared`] for a tree something upstream already
///   normalised (`analyse_full`'s prepared module): no scan in release builds,
///   a checked invariant in debug ones.
///
/// A node's span is the same in the peeled tree as in the parsed one, so a
/// span taken from a `NormalisedModule` names the same source text in the
/// module as written.
#[derive(Debug, Clone)]
pub struct NormalisedModule<'m>(Cow<'m, Module>);

impl<'m> NormalisedModule<'m> {
    /// `module` with every redundant send-operand wrapper removed: borrowed as
    /// it is when it is already canonical (one [`needs_normalising`] scan),
    /// otherwise a peeled clone.
    #[must_use]
    pub fn new(module: &'m Module) -> Self {
        if needs_normalising(module) {
            let mut owned = module.clone();
            peel_operand_parens(&mut owned);
            Self(Cow::Owned(owned))
        } else {
            Self(Cow::Borrowed(module))
        }
    }

    /// [`Self::new`], also returning what the peel removed (empty when the
    /// module was already canonical), for a caller that must keep reflected
    /// source as written.
    #[must_use]
    pub fn recording(module: &'m Module) -> (Self, PeeledParens) {
        if needs_normalising(module) {
            let mut owned = module.clone();
            let peeled = peel_operand_parens_recording(&mut owned);
            (Self(Cow::Owned(owned)), peeled)
        } else {
            (Self(Cow::Borrowed(module)), PeeledParens::default())
        }
    }

    /// A tree an earlier phase already normalised, adopted without a scan.
    ///
    /// Debug builds check the claim ([`assert_operands_normalised`]); a
    /// release build trusts it, which is the point: re-scanning a tree
    /// `analyse_full` just peeled is the walk this type replaces.
    ///
    /// # Panics
    ///
    /// In a debug build, when `module` is not canonical.
    #[must_use]
    pub fn prepared(module: &'m Module) -> Self {
        #[cfg(debug_assertions)]
        assert_operands_normalised(module, "NormalisedModule::prepared");
        Self(Cow::Borrowed(module))
    }

    /// Wraps `module` **without** checking it, so a test can hand the type
    /// checker a raw parse to reach a downstream assertion (the classifier's
    /// "uncanonicalised unary loop" guard). Never use outside tests.
    #[cfg(test)]
    #[must_use]
    pub(crate) fn unchecked_for_test(module: &'m Module) -> Self {
        Self(Cow::Borrowed(module))
    }

    /// The canonical tree, owned or borrowed.
    #[must_use]
    pub fn into_cow(self) -> Cow<'m, Module> {
        self.0
    }
}

impl std::ops::Deref for NormalisedModule<'_> {
    type Target = Module;

    fn deref(&self) -> &Module {
        &self.0
    }
}

/// [`NormalisedModule::new`]: the one entry for a reader that holds a parsed
/// module by shared reference and must see what analysis sees (BT-4238):
/// `(e) foo` then reads exactly like `e foo`.
#[must_use]
pub fn normalised(module: &Module) -> NormalisedModule<'_> {
    NormalisedModule::new(module)
}

/// [`peel_operand_parens`], returning what it removed so
/// [`restore_operand_parens`] can put it back.
pub fn peel_operand_parens_recording(module: &mut Module) -> PeeledParens {
    let mut record = PeeledParens::default();
    for_each_root_mut(module, &mut |scope, root| {
        peel_in_scope(root, scope, &mut record);
    });
    record
}

/// Strips redundant parentheses from every send operand in `expr`'s tree
/// (including nested blocks; a wrapper around `expr` itself is kept), adds
/// what it removed to `record`, and canonicalises every unary loop in the
/// tree, `expr` itself included ([`desugar_unary_loops`]).
///
/// The expression-level entry of [`peel_operand_parens_recording`], for
/// callers that hold module-level expressions rather than a module (the
/// REPL): recorded under [`PeelScope::Module`].
pub fn peel_operand_parens_expr_recording(expr: &mut Expression, record: &mut PeeledParens) {
    peel_in_scope(expr, PeelScope::Module, record);
}

fn peel_in_scope(expr: &mut Expression, scope: PeelScope, record: &mut PeeledParens) {
    visit_operands_mut(expr, &mut |operand| peel_operand(operand, scope, record));
    // After the peel, so `([c]) whileTrue` has its literal receiver.
    desugar_unary_loops(expr);
    // Before the swap, which takes two literal blocks.
    desugar_block_value_arms(expr);
    desugar_if_false_if_true(expr);
}

/// The unary loop selectors and the keyword loop each one is
/// (see the module documentation's "Unary loops").
const UNARY_LOOPS: [(&str, &str); 2] = [
    ("whileTrue", Construct::WhileTrue.selector()),
    ("whileFalse", Construct::WhileFalse.selector()),
];

/// The unary loop selectors as users write them: `whileTrue`, `whileFalse`
/// and `repeat`. [`desugar_unary_loops`] rewrites each sent to a
/// parameterless literal block as a keyword loop, so no analysis or codegen
/// consumer classifies them (BT-4603); this list is for the user-facing note
/// that names the messages which thread a block's assignments
/// (`state_threading_selectors::assignment_threading_constructs`).
#[must_use]
pub fn written_unary_loop_selectors() -> [&'static str; 3] {
    [UNARY_LOOPS[0].0, UNARY_LOOPS[1].0, "repeat"]
}

/// Whether `node` itself (not its subtree) is a loop send
/// [`desugar_unary_loops`] would rewrite: a unary `whileTrue`/`whileFalse`
/// or `repeat` sent to a parameterless literal block. False on a normalised
/// tree; the classifiers that read only normalised trees assert it (BT-4603).
#[must_use]
pub fn is_uncanonicalised_loop(node: &Expression) -> bool {
    unary_loop_keyword(node).is_some() || is_literal_repeat(node)
}

/// The keyword selector `node` canonicalises to when it is a unary loop send
/// with a literal block receiver (parentheses around it included, which the
/// peel removes first), or `None`.
fn unary_loop_keyword(node: &Expression) -> Option<&'static str> {
    let Expression::MessageSend {
        receiver,
        selector: MessageSelector::Unary(name),
        arguments,
        is_cast: false,
        ..
    } = node
    else {
        return None;
    };
    // A receiver with parameters is no loop condition: it stays an ordinary
    // send, which `Block>>whileTrue` rejects at run time. (Rewriting it would
    // turn that into the keyword loop's compile-time arity error, BT-4617.)
    if !arguments.is_empty()
        || !matches!(receiver.unwrap_parens(), Expression::Block(b) if b.parameters.is_empty())
    {
        return None;
    }
    UNARY_LOOPS
        .iter()
        .find(|(unary, _)| name == unary)
        .map(|&(_, keyword)| keyword)
}

/// Whether `node` is a `repeat` send to a parameterless literal block
/// (parentheses around it included, which the peel removes first): the loop
/// [`desugar_unary_loops`] rewrites as `[true] whileTrue: <block>` (BT-4589).
/// Any other receiver is an ordinary send of `repeat`.
fn is_literal_repeat(node: &Expression) -> bool {
    matches!(
        node,
        Expression::MessageSend {
            receiver,
            selector: MessageSelector::Unary(name),
            arguments,
            is_cast: false,
            ..
        } if name == "repeat"
            && arguments.is_empty()
            && matches!(receiver.unwrap_parens(), Expression::Block(b) if b.parameters.is_empty())
    )
}

/// The keyword selector `ifFalse:ifTrue:` (BT-4991).
pub const IF_FALSE_IF_TRUE: &str = "ifFalse:ifTrue:";

/// Whether a conditional sent to `receiver` can take the inline lowering: not
/// `self`, `super` (parentheses looked through, as the lowering's own gate
/// does) or a class reference, whose sends run the object's or class's own
/// methods and keep their dispatch. The one receiver rule of the inline
/// conditional gate (`pure_boolean_shape`) and of the `ifFalse:ifTrue:` rewrite
/// ([`desugar_if_false_if_true`]), so the rewrite is never applied to a send
/// the lowering would decline for its receiver.
#[must_use]
pub fn receiver_takes_inline_conditional(receiver: &Expression) -> bool {
    !matches!(
        receiver.unwrap_parens(),
        Expression::Super(_) | Expression::ClassReference { .. }
    ) && !receiver.is_self()
}

/// Whether `node` itself is an `ifFalse:ifTrue:` send
/// [`desugar_if_false_if_true`] rewrites (a cascade's first message aside,
/// which the caller excludes): at least one literal block, and none with
/// parameters (a block with parameters keeps today's run-time arity error, which
/// the inline lowering leaves to dynamic dispatch), sent to a receiver that can
/// take the inline lowering ([`receiver_takes_inline_conditional`]). Not the
/// send [`desugar_block_value_arms`] added for a block value
/// ([`is_added_conditional`]): it runs that value as an ordinary send.
fn is_literal_if_false_if_true(node: &Expression) -> bool {
    let Expression::MessageSend {
        receiver,
        selector: MessageSelector::Keyword(parts),
        arguments,
        is_cast: false,
        ..
    } = node
    else {
        return false;
    };
    matches!(parts.as_slice(), [a, b] if a.keyword == Construct::IfFalse.selector() && b.keyword == Construct::IfTrue.selector())
        && matches!(
            arguments.as_slice(),
            [f, t] if literal_blocks_all(f, t, |b| b.parameters.is_empty())
        )
        && !is_added_conditional(node)
        && receiver_takes_inline_conditional(receiver)
}

/// Whether at least one of a two-armed send's arguments is a literal block and
/// `holds` for each that is.
fn literal_blocks_all(a: &Expression, b: &Expression, holds: impl Fn(&Block) -> bool) -> bool {
    let block = |e: &Expression| match e {
        Expression::Block(block) => Some(holds(block)),
        _ => None,
    };
    match (block(a), block(b)) {
        (None, None) => false,
        (a, b) => a.unwrap_or(true) && b.unwrap_or(true),
    }
}

/// The number of values a send of `selector` passes to each of its blocks, for
/// the conditionals and `do:separatedBy:`: the sends whose receiver may be of a
/// class with a method of that name, so that a literal of another arity is no
/// error by itself. `None` for any other selector. (A loop's or a collection
/// message's literal of another arity is a compile error whether it writes or
/// not: `method_validators`.)
fn passed_block_arities(selector: &MessageSelector) -> Option<&'static [usize]> {
    let selector = selector.name();
    if selector == IF_FALSE_IF_TRUE {
        return Some(&[0, 0]);
    }
    construct_block_arities(Construct::from_selector(&selector)?)
}

/// [`passed_block_arities`] of the send `construct` names.
fn construct_block_arities(construct: Construct) -> Option<&'static [usize]> {
    match construct {
        Construct::And
        | Construct::Or
        | Construct::IfTrue
        | Construct::IfFalse
        | Construct::IfNil => Some(&[0]),
        Construct::IfNotNil => Some(&[1]),
        Construct::IfTrueIfFalse => Some(&[0, 0]),
        Construct::IfNilIfNotNil => Some(&[0, 1]),
        Construct::IfNotNilIfNil | Construct::DoSeparatedBy => Some(&[1, 0]),
        _ => None,
    }
}

/// Whether a send of `selector` has two blocks that the lowering inlines
/// together or not at all: the two-armed conditionals and `do:separatedBy:`
/// (BT-7062). With one of them not a literal, the other is a closure, whose
/// writes nothing threads back.
///
/// `on:do:` and `ensure:` have a rule of their own
/// (`block_facts::exception_send_inlined`): one of their blocks is the
/// receiver, and an `on:do:` handler takes one argument or none, so no one
/// literal stands for a block value there.
#[must_use]
pub fn blocks_inline_as_a_pair(selector: &MessageSelector) -> bool {
    passed_block_arities(selector).is_some_and(|arities| arities.len() == 2)
}

/// Whether `argument` is a literal that the lowering of `selector` can inline
/// in a position whose block gets `arity` values.
fn inlines_with_arity(selector: &MessageSelector, argument: &Expression, arity: usize) -> bool {
    matches!(argument, Expression::Block(b)
        if block_inlines_with_arity(b, arity, is_do_separated_by(selector)))
}

/// Whether `block` can be inlined where a send passes it `arity` values. An
/// `ifNotNil:` block may ignore the value, a `do:separatedBy:` (`separated`)
/// one may not.
fn block_inlines_with_arity(block: &Block, arity: usize, separated: bool) -> bool {
    block.parameters.len() == arity || (arity == 1 && block.parameters.is_empty() && !separated)
}

/// Whether `argument` is a literal block that assigns a variable.
fn is_writing_literal(argument: &Expression) -> bool {
    matches!(argument, Expression::Block(b) if assigns_a_variable(b))
}

/// Whether a conditional or a `do:separatedBy:` ([`passed_block_arities`]) has
/// only literal blocks, of which one takes another number of arguments than the
/// send passes it. Running that one raises `arity_mismatch`, so the send can't
/// be inlined: its blocks are closures, and no write in them can be threaded.
///
/// Codegen's side of the rule is [`conditional_has_block_of_another_arity`].
#[must_use]
pub fn has_literal_of_another_arity(selector: &MessageSelector, arguments: &[Expression]) -> bool {
    let Some(arities) = passed_block_arities(selector) else {
        return false;
    };
    arguments.iter().all(|a| matches!(a, Expression::Block(_)))
        && !arguments
            .iter()
            .zip(arities)
            .all(|(argument, &arity)| inlines_with_arity(selector, argument, arity))
}

/// [`has_literal_of_another_arity`] for the literal `blocks` of the conditional
/// `construct`, in the order of its keywords: the gate that decides whether
/// codegen may inline them.
#[must_use]
pub fn conditional_has_block_of_another_arity(construct: Construct, blocks: &[&Block]) -> bool {
    let separated = construct == Construct::DoSeparatedBy;
    construct_block_arities(construct).is_some_and(|arities| {
        !blocks
            .iter()
            .zip(arities)
            .all(|(block, &arity)| block_inlines_with_arity(block, arity, separated))
    })
}

fn is_do_separated_by(selector: &MessageSelector) -> bool {
    Construct::from_selector(&selector.name()) == Some(Construct::DoSeparatedBy)
}

/// Whether `block` assigns a variable, at any depth.
fn assigns_a_variable(block: &Block) -> bool {
    let mut found = false;
    for stmt in &block.body {
        walk_expression(&stmt.expression, &mut |node| {
            found |= match node {
                Expression::Assignment { target, .. } => {
                    matches!(target.as_ref(), Expression::Identifier(_))
                }
                Expression::DestructureAssignment { .. } => true,
                _ => false,
            };
        });
    }
    found
}

/// The parameter names of the blocks [`desugar_block_value_arms`] adds. `at`, a
/// position in the send, keeps those of nested sends apart, and apart from any
/// name a person would write there.
fn added_name(role: &str, at: Span) -> String {
    format!("bt{role}At{}", at.start())
}

/// Whether `name` is the hidden temporary that holds a block value.
fn is_block_value_name(name: &str) -> bool {
    name.strip_prefix("btBlockAt")
        .is_some_and(|at| !at.is_empty() && at.bytes().all(|b| b.is_ascii_digit()))
}

/// The index of the argument of `node` that [`desugar_block_value_arms`] writes
/// as a literal block (a cascade's first message aside, which the caller
/// excludes): one that is not a literal the lowering can inline, next to a
/// literal that assigns a variable. Not a literal that assigns one itself:
/// [`has_literal_of_another_arity`].
fn block_value_arm(node: &Expression) -> Option<usize> {
    let Expression::MessageSend {
        receiver,
        selector,
        arguments,
        is_cast: false,
        ..
    } = node
    else {
        return None;
    };
    let &[first_arity, second_arity] = passed_block_arities(selector)? else {
        return None;
    };
    // `super` is no value that a hidden temporary could hold.
    if selector.is_ordinary_send() || matches!(receiver.unwrap_parens(), Expression::Super(_)) {
        return None;
    }
    let [first, second] = arguments.as_slice() else {
        return None;
    };
    let writes = (is_writing_literal(first), is_writing_literal(second));
    match (
        inlines_with_arity(selector, first, first_arity),
        inlines_with_arity(selector, second, second_arity),
    ) {
        (true, false) if writes == (true, false) => Some(1),
        (false, true) if writes == (false, true) => Some(0),
        _ => None,
    }
}

/// Rewrites a two-block send with one block that is not a literal, next to one
/// that assigns a variable (see the module documentation's "A block value next
/// to a writing block"). Idempotent.
pub fn desugar_block_value_arms(expr: &mut Expression) {
    let cascade_firsts = cascade_first_sends(expr);
    walk_expression_mut(expr, &mut |node| {
        if cascade_firsts.contains(&node.span()) {
            return;
        }
        if let Some(index) = block_value_arm(node) {
            inline_block_value(node, index);
        }
    });
}

/// [`desugar_block_value_arms`] for one send, whose argument `index` is the
/// block value.
fn inline_block_value(node: &mut Expression, index: usize) {
    let Expression::MessageSend {
        receiver,
        selector: MessageSelector::Keyword(parts),
        arguments,
        span,
        ..
    } = node
    else {
        return;
    };
    let selector = MessageSelector::Keyword(parts.clone());
    // Each added block has a span of its own (facts are keyed by it): no width,
    // at an end of one of the send's two keywords.
    let own = parts[index].span;
    let other = parts[1 - index].span;
    let at = |offset: u32| Span::new(offset, offset);
    let (arm_span, dead_span, hidden_span) = (at(own.end()), at(own.start()), at(other.start()));

    let separated = is_do_separated_by(&selector);
    let read_in_place = !separated
        && match &arguments[index] {
            Expression::Identifier(_) | Expression::Block(_) => true,
            Expression::FieldAccess { receiver, .. } => receiver.is_self(),
            _ => false,
        };
    let name = |text: &str| Expression::Identifier(Identifier::new(text, hidden_span));
    if read_in_place {
        let value = std::mem::replace(&mut arguments[index], placeholder());
        arguments[index] = ordinary_send_arm(&selector, index, value, arm_span, dead_span);
        return;
    }

    // The hidden temporaries, bound in evaluation order.
    let value_name = added_name("Block", hidden_span);
    let receiver_name = added_name("Receiver", hidden_span);
    let mut parameters = Vec::new();
    let mut operands = Vec::new();
    // `self` is the same object later, and a send to it must stay one: an actor
    // cannot call itself through a variable.
    if !receiver.is_self() {
        let written = std::mem::replace(&mut **receiver, name(&receiver_name));
        parameters.push(BlockParameter::new(receiver_name.as_str(), hidden_span));
        operands.push(written);
    }
    operands.push(std::mem::replace(&mut arguments[index], placeholder()));
    parameters.push(BlockParameter::new(value_name.as_str(), hidden_span));

    let mut body = Vec::new();
    if separated {
        let element = added_name("Element", hidden_span);
        let (arm_parameters, call) = if index == 0 {
            let call = send(
                name(&value_name),
                &["value:"],
                vec![name(&element)],
                arm_span,
            );
            (vec![BlockParameter::new(element.as_str(), arm_span)], call)
        } else {
            let value = Expression::MessageSend {
                receiver: Box::new(name(&value_name)),
                selector: MessageSelector::Unary("value".into()),
                arguments: Vec::new(),
                is_cast: false,
                span: arm_span,
            };
            (Vec::new(), value)
        };
        arguments[index] = added_block(arm_parameters, call, arm_span);
        let mut checked = vec![dead_block(dead_span), dead_block(dead_span)];
        checked[index] = name(&value_name);
        body.push(ExpressionStatement::bare(send(
            Expression::ListLiteral {
                elements: Vec::new(),
                tail: None,
                span: hidden_span,
            },
            &["do:", "separatedBy:"],
            checked,
            hidden_span,
        )));
    } else {
        arguments[index] =
            ordinary_send_arm(&selector, index, name(&value_name), arm_span, dead_span);
    }
    let keywords = vec!["value:"; operands.len()];
    let outer_span = *span;
    let mut inner = std::mem::replace(node, placeholder());
    // Its message, so that the blocks it holds are inside its span.
    if let Expression::MessageSend { span, .. } = &mut inner {
        *span = Span::new(own.start().min(other.start()), outer_span.end());
    }
    body.push(ExpressionStatement::bare(inner));
    let block = Expression::Block(Block::new(parameters, body, hidden_span));
    *node = send(block, &keywords, operands, outer_span);
}

/// A keyword send the pass adds.
fn send(
    receiver: Expression,
    keywords: &[&str],
    arguments: Vec<Expression>,
    span: Span,
) -> Expression {
    Expression::MessageSend {
        receiver: Box::new(receiver),
        selector: MessageSelector::Keyword(
            keywords
                .iter()
                .map(|k| KeywordPart::new(*k, span))
                .collect(),
        ),
        arguments,
        is_cast: false,
        span,
    }
}

/// A block the pass adds, holding one expression.
fn added_block(parameters: Vec<BlockParameter>, body: Expression, span: Span) -> Expression {
    Expression::Block(Block::new(
        parameters,
        vec![ExpressionStatement::bare(body)],
        span,
    ))
}

/// The `[nil]` in the place of the block an added send never runs.
fn dead_block(span: Span) -> Expression {
    added_block(
        Vec::new(),
        Expression::Identifier(Identifier::new("nil", span)),
        span,
    )
}

/// The literal arm that runs `value` as argument `index` of a two-armed
/// conditional `selector`: the same send to the receiver that takes this arm
/// (`false`, `true`, `nil`, or the value the arm is passed), its other block
/// dead.
fn ordinary_send_arm(
    selector: &MessageSelector,
    index: usize,
    value: Expression,
    arm_span: Span,
    dead_span: Span,
) -> Expression {
    let name = |text: &str| Expression::Identifier(Identifier::new(text, arm_span));
    let mut parameters = Vec::new();
    let mut keywords: Vec<String> = Vec::new();
    if let MessageSelector::Keyword(parts) = selector {
        keywords.extend(parts.iter().map(|part| part.keyword.to_string()));
    }
    let keyword = keywords.get(index).map_or("", String::as_str);
    let receiver = if keyword == Construct::IfTrue.selector() {
        name("true")
    } else if keyword == Construct::IfFalse.selector() {
        name("false")
    } else if keyword == Construct::IfNil.selector() {
        name("nil")
    } else {
        let passed = added_name("Passed", arm_span);
        parameters.push(BlockParameter::new(passed.as_str(), arm_span));
        name(&passed)
    };
    let mut arguments = vec![dead_block(dead_span), dead_block(dead_span)];
    arguments[index] = value;
    let keywords: Vec<&str> = keywords.iter().map(String::as_str).collect();
    added_block(
        parameters,
        send(receiver, &keywords, arguments, arm_span),
        arm_span,
    )
}

/// Whether `expr` is a [`dead_block`].
fn is_dead_block(expr: &Expression) -> bool {
    matches!(expr, Expression::Block(b) if b.span.is_empty()
        && matches!(b.body.as_slice(), [stmt]
            if matches!(&stmt.expression, Expression::Identifier(id)
                if id.name == "nil" && id.span == b.span)))
}

/// Whether `expr` is the send in a block [`desugar_block_value_arms`] added to a
/// two-armed conditional: zero-width, with a [`dead_block`].
#[must_use]
pub fn is_added_conditional(expr: &Expression) -> bool {
    matches!(expr, Expression::MessageSend { arguments, span, .. }
        if span.is_empty() && arguments.iter().any(is_dead_block))
}

/// The block value that `block` was written as, when
/// [`desugar_block_value_arms`] added it: a zero-width block that holds one
/// zero-width send, with a dead block as its other argument, or of `value` to a
/// hidden temporary.
#[must_use]
pub fn written_block_value(block: &Block) -> Option<&Expression> {
    if !block.span.is_empty() {
        return None;
    }
    let [stmt] = block.body.as_slice() else {
        return None;
    };
    let Expression::MessageSend {
        receiver,
        arguments,
        span,
        ..
    } = &stmt.expression
    else {
        return None;
    };
    if *span != block.span {
        return None;
    }
    match arguments.as_slice() {
        [value, dead] | [dead, value] if is_dead_block(dead) => Some(value),
        // `[t value]`, `[:e | t value: e]`: `t` is a name the pass made up.
        [] | [_] => match receiver.as_ref() {
            Expression::Identifier(id) if is_block_value_name(&id.name) => Some(receiver),
            _ => None,
        },
        _ => None,
    }
}

/// Puts back, in the arguments of one send, the block values
/// [`desugar_block_value_arms`] wrapped.
fn restore_block_values(arguments: &mut [Expression]) {
    for argument in arguments {
        let written = match argument {
            Expression::Block(block) => written_block_value(block).cloned(),
            _ => None,
        };
        if let Some(value) = written {
            *argument = value;
        }
    }
}

/// A send as the source has it, for a send this pass wrote another way.
#[derive(Debug, Clone)]
pub struct WrittenSend {
    /// The receiver, when the pass moved it into a hidden temporary; `None`
    /// when it is still the receiver of the send.
    pub receiver: Option<Expression>,
    /// The selector.
    pub selector: MessageSelector,
    /// The arguments.
    pub arguments: Vec<Expression>,
}

/// The two-block send that a send of `selector` to `receiver` holds with its
/// operands in hidden temporaries ([`desugar_block_value_arms`]), as written.
/// `None` for any other send.
#[must_use]
pub fn written_block_pair_send(
    receiver: &Expression,
    operands: &[Expression],
) -> Option<WrittenSend> {
    let Expression::Block(hidden) = receiver else {
        return None;
    };
    let value_name = &hidden.parameters.last()?.name;
    if !hidden.span.is_empty() || !is_block_value_name(value_name) {
        return None;
    }
    let Expression::MessageSend {
        receiver: inner,
        selector,
        arguments,
        ..
    } = &hidden.body.last()?.expression
    else {
        return None;
    };
    let mut written = send_as_written(selector, arguments).unwrap_or_else(|| WrittenSend {
        receiver: None,
        selector: selector.clone(),
        arguments: arguments.clone(),
    });
    for argument in &mut written.arguments {
        if matches!(argument, Expression::Identifier(id) if &id.name == value_name) {
            *argument = operands.last()?.clone();
        }
    }
    written.receiver = Some(match operands {
        [receiver, _] => receiver.clone(),
        _ => (**inner).clone(),
    });
    Some(written)
}

/// The spans of the folded first sends of the cascades in `expr`'s tree
/// (`Cascade::receiver`, which the parser makes of a cascade's first message).
/// Cascade codegen sends each of its messages by its own selector, never
/// through the conditional lowering, so [`desugar_if_false_if_true`] leaves
/// these alone: a cascade's `ifFalse:ifTrue:` goes out as written, and
/// nothing has to turn a rewritten one back. The one list of those sends, for
/// the rewrite and for the scans that must agree with it.
fn cascade_first_sends(expr: &Expression) -> HashSet<Span> {
    let mut spans = HashSet::new();
    walk_expression(expr, &mut |node| {
        if let Expression::Cascade { receiver, .. } = node {
            spans.insert(receiver.span());
        }
    });
    spans
}

/// Rewrites every `c ifFalse: [a] ifTrue: b` (at least one a literal block) in
/// `expr`'s tree as `c ifTrue: b ifFalse: [a]`, each keyword keeping its
/// written span. Idempotent: the rewritten send is an `ifTrue:ifFalse:`. A
/// cascade's first message is not rewritten ([`cascade_first_sends`]).
pub fn desugar_if_false_if_true(expr: &mut Expression) {
    let cascade_firsts = cascade_first_sends(expr);
    walk_expression_mut(expr, &mut |node| {
        if !is_literal_if_false_if_true(node) || cascade_firsts.contains(&node.span()) {
            return;
        }
        if let Expression::MessageSend {
            selector: MessageSelector::Keyword(parts),
            arguments,
            ..
        } = node
        {
            let (if_false, if_true) = (parts[0].span, parts[1].span);
            *parts = vec![
                KeywordPart::new(Construct::IfTrue.selector(), if_true),
                KeywordPart::new(Construct::IfFalse.selector(), if_false),
            ];
            arguments.swap(0, 1);
            for argument in arguments.iter_mut() {
                if let Expression::Block(block) = argument {
                    block.if_false_if_true_arm = true;
                }
            }
        }
    });
}

/// Whether `selector` and `arguments` are an `ifTrue:ifFalse:` that
/// [`desugar_if_false_if_true`] produced: every literal block argument (there is
/// at least one) is marked ([`Block::if_false_if_true_arm`]). `false` for any other send, a parsed
/// `ifTrue:ifFalse:` included.
#[must_use]
pub fn written_if_false_if_true(selector: &MessageSelector, arguments: &[Expression]) -> bool {
    matches!(
        selector,
        MessageSelector::Keyword(parts)
            if matches!(parts.as_slice(), [t, f] if t.keyword == Construct::IfTrue.selector() && f.keyword == Construct::IfFalse.selector())
    ) && matches!(
        arguments,
        [t, f] if literal_blocks_all(t, f, |b| b.if_false_if_true_arm)
    )
}

/// The `ifFalse:ifTrue:` send that `selector` and `arguments` were written as,
/// when [`written_if_false_if_true`] holds: the keywords and arguments swapped
/// back, each keyword with its span and each arm block unmarked. `None` for
/// any other send. The one inverse of [`desugar_if_false_if_true`]: the
/// restore and the type checker (which resolves a non-Boolean receiver under
/// the selector as written) both read it.
#[must_use]
pub fn as_written_if_false_if_true(
    selector: &MessageSelector,
    arguments: &[Expression],
) -> Option<(MessageSelector, Vec<Expression>)> {
    if !written_if_false_if_true(selector, arguments) {
        return None;
    }
    let MessageSelector::Keyword(parts) = selector else {
        return None;
    };
    let (if_true, if_false) = (parts[0].span, parts[1].span);
    let mut written: Vec<Expression> = arguments.to_vec();
    written.swap(0, 1);
    for argument in &mut written {
        if let Expression::Block(block) = argument {
            block.if_false_if_true_arm = false;
        }
    }
    Some((
        MessageSelector::Keyword(vec![
            KeywordPart::new(Construct::IfFalse.selector(), if_false),
            KeywordPart::new(Construct::IfTrue.selector(), if_true),
        ]),
        written,
    ))
}

/// The message that `selector` and `arguments` were written as, when a rewrite
/// of this pass that keeps the receiver changed it: the arms of an
/// `ifFalse:ifTrue:` swapped back ([`as_written_if_false_if_true`]) and a block
/// value in place of the block added for it ([`written_block_value`]). `None`
/// for any other send. For the readers that send or resolve the message itself,
/// which must not see the rewrite: codegen's dispatch and the type checker for
/// a receiver that is not a Boolean.
#[must_use]
pub fn send_as_written(
    selector: &MessageSelector,
    arguments: &[Expression],
) -> Option<WrittenSend> {
    let swapped = as_written_if_false_if_true(selector, arguments);
    if swapped.is_none() && !has_added_block(arguments) {
        return None;
    }
    let (selector, mut arguments) =
        swapped.unwrap_or_else(|| (selector.clone(), arguments.to_vec()));
    restore_block_values(&mut arguments);
    Some(WrittenSend {
        receiver: None,
        selector,
        arguments,
    })
}

/// Whether one of `arguments` is a block [`desugar_block_value_arms`] added.
#[must_use]
pub fn has_added_block(arguments: &[Expression]) -> bool {
    arguments
        .iter()
        .any(|a| matches!(a, Expression::Block(b) if written_block_value(b).is_some()))
}

/// The inverse of [`desugar_if_false_if_true`] and [`desugar_block_value_arms`]
/// on `expr`'s tree.
fn restore_block_arms(expr: &mut Expression) {
    walk_expression_mut(expr, &mut |node| {
        let Expression::MessageSend {
            receiver,
            selector,
            arguments,
            ..
        } = node
        else {
            return;
        };
        if let Some(written) = written_block_pair_send(receiver, arguments)
            .or_else(|| send_as_written(selector, arguments))
        {
            if let Some(written_receiver) = written.receiver {
                **receiver = written_receiver;
            }
            *selector = written.selector;
            *arguments = written.arguments;
        }
    });
}

/// The span of the empty body block [`desugar_unary_loops`] gives the unary
/// loop send spanning `send`: zero-width, at the send's end.
fn desugared_body_span(send: Span) -> Span {
    Span::new(send.end(), send.end())
}

/// Rewrites every unary loop send in `expr`'s tree (`[c] whileTrue`) as its
/// keyword loop with an empty body (`[c] whileTrue: []`), the body's span
/// marking it as added ([`desugared_body_span`]), and every literal `[b]
/// repeat` as `[true] whileTrue: [b]`, the condition's span marking it as
/// added. Idempotent.
pub fn desugar_unary_loops(expr: &mut Expression) {
    walk_expression_mut(expr, &mut |node| {
        if is_literal_repeat(node) {
            desugar_repeat(node);
            return;
        }
        let Some(keyword) = unary_loop_keyword(node) else {
            return;
        };
        if let Expression::MessageSend {
            selector,
            arguments,
            span,
            ..
        } = node
        {
            let body = desugared_body_span(*span);
            *selector = MessageSelector::Keyword(vec![KeywordPart::new(keyword, body)]);
            arguments.push(Expression::Block(Block::new(Vec::new(), Vec::new(), body)));
        }
    });
}

/// Rewrites the literal `[b] repeat` send `node` ([`is_literal_repeat`]) as
/// `[true] whileTrue: [b]`. The added condition block and its keyword are
/// zero-width at the start of the send ([`written_repeat`] reads that).
///
/// The block and its `true` share that one span. Span-keyed maps hold the
/// block's entry: the type checker records a node after its children, so the
/// block's type replaces its statement's (pinned by
/// `repeat_condition_block_keeps_its_block_type`), and no reader looks up the
/// added `true` itself (codegen lowers it as the literal atom).
fn desugar_repeat(node: &mut Expression) {
    let Expression::MessageSend {
        receiver,
        selector,
        arguments,
        span,
        ..
    } = node
    else {
        return;
    };
    let added = Span::new(span.start(), span.start());
    let condition = Expression::Block(Block::new(
        Vec::new(),
        vec![ExpressionStatement::bare(Expression::Identifier(
            Identifier::new("true", added),
        ))],
        added,
    ));
    let body = std::mem::replace(receiver.as_mut(), condition);
    *selector = MessageSelector::Keyword(vec![KeywordPart::new(
        Construct::WhileTrue.selector(),
        added,
    )]);
    arguments.push(body);
}

/// Whether a send of `selector` to `receiver` with `arguments` is a `repeat`
/// [`desugar_unary_loops`] canonicalised (BT-4589): a `whileTrue:` whose
/// receiver is the zero-width, parameterless `[true]` block the pass adds (no
/// parsed block is zero-width). The one test for "this loop was written
/// `repeat`": the restore below and the diagnostics that name the selector as
/// written read it.
#[must_use]
pub fn written_repeat(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
) -> bool {
    let MessageSelector::Keyword(parts) = selector else {
        return false;
    };
    let ([part], [_]) = (parts.as_slice(), arguments) else {
        return false;
    };
    part.keyword == Construct::WhileTrue.selector()
        && matches!(receiver, Expression::Block(b) if b.span.is_empty())
        && is_constant_condition_block(receiver, "true")
}

/// Whether `node` is the parameterless block `[name]`, one bare identifier: the
/// condition of a loop that never ends by its condition (`[true] whileTrue:`,
/// `[false] whileFalse:`).
#[must_use]
pub fn is_constant_condition_block(node: &Expression, name: &str) -> bool {
    matches!(
        node,
        Expression::Block(b) if b.parameters.is_empty()
            && matches!(
                b.body.as_slice(),
                [stmt] if matches!(&stmt.expression, Expression::Identifier(id) if id.name == name)
            )
    )
}

/// The selector a send of `selector` to `receiver` with `arguments` was
/// written as: `repeat` for a loop [`written_repeat`] reads, the unary loop
/// for one [`written_unary_loop`] reads, the two-block send for one
/// [`written_block_pair_send`] reads, else `selector` itself. The one helper
/// diagnostics use to name a canonicalised send as written.
#[must_use]
pub fn selector_as_written(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
) -> ecow::EcoString {
    if written_repeat(receiver, selector, arguments) {
        return "repeat".into();
    }
    if let Some(written) = written_block_pair_send(receiver, arguments) {
        return written.selector.name();
    }
    if written_if_false_if_true(selector, arguments) {
        return IF_FALSE_IF_TRUE.into();
    }
    match written_unary_loop(selector, arguments) {
        Some(unary) => unary.into(),
        None => selector.name(),
    }
}

/// The unary selector a send of `selector` with `arguments` was written as,
/// when it is a keyword loop [`desugar_unary_loops`] produced: its one
/// argument is the empty, parameterless, zero-width block the pass adds (no
/// parsed block is zero-width: a `[]` literal spans its brackets). `None` for
/// any other send, a written `[c] whileTrue: []` included.
///
/// The one test for "this loop was written unary": the restore below and the
/// diagnostics that name the selector as written read it.
#[must_use]
pub fn written_unary_loop(
    selector: &MessageSelector,
    arguments: &[Expression],
) -> Option<&'static str> {
    let MessageSelector::Keyword(parts) = selector else {
        return None;
    };
    let [part] = parts.as_slice() else {
        return None;
    };
    let &(unary, _) = UNARY_LOOPS.iter().find(|(_, k)| part.keyword == *k)?;
    matches!(
        arguments,
        [Expression::Block(b)] if b.body.is_empty() && b.parameters.is_empty() && b.span.is_empty()
    )
    .then_some(unary)
}

/// Whether `method`'s body holds a loop [`desugar_unary_loops`] produced
/// ([`written_unary_loop`]) or a send whose blocks it rewrote
/// ([`send_as_written`]): the scan that lets a reflection caller
/// with nothing peeled skip the restoring clone.
#[must_use]
pub fn method_has_desugared_send(method: &MethodDefinition) -> bool {
    let mut found = false;
    for stmt in &method.body {
        if found {
            break;
        }
        walk_expression(&stmt.expression, &mut |node| {
            if found {
                return;
            }
            if let Expression::MessageSend {
                receiver,
                selector,
                arguments,
                ..
            } = node
            {
                found = found
                    || written_unary_loop(selector, arguments).is_some()
                    || written_repeat(receiver, selector, arguments)
                    || written_block_pair_send(receiver, arguments).is_some()
                    || send_as_written(selector, arguments).is_some();
            }
        });
    }
    found
}

/// The inverse of [`desugar_unary_loops`] on `expr`'s tree: a keyword loop
/// whose body is the empty block the pass added ([`written_unary_loop`])
/// becomes the unary send again, and a `whileTrue:` whose condition the pass
/// added ([`written_repeat`]) becomes `<body> repeat`.
fn restore_unary_loops(expr: &mut Expression) {
    restore_block_arms(expr);
    walk_expression_mut(expr, &mut |node| {
        let Expression::MessageSend {
            receiver,
            selector,
            arguments,
            ..
        } = node
        else {
            return;
        };
        if written_repeat(receiver, selector, arguments) {
            if let Some(body) = arguments.pop() {
                **receiver = body;
                *selector = MessageSelector::Unary("repeat".into());
            }
            return;
        }
        if let Some(unary) = written_unary_loop(selector, arguments) {
            arguments.clear();
            *selector = MessageSelector::Unary(unary.into());
        }
    });
}

/// [`restore_unary_loops`] over every root of `module`: the normalised tree
/// with only its operand parentheses peeled, for a reader that indexes sends
/// by the selector as written (the send index, `method_source_walker`).
pub fn restore_unary_loops_in_module(module: &mut Module) {
    for_each_root_mut(module, &mut |_, root| restore_unary_loops(root));
}

/// The span of the first send in `expr`'s tree that [`desugar_unary_loops`],
/// [`desugar_block_value_arms`] or [`desugar_if_false_if_true`] would
/// rewrite, or `None`.
fn expr_first_uncanonical_send(expr: &Expression) -> Option<Span> {
    let cascade_firsts = cascade_first_sends(expr);
    let mut found = None;
    walk_expression(expr, &mut |node| {
        let uncanonical = is_uncanonicalised_loop(node)
            || ((is_literal_if_false_if_true(node) || block_value_arm(node).is_some())
                && !cascade_firsts.contains(&node.span()));
        if found.is_none() && uncanonical {
            found = Some(node.span());
        }
    });
    found
}

/// `true` if the canonicalising pass ([`peel_operand_parens`]) would change
/// `module`: a parenthesised send operand, a unary loop, a literal
/// `ifFalse:ifTrue:` or a block value next to a writing block. The cheap scan a caller holding a shared reference runs
/// before cloning.
#[must_use]
pub fn needs_normalising(module: &Module) -> bool {
    let mut found = false;
    for_each_root(module, &mut |_, root| {
        found = found || expr_needs_normalising(root);
    });
    found
}

/// [`needs_normalising`] for one expression tree (the REPL entries).
#[must_use]
pub fn expr_needs_normalising(expr: &Expression) -> bool {
    expr_has_parenthesised_operand(expr) || expr_first_uncanonical_send(expr).is_some()
}

/// Puts back, in `method`'s body, the operand parentheses `peeled` recorded
/// removing from it (its own [`PeelScope::of_method`] scope): the inverse of
/// the peel on the method's tree, so `unparse_method` of the result is the
/// method's text as written, unary loops included. Idempotent.
pub fn restore_operand_parens(method: &mut MethodDefinition, peeled: &PeeledParens) {
    restore_operand_parens_in_scope(method, peeled, PeelScope::of_method(method));
}

/// [`restore_operand_parens`] from the entries of `scope` rather than the
/// method's own: for a method built from a block (a `ClassBuilder` block
/// method), whose operands were recorded in the scope the block sits in.
pub fn restore_operand_parens_in_scope(
    method: &mut MethodDefinition,
    peeled: &PeeledParens,
    scope: PeelScope,
) {
    // The inverse of the peel, in reverse order: the unary loops (which need
    // no record), then the operand parentheses.
    for stmt in &mut method.body {
        restore_unary_loops(&mut stmt.expression);
    }
    if peeled.is_empty() {
        return;
    }
    for stmt in &mut method.body {
        visit_operands_mut(&mut stmt.expression, &mut |operand| {
            restore_operand(operand, scope, peeled);
        });
    }
}

/// `true` if `module` has a send operand [`peel_operand_parens`] would
/// unwrap. Not the whole pass: it ignores the unary loops the pass also
/// canonicalises. To decide whether to clone, use [`needs_normalising`].
#[must_use]
pub fn has_parenthesised_operand(module: &Module) -> bool {
    first_parenthesised_operand(module).is_some()
}

/// `true` if `expr` has a send operand [`peel_operand_parens_expr_recording`]
/// would unwrap (unary loops not included: see [`expr_needs_normalising`]).
#[must_use]
pub fn expr_has_parenthesised_operand(expr: &Expression) -> bool {
    expr_first_parenthesised_operand(expr).is_some()
}

/// The span of the first send operand in `module` that
/// [`peel_operand_parens`] would peel, in root order then walk order; `None`
/// when `module` is canonical.
#[must_use]
pub fn first_parenthesised_operand(module: &Module) -> Option<Span> {
    let mut found = None;
    for_each_root(module, &mut |_, root| {
        if found.is_none() {
            found = expr_first_parenthesised_operand(root);
        }
    });
    found
}

/// [`first_parenthesised_operand`] for one expression tree.
#[must_use]
pub fn expr_first_parenthesised_operand(expr: &Expression) -> Option<Span> {
    let mut found = None;
    visit_operands(expr, &mut |operand| {
        if found.is_none() && is_peelable(operand) {
            found = Some(operand.span());
        }
    });
    found
}

/// The normalisation invariant (BT-4232), for tests: panics unless every send
/// operand of `module` is canonical — no `Parenthesized` wrapper other than
/// the ones [`peel_operand_parens`] deliberately keeps (`(super)`, and the
/// cascade's folded first send, which is not an operand) — and no unary loop
/// the pass canonicalises is left (`[c] whileTrue`, BT-4313).
///
/// Codegen and analysis match send operands directly, without peeling, on
/// the strength of this invariant. Codegen's module entry and the REPL
/// assembler call it under `#[cfg(test)]` (the gate is the caller's, so the
/// check costs nothing outside test builds), so a driver that reaches the
/// generator without running the pass fails the codegen tests instead of
/// silently compiling `(e) foo` differently from `e foo`.
///
/// # Panics
///
/// When a send operand of `module` is still parenthesised, or a unary loop
/// was not canonicalised; the message names `context` (the entry that broke
/// the invariant) and the node's span.
pub fn assert_operands_normalised(module: &Module, context: &str) {
    let mut unary_loop = None;
    for_each_root(module, &mut |_, root| {
        unary_loop = unary_loop.or_else(|| expr_first_uncanonical_send(root));
    });
    assert_no_unary_loop(unary_loop, context);
    if let Some(span) = first_parenthesised_operand(module) {
        panic!(
            "{context}: send operand at {}..{} is still `Parenthesized`; \
             run `ast::normalize::peel_operand_parens` before this point (BT-4059)",
            span.start(),
            span.end()
        );
    }
}

/// [`assert_operands_normalised`] for expressions (the REPL entries).
///
/// # Panics
///
/// When a send operand in `expressions` is still parenthesised, or a unary
/// loop was not canonicalised.
pub fn assert_expr_operands_normalised(expressions: &[Expression], context: &str) {
    assert_no_unary_loop(
        expressions.iter().find_map(expr_first_uncanonical_send),
        context,
    );
    if let Some(span) = expressions
        .iter()
        .find_map(expr_first_parenthesised_operand)
    {
        panic!(
            "{context}: send operand at {}..{} is still `Parenthesized`; \
             run `ast::normalize::peel_operand_parens_expr` before this point (BT-4059)",
            span.start(),
            span.end()
        );
    }
}

/// Panics naming `context` when `unary_loop` (a unary loop send's span) is set.
fn assert_no_unary_loop(unary_loop: Option<Span>, context: &str) {
    if let Some(span) = unary_loop {
        panic!(
            "{context}: unary loop or `ifFalse:ifTrue:` send at {}..{} was not \
             canonicalised; run `ast::normalize::peel_operand_parens` before this \
             point (BT-4313, BT-4991)",
            span.start(),
            span.end()
        );
    }
}

/// `true` if `operand` is a `Parenthesized` wrapper the pass removes: any
/// wrapper whose innermost node is not `super`.
fn is_peelable(operand: &Expression) -> bool {
    matches!(operand, Expression::Parenthesized { .. })
        && !matches!(operand.unwrap_parens(), Expression::Super(_))
}

/// The node the normalised tree holds in place of `operand`, a send operand
/// (receiver or argument) of the parsed module: its innermost
/// non-`Parenthesized` node when the pass peels it, `operand` itself
/// otherwise (`(super)`, or no wrapper at all).
///
/// For a reader that walks the parsed tree (the language service's position
/// lookups, BT-4237) but matches an operand's shape the way analysis does,
/// so `(self) foo` resolves like `self foo` while `(super) foo` stays an
/// ordinary send.
#[must_use]
pub fn canonical_operand(operand: &Expression) -> &Expression {
    if is_peelable(operand) {
        operand.unwrap_parens()
    } else {
        operand
    }
}

/// A throwaway node to swap into a slot while its content is moved.
fn placeholder() -> Expression {
    Expression::Error {
        message: "".into(),
        span: Span::default(),
    }
}

/// Replaces `operand` by its innermost non-`Parenthesized` node, when
/// [`is_peelable`], recording the removed wrappers' spans in `record` under
/// `scope`.
fn peel_operand(operand: &mut Expression, scope: PeelScope, record: &mut PeeledParens) {
    if !is_peelable(operand) {
        return;
    }
    let mut layers = Vec::new();
    while let Expression::Parenthesized { expression, span } = operand {
        layers.push(*span);
        let inner = std::mem::replace(expression.as_mut(), placeholder());
        *operand = inner;
    }
    // Peeled outermost first; restored innermost first.
    layers.reverse();
    record.record((scope, operand.span()), layers);
}

/// Re-wraps `operand` in the layers recorded for its span in `scope`. A
/// `Parenthesized` operand was never peeled (a recorded node is the innermost
/// one), so it is left alone, which also makes a second restore a no-op.
fn restore_operand(operand: &mut Expression, scope: PeelScope, peeled: &PeeledParens) {
    if matches!(operand, Expression::Parenthesized { .. }) {
        return;
    }
    let Some(layers) = peeled.layers_of(scope, operand.span()) else {
        return;
    };
    for &span in layers {
        let inner = std::mem::replace(operand, placeholder());
        *operand = Expression::Parenthesized {
            expression: Box::new(inner),
            span,
        };
    }
}

/// Calls `f` on every root expression of `module`, with its [`PeelScope`]:
/// module-level statements and every state initialiser
/// ([`PeelScope::Module`]), and every method body statement (class,
/// class-side, standalone and protocol provisions) under its method.
fn for_each_root(module: &Module, f: &mut dyn FnMut(PeelScope, &Expression)) {
    let method_body = |method: &MethodDefinition, f: &mut dyn FnMut(PeelScope, &Expression)| {
        let scope = PeelScope::of_method(method);
        for stmt in &method.body {
            f(scope, &stmt.expression);
        }
    };
    for stmt in &module.expressions {
        f(PeelScope::Module, &stmt.expression);
    }
    for class in &module.classes {
        for decl in &class.state {
            if let Some(default) = &decl.default_value {
                f(PeelScope::Module, default);
            }
        }
        for method in class.methods.iter().chain(&class.class_methods) {
            method_body(method, f);
        }
    }
    for standalone in &module.method_definitions {
        method_body(&standalone.method, f);
    }
    for protocol in &module.protocols {
        for method in &protocol.provided_methods {
            method_body(method, f);
        }
    }
}

/// The mutable counterpart of [`for_each_root`]; the two enumerate the same
/// roots with the same scopes, which
/// `roots_agree_between_shared_and_mutable_walks` asserts.
pub(crate) fn for_each_root_mut(
    module: &mut Module,
    f: &mut dyn FnMut(PeelScope, &mut Expression),
) {
    let method_body = |method: &mut MethodDefinition,
                       f: &mut dyn FnMut(PeelScope, &mut Expression)| {
        let scope = PeelScope::of_method(method);
        for stmt in &mut method.body {
            f(scope, &mut stmt.expression);
        }
    };
    for stmt in &mut module.expressions {
        f(PeelScope::Module, &mut stmt.expression);
    }
    for class in &mut module.classes {
        for decl in &mut class.state {
            if let Some(default) = &mut decl.default_value {
                f(PeelScope::Module, default);
            }
        }
        for method in class.methods.iter_mut().chain(&mut class.class_methods) {
            method_body(method, f);
        }
    }
    for standalone in &mut module.method_definitions {
        method_body(&mut standalone.method, f);
    }
    for protocol in &mut module.protocols {
        for method in &mut protocol.provided_methods {
            method_body(method, f);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_helpers::test_support::parse_bt;
    use crate::unparse::unparse_module;

    fn peeled(source: &str) -> Module {
        let mut module = parse_bt(source);
        peel_operand_parens(&mut module);
        module
    }

    fn first_expr(module: &Module) -> &Expression {
        &module.expressions[0].expression
    }

    #[test]
    fn peels_receivers_and_arguments_of_every_selector_shape() {
        for (src, expected) in [
            ("(self) foo", "self foo"),
            ("((C)) + 1", "C + 1"),
            ("(C) add: (3) to: ((4))", "C add: 3 to: 4"),
            ("(x) + (y)", "x + y"),
            ("#(1, 2) do: ([:k | k])", "#(1, 2) do: [:k | k]"),
        ] {
            let module = peeled(src);
            assert!(!has_parenthesised_operand(&module), "{src}");
            assert_eq!(unparse_module(&module).trim(), expected, "{src}");
        }
    }

    #[test]
    fn canonical_operand_is_the_node_the_peel_leaves() {
        for (src, keeps_wrapper) in [
            ("(self) foo", false),
            ("((x)) foo", false),
            ("x foo", false),
            ("(super) foo", true),
            ("((super)) foo", true),
        ] {
            let module = parse_bt(src);
            let Expression::MessageSend { receiver, .. } = first_expr(&module) else {
                panic!("expected a send: {src}");
            };
            let canonical = canonical_operand(receiver);
            assert_eq!(
                matches!(canonical, Expression::Parenthesized { .. }),
                keeps_wrapper,
                "{src}"
            );
            let peeled = peeled(src);
            let Expression::MessageSend {
                receiver: peeled_receiver,
                ..
            } = first_expr(&peeled)
            else {
                panic!("expected a send: {src}");
            };
            assert_eq!(canonical, peeled_receiver.as_ref(), "{src}");
        }
    }

    #[test]
    fn normalised_borrows_a_canonical_module_and_peels_a_clone_otherwise() {
        let canonical = parse_bt("x foo. (y bar)");
        assert!(matches!(
            normalised(&canonical).into_cow(),
            Cow::Borrowed(_)
        ));

        let raw = parse_bt("(x) foo: (1)");
        let module = normalised(&raw);
        assert!(matches!(module.clone().into_cow(), Cow::Owned(_)));
        assert!(!has_parenthesised_operand(&module));
        assert_eq!(unparse_module(&module).trim(), "x foo: 1");
        // The input is untouched.
        assert!(has_parenthesised_operand(&raw));
    }

    #[test]
    fn peels_cascade_target_and_message_arguments_but_not_the_folded_first_send() {
        let module = peeled("(x) foo: (1); bar: (2)");
        assert_eq!(unparse_module(&module).trim(), "x foo: 1; bar: 2");

        // `(a foo); bar` cascades onto the result of `a foo`, so the wrapper
        // around the folded first send stays.
        let module = peeled("(a foo); bar");
        let Expression::Cascade { receiver, .. } = first_expr(&module) else {
            panic!("expected a cascade");
        };
        assert!(matches!(
            receiver.as_ref(),
            Expression::Parenthesized { .. }
        ));
    }

    #[test]
    fn keeps_a_parenthesised_super_receiver() {
        let module = peeled("Object subclass: A\n  foo => ((super)) foo\n");
        let body = &module.classes[0].methods[0].body;
        let Expression::MessageSend { receiver, .. } = &body[0].expression else {
            panic!("expected a send");
        };
        assert!(matches!(
            receiver.as_ref(),
            Expression::Parenthesized { .. }
        ));
        assert!(!has_parenthesised_operand(&module));
    }

    #[test]
    fn leaves_statements_and_assignment_values_untouched() {
        let module = peeled("(x foo)\ny := (3 + (4))\n^ (z)");
        let [s0, s1, s2] = module.expressions.as_slice() else {
            panic!("expected three statements");
        };
        // A parenthesised statement keeps its wrapper; its own send operands
        // are peeled.
        assert!(matches!(s0.expression, Expression::Parenthesized { .. }));
        let Expression::Assignment { value, .. } = &s1.expression else {
            panic!("expected an assignment");
        };
        let Expression::Parenthesized { expression, .. } = value.as_ref() else {
            panic!("assignment value keeps its wrapper");
        };
        let Expression::MessageSend { arguments, .. } = expression.as_ref() else {
            panic!("expected a send");
        };
        assert!(matches!(arguments[0], Expression::Literal(..)));
        let Expression::Return { value, .. } = &s2.expression else {
            panic!("expected a return");
        };
        assert!(matches!(value.as_ref(), Expression::Parenthesized { .. }));
    }

    #[test]
    fn keeps_the_inner_span() {
        let module = peeled("(x) foo");
        let Expression::MessageSend { receiver, .. } = first_expr(&module) else {
            panic!("expected a send");
        };
        assert_eq!(receiver.span().start(), 1);
        assert_eq!(receiver.span().end(), 2);
    }

    #[test]
    fn reaches_blocks_initialisers_match_arms_and_every_method_kind() {
        let source = "Object subclass: A
  state: s = (1) + (2)
  foo => [:b | (b) + 1] value: 2
  bar => 3 match: [n -> (n) + 1]
  class baz => (self) foo

A >> qux => (self) bar

Protocol define: P
  pro => (self) foo
";
        let mut module = parse_bt(source);
        assert!(has_parenthesised_operand(&module));
        peel_operand_parens(&mut module);
        assert!(!has_parenthesised_operand(&module), "{module:#?}");
    }

    #[test]
    fn is_idempotent() {
        let source = "Object subclass: A
  foo => ((self) bar: ((1) + (2))) baz; qux: ((3))
  bar => (super) foo
";
        let once = peeled(source);
        let mut twice = once.clone();
        peel_operand_parens(&mut twice);
        assert_eq!(once, twice);
    }

    #[test]
    fn has_parenthesised_operand_is_false_for_canonical_modules() {
        assert!(!has_parenthesised_operand(&parse_bt(
            "x foo\n(y bar)\nz := (3)"
        )));
        assert!(has_parenthesised_operand(&parse_bt("x foo: (y)")));
    }

    /// The methods of `source`'s first class, peeled with a record, each
    /// restored from it, next to the raw parse's.
    fn restored_and_raw(source: &str) -> Vec<(MethodDefinition, MethodDefinition)> {
        let raw = parse_bt(source);
        let mut peeled = raw.clone();
        let record = peel_operand_parens_recording(&mut peeled);
        assert!(!has_parenthesised_operand(&peeled));
        peeled.classes[0]
            .methods
            .iter()
            .zip(&raw.classes[0].methods)
            .map(|(method, raw_method)| {
                let mut restored = method.clone();
                restore_operand_parens(&mut restored, &record);
                (restored, raw_method.clone())
            })
            .collect()
    }

    const NESTED_SOURCE: &str = "Object subclass: A
  summed: a => (a * 2) + 1
  m => (self) foo
  n => ((x)) foo: (((1))) bar: [:b | (b) + ((2))]
  c => (x) foo: (1); bar: ((2)); baz
  f => (a foo); bar
  s => ((super)) foo: (3)
  st => y := (x)
";

    #[test]
    fn restore_gives_back_the_tree_as_parsed() {
        for (restored, raw) in restored_and_raw(NESTED_SOURCE) {
            assert_eq!(restored, raw);
        }
    }

    #[test]
    fn restore_is_idempotent() {
        let mut peeled = parse_bt(NESTED_SOURCE);
        let record = peel_operand_parens_recording(&mut peeled);
        assert!(!record.is_empty());
        for method in &peeled.classes[0].methods {
            let mut once = method.clone();
            restore_operand_parens(&mut once, &record);
            let mut twice = once.clone();
            restore_operand_parens(&mut twice, &record);
            assert_eq!(once, twice);
        }
    }

    #[test]
    fn restore_with_an_empty_record_changes_nothing() {
        let mut peeled = parse_bt(NESTED_SOURCE);
        peel_operand_parens(&mut peeled);
        for method in &peeled.classes[0].methods {
            let mut restored = method.clone();
            restore_operand_parens(&mut restored, &PeeledParens::default());
            assert_eq!(&restored, method);
        }
    }

    #[test]
    fn records_one_entry_per_peeled_operand_with_every_layer() {
        let mut module = parse_bt("((x)) foo: (1)");
        let record = peel_operand_parens_recording(&mut module);
        assert_eq!(record.len(), 2);
        // `((x))`: the inner node `x` at 2..3 was wrapped by 1..4, then 0..5.
        assert_eq!(
            record.layers_of(PeelScope::Module, Span::new(2, 3)),
            Some(&vec![Span::new(1, 4), Span::new(0, 5)])
        );
    }

    #[test]
    fn first_parenthesised_operand_names_the_wrapper_span() {
        // `x foo: (y)`: the wrapper spans bytes 7..10.
        let span = first_parenthesised_operand(&parse_bt("x foo: (y)")).expect("an operand");
        assert_eq!((span.start(), span.end()), (7, 10));
        assert_eq!(first_parenthesised_operand(&peeled("x foo: (y)")), None);
        // The positions the pass keeps are not reported.
        assert_eq!(
            first_parenthesised_operand(&parse_bt("(a foo); bar\n(x)\nz := (3)")),
            None
        );
    }

    #[test]
    #[should_panic(expected = "still `Parenthesized`")]
    fn the_invariant_check_rejects_an_unnormalised_module() {
        assert_operands_normalised(&parse_bt("(self) foo"), "test");
    }

    #[test]
    #[should_panic(expected = "still `Parenthesized`")]
    fn the_expression_invariant_check_rejects_an_unnormalised_expression() {
        let module = parse_bt("3 + (4)");
        assert_expr_operands_normalised(&[first_expr(&module).clone()], "test");
    }

    #[test]
    fn the_invariant_check_accepts_a_normalised_module() {
        let module = peeled(
            "Object subclass: A\n  foo => ((self) bar: (1)); baz: (2)\n  bar => (super) foo\n",
        );
        assert_operands_normalised(&module, "test");
        assert_expr_operands_normalised(
            &module
                .expressions
                .iter()
                .map(|s| s.expression.clone())
                .collect::<Vec<_>>(),
            "test",
        );
    }

    #[test]
    fn roots_agree_between_shared_and_mutable_walks() {
        let mut module = parse_bt(
            "Object subclass: A\n  state: s = 1\n  foo => 3\n  class bar => 4\nA >> baz => 5\nProtocol define: P\n  pro => 6\n7",
        );
        let mut shared = Vec::new();
        for_each_root(&module, &mut |scope, e| shared.push((scope, e.clone())));
        let mut mutable = Vec::new();
        for_each_root_mut(&mut module, &mut |scope, e| {
            mutable.push((scope, e.clone()));
        });
        assert_eq!(shared.len(), 6);
        assert_eq!(shared, mutable);
        let module_level = shared
            .iter()
            .filter(|(scope, _)| *scope == PeelScope::Module)
            .count();
        // `s = 1` and `7`; the four method bodies are scoped to their method.
        assert_eq!(module_level, 2);
    }

    /// A class source and a protocol source (another file) in which the
    /// class method's bare operand `x` and the provision's parenthesised
    /// `(x)` have the same byte span.
    fn colliding_sources() -> (String, String) {
        let protocol = format!(
            "// {}\nProtocol define: P\n  pro: x => (x) + 1\n",
            "=".repeat(60)
        );
        let target = protocol.find("(x)").unwrap() + 1;
        let body = "Object subclass: C\n  foo: x => x + 1\n";
        let base = body.find("=> x").unwrap() + 3;
        let pad = format!("//{}\n", "-".repeat(target - base - 3));
        let class = format!("{pad}{body}");
        assert_eq!(class.find("=> x").unwrap() + 3, target);
        (class, protocol)
    }

    #[test]
    fn restore_is_scoped_to_the_method_it_was_peeled_from() {
        let (class_src, protocol_src) = colliding_sources();
        let mut class = parse_bt(&class_src);
        let mut protocol = parse_bt(&protocol_src);
        // As codegen does for a flattened module: one record for both files.
        let mut record = peel_operand_parens_recording(&mut class);
        record.extend(peel_operand_parens_recording(&mut protocol));
        assert_eq!(record.len(), 1);

        let mut foo = class.classes[0].methods[0].clone();
        restore_operand_parens(&mut foo, &record);
        assert_eq!(crate::unparse::unparse_method(&foo), "foo: x => x + 1");
        let mut pro = protocol.protocols[0].provided_methods[0].clone();
        restore_operand_parens(&mut pro, &record);
        assert_eq!(crate::unparse::unparse_method(&pro), "pro: x => (x) + 1");
    }

    #[test]
    fn recording_never_overwrites_an_entry() {
        let key = (PeelScope::Module, Span::new(5, 6));
        let mut record = PeeledParens::default();
        record.record(key, vec![Span::new(4, 7)]);
        let mut other = PeeledParens::default();
        other.record(key, vec![Span::new(3, 8)]);
        record.extend(other);
        assert_eq!(record.layers_of(key.0, key.1), Some(&vec![Span::new(4, 7)]));
    }

    // --- BT-4313: unary loops ---

    const UNARY_LOOP_SOURCE: &str = "Object subclass: A
  t => [x := x + 1. x < 3] whileTrue
  f => ([x foo]) whileFalse
  n => [[y bar] whileTrue. y < 2] whileFalse. z := [false] whileTrue
  k => [x < 3] whileTrue: []
  o => b whileTrue
  p => [:x | x] whileTrue
";

    #[test]
    fn unary_loops_become_the_keyword_loop_with_an_empty_body() {
        let module = peeled(UNARY_LOOP_SOURCE);
        assert!(!needs_normalising(&module));
        let methods = &module.classes[0].methods;
        let text = |i: usize| crate::unparse::unparse_method(&methods[i]);
        assert!(text(0).contains("whileTrue: []"), "{}", text(0));
        assert!(text(1).contains("[x foo] whileFalse: []"), "{}", text(1));
        assert_eq!(text(2).matches(": []").count(), 3, "{}", text(2));
        // A non-literal receiver is an ordinary send.
        assert!(text(4).trim_end().ends_with("b whileTrue"), "{}", text(4));
        // So is a receiver with parameters: it is no loop condition.
        assert!(
            text(5).trim_end().ends_with("[:x | x] whileTrue"),
            "{}",
            text(5)
        );
        let mut unary = 0;
        walk_expression(&methods[0].body[0].expression, &mut |node| {
            if let Expression::MessageSend {
                arguments, span, ..
            } = node
                && let [Expression::Block(body)] = arguments.as_slice()
            {
                assert_eq!(body.span, desugared_body_span(*span));
                unary += 1;
            }
        });
        assert_eq!(unary, 1);
    }

    #[test]
    fn unary_loops_are_detected_and_the_pass_is_idempotent() {
        assert!(needs_normalising(&parse_bt("[x] whileTrue")));
        assert!(needs_normalising(&parse_bt("[x] whileFalse")));
        assert!(!needs_normalising(&parse_bt(
            "[x] whileTrue: []\nb whileTrue"
        )));
        let once = peeled(UNARY_LOOP_SOURCE);
        let mut twice = once.clone();
        peel_operand_parens(&mut twice);
        assert_eq!(once, twice);
    }

    #[test]
    fn restore_gives_back_unary_loops_as_written() {
        for (restored, raw) in restored_and_raw(UNARY_LOOP_SOURCE) {
            assert_eq!(restored, raw);
        }
    }

    // --- BT-4589: `repeat` ---

    const REPEAT_SOURCE: &str = "Object subclass: A
  r => [x := x + 1. x >= 3 ifTrue: [^x]] repeat
  p => ([x foo]) repeat
  n => [[y bar] repeat] repeat. z := [nil] repeat
  w => [true] whileTrue: [x foo]
  o => b repeat
  q => [:x | x] repeat
";

    #[test]
    fn repeat_becomes_while_true_with_a_true_condition() {
        let module = peeled(REPEAT_SOURCE);
        assert!(!needs_normalising(&module));
        let methods = &module.classes[0].methods;
        let text = |i: usize| crate::unparse::unparse_method(&methods[i]);
        for i in 0..2 {
            assert!(
                text(i).contains("[true]") && text(i).contains("whileTrue:"),
                "{}",
                text(i)
            );
            assert!(!text(i).contains("repeat"), "{}", text(i));
        }
        assert_eq!(text(2).matches("whileTrue:").count(), 3, "{}", text(2));
        // A non-literal receiver, or one with parameters, is an ordinary send.
        assert!(text(4).trim_end().ends_with("b repeat"), "{}", text(4));
        assert!(
            text(5).trim_end().ends_with("[:x | x] repeat"),
            "{}",
            text(5)
        );
        // Only the loops the pass wrote are read back as `repeat`: a written
        // `[true] whileTrue:` is not.
        let written = |i: usize| {
            let mut found = 0;
            walk_expression(&methods[i].body[0].expression, &mut |node| {
                if let Expression::MessageSend {
                    receiver,
                    selector,
                    arguments,
                    ..
                } = node
                {
                    found += usize::from(written_repeat(receiver, selector, arguments));
                }
            });
            found
        };
        assert_eq!(
            (0..4).map(written).collect::<Vec<_>>(),
            vec![1, 1, 2, 0],
            "{module:?}"
        );
    }

    #[test]
    fn repeat_is_detected_and_the_pass_is_idempotent() {
        assert!(needs_normalising(&parse_bt("[x] repeat")));
        assert!(!needs_normalising(&parse_bt("b repeat\n[:x | x] repeat")));
        let once = peeled(REPEAT_SOURCE);
        let mut twice = once.clone();
        peel_operand_parens(&mut twice);
        assert_eq!(once, twice);
    }

    /// The added condition block and its `true` share one zero-width span;
    /// the type map holds the block's type there, the same type a written
    /// `[true]` condition gets.
    #[test]
    fn repeat_condition_block_keeps_its_block_type() {
        use crate::semantic_analysis::ClassHierarchy;
        use crate::semantic_analysis::type_checker::infer_types;
        let condition_type = |source: &str| {
            let module = peeled(source);
            let types = infer_types(&module, &ClassHierarchy::with_builtins(), None);
            let Expression::MessageSend { receiver, .. } = first_expr(&module) else {
                panic!("expected a send: {source}");
            };
            types.get(receiver.span()).cloned()
        };
        let canonical = condition_type("[3 printString] repeat");
        assert!(
            canonical.is_some(),
            "no type recorded for the condition block"
        );
        assert_eq!(
            canonical,
            condition_type("[true] whileTrue: [3 printString]")
        );
    }

    #[test]
    fn restore_gives_back_repeat_as_written() {
        for (restored, raw) in restored_and_raw(REPEAT_SOURCE) {
            assert_eq!(restored, raw);
        }
    }
    // === `ifFalse:ifTrue:` (BT-4991) ===

    const IF_FALSE_IF_TRUE_SOURCE: &str = "Object subclass: A
  lit => true ifFalse: [1] ifTrue: [2]
  nested => (x ifFalse: [a ifFalse: [1] ifTrue: [2]] ifTrue: [3]) foo
  inLoop => #(1) do: [:e | e ifFalse: [^1] ifTrue: [2]]
  nonLiteral: f and: g => x ifFalse: f ifTrue: g
  mixed: f => x ifFalse: [1] ifTrue: f
  mixedOther: f => x ifFalse: (self make: f) ifTrue: [^2]
  canonical => x ifTrue: [2] ifFalse: [1]
";

    #[test]
    fn if_false_if_true_with_literal_blocks_is_canonicalised_to_if_true_if_false() {
        let module = peeled("true ifFalse: [1] ifTrue: [2]");
        assert_eq!(
            unparse_module(&module).trim(),
            "true ifTrue: [2] ifFalse: [1]"
        );
        // The same tree the canonical spelling parses to, up to spans.
        let canonical = parse_bt("true ifTrue: [2] ifFalse: [1]");
        let (
            Expression::MessageSend { selector: a, .. },
            Expression::MessageSend { selector: b, .. },
        ) = (first_expr(&module), first_expr(&canonical))
        else {
            panic!("expected sends");
        };
        assert_eq!(a.name(), b.name());
    }

    #[test]
    fn if_false_if_true_with_no_literal_argument_stays_a_plain_send() {
        let src = "x ifFalse: f ifTrue: g";
        let module = peeled(src);
        assert_eq!(unparse_module(&module).trim(), src);
        assert!(!needs_normalising(&module));
    }

    /// BT-7184: one literal block is enough, whatever the other argument is.
    #[test]
    fn if_false_if_true_with_one_literal_block_is_canonicalised_too() {
        for (src, canonical) in [
            ("x ifFalse: [^1] ifTrue: g", "x ifTrue: g ifFalse: [^1]"),
            ("x ifFalse: f ifTrue: [2]", "x ifTrue: [2] ifFalse: f"),
            (
                "x ifFalse: [1] ifTrue: (y foo)",
                "x ifTrue: y foo ifFalse: [1]",
            ),
        ] {
            let module = peeled(src);
            assert_eq!(unparse_module(&module).trim(), canonical, "{src}");
            assert!(!needs_normalising(&module), "{src}");
            let Expression::MessageSend {
                receiver,
                selector,
                arguments,
                ..
            } = first_expr(&module)
            else {
                panic!("expected a send: {src}");
            };
            assert_eq!(
                selector_as_written(receiver, selector, arguments),
                "ifFalse:ifTrue:",
                "{src}"
            );
            assert!(expr_needs_normalising(first_expr(&parse_bt(src))), "{src}");
        }
    }

    #[test]
    fn if_false_if_true_the_inline_lowering_declines_stays_a_plain_send() {
        // A `self`/`super`/class receiver keeps its dispatch, and a block with
        // parameters keeps its run-time arity error: the rewrite leaves both
        // exactly as written.
        for src in [
            "self ifFalse: [1] ifTrue: [2]",
            "(self) ifFalse: [1] ifTrue: [2]",
            "Object ifFalse: [1] ifTrue: [2]",
            "x ifFalse: [:a | 1] ifTrue: [2]",
            "x ifFalse: [1] ifTrue: [:b | 2]",
            "x ifFalse: [:a | 1] ifTrue: f",
        ] {
            let module = peeled(src);
            assert!(!needs_normalising(&module), "{src}");
            let Expression::MessageSend {
                selector,
                arguments,
                ..
            } = first_expr(&module)
            else {
                panic!("expected a send: {src}");
            };
            assert_eq!(selector.name(), "ifFalse:ifTrue:", "{src}");
            assert!(!written_if_false_if_true(selector, arguments), "{src}");
        }
        let module = peeled("Object subclass: A\n  m => super ifFalse: [1] ifTrue: [2]\n");
        assert!(!needs_normalising(&module));
    }

    #[test]
    fn the_receiver_rule_is_the_inline_conditional_gates() {
        for (src, takes) in [
            ("x foo", true),
            ("true foo", true),
            ("1 foo", true),
            ("self foo", false),
            ("(self) foo", false),
            ("Object foo", false),
        ] {
            let module = parse_bt(src);
            let Expression::MessageSend { receiver, .. } = first_expr(&module) else {
                panic!("expected a send: {src}");
            };
            assert_eq!(receiver_takes_inline_conditional(receiver), takes, "{src}");
        }
    }

    #[test]
    fn a_cascades_first_if_false_if_true_stays_as_written() {
        // Cascade codegen sends its messages by their own selector, so the
        // folded first send is neither rewritten nor reported by the scans.
        let module = peeled("x ifFalse: [1] ifTrue: [2]; yourself");
        assert!(!needs_normalising(&module));
        assert_operands_normalised(&module, "test");
        let Expression::Cascade { receiver, .. } = first_expr(&module) else {
            panic!("expected a cascade");
        };
        let Expression::MessageSend {
            selector,
            arguments,
            ..
        } = receiver.as_ref()
        else {
            panic!("expected the folded first send");
        };
        assert_eq!(selector.name(), "ifFalse:ifTrue:");
        assert!(!written_if_false_if_true(selector, arguments));

        // A send elsewhere in the same cascade is still rewritten.
        let module = peeled("x ifFalse: [1] ifTrue: [2]; foo: (y ifFalse: [3] ifTrue: [4])");
        let Expression::Cascade { messages, .. } = first_expr(&module) else {
            panic!("expected a cascade");
        };
        let Expression::MessageSend { selector, .. } = &messages[0].arguments[0] else {
            panic!("expected a send argument");
        };
        assert_eq!(selector.name(), "ifTrue:ifFalse:");
    }

    #[test]
    fn if_false_if_true_canonicalising_is_found_by_the_scans_and_idempotent() {
        let raw = parse_bt("x ifFalse: [1] ifTrue: [2]");
        assert!(needs_normalising(&raw));
        assert!(expr_needs_normalising(first_expr(&raw)));
        let once = peeled("x ifFalse: [1] ifTrue: [2]");
        assert!(!needs_normalising(&once));
        let mut twice = once.clone();
        peel_operand_parens(&mut twice);
        assert_eq!(once, twice);
        assert_operands_normalised(&once, "test");
        assert!(matches!(normalised(&once).into_cow(), Cow::Borrowed(_)));
    }

    #[test]
    #[should_panic(expected = "was not canonicalised")]
    fn the_normalisation_assertion_rejects_a_literal_if_false_if_true() {
        assert_operands_normalised(&parse_bt("x ifFalse: [1] ifTrue: [2]"), "test");
    }

    #[test]
    fn written_if_false_if_true_is_read_off_the_arm_marks() {
        let canonical = parse_bt("x ifTrue: [2] ifFalse: [1]");
        let Expression::MessageSend {
            selector,
            arguments,
            ..
        } = first_expr(&canonical)
        else {
            panic!("expected a send");
        };
        assert!(!written_if_false_if_true(selector, arguments));

        let swapped = peeled("x ifFalse: [1] ifTrue: [2]");
        let Expression::MessageSend {
            receiver,
            selector,
            arguments,
            ..
        } = first_expr(&swapped)
        else {
            panic!("expected a send");
        };
        assert!(written_if_false_if_true(selector, arguments));
        assert_eq!(
            selector_as_written(receiver, selector, arguments),
            "ifFalse:ifTrue:"
        );
    }

    #[test]
    fn the_swap_mark_is_set_by_the_pass_only() {
        let arms = |module: &Module| -> Vec<bool> {
            let Expression::MessageSend { arguments, .. } = first_expr(module) else {
                panic!("expected a send");
            };
            arguments
                .iter()
                .map(|a| matches!(a, Expression::Block(b) if b.if_false_if_true_arm))
                .collect()
        };
        assert_eq!(
            arms(&parse_bt("x ifFalse: [1] ifTrue: [2]")),
            [false, false]
        );
        assert_eq!(arms(&peeled("x ifFalse: [1] ifTrue: [2]")), [true, true]);
        // A parsed `ifTrue:ifFalse:`, whatever its source order, is unmarked.
        assert_eq!(arms(&peeled("x ifTrue: [2] ifFalse: [1]")), [false, false]);
    }

    #[test]
    fn a_synthesised_if_true_if_false_with_reversed_arms_is_not_read_as_written_swapped() {
        // The guard rewrite builds `ifTrue:ifFalse:` sends from user blocks in
        // either source order; none carries the mark.
        let mut module = parse_bt("x ifTrue: [2] ifFalse: [1]");
        let Expression::MessageSend {
            selector,
            arguments,
            ..
        } = &mut module.expressions[0].expression
        else {
            panic!("expected a send");
        };
        arguments.swap(0, 1);
        assert!(!written_if_false_if_true(selector, arguments));
    }

    #[test]
    fn restore_gives_back_if_false_if_true_as_written() {
        for (restored, raw) in restored_and_raw(IF_FALSE_IF_TRUE_SOURCE) {
            assert_eq!(restored, raw);
            // Block equality ignores the mark, so check it is cleared.
            let mut marked = false;
            for stmt in &restored.body {
                walk_expression(&stmt.expression, &mut |node| {
                    marked |= matches!(node, Expression::Block(b) if b.if_false_if_true_arm);
                });
            }
            assert!(!marked, "a restored method keeps no arm mark");
        }
    }

    #[test]
    fn method_scan_sees_a_swapped_if_false_if_true() {
        let raw = parse_bt(IF_FALSE_IF_TRUE_SOURCE);
        let peeled = peeled(IF_FALSE_IF_TRUE_SOURCE);
        let has = |m: &Module, name: &str| {
            let method = m.classes[0]
                .methods
                .iter()
                .find(|method| method.selector.name() == name)
                .unwrap_or_else(|| panic!("no method {name}"));
            method_has_desugared_send(method)
        };
        for name in ["lit", "nested", "inLoop", "mixed:"] {
            assert!(has(&peeled, name), "{name}");
            assert!(!has(&raw, name), "{name}");
        }
        for name in ["nonLiteral:and:", "canonical"] {
            assert!(!has(&peeled, name), "{name}");
        }
    }

    // === a block value next to a writing block (BT-7062) ===

    const BLOCK_VALUE_SOURCE: &str = "Object subclass: A
  variable: b => c ifTrue: [x := 1] ifFalse: b
  first: b => c ifTrue: b ifFalse: [x := 1]
  reversed: b => c ifFalse: b ifTrue: [x := 1]
  nilTest: b => c ifNil: [x := 1] ifNotNil: b
  notNilTest: b => c ifNotNil: [:v | x := v] ifNil: b
  field => c ifTrue: [x := 1] ifFalse: self.b
  separator: b => xs do: [:e | x := e] separatedBy: b
  each: b => self do: b separatedBy: [x := 1]
  sent: b => c foo ifTrue: [x := 1] ifFalse: (self same: b)
  sentReversed: b => c foo ifFalse: (self same: b) ifTrue: [x := 1]
  arity => c ifTrue: [x := 1] ifFalse: [:p | p]
  nested: b => c ifTrue: [x := 1. c ifTrue: [y := 1] ifFalse: (a foo)] ifFalse: (b foo)
  receiver: b => (c ifTrue: [x := 1] ifFalse: (a foo)) ifNil: [y := 1] ifNotNil: (b foo)
  destructured: b => c ifTrue: [{x, y} := c] ifFalse: b
";

    #[test]
    fn a_block_value_next_to_a_writing_block_becomes_a_literal() {
        for (written, normalised) in [
            (
                "c ifTrue: [x := 1] ifFalse: b",
                "c ifTrue: [x := 1] ifFalse: [false ifTrue: [nil] ifFalse: b]",
            ),
            (
                "c ifFalse: b ifTrue: [x := 1]",
                "c ifTrue: [x := 1] ifFalse: [false ifFalse: b ifTrue: [nil]]",
            ),
            (
                "c ifNil: b ifNotNil: [x := 1]",
                "c ifNil: [nil ifNil: b ifNotNil: [nil]] ifNotNil: [x := 1]",
            ),
        ] {
            let module = peeled(written);
            assert_eq!(unparse_module(&module).trim(), normalised, "{written}");
            assert!(needs_normalising(&parse_bt(written)), "{written}");
            assert!(!needs_normalising(&module), "{written}");
        }
    }

    /// Operands that must be evaluated before the blocks run go through an
    /// evaluated block literal, receiver first.
    #[test]
    fn an_evaluated_block_value_is_held_by_a_hidden_temporary() {
        let module = peeled("(c foo) ifTrue: [x := 1] ifFalse: (a bar)");
        let Expression::MessageSend {
            receiver,
            selector,
            arguments,
            ..
        } = first_expr(&module)
        else {
            panic!("expected a send");
        };
        assert_eq!(selector.name(), "value:value:");
        assert!(matches!(receiver.as_ref(), Expression::Block(b) if b.parameters.len() == 2));
        let selectors: Vec<_> = arguments
            .iter()
            .map(|a| match a {
                Expression::MessageSend { selector, .. } => selector.name(),
                other => panic!("expected a send, got {other:?}"),
            })
            .collect();
        assert_eq!(selectors, ["foo", "bar"]);
    }

    #[test]
    fn a_two_block_send_that_needs_no_literal_is_left_alone() {
        for src in [
            // Neither block assigns a variable.
            "c ifTrue: [1] ifFalse: b",
            "xs do: [:e | e foo] separatedBy: b",
            // No literal block at all, or two of them.
            "c ifTrue: a ifFalse: b",
            "c ifTrue: [x := 1] ifFalse: [2]",
            // A cascade's first message, and other two-block sends.
            "c ifTrue: [x := 1] ifFalse: b; foo",
            "c detect: b ifNone: [x := 1]",
        ] {
            let module = parse_bt(src);
            assert!(!needs_normalising(&module), "{src}");
            assert_eq!(peeled(src), module, "{src}");
        }
    }

    #[test]
    fn restore_gives_back_a_block_value_as_written() {
        let pairs = restored_and_raw(BLOCK_VALUE_SOURCE);
        assert_eq!(pairs.len(), 14);
        for (restored, raw) in pairs {
            assert_eq!(restored, raw);
        }
    }

    #[test]
    fn method_scan_sees_an_inlined_block_value() {
        for (module, expected) in [
            (parse_bt(BLOCK_VALUE_SOURCE), false),
            (peeled(BLOCK_VALUE_SOURCE), true),
        ] {
            for method in &module.classes[0].methods {
                assert_eq!(
                    method_has_desugared_send(method),
                    expected,
                    "{}",
                    method.selector.name()
                );
            }
        }
    }

    #[test]
    fn block_value_rewrite_is_idempotent() {
        let once = peeled(BLOCK_VALUE_SOURCE);
        let mut twice = once.clone();
        peel_operand_parens(&mut twice);
        assert_eq!(once, twice);
        assert!(!needs_normalising(&once));
    }

    /// Facts are keyed by span, so no two added blocks may share one.
    #[test]
    fn added_blocks_have_spans_of_their_own() {
        let module = peeled(BLOCK_VALUE_SOURCE);
        for method in &module.classes[0].methods {
            let mut spans = HashSet::new();
            for stmt in &method.body {
                walk_expression(&stmt.expression, &mut |node| {
                    if let Expression::Block(block) = node {
                        assert!(
                            spans.insert(block.span),
                            "{}: two blocks at {:?}",
                            method.selector.name(),
                            block.span
                        );
                    }
                });
            }
        }
    }
}
