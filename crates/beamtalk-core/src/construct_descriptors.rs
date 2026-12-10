// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5912: the one descriptor table for the control-construct selectors the
//! compiler treats specially (`whileTrue:`, `ifTrue:ifFalse:`, `do:`,
//! `inject:into:`, `on:do:`, `ensure:`, ...).
//!
//! Every list, predicate and index table that classifies such a selector reads
//! this table: [`state_threading_selectors`](crate::state_threading_selectors),
//! [`block_context`](crate::semantic_analysis), the loop/fold shape in
//! [`ast::well_known`](crate::ast), the local-threading validator's construct
//! kinds, the block-fact walkers, and `beamtalk-codegen`'s intrinsic and
//! control-flow handlers (which dispatch on [`Construct`] rather than on a
//! selector string). Adding a construct is one row here.
//!
//! The lookup selectors (`at:ifAbsent:`, ...) and the `Result` branch
//! selectors (`ifOk:`, ...) are already one table each
//! ([`LOOKUP_SHAPES`](crate::state_threading_selectors::LOOKUP_SHAPES),
//! [`RESULT_BRANCH_SHAPES`](crate::state_threading_selectors::RESULT_BRANCH_SHAPES));
//! they are not constructs of this table because their threading depends on the
//! receiver type, not on the selector alone.

/// A control construct. The variant order is the row order of [`CONSTRUCTS`]
/// (`every_row_sits_at_its_construct_index` pins it).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Construct {
    And,
    Or,
    WhileTrue,
    WhileFalse,
    TimesRepeat,
    ToDo,
    ToByDo,
    Ensure,
    OnDo,
    IfTrue,
    IfFalse,
    IfTrueIfFalse,
    IfNil,
    IfNotNil,
    IfNilIfNotNil,
    IfNotNilIfNil,
    Do,
    Collect,
    Select,
    Reject,
    Detect,
    DetectIfNone,
    InjectInto,
    Count,
    AnySatisfy,
    AllSatisfy,
    FlatMap,
    TakeWhile,
    DropWhile,
    GroupBy,
    Partition,
    Sort,
    EachWithIndex,
    DoSeparatedBy,
    DoWithKey,
    KeysAndValuesDo,
}

/// The state-threading family of a construct: which analysis and lowering path
/// threads its block arguments.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ThreadingFamily {
    /// `ifTrue:` and the other conditionals, `and:`/`or:`: each block argument
    /// is a branch, analysed independently.
    Conditional,
    /// `whileTrue:`, `timesRepeat:`, `to:do:`, ...: a loop with a body block.
    Loop,
    /// A collection message (`do:`, `collect:`, `inject:into:`, ...).
    Collection,
    /// `on:do:` / `ensure:`: the receiver is the protected block.
    Exception,
}

/// The shape of the construct within its [`ThreadingFamily`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConstructKind {
    /// `ifTrue:`, `ifFalse:`, `ifTrue:ifFalse:`.
    BooleanConditional,
    /// `ifNil:`, `ifNotNil:` and the two-block forms.
    NilConditional,
    /// `and:` / `or:`: inlined like `ifTrue:` / `ifFalse:`.
    ShortCircuit,
    /// `whileTrue:` / `whileFalse:`: the receiver is the condition block.
    WhileLoop,
    /// `timesRepeat:`, `to:do:`, `to:by:do:`.
    CountedLoop,
    /// A collection message that runs its block per element and answers the
    /// receiver or a transformed collection (`do:`, `collect:`, `select:`, ...).
    Iteration,
    /// A value-returning fold (`inject:into:`, `count:`, `anySatisfy:`, ...).
    Fold,
    /// `detect:` / `detect:ifNone:`: a fold that stops at the first match.
    Search,
    /// `on:do:` / `ensure:`.
    Exception,
}

/// 0-based argument positions of a construct's send (block arguments,
/// threaded arguments, Tier 1 sites, the nested loop/fold shape).
pub type ArgIndices = &'static [usize];

/// One row of [`CONSTRUCTS`].
// A descriptor row is a table of independent facts about one construct; the
// flags are not a state machine.
#[allow(clippy::struct_excessive_bools)]
#[derive(Debug, Clone, Copy)]
pub struct ConstructDescriptor {
    /// The construct this row describes.
    pub construct: Construct,
    /// The full keyword selector.
    pub selector: &'static str,
    /// The number of arguments of the send.
    pub arity: usize,
    /// Whether the *receiver* is a block the construct runs (`whileTrue:`'s
    /// condition, `on:do:`/`ensure:`'s protected block).
    pub receiver_is_block: bool,
    /// Whether the receiver block's outer-local writes are threaded back to the
    /// caller ([`is_state_threaded_block_receiver`](crate::state_threading_selectors::is_state_threaded_block_receiver)).
    /// `whileTrue:`'s condition block is *not*: it threads only when the body
    /// is a block literal, a rule of the send (BT-4602).
    pub receiver_threaded: bool,
    /// The 0-based positions of the arguments that are blocks the construct
    /// runs.
    pub block_args: ArgIndices,
    /// The positions whose block-literal argument's outer-local writes are
    /// threaded back to the caller. Empty for `eachWithIndex:` and
    /// `do:separatedBy:`, which thread only inside an actor's own fold.
    pub threaded_args: ArgIndices,
    /// The positions that are Tier 1 inline sites (ADR 0041): the blocks
    /// `analyser` marks as control flow. A narrower membership than
    /// [`Self::block_args`]: a Tier 1 optimisation hint, not a correctness gate.
    pub tier1_args: ArgIndices,
    /// The positions the loop/fold nested-mutation shape recognises
    /// (`beamtalk-codegen`'s `block_arg_for_selector`). Deliberately narrower
    /// than [`Self::threaded_args`] and NOT derived from it: widening it would
    /// change what codegen classifies as a nested loop or fold, which is a
    /// codegen-shape change. `ifTrue:`/`ifFalse:`/`ifTrue:ifFalse:` are listed
    /// only because that consumer excludes them before consulting the table.
    pub nested_loop_or_fold_args: ArgIndices,
    /// ADR 0131 Phase 2: the body block of a local-threading producer.
    pub producer_body: Option<usize>,
    /// ADR 0131 Phase 2c: the handler block a producer packs besides its body.
    pub producer_handler: Option<usize>,
    /// Whether the handler runs inside the producer's body frame as an arm
    /// (`do:separatedBy:`'s separator, BT-3855).
    pub handler_is_body_arm: bool,
    /// The argument [`opaque_fold_callable_arg`](crate::state_threading_selectors::opaque_fold_callable_arg)
    /// answers (ADR 0137): the callable a classification inspects.
    pub fold_callable: Option<usize>,
    /// How many parameters the construct's primary block ([`Self::block_args`]`[0]`)
    /// takes, for the selectors the block-arity validator checks (BT-1168).
    /// `None` for a construct that has no such validator. The stdlib `.bt`
    /// signatures declare the same count (`block_arity_matches_the_stdlib_signature`).
    pub block_arity: Option<usize>,
    /// The family that threads the construct's blocks.
    pub family: ThreadingFamily,
    /// The shape of the construct.
    pub kind: ConstructKind,
    /// The structural `Block` intrinsic name (`STRUCTURAL_INTRINSICS`) whose
    /// compiled body is this construct, when it has one.
    pub intrinsic: Option<&'static str>,
    /// Whether a class can override the message and the stdlib's own collection
    /// methods reach it through a self-send (BT-3916): every collection
    /// construct but `do:`, the fold's own source.
    pub overridable_collection: bool,
    /// Whether the stdlib `Collection` provision ends in
    /// `self species withAll: result` (BT-3951).
    pub species_dependent: bool,
}

const NONE: ArgIndices = &[];
const A0: ArgIndices = &[0];
const A1: ArgIndices = &[1];
const A2: ArgIndices = &[2];
const A01: ArgIndices = &[0, 1];

/// The base row; every construct overrides the fields it differs in.
const ROW: ConstructDescriptor = ConstructDescriptor {
    construct: Construct::And,
    selector: "",
    arity: 1,
    receiver_is_block: false,
    receiver_threaded: false,
    block_args: A0,
    threaded_args: A0,
    tier1_args: NONE,
    nested_loop_or_fold_args: NONE,
    producer_body: None,
    producer_handler: None,
    handler_is_body_arm: false,
    fold_callable: None,
    block_arity: None,
    family: ThreadingFamily::Collection,
    kind: ConstructKind::Iteration,
    intrinsic: None,
    overridable_collection: false,
    species_dependent: false,
};

/// A one-block collection message: `do:`-shaped.
const COLLECTION: ConstructDescriptor = ConstructDescriptor {
    overridable_collection: true,
    ..ROW
};

/// A conditional.
const COND: ConstructDescriptor = ConstructDescriptor {
    family: ThreadingFamily::Conditional,
    ..ROW
};

/// A loop whose body is the first argument.
const LOOP: ConstructDescriptor = ConstructDescriptor {
    family: ThreadingFamily::Loop,
    ..ROW
};

/// Every control construct, in [`Construct`] order.
pub const CONSTRUCTS: &[ConstructDescriptor] = &[
    ConstructDescriptor {
        construct: Construct::And,
        selector: "and:",
        kind: ConstructKind::ShortCircuit,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::Or,
        selector: "or:",
        kind: ConstructKind::ShortCircuit,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::WhileTrue,
        block_arity: Some(0),
        selector: "whileTrue:",
        receiver_is_block: true,
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        kind: ConstructKind::WhileLoop,
        intrinsic: Some("whileTrue"),
        ..LOOP
    },
    ConstructDescriptor {
        construct: Construct::WhileFalse,
        block_arity: Some(0),
        selector: "whileFalse:",
        receiver_is_block: true,
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        kind: ConstructKind::WhileLoop,
        intrinsic: Some("whileFalse"),
        ..LOOP
    },
    ConstructDescriptor {
        construct: Construct::TimesRepeat,
        block_arity: Some(0),
        selector: "timesRepeat:",
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        kind: ConstructKind::CountedLoop,
        ..LOOP
    },
    ConstructDescriptor {
        construct: Construct::ToDo,
        selector: "to:do:",
        arity: 2,
        block_args: A1,
        threaded_args: A1,
        tier1_args: A1,
        nested_loop_or_fold_args: A1,
        producer_body: Some(1),
        kind: ConstructKind::CountedLoop,
        ..LOOP
    },
    ConstructDescriptor {
        construct: Construct::ToByDo,
        selector: "to:by:do:",
        arity: 3,
        block_args: A2,
        threaded_args: A2,
        tier1_args: A2,
        nested_loop_or_fold_args: A2,
        producer_body: Some(2),
        kind: ConstructKind::CountedLoop,
        ..LOOP
    },
    ConstructDescriptor {
        construct: Construct::Ensure,
        selector: "ensure:",
        receiver_is_block: true,
        receiver_threaded: true,
        tier1_args: A0,
        family: ThreadingFamily::Exception,
        kind: ConstructKind::Exception,
        intrinsic: Some("ensure"),
        ..ROW
    },
    ConstructDescriptor {
        construct: Construct::OnDo,
        selector: "on:do:",
        arity: 2,
        receiver_is_block: true,
        receiver_threaded: true,
        block_args: A1,
        threaded_args: A1,
        tier1_args: A1,
        family: ThreadingFamily::Exception,
        kind: ConstructKind::Exception,
        intrinsic: Some("onDo"),
        ..ROW
    },
    ConstructDescriptor {
        construct: Construct::IfTrue,
        selector: "ifTrue:",
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        kind: ConstructKind::BooleanConditional,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::IfFalse,
        selector: "ifFalse:",
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        kind: ConstructKind::BooleanConditional,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::IfTrueIfFalse,
        selector: "ifTrue:ifFalse:",
        arity: 2,
        block_args: A01,
        threaded_args: A01,
        tier1_args: A01,
        nested_loop_or_fold_args: A01,
        kind: ConstructKind::BooleanConditional,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::IfNil,
        selector: "ifNil:",
        tier1_args: A0,
        kind: ConstructKind::NilConditional,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::IfNotNil,
        selector: "ifNotNil:",
        tier1_args: A0,
        kind: ConstructKind::NilConditional,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::IfNilIfNotNil,
        selector: "ifNil:ifNotNil:",
        arity: 2,
        block_args: A01,
        threaded_args: A01,
        tier1_args: A01,
        kind: ConstructKind::NilConditional,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::IfNotNilIfNil,
        selector: "ifNotNil:ifNil:",
        arity: 2,
        block_args: A01,
        threaded_args: A01,
        kind: ConstructKind::NilConditional,
        ..COND
    },
    ConstructDescriptor {
        construct: Construct::Do,
        block_arity: Some(1),
        selector: "do:",
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        fold_callable: Some(0),
        overridable_collection: false,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::Collect,
        block_arity: Some(1),
        selector: "collect:",
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        fold_callable: Some(0),
        species_dependent: true,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::Select,
        block_arity: Some(1),
        selector: "select:",
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        fold_callable: Some(0),
        species_dependent: true,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::Reject,
        block_arity: Some(1),
        selector: "reject:",
        tier1_args: A0,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        species_dependent: true,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::Detect,
        block_arity: Some(1),
        selector: "detect:",
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        fold_callable: Some(0),
        kind: ConstructKind::Search,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::DetectIfNone,
        selector: "detect:ifNone:",
        arity: 2,
        block_args: A01,
        producer_body: Some(0),
        producer_handler: Some(1),
        fold_callable: Some(0),
        kind: ConstructKind::Search,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::InjectInto,
        block_arity: Some(2),
        selector: "inject:into:",
        arity: 2,
        block_args: A1,
        threaded_args: A1,
        tier1_args: A1,
        nested_loop_or_fold_args: A1,
        producer_body: Some(1),
        fold_callable: Some(1),
        kind: ConstructKind::Fold,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::Count,
        selector: "count:",
        producer_body: Some(0),
        fold_callable: Some(0),
        nested_loop_or_fold_args: A0,
        kind: ConstructKind::Fold,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::AnySatisfy,
        block_arity: Some(1),
        selector: "anySatisfy:",
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        fold_callable: Some(0),
        kind: ConstructKind::Fold,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::AllSatisfy,
        block_arity: Some(1),
        selector: "allSatisfy:",
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        fold_callable: Some(0),
        kind: ConstructKind::Fold,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::FlatMap,
        selector: "flatMap:",
        producer_body: Some(0),
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::TakeWhile,
        block_arity: Some(1),
        selector: "takeWhile:",
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::DropWhile,
        block_arity: Some(1),
        selector: "dropWhile:",
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::GroupBy,
        block_arity: Some(1),
        selector: "groupBy:",
        producer_body: Some(0),
        nested_loop_or_fold_args: A0,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::Partition,
        block_arity: Some(1),
        selector: "partition:",
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::Sort,
        block_arity: Some(2),
        selector: "sort:",
        producer_body: Some(0),
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::EachWithIndex,
        block_arity: Some(2),
        selector: "eachWithIndex:",
        threaded_args: NONE,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::DoSeparatedBy,
        selector: "do:separatedBy:",
        arity: 2,
        block_args: A01,
        threaded_args: NONE,
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        producer_handler: Some(1),
        handler_is_body_arm: true,
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::DoWithKey,
        selector: "doWithKey:",
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        ..COLLECTION
    },
    ConstructDescriptor {
        construct: Construct::KeysAndValuesDo,
        block_arity: Some(2),
        selector: "keysAndValuesDo:",
        nested_loop_or_fold_args: A0,
        producer_body: Some(0),
        ..COLLECTION
    },
];

impl Construct {
    /// The construct whose keyword selector is `selector`.
    #[must_use]
    pub fn from_selector(selector: &str) -> Option<Self> {
        CONSTRUCTS
            .iter()
            .find(|row| row.selector == selector)
            .map(|row| row.construct)
    }

    /// The descriptor row of this construct.
    #[must_use]
    pub const fn descriptor(self) -> &'static ConstructDescriptor {
        &CONSTRUCTS[self as usize]
    }

    /// The keyword selector.
    #[must_use]
    pub const fn selector(self) -> &'static str {
        self.descriptor().selector
    }
}

impl Construct {
    /// The structural intrinsic name of a construct that has one
    /// ([`ConstructDescriptor::intrinsic`]). Panics (at compile time in a
    /// `const` context) for a construct without one.
    ///
    /// # Panics
    ///
    /// When the construct's row has no `intrinsic`.
    #[must_use]
    pub const fn intrinsic_name(self) -> &'static str {
        match self.descriptor().intrinsic {
            Some(name) => name,
            None => panic!("construct has no structural intrinsic"),
        }
    }
}

/// The descriptor of the construct selected by `selector`, if any.
#[must_use]
pub fn descriptor_of(selector: &str) -> Option<&'static ConstructDescriptor> {
    CONSTRUCTS.iter().find(|row| row.selector == selector)
}

/// The descriptor of the construct selected by `selector` sent with `arity`
/// arguments, if any (a keyword selector fixes its arity, so a mismatch is a
/// send that is not the construct).
#[must_use]
pub fn descriptor_with_arity(selector: &str, arity: usize) -> Option<&'static ConstructDescriptor> {
    descriptor_of(selector).filter(|row| row.arity == arity)
}

/// The shape of the construct selected by `selector`, if it is one.
#[must_use]
pub fn kind_of(selector: &str) -> Option<ConstructKind> {
    descriptor_of(selector).map(|row| row.kind)
}

/// Whether `selector` is `whileTrue:` / `whileFalse:`: the receiver is the
/// condition block, the argument the body.
#[must_use]
pub fn is_while_loop_selector(selector: &str) -> bool {
    kind_of(selector) == Some(ConstructKind::WhileLoop)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_row_sits_at_its_construct_index() {
        for (i, row) in CONSTRUCTS.iter().enumerate() {
            assert_eq!(row.construct as usize, i, "row `{}`", row.selector);
        }
        assert_eq!(CONSTRUCTS.len(), Construct::KeysAndValuesDo as usize + 1);
    }

    #[test]
    fn selectors_are_unique_and_arity_matches_the_keyword_count() {
        for (i, row) in CONSTRUCTS.iter().enumerate() {
            assert_eq!(
                row.selector.matches(':').count(),
                row.arity,
                "arity of `{}`",
                row.selector
            );
            assert!(
                CONSTRUCTS[..i].iter().all(|o| o.selector != row.selector),
                "duplicate row `{}`",
                row.selector
            );
        }
    }

    #[test]
    fn every_block_position_is_a_declared_argument() {
        for row in CONSTRUCTS {
            let in_range = |idx: &[usize]| idx.iter().all(|&i| i < row.arity);
            assert!(in_range(row.block_args), "{}", row.selector);
            assert!(in_range(row.threaded_args), "{}", row.selector);
            assert!(in_range(row.tier1_args), "{}", row.selector);
            assert!(in_range(row.nested_loop_or_fold_args), "{}", row.selector);
            for index in [row.producer_body, row.producer_handler, row.fold_callable]
                .into_iter()
                .flatten()
            {
                assert!(index < row.arity, "{}", row.selector);
            }
            // Every threaded or Tier 1 position is a block the construct runs.
            for idx in row.threaded_args.iter().chain(row.tier1_args) {
                assert!(row.block_args.contains(idx), "{}", row.selector);
            }
        }
    }

    #[test]
    fn every_intrinsic_name_is_a_structural_intrinsic() {
        use crate::semantic_analysis::primitive_validator::STRUCTURAL_INTRINSICS;
        for row in CONSTRUCTS {
            if let Some(name) = row.intrinsic {
                assert!(
                    STRUCTURAL_INTRINSICS.contains(&name),
                    "`{}`: `{name}` is not in STRUCTURAL_INTRINSICS",
                    row.selector
                );
            }
        }
    }

    /// Block-taking `@primitive` / `@intrinsic` selectors that are deliberately
    /// not control constructs: no state-threading, no inline lowering, no
    /// control-flow classification. Anything else the scan below finds must be
    /// a row of [`CONSTRUCTS`] or of `LOOKUP_SHAPES`.
    const NOT_A_CONTROL_CONSTRUCT: &[(&str, &str)] = &[
        (
            "onExit:",
            "registers a termination hook; the block runs later, in another process",
        ),
        (
            "removeSelector:ifAbsent:",
            "reflection on a class; the block is a plain closure argument",
        ),
        (
            "renameSelector:to:ifAbsent:",
            "reflection on a class; the block is a plain closure argument",
        ),
    ];

    /// BT-5912: adding a block-taking selector to the stdlib as `@primitive` or
    /// `@intrinsic` without a [`CONSTRUCTS`] row (or an explicit entry in
    /// [`NOT_A_CONTROL_CONSTRUCT`], saying why it is not a control construct)
    /// fails here, so the compiler's control-construct classification cannot
    /// silently miss a selector the stdlib lowers specially.
    #[test]
    fn every_block_taking_stdlib_primitive_has_a_row_or_a_reason() {
        use crate::ast::{Expression, MethodDefinition};
        use crate::state_threading_selectors::lookup_shape;
        let dir = beamtalk_workspace::cargo_workspace_root!().join("stdlib/src");
        let mut missing = Vec::new();
        let mut scanned = 0;
        let mut entries: Vec<_> = std::fs::read_dir(&dir)
            .expect("stdlib/src")
            .map(|e| e.expect("entry").path())
            .filter(|p| p.extension().is_some_and(|e| e == "bt"))
            .collect();
        entries.sort();
        for path in entries {
            let source = std::fs::read_to_string(&path).expect("read stdlib source");
            let (module, _) =
                crate::source_analysis::parse(crate::source_analysis::lex_with_eof(&source));
            let is_primitive_body = |m: &MethodDefinition| matches!(m.body.as_slice(), [stmt] if matches!(stmt.expression, Expression::Primitive { .. }));
            for class in &module.classes {
                for method in class.methods.iter().chain(&class.class_methods) {
                    let takes_block = method.parameters.iter().any(|p| {
                        p.type_annotation.as_ref().is_some_and(|t| {
                            let name = t.type_name();
                            name == "Block" || name.starts_with("Block(")
                        })
                    });
                    if !(is_primitive_body(method) && takes_block) {
                        continue;
                    }
                    scanned += 1;
                    let selector = method.selector.name();
                    let known = descriptor_of(&selector).is_some()
                        || lookup_shape(&selector).is_some()
                        || NOT_A_CONTROL_CONSTRUCT.iter().any(|(s, _)| *s == selector);
                    if !known {
                        missing.push(format!("{}>>{selector}", class.name.name));
                    }
                }
            }
        }
        assert!(
            scanned > 20,
            "the scan found only {scanned} block-taking primitives"
        );
        assert!(
            missing.is_empty(),
            "block-taking @primitive/@intrinsic selectors with no CONSTRUCTS row (add a row, or an entry \
             to NOT_A_CONTROL_CONSTRUCT saying why it is not a control construct): {missing:?}"
        );
    }

    #[test]
    fn a_species_dependent_construct_is_an_overridable_collection_message() {
        for row in CONSTRUCTS {
            assert!(
                !row.species_dependent || row.overridable_collection,
                "{}",
                row.selector
            );
        }
    }

    #[test]
    fn a_threaded_receiver_is_a_block_receiver() {
        for row in CONSTRUCTS {
            assert!(row.receiver_is_block || !row.receiver_threaded);
        }
    }
}
