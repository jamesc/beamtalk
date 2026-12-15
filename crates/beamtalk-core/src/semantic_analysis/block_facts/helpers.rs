// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared block helpers: Tier 2 stored-block promotion facts (ADR 0041),
//! and literal-block predicates.
//!
//! **DDD Context:** Compilation — Semantic Analysis

use super::BlockMutationAnalysis;
use crate::ast::MessageSelector;
#[cfg(test)]
use crate::ast::Expression;
#[cfg(test)]
use crate::construct_descriptors::{Construct, ConstructKind};

// ---------------------------------------------------------------------------
// Tier 2 stored-block promotion facts (ADR 0041). Moved from beamtalk-codegen's
// `gen_server/methods.rs` (BT-3745) so codegen's `prescan_tier2_local_vars` and
// the ADR 0131 §6 check (`validators/local_threading.rs`) share one
// implementation of "which uses of a stored Tier 2 block are safe".
// ---------------------------------------------------------------------------

/// The outer locals a block literal both reads and writes (`local_writes` ∩
/// `captured_reads` of its [`analyze_block`](super::analyze_block) analysis), sorted: the set codegen's Tier 2
/// block protocol threads back (`captured_mutations_for_block`). A block whose
/// outer-local write is not in this set (a write-only write, or one this
/// analysis does not propagate out of a nested block) is not promoted, and
/// the write is lost.
#[must_use]
pub fn captured_local_mutations_from_analysis(analysis: &BlockMutationAnalysis) -> Vec<String> {
    analysis
        .local_writes
        .intersection(&analysis.captured_reads)
        .cloned()
        .collect::<std::collections::BTreeSet<_>>()
        .into_iter()
        .collect()
}

/// Returns true if `selector` is a `value`/`value:`/
/// `value:value:`/`value:value:value:` send — the "safe" family that lets a
/// Tier 2 block value be invoked without escaping to a call site that
/// doesn't know to thread state through it.
#[must_use]
pub fn is_safe_value_family_selector(selector: &MessageSelector) -> bool {
    selector
        .well_known()
        .is_some_and(crate::ast::WellKnownSelector::is_block_value)
}

/// Checks if a block is a literal block (not a variable reference).
#[cfg(test)]
pub(crate) fn is_literal_block(expr: &Expression) -> bool {
    matches!(expr, Expression::Block(_))
}

/// Checks if a message send is a control flow construct with a literal block.
#[cfg(test)]
pub fn is_control_flow_construct(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
) -> bool {
    match selector {
        MessageSelector::Keyword(parts) => {
            let selector_name: String = parts.iter().map(|p| p.keyword.as_str()).collect();

            // The loops and the four basic iterations: the body is the
            // construct's first block argument (`block_args[0]`: `to:do:` and
            // `inject:into:` take it second, `to:by:do:` third); a `whileTrue:`
            // family loop's receiver is its condition block, also a literal.
            let Some(construct) = Construct::from_selector(&selector_name).filter(|c| {
                matches!(
                    c.descriptor().kind,
                    ConstructKind::WhileLoop | ConstructKind::CountedLoop
                ) || matches!(
                    c,
                    Construct::InjectInto
                        | Construct::Do
                        | Construct::Collect
                        | Construct::Select
                        | Construct::Reject
                )
            }) else {
                return false;
            };
            let row = construct.descriptor();
            (!row.receiver_is_block || is_literal_block(receiver))
                && row
                    .block_args
                    .first()
                    .is_some_and(|&i| arguments.get(i).is_some_and(is_literal_block))
        }
        _ => false,
    }
}
