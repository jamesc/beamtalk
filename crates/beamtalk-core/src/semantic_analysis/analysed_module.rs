// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The result of [`analyse_full`](crate::semantic_analysis::analyse_full):
//! the prepared module together with every table analysis computed over it.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Analysis does not read the module as written. It first builds a *prepared*
//! tree (BT-6043): same-file extensions folded into their class, `uses:`
//! provisions flattened into the classes that use them (ADR 0127 §3), and
//! redundant send-operand parentheses peeled ([`crate::ast::normalize`]). Every
//! span-keyed table in [`AnalysisResult`] (`type_map`, `block_info`,
//! `semantic_facts`, the hierarchy's methods) describes *that* tree, so a
//! consumer that wants to apply them must apply them to it, not to a tree it
//! rebuilt itself and hopes is identical.
//!
//! [`AnalysedModule`] is that hand-off. Lowering
//! ([`lower_analysed_module_for_codegen`](crate::semantic_analysis::lower_analysed_module_for_codegen))
//! applies the writeback passes to [`AnalysedModule::module`] in place, and
//! codegen compiles it without folding, flattening or peeling again.
//!
//! The module *as written* stays with the caller: `@expect` spans, package
//! qualifier checks and reflected method source read it, never this tree.
//! [`AnalysedModule::peeled_parens`] is the record that lets reflected source
//! put the removed parentheses back.

use super::AnalysisResult;
use super::trait_expansion::StdlibUses;
use crate::ast::Module;
use crate::ast::normalize::PeeledParens;

/// A module after semantic analysis: the prepared tree and its side tables.
///
/// Dereferences to [`AnalysisResult`], so a reader of diagnostics, the class
/// hierarchy or the type map writes `analysed.class_hierarchy` as it always
/// did.
#[derive(Debug, Clone)]
pub struct AnalysedModule {
    /// The prepared module: folded, flattened and peeled, owned by the
    /// analysis. Lowering writes back into it; codegen compiles it.
    pub module: Module,
    /// The operand parentheses (and unary-loop forms) peeling removed from
    /// [`Self::module`], so reflected method source is the text as written.
    pub peeled_parens: PeeledParens,
    /// `(class, protocol)` for every `uses:` line of the module that resolved
    /// to the stdlib's own protocol (BT-3915). Codegen maps those classes'
    /// provisions through the stdlib source file rather than the module's
    /// own protocol sources.
    pub stdlib_protocol_uses: StdlibUses,
    /// The side tables analysis computed over [`Self::module`].
    pub result: AnalysisResult,
}

impl std::ops::Deref for AnalysedModule {
    type Target = AnalysisResult;

    fn deref(&self) -> &AnalysisResult {
        &self.result
    }
}

impl std::ops::DerefMut for AnalysedModule {
    fn deref_mut(&mut self) -> &mut AnalysisResult {
        &mut self.result
    }
}
