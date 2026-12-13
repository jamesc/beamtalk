// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Pre-codegen AST lowering.
//!
//! **DDD Context:** Semantic Analysis
//!
//! The three writeback passes that must run on the prepared tree *after*
//! analysis has produced a
//! [`ClassHierarchy`](crate::semantic_analysis::class_hierarchy::ClassHierarchy)
//! and inferred method return types, but *before* codegen reads
//! `MethodDefinition.return_type` / `ClassDefinition.class_kind` /
//! `ClassDefinition.supervisor_kind`:
//!
//! - [`apply_return_type_writeback_from_map`](crate::semantic_analysis::return_type_writeback::apply_return_type_writeback_from_map)
//! - [`apply_supervisor_kind_writeback`](crate::semantic_analysis::supervisor_kind_writeback::apply_supervisor_kind_writeback)
//! - [`apply_class_kind_writeback`](crate::semantic_analysis::class_kind_writeback::apply_class_kind_writeback)
//!
//! Each is a pure application of already-computed data — no inference,
//! hierarchy construction or `uses:` flattening happens here. Flattening
//! (ADR 0127 §3), same-file extension folding and operand peeling are done
//! once, by [`analyse_full`](crate::semantic_analysis::analyse_full), on the
//! tree it returns as [`AnalysedModule::module`]; lowering writes back into
//! that tree. Because the tables it applies are keyed by `(class, selector)`
//! over the same tree that produced them, there is no second flattening whose
//! output must happen to agree with the first (BT-3590, BT-3915, BT-6043).
//!
//! Codegen's own self-sufficient path (no [`AnalysedModule`] — unit tests,
//! ad-hoc codegen, REPL trace mode) applies [`apply_codegen_writebacks`] to
//! its own clone.

use crate::ast::Module;
use crate::semantic_analysis::AnalysedModule;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::class_kind_writeback::apply_class_kind_writeback;
use crate::semantic_analysis::return_type_writeback::apply_return_type_writeback_from_map;
use crate::semantic_analysis::supervisor_kind_writeback::apply_supervisor_kind_writeback;
use crate::semantic_analysis::type_checker::{InferredType, MethodReturnKey};
use std::collections::HashMap;

/// The writeback trio, applied to an already-prepared `module`: inferred
/// return types, `supervisor_kind`, and the indirect Value/Actor `class_kind`.
///
/// # Ordering
///
/// Must run **after** the class hierarchy is built and method return types
/// are inferred, and **before** codegen reads any of the fields this writes.
#[allow(clippy::implicit_hasher)] // concrete HashMap (matches AnalysisResult::method_return_types) is simpler for callers
pub fn apply_codegen_writebacks(
    module: &mut Module,
    hierarchy: &ClassHierarchy,
    method_return_types: &HashMap<MethodReturnKey, InferredType>,
) {
    // Writeback inferred return types into the AST so unannotated
    // methods appear in the emitted `method_return_types` map. A flattened
    // provision's `(class, selector)` key is in `method_return_types` because
    // analysis inferred types over this same flattened tree.
    apply_return_type_writeback_from_map(module, method_return_types);
    // Writeback supervisor_kind for Supervisor/DynamicSupervisor subclasses.
    apply_supervisor_kind_writeback(module, hierarchy);
    // Correct class_kind for indirect Value/Actor subclasses.
    // E.g. `TestCase subclass: MyTest` gets ClassKind::Object from the parser
    // (TestCase is not literally "Value"/"Actor"), but needs ClassKind::Value
    // so codegen generates auto-slot methods (withX: setters).
    apply_class_kind_writeback(module, hierarchy);
}

/// Prepares a driver's analysed module for codegen: the writeback passes
/// applied to [`AnalysedModule::module`] with the hierarchy and return types
/// the same analysis computed.
pub fn lower_analysed_module_for_codegen(analysed: &mut AnalysedModule) {
    apply_codegen_writebacks(
        &mut analysed.module,
        &analysed.result.class_hierarchy,
        &analysed.result.method_return_types,
    );
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{ClassKind, SupervisorKind};
    use crate::test_helpers::test_support::parse_bt;

    fn build_hierarchy(module: &Module) -> ClassHierarchy {
        let (hierarchy, diagnostics) = ClassHierarchy::build(module);
        assert!(
            diagnostics
                .iter()
                .all(|d| d.severity != crate::source_analysis::Severity::Error),
            "Hierarchy build produced errors: {diagnostics:?}"
        );
        hierarchy
    }

    /// A single call applies all three writeback passes: inferred return
    /// type (a `Supervisor subclass:`'s method), `supervisor_kind` (the same
    /// class), and the indirect-Value-subclass `class_kind` fix (`TestCase
    /// subclass:` — the parser sees `ClassKind::Object` since `TestCase`
    /// isn't literally `Value`, but `TestCase` itself indirectly inherits
    /// from `Value`).
    #[test]
    fn applies_all_three_writebacks() {
        let src =
            "Supervisor subclass: WebApp\n  bar => 42\n\nTestCase subclass: MyTest\n  baz => 1";
        let mut module = parse_bt(src);
        let hierarchy = build_hierarchy(&module);
        let method_return_types = crate::semantic_analysis::type_checker::infer_method_return_types(
            &module, &hierarchy, None,
        );
        apply_codegen_writebacks(&mut module, &hierarchy, &method_return_types);

        let web_app = &module.classes[0];
        assert!(
            web_app.methods[0].return_type.is_some(),
            "Expected return-type writeback to run"
        );
        assert_eq!(
            web_app.supervisor_kind,
            Some(SupervisorKind::Static),
            "Expected supervisor_kind writeback to run"
        );

        let my_test = &module.classes[1];
        assert_eq!(
            my_test.class_kind,
            ClassKind::Value,
            "Expected class_kind writeback to correct the indirect Value subclass"
        );
    }

    fn analyse_report() -> (Module, AnalysedModule) {
        // `size` is unannotated: only inference can give it a return type, so
        // the idempotency test below can see an inferred type change.
        let src = "Protocol define: Describable\n  \
                       printString -> String => \"a describable thing\"\n\n\
                   Object subclass: Report\n  \
                       uses: Describable\n  \
                       size => 42\n";
        let module = parse_bt(src);
        let analysed = crate::semantic_analysis::analyse_full(
            &module,
            crate::semantic_analysis::AnalysisContext::default(),
        );
        (module, analysed)
    }

    /// BT-3590, BT-6043: analysis flattens `uses:` once, on the tree it
    /// returns, so the module codegen compiles has the protocol's provision
    /// spliced into `ClassDefinition.methods` — while the module as written
    /// is left untouched.
    #[test]
    fn analysed_module_carries_the_flattened_provision() {
        let (written, analysed) = analyse_report();
        let names = |m: &Module| {
            m.classes[0]
                .methods
                .iter()
                .map(|m| m.selector.name().to_string())
                .collect::<Vec<_>>()
        };
        assert!(
            names(&analysed.module).contains(&"printString".to_string()),
            "expected the protocol's provided `printString` in the analysed \
             module, got: {:?}",
            names(&analysed.module)
        );
        assert!(
            !names(&written).contains(&"printString".to_string()),
            "the module as written must stay unflattened"
        );
    }

    /// Lowering an analysed module twice must not duplicate the provision:
    /// the writebacks are idempotent over the already-flattened tree.
    #[test]
    fn lowering_twice_does_not_duplicate_the_provision() {
        let (_written, mut analysed) = analyse_report();
        lower_analysed_module_for_codegen(&mut analysed);
        let return_types = |a: &AnalysedModule| {
            a.module.classes[0]
                .methods
                .iter()
                .map(|m| format!("{:?}", m.return_type))
                .collect::<Vec<_>>()
        };
        let after_first = return_types(&analysed);
        assert!(
            analysed.module.classes[0]
                .methods
                .iter()
                .any(|m| m.selector.name() == "size" && m.return_type.is_some()),
            "test setup: the first lowering must write back an inferred return type"
        );
        lower_analysed_module_for_codegen(&mut analysed);
        assert_eq!(
            after_first,
            return_types(&analysed),
            "a second lowering must leave every return type unchanged"
        );

        let count = analysed.module.classes[0]
            .methods
            .iter()
            .filter(|m| m.selector.name() == "printString")
            .count();
        assert_eq!(
            count, 1,
            "expected exactly one printString method, not a duplicate"
        );
    }

    /// Never builds a hierarchy or runs inference itself — an empty
    /// `method_return_types` map (as if inference found nothing to infer)
    /// leaves every method's `return_type` untouched.
    #[test]
    fn does_not_infer_when_map_is_empty() {
        let src = "Object subclass: Foo\n  bar => 42";
        let mut module = parse_bt(src);
        let hierarchy = build_hierarchy(&module);
        apply_codegen_writebacks(&mut module, &hierarchy, &HashMap::new());
        assert!(
            module.classes[0].methods[0].return_type.is_none(),
            "Expected no writeback without a precomputed map entry"
        );
    }
}
