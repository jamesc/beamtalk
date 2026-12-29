// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Validation checks for semantic analysis.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module contains validation checks that run after the main analysis
//! pipeline. Validators are organized by concern:
//! - `class_process_ffi_validators` — class-side methods that create
//!   process-owned resources in the caller (`class-method-process-resource`,
//!   ADR 0142, BT-4302)
//! - `class_validators` — class-hierarchy-dependent checks
//! - `handleinfo_catch_all_validators` — `handleInfo:` written as a `match:`
//!   with no catch-all arm (ADR 0134, BT-3959)
//! - `late_slot_validators` — `late` slot declaration checks (ADR 0124 §1, §5)
//! - `lint_validators` — code quality lints
//! - `local_threading` — ADR 0131 §6 Tier 2 block values with no return
//!   channel, and the Phase 0 allow-set for outer-local threading (BT-3745)
//! - `supervision_validators` — OTP supervision policy checks
//! - `match_validators` — pattern match exhaustiveness
//! - `match_arm_block_validators` — a `match:` arm body that is a bare block
//!   literal (BT-4028)
//! - `native_validators` — native actor validation
//! - `operator_validators` — non-dispatchable operator declaration checks
//! - `package_validators` — package qualifiers name a known package
//!   (ADR 0070)
//! - `later_send_validators` — `(self after: ms) look` without a message, with
//!   `!`, or with a message that can't be sent later (ADR 0172)
//! - `raw_message_validators` — a raw message to an actor that never sees it
//!   (ADR 0172)
//! - `pending_call_validators` — a pending call in an actor that never sees its
//!   answer (ADR 0168 § 5)
//! - `reserved_name_validators` — reserved internal-namespace name checks
//! - `sendability_validators` — sendability checks that need data the type
//!   checker does not carry (ADR 0103)
//! - `structural_validators` — unresolved classes and FFI modules, Erlang
//!   arity mismatches
//! - `unguarded_late_read_validators` — unguarded `late`-slot read reachable
//!   from `terminate:`/`handleInfo:` (ADR 0124 §4d)
//! - `visibility_validators` — internal-class and internal-method visibility
//!   (ADR 0071)

mod assertion_comment_validators;
mod class_process_ffi_validators;
mod class_validators;
mod constructor_resource_validators;
mod handleinfo_catch_all_validators;
mod late_slot_validators;
mod later_send_validators;
mod lint_validators;
mod local_threading;
mod match_arm_block_validators;
mod match_validators;
mod native_validators;
mod operator_validators;
pub(crate) mod package_validators;
mod pending_call_validators;
mod raw_message_validators;
mod reserved_name_validators;
mod sendability_validators;
mod structural_validators;
mod supervision_validators;
mod unguarded_late_read_validators;
mod visibility_validators;

// Re-export all validators so callers don't need to know the submodule structure.
pub use assertion_comment_validators::check_testcase_assertion_comments;
pub(crate) use class_process_ffi_validators::check_class_method_ffi;
pub(crate) use class_validators::stdlib_protocol_reservation_diagnostic;
pub(crate) use class_validators::{
    check_abstract_instantiation, check_actor_new_usage, check_cast_on_value_type,
    check_class_side_self_field_access, check_data_keyword_class_kind,
    check_generic_superclass_arguments, check_handle_scope_on_object,
    check_inherited_abstract_methods, check_new_field_names, check_object_new_usage,
    check_shape_version_and_migrations, check_undeclared_self_fields, check_value_nil_return,
    check_value_slot_assignment, check_value_slot_case_collision,
};
pub use class_validators::{check_stdlib_name_shadowing, check_stdlib_protocol_reservation};
pub(crate) use constructor_resource_validators::resource_methods_of;
pub(crate) use handleinfo_catch_all_validators::check_handle_info_catch_all;
pub(crate) use late_slot_validators::check_late_slot_declarations;
pub use lint_validators::{NarrowingCast, dangling_expect_error};
#[cfg(test)]
pub(crate) use local_threading::PLAIN_ARM_SELECTORS;
pub(crate) use local_threading::check_local_threading;
// Sole owner of the effect-free-statement lint (BT-5905): `analyse_full` runs
// it; `beamtalk-lint` has no pass for it, so it is reported once.
pub(crate) use later_send_validators::check_later_sends;
pub(crate) use lint_validators::check_effect_free_statements;
pub(crate) use lint_validators::{
    check_empty_method_bodies, check_literal_boolean_condition,
    check_narrowing_local_type_annotation, check_redundant_assignment,
    check_redundant_local_type_annotation, check_redundant_super_initialize,
    check_stored_loop_condition, check_testcase_setup_drops_field_assignments,
    find_narrowing_casts, is_effect_free, number_may_run_user_operator,
};
pub(crate) use match_arm_block_validators::check_match_arm_block;
pub use match_validators::STATIC_ONLY_HANDLE_CLASSES;
pub(crate) use match_validators::{
    ConstructorArmCoverage, check_match_exhaustiveness, check_match_guard_expressions,
    check_type_pattern_classes, constructor_arm_coverage, has_unguarded_catch_all,
    is_concrete_leaf_class, sealed_type_all_constructors, warn_assignment_in_match_arms,
};
pub(crate) use native_validators::{
    check_native_actor_instance_method_bodies, check_native_delegate_reserved_word,
    check_native_delegate_return_type, check_native_state_fields,
    check_native_subclass_declares_native,
};
pub(crate) use operator_validators::{
    check_compiler_answered_methods, check_non_overridable_operator_methods,
};
pub(crate) use package_validators::{
    TypeNames, check_package_qualifiers, check_superclass_packages, check_type_name_packages,
};
pub(crate) use pending_call_validators::check_pending_call_receiver;
pub(crate) use raw_message_validators::check_raw_messages;
pub(crate) use reserved_name_validators::check_reserved_internal_names;
pub(crate) use sendability_validators::{
    check_block_capture_sendability, check_undeclared_handle_class,
};
pub(crate) use structural_validators::{
    check_ffi_arity, check_native_declaration_location, check_superclass_known,
    check_unresolved_classes, check_unresolved_ffi_modules, check_unresolved_type_annotations,
};
// `pub`, not `pub(crate)`: `queries::ffi_sites_query`
// (Language Service) reaches these from the standalone
// `beamtalk-language-service` crate, so `pub(crate)` visibility is not
// reachable.
pub use structural_validators::{erlang_arity, erlang_function_name};
pub(crate) use supervision_validators::{
    check_children_supervision_policy, check_class_side_supervisor_config,
    check_supervision_policy_override,
};
pub(crate) use unguarded_late_read_validators::check_unguarded_late_reads_in_lifecycle_hooks;
pub(crate) use visibility_validators::{
    check_alias_leaked_visibility, check_class_visibility, check_internal_method_shadow,
    check_internal_recursive_alias_exports, check_leaked_method_visibility,
    check_provision_visibility, internal_field_diagnostic,
};
