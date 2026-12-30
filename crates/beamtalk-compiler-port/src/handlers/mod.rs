// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Request handlers, one module per request family.
//!
//! [`crate::handle_request`] dispatches each wire command to the handler
//! named here; each module owns its family's helper functions (response
//! shaping specific to that family, error-response builders, ...) that
//! aren't shared widely enough to live in [`crate::respond`].

mod analysis_prelude;
mod batch_interfaces;
mod categorize;
mod class_span;
mod compile;
mod compile_method;
pub(crate) mod completion;
mod dependency_state;
mod diagnostics_and_version;
pub(crate) mod expression;
mod format_source;
pub(crate) mod inline_definitions;
mod lint_source;
mod method_span;
mod min_beamtalk;
mod module_name;
mod project_aliases;
mod source_outline;
mod source_queries;
mod unaffected_files;

pub(crate) use batch_interfaces::{handle_batch_interfaces, handle_batch_known};
pub(crate) use categorize::handle_categorize_methods;
pub(crate) use class_span::{
    handle_build_class_module_index_in_source, handle_class_definition_source,
    handle_find_declaration_uses, handle_find_uses_outside_classes,
    handle_leading_class_definition, handle_parse_errors, handle_replace_class_definition,
    handle_resolve_class_span, handle_resolve_method_insertion, handle_scan_source_dependencies,
};
pub(crate) use compile::handle_compile;
pub(crate) use compile_method::{handle_compile_method, handle_complete_method_source};
pub(crate) use completion::handle_resolve_completion_type;
pub(crate) use dependency_state::handle_dependency_state;
pub(crate) use diagnostics_and_version::{handle_diagnostics, handle_version};
pub(crate) use expression::{handle_compile_expression, handle_compile_expression_trace};
pub(crate) use format_source::handle_format_source;
pub(crate) use lint_source::handle_lint_source;
pub(crate) use method_span::{
    handle_find_class_reference_spans, handle_find_definition_selector_spans,
    handle_find_selector_send_spans, handle_is_method_of_source, handle_reindent_method_source,
    handle_reshape_method_source, handle_resolve_method_span,
};
pub(crate) use min_beamtalk::handle_check_min_beamtalk;
pub(crate) use module_name::handle_module_name_for_path;
pub(crate) use project_aliases::handle_project_alias_declarations;
pub(crate) use source_outline::handle_outline_source;
pub(crate) use source_queries::{
    handle_find_all_sends_in_source, handle_find_announce_sites_in_source,
    handle_find_ffi_sites_in_source, handle_find_field_readers_in_source,
    handle_find_field_writers_in_source, handle_find_names_in_source, handle_input_finished,
    handle_statement_texts,
};
pub(crate) use unaffected_files::handle_unaffected_files;
