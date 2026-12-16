// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
// Fixture for lint-banned-patterns.sh (str-type-param): a type judged from its text.

fn is_compatible(actual_ty: &str, expected_ty: &EcoString) -> bool {
    actual_ty == expected_ty
}

fn on_a_line_of_its_own(
    type_name: &EcoString,
) -> bool {
    type_name.is_empty()
}
