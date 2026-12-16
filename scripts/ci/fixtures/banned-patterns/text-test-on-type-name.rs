// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
// Fixture for lint-banned-patterns.sh (text-test-on-type-name): a type read from its spelling.

fn is_union(class_name: &str) -> bool {
    class_name.contains('|')
}

fn is_singleton(class_name: &str) -> bool {
    class_name.starts_with('#')
}
