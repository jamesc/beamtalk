// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The corpus categories that `build-corpus` writes and the search treats specially.

/// Tests of the standard library and the compiler (`stdlib/test`).
pub const STDLIB_TESTS: &str = "stdlib-tests";
/// Classes that those tests use (`stdlib/test/fixtures`).
pub const STDLIB_FIXTURES: &str = "stdlib-fixtures";
/// Classes that the REPL protocol's tests use (`tests/repl-protocol/fixtures`).
pub const REPL_PROTOCOL_FIXTURES: &str = "repl-protocol-fixtures";

/// Whether entries of `category` are the toolchain's own tests. They show odd corners
/// rather than how one writes Beamtalk.
#[must_use]
pub fn is_toolchain_test(category: &str) -> bool {
    [STDLIB_TESTS, STDLIB_FIXTURES, REPL_PROTOCOL_FIXTURES].contains(&category)
}
