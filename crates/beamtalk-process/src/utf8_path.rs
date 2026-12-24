// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one refusal of a file or folder name that is not valid UTF-8 (BT-6867).
//!
//! **DDD Context:** Shared Infrastructure
//!
//! Beamtalk is UTF-8 throughout: paths go into module attributes, JSON and
//! the compiler's messages. The runtime's counterpart, for a file that
//! `Workspace sync` leaves out, is `beamtalk_native_text:shown_path/1`.

use std::path::Path;

/// The error text for `path`, with the bytes that are not UTF-8 escaped
/// (`caf\xE9`), so that the name can be read and found.
#[must_use]
#[expect(
    clippy::unnecessary_debug_formatting,
    reason = "Display replaces the bytes that are not UTF-8; Debug escapes them"
)]
pub fn not_utf8(path: &Path) -> String {
    format!(
        "The path {path:?} is not valid UTF-8. File and folder names must be valid UTF-8: \
         rename it."
    )
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::ffi::OsStr;
    use std::os::unix::ffi::OsStrExt;

    #[test]
    fn escapes_the_bytes_that_are_not_utf8() {
        let text = not_utf8(Path::new(OsStr::from_bytes(b"/tmp/caf\xE9/src")));
        assert!(
            text.contains(r#""/tmp/caf\xE9/src" is not valid UTF-8"#),
            "{text}"
        );
    }
}
