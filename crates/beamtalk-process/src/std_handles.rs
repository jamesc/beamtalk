// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Keep the handles this process was started with out of every child it
//! spawns (BT-5376).
//!
//! On Windows, `std::process::Command::spawn` always calls `CreateProcessW`
//! with `bInheritHandles = TRUE`, and Windows has no `CLOEXEC`: the child gets
//! a copy of *every* inheritable handle in the parent, not only the three
//! stdio handles it was given. A caller that pipes a binary's stdout and
//! stderr (CI, scripts, editor integrations, an MCP client) hands it
//! inheritable pipe handles, so a detached child such as a workspace BEAM node
//! (spawned with `Stdio::null()`) still inherited a copy of the caller's pipes.
//! The binary exited, but the node kept the write ends open, so the caller
//! never read end of output and waited until its own timeout. Linux and macOS
//! are unaffected: there a child's descriptors 0-2 are replaced by what the
//! `Command` asked for, and Rust opens everything else `O_CLOEXEC`.
//!
//! [`disinherit_startup_handles`] clears `HANDLE_FLAG_INHERIT` on every handle
//! the process holds when it is called: the three standard handles, and any
//! other inheritable handle the parent passed down (a parent that ran us with
//! `Stdio::inherit()` and an inheritable stdout of its own hands us both its
//! duplicate, our stdout, and its original, unlabelled). Call it first thing in
//! `main`, before any thread or child exists. Nothing in-process relies on the
//! flag: Rust's own handles are created non-inheritable, and `Stdio::inherit()`
//! does not need it either, since it duplicates the parent's handle into a
//! fresh inheritable one for that child alone. Doing this at start-up rather
//! than around each detached spawn also covers children that outlive us
//! indirectly (`beamtalk repl` under `beamtalk-mcp --start`; epmd).
//!
//! **DDD Context:** Shared Infrastructure

/// Stop every handle this process currently holds from being inherited by a
/// child that was not explicitly given it. See the module docs.
///
/// A no-op on Unix. On Windows, best effort: a handle whose flag cannot be
/// changed is left alone.
pub fn disinherit_startup_handles() {
    #[cfg(windows)]
    windows::disinherit_all();
}

#[cfg(windows)]
mod windows {
    use windows_sys::Win32::Foundation::{
        GetHandleInformation, HANDLE, HANDLE_FLAG_INHERIT, INVALID_HANDLE_VALUE,
        SetHandleInformation,
    };
    use windows_sys::Win32::System::Console::{
        GetStdHandle, STD_ERROR_HANDLE, STD_INPUT_HANDLE, STD_OUTPUT_HANDLE,
    };
    use windows_sys::Win32::System::Threading::{GetCurrentProcess, GetProcessHandleCount};

    /// Kernel handle values are multiples of 4. A process just started holds a
    /// few dozen, so the scan below normally stops long before this; the bound
    /// only keeps it finite if the count is off.
    const MAX_HANDLE_VALUE: usize = 1 << 20;

    pub(super) fn disinherit_all() {
        // The standard handles first, explicitly: on older Windows a console
        // handle is a pseudo-handle the scan below would not visit.
        for id in [STD_INPUT_HANDLE, STD_OUTPUT_HANDLE, STD_ERROR_HANDLE] {
            // SAFETY: `GetStdHandle` only reads the process's standard-handle
            // table; it returns null or `INVALID_HANDLE_VALUE` when unset.
            let handle = unsafe { GetStdHandle(id) };
            if !handle.is_null() && handle != INVALID_HANDLE_VALUE {
                clear_inherit(handle);
            }
        }

        let mut count = 0u32;
        // SAFETY: `GetCurrentProcess` is a constant pseudo-handle; `count` is
        // a valid out-pointer.
        if unsafe { GetProcessHandleCount(GetCurrentProcess(), &raw mut count) } == 0 {
            return;
        }
        let mut seen = 0u32;
        let mut value = 4usize;
        while seen < count && value <= MAX_HANDLE_VALUE {
            let handle = value as HANDLE;
            let mut flags = 0u32;
            // SAFETY: querying a handle value this process may not hold is
            // harmless: the call fails with `ERROR_INVALID_HANDLE`.
            if unsafe { GetHandleInformation(handle, &raw mut flags) } != 0 {
                seen += 1;
                if flags & HANDLE_FLAG_INHERIT != 0 {
                    clear_inherit(handle);
                }
            }
            value += 4;
        }
    }

    fn clear_inherit(handle: HANDLE) {
        // SAFETY: `handle` is a live handle of this process; clearing the
        // inherit flag changes no other property of it, and failure leaves it
        // as it was.
        let _ = unsafe { SetHandleInformation(handle, HANDLE_FLAG_INHERIT, 0) };
    }
}

#[cfg(all(test, windows))]
mod tests {
    use super::*;
    use std::os::windows::io::AsRawHandle;
    use windows_sys::Win32::Foundation::{
        GetHandleInformation, HANDLE, HANDLE_FLAG_INHERIT, SetHandleInformation,
    };

    fn inheritable(handle: HANDLE) -> bool {
        let mut flags = 0u32;
        // SAFETY: `handle` is a live handle owned by the test.
        let ok = unsafe { GetHandleInformation(handle, &raw mut flags) };
        assert_ne!(ok, 0, "GetHandleInformation failed");
        flags & HANDLE_FLAG_INHERIT != 0
    }

    /// An inheritable handle that is not a standard handle (what a parent
    /// leaks to us) loses the flag too.
    #[test]
    fn an_inheritable_handle_the_process_holds_is_no_longer_inheritable() {
        let file = tempfile::tempfile().expect("tempfile");
        let handle = file.as_raw_handle() as HANDLE;
        // SAFETY: `handle` is `file`'s, open for the whole test.
        let ok = unsafe { SetHandleInformation(handle, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT) };
        assert_ne!(ok, 0, "SetHandleInformation failed");
        assert!(inheritable(handle), "precondition: handle is inheritable");

        disinherit_startup_handles();

        assert!(!inheritable(handle));
    }
}
