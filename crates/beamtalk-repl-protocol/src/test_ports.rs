// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared test-only port helpers (BT-4058, BT-4382).
//!
//! Kept apart from [`crate::test_support`] because that module's async WS
//! double needs `tokio`, and the synchronous crates that only want a closed
//! port (`beamtalk-cli`, `beamtalk-desktop-broker`) should not pull an async
//! runtime into their test builds for one constant. Opt in with the
//! `test-ports` feature (the `test` feature implies it).

/// A loopback port tests use when they need "nothing is listening here".
///
/// Never bind-then-drop `127.0.0.1:0` for that: the freed ephemeral port can
/// be handed to a parallel test's own listener before the probe runs,
/// flipping the test down the node-is-running path (BT-4058).
///
/// Port 1 (`tcpmux`) is safe because of who binds what, not because it is
/// unbindable: every fake server in the test suites binds `127.0.0.1:0`, OS
/// ephemeral-port allocators never hand out a port below 1024, no test binds
/// port 1 explicitly, and no standard service listens on it. It *can* be
/// bound by root, inside rootless containers that lower
/// `ip_unprivileged_port_start`, and by any process on Windows; a host that
/// actually runs a listener on port 1 would break these tests.
#[must_use]
pub const fn closed_port() -> u16 {
    1
}

/// The port-file nonce every fake workspace node proves when a client sends
/// `identify` (BT-5188). Write it to a test port file to make the fake pass
/// the client's identity check. Shared by the async double in
/// [`crate::test_support`] and the CLI's synchronous fakes (BT-5731).
pub const FAKE_NONCE: &str = "fake-workspace-nonce";

/// The `identity` reply a fake node proving `nonce` sends to `frame`, or
/// `None` when `frame` is not an `identify` (BT-5731): the one answer every
/// fake node gives.
#[must_use]
pub fn identity_reply_to(frame: &serde_json::Value, nonce: &str) -> Option<serde_json::Value> {
    use crate::handshake::{TYPE_IDENTIFY, TYPE_IDENTITY, identity_proof};
    if frame.get("type").and_then(serde_json::Value::as_str) != Some(TYPE_IDENTIFY) {
        return None;
    }
    let challenge = frame
        .get("challenge")
        .and_then(serde_json::Value::as_str)
        .unwrap_or_default();
    Some(serde_json::json!({"type": TYPE_IDENTITY, "proof": identity_proof(nonce, challenge)}))
}
