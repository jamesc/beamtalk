// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one digest-to-hex-string routine shared by the CLI binary (build
//! cache keys) and its library target (the FFI stub-tier fingerprint in
//! [`crate::ffi_type_registry`]). It lives in `beamtalk-workspace`, which the
//! desktop app links too.

pub use beamtalk_workspace::sha256_hex;
