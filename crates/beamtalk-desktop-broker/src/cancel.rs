// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Giving up what is still being started (BT-7349): an app that quits must not
//! leave a process behind that it had only just begun to wait for.
//!
//! **DDD Context:** Desktop Shell

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

/// Whether to give up. Its clones all say the same, and it stays said.
#[derive(Debug, Clone, Default)]
pub struct Cancel(Arc<AtomicBool>);

impl Cancel {
    /// Give up what is being started, and what would be from now on.
    pub fn cancel(&self) {
        self.0.store(true, Ordering::SeqCst);
    }

    #[must_use]
    pub fn is_cancelled(&self) -> bool {
        self.0.load(Ordering::SeqCst)
    }
}

/// A flag that something else sets, such as a signal.
impl From<Arc<AtomicBool>> for Cancel {
    fn from(flag: Arc<AtomicBool>) -> Self {
        Self(flag)
    }
}
