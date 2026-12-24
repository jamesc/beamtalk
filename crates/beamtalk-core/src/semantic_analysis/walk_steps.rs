// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A test-only count of the steps the walks over types take.
//!
//! **DDD Context:** Semantic Analysis
//!
//! A type can reach the same alias or class along many paths, so a walk that
//! remembers only its current path takes a number of steps exponential in the
//! size of the program. Each such walk calls [`step`] where it enters an alias
//! body or a class's fields; [`within`] fails a test at the first step past
//! its limit, so the test of a walk neither measures time nor hangs. Outside
//! tests a step does nothing.

/// Counts one alias body or one class's fields entered by a walk.
#[inline]
pub(crate) fn step() {
    #[cfg(test)]
    counter::step();
}

#[cfg(test)]
pub(crate) use counter::within;

#[cfg(test)]
mod counter {
    use std::cell::Cell;

    thread_local! {
        /// The steps left to the running [`within`], if there is one.
        static LEFT: Cell<Option<usize>> = const { Cell::new(None) };
    }

    pub(super) fn step() {
        LEFT.with(|left| {
            if let Some(n) = left.get() {
                assert!(n > 0, "the walk took more steps than its limit");
                left.set(Some(n - 1));
            }
        });
    }

    /// Runs `walk`, failing when it takes more than `limit` steps or none at
    /// all (a walk that no longer counts would pass any limit).
    pub(crate) fn within<R>(limit: usize, walk: impl FnOnce() -> R) -> R {
        LEFT.with(|left| left.set(Some(limit)));
        let result = walk();
        let left = LEFT.with(Cell::take);
        assert!(left < Some(limit), "the walk counted no step");
        result
    }
}
