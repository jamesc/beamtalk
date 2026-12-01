// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Read a field of a Linux `/proc/<pid>/stat` line, the one rule for it.
//!
//! Field 2 (`comm`) is in parentheses and may itself contain spaces and
//! `)`, so fields from 3 on are counted from the *last* `)`. Used by
//! [`crate::descendants`] (field 4, `ppid`) and `beamtalk-workspace`'s
//! `pid_liveness` (field 3, `state`; field 22, `starttime`).

/// Field `n` of a `/proc/<pid>/stat` line, numbered as in `proc(5)` (1 is
/// the pid, 3 the state, 4 the ppid, 22 the start time). Only `n >= 3`
/// is supported; `None` for a smaller `n` or a malformed line.
#[must_use]
pub fn field(stat: &str, n: usize) -> Option<&str> {
    let after_comm = stat.rsplit_once(')')?.1;
    after_comm.split_whitespace().nth(n.checked_sub(3)?)
}

#[cfg(test)]
mod tests {
    use super::field;

    #[test]
    fn counts_fields_from_the_last_paren() {
        let stat = "42 (beam.smp) S 7 42 42 0 -1";
        assert_eq!(field(stat, 3), Some("S"));
        assert_eq!(field(stat, 4), Some("7"));
        assert_eq!(field("43 (a) b (c)) R 9 43", 4), Some("9"));
    }

    #[test]
    fn rejects_malformed_lines_and_low_field_numbers() {
        assert_eq!(field("garbage", 3), None);
        assert_eq!(field("1 (x) S", 4), None);
        assert_eq!(field("1 (x) S 2", 2), None);
    }
}
