// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5960 review: a bare `^ <threading construct>` never reaches the plain `Return` arm.
//!
//! The arm answers `generate_expression(value)`, so a construct that answers a carrier there is
//! an `Internal` codegen error (`CARRIER_IN_VALUE_POSITION`), not a tuple used as the method's
//! value. The construct is lowered as a producer by the body walker before the arm is reached;
//! this proves it over every construct of the producer agreement corpus, in a class method, a
//! value-type method and an actor method, as a trailing `^` and as a `^` inside an inlined arm.
//! Every program the Phase 0 / §6 checks accept must compile cleanly.

use super::local_producer_agreement::{CONSTRUCTS, sources};
use super::local_producer_agreement_lookup::rejected;
use super::{assert_parses, verifier_report};

/// Where the `^` sits: the method's last statement, or the only statement of an inlined arm.
const POSITIONS: &[&str] = &["^{c}", "s < 3 ifTrue: [^{c}] ifFalse: [^0]\nt"];

#[test]
fn a_bare_return_of_a_threading_construct_compiles_cleanly_in_every_frame() {
    let mut clean = 0;
    for construct in CONSTRUCTS {
        for position in POSITIONS {
            for src in sources(construct, position) {
                if rejected(&src) {
                    continue;
                }
                assert_parses(&src);
                assert_eq!(
                    verifier_report(&src, None),
                    None,
                    "`{position}` over `{construct}` did not compile cleanly:\n{src}"
                );
                clean += 1;
            }
        }
    }
    assert!(clean > 100, "only {clean} programs compiled cleanly");
}
