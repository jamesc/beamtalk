// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5960 review: a bare `^ <threading construct>` never reaches the plain `Return` arm.
//!
//! The arm answers `generate_expression(value)`, so a construct that answers a carrier there is
//! an `Internal` codegen error (`CARRIER_IN_VALUE_POSITION`), not a tuple used as the method's
//! value. The construct is lowered as a producer by the body walker before the arm is reached;
//! this proves it over every construct of the producer agreement corpus in a class method, a
//! value-type method and an actor method.

use super::local_producer_agreement::{CONSTRUCTS, sources};
use super::verifier_report;
use crate::core_erlang::carrier::CARRIER_IN_VALUE_POSITION;

#[test]
fn a_bare_return_of_a_threading_construct_never_answers_a_carrier_as_a_value() {
    let mut checked = 0;
    for construct in CONSTRUCTS {
        for src in sources(construct, "^{c}") {
            if let Some(report) = verifier_report(&src, None) {
                assert!(
                    !report.contains(CARRIER_IN_VALUE_POSITION),
                    "`^ {construct}` answered a carrier as the method's value:\n{report}\n{src}"
                );
            }
            checked += 1;
        }
    }
    assert!(
        checked >= 3 * CONSTRUCTS.len(),
        "only {checked} programs checked"
    );
}
