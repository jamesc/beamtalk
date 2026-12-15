# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Which emitter fixes a probe row (ADR 0160 decision 2a), and why a row is exempt.

Two facts per (class, selector, parameter) probe row:

* **coverage**: `callee` when the argument check can live in the method's own
  prologue (the call reaches the callee through `dispatch/3`, `perform:` or an
  Erlang caller), `call-site` when the send is lowered inline and never reaches a
  callee function, so the check has to be emitted where the receiver class is
  proven. The lowered selectors are the ones ADR 0160 §2a lists; this module is the
  one place the probe tooling records that list.
* **exempt**: from the method's own `@unchecked(param)` markers (read from
  `stdlib/src` by `signatures.py`), plus Rule A (a `_`-prefixed parameter is unused,
  so it is never guarded).

The coverage rule keys on the probe's receiver fixtures (`probe.py`
`FIXTURES_INSTANCE`): a `Collection`/`List`/`Enumerable` row is probed on `#(1, 2, 3)`,
so the list-op footers are the path that run reaches.
"""

# `control_flow/list_ops` footers (ADR 0160 §2a, first bullet). `inject:into:` is
# deliberately absent: it converts any receiver with `to_list`, so it has no call-site
# check and relies on the callee guard.
LIST_OPS = {
    "do:", "select:", "reject:", "collect:", "detect:", "detect:ifNone:", "count:",
    "anySatisfy:", "allSatisfy:", "flatMap:", "takeWhile:", "dropWhile:", "partition:",
    "groupBy:", "sort:",
}
# Receivers the probe uses for these rows are plain lists.
LIST_RECEIVER_CLASSES = {"Collection", "List", "Enumerable"}
IFNIL_FAMILY = {"ifNil:", "ifNotNil:", "ifNil:ifNotNil:", "ifNotNil:ifNil:"}
# Operators lowered by `operators.rs` / `state_threading_selectors.rs` (§2a).
OPERATORS = {"+", "-", "*", "/", "<", ">", "<=", ">=", "%", "**", "++", "=:=", "/=", "=/=", "=="}
# `@intrinsic` methods and the `Construct::Ensure`/`OnDo` lowerings (§2a).
INTRINSICS = {
    "perform:", "perform:withArguments:", "whileTrue:", "whileFalse:", "valueWithArguments:",
    "respondsTo:", "hasField:", "fieldAt:", "fieldAt:put:", "clearField:", "error:", "ensure:", "on:do:",
}

CALLEE, CALL_SITE = "callee-reachable", "call-site lowered"


def coverage(cls, selector, class_side):
    """`CALL_SITE` when the probed send is lowered inline, else `CALLEE`."""
    if class_side:
        return CALLEE
    if selector in OPERATORS or selector in INTRINSICS or selector in IFNIL_FAMILY:
        return CALL_SITE
    if selector in LIST_OPS and cls in LIST_RECEIVER_CLASSES:
        return CALL_SITE
    return CALLEE


def exempt_reason(unchecked, param):
    """`unchecked` (method marker), `unused (_)` (Rule A), or ``""``."""
    if param in unchecked:
        return "unchecked"
    if param.startswith("_"):
        return "unused (_)"
    return ""
