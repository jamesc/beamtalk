# BT-7285: throwaway prototype of ADR 0172

Not for merging. It helped to write the ADR, and may save time when building it (BT-7317 and the issue after it). Run on `0.12.0-edge+2c17467`, OTP 28.

- `runtime/bt7285.erl` is the table in the process dictionary: timers, watches, questions, `cancel`. `beamtalk_actor.patch` is the one clause that a plain `Actor` needs in `handle_info/2`.
- `package/` tests it on a plain `Actor` (`ask_test.bt` writes its results to `out.txt`). `migrate.py` changes the class three times in a live REPL, with `shapeVersion:` and a new slot, while a timer, a watch and a question wait. It edits `src/asker.bt`, so run it on a copy.
- `erlang/e.erl` asks across two nodes with a request collection and hibernates in between. `erlang/g.erl` shows a marked monitor beside a plain one, a receiver that answers twice, and what `sys:get_status/1` shows.
- `reviewer/` has the ADR's "before" example, and the methods of "after" with today's sends as stand-ins.

To run `package/`: copy `runtime/` of a built checkout, apply the patch, put `bt7285.erl` beside `beamtalk_actor.erl`, compile both into `_build/default/lib/beamtalk_runtime/ebin`, and set `BEAMTALK_RUNTIME_DIR` to the copy.

## Where the prototype differs from the ADR

- It uses a plain `monitor/2`. The ADR marks the notice with the `tag` option.
- It uses `send_request/4` and searches the collection to cancel. The ADR uses `send_request/2` with `reqids_add/3`, which gives the id at once.
- Its `route/1` passes an answer without an entry on. That was only tried on a plain `Actor`, which ignores it, and never in a `Server`.
- No redaction, no trace context, no owner check, no check of selectors, no log rule for unknown messages.

## A trap

`stdlib` has to be built (`beamtalk build-stdlib`) after the runtime was compiled, or every test fails with `Undefined function: bt@stdlib@test_case>>new`.

## For the builder: what the ADR doesn't say

**Order I would take in BT-7317**
1. The table and `(self after: ms) sel` on a plain `Actor`, lowered to one runtime call, with a hand-written test. No checker yet.
2. The checker, completion and "senders of". Compare with the three reasons to fall back (ADR, step 1) before going on.
3. A `Server`: the runtime call goes first in the generated `handle_info/2` (`gen_server/callbacks/messages.rs`).
4. Checked casts (BT-7289). They are typed as `Nil` in `type_checker/inference/mod.rs` and nothing else is looked at.
5. The log rule for unknown messages, last, as it depends on 4.

**Where it gets difficult**
- `handle_info/2` finds the class's module in the actor's state (`?BT_CLASS_MOD_KEY`) and calls its `handle_cast/2`. Don't send the message to yourself again: that breaks the order and `cancel`.
- `cast_dispatch_case` also serves `continueWith:`, which must keep crashing.
- `beamtalk_actor_tests.erl` has a test that expects an unknown cast to crash. It has to change on purpose.

**Tried and dropped:** the destination in the reply tag; an object behind `after:`; a timer as a plain cast sent later. The reasons are in the ADR.
