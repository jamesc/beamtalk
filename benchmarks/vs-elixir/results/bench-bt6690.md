# BT-6690: an inherited class method sent to a class literal (row 3e)

Before is main @ 4ad2617, after is this change on top of it. Same 4-vCPU cloud
container, OTP 28 (erts 16.4), Elixir 1.20.1, `BEAMTALK=target/debug/beamtalk`,
packages built with `--optimize`. Calls, reductions and words are exact. Times
on this container move by a factor of two between runs and code layouts (row 3b,
whose code did not change, read 124 and 64 ns), so read them as rough.

`run.sh bench 7 3a,3b,3c,3d,3e` and `run.sh profile 7 3e`:

| Row | Send | before ns | red | words | calls | after ns | red | words | calls |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|
| 3c | class method the class defines | 38 | 3.0 | 0 | 3 | 40 | 3.0 | 0 | 3 |
| 3e | the same method, inherited | 350 | 22.1 | 31 | 16 | 62 | **3.0** | **0** | **3** |

Over five code layouts (`run.sh --layouts 5 bench 7 3c,3e`, after): median 63 ns
for 3c (58 to 84) and 63 ns for 3e (32 to 81), so the two cost the same.

## The derived-cache `promote` per call

The issue's profile showed `fetch_cold`, `fetch_ets` and `promote` on every
send. That was not a promotion: the owner memo is read through `fetch_cold/2`,
and `promote(cold, ...)` returns `ok` at once (BT-5987 keeps this memo out of the
warm tier on purpose). The static send no longer reads the memo on a hit. A send
to a class in a variable (row 3d) still does.

## A call site that keeps declining

When a class nearer than the definer gains the selector after a call site was
compiled, that site's key can never be installed, so each send asks
`static_call_target/4` and then makes the dynamic send, until the site is
compiled again. Timed directly in one node: 1.07 µs against 0.46 µs for the
dynamic send alone (medians of 7).
