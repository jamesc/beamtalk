# BT-6689: `(a to: b) do:` with a writing block as a counted loop

Rows 11a and 11q, 7 rounds, `just bench-vs-elixir bench 7 11a,11q` with `BEAMTALK=target/debug/beamtalk` (dev runtime, benchmark package built with `--optimize`), 4 schedulers, OTP 28. "Before" is `main` at 5be8ba7 built in its own worktree on the same host; the runs were not concurrent.

| Row | Operation | before ns | after ns | before red | after red | before words | after words |
|---|---|--:|--:|--:|--:|--:|--:|
| 11q | `(1 to: 100) do:` summing | 2006 | **269** | 412 | **103** | 255 | **7** |
| 11a | `1 to: 100 do:` summing (control) | 240 | 242 | 102 | 102 | 7 | 7 |

11q is 1.1x row 11a (it was 8.4x) and 1.5x the Elixir recursive sum (it was 12.1x).

## Before

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.44 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.19 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11a | bt | sumToDo: | 242 | 103 | 7.00 | 103 | 7.00 |
| 11a | ex | sum_recursive | 162 | 103 | 0.00 | 103 | 0.00 |
| 11a | ex | sum_reduce_range | 758 | 253 | 0.00 | 253 | 0.00 |
| 11q | bt | sumIntervalDo: | 2008 | 413 | 255 | 413 | 255 |
| 11q | ex | sum_recursive | 167 | 103 | 0.00 | 103 | 0.00 |
| 11q | ex | sum_reduce_range | 771 | 253 | 0.00 | 253 | 0.00 |

## After

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.18 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.37 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11a | bt | sumToDo: | 244 | 103 | 7.00 | 103 | 7.00 |
| 11a | ex | sum_recursive | 163 | 103 | 0.00 | 103 | 0.00 |
| 11a | ex | sum_reduce_range | 772 | 253 | 0.00 | 253 | 0.00 |
| 11q | bt | sumIntervalDo: | 270 | 104 | 7.00 | 104 | 7.00 |
| 11q | ex | sum_recursive | 179 | 103 | 0.00 | 103 | 0.00 |
| 11q | ex | sum_reduce_range | 767 | 253 | 0.00 | 253 | 0.00 |
