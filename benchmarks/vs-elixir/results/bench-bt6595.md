# BT-6595: `(1 to: n) do:` with a writing block

Rows 11a, 11q and 11r, 7 rounds, `just bench-vs-elixir bench 7 11a,11q,11r` with `BEAMTALK=target/debug/beamtalk` (dev runtime). "Before" is the change with `beamtalk_collection.erl` reverted; the compiled Beamtalk is the same in both runs.

## Before

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.19 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.08 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11a | bt | sumToDo: | 204 | 103 | 7.00 | 103 | 7.00 |
| 11a | ex | sum_recursive | 129 | 103 | 0.00 | 103 | 0.00 |
| 11a | ex | sum_reduce_range | 649 | 253 | 0.00 | 253 | 0.00 |
| 11q | bt | sumIntervalDo: | 14890 | 1529 | 1488 | 1529 | 1488 |
| 11q | ex | sum_recursive | 123 | 103 | 0.00 | 103 | 0.00 |
| 11q | ex | sum_reduce_range | 646 | 253 | 0.00 | 253 | 0.00 |
| 11r | bt | sumWhile: | 999 | 305 | 8.00 | 305 | 8.00 |
| 11r | ex | sum_recursive | 127 | 103 | 0.00 | 103 | 0.00 |
| 11r | ex | sum_reduce_range | 668 | 253 | 0.00 | 253 | 0.00 |

## After

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.10 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.23 | 1.00 | 0.00 | 1.00 | 0.00 |
| 11a | bt | sumToDo: | 203 | 103 | 7.00 | 103 | 7.00 |
| 11a | ex | sum_recursive | 130 | 103 | 0.00 | 103 | 0.00 |
| 11a | ex | sum_reduce_range | 647 | 253 | 0.00 | 253 | 0.00 |
| 11q | bt | sumIntervalDo: | 1792 | 415 | 255 | 415 | 255 |
| 11q | ex | sum_recursive | 134 | 103 | 0.00 | 103 | 0.00 |
| 11q | ex | sum_reduce_range | 645 | 253 | 0.00 | 253 | 0.00 |
| 11r | bt | sumWhile: | 994 | 305 | 8.00 | 305 | 8.00 |
| 11r | ex | sum_recursive | 135 | 103 | 0.00 | 103 | 0.00 |
| 11r | ex | sum_reduce_range | 645 | 253 | 0.00 | 253 | 0.00 |
