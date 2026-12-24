# BT-6656: a non-writing `(1 to: n) do:`, and writing folds over Set and Bag

`just bench-vs-elixir bench 7 6b,6c,6i,6j,11q,11r,11s` with `BEAMTALK=target/debug/beamtalk`: dev runtime, benchmark package built with `--optimize`, 4 schedulers, OTP 28, 7 rounds, net per call. "Before" is the same checkout with the sources of `main` at ca3ae50 for `number.bt`, `beamtalk_collection.erl` and `beamtalk_inlined_method.erl`, on the same host; the runs were not concurrent.

| Row | Operation | before ns | after ns | before red | after red | before words | after words |
|---|---|--:|--:|--:|--:|--:|--:|
| 6i | a writing `do:` over a Set of 100 | 11456 | **891** | 868 | **314** | 1027 | **204** |
| 6j | a writing `do:` over a Bag of 100 (50 distinct) | 15111 | **2552** | 1643 | **881** | 1536 | **608** |
| 11s | `(1 to: 100) do:`, the block writes nothing | 7267 | **2265** | 992 | **596** | 685 | **103** |
| 6b | a writing `do:` over a List of 100 (control) | 657 | 739 | 302 | 302 | 0.00 | 0.00 |
| 6c | a non-writing `do:` over a List of 100 (control) | 818 | 902 | 303 | 303 | 0.00 | 0.00 |
| 11q | `(1 to: 100) do:` summing (control) | 355 | 404 | 103 | 103 | 7.00 | 7.00 |

Three runs of "after" gave 891 to 1070 ns (6i), 2152 to 2725 ns (6j) and 2265 to 2439 ns (11s); two of "before" 11456 and 12793, 15111 and 15539, 7267 and 7287. Reductions and words were the same in every run.

## Before

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 6b | do: summing 100 elements / Enum.reduce | 657 | 302 | 0.00 | 460 | 303 | 0.00 | 1.4 | 1.0 | - | -1.00 | 0.00 | `enum_reduce_sum` (equivalent) | lists:foldl over a fun whose accumulator is the bare `sum` (BT-4116); + with coercion try |
| 6c | do: over 100, no assignment / Enum.each | 818 | 303 | 0.00 | 844 | 303 | 0.00 | 1.0 | 1.0 | - | 0.00 | 0.00 | `enum_each` (equivalent) | is_list guard, lists:foreach(fun) |
| 6i | do: summing a Set of 100 / Enum.reduce over a MapSet | 11456 | 868 | 1027 | 2801 | 524 | 509 | 4.1 | 1.7 | 2.0 | 344 | 518 | `enum_reduce_sum` (equivalent) | lists:foldl as 6b over beamtalk_collection:to_list/1, the stored elements as they are (BT-6656; until then posted one by one through the mailbox by `Set>>do:`) |
| 6j | do: summing a Bag of 100 (50 distinct) / Enum.reduce over the counts | 15111 | 1643 | 1536 | 2134 | 664 | 357 | 7.1 | 2.5 | 4.3 | 980 | 1179 | `counts_reduce_sum` (equivalent) | as 6i, the list built from the counts |
| 11q | (1 to: 100) do: summing / recursive sum | 355 | 103 | 7.00 | 160 | 102 | 0.00 | 2.2 | 1.0 | - | 1.03 | 7.00 | `sum_recursive` (equivalent) | as 11a, no Interval: letrec loop over the integer bounds behind one persistent_term read (Interval>>do: / Integer>>to: not replaced); a refused bound or a replaced method runs a second loop over the list of the Interval sent for (BT-6689; until then Interval, to_list, foldl closure) |
| 11r | [i <= 100] whileTrue: summing / recursive sum | 1198 | 304 | 8.00 | 196 | 102 | 0.00 | 6.1 | 3.0 | - | 202 | 8.00 | `sum_recursive` (equivalent) | letrec loop, sum and i threaded as loop arguments |
| 11s | (1 to: 100) do:, no assignment / Enum.each | 7267 | 992 | 685 | 959 | 454 | 3.00 | 7.6 | 2.2 | 228.3 | 538 | 682 | `each_range` (equivalent) | `Interval>>do:` -> Number>>runToBy:step:do:, a letrec loop with guarded BIFs and an is_function-guarded apply per element (BT-6656; until then a dispatched recursion per element) |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 6b | `enum_reduce_sum` | equivalent | 460 | 303 | 0.00 |
| 6b | `lists_foldl` | equivalent | 460 | 302 | 0.00 |
| 6c | `enum_each` | equivalent | 844 | 303 | 0.00 |
| 6i | `enum_reduce_sum` | equivalent | 2801 | 524 | 509 |
| 6j | `counts_reduce_sum` | equivalent | 2134 | 664 | 357 |
| 11q | `sum_recursive` | equivalent | 160 | 102 | 0.00 |
| 11q | `sum_reduce_range` | equivalent | 764 | 252 | 0.00 |
| 11r | `sum_recursive` | equivalent | 196 | 102 | 0.00 |
| 11r | `sum_reduce_range` | equivalent | 794 | 252 | 0.00 |
| 11s | `each_range` | equivalent | 959 | 454 | 3.00 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.81 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.76 | 1.00 | 0.00 | 1.00 | 0.00 |
| 6b | bt | doSum:list: | 659 | 303 | 0.00 | 303 | 0.00 |
| 6b | ex | enum_reduce_sum | 462 | 304 | 0.00 | 304 | 0.00 |
| 6b | ex | lists_foldl | 461 | 303 | 0.00 | 303 | 0.00 |
| 6c | bt | doNoAssign:list: | 820 | 304 | 0.00 | 304 | 0.00 |
| 6c | ex | enum_each | 846 | 304 | 0.00 | 304 | 0.00 |
| 6i | bt | setSum:set: | 11457 | 869 | 1027 | 869 | 1027 |
| 6i | ex | enum_reduce_sum | 2803 | 525 | 509 | 525 | 509 |
| 6j | bt | bagSum:bag: | 15113 | 1644 | 1536 | 1644 | 1536 |
| 6j | ex | counts_reduce_sum | 2136 | 665 | 357 | 665 | 357 |
| 11q | bt | sumIntervalDo: | 357 | 104 | 7.00 | 104 | 7.00 |
| 11q | ex | sum_recursive | 162 | 103 | 0.00 | 103 | 0.00 |
| 11q | ex | sum_reduce_range | 765 | 253 | 0.00 | 253 | 0.00 |
| 11r | bt | sumWhile: | 1200 | 305 | 8.00 | 305 | 8.00 |
| 11r | ex | sum_recursive | 198 | 103 | 0.00 | 103 | 0.00 |
| 11r | ex | sum_reduce_range | 795 | 253 | 0.00 | 253 | 0.00 |
| 11s | bt | intervalDoNoAssign: | 7269 | 993 | 685 | 993 | 685 |
| 11s | ex | each_range | 961 | 455 | 3.00 | 455 | 3.00 |

## After

### Results (median of rounds, net of each side's loop baseline)

| Row | Operation | BT ns | BT red | BT words | EX ns | EX red | EX words | ns x | red x | words x | +red | +words | Elixir side | Beamtalk compiles to |
|---|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|---|---|
| 0 | loop overhead (subtracted) | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | 0.00 | - | - | - | 0.00 | 0.00 | `baseline` (floor) | letrec loop, last threaded as a loop argument |
| 6b | do: summing 100 elements / Enum.reduce | 739 | 302 | 0.00 | 411 | 303 | 0.00 | 1.8 | 1.0 | - | -1.00 | 0.00 | `enum_reduce_sum` (equivalent) | lists:foldl over a fun whose accumulator is the bare `sum` (BT-4116); + with coercion try |
| 6c | do: over 100, no assignment / Enum.each | 902 | 303 | 0.00 | 856 | 303 | 0.00 | 1.1 | 1.0 | - | 0.00 | 0.00 | `enum_each` (equivalent) | is_list guard, lists:foreach(fun) |
| 6i | do: summing a Set of 100 / Enum.reduce over a MapSet | 891 | 314 | 204 | 2202 | 524 | 509 | 0.4 | 0.6 | 0.4 | -211 | -305 | `enum_reduce_sum` (equivalent) | lists:foldl as 6b over beamtalk_collection:to_list/1, the stored elements as they are (BT-6656; until then posted one by one through the mailbox by `Set>>do:`) |
| 6j | do: summing a Bag of 100 (50 distinct) / Enum.reduce over the counts | 2552 | 881 | 608 | 2124 | 664 | 357 | 1.2 | 1.3 | 1.7 | 217 | 251 | `counts_reduce_sum` (equivalent) | as 6i, the list built from the counts |
| 11q | (1 to: 100) do: summing / recursive sum | 404 | 103 | 7.00 | 188 | 102 | 0.00 | 2.2 | 1.0 | - | 1.03 | 7.00 | `sum_recursive` (equivalent) | as 11a, no Interval: letrec loop over the integer bounds behind one persistent_term read (Interval>>do: / Integer>>to: not replaced); a refused bound or a replaced method runs a second loop over the list of the Interval sent for (BT-6689; until then Interval, to_list, foldl closure) |
| 11r | [i <= 100] whileTrue: summing / recursive sum | 1195 | 304 | 8.00 | 169 | 102 | 0.00 | 7.1 | 3.0 | - | 202 | 8.00 | `sum_recursive` (equivalent) | letrec loop, sum and i threaded as loop arguments |
| 11s | (1 to: 100) do:, no assignment / Enum.each | 2265 | 596 | 103 | 851 | 454 | 3.00 | 2.7 | 1.3 | 34.3 | 142 | 100 | `each_range` (equivalent) | `Interval>>do:` -> Number>>runToBy:step:do:, a letrec loop with guarded BIFs and an is_function-guarded apply per element (BT-6656; until then a dispatched recursion per element) |

### Elixir alternates (net ns / red / words)

| Row | Elixir | Kind | ns | red | words |
|---|---|---|--:|--:|--:|
| 0 | `baseline` | floor | 0.00 | 0.00 | 0.00 |
| 6b | `enum_reduce_sum` | equivalent | 411 | 303 | 0.00 |
| 6b | `lists_foldl` | equivalent | 400 | 302 | 0.00 |
| 6c | `enum_each` | equivalent | 856 | 303 | 0.00 |
| 6i | `enum_reduce_sum` | equivalent | 2202 | 524 | 509 |
| 6j | `counts_reduce_sum` | equivalent | 2124 | 664 | 357 |
| 11q | `sum_recursive` | equivalent | 188 | 102 | 0.00 |
| 11q | `sum_reduce_range` | equivalent | 660 | 252 | 0.00 |
| 11r | `sum_recursive` | equivalent | 169 | 102 | 0.00 |
| 11r | `sum_reduce_range` | equivalent | 716 | 252 | 0.00 |
| 11s | `each_range` | equivalent | 851 | 454 | 3.00 |

### Raw (not net): baseline and caller-only share

| Row | Side | Fun | ns | red | words | caller red | caller words |
|---|---|---|--:|--:|--:|--:|--:|
| 0 | bt | baseline: | 1.24 | 1.00 | 0.00 | 1.00 | 0.00 |
| 0 | ex | baseline | 1.74 | 1.00 | 0.00 | 1.00 | 0.00 |
| 6b | bt | doSum:list: | 740 | 303 | 0.00 | 303 | 0.00 |
| 6b | ex | enum_reduce_sum | 413 | 304 | 0.00 | 304 | 0.00 |
| 6b | ex | lists_foldl | 402 | 303 | 0.00 | 303 | 0.00 |
| 6c | bt | doNoAssign:list: | 903 | 304 | 0.00 | 304 | 0.00 |
| 6c | ex | enum_each | 858 | 304 | 0.00 | 304 | 0.00 |
| 6i | bt | setSum:set: | 892 | 315 | 204 | 315 | 204 |
| 6i | ex | enum_reduce_sum | 2204 | 525 | 509 | 525 | 509 |
| 6j | bt | bagSum:bag: | 2553 | 882 | 608 | 882 | 608 |
| 6j | ex | counts_reduce_sum | 2126 | 665 | 357 | 665 | 357 |
| 11q | bt | sumIntervalDo: | 406 | 104 | 7.00 | 104 | 7.00 |
| 11q | ex | sum_recursive | 189 | 103 | 0.00 | 103 | 0.00 |
| 11q | ex | sum_reduce_range | 662 | 253 | 0.00 | 253 | 0.00 |
| 11r | bt | sumWhile: | 1196 | 305 | 8.00 | 305 | 8.00 |
| 11r | ex | sum_recursive | 171 | 103 | 0.00 | 103 | 0.00 |
| 11r | ex | sum_reduce_range | 717 | 253 | 0.00 | 253 | 0.00 |
| 11s | bt | intervalDoNoAssign: | 2266 | 597 | 103 | 597 | 103 |
| 11s | ex | each_range | 853 | 455 | 3.00 | 455 | 3.00 |
