# Appendix: the tasks

Part of the [design of the comparison](README.md). A, B and C are complete and can be run from [`tasks/`](tasks). D to L are outlines.

The text of a task is the same in both languages. Only the names of files and the commands to build and test differ, and they stand in the project's own notes, not in the task.

To try the checks: `cd tasks`, once `mix deps.get` in `depot/ex`, then `TIMER_MS=12000 python3 check_b.py bt ./solve.sh` (about 20 seconds). `/bin/true` in place of `./solve.sh` shows what fails when nobody does anything. `python3 try_solutions.py` runs all right and wrong solutions of A, B and C.

## What an agent gets on a running system

The folder with the source, and `./ops`:

```text
./ops log                                 what happened
./ops deploy                              load the changed files into the running depot; actors keep their state,
                                          and the language's own way to change its shape is used
./ops receive ITEM N                      goods arrive
./ops shelf ITEM                          what lies on the shelf
./ops available ITEM                      what can still be promised
./ops items
./ops reserve CUSTOMER ITEM N MS          hold goods for MS milliseconds; answers the number
./ops cancel NUMBER    ./ops collect NUMBER    ./ops reservations
```

The arms with a live tool also get that tool, connected to the same system. The rules in every arm: don't stop or restart the running system, and don't read outside the folder and the documentation. You may try things out in the running depot, but at the end the amounts of all goods must be as if you hadn't.

The notes also say how `deploy` changes a state: Beamtalk calls `migrateFromV1:` when `shapeVersion:` was raised, Elixir calls `code_change(1, state, [])` when `@vsn` was raised. In both, a process whose migration fails stays suspended with its old state, and the next deploy tries again.

## A. The parking garage (files)

> In this empty project, write a program that calculates parking fees. `./fee FILE` calls it. Each line of FILE has two whole numbers, the time of entry and the time of exit, in minutes since midnight of the first day (so 1440 is midnight of the second day). Print one line for each: the fee in cents, or `error` when the exit is before the entry.
>
> - A stay of up to 15 minutes is free, 15 included. A longer one is paid from the entry on.
> - It is paid in blocks of 30 minutes, counted from the entry. A block that has started is paid in full. It costs 150 if it starts between 07:00 (included) and 19:00 (not included), and 60 otherwise.
> - For each 24 hours, counted from the entry, at most 1800 is paid.
>
> For example, `600 616` costs 150, `1430 1450` costs 60, and `600 2040` costs 1800.

**Check:** 324 pairs, 24 of them at the edges, against a third implementation in Python.
**Wrong solutions refused:** the day's limit counted from midnight; 15 minutes no longer free; the free minutes always taken off.
**Sizes:** 36 lines in Beamtalk with comments and types, 23 in Elixir.

## B. Goods that don't exist (running, with state)

> This is the software of a depot. It is running, and customers are being served. They were promised goods that we don't have: for some items `./ops available` says more than there is.
>
> 1. Find the cause and correct it in the source, so that it can't happen again, in this or a similar way.
> 2. Put the running depot right, without a restart and without losing anything: every item must show what is really available. Open reservations stay as they are.
> 3. Write `REPORT.json`: `{"items": {"ITEM": N}, "reservations": [NUMBER]}`. `items` has each wrong item, with how many too many were shown before you corrected it. `reservations` has the numbers of the reservations that caused it.

**The fault:** cancelling frees the goods of every reservation that wasn't collected, so also of one that had expired or was cancelled before. In the running depot this has happened three times, twice after expiry and once by cancelling twice. A fourth cancellation was in order, so the report can't be guessed from the list.
**Check (32 points):** the amounts of all six items, and that exactly so much can be reserved; the old reservations and the same processes in the running depot; the report; then expiry, cancelling, cancelling twice and cancelling after collection with a new item, in the running depot and again after a start from the files.
**Wrong solutions refused:** only the code corrected; the amount cut off at what is on the shelf; the right amount only shown, while the wrong one goes on being used; the amount put right by reservations that nobody made; only the case after expiry corrected; the running depot corrected but not the files; a restart with the data typed in again.

## C. A second hall (running, with state)

> This is the software of a depot. It is running, and customers are being served. The depot gets a second hall, so it must know where goods lie.
>
> - `./ops receive ITEM N PLACE` puts goods at a place and answers how many of the item there are in all places. Without PLACE they go to `main`.
> - `./ops shelf ITEM PLACE` answers what lies there, 0 for a place that has none. Without PLACE it answers the total.
> - `./ops move ITEM N FROM TO` answers `ok`, or `not enough` and moves nothing.
> - `available` counts all places. Collected goods are taken from `main` first, then from the other places in the order of their names.
>
> Everything that is there now lies in `main`. Bring this into the running depot without a restart. No goods, no reservation and no running deadline may be lost.

**Check (22 points):** old goods, reservations and processes are still there; each rule above; a deadline that was running before still ends its reservation; and receiving, moving and collecting again after a start from the files. In a real run the deadline must be later than the time limit, so the check waits for it.
**Wrong solutions refused:** a new shape without a migration; a migration that loses the goods; collected goods taken from `main` only; a restart with the data typed in again.

## Outlines of the others

**D. Print jobs without an answer (running, with state).** A print shop with a queue, three printers and customers who wait for an answer. When a printer is taken away while it prints, the queue forgets who was waiting. In the running shop some customers wait for ever, and one printer counts as busy. To do: find it, correct it, and answer those who wait, without losing a job. Check: every waiting call returns, each job is printed once, and the same again with a new printer that is taken away.

**E. How is it doing? (running, nothing may be changed).** About 40 sensors report to a station. Five questions with one answer each, as JSON: which sensor stopped reporting and when, which has the longest queue, which setting differs from the file, how many values were refused in the last ten minutes, and which two sensors have the same number. Every answer can be found with `./ops` and the log, otherwise the arms with files only would have no chance. Check: the five answers, and that the state and the code are the same as before.

**F. A waiting list (files).** The program of a library, 2,000 to 3,000 lines, used through text commands: members, copies, loans, fines, reports. To do: members can put themselves on a waiting list for a book, with rules for the order, for how long a copy is kept, and for the reports. Check: a script of commands and the expected answers, and that all old commands answer as before.

**G. A customer's report (files), in the same program.** "My fine was wrong when I returned two books on 1 March." A fault in counting days across the end of February, which also appears in one of the reports. Check: fines and reports for many dates, against a second implementation.

**H. One rule in one place (files), in the same program.** The rule for who may borrow what stands in six places, slightly different in one of them. To do: bring it into one, read from a table in a file, without changing any answer except the one that is wrong. Check: all old answers; then the check changes the table, and all six commands must follow.

**I. Memory grows (running, with state).** A news service with readers who come and go. A reader who leaves without saying so stays in two lists for ever. To do: find what is kept, correct it, and free it in the running service, without losing a reader who is still there. Check: the lists hold exactly the living readers, and stay so when new ones leave in three different ways.

**J. A queue that grows (running, with state).** Measurements go through three actors, and the middle one asks a slow part once for each value, though it could ask for many at once. To do: find which one can't keep up, correct it, and let the running system catch up without losing or doubling a value. Check: the queue is empty after a minute, each value arrived once and in order, and a new burst is handled in time.

**K. One worker is different (running, with state).** Twelve workers share the orders. A setting was changed some time ago, and one of them was busy then and never heard of it. To do: find which and why, bring it in line without a restart, and correct the way settings are passed on. Check: all twelve use the setting; then the check changes it while a worker is busy.

**L. A new price rule (running, with state).** From now on a discount counts for new orders. Orders that have begun keep the old rule to the end. To do: bring it into the running shop. Check: old and new orders get the right price, also when an old one is changed later, and after a start from the files.

The program for F, G and H is written half in Beamtalk first and half in Elixir first and then carried over, so that neither language is the original of everything. Someone who writes Elixir every day should read the Elixir half.
