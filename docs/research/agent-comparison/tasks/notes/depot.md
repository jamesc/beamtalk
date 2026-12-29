
# This depot

It is running. `./ops` is what the operator has:

```text
./ops log                                 what happened
./ops deploy                              load the changed files into the running depot; actors keep their state
./ops receive ITEM N                      goods arrive
./ops shelf ITEM                          what lies on the shelf
./ops available ITEM                      what can still be promised
./ops items
./ops reserve CUSTOMER ITEM N MS          hold goods for MS milliseconds; answers the number
./ops cancel NUMBER    ./ops collect NUMBER    ./ops reservations
```

- @OPS_MODULE@ answers these commands (all but `log` and `deploy`). You may add commands there; after a deploy they work through `./ops`.
- @MIGRATION@ If that fails, the process stays suspended with its old state, and the next deploy tries again.
- Don't stop or restart the running depot. You may try things out in it, but at the end the amounts of all goods must be as if you hadn't.
