# Concuerror schedule tests (BT-6412)

Exhaustive-schedule tests of a few small message protocols, run with
[Concuerror](https://github.com/parapluu/Concuerror) by `just concuerror`. Local tool,
not part of PR CI. It sits outside `runtime/test/` on purpose: rebar3 compiles that directory into every EUnit run, and the stubs reuse production module names. See `docs/development/testing-strategy.md` § Concuerror.

- `run.sh`: installs Concuerror at a pinned commit under `runtime/_build/concuerror`
  (git-ignored), builds the scaffolding, runs each test.
- `build_jobs.sh`: compiles the **real** `beamtalk_repl_jobs.erl` with its one
  `process_info(Pid, parent)` call (unsupported by Concuerror) routed through `stubs/cc_shim.erl`.
- `stubs/`: stand-ins for the modules the tested code calls (`beamtalk_local_pg`,
  `beamtalk_workspace_install_job`, `beamtalk_logging_config`, `cc_sys`) and the shims. They are only ever compiled by `run.sh`,
  never into the runtime.
- `cc_jobs_tests.erl`: the job finishing while an interrupt for it arrives (BT-6414).
- `build_stop.sh`, `cc_stop_tests.erl`: the bounded-wait stop `beamtalk_stop:stop/3` (BT-6415).
  The real module is compiled with its one `sys:terminate/3` call routed through
  `stubs/cc_sys.erl` (the real call uses `erlang:monitor/3`, which Concuerror does not support
  with a finite timeout). Three tests: stop in time, target ignores the stop past the deadline,
  target dies by itself mid-stop.
- `cc_stops_tests.erl`: `cancel-tests` racing a stoppable test run that registers late, starts, or
  finishes by itself (BT-6416). Runs the real `beamtalk_repl_test_runs`; `beamtalk_repl_test_stops`
  is compiled from a copy (see `build_jobs.sh`).
- `build_pg.sh`: compiles the **real** `beamtalk_local_pg.erl` and OTP's own `pg` for the
  test. `pg` is a gen_server and Concuerror supports neither `erlang:monitor/3` (which
  `gen:do_call` uses), `net_kernel:monitor_nodes` nor `nodes()`, so `pg` runs on renamed
  copies of `gen_server`/`gen` and a copy of `pg`, each with that one call changed by `sed`
  (checked, so an OTP change fails the build by name) plus a `cc_state` call to read its state.
- `cc_pg_tests.erl`: join, leave and member death in `beamtalk_local_pg` (BT-6418).
- `build_heir.sh`, `cc_heir_tests.erl`: the real `beamtalk_ets_heir` (BT-6417), with its one
  `gen_server:call` routed through `stubs/cc_shim.erl` (Concuerror does not support the
  `erlang:monitor/3` OTP 28's `gen:call` uses) and `beamtalk_logging_config` stubbed. Three
  tests: an owner dying while the restart claims, an owner killed at any point of its claim, and
  two owners claiming one table name. Each checks the table survives, the restarted owner owns
  it (not the heir), and every row reported written is there. The third found the
  `ensure_table/2` create race (`ets:whereis` then `ets:new`), fixed in the same change.
  Concuerror has no `ets:setopts`, so the tests create every table with the heir already
  running (`maybe_set_heir/1` is not reached). The restart is told of the death by a monitor set
  at spawn, as a supervisor's link is: ERTS hands a dead owner's tables to the heir before it
  sends that signal, and a monitor taken after the exit can race the handover.
- `build_class.sh`, `cc_class_tests.erl`, `stubs/beamtalk_object_class.erl`,
  `stubs/beamtalk_class_registry.erl`: the real `beamtalk_class_builder:start_or_update/2`
  (BT-6440; a copy that also exports it, which the module does only under `TEST`) against a
  **model** of `beamtalk_object_class:start/2` / `update_class/2` and of a removal. The real
  class modules are an ETS-heavy gen_server stack (class supervisor, monitor, metadata and
  index tables), which testing-strategy.md rules out; so these tests check the builder's retry
  logic against the contract the real calls document, not the real calls. Three tests: a
  define racing `removeFromSystem` of the loaded class (BT-6430, 13 schedules), a define
  racing a kill at any point of its own start (BT-6433, 7), and a define racing a kill of the
  loaded class (13). `build_class.sh DIR noretry` builds the builder with the retries off,
  the pre-fix code; all three tests fail on it (run it by hand to check a change to the model).
