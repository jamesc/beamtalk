# Concuerror schedule tests (BT-6412)

Exhaustive-schedule tests of a few small message protocols, run with
[Concuerror](https://github.com/parapluu/Concuerror) by `just concuerror`. Local tool,
not part of PR CI. It sits outside `runtime/test/` on purpose: rebar3 compiles that directory into every EUnit run, and the stubs reuse production module names. See `docs/development/testing-strategy.md` § Concuerror.

- `run.sh`: installs Concuerror at a pinned commit under `runtime/_build/concuerror`
  (git-ignored), builds the scaffolding, runs each test.
- `build_jobs.sh`: compiles the **real** `beamtalk_repl_jobs.erl` with its one
  `process_info(Pid, parent)` call (unsupported by Concuerror) routed through `stubs/cc_shim.erl`.
- `stubs/`: stand-ins for the two modules `beamtalk_repl_jobs` calls (`beamtalk_local_pg`,
  `beamtalk_workspace_install_job`) and the shim. They are only ever compiled by `run.sh`,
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
