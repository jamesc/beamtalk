# beamtalk-process

Shared leaf crate for the OS child-process mechanics that several Beamtalk
binaries need (BT-5195):

- `winjob` (Windows): a kill-on-close Job Object, and `spawn_in_job`, which
  starts a child suspended, assigns it to the job, then resumes it, so no
  grandchild is ever born outside the job. Used by `beamtalk-exec` and
  `beamtalk-desktop-broker`.
- `escalate`: the SIGTERM → grace → SIGKILL policy loop. Used by
  `beamtalk-exec`, `beamtalk-desktop-broker` (`SpawnedFront::stop`) and
  `beamtalk-workspace` (`pid_liveness::kill_process`).
- `exit_code`: the shell convention for a child's exit status (`128 + signal`
  for a signal death). Used by `beamtalk-exec` and `beamtalk run`.
- `std_handles`: `disinherit_startup_handles`, called first thing in `main`
  by `beamtalk` and `beamtalk-mcp`, so on Windows a detached workspace node
  does not inherit the caller's stdout/stderr pipes and hold them open
  (BT-5376).
- `bounded_output`: `output_within`, a child's stdout and stderr with one
  deadline for the child and its pipes (a descendant may hold them). Used by
  `beamtalk`'s erl probe (`cookie_env`) and the CLI's subprocess tests.
- `descendants`: `contain` (Windows: put the process in a kill-on-close job)
  and `kill_and_reap` (Unix: stop, kill and reap the whole descendant tree),
  so no process a binary started outlives it, however it exits (BT-5641).
  Used by `beamtalk-lsp`.
- `spawn_gate`: `spawn` / `output` start a child through a process-wide gate
  that `kill_and_reap` closes first, so nothing starts after the final walk
  (BT-5629). Every spawn site that can run on an LSP background thread
  (`beamtalk-core`'s `erl` probes, the LSP's OTP lib-dir probe) must use it.
- `proc_stat`: `field`, the one parser for a Linux `/proc/<pid>/stat` line.
  Used by `descendants` and `beamtalk-workspace` (`pid_liveness`).
- `winproc` (Windows): `processes` (the process table), `image_path` (a
  process's executable) and `listening_tcp_ports` (the TCP ports a process
  listens on). Used by `beamtalk release` (the epmd that holds a release
  directory, BT-5381) and `beamtalk-desktop-broker`'s tests.

It has no dependencies beyond the platform bindings (`libc` on Unix, `windows-sys` on Windows), so any crate can sit on
it.
