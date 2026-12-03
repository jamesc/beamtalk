# beamtalk-env

Shared leaf crate: Beamtalk environment resolution.

- `home_dir()` — the home directory as Beamtalk sees it: `HOME`, then `USERPROFILE`, then the OS
  home, on every platform (the same order as the runtime's `beamtalk_platform:home_dir/0`).
- `beamtalk_root_dir()` — the global config directory (`~/.beamtalk`, overridable with
  `BEAMTALK_HOME`), shared by `beamtalk-project` and `beamtalk-workspace`.
- `sysroot_from_exe_path()` / `current_sysroot()` — the installation sysroot
  (`{sysroot}/bin/beamtalk` → `{sysroot}`), shared by `beamtalk-cli`, `beamtalk-lsp`,
  `beamtalk-package` and `beamtalk-examples`.
- `binary_in()` / `sibling_binary()` — a binary of the same install, in the running executable's
  own directory, so `beamtalk-mcp --start` runs its own bundle's `beamtalk` rather than one earlier
  on `PATH` (BT-5411); `beamtalk-cli` finds `beamtalk-compiler-port` the same way.

All live below their consumers so no one depends on another — the shared-leaf-module pattern from
[`docs/development/architecture-principles.md`](../../docs/development/architecture-principles.md) §6.
