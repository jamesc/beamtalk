# Environment variables

Every environment variable the code reads, with what it does. `scripts/ci/check_env_docs.py` (run by `just lint-env-docs`, part of `just lint`) fails when code reads a name that is not a row in a table below, and when a row names a variable nothing reads.

The check scans `*.rs`, `*.erl`, `*.hrl`, `*.ex`, `*.exs` and `*.escript` for `env::var`, `env!`, `option_env!`, `os:getenv`, `System.get_env`, the helper wrappers `require_env`/`env_or*`/`env_flag*`/`read_env*`, and `*ENV*`/`*VAR*` constants. In `*.sh`/`*.bash` it finds `$NAME` / `${NAME}` only when the name starts with `BEAMTALK_`, `BT_`, `E2E_`, `VS_BENCH_` or `VD_BENCH_`. Cargo's own build-script variables (`OUT_DIR`, `CARGO_MANIFEST_DIR`, `CARGO_PKG_*`, `CARGO_CFG_*`) are exempt.

**What the check cannot see:** un-prefixed shell knobs (for example `SKIP_ERLANG`, `SKIP_NODE`, `SKIP_NET`, `MISE_*` and `SKILLS_INIT_*` in `scripts/setup-cloud.sh` and `scripts/cloud-doctor.sh`, `PREFIX` in `scripts/install.sh`), because a shell variable without a project prefix cannot be told from a script-local one; names built at run time; and wrappers with other names. Read the header comment of each script for those.

Each row describes the read site, not an end-to-end run; rows for test knobs were checked against the code only.


## Runtime and CLI

Read by shipped binaries and the runtime. Unset means the default behaviour.

`beamtalk` takes one snapshot of its environment in `main` (`beamtalk_env::Env`) and derives its directories from it once (`beamtalk_cli::env::BeamtalkPaths`); every command group receives both as arguments instead of reading the process environment itself (BT-6056), and the `env-read-in-commands` banned pattern (`scripts/ci/lint-banned-patterns.sh`, with no allowlist entry) fails on any new read. Precedence for the directory variables is `BEAMTALK_HOME` (an empty value counts as unset), then `HOME`, then `USERPROFILE` (empty counts as unset), then the OS profile folder; the table in `crates/beamtalk-cli/src/env.rs` lists the rest. A node the CLI starts gets its environment from the same resolved value (`beamtalk_process::erl::ErlCommand`), never from a second read.

| Variable | Meaning |
|---|---|
| `BEAMTALK_HOME` | Root for workspace state; default `~/.beamtalk`. The CLI, the detached BEAM node, `beamtalk workspace` and the VS Code extension all honour it (`crates/beamtalk-env/src/home.rs`). An empty value counts as unset. The CLI always sets it on the BEAM nodes it starts, to the absolute root it resolved itself, so a node never resolves its own (BT-5658). Without it, both sides use `<home>/.beamtalk`, with `<home>` = `HOME`, then `USERPROFILE` (empty counts as unset), then the OS profile folder (Rust only), on every platform: `beamtalk_env::home_dir` and `beamtalk_platform:home_dir/0`, pinned by `beamtalk_root_dir_conformance.json`. Code running in a workspace therefore sees `BEAMTALK_HOME` set, and any `beamtalk` it starts inherits that root. |
| `BEAMTALK_WORKSPACE` | Name of an explicit workspace session; highest priority when the CLI picks a workspace (`crates/beamtalk-cli/src/paths.rs`). |
| `BEAMTALK_WORKSPACE_TIMEOUT` | Overrides the workspace idle timeout, in seconds (`IDLE_TIMEOUT_ENV_VAR`, `crates/beamtalk-workspace/src/lib.rs`). |
| `BEAMTALK_SESSION_IDLE_SECONDS` | How long a detached REPL session stays resumable, in seconds; default 4 hours. Read by the workspace node after the `session_idle_seconds` application env. |
| `BEAMTALK_IDE_DIR` | Folder of a built IDE that `beamtalk ide` starts; the `--ide-dir` flag takes priority (`crates/beamtalk-cli/src/commands/ide.rs`). The desktop app doesn't read it for its windows. |
| `BEAMTALK_NO_BUILD_LOCK` | Set to a non-empty value other than `0` to skip the project build lock (`_build/.build.lock`), for filesystems without advisory-lock support; concurrent beamtalk processes in one project are then not serialised (`crates/beamtalk-process/src/file_lock.rs`). |
| `BEAMTALK_NODE_NAME` | Node name for the REPL; the `--node` flag takes priority. |
| `BEAMTALK_PROPERTY_SEED` | Base seed of the property tests, `N` or `random` (`random` draws one and prints it first). Read once through `Env` by `beamtalk test`; the `--property-seed` flag takes priority (ADR 0163, `crates/beamtalk-cli/src/commands/test/property.rs`). |
| `BEAMTALK_PROPERTY_CASES` | Case count that overrides every property's own, for a soak; the `--property-cases` flag takes priority. |
| `BEAMTALK_REPL_PORT` | Port for the REPL listener (`crates/beamtalk-cli/src/commands/repl/mod.rs`); `0` is OS-assigned. |
| `BEAMTALK_COOKIE_HOME` | Internal. The CLI and the release launcher start `erl` with a private directory holding the cookie as its home, so no cookie is in argv (BT-5185); this names that directory. The node restores the home variables and removes it on boot (`crates/beamtalk-cli/src/commands/cookie_env.rs`, `beamtalk_cookie_home:restore/0`). Not meant to be set by hand. |
| `BEAMTALK_ORIG_HOME` | Internal. The `HOME` the private cookie home replaced (`set:<value>` or `unset`), for `beamtalk_cookie_home:restore/0`. |
| `BEAMTALK_ORIG_HOMEDRIVE` | Internal. As `BEAMTALK_ORIG_HOME`, for Windows' `HOMEDRIVE` (and the same name with a `HOMEPATH` suffix for `HOMEPATH`). |
| `BEAMTALK_ORIG_PATH` | Internal. The `PATH` that a release's start script was called with (`set:<value>` or `unset`), before Erlang puts its own directories in front. The node takes it out of its environment when it starts (`beamtalk_original_path:capture/0`) and answers it as `System originalPath`. |
| `HOMEDRIVE` | Windows. With `HOMEPATH`, where `erlexec` takes a node's home (and so `.erlang.cookie`) from; the CLI and launcher point both at the private cookie home while a node boots. |
| `BEAMTALK_STDIN_REDIRECTED` | Internal, Windows. `beamtalk run` and the `.cmd` launchers of a release (`eval`, `rpc`) and an escript set it to `1` when stdin is not a console, and `beamtalk test`, a workspace node and a release's `foreground` always, since their node's stdin is the null device, so that the node reads end of input from the null device instead of failing (`crates/beamtalk-process/src/erl/stdin.rs`, `beamtalk_null_stdin.erl`; BT-7004). Not meant to be set by hand. |
| `SSH_CONNECTION` | Set by `sshd` for a login over ssh. When it or `SSH_CLIENT` is set and stdin is not a terminal, a missing `erl`/`erlc` adds the non-interactive-`PATH` hint (`beamtalk_process::erl::spawn_failure`, BT-6617; `docs/development/remote-access.md`). Read only; never set by Beamtalk. |
| `SSH_CLIENT` | Set by `sshd` for a login over ssh. When it or `SSH_CONNECTION` is set and stdin is not a terminal, a missing `erl`/`erlc` adds the non-interactive-`PATH` hint (`beamtalk_process::erl::spawn_failure`, BT-6617; `docs/development/remote-access.md`). Read only; never set by Beamtalk. |
| `BEAMTALK_WS_ALLOWED_HOSTS` | Comma-separated hostnames the workspace WebSocket accepts in `Host`/`Origin` besides loopback and the bound IP (reverse proxy, MagicDNS). See `docs/development/remote-access.md`. |
| `BEAMTALK_COOKIE` | Erlang cookie the MCP server uses with `--port`; must be non-empty then. |
| `BEAMTALK_WORKSPACE_BOOT_TIMEOUT_SECS` | MCP server: how long `--start` waits for `beamtalk workspace start`, which compiles the project first, in seconds; default 600. |
| `BEAMTALK_WORKSPACE_TCP_TIMEOUT_SECS` | MCP server: how long to wait for the workspace TCP port; the code default is 60. |
| `BEAMTALK_MCP_EVAL_TIMEOUT` | MCP server: timeout for `eval`, in seconds; default 30. The `evaluate` tool's `timeout_secs` overrides it per call. |
| `BEAMTALK_MCP_TEST_TIMEOUT` | MCP server: how long `test` and `test_result` wait for the end of a test run before they answer how far it is, in seconds; default 120. |
| `BEAMTALK_REPL_STARTUP_TIMEOUT_MS` | MCP client: how long to wait for a shared REPL to start, in milliseconds. |
| `BEAMTALK_COMPILER_PORT_BIN` | Path of the compiler port binary; checked before the build directories and `PATH`. Every node the CLI starts to run code (`run`, `test`, `test-script`, `test-docs`, REPL, workspace) gets it set to the binary beside the running `beamtalk`, or to the caller's own value if set. A workspace whose compiler can't start does not start and says why. `beamtalk release` with `include-compiler` packs the binary beside the running `beamtalk`, and the one named here only when there is none. |
| `BEAMTALK_BUILD_FOR_VERSION` | Set by a workspace for the `beamtalk deps build` that it runs in a `:sync`: its own version. A command of another version refuses, as the workspace doesn't load code that another version compiled. |
| `BEAMTALK_CLI_BIN` | Path of the `beamtalk` command a workspace runs to build changed dependencies. Every node the CLI starts with a compiler gets it set to the running `beamtalk`, or to the caller's own value if set; checked before the build directories and `PATH`. |
| `BEAMTALK_EXEC_PORT_BIN` | Path of the exec port binary (`beamtalk-exec`); checked before the build directories and `PATH`, but after the helper that a release holds itself (`beamtalk_exec_port.erl`, BT-7278). Every node the CLI starts (`run`, `test`, REPL, workspace) gets it set to the helper beside the running `beamtalk`, or to the caller's own value if set (`beamtalk_process::erl::pin_exec_helper`, BT-6159), so an install never depends on `PATH` to find it. `beamtalk release` ignores the variable and packs the helper beside the running `beamtalk`. |
| `BEAMTALK_RUNTIME_DIR` | Explicit runtime directory; an invalid directory is a hard error (`crates/beamtalk-core/src/ffi_type_specs.rs`). |
| `BENCH_TMP` | Benchmarks only (`benchmarks/edit-critical-section/`). Directory for the throwaway `HOME` the benchmark workspace uses; default `/tmp`. `run.sh` sets it to its output directory. |
| `BEAMTALK_STUBS_DIR` | Overrides the sysroot-derived directory of distribution stubs; an invalid value only logs a warning. |
| `BEAMTALK_CACHE_DIR` | Base directory of the shared OTP type-spec cache; default is the platform cache directory. |
| `BEAMTALK_ALLOW_INSECURE_GIT` | `1` lets a plaintext (`http://`, `git://`) git URL be used for a dependency, a native dependency (manifest or `beamtalk.lock`) or the registry index; otherwise it is refused on first resolve and on locked builds alike (`ALLOW_INSECURE_GIT_ENV`, `crates/beamtalk-package/src/manifest/git_url.rs`). |
| `BEAMTALK_ALLOW_OLDER_TOOLCHAIN` | `1` turns the error for a package whose `min-beamtalk` is newer than the running toolchain into a warning (`crates/beamtalk-project/src/min_beamtalk.rs`; BT-6837). Forwarded to a workspace node, which reads it when it starts. |
| `BEAMTALK_GIT_TIMEOUT_SECS` | Whole seconds a network git command (clone, fetch, pull, push, ls-remote) run by the CLI may take before it is stopped; default 300 (30 for the tag-exists probe `beamtalk publish` makes before tagging, and for a refresh of the registry index when there is a cached copy to fall back on, except in `publish`). A timeout names the operation and the remote. Local git commands have a fixed 120s limit (`crates/beamtalk-cli/src/commands/git_exec.rs`). |
| `BEAMTALK_REGISTRY` | Overrides the package registry index location (`crates/beamtalk-cli/src/commands/deps/registry.rs`). |
| `BEAMTALK_REGISTRY_CACHE_DIR` | Overrides where a git-backed registry index is cached. |
| `BEAMTALK_NO_FILE_LOG` | `1` disables the workspace file logger (`workspace.log`). |
| `BEAMTALK_REMOTE_COMMAND` | The remote `beamtalk` (or `beamtalk-mcp`) program for an `ssh://` address, like `--remote-command`, which wins over it; a leading `~/` is sent as `"$HOME"/`, `~user/` is refused. Unset or empty: the program name, found on the remote non-interactive `PATH` (ADR 0165; `REMOTE_COMMAND_VAR`, `crates/beamtalk-process/src/ssh.rs`). |
| `BEAMTALK_RUN_ONLY` | `1` makes the `rebar3 eunit` pre-hook (`compile_fixtures.escript`) skip its `cargo build --bin beamtalk` and take `target/debug/beamtalk` as given. `just run-test-runtime` sets it (BT-6089). |
| `GITHUB_ACTIONS` | Set by GitHub in every job. With it, `scripts/ci/eunit-isolation.escript` prints one `::error::` annotation per failed module of a node group, and `just test-runtime` streams its output instead of buffering it (BT-6084). |
| `BEAMTALK_NEXTEST_ARCHIVE` | Path of a nextest archive for `scripts/ci/check-rust-partition.sh` to list instead of building the test binaries. `just run-check-rust-partition` sets it (BT-6089). |
| `BEAMTALK_NO_FOREGROUND_PRUNE` | Set by tests and harnesses so the workspace never prunes the real workspaces directory at start-up. |
| `BEAMTALK_EUNIT_PROGRESS` | Set (not `0`), `runtime/rebar.config.script` adds the `beamtalk_eunit_progress` EUnit listener beside rebar3's reporter: it prints each module's start and end and names a test or fixture that runs past the stall threshold. It applies to the runs that go through `rebar3 eunit` (`just test-runtime-one-node`, `just test-runtime-paths`), which then also stream their output as it arrives; the node groups of `just test-runtime` do not use it (BT-5865, BT-6048). |
| `BEAMTALK_EUNIT_SUREFIRE_DIR` | Set, `runtime/rebar.config.script` makes `rebar3 eunit` also write a surefire XML per module into this directory. `just test-runtime` puts the reports of its node groups there too, and `just test-runtime-one-node --check-groups` uses it to compare the test cases of both runs (BT-6078, BT-6084). |
| `BEAMTALK_EUNIT_PROGRESS_STALL_S` | `beamtalk_eunit_progress`'s stall threshold in seconds; default 60. |
| `BEAMTALK_SSH_COMMAND` | The local ssh program and its leading options for an `ssh://` address, split into words with POSIX-style quoting and no shell; its options come before Beamtalk's, so they win. Unset or blank: `ssh` from `PATH` (ADR 0165; `SSH_COMMAND_VAR`, `crates/beamtalk-process/src/ssh.rs`). |
| `BT_CORPUS_SEEDS` | Tests only (`beamtalk_workspace_edit_interleaving_tests`, BT-5957). How many seeds of the edit-executor interleaving corpus run; default 8; `just test-edits-soak` (nightly) sets 100. |
| `BT_CORPUS_FIRST` | Tests only. The first seed of that corpus's run; default 1. `just test-edits-soak` makes it from the date, so each night runs seeds of its own (BT-7208). |
| `BT_KILL_TABLE` | Tests only (`beamtalk_repl_loader_tests`, BT-7208). `all` kills the job of each kind of edit at every step of the install journal; unset, at three steps. `just test-edits-soak` sets it. |
| `BT_CORPUS_SEED` | Tests only. Runs one seed of that corpus, to reproduce a failure it named. |
| `BT6313_PRINT` | Tests only (`type_checker/tests/bt6313_assignable_snapshot.rs`, BT-6313). Set to any value to print the snapshot's group table, with each group's first pair, for re-baselining `EXPECTED` on purpose. |
| `BEAMTALK_PROPTEST_RANDOM` | Tests only (`test_support::proptest_config_default`, `crates/beamtalk-core/src/test_helpers.rs`, BT-6464). Set to any value to give Rust proptest a random seed each run; unset, every property draws from the fixed `PROPTEST_FIXED_SEED`, so a commit generates the same cases on every run. The nightly extended run (`fuzz.yml`) sets it. `PROPTEST_RNG_SEED=<u64>` picks a seed explicitly and wins over the fixed one. |
| `PROPTEST_CASES` | Tests only. proptest's own count of cases per property; the nightly extended run sets it. `line_break_property_tests` (BT-7122) runs 256 without it. |
| `BEAMTALK_CODEGEN_DIAGNOSTICS` | `1` enables codegen diagnostics. |
| `BEAMTALK_WARN_STATEACC` | `1` enables the state-accumulator warning. |
| `BEAMTALK_CORE_SNAPSHOT_DIR` | When set, `build-stdlib` writes `.core` snapshots there and skips incremental reuse (`just core-diff`). |
| `BEAMTALK_CORE_SNAPSHOT_ONLY` | Opt-in for snapshot-only output (`crates/beamtalk-cli/src/commands/util.rs`). |
| `BEAMTALK_THREADING_MODE_CENSUS` | Path of a file the compiler appends a `THREADMODE` line to for each `Threaded`/`ConditionalLoop` node (with its method kind: actor method, actor closure, class method, value type, REPL) every time `verify_threaded_ir` checks it (a re-wrapped node appears more than once; `scripts/ci/threading-mode-histogram.py` dedups) (`crates/beamtalk-codegen/src/core_erlang/threaded_ir/census.rs`). Unset: nothing is written. Read by `just verify-threaded-ir`'s histogram (BT-5947). |
| `BEAMTALK_CLI_PATH` | Desktop broker: path of the `beamtalk` CLI. Honoured in release builds and trusted as-is, like `PATH`, which the broker also searches: both come from the user's own environment. The LiveView front looks for `beamtalk-exec` and `beamtalk-mcp` beside it, too, when the agent is first used (`BtAttach.Agent.Installation`). `beamtalk ide` sets it to itself for the IDE it starts, unless it is set already. |
| `BEAMTALK_ATTACH_LAUNCHER` | Desktop shell: path of a locally built `bt_attach` launcher. Debug builds only; a release build ignores it (BT-5194) and finds its IDE where `beamtalk ide` does, else uses the bundled one (BT-7348). |
| `BEAMTALK_BUILD_CHANNEL` | Distribution channel (`edge`, `nightly`) of a CI build; set by `edge.yml` and `nightly.yml`. |
| `BEAMTALK_BUILD_COMMIT` | Commit being built when there is no `.git` directory; otherwise `git rev-parse` is used. |
| `BEAMTALK_BUILD_ID` | Compile-time (`env!`) build identity of the compiler port; set by a build script. |
| `BEAMTALK_VERSION` | Compile-time (`env!`) version baked into `__beamtalk_meta`; set by a build script. |
| `BEAMTALK_DIRTY_TAG` | Compile-time (`env!`) tag that keeps dirty-tree compilers from sharing provenance; set by a build script. |
| `BEAMTALK_SPEC_MAPPING_STAMP` | Compile-time (`env!`) stamp for the type-spec mapping; set by a build script. |
| `BEAMTALK_NIGHTLY` | `scripts/install.sh`: `1` installs the nightly build. |
| `BEAMTALK_EDGE` | `scripts/install.sh`: `1` installs the edge build. |
| `BEAMTALK_IGNORE_RUNNING` | `scripts/install.sh`, `scripts/refresh-edge.sh`, `just install`: `1` replaces an install that running workspaces use (same as `--ignore-running`). |
| `BEAMTALK_RETRY_DELAY` | `scripts/install.sh`: first retry delay in seconds for `--edge`/`--nightly` downloads (default `5`, doubled per retry, 4 attempts). Non-numeric values fall back to `5`. For tests. |
| `BEAMTALK_PREFIX` | Install prefix for `scripts/install.sh` (default `~/.beamtalk`, same as `--prefix`) and `scripts/refresh-edge.sh` (default `/usr/local`). |
| `BEAMTALK_RELEASES_URL` | `scripts/install.sh`: address of the releases, in place of `https://github.com/jamesc/beamtalk/releases`: `https://…`, or `file:///…` for a directory of this machine. See `docs/beamtalk-installation.md` § Installing from a mirror or a directory. `scripts/refresh-edge.sh` ignores it with a warning. |
| `BEAMTALK_INSTALLER_URL` | `scripts/refresh-edge.sh`: installer to run when the edge build is stale; its checksum is read from `<url>.sha256`. For tests; lifts the https-only rule for the installer fetches. Ignored with a warning when `CLAUDE_CODE_REMOTE=true`. |
| `BEAMTALK_INSTALLER` | `scripts/refresh-edge.sh`: path of a local installer, run unverified; wins over the URL. Ignored with a warning when `CLAUDE_CODE_REMOTE=true`. |
| `BEAMTALK_EDGE_BASE_URL` | `scripts/refresh-edge.sh`: download base for the tarball checksum (default: the edge release). For tests; ignored with a warning when `CLAUDE_CODE_REMOTE=true`. |
| `BEAMTALK_PINS_REF` | `scripts/setup-cloud.sh`: git ref of `.tool-versions` fetched when the checkout has none; default `main`. |
| `RELEASE_NODE` | Release launcher's `-sname` override (the name part of `-name` under `RELEASE_DISTRIBUTION=tls`); the workspace node uses it as its `workspace_id`. |
| `RELEASE_STOP_TIMEOUT` | Release launcher's `stop`: how many seconds (a whole number above 0, default 60) it waits for the node's process to exit before it fails (see `docs/development/deploying.md` § Stopping a release). |
| `RELEASE_HOST` | Release launcher, under `RELEASE_DISTRIBUTION=tls` (the cross-host opt-in, ADR 0126 amendment D2; see `docs/development/deploying.md` § Clustering across hosts): this host's name, fully qualified (at least one '.') or an IP address, the host part of `-name`. Checked by `beamtalk_release_launcher:tls_preflight/2`. |
| `RELEASE_DIST_INTERFACE` | Release launcher, under `RELEASE_DISTRIBUTION=tls`: the one IP address distribution and epmd listen on (no default; `0.0.0.0` only when named). Parsed by `beamtalk_dist_address:parse/1`, the shared loopback rule. |
| `RELEASE_SSL_DIST_OPTFILE` | Release launcher, under `RELEASE_DISTRIBUTION=tls`: the `-ssl_dist_optfile`; it must set `{verify, verify_peer}` and a CA (`cacertfile` or `cacerts`) on both sides and `{fail_if_no_peer_cert, true}` on the server side, keep host-name checking on, allow only TLS 1.2 or later, and its key file must not be readable by other users. See `docs/development/deploying.md` § Clustering across hosts. |
| `ERL_EPMD_ADDRESS` | Erlang's epmd address (a comma-separated list). The REPL sets a loopback value unless an operator exported one. A node's distribution listener stays on loopback unless an entry is a non-loopback IP address; `localhost`, `::1`, any `127.x.x.x` and unparseable values keep it pinned (`tests/conformance/loopback_dist_conformance.json`). |
| `ERL_EPMD_PORT` | Non-default epmd port (`crates/beamtalk-workspace/src/epmd.rs`). The CLI's epmd queries use it, and every `erl` it spawns, including detached workspace nodes, gets it (`pin_epmd_loopback`), so setting it gives a user or CI job its own node-name namespace. |
| `ERL_CRASH_DUMP_SECONDS` | Set to `0` on every node the CLI, the desktop broker and the release launchers start (`crates/beamtalk-workspace/src/lib.rs`, `disable_crash_dump`), so no `erl_crash.dump` is written into the project directory. |
| `ERL_COMPILER_OPTIONS` | Erlang's own extra compiler options, which `erlc` applies to a package's `native/*.erl` modules. `beamtalk build` and `beamtalk test` read it only to notice a change (`crates/beamtalk-cli/src/erlc.rs`): a different value compiles every native module again. |
| `GIT_ALLOW_PROTOCOL` | Set by the build on the rebar3 it runs for native dependencies (`https:ssh`, plus `http:git` with `BEAMTALK_ALLOW_INSECURE_GIT=1` and `file` when a declared or locked dependency uses `file://`), so git refuses any other transport before connecting, transitive dependencies included (`crates/beamtalk-cli/src/commands/build/native.rs`). An inherited value is not passed through. |
| `RUST_LOG` | Enables tracing in the CLI when set; default is no logs. |
| `NO_COLOR` | Disables the colour output of the REPL and of `beamtalk test`. |
| `TERM` | `dumb` disables the colour output of the REPL and of `beamtalk test`. |
| `HOME` | Home directory for `~/.beamtalk` on every platform, Windows included (then `USERPROFILE`). Also forwarded to the workspace node for `~/.erlang.cookie` and epmd. |
| `TZ` | Time zone of `DateTime toLocal`. The CLI forwards it to the detached workspace node (`crates/beamtalk-process/src/erl/mod.rs`, BT-7267). |
| `PATH` | Read by `crates/beamtalk-cli/src/commands/release/launcher.rs` (launcher tests prepend a fake directory), and by the desktop broker, which looks there for `beamtalk`, `erl` and `claude` (`crates/beamtalk-desktop-broker/src/search_path.rs`). |
| `COMSPEC` | Windows shell used by `beamtalk_os.erl`; default `cmd.exe`. |
| `SHELL` | Desktop broker: the login shell, asked once for its `PATH` when the app's own `PATH` lacks `beamtalk`, `erl` or `claude` (`crates/beamtalk-desktop-broker/src/search_path.rs`). |
| `APPDIR` | Desktop app on Linux: the folder of the `AppImage`, set by its start script. An app that runs from it sets `GDK_BACKEND=x11`, since Wayland lets no app place its windows (`desktop/src-tauri/src/main.rs`). |
| `SSH_AUTH_SOCK` | Socket of the person's ssh agent. The LiveView IDE hands it on with each push, because the workspace's own environment has none (`git-push`, BT-7484). Unset or empty: the push goes without an agent. |
| `TMPDIR` | First choice for `File tempDirectory`; then `TMP`, then `TEMP` (`beamtalk_file.erl`), then a platform default. |
| `TMP` | Second choice for `File tempDirectory`; see `TMPDIR`. |
| `TEMP` | Third choice for `File tempDirectory`; see `TMPDIR`. |
| `USERPROFILE` | Home directory for `~/.beamtalk` when `HOME` is unset or empty (step 2 of `beamtalk_env::home_dir` and `beamtalk_platform:home_dir/0`); the native Windows profile folder. |

## LiveView IDE (`editors/liveview`)

Read by `config/runtime.exs` and the `bt_attach` application.

| Variable | Meaning |
|---|---|
| `PORT` | HTTP port; default 4000. |
| `PHX_SERVER` | When set, starts the endpoint (release use). |
| `PHX_HOST` | Public host name; advertises `https://<host>:443`. |
| `SECRET_KEY_BASE` | Phoenix secret key base. |
| `DNS_CLUSTER_QUERY` | DNS query for clustering. |
| `SOME_APP_SSL_KEY_PATH` | Appears only in a commented-out HTTPS example in `runtime.exs`. |
| `SOME_APP_SSL_CERT_PATH` | Appears only in a commented-out HTTPS example in `runtime.exs`. |
| `BT_ATTACH_BIND_IP` | Bind address (e.g. `::`, `0.0.0.0`); unset binds loopback only. A non-loopback bind with no OIDC and no `BT_IDE_DEV_AUTH` refuses to boot unless `BT_IDE_ALLOW_UNAUTHENTICATED=1`. An unparseable value raises. |
| `BT_ATTACH_NODE_SUFFIX` | Suffix for the front's distribution name; the desktop broker sets it to the workspace id. Without it the name is `bt_attach_<unique integer>@localhost`. |
| `BT_ATTACH_PORT_FILE` | File the front writes its chosen port to; the desktop broker reads the same name. |
| `BT_IDE_ALLOW_UNAUTHENTICATED` | `1` lets a non-loopback bind boot without an auth gate; a warning is logged on every boot. |
| `BT_IDE_DEV_AUTH` | `1`, `true` or `yes` enables development authentication. |
| `BT_IDE_CONFIG` | Path of the IDE config file (`ide.toml`), read by the front and the desktop broker. |
| `BT_IDE_AGENT` | `claude` switches the coding agent on, `off` switches it off; wins over `provider` in the `[agent]` table of `ide.toml`. Unset and with no such table, it is off. It stays off with OIDC and on a non-loopback bind (`BtAttach.Agent`). |
| `BT_IDE_AGENT_EFFORT` | How hard the coding agent thinks when its panel is set to *Default*: `low`, `medium`, `high`, `xhigh` or `max`. Wins over `effort` in the `[agent]` table of `ide.toml`; unset, the model's own default. With another value and the agent on, the front does not start. |
| `BT_IDE_AGENT_MODEL` | Model of the coding agent when its panel is set to *Default*: a short or a full name of Claude Code. Wins over `model` in the `[agent]` table of `ide.toml`; unset, the account's default. With a value that cannot be a name and the agent on, the front does not start. |
| `BT_IDE_AGENT_TURN_MINUTES` | Longest time one turn of the coding agent may work, 1 to 1440 minutes; waiting for an answer does not count. Wins over `turn_minutes` in the `[agent]` table of `ide.toml`; default 30. With another value and the agent on, the front does not start. |
| `BT_WORKSPACE_NODE` | Workspace node to attach to; default `beamtalk_workspace_spike@localhost`. |
| `BT_WORKSPACE_COOKIE_FILE` | LiveView front: path of a file holding the workspace node's cookie (normally `~/.beamtalk/workspaces/<id>/cookie`, or a mounted secret). Preferred over `BT_WORKSPACE_COOKIE`. |
| `BT_WORKSPACE_COOKIE` | LiveView front: the workspace node's cookie itself. Still accepted; the front moves it out of its OS environment when the application starts, so the processes it starts after that do not inherit it (ones started earlier, such as the release scripts, do). Prefer `BT_WORKSPACE_COOKIE_FILE`. |
| `BT_WORKSPACE_ID_ARG` | Workspace id handed to the `beamtalk_home` eval, never interpolated into the eval string. |
| `BT_OIDC_ISSUER` | OIDC override of the config file's issuer. |
| `BT_OIDC_CLIENT_ID` | OIDC client id override. |
| `BT_OIDC_CLIENT_SECRET` | OIDC client secret. |
| `BT_OIDC_REDIRECT_URI` | OIDC redirect URI override. |
| `BT_OIDC_ROLES_OWNER` | Comma-separated groups mapped to the owner role. |
| `ACME_SECRET` | Test fixture only: a `client_secret_env` name in `ide_config_test.exs`. |

## Tests, coverage and diagnostics

Only affect test, coverage, bless and benchmark runs. None changes shipped behaviour.

| Variable | Meaning |
|---|---|
| `BEAMTALK_REQUIRE_ERLANG` | Makes a missing Erlang toolchain a test failure instead of a skip; `CI` has the same effect. |
| `BEAMTALK_REQUIRE_RUNTIME` | CI sets it so a missing runtime fails agreement tests instead of skipping them. |
| `BEAMTALK_GUARD_BENCH_DIR` | Directory the ignored `argument_guard` test `bench_modules` writes the unguarded and guarded `bt@stdlib@guard_probe` modules into, under `off/` and `on/` respectively, for `scripts/probes/stdlib_bad_args/bench_guard.escript generated`. |
| `BEAMTALK_TEST_HEX_REPO_URL` | Debug builds only: unsigned Hex repository used by native-build tests. |
| `BEAMTALK_TEST_PORT` | MCP client tests: port of a shared REPL. |
| `BEAMTALK_TEST_COOKIE` | MCP client tests: cookie of the shared REPL. |
| `BEAMTALK_EXEC_TEST_BIN` | `beamtalk-exec` end-to-end tests (`crates/beamtalk-exec/tests/port_protocol.rs`): binary to test instead of the one Cargo built, e.g. an older build to show what a test catches. |
| `DEPOT_LIVE` | Only the Elixir depot of the agent comparison (`docs/research/agent-comparison/tasks/depot/ex`, BT-7392): port on which it starts its live tool. |
| `BT_DESCENDANTS_HELPER` | `beamtalk-process` unit tests (`descendants.rs`): set by the kill-and-reap test on the copy of the test binary it re-runs, so the copy runs the helper that kills its own children; not for manual use. |
| `BEAMTALK_BUNDLE_BIN` | `cli_repl_console` relay test (BT-5971): path of the `beamtalk` to drive instead of the one Cargo built, e.g. `bin/beamtalk.exe` of an extracted Windows release zip. The bundle then finds its own runtime, as beamtalk-uat's does. |
| `BEAMTALK_BIN` | `desktop/e2e/attach-cycle.sh`: path of the `beamtalk` CLI; default `target/debug/beamtalk`. |
| `BT_ATTACH_LAUNCHER` | `desktop/e2e/attach-cycle.sh`: path of the LiveView release launcher; default `dist-liveview/bin/server`. (The desktop shell's own override is `BEAMTALK_ATTACH_LAUNCHER`.) |
| `BT_E2E_WORKSPACE_ID` | `desktop/e2e/attach-cycle.sh`: workspace id the e2e run creates; default `bt2989_desktop_e2e`. |
| `BT_DESKTOP_BROKER_LIVE_LAUNCHER` | Ignored live-front tests in `beamtalk-desktop-broker`: launcher path; the test panics when unset. |
| `BT_DESKTOP_BROKER_LIVE_WORKSPACE` | Ignored live-front tests: id of a running workspace. |
| `BT_DESKTOP_BROKER_LIVE_DEAD_WORKSPACE` | Ignored live-front tests: id of a workspace whose node is stopped. |
| `BEAMTALK_LIB` | `spikes/eep48-doc-chunks/run.sh`: lib directory of an installed runtime to use instead of a local build. |
| `BEAMTALK_BLESS_OP_TABLE_DOC` | Rewrites the generated op-table doc instead of failing. |
| `BEAMTALK_BLESS_PROTOCOL_CONTRACT` | Records a compatible change of the REPL protocol in the contract of its number (`just bless-protocol-contract`). |
| `ADR0131_BLESS` | Rewrites the ADR 0131 phase-0 summary table. |
| `ADR0131_MEASURE_BLESS` | Rewrites the ADR 0131 statement-measure table. |
| `ADR0131_MEASURE_ONLY` | Restricts the statement-measure run to named entries. |
| `ADR0131_MEASURE_VERBOSE` | Verbose output for the statement-measure run. |
| `COLOUR_FIXTURE_BLESS` | Rewrites the fixture of how code is coloured, from the lexer. |
| `ROUTING_TABLE_BLESS` | Rewrites the routing-table fixture. |
| `PIN_DUMP` | Dumps the class-publish pin data in the EUnit pin test. |
| `BT4020_PROGRAMS` | Generated-program corpus: programs; default 1024. |
| `BT4020_ERLC_STRIDE` | Generated-program corpus: compile every Nth construct; default 8. |
| `BT4059_PROGRAMS` | Paren-transparency corpus: number of programs. |
| `BT4059_PARSE_DUMP` | Paren-transparency corpus: dump parse results. |
| `BT4059_TIMING` | Paren-transparency corpus: print timings. |
| `E2E_COOKIE` | Compile-time (`option_env!`) cookie for REPL protocol tests. |
| `E2E_COVER` | Instruments the runtime with `cover` in REPL protocol tests and raises their timeout. |
| `E2E_DEBUG` | Prints REPL protocol test output. |
| `BUNIT_COVER` | When set, `beamtalk test` instruments the Beamtalk app ebins with `cover` for the BUnit run. |
| `STDLIB_COVER` | When set, the stdlib test run is `cover`-instrumented. |
| `EUNIT_ISOLATION_GROUPS` | Node-group count of `eunit-isolation.escript groups`; default the number of available logical processors, on Windows one fewer. |
| `EUNIT_ISOLATION_JOBS` | Job count of `scripts/ci/eunit-isolation.escript`; default `min(4, available logical processors)`. |
| `PHX_PLAYWRIGHT` | Selects the Playwright browser suite in LiveView tests. |
| `PLAYWRIGHT_HEADLESS` | `false` runs the browser suite headed. |
| `CARGO_TARGET_DIR` | Target directory used by the example corpus builder. |
| `BOOT_BENCH_LOAD` | Benchmarks (boot, `just bench-boot`): colon-separated directories whose `bt@*.beam` modules are loaded and timed after the boot; default none. |
| `VS_BENCH_BT_EBIN` | Benchmarks (vs-elixir): Beamtalk ebin directory. |
| `VS_BENCH_BT_PROFILE` | Benchmarks (vs-elixir): BEAM profile label `run.sh` built with, printed in the run header (BT-6099). |
| `VS_BENCH_DEBUG` | Benchmarks (vs-elixir): debug output. |
| `VS_BENCH_NO_TRACE` | Benchmarks (vs-elixir): run the counting pass without the GC trace (heap words not meaningful). ns/op always comes from an untraced pass. |
| `VD_BENCH_BT_EBIN` | Benchmarks (dispatch-overhead): Beamtalk ebin directory. |
| `LOX_CALMAX` | Benchmarks (`scripts/perf/lox-breakdown/`): the time in µs of the calibration loop above which a repetition counts as disturbed and is made again; default `2250.0`. |
| `LOX_EBIN` | Benchmarks (`scripts/perf/lox-breakdown/`): the ebin directory of the measured package. `run.py` sets it. |
| `LOX_N` | Benchmarks (`scripts/perf/lox-breakdown/`): the argument of the measured `fib`; default 25. |
| `LOX_REPS` | Benchmarks (`scripts/perf/lox-breakdown/`): undisturbed repetitions of each program; default 5. |
| `LOX_VAR` | Benchmarks (`scripts/perf/lox-breakdown/`): another directory whose modules are loaded over those of `LOX_EBIN`. |
| `LOX_WHICH` | Benchmarks (`scripts/perf/lox-breakdown/`): the programs to measure, separated by spaces. |
| `BENCHEE_SAVE` | Benchmarks (Elixir): Benchee save tag. |
| `BENCHEE_LOAD` | Benchmarks (Elixir): Benchee load tag. |
| `BENCHEE_OVERHEAD` | Benchmarks (Elixir): `1` prints the overhead report. |
| `MEM_N` | Benchmarks (Elixir): actor count for the memory bench; default 20000. |
| `RED_N` | Benchmarks (Elixir): reductions bench size; default 3000. |
| `PROFILE_CALLERS_OF` | `runtime/perf/real_programs/profile.escript` `callers` mode: comma-separated `module:function` list whose callers are tallied (BT-3695). |
| `PERF_TRACING_STATS` | `runtime/perf/real_programs/profile.escript`: set to `1` to run the workload with the per-class tracing aggregates on (app env `{beamtalk_runtime, tracing_stats, true}`); unset measures the default, stats off (BT-5984). |
