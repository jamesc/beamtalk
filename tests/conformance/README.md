# Cross-client conformance fixtures

One JSON file per format that more than one client parses or composes. Each
client's own tests read the same file, so a rule cannot change in one place
without a test failing in the others. Do not write a "keep in sync" comment
instead of a fixture (see `docs/development/architecture-principles.md`).

| Fixture | Format | Consumers |
|---|---|---|
| `attach_sname_conformance.json` | LiveView front's distribution short name, `bt_attach_<suffix>_<os_pid>@localhost` | Rust `beamtalk-desktop-broker` (`sname.rs`), Elixir `BtAttach.Workspace.attach_sname/2` (`workspace_test.exs`) |
| `loopback_dist_conformance.json` | Whether `ERL_EPMD_ADDRESS` keeps a node's distribution listener on loopback, and which loopback address (`interface_cases`, by `-proto_dist`) | Rust `beamtalk_process::erl::loopback_dist_for` / `loopback_interface_for`, Elixir `BtAttach.Workspace.loopback_dist?/1` / `loopback_interface/1` (`workspace_test.exs`), Erlang `beamtalk_dist_address:loopback_dist/1` (`beamtalk_dist_address_tests.erl`; the release launcher's `RELEASE_DIST_INTERFACE` check) |
| `beam_temp_name_conformance.json` | Name of the staging file a build worker writes and the CLI renames to `<module>.beam`, which carries the worker's pid | Erlang `beamtalk_build_worker:temp_file/2` (`beamtalk_build_worker_tests.erl`) writes it, Rust `beam_temp_writer` (`beamtalk-cli` `beam_compiler.rs`) reads the pid back to remove a dead worker's files |
| `build_worker_protocol_conformance.json` | Version, requests and lines of the protocol between the `beamtalk` program and the build worker of its runtime, by which the two notice that they are from different builds (BT-7337) | Rust `beamtalk_core::build_worker_protocol` (with the readers of the spec lines in `native_types.rs`) and `BeamCompiler::staged_beam` (`beamtalk-cli` `beam_compiler.rs`), Erlang `beamtalk_build_worker` (`beamtalk_build_worker_tests.erl`) |
| `otp_swap_name_conformance.json` | Name of the file OTP's `file:rename/2` moves an existing destination to on Windows, which carries its pid and stays when the process is killed | Rust `otp_swap_writer` (`beamtalk-cli` `dead_temps.rs`), Erlang `beamtalk_workspace_file:is_otp_swap_name/1` (`beamtalk_workspace_staging_tests.erl`, which on Windows also checks the name a real rename uses) |
| `epmd_port_conformance.json` | Which epmd port a client talks to, given `ERL_EPMD_PORT` (valid non-zero port, else 4369) | Rust `beamtalk_workspace::epmd::parse_epmd_port`, Elixir `BtAttach.Workspace.parse_epmd_port/1` (`workspace_private_epmd_test.exs`) |
| `expected_nonce_conformance.json` | Which port-file nonce a node must prove before a client sends it the cookie (BT-5731): the port file must name the dialled port and carry a nonce, else the cookie is not sent | Rust `beamtalk_repl_protocol::handshake::nonce_for_dialled_port` (`expected_nonce`, used by the CLI, LSP and MCP), TypeScript `expectedIdentityFromPortFile` (`editors/vscode/src/__tests__/workspaceClient.test.ts`) |
| `proc_stat_conformance.json` | State, thread count and start time in a Linux `/proc/<pid>/stat` line, which tell whether a recorded process still runs | Rust `beamtalk_process::proc_stat::field` (`beamtalk-workspace`'s `pid_liveness`), Erlang `beamtalk_os_process:proc_stat/1` (a release's `stop`; `beamtalk_os_process_tests.erl`) |
| `property_object_conformance.json` | The `property` object of a failed property test (ADR 0163 decision 3) | Erlang `beamtalk_test_runner:result_to_json/1` (CLI `--format json`) and `beamtalk_repl_protocol:encode_test_results/2` (the `test` op), in `beamtalk_repl_protocol_tests.erl`; Rust MCP `TestOutcome` (`beamtalk-mcp` `outputs.rs`) |
| `ssh_address_conformance.json` | `ssh://[user@]host[:port]/<path>` workspace addresses (ADR 0165): parsing and rejection, the `ssh` argument vector by mode with `BEAMTALK_SSH_COMMAND` and `--remote-command`/`BEAMTALK_REMOTE_COMMAND`, and the exit-status 127/255 hints | Rust `beamtalk_process::ssh` (`ssh.rs`); a TypeScript consumer later |
| `port_file_conformance.json` | Workspace `port` file, `PORT` then optional `NONCE`; strict, digits only 1-65535 on the first line | Rust `beamtalk_workspace::parse_port_file`, TypeScript `parsePortFileContent` (`editors/vscode/src/__tests__/portFile.test.ts`) |
| `workspace_env_conformance.json` | Which environment variables Beamtalk sets for a workspace's node itself, so that `--env` refuses them and nothing advises to pass them on (BT-7373) | Rust `is_for_the_node` (`beamtalk-cli` `workspace/application.rs`), Erlang `beamtalk_workspace_application:is_for_the_node/1` (`beamtalk_workspace_application_tests.erl`) |
| `unsaved_edits_conformance.json` | Which entries of a workspace's change log (`changes/changes.jsonl`) are edits that are in no file yet | Erlang `beamtalk_workspace_changelog:is_durable_pending/1` (`beamtalk_workspace_changelog_tests.erl`), Rust `beamtalk_workspace::unsaved_edits`, which reads the log of a node it cannot ask |

Other conformance fixtures live next to the code they pin:
`runtime/apps/*/test/fixtures/*_conformance.json` (for example
`beamtalk_root_dir_conformance.json`, read by Rust, Erlang, Elixir and
TypeScript) and `crates/beamtalk-workspace/tests/fixtures/workspace_id_cases.json`
(Rust and TypeScript).
