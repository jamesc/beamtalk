# Scripts

Helper scripts for development, packaging and CI. Run them from the repository
root. CI-only checks live in [`ci/`](ci/); most are run through `just` recipes
(`just --list`), so prefer the recipe when one exists.

## Development and environment

| Script | Description |
|--------|-------------|
| `lint-stamp.sh` | Lint stamps shared by the pre-push hook and the Justfile (`check`/`write`) |
| `cloud-doctor.sh` | Health check for cloud / MITM-proxy sandboxes |
| `setup-cloud.sh` | Setup for cloud sessions |
| `dev-image/` | The image of the tools, `ghcr.io/jamesc/beamtalk-dev`: `Dockerfile`, `build.sh` and its trial `try.sh` ([dev-image.md](../docs/development/dev-image.md)) |
| `setup-workspace.sh` | Get a clone ready that a program made for itself, such as beamtalk-willow; not for your own checkout |
| `refresh-edge.sh` | Refresh the installed edge compiler when a newer `edge` release is published |
| `coverage-repl.sh` | Coverage of the REPL compile path with `beamtalk-compiler-port` instrumented (`just coverage-repl`, BT-6009) |
| `coverage-fn-classify.py` | Classify `core_erlang/` functions by tests / CLI workloads / REPL coverage profiles (BT-6009) |
| `hex-bridge-proxy.py` | HTTP-to-HTTPS bridge proxy for hex.pm in cloud environments |
| `bench-compilation.sh` | Compilation latency benchmark (file builds and REPL expressions) |
| `check-package-repos.sh` | Build the ten `jamesc/beamtalk-*` package repos with a given compiler and list their diagnostics; the package gate of the ADR 0161 warning-change table (BT-6355) |

## How pages look

| Script | Description |
|--------|-------------|
| `look/` | Opens the pages of a web program in Chromium and WebKit and reports by rules what looks broken (`just look-check` for the IDE, BT-7493; [README](look/README.md)) |

## Install and packaging

| Script | Description |
|--------|-------------|
| `install.sh` | The installer served at `install.sh` on the project site |
| `install-otp-apps.sh` | Copy the built OTP applications into an installed layout |
| `install-share.sh` | Install the platform-independent `share/` data |
| `version.escript` | Read `VERSION` and append a dev suffix off a release tag |

## Generators, fixtures and validation

| Script | Description |
|--------|-------------|
| `gen_cli_reference.py` | Generate `docs/cli-workspace.md` from clap help (`just gen-cli-reference`) |
| `gen_op_table_fixture.escript` | Regenerate the shared REPL op-table fixture |
| `gen-otp-curated-exports.escript` | Regenerate `otp_curated_exports.txt` |
| `gen-actor-closure-matrix.py` | ADR 0137 actor-field-closure matrix |
| `gen-bt4367arm-local-grid.py`, `gen-bt4460-plain-arm-nested-grid.py`, `gen-bt4461-repl-arm-cached-binding-grid.py` | ADR 0131 differential grid fixtures |
| `compile-pipeline-corpus-lint.escript` | Lint the fuzz `compile_pipeline` corpus |
| `validate_specs.escript` | Validate generated `-spec` attributes |
| `clean-covertool-xml.py` | Clean covertool XML reports |

Test fixtures for the runtime are compiled by
`runtime/apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript`.
