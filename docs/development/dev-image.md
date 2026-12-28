# Image of the tools (`beamtalk-dev`)

`ghcr.io/jamesc/beamtalk-dev` is an image with everything that `just ci-changed` needs. It is for work on Beamtalk in a
container: by hand, or by a program such as [beamtalk-factory](https://github.com/jamesc/beamtalk-factory). To run Beamtalk
programs you don't need it; see [Deploying](deploying.md).

It is Ubuntu 24.04 for Intel (`linux/amd64`) only.

## Use it by hand

In a clone of this repository:

```bash
docker run --rm -it --init -v "$PWD:/work" -w /work ghcr.io/jamesc/beamtalk-dev:latest bash
```

Then, in the container:

```bash
mkdir -p ~ && cp -r /opt/cache/. ~     # optional: the downloads, so that the first build needs no network
cp -r /opt/clone/. .                   # optional, in a fresh clone: the same for `just lint`
just build
just ci-changed
```

You are user 1000 there, as the first user of most Linux machines is. If your `id -u` prints another number, add
`--user "$(id -u):$(id -g)" --env HOME=/tmp/home`.

It also works without any rights and with a read-only system. The clone, the home directory and `/tmp` are the only places that
have to be writable, and programs must be allowed to run in `/tmp`:

```bash
docker run --rm -it --init --read-only --tmpfs /tmp:exec --cap-drop=all --security-opt=no-new-privileges \
  --env HOME=/work/target/home -v "$PWD:/work" -w /work ghcr.io/jamesc/beamtalk-dev:latest bash
```

## What is in it

- What `scripts/setup-cloud.sh` installs: Erlang, Elixir, rebar3 and Node.js at the versions of `.tool-versions`, Rust at the
  version of `rust-toolchain.toml`, the GitHub CLI, `just`, cargo-nextest and the other cargo tools, and Ubuntu's packages, such as
  Python with PyYAML and a C compiler.
- `/opt/cache`: the downloads of cargo, npm, Hex and rebar3 that `just build`, `just lint` and the editors' tests need at the
  commit, laid out as in a home directory. A newer clone downloads only what has changed since.
- `/opt/clone`: the dependencies that Mix gets with git, as they lie in a clone (`editors/liveview/deps/<name>`). Mix keeps no
  cache of these. It leaves a checkout alone that is at the commit of `mix.lock`, and fetches from the dependency's own address
  if the lock file names another.
- No sources of Beamtalk, no keys, and no Claude Code, Codex or anything else that is special to one user. To add something, build
  your own layer on top (`USER root` first). The image has no `ENTRYPOINT`.

mise is set offline (`MISE_OFFLINE=1`), and a user can't install into the system. So for another version of Erlang, Elixir, Node or
Rust than the image has, take a newer image.

The labels name the commit (`org.opencontainers.image.revision`), the versions of the tools
(`io.github.jamesc.beamtalk.version.*`) and the git ids of the files that decide what is in it (`io.github.jamesc.beamtalk.file.*`,
as `git hash-object` prints them):

```bash
docker image inspect --format '{{json .Config.Labels}}' ghcr.io/jamesc/beamtalk-dev:latest | jq
```

## Tags

- `latest` is the newest one.
- `sha-<commit>` names the commit of `main` that it was built from. The weekly build may move it to a newer image of the same commit.
- **Pin the digest** (`ghcr.io/jamesc/beamtalk-dev@sha256:…`) if it has to stay the same. The run's summary shows it, as does
  `docker buildx imagetools inspect ghcr.io/jamesc/beamtalk-dev:latest`.

An image older than 92 days is deleted (`bt-ci prune-dev-images`), except `latest`. So take a newer digest at least every three
months.

## How it is renewed

`.github/workflows/dev-image.yml` builds it, tries it, and then publishes exactly what it has tried:

| When | Publishes |
|---|---|
| A change on `main` to `scripts/dev-image/`, `scripts/setup-cloud.sh`, `scripts/check-tools.sh`, `.tool-versions`, `rust-toolchain.toml` or the workflow | yes |
| Every Monday at 02:43 UTC, for security updates | yes |
| By hand: `gh workflow run dev-image.yml` | only from `main` |
| A pull request that changes one of these files | no, it only builds and tries |

The trial (`scripts/dev-image/try.sh`) runs as a user without rights, with an empty home, a read-only system and no network. Every
tool has to start in an empty folder; then `scripts/check-tools.sh`, the downloads and `just build` have to pass in a fresh clone.

To build and try it on your own machine:

```bash
scripts/dev-image/build.sh beamtalk-dev:mine
scripts/dev-image/try.sh beamtalk-dev:mine tools
scripts/dev-image/try.sh beamtalk-dev:mine build
```

The [devcontainer](../../CONTRIBUTING.md) is a separate image, made for VS Code: Debian, with Copilot and Amp.
