defmodule BtAttach.MixProject do
  use Mix.Project

  # Single source of truth: the repo-root VERSION file (AGENTS.md "Versioning &
  # Releases"). The LiveView IDE ships on its own release lane (BT-2512) but
  # tracks the same version as the eval/Transcript surface it attaches to
  # (BT-2394 spike, BT-2514), so it is read here at compile time rather than
  # hand-edited. The fallback keeps `mix` usable when the app is built outside
  # the monorepo tree. Not for MIX_ENV=prod, which every release is built with:
  # the Docker image put the file in the wrong place and shipped as 0.0.0.
  #
  # A channel build (`BEAMTALK_BUILD_CHANNEL=nightly`, set by nightly.yml's IDE
  # lane through liveview-release.yml's `channel` input) embeds the same
  # `<VERSION>-<channel>+<sha>` the core toolchain reports, so a nightly IDE
  # does not claim to be the unreleased VERSION (BT-5767). The rule lives in
  # scripts/version.escript (the Erlang apps' vsn, held to the CLI's
  # `beamtalk_build::compose_version` by a Rust test); this only calls it.
  # Without a channel the plain VERSION is kept, as before: release builds and
  # local builds embed it unchanged.
  # scripts/ci/test-liveview-version.sh pins both cases.
  version_file = Path.expand("../../VERSION", __DIR__)
  version_script = Path.expand("../../scripts/version.escript", __DIR__)

  @version (case String.trim(System.get_env("BEAMTALK_BUILD_CHANNEL", "")) do
              "" ->
                version =
                  case File.read(version_file) do
                    {:ok, contents} -> String.trim(contents)
                    {:error, _} -> ""
                  end

                cond do
                  version != "" -> version
                  Mix.env() == :prod -> Mix.raise("no version in #{version_file}")
                  true -> "0.0.0"
                end

              _channel ->
                case System.cmd("escript", [version_script], stderr_to_stdout: true) do
                  {out, 0} -> String.trim(out)
                  {out, status} -> Mix.raise("#{version_script} failed (#{status}): #{out}")
                end
            end)

  def project do
    [
      app: :bt_attach,
      version: @version,
      elixir: "~> 1.17",
      elixirc_paths: elixirc_paths(Mix.env()),
      test_coverage: [
        ignore_modules: [
          # Pure Phoenix boilerplate: `embed_templates` only, no logic to exercise.
          BtAttachWeb.Layouts,
          # Test-support fake of the backend workspace client (BT-2554); exists to
          # simulate failure/crash branches, not production code (BT-3312).
          BtAttachWeb.StubWorkspaceClient,
          # ignore_modules matches by exact module name, not prefix — list its
          # per-test Agent struct module separately.
          BtAttachWeb.StubWorkspaceClient.State,
          # Test support, too, for the `:workspace` tests of the agent.
          BtAttach.AgentSetup,
          # Nothing of these two runs without the Beamtalk runtime. Their tests are
          # `:workspace` ones (`test/bt_attach/agent/`), which run in liveview-e2e.yml.
          BtAttach.Agent.Backend,
          BtAttach.Agent.Runtime
        ],
        # :threshold only takes effect nested under :summary — Mix.Tasks.Test.Coverage
        # reads it from the :summary opts, not the top-level test_coverage opts.
        # Floor below the current ~97.7% baseline (BT-3304 epic, module-by-module
        # coverage pass across every Live pane + Workspace/Toml/IdeConfig/etc. —
        # was ~82.7%/78 pre-BT-3304, ~60%/55 pre-BT-3290) so CI has headroom to
        # fluctuate without going red; raise as coverage improves. Mirrors the
        # Rust/Erlang coverage-job thresholds in .github/workflows/ci.yml.
        summary: [threshold: 92]
      ],
      # Warnings-as-errors for our own code only — deps compile with their
      # upstream settings and routinely warn under newer Elixir releases.
      elixirc_options: [warnings_as_errors: true],
      start_permanent: Mix.env() == :prod,
      aliases: aliases(),
      deps: deps(),
      releases: releases()
    ]
  end

  # Self-contained, ERTS-embedded OTP release of the LiveView IDE (BT-2513).
  #
  # `MIX_ENV=prod mix release` produces `_build/prod/rel/bt_attach` (the
  # Dockerfile builds it there; `just dist-liveview` — used locally and by the
  # CI release lane — redirects it to `dist-liveview/` at the repo root via
  # `--path`). Runnable with `bin/bt_attach start` and no Elixir/Mix on the
  # host. The server is enabled at boot by `PHX_SERVER=true`
  # (config/runtime.exs); OIDC / workspace-attach env (ADR 0091) is read there
  # too, so the release honours the same configuration as `just web-remote`.
  # This is the artifact the packaging lane ships (BT-2515 archive, BT-2516
  # Docker) — the IDE's own release lane, never the core toolchain bundle
  # (BT-2512).
  defp releases do
    [
      bt_attach: [
        # Windows needs `bin\bt_attach.bat` (the desktop app bundles and spawns
        # it, BT-2988). Only generated when building on Windows, so the
        # Unix archives and Docker image are unchanged (BT-5006).
        include_executables_for:
          if(match?({:win32, _}, :os.type()), do: [:unix, :windows], else: [:unix]),
        applications: [bt_attach: :permanent]
      ]
    ]
  end

  # Configuration for the OTP application.
  #
  # Type `mix help compile.app` for more information.
  def application do
    [
      mod: {BtAttach.Application, []},
      extra_applications: [:logger, :runtime_tools]
    ]
  end

  # Specifies which paths to compile per environment.
  defp elixirc_paths(:test), do: ["lib", "test/support"]
  defp elixirc_paths(_), do: ["lib"]

  # Specifies your project dependencies.
  #
  # Type `mix help deps` for examples and options.
  defp deps do
    [
      {:phoenix, "~> 1.8.16"},
      {:phoenix_html, "~> 4.1"},
      {:phoenix_live_reload, "~> 1.2", only: :dev},
      # LiveViewTest's DOM parser is lazy_html (a native NIF, test-only: optional
      # in LiveView, and already required by phoenix_test). It never reaches the
      # prod release. floki stays for the tests that parse rendered HTML directly.
      {:phoenix_live_view, "~> 1.2.13"},
      {:floki, ">= 0.30.0", only: :test},
      # Browser e2e: PhoenixTest's unified API driving a *real* Chromium via
      # Playwright, so the connected-only JS hooks (CodeEditor, KeyboardShortcuts,
      # SelectionTracker, TweaksPanel) actually run — they are invisible to
      # LiveViewTest's server-side render. See test/.../workspace_browser_test.exs.
      {:phoenix_test, "~> 0.14", only: :test, runtime: false},
      {:phoenix_test_playwright, "~> 0.19", only: :test, runtime: false},
      {:esbuild, "~> 0.8", runtime: Mix.env() == :dev},
      {:tailwind, "~> 0.2", runtime: Mix.env() == :dev},
      {:telemetry_metrics, "~> 1.0"},
      {:telemetry_poller, "~> 1.0"},
      {:jason, "~> 1.2"},
      {:dns_cluster, "~> 0.3.1"},
      {:bandit, "~> 1.5"},
      # OIDC authorization-code + PKCE for the authenticated front (ADR 0091
      # Decision 1). Assent is a lightweight, framework-agnostic auth library
      # (no Plug/DB coupling) that does discovery, PKCE and ID-token validation
      # over OTP's built-in :httpc — we don't roll our own crypto (Principle 5).
      {:assent, "~> 0.4"},
      # The coding agent's backends, a Beamtalk package (ADR 0169 Decision 2): Mix only
      # fetches the pinned version, and `just liveview-agent-files` compiles it.
      {:beamtalk_agents,
       git: "https://github.com/jamesc/beamtalk-agents.git",
       tag: "v0.4.0",
       app: false,
       compile: false,
       runtime: false},
      # Test-only: stubs `:net_adm.names/0` and `:net_adm.names/1` independently
      # (BT-3003 regression, workspace_classify_unreachable_hostname_test.exs) —
      # dynamically starting real distribution isn't reliable across CI
      # containers (some can't bring up epmd/dist post-boot), so the hostname
      # self-resolution bug is reproduced by mocking the two arities directly
      # instead of a live epmd. Never included in a release (`only: :test`).
      {:meck, "~> 1.0", only: :test},
      # Dev-only: provides `mix deps.audit` for the weekly advisory scan
      # (scripts/ci/advisory-scan.sh, BT-5253). It must be a project dependency:
      # installed as an archive it has no yaml_elixir and crashes in
      # MixAudit.Repo.map_advisory/1. Never in a release (`only: :dev`).
      {:mix_audit, "~> 2.1", only: :dev, runtime: false}
    ]
  end

  # Aliases are shortcuts or tasks specific to the current project.
  #
  # `mix setup` bootstraps the project: fetch deps, install the esbuild/tailwind
  # binaries, then build assets once. See the module docs for `Mix`.
  defp npm_launcher do
    if match?({:win32, _}, :os.type()), do: "cmd /c ", else: ""
  end

  defp aliases do
    [
      setup: ["deps.get", "assets.setup", "assets.build"],
      # Test .exs files compile at ExUnit runtime, outside elixirc_options —
      # this flag is the only way to hold them to warnings-as-errors.
      test: ["test --warnings-as-errors"],
      "assets.setup": [
        &fetch_programs/1,
        "tailwind.install --if-missing",
        "esbuild.install --if-missing",
        # CodeMirror is bundled into app.js by esbuild (BT-2538); fetch it with
        # `npm ci` from the committed lockfile. Node
        # is provisioned via .tool-versions / mise (dev, CI) and the Dockerfile.
        # --omit=dev skips the test-only `playwright` devDep (its postinstall
        # downloads browsers); the e2e lane installs it separately.
        #
        # On Windows npm is `npm.cmd`, which `mix cmd` cannot spawn directly
        # (`:eacces` from open_port) — go through `cmd /c` there (BT-5006).
        "cmd #{npm_launcher()}npm ci --prefix assets --no-audit --no-fund --omit=dev"
      ],
      "assets.build": ["tailwind bt_attach", "esbuild bt_attach"],
      "assets.deploy": [
        "tailwind bt_attach --minify",
        "esbuild bt_attach --minify",
        "phx.digest"
      ]
    ]
  end

  @doc """
  The programs `mix assets.setup` downloads itself: the version, and a checksum per target
  (Tailwind's `sha256sums.txt`; the npm registry's `integrity` of the archive).
  """
  def programs do
    %{
      tailwind:
        {"3.4.3", :sha256,
         %{
           "linux-arm64" => "vXvhtfHd/Pg4Pv6X23Y9nC1OFUeju5vBn9SEOaI5G6E=",
           "linux-x64" => "POpm9f2HmGU4cBpVHHNCwpoK4+MTnu1Xxb2RUfZtq5Y=",
           "macos-arm64" => "Wsys6Iagq/dwOKb+htMWosLL51blPxxq3PX8ioZ1UZw=",
           "macos-x64" => "vVbDvu3R66AwCZgg75k1Mjp2oVsrkdMXtqHA5sdACEo=",
           "windows-x64.exe" => "Mtih4pcJd+hElgDwxPjQe+6LpJLIOADLeG6RiwWWwNE="
         }},
      esbuild:
        {"0.21.5", :sha512,
         %{
           "darwin-arm64" =>
             "DwqXqZyuk5AiWWf3UfLiRDJ5EDd49zg6O9wclZ7kUMv2WRFr4HKjXp/5t8JZ11QbQfUS6/cRCKGwYhtNAY88kQ==",
           "darwin-x64" =>
             "se/JjF8NlmKVG4kNIuyWMV/22ZaerB+qaSi5MdrXtd6R08kvs2qCN4C09miupktDitvh8jRFflwGFBQcxZRjbw==",
           "linux-arm64" =>
             "ibKvmyYzKsBeX8d8I7MH/TMfWDXBF3db4qM6sy+7re0YXya+K1cem3on9XgdT2EQGMu4hQyZhan7TeQ8XkGp4Q==",
           "linux-x64" =>
             "1rYdTpyv03iycF1+BhzrzQJCdOuAOtaqHTWJZCWvijKD2N5Xu0TtVC8/+1faWqcP9iBCWOmjmhoH94dH82BxPQ==",
           "win32-x64" =>
             "tQd/1efJuzPC6rCFwEvLtci/xNFcTZknmXs98FYDfGE4wP9ClFV98nyKrzJKVPMhdDnjzLhdUyMX4PsQAPjwIw=="
         }}
    }
  end

  # `tailwind.install` can't always download from GitHub: Erlang rejects a certificate chain
  # that is too long for it (`max_path_length_reached`). `esbuild.install` downloads in the
  # same way. curl has no such limit. Without curl or a checksum, or if curl fails, the tasks
  # still do it.
  defp fetch_programs(_args) do
    Mix.Task.run("loadpaths")
    curl = System.find_executable("curl")

    if curl do
      tailwind = apply(Tailwind, :bin_path, [])
      target = apply(Tailwind, :configured_target, [])
      base = "https://github.com/tailwindlabs/tailwindcss/releases/download"
      version = apply(Tailwind, :configured_version, [])
      url = "#{base}/v#{version}/tailwindcss-#{target}"
      installed = apply(Tailwind, :bin_version, [])
      fetch_program(curl, :tailwind, installed, version, target, url, tailwind, & &1)

      esbuild = apply(Esbuild, :bin_path, [])
      target = esbuild |> Path.basename() |> String.replace_prefix("esbuild-", "")
      version = apply(Esbuild, :configured_version, [])
      url = "https://registry.npmjs.org/@esbuild/#{target}/-/#{target}-#{version}.tgz"

      installed = apply(Esbuild, :bin_version, [])

      fetch_program(curl, :esbuild, installed, version, target, url, esbuild, fn archive ->
        member =
          if String.starts_with?(target, "win32-"),
            do: ~c"package/esbuild.exe",
            else: ~c"package/bin/esbuild"

        {:ok, [{^member, program}]} =
          :erl_tar.extract({:binary, archive}, [:memory, :compressed, files: [member]])

        program
      end)
    end
  end

  defp fetch_program(curl, name, installed, version, target, url, path, unpack) do
    {known, algorithm, sums} = programs()[name]

    if version == known && sums[target] && installed != {:ok, version} do
      part = path <> ".part"
      File.mkdir_p!(Path.dirname(path))
      Mix.shell().info("Downloading #{url}")

      args =
        ~w(-fsSL --retry 5 --retry-delay 2 --connect-timeout 20 -o) ++
          [part, url]

      case System.cmd(curl, args, into: IO.stream()) do
        {_, 0} -> install_program(part, url, algorithm, sums[target], path, unpack)
        {_, status} -> Mix.shell().error("curl couldn't download #{url} (#{status})")
      end
    end
  end

  defp install_program(part, url, algorithm, sum, path, unpack) do
    content = File.read!(part)
    got = Base.encode64(:crypto.hash(algorithm, content))

    if got != sum do
      File.rm!(part)
      Mix.raise("#{url} has the checksum #{got}, not #{sum}")
    end

    File.write!(part, unpack.(content))
    File.chmod!(part, 0o755)
    File.rename!(part, path)
  end
end
