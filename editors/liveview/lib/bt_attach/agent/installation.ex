# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Installation do
  @moduledoc """
  The Beamtalk installed on this machine, which the agent runs on.

  The front carries no toolchain (ADR 0097) and no Beamtalk runtime. It takes the
  first installation it finds: `BEAMTALK_CLI_PATH`, then `PATH`, then the usual places
  (`BtAttach.Agent.Environment`). That can be another version than the workspace's;
  `beamtalk-mcp` then refuses to connect and names both. The program itself says where it is installed
  (`beamtalk --print-sysroot`), so a version manager's shim works too.

  Two layouts, as in `beamtalk_core::ffi_type_specs`: an installation
  (`<prefix>/lib/beamtalk/lib/<app>/ebin`), and a source checkout with
  `target/<profile>/beamtalk` beside `runtime/`.
  """

  alias BtAttach.Agent.{Environment, Tool}

  @enforce_keys [:beamtalk, :version, :exec, :mcp, :ebins]
  defstruct @enforce_keys

  @type t :: %__MODULE__{
          beamtalk: String.t(),
          version: String.t(),
          exec: String.t(),
          mcp: String.t(),
          ebins: [String.t()]
        }

  @apps ~w(beamtalk_runtime beamtalk_stdlib)
  @timeout_ms 15_000

  @doc "The installation, or `{:error, {reason, sentence}}`."
  @spec find(%{String.t() => String.t()}) :: {:ok, t()} | {:error, {atom(), String.t()}}
  def find(env \\ System.get_env()) do
    with {:ok, beamtalk} <- program(env),
         {:ok, sysroot} <- ask(beamtalk, "--print-sysroot", env),
         {:ok, version} <- ask(beamtalk, "--version", env) do
      layout(beamtalk, version, sysroot)
    end
  end

  defp program(env) do
    candidates =
      case env["BEAMTALK_CLI_PATH"] do
        path when path in [nil, ""] ->
          Enum.map(Environment.path_dirs(env), &Path.join(&1, exe("beamtalk")))

        path ->
          [path]
      end

    case Enum.find(candidates, &File.regular?/1) do
      nil ->
        {:error,
         {:not_installed,
          "The agent needs Beamtalk installed on this machine, and no `beamtalk` was found. " <>
            "Install it, or set BEAMTALK_CLI_PATH to the program."}}

      path ->
        {:ok, Path.expand(path)}
    end
  end

  defp ask(beamtalk, option, env) do
    case Tool.run(beamtalk, [option], directory(env), @timeout_ms, env) do
      # A shim may print a warning before the answer.
      {:ok, out} -> {:ok, out |> String.split("\n", trim: true) |> List.last("") |> String.trim()}
      {:error, detail} -> {:error, unusable(beamtalk, String.trim(detail))}
    end
  end

  # `Package` compiles below the same directory.
  defp directory(env) do
    Enum.find(
      [BtAttach.BeamtalkHome.root_dir(env), System.tmp_dir()],
      "/",
      &(&1 && File.dir?(&1))
    )
  end

  defp layout(beamtalk, version, sysroot) do
    installed = Path.join(sysroot, "lib/beamtalk/lib")
    checkout = Path.expand("../runtime", sysroot)

    {bin, ebins} =
      if File.dir?(installed) do
        {Path.join(sysroot, "bin"), Enum.map(@apps, &Path.join([installed, &1, "ebin"]))}
      else
        # The stdlib's class modules are built under apps/, its Erlang ones by rebar3.
        built = Enum.map(@apps, &Path.join([checkout, "_build/default/lib", &1, "ebin"]))
        {Path.dirname(beamtalk), [Path.join(checkout, "apps/beamtalk_stdlib/ebin") | built]}
      end

    found = %__MODULE__{
      beamtalk: beamtalk,
      version: version,
      exec: Path.join(bin, exe("beamtalk-exec")),
      mcp: Path.join(bin, exe("beamtalk-mcp")),
      ebins: ebins
    }

    missing =
      Enum.reject(ebins, &File.dir?/1) ++ Enum.reject([found.exec, found.mcp], &File.regular?/1)

    case missing do
      [] -> {:ok, found}
      [first | _] -> {:error, unusable(beamtalk, "#{first} is missing")}
    end
  end

  defp unusable(beamtalk, detail) do
    {:unusable,
     "The Beamtalk at #{beamtalk} can't be used for the agent: #{detail}. Install Beamtalk again."}
  end

  defp exe(name), do: if(match?({:win32, _}, :os.type()), do: name <> ".exe", else: name)
end
