# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Installation do
  @moduledoc """
  The two programs the agent needs from the Beamtalk installed on this machine:
  `beamtalk-exec`, which starts and ends subprocesses, and `beamtalk-mcp`, the agent's
  tools. The front carries no program of another project (ADR 0097), only compiled code
  (`BtAttach.Agent.Files`).

  It takes the first installation it finds: `BEAMTALK_CLI_PATH`, then `PATH`, then the
  usual places (`BtAttach.Agent.Environment`). The program itself says where it is
  installed (`beamtalk --print-sysroot`), so a version manager's shim works too. Two
  layouts: an installation (`<prefix>/bin`), and a source checkout with
  `target/<profile>/beamtalk`.

  It must have the front's version number. The build after it (`-dev+<commit>`) is not
  compared, so that two builds from source work together; `beamtalk-mcp` compares itself
  with the workspace, build included, when it connects.
  """

  alias BtAttach.Agent.{Environment, Tool}

  @enforce_keys [:beamtalk, :version, :exec, :mcp]
  defstruct @enforce_keys

  @type t :: %__MODULE__{
          beamtalk: String.t(),
          version: String.t(),
          exec: String.t(),
          mcp: String.t()
        }

  @timeout_ms 15_000

  @doc "The installation, or `{:error, {reason, sentence}}`."
  @spec find(%{String.t() => String.t()}) :: {:ok, t()} | {:error, {atom(), String.t()}}
  def find(env \\ System.get_env()) do
    with {:ok, beamtalk} <- program(env),
         {:ok, version} <- ask(beamtalk, "--version", env),
         :ok <- same_version(beamtalk, version, to_string(Application.spec(:bt_attach, :vsn))),
         {:ok, sysroot} <- ask(beamtalk, "--print-sysroot", env) do
      layout(beamtalk, version, sysroot)
    end
  end

  defp program(env) do
    named = env["BEAMTALK_CLI_PATH"]
    name = if named in [nil, ""], do: exe("beamtalk"), else: named

    # A name without a folder is looked up in `PATH`, like a command.
    candidates =
      if Path.basename(name) == name,
        do: Enum.map(Environment.path_dirs(env), &Path.join(&1, name)),
        else: [name]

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

  @doc "The names of the tools of `beamtalk-mcp` that only read, as it says itself."
  @spec reading_tools(t(), map()) :: {:ok, [String.t()]} | {:error, {atom(), String.t()}}
  def reading_tools(installation, env \\ System.get_env()) do
    args = ["--print-read-only-tools"]

    # Lines that are no name are warnings, and only names of this list are allowed.
    with {:ok, out} <- Tool.run(installation.mcp, args, directory(env), @timeout_ms, env),
         [_ | _] = names <- Regex.scan(~r/^[a-z_]+$/m, String.replace(out, "\r", "")) do
      {:ok, List.flatten(names)}
    else
      _ ->
        {:error,
         unusable(installation.beamtalk, "beamtalk-mcp doesn't say which of its tools only read")}
    end
  end

  defp ask(beamtalk, option, env) do
    case Tool.run(beamtalk, [option], directory(env), @timeout_ms, env) do
      # A shim may print a warning before the answer.
      {:ok, out} -> {:ok, out |> String.split("\n", trim: true) |> List.last("") |> String.trim()}
      {:error, detail} -> {:error, unusable(beamtalk, String.trim(detail))}
    end
  end

  # A version manager's shim may choose its version by the directory: the same one for
  # both questions, and never the one the front happens to be started in.
  defp directory(env) do
    Enum.find(
      [BtAttach.BeamtalkHome.root_dir(env), System.tmp_dir()],
      "/",
      &(&1 && File.dir?(&1))
    )
  end

  defp same_version(beamtalk, said, own) do
    case {number(said), number(own)} do
      {same, same} when same != nil ->
        :ok

      {theirs, ours} ->
        {:error,
         {:other_version,
          "The agent needs Beamtalk #{ours || own}, the version of this IDE, and #{beamtalk} is " <>
            "#{theirs || inspect(said)}. " <> update(theirs, ours)}}
    end
  end

  defp number(text) do
    with [number] <- Regex.run(~r/\d+\.\d+\.\d+/, text), do: number
  end

  defp update(theirs, ours) when theirs != nil and ours != nil do
    if Version.compare(theirs, ours) == :lt, do: "Update Beamtalk.", else: "Update the IDE."
  end

  defp update(_, _), do: "Install Beamtalk again."

  defp layout(beamtalk, version, sysroot) do
    bin =
      if File.dir?(Path.join(sysroot, "lib/beamtalk/lib")),
        do: Path.join(sysroot, "bin"),
        else: Path.dirname(beamtalk)

    found = %__MODULE__{
      beamtalk: beamtalk,
      version: version,
      exec: Path.join(bin, exe("beamtalk-exec")),
      mcp: Path.join(bin, exe("beamtalk-mcp"))
    }

    case Enum.reject([found.exec, found.mcp], &File.regular?/1) do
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
