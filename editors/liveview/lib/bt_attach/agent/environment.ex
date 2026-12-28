# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Environment do
  @moduledoc """
  The environment and the `PATH` for the programs the front starts for the agent.

  The front's own environment holds secrets (`SECRET_KEY_BASE`) and, in a
  release, the variables and `PATH` entries of the Erlang the release carries. A
  `beamtalk` started with those would find that Erlang, which has no compiler,
  before the installed one. So nothing is inherited but the names listed here.

  An app started from the Finder or a dock has a short `PATH`, so the usual
  places for user-installed programs are added at its end, as the desktop broker
  does to find `beamtalk` (`cli_ops.rs`).
  """

  @names ~w(HOME USER LOGNAME USERPROFILE BEAMTALK_HOME TMPDIR TMP TEMP LANG LC_ALL LC_CTYPE
            SYSTEMROOT SYSTEMDRIVE COMSPEC PATHEXT APPDATA LOCALAPPDATA)
  @prefixes ~w(MISE_ ASDF_ XDG_)

  @doc """
  The environment for the installed `beamtalk`, in the form `System.cmd/3` takes:
  every other name of `env` is unset.
  """
  @spec for_tools(%{String.t() => String.t()}) :: [{String.t(), String.t() | nil}]
  def for_tools(env \\ System.get_env()) do
    kept =
      for {name, value} <- env, do: {name, if(keep?(name), do: value)}

    [{"PATH", path(env)} | Enum.reject(kept, fn {name, _} -> String.upcase(name) == "PATH" end)]
  end

  defp keep?(name) do
    upper = String.upcase(name)
    upper in @names or String.starts_with?(upper, @prefixes)
  end

  @doc "The search path: `PATH` without the release's own directories, then the usual places."
  @spec path(%{String.t() => String.t()}) :: String.t()
  def path(env \\ System.get_env()), do: Enum.join(path_dirs(env), separator())

  @doc "`path/1` as a list of directories."
  @spec path_dirs(%{String.t() => String.t()}) :: [String.t()]
  def path_dirs(env \\ System.get_env()) do
    own = env["RELEASE_ROOT"]
    given = String.split(env["PATH"] || env["Path"] || "", separator(), trim: true)

    given
    |> Enum.reject(&(own not in [nil, ""] and inside?(&1, own)))
    |> Kernel.++(usual_dirs(env["HOME"]))
    |> Enum.uniq()
  end

  defp usual_dirs(home) do
    user =
      if home in [nil, ""],
        do: [],
        else:
          Enum.map(
            ~w(.beamtalk/bin .cargo/bin .local/bin .local/share/mise/shims),
            &Path.join(home, &1)
          )

    if match?({:win32, _}, :os.type()),
      do: [],
      else: user ++ ~w(/usr/local/bin /opt/homebrew/bin)
  end

  defp inside?(dir, root) do
    dir = Path.expand(dir)
    root = Path.expand(root)
    dir == root or String.starts_with?(dir, root <> "/")
  end

  defp separator, do: if(match?({:win32, _}, :os.type()), do: ";", else: ":")
end
