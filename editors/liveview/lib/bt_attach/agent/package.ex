# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Package do
  @moduledoc """
  The `agents` package (`jamesc/beamtalk-agents`), compiled for the installed Beamtalk.

  The front ships the source of one version, pinned in `mix.exs` and `mix.lock`.
  Compiled code would be tied to one Beamtalk version, and the one on the machine
  may be another, so the installed `beamtalk` compiles it on first use (about 3
  seconds). The result is kept under `<beamtalk home>/cache/ide-agent/`, in a
  directory named after the source, the version of Beamtalk and the program file,
  so an update of either compiles it again.
  """

  alias BtAttach.Agent.{Installation, Tool}

  @stale_after_s 7 * 24 * 3600
  @timeout_ms 120_000

  @doc "The directory with the pinned source: the release's `priv/agents`, or the Mix dependency."
  @spec source_dir() :: String.t()
  def source_dir do
    Application.get_env(:bt_attach, :agents_source) ||
      Application.app_dir(:bt_attach, "priv/agents")
  end

  @doc "The `ebin` directory of the compiled package, compiling it when it is not there yet."
  @spec ebin(Installation.t(), keyword()) ::
          {:ok, String.t()} | {:error, {atom(), String.t()}}
  def ebin(%Installation{} = installation, opts \\ []) do
    source = Keyword.get_lazy(opts, :source, &source_dir/0)

    with {:ok, cache} <- cache_dir(opts),
         {:ok, files} <- source_files(source),
         {:ok, key} <- key(installation, files) do
      target = Path.join(cache, "agents-" <> key)
      ebin = Path.join(target, "ebin")

      if complete?(target) do
        {:ok, ebin}
      else
        # Something damaged it: it would be in the way of the new build.
        File.rm_rf(target)

        with :ok <- compile(installation, files, cache, target) do
          remove_old(cache, target)
          {:ok, ebin}
        end
      end
    end
  end

  @doc "Forget a package that did not load, so that the next `ebin/2` compiles it again."
  @spec discard(String.t()) :: :ok
  def discard(ebin) do
    File.rm_rf(Path.dirname(ebin))
    :ok
  end

  defp complete?(target), do: File.regular?(Path.join(target, "ebin/agents.app"))

  defp cache_dir(opts) do
    case Keyword.get_lazy(opts, :home, &BtAttach.BeamtalkHome.root_dir/0) do
      nil -> {:error, {:no_home, "The agent needs a home directory. Set HOME or BEAMTALK_HOME."}}
      root -> {:ok, Path.join(root, "cache/ide-agent")}
    end
  end

  defp source_files(source) do
    classes = Path.wildcard(Path.join(source, "src/**/*.bt"))

    files =
      for path <- [Path.join(source, "beamtalk.toml") | Enum.sort(classes)],
          {:ok, content} <- [File.read(path)],
          do: {Path.relative_to(path, source), content}

    if classes != [] and length(files) == length(classes) + 1,
      do: {:ok, files},
      else: {:error, {:no_source, "This IDE was built without the agent's code (#{source})."}}
  end

  defp key(installation, files) do
    with {:ok, %File.Stat{mtime: mtime, size: size}} <-
           File.stat(installation.beamtalk, time: :posix) do
      hash =
        {files, installation.version, installation.beamtalk, mtime, size}
        |> :erlang.term_to_binary([:deterministic])
        |> then(&:crypto.hash(:sha256, &1))

      {:ok, hash |> Base.encode16(case: :lower) |> binary_part(0, 16)}
    else
      {:error, reason} -> {:error, build_failed(installation, :file.format_error(reason))}
    end
  end

  # Compiled in a directory of its own and renamed, so another front never sees half a build.
  defp compile(installation, files, cache, target) do
    work = Path.join(cache, "tmp-#{System.pid()}-#{System.unique_integer([:positive])}")

    try do
      for {name, content} <- files do
        path = Path.join(work, name)
        File.mkdir_p!(Path.dirname(path))
        File.write!(path, content)
      end

      case Tool.run(installation.beamtalk, ["build"], work, @timeout_ms) do
        {:ok, _out} -> publish(work, target)
        {:error, out} -> {:error, build_failed(installation, out)}
      end
    rescue
      error in [File.Error, File.RenameError] ->
        {:error, build_failed(installation, Exception.message(error))}
    after
      File.rm_rf(work)
    end
  end

  # Only the compiled code is kept: the build's own caches are ten times its size.
  defp publish(work, target) do
    File.rename!(Path.join(work, "_build/dev/ebin"), Path.join(work, "ebin"))
    File.rm_rf!(Path.join(work, "_build"))

    case File.rename(work, target) do
      :ok ->
        :ok

      # Another front was faster: its build is the same one.
      {:error, reason} ->
        if complete?(target),
          do: :ok,
          else:
            {:error, {:build_failed, "Could not write #{target}: #{:file.format_error(reason)}."}}
    end
  end

  defp build_failed(installation, out) do
    detail = out |> to_string() |> String.trim() |> String.slice(-600, 600)

    {:build_failed,
     "The agent's code did not compile with #{installation.version} (#{installation.beamtalk}). " <>
       "Updating Beamtalk usually helps. It said: #{detail}"}
  end

  # What an earlier version of Beamtalk or of the IDE left. A front that uses one
  # has its code in memory.
  defp remove_old(cache, current) do
    now = System.os_time(:second)

    for path <- Path.wildcard(Path.join(cache, "{agents,tmp}-*")), path != current do
      with {:ok, %File.Stat{mtime: mtime}} when now - mtime > @stale_after_s <-
             File.stat(path, time: :posix),
           do: File.rm_rf(path)
    end
  end
end
