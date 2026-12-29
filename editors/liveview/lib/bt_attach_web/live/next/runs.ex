# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Runs do
  @moduledoc """
  What the person ran in the Workspace of `/next`, kept for when they come back (BT-7376).

  The runs are kept in the workspace's node, because the front ends with its window, and
  in memory only. Clients of the workspace and code that is evaluated there shall not
  come across them, so each run is encrypted here, and the workspace
  (`beamtalk_workspace_kept_runs`) doesn't have the key.

  The key is a random one in `ide-runs.key`, beside the workspace's cookie and like it for
  its owner only (`BtAttach.KeptFile`). `forget/1` deletes it, so that nobody can read a
  copy of the runs from before.

  **It is no wall against code that looks for the key.** Such code runs as the person and
  can read their files, and it can call the front, which is a node like the workspace's.
  So nothing is kept where the front serves several people (with sign-in): any of them who
  may evaluate could get at the runs of the others. For a workspace on another machine
  there is no place for the key, and nothing is kept either.
  """

  require Logger

  alias BtAttach.Facade
  alias BtAttach.KeptFile

  @key_file "ide-runs.key"
  @key_bytes 32
  @iv_bytes 12
  @tag_bytes 16

  # What is in a run, and so how it is read, is a part of what is authenticated.
  @form "beamtalk ide run 1"

  # What the workspace keeps at most (`beamtalk_workspace_kept_runs`). What it answers is
  # not trusted to be within that.
  @max_runs 200
  @max_run_bytes 1_048_576
  @max_bytes 2_097_152

  # What of a run is kept: texts, or `nil`.
  @texts ~w(code value error output warnings object)

  @typedoc """
  A run as texts. `id` is its number in the front `front`. `lines` is whether `value` is a String to show line by line, and `object`
  the address of what it answered. `rest` are the statements that did not run.
  """
  @type run :: %{String.t() => String.t() | integer() | nil | boolean() | [String.t()]}

  @doc "Keep `run` as the latest one. One that is too long leaves a note in its place."
  @spec keep(run(), map()) :: :ok
  def keep(run, ctx) do
    with key when is_binary(key) <- key(path()),
         {:ok, json} <- Jason.encode(run) do
      json = if byte_size(json) > @max_run_bytes - 1_000, do: too_long(run), else: json
      Facade.dispatch(:keep_run, %{sealed: seal(json, key)}, ctx)
    end

    :ok
  end

  defp too_long(run),
    do:
      Jason.encode!(%{
        "id" => run["id"],
        "front" => run["front"],
        "code" => "",
        "rest" => [],
        "lines" => false,
        "error" => "This run was too long to be kept."
      })

  @doc "The runs that are kept, the oldest first."
  @spec kept(map()) :: [run()]
  def kept(ctx) do
    # `length/1` in the guard refuses a list without a proper end.
    with key when is_binary(key) <- key(path()),
         {:ok, all} when length(all) >= 0 <- Facade.dispatch(:kept_runs, %{}, ctx) do
      # No two are the same as they are encrypted, unless somebody repeated one.
      all |> latest() |> Enum.uniq() |> Enum.flat_map(&open(&1, key))
    else
      _ -> []
    end
  end

  defp latest(all) do
    all
    |> Enum.take(-@max_runs)
    |> Enum.reverse()
    |> Enum.reduce_while({[], 0}, fn sealed, {taken, bytes} ->
      bytes = bytes + if(is_binary(sealed), do: byte_size(sealed), else: 0)

      if bytes <= @max_bytes,
        do: {:cont, {[sealed | taken], bytes}},
        else: {:halt, {taken, bytes}}
    end)
    |> elem(0)
  end

  @doc """
  Forget all runs, those of other windows too. `:error` means that they are still there.

  Without their key they can't be read, so it is enough that one of the two is gone. The
  key goes first: a run that another window keeps meanwhile gets a new one, or goes too.
  """
  @spec forget(map()) :: :ok | :error
  def forget(ctx) do
    case path() do
      nil ->
        :ok

      file ->
        deleted = File.rm(file)
        forgotten = Facade.dispatch(:forget_runs, %{}, ctx)

        cond do
          deleted in [:ok, {:error, :enoent}] ->
            :ok

          forgotten == :ok ->
            Logger.warning("The runs are gone, but not their key: #{file} (#{reason(deleted)})")
            :ok

          true ->
            :error
        end
    end
  end

  defp path, do: KeptFile.path(@key_file)

  @doc false
  def key(nil), do: nil

  def key(file) do
    case File.read(file) do
      {:ok, <<key::binary-size(@key_bytes)>>} ->
        key

      {:error, :enoent} ->
        make_key(file)

      other ->
        Logger.warning("The runs can't be kept: #{file} has no key (#{reason(other)})")
        nil
    end
  end

  defp reason({:ok, _content}), do: "wrong size"
  defp reason({:error, reason}), do: inspect(reason)

  # A link fails when the file is there, so that of two fronts that make one at the same
  # time both get the same key. The file has its mode before the key is in it.
  defp make_key(file) do
    tmp = "#{file}.#{System.pid()}.#{System.unique_integer([:positive])}.tmp"
    key = :crypto.strong_rand_bytes(@key_bytes)

    made =
      with :ok <- File.write(tmp, "", [:exclusive]),
           :ok <- File.chmod(tmp, 0o600),
           :ok <- File.write(tmp, key),
           do: File.ln(tmp, file)

    _ = File.rm(tmp)

    case made do
      :ok ->
        key

      {:error, :eexist} ->
        key(file)

      {:error, _reason} ->
        Logger.warning("The runs can't be kept: no key in #{file} (#{reason(made)})")
        nil
    end
  end

  @doc false
  def seal(json, key) do
    iv = :crypto.strong_rand_bytes(@iv_bytes)
    {sealed, tag} = :crypto.crypto_one_time_aead(:aes_256_gcm, key, iv, json, @form, true)
    iv <> tag <> sealed
  end

  # One that this front can't read is left out: of another key, or changed on the way.
  defp open(
         <<iv::binary-size(@iv_bytes), tag::binary-size(@tag_bytes), sealed::binary>>,
         key
       ) do
    with json when is_binary(json) <-
           :crypto.crypto_one_time_aead(:aes_256_gcm, key, iv, sealed, @form, tag, false),
         {:ok, %{"code" => code, "rest" => rest, "lines" => lines} = run}
         when is_binary(code) and is_list(rest) and is_boolean(lines) <- Jason.decode(json),
         true <- is_integer(run["id"]) and is_binary(run["front"]),
         true <- Enum.all?(@texts, &(run[&1] == nil or is_binary(run[&1]))),
         true <- Enum.all?(rest, &is_binary/1) do
      [Map.take(run, ["id", "front", "rest", "lines" | @texts])]
    else
      _ -> []
    end
  end

  defp open(_sealed, _key), do: []
end
