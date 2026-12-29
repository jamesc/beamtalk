# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Runs do
  @moduledoc """
  What a person ran in the Workspace of `/next`, kept for when they come back (BT-7376).

  The runs are kept in the workspace's node, because the front ends with its window, and
  in memory only. In that node other code runs, too: the agent evaluates there, and with
  sign-in other people do. So each run is encrypted here, and the workspace
  (`beamtalk_workspace_kept_runs`) has neither the key nor the name of the person.

  ## The key

    * Without sign-in it is a random one in `ide-runs.key`, beside the workspace's
      cookie and like it readable by its owner only. Without a directory there
      (`BtAttach.KeptFile`: a workspace on another machine), nothing is kept.
    * With sign-in it is derived from the front's `SECRET_KEY_BASE` and the account, so
      each person has their own, and none is written down. An account without a subject
      keeps nothing.

  It is a wall between people who sign in, and against reading by accident. It is none
  against code that runs as the same user of the operating system and looks for the key:
  that can read every file of the person.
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

  # What of a run is kept: texts, or `nil`.
  @texts ~w(code value error output warnings form help object)

  @typedoc """
  A run as texts. `form` is `"help"` with the text in `help`, `"lines"` or `nil`, and
  `object` the address of what it answered. `rest` are the statements that did not run.
  """
  @type run :: %{String.t() => String.t() | nil | [String.t()]}
  @type key :: {whose :: binary(), secret :: binary()}

  @doc "Keep `run` as the latest one of the person in `ctx`."
  @spec keep(run(), map()) :: :ok
  def keep(run, ctx) do
    with {whose, _secret} = key <- key(ctx[:user]),
         {:ok, sealed} <- seal(run, key),
         do: Facade.dispatch(:keep_run, %{whose: whose, sealed: sealed}, ctx)

    :ok
  end

  @doc "The runs that are kept for the person in `ctx`, the oldest first."
  @spec kept(map()) :: [run()]
  def kept(ctx) do
    with {whose, _secret} = key <- key(ctx[:user]),
         {:ok, all} when is_list(all) <- Facade.dispatch(:kept_runs, %{whose: whose}, ctx) do
      Enum.flat_map(all, &open(&1, key))
    else
      _ -> []
    end
  end

  @doc "Forget the runs of the person in `ctx`, those of their other windows too."
  @spec forget(map()) :: :ok
  def forget(ctx) do
    with {whose, _secret} <- key(ctx[:user]),
         do: Facade.dispatch(:forget_runs, %{whose: whose}, ctx)

    :ok
  end

  @doc "The key of `user`, and the name that the workspace has for them; `nil` keeps nothing."
  @spec key(term()) :: key() | nil
  def key(user) do
    secret =
      case Application.get_env(:bt_attach, :oidc) do
        nil -> file_key(KeptFile.path(@key_file))
        oidc -> account_key(oidc, user)
      end

    # The name says nothing about the key or the account.
    secret && {:crypto.mac(:hmac, :sha256, secret, "whose"), secret}
  end

  defp account_key(oidc, %{"sub" => sub}) when is_binary(sub) and sub != "" do
    base = Application.fetch_env!(:bt_attach, BtAttachWeb.Endpoint)[:secret_key_base]

    if is_binary(base) and base != "",
      do: :crypto.mac(:hmac, :sha256, base, ["beamtalk ide runs", 0, oidc.issuer, 0, sub])
  end

  defp account_key(_oidc, _user), do: nil

  @doc false
  def file_key(nil), do: nil

  def file_key(file) do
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

    made =
      with :ok <- File.write(tmp, "", [:exclusive]),
           :ok <- File.chmod(tmp, 0o600),
           :ok <- File.write(tmp, :crypto.strong_rand_bytes(@key_bytes)),
           do: File.ln(tmp, file)

    _ = File.rm(tmp)

    if made in [:ok, {:error, :eexist}] do
      file_key(file)
    else
      Logger.warning("The runs can't be kept: no key in #{file} (#{reason(made)})")
      nil
    end
  end

  defp seal(run, {whose, secret}) do
    with {:ok, json} <- Jason.encode(run) do
      iv = :crypto.strong_rand_bytes(@iv_bytes)

      {sealed, tag} =
        :crypto.crypto_one_time_aead(:aes_256_gcm, secret, iv, json, @form <> whose, true)

      {:ok, iv <> tag <> sealed}
    end
  end

  # One that this front can't read is left out: of another key, or changed on the way.
  defp open(
         <<iv::binary-size(@iv_bytes), tag::binary-size(@tag_bytes), sealed::binary>>,
         {whose, secret}
       ) do
    with json when is_binary(json) <-
           :crypto.crypto_one_time_aead(
             :aes_256_gcm,
             secret,
             iv,
             sealed,
             @form <> whose,
             tag,
             false
           ),
         {:ok, %{"code" => code, "rest" => rest} = run} when is_binary(code) and is_list(rest) <-
           Jason.decode(json),
         true <- Enum.all?(@texts, &(run[&1] == nil or is_binary(run[&1]))),
         true <- Enum.all?(rest, &is_binary/1) do
      [Map.take(run, ["rest" | @texts])]
    else
      _ -> []
    end
  end

  defp open(_sealed, _key), do: []
end
