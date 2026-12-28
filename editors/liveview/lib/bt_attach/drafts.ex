# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Drafts do
  @moduledoc """
  What was typed into the editors of `/next` and not accepted, on disk (BT-7338).

  The IDE ends with its window in the desktop app, and a page ends when it is loaded
  again. The drafts are in the directory of the workspace, beside its cookie and like
  it readable by its owner only, so they go when the workspace is deleted.

  A workspace on another machine has no directory here, and with sign-in several people
  share one: in both cases nothing is kept, and a draft lives as long as its page.
  """

  require Logger

  alias BtAttach.AtomicFile
  alias BtAttach.BeamtalkHome

  @file_name "ide-drafts.json"

  @typedoc "Class, side and selector; `nil` for a new method."
  @type key :: {String.t(), String.t(), String.t() | nil}
  @type draft :: %{base: String.t(), version: String.t() | nil, text: String.t()}

  @doc "The drafts of this workspace; none when there is no file, or one that can't be read."
  @spec load(Path.t() | nil) :: %{key() => draft()}
  def load(file \\ file())
  def load(nil), do: %{}

  def load(file) do
    with {:ok, json} <- File.read(file),
         {:ok, entries} when is_list(entries) <- Jason.decode(json) do
      for %{
            "class" => class,
            "side" => side,
            "selector" => selector,
            "base" => base,
            "version" => version,
            "text" => text
          } <- entries,
          Enum.all?([class, side, base, text], &is_binary/1),
          into: %{},
          do: {{class, side, selector}, %{base: base, version: version, text: text}}
    else
      {:error, :enoent} ->
        %{}

      other ->
        Logger.warning("The kept drafts in #{file} can't be read: #{inspect(other)}")
        %{}
    end
  end

  @doc """
  Write the drafts that changed; `nil` takes one away. The others in the file stay, as
  another page may have put them there.
  """
  @spec store([{key(), draft() | nil}], Path.t() | nil) :: :ok
  def store(changed, file \\ file())
  def store(_changed, nil), do: :ok

  def store(changed, file) do
    # One page at a time, or one would write back what another took away.
    :global.trans({{__MODULE__, file}, self()}, fn -> merge(changed, file) end, [node()])
    :ok
  end

  defp merge(changed, file) do
    drafts =
      Enum.reduce(changed, load(file), fn
        {key, nil}, drafts -> Map.delete(drafts, key)
        {key, draft}, drafts -> Map.put(drafts, key, draft)
      end)

    entries =
      for {{class, side, selector}, draft} <- Enum.sort(drafts),
          do: Map.merge(draft, %{class: class, side: side, selector: selector})

    with {:ok, json} <- Jason.encode(entries),
         :ok <- AtomicFile.write(file, json, mode: 0o600) do
      :ok
    else
      {:error, reason} ->
        Logger.warning("What was typed can't be kept in #{file}: #{inspect(reason)}")
    end
  end

  defp file do
    with nil <- Application.get_env(:bt_attach, :oidc),
         {:ok, _id, dir} <- BeamtalkHome.dir_of(BtAttach.Workspace.node_name()) do
      Path.join(dir, @file_name)
    else
      _ -> nil
    end
  end
end
