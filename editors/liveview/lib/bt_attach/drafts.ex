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
    case read(file) do
      {:ok, drafts} ->
        drafts

      {:error, reason} ->
        Logger.warning("The kept drafts in #{file} can't be read: #{reason}")
        %{}
    end
  end

  @doc """
  Write the drafts that changed; `nil` takes one away. The others in the file stay, as
  another page may have put them there. What can't be read is not written over: a file
  that makes no sense is renamed to `*.unreadable`, and any other is left as it is.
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
    with {:ok, drafts} <- read_or_set_aside(file),
         {:ok, json} <- changed |> Enum.reduce(drafts, &change/2) |> encode(),
         :ok <- AtomicFile.write(file, json, mode: 0o600) do
      :ok
    else
      {:error, reason} ->
        Logger.warning("What was typed can't be kept in #{file}: #{reason}")
    end
  end

  defp change({key, nil}, drafts), do: Map.delete(drafts, key)
  defp change({key, draft}, drafts), do: Map.put(drafts, key, draft)

  defp read_or_set_aside(file) do
    with {:error, :malformed} <- read(file),
         :ok <- File.rename(file, file <> ".unreadable"),
         do: {:ok, %{}}
  end

  # The errors are atoms: a decoder's own error has what was typed in it, which has no
  # place in the log.
  defp read(file) do
    with {:ok, json} <- File.read(file),
         {:ok, entries} when is_list(entries) <- Jason.decode(json),
         drafts = Enum.map(entries, &decode/1),
         false <- :malformed in drafts do
      {:ok, Map.new(drafts)}
    else
      {:error, :enoent} -> {:ok, %{}}
      {:error, reason} when is_atom(reason) -> {:error, reason}
      _ -> {:error, :malformed}
    end
  end

  defp decode(%{
         "class" => class,
         "side" => side,
         "selector" => selector,
         "base" => base,
         "version" => version,
         "text" => text
       })
       when is_binary(class) and is_binary(side) and is_binary(base) and is_binary(text),
       do: {{class, side, selector}, %{base: base, version: version, text: text}}

  defp decode(_entry), do: :malformed

  defp encode(drafts) do
    entries =
      for {{class, side, selector}, draft} <- Enum.sort(drafts),
          do: Map.merge(draft, %{class: class, side: side, selector: selector})

    with {:error, _what_was_typed} <- Jason.encode(entries), do: {:error, :not_text}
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
