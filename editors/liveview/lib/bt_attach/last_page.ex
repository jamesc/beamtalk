# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.LastPage do
  @moduledoc """
  The page of `/next` that was read last, on disk, for "Go on with" on the project's page
  (BT-7376). It is an address and its title, nothing that was on the page. With several
  windows it is the page that was opened last in any of them.
  """

  require Logger

  alias BtAttach.AtomicFile
  alias BtAttach.KeptFile

  @file_name "ide-last-page.json"

  @typedoc "`class` is the class the page is about, if it is about one."
  @type t :: %{path: String.t(), title: String.t(), class: String.t() | nil}

  @doc "The page read last; `nil` when none is kept, or the file makes no sense."
  @spec load(Path.t() | nil) :: t() | nil
  def load(file \\ KeptFile.path(@file_name))
  def load(nil), do: nil

  def load(file) do
    with {:ok, json} <- File.read(file),
         {:ok, %{"path" => "/next/" <> _ = path, "title" => title, "class" => class}}
         when is_binary(title) and (is_binary(class) or class == nil) <- Jason.decode(json) do
      %{path: path, title: title, class: class}
    else
      _ -> nil
    end
  end

  @spec store(t(), Path.t() | nil) :: :ok
  def store(page, file \\ KeptFile.path(@file_name))
  def store(_page, nil), do: :ok

  def store(page, file) do
    with {:ok, json} <- Jason.encode(page),
         :ok <- AtomicFile.write(file, json, mode: 0o600) do
      :ok
    else
      {:error, reason} ->
        Logger.warning("The last page can't be kept in #{file}: #{inspect(reason)}")
    end
  end
end
