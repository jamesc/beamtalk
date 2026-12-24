# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.PendingFile do
  @moduledoc """
  Whether a file on disk has changes that so far only run in the workspace
  (BT-2598). Discarding the file's own changes with Git would load it again and
  silently lose them, so both screens refuse that until they are saved or undone.
  """

  @doc """
  Whether one of the `changes` (`Workspace.change_history/0` rows) belongs to the
  file at `path`: by the files the change still has to be written to (a rename has one
  for each class it rewrote), or by the one its class has now in `class_rows`
  (`browse_classes` rows).
  """
  def touched?(changes, class_rows, path) do
    files =
      for %{"name" => name, "source_file" => file} <- class_rows, into: %{}, do: {name, file}

    Enum.any?(changes, fn change ->
      Enum.any?([files[change[:class]] | change[:files] || []], &same?(&1, path))
    end)
  end

  # One path can be relative to the project and the other absolute, so the shorter
  # one has to be the end of the longer one, by whole segments. Git writes `/`, but
  # a path recorded on Windows can have `\`.
  defp same?(a, b) when is_binary(a) and is_binary(b) do
    [a, b] = for path <- [a, b], do: String.replace(path, "\\", "/")
    a == b or String.ends_with?(a, "/" <> b) or String.ends_with?(b, "/" <> a)
  end

  defp same?(_a, _b), do: false
end
