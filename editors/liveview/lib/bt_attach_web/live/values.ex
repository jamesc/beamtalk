# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Values do
  @moduledoc "How a value and the numbers of a process are said. Pure."

  alias BtAttach.Workspace

  @doc """
  What a value without parts is, in a word: "X is a number". From the one place that tells
  values apart, `Workspace.term_class/1` (BT-2635).
  """
  def scalar_kind(term) do
    case Workspace.term_class(term) do
      {:scalar, :integer} -> "number"
      {:scalar, :float} -> "number"
      {:scalar, :string} -> "string"
      {:scalar, :boolean} -> "boolean"
      {:scalar, :list} -> "collection"
      {:scalar, :map} -> "map"
      _ -> "value"
    end
  end

  @doc """
  How much a process has done, of what `pid_stats` says (BT-2492): its reductions, with a
  comma between thousands. Nil for a dead one, which has none.
  """
  def stat_reductions(stats) when is_map(stats) do
    case Map.get(stats, "reductions") do
      n when is_integer(n) -> thousands(n)
      _ -> nil
    end
  end

  def stat_reductions(_), do: nil

  @doc "The number of a process, as every page and address has it: `<0.12.0>` without its brackets."
  def pid(text), do: text |> String.trim_leading("<") |> String.trim_trailing(">")

  @doc "A number with a comma between thousands."
  def thousands(n) when is_integer(n) and n < 0, do: "-" <> thousands(-n)

  def thousands(n) when is_integer(n) do
    n
    |> Integer.to_string()
    |> String.graphemes()
    |> Enum.reverse()
    |> Enum.chunk_every(3)
    |> Enum.map_join(",", &Enum.join/1)
    |> String.reverse()
  end
end
