# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Sent do
  @moduledoc """
  What goes to a tool of one of the person's own servers, as a person reads it (BT-7482): a
  name and a text for each value, however deep it is, and no JSON.

  All of it is there, and nothing looks like something else: a name that isn't plain is quoted,
  and so is a text that reads like a number, a list or nothing. A list says how many it has.
  """

  # The panel shows a longer text, or one of several lines, in a place of its own.
  @short 80

  # Names grow with the depth. What is deeper is shown as it is sent.
  @deep 8

  @doc "The values of `input` with their names, the title first."
  @spec fields(map()) :: [{String.t(), String.t()}]
  def fields(input) do
    {title, rest} = input |> named("", 1) |> Enum.split_with(fn {name, _} -> title?(name) end)
    title ++ rest
  end

  @doc "Whether a text needs a place of its own."
  @spec long?(String.t()) :: boolean()
  def long?(text), do: String.length(text) > @short or text =~ ~r/[\r\n]/

  defp title?(name), do: name == "title" or String.ends_with?(name, ".title")

  defp named(map, before, depth) do
    for {key, value} <- Enum.sort(map),
        field <- field(before <> key(key), value, depth),
        do: field
  end

  defp field(name, %{} = map, depth) when map != %{} and depth < @deep,
    do: named(map, name <> ".", depth + 1)

  defp field(name, [_ | _] = list, depth) when depth < @deep do
    if Enum.all?(list, &word?/1) do
      [{"#{name} (#{length(list)})", Enum.map_join(list, ", ", &text/1)}]
    else
      for {value, n} <- Enum.with_index(list, 1),
          field <- field("#{name} #{n}", value, depth + 1),
          do: field
    end
  end

  defp field(name, value, _depth), do: [{name, text(value)}]

  # One that can stand in a line with others.
  defp word?(value) when is_binary(value),
    do: value != "" and String.trim(value) == value and not (value =~ ~r/[,\r\n]/)

  defp word?(value), do: is_number(value) or is_atom(value)

  defp text(value) when is_binary(value) do
    if match?({:ok, _}, Jason.decode(value)) or value == "", do: Jason.encode!(value), else: value
  end

  defp text(value), do: Jason.encode!(value)

  defp key(key), do: if(key =~ ~r/\A[\w-]+\z/, do: key, else: Jason.encode!(key))
end
