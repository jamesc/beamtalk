# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.SourceLinesTest do
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Next.SourceLines

  # The text a reader (or a copy) gets back out of the lines.
  defp text(lines) do
    Enum.map_join(lines, "\n", fn line ->
      Enum.map_join(line.segments, fn
        {text, _kind, _name} -> text
        text -> text
      end)
    end)
  end

  test "every line keeps its text and knows its indent" do
    source = "foo =>\n  self bar\n\n    1"
    lines = SourceLines.split(source, [])

    assert text(lines) == source
    assert Enum.map(lines, & &1.indent) == [0, 2, 0, 4]
  end

  test "a link is cut out of its line by byte offsets, after characters of several bytes" do
    source = "foo =>\n  \"é—\" size\n  Bank new"

    links =
      for {name, kind} <- [{"size", "selector"}, {"Bank", "class"}] do
        {from, length} = :binary.match(source, name)
        %{"from" => from, "to" => from + length, "kind" => kind, "name" => name}
      end

    lines = SourceLines.split(source, links)

    assert text(lines) == source
    assert {"size", "selector", "size"} in Enum.at(lines, 1).segments
    assert {"Bank", "class", "Bank"} in Enum.at(lines, 2).segments
  end

  test "links that overlap, run past the end or split a character never lose text" do
    source = "é Bank"

    links = [
      %{"from" => 1, "to" => 3, "kind" => "class", "name" => "X"},
      %{"from" => 3, "to" => 7, "kind" => "class", "name" => "Bank"},
      %{"from" => 4, "to" => 6, "kind" => "class", "name" => "Y"},
      %{"from" => 5, "to" => 99, "kind" => "class", "name" => "Z"}
    ]

    assert source |> SourceLines.split(links) |> text() == source
  end
end
