# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.SentTest do
  @moduledoc "What a step shows of what went to one of the person's own servers (BT-7343)."
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Claude
  alias BtAttach.Agent.Sent

  defp step(input), do: Claude.step("mcp__linear__add_comment", input)

  test "a short one is in the line, and there to open, as the panel can cut the line" do
    assert %{what: "id: BT-1", sent: "id: BT-1"} = step(%{"id" => "BT-1"})
    assert %{what: "", sent: ""} = step(%{})
  end

  test "of a long one, or one of several lines, the rest is there to open" do
    assert %{what: "body: One", sent: "body: One\n  id: 2\nid: 1"} =
             step(%{"body" => "One\nid: 2", "id" => 1})

    long = String.duplicate("a", 5_000)
    assert %{what: line, sent: "body: " <> ^long} = step(%{"body" => long})
    assert String.length(line) <= 161
  end

  test "values are read by their names, however deep, and not as JSON" do
    input = %{
      "issue" => %{"title" => "Logger", "description" => "# One\n\"Two\"", "labels" => ["a", "b"]},
      "links" => [%{"url" => "https://x.example"}, %{"url" => "y"}],
      "names" => ["a, b", "c"],
      "none" => [],
      "off" => false,
      "odd: name\n" => 1
    }

    assert Sent.fields(input) == [
             {"issue.title", "Logger"},
             {"issue.description", "# One\n\"Two\""},
             {"issue.labels (2)", "a, b"},
             {"links 1.url", "https://x.example"},
             {"links 2.url", "y"},
             {"names 1", "a, b"},
             {"names 2", "c"},
             {"none", "[]"},
             {~S("odd: name\n"), "1"},
             {"off", "false"}
           ]
  end

  test "no two different values look the same" do
    values = [1, "1", nil, "null", "", [], "[]", %{}, "{}", ["a"], "a", ["a", "b"], "a, b", [1]]
    shown = for value <- [["1"], [nil], true, "true" | values], do: Sent.fields(%{"x" => value})
    assert shown == Enum.uniq(shown)
  end

  test "what is very deep doesn't grow with its depth" do
    deep = Enum.reduce(1..2_000, "end", fn _, inner -> %{"a" => 1, "b" => inner} end)
    size = deep |> Sent.fields() |> Enum.map(fn {k, v} -> byte_size(k <> v) end) |> Enum.sum()
    assert size < 2 * byte_size(Jason.encode!(deep))
  end

  test "a text needs a place of its own if it is long or has several lines" do
    assert Sent.long?("a\nb")
    assert Sent.long?(String.duplicate("a", 81))
    refute Sent.long?("a")
  end
end
