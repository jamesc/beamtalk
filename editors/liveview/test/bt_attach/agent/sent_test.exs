# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.SentTest do
  @moduledoc "What a step shows of what went to one of the person's own servers (BT-7343)."
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Claude

  defp step(input), do: Claude.step("mcp__linear__add_comment", input)

  test "a short one is in the line, and there to open, as the panel can cut the line" do
    assert %{what: "id: BT-1", sent: "id: BT-1"} = step(%{"id" => "BT-1"})
    assert %{what: "", sent: ""} = step(%{})
  end

  test "of a long one, or one of several lines, the rest is there to open" do
    assert %{what: "body: One", sent: "body: One\nTwo\nid: 1"} =
             step(%{"body" => "One\nTwo", "id" => 1})

    long = String.duplicate("a", 5_000)
    assert %{what: line, sent: "body: " <> ^long} = step(%{"body" => long})
    assert String.length(line) <= 161
  end
end
