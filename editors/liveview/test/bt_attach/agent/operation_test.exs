# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.OperationTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Operation

  defp judged(changes) do
    changes = for change <- changes, do: Map.merge(%{removes?: false, on_top_of: []}, change)
    Operation.judge(%{operation: {:ok, %{changes: changes}}}, ["q1", "q2"])
  end

  test "a change is the conversation's only with all that it is on top of" do
    assert %{cases: [], operation: {:ok, %{changes: changes}}} =
             judged([%{turn: "q1"}, %{turn: "q2", on_top_of: ["q1"]}])

    assert Enum.all?(changes, & &1.mine?)

    for other <- [%{turn: nil}, %{turn: "q3"}, %{turn: "q1", on_top_of: ["q2", nil]}] do
      assert %{cases: ["others_changes"], operation: {:ok, %{changes: [mine, not_mine]}}} =
               judged([%{turn: "q1"}, other])

      assert mine.mine?
      refute not_mine.mine?
    end
  end

  test "what goes or has another name is a case of its own" do
    assert %{cases: ["removals"]} = judged([%{turn: "q1", removes?: true}])
    assert %{cases: ["removals", "others_changes"]} = judged([%{turn: nil, removes?: true}])
  end

  test "code can't be saved in part, and other tools have no operation" do
    for name <- ~w(class selector kind) do
      request = %{"tool_name" => "mcp__beamtalk__flush", "tool_input" => %{name => "x"}}
      assert %{operation: {:error, why}} = Operation.mark(request)
      assert why =~ "all at once"
    end

    odd = %{
      "tool_name" => "mcp__beamtalk__flush",
      "tool_input" => %{"confirm_destructive" => "y"}
    }

    assert %{operation: {:error, _}} = Operation.mark(odd)

    other = %{"tool_name" => "mcp__beamtalk__save_method", "tool_input" => %{}}
    assert Operation.mark(other) == other
    assert Operation.judge(other, []) == other
  end
end
