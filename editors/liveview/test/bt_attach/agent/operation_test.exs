# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.OperationTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Operation

  defp judged(changes) do
    changes = for change <- changes, do: Map.put_new(change, :removes?, false)
    Operation.judge(%{operation: {:ok, %{kind: :save, changes: changes}}}, ["q1", "q2"])
  end

  test "a change is the conversation's only with all that it is on top of" do
    assert %{cases: [], operation: {:ok, %{changes: changes}}} =
             judged([%{turns: ["q1"]}, %{turns: ["q2", "q1"]}])

    assert Enum.all?(changes, & &1.mine?)

    for other <- [%{turns: [nil]}, %{turns: ["q3"]}, %{turns: ["q1", "q2", nil]}] do
      assert %{cases: ["others_changes"], operation: {:ok, %{changes: [mine, not_mine]}}} =
               judged([%{turns: ["q1"]}, other])

      assert mine.mine?
      refute not_mine.mine?
    end
  end

  test "what goes or has another name is a case of its own" do
    assert %{cases: ["removals"]} = judged([%{turns: ["q1"], removes?: true}])
    assert %{cases: ["removals", "others_changes"]} = judged([%{turns: [nil], removes?: true}])
  end

  test "code can't be saved in part, and other tools have no operation" do
    for name <- ~w(class selector kind) do
      request = %{"tool_name" => "mcp__beamtalk__flush", "tool_input" => %{name => "x"}}
      assert %{operation: {:error, why}} = Operation.mark(request, nil)
      assert why =~ "all at once"
    end

    odd = %{
      "tool_name" => "mcp__beamtalk__flush",
      "tool_input" => %{"confirm_destructive" => "y"}
    }

    assert %{operation: {:error, _}} = Operation.mark(odd, nil)

    other = %{"tool_name" => "mcp__beamtalk__save_method", "tool_input" => %{}}
    assert Operation.mark(other, nil) == other
    assert Operation.judge(other, []) == other
  end

  test "a commit is the conversation's only if each file is, and the main branch is a case" do
    commit = fn turns, main? ->
      changes = Enum.map(turns, &%{what: "a", turns: &1})
      operation = %{kind: :commit, main?: main?, changes: changes}
      Operation.judge(%{operation: {:ok, operation}}, ["q1", "q2"]).cases
    end

    assert commit.([["q1"], ["q1", "q2"]], false) == []
    assert commit.([["q1"], ["q1", "q3"]], false) == ["others_changes"]
    assert commit.([["q1"], nil], true) == ["main_branch", "others_changes"]
  end

  test "a file that can hold keys is in no commit, nor one that can't be told" do
    commit = fn input, project ->
      request = %{"tool_name" => "mcp__beamtalk__commit", "tool_input" => input}
      Operation.mark(request, project).operation
    end

    for closed <- [".env", "a/.ENV", "keys/x.pem", "a\u202Eb.md", "../a.md", "C:x", ".env./a", ""] do
      input = %{"message" => "m", "files" => ["src/a.bt", closed]}
      assert {:error, why} = commit.(input, "/p")
      assert why =~ inspect(closed)
    end

    assert {:error, _} = commit.(%{"message" => "m", "files" => ["src/a.bt"]}, nil)

    for wrong <- [
          %{},
          "x",
          %{"message" => "m", "files" => []},
          %{"message" => "m", "files" => "src/a.bt"},
          %{"message" => "m", "files" => [1]},
          %{"message" => 1, "files" => ["a"]},
          %{"message" => "m", "files" => ["a"], "new_branch" => 1}
        ],
        do: assert({:error, _} = commit.(wrong, "/p"))
  end
end
