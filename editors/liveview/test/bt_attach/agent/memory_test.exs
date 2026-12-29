# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.MemoryTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Memory

  defp answer(model, usage),
    do: %{"type" => "assistant", "message" => %{"model" => model, "usage" => usage}}

  defp result(models),
    do: %{
      "type" => "result",
      "modelUsage" => Map.new(models, fn {name, n} -> {name, %{"contextWindow" => n}} end)
    }

  defp take(messages), do: Enum.reduce(messages, %Memory{}, &Memory.take(&2, &1))

  @usage %{
    "input_tokens" => 10,
    "cache_creation_input_tokens" => 2_000,
    "cache_read_input_tokens" => 48_000,
    "output_tokens" => 900
  }

  test "all that the model read counts, once it is known what it can hold" do
    assert Memory.shown(take([answer("claude-a", @usage)])) == nil

    done = [answer("claude-a", @usage), result(%{"claude-a" => 200_000, "claude-b" => 100_000})]
    assert Memory.shown(take(done)) == %{used: 50_010, room: 200_000}

    more = done ++ [answer("claude-a", %{"input_tokens" => 60_000})]
    assert Memory.shown(take(more)) == %{used: 60_000, room: 200_000}
  end

  test "there is never more room than Claude Code was told" do
    for name <- ["claude-a", "claude-a[1m]"] do
      memory = take([answer("claude-a", @usage), result(%{name => 1_000_000})])
      assert Memory.shown(memory).room == Memory.window()
    end
  end

  test "another model can hold another amount" do
    messages = [
      answer("claude-a", @usage),
      result(%{"claude-a" => 200_000}),
      answer("claude-b", @usage)
    ]

    assert Memory.shown(take(messages)) == nil
  end

  test "after summing up, the next answer says how much is left" do
    full = [answer("claude-a", @usage), result(%{"claude-a" => 200_000})]
    summing = full ++ [%{"type" => "system", "subtype" => "status", "status" => "compacting"}]
    assert take(summing).summing
    boundary = %{"type" => "system", "subtype" => "compact_boundary"}
    assert Memory.summed_up?(boundary)
    memory = take(summing ++ [boundary])
    refute memory.summing
    assert Memory.shown(memory) == nil
    memory = Memory.take(memory, answer("claude-a", %{"input_tokens" => 9_000}))
    assert Memory.shown(memory) == %{used: 9_000, room: 200_000}
  end

  test "what is no answer of this conversation's model changes nothing" do
    full = take([answer("claude-a", @usage), result(%{"claude-a" => 200_000})])

    for message <- [
          answer("<synthetic>", %{"input_tokens" => 0}),
          answer("claude-a", %{"input_tokens" => nil}),
          answer("claude-a", nil),
          Map.put(answer("claude-b", @usage), "parent_tool_use_id", "t1"),
          %{"type" => "result"},
          result(%{"claude-b" => 5}),
          %{"type" => "result", "modelUsage" => %{"claude-a" => %{"contextWindow" => "many"}}},
          %{"type" => "system"}
        ],
        do: assert(Memory.take(full, message) == full)
  end
end
