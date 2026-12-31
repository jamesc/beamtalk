# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ToolsTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Claude
  alias BtAttach.Agent.Permission
  alias BtAttach.Agent.Tools

  # Written by hand from what `beamtalk-mcp` declares; its own test compares the two
  # (`the_ide_knows_every_input_of_every_tool`).
  @declared "test/fixtures/agent_tools.json" |> File.read!() |> Jason.decode!()
  @more @declared["more"]

  test "every tool that does more than read is listed with all its inputs" do
    listed = Map.new(Tools.inputs(), fn {tool, inputs} -> {tool, Enum.sort(inputs)} end)
    assert listed == @more
  end

  test "a call with an input that its tool doesn't have is refused, in both modes" do
    for {tool, inputs} <- @more, mode <- [:ask, :auto] do
      input = Map.new(["surprise" | inputs], &{&1, "x"})
      request = %{"tool_name" => "mcp__beamtalk__" <> tool, "tool_input" => input}
      allowed = MapSet.new([:code, tool])

      assert {:deny, reason} = Permission.decide(request, mode, allowed, [])
      assert reason =~ ~s(`#{tool}` has no input "surprise")

      known = Map.put(request, "tool_input", Map.delete(input, "surprise"))
      # What the front finds out about the file (`ProjectFile.mark/2`).
      known = Map.put(known, :file, :harmless)
      # And about a save (`Operation.mark/1`).
      known = Map.put(known, :operation, {:ok, %{changes: [%{}], left: []}})
      refute match?({:deny, _}, Permission.decide(known, mode, MapSet.new(), []))
    end
  end

  test "an input that isn't an object is refused" do
    request = %{"tool_name" => "mcp__beamtalk__evaluate", "tool_input" => "1 + 1"}
    assert {:deny, _} = Permission.decide(request, :auto, MapSet.new(), [])
  end

  test "a step names only inputs that its tool has" do
    for {tool, inputs} <- Map.merge(@more, @declared["read"]),
        do: assert(Claude.subject(tool) -- inputs == [], tool)
  end
end
