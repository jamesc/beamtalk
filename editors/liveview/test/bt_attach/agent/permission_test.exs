# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.PermissionTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Permission

  @reading ["read_method"]

  defp decide(tool, mode, allowed \\ [], input \\ %{}) do
    request = %{"tool_name" => tool, "tool_input" => input}
    Permission.decide(request, mode, MapSet.new(allowed), @reading)
  end

  test "reading in the workspace is allowed, changing it is asked in Ask only" do
    for mode <- [:ask, :auto],
        do: assert(decide("mcp__beamtalk__read_method", mode) == :allow)

    assert decide("mcp__beamtalk__save_method", :ask) == {:ask, "save_method"}
    assert decide("mcp__beamtalk__save_method", :auto) == :allow
  end

  test "its own tools ask only for what is outside the project, and others do not exist" do
    for mode <- [:ask, :auto],
        tool <- ["Read", "Grep", "Glob", "Bash", "mcp__mail__send", "mcp__beamtalk", nil] do
      assert {:deny, reason} = decide(tool, mode, [:code])
      # The step then says "not allowed", as after the person's no.
      assert Permission.refused?(reason)
    end
  end

  test "allowing a kind allows that kind" do
    assert decide("mcp__beamtalk__save_method", :ask, ["save_method"]) == :allow
    assert decide("mcp__beamtalk__rename_class", :ask, ["save_method"]) == {:ask, "rename_class"}
    assert decide("mcp__beamtalk__save_method", :ask, [:code]) == {:ask, "save_method"}
  end

  test "what runs code, and what nobody here knows, is code" do
    for tool <- ~w(evaluate profile something_new),
        do: assert(decide("mcp__beamtalk__" <> tool, :ask) == {:ask, :code})

    remove = "mcp__beamtalk__remove_method"
    assert decide(remove, :ask) == {:ask, "remove_method"}
    assert decide(remove, :ask, ["remove_method"], %{"if_absent" => "[1]"}) == {:ask, :code}
  end
end
