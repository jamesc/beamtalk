# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.ProcessTreeTest do
  @moduledoc "The rows of a supervisor's children (BT-2634)."
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.ProcessTree

  test "a supervisor's child says its kind, its pid and its own children, and opens when live" do
    handle = {:beamtalk_object, :Worker, :worker, self()}
    sup = %{"label" => "pool", "kind" => "supervisor", "pid" => "<0.2.0>", "isSupervisor" => true}

    rows =
      ProcessTree.child_rows([
        %{"label" => "worker", "kind" => "actor", "pid" => "<0.1.0>", "handle" => handle},
        Map.put(sup, "childCount", 1),
        Map.put(sup, "childCount", 3),
        %{"label" => "late", "kind" => "actor", "pid" => :null, "handle" => :null},
        %{}
      ])

    assert Enum.map(rows, & &1.name) == ["worker", "pool", "pool", "late", "child"]

    assert Enum.map(rows, & &1.value) == [
             "actor · <0.1.0>",
             "supervisor · <0.2.0> · 1 child",
             "supervisor · <0.2.0> · 3 children",
             "actor · restarting",
             "process · restarting"
           ]

    assert Enum.map(rows, & &1.drillable) == [true, false, false, false, false]
    assert Enum.map(rows, & &1.term) == [handle, nil, nil, nil, nil]
  end
end
