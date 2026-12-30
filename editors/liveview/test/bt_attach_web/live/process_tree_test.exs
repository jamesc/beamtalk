# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.ProcessTreeTest do
  @moduledoc "The rows of the supervision tree (BT-5825) and of a supervisor's children (BT-2634)."
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.ProcessTree

  defp row(pid, parent, name \\ nil),
    do: %{"pid" => pid, "parentPid" => parent, "registeredName" => name}

  test "lists each parent before its children, with each row's depth" do
    rows = [
      row("<0.3.0>", "<0.1.0>"),
      row("<0.1.0>", nil, "root"),
      row("<0.4.0>", "<0.3.0>"),
      row("<0.2.0>", "<0.1.0>")
    ]

    assert Enum.map(ProcessTree.rows(rows), &{&1["pid"], &1["depth"]}) == [
             {"<0.1.0>", 0},
             {"<0.3.0>", 1},
             {"<0.4.0>", 2},
             {"<0.2.0>", 1}
           ]
  end

  test "a row whose parent is not in the snapshot starts a new root" do
    rows = [row("<0.5.0>", "<0.99.0>"), row("<0.6.0>", :null)]
    assert Enum.map(ProcessTree.rows(rows), & &1["depth"]) == [0, 0]
  end

  test "a `:null` value (JSON null) becomes nil, and pid-less rows are all listed" do
    rows = [row("<0.1.0>", :null, :null), row(:null, "<0.1.0>"), row(:null, "<0.1.0>")]
    tree = ProcessTree.rows(rows)

    assert length(tree) == 3
    assert Enum.all?(tree, &(&1["registeredName"] == nil))
    assert Enum.map(tree, & &1["depth"]) == [0, 1, 1]
  end

  test "a restarting child is labelled and shown as restarting" do
    assert ProcessTree.label(%{"pid" => nil, "class" => nil}) == "restarting"
    assert ProcessTree.pid_text(%{"pid" => nil}) == "restarting"
    assert ProcessTree.pid_text(%{"pid" => "<0.1.0>"}) == "<0.1.0>"
  end

  test "labels a row by registered name, then class, then pid" do
    assert ProcessTree.label(%{"registeredName" => "sup", "class" => "C", "pid" => "<0.1.0>"}) ==
             "sup"

    assert ProcessTree.label(%{"registeredName" => nil, "class" => "Counter", "pid" => "<0.1.0>"}) ==
             "Counter"

    assert ProcessTree.label(%{"registeredName" => :null, "class" => :null, "pid" => "<0.1.0>"}) ==
             "<0.1.0>"
  end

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
