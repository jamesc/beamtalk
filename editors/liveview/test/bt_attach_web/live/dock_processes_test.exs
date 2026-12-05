# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Dock.ProcessesTest do
  @moduledoc "BT-5825: the Processes pane's tree layout (pure)."
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Dock.Processes

  defp row(pid, parent, name \\ nil),
    do: %{"pid" => pid, "parentPid" => parent, "registeredName" => name}

  test "lists each parent before its children, with each row's depth" do
    rows = [
      row("<0.3.0>", "<0.1.0>"),
      row("<0.1.0>", nil, "root"),
      row("<0.4.0>", "<0.3.0>"),
      row("<0.2.0>", "<0.1.0>")
    ]

    assert Enum.map(Processes.tree_rows(rows), &{&1["pid"], &1["depth"]}) == [
             {"<0.1.0>", 0},
             {"<0.3.0>", 1},
             {"<0.4.0>", 2},
             {"<0.2.0>", 1}
           ]
  end

  test "a row whose parent is not in the snapshot starts a new root" do
    rows = [row("<0.5.0>", "<0.99.0>"), row("<0.6.0>", :null)]
    assert Enum.map(Processes.tree_rows(rows), & &1["depth"]) == [0, 0]
  end

  test "labels a row by registered name, then class, then pid" do
    assert Processes.label(%{"registeredName" => "sup", "class" => "C", "pid" => "<0.1.0>"}) ==
             "sup"

    assert Processes.label(%{"registeredName" => nil, "class" => "Counter", "pid" => "<0.1.0>"}) ==
             "Counter"

    assert Processes.label(%{"registeredName" => :null, "class" => :null, "pid" => "<0.1.0>"}) ==
             "<0.1.0>"
  end
end
