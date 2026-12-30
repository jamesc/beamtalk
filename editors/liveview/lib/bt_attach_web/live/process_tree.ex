# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.ProcessTree do
  @moduledoc """
  The rows of the workspace's supervision tree (BT-5825, ADR 0092) and of one supervisor's
  children (BT-2634), as they are shown. Pure.
  """

  @doc """
  The tree's rows in display order, each with its `depth` below the root(s).

  A row's parent is the row whose `pid` is its `parentPid`. Rows are listed
  parent first, then its children in the order the workspace sent them, so the
  pane reads as an indented tree. A row whose parent is not in the snapshot (a
  root, or a parent beyond the 500-row cut) starts at depth 0. Pure, so it is
  tested directly.
  """
  def rows(rows) when is_list(rows) do
    rows = rows |> Enum.filter(&is_map/1) |> Enum.map(&present/1)
    pids = MapSet.new(rows, &Map.get(&1, "pid"))

    children =
      Enum.group_by(rows, fn row ->
        parent = Map.get(row, "parentPid")
        if parent in [nil, :null] or not MapSet.member?(pids, parent), do: :root, else: parent
      end)

    walk(Map.get(children, :root, []), children, 0, MapSet.new())
  end

  defp walk(rows, children, depth, seen) do
    Enum.flat_map(rows, fn row ->
      pid = Map.get(row, "pid")

      # A restarting child has no pid: never a parent, so never a cycle.
      if pid != nil and MapSet.member?(seen, pid) do
        []
      else
        seen = MapSet.put(seen, pid)

        [
          Map.put(row, "depth", depth)
          | walk(Map.get(children, pid, []), children, depth + 1, seen)
        ]
      end
    end)
  end

  @doc """
  A row without JSON's `null`, which reaches Elixir as the atom `:null`: it is shown as
  nothing, never as the text "null".
  """
  def present(row) when is_map(row),
    do: Map.new(row, fn {k, v} -> {k, if(v == :null, do: nil, else: v)} end)

  @doc """
  A row's display label: its registered name, else its class, else its pid, else
  "restarting" (a supervised child between restarts has no pid).
  """
  def label(row) do
    Enum.find_value(["registeredName", "class", "pid"], "restarting", fn key ->
      case Map.get(row, key) do
        value when is_binary(value) and value != "" -> value
        _ -> nil
      end
    end)
  end

  @doc "A row's pid cell: the pid, or \"restarting\" when it has none."
  def pid_text(%{"pid" => pid}) when is_binary(pid) and pid != "", do: pid
  def pid_text(_row), do: "restarting"

  @doc """
  The children of a supervisor (`beamtalk_process_navigation:child_handles/1`) as rows of the
  Inspector (BT-2634): kind, pid, and how many children it has itself. One with a live
  `handle` can be opened (ADR 0095). A foreign or restarting one has `:null` and is only listed.
  """
  def child_rows(child_rows) when is_list(child_rows) do
    Enum.map(child_rows, &supervisor_child_row/1)
  end

  defp supervisor_child_row(row) when is_map(row) do
    handle = Map.get(row, "handle", :null)
    drillable = handle != :null and handle != nil

    %{
      name: to_string(Map.get(row, "label", "child")),
      value: supervisor_child_value(row),
      term: if(drillable, do: handle, else: nil),
      drillable: drillable,
      kind: "ref"
    }
  end

  # The value-column text for a supervisor child row: "kind · pid · N
  # children" (child count only for supervisors), or "kind · restarting" for
  # a child caught mid-restart (no pid).
  defp supervisor_child_value(row) do
    kind = to_string(Map.get(row, "kind", "process"))
    pid = supervisor_child_pid_text(Map.get(row, "pid", :null))

    if Map.get(row, "isSupervisor", false) do
      count = Map.get(row, "childCount", 0)
      "#{kind} · #{pid} · #{count} #{children(count)}"
    else
      "#{kind} · #{pid}"
    end
  end

  defp supervisor_child_pid_text(:null), do: "restarting"
  defp supervisor_child_pid_text(nil), do: "restarting"
  defp supervisor_child_pid_text(pid) when is_binary(pid), do: pid
  defp supervisor_child_pid_text(pid), do: to_string(pid)

  @doc "The word for `count` of them."
  def children(1), do: "child"
  def children(_count), do: "children"
end
