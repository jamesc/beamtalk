# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.ProcessTree do
  @moduledoc """
  The children of a supervisor (BT-2634), as they are shown on its page. Pure.
  """

  alias BtAttachWeb.Live.Values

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
  defp supervisor_child_pid_text(pid) when is_binary(pid), do: Values.pid(pid)
  defp supervisor_child_pid_text(pid), do: pid |> to_string() |> Values.pid()

  @doc "The word for `count` of them."
  def children(1), do: "child"
  def children(_count), do: "children"
end
