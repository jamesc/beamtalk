# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Dock.Processes do
  @moduledoc """
  The Dock's Processes pane (BT-5825, ADR 0092): a read-only snapshot of the
  workspace's supervision tree and the connected cluster nodes.

  The tree comes from the `processes` facade op (the `process-tree` operation,
  runtime plumbing filtered; an Observer read) or, for an Owner who asks for
  it, `processes_system` (the whole node, `process-tree-system`). The node list
  is the `nodes` op. These are the same rows MCP's `supervision_tree` and
  `nodes` tools show. Both reads run off the LiveView process in one
  `start_async(:processes_load, …)`, as the Git pane's load does, so a slow
  walk never blocks the socket. `BtAttachWeb.Live.Dock` routes the pane's
  events and the async result here.
  """

  use BtAttachWeb, :html

  import Phoenix.LiveView, only: [cancel_async: 3, start_async: 3]

  require Logger

  alias BtAttach.Facade
  alias BtAttach.Rbac
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.ProcessTree
  alias BtAttachWeb.Live.RequestContext

  @scopes ~w(default system)

  @doc "The pane's initial assigns: nothing loaded, the default scope."
  def initial_assigns do
    [
      process_scope: "default",
      process_rows: [],
      process_truncated: false,
      process_nodes: [],
      process_nodes_error: nil,
      processes_error: nil,
      processes_loading: false
    ]
  end

  @doc """
  Reload the tree for `scope` (default: the pane's current one) and the node
  list, off the LiveView process. An unknown scope reloads the current one.
  """
  def load(socket, scope \\ nil) do
    scope = scope_for(socket.assigns[:role], scope, socket.assigns[:process_scope])
    ctx = RequestContext.build(socket)

    socket
    |> assign(process_scope: scope, processes_loading: true, processes_error: nil)
    |> cancel_async(:processes_load, :cancelled)
    |> start_async(:processes_load, fn ->
      # Runs in a Task: only the captured `ctx`, never `socket`.
      {read_tree(scope, ctx), Facade.dispatch(:nodes, %{}, ctx)}
    end)
  end

  @doc """
  The scope to load: `requested` when it is known and `role` may read it, else
  `current` (or `"default"`). Only an Owner (`:change`) may read `"system"`;
  the facade refuses it for anyone else too, but this keeps an Observer from
  being left on a scope every refresh would refuse.
  """
  def scope_for(role, requested, current) do
    current = if current in @scopes, do: current, else: "default"

    cond do
      requested not in @scopes -> current
      requested == "system" and :change not in Rbac.grants(role) -> current
      true -> requested
    end
  end

  # Each scope is its own facade op, dispatched by name.
  defp read_tree("system", ctx), do: Facade.dispatch(:processes_system, %{}, ctx)
  defp read_tree(_default, ctx), do: Facade.dispatch(:processes, %{}, ctx)

  @doc "Fold a finished `:processes_load` into the pane."
  def handle_async({:ok, {tree, nodes}}, socket) do
    {:noreply,
     socket |> apply_tree(tree) |> apply_nodes(nodes) |> assign(processes_loading: false)}
  end

  def handle_async({:exit, :cancelled}, socket), do: {:noreply, socket}

  def handle_async({:exit, reason}, socket) do
    Logger.error("processes pane load crashed: #{inspect(reason)}",
      domain: [:beamtalk, :liveview]
    )

    {:noreply,
     assign(socket,
       process_rows: [],
       process_truncated: false,
       process_nodes: [],
       process_nodes_error: nil,
       processes_loading: false,
       processes_error: "Couldn't load the process tree — the load failed unexpectedly."
     )}
  end

  defp apply_tree(socket, {:ok, rows, truncated}) when is_list(rows),
    do: assign(socket, process_rows: ProcessTree.rows(rows), process_truncated: truncated == true)

  defp apply_tree(socket, {:error, reason}),
    do:
      assign(socket,
        process_rows: [],
        process_truncated: false,
        processes_error: FacadeError.render(reason)
      )

  defp apply_tree(socket, other), do: apply_tree(socket, {:error, {:unexpected_reply, other}})

  # A failed node read keeps the tree (the node list is secondary) and says it
  # failed, rather than claiming no node is connected.
  defp apply_nodes(socket, {:ok, rows}) when is_list(rows),
    do:
      assign(socket,
        process_nodes: Enum.map(rows, &ProcessTree.present/1),
        process_nodes_error: nil
      )

  defp apply_nodes(socket, {:error, reason}),
    do: assign(socket, process_nodes: [], process_nodes_error: FacadeError.render(reason))

  defp apply_nodes(socket, other), do: apply_nodes(socket, {:error, {:unexpected_reply, other}})
end
