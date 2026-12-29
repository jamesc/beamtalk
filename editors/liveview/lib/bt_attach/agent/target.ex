# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Target do
  @moduledoc """
  The workspace the agent works on: the one this front is attached to.

  `beamtalk-mcp` finds a workspace by its id, and without one by its directory, which
  can belong to another workspace. Both come from the workspace's own files, which
  are on this machine (`BtAttach.BeamtalkHome`): the agent is not offered elsewhere.
  """

  @enforce_keys [:id, :project]
  defstruct @enforce_keys

  @type t :: %__MODULE__{id: String.t(), project: String.t()}

  @doc "The workspace of `node`, or `{:error, {reason, sentence}}`."
  @spec find(node(), String.t() | nil, {:ok, String.t()} | term()) ::
          {:ok, t()} | {:error, {atom(), String.t()}}
  def find(
        node \\ BtAttach.Workspace.node_name(),
        workspaces \\ BtAttach.BeamtalkHome.workspaces_dir(),
        cookie \\ BtAttach.Workspace.workspace_cookie()
      ) do
    with {:ok, id, dir} <- BtAttach.BeamtalkHome.dir_of(node, workspaces, cookie),
         {:ok, json} <- File.read(Path.join(dir, "metadata.json")),
         {:ok, %{"project_path" => project}} when is_binary(project) <- Jason.decode(json),
         true <- File.dir?(project) do
      {:ok, %__MODULE__{id: id, project: project}}
    else
      _ ->
        {:error,
         {:no_project,
          "The agent can't find the project of this workspace (#{node}) on this machine. " <>
            "It works only beside a workspace that runs here, in a project directory."}}
    end
  end
end
