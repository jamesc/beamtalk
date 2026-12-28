# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Files do
  @moduledoc """
  The compiled Beamtalk code this front carries for the agent (ADR 0169 Decision 2):
  the runtime, the standard library and the pinned `agents` package (`mix.exs`).

  `just liveview-agent-files` puts it into `priv/agent/`, and `just dist-liveview` runs
  that. A front built without it, like the Docker image, runs no agent.
  """

  @type t :: %{runtime: String.t(), stdlib: String.t(), agents: String.t()}

  @apps [runtime: "beamtalk_runtime", stdlib: "beamtalk_stdlib", agents: "agents"]

  @doc "The `ebin` directories, or `{:error, {reason, sentence}}`."
  @spec find(String.t()) :: {:ok, t()} | {:error, {atom(), String.t()}}
  def find(root \\ Application.app_dir(:bt_attach, "priv/agent")) do
    if Enum.all?(@apps, fn {_, app} ->
         File.regular?(Path.join([root, app, "ebin/#{app}.app"]))
       end) do
      {:ok, Map.new(@apps, fn {key, app} -> {key, Path.join([root, app, "ebin"])} end)}
    else
      {:error,
       {:no_files,
        "This IDE was built without the agent. Use a released one, or build it with " <>
          "`just build` and then `just dist-liveview`."}}
    end
  end
end
