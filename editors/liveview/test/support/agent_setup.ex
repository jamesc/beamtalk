# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.AgentSetup do
  @moduledoc "What the tests of the agent need from this checkout (BT-7277)."

  import ExUnit.Assertions

  alias BtAttach.Agent.Installation

  @root Path.expand("../../../..", __DIR__)
  @checkout Path.join(@root, "target/debug/beamtalk")

  @doc "This checkout's build when there is one, as in CI; else the installed Beamtalk."
  def find do
    env = System.get_env()

    if File.regular?(@checkout) and env["BEAMTALK_CLI_PATH"] in [nil, ""],
      do: Installation.find(Map.put(env, "BEAMTALK_CLI_PATH", @checkout)),
      else: Installation.find(env)
  end

  @doc """
  For `setup_all`: the files `just dist-liveview` puts into a release, from the build
  the workspace uses, and an end of the runtime after the module.
  """
  def files! do
    python = System.find_executable("python3") || "python"
    recipe = ["-I", "scripts/ci/just_recipes.py", "liveview-agent-files"]
    {out, status} = System.cmd(python, recipe, cd: @root, stderr_to_stdout: true)
    assert status == 0, out

    ExUnit.Callbacks.on_exit(fn ->
      for app <- [:beamtalk_stdlib, :beamtalk_runtime], do: Application.stop(app)
    end)
  end
end
