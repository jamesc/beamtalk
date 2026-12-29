# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.WorkspaceDirectory do
  @moduledoc "A test's own directory of a workspace, for what is kept beside its cookie."

  import ExUnit.Callbacks, only: [on_exit: 1]

  @doc "A workspace that runs on this machine, with its directory below `home`."
  def workspace_directory(home) do
    names = ["BEAMTALK_HOME", "BT_WORKSPACE_NODE", "BT_WORKSPACE_COOKIE_FILE"]
    before = Map.new(names, &{&1, System.get_env(&1)})
    on_exit(fn -> System.put_env(before) end)

    dir = Path.join([home, "workspaces", "abc"])

    System.put_env(%{
      "BEAMTALK_HOME" => home,
      "BT_WORKSPACE_NODE" => "beamtalk_workspace_abc@localhost",
      "BT_WORKSPACE_COOKIE_FILE" => Path.join(dir, "cookie")
    })

    File.mkdir_p!(dir)
    File.write!(Path.join(dir, "metadata.json"), "{}")
    File.write!(Path.join(dir, "cookie"), "cookie of abc")
    dir
  end
end
