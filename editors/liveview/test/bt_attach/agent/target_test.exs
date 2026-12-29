# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.TargetTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Target

  @moduletag :tmp_dir

  test "id and project of the workspace, or a sentence", %{tmp_dir: dir} do
    write = fn id, text ->
      File.mkdir_p!(Path.join(dir, id))
      File.write!(Path.join([dir, id, "metadata.json"]), text)
      File.write!(Path.join([dir, id, "cookie"]), "secret")
    end

    write.("abc", Jason.encode!(%{project_path: dir}))
    write.("gone", Jason.encode!(%{project_path: dir <> "/nowhere"}))
    write.("broken", "{")

    assert Target.find(:beamtalk_workspace_abc@localhost, dir, {:ok, "secret"}) ==
             {:ok, %Target{id: "abc", project: dir}}

    for {node, workspaces} <- [
          {:beamtalk_workspace_gone@localhost, dir},
          {:beamtalk_workspace_broken@localhost, dir},
          {:beamtalk_workspace_missing@localhost, dir},
          {:other@localhost, dir},
          {:beamtalk_workspace_abc@localhost, nil}
        ] do
      assert {:error, {:no_project, sentence}} =
               Target.find(node, workspaces, {:ok, "secret"})

      assert sentence =~ to_string(node)
    end
  end
end
