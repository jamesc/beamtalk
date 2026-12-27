# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ReleaseModeTest do
  @moduledoc """
  `rel/env.sh.eex` chooses interactive mode when an agent is asked for. It reads
  the same settings as `BtAttach.IdeConfig.agent/1`, in shell: these hold the two
  together. CI's release-smoke job checks the built release.
  """
  use ExUnit.Case, async: true

  alias BtAttach.BeamtalkHome

  @moduletag :tmp_dir
  @moduletag skip: match?({:win32, _}, :os.type()) and "env.sh is a POSIX sh script"

  @env_sh Path.expand("../../../rel/env.sh.eex", __DIR__)
  @homes Path.expand(
           "../../../../../runtime/apps/beamtalk_runtime/test/fixtures/beamtalk_root_dir_conformance.json",
           __DIR__
         )
  @clean for name <- ~w(HOME USERPROFILE BEAMTALK_HOME BT_IDE_CONFIG BT_IDE_AGENT RELEASE_MODE
                        RELEASE_DISTRIBUTION),
             do: {name, nil}

  defp mode(env) do
    {out, 0} =
      System.cmd("sh", ["-eu", "-c", ". '#{@env_sh}'; echo \"${RELEASE_MODE:-default}\""],
        env: @clean ++ Enum.map(env, fn {k, v} -> {to_string(k), v} end)
      )

    String.trim(out)
  end

  test "the setting is found in every place the front reads ide.toml from", %{tmp_dir: dir} do
    for %{"env" => env, "root" => root, "name" => name} when is_binary(root) <-
          @homes |> File.read!() |> :json.decode() do
      env = Map.new(env, fn {k, v} -> {k, String.replace(v, "/fx", dir)} end)
      root = BeamtalkHome.root_dir(env, fn -> nil end)
      File.mkdir_p!(root)
      assert {name, mode(env)} == {name, "default"}

      File.write!(Path.join(root, "ide.toml"), ~s([agent]\nprovider = "claude"\n))
      assert {name, mode(env)} == {name, "interactive"}
      File.rm!(Path.join(root, "ide.toml"))
    end
  end

  test "BT_IDE_AGENT wins over the file, and a chosen RELEASE_MODE over both", %{tmp_dir: dir} do
    toml = Path.join(dir, "own.toml")
    File.write!(toml, ~s([oidc]\nissuer = "[agent]"\n))
    assert mode(BT_IDE_CONFIG: toml) == "default"

    File.write!(toml, "# mine\n  [ agent ] # yes\n")
    assert mode(BT_IDE_CONFIG: toml) == "interactive"
    assert mode(BT_IDE_CONFIG: toml, BT_IDE_AGENT: "off") == "default"
    assert mode(BT_IDE_CONFIG: toml, RELEASE_MODE: "embedded") == "embedded"
    assert mode(BT_IDE_AGENT: "claude") == "interactive"
  end
end
