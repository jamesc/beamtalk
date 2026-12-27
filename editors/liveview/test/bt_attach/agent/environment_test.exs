# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.EnvironmentTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Environment

  @moduletag skip: match?({:win32, _}, :os.type()) and "Unix paths"

  @env %{
    "HOME" => "/home/u",
    "USER" => "u",
    "PATH" => "/opt/ide/erts-16/bin:/opt/ide/bin:/opt/ide-tools/bin:/usr/bin",
    "RELEASE_ROOT" => "/opt/ide",
    "RELEASE_COOKIE" => "c",
    "SECRET_KEY_BASE" => "s3cret",
    "BT_WORKSPACE_COOKIE_FILE" => "/x/cookie",
    "ROOTDIR" => "/opt/ide",
    "MISE_DATA_DIR" => "/m"
  }

  test "only the listed names reach a tool; every other one is unset" do
    env = Map.new(Environment.for_tools(@env))

    assert %{"HOME" => "/home/u", "USER" => "u", "MISE_DATA_DIR" => "/m"} = env

    for name <- ~w(SECRET_KEY_BASE RELEASE_ROOT RELEASE_COOKIE BT_WORKSPACE_COOKIE_FILE ROOTDIR) do
      assert Map.fetch!(env, name) == nil
    end
  end

  test "the path leaves out the release's own directories and ends with the usual places" do
    assert Environment.path(@env) ==
             "/opt/ide-tools/bin:/usr/bin:/home/u/.beamtalk/bin:/home/u/.cargo/bin:/home/u/.local/bin:" <>
               "/home/u/.local/share/mise/shims:/usr/local/bin:/opt/homebrew/bin"
  end

  test "without a release and a home, PATH stays as it is" do
    assert Environment.path_dirs(%{"PATH" => "/usr/bin"}) ==
             ~w(/usr/bin /usr/local/bin /opt/homebrew/bin)
  end
end
