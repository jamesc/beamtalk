# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.CookieProvisioningTest do
  @moduledoc """
  BT-2422: the dist cookie is an infrastructure secret provisioned to Phoenix —
  it must never reach a browser-facing surface. BT-5730: it is read from a file
  (`BT_WORKSPACE_COOKIE_FILE`), and a `BT_WORKSPACE_COOKIE` value is taken out
  of the OS environment so no process the front starts inherits it.
  """
  use BtAttachWeb.ConnCase, async: false

  setup do
    saved =
      {System.get_env("BT_WORKSPACE_NODE"), System.get_env("BT_WORKSPACE_COOKIE"),
       System.get_env("BT_WORKSPACE_COOKIE_FILE")}

    adopted = BtAttach.Workspace.adopted_cookie()

    on_exit(fn ->
      {node, cookie, cookie_file} = saved
      put_or_delete("BT_WORKSPACE_NODE", node)
      put_or_delete("BT_WORKSPACE_COOKIE", cookie)
      put_or_delete("BT_WORKSPACE_COOKIE_FILE", cookie_file)
      BtAttach.Workspace.restore_adopted_cookie(adopted)
    end)

    System.delete_env("BT_WORKSPACE_COOKIE_FILE")
    BtAttach.Workspace.restore_adopted_cookie(nil)
    :ok
  end

  defp put_or_delete(key, nil), do: System.delete_env(key)
  defp put_or_delete(key, val), do: System.put_env(key, val)

  test "the workspace node name is provisioned from BT_WORKSPACE_NODE" do
    System.put_env("BT_WORKSPACE_NODE", "beamtalk_workspace_demo@localhost")
    assert BtAttach.Workspace.node_name() == :beamtalk_workspace_demo@localhost
  end

  test "the provisioned cookie never appears in a browser-facing surface", %{conn: conn} do
    secret = "super-secret-cookie-#{System.unique_integer([:positive])}"
    System.put_env("BT_WORKSPACE_NODE", "beamtalk_workspace_demo@localhost")
    System.put_env("BT_WORKSPACE_COOKIE", secret)

    # The IDE page (disconnected HTTP render; auth disabled in test) must not
    # carry the cookie. The cookie flows only through BtAttach.Workspace's env →
    # Node.set_cookie for the dist link, never into an assign, page, or URL.
    for path <- [~p"/classic", ~p"/next"],
        do: refute(html_response(get(conn, path), 200) =~ secret)
  end

  describe "BT-5730: the cookie never travels in an inherited environment" do
    test "BT_WORKSPACE_COOKIE_FILE names the file the cookie is read from" do
      path = Path.join(System.tmp_dir!(), "bt5730-cookie-#{System.unique_integer([:positive])}")
      File.write!(path, "file-cookie\n")
      on_exit(fn -> File.rm(path) end)
      System.put_env("BT_WORKSPACE_COOKIE_FILE", path)

      assert BtAttach.Workspace.workspace_cookie() == {:ok, "file-cookie"}
      assert BtAttach.Workspace.cookie_configured?()
    end

    test "an unreadable cookie file is reported, not silently ignored" do
      missing =
        Path.join(System.tmp_dir!(), "bt5730-absent-#{System.unique_integer([:positive])}")

      System.put_env("BT_WORKSPACE_COOKIE_FILE", missing)

      assert {:error, ^missing, :enoent} = BtAttach.Workspace.workspace_cookie()
      refute BtAttach.Workspace.cookie_configured?()
    end

    test "a leading ~ in the path is expanded" do
      home = System.user_home!()
      name = ".bt5730-cookie-#{System.unique_integer([:positive])}"
      File.write!(Path.join(home, name), "tilde-cookie")
      on_exit(fn -> File.rm(Path.join(home, name)) end)
      System.put_env("BT_WORKSPACE_COOKIE_FILE", "~/" <> name)

      assert BtAttach.Workspace.workspace_cookie() == {:ok, "tilde-cookie"}
    end

    test "a BT_WORKSPACE_COOKIE value is used but leaves the OS environment" do
      secret = "env-cookie-#{System.unique_integer([:positive])}"
      System.put_env("BT_WORKSPACE_COOKIE", secret)

      assert BtAttach.Workspace.workspace_cookie() == {:ok, secret}
      assert System.get_env("BT_WORKSPACE_COOKIE") == nil

      # A process the front starts no longer inherits it.
      {out, 0} = System.cmd("env", [])
      refute out =~ secret

      # Still used for later connects.
      assert BtAttach.Workspace.workspace_cookie() == {:ok, secret}
    end
  end
end
