# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.WorkspaceNativePaneTest do
  @moduledoc """
  Integration test for the System Browser native backing-source pane (BT-2578):
  opening a `native:` class's definition (ADR 0056) badges its backing Erlang
  gen_server module and, on toggle, shows that module's `.erl` read-only — since
  the real logic lives in `handle_call` clauses, not the `self delegate` facade
  methods. A backing module shipped without source degrades to a clear empty
  state, and ordinary classes show no badge.

  Drives the LiveView against the fully-stubbed workspace client
  (`BtAttachWeb.StubWorkspaceClient`), whose `browse_class_definition` /
  `browse_native_source` carry the native fields the real ops added. No
  `:workspace` tag, so this runs in the bare `mix test` lane.
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  setup do
    Application.put_env(:bt_attach, :workspace_client, BtAttachWeb.StubWorkspaceClient)

    Application.put_env(:bt_attach, :oidc, %{
      issuer: "https://idp",
      client_id: "id",
      redirect_uri: "https://ide/callback",
      groups_claim: "groups",
      client_secret: "x",
      roles: %{"owner" => ["beamtalk-owners"], "observer" => ["beamtalk-observers"]}
    })

    Application.put_env(:bt_attach, :session_ttl_secs, 3600)

    on_exit(fn ->
      Application.delete_env(:bt_attach, :workspace_client)
      Application.delete_env(:bt_attach, :oidc)
      Application.delete_env(:bt_attach, :session_ttl_secs)
      BtAttachWeb.StubWorkspaceClient.stop_state(2_000)
    end)

    {:ok, _} = BtAttachWeb.StubWorkspaceClient.start_state()

    :ok
  end

  defp owner_conn(conn) do
    Plug.Test.init_test_session(conn, %{
      "bt_user" => %{"sub" => "alice", "groups" => ["beamtalk-owners"]},
      "bt_logged_in_at" => System.system_time(:second),
      "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
    })
  end

  defp observer_conn(conn) do
    Plug.Test.init_test_session(conn, %{
      "bt_user" => %{"sub" => "bob", "groups" => ["beamtalk-observers"]},
      "bt_logged_in_at" => System.system_time(:second),
      "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
    })
  end

  describe "native backing-source pane (BT-2578)" do
    test "navigating the tree to a native: class reaches its read-only Erlang pane",
         %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # BT-3315: await the mount-time class-tree load before selecting a row —
      # otherwise this races start_async(:mount_load, …) under scheduler load.
      render_async(view, 2_000)

      # Real user flow through the System Browser DOM: pick the native: class in
      # the tree, open its "class definition" entry, then toggle the Erlang pane —
      # no synthetic events.
      view
      |> element(~s([phx-click="browser_select_class"][phx-value-class="Subprocess"]))
      |> render_click()

      html =
        view
        |> element(~s(.sb-classdef [phx-click="browser_open_definition"]))
        |> render_click()

      assert html =~ "Erlang backend"
      assert html =~ "beamtalk_subprocess"

      html =
        view
        |> element(~s(button[phx-click="browser_open_native"]))
        |> render_click()

      assert html =~ ~s(class="native-pre")
      assert html =~ "handle_call({readLine"
    end

    test "a native: class badges its backing module and toggles its source", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # Open Subprocess's class definition — the stub marks it native:, backed by
      # beamtalk_subprocess.
      html = render_click(view, "browser_open_definition", %{"class" => "Subprocess"})

      # The "Erlang backend" badge names the gen_server module, with a toggle.
      assert html =~ "Erlang backend"
      assert html =~ "beamtalk_subprocess"
      assert html =~ "View Erlang source"
      # The source is lazily fetched — hidden until the toggle is clicked.
      refute html =~ ~s(class="native-pre")

      # Toggling reveals the read-only source, its origin badge, and the
      # best-effort handle_call clause map.
      html = render_click(view, "browser_open_native", %{"class" => "Subprocess"})

      assert html =~ ~s(class="native-pre")
      assert html =~ "read-only"
      assert html =~ "stdlib"
      assert html =~ "handle_call({readLine"
      assert html =~ ~s(class="native-clauses")
      # The toggle now offers to collapse the pane.
      assert html =~ "Hide Erlang source"

      # Toggling again collapses it.
      html = render_click(view, "browser_open_native", %{"class" => "Subprocess"})
      refute html =~ ~s(class="native-pre")
    end

    test "BT-2659: the native class def links to its backing module's full source tab",
         %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      html = render_click(view, "browser_open_definition", %{"class" => "Subprocess"})

      # The class-def tab carries a direct "Open native source →" affordance that
      # targets the backing Erlang module (distinct from the inline BT-2578 pane).
      assert html =~ "Open native source →"
      assert html =~ ~s(phx-click="browser_open_native_module")
      assert html =~ ~s(phx-value-module="beamtalk_subprocess")

      # Clicking it opens the backing module's full `.erl` as a read-only editor tab
      # (reusing open_native_module_tab/2), alongside the still-open class def tab.
      html =
        render_click(view, "browser_open_native_module", %{"module" => "beamtalk_subprocess"})

      assert html =~ "beamtalk_subprocess.erl"
      assert html =~ ~s(class="native-pre")
      assert html =~ "handle_call({spawn"
      assert html =~ "read-only"
      # The class def tab is still present (the link adds a tab; it doesn't replace).
      assert html =~ "Subprocess ▸ def"
    end

    test "a backing module without shipped source shows a clear empty state", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      render_click(view, "browser_open_definition", %{"class" => "Headless"})
      html = render_click(view, "browser_open_native", %{"class" => "Headless"})

      # No source content → the honest "not available" empty state, not an error
      # and not an empty pane.
      assert html =~ "Erlang source not available"
      refute html =~ ~s(class="native-pre")
    end

    test "an ordinary class shows no Erlang-backend badge", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # Counter is not native: — opening its definition surfaces the doc block but
      # no native pane.
      html = render_click(view, "browser_open_definition", %{"class" => "Counter"})

      refute html =~ "Erlang backend"
      refute html =~ "View Erlang source"
    end

    test "a self delegate method jumps to its highlighted handle_call clause", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # Open a `self delegate` method on the native: class — the stub marks
      # Subprocess methods as native delegates.
      html =
        render_click(view, "browser_select_method", %{
          "class" => "Subprocess",
          "side" => "instance",
          "selector" => "readLine"
        })

      # The method tab offers the jump to its Erlang implementation.
      assert html =~ "Native delegate"
      assert html =~ "→ Erlang source"

      # Jumping opens the class-definition tab's native pane with readLine's
      # handle_call clause resolved and highlighted.
      html =
        render_click(view, "browser_jump_native", %{
          "class" => "Subprocess",
          "selector" => "readLine"
        })

      assert html =~ "Erlang backend"
      assert html =~ ~s(class="native-pre")
      assert html =~ "native-clause-active"
      assert html =~ ~s(aria-current="true")
    end

    test "a delegate with no matching clause explains where it completes", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # writeLine has no clause in the stub's clause map → the pane says so rather
      # than highlighting nothing.
      render_click(view, "browser_select_method", %{
        "class" => "Subprocess",
        "side" => "instance",
        "selector" => "writeLine:"
      })

      html =
        render_click(view, "browser_jump_native", %{
          "class" => "Subprocess",
          "selector" => "writeLine:"
        })

      assert html =~ "No direct"
      assert html =~ "handle_info"
      refute html =~ "native-clause-active"
    end

    test "a class method's delegate names the function it runs", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      html =
        render_click(view, "browser_jump_native", %{
          "class" => "Subprocess",
          "side" => "class",
          "selector" => "run:"
        })

      assert html =~ "run/1"
      refute html =~ "No direct"
    end

    test "an observer sees the read-only native pane", %{conn: conn} do
      {:ok, view, _html} = live(observer_conn(conn), "/old-screens")

      # The pane rides the `:read`-capability browse-native-source op, so it
      # renders for an observer even though the editable source form does not.
      render_click(view, "browser_open_definition", %{"class" => "Subprocess"})
      html = render_click(view, "browser_open_native", %{"class" => "Subprocess"})

      assert html =~ "Erlang backend"
      assert html =~ ~s(class="native-pre")
      assert html =~ "handle_call({readLine"
    end
  end
end
