# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.WorkspaceChangelogPushTest do
  @moduledoc """
  The Changes pane shows an entry that is written after the class was announced (BT-6951).

  The workspace announces `ClassLoaded` before it writes the edit's ChangeLog entry, and
  `ChangeLogChanged` afterwards. Runs against `StubWorkspaceClient`, in the bare `mix test`
  lane.
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias BtAttachWeb.StubWorkspaceClient

  setup do
    Application.put_env(:bt_attach, :workspace_client, StubWorkspaceClient)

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
      StubWorkspaceClient.stop_state(2_000)
    end)

    {:ok, _} = StubWorkspaceClient.start_state()

    :ok
  end

  defp owner_conn(conn) do
    Plug.Test.init_test_session(conn, %{
      "bt_user" => %{"sub" => "alice", "groups" => ["beamtalk-owners"]},
      "bt_logged_in_at" => System.system_time(:second),
      "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
    })
  end

  defp announce(view, class, fields) do
    event = Map.put(fields, :"$beamtalk_class", class)
    send(view.pid, {:beamtalk_announcement, make_ref(), class, :repl_push_subscription, event})
  end

  test "an entry written after the refresh for ClassLoaded appears once it is written",
       %{conn: conn} do
    {:ok, view, _html} = live(owner_conn(conn), "/old-screens")
    render_async(view)
    render_hook(view, "dock_tab", %{"tab" => "changes"})

    # The refresh that `ClassLoaded` schedules, here without its delay.
    announce(view, :ClassLoaded, %{className: :Counter})
    send(view.pid, :do_source_refresh)
    refute has_element?(view, ~s(button[phx-click="revert"][phx-value-class="Counter"]))

    StubWorkspaceClient.seed_change_row(%{
      class: "Counter",
      selector: "increment",
      kind: "remove-method",
      side: "instance",
      intent: "durable",
      flushable: true,
      flushed: false,
      author_kind: "human",
      diff: nil
    })

    announce(view, :ChangeLogChanged, %{})
    assert has_element?(view, ~s(button[phx-click="revert"][phx-value-class="Counter"]))
  end

  test "announcements that wait together are answered by one read", %{conn: conn} do
    {:ok, view, _html} = live(owner_conn(conn), "/old-screens")
    render_async(view)
    StubWorkspaceClient.clear_calls()

    :ok = :sys.suspend(view.pid)
    for _ <- 1..20, do: announce(view, :ChangeLogChanged, %{})
    :ok = :sys.resume(view.pid)
    render(view)

    assert Enum.count(StubWorkspaceClient.calls(), &(elem(&1, 0) == :change_history)) == 1
  end
end
