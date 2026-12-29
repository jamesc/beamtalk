# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.WorkspaceSessionLifecycleTest do
  @moduledoc """
  BT-5081: the LiveView attaches its session to its own pid on the workspace
  side (so the workspace's idle reaping covers a front that dies without
  cleanup), and notices when the session it is bound to goes away (a workspace
  restart, or a distribution loss) instead of keeping a dead `session_pid`.
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias BtAttachWeb.SessionProbe
  alias BtAttachWeb.StubWorkspaceClient

  defmodule AttachClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def start_session(session_id, meta), do: SessionProbe.record(session_id, meta)

    def attach_session(session_pid, client_pid) do
      send(
        Application.fetch_env!(:bt_attach, :lifecycle_test_pid),
        {:attached, session_pid, client_pid}
      )

      :ok
    end
  end

  # A test run that holds until it is stopped, and a `cancel_tests` that
  # reports itself (BT-5827).
  defmodule RunningTestsClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def start_session(session_id, meta), do: SessionProbe.record(session_id, meta)

    def run_tests(_class, run) do
      send(Application.fetch_env!(:bt_attach, :lifecycle_test_pid), {:run_tests, run})

      receive do
        :release -> {:ok, %{}}
      after
        5_000 -> {:ok, %{}}
      end
    end

    def cancel_tests(run) do
      send(Application.fetch_env!(:bt_attach, :lifecycle_test_pid), {:cancel_tests, run})
      {:ok, 1}
    end
  end

  defmodule DownClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def connect, do: {:error, {:connect_failed, :ws@down, false}}
  end

  setup do
    {:ok, _} = SessionProbe.start_link()
    {:ok, _} = StubWorkspaceClient.start_state()
    Application.put_env(:bt_attach, :workspace_client, AttachClient)
    Application.put_env(:bt_attach, :lifecycle_test_pid, self())

    on_exit(fn ->
      Application.delete_env(:bt_attach, :workspace_client)
      Application.delete_env(:bt_attach, :lifecycle_test_pid)
      StubWorkspaceClient.stop_state(2_000)
    end)

    :ok
  end

  # Killing a process is asynchronous: the LiveView's monitor `DOWN` arrives some
  # moments after `Process.exit/2` returns, so poll the rendered view for the
  # banner rather than assuming it is already there.
  defp wait_for_banner(view, retries \\ 100) do
    html = render(view)

    cond do
      html =~ ~s(id="workspace-lost") ->
        html

      retries == 0 ->
        flunk("the workspace-lost banner never appeared")

      true ->
        # sleep: waiting for the monitor DOWN to be delivered to the LiveView
        Process.sleep(10)
        wait_for_banner(view, retries - 1)
    end
  end

  defp mount_cockpit(conn) do
    {:ok, view, _html} = live(conn, "/old-screens")
    render_async(view, 5_000)
    view
  end

  describe "the session's ChangeLog author (BT-5805)" do
    test "with no signed-in user, the session records the anonymous liveview author",
         %{conn: conn} do
      _view = mount_cockpit(conn)
      assert [%{meta: %{author: "liveview"}}] = SessionProbe.sessions()
    end

    test "a signed-in user's session records that user, as a save does", %{conn: conn} do
      Application.put_env(:bt_attach, :oidc, %{
        issuer: "https://idp",
        client_id: "id",
        redirect_uri: "https://ide/callback",
        groups_claim: "groups",
        client_secret: "x",
        roles: %{"owner" => ["beamtalk-owners"]}
      })

      Application.put_env(:bt_attach, :session_ttl_secs, 3600)

      on_exit(fn ->
        Application.delete_env(:bt_attach, :oidc)
        Application.delete_env(:bt_attach, :session_ttl_secs)
      end)

      user = %{
        "sub" => "u-1",
        "email" => "alice@example.com",
        "email_verified" => true,
        "groups" => ["beamtalk-owners"]
      }

      conn =
        Plug.Test.init_test_session(conn, %{
          "bt_user" => user,
          "bt_logged_in_at" => System.system_time(:second),
          "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
        })

      _view = mount_cockpit(conn)

      assert [%{meta: %{author: author}}] = SessionProbe.sessions()
      assert author == "liveview:alice@example.com"
      assert author == BtAttach.AuditAuthor.for_user(user)
    end
  end

  test "the LiveView attaches its own pid to the session on the workspace", %{conn: conn} do
    view = mount_cockpit(conn)

    [%{pid: session_pid}] = SessionProbe.sessions()
    assert_receive {:attached, ^session_pid, client_pid}, 1_000
    assert client_pid == view.pid
  end

  test "a session that goes away shows a workspace-lost banner and the tab stays usable",
       %{conn: conn} do
    view = mount_cockpit(conn)
    refute render(view) =~ ~s(id="workspace-lost")

    [%{pid: session_pid}] = SessionProbe.sessions()
    Process.exit(session_pid, :kill)

    html = wait_for_banner(view)
    assert html =~ "Reconnect"
    # The cockpit is still rendered and answering events.
    assert html =~ "bt-cockpit"
    assert render_click(view, "toggle_browser", %{}) =~ "bt-cockpit"
  end

  test "Reconnect starts a fresh session, re-attaches and clears the banner", %{conn: conn} do
    view = mount_cockpit(conn)
    [%{pid: first}] = SessionProbe.sessions()
    assert_receive {:attached, ^first, _}, 1_000

    Process.exit(first, :kill)
    wait_for_banner(view)

    html = view |> element("#workspace-reconnect") |> render_click()
    refute html =~ ~s(id="workspace-lost")

    assert [_, %{pid: second}] = SessionProbe.sessions()
    assert second != first
    assert_receive {:attached, ^second, client_pid}, 1_000
    assert client_pid == view.pid

    # And the new session is monitored too: losing it shows the banner again.
    Process.exit(second, :kill)
    wait_for_banner(view)
  end

  # BT-5827: Reconnect re-binds the session; a test run still going on the
  # workspace must be stopped then, not forgotten with its id.
  test "Reconnect stops the test run still going", %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, RunningTestsClient)
    view = mount_cockpit(conn)

    render_click(view, "run_tests", %{})
    assert_receive {:run_tests, run}, 1_000

    [%{pid: session}] = SessionProbe.sessions()
    Process.exit(session, :kill)
    wait_for_banner(view)
    view |> element("#workspace-reconnect") |> render_click()

    assert_receive {:cancel_tests, ^run}, 1_000
  end

  test "evals are refused while the workspace is lost, and work again after Reconnect", %{
    conn: conn
  } do
    view = mount_cockpit(conn)
    [%{pid: session_pid}] = SessionProbe.sessions()
    Process.exit(session_pid, :kill)
    wait_for_banner(view)

    html = submit_and_settle(view, "#eval-form", %{expr: "1 + 1"})
    assert html =~ "connection was lost"

    view |> element("#workspace-reconnect") |> render_click()
    html = submit_and_settle(view, "#eval-form", %{expr: "1 + 1"})
    refute html =~ "connection was lost"
  end

  test "a failed Reconnect keeps the banner and the button so the user can retry", %{conn: conn} do
    view = mount_cockpit(conn)
    [%{pid: session_pid}] = SessionProbe.sessions()
    Process.exit(session_pid, :kill)
    wait_for_banner(view)

    # The workspace is still down: connecting fails.
    Application.put_env(:bt_attach, :workspace_client, DownClient)
    html = view |> element("#workspace-reconnect") |> render_click()

    assert html =~ ~s(id="workspace-lost")
    assert html =~ ~s(id="workspace-reconnect")
    assert html =~ "workspace-reconnect-error"
    assert html =~ "attach failed"

    # And it recovers once the workspace is back.
    Application.put_env(:bt_attach, :workspace_client, AttachClient)
    html = view |> element("#workspace-reconnect") |> render_click()
    refute html =~ ~s(id="workspace-lost")
  end
end
