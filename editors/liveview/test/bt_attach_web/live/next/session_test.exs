# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.SessionTest do
  @moduledoc """
  The session of the workspace that a tab with `/next` holds: how it is taken up again,
  what is said when there is none, and whose name it carries (BT-3306, BT-5081, BT-5805).

  Whether a session still lives is asked on the workspace's node, so `BT_WORKSPACE_NODE`
  is this node here, or one that isn't there.
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias BtAttach.SessionRegistry
  alias BtAttachWeb.SessionProbe
  alias BtAttachWeb.StubWorkspaceClient, as: Stub

  defmodule NoSession do
    use BtAttachWeb.StubClientOverrides
    def start_session(_id, _meta), do: {:error, {:unreachable, :nodedown}}
  end

  defmodule TooMany do
    use BtAttachWeb.StubClientOverrides

    def start_session(_id, _meta),
      do:
        {:error,
         {:beamtalk_error, :session_limit, :REPL, :undefined,
          {:beamtalk_string, "Too many sessions"}, {:beamtalk_string, "Close an idle tab"}, %{}}}
  end

  # The session ended between the question whether it lives and attaching to it.
  defmodule Gone do
    use BtAttachWeb.StubClientOverrides
    def start_session(id, meta), do: SessionProbe.record(id, meta)
    def attach_session(_session, _client), do: {:error, :gone}
  end

  defmodule NoTranscript do
    use BtAttachWeb.StubClientOverrides
    def start_session(id, meta), do: SessionProbe.record(id, meta)
    def subscribe_transcript(_pid), do: {:badrpc, :nodedown}
  end

  defmodule NoNews do
    use BtAttachWeb.StubClientOverrides
    def start_session(id, meta), do: SessionProbe.record(id, meta)
    def subscribe_classes(_pid), do: {:badrpc, :nodedown}
    def subscribe_reload_check(_pid), do: {:badrpc, :nodedown}
    def reload_findings, do: {:error, :nodedown}
  end

  defmodule Attaching do
    use BtAttachWeb.StubClientOverrides
    def start_session(id, meta), do: SessionProbe.record(id, meta)

    def attach_session(session, client) do
      send(Application.fetch_env!(:bt_attach, :session_test), {:attached, session, client})
      :ok
    end
  end

  setup do
    {:ok, _} = SessionProbe.start_link()
    {:ok, _} = Stub.start_state()
    client(SessionProbe.Client)
    Application.put_env(:bt_attach, :session_test, self())

    on_exit(fn ->
      for key <- [:workspace_client, :session_test], do: Application.delete_env(:bt_attach, key)
      Stub.stop_state(2_000)
    end)
  end

  defp client(module), do: Application.put_env(:bt_attach, :workspace_client, module)

  defp workspace_node(name) do
    before = System.get_env("BT_WORKSPACE_NODE")
    System.put_env("BT_WORKSPACE_NODE", to_string(name))

    on_exit(fn ->
      if before,
        do: System.put_env("BT_WORKSPACE_NODE", before),
        else: System.delete_env("BT_WORKSPACE_NODE")
    end)
  end

  defp open(token), do: open(build_conn(), %{"workspace_token" => token})

  defp open(conn, params) do
    {:ok, view, _html} = conn |> put_connect_params(params) |> live("/next")
    view
  end

  defp token, do: "tab-#{System.unique_integer([:positive])}"
  defp attached?(view), do: not has_element?(view, ".banner")
  defp banner(view), do: view |> element(".banner") |> render()

  defp close(view) do
    Process.flag(:trap_exit, true)
    ref = Process.monitor(view.pid)
    GenServer.stop(view.pid, :shutdown)
    assert_receive {:DOWN, ^ref, :process, _pid, _reason}, 2_000
  end

  describe "the tab's token" do
    test "keeps the session, so that the same tab finds it again" do
      workspace_node(node())
      token = token()
      assert attached?(open(token))
      assert [%{session_id: id, pid: pid}] = SessionProbe.sessions()

      assert attached?(open(token))
      assert [%{session_id: ^id}] = SessionProbe.sessions()
      assert {:resumed, ^id, ^pid} = SessionRegistry.checkout(token, "liveview")
    end

    test "is no token unless it is text: each page has a session of its own" do
      for odd <- [42, %{"a" => 1}, nil],
          do: assert(attached?(open(build_conn(), %{"workspace_token" => odd})))

      ids = for %{session_id: id} <- SessionProbe.sessions(), do: id
      assert length(Enum.uniq(ids)) == 3
    end

    test "of a session that isn't there any more gets a new one" do
      workspace_node(:beamtalk_workspace_gone@localhost)
      token = token()
      open(token)
      assert attached?(open(token))
      assert [%{session_id: first}, %{session_id: second}] = SessionProbe.sessions()
      assert first != second
      assert {:resumed, ^second, _pid} = SessionRegistry.checkout(token, "liveview")
    end

    test "of a session that ends just then gets a new one" do
      workspace_node(node())
      client(Gone)
      token = token()
      open(token)
      assert attached?(open(token))
      assert [%{session_id: first}, %{session_id: second}] = SessionProbe.sessions()
      assert first != second
      assert {:resumed, ^second, _pid} = SessionRegistry.checkout(token, "liveview")
    end

    test "keeps the session for a while after the page has gone, and no news of it" do
      token = token()
      view = open(token)
      assert [%{session_id: id, pid: pid}] = SessionProbe.sessions()
      close(view)
      assert {:unsubscribe_all, view.pid} in Stub.calls()
      assert {:resumed, ^id, ^pid} = SessionRegistry.checkout(token, "liveview")
    end
  end

  describe "without a session" do
    test "the reason is said in words", %{conn: conn} do
      client(NoSession)
      view = open(conn, %{})
      assert banner(view) =~ "session start failed: The workspace is not reachable"
      refute render(view) =~ "nodedown"
    end

    test "the workspace's own reason is said with its hint", %{conn: conn} do
      client(TooMany)
      view = open(conn, %{})
      assert banner(view) =~ "Too many sessions\nHint: Close an idle tab"
      refute render(view) =~ "beamtalk_error"
    end

    test "a refused subscription ends the session that was begun", %{conn: conn} do
      client(NoTranscript)
      view = open(conn, %{})
      assert banner(view) =~ "The workspace is not reachable"
      refute render(view) =~ "badrpc"
      assert [%{}] = SessionProbe.sessions()

      # With a token it is also not kept for the next time.
      token = token()
      refute attached?(open(token))
      assert SessionRegistry.checkout(token, "liveview") == :miss
    end

    test "missed news about classes and callers does not matter", %{conn: conn} do
      client(NoNews)
      assert attached?(open(conn, %{}))
    end
  end

  test "the page itself is attached, so that the workspace notices when it dies", %{conn: conn} do
    client(Attaching)
    view = open(conn, %{})
    assert [%{pid: session}] = SessionProbe.sessions()
    page = view.pid
    assert_receive {:attached, ^session, ^page}

    # Also to the session after a lost one.
    Process.exit(session, :kill)
    wait_for_banner(view)
    view |> element(".banner button", "Connect again") |> render_click()
    assert [_, %{pid: second}] = SessionProbe.sessions()
    assert_receive {:attached, ^second, ^page}
    Process.exit(second, :kill)
    wait_for_banner(view)
  end

  describe "the session says" do
    # Without sign-in, whatever the cookie holds is the person as it is.
    defp signed_in(conn, user) do
      Plug.Test.init_test_session(conn, %{
        "bt_user" => user,
        "bt_logged_in_at" => System.system_time(:second),
        "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
      })
    end

    for {user, name} <- [
          {"alice", "alice"},
          {Macro.escape(%{username: "bob"}), "bob"},
          {Macro.escape(%{id: 42}), "42"}
        ] do
      test "who is there: #{name}", %{conn: conn} do
        conn |> signed_in(unquote(user)) |> open(%{})

        assert [%{meta: %{user: unquote(name), kind: "liveview"} = meta}] =
                 SessionProbe.sessions()

        assert meta.node == node()
      end
    end

    test "nobody, and an author without a name, when there is no sign-in", %{conn: conn} do
      open(conn, %{})
      assert [%{meta: %{author: "liveview"} = meta}] = SessionProbe.sessions()
      refute Map.has_key?(meta, :user)
    end

    test "the person signed in as the author of what they change", %{conn: conn} do
      Application.put_env(:bt_attach, :oidc, %{
        issuer: "https://idp",
        client_id: "id",
        redirect_uri: "https://ide/callback",
        groups_claim: "groups",
        client_secret: "x",
        roles: %{"owner" => ["owners"]}
      })

      Application.put_env(:bt_attach, :session_ttl_secs, 3600)

      on_exit(fn ->
        for key <- [:oidc, :session_ttl_secs], do: Application.delete_env(:bt_attach, key)
      end)

      user = %{
        "sub" => "u-1",
        "email" => "alice@example.com",
        "email_verified" => true,
        "groups" => ["owners"]
      }

      assert attached?(conn |> signed_in(user) |> open(%{}))
      assert [%{meta: %{author: "liveview:alice@example.com"}}] = SessionProbe.sessions()
      assert BtAttach.AuditAuthor.for_user(user) == "liveview:alice@example.com"
    end
  end

  # The end of a killed process is reported some time after `Process.exit/2` returns.
  defp wait_for_banner(view, tries \\ 100) do
    cond do
      has_element?(view, ".banner button", "Connect again") -> :ok
      tries == 0 -> flunk("the page never said the session went away")
      true -> Process.sleep(10) && wait_for_banner(view, tries - 1)
    end
  end
end
