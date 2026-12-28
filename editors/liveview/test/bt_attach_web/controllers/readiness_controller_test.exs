# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.ReadinessControllerTest do
  @moduledoc """
  `GET /readiness` request/response coverage (ADR 0097 Implementation §1c) —
  the desktop-attach broker's pre-window health probe.

  Drives the endpoint against small fake workspace clients (the same
  `Application.put_env(:bt_attach, :workspace_client, ...)` injection point
  `workspace_live_test.exs` uses via `BtAttachWeb.StubWorkspaceClient`) rather
  than a real workspace, so each of the four outcomes — reachable, and the
  three failure-taxonomy reasons — is deterministic and doesn't need real
  distribution/epmd/a live workspace.
  """
  use BtAttachWeb.ConnCase, async: false

  defmodule ReachableClient do
    @moduledoc false
    def readiness do
      {:ok,
       %{
         runtime_version: "1.2.3",
         protocol_version: "2.0",
         otp_release: "26",
         erts_version: "14.0"
       }}
    end
  end

  defmodule EpmdAbsentClient do
    @moduledoc false
    def readiness, do: {:error, :epmd_absent}
  end

  defmodule BadCookieClient do
    @moduledoc false
    def readiness, do: {:error, :bad_cookie}
  end

  defmodule DeadWorkspaceClient do
    @moduledoc false
    def readiness, do: {:error, :dead_workspace}
  end

  defmodule TooOldClient do
    @moduledoc false
    def readiness, do: {:error, :workspace_too_old}
  end

  defmodule CookieUnreadableClient do
    @moduledoc false
    def readiness, do: {:error, :cookie_unreadable}
  end

  defmodule LongNameTargetClient do
    @moduledoc false
    def readiness, do: {:error, {:long_name_target, :"app@web1.example.com"}}
  end

  setup do
    on_exit(fn -> Application.delete_env(:bt_attach, :workspace_client) end)
    :ok
  end

  test "200 with the version report when the workspace is reachable", %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, ReachableClient)

    conn = get(conn, ~p"/readiness")

    assert json_response(conn, 200) == %{
             "status" => "ok",
             "agent_working" => false,
             "version" => %{
               "runtime_version" => "1.2.3",
               "protocol_version" => "2.0",
               "otp_release" => "26",
               "erts_version" => "14.0"
             }
           }
  end

  defmodule AtWork do
    @moduledoc false
    use GenServer
    def start_link(name), do: GenServer.start_link(__MODULE__, nil, name: name)
    @impl true
    def init(_), do: {:ok, nil}
    @impl true
    def handle_call(:working?, _from, state), do: {:reply, true, state}
  end

  # The desktop app asks before it closes a window with a working agent (BT-7338).
  test "says that the agent is at work, also without a workspace", %{conn: conn} do
    start_supervised!({AtWork, BtAttach.Agent.Conversation})

    for {client, status} <- [{ReachableClient, 200}, {DeadWorkspaceClient, 503}] do
      Application.put_env(:bt_attach, :workspace_client, client)
      assert %{"agent_working" => true} = conn |> get(~p"/readiness") |> json_response(status)
    end
  end

  test "503 with reason epmd_absent when the front can't publish to epmd", %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, EpmdAbsentClient)

    conn = get(conn, ~p"/readiness")

    assert json_response(conn, 503) == %{
             "status" => "error",
             "reason" => "epmd_absent",
             "agent_working" => false
           }
  end

  test "503 with reason bad_cookie when the dist handshake is rejected", %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, BadCookieClient)

    conn = get(conn, ~p"/readiness")

    assert json_response(conn, 503) == %{
             "status" => "error",
             "reason" => "bad_cookie",
             "agent_working" => false
           }
  end

  test "503 with reason dead_workspace when epmd has no record of the target node", %{
    conn: conn
  } do
    Application.put_env(:bt_attach, :workspace_client, DeadWorkspaceClient)

    conn = get(conn, ~p"/readiness")

    assert json_response(conn, 503) == %{
             "status" => "error",
             "reason" => "dead_workspace",
             "agent_working" => false
           }
  end

  # This front's release is shared with OIDC-authenticated remote deployments
  # (ADR 0091) as well as the (always-unauthenticated) desktop-attach broker.
  # An unauthenticated `/readiness` would let any internet client on a remote
  # deployment force a dist connect + RPC and read the version report — so
  # when OIDC *is* configured, the endpoint must sit behind the same
  # `require_auth` gate as the IDE route, not be unconditionally public.
  test "redirects to the OIDC login route instead of leaking the version report when OIDC is configured",
       %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, ReachableClient)

    Application.put_env(:bt_attach, :oidc, %{
      issuer: "https://idp",
      client_id: "id",
      redirect_uri: "https://ide/callback",
      groups_claim: "groups",
      client_secret: "x",
      roles: %{"owner" => ["beamtalk-owners"]}
    })

    on_exit(fn -> Application.delete_env(:bt_attach, :oidc) end)

    conn = get(conn, ~p"/readiness")

    assert redirected_to(conn) == ~p"/oidc/auth"
  end

  test "503 with reason workspace_too_old and a message saying what to do", %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, TooOldClient)

    body = conn |> get(~p"/readiness") |> json_response(503)

    assert %{"status" => "error", "reason" => "workspace_too_old", "message" => message} = body
    assert message =~ "older than this app"
    assert message =~ "beamtalk workspace stop"
  end

  # BT-5730: an unusable cookie file is its own bucket, not a bad cookie.
  test "503 with reason cookie_unreadable and a message naming the setting", %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, CookieUnreadableClient)

    body = conn |> get(~p"/readiness") |> json_response(503)

    assert %{"status" => "error", "reason" => "cookie_unreadable", "message" => message} = body
    assert message =~ "BT_WORKSPACE_COOKIE_FILE"
  end

  # BT-5729: a long-named target (every RELEASE_DISTRIBUTION=tls release) is
  # refused with a reason of its own and a message saying why.
  test "503 with reason long_name_target and a message naming TLS distribution", %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, LongNameTargetClient)

    body = conn |> get(~p"/readiness") |> json_response(503)

    assert %{
             "status" => "error",
             "reason" => "long_name_target",
             "message" => message,
             "node" => "app@web1.example.com"
           } = body

    assert message =~ "app@web1.example.com"
    assert message =~ "RELEASE_DISTRIBUTION=tls"
    assert message =~ "short names over plain TCP"
  end
end
