# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.OidcFlowTest do
  # Toggles the global :bt_attach OIDC app env, so not async.
  use BtAttachWeb.ConnCase, async: false

  # A fake OIDC provider so the flow is exercised end-to-end without a live IdP
  # (BtAttach.Oidc is a behaviour precisely so this is swappable — ADR 0091).
  defmodule FakeProvider do
    @behaviour BtAttach.Oidc

    @impl true
    def authorize_url(_config) do
      {:ok,
       %{
         url: "https://idp.test/authorize?state=xyz&code_challenge=abc",
         session_params: %{state: "xyz"}
       }}
    end

    @impl true
    def callback(_config, %{"code" => "good"}, %{state: "xyz"}) do
      {:ok,
       %{
         claims: %{
           "sub" => "alice",
           "email" => "alice@example.com",
           "groups" => ["beamtalk-owners"]
         }
       }}
    end

    def callback(_config, _params, _session_params), do: {:error, :invalid_grant}
  end

  # A provider whose `authorize_url/1` itself fails (IdP unreachable / a
  # metadata-discovery error) — distinct from `FakeProvider`'s callback-time
  # failures above (BT-3311, `OidcController.auth/2`'s `{:error, reason}`
  # branch).
  defmodule UnreachableProvider do
    @behaviour BtAttach.Oidc

    @impl true
    def authorize_url(_config), do: {:error, :metadata_discovery_failed}

    @impl true
    def callback(_config, _params, _session_params), do: {:error, :invalid_grant}
  end

  @oidc_config %{
    issuer: "https://idp.test",
    client_id: "beamtalk-ide",
    redirect_uri: "https://ide.test/oidc/callback",
    groups_claim: "groups",
    client_secret: "shhh",
    roles: %{"owner" => ["beamtalk-owners"]}
  }

  defp enable_oidc do
    Application.put_env(:bt_attach, :oidc, @oidc_config)
    Application.put_env(:bt_attach, :oidc_provider, FakeProvider)

    on_exit(fn ->
      Application.delete_env(:bt_attach, :oidc)
      Application.delete_env(:bt_attach, :oidc_provider)
    end)
  end

  describe "OIDC disabled (default localhost story)" do
    test "the IDE is reachable without authentication", %{conn: conn} do
      # No :oidc app env → auth not enforced.
      assert html_response(get(conn, ~p"/classic"), 200) =~ "Beamtalk Workspace"
      assert html_response(get(conn, ~p"/next"), 200) =~ ~s(<div id="next")
    end

    # BT-3311: a misconfigured front (OIDC disabled but these routes hit
    # directly) responds via a redirect home rather than leaking a stack
    # trace — `auth/2`'s and `callback/2`'s own `nil`/`is_nil(config)`
    # branches, reachable independent of the router's `require_oidc` plug.
    test "GET /oidc/auth redirects home rather than starting a flow", %{conn: conn} do
      conn = get(conn, ~p"/oidc/auth")
      assert redirected_to(conn) == ~p"/"
    end

    test "GET /oidc/callback redirects home rather than exchanging a code", %{conn: conn} do
      conn = get(conn, ~p"/oidc/callback?code=good")
      assert redirected_to(conn) == ~p"/"
    end
  end

  describe "OIDC enabled" do
    setup do
      enable_oidc()
      :ok
    end

    test "an unauthenticated request to the IDE is redirected (302 → login)", %{conn: conn} do
      for path <- [~p"/", ~p"/classic", ~p"/next"],
          do: assert(redirected_to(get(conn, path)) == ~p"/oidc/auth")
    end

    test "GET /oidc/auth 302s to the IdP and stashes a Lax, path-scoped handshake cookie",
         %{conn: conn} do
      conn = get(conn, ~p"/oidc/auth")
      assert redirected_to(conn) =~ "https://idp.test/authorize"

      handshake = conn.resp_cookies["_bt_oidc_handshake"]
      assert handshake.value != ""
      assert handshake.same_site == "Lax"
      assert handshake.path == "/oidc"
      assert handshake.http_only
    end

    test "GET /oidc/auth reports a 502 when the provider's authorize_url fails", %{conn: conn} do
      # BT-3311: `UnreachableProvider` fails building the authorization URL
      # itself (IdP unreachable / metadata discovery) — distinct from
      # `FakeProvider`'s callback-time failures below.
      Application.put_env(:bt_attach, :oidc_provider, UnreachableProvider)
      conn = get(conn, ~p"/oidc/auth")
      assert text_response(conn, 502) =~ "OIDC provider unavailable"
    end

    test "a valid callback mints a session and lands authenticated in the IDE", %{conn: conn} do
      conn = get(conn, ~p"/oidc/auth")

      conn =
        conn
        |> recycle()
        |> get(~p"/oidc/callback?code=good")

      assert goes_on_to(conn) == "/"
      assert get_session(conn, "bt_user")["sub"] == "alice"
      # The minted session cookie is SameSite=Strict (BT-2419).
      assert conn.resp_cookies["_bt_attach_key"].same_site == "Strict"

      # The session now satisfies the gate.
      authed = conn |> recycle() |> get(~p"/classic")
      assert html_response(authed, 200) =~ "Beamtalk Workspace"
      assert conn |> recycle() |> get(~p"/") |> redirected_to() == ~p"/next"
      assert conn |> recycle() |> get(~p"/next") |> html_response(200) =~ ~s(<div id="next")
    end

    test "a callback with no in-flight session params is refused (CSRF/replay guard)", %{
      conn: conn
    } do
      conn = get(conn, ~p"/oidc/callback?code=good")
      assert text_response(conn, 403) =~ "Authentication failed"
    end

    test "a provider error on callback is refused (no session minted)", %{conn: conn} do
      conn = get(conn, ~p"/oidc/auth")

      conn =
        conn
        |> recycle()
        |> get(~p"/oidc/callback?code=bad")

      assert text_response(conn, 403)
      assert get_session(conn, "bt_user") == nil
    end

    test "signing in ends at the page asked for, with its query", %{conn: conn} do
      for {asked, reached} <- [
            {"/", "/"},
            {"/classic", "/classic"},
            {"/next/code/Collection/instance/inject%3Ainto%3A?a=1&b=%22%3E",
             "/next/code/Collection/instance/inject%3Ainto%3A?a=1&amp;b=%22%3E"},
            {"/next?a[][b]=1&a[][c]=/%09x\\",
             "/next?a%5B%5D%5Bb%5D=1&amp;a%5B%5D%5Bc%5D=%2F%09x%5C"},
            # Nothing in it ends the attribute or the tag it is written into.
            {~s(/next?q="><script>alert\('1'\)</script>),
             "/next?q=%22%3E%3Cscript%3Ealert%28%271%27%29%3C%2Fscript%3E"},
            # No other host, and no cookie that a browser would drop.
            {"//next", "/"},
            {"/next?q=" <> String.duplicate("x", 3000), "/"}
          ] do
        conn = get(conn, asked)
        assert redirected_to(conn) == ~p"/oidc/auth"
        conn = conn |> from_idp() |> get(~p"/oidc/auth")
        conn = conn |> from_idp() |> get(~p"/oidc/callback?code=good")
        assert goes_on_to(conn) == reached
        refute Map.has_key?(Plug.Conn.fetch_cookies(recycle(conn)).req_cookies, "_bt_oidc_return")
      end
    end

    test "an address that cannot be kept leaves no earlier one behind", %{conn: conn} do
      conn = conn |> get(~p"/classic") |> get("/next?q=" <> String.duplicate("x", 3000))
      conn = conn |> from_idp() |> get(~p"/oidc/auth")
      conn = conn |> from_idp() |> get(~p"/oidc/callback?code=good")
      assert goes_on_to(conn) == "/"
    end
  end

  # What the browser sends when it comes back from another site: every cookie but the
  # session's, which is `Strict` (BT-7339).
  defp from_idp(conn) do
    cookies = conn |> recycle() |> Plug.Conn.fetch_cookies() |> Map.fetch!(:req_cookies)

    for {name, value} <- cookies,
        name != "_bt_attach_key",
        reduce: build_conn(),
        do: (conn -> put_req_cookie(conn, name, value))
  end

  # The address that the page after signing in goes on to. It has to be a page: after a
  # redirect the browser would leave the new session's cookie out.
  defp goes_on_to(conn) do
    [_, address] =
      Regex.run(~r/http-equiv="refresh" content="0;url=([^"]*)"/, html_response(conn, 200))

    address
  end
end
