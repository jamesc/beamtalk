# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Auth do
  @moduledoc """
  Session-bound authentication + lifecycle for the LiveView IDE front
  (ADR 0091 Decision 1; BT-2417 flow, BT-2419 hardening).

  The browser authenticates to Phoenix via OIDC; on success the user's verified
  claims are stored in the **session cookie** (signed *and encrypted*,
  `SameSite=Strict`, `HttpOnly` — a client-side cookie session, not a server-side
  store; logout revokes its random `live_socket_id` in `BtAttach.RevokedSessions` so a
  copied cookie dies at logout rather than at its TTL; no token in the URL) under the `"bt_user"` key, alongside a
  `"bt_logged_in_at"` timestamp. This module is the single place that
  reads/writes that session and gates access:

    * `fetch_current_user/2` (plug) — load the session user into
      `conn.assigns.current_user` (`nil` when absent/expired).
    * `require_authenticated/2` (plug) — gate the HTTP render.
    * `on_mount/4` — the LiveView gate, run in a `live_session` so the socket
      re-validates on **every (re)connect**, and (when connected) schedules a
      **re-validation timer** that tears the socket down once the session passes
      its TTL — a mounted LiveView must not outlive its authorization.
    * `log_in/3` / `log_out/1` — mint / clear the session.

  ## Session lifecycle (ADR 0091 Decision 1)

  A LiveView socket authorized at mount must not outlive the user's
  authorization. We enforce a **maximum session TTL** (`:session_ttl_secs`,
  operator-configurable, default 4h) and **re-validate on a timer**
  (`:revalidate_interval_secs`, default 60s) and on every reconnect. Because
  sessions do not observe IdP de-provisioning in real time, the
  **maximum enforcement lag** between an IdP revocation/role change and effective
  teardown is bounded by the re-validation interval (default ≤ 60s) plus, for a
  user who never reconnects, the session TTL (default ≤ 4h). Operators tighten
  both for a stricter SLA.

  ## Auth modes

    * **OIDC** — enabled when `Application.get_env(:bt_attach, :oidc)` is non-nil.
    * **Dev/IdP-less** — enabled when OIDC is *not* configured and
      `BT_IDE_DEV_AUTH` is truthy. It uses the same session handling (HttpOnly
      cookie, no URL token) and is **refused on a non-loopback interface in
      code** (not merely docs): otherwise it would bypass the whole OIDC + RBAC
      stack on a remote deployment.
    * **Disabled** — neither configured: the unchanged zero-config localhost
      story (ADR 0020). No gate.

  CSRF: the LiveView socket validates the signed session and the CSRF token on
  connect (Phoenix LiveView default, given `protect_from_forgery` in the
  `:browser` pipeline and the session-bearing `connect_info`).
  """

  use BtAttachWeb, :verified_routes

  require Logger

  import Plug.Conn
  import Phoenix.Controller, only: [html: 2, redirect: 2]

  alias BtAttachWeb.OidcHandshake

  @session_key "bt_user"
  @logged_in_at_key "bt_logged_in_at"
  # Phoenix.LiveView's well-known session key for a disconnect topic.
  @live_socket_id_key "live_socket_id"
  @default_ttl_secs 4 * 60 * 60
  @default_revalidate_secs 60
  @revalidate_msg :bt_session_revalidate

  @dev_claims %{
    "sub" => "dev",
    "email" => "dev@localhost",
    "groups" => ["beamtalk-owners"],
    "dev" => true
  }

  @doc "True when OIDC auth is configured/enforced (boot-resolved, ADR 0091)."
  @spec oidc_enabled?() :: boolean()
  def oidc_enabled?, do: Application.get_env(:bt_attach, :oidc) != nil

  @doc "The boot-resolved OIDC config map, or `nil` when disabled."
  @spec oidc_config() :: BtAttach.IdeConfig.t() | nil
  def oidc_config, do: Application.get_env(:bt_attach, :oidc)

  @doc """
  True when the IdP-less dev-auth path is enabled (OIDC unconfigured *and*
  `BT_IDE_DEV_AUTH` truthy). It is still loopback-gated at the call sites.
  """
  @spec dev_auth_enabled?() :: boolean()
  def dev_auth_enabled? do
    not oidc_enabled?() and
      String.downcase(System.get_env("BT_IDE_DEV_AUTH", "")) in ~w(1 true yes)
  end

  @doc "Whether any auth gate is active (OIDC or dev-auth)."
  @spec auth_required?() :: boolean()
  def auth_required?, do: oidc_enabled?() or dev_auth_enabled?()

  @doc "Maximum session lifetime in seconds (operator-configurable; default 4h)."
  @spec session_ttl_secs() :: pos_integer()
  def session_ttl_secs, do: Application.get_env(:bt_attach, :session_ttl_secs, @default_ttl_secs)

  @doc "Re-validation interval in seconds (operator-configurable; default 60s)."
  @spec revalidate_interval_secs() :: pos_integer()
  def revalidate_interval_secs,
    do: Application.get_env(:bt_attach, :revalidate_interval_secs, @default_revalidate_secs)

  # ── plugs ───────────────────────────────────────────────────────────────────

  @doc "Plug: assign `:current_user` from the session, dropping an expired one."
  def fetch_current_user(conn, _opts) do
    user =
      if session_live?(get_session(conn, @logged_in_at_key)) and
           not BtAttach.RevokedSessions.revoked?(get_session(conn, @live_socket_id_key)) do
        get_session(conn, @session_key)
      end

    assign(conn, :current_user, user)
  end

  @doc """
  Plug: require an authenticated session.

  * OIDC enabled, no/expired user → redirect to the login route (302 → IdP).
  * Dev-auth enabled, request from loopback, no user → mint a dev session.
  * Dev-auth enabled, request **not** from loopback → refuse (403): the
    IdP-less path must never authenticate a remote client.
  * No gate active → pass through.
  """
  def require_authenticated(conn, _opts) do
    cond do
      conn.assigns[:current_user] ->
        # Resolve + attach the RBAC role; an authenticated user matching no role
        # group is refused (403) — fail closed, no privileged fallback.
        assign_role_or_deny(conn)

      oidc_enabled?() ->
        conn
        |> OidcHandshake.put_return_to()
        |> redirect(to: ~p"/oidc/auth")
        |> halt()

      dev_auth_enabled?() and loopback?(conn.remote_ip) and
          not forwarded?(conn.req_headers) ->
        # IdP-less loopback auto-login: same session handling, no URL token.
        conn
        |> put_session(@session_key, @dev_claims)
        |> put_session(@logged_in_at_key, now())
        |> put_live_socket_id()
        |> assign(:current_user, @dev_claims)
        |> assign(:role, :owner)

      dev_auth_enabled?() ->
        Logger.warning(
          "dev-auth refused for non-loopback or proxied client #{:inet.ntoa(conn.remote_ip)}",
          domain: [:beamtalk, :liveview]
        )

        conn
        |> put_status(:forbidden)
        |> Phoenix.Controller.text("dev-auth is direct-loopback-only")
        |> halt()

      true ->
        # No gate active (localhost zero-config): fully trusted → Owner.
        assign(conn, :role, :owner)
    end
  end

  defp assign_role_or_deny(conn) do
    case resolve_role(conn.assigns.current_user) do
      {:ok, role} ->
        assign(conn, :role, role)

      {:error, :denied} ->
        BtAttach.Rbac.audit_mount(conn.assigns.current_user, :denied)

        conn
        |> put_status(:forbidden)
        |> Phoenix.Controller.text("Not authorized: your account maps to no IDE role")
        |> halt()
    end
  end

  # Owner under dev-auth / auth-disabled (trusted); OIDC maps claims → role.
  defp resolve_role(claims) do
    if oidc_enabled?() do
      BtAttach.Rbac.role_for(claims, oidc_config())
    else
      {:ok, :owner}
    end
  end

  # ── LiveView on_mount ─────────────────────────────────────────────────────────

  @doc """
  `on_mount` hook for a `live_session`: re-validate the session on every
  (re)connect, assign `:current_user`, and (when connected) arm the
  re-validation timer that tears the socket down at TTL.
  """
  def on_mount(:require_authenticated, _params, session, socket) do
    user = session[@session_key]
    logged_in_at = session[@logged_in_at_key]

    valid_user =
      if session_live?(logged_in_at) and
           not BtAttach.RevokedSessions.revoked?(session[@live_socket_id_key]),
         do: user

    cond do
      not auth_required?() ->
        {:cont,
         socket
         |> assign_identity(user, logged_in_at, session[@live_socket_id_key])
         |> assign_role(:owner)}

      valid_user && dev_connect_ok?(socket) ->
        mount_authorized(socket, valid_user, logged_in_at, session[@live_socket_id_key])

      true ->
        # Unauthenticated, expired, or a dev socket connecting from off-loopback.
        {:halt, Phoenix.LiveView.redirect(socket, to: login_path())}
    end
  end

  # Resolve the RBAC role at mount, audit the resolved role + raw claims
  # (ADR 0091 Decision 4), and fail closed if the user maps to no role. The
  # denied path redirects to "/", which the HTTP gate answers 403 — no re-auth
  # loop, since re-authenticating would resolve to the same denied role.
  defp mount_authorized(socket, claims, logged_in_at, live_socket_id) do
    case resolve_role(claims) do
      {:ok, role} ->
        BtAttach.Rbac.audit_mount(claims, role)

        {:cont,
         socket
         |> assign_identity(claims, logged_in_at, live_socket_id)
         |> assign_role(role)
         |> arm_revalidation()}

      {:error, :denied} ->
        BtAttach.Rbac.audit_mount(claims, :denied)
        {:halt, Phoenix.LiveView.redirect(socket, to: ~p"/")}
    end
  end

  defp assign_role(socket, role), do: Phoenix.Component.assign(socket, :role, role)

  # When connected, schedule the re-validation timer and attach the hook that
  # acts on it. The hook handles ONLY our own message; everything else passes to
  # the LiveView. On expiry it redirects, which closes the socket and triggers
  # the LiveView's `terminate/2` (dropping dist subscriptions + the session).
  defp arm_revalidation(socket) do
    if Phoenix.LiveView.connected?(socket) do
      schedule_revalidation()

      Phoenix.LiveView.attach_hook(socket, :bt_revalidate, :handle_info, fn
        @revalidate_msg, socket ->
          if session_live?(socket.assigns[:logged_in_at]) and
               not BtAttach.RevokedSessions.revoked?(socket.assigns[:live_socket_id]) do
            schedule_revalidation()
            {:halt, socket}
          else
            Logger.info("session expired; tearing down socket", domain: [:beamtalk, :liveview])
            {:halt, Phoenix.LiveView.redirect(socket, to: login_path())}
          end

        _msg, socket ->
          {:cont, socket}
      end)
    else
      socket
    end
  end

  defp assign_identity(socket, user, logged_in_at, live_socket_id) do
    socket
    |> Phoenix.Component.assign(:current_user, user)
    |> Phoenix.Component.assign(:logged_in_at, logged_in_at)
    |> Phoenix.Component.assign(:live_socket_id, live_socket_id)
  end

  # Dev-auth sockets must also connect from loopback (defense in depth alongside
  # the plug). OIDC / disabled modes don't care about the socket peer here.
  defp dev_connect_ok?(socket) do
    if dev_auth_enabled?() and Phoenix.LiveView.connected?(socket) do
      proxied? = forwarded?(Phoenix.LiveView.get_connect_info(socket, :x_headers) || [])

      case Phoenix.LiveView.get_connect_info(socket, :peer_data) do
        %{address: ip} -> loopback?(ip) and not proxied?
        _ -> false
      end
    else
      true
    end
  end

  defp login_path, do: if(oidc_enabled?(), do: ~p"/oidc/auth", else: ~p"/")

  defp schedule_revalidation do
    Process.send_after(self(), @revalidate_msg, revalidate_interval_secs() * 1000)
  end

  # ── session minting ───────────────────────────────────────────────────────────

  @doc """
  Store the authenticated user's claims in a fresh (cookie) session.

  Renews the session id (`renew_session`) on login to defend against session
  fixation, then writes the claims + a login timestamp (for TTL). The claims map
  is the verified OIDC identity (`"sub"`, `"email"`, the groups claim, …) —
  consumed by RBAC (BT-2421). No URL token is ever minted.

  Answers with a page that goes on to `return_to`, not with a redirect (BT-7339).
  The browser came from the identity provider, another site, and to it every
  redirect from here still belongs to that visit: it would leave out the `Strict`
  session cookie set here, so the IDE would send the person to sign in again, and
  round and round. A page of our own starts a visit of our own.
  """
  def log_in(conn, claims, return_to) when is_map(claims) do
    target = Plug.HTML.html_escape(return_to)

    conn
    |> renew_session()
    |> put_session(@session_key, claims)
    |> put_session(@logged_in_at_key, now())
    |> put_live_socket_id()
    |> assign(:current_user, claims)
    |> html("""
    <!DOCTYPE html>
    <html lang="en">
      <head>
        <meta charset="utf-8" />
        <meta http-equiv="refresh" content="0;url=#{target}" />
        <title>Beamtalk</title>
      </head>
      <body><a href="#{target}">Go on to the IDE</a></body>
    </html>
    """)
  end

  @doc """
  Drop the authenticated session (the `DELETE /logout` route and lifecycle
  teardown).

  The session cookie is a client-side store, so clearing it removes only the
  browser's copy. The session's `live_socket_id` is also revoked server-side
  (`BtAttach.RevokedSessions`), so a copy exfiltrated earlier is refused too.
  """
  def log_out(conn) do
    # Tell this session's mounted LiveViews to close (BT-5070): without it a
    # tab already open keeps its workspace session until the TTL.
    if id = get_session(conn, @live_socket_id_key) do
      # Revoke first (BT-5108): a cookie copy replayed after logout is refused
      # until its TTL, and the broadcast closes this session's open sockets.
      case BtAttach.RevokedSessions.revoke(id, session_ttl_secs()) do
        :ok ->
          :ok

        {:error, reason} ->
          # BT-5185: the cookie is still cleared and the sockets closed, but a
          # copy taken earlier stays usable until its TTL; say so.
          Logger.error("logout could not revoke the session: #{inspect(reason)}",
            domain: [:beamtalk, :liveview]
          )
      end

      BtAttachWeb.Endpoint.broadcast(id, "disconnect", %{})
    end

    conn
    |> renew_session()
    |> redirect(to: ~p"/")
  end

  # Phoenix.LiveView subscribes every socket it mounts from this session to the
  # topic stored under the "live_socket_id" session key, so `log_out/1` can
  # disconnect them with one broadcast. The id is random per login, so a logout
  # closes only the logged-out session's sockets.
  defp put_live_socket_id(conn) do
    id = "bt_session:" <> Base.url_encode64(:crypto.strong_rand_bytes(16), padding: false)
    put_session(conn, @live_socket_id_key, id)
  end

  # Clear the session but preserve nothing — a clean slate on login/logout.
  defp renew_session(conn) do
    conn
    |> configure_session(renew: true)
    |> clear_session()
  end

  # ── helpers ───────────────────────────────────────────────────────────────────

  @doc false
  # A session is "live" if it carries an integer login time within the TTL.
  @spec session_live?(term()) :: boolean()
  def session_live?(logged_in_at) when is_integer(logged_in_at) do
    now() - logged_in_at < session_ttl_secs()
  end

  def session_live?(_), do: false

  @forwarding_headers ~w(forwarded x-forwarded-for x-forwarded-host x-forwarded-proto
                         x-forwarded-port x-real-ip via)

  @doc false
  # True when the request carries proxy-forwarding headers (BT-5070). Behind a
  # same-host reverse proxy `conn.remote_ip` is loopback for EVERY client, so a
  # loopback peer alone proves nothing; dev-auth is refused for any request that
  # says it was forwarded. Header names are lowercase (Plug/Cowboy/Bandit).
  #
  # The /live socket only sees `:x_headers` (Phoenix passes just the `x-*`
  # headers to connect_info), so a proxy that sends ONLY `Forwarded:` or `Via:`
  # is refused on the HTTP render but not on the socket upgrade. That is by
  # design (BT-5108, ADR 0020): the render is the gate that mints a dev
  # session, and it sees every header, so a proxied client never gets one. The
  # socket check is defence in depth for a cookie replayed through a proxy.
  @spec forwarded?([{String.t(), String.t()}]) :: boolean()
  def forwarded?(headers) when is_list(headers) do
    Enum.any?(headers, fn {name, _} -> String.downcase(name) in @forwarding_headers end)
  end

  @doc false
  # True for loopback IPv4/IPv6 (including IPv4-mapped ::ffff:127.0.0.0/8).
  @spec loopback?(:inet.ip_address() | term()) :: boolean()
  def loopback?({127, _, _, _}), do: true
  def loopback?({0, 0, 0, 0, 0, 0, 0, 1}), do: true
  # IPv4-mapped ::ffff:127.0.0.0/8 — the high group `ab` is (127 <<< 8) | octet2.
  def loopback?({0, 0, 0, 0, 0, 0xFFFF, ab, _cd}) when ab >= 0x7F00 and ab <= 0x7FFF, do: true
  def loopback?(_), do: false

  defp now, do: System.system_time(:second)
end
