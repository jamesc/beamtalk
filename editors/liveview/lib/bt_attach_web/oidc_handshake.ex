# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.OidcHandshake do
  @moduledoc """
  A dedicated cookie for the OIDC handshake state (ADR 0091 Decision 1 / BT-2419).

  The main session cookie is `SameSite=Strict` because it gates an RCE-bearing
  tool — but a Strict cookie is **not** sent on the cross-site top-level redirect
  the IdP makes back to `/oidc/callback`, so the `state` / PKCE verifier / nonce
  (the CSRF + replay guard) cannot live there. They live here instead: a
  short-lived, **encrypted** (opaque, tamper-proof), `SameSite=Lax`,
  `HttpOnly`, `path=/oidc` cookie — the only Lax cookie in the app, scoped to the
  OIDC handler. Lax permits it on the top-level GET redirect; the path scope keeps
  it off every other route.

  The page that the person asked for is kept the same way, in a cookie of its own
  (BT-7339): the session cookie would not be sent back here either.
  """

  import Plug.Conn

  @cookie "_bt_oidc_handshake"
  @salt "oidc handshake"
  # The handshake is seconds-to-minutes; cap it tightly to bound replay.
  @max_age_secs 600

  @return_cookie "_bt_oidc_return"
  @return_salt "oidc return"
  # Browsers drop a cookie above 4 KB; encrypting makes this about a third longer.
  @max_return_bytes 2048

  @doc "Encrypt `session_params` into the Lax, path-scoped handshake cookie."
  @spec put(Plug.Conn.t(), map()) :: Plug.Conn.t()
  def put(conn, session_params) do
    put_lax_cookie(conn, @cookie, Phoenix.Token.encrypt(conn, @salt, session_params))
  end

  defp put_lax_cookie(conn, name, token) do
    put_resp_cookie(conn, name, token,
      http_only: true,
      same_site: "Lax",
      secure: Application.get_env(:bt_attach, :secure_session, false),
      path: "/oidc",
      max_age: @max_age_secs
    )
  end

  @doc """
  Remember the page asked for, with its query, until the callback. Only a `GET` of
  one of our own pages: `//host` would lead to another one. An address that is too
  long for a cookie is left out, and signing in then ends at the start page.
  """
  @spec put_return_to(Plug.Conn.t()) :: Plug.Conn.t()
  def put_return_to(%{method: "GET", request_path: "/" <> rest = path} = conn) do
    # Written anew, so that nothing of the query is kept as the client spelled it.
    query = conn |> fetch_query_params() |> Map.fetch!(:query_params) |> Plug.Conn.Query.encode()
    address = if query == "", do: path, else: path <> "?" <> query

    if String.starts_with?(rest, ["/", "\\"]) or byte_size(address) > @max_return_bytes,
      do: conn,
      else:
        put_lax_cookie(conn, @return_cookie, Phoenix.Token.encrypt(conn, @return_salt, address))
  end

  def put_return_to(conn), do: conn

  @doc "The page to go on to after signing in, `/` when none is known, and forget it."
  @spec take_return_to(Plug.Conn.t()) :: {String.t(), Plug.Conn.t()}
  def take_return_to(conn) do
    conn = fetch_cookies(conn)

    with token when is_binary(token) <- conn.cookies[@return_cookie],
         {:ok, address} <-
           Phoenix.Token.decrypt(conn, @return_salt, token, max_age: @max_age_secs) do
      {address, delete_resp_cookie(conn, @return_cookie, path: "/oidc")}
    else
      _ -> {"/", conn}
    end
  end

  @doc """
  Read and consume the handshake cookie: returns `{:ok, params, conn}` with the
  cookie deleted, or `:error` (absent/expired/tampered) — fail closed, never
  proceed with an unverifiable handshake.
  """
  @spec take(Plug.Conn.t()) :: {:ok, map(), Plug.Conn.t()} | :error
  def take(conn) do
    conn = fetch_cookies(conn)

    with token when is_binary(token) <- conn.cookies[@cookie],
         {:ok, params} <- Phoenix.Token.decrypt(conn, @salt, token, max_age: @max_age_secs) do
      {:ok, params, delete_resp_cookie(conn, @cookie, path: "/oidc")}
    else
      _ -> :error
    end
  end
end
