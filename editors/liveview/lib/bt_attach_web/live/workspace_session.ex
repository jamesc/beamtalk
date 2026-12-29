# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.WorkspaceSession do
  @moduledoc """
  The workspace session a browser tab holds, for every LiveView screen (ADR 0169
  Decision 1): the per-tab token, connect + resume-or-start through
  `BtAttach.SessionRegistry`, attaching and monitoring the session, and closing
  it when a bind fails.

  Shared by `BtAttachWeb.Live.SessionLifecycle` (the cockpit at `/classic`) and
  `BtAttachWeb.NextLive` (`/next`). Both use the same tab token, so a tab that
  moves from one screen to the other resumes its session and keeps its bindings.
  What a screen subscribes to and which assigns it sets stay in that screen.
  """

  import Phoenix.Component, only: [assign: 3]
  import Phoenix.LiveView, only: [get_connect_params: 1]
  require Logger

  alias BtAttach.SessionRegistry
  alias BtAttach.Workspace
  alias BtAttachWeb.Live.FacadeError

  defp ws_client, do: Application.get_env(:bt_attach, :workspace_client, Workspace)

  @doc """
  Connect to the workspace and take this tab's session: the live one the
  registry holds for the socket's `:token`, else a new one.

  Returns `{:ok, session_id, pid, :resumed | :fresh}`, or `{:error, kind, message}`
  with a message ready to show. The kind is `:gone` when nothing answers there,
  `:connect` when connecting failed otherwise (a wrong cookie file, a long name), and
  `:session` when only the session could not be started.
  """
  @type failure :: {:error, :gone | :connect | :session, String.t()}
  @spec acquire(Phoenix.LiveView.Socket.t()) ::
          {:ok, String.t(), pid(), :resumed | :fresh} | failure()
  def acquire(%{assigns: %{token: token}} = socket) do
    case ws_client().connect() do
      :ok ->
        # Resume the tab's existing session if the registry still holds a live
        # one (reconnect within the grace window); otherwise start fresh.
        with {:error, reason} <- resume_or_start(token, session_meta(socket)),
             do: {:error, :session, "session start failed: #{FacadeError.render(reason)}"}

      {:error, reason} ->
        attach_failure(reason)
    end
  end

  @doc """
  Whether the workspace can be connected to now: `:ok`, or the failure that
  `acquire/1` gives. It takes no session, so it may run beside the page.
  """
  @spec reachable() :: :ok | failure()
  def reachable do
    with {:error, reason} <- ws_client().connect(), do: attach_failure(reason)
  end

  # The per-tab token minted in `sessionStorage` (assets/js/app.js) and replayed
  # on every (re)connect. `get_connect_params/1` is only available on the
  # connected mount; a non-binary/absent value just disables resume (each connect
  # gets a fresh, non-resumable session) rather than crashing.
  @spec token(Phoenix.LiveView.Socket.t()) :: String.t() | nil
  def token(socket) do
    case get_connect_params(socket) do
      %{"workspace_token" => token} when is_binary(token) ->
        scope_token(token, socket.assigns[:current_user])

      _ ->
        nil
    end
  end

  # Bind the client-held resume token to the logged-in user (BT-5070): the
  # registry key is a digest of the user's subject and the token, so a token
  # presented by a different user misses and gets a fresh session instead of
  # resuming someone else's. With no authenticated subject (auth disabled, or
  # dev-auth's single fixed identity) there is nobody to bind to and the token
  # is used as-is.
  @doc false
  def scope_token(token, %{"sub" => sub}) when is_binary(sub) and sub != "" do
    :sha256 |> :crypto.hash([sub, <<0>>, token]) |> Base.url_encode64(padding: false)
  end

  def scope_token(token, _user), do: token

  # Resume the tab's session if the registry has a *live* one for this token,
  # else start a brand-new workspace-supervised session and register it.
  #
  # A registry hit is only trusted if the remote session pid is still reachable:
  # the workspace could have died/restarted between the disconnect and this
  # reconnect, leaving a stale entry. We probe with a cheap `is_process_alive/1`
  # on the workspace node (`Workspace.session_alive?/1`) and fall back to a fresh
  # session on a dead pid, so resume never claims success on a session that is
  # already gone.
  defp resume_or_start(token, meta) do
    # BT-5805: only a session started for this same signed-in user resumes; a
    # tab token another user left behind starts a fresh session (whose register
    # closes the old one), so edits are never recorded under the wrong name.
    case token && SessionRegistry.checkout(token, meta.author) do
      {:resumed, session_id, pid} ->
        if Workspace.session_alive?(pid) and attach_resumed(pid) do
          {:ok, session_id, pid, :resumed}
        else
          # Stale entry (workspace restarted, or the session idled out while the
          # tab was away): discard it and start fresh.
          SessionRegistry.discard(token)
          start_fresh(token, meta)
        end

      _miss ->
        start_fresh(token, meta)
    end
  end

  # BT-5084: resuming attaches this LiveView to the session. `attach` answers
  # `gone` when the session stopped (a detached session whose idle period ran out)
  # between the liveness probe and now; the caller then starts a fresh one instead
  # of binding to a dead pid. Any other outcome (including an older workspace
  # without the call) keeps the resume, as before; `bind_session/3` attaches again
  # and logs a failure.
  defp attach_resumed(pid) do
    ws_client().attach_session(pid, self()) != {:error, :gone}
  end

  # Origin/debug metadata for a freshly-created workspace session: always the
  # `liveview` kind and Phoenix `node`, plus the authenticated `user` when one is
  # assigned (a plain binary, or extracted from a user struct's id/username).
  # Surfaced by `Workspace sessions` / `Session info` on the workspace side.
  # `author` (BT-5805) is the ChangeLog author the session's evals record their
  # entries under: the signed-in user, as the facade sets it for a save.
  defp session_meta(socket) do
    base = %{
      kind: "liveview",
      node: node(),
      connected_at: System.system_time(:microsecond),
      author: BtAttach.AuditAuthor.for_user(socket.assigns[:current_user])
    }

    case socket.assigns[:current_user] do
      user when is_binary(user) -> Map.put(base, :user, user)
      %{username: u} when is_binary(u) -> Map.put(base, :user, u)
      %{id: id} when not is_nil(id) -> Map.put(base, :user, to_string(id))
      _ -> base
    end
  end

  defp start_fresh(token, meta) do
    session_id = "phoenix-#{System.unique_integer([:positive])}"

    case ws_client().start_session(session_id, meta) do
      pid when is_pid(pid) ->
        # Register before binding so a crash mid-bind can't leak: the registry
        # owns the close, keyed by the tab token (a nil token simply skips
        # registration — that session is non-resumable and closed in terminate/2).
        SessionRegistry.register(token, session_id, pid, meta.author)
        {:ok, session_id, pid, :fresh}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp attach_failure({:connect_failed, _node, _why} = reason),
    do: {:error, :gone, attach_error(reason)}

  defp attach_failure(reason), do: {:error, :connect, attach_error(reason)}

  # BT-5729: a long-named (e.g. TLS-distributed) target gets the attach
  # front's own explanation; every other connect error renders as before.
  defp attach_error({:long_name_target, _node} = reason),
    do: Workspace.describe_connect_error(reason)

  defp attach_error(reason), do: FacadeError.render(reason)

  # BT-5081: attach THIS LiveView pid to the workspace session so the workspace
  # monitors its client. When the front dies without running `terminate/2` (the
  # desktop shell's SIGKILL, a VM crash) the session becomes *detached* and the
  # workspace's idle reaping (BT-5012) covers it, instead of the runtime treating
  # a never-attached session as permanently active. Best-effort: an older
  # workspace without the lifecycle API just keeps the previous behaviour.
  @spec attach_client(pid()) :: :ok
  def attach_client(pid) do
    case ws_client().attach_session(pid, self()) do
      :ok ->
        :ok

      other ->
        Logger.warning(
          "attach_session failed (idle reaping will not see this front): #{inspect(other)}",
          domain: [:beamtalk, :liveview]
        )

        :ok
    end
  end

  # BT-5081: monitor the session pid from the LiveView. A workspace restart (or
  # a lost distribution link) kills the monitored remote pid; the `DOWN` is
  # handled in `handle_info/2` by showing a "workspace lost" banner with a
  # Reconnect control rather than leaving a dead `session_pid` that errors
  # every op until a manual page reload. Replaces any previous monitor so a
  # re-bind (Reconnect) never accumulates stale refs.
  @spec monitor(Phoenix.LiveView.Socket.t(), pid()) :: Phoenix.LiveView.Socket.t()
  def monitor(socket, pid) do
    case socket.assigns[:session_monitor] do
      ref when is_reference(ref) -> Process.demonitor(ref, [:flush])
      _ -> :ok
    end

    assign(socket, :session_monitor, Process.monitor(pid))
  end

  # A subscribe result is `{:error, reason}` (a facade short-circuit) or a bare
  # `{:badrpc, reason}`; both render through the one error renderer.
  @spec subscribe_error(term()) :: String.t()
  def subscribe_error({:error, reason}), do: FacadeError.render(reason)
  def subscribe_error(other), do: FacadeError.render(other)

  @doc """
  Binding failed part-way: drop whichever subscription did succeed and close the
  session, so that neither a dangling subscriber nor an orphaned session stays.
  """
  @spec abandon(term(), term()) :: :ok
  def abandon(token, pid) do
    ws_client().unsubscribe_all(self())
    close(token, pid)
  end

  # Close a session immediately (not via the grace timer). A registered token is
  # discarded (the registry closes + forgets it now); an unregistered (nil-token)
  # session is closed directly.
  @spec close(term(), term()) :: :ok
  defp close(token, _pid) when is_binary(token) do
    SessionRegistry.discard(token)
    :ok
  end

  defp close(_token, pid) when is_pid(pid) do
    Workspace.close_session(pid)
    :ok
  end

  defp close(_token, _pid), do: :ok

  @doc """
  The page is going away: stop its push streams (and `watched`, the object it
  follows) and leave the session with the registry, which keeps it for a
  reconnect within the grace window. A session without a token cannot be resumed,
  so it is closed.
  """
  @spec leave(String.t() | nil, pid(), term()) :: :ok
  def leave(token, pid, watched) do
    ws_client().unsubscribe_all(self())
    if watched, do: ws_client().unsubscribe_object_changes(watched, self())
    if token, do: SessionRegistry.release(token), else: close(nil, pid)
    :ok
  end
end
