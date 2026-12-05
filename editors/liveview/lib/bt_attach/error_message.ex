# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.ErrorMessage do
  @moduledoc """
  The one user-facing renderer for every error the LiveView shows (BT-5728).

  Pure and local: rendering an error never makes a remote call. Before
  BT-5728 each render asked the workspace (`beamtalk_repl_ops:render(error, _)`)
  over the distribution link, so an error that was itself a hung call could
  block the LiveView for another full RPC timeout before anything was shown.

  A structured error carries its own text: every operation returns
  `{:error, #beamtalk_error{}}` (`docs/development/repl-op-term-contract.md`),
  and the workspace puts the fully formatted text, `beamtalk_error:format/1` of
  the record, in its `details` under `formatted` (BT-5801). That text includes
  what only the workspace can compute: the class-side hint for a
  `does_not_understand` and the `Reason:` line for `signal:reason:`. This module
  shows it as is. A record without it (one the front built, or from an older
  workspace) is rendered from its `message` and `hint` fields, joined as
  `format/1` joins them (message, then `"\\nHint: "` and the hint). The
  `:workspace`-tagged `BtAttach.ErrorMessageConformanceTest` checks both against
  the real `format/1`.

  A `#beamtalk_error{}` record arrives in Elixir as a tuple tagged
  `:beamtalk_error`: `{:beamtalk_error, kind, class, selector, message, hint,
  details}`, where `message` and `hint` are tagged `{:beamtalk_string, binary}`
  values (or raw binaries in a hand-built record) and an absent hint is
  `:undefined`.

  Reasons that are not structured (the front's own decisions, a lost
  distribution link, a timeout, an unexpected reply) get a readable sentence
  rather than an `inspect/1` dump. A wrapped cause that the sentence leaves out
  is logged. A reason this module does not know is shown by name (an atom or a
  message string as-is; any other term after "Unexpected error:").
  """

  require Logger

  @doc "Render `reason` as the message a user sees."
  @spec render(term()) :: String.t()
  def render(
        {:beamtalk_error, _kind, _class, _selector, _message, _hint, %{formatted: formatted}}
      )
      when is_binary(formatted) and formatted != "",
      do: formatted

  def render({:beamtalk_error, _kind, _class, _selector, message, hint, _details}),
    do: join(text(message) || "Error", text(hint))

  # A message the front (or a workspace op) already wrote for the user.
  def render(message) when is_binary(message), do: message

  # Front-side decisions (`BtAttach.Facade` short-circuits, local checks).
  def render(:unauthorized), do: "Not authorized: your role may not perform this operation."
  def render(:forbidden_op), do: "Operation not permitted."
  def render(:invalid_params), do: "The request was missing a value or had one of the wrong type."
  def render(:not_inspectable), do: "This value is not a live object, so it cannot be inspected."
  def render({:unsupported_op, op}), do: "This workspace does not support the #{op} operation."

  # Distribution and reachability.
  def render({:unreachable, :timeout}),
    do: "The workspace did not respond in time. The operation may still be running."

  def render({:unreachable, {:EXIT, cause}}) do
    log("workspace call crashed", cause)
    "The workspace failed while handling the request. See the server log for details."
  end

  def render({:unreachable, _}), do: unreachable()
  def render({:badrpc, reason}), do: render({:unreachable, reason})
  def render(:timeout), do: render({:unreachable, :timeout})
  def render(:nodedown), do: unreachable()
  def render(:noconnection), do: unreachable()
  def render(:dead_workspace), do: unreachable()
  def render(:gone), do: "The session has ended."

  # Attach failures (`BtAttach.Workspace.connect/0`).
  def render(:epmd_absent),
    do: "Could not start distribution on this node: no Erlang port mapper (epmd) is running."

  def render(:bad_cookie), do: "The workspace rejected the connection: the cookie does not match."

  def render({:cookie_unreadable, path, cause}) do
    log("cannot read the workspace cookie file #{path}", cause)
    "Cannot read the workspace cookie file #{path}, or it is empty."
  end

  def render(:cookie_unreadable), do: "Cannot read the workspace cookie file, or it is empty."

  # `:ignored`: this node's own distribution is not running (see
  # `BtAttach.Workspace.readiness/0`), so the workspace is not to blame.
  def render({:connect_failed, node, :ignored}),
    do: "Could not connect to the workspace node #{node}: this app's node is not distributed."

  def render({:connect_failed, node, _}),
    do: "Could not connect to the workspace node #{node}. Is the workspace running?"

  def render(:workspace_too_old),
    do:
      "The workspace is older than this app and does not serve the operations it needs. " <>
        "Restart it from a matching Beamtalk install."

  def render({:unexpected_reply, reply}) do
    log("unexpected workspace reply", reply)
    unexpected("unexpected_reply")
  end

  def render(reason) when is_atom(reason) do
    name = Atom.to_string(reason)

    if String.starts_with?(name, "unexpected_"),
      do: unexpected(name),
      else: "Unexpected error: #{name}"
  end

  def render(reason), do: "Unexpected error: #{inspect(reason)}"

  defp unreachable,
    do: "The workspace is not reachable: it may have stopped, or the connection was lost."

  defp unexpected(name), do: "The workspace sent a reply this app does not understand (#{name})."

  defp log(what, cause),
    do: Logger.warning("#{what}: #{inspect(cause)}", domain: [:beamtalk, :liveview])

  defp join(message, nil), do: message
  defp join(message, hint), do: message <> "\nHint: " <> hint

  # As `beamtalk_error:render_text/1`: a tagged String, raw bytes, or (a
  # hand-built record) any other term.
  defp text({:beamtalk_string, bin}) when is_binary(bin), do: bin
  defp text(bin) when is_binary(bin), do: bin
  defp text(absent) when absent in [:undefined, nil], do: nil
  defp text(other), do: inspect(other)
end
