# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.AuditAuthor do
  @moduledoc """
  The ChangeLog author LiveView records a save under (ADR 0082, BT-5728).

  The server sets it from the signed-in user's verified claims
  (`socket.assigns.current_user`, carried to `BtAttach.Facade.dispatch/3` as
  `ctx.user`), never from event params, so the browser cannot name its own
  author. With no signed-in user (auth disabled, the localhost story) it is
  `"liveview"`. The kind is always `human`: a person at the browser.

  The workspace caps the name's length (`docs/repl-protocol.md`), so a long
  claim is bounded there, for every client.
  """

  @default "liveview"

  # The claim that names the user, in order of preference: a readable one first,
  # the opaque subject last.
  @claims ["email", "preferred_username", "sub"]

  @doc """
  The author for a save by `user` (the verified claims map, or `nil`):
  `"liveview:<email | preferred_username | sub>"`, or `"liveview"`.
  """
  @spec for_user(map() | nil) :: String.t()
  def for_user(user) when is_map(user) do
    case Enum.find_value(@claims, &usable(Map.get(user, &1))) do
      nil -> @default
      id -> @default <> ":" <> id
    end
  end

  def for_user(_user), do: @default

  defp usable(value) when is_binary(value) and value != "", do: value
  defp usable(_value), do: nil
end
