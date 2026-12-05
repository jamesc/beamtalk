# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.AuditAuthor do
  @moduledoc """
  The ChangeLog author LiveView records a save under (ADR 0082, BT-5728).

  The server sets it from the signed-in user's verified claims
  (`socket.assigns.current_user`, carried to `BtAttach.Facade.dispatch/3` as
  `ctx.user`), never from event params, so the browser cannot name its own
  author. The kind is always `human`: a person at the browser.

  The user is named by a claim the identity provider vouches for: the `email`
  when `email_verified` is `true` (the boolean, or the string `"true"` some
  providers such as Cognito send), otherwise the subject (`sub`), the stable id
  `BtAttach.Rbac` audits by. A self-chosen `preferred_username` or an
  unverified `email` is never used, since a user could set it to someone else's.
  With no signed-in user (auth disabled, the localhost story) the author is
  `"liveview"`.

  The workspace caps the name's length (`docs/repl-protocol.md`), so a long
  claim is bounded there, for every client.
  """

  @default "liveview"

  @doc """
  The author for a save by `user` (the verified claims map, or `nil`):
  `"liveview:<verified email | sub>"`, or `"liveview"`.
  """
  @spec for_user(map() | nil) :: String.t()
  def for_user(user) when is_map(user) do
    case identity(user) do
      nil -> @default
      id -> @default <> ":" <> id
    end
  end

  def for_user(_user), do: @default

  @doc """
  The author of an edit with no signed-in user: `"liveview"`. The one
  definition `BtAttach.Workspace` uses as its default.
  """
  @spec anonymous() :: String.t()
  def anonymous, do: @default

  defp identity(%{"email" => email, "email_verified" => verified})
       when is_binary(email) and email != "" and verified in [true, "true"],
       do: email

  defp identity(%{"sub" => sub}) when is_binary(sub) and sub != "", do: sub
  defp identity(%{"sub" => sub}) when is_integer(sub), do: Integer.to_string(sub)
  defp identity(_user), do: nil
end
