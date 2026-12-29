# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.HomeController do
  @moduledoc """
  The start page: `/` leads to `/next` (BT-7339, ADR 0169 Decision 8), and so does
  `/classic`, where the screens before it were while 0.12 was made (BT-7459).

  A temporary redirect on purpose. A browser keeps a permanent one, and on this
  port there may be an IDE of an older version tomorrow, with other screens at `/`.
  """
  use BtAttachWeb, :controller

  alias BtAttachWeb.LocalAddress

  def show(conn, _params), do: redirect(conn, to: LocalAddress.with_query(~p"/next", conn))
end
