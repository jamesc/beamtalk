# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.LocalAddress do
  @moduledoc "An address of this server that takes over the query of a request."

  @kept ~c"%&=+;,:@!*"

  @doc """
  `path` with the query of `conn`. The query is taken as text, because not everything
  that can be read from one can be written as one again (`a[][b]=1&a[][c]=2`). What
  could end an address or an attribute, or lead elsewhere, is percent-encoded.
  """
  @spec with_query(String.t(), Plug.Conn.t()) :: String.t()
  def with_query(path, %{query_string: ""}), do: path

  def with_query(path, %{query_string: query}),
    do: path <> "?" <> URI.encode(query, &(URI.char_unreserved?(&1) or &1 in @kept))
end
