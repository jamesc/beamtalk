# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.ClassNames do
  @moduledoc """
  What a class may be called, and the file a new one goes in. Used by both
  screens, `/classic` and `/next`.
  """

  @doc "Whether `name` is a class name and nothing else, so it can stand in source."
  def valid?(name), do: Regex.match?(~r/\A[A-Z][A-Za-z0-9_]*\z/, name)

  @doc """
  The project file of a new class: `EventStore` -> `src/event_store.bt`.

  `src/` is where a package keeps its sources. In a project laid out otherwise the
  workspace refuses to create the class, so nothing is written to a wrong place.
  """
  def source_path(name), do: "src/" <> snake_case(name) <> ".bt"

  # As the runtime's `beamtalk_repl_loader_support:to_snake_case/1`, which compares
  # the file's name with the class's (BT-2646): an uppercase letter gets a `_` before
  # it only after a lowercase one, so `HTTPServer` is `httpserver`.
  defp snake_case(name),
    do: name |> String.replace(~r/([a-z])([A-Z])/, "\\1_\\2") |> String.downcase()
end
