# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.ClassDefinition do
  @moduledoc """
  What to tell a reader about the text of a class definition, as
  `browse-class-definition` answers it.
  """

  @doc """
  What the definition's text leaves out, or `nil`.

  A compiled class doesn't keep the text of a field's default. So without the
  class's source the workspace answers a definition that lacks it, and says of such
  a field that it has a default (`has_default`) with no text (`default`).
  """
  @spec note(map()) :: String.t() | nil
  def note(%{"state" => [_ | _] = fields}) do
    case for(
           %{"name" => name, "has_default" => true} = field <- fields,
           not is_binary(field["default"]),
           do: name
         ) do
      [] ->
        nil

      [name] ->
        "The field #{name} has a default that is not shown: its text is not known."

      names ->
        "These fields have a default that is not shown: #{Enum.join(names, ", ")}. " <>
          "The text is not known."
    end
  end

  def note(_result), do: nil
end
