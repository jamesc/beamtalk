# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Warnings do
  @moduledoc """
  The text of the warnings that come with a workspace's answer. An eval gives
  `%{message, hint}` maps (`BtAttach.Workspace.eval/2`), the edit operations give
  strings.
  """

  @type warning :: String.t() | %{message: String.t(), hint: String.t() | nil}

  @doc """
  A block per warning, its hint on a line of its own, as the command-line REPL and
  the MCP `evaluate` show them (BT-4471). `nil` when there are none.
  """
  @spec block([warning()] | nil) :: String.t() | nil
  def block(warnings) when warnings in [nil, []], do: nil

  def block(warnings) do
    Enum.map_join(warnings, "\n", fn warning ->
      case parts(warning) do
        {message, nil} -> "Warning: #{message}"
        {message, hint} -> "Warning: #{message}\nHint: #{hint}"
      end
    end)
  end

  @doc "`text`, with its warnings below it as `block/1` shows them."
  @spec below(String.t(), [warning()] | nil) :: String.t()
  def below(text, warnings), do: Enum.join([text | List.wrap(block(warnings))], "\n")

  @doc "The status line `text`, followed by its warnings, each a single line."
  @spec append(String.t(), [String.t()] | nil) :: String.t()
  def append(text, warnings) when warnings in [nil, []], do: text

  def append(text, warnings), do: text <> " — " <> Enum.join(warnings, "; ")

  defp parts(%{message: message, hint: hint}) when is_binary(hint) and hint != "",
    do: {message, hint}

  defp parts(%{message: message}), do: {message, nil}
  defp parts(message) when is_binary(message), do: {message, nil}
end
