# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Quoted do
  @moduledoc """
  Text that goes along with a question and was not written by the person: every line of it
  begins with `> `.

  Every line needs it. What follows an `@` on another line is a file that Claude Code brings
  in by itself, and such a text can have been written by anyone. So a line ends wherever
  anything could take it to end.
  """

  @doc "The lines of a text."
  @spec lines(String.t()) :: [String.t()]
  def lines(text), do: String.split(text, ~r/\R/u)

  # Characters that don't show, or that turn the text after them around. Some of them look
  # like a space, and are none.
  @hidden ~r/[\x{00}-\x{08}\x{0B}-\x{1F}\x{7F}-\x{9F}\x{AD}\x{034F}\x{061C}\x{115F}\x{1160}\x{17B4}\x{17B5}\x{180B}-\x{180F}\x{200B}-\x{200F}\x{2028}-\x{202E}\x{2060}-\x{206F}\x{2800}\x{3164}\x{FE00}-\x{FE0F}\x{FEFF}\x{FFA0}\x{FFF0}-\x{FFFB}\x{13430}-\x{1345F}\x{1BCA0}-\x{1BCA3}\x{1D159}\x{1D173}-\x{1D17A}\x{E0000}-\x{E0FFF}]/u

  @doc "A text with every character spelled out that doesn't show."
  @spec visible(String.t()) :: String.t()
  def visible(text) do
    Regex.replace(@hidden, text, fn <<char::utf8>> ->
      "⟨U+#{char |> Integer.to_string(16) |> String.pad_leading(4, "0")}⟩"
    end)
  end

  @doc "Whether all of a name shows, so that it can't pass for something else."
  @spec plain_name?(String.t()) :: boolean()
  def plain_name?(name),
    do: name =~ ~r/\A[\p{L}\p{M}\p{N}\p{P}\p{S} ]+\z/u and not (name =~ @hidden or name =~ "`")

  @doc "These texts as quoted lines, and the empty line that ends them."
  @spec block([String.t()]) :: String.t()
  def block([]), do: ""

  def block(texts),
    do:
      IO.iodata_to_binary([for(text <- texts, line <- lines(text), do: ["> ", line, "\n"]), "\n"])

  @doc "The quoted lines in front of a message, without their marks, and the rest."
  @spec split(String.t()) :: {[String.t()], [String.t()]}
  def split(text) do
    {quoted, rest} =
      text |> String.split("\n") |> Enum.split_while(&String.starts_with?(&1, "> "))

    {Enum.map(quoted, &binary_slice(&1, 2..-1//1)), rest}
  end
end
