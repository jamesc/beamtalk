# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.DocFormat.See do
  @moduledoc """
  The `@see` lines of a doc-comment, which `BtAttach.DocFormat` shows as one list at its
  end (BT-7492).

  `beamtalk doc` (`crates/beamtalk-cli/src/commands/doc/see.rs`) and `:help`
  (`beamtalk_doc_see.erl`) have the same rules; `doc_see_cases.json` has the cases all
  three are tested with.
  """

  @typedoc """
  What a line names: a class, with `side` and `selector` a method of it, or without a
  `class` any other text. `name` is how that is written, and `rest` the text after it:
  that in brackets (`:about`), or any other (`:then`).
  """
  @type t :: %{
          class: String.t() | nil,
          side: String.t() | nil,
          selector: String.t() | nil,
          name: String.t(),
          rest: {:about | :then, String.t()} | nil
        }

  # The class, ` class` if the method is on the class side, and the selector. A name that
  # goes on, such as `Actor.md` or `Actor/x`, is none.
  @target "^([A-Z][A-Za-z0-9_]*+)(?:( class)?#(" <>
            "(?:[A-Za-z_][A-Za-z0-9_]*+:)++(?![A-Za-z0-9_:])|" <>
            "[A-Za-z_][A-Za-z0-9_]*+(?!:)|" <>
            "[-+*/\\\\~<>=%&|?,!@^]++)|(?! class#))" <>
            "(?![A-Za-z0-9_/#]|[.:][A-Za-z0-9_])(.*)$"

  @doc """
  The comment without its `@see` lines, and what they say.

  Such a line starts with `@see` and goes on to a blank line, another `@see` or the start
  of another block. One in a list, in code or in an HTML comment is text like any other.
  """
  @spec split(String.t()) :: {String.t(), [t]}
  def split(doc) do
    if String.contains?(doc, "@see") do
      {body, sees} = doc |> String.split(~r/\r\n|\r|\n/) |> split(nil, false, [], [])
      sees = for see <- sees, do: see |> Enum.reverse() |> Enum.join(" ") |> parse()
      {body |> Enum.join("\n") |> String.trim_trailing(), sees}
    else
      {doc, []}
    end
  end

  # `until` tells the end of the block that the lines are in, when that is one whose text is
  # not looked at. `see?` is whether the line before is of an `@see`.
  defp split([], _until, _see?, body, sees), do: {Enum.reverse(body), Enum.reverse(sees)}

  defp split([line | rest], nil, see?, body, sees) do
    until = until(line)
    see = until == nil && Regex.run(~r/^ {0,3}@see\s+(\S.*)$/, line)

    cond do
      see ->
        split(rest, nil, true, body, [[see |> List.last() |> String.trim()] | sees])

      see? and String.trim(line) == "" ->
        # No second blank line where the `@see` lines were.
        blank? = body |> List.first("") |> String.trim() == ""
        split(rest, nil, false, if(blank?, do: body, else: [line | body]), sees)

      see? and until == nil and not starts_block?(line) ->
        [see | before] = sees
        split(rest, nil, true, body, [[String.trim(line) | see] | before])

      true ->
        split(rest, until, false, [line | body], sees)
    end
  end

  defp split([line | rest], until, _see?, body, sees),
    do: split(rest, if(not ends?(line, until), do: until), false, [line | body], sees)

  # What ends the block that this line starts: a fence at least as long, or `-->`.
  defp until(line) do
    case Regex.run(~r/^\s*(`{3,}(?=[^`]*$)|~{3,}|<!--(?!.*-->))/, line) do
      [_, "<!--"] -> :comment
      [_, fence] -> fence
      nil -> nil
    end
  end

  defp ends?(line, :comment), do: String.contains?(line, "-->")

  defp ends?(line, fence) do
    line = String.trim(line)
    String.starts_with?(line, fence) and String.trim(line, String.first(fence)) == ""
  end

  defp starts_block?(line), do: line =~ ~r/^ {0,3}(>|<!--|[-*+] |[0-9]{1,9}[.)] |\#{1,6}( |$))/

  defp parse(text) do
    case Regex.run(Regex.compile!(@target), text) do
      [_, class, "", "", rest] ->
        %{class: class, side: nil, selector: nil, name: class, rest: rest(String.trim(rest))}

      [_, class, side, selector, rest] ->
        %{
          class: class,
          side: if(side == "", do: "instance", else: "class"),
          selector: selector,
          name: "#{class}#{side} » #{selector}",
          rest: rest(String.trim(rest))
        }

      nil ->
        %{class: nil, side: nil, selector: nil, name: text, rest: nil}
    end
  end

  defp rest(""), do: nil

  # One pair of brackets holds all of it.
  defp rest(text) do
    if text =~ ~r/^(\((?:[^()]++|(?1))*+\))$/,
      do: {:about, text |> String.slice(1..-2//1) |> String.trim()},
      else: {:then, text}
  end
end
