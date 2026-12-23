# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.SourceLines do
  @moduledoc """
  Splits source text into the lines and links that `Next.Components.code/1`
  shows (ADR 0169 Decision 7). Pure.

  Nothing here lays code out or decides what a token is: the text is kept
  exactly as the compiler's formatter wrote it, and a link is only ever a range
  the workspace sent. Colour is painted in the browser over this text.
  """

  @typedoc """
  A range of the source that names something: `from`/`to` are 0-based UTF-8 byte
  offsets (`to` exclusive), `kind` is `"class"` or `"selector"`.
  """
  @type link :: %{required(String.t()) => term()}

  @type segment :: String.t() | {String.t(), String.t(), String.t()}

  @type line :: %{indent: non_neg_integer(), segments: [segment()]}

  @doc """
  The lines of `source`, each with its indent (in columns, for the hanging
  wrap) and its segments: plain text, or `{text, kind, name}` for a link.

  A link that is malformed, empty, out of range, overlaps an earlier one, spans
  a line break or cuts a character in half is dropped and its text stays plain.
  """
  @spec split(String.t(), [link()]) :: [line()]
  def split(source, links \\ []) when is_binary(source) do
    {lines, _offset, _links} =
      source
      |> String.split("\n")
      |> Enum.reduce({[], 0, usable(links, source)}, fn text, {acc, start, links} ->
        stop = start + byte_size(text)
        {here, later} = Enum.split_while(links, fn {from, _, _, _} -> from < stop end)
        line = %{indent: indent(text), segments: segments(text, start, stop, here)}
        {[line | acc], stop + 1, later}
      end)

    Enum.reverse(lines)
  end

  @doc """
  `lines` without the `///` doc comment at the top of a method: the page shows
  the comment as text above the code.
  """
  @spec drop_doc([line()]) :: [line()]
  def drop_doc(lines), do: Enum.drop_while(lines, &doc_line?/1)

  defp doc_line?(%{segments: [text | _]}) when is_binary(text),
    do: String.starts_with?(String.trim_leading(text), "///")

  defp doc_line?(_line), do: false

  @doc "The number of leading spaces of `text`."
  @spec indent(String.t()) :: non_neg_integer()
  def indent(text), do: byte_size(text) - byte_size(String.trim_leading(text, " "))

  defp usable(links, source) when is_list(links) do
    size = byte_size(source)

    links
    |> Enum.flat_map(fn
      %{"from" => from, "to" => to, "kind" => kind, "name" => name}
      when is_integer(from) and is_integer(to) and from >= 0 and to > from and to <= size and
             kind in ["class", "selector"] and is_binary(name) ->
        [{from, to, kind, name}]

      _ ->
        []
    end)
    |> Enum.sort()
    |> Enum.reduce({[], 0}, fn {from, to, _, _} = link, {acc, last} ->
      if from >= last, do: {[link | acc], to}, else: {acc, last}
    end)
    |> elem(0)
    |> Enum.reverse()
  end

  defp usable(_links, _source), do: []

  defp segments(text, start, stop, links) do
    {segments, at} =
      Enum.reduce(links, {[], start}, fn {from, to, kind, name}, {acc, at} ->
        with true <- to <= stop and from >= at,
             before = binary_part(text, at - start, from - at),
             word = binary_part(text, from - start, to - from),
             true <- String.valid?(before) and String.valid?(word) do
          {[{word, kind, name} | prepend(before, acc)], to}
        else
          _ -> {acc, at}
        end
      end)

    text
    |> binary_part(at - start, stop - at)
    |> prepend(segments)
    |> Enum.reverse()
  end

  defp prepend("", acc), do: acc
  defp prepend(text, acc), do: [text | acc]
end
