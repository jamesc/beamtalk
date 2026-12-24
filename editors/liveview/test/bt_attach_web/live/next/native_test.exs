# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.NativeTest do
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Next.Native

  defp text(lines) do
    Enum.map_join(lines, "\n", fn line ->
      Enum.map_join(line.segments, fn
        {:token, _kind, text} -> text
        text -> text
      end)
    end)
  end

  defp tokens(lines), do: for(l <- lines, {:token, kind, text} <- l.segments, do: {kind, text})

  test "comments, strings and reserved words are marked, and the text stays as it is" do
    source = ~S'''
    %% Größe — "not a string"
    size(X) when X > 0 ->
        case X of
            1 -> "é one"; % last
            $a -> 'case'
        end.
    '''

    lines = Native.lines(source)
    assert text(lines) == source

    assert tokens(lines) == [
             {"comment", ~s(%% Größe — "not a string")},
             {"keyword", "when"},
             {"keyword", "case"},
             {"keyword", "of"},
             {"string", ~s("é one")},
             {"comment", "% last"},
             {"string", "$a"},
             {"keyword", "end"}
           ]

    assert Enum.map(lines, & &1.indent) == [0, 0, 4, 8, 8, 4, 0]
  end

  test "a string over several lines is marked on each of them" do
    source = "x() ->\n  \"one\n\n   two\"."
    lines = Native.lines(source)

    assert text(lines) == source
    assert tokens(lines) == [{"string", "\"one"}, {"string", "   two\""}]
  end

  test "one clause is coloured too, and text that is not Erlang is left plain" do
    assert [{"keyword", "of"} | _] = tokens(Native.lines("f(X) -> of_, of;"))
    assert tokens(Native.lines("f(\"never closed")) == []
    assert text(Native.lines("f(\"never closed\n x")) == "f(\"never closed\n x"
  end
end
