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

  describe "clean_path/1 (BT-2668)" do
    test "relativises an absolute build path to a recognisable source root" do
      assert Native.clean_path("/home/james/source/proj/_build/default/deps/http/native/x.erl") ==
               "deps/http/native/x.erl"

      assert Native.clean_path("/opt/app/apps/beamtalk_stdlib/src/y.erl") ==
               "apps/beamtalk_stdlib/src/y.erl"
    end

    test "leaves an already-relative path untouched" do
      assert Native.clean_path("deps/http/native/x.erl") ==
               "deps/http/native/x.erl"
    end

    test "falls back to the basename for an absolute path with no known source root" do
      assert Native.clean_path("/home/james/scratch/foo.erl") == "foo.erl"
    end

    test "returns nil for the absent-path sentinels (no path leak)" do
      assert Native.clean_path(:null) == nil
      assert Native.clean_path(nil) == nil
      assert Native.clean_path("") == nil
    end
  end
end
