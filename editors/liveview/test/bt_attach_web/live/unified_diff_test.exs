# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.UnifiedDiffTest do
  @moduledoc """
  Unit tests for `UnifiedDiff.parse/1` (BT-2636) — the presentation-only
  classifier that turns a verbatim unified-diff string into structured lines for a page.
  Pure: no LiveView, no workspace.

  Covers the acceptance criteria: classifies add/remove/context/hunk/meta;
  handles empty/binary; preserves content (including leading whitespace) with the
  +/-/space marker lifted into the gutter.
  """
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.UnifiedDiff

  test "empty / nil / binary diffs yield no lines" do
    assert UnifiedDiff.parse("") == []
    assert UnifiedDiff.parse(nil) == []
    # A non-binary value (defensive) degrades to [].
    assert UnifiedDiff.parse(123) == []
  end

  test "classifies add / remove / context lines and strips the marker into the gutter" do
    diff = " unchanged\n+added line\n-removed line"

    assert [
             %{kind: :context, marker: " ", content: "unchanged"},
             %{kind: :add, marker: "+", content: "added line"},
             %{kind: :remove, marker: "-", content: "removed line"}
           ] = UnifiedDiff.parse(diff)
  end

  test "classifies hunk headers and file-header meta lines" do
    diff =
      "diff --git a/x.bt b/x.bt\n" <>
        "index 111..222 100644\n" <>
        "--- a/x.bt\n" <>
        "+++ b/x.bt\n" <>
        "@@ -1,3 +1,4 @@ Foo class >> bar"

    parsed = UnifiedDiff.parse(diff)

    kinds = Enum.map(parsed, & &1.kind)
    assert kinds == [:meta, :meta, :meta, :meta, :hunk]

    # The `--- ` / `+++ ` headers must NOT be mis-read as remove/add lines.
    assert Enum.at(parsed, 2) == %{kind: :meta, marker: "", content: "--- a/x.bt"}
    assert Enum.at(parsed, 3) == %{kind: :meta, marker: "", content: "+++ b/x.bt"}

    hunk = List.last(parsed)
    assert hunk.kind == :hunk
    assert hunk.content == "@@ -1,3 +1,4 @@ Foo class >> bar"
  end

  test "a changed line that looks like a file header is a changed line" do
    file = "diff --git a/x b/x\n--- a/x\n+++ b/x\n@@ -1 +1 @@\n--- old\n+++ new\n"
    parsed = UnifiedDiff.parse(file <> file)

    kinds = [:meta, :meta, :meta, :hunk, :remove, :add]
    assert Enum.map(parsed, & &1.kind) == kinds ++ kinds
    assert Enum.map(Enum.slice(parsed, 4, 2), & &1.content) == ["-- old", "++ new"]
  end

  test "preserves leading whitespace in content (only the marker is stripped)" do
    # A real method diff line: marker, then the source's own indentation.
    diff = "+    parseEtfBinary: bin offset: off size: sz acc: acc =>"

    assert [
             %{
               kind: :add,
               marker: "+",
               content: "    parseEtfBinary: bin offset: off size: sz acc: acc =>"
             }
           ] =
             UnifiedDiff.parse(diff)
  end

  test "an empty added/removed line keeps an empty content (just the marker)" do
    assert [
             %{kind: :add, marker: "+", content: ""},
             %{kind: :remove, marker: "-", content: ""}
           ] = UnifiedDiff.parse("+\n-")
  end

  test "no-newline marker and mode lines fall back to neutral meta" do
    diff =
      "old mode 100644\n" <>
        "new mode 100755\n" <>
        "\\ No newline at end of file"

    assert Enum.all?(UnifiedDiff.parse(diff), &(&1.kind == :meta))
  end
end
