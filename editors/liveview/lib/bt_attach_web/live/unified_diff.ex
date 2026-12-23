# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.UnifiedDiff do
  @moduledoc """
  Splits unified-diff text into classified lines (BT-2636), for every screen
  that shows a diff.
  """

  @type line :: %{
          kind: :add | :remove | :context | :hunk | :meta,
          marker: String.t(),
          content: String.t()
        }

  @doc ~S"""
  Parse a verbatim unified-diff string into structured lines for the
  `unified_diff/1` component and `/next`'s Changes. Presentation only: the
  diff text seam (Changes' `present_diff/1`, git's `git_diff/1`) is unchanged — we classify it here at
  render time so add/remove/context/hunk/meta lines can be coloured and the
  marker lifted into a fixed-width gutter.

  Each entry is `%{kind, marker, content}`:
    * `:add`     — a `+` line; marker "+", content is the line WITHOUT the `+`.
    * `:remove`  — a `-` line; marker "-", content without the `-`.
    * `:context` — a ` ` (space-prefixed) line; marker " ".
    * `:hunk`    — an `@@ … @@` header; the whole line is the content.
    * `:meta`    — file headers (`diff --git`, `index`, `--- `, `+++ `, mode
                   changes, `\ No newline…`, etc.); content is the whole line.

  The leading marker is stripped from add/remove/context content so source
  indentation lines up across rows regardless of marker; the marker rides the
  gutter instead. All other content (including any leading whitespace beyond
  the marker) is preserved verbatim. A blank/binary/nil diff yields `[]`.
  """
  @spec parse(String.t() | nil) :: [line()]
  def parse(diff) when is_binary(diff) and diff != "" do
    diff
    # Strip the standard git/diff trailing newline so we don't emit a spurious
    # blank meta row at the bottom; intentional blank context lines are
    # space-prefixed and untouched.
    |> String.trim_trailing("\n")
    |> String.split("\n")
    |> Enum.map(&classify_diff_line/1)
  end

  def parse(_), do: []

  # `--- ` / `+++ ` file headers must be classified as :meta BEFORE the bare
  # `+`/`-` add/remove clauses, since they start with the same character.
  defp classify_diff_line("+++ " <> _ = line), do: %{kind: :meta, marker: "", content: line}
  defp classify_diff_line("--- " <> _ = line), do: %{kind: :meta, marker: "", content: line}
  defp classify_diff_line("@@" <> _ = line), do: %{kind: :hunk, marker: "", content: line}
  defp classify_diff_line("+" <> rest), do: %{kind: :add, marker: "+", content: rest}
  defp classify_diff_line("-" <> rest), do: %{kind: :remove, marker: "-", content: rest}
  defp classify_diff_line(" " <> rest), do: %{kind: :context, marker: " ", content: rest}

  defp classify_diff_line("diff --git" <> _ = line),
    do: %{kind: :meta, marker: "", content: line}

  defp classify_diff_line("index " <> _ = line), do: %{kind: :meta, marker: "", content: line}
  # Everything else (mode lines, `\ No newline at end of file`, blank trailing
  # split fragments, etc.) is neutral metadata.
  defp classify_diff_line(line), do: %{kind: :meta, marker: "", content: line}
end
