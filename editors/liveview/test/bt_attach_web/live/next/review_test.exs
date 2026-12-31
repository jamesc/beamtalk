# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.ReviewTest do
  use ExUnit.Case, async: true

  import Phoenix.LiveViewTest

  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Review

  @rows [
    %{"name" => "TestCase", "superclass" => "Value"},
    %{"name" => "SharedTest", "superclass" => "TestCase"},
    %{"name" => "OrderTest", "superclass" => "SharedTest"},
    %{"name" => "Order", "superclass" => "Value"},
    %{"name" => "Stock", "superclass" => "Value"}
  ]

  defp change(class, selector, diff \\ "- one\n+ two\n", over \\ []) do
    Map.merge(
      %{
        key: "#{class} #{over[:side]} #{selector} #{over[:what]}",
        class: class,
        selector: selector,
        side: "instance",
        what: nil,
        was: nil,
        files: ["src/#{class}.bt"],
        savable: true,
        hidden_with: nil,
        lines: Changes.diff_lines("--- a/f\n+++ b/f\n@@ -1,1 +1,1 @@\n" <> diff)
      },
      Map.new(over)
    )
  end

  defp code(changes), do: Review.sort(changes, @rows).code
  defp kinds(changes), do: changes |> code() |> Enum.map(& &1.kind)

  test "what the workspace says about a difference stays in it" do
    kinds = &Enum.map(Changes.diff_lines(&1), fn line -> {line.kind, line.text} end)

    assert kinds.("@@ line 9 @@\n+ a\n@@ line 20 @@\n+ b\n@@ 7 more lines are not shown @@\n") ==
             [add: "a", hunk: "@@ line 20 @@", add: "b", note: "7 more lines are not shown"]

    assert kinds.("@@ the line break at the end is gone @@\n") ==
             [note: "the line break at the end is gone"]

    assert kinds.("+ @@ 1 more line is not shown @@\n") == [add: "@@ 1 more line is not shown @@"]
  end

  test "what doesn't show is spelled out" do
    texts = &Enum.map(Changes.diff_lines(&1), fn line -> line.text end)
    assert texts.("+ a\u202Eb\u200B\n  c\r\n") == ["a⟨U+202E⟩b⟨U+200B⟩", "c⟨U+000D⟩"]
    # A file from Windows has one at each line.
    assert texts.("- a\r\n+ b\r\n") == ["a", "b"]
  end

  test "one change is just that change" do
    assert [%{kind: :one, below: 0}] = code([change("Order", "total")])
    assert Review.sort([change("OrderTest", "testA")], @rows).code == []
    assert Review.sort([], @rows) == %{code: [], tests: []}
  end

  test "several changes of a class are together, what is removed or renamed first" do
    changes = [
      change("Stock", "a", "+ a\n"),
      change("Order", "b", "+ b\n"),
      change("Stock", "c", "+ c\n"),
      change("Order", "d", "", what: "Method removed")
    ]

    assert [%{class: "Order", changes: [%{selector: "d"}, %{selector: "b"}]}, %{class: "Stock"}] =
             code(changes)
  end

  test "tests are apart, also those only inherited, and a class that is gone is not" do
    changes = [
      change("OrderTest", "testA", "+ a\n"),
      change("Order", "a", "+ b\n"),
      change("SharedTest", "testB", "+ c\n"),
      change("GoneTest", nil, "", what: "Class removed")
    ]

    sorted = Review.sort(changes, @rows)
    assert ["GoneTest", "Order"] = Enum.map(sorted.code, &hd(&1.changes).class)
    assert ["OrderTest", "SharedTest"] = Enum.map(sorted.tests, &hd(&1.changes).class)
  end

  test "the same edit is shown once, and each class says that it is not all" do
    changes = [change("Order", "a"), change("Stock", "a"), change("Order", "b", "+ b\n")]

    assert [%{kind: :one, below: 1}, %{kind: :same, selector: "a", whole: true} = same] =
             code(changes)

    assert Enum.map(same.changes, & &1.class) == ["Order", "Stock"]
  end

  test "an edit is the same whatever is around it, and then only the edit is shown" do
    changes = [
      change("Order", "a", "  x\n- one\n+ two\n  y\n- three\n"),
      change("Stock", "b", "- one\n+ two\n  z\n- three\n")
    ]

    assert [%{kind: :same, whole: false, selector: nil, lines: lines}] = code(changes)
    assert Enum.map(lines, & &1.kind) == [:remove, :add, :hunk, :remove]
  end

  test "an edit is not the same when anything else changed" do
    edit = change("Order", "a")

    for other <- [
          change("Stock", "a", "- one\n+ two\n+ three\n"),
          change("Stock", "a", "- one\n+  two\n"),
          change("Stock", "a", "- one\n  x\n+ two\n"),
          change("Stock", "a", "+ two\n- one\n"),
          # What it says in its row would not be said.
          change("Stock", "a", "- one\n+ two\n", savable: false),
          change("Stock", nil, "- one\n+ two\n", what: "Class redefined")
        ] do
      refute :same in kinds([edit, other])
    end

    # A rename has the new name, whether the edit was made after it or before.
    for {class, selector, was} <- [
          {"Stock", "a", "z"},
          {"Stock", "z", "a"},
          {"New", nil, "Stock"}
        ] do
      renamed = change(class, selector, "", what: "Renamed from #{was}", was: was)
      refute :same in kinds([edit, change("Stock", "a"), renamed])
    end
  end

  test "it is not said that nothing else changed when a rename writes to one of the files" do
    edits = [change("Order", "a"), change("Stock", "a")]

    for {over, renamed} <- [
          {[class: "Other", files: ["src/Other.bt", "/work/shop/src/Stock.bt"]], true},
          {[class: "Stock", files: []], true},
          {[class: "Other", files: ["src/Other.bt"]], false},
          {[class: "Other", files: ["src/BigStock.bt"]], false},
          # Moved, not renamed: no method changes.
          {[class: "Stock", selector: nil, was: "Stock"], false}
        ] do
      rename = change("Other", "n", "", [what: "Renamed from o", was: "o"] ++ over)
      rows = [%{"name" => "Stock", "source_file" => "/work/shop/src/Stock.bt"} | @rows]
      sorted = Review.sort([rename | edits], rows)
      assert [renamed] == for(%{kind: :same} = same <- sorted.code, do: same.renamed)
    end
  end

  test "a class method is another method than the instance method of that name" do
    changes = [change("Order", "a"), change("Order", "a", "- one\n+ two\n", side: "class")]
    assert [%{kind: :same, changes: [_, _]}] = code(changes)
  end

  test "an edit in methods with different names is called by a line that says something" do
    page = fn diff ->
      changes = [change("Order", "a", diff), change("Stock", "b", diff)]

      changes =
        for c <- changes,
            do: Map.merge(c, %{by: "Agent", undo: nil, to: "/", name: "n", turns: []})

      args = %{changes: changes, rows: @rows, closed: MapSet.new(), role: :owner}
      render_component(&Review.list/1, args)
    end

    assert page.("+ \n+ two\n") =~ ~s(<span class="mono">two</span>)
    assert page.("- one\n+ \n") =~ ~s(<span class="mono">one</span>)
    assert page.("+ \n") =~ ~s(<span class="mono">Empty lines</span>)
  end

  test "code and tests do not share an edit" do
    sorted = Review.sort([change("Order", "a"), change("OrderTest", "a")], @rows)
    assert [%{kind: :one}] = sorted.code
    assert [%{kind: :one}] = sorted.tests
  end

  test "undoing one place of an edit does not move it" do
    b = fn class -> change(class, "b", "- x\n+ y\n") end
    all = [b.("Order"), b.("Stock"), b.("Gone"), change("Order", "a"), change("Stock", "a")]

    for changes <- [all, tl(all)] do
      assert ["a", "b"] = for(%{kind: :same, selector: selector} <- code(changes), do: selector)
    end
  end

  test "every change is in exactly one place" do
    changes =
      for class <- ~w(Order Stock OrderTest SharedTest Gone),
          {selector, diff, over} <- [
            {"a", "- one\n+ two\n", []},
            {"b", "+ new in #{class}\n", []},
            {"c", "", [what: "Method removed"]},
            {"d", "- one\n+ two\n", [savable: false]},
            {"e", "  x\n- one\n+ two\n", []},
            {nil, "", [what: "Renamed from Old"]}
          ],
          do: change(class, selector, diff, over)

    sorted = Review.sort(changes, @rows)
    shown = for group <- sorted.code ++ sorted.tests, change <- group.changes, do: change.key
    assert Enum.sort(shown) == changes |> Enum.map(& &1.key) |> Enum.sort()
    assert Review.keys(sorted) == Enum.uniq(Review.keys(sorted))
  end
end
