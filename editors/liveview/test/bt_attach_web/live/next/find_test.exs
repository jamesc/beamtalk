# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.FindTest do
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Find

  defp class(name, selectors \\ [], origin \\ "project"),
    do: %{
      "name" => name,
      "source_origin" => origin,
      "methods" => Enum.map(selectors, &%{"selector" => &1, "class_side" => false})
    }

  defp found(classes, query),
    do: classes |> Find.index() |> Find.hits(query) |> Enum.map(& &1.label)

  describe "hits/2" do
    test "finds a name by the beginnings of its words" do
      classes = [class("FactoryStore"), class("Offset"), class("StoreError")]

      for query <- ["factory store", "FactStore", "stor fact", "FS", "toryst"],
          do: assert(["FactoryStore" | _] = found(classes, query))

      assert found([class("Account", ["at:put:"])], "a pu") == ["at:put:"]
      assert found(classes, "fact error") == []
      assert found(classes, ":") == []

      # All capitals are the first letters of words, or a word by themselves.
      json = [class("JavaScriptObjectNames"), class("Ejsonite"), class("ValueFromJSON")]
      assert found(json, "JSON") == ~w(ValueFromJSON JavaScriptObjectNames Ejsonite)
      assert found(classes, " ") == []
    end

    test "looks in one package when the name is typed with it" do
      from = fn name, package -> Map.put(class(name, ["parse"]), "package", package) end
      classes = [from.("Parser", "json"), from.("ParserError", "json"), from.("XmlParser", "xml")]

      assert found(classes, "json@Parser") == ["Parser", "ParserError"]
      assert found(classes, " json@par") == ["Parser", "ParserError"]
      assert found(classes, "yaml@Parser") == []
      refute "parse:" in found(classes, "json@parse:")
      assert found(classes, "json@") == []
    end

    test "takes the words in any order, those in their own order first" do
      classes = [class("StoreOfFactoryRuns"), class("RunFactoryStore")]
      assert found(classes, "store run factory") == ["RunFactoryStore", "StoreOfFactoryRuns"]
      assert found(classes, "factory run") == ["StoreOfFactoryRuns", "RunFactoryStore"]
      assert found(classes, "run factory") == ["RunFactoryStore", "StoreOfFactoryRuns"]
    end

    test "puts the project before what it uses, and that before the standard library" do
      classes = [class("ChangeEntry", ["withDiff:"], "stdlib"), class("Account", ["withdraw:"])]
      assert found(classes, "withd") == ["withdraw:", "withDiff:"]

      classes = [class("Listed", [], "stdlib"), class("ListOfUsed", [], "dependency")]

      assert found(classes ++ [class("ListOfOurOwn")], "list") ==
               ~w(ListOfOurOwn ListOfUsed Listed)
    end

    test "ranks type aliases and Erlang modules by where they are from, too" do
      others = %{
        "aliases" =>
          {:ok,
           for {name, origin} <- [{"ListedKind", "stdlib"}, {"ListKind", "project"}] do
             Code.other(%{"source_origin" => origin}, name, "/" <> name, "Type alias")
           end}
      }

      index = Find.index([class("Listed", ["listAll"], "stdlib")]) ++ Find.other_index(others)
      labels = index |> Find.hits("list") |> Enum.map(& &1.label)
      assert labels == ["ListKind", "Listed", "ListedKind", "listAll"]
    end

    test "a protocol is said to be one" do
      index = Find.index([class("Printable"), class("Printer")], MapSet.new(["Printable"]))
      notes = for hit <- Find.hits(index, "print"), do: {hit.label, hit.note}
      assert Enum.sort(notes) == [{"Printable", "Protocol"}, {"Printer", "Class"}]
    end

    test "each typed word needs a word of its own" do
      assert found([class("Store")], "st st") == []
      assert found([class("Store")], "SS") == []
      assert found([class("StoreState")], "SS") == ["StoreState"]
    end

    test "puts classes before methods, and the exact name before all" do
      stores = for n <- 1..20, do: "store#{n}"
      classes = [class("FactoryStore", ["store" | stores])]
      assert ["store", "FactoryStore" | _] = found(classes, "store")
      assert ["FactoryStore" | _] = found(classes, "stor")
    end
  end
end
