# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.ClassListTest do
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Next.ClassList

  # The home directory has a `src` of its own, as many have.
  @home "/home/me/src/shop"

  defp row(name, file, origin \\ "project", package \\ "shop", more \\ %{}) do
    Map.merge(
      %{
        "name" => name,
        "superclass" => "Value",
        "source_file" => file,
        "source_origin" => origin,
        "package" => package
      },
      more
    )
  end

  defp dep(name, package, path),
    do: row(name, "#{@home}/_build/deps/#{package}/src/#{path}", "dependency", package)

  defp shop do
    [
      row("Shop", @home <> "/src/shop.bt"),
      row("Cart", @home <> "/src/cart/cart.bt"),
      row("Basket", @home <> "/src/cart/basket.bt"),
      row("Tax", @home <> "/src/price/tax/tax.bt"),
      row("Price", @home <> "/src/price/price.bt"),
      row("CartTest", @home <> "/test/cart/cart_test.bt", "project", "shop", %{"is_test" => true}),
      row("FakeCart", @home <> "/test/fake_cart.bt"),
      row("Scratch", "/tmp/scratch.bt"),
      row("Typed", nil),
      dep("Yaml", "yaml", "yaml.bt"),
      dep("Http", "http", "http.bt"),
      dep("Frame", "http", "wire/frame.bt"),
      dep("Mint", "mint", "mint.bt"),
      row("Value", nil, "stdlib", "stdlib")
    ]
  end

  defp groups(rows, opts \\ []) do
    places = ClassList.places(rows)

    ClassList.groups(
      rows,
      places,
      opts[:filter] || "",
      ClassList.order(opts[:order], places),
      MapSet.new(opts[:open] || ["project"]),
      opts[:direct],
      opts[:others]
    )
  end

  defp shape(groups), do: for(g <- groups, do: {g.level, g.title, g.count})
  defp names(groups, key), do: Enum.find(groups, &(&1.key == key)).rows |> Enum.map(& &1.name)

  test "a project with folders is shown by them, closed, its tests and packages apart" do
    groups = groups(shop())

    assert shape(groups) == [
             {0, "This project", 7},
             {1, "cart", 2},
             {1, "price", 1},
             {1, "price/tax", 1},
             {1, "Elsewhere", 1},
             {1, "Without a file", 1},
             {0, "Tests", 2},
             {0, "Dependencies", 4},
             {0, "Standard library", 1},
             {0, "Type aliases", nil},
             {0, "Erlang modules", nil}
           ]

    assert names(groups, "project") == ["Shop"]
    assert names(groups, "project/cart") == []

    assert names(groups(shop(), open: ["project", "project/cart"]), "project/cart") ==
             ["Basket", "Cart"]
  end

  test "what is below the tests directory is with the tests, in its folders" do
    groups = groups(shop(), open: ["tests", "tests/cart"])
    assert names(groups, "tests") == ["FakeCart"]
    assert names(groups, "tests/cart") == ["CartTest"]

    assert names(groups(shop(), open: ["tests"], order: "az"), "tests") == [
             "CartTest",
             "FakeCart"
           ]
  end

  test "the packages the project asks for come first, then those they need" do
    open = ["dependency", "dependency:http"]
    below = &(groups(shop(), &1) |> shape() |> Enum.filter(fn {level, _, _} -> level > 0 end))

    assert below.(open: open, direct: ["yaml", "http"]) == [
             {1, "http", 2},
             {2, "wire", 1},
             {1, "yaml", 1},
             {1, "Needed by these", nil},
             {1, "mint", 1}
           ]

    # The workspace doesn't say, or what it says is about none of them.
    for direct <- [nil, []] do
      assert [{1, "http", 2}, {2, "wire", 1}, {1, "mint", 1}, {1, "yaml", 1}] =
               below.(open: open, direct: direct)
    end
  end

  test "without folders there is no such order, and one that was chosen is kept" do
    flat = [row("B", @home <> "/src/b.bt", "project", "shop", %{"superclass" => "Z"})]
    flat = [row("Z", @home <> "/src/z.bt") | flat]

    assert ClassList.orders(ClassList.places(flat)) == [{"tree", "Tree"}, {"az", "A–Z"}]
    assert names(groups(flat), "project") == ["Z", "B"]
    assert names(groups(flat, order: "az"), "project") == ["B", "Z"]
    assert ClassList.order("az", ClassList.places(shop())) == "az"
    assert ClassList.order(nil, ClassList.places(shop())) == "folders"
    assert ClassList.order("folders", ClassList.places(flat)) == "tree"
  end

  test "a project in one folder still has it, and paths may be relative or from Windows" do
    folder = &ClassList.places(&1)["Cart"].folder
    assert folder.([row("Cart", @home <> "/src/cart/cart.bt")]) == "cart"
    assert folder.([row("Cart", "src/cart/cart.bt")]) == "cart"
    assert folder.([row("Cart", "C:\\src\\shop\\src\\cart\\cart.bt")]) == "cart"
    assert folder.([row("Cart", "/tmp/cart.bt")]) == nil
  end

  test "a match names its package if it is not the project's" do
    [found] = groups(shop(), filter: "t")
    notes = Map.new(found.rows, &{&1.name, &1.note})
    assert found.count == length(found.rows)
    assert %{"Http" => "http", "Cart" => nil, "CartTest" => nil} = notes
  end

  test "the aliases and modules of dependencies are by package too" do
    other = &%{name: &1, depth: 0, to: "/", kind: "Type alias", note: &3, origin: &2}

    others = %{
      "aliases" =>
        {:ok,
         [
           other.("Mine", "project", nil),
           other.("Body", "dependency", "http"),
           other.("Json", "stdlib", nil)
         ]}
    }

    groups = groups([], others: others, open: ["aliases", "aliases:http"])

    assert [{0, "Type aliases", 3}, {1, "http", 1}, {1, "Standard library", 1}] =
             groups |> shape() |> Enum.take(3)

    assert names(groups, "aliases") == ["Mine"]
    assert [%{name: "Body", note: nil}] = Enum.find(groups, &(&1.key == "aliases:http")).rows

    assert [%{rows: [%{note: "Alias, http"}]}] = groups([], others: others, filter: "body")
  end

  test "only tests, or only the library: that group is open" do
    tests = Enum.filter(shop(), &(&1["name"] in ["CartTest", "FakeCart"]))
    assert "FakeCart" in names(groups(tests), "tests")
    assert names(groups([List.last(shop())]), "stdlib") == ["Value"]
  end
end
