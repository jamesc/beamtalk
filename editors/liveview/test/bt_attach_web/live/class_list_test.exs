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
      %{name: "shop", dependencies: opts[:direct]},
      opts[:others] || []
    )
  end

  defp shape(groups), do: for(g <- groups, do: {g.level, g.title, g.count})
  defp names(groups, key), do: Enum.find(groups, &(&1.key == key)).rows |> Enum.map(& &1.name)

  defp other(name, kind, origin, package),
    do: %{name: name, to: "/", kind: kind, origin: origin, package: package}

  test "the project is on top under its name, by its folders, then its tests" do
    groups = groups(shop())

    assert shape(groups) == [
             {0, "shop", 9},
             {1, "cart", 2},
             {1, "price", 1},
             {1, "price/tax", 1},
             {1, "Elsewhere", 1},
             {1, "Without a file", 1},
             {1, "Tests", 2},
             {0, "Dependencies", nil},
             {1, "http", 2},
             {1, "mint", 1},
             {1, "yaml", 1},
             {0, "Standard library", 1}
           ]

    assert names(groups, "project") == ["Shop"]
    assert names(groups, "project/cart") == []

    assert names(groups(shop(), open: ["project", "project/cart"]), "project/cart") ==
             ["Basket", "Cart"]

    # What is in a closed package is not on the page.
    assert [{0, "shop", 9}, {0, "Dependencies", nil} | _] =
             shape(groups(shop(), open: ["stdlib"]))
  end

  test "a package has a page, and what is in it has none" do
    pages = for g <- groups(shop()), g.to, do: {g.title, g.to}

    assert pages == [
             {"shop", "/next/package/shop"},
             {"http", "/next/package/http"},
             {"mint", "/next/package/mint"},
             {"yaml", "/next/package/yaml"},
             {"Standard library", "/next/package/stdlib"}
           ]
  end

  test "what is below the tests directory is with the tests, in its folders" do
    open = ["project", "project#tests", "project#tests/cart"]
    groups = groups(shop(), open: open)
    assert {2, "cart", 1} in shape(groups)
    assert names(groups, "project#tests") == ["FakeCart"]
    assert names(groups, "project#tests/cart") == ["CartTest"]

    assert names(groups(shop(), open: open, order: "az"), "project#tests") == [
             "CartTest",
             "FakeCart"
           ]
  end

  test "the packages the project asks for come first, then those they need" do
    below = fn direct ->
      groups(shop(), open: ["package:http"], direct: direct)
      |> shape()
      |> Enum.filter(fn {level, _, _} -> level > 0 end)
    end

    assert below.(["yaml", "http"]) == [
             {1, "http", 2},
             {2, "wire", 1},
             {1, "yaml", 1},
             {1, "Needed by these", nil},
             {1, "mint", 1}
           ]

    # The workspace doesn't say, or what it says is about none of them.
    for direct <- [nil, []] do
      assert below.(direct) == [{1, "http", 2}, {2, "wire", 1}, {1, "mint", 1}, {1, "yaml", 1}]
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

  test "aliases and modules stand in the package they are from, before its tests" do
    others = [
      other("Money", "Type alias", "project", nil),
      other("shop_ffi", "Erlang", "project", nil),
      other("Body", "Type alias", "dependency", "http"),
      other("inets_ffi", "Erlang", "dependency", "native"),
      other("Json", "Type alias", "stdlib", nil)
    ]

    open = ["project", "project#aliases", "package:http", "package:native", "stdlib"]
    groups = groups(shop(), others: others, open: open)

    assert ["Without a file", "Type aliases", "Erlang modules", "Tests", "Dependencies"] =
             for({_, title, _} <- shape(groups), do: title) |> Enum.slice(5, 5)

    assert names(groups, "project#aliases") == ["Money"]
    assert names(groups, "project#modules") == []

    for key <- ["package:http#aliases", "package:native#modules", "stdlib#aliases"],
        do: assert(%{count: 1, open: false} = Enum.find(groups, &(&1.key == key)))
  end

  test "a match says its package if it is not the project's, and its kind if it is no class" do
    others = [
      other("Tariff", "Type alias", "project", nil),
      other("Text", "Type alias", "stdlib", nil),
      other("tcp_ffi", "Erlang", "dependency", "http")
    ]

    [found] = groups(shop(), others: others, filter: "t")
    assert found.count == length(found.rows)

    assert %{
             "Http" => "http",
             "Cart" => nil,
             "CartTest" => nil,
             "Tariff" => "Alias",
             "Text" => "Alias, stdlib",
             "tcp_ffi" => "Erlang, http"
           } = Map.new(found.rows, &{&1.name, &1.note})

    assert [%{rows: [%{name: "Value", note: "stdlib"}]}] = groups(shop(), filter: "value")
  end

  test "a protocol is marked in each order and among the matches" do
    rows = [
      row("Priced", @home <> "/src/priced.bt", "project", "shop", %{"is_protocol" => true})
      | shop()
    ]

    for order <- ["folders", "tree", "az"] do
      %{rows: rows} = rows |> groups(order: order) |> Enum.find(&(&1.key == "project"))

      assert for(%{note: note} = row when note != nil <- rows, do: {row.name, note}) ==
               [{"Priced", "Protocol"}]
    end

    assert [%{rows: [%{name: "Priced", note: "Protocol"}]}] = groups(rows, filter: "priced")
  end

  test "test classes stand by their folders, those that failed first" do
    test = &row(&1, &2, "project", "shop", %{"is_test" => true})

    rows = [
      test.("ShopTest", @home <> "/test/shop_test.bt"),
      test.("CartTest", @home <> "/test/cart/cart_test.bt"),
      test.("BasketTest", @home <> "/test/cart/basket_test.bt"),
      test.("TypedTest", nil),
      %{dep("YamlTest", "yaml", "yaml_test.bt") | "package" => nil}
    ]

    groups = fn filter, closed, failed ->
      places = ClassList.places(rows ++ shop())
      project = %{name: "shop"}
      ClassList.test_groups(rows, places, filter, MapSet.new(closed), project, failed)
    end

    all = groups.("", [], [])
    refute "Failed" in Enum.map(all, & &1.title)
    listed = &Enum.flat_map(&1, fn group -> Enum.map(group.rows, fn row -> row.name end) end)
    assert Enum.sort(listed.(all)) == ~w(BasketTest CartTest ShopTest TypedTest YamlTest)

    assert [%{title: "Failed", count: 2, open: nil} | rest] =
             failed = groups.("", [], ["TypedTest", "CartTest"])

    assert ["CartTest", "TypedTest" | _] = listed.(failed)
    refute "CartTest" in listed.(rest)

    # A folded folder hides its classes, but not the ones that failed.
    folder = Enum.find(all, &(&1.title == "cart")).key
    closed = groups.("", [folder], ["CartTest"])
    assert ["CartTest" | rest] = listed.(closed)
    refute "BasketTest" in rest

    assert [%{key: "found"} = found] = groups.("cart", [folder], ["CartTest"])
    assert hd(found.rows).name == "CartTest"
  end

  test "the groups to open for a class are those it stands in, but not the library" do
    keys = &ClassList.keys_to(ClassList.places(shop()), &1)

    for {class, group} <- [
          {"Tax", "project/price/tax"},
          {"CartTest", "project#tests/cart"},
          {"Frame", "package:http/wire"}
        ],
        do: assert(class in names(groups(shop(), open: keys.(class)), group))

    assert keys.("Value") == []
    assert keys.("Unknown") == []
  end

  test "a folder called elsewhere is not the group of that name" do
    rows = [row("Far", @home <> "/src/elsewhere/far.bt") | shop()]
    groups = groups(rows, open: ["project", "project/elsewhere"])
    assert names(groups, "project/elsewhere") == ["Far"]
    assert [%{open: false, rows: []}] = Enum.filter(groups, &(&1.title == "Elsewhere"))
  end

  test "with only the library there, it is open" do
    assert names(groups([List.last(shop())]), "stdlib") == ["Value"]
  end
end
