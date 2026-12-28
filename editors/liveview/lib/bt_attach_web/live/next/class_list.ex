# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.ClassList do
  @moduledoc """
  The class list of `/next`: which groups there are, what is in each, and how they
  look.

  The project comes first, its test classes in a group of their own, then the
  dependencies by package, the standard library, the type aliases and the Erlang
  modules. In the order *Folders* a project, its tests and a package are divided by
  the folders of their files. Where a class stands is worked out once, when the
  classes are read (`places/1`), and not each time the list is drawn.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [chevron: 1]

  alias BtAttachWeb.ClassTree
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Paths

  @roots ["src", "test"]

  # ── Where a class stands ────────────────────────────────────────────────────

  @doc """
  For each class its `%{part, package, folder}`. `part` is `:project`, `:tests`,
  `:dependency` or `:stdlib`. `folder` is the path of the file's folder below `src`
  or `test`, `nil` for a file directly in it, `:elsewhere` for one that is not in the
  package's directory, and `:no_file` for a class without a file.
  """
  def places(rows) do
    rows
    |> Enum.group_by(&{Code.origin(&1), package(&1)})
    |> Enum.flat_map(fn {{origin, package}, members} ->
      dirs = for row <- members, do: {row, dir(row["source_file"])}
      home = home(for {_row, dir} when is_list(dir) <- dirs, do: dir)

      for {row, dir} <- dirs do
        {top, folder} = below(dir, home)
        test? = row["is_test"] == true or top == "test"
        {row["name"], %{part: part(origin, test?), package: package, folder: folder}}
      end
    end)
    |> Map.new()
  end

  defp part("project", true), do: :tests
  defp part("project", false), do: :project
  defp part("dependency", _test?), do: :dependency
  defp part(_stdlib, _test?), do: :stdlib

  defp package(%{"package" => package}) when is_binary(package) and package != "", do: package
  defp package(_row), do: nil

  defp dir(file) when is_binary(file) and file != "",
    do: file |> String.split(["/", "\\"]) |> Enum.drop(-1)

  defp dir(_none), do: nil

  # The package's directory: the innermost one with a `src` or `test` that holds at
  # least half of the files. So neither a `src` further up, nor one further down, nor
  # a single class from somewhere else is taken for it.
  defp home(dirs) do
    dirs
    |> Enum.frequencies()
    |> Enum.flat_map(fn {dir, count} ->
      for {segment, at} <- Enum.with_index(dir),
          segment in @roots,
          do: {Enum.take(dir, at), count}
    end)
    |> Enum.group_by(&elem(&1, 0), &elem(&1, 1))
    |> Enum.filter(fn {_home, counts} -> 2 * Enum.sum(counts) >= length(dirs) end)
    |> Enum.map(&elem(&1, 0))
    |> Enum.max_by(&length/1, fn -> nil end)
  end

  defp below(nil, _home), do: {nil, :no_file}
  defp below([top | rest], _home) when top in @roots, do: {top, folder(rest)}
  defp below(_dir, nil), do: {nil, nil}

  defp below(dir, home) do
    if List.starts_with?(dir, home) do
      case Enum.drop(dir, length(home)) do
        [top | rest] when top in @roots -> {top, folder(rest)}
        rest -> {nil, folder(rest)}
      end
    else
      {nil, :elsewhere}
    end
  end

  defp folder([]), do: nil
  defp folder(segments), do: Enum.join(segments, "/")

  @doc "Whether the project's own files are in folders."
  def folders?(places),
    do: Enum.any?(places, &match?({_, %{part: :project, folder: f}} when is_binary(f), &1))

  @doc "The orders to choose from, as `{order, label}`: *Folders* where the project has some."
  def orders(places) do
    folders = if folders?(places), do: [{"folders", "Folders"}], else: []
    folders ++ [{"tree", "Tree"}, {"az", "A–Z"}]
  end

  @doc "The order in use: the one that was chosen, or else the first one there is."
  def order(chosen, places) do
    orders = for {order, _label} <- orders(places), do: order
    if chosen in orders, do: chosen, else: hd(orders)
  end

  @doc "The keys of the groups that have to be open to see `class` in the list."
  def keys_to(places, class) do
    case places[class] do
      %{part: :project} = place -> ["project", key("project", place.folder)]
      %{part: :tests} = place -> ["tests", key("tests", place.folder)]
      %{part: :dependency} = place -> package_keys(place)
      _ -> []
    end
  end

  defp package_keys(%{package: package, folder: folder}) do
    key = package_key("dependency", package)
    ["dependency", key, key(key, folder)]
  end

  defp key(key, nil), do: key
  defp key(key, folder), do: "#{key}/#{folder}"

  defp package_key(key, package), do: "#{key}:#{package}"

  # ── The groups ──────────────────────────────────────────────────────────────

  @doc """
  The list as groups, one below the other:
  `%{key, title, level, open, count, rows, error}`. `level` is how deep a group stands
  in others, and `open` is `nil` for one that does not fold. Each row is
  `%{name, depth, to, note}`. A closed group has no rows, and what is below it is left
  out.

  With a filter there is one group, of everything whose name matches. `order` is one
  of `orders/1`, and `direct` the names of the packages that the project itself asks
  for, `nil` if the workspace does not say.
  """
  def groups(rows, places, filter, order, open, direct, others) do
    case String.trim(filter) do
      "" -> all(rows, places, order, open, direct, others)
      query -> [found(rows, places, others, String.downcase(query))]
    end
  end

  defp found(rows, places, others, q) do
    found =
      for(row <- rows, do: %{listed(row["name"], 0) | note: note(places[row["name"]])})
      |> Enum.concat(for row <- Code.other_rows(others), do: %{row | note: other_note(row)})
      |> Enum.filter(&String.contains?(String.downcase(&1.name), q))
      |> Enum.sort_by(&{not String.starts_with?(String.downcase(&1.name), q), &1.name})

    "found"
    |> group("Matches", 0, nil, length(found), fn -> found end)
    |> Map.put(:error, Code.others_error(others))
  end

  defp note(%{part: part, package: package}) when part in [:dependency, :stdlib], do: package
  defp note(_place), do: nil

  defp other_note(%{kind: kind, note: nil}), do: kind
  # Short, so that the row stays on one line.
  defp other_note(%{kind: "Type alias", note: package}), do: "Alias, #{package}"
  defp other_note(%{kind: kind, note: package}), do: "#{kind}, #{package}"

  defp all(rows, places, order, open, direct, others) do
    parts = Enum.group_by(rows, &places[&1["name"]].part)
    # Nothing else to look at is no reason for a list of closed groups.
    open =
      cond do
        parts[:project] -> open
        parts[:tests] -> MapSet.put(open, "tests")
        true -> MapSet.put(open, "stdlib")
      end

    Enum.concat([
      part("project", "This project", 0, parts[:project], places, order, open),
      part("tests", "Tests", 0, parts[:tests], places, order, open),
      dependencies(parts[:dependency], places, order, open, direct),
      part("stdlib", "Standard library", 0, parts[:stdlib], places, library(order), open),
      others("aliases", "Type aliases", others, open, direct),
      others("modules", "Erlang modules", others, open, direct)
    ])
  end

  # The library is one folder, and its tree says something.
  defp library("folders"), do: "tree"
  defp library(order), do: order

  defp part(_key, _title, _level, nil, _places, _order, _open), do: []

  defp part(key, title, level, rows, places, "folders", open) do
    by_folder = Enum.group_by(rows, &places[&1["name"]].folder)
    {direct, folders} = Map.pop(by_folder, nil, [])
    whole = group(key, title, level, open, length(rows), fn -> ordered(direct, "az") end)

    folders =
      for {folder, members} <- Enum.sort_by(folders, &folder_place/1), whole.open do
        group(key(key, folder), folder_title(folder), level + 1, open, length(members), fn ->
          ordered(members, "az")
        end)
      end

    [whole | folders]
  end

  defp part(key, title, level, rows, _places, order, open),
    do: [group(key, title, level, open, length(rows), fn -> ordered(rows, order) end)]

  defp folder_place({folder, _members}) when is_binary(folder), do: {0, folder}
  defp folder_place({:elsewhere, _members}), do: {1, ""}
  defp folder_place({:no_file, _members}), do: {2, ""}

  defp folder_title(:elsewhere), do: "Elsewhere"
  defp folder_title(:no_file), do: "Without a file"
  defp folder_title(folder), do: folder

  defp dependencies(nil, _places, _order, _open, _direct), do: []

  defp dependencies(rows, places, order, open, direct) do
    whole = group("dependency", "Dependencies", 0, open, length(rows), fn -> [] end)

    below =
      packages("dependency", Enum.group_by(rows, &places[&1["name"]].package), direct, fn
        key, title, members -> part(key, title, 1, members, places, order, open)
      end)

    if whole.open, do: [whole | below], else: [whole]
  end

  # The packages the project asks for, then those that came with them.
  defp packages(key, by_package, direct, show) do
    {asked, came_along} =
      by_package
      |> Enum.sort_by(fn {package, _rows} -> {package == nil, package} end)
      |> Enum.split_with(fn {package, _rows} -> direct == nil or package in direct end)

    show = fn {package, rows} ->
      show.(package_key(key, package), package || "Package unknown", rows)
    end

    # Under a heading of their own only if there is something above it.
    heading =
      if asked != [] and came_along != [],
        do: [group(key <> ":", "Needed by these", 1, nil, nil, fn -> [] end)],
        else: []

    Enum.flat_map(asked, show) ++ heading ++ Enum.flat_map(came_along, show)
  end

  # The type aliases and the Erlang modules are read when their group is opened.
  defp others(key, title, others, open, direct) do
    {rows, count, error} =
      case others[key] do
        {:ok, rows} -> {rows, length(rows), nil}
        {:error, message} -> {[], nil, message}
        nil -> {[], nil, nil}
      end

    by_origin = Enum.group_by(rows, & &1.origin)
    sorted = &Enum.sort_by(&1, fn row -> row.name end)

    whole =
      key
      |> group(title, 0, open, count, fn -> sorted.(by_origin["project"] || []) end)
      |> Map.put(:error, error)

    packages =
      packages(key, Enum.group_by(by_origin["dependency"] || [], & &1.note), direct, fn
        key, title, rows ->
          rows = for row <- rows, do: %{row | note: nil}
          [group(key, title, 1, open, length(rows), fn -> sorted.(rows) end)]
      end)

    library =
      for rows <- List.wrap(by_origin["stdlib"] && [by_origin["stdlib"]]),
          do:
            group("stdlib-" <> key, "Standard library", 1, open, length(rows), fn ->
              sorted.(rows)
            end)

    if whole.open, do: [whole | packages ++ library], else: [whole]
  end

  defp group(key, title, level, open, count, rows) do
    open = open && MapSet.member?(open, key)
    rows = if open == false, do: [], else: rows.()
    %{key: key, title: title, level: level, open: open, count: count, rows: rows, error: nil}
  end

  defp ordered(rows, "az"),
    do: rows |> Enum.sort_by(& &1["name"]) |> Enum.map(&listed(&1["name"], 0))

  defp ordered(rows, _tree),
    do: for({row, depth} <- ClassTree.hierarchy_rows(rows), do: listed(row["name"], depth))

  defp listed(class, depth), do: %{name: class, depth: depth, to: Paths.class(class), note: nil}

  # ── On the page ─────────────────────────────────────────────────────────────

  attr :rows, :list, required: true
  attr :places, :map, required: true
  attr :filter, :string, required: true
  attr :chosen, :string, required: true, doc: "the order that was chosen, or `nil`"
  attr :open, MapSet, required: true
  attr :direct, :list, required: true, doc: "as of `groups/7`"
  attr :others, :map, required: true
  attr :shown, :string, required: true, doc: "the address of the row that is on the page"

  @doc "The groups of the list."
  def list(assigns) do
    assigns =
      assign(
        assigns,
        :groups,
        groups(
          assigns.rows,
          assigns.places,
          assigns.filter,
          order(assigns.chosen, assigns.places),
          assigns.open,
          assigns.direct,
          assigns.others
        )
      )

    ~H"""
    <div
      :for={group <- @groups}
      class={["group", group.level > 0 && "below"]}
      style={"--l:#{group.level}"}
    >
      <h2 class="head">
        <span :if={group.open == nil}>
          {group.title} <span :if={group.count} class="tally">{group.count}</span>
        </span>
        <button
          :if={group.open != nil}
          type="button"
          class="fold"
          phx-click="toggle_group"
          phx-value-key={group.key}
          aria-expanded={to_string(group.open)}
        >
          <.chevron />{group.title} <span :if={group.count} class="tally">{group.count}</span>
        </button>
      </h2>
      <.link
        :for={row <- group.rows}
        patch={row.to}
        class={["item", row.to == @shown && "on"]}
        style={"--d:#{row.depth}"}
      >
        {row.name} <span :if={row.note} class="note">{row.note}</span>
      </.link>
      <p :if={group.key == "found" and group.rows == [] and group.error == nil} class="mute pad">
        Nothing matches.
      </p>
      <p
        :if={group.key in ["aliases", "modules"] and group.open and group.count == 0}
        class="mute pad"
      >
        None.
      </p>
      <p :if={group.open != false and group.error} class="trouble" role="alert">{group.error}</p>
    </div>
    """
  end
end
