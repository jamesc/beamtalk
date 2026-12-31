# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.ClassList do
  @moduledoc """
  The list on the left of the Code view of `/next`: which groups there are, what is in
  each, and how they look. The Tests view has the test classes of it (`test_groups/6`).

  The package comes first and what kind of thing it is second. The project is on top
  under its name, then the dependencies, each under its own, then the standard library.
  All are built in the same way: the classes, in the order *Folders* by the folders of
  their files, then the type aliases, the Erlang modules and the tests, where there are
  any. Only the matches of the filter mix packages, and there each row says which one it
  is from.

  Where a class stands is worked out once, when the classes are read (`places/1`), and
  not each time the list is drawn.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [chevron: 1, words: 1]

  alias BtAttachWeb.ClassTree
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Paths

  @roots ["src", "test"]

  # ── Where a class stands ────────────────────────────────────────────────────

  @doc """
  For each class its `%{package, test?, folder}`. `package` is `:project`, `:stdlib` or
  the name of a dependency (`nil` if the workspace can't tell). `folder` is the path of
  the file's folder below `src` or `test`, `nil` for a file directly in it, `:elsewhere`
  for one that is not in the package's directory, and `:no_file` for a class without a
  file.
  """
  def places(rows) do
    rows
    |> Enum.group_by(&package(Code.origin(&1), &1["package"]))
    |> Enum.flat_map(fn {package, members} ->
      dirs = for row <- members, do: {row, dir(row["source_file"])}
      home = home(for {_row, dir} when is_list(dir) <- dirs, do: dir)

      for {row, dir} <- dirs do
        {top, folder} = below(dir, home)
        test? = row["is_test"] == true or top == "test"
        # The library is one folder, and its files are not at hand.
        folder = if package == :stdlib, do: nil, else: folder
        {row["name"], %{package: package, test?: test? and package != :stdlib, folder: folder}}
      end
    end)
    |> Map.new()
  end

  defp package("project", _name), do: :project
  defp package("dependency", name) when is_binary(name) and name != "", do: name
  defp package("dependency", _none), do: nil
  defp package(_stdlib, _name), do: :stdlib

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
    do:
      Enum.any?(
        places,
        &match?({_, %{package: :project, test?: false, folder: f}} when is_binary(f), &1)
      )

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

  @doc """
  The keys of the groups that have to be open to see `class` in the list. The library
  is left alone: a step to a class like `Object` would unfold all of it.
  """
  def keys_to(places, class) do
    case places[class] do
      %{package: package, folder: folder} = place when package != :stdlib ->
        key = package_key(package)
        within = if place.test?, do: key <> "#tests", else: key
        [key, within, folder_key(within, folder)]

      _ ->
        []
    end
  end

  @doc "The key of the group of the package `name`."
  def key_of(name, project), do: name |> named(project) |> package_key()

  @doc "How many classes the list has for the package `name`."
  def count(places, name, project) do
    package = named(name, project)
    Enum.count(places, fn {_class, place} -> place.package == package end)
  end

  defp named("stdlib", _project), do: :stdlib
  defp named(name, %{name: name}), do: :project
  defp named(name, _project), do: name

  defp package_key(:project), do: "project"
  defp package_key(:stdlib), do: "stdlib"
  defp package_key(name), do: "package:#{name}"

  defp folder_key(key, nil), do: key
  # No folder has this key, also not one that is called `elsewhere`.
  defp folder_key(key, special) when is_atom(special), do: "#{key}//#{special}"
  defp folder_key(key, folder), do: "#{key}/#{folder}"

  # ── The groups ──────────────────────────────────────────────────────────────

  @doc """
  The list as groups, one below the other: `%{key, title, to, level, open, count, rows}`.
  `to` is the page of a package, `nil` for a group that is none. `level` is how deep a
  group stands in others, and `open` is `nil` for a heading that does not fold. Each row
  is `%{name, depth, to, note}`. A closed group has no rows, and what is below it is left
  out.

  With a filter there is one group, of everything whose name matches. `order` is one of
  `orders/1`, `project` is `Workspace.project/0`, and `others` are the rows of the type
  aliases and the Erlang modules (`Code.other/4`).
  """
  def groups(rows, places, filter, order, open, project, others) do
    case String.trim(filter) do
      "" -> packages(rows, places, order, open, project, others)
      query -> [found(rows, places, others, String.downcase(query))]
    end
  end

  @doc """
  The test classes `rows` as groups like those of `groups/7`, by the folders of their files.
  Those of `failed` stand in a group of their own on top. `closed` has the keys of the
  groups that are folded: the others are open.
  """
  def test_groups(rows, places, filter, closed, project, failed) do
    case String.trim(filter) do
      "" ->
        {bad, rest} = Enum.split_with(rows, &(&1["name"] in failed))

        top =
          if bad == [],
            do: [],
            else: [group("failed", "Failed", 0, nil, length(bad), fn -> ordered(bad, "az") end)]

        top ++ test_packages(rest, places, closed, project)

      query ->
        group = found(rows, places, [], String.downcase(query))
        [%{group | rows: Enum.sort_by(group.rows, &(&1.name not in failed))}]
    end
  end

  # The project first, then the others by name.
  defp test_packages(rows, places, closed, project) do
    rows
    |> Enum.group_by(&places[&1["name"]].package)
    |> Enum.sort_by(fn {package, _members} -> {package != :project, to_string(package)} end)
    |> Enum.flat_map(fn {package, members} ->
      key = package_key(package)
      folders = for row <- members, do: folder_key(key, places[row["name"]].folder)
      open = MapSet.difference(MapSet.new([key | folders]), closed)
      {top, folders} = classes(key, 0, members, places, "folders", open)

      title =
        if package == :project,
          do: project[:name] || "This project",
          else: package || "Package unknown"

      nest(group(key, title, 0, open, length(members), top), folders)
    end)
  end

  defp found(rows, places, others, q) do
    classes =
      for row <- rows,
          do: %{listed(row, 0) | note: note(kind(row), places[row["name"]].package)}

    others =
      for row <- others,
          do: %{listed(row, 0) | note: note(row.kind, package(row.origin, row.package))}

    found =
      (classes ++ others)
      |> Enum.filter(&String.contains?(String.downcase(&1.name), q))
      |> Enum.sort_by(&{not String.starts_with?(String.downcase(&1.name), q), &1.name})

    group("found", "Matches", 0, nil, length(found), fn -> found end)
  end

  # What a match is, if not a class, and whose, if not the project's. Short, because
  # the name needs the room.
  defp note(kind, package) do
    kind = if kind == "Type alias", do: "Alias", else: kind

    package =
      case package do
        :project -> nil
        :stdlib -> "stdlib"
        name -> name
      end

    case Enum.reject([kind, package], &is_nil/1) do
      [] -> nil
      words -> Enum.join(words, ", ")
    end
  end

  defp packages(rows, places, order, open, project, others) do
    classes = Enum.group_by(rows, &places[&1["name"]].package)
    others = Enum.group_by(others, &package(&1.origin, &1.package))

    # Nothing else to look at is no reason for a closed group.
    open = if classes[:project], do: open, else: MapSet.put(open, "stdlib")

    show = fn package, title, level ->
      to =
        case package do
          :project -> project[:name] && Paths.package(project.name)
          :stdlib -> Paths.package("stdlib")
          name -> name && Paths.package(name)
        end

      rows = classes[package] || []
      # The tree of the library says something, and it has no folders.
      order = if package == :stdlib and order == "folders", do: "tree", else: order

      [group | below] =
        package(package, title, level, rows, others[package] || [], places, order, open)

      [%{group | to: to} | below]
    end

    names = (Map.keys(classes) ++ Map.keys(others)) |> Enum.uniq()
    own = if :project in names, do: show.(:project, project[:name] || "This project", 0), else: []
    library = if :stdlib in names, do: show.(:stdlib, "Standard library", 0), else: []

    dependencies =
      case names -- [:project, :stdlib] do
        [] ->
          []

        names ->
          {direct, needed} =
            names |> Enum.sort_by(&{&1 == nil, &1}) |> split(project[:dependencies])

          show = &show.(&1, &1 || "Package unknown", 1)

          [heading("Dependencies", 0) | Enum.flat_map(direct, show)] ++
            if(needed == [], do: [], else: [heading("Needed by these", 1)]) ++
            Enum.flat_map(needed, show)
      end

    own ++ dependencies ++ library
  end

  # The packages the project asks for, and those that came with them. If the workspace
  # does not say, or names none of these, there is one list.
  defp split(names, direct) do
    case Enum.split_with(names, &(&1 in (direct || []))) do
      {[], names} -> {names, []}
      split -> split
    end
  end

  defp package(package, title, level, rows, others, places, order, open) do
    key = package_key(package)
    {tests, classes} = Enum.split_with(rows, &places[&1["name"]].test?)
    {top, folders} = classes(key, level, classes, places, order, open)
    others = Enum.group_by(others, & &1.kind)

    below =
      folders ++
        others(key <> "#aliases", "Type aliases", level + 1, others["Type alias"], open) ++
        others(key <> "#modules", "Erlang modules", level + 1, others["Erlang"], open) ++
        tests(key <> "#tests", level + 1, tests, places, order, open)

    # A package can have Erlang modules only: no number is better than a nought.
    count = if rows != [], do: length(rows)
    nest(group(key, title, level, open, count, top), below)
  end

  defp tests(_key, _level, [], _places, _order, _open), do: []

  defp tests(key, level, rows, places, order, open) do
    {top, folders} = classes(key, level, rows, places, order, open)
    nest(group(key, "Tests", level, open, length(rows), top), folders)
  end

  defp others(_key, _title, _level, nil, _open), do: []

  defp others(key, title, level, rows, open) do
    sorted = fn -> rows |> Enum.sort_by(& &1.name) |> Enum.map(&listed(&1, 0)) end
    [group(key, title, level, open, length(rows), sorted)]
  end

  # The rows that stand directly in the group `key`, and its folders.
  defp classes(key, level, rows, places, "folders", open) do
    {top, folders} = rows |> Enum.group_by(&places[&1["name"]].folder) |> Map.pop(nil, [])

    folders =
      for {folder, members} <- Enum.sort_by(folders, &folder_place/1) do
        group(
          folder_key(key, folder),
          folder_title(folder),
          level + 1,
          open,
          length(members),
          fn ->
            ordered(members, "az")
          end
        )
      end

    {fn -> ordered(top, "az") end, folders}
  end

  defp classes(_key, _level, rows, _places, order, _open),
    do: {fn -> ordered(rows, order) end, []}

  defp folder_place({folder, _members}) when is_binary(folder), do: {0, folder}
  defp folder_place({:elsewhere, _members}), do: {1, ""}
  defp folder_place({:no_file, _members}), do: {2, ""}

  defp folder_title(:elsewhere), do: "Elsewhere"
  defp folder_title(:no_file), do: "Without a file"
  defp folder_title(folder), do: folder

  defp nest(%{open: true} = group, below), do: [group | below]
  defp nest(group, _below), do: [group]

  defp heading(title, level), do: group(title, title, level, nil, nil, fn -> [] end)

  defp group(key, title, level, open, count, rows) do
    open = open && MapSet.member?(open, key)
    rows = if open == false, do: [], else: rows.()
    %{key: key, title: title, to: nil, level: level, open: open, count: count, rows: rows}
  end

  defp ordered(rows, "az"),
    do: rows |> Enum.sort_by(& &1["name"]) |> Enum.map(&listed(&1, 0))

  defp ordered(rows, _tree),
    do: for({row, depth} <- ClassTree.hierarchy_rows(rows), do: listed(row, depth))

  defp listed(%{name: name, to: to}, depth), do: %{name: name, depth: depth, to: to, note: nil}

  defp listed(%{"name" => name} = row, depth),
    do: %{name: name, depth: depth, to: Paths.class(name), note: kind(row)}

  # In the list a class needs no word for what it is.
  defp kind(%{"is_protocol" => true}), do: "Protocol"
  defp kind(_class), do: nil

  # ── On the page ─────────────────────────────────────────────────────────────

  attr :rows, :list, required: true
  attr :places, :map, required: true
  attr :filter, :string, required: true
  attr :chosen, :string, required: true, doc: "the order that was chosen, or `nil`"
  attr :open, MapSet, required: true
  attr :project, :map, required: true
  attr :others, :map, required: true, doc: "`{:ok, rows}` or `{:error, message}` by kind"
  attr :unsure, :string, required: true, doc: "why something may be missing, or `nil`"
  attr :shown, :string, required: true, doc: "the address of the row that is on the page"

  @doc "The groups of the list."
  def list(assigns) do
    assigns =
      assigns
      |> assign(:error, Code.others_error(assigns.others))
      |> assign(
        :shown_groups,
        groups(
          assigns.rows,
          assigns.places,
          assigns.filter,
          order(assigns.chosen, assigns.places),
          assigns.open,
          assigns.project,
          Code.other_rows(assigns.others)
        )
      )

    ~H"""
    <.drawn
      groups={@shown_groups}
      shown={@shown}
      toggle="toggle_group"
      none={@error == nil && (@unsure || "Nothing matches.")}
    />
    <p :if={@error} class="trouble" role="alert"><.words text={@error} /></p>
    """
  end

  attr :groups, :list, required: true, doc: "as of `groups/7` or `test_groups/6`"
  attr :shown, :string, required: true, doc: "the address of the row that is on the page"
  attr :toggle, :string, required: true, doc: "the event that folds a group"
  attr :none, :any, required: true, doc: "what to say when the filter finds nothing"

  @doc "Groups, one below the other. A row can have a `tone` for its note, and `more` of it
  for screen readers."
  def drawn(assigns) do
    ~H"""
    <div
      :for={group <- @groups}
      class={["group", group.level > 0 && "below"]}
      style={"--l:#{group.level}"}
    >
      <h2 class="head">
        <span :if={group.open == nil}>
          {group.title} <.tally group={group} />
        </span>
        <button
          :if={group.open != nil and group.to}
          type="button"
          class="fold"
          phx-click={@toggle}
          phx-value-key={group.key}
          aria-expanded={to_string(group.open)}
          aria-label={"Contents of the package #{group.title}"}
        >
          <.chevron />
        </button>
        <.link
          :if={group.open != nil and group.to}
          patch={group.to}
          title={group.title}
          class={["to", group.to == @shown && "on"]}
          aria-current={group.to == @shown && "page"}
        >
          <span class="sr">Package </span><span class="cut">{group.title}</span>
          <.tally group={group} />
        </.link>
        <button
          :if={group.open != nil and group.to == nil}
          type="button"
          class="fold"
          phx-click={@toggle}
          phx-value-key={group.key}
          aria-expanded={to_string(group.open)}
          title={group.title}
        >
          <.chevron /><span class="cut">{group.title}</span>
          <.tally group={group} />
        </button>
      </h2>
      <.link
        :for={row <- group.rows}
        patch={row.to}
        title={row.name}
        class={["item", row.to == @shown && "on"]}
        style={"--d:#{row.depth}"}
      >
        <span class="row-text">
          <span class="cut">{row.name}</span>
          <span :if={row.note} class={["note", row[:tone]]}>
            {row.note}<span :if={row[:more]} class="sr">{row.more}</span>
          </span>
        </span>
      </.link>
      <p :if={group.key == "found" and group.rows == [] and @none} class="mute pad">{@none}</p>
    </div>
    """
  end

  attr :group, :map, required: true

  # The groups on top say what they count. Further in there is no room, and no doubt.
  defp tally(assigns) do
    ~H"""
    <span :if={@group.count} class="tally">
      {@group.count}{if @group.level == 0 and @group.key not in ["found", "failed"],
        do: if(@group.count == 1, do: " class", else: " classes")}
    </span>
    """
  end
end
