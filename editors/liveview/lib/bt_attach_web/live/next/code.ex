# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Code do
  @moduledoc """
  The Code view of `/next` (ADR 0169 Decision 1): the class list, a class page
  with its methods under the headings its source has, one method open in place
  with its senders and implementors, the page for one selector, and accepting an
  edit.

  Every function takes the LiveView socket and returns it. All reads and the
  save go through `BtAttach.Facade`; what is on the page is decided by the URL
  (`BtAttachWeb.NextLive.handle_params/3`), so back, forward and a pasted link
  work.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3, update: 3]

  alias BtAttach.ClassDefinition
  alias BtAttach.Drafts
  alias BtAttach.Facade
  alias BtAttachWeb.ClassTree
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.MethodEditor.Signature
  alias BtAttachWeb.Live.Next.Aliases
  alias BtAttachWeb.Live.Next.Native
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.Warnings

  # How many senders or implementors an open method lists before "All N".
  @refs_shown 6
  @recent_shown 5

  @no_heading "Not under a heading"

  def init_assigns do
    %{
      rows: [],
      rows_error: nil,
      # The workspace's project, `%{name}`; nil when it has none.
      project: nil,
      class_filter: "",
      class_order: "tree",
      open_groups: MapSet.new(["project"]),
      # The type aliases and the Erlang modules, as `other/4`; nil until one of them
      # is looked for, because most visits need neither.
      others: nil,
      recent: [],
      page: nil,
      method: nil,
      # The page of an Erlang file (`Native.show_file/3`, `Native.show_module/2`).
      erlang: nil,
      # The page of a type alias (`Aliases.show/2`).
      alias: nil,
      method_filter: "",
      inherited: false,
      uses: nil,
      uses_filter: "",
      # Unaccepted edits by `{class, side, selector}` (selector nil = a new
      # method), so leaving a page does not lose one. Also on disk: `BtAttach.Drafts`.
      drafts: %{},
      editing: nil,
      edit_error: nil,
      edit_note: nil
    }
  end

  # ── The class list ──────────────────────────────────────────────────────────

  def load_rows(socket) do
    ctx = RequestContext.build(socket)
    socket = assign(socket, :project, Facade.dispatch(:project, %{}, ctx))

    case Facade.dispatch(:browse_classes, %{}, ctx) do
      {:value, rows} when is_list(rows) ->
        # A class that was removed or renamed is not one to go back to.
        recent =
          Enum.filter(socket.assigns.recent, fn class -> Enum.any?(rows, &(name(&1) == class)) end)

        socket = assign(socket, rows: rows, rows_error: nil, recent: recent)
        if socket.assigns.others, do: load_others(socket), else: socket

      other ->
        assign(socket, rows_error: error_text(other))
    end
  end

  @doc """
  Read the type aliases and the Erlang modules, unless that was done already. What
  could not be read is read again.
  """
  def with_others(%{assigns: %{others: nil}} = socket), do: load_others(socket)

  def with_others(socket) do
    ctx = RequestContext.build(socket)

    update(socket, :others, fn others ->
      Map.new(others, fn
        {key, {:error, _message}} -> {key, listed_others(key, ctx)}
        read -> read
      end)
    end)
  end

  defp load_others(socket) do
    ctx = RequestContext.build(socket)
    assign(socket, :others, Map.new(["aliases", "modules"], &{&1, listed_others(&1, ctx)}))
  end

  defp listed_others("aliases", ctx), do: Aliases.listed(ctx)
  defp listed_others("modules", ctx), do: Native.listed(ctx)

  @doc "The rows of all type aliases and Erlang modules that could be read."
  def other_rows(others), do: for({_key, {:ok, rows}} <- others || %{}, row <- rows, do: row)

  @doc "Why some of them could not be read, or `nil`."
  def others_error(others) do
    Enum.find_value(others || %{}, fn
      {_key, {:error, message}} -> message
      _read -> nil
    end)
  end

  @doc """
  A row of a type alias or an Erlang module in the class list: with the name of the
  package when that is a dependency, and with its `kind` where it stands among classes.
  """
  def other(row, name, to, kind) do
    origin = origin(row)
    package = if origin == "dependency", do: text(row, "package")
    %{name: name, depth: 0, to: to, kind: kind, note: package, origin: origin}
  end

  @doc """
  The class list as groups of `%{key, title, open, rows}`; each row is
  `%{name, depth, to, note}`. With a filter there is one group, of everything
  whose name matches; without one, the project's classes come first and the
  other groups can be folded. The last two are the type aliases and the Erlang
  modules (`others`), the project's own first; when one is open, those of the
  standard library are folded below it.
  """
  def groups(rows, filter, order, open_groups, others \\ nil) do
    case String.trim(filter) do
      "" ->
        by_origin = Enum.group_by(rows, &origin/1)
        only_stdlib? = not Map.has_key?(by_origin, "project")

        classes =
          for {key, title} <- [
                {"project", "This project"},
                {"dependency", "Dependencies"},
                {"stdlib", "Standard library"}
              ],
              members = Map.get(by_origin, key, []),
              members != [] do
            open = MapSet.member?(open_groups, key) or (only_stdlib? and key == "stdlib")

            %{
              key: key,
              title: title,
              open: open,
              rows: if(open, do: ordered(members, order), else: [])
            }
          end

        classes ++
          Enum.flat_map([{"aliases", "Type aliases"}, {"modules", "Erlang modules"}], fn
            {key, title} ->
              {rows, error} =
                case others[key] do
                  {:ok, rows} -> {rows, nil}
                  {:error, message} -> {[], message}
                  nil -> {[], nil}
                end

              {library, own} = Enum.split_with(rows, &(&1.origin == "stdlib"))
              group = Map.put(other_group(key, title, own, open_groups), :error, error)
              below = other_group("stdlib-" <> key, "Standard library", library, open_groups)
              if group.open and library != [], do: [group, below], else: [group]
          end)

      query ->
        q = String.downcase(query)

        found =
          for(row <- rows, do: listed(name(row), 0))
          |> Enum.concat(for row <- other_rows(others), do: %{row | note: row.kind})
          |> Enum.filter(&String.contains?(String.downcase(&1.name), q))
          |> Enum.sort_by(&{not String.starts_with?(String.downcase(&1.name), q), &1.name})

        error = others_error(others)
        [%{key: "found", title: "Matches", open: true, rows: found, error: error}]
    end
  end

  @doc "The groups that `groups/5` puts below another one."
  def runtime_groups, do: ["stdlib-aliases", "stdlib-modules"]

  defp other_group(key, title, rows, open_groups) do
    open = MapSet.member?(open_groups, key)
    rows = if open, do: Enum.sort_by(rows, &{place(&1.origin), &1.name}), else: []
    %{key: key, title: title, open: open, rows: rows}
  end

  defp ordered(rows, "az"),
    do: rows |> Enum.sort_by(&name/1) |> Enum.map(&listed(name(&1), 0))

  defp ordered(rows, _tree),
    do: for({row, depth} <- ClassTree.hierarchy_rows(rows), do: listed(name(row), depth))

  defp listed(class, depth), do: %{name: class, depth: depth, to: Paths.class(class), note: nil}

  @doc "Where an origin stands in a list: the project first."
  def place("project"), do: 0
  def place("dependency"), do: 1
  def place(_stdlib), do: 2

  defp name(row), do: to_string(Map.get(row, "name"))

  defp origin(%{"source_origin" => origin}) when origin in ["project", "dependency"], do: origin
  defp origin(_row), do: "stdlib"

  @doc """
  The workspace has a project, and no class from a file of it is running: a workspace
  started by name loads the files only when it is synced.
  """
  def unloaded_project?(project, rows) do
    project != nil and
      not Enum.any?(
        rows,
        &(origin(&1) == "project" and is_binary(Map.get(&1, "source_file")))
      )
  end

  @doc """
  Where the Code view opens: the project's first class, one that has a file if there is
  one, or else the first class there is.
  """
  def first_class(rows) do
    project = Enum.filter(rows, &(origin(&1) == "project" and Map.get(&1, "is_test") != true))
    filed = Enum.filter(project, &is_binary(Map.get(&1, "source_file")))

    case Enum.sort_by(Enum.find([filed, project], rows, &(&1 != [])), &name/1) do
      [row | _] -> name(row)
      [] -> nil
    end
  end

  def toggle_group(socket, key) do
    socket = if key in ["aliases", "modules"], do: with_others(socket), else: socket

    update(socket, :open_groups, fn open ->
      if MapSet.member?(open, key), do: MapSet.delete(open, key), else: MapSet.put(open, key)
    end)
  end

  # ── A class page ────────────────────────────────────────────────────────────

  @doc "Show `class`, with the method `{side, selector}` open when given."
  def show_class(socket, class, method \\ nil) do
    ctx = RequestContext.build(socket)
    same? = match?(%{name: ^class}, socket.assigns.page)

    case Facade.dispatch(:browse_class_definition, %{class: class}, ctx) do
      {:value, definition} when is_map(definition) ->
        socket
        |> assign(:page, page(socket.assigns.rows, class, definition, sections(class, ctx), ctx))
        |> then(&if(same?, do: &1, else: assign(&1, method_filter: "")))
        |> update(:recent, &Enum.take([class | List.delete(&1, class)], @recent_shown))
        |> assign(uses: nil)
        |> load_inherited()
        |> show_method(class, method)

      other ->
        assign(socket,
          page: %{name: class, error: error_text(other)},
          method: nil,
          uses: nil
        )
    end
  end

  defp page(rows, class, definition, sections, ctx) do
    row = Enum.find(rows, %{}, &(name(&1) == class))

    %{
      name: class,
      error: nil,
      line: ancestors(rows, class),
      subclasses:
        rows
        |> Enum.filter(&(Map.get(&1, "superclass") == class))
        |> Enum.map(&name/1)
        |> Enum.sort(),
      doc: text(definition, "comment"),
      definition: SourceLines.split(text(definition, "definition") || ""),
      definition_note: ClassDefinition.note(definition),
      # The Erlang module that does the work of a `native:` class.
      erlang: text(definition, "backing_module"),
      origin: origin(row),
      package: text(row, "package"),
      conforming:
        if(definition["is_protocol"] == true, do: conforming(rows, class, ctx), else: {:ok, []}),
      protocol?: definition["is_protocol"] == true,
      sections: sections,
      inherited: []
    }
  end

  # The classes that have every method the protocol asks for, the project's first.
  defp conforming(rows, protocol, ctx) do
    case Facade.dispatch(:conforming_classes, %{protocol: protocol}, ctx) do
      {:value, %{"sites" => sites}} when is_list(sites) ->
        origins = Map.new(rows, &{name(&1), origin(&1)})

        {:ok,
         for(%{"class" => class} when is_binary(class) <- sites, do: class)
         |> Enum.uniq()
         |> Enum.sort_by(&{place(origins[&1]), &1})}

      other ->
        {:error, error_text(other)}
    end
  end

  @doc """
  The superclasses of `class`, outermost first. A cycle in a live image cannot
  loop: a name already seen ends the walk.
  """
  def ancestors(rows, class) do
    parents = Map.new(rows, &{name(&1), text(&1, "superclass")})
    climb(Map.get(parents, class), parents, [])
  end

  defp climb(nil, _parents, acc), do: acc

  defp climb(class, parents, acc) do
    if class in acc, do: acc, else: climb(Map.get(parents, class), parents, [class | acc])
  end

  # The class's methods under the headings its source has; without any, under
  # the protocols the workspace derives. The headings come from the file and the
  # protocols from the running class, so a method that runs but is not on disk
  # yet is listed after the headings, and one that no longer runs is left out.
  defp sections(class, ctx) do
    running = protocol_sections(class, "instance", ctx) ++ protocol_sections(class, "class", ctx)
    methods = Enum.flat_map(running, & &1.methods)

    case headings(class, ctx) do
      [] ->
        running

      headings ->
        under = for h <- headings, m <- h.methods, into: MapSet.new(), do: m

        for(h <- headings, do: %{h | methods: Enum.filter(h.methods, &(&1 in methods))})
        |> Enum.concat([
          %{title: @no_heading, from: nil, methods: Enum.reject(methods, &(&1 in under))}
        ])
        |> Enum.reject(&(&1.methods == []))
    end
  end

  @doc """
  The messages an instance of `class` understands, as `{class, selectors}` groups:
  its own, then those of each superclass that has any the ones before it have not.
  """
  def messages(rows, class, ctx) do
    {groups, _known} =
      Enum.map_reduce([class | Enum.reverse(ancestors(rows, class))], MapSet.new(), fn from,
                                                                                       known ->
        own =
          for(s <- protocol_sections(from, "instance", ctx), m <- s.methods, do: m.selector)
          |> Enum.reject(&(&1 in known))
          |> Enum.sort()

        {{from, own}, MapSet.union(known, MapSet.new(own))}
      end)

    Enum.reject(groups, fn {_class, selectors} -> selectors == [] end)
  end

  defp headings(class, ctx) do
    case Facade.dispatch(:browse_categories, %{class: class}, ctx) do
      {:value, %{"has_dividers" => true, "categories" => categories}} when is_list(categories) ->
        for %{"methods" => methods} = category <- categories do
          %{
            title: text(category, "name") || "Before the first heading",
            from: nil,
            methods: Enum.map(methods, &%{selector: &1["selector"], side: &1["side"]})
          }
        end

      _ ->
        []
    end
  end

  defp protocol_sections(class, side, ctx) do
    case Facade.dispatch(:browse_protocols, %{class: class, side: side}, ctx) do
      {:value, %{"protocols" => protocols}} when is_list(protocols) ->
        for %{"selectors" => rows} = protocol <- protocols, rows != [] do
          %{
            title: protocol_title(text(protocol, "name"), side),
            from: nil,
            methods: Enum.map(rows, &%{selector: &1["selector"], side: side})
          }
        end

      _ ->
        []
    end
  end

  defp protocol_title(name, side) when name in [nil, "all", "as yet unclassified"],
    do: if(side == "class", do: "Class side", else: "Methods")

  defp protocol_title(name, "class"), do: "Class side: " <> name
  defp protocol_title(name, _side), do: String.capitalize(name)

  def toggle_inherited(socket, on?), do: socket |> assign(:inherited, on?) |> load_inherited()

  defp load_inherited(%{assigns: %{inherited: true, page: %{line: line} = page}} = socket) do
    ctx = RequestContext.build(socket)

    inherited =
      for class <- Enum.reverse(line),
          methods = class |> sections(ctx) |> Enum.flat_map(& &1.methods),
          methods != [] do
        %{title: "From " <> class, from: class, methods: Enum.sort_by(methods, & &1.selector)}
      end

    assign(socket, :page, %{page | inherited: inherited})
  end

  defp load_inherited(%{assigns: %{page: %{inherited: _} = page}} = socket),
    do: assign(socket, :page, %{page | inherited: []})

  defp load_inherited(socket), do: socket

  @doc "The page's sections (its own, then inherited ones) whose methods match `filter`."
  def visible_sections(%{sections: own, inherited: inherited}, filter) do
    q = filter |> String.trim() |> String.downcase()

    for section <- own ++ inherited,
        methods =
          Enum.filter(section.methods, &String.contains?(String.downcase(&1.selector), q)),
        methods != [],
        do: %{section | methods: methods}
  end

  def visible_sections(_page, _filter), do: []

  # ── One method ──────────────────────────────────────────────────────────────

  defp show_method(socket, _class, nil), do: assign(socket, method: nil)

  defp show_method(socket, class, {side, selector}) do
    ctx = RequestContext.build(socket)
    params = %{class: class, side: side, selector: selector}

    method =
      case Facade.dispatch(:browse_method_source, params, ctx) do
        {:value, info} when is_map(info) ->
          class |> method(side, selector, info) |> with_erlang(info, ctx)

        other ->
          Map.put(method(class, side, selector, %{}), :error, error_text(other))
      end

    assign(
      socket,
      :method,
      Map.merge(method, %{
        senders: refs(senders(selector, ctx)),
        implementors: refs(implementors(selector, ctx))
      })
    )
  end

  # A `self delegate` method says nothing about what it does: its Erlang does.
  defp with_erlang(method, %{"native_delegate" => true}, ctx),
    do: %{method | erlang: Native.behind(method.class, method.side, method.selector, ctx)}

  defp with_erlang(method, _info, _ctx), do: method

  defp method(class, side, selector, info) do
    source = text(info, "source")
    lines = SourceLines.split(source || "", info["links"] || [])

    %{
      class: class,
      side: side,
      selector: selector,
      source: source,
      version: text(info, "version"),
      # With the comment, which the page shows above the code.
      all_lines: lines,
      lines: SourceLines.drop_doc(lines),
      signature: text(info, "signature"),
      doc: text(info, "doc"),
      erlang: nil,
      derived: Map.get(info, "source_status") == "synthetic",
      error: nil
    }
  end

  @doc "Whether `method` is in the page's own sections (a stale link is not)."
  def listed?(%{sections: sections}, %{side: side, selector: selector}),
    do:
      Enum.any?(sections, fn s ->
        Enum.any?(s.methods, &(&1.side == side and &1.selector == selector))
      end)

  def listed?(_page, _method), do: false

  # ── Senders and implementors ────────────────────────────────────────────────

  defp refs({sites, error}),
    do: %{count: length(sites), shown: Enum.take(sites, @refs_shown), error: error}

  defp senders(selector, ctx),
    do: sites(Facade.dispatch(:senders, %{selector: selector}, ctx))

  @doc "How many methods send `selector`, or `nil` when that could not be read."
  def count_senders(socket, selector) do
    case senders(selector, RequestContext.build(socket)) do
      {sites, nil} -> length(sites)
      {_none, _error} -> nil
    end
  end

  defp implementors(selector, ctx),
    do: sites(Facade.dispatch(:implementors, %{selector: selector}, ctx))

  @doc """
  The methods that a reply about senders, implementors or callers names, each once, as
  `{sites, error}`: what could not be read is not the same as none.
  """
  def sites(reply) do
    case reply do
      {:value, %{"sites" => sites}} when is_list(sites) ->
        found =
          for %{"class" => class, "method" => method} = site
              when is_binary(class) and is_binary(method) <- sites do
            side = if site["class_side"] == true, do: "class", else: "instance"
            %{class: class, side: side, selector: method}
          end

        {found |> Enum.uniq() |> Enum.sort_by(&{&1.class, &1.side, &1.selector}), nil}

      other ->
        {[], error_text(other)}
    end
  end

  @doc "Show everything that has or sends `selector`."
  def show_uses(socket, selector) do
    ctx = RequestContext.build(socket)
    {implementors, implementors_error} = implementors(selector, ctx)
    {senders, senders_error} = senders(selector, ctx)

    same? = match?(%{selector: ^selector}, socket.assigns.uses)

    assign(socket,
      page: nil,
      method: nil,
      uses_filter: if(same?, do: socket.assigns.uses_filter, else: ""),
      uses: %{
        selector: selector,
        implementors: implementors,
        implementors_error: implementors_error,
        senders: senders,
        senders_error: senders_error
      }
    )
  end

  @doc "The senders on a selector page whose class matches `filter`."
  def filtered_senders(%{senders: senders}, filter) do
    q = filter |> String.trim() |> String.downcase()
    Enum.filter(senders, &String.contains?(String.downcase(&1.class), q))
  end

  # ── Editing ─────────────────────────────────────────────────────────────────

  @new_method "newMethod =>\n  self"

  # The version the workspace gives a method that the class does not have.
  @no_method "none"

  @doc "Open the editor on the method shown, or on a new one."
  def edit(%{assigns: %{method: %{source: source} = m}} = socket, "method") do
    key = {m.class, m.side, m.selector}

    cond do
      # Gone from the running system: only what was typed for it can be edited.
      not listed?(socket.assigns.page, m) and draft?(socket.assigns.drafts, m) ->
        open_editor(socket, key, socket.assigns.drafts[key].base, m.version)

      is_binary(source) ->
        open_editor(socket, key, source, m.version)

      true ->
        socket
    end
  end

  def edit(%{assigns: %{page: %{name: class, sections: _}}} = socket, "new-" <> side)
      when side in ["instance", "class"],
      do: open_editor(socket, {class, side, nil}, @new_method, @no_method)

  def edit(socket, _what), do: socket

  # `version` names the code the edit starts from. The workspace refuses to accept
  # the edit when other code runs by then (ADR 0169 Decision 4).
  defp open_editor(socket, key, source, version) do
    # A draft in which nothing was typed is only the code as it was then.
    draft =
      case Map.get(socket.assigns.drafts, key) do
        %{base: base, text: text} = typed when base != text -> typed
        _ -> %{base: source, version: version, text: source}
      end

    socket
    |> assign(edit_error: nil, edit_note: nil)
    |> assign(:editing, %{key: key, text: draft.text, rev: System.unique_integer([:positive])})
    |> change_drafts(&Map.put(&1, key, draft))
  end

  @doc """
  Keep what is typed: as a draft, so that it survives leaving the page, and in the
  open edit, so that an editor which left the page (another view, a filter) and
  comes back starts from it.
  """
  def keep_draft(%{assigns: %{editing: %{key: key} = editing}} = socket, text)
      when is_binary(text) do
    socket
    |> assign(:editing, %{editing | text: text})
    |> change_drafts(&Map.update!(&1, key, fn draft -> %{draft | text: text} end))
  end

  def keep_draft(socket, _text), do: socket

  @doc "The open edit when it is of a method the running class has or had, else `nil`."
  def method_edit(%{key: {_class, _side, selector}} = editing) when is_binary(selector),
    do: editing

  def method_edit(_editing), do: nil

  def cancel_edit(%{assigns: %{editing: %{key: key}}} = socket) do
    socket |> assign(editing: nil, edit_error: nil) |> change_drafts(&Map.delete(&1, key))
  end

  def cancel_edit(socket), do: socket

  @doc "Close the editor when the page moved away from what it edits; the draft is kept."
  def leave_editor(%{assigns: %{editing: nil}} = socket), do: socket

  def leave_editor(%{assigns: %{editing: %{key: key}, page: page, method: method}} = socket) do
    here? =
      case key do
        {class, _side, nil} ->
          match?(%{name: ^class}, page)

        {class, side, selector} ->
          match?(%{class: ^class, side: ^side, selector: ^selector}, method)
      end

    if here?, do: socket, else: assign(socket, editing: nil, edit_error: nil)
  end

  @doc """
  Every edit that was typed and not accepted, as `%{key, class, label, to, text}`.
  The text is here because the class or the method it was typed for may be gone,
  and then no editor can show it.
  """
  def open_drafts(drafts) do
    for {{class, side, selector}, %{base: base, text: text}} <- Enum.sort(drafts), base != text do
      name = selector || "a new method"
      label = if side == "class", do: "#{class} class » #{name}", else: "#{class} » #{name}"
      to = if selector, do: Paths.method(class, side, selector), else: Paths.class(class)
      key = draft_key({class, side, selector})
      %{key: key, class: class, label: label, to: to, text: text}
    end
  end

  @doc """
  What was typed for the methods of `class`, and not accepted, goes on under `name`.
  Where something was typed for an earlier class of that name, both stay as they are.
  """
  def rename_drafts(socket, class, name) do
    socket
    |> assign(editing: nil, edit_error: nil)
    |> change_drafts(fn drafts ->
      Enum.reduce(drafts, drafts, fn
        {{^class, side, selector} = old, draft}, acc ->
          new = {name, side, selector}

          if typed?(draft) and not typed?(acc[new]),
            do: acc |> Map.delete(old) |> Map.put(new, draft),
            else: acc

        _other, acc ->
          acc
      end)
    end)
  end

  @doc "Take up what was typed in an earlier page or an earlier run of the IDE."
  def restore_drafts(socket), do: assign(socket, :drafts, Drafts.load())

  # Every change to the drafts, so that what was typed is on disk as well.
  defp change_drafts(%{assigns: %{drafts: before}} = socket, change) do
    drafts = change.(before)

    changed =
      for key <- Map.keys(Map.merge(before, drafts)),
          typed(drafts[key]) != typed(before[key]),
          do: {key, typed(drafts[key])}

    if changed != [], do: Drafts.store(changed)
    assign(socket, :drafts, drafts)
  end

  defp typed(draft), do: if(typed?(draft), do: draft)

  defp typed?(%{base: base, text: text}), do: base != text
  defp typed?(nil), do: false

  @doc "Throw away the text typed under `key`, one of `open_drafts/1`'s."
  def discard_draft(%{assigns: %{drafts: drafts, editing: editing}} = socket, key) do
    kept = Map.reject(drafts, fn {edit, _draft} -> draft_key(edit) == key end)

    if editing != nil and not Map.has_key?(kept, editing.key),
      do: cancel_edit(socket),
      else: change_drafts(socket, fn _drafts -> kept end)
  end

  defp draft_key({class, side, selector}), do: Enum.join([class, side, selector], " ")

  @doc "True when there is unaccepted text for the method shown."
  def draft?(drafts, %{class: class, side: side, selector: selector}),
    do: typed?(drafts[{class, side, selector}])

  @doc """
  What runs now, as `%{lines, version}`, when it is no longer the code that the open
  edit started from; `lines` is empty when the method is gone, and `version` is nil
  when it could not be read. Else nil.
  """
  def running_instead(%{method: method} = assigns) do
    if moved_on?(assigns),
      do: %{
        lines: if(method.source, do: method.all_lines, else: []),
        version: method.version
      }
  end

  defp moved_on?(%{
         editing: %{key: {_, _, selector} = key},
         drafts: drafts,
         method: %{version: running}
       })
       when is_binary(selector),
       do: match?(%{version: version} when version != running, Map.get(drafts, key))

  defp moved_on?(_assigns), do: false

  @doc """
  Accept the open edit: `{:saved, class, side, selector, socket}` when the image
  runs it, else `{:refused, socket}` with the reason on the page and the text kept.

  `over` is the version of the code that the person has seen and wants to replace,
  when it is not the one the edit started from (`running_instead/1`).
  """
  def accept(socket, source, over \\ nil)

  def accept(
        %{assigns: %{editing: %{key: {class, side, selector} = key}}} = socket,
        source,
        over
      )
      when is_binary(source) do
    socket = keep_draft(socket, source)
    target = selector || Signature.selector(source)

    if target == "" do
      {:refused,
       assign(socket, :edit_error, "Start with the method's name, then =>, then its body.")}
    else
      base_version = over || socket.assigns.drafts[key].version

      params = %{
        class: class,
        side: side,
        selector: target,
        source: source,
        base_version: base_version
      }

      case Facade.dispatch(:save, params, RequestContext.build(socket)) do
        {:ok, _class} ->
          {:saved, class, side, target, accepted(socket, key)}

        {:ok, _class, warnings} ->
          text = Warnings.below("Accepted.", warnings)
          note = %{key: {class, side, target}, text: text}
          {:saved, class, side, target, socket |> accepted(key) |> assign(:edit_note, note)}

        {:error, reason} when elem(reason, 1) == :stale_edit ->
          {:refused, out_of_date(socket, key, target)}

        other ->
          {:refused, assign(socket, :edit_error, error_text(other))}
      end
    end
  end

  def accept(socket, _source, _over), do: {:refused, socket}

  # A new method whose name is taken. Its code may never have been on this screen,
  # so there is no button to replace it.
  defp out_of_date(socket, {class, _side, nil}, target) do
    assign(
      socket,
      :edit_error,
      "#{class} already has a method #{target}. To change it, open it and edit it there."
    )
  end

  # Show what runs now; the editor then offers to replace it (`running_instead/1`).
  defp out_of_date(socket, {class, side, selector}, _target) do
    socket = socket |> assign(:edit_error, nil) |> show_class(class, {side, selector})

    case socket.assigns do
      # The class could not be read, so there is no method and no editor on the page.
      %{method: nil} ->
        update(socket, :page, fn page ->
          kept = "What you typed was not accepted. It is kept under Changes."
          %{page | error: "#{page.error} #{kept}"}
        end)

      # The version the edit started from runs again: there is nothing to show beside it.
      %{method: %{error: nil}} = assigns ->
        if running_instead(assigns),
          do: socket,
          else:
            assign(
              socket,
              :edit_error,
              "The method changed while you were accepting. Accept again."
            )

      _unread ->
        socket
    end
  end

  defp accepted(socket, key) do
    socket
    |> change_drafts(&Map.delete(&1, key))
    |> assign(editing: nil, edit_error: nil, edit_note: nil)
  end

  @doc "What came of the last thing done to the method or class shown, if there is more to say."
  def note(%{key: {class, nil, nil}, text: text}, %{name: class}), do: text

  def note(%{key: {class, side, selector}, text: text}, method)
      when is_map_key(method, :selector) and method.class == class and method.side == side and
             method.selector == selector,
      do: text

  def note(_note, _method), do: nil

  @doc "Drop the note once the page is about something else: it says what was just done."
  def leave_note(%{assigns: %{view: view, edit_note: note, page: page, method: method}} = socket) do
    if view == :code and (note(note, page) || note(note, method)),
      do: socket,
      else: assign(socket, :edit_note, nil)
  end

  # ── Shared ──────────────────────────────────────────────────────────────────

  @doc "A facade reply that is not the expected value, as a message to show."
  def error_text({:error, reason}), do: FacadeError.render(reason)
  def error_text(other), do: FacadeError.render({:unexpected_reply, other})

  # A wire value as text; the workspace sends `null` for "none".
  defp text(map, key) do
    case Map.get(map, key) do
      value when is_binary(value) and value != "" -> value
      _ -> nil
    end
  end
end
