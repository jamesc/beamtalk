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
  alias BtAttach.DocFormat.See
  alias BtAttach.Drafts
  alias BtAttach.Facade
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.Signature
  alias BtAttachWeb.Live.Next.Aliases
  alias BtAttachWeb.Live.Next.ClassList
  alias BtAttachWeb.Live.Next.Native
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.Next.TestFiles
  alias BtAttachWeb.Live.Next.Tests
  alias BtAttachWeb.Live.Next.Texts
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
      # The workspace's project, as of `BtAttach.Workspace.project/0`.
      project: nil,
      class_filter: "",
      # Where each class stands in the list: `ClassList.places/1`.
      places: %{},
      # The order chosen for the list; until then `ClassList.order/2` says.
      class_order: nil,
      open_groups: MapSet.new(["project"]),
      # The class whose groups were opened last, or `{:package, name}`: see `reveal/2`.
      revealed: nil,
      # The type aliases and the Erlang modules by kind, each `{:ok, rows}` as of
      # `other/4` or `{:error, message}`.
      others: %{},
      recent: [],
      page: nil,
      method: nil,
      # The page of an Erlang file (`Native.show_file/3`, `Native.show_module/2`).
      erlang: nil,
      # The page of a type alias (`Aliases.show/2`).
      alias: nil,
      # The page of a package (`Packages.show/2`).
      package: nil,
      # The page of a file that isn't code (`Texts.show/2`, `Texts.show_file/2`).
      text: nil,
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
    socket = socket |> assign(:project, Facade.dispatch(:project, %{}, ctx)) |> load_others()

    case Facade.dispatch(:browse_classes, %{}, ctx) do
      {:value, rows} when is_list(rows) ->
        rows = TestFiles.with_tests(rows, socket.assigns.test_files)
        # A class that was removed or renamed is not one to go back to.
        recent =
          Enum.filter(socket.assigns.recent, fn class -> Enum.any?(rows, &(name(&1) == class)) end)

        assign(socket,
          rows: rows,
          places: ClassList.places(rows),
          rows_error: nil,
          recent: recent
        )
        |> Tests.compare(socket.assigns.rows)

      other ->
        assign(socket, rows_error: error_text(other))
    end
  end

  defp load_others(socket) do
    ctx = RequestContext.build(socket)
    assign(socket, :others, Map.new(["aliases", "modules"], &{&1, listed_others(&1, ctx)}))
  end

  @doc "Read the type aliases and the Erlang modules again if they could not be read."
  def retry_others(socket),
    do: if(others_error(socket.assigns.others), do: load_others(socket), else: socket)

  defp listed_others("aliases", ctx), do: Aliases.listed(ctx)
  defp listed_others("modules", ctx), do: Native.listed(ctx)

  @doc "The rows of all type aliases and Erlang modules that could be read."
  def other_rows(others), do: for({_key, {:ok, rows}} <- others, row <- rows, do: row)

  @doc "Why some of them could not be read, or `nil`."
  def others_error(others) do
    Enum.find_value(others, fn
      {_key, {:error, message}} -> message
      _read -> nil
    end)
  end

  @doc "A type alias or an Erlang module, for the lists it stands in."
  def other(row, name, to, kind),
    do: %{name: name, to: to, kind: kind, origin: origin(row), package: text(row, "package")}

  @doc "Where an origin stands in a list: the project first."
  def place("project"), do: 0
  def place("dependency"), do: 1
  def place(_stdlib), do: 2

  defp name(row), do: to_string(Map.get(row, "name"))

  @doc "Where a class is from: `project`, `dependency` or `stdlib`."
  def origin(%{"source_origin" => origin}) when origin in ["project", "dependency"], do: origin
  def origin(_row), do: "stdlib"

  @doc """
  The workspace has a project, and no class from a file of it is running: a workspace
  started by name loads the files only when it is synced.
  """
  def unloaded_project?(project, rows) do
    project != nil and
      not Enum.any?(
        rows,
        &(origin(&1) == "project" and is_binary(Map.get(&1, "source_file")) and
            not TestFiles.unloaded?(&1))
      )
  end

  @doc """
  Where the Code view opens: the project's first class, one that has a file if there is
  one, or else the first class there is.
  """
  def first_class(rows) do
    rows = Enum.reject(rows, &TestFiles.unloaded?/1)
    project = Enum.filter(rows, &(origin(&1) == "project" and Map.get(&1, "is_test") != true))
    filed = Enum.filter(project, &is_binary(Map.get(&1, "source_file")))

    case Enum.sort_by(Enum.find([filed, project], rows, &(&1 != [])), &name/1) do
      [row | _] -> name(row)
      [] -> nil
    end
  end

  def toggle_group(socket, key) do
    update(socket, :open_groups, fn open ->
      if MapSet.member?(open, key), do: MapSet.delete(open, key), else: MapSet.put(open, key)
    end)
  end

  @doc """
  Open the groups in which `class` stands, once when the page turns to it or its file
  moves. What is open stays open, so that the list does not move under the pointer, and
  a group that the reader closes again stays closed.
  """
  def reveal(%{assigns: %{places: places, revealed: revealed}} = socket, class) do
    case places[class] do
      nil ->
        socket

      place when {class, place} == revealed ->
        socket

      place ->
        socket
        |> update(:open_groups, &MapSet.union(&1, MapSet.new(ClassList.keys_to(places, class))))
        |> assign(:revealed, {class, place})
    end
  end

  @doc """
  Open the group of the package `name` when the page turns to it. Reading the page again
  leaves the group as it is: see `forget_package/1`.
  """
  def reveal_package(%{assigns: %{revealed: {:package, name}}} = socket, name), do: socket

  def reveal_package(%{assigns: %{project: project}} = socket, name) do
    socket
    |> update(:open_groups, &MapSet.put(&1, ClassList.key_of(name, project)))
    |> assign(:revealed, {:package, name})
  end

  @doc "The reader goes somewhere: a click on a package's name opens its group again."
  def forget_package(%{assigns: %{revealed: {:package, _name}}} = socket),
    do: assign(socket, :revealed, nil)

  def forget_package(socket), do: socket

  # ── A class page ────────────────────────────────────────────────────────────

  @doc "Show `class`, with the method `{side, selector}` open when given."
  def show_class(socket, class, method \\ nil) do
    ctx = RequestContext.build(socket)
    rows = socket.assigns.rows
    same? = match?(%{name: ^class}, socket.assigns.page)

    case Facade.dispatch(:browse_class_definition, %{class: class}, ctx) do
      {:value, definition} when is_map(definition) ->
        socket
        |> assign(:page, page(rows, class, definition, loaded_sections(class, rows, ctx), ctx))
        |> shown(class, method, same?)

      {:error, reason} = error when elem(reason, 1) == :class_not_found ->
        show_file_class(socket, class, method, same?, error_text(error), ctx)

      other ->
        no_page(socket, %{name: class, error: error_text(other)})
    end
  end

  defp shown(socket, class, method, same?) do
    socket
    |> then(&if(same?, do: &1, else: assign(&1, method_filter: "")))
    |> update(:recent, &Enum.take([class | List.delete(&1, class)], @recent_shown))
    |> assign(uses: nil)
    |> load_inherited()
    |> show_method(class, method)
    |> reveal(class)
  end

  defp no_page(socket, page), do: assign(socket, page: page, method: nil, uses: nil)

  # A class of the project's tests that is not loaded: the page shows what its file has.
  defp show_file_class(socket, class, method, same?, unknown, ctx) do
    case Facade.dispatch(:project_tests, %{kind: :class, class: class}, ctx) do
      {:value, %{"class" => %{"methods" => _} = row}} ->
        rows = socket.assigns.rows
        page = page(rows, class, row, file_sections(row, rows, class), ctx)

        socket
        |> assign(:page, Map.put(page, :unloaded, row))
        |> shown(class, method, same?)

      {:value, %{"state" => "ready"}} ->
        no_page(socket, %{name: class, error: unknown})

      {:value, %{"state" => "reading"}} ->
        no_page(socket, %{name: class, error: nil, state: "reading"})

      _not_read ->
        no_page(socket, %{name: class, error: "#{unknown} The project's tests could not be read."})
    end
  end

  # What a file tells of a class: its methods, without the headings between them.
  defp file_sections(%{"methods" => methods}, rows, class) do
    for {title, class_side} <- [{"Methods", false}, {"Class side", true}],
        [_ | _] = own <- [Enum.filter(methods, &(&1["class_side"] == class_side))] do
      side = if class_side, do: "class", else: "instance"
      own = for m <- own, do: %{selector: m["selector"], side: side}
      %{title: title, from: nil, methods: own}
    end
    |> tests_first(rows, class)
  end

  defp file_method(%{"methods" => methods}, side, selector),
    do:
      Enum.find(
        methods,
        &(&1["selector"] == selector and &1["class_side"] == (side == "class"))
      )

  defp page(rows, class, definition, sections, ctx) do
    row = Enum.find(rows, definition, &(name(&1) == class))

    %{
      name: class,
      error: nil,
      # What the workspace knows of a class that is only in a test file.
      unloaded: nil,
      tests: tests(rows, row, class, ctx),
      line: ancestors(rows, class),
      subclasses:
        rows
        |> Enum.filter(&(Map.get(&1, "superclass") == class))
        |> Enum.map(&name/1)
        |> Enum.sort(),
      doc: text(definition, "comment"),
      see: see(text(definition, "comment"), rows, ctx),
      comment_version: text(definition, "comment_version"),
      definition: SourceLines.split(text(definition, "definition") || ""),
      definition_note: ClassDefinition.note(definition),
      # The Erlang module that does the work of a `native:` class.
      erlang: text(definition, "backing_module"),
      origin: origin(row),
      package: text(row, "package"),
      conforming:
        if(definition["is_protocol"] == true, do: conforming(rows, class, ctx), else: {:ok, []}),
      protocol?: definition["is_protocol"] == true,
      protocols: protocols(definition),
      sections: sections,
      inherited: []
    }
  end

  # What the class conforms to. A workspace of an earlier version doesn't say.
  defp protocols(definition) do
    for %{"name" => name, "used" => used} <- definition["protocols"] || [],
        do: %{name: name, used?: used == true}
  end

  # Which tests name the class, or for a test which classes of the project it names. Only
  # for the project's own: many tests name a class like `Array`.
  defp tests(rows, row, class, ctx) do
    if origin(row) == "project" do
      case Facade.dispatch(:project_tests, %{kind: :tests_of, class: class}, ctx) do
        {:value, %{"state" => state, "tests" => tests, "names" => names}} ->
          # Two test files can have a class of the same name.
          by = tests |> Enum.map(& &1["class"]) |> Enum.uniq()
          %{state: state, by: by, of: tested(rows, names)}

        _not_read ->
          %{state: "failed", by: [], of: []}
      end
    end
  end

  defp tested(rows, names) do
    places = ClassList.places(rows)
    ours? = &match?(%{package: :project, test?: false}, places[&1])
    names |> Enum.filter(ours?) |> Enum.sort()
  end

  @doc """
  The addresses of the methods that the `@see` lines of a doc comment name, by the name they
  are shown with. An inherited one leads to the class that has it.
  """
  def see(nil, _rows, _ctx), do: %{}

  def see(doc, rows, ctx) do
    {_body, sees} = See.split(doc)

    # Each class is asked once, however many lines name a method of it.
    {found, _asked} =
      for(%{selector: selector} = see when selector != nil <- sees, do: see)
      |> Enum.filter(fn see -> Enum.any?(rows, &(name(&1) == see.class)) end)
      |> Enum.map_reduce(%{}, fn see, asked ->
        line = [see.class | Enum.reverse(ancestors(rows, see.class))]
        {from, asked} = with_method(line, see, asked, rows, ctx)
        {from && {see.name, Paths.method(from, see.side, see.selector)}, asked}
      end)

    found |> Enum.reject(&is_nil/1) |> Map.new()
  end

  defp with_method([], _see, asked, _rows, _ctx), do: {nil, asked}

  defp with_method([class | above], %{side: side} = see, asked, rows, ctx) do
    asked = Map.put_new_lazy(asked, {class, side}, fn -> selectors(class, side, rows, ctx) end)

    if see.selector in asked[{class, side}],
      do: {class, asked},
      else: with_method(above, see, asked, rows, ctx)
  end

  defp selectors(class, side, rows, ctx) do
    sections =
      case unloaded(rows, class) do
        nil -> protocol_sections(class, side, ctx)
        row -> file_sections(row, rows, class)
      end

    for s <- sections, %{side: ^side, selector: selector} <- s.methods, do: selector
  end

  # The row of a class that is only in a test file.
  defp unloaded(rows, class),
    do: Enum.find(rows, &(name(&1) == class and TestFiles.unloaded?(&1)))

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
  defp loaded_sections(class, rows, ctx) do
    running = protocol_sections(class, "instance", ctx) ++ protocol_sections(class, "class", ctx)
    methods = Enum.flat_map(running, & &1.methods)

    case headings(class, ctx) do
      [] ->
        tests_first(running, rows, class)

      headings ->
        under = for h <- headings, m <- h.methods, into: MapSet.new(), do: m

        for(h <- headings, do: %{h | methods: Enum.filter(h.methods, &(&1 in methods))})
        |> Enum.concat([
          %{title: @no_heading, from: nil, methods: Enum.reject(methods, &(&1 in under))}
        ])
        |> Enum.reject(&(&1.methods == []))
    end
  end

  # In a test class what is run stands before what helps it.
  defp tests_first(sections, rows, class) do
    if Tests.test_class?(rows, class) do
      tests = for s <- sections, m <- s.methods, test?(m), do: m
      others = for s <- sections, do: %{s | methods: Enum.reject(s.methods, &test?/1)}

      Enum.reject(
        [%{title: "Tests", from: nil, methods: tests} | others],
        &(&1.methods == [])
      )
    else
      sections
    end
  end

  defp test?(%{selector: selector, side: side}),
    do: side == "instance" and String.starts_with?(selector, "test")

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

  # A superclass can be in a test file that is not loaded either.
  defp sections(rows, class, ctx) do
    case unloaded(rows, class) do
      nil -> loaded_sections(class, rows, ctx)
      row -> file_sections(row, rows, class)
    end
  end

  def toggle_inherited(socket, on?), do: socket |> assign(:inherited, on?) |> load_inherited()

  defp load_inherited(%{assigns: %{inherited: true, page: %{line: line} = page}} = socket) do
    ctx = RequestContext.build(socket)

    inherited =
      for class <- Enum.reverse(line),
          methods = socket.assigns.rows |> sections(class, ctx) |> Enum.flat_map(& &1.methods),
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

  defp show_method(%{assigns: %{page: page, rows: rows}} = socket, class, {side, selector}) do
    ctx = RequestContext.build(socket)
    method = read_method(page.unloaded, class, side, selector, ctx)

    assign(
      socket,
      :method,
      Map.merge(method, %{
        see: see(method.doc, rows, ctx),
        senders: refs(senders(selector, ctx)),
        implementors: refs(implementors(rows, selector, ctx))
      })
    )
  end

  defp read_method(nil, class, side, selector, ctx) do
    case Facade.dispatch(
           :browse_method_source,
           %{class: class, side: side, selector: selector},
           ctx
         ) do
      {:value, info} when is_map(info) ->
        class |> method(side, selector, info) |> with_erlang(info, ctx)

      other ->
        Map.put(method(class, side, selector, %{}), :error, error_text(other))
    end
  end

  # With its comment, which the file has among the code.
  defp read_method(row, class, side, selector, _ctx) do
    method = method(class, side, selector, file_method(row, side, selector) || %{})
    %{method | lines: method.all_lines}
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

  defp refs({sites, error}), do: refs({sites, error, "ready"})

  defp refs({sites, error, tests}),
    do: %{
      count: length(sites),
      shown: Enum.take(sites, @refs_shown),
      error: error,
      # Whether the tests that are not loaded are among them, as of `TestFiles.uncounted/1`.
      tests: tests
    }

  # Those that are loaded and those of the test files that are not, as `{sites, error, state}`.
  defp senders(selector, ctx) do
    {loaded, error} = sites(Facade.dispatch(:senders, %{selector: selector}, ctx))

    case Facade.dispatch(:project_tests, %{kind: :senders, selector: selector}, ctx) do
      {:value, %{"state" => state, "sites" => _}} = answer ->
        {in_tests, _none} = sites(answer)
        {sort(loaded ++ in_tests), error, state}

      _not_read ->
        {loaded, error, "failed"}
    end
  end

  @doc "How many methods send `selector`, or `nil` when that could not be read."
  def count_senders(socket, selector) do
    case senders(selector, RequestContext.build(socket)) do
      {sites, nil, "ready"} -> length(sites)
      _not_sure -> nil
    end
  end

  defp implementors(rows, selector, ctx) do
    {loaded, error} = sites(Facade.dispatch(:implementors, %{selector: selector}, ctx))

    in_tests =
      for %{"name" => class, "methods" => methods} = row <- rows,
          TestFiles.unloaded?(row),
          %{"selector" => ^selector} = method <- methods,
          do: site(class, %{"method" => selector, "class_side" => method["class_side"]})

    {sort(loaded ++ in_tests), error}
  end

  @doc """
  The methods that a reply about senders, implementors, callers or users of a type names,
  each once, as `{sites, error}`: what could not be read is not the same as none. The site
  of a field has `field`, and no `selector`.
  """
  def sites(reply) do
    case reply do
      {:value, %{"sites" => sites}} when is_list(sites) ->
        found =
          for %{"class" => class} = site when is_binary(class) <- sites,
              site = site(class, site),
              do: site

        {sort(found), nil}

      other ->
        {[], error_text(other)}
    end
  end

  defp sort(sites), do: sites |> Enum.uniq() |> Enum.sort_by(&{&1.class, &1.side, &1.selector})

  defp site(class, %{"method" => method} = row) when is_binary(method) do
    side = if row["class_side"] == true, do: "class", else: "instance"
    %{class: class, side: side, selector: method}
  end

  defp site(class, %{"field" => field}) when is_binary(field),
    do: %{class: class, side: "field", selector: nil, field: field}

  defp site(_class, _row), do: nil

  @doc "Show everything that has or sends `selector`."
  def show_uses(socket, selector) do
    ctx = RequestContext.build(socket)
    {implementors, implementors_error} = implementors(socket.assigns.rows, selector, ctx)
    {senders, senders_error, tests} = senders(selector, ctx)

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
        senders_error: senders_error,
        tests: tests
      }
    )
  end

  @doc "What the workspace said of the test files when it told what the page shows, or `nil`."
  def tests_state(%{uses: %{tests: state}}), do: state
  def tests_state(%{method: %{senders: %{tests: state}}}) when state != "ready", do: state
  def tests_state(%{page: %{tests: %{state: state}}}), do: state
  def tests_state(%{page: %{state: state}}), do: state
  def tests_state(_other), do: nil

  @doc "The senders on a selector page whose class matches `filter`."
  def filtered_senders(%{senders: senders}, filter) do
    q = filter |> String.trim() |> String.downcase()
    Enum.filter(senders, &String.contains?(String.downcase(&1.class), q))
  end

  # ── Editing ─────────────────────────────────────────────────────────────────

  @new_method "newMethod =>\n  self"

  # Where a key has the side of a method, for the comment of the class.
  @comment "comment"
  # And for a file of the project, which has its path in place of a class.
  @file_of "file"

  # The version the workspace gives a method that the class does not have.
  @no_method "none"

  @doc "Open the editor on the method shown, or on a new one."
  # What is only in a file has nothing running to change.
  def edit(%{assigns: %{page: %{unloaded: %{}}}} = socket, _what), do: socket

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

  # Without a version it couldn't be read, and an edit could replace an unseen one.
  def edit(
        %{assigns: %{page: %{name: class, comment_version: version} = page}} = socket,
        "comment"
      )
      when is_binary(version),
      do: open_editor(socket, {class, @comment, nil}, page.doc || "", version)

  def edit(%{assigns: %{text: %{path: path, source: text, version: version}}} = socket, "file")
      when is_binary(version),
      do: open_editor(socket, {path, @file_of, nil}, text, version)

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
    |> assign(:editing, %{
      key: key,
      text: draft.text,
      rev: System.unique_integer([:positive]),
      start: start(key, draft)
    })
    |> change_drafts(&Map.put(&1, key, draft))
  end

  # What the page needs to know to send a draft by itself, for `take_draft/2`.
  defp start({class, side, selector}, %{base: base, version: version}),
    do: %{class: class, side: side, selector: selector, base: base, version: version}

  @doc """
  Keep a text that was typed while the page had no connection, with what its edit started
  from. One that says something else is no draft.
  """
  def take_draft(socket, %{
        "class" => class,
        "side" => side,
        "selector" => selector,
        "base" => base,
        "version" => version,
        "text" => text
      })
      when is_binary(class) and side in ["instance", "class", @comment, @file_of] and
             (is_binary(selector) or is_nil(selector)) and is_binary(base) and
             (is_binary(version) or is_nil(version)) and is_binary(text) do
    draft = %{base: base, version: version, text: text}
    change_drafts(socket, &Map.put(&1, {class, side, selector}, draft))
  end

  def take_draft(socket, _draft), do: socket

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

  @doc "The open edit when it is of the class's comment, else `nil`."
  def comment_edit(%{key: {_class, @comment, _}} = editing), do: editing
  def comment_edit(_editing), do: nil

  @doc "Whether something was typed for the comment of `class` and not accepted."
  def comment_draft?(drafts, class), do: typed?(drafts[{class, @comment, nil}])

  @doc """
  The comment that is there now, as `%{lines, version}`, when it is no longer the one that
  the open edit started from; else nil.
  """
  def comment_instead(%{editing: %{key: {_, @comment, _} = key}, drafts: drafts, page: page})
      when is_map_key(page, :comment_version) do
    with %{version: version} when version != page.comment_version <- drafts[key],
         true <- is_binary(page.comment_version),
         do: %{lines: SourceLines.split(page.doc || ""), version: page.comment_version},
         else: (_ -> nil)
  end

  def comment_instead(_assigns), do: nil

  @doc "The open edit when it is of the file on the page, else `nil`."
  def file_edit(%{key: {path, @file_of, _}} = editing, %{path: path}), do: editing
  def file_edit(_editing, _text), do: nil

  @doc "Whether something was typed for the file `path` and not accepted."
  def file_draft?(drafts, path), do: typed?(drafts[{path, @file_of, nil}])

  @doc "As `comment_instead/1`, for the text of a file."
  def file_instead(%{editing: %{key: {path, @file_of, _} = key}, drafts: drafts, text: text}) do
    with %{path: ^path, version: now} when is_binary(now) <- text,
         %{version: version} when version != now <- drafts[key],
         do: %{lines: SourceLines.split(text.text), version: now},
         else: (_ -> nil)
  end

  def file_instead(_assigns), do: nil

  def cancel_edit(%{assigns: %{editing: %{key: key}}} = socket) do
    socket |> assign(editing: nil, edit_error: nil) |> change_drafts(&Map.delete(&1, key))
  end

  def cancel_edit(socket), do: socket

  @doc "Close the editor when the page moved away from what it edits; the draft is kept."
  def leave_editor(%{assigns: %{editing: nil}} = socket), do: socket

  def leave_editor(%{assigns: %{editing: %{key: key}, page: page, method: method}} = socket) do
    here? =
      case key do
        {path, @file_of, nil} ->
          match?(%{path: ^path}, socket.assigns.text)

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

      label =
        case side do
          @file_of -> class
          @comment -> "Comment of #{class}"
          "class" -> "#{class} class » #{name}"
          _instance -> "#{class} » #{name}"
        end

      to = place(class, side, selector)
      key = draft_key({class, side, selector})
      %{key: key, class: class, label: label, to: to, text: text}
    end
  end

  @doc "The page of what was edited."
  def place(path, @file_of, _selector), do: Paths.file(path)
  def place(class, _side, nil), do: Paths.class(class)
  def place(class, side, selector), do: Paths.method(class, side, selector)

  @doc """
  What was typed for the methods of `class`, and not accepted, goes on under `name`.
  Where something was typed for an earlier class of that name, both stay as they are.
  """
  def rename_drafts(socket, class, name) do
    socket
    |> assign(editing: nil, edit_error: nil)
    |> change_drafts(fn drafts ->
      Enum.reduce(drafts, drafts, fn
        {{^class, side, selector} = old, draft}, acc when side != @file_of ->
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

  def accept(%{assigns: %{editing: %{key: {class, @comment, nil} = key}}} = socket, text, over)
      when is_binary(text) do
    socket = keep_draft(socket, text)
    base_version = over || socket.assigns.drafts[key].version
    params = %{class: class, comment: text, base_version: base_version}

    cond do
      String.trim(text) == "" ->
        {:refused, assign(socket, :edit_error, "Write something first.")}

      true ->
        case Facade.dispatch(:save_class_comment, params, RequestContext.build(socket)) do
          {:ok, _class} ->
            {:saved, class, @comment, nil, accepted(socket, key)}

          {:ok, _class, warnings} ->
            note = %{key: {class, nil, nil}, text: Warnings.below("Accepted.", warnings)}
            {:saved, class, @comment, nil, socket |> accepted(key) |> assign(:edit_note, note)}

          {:error, reason} when elem(reason, 1) == :stale_edit ->
            # The page then has the other comment, and `comment_instead/1` offers to replace it.
            # Where it can't be read, the refusal says why.
            socket = socket |> assign(:edit_error, nil) |> show_class(class)
            why = if comment_instead(socket.assigns), do: nil, else: error_text({:error, reason})
            {:refused, assign(socket, :edit_error, why)}

          other ->
            {:refused, assign(socket, :edit_error, error_text(other))}
        end
    end
  end

  def accept(%{assigns: %{editing: %{key: {path, @file_of, nil} = key}}} = socket, text, over)
      when is_binary(text) do
    socket = keep_draft(socket, text)
    version = over || socket.assigns.drafts[key].version

    params = %{
      path: path,
      text: Texts.written(socket.assigns.text, text),
      base_version: if(version != Texts.none(), do: version)
    }

    case Facade.dispatch(:save_file, params, RequestContext.build(socket)) do
      {:ok, _path} ->
        {:saved, path, @file_of, nil, accepted(socket, key)}

      {:error, reason} when elem(reason, 1) == :stale_edit ->
        # As for the comment of a class.
        socket = socket |> assign(:edit_error, nil) |> Texts.show_file(path)
        why = if file_instead(socket.assigns), do: nil, else: error_text({:error, reason})
        {:refused, assign(socket, :edit_error, why)}

      other ->
        {:refused, assign(socket, :edit_error, error_text(other))}
    end
  end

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
          # The workspace puts an empty line between the errors, here they are lines.
          text = other |> error_text() |> String.replace("\n\nLine ", "\nLine ")
          {:refused, assign(socket, :edit_error, text)}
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
