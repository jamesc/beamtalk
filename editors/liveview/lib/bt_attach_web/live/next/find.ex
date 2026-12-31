# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Find do
  @moduledoc """
  "Go to anything" in `/next` (ADR 0169 Decision 1): classes, selectors, type
  aliases and Erlang modules by name. A selector that many classes implement is one result ("In 52 classes"),
  which opens its page; one that a single class implements opens that method.

  Below the names are the places with these words in the text of the code (BT-7505). The
  workspace looks for them after a pause in the typing, and the names don't wait for it.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3]
  import Phoenix.LiveView, only: [cancel_async: 2, start_async: 3]

  import BtAttachWeb.Live.Next.Components, only: [site_label: 1]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.TestFiles
  alias BtAttachWeb.Live.RequestContext

  @shown 12

  # The places in the text that are listed at first.
  @places 5
  # Fewer characters are in almost every method.
  @text_from 3

  # `find_index` is `nil` while it is read. `find_enter`: Enter was pressed meanwhile.
  # `find_text` is `nil` while nothing is looked for in the text, `:reading`, or
  # `%{sites:, total:, error:}`, for the words `find_words`.
  def init_assigns,
    do: %{
      finding: false,
      find_index: [],
      find_query: "",
      find_enter: false,
      find_error: nil,
      find_text: nil,
      find_words: "",
      find_all: false,
      hits: []
    }

  @doc """
  Open the search at once, and read the index meanwhile: in a large project that
  takes long enough to type a name. It is read each time, so a class made a moment ago
  is in it.
  """
  def open(socket) do
    socket
    |> Code.retry_others()
    |> assign(init_assigns())
    |> assign(:finding, true)
    |> read_index()
  end

  @doc "The test files were read meanwhile: an open search looks in them too."
  def again(%{assigns: %{finding: true}} = socket), do: read_index(socket)
  def again(socket), do: socket

  defp read_index(%{assigns: %{others: others, rows: rows}} = socket) do
    ctx = RequestContext.build(socket)
    # Those of the test files that are not loaded, which the workspace leaves out.
    tests = Enum.filter(rows, &TestFiles.unloaded?/1)
    protocols = for %{"is_protocol" => true, "name" => name} <- rows, into: MapSet.new(), do: name

    socket
    |> assign(:find_index, nil)
    |> start_async(:find_index, fn -> read(others, tests, protocols, ctx) end)
  end

  defp read(others, tests, protocols, ctx) do
    {index, error} =
      case Facade.dispatch(:symbols, %{scope: "all"}, ctx) do
        {:value, %{"classes" => classes}} when is_list(classes) ->
          {index(classes ++ tests, protocols), nil}

        other ->
          {index(tests), Code.error_text(other)}
      end

    {index ++ other_index(others), error || Code.others_error(others)}
  end

  @doc "The searchable entries of the type aliases and Erlang modules that could be read."
  def other_index(others) do
    for row <- others |> Code.other_rows() |> Enum.uniq_by(& &1.to),
        do: entry(:other, row.name, row.kind, row.to, Code.place(row.origin))
  end

  @doc """
  The index has been read, or could not be: search what was typed meanwhile. Answers
  where to go if Enter was pressed too, or `nil`.
  """
  def loaded(%{assigns: %{finding: true, find_index: nil} = a} = socket, result) do
    {index, error} =
      case result do
        {:ok, read} -> read
        {:exit, reason} -> {[], Code.error_text({:error, reason})}
      end

    socket = socket |> assign(find_index: index, find_error: error) |> by_name(a.find_query)
    if a.find_enter, do: enter(socket, a.find_query), else: {nil, socket}
  end

  # Closed meanwhile.
  def loaded(socket, _result), do: {nil, socket}

  def close(socket), do: socket |> cancel_async(:find_text) |> assign(init_assigns())

  def search(socket, query), do: socket |> by_name(query) |> in_text(String.trim(query))

  defp by_name(socket, query) do
    socket
    |> assign(find_query: query, find_enter: false)
    |> assign(:hits, hits(socket.assigns.find_index || [], query))
  end

  defp in_text(%{assigns: %{find_words: words}} = socket, words), do: socket

  defp in_text(socket, words) do
    # What was asked for the words before is of no use any more.
    socket =
      socket
      |> cancel_async(:find_text)
      |> assign(find_words: words, find_text: nil, find_all: false)

    if String.length(words) < @text_from do
      socket
    else
      ctx = RequestContext.build(socket)
      pause = Application.get_env(:bt_attach, :find_pause_ms, 200)

      socket
      |> assign(:find_text, :reading)
      |> start_async(:find_text, fn ->
        Process.sleep(pause)
        {words, Facade.dispatch(:text_sites, %{text: words}, ctx)}
      end)
    end
  end

  @doc "What the workspace found in the text. Answers as `loaded/2` does."
  def found(%{assigns: %{find_words: words, find_text: :reading} = a} = socket, result) do
    case result do
      {:ok, {^words, answer}} ->
        socket = assign(socket, :find_text, text(answer))
        if a.find_enter, do: enter(socket, a.find_query), else: {nil, socket}

      {:exit, reason} when reason != {:shutdown, :cancel} ->
        {nil, assign(socket, :find_text, text({:error, reason}))}

      _older ->
        {nil, socket}
    end
  end

  # Closed meanwhile, or other words.
  def found(socket, _result), do: {nil, socket}

  defp text({:value, %{"sites" => sites, "total" => total}}),
    do: %{sites: Enum.map(sites, &place/1), total: total, error: nil}

  defp text(error), do: %{sites: [], total: 0, error: Code.error_text(error)}

  defp place(%{"class" => class, "text" => text, "from" => from, "to" => to} = row) do
    side = if row["class_side"], do: "class", else: "instance"

    {label, link} =
      case row["method"] do
        method when is_binary(method) ->
          {site_label(%{class: class, side: side, selector: method}),
           Paths.method(class, side, method)}

        # JSON's `null` comes as an atom: the comment of the class.
        _null ->
          {class, Paths.class(class)}
      end

    %{
      label: label,
      to: link,
      note: if(row["comment"], do: "comment", else: "line #{row["line"]}"),
      before: text |> binary_part(0, from) |> shortened(),
      words: binary_part(text, from, to - from),
      after: binary_part(text, to, byte_size(text) - to)
    }
  end

  # The words are to be seen in a line that is cut at its end.
  defp shortened(before) do
    if String.length(before) > 16, do: "…" <> String.slice(before, -15, 15), else: before
  end

  @doc "The places in the text that are listed now."
  def places(%{find_text: %{sites: sites}, find_all: true}), do: sites
  def places(%{find_text: %{sites: sites}}), do: Enum.take(sites, @places)
  def places(_assigns), do: []

  @doc "Whether something in the text was found, or may be."
  def text?(%{find_text: %{total: 0}}), do: false
  def text?(%{find_text: text}), do: text != nil

  @doc "Enter in the box: where the best match leads, or `nil`."
  def enter(%{assigns: %{find_index: nil}} = socket, query),
    do: {nil, socket |> search(query) |> assign(:find_enter, true)}

  def enter(socket, query) do
    socket = search(socket, query)

    case socket.assigns do
      %{hits: [%{to: to} | _]} -> {to, socket}
      %{find_text: :reading} -> {nil, assign(socket, :find_enter, true)}
      assigns -> {List.first(places(assigns))[:to], socket}
    end
  end

  @doc """
  The searchable entries of a `symbols` answer: every class, and every selector once.
  `protocols` are the names of those that are protocols, which the answer doesn't say.
  """
  def index(classes, protocols \\ MapSet.new()) do
    class_entries =
      for %{"name" => name} = class when is_binary(name) <- classes,
          do:
            :class
            |> entry(name, kind(name, protocols), Paths.class(name), distance(class))
            |> Map.put(:package, Map.get(class, "package"))

    selector_entries =
      for(
        %{"name" => name, "methods" => methods} = class when is_list(methods) <- classes,
        %{"selector" => selector} = method when is_binary(selector) <- methods,
        do: %{
          selector: selector,
          class: name,
          side: if(method["class_side"] == true, do: "class", else: "instance"),
          far: distance(class)
        }
      )
      |> Enum.group_by(& &1.selector)
      |> Enum.map(fn
        {selector, [one]} ->
          to = Paths.method(one.class, one.side, selector)
          entry(:method, selector, "In #{one.class}", to, one.far)

        {selector, found} ->
          classes = found |> Enum.uniq_by(& &1.class) |> length()
          note = if classes == 1, do: "In #{hd(found).class}", else: "In #{classes} classes"

          entry(
            :method,
            selector,
            note,
            Paths.uses(selector),
            found |> Enum.map(& &1.far) |> Enum.min()
          )
      end)

    class_entries ++ selector_entries
  end

  defp kind(name, protocols), do: if(name in protocols, do: "Protocol", else: "Class")

  # The project's own, then what it uses, then what every project has.
  defp distance(class), do: class |> Code.origin() |> Code.place()

  defp entry(kind, label, note, to, far),
    do: %{
      kind: kind,
      label: label,
      note: note,
      to: to,
      far: far,
      name: String.downcase(label),
      words: words(label)
    }

  # `FactoryStore`, `http_client` and `at:put:` are two words each.
  defp words(name) do
    ~r/[[:upper:]]+(?![[:lower:]])|[[:upper:]]?[^[:upper:]_:\s]+|[_:]+/u
    |> Regex.scan(name)
    |> List.flatten()
    |> Enum.reject(&(&1 =~ ~r/^[_:]+$/))
    |> Enum.map(&String.downcase/1)
  end

  # `FS` may stand for the first letters of two words, as in `FactoryStore`, and `JSON`
  # is one word.
  defp readings(query) do
    letters = query |> String.trim() |> String.downcase() |> String.graphemes()

    if query =~ ~r/^\s*[[:upper:]]{2,}\s*$/u,
      do: [words(query), letters],
      else: [words(query)]
  end

  @doc """
  The best matches for `query`: the exact name, then names that begin with it, or
  whose words do ("fact store" and "FacSto" find `FactoryStore`), then the rest.
  Among equals, the project stands before what it uses, that before the standard
  library, and a class before a method.

  `json@Par` looks among the classes of the package `json` only.
  """
  def hits(index, query) do
    case String.split(query, "@", parts: 2) do
      [package, name] ->
        package = String.trim(package)
        index |> Enum.filter(&(Map.get(&1, :package) == package)) |> named(name)

      [name] ->
        named(index, name)
    end
  end

  defp named(index, query) do
    case query |> String.trim() |> String.downcase() do
      "" ->
        []

      q ->
        readings = readings(query)

        index
        |> Enum.map(&{readings |> Enum.map(fn typed -> rank(&1, q, typed) end) |> Enum.min(), &1})
        |> Enum.reject(&match?({nil, _}, &1))
        |> Enum.sort_by(fn {rank, entry} ->
          {rank, entry.far, entry.kind != :class, String.length(entry.label), entry.label}
        end)
        |> Enum.take(@shown)
        |> Enum.map(&elem(&1, 1))
    end
  end

  # The first letters of a class or a type are known better than those of a method, so there
  # the beginning of any word counts as much as the beginning of a method's name.
  defp rank(entry, q, typed) do
    later = if entry.kind == :method, do: 1, else: 0

    cond do
      entry.name == q or entry.name == q <> ":" -> 0
      String.starts_with?(entry.name, q) -> 1 + later
      typed != [] and begin?(entry.words, typed) -> 2 + later
      typed != [] and each_begins?(entry.words, typed) -> 3 + later
      String.contains?(entry.name, q) -> 5
      true -> nil
    end
  end

  # Whether each of `typed` begins a word of the name, in the same order.
  defp begin?(_words, []), do: true
  defp begin?([], _typed), do: false

  defp begin?([word | words], [first | rest] = typed),
    do: begin?(words, if(String.starts_with?(word, first), do: rest, else: typed))

  # The same in any order, each of them another word.
  defp each_begins?(_words, []), do: true
  defp each_begins?(words, typed) when length(typed) > length(words), do: false

  defp each_begins?(words, [first | rest]) do
    words
    |> Enum.uniq()
    |> Enum.filter(&String.starts_with?(&1, first))
    |> Enum.any?(&each_begins?(List.delete(words, &1), rest))
  end
end
