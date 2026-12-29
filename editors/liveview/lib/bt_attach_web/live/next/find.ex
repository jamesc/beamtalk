# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Find do
  @moduledoc """
  "Go to anything" in `/next` (ADR 0169 Decision 1): classes, selectors, type
  aliases and Erlang modules by name. A selector that many classes implement is one result ("In 52 classes"),
  which opens its page; one that a single class implements opens that method.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.RequestContext

  @shown 12

  def init_assigns,
    do: %{finding: false, find_index: [], find_query: "", find_error: nil, hits: []}

  @doc "Open the search. The index is read now, so a class made a moment ago is in it."
  def open(socket) do
    socket = Code.retry_others(socket)

    others =
      for row <- socket.assigns.others |> Code.other_rows() |> Enum.uniq_by(& &1.to),
          do: %{label: row.name, note: row.kind, to: row.to}

    {index, error} =
      case Facade.dispatch(:symbols, %{scope: "all"}, RequestContext.build(socket)) do
        {:value, %{"classes" => classes}} when is_list(classes) -> {index(classes), nil}
        other -> {[], Code.error_text(other)}
      end

    assign(socket,
      finding: true,
      find_index: index ++ others,
      find_query: "",
      find_error: error || Code.others_error(socket.assigns.others),
      hits: []
    )
  end

  def close(socket), do: assign(socket, init_assigns())

  def search(socket, query) do
    socket
    |> assign(:find_query, query)
    |> assign(:hits, hits(socket.assigns.find_index, query))
  end

  @doc "The searchable entries of a `symbols` answer: every class, and every selector once."
  def index(classes) do
    class_entries =
      for %{"name" => name} when is_binary(name) <- classes,
          do: %{label: name, note: "Class", to: Paths.class(name)}

    selector_entries =
      for(
        %{"name" => class, "methods" => methods} when is_list(methods) <- classes,
        %{"selector" => selector} = method when is_binary(selector) <- methods,
        do: {selector, class, if(method["class_side"] == true, do: "class", else: "instance")}
      )
      |> Enum.group_by(&elem(&1, 0))
      |> Enum.map(fn
        {selector, [{_, class, side}]} ->
          %{label: selector, note: "In #{class}", to: Paths.method(class, side, selector)}

        {selector, found} ->
          classes = found |> Enum.uniq_by(&elem(&1, 1)) |> length()

          note =
            if classes == 1, do: "In #{found |> hd() |> elem(1)}", else: "In #{classes} classes"

          %{label: selector, note: note, to: Paths.uses(selector)}
      end)

    class_entries ++ selector_entries
  end

  @doc "The best matches for `query`: exact names, then names starting with it, then the rest."
  def hits(index, query) do
    case query |> String.trim() |> String.downcase() do
      "" ->
        []

      q ->
        index
        |> Enum.map(&{rank(String.downcase(&1.label), q), &1})
        |> Enum.reject(&match?({nil, _}, &1))
        |> Enum.sort_by(fn {rank, entry} -> {rank, String.length(entry.label), entry.label} end)
        |> Enum.take(@shown)
        |> Enum.map(&elem(&1, 1))
    end
  end

  defp rank(name, q) do
    cond do
      name == q or name == q <> ":" -> 0
      String.starts_with?(name, q) -> 1
      String.contains?(name, q) -> 2
      true -> nil
    end
  end
end
