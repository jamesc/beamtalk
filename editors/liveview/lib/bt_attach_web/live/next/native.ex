# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Native do
  @moduledoc """
  The Erlang behind a `native:` class (ADR 0056, ADR 0101) in `/next`: the function
  that a `self delegate` method runs, shown under the method, and the page of the
  whole `.erl` file. Both can only be read here.

  The workspace says where the function is; nothing here looks for it. The colours
  come from Erlang's own scanner.
  """

  import Phoenix.Component, only: [assign: 2]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.SystemBrowser

  @doc """
  The Erlang that `class`'s native method runs, as `%{module, function, lines}`.
  `function` is `nil` when the workspace could not tell which one it is, and `file?`
  is false when the module came without its source.
  """
  def behind(class, side, selector, ctx) do
    case source(%{class: class, side: side, selector: selector}, ctx) do
      {:ok, source} ->
        {function, lines} = excerpt(source)

        %{
          module: source.module,
          file?: source.text != nil,
          function: function && function.name,
          lines: lines
        }

      {:error, _message} ->
        nil
    end
  end

  defp excerpt(%{function: nil}), do: {nil, []}

  defp excerpt(%{text: text, function: function}) do
    lines =
      text
      |> String.split("\n")
      |> Enum.slice((function.from - 1)..(function.to - 1)//1)
      |> Enum.join("\n")
      |> lines()

    {function, lines}
  end

  @doc "Show the Erlang file behind `class`, at the function `{side, selector}` runs if given."
  def show_file(socket, class, method \\ nil) do
    params =
      case method do
        nil -> %{class: class}
        {side, selector} -> %{class: class, side: side, selector: selector}
      end

    file =
      case source(params, RequestContext.build(socket)) do
        {:ok, source} ->
          %{
            class: class,
            module: source.module,
            path: source.path,
            lines: source.text && lines(source.text),
            marked: source.function && source.function.from..source.function.to,
            error: nil
          }

        {:error, message} ->
          %{class: class, module: nil, path: nil, lines: nil, marked: nil, error: message}
      end

    assign(socket, erlang: file, page: nil, method: nil, uses: nil)
  end

  defp source(params, ctx) do
    case Facade.dispatch(:browse_native_source, params, ctx) do
      {:value, %{"backing_module" => module} = reply} when is_binary(module) ->
        text = if is_binary(reply["content"]), do: utf8(reply["content"])

        {:ok,
         %{
           module: module,
           path: SystemBrowser.clean_native_path(reply["source_file"]),
           text: text,
           function: text && function(reply["selected_function"])
         }}

      {:error, reason} ->
        {:error, FacadeError.render(reason)}

      _ ->
        {:error, "The workspace did not answer."}
    end
  end

  # The bytes of the file as they are on disk. Erlang source is UTF-8 or, when its
  # first lines say so, Latin-1.
  defp utf8(bytes) do
    if String.valid?(bytes), do: bytes, else: :unicode.characters_to_binary(bytes, :latin1)
  end

  defp function(%{"name" => name, "arity" => arity, "line" => from, "end_line" => to}),
    do: %{name: "#{name}/#{arity}", from: from, to: to}

  # `null` over distribution.
  defp function(_none), do: nil

  @doc """
  The lines of Erlang `text` as `Components.erlang/1` shows them. A segment is plain
  text, or `{:token, kind, text}` for a comment, a string or a reserved word. Text
  that is not whole Erlang is shown without colours.
  """
  def lines(text) do
    by_line = text |> tokens() |> Enum.group_by(&elem(&1, 0))

    for {line, n} <- text |> String.split("\n") |> Enum.with_index(1) do
      %{
        indent: SourceLines.indent(line),
        segments: segments(String.codepoints(line), 1, Map.get(by_line, n, []))
      }
    end
  end

  defp segments(rest, _at, []), do: plain(rest)

  defp segments(chars, at, [{_line, column, kind, word} | tokens]) do
    {before, rest} = Enum.split(chars, column - at)
    size = length(String.codepoints(word))

    plain(before) ++
      [{:token, kind, word} | segments(Enum.drop(rest, size), column + size, tokens)]
  end

  defp plain([]), do: []
  defp plain(chars), do: [Enum.join(chars)]

  # The coloured tokens as `{line, column, kind, text}`, one for each line of them.
  # The words of a module that the workspace runs are all that this can add to the
  # atom table.
  defp tokens(text) do
    case :erl_scan.string(String.to_charlist(text), {1, 1}, [:text, :return_comments]) do
      {:ok, tokens, _end} -> Enum.flat_map(tokens, &coloured/1)
      {:error, _reason, _at} -> []
    end
  end

  defp coloured(token) do
    if kind = kind(:erl_scan.category(token)) do
      {line, column} = :erl_scan.location(token)

      token
      |> :erl_scan.text()
      |> List.to_string()
      |> String.split("\n")
      |> Enum.with_index()
      |> Enum.reject(fn {word, _n} -> word == "" end)
      |> Enum.map(fn {word, n} -> {line + n, if(n == 0, do: column, else: 1), kind, word} end)
    else
      []
    end
  end

  defp kind(:comment), do: "comment"
  defp kind(kind) when kind in [:string, :char], do: "string"
  defp kind(category), do: if(:erl_scan.reserved_word(category), do: "keyword")
end
