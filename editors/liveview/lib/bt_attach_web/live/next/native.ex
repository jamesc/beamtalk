# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Native do
  @moduledoc """
  The Erlang behind a `native:` class (ADR 0056, ADR 0101) in `/next`: the function
  that a `self delegate` method runs, shown under the method, and the page of the
  whole `.erl` file, also of a module that is behind no class. Both can only be read
  here.

  The workspace says where the function is; nothing here looks for it. The colours
  come from Erlang's own scanner.
  """

  import Phoenix.Component, only: [assign: 2]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.RequestContext

  @doc """
  The Erlang that `class`'s native method runs, as `%{module, function, lines}`.
  `function` is `nil` when the workspace could not tell which one it is, and `file?`
  is false when the module came without its source.
  """
  def behind(class, side, selector, ctx) do
    params = %{class: class, side: side, selector: selector}

    case source(Facade.dispatch(:browse_native_source, params, ctx)) do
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

    ctx = RequestContext.build(socket)
    show(socket, class, nil, source(Facade.dispatch(:browse_native_source, params, ctx)), ctx)
  end

  @doc """
  Show the Erlang module `module`, whether a class is behind it or not. The list of
  modules has to be read before: a workspace that just started finds a module by its name
  only after that, and a pasted link would say that there is none.
  """
  def show_module(socket, module) do
    socket = Code.retry_others(socket)
    ctx = RequestContext.build(socket)
    source = source(Facade.dispatch(:browse_native_module_source, %{module: module}, ctx))
    show(socket, nil, module, source, ctx)
  end

  defp show(socket, class, module, source, ctx) do
    file =
      case source do
        {:ok, source} ->
          {callers, callers_error} = callers(source.module, ctx)

          %{
            class: class,
            module: source.module,
            path: source.path,
            lines: source.text && lines(source.text),
            marked: source.function && source.function.from..source.function.to,
            callers: callers,
            callers_error: callers_error,
            error: nil
          }

        {:error, message} ->
          %{
            class: class,
            module: module,
            path: nil,
            lines: nil,
            marked: nil,
            callers: [],
            callers_error: nil,
            error: message
          }
      end

    assign(socket, erlang: file, alias: nil, page: nil, method: nil, uses: nil)
  end

  defp callers(module, ctx) do
    Code.sites(Facade.dispatch(:callers_of_native_module, %{module: module}, ctx))
  end

  @doc "The names of the Erlang modules of every loaded package, as `Code.other/4`."
  def listed(ctx) do
    case Facade.dispatch(:browse_native_modules, %{}, ctx) do
      {:value, rows} when is_list(rows) ->
        {:ok,
         for(
           %{"module" => module} = row when is_binary(module) <- rows,
           do: Code.other(row, module, Paths.module(module), "Erlang")
         )}

      other ->
        {:error, Code.error_text(other)}
    end
  end

  defp source(reply) do
    case reply do
      {:value, %{"backing_module" => module} = reply} when is_binary(module) ->
        text = if is_binary(reply["content"]), do: reply["content"]

        {:ok,
         %{
           module: module,
           path: clean_path(reply["source_file"]),
           text: text,
           function: text && function(reply["selected_function"])
         }}

      {:error, reason} ->
        {:error, FacadeError.render(reason)}

      _ ->
        {:error, "The workspace did not answer."}
    end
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

  @roots ~w(apps deps src native lib)
  @doc """
  The path of a source file as it is shown: from the project's own folder on, never the
  folders of the machine, which can be another person's (BT-2668). Nil when there is none.
  """
  def clean_path(path) when is_binary(path) and path != "" do
    if String.starts_with?(path, "/") do
      segments = String.split(path, "/", trim: true)

      case Enum.find_index(segments, &(&1 in @roots)) do
        nil -> List.last(segments)
        idx -> segments |> Enum.drop(idx) |> Enum.join("/")
      end
    else
      # Already relative (no leading "/"): trust it as the project-relative form.
      path
    end
  end

  def clean_path(_), do: nil
end
