# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Aliases do
  @moduledoc """
  The type aliases of the loaded packages in `/next` (ADR 0108): the rows of the class
  list and the page of one name. An alias is gone once the code is compiled, so all
  there is to see is what the workspace kept of its declaration.
  """

  import Phoenix.Component, only: [assign: 2]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Native
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.RequestContext

  @doc "Every alias, as `Code.other/4`. A name that two packages have is there twice."
  def listed(ctx) do
    with {:ok, rows} <- rows(ctx) do
      {:ok,
       for(row <- rows, do: Code.other(row, row["name"], Paths.alias(row["name"]), "Type alias"))}
    end
  end

  @doc "Show what is declared under `name`: one alias, or one for each package that has it."
  def show(socket, name) do
    ctx = RequestContext.build(socket)

    classes = socket.assigns.rows

    page =
      case rows(ctx) do
        {:ok, rows} ->
          found =
            for(%{"name" => ^name} = row <- rows, do: declared(row, classes, ctx))
            |> Enum.sort_by(&Code.place(&1.origin))

          if found == [],
            do: empty(name, "There is no type alias with this name."),
            else: %{name: name, declared: found, error: nil, aliases: built_from(name, rows)}

        {:error, message} ->
          empty(name, message)
      end

    {used, used_error} = if page.declared == [], do: {[], nil}, else: used(name, classes, ctx)
    page = Map.merge(page, %{used: used, used_error: used_error})

    assign(socket, alias: page, erlang: nil, page: nil, method: nil, uses: nil)
  end

  defp empty(name, error), do: %{name: name, declared: [], error: error, aliases: []}

  # The aliases that are declared with it. In an expansion, `#name` is a symbol.
  defp built_from(name, rows) do
    named = ~r/(?<![\w#])#{Regex.escape(name)}(?!\w)/

    for(
      %{"name" => other} = row when other != name <- rows,
      (text(row, "expansion") || "") =~ named,
      do: {Code.place(Code.origin(row)), other}
    )
    |> Enum.sort()
    |> Enum.map(&elem(&1, 1))
    |> Enum.uniq()
  end

  # The methods and fields whose types name it, those of the project's classes first.
  defp used(name, classes, ctx) do
    {sites, error} = Code.sites(Facade.dispatch(:type_users, %{name: name}, ctx))
    origins = Map.new(classes, &{&1["name"], Code.origin(&1)})
    {Enum.sort_by(sites, &{Code.place(origins[&1.class]), &1.class}), error}
  end

  defp declared(row, classes, ctx) do
    package = text(row, "package")
    path = Native.clean_path(row["source_file"])
    class = class(row, classes)

    %{
      package: package,
      origin: text(row, "source_origin"),
      doc: text(row, "doc"),
      see: Code.see(text(row, "doc"), classes, ctx),
      lines: SourceLines.split("type #{head(row)} = #{text(row, "expansion")}"),
      path: path,
      class: class,
      # The class shows the rest of the file.
      file: if(class == nil, do: file(row["name"], package, ctx))
    }
  end

  # The class in the file of the alias. The path of an alias starts in its package, and
  # that of a class at the root of the disk.
  defp class(alias, classes) do
    file = text(alias, "source_file")
    origin = Code.origin(alias)

    file &&
      Enum.find_value(classes, fn row ->
        path = text(row, "source_file")

        same? =
          path != nil and (path == file or String.ends_with?(path, "/" <> file)) and
            Code.origin(row) == origin and
            (origin == "project" or row["package"] == alias["package"])

        if same?, do: row["name"]
      end)
  end

  # The file it is declared in. The workspace has it for the project's own code only.
  defp file(name, package, ctx) do
    case Facade.dispatch(:browse_alias_source, %{name: name, package: package}, ctx) do
      {:value, %{"content" => content}} when is_binary(content) and content != "" ->
        SourceLines.split(String.trim_trailing(content))

      _ ->
        nil
    end
  end

  defp rows(ctx) do
    case Facade.dispatch(:browse_type_aliases, %{}, ctx) do
      {:value, rows} when is_list(rows) ->
        {:ok, for(%{"name" => name} = row when is_binary(name) <- rows, do: row)}

      {:error, reason} ->
        {:error, FacadeError.render(reason)}

      other ->
        {:error, FacadeError.render({:unexpected_reply, other})}
    end
  end

  # A wire value as text; the workspace sends `null` for "none".
  defp text(row, key) do
    case row[key] do
      value when is_binary(value) and value != "" -> value
      _ -> nil
    end
  end

  @doc "What an alias is called, with what it is for: `Name(K, V)` (ADR 0164)."
  def head(%{"name" => name, "params" => [_ | _] = params}),
    do: "#{name}(#{Enum.join(params, ", ")})"

  def head(%{"name" => name}), do: name
end
