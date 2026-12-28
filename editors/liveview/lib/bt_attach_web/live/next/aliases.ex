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
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.SystemBrowser

  @doc """
  Every alias, as `ClassList.groups/7` lists them. A name that two packages have is one row,
  the project's own first.
  """
  def listed(ctx) do
    with {:ok, rows} <- rows(ctx) do
      {:ok,
       rows
       |> Enum.map(&Code.other(&1, &1["name"], Paths.alias(&1["name"]), "Type alias"))
       |> Enum.sort_by(&Code.place(&1.origin))
       |> Enum.uniq_by(& &1.name)}
    end
  end

  @doc "Show what is declared under `name`: one alias, or one for each package that has it."
  def show(socket, name) do
    ctx = RequestContext.build(socket)

    page =
      case rows(ctx) do
        {:ok, rows} ->
          found =
            for(%{"name" => ^name} = row <- rows, do: declared(row, ctx))
            |> Enum.sort_by(&Code.place(&1.origin))

          error = if found == [], do: "There is no type alias with this name."
          %{name: name, declared: found, error: error}

        {:error, message} ->
          %{name: name, declared: [], error: message}
      end

    assign(socket, alias: page, erlang: nil, page: nil, method: nil, uses: nil)
  end

  defp declared(row, ctx) do
    package = text(row, "package")

    %{
      package: package,
      origin: text(row, "source_origin"),
      doc: text(row, "doc"),
      lines:
        SourceLines.split("type #{SystemBrowser.alias_head(row)} = #{text(row, "expansion")}"),
      path: SystemBrowser.clean_native_path(row["source_file"]),
      file: file(row["name"], package, ctx)
    }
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
end
