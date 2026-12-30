# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Packages do
  @moduledoc """
  The page of one loaded package in `/next`: what its `beamtalk.toml` says about it for
  people, which packages it needs and which need it (BT-7367), and its `README.md` (BT-7474).

  The README is text by the package's authors, so it is shown as `Texts` shows the project's.
  The project's own is not here but a click away, where it is as in the project's folder and
  not as of the last build.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [trouble: 1, words: 1]

  alias BtAttach.Facade
  alias BtAttach.RepositoryFiles
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Home
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.Texts
  alias BtAttachWeb.Live.RequestContext

  @doc "Show the package `name`."
  def show(socket, name) do
    page =
      case Facade.dispatch(:packages, %{}, RequestContext.build(socket)) do
        {:ok, rows} ->
          own? = Home.own?(socket.assigns.project, name)

          case {Enum.find(rows, &(&1["name"] == name)), own?} do
            {nil, false} -> %{name: name, error: "No package with this name is loaded."}
            # The project is there before its application is.
            {nil, true} -> page(%{"name" => name}, rows)
            {row, true} -> page(row, rows)
            {row, false} -> row |> page(rows) |> Map.merge(readme(name, socket))
          end

        {:error, reason} ->
          %{name: name, error: FacadeError.render(reason)}

        other ->
          %{name: name, error: FacadeError.render({:unexpected_reply, other})}
      end

    socket
    |> assign(package: page, alias: nil, erlang: nil, page: nil, method: nil, uses: nil)
    |> Code.reveal_package(name)
  end

  # A workspace that is older than this has no such operation, and its packages no README.
  defp readme(name, socket) do
    case Facade.dispatch(:package_readme, %{package: name}, RequestContext.build(socket)) do
      {:ok, nil} -> %{}
      {:ok, readme} -> %{readme: Texts.shown(readme)}
      {:error, reason} when elem(reason, 1) == :unknown_op -> %{}
      other -> %{readme_error: Code.error_text(other)}
    end
  end

  defp page(%{"name" => name} = row, rows) do
    %{
      name: name,
      error: nil,
      version: text(row["version"]),
      description: text(row["description"]),
      licenses: texts(row["licenses"]),
      source: source(text(row["repository"]), text(row["fetched_from"])),
      documentation: text(row["documentation"]),
      address:
        RepositoryFiles.resolver(%{
          address: text(row["repository"]),
          fetched_from: text(row["fetched_from"]),
          commit: text(row["fetched_commit"]),
          directory: text(row["repository_directory"])
        }),
      readme: nil,
      readme_error: nil,
      classes: row["class_count"],
      needs: row["dependencies"] |> texts() |> Enum.sort(),
      needed_by:
        Enum.sort(for other <- rows, name in texts(other["dependencies"]), do: other["name"])
    }
  end

  # What the package says itself, or else what the lock file says of it.
  defp source(nil, nil), do: nil
  defp source(nil, page), do: {"Fetched from", page}
  defp source(address, _page), do: {"Source", address}

  # A wire value as text; the workspace sends `null` for "none", and one that is too old
  # sends nothing.
  defp text(value) when is_binary(value) and value != "", do: value
  defp text(_none), do: nil

  defp texts(values) when is_list(values), do: Enum.filter(values, &text/1)
  defp texts(_none), do: []

  attr :package, :map, required: true, doc: "as of `show/2`"
  attr :listed, :integer, required: true, doc: "how many classes the list has for it"
  attr :own, :boolean, required: true, doc: "whether it is the workspace's own project"
  attr :try, :boolean, required: true, doc: "as of `Components.doc/1`"
  attr :rows, :list, required: true, doc: "as of `Components.doc/1`"
  slot :inner_block, doc: "the rows that only this package has"

  def page(assigns) do
    ~H"""
    <section>
      <div class="title">
        <h1>{@package.name}</h1>
        <span :if={@package[:version]} class="mute">{@package.version}</span>
      </div>
      <.trouble :if={@package.error}><.words text={@package.error} /></.trouble>
      <div :if={@package.error == nil} class="facts">
        <p :if={@package.description} class="lines">{@package.description}</p>
        {render_slot(@inner_block)}
        <.address
          :if={@package.source}
          label={elem(@package.source, 0)}
          to={elem(@package.source, 1)}
        />
        <.address :if={@package.documentation} label="Documentation" to={@package.documentation} />
        <div :if={@package.licenses != []} class="sec">
          <h2>{if match?([_], @package.licenses), do: "License", else: "Licenses"}</h2>
          <p>{Enum.join(@package.licenses, ", ")}</p>
        </div>
        <.others :if={@package.needs != []} label="Needs" names={@package.needs} />
        <.others :if={@package.needed_by != []} label="Needed by" names={@package.needed_by} />
        <%!-- The number beside its name in the list, which also counts what isn't in its
        application file. Before its files are loaded there is only that. The own project
        always has it in the list. --%>
        <div :if={not @own and (@listed > 0 or @package.classes)} class="sec">
          <h2>Classes</h2>
          <p>{if @listed > 0, do: @listed, else: @package.classes}</p>
        </div>
      </div>
      <section :if={@package[:readme] || @package[:readme_error]} class="project-text readme">
        <h2 class="part">README</h2>
        <.trouble :if={@package.readme_error}><.words text={@package.readme_error} /></.trouble>
        <Texts.body
          :if={@package.readme}
          text={@package.readme}
          try={@try}
          rows={@rows}
          address={@package.address}
          comments={false}
        />
      </section>
    </section>
    """
  end

  attr :label, :string, required: true
  attr :to, :string, required: true

  defp address(assigns) do
    ~H"""
    <div class="sec">
      <h2>{@label}</h2>
      <%!-- The build checks the addresses too, but a package can come from another one. --%>
      <p :if={not RepositoryFiles.web?(@to)} class="path">{@to}</p>
      <p :if={RepositoryFiles.web?(@to)}>
        <a href={@to} class="link" target="_blank" rel="noopener noreferrer">
          {String.replace_prefix(@to, "https://", "")}<span class="sr"> (opens a new tab)</span>
        </a>
      </p>
    </div>
    """
  end

  attr :label, :string, required: true
  attr :names, :list, required: true

  defp others(assigns) do
    ~H"""
    <div class="sec">
      <h2>{@label}</h2>
      <p class="names">
        <.link :for={name <- @names} patch={Paths.package(name)} class="link">{name}</.link>
      </p>
    </div>
    """
  end
end
