# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Packages do
  @moduledoc """
  The page of one loaded package in `/next`: what its `beamtalk.toml` says about it for
  people, which packages it needs and which need it (BT-7367).
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [trouble: 1, words: 1]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Home
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.RequestContext

  @doc "Show the package `name`."
  def show(socket, name) do
    page =
      case Facade.dispatch(:packages, %{}, RequestContext.build(socket)) do
        {:ok, rows} ->
          case {Enum.find(rows, &(&1["name"] == name)), Home.own?(socket.assigns.project, name)} do
            {nil, false} -> %{name: name, error: "No package with this name is loaded."}
            # The project is there before its application is.
            {nil, true} -> page(%{"name" => name}, rows)
            {row, _own?} -> page(row, rows)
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

  defp page(%{"name" => name} = row, rows) do
    %{
      name: name,
      error: nil,
      version: text(row["version"]),
      description: text(row["description"]),
      licenses: texts(row["licenses"]),
      source: source(text(row["repository"]), text(row["fetched_from"])),
      documentation: text(row["documentation"]),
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
    </section>
    """
  end

  attr :label, :string, required: true
  attr :to, :string, required: true

  defp address(assigns) do
    ~H"""
    <div class="sec">
      <h2>{@label}</h2>
      <p :if={not web?(@to)} class="path">{@to}</p>
      <p :if={web?(@to)}>
        <a href={@to} class="link" target="_blank" rel="noopener noreferrer">
          {String.replace_prefix(@to, "https://", "")}<span class="sr"> (opens a new tab)</span>
        </a>
      </p>
    </div>
    """
  end

  # The build checks the addresses too, but a package can come from another one.
  defp web?(address) do
    match?(
      {:ok, %URI{scheme: "https", host: host, userinfo: nil}} when host not in [nil, ""],
      URI.new(address)
    )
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
