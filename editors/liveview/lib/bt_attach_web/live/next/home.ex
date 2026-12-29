# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Home do
  @moduledoc """
  What the page of the workspace's own project says besides what every package's page does
  (BT-7376): where one was last, where to begin reading, what is not saved or committed,
  and in a new project what to do first. `/next` opens on this page.
  """

  use BtAttachWeb, :html

  import Phoenix.LiveView, only: [get_connect_params: 1, start_async: 3]

  alias BtAttach.Facade
  alias BtAttach.LastPage
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.TestFiles
  alias BtAttachWeb.Live.Next.Tests
  alias BtAttachWeb.Live.RequestContext

  # The places that are gone back to. An object may not be there any more, and the other
  # places are one click away from everywhere.
  @kept [:class, :method, :erlang, :module, :alias, :package, :uses]

  # A project with at most this many classes, and nothing read yet, is a new one:
  # `beamtalk new` writes two.
  @new_project 2

  def init_assigns do
    %{
      # The page read last, as of `BtAttach.LastPage`.
      last: nil,
      # The page that this window has gone to, and whether it only comes back to its page.
      gone_to: nil,
      comes_back: false,
      # How many files Git sees as changed; nil until it is known, or without Git.
      uncommitted: nil,
      # Whether Git is asked now, and whether it has to be asked once more after that.
      counting: false,
      count_again: false
    }
  end

  def restore(socket) do
    # The browser counts how often a window has connected since it was opened.
    comes_back = (get_connect_params(socket)["_mounts"] || 0) > 0
    assign(socket, last: LastPage.load(), comes_back: comes_back)
  end

  @doc "Keep the page that is shown now, if it is one to go back to."
  def keep(%{assigns: %{comes_back: true, path: path}} = socket),
    do: assign(socket, comes_back: false, gone_to: path)

  def keep(%{assigns: %{attached: true, place: place} = a} = socket) when place in @kept do
    class = if place in [:class, :method, :erlang], do: a.params["class"]
    last = %{path: a.path, title: a.page_title, class: class}

    # Stored although it is the same as before: another window may have stored one since.
    if a.path == nil or own?(a) or missing?(a) or last(last, a.rows) == nil do
      socket
    else
      LastPage.store(last)
      assign(socket, last: last, gone_to: a.path)
    end
  end

  def keep(socket), do: socket

  @doc """
  `keep/1` after the connection was lost: only for a page that was opened meanwhile. All
  windows come back at about the same time, and not in the order in which they were used.
  """
  def keep_new(%{assigns: %{gone_to: path, path: path}} = socket), do: socket
  def keep_new(socket), do: keep(socket)

  defp own?(%{place: :package, params: %{"name" => name}, project: project}),
    do: own?(project, name)

  defp own?(_assigns), do: false

  @doc "Whether the package `name` is the workspace's own project."
  def own?(%{name: name}, name), do: true
  def own?(_project, _name), do: false

  defp missing?(a) do
    Enum.any?([a.page, a.method, a.erlang, a.alias, a.package, a.uses], fn shown ->
      match?(%{error: error} when is_binary(error), shown)
    end)
  end

  @doc """
  Ask Git how many files changed, beside the page: in a big project it takes a while. Git
  is asked once at a time.
  """
  def count(%{assigns: %{counting: true}} = socket), do: assign(socket, :count_again, true)

  def count(socket) do
    ctx = RequestContext.build(socket)

    socket
    |> assign(counting: true, count_again: false)
    |> start_async(:count_git, fn -> Facade.dispatch(:git_status, %{}, ctx) end)
  end

  @doc "Take the answer to `count/1`."
  def counted(%{assigns: %{count_again: again}} = socket, result) do
    uncommitted =
      case result do
        {:ok, {:ok, %{files: files} = status}} ->
          {length(Changes.in_git(files)), Map.get(status, :truncated) == true}

        _no_repository_or_no_answer ->
          nil
      end

    socket = assign(socket, uncommitted: uncommitted, counting: false)
    if again, do: count(socket), else: socket
  end

  attr :state, :map, required: true, doc: "the assigns of `NextLive`"
  attr :work, :boolean, required: true, doc: "whether the Workspace panel is there"
  attr :unloaded, :boolean, required: true, doc: "whether what the project has isn't known yet"

  @doc "The rows of the project's page that only it has."
  def rows(%{state: a} = assigns) do
    classes = project_classes(a.rows)
    last = last(a.last, a.rows)
    empty? = classes == []
    new? = a.last == nil and length(classes) <= @new_project and not assigns.unloaded
    try = if("Main" in classes, do: "Main", else: main_class(a.project, a.rows))
    # Nothing is said of tests while it isn't known that there are any.
    some? = Tests.classes(a.rows) != []
    tests? = some? or a.test_files.state == "failed"

    steps = %{
      make: empty? and a.role == :owner,
      try: if(assigns.work, do: try),
      # The row of the tests has the same link.
      tests: not empty? and not tests?,
      ask: a.agent != nil and assigns.work
    }

    assigns =
      assign(assigns,
        last: last,
        reading: reading(a.project, a.rows),
        changes: changes(a),
        tests?: a.attached and tests?,
        more?: some? and (TestFiles.unsure(a.test_files) != nil or a.test_files.broken != []),
        steps: if(new? and Enum.any?(Map.values(steps)), do: steps)
      )

    ~H"""
    <div :if={@last} class="sec">
      <h2>Go on with</h2>
      <p><.link patch={@last.path} class="link">{@last.title}</.link></p>
    </div>
    <%!-- One that doesn't run has its banner above every page, with a button to start it. --%>
    <div :if={@state.attached and @state.application_runs} class="sec">
      <h2>Application</h2>
      <p>Running <.link patch={Paths.processes()} class="link">Processes</.link></p>
    </div>
    <div :if={@tests?} class="sec">
      <h2>Tests</h2>
      <p>
        <Tests.outcome of={:all} state={@state} where={false} />
        <span :if={@more?} class="mute">There may be more.</span>
        <.link patch={Paths.tests()} class="link">Open the tests</.link>
      </p>
    </div>
    <div :if={@reading != []} class="sec">
      <h2>Begin reading</h2>
      <p>
        <.link :for={{name, to} <- @reading} patch={to} class="link">{name}</.link>
      </p>
    </div>
    <div :if={@changes != []} class="sec">
      <h2>Changes</h2>
      <p><.link patch={Paths.changes()} class="link">{Enum.join(@changes, " · ")}</.link></p>
    </div>
    <div :if={@steps} class="sec">
      <h2>First steps</h2>
      <p>
        <button
          :if={@steps.make}
          type="button"
          class="link"
          phx-click="structure"
          phx-value-what="new-class"
        >
          Make a class
        </button>
        <button
          :if={@steps.try}
          type="button"
          class="link"
          phx-click="work_try"
          phx-value-code={@steps.try <> " "}
        >
          Try {@steps.try} in the Workspace
        </button>
        <.link :if={@steps.tests} patch={Paths.tests()} class="link">Open the tests</.link>
        <button
          :if={@steps.ask}
          type="button"
          class="link"
          phx-click="box"
          phx-value-mode="ask"
        >
          Ask the agent
        </button>
      </p>
    </div>
    """
  end

  # A class that is not there, or was removed or renamed, is not one to go back to.
  defp last(%{class: class} = last, rows) when is_binary(class),
    do: if(Enum.any?(rows, &(&1["name"] == class)), do: last)

  defp last(last, _rows), do: last

  defp reading(project, rows) do
    class = main_class(project, rows)
    texts = project[:texts] || []
    text = fn name -> if name in texts, do: {name, Paths.text(name)} end

    Enum.reject(
      [text.("README.md"), class && {class, Paths.class(class)}, text.("AGENTS.md")],
      &is_nil/1
    )
  end

  @doc """
  The class to begin with: the one that starts the application, or else `Main`, or the one
  named like the project, or the first.
  """
  def main_class(project, rows) do
    classes = project_classes(rows)
    named = plain(project.name)

    Enum.find([project[:supervisor], "Main"], &(&1 in classes)) ||
      Enum.find(classes, &(plain(&1) == named)) ||
      if(classes != [], do: Code.first_class(rows))
  end

  defp plain(name), do: name |> String.replace(["_", "-"], "") |> String.downcase()

  defp project_classes(rows) do
    for row <- rows,
        Code.origin(row) == "project",
        row["is_test"] != true,
        # One that is only in a test file helps the tests.
        not TestFiles.unloaded?(row),
        do: row["name"]
  end

  defp changes(%{changes: changes, uncommitted: uncommitted}) do
    unsaved = if changes != [], do: ["#{length(changes)} not saved"], else: []

    committed =
      case uncommitted do
        {count, more?} when count > 0 ->
          ["#{if more?, do: "more than "}#{Changes.count(count, "file")} not committed"]

        _none ->
          []
      end

    unsaved ++ committed
  end
end
