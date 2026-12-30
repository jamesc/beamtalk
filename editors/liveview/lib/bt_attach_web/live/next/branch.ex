# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Branch do
  @moduledoc """
  The branch in the Changes view of `/next` (BT-7484): which one is checked out, whether
  it is the main branch of its remote, making a new one, and pushing it.

  There is no way here to another branch that exists: that would change files under the
  program that runs.

  A push is only for a front that nobody else can reach (`BtAttach.Reach`), as it uses
  the sign-ins of the person at the machine. Elsewhere the line for a terminal stands in
  its place.
  """

  use Phoenix.Component

  alias BtAttach.Facade
  alias BtAttach.Reach
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.RequestContext
  alias Phoenix.LiveView.JS

  import BtAttachWeb.Live.Next.Components, only: [trouble: 1, words: 1]
  import Phoenix.LiveView, only: [start_async: 3]

  # `branch` is `BtAttach.Workspace.git_branch/0`'s answer, or nil outside a repository;
  # `naming` is the name typed for a new branch and what was wrong with it.
  # `push` is where a push stands: `here` says whether this front may push at all, `state`
  # is nil, `:asks` (it is the main branch) or `:busy`, and the rest is about the last one.
  def init_assigns do
    %{
      branch: nil,
      naming: nil,
      looking_at_branch: false,
      push: %{
        here: Reach.beyond() == nil,
        state: nil,
        branch: nil,
        main: nil,
        page: nil,
        error: nil
      }
    }
  end

  @doc "Read which branch is checked out, beside `Changes.load_git/1`."
  def load(%{assigns: %{git: %{files: _}}} = socket) do
    case Facade.dispatch(:git_branch, %{}, RequestContext.build(socket)) do
      {:ok, branch} -> show(socket, branch)
      # The files and the commit are worth showing without it.
      _ -> assign(socket, :branch, only_named(socket.assigns.git.branch))
    end
  end

  def load(socket), do: assign(socket, branch: nil, naming: nil)

  # With nothing left to push, a refusal or a question about this branch is settled.
  defp show(%{assigns: %{push: %{branch: name}}} = socket, %{name: name, unpushed: 0} = branch),
    do: socket |> assign(:branch, branch) |> push_is(error: nil) |> keep()

  defp show(socket, branch), do: assign(socket, :branch, branch)

  defp only_named(name),
    do: %{name: name, remote: nil, main: nil, unpushed: 0, page: nil, command: nil}

  @doc "Look, beside the page, whether another branch was checked out elsewhere."
  def look(%{assigns: %{view: :changes, attached: true, looking_at_branch: false}} = socket) do
    ctx = RequestContext.build(socket)

    socket
    |> assign(:looking_at_branch, true)
    |> start_async(:look_at_branch, fn -> Facade.dispatch(:git_branch, %{}, ctx) end)
  end

  def look(socket), do: socket

  @doc "What `look/1` found: Git is read again only when it is another branch."
  def looked(socket, result) do
    socket = assign(socket, :looking_at_branch, false)

    case {result, socket.assigns} do
      {{:ok, {:ok, %{name: now}}}, %{view: :changes, branch: %{name: shown}}} when now != shown ->
        Changes.load_git(socket)

      # The same one, but pushed or committed to meanwhile.
      {{:ok, {:ok, branch}}, %{view: :changes, branch: %{}}} ->
        show(socket, branch)

      _ ->
        socket
    end
  end

  @doc "Ask for the name of a new branch."
  def ask(%{assigns: %{branch: %{}}} = socket),
    do: assign(socket, naming: %{name: "", error: nil}, committed: nil, commit_error: nil)

  def ask(socket), do: socket

  def cancel(socket), do: assign(socket, :naming, nil)

  @doc "Make the branch and go to it, with everything that is not committed."
  def make(%{assigns: %{naming: %{}}} = socket, name) do
    name = String.trim(name)

    case Facade.dispatch(:git_new_branch, %{name: name}, RequestContext.build(socket)) do
      {:ok, %{name: made, hook: hook}} ->
        socket
        |> assign(
          naming: nil,
          committed: "Made the branch #{made}. It is checked out now.",
          commit_error: hook && "A hook of the repository failed after that:\n#{hook}"
        )
        |> Changes.load_git()

      other ->
        socket
        |> Changes.load_git()
        |> assign(:naming, %{name: name, error: Code.error_text(other)})
    end
  end

  def make(socket, _name), do: socket

  @doc """
  Push `name`, the branch that stood at the button. Nothing happens if the page has another
  one by now. `main_too` answers the question, so it needs one about the same branch.
  """
  def push(socket, name, main_too \\ false)

  def push(%{assigns: %{branch: %{name: name}, push: push}} = socket, name, main_too)
      when is_binary(name) and push.state != :busy do
    if main_too and {push.state, push.branch} != {:asks, name} do
      socket
    else
      ctx = RequestContext.build(socket)
      params = %{branch: name, main_too: main_too}

      socket
      |> push_is(state: :busy, branch: name, main: nil, page: nil, error: nil)
      |> start_async(:push_branch, fn -> Facade.dispatch(:git_push, params, ctx) end)
    end
  end

  def push(socket, _name, _main_too), do: socket

  @doc "Don't push to the main branch after all."
  def keep(%{assigns: %{push: %{state: :asks}}} = socket), do: push_is(socket, state: nil)
  def keep(socket), do: socket

  @doc "What became of a push."
  def pushed(socket, {:ok, {:ok, %{pushed: false, main: main}}}),
    do: push_is(socket, state: :asks, main: main)

  def pushed(socket, {:ok, {:ok, %{pushed: true, main: main, page: page}}}),
    do: socket |> push_is(state: nil, main: main, page: page) |> look_now()

  def pushed(socket, {:ok, {:error, :push_not_here}}),
    do:
      push_is(socket, state: nil, error: "This IDE can be reached by others, so it doesn't push.")

  def pushed(socket, {:ok, other}),
    do: socket |> look_now() |> push_is(state: nil, error: Code.error_text(other))

  def pushed(socket, {:exit, _reason}),
    do: push_is(socket, state: nil, error: "The push stopped before it had an answer.")

  # With the files, if the branch was switched during the push.
  defp look_now(socket),
    do: looked(socket, {:ok, Facade.dispatch(:git_branch, %{}, RequestContext.build(socket))})

  defp push_is(socket, changed),
    do: assign(socket, :push, Map.merge(socket.assigns.push, Map.new(changed)))

  @doc "The branch as the workspace takes it with a commit: what the page shows."
  def shown(%{name: name}), do: name || ""
  def shown(nil), do: ""

  attr :branch, :map, required: true
  attr :naming, :any, required: true
  attr :waiting, :boolean, required: true, doc: "whether there are files to commit"
  attr :push, :map, required: true
  attr :role, :atom, required: true

  @doc "The branch, with the way to a new one and to its remote."
  def line(assigns) do
    %{branch: branch, push: push} = assigns
    # What the last push said counts only for the branch it was about.
    mine = push.branch != nil and push.branch == branch.name

    assigns =
      assign(assigns,
        state: if(mine, do: push.state),
        busy: push.state == :busy,
        error: if(mine, do: push.error),
        done: mine and push.state == nil and push.error == nil and branch.unpushed == 0,
        # The push may have learned that this is the main branch, which has no such page.
        page:
          if(mine and push.main == branch.name, do: nil, else: (mine && push.page) || branch.page)
      )

    ~H"""
    <div id="branch" phx-hook="BranchLook">
      <div class="line">
        <span :if={@branch.name}>Branch <span class="mono">{@branch.name}</span></span>
        <span :if={@branch.name == nil}>No branch is checked out.</span>
        <button
          :if={@role == :owner and @naming == nil}
          id="new-branch"
          type="button"
          class="link"
          phx-click="new_branch"
        >
          New branch…
        </button>
        <button
          :if={@role == :owner and @push.here and @state != :asks and (@busy or @branch.unpushed > 0)}
          id="push"
          type="button"
          class="link"
          phx-click="push_branch"
          phx-value-branch={@branch.name}
          disabled={@busy}
        >
          {if @busy, do: "Pushing…", else: "Push"}
        </button>
        <span :if={@done}>Pushed to <span class="mono">{@branch.remote}</span>.</span>
        <a
          :if={@page}
          id="pull-request"
          class="link"
          href={@page}
          target="_blank"
          rel="noopener noreferrer"
        >
          {if @page =~ "/merge_requests/", do: "Open merge request", else: "Open pull request"}
        </a>
        <span
          :if={@role == :owner and @waiting and @branch.name != nil and @branch.name == @branch.main}
          class="main-hint"
        >
          You are about to commit to <span class="mono">{@branch.name}</span>, the main branch.
        </span>
      </div>
      <div :if={@role == :owner and @state == :asks} id="push-asks" class="line">
        <span :if={@push.main}>
          <span class="mono">{@branch.name}</span>
          is the main branch of <span class="mono">{@branch.remote}</span>.
        </span>
        <span :if={@push.main == nil}>
          <span class="mono">{@branch.remote}</span>
          doesn't say which branch is its main one. It may be <span class="mono">{@branch.name}</span>.
        </span>
        <button type="button" class="btn" phx-click="push_main" phx-value-branch={@branch.name}>Push to it</button>
        <button type="button" class="link" phx-click="keep_push">Cancel</button>
      </div>
      <p :if={@role == :owner and not @push.here and @branch.unpushed > 0} id="push-elsewhere">
        To push, in a terminal: <span class="mono">{@branch.command}</span>
      </p>
      <.trouble :if={@error}><.words text={@error} /></.trouble>
      <form :if={@role == :owner and @naming} phx-submit="make_branch" class="line" id="branch-form">
        <label for="branch-in">New branch</label>
        <input
          id="branch-in"
          name="name"
          class="field mono"
          value={@naming.name}
          placeholder="fix/withdraw"
          autocomplete="off"
          autocapitalize="off"
          spellcheck="false"
          phx-mounted={JS.focus()}
          phx-keydown="keep_branch"
          phx-key="Escape"
        />
        <button type="submit" class="btn" phx-disable-with="Creating…">Create</button>
        <button type="button" class="link" phx-click="keep_branch">Cancel</button>
      </form>
      <.trouble :if={@naming[:error]}><.words text={@naming.error} /></.trouble>
    </div>
    """
  end
end
