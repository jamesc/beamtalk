# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Branch do
  @moduledoc """
  The branch in the Changes view of `/next` (BT-7484): which one is checked out, whether
  it is the main branch of its remote, and making a new one.

  There is no way here to another branch that exists: that would change files under the
  program that runs.
  """

  use Phoenix.Component

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.RequestContext
  alias Phoenix.LiveView.JS

  import BtAttachWeb.Live.Next.Components, only: [trouble: 1, words: 1]
  import Phoenix.LiveView, only: [start_async: 3]

  # `branch` is `BtAttach.Workspace.git_branch/0`'s answer, or nil outside a repository;
  # `naming` is the name typed for a new branch and what was wrong with it.
  def init_assigns, do: %{branch: nil, naming: nil, looking_at_branch: false}

  @doc "Read which branch is checked out, beside `Changes.load_git/1`."
  def load(%{assigns: %{git: %{files: _}}} = socket) do
    case Facade.dispatch(:git_branch, %{}, RequestContext.build(socket)) do
      {:ok, branch} -> assign(socket, :branch, branch)
      # The files and the commit are worth showing without it.
      _ -> assign(socket, :branch, %{name: socket.assigns.git.branch, remote: nil, main: nil})
    end
  end

  def load(socket), do: assign(socket, branch: nil, naming: nil)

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

  @doc "The branch as the workspace takes it with a commit: what the page shows."
  def shown(%{name: name}), do: name || ""
  def shown(nil), do: ""

  attr :branch, :map, required: true
  attr :naming, :any, required: true
  attr :waiting, :boolean, required: true, doc: "whether there are files to commit"
  attr :role, :atom, required: true

  @doc "The branch, with the way to a new one."
  def line(assigns) do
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
        <span
          :if={@role == :owner and @waiting and @branch.name != nil and @branch.name == @branch.main}
          class="main-hint"
        >
          This commit goes on the main branch of <span class="mono">{@branch.remote}</span>.
        </span>
      </div>
      <form :if={@role == :owner and @naming} phx-submit="make_branch" class="line" id="branch-form">
        <label class="sr" for="branch-in">Name of the new branch</label>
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
        <button type="submit" class="btn" phx-disable-with="Making…">Make it</button>
        <button type="button" class="link" phx-click="keep_branch">Cancel</button>
      </form>
      <.trouble :if={@naming[:error]}><.words text={@naming.error} /></.trouble>
    </div>
    """
  end
end
