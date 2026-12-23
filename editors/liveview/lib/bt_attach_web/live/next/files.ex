# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Files do
  @moduledoc """
  The files that wait for a commit in the Changes view of `/next` (ADR 0169
  Decision 8): what changed in one, throwing that away, and the commits before.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.PendingFile
  alias BtAttachWeb.Live.RequestContext

  @commits_shown 20

  def init_assigns, do: %{file: nil, commits: nil}

  @doc "Show what changed in the file at `path`, or hide it again."
  def toggle(%{assigns: %{file: %{path: path}}} = socket, path), do: assign(socket, :file, nil)
  def toggle(socket, path), do: show(socket, path)

  @doc "Git was read again: the same for the file and the commits on the page."
  def again(%{assigns: %{git: git, file: file, commits: commits}} = socket) do
    listed? = match?(%{files: _}, git) and Enum.any?(git.files, &(&1.path == file[:path]))
    socket = if listed?, do: show(socket, file.path), else: assign(socket, :file, nil)
    if commits, do: load_commits(socket), else: socket
  end

  defp show(socket, path) do
    file =
      case Facade.dispatch(:git_diff, %{path: path}, RequestContext.build(socket)) do
        {:ok, %{staged: staged, worktree: worktree} = diff} ->
          parts =
            for {title, text} <- [{"In the next commit", staged}, {"Not in it yet", worktree}],
                lines = Changes.diff_lines(text, ""),
                lines != [],
                do: %{title: title, lines: lines}

          %{path: path, parts: parts, cut: Map.get(diff, :truncated) == true, error: nil}

        other ->
          %{path: path, parts: [], cut: false, error: Code.error_text(other)}
      end

    assign(socket, :file, file)
  end

  @doc """
  Throw away what changed in the file at `path` since the last commit, or since it
  was put into the next one, and load the file again so that what runs is what is on
  disk.
  """
  def discard(socket, path) do
    socket = socket |> Changes.load() |> Code.load_rows()
    %{changes: changes, changes_cut: cut, rows: rows} = socket.assigns
    unread = socket.assigns.changes_error || socket.assigns.rows_error

    cond do
      unread ->
        say(socket, nil, unread)

      cut or PendingFile.touched?(changes, rows, path) ->
        say(socket, nil, "#{path} has changes that are not on disk. Save or undo them first.")

      true ->
        case Facade.dispatch(:git_revert_file, %{path: path}, RequestContext.build(socket)) do
          {:ok, _} -> socket |> load_again(path) |> Changes.load() |> Changes.load_git()
          other -> say(socket, nil, Code.error_text(other))
        end
    end
  end

  # Only Beamtalk source is loaded by itself.
  defp load_again(socket, path) do
    done = "What changed in #{path} is thrown away."

    if Path.extname(path) == ".bt" do
      case Facade.dispatch(:reload, %{path: path}, RequestContext.build(socket)) do
        {:ok, _classes, warnings} ->
          socket |> Code.load_rows() |> say(Enum.join([done | warnings], " "), nil)

        other ->
          say(socket, done, "It could not be loaded again: #{Code.error_text(other)}")
      end
    else
      say(socket, done, nil)
    end
  end

  defp say(socket, good, bad), do: assign(socket, committed: good, commit_error: bad)

  @doc "Show the latest commits, or hide them again."
  def toggle_commits(%{assigns: %{commits: nil}} = socket), do: load_commits(socket)
  def toggle_commits(socket), do: assign(socket, :commits, nil)

  defp load_commits(socket) do
    commits =
      case Facade.dispatch(:git_log, %{count: @commits_shown}, RequestContext.build(socket)) do
        {:ok, rows} when is_list(rows) -> %{rows: rows, error: nil}
        other -> %{rows: [], error: Code.error_text(other)}
      end

    assign(socket, :commits, commits)
  end
end
