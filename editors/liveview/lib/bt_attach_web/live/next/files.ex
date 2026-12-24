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
  alias BtAttachWeb.Live.Warnings

  @commits_shown 20

  def init_assigns, do: %{file: nil, commits: nil, discarding: nil}

  @doc "Show what changed in the file at `path`, or hide it again."
  def toggle(%{assigns: %{file: %{path: path}}} = socket, path), do: assign(socket, :file, nil)
  def toggle(socket, path), do: show(socket, path)

  @doc "Git was read again: the same for the file and the commits on the page."
  def again(%{assigns: %{file: file, discarding: discarding, commits: commits}} = socket) do
    socket =
      if listed(socket, file[:path]),
        do: show(socket, file.path),
        else: assign(socket, :file, nil)

    socket =
      if listed(socket, discarding[:path])[:discard],
        do: socket,
        else: assign(socket, :discarding, nil)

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

  defp listed(%{assigns: %{git: %{files: files}}}, path), do: Enum.find(files, &(&1.path == path))
  defp listed(_socket, _path), do: nil

  @doc """
  Ask whether to throw away what changed in the file at `path` since the last commit,
  or since it was put into the next one. The question shows all of that; what cannot
  be shown whole cannot be thrown away here.
  """
  def ask_discard(socket, path, note \\ nil) do
    socket =
      socket |> say(nil, nil) |> assign(:discarding, nil) |> Changes.load() |> Code.load_rows()

    with nil <- in_the_way(socket, path),
         {:ok, %{worktree: diff, version: version}} when is_binary(version) <-
           Facade.dispatch(:git_diff, %{path: path}, RequestContext.build(socket)),
         # The page shows lines, and a file's mode is none.
         false <- diff =~ ~r/^new mode /m,
         [_ | _] = lines <- Changes.diff_lines(diff, "") do
      # The question shows the diff, so the same one is not left open below it.
      socket = if socket.assigns.file[:path] == path, do: assign(socket, :file, nil), else: socket
      assign(socket, :discarding, %{path: path, lines: lines, version: version, note: note})
    else
      text when is_binary(text) ->
        say(socket, nil, text)

      {:error, _} = error ->
        say(socket, nil, Code.error_text(error))

      _ ->
        say(
          socket,
          nil,
          "What changed in #{path} cannot be shown whole here. Discard it with Git."
        )
    end
  end

  def keep(socket), do: assign(socket, :discarding, nil)

  @doc """
  Throw away what the question on the page shows, and load the file again so that what
  runs is what is on disk. When the file has changed since, it asks again.
  """
  def discard(%{assigns: %{discarding: %{path: path, version: version}}} = socket) do
    socket = socket |> assign(:discarding, nil) |> Changes.load() |> Code.load_rows()
    params = %{path: path, shown: version}

    with nil <- in_the_way(socket, path),
         {:ok, _} <- Facade.dispatch(:git_revert_file, params, RequestContext.build(socket)) do
      socket |> load_again(path) |> Changes.load() |> Changes.load_git()
    else
      text when is_binary(text) ->
        say(socket, nil, text)

      {:error, reason} when elem(reason, 1) == :stale_diff ->
        ask_discard(
          socket,
          path,
          "The file changed after you were asked. This is what it is now."
        )

      other ->
        say(socket, nil, Code.error_text(other))
    end
  end

  def discard(socket), do: socket

  # Why the file cannot go back to what Git has: something in memory is made on it.
  defp in_the_way(%{assigns: assigns}, path) do
    cond do
      unread = assigns.changes_error || assigns.rows_error ->
        unread

      assigns.changes_cut or PendingFile.touched?(assigns.changes, assigns.rows, path) ->
        "#{path} has changes that are not on disk. Save or undo them first."

      true ->
        nil
    end
  end

  # Only Beamtalk source is loaded by itself.
  defp load_again(socket, path) do
    done = "What changed in #{path} is thrown away."

    if Path.extname(path) == ".bt" do
      case Facade.dispatch(:reload, %{path: path}, RequestContext.build(socket)) do
        {:ok, _classes, warnings} ->
          socket |> Code.load_rows() |> say(Warnings.below(done, warnings), nil)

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
