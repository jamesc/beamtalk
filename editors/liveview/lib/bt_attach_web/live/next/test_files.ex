# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.TestFiles do
  @moduledoc """
  The project's test files in `/next`, loaded or not, and loading them (BT-7374).

  A project opens without its tests. The workspace reads their files beside that and
  tells what is in them (`project-tests`): `test_files` has the last answer, and the
  classes that are not loaded stand in `rows` with the others, marked `"unloaded"`.
  Until the workspace has read them all, what is missing may still be there, and
  `unsure/1` is what a page says instead of "none".

  The load belongs to the workspace. `test_load` is what it last said of it, so a page
  that is opened later shows the same load. `test_next` is what this page runs when the
  load has ended.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3]
  import Phoenix.LiveView, only: [start_async: 3]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.ClassList
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Tests
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.TestRuns

  @reading_ms 300
  @loading_ms 500
  # The compiler, which reads the files, starts again by itself.
  @failed_ms 5_000

  def init_assigns do
    %{
      # `state` is `nil` before the first answer, then `"reading"`, `"ready"` or `"failed"`.
      test_files: %{state: nil, classes: [], broken: []},
      # The timers of the next question about the files and about the load.
      test_timers: %{},
      test_load: nil,
      # The id of the last load whose end the page has seen.
      test_seen: nil,
      test_next: nil
    }
  end

  # ── The files ───────────────────────────────────────────────────────────────

  @doc "Ask what is in the test files, and whether they are being loaded. Nothing waits for it."
  def read(socket), do: socket |> read_files() |> read_load()

  @doc "Ask what is in the test files."
  def read_files(%{assigns: %{attached: true}} = socket) do
    ctx = RequestContext.build(socket)

    socket
    |> stop_timer(:test_files)
    |> start_async(:test_files, fn -> Facade.dispatch(:project_tests, %{kind: :classes}, ctx) end)
  end

  def read_files(socket), do: socket

  @doc "Ask how far the load is."
  def read_load(%{assigns: %{attached: true}} = socket) do
    ctx = RequestContext.build(socket)

    socket
    |> stop_timer(:test_load)
    |> start_async(:test_load, fn -> Facade.dispatch(:project_tests, %{kind: :load}, ctx) end)
  end

  def read_load(socket), do: socket

  @doc """
  Look whether another page loads the test files. While this page shows a load it asks by itself.
  """
  def look_for_load(socket),
    do: if(loading?(socket.assigns), do: socket, else: read_load(socket))

  @doc """
  Take over what the workspace said of the files. Answers whether the page may say
  something else now: not while they are still read, so that it is drawn again once.
  """
  def took_files(%{assigns: %{test_files: before}} = socket, answer) do
    files =
      case answer do
        {:ok, {:value, %{"state" => state, "classes" => classes} = value}}
        when is_list(classes) ->
          %{state: state, classes: classes, broken: value["broken"] || []}

        _not_answered ->
          %{before | state: "failed"}
      end

    socket =
      case files.state do
        "reading" -> later(socket, :test_files, @reading_ms)
        "failed" -> later(socket, :test_files, @failed_ms)
        _ready -> socket
      end

    if files == before do
      {false, socket}
    else
      rows = with_tests(socket.assigns.rows, files)
      socket = assign(socket, test_files: files, rows: rows, places: ClassList.places(rows))
      {files.state != "reading", Tests.expect(socket)}
    end
  end

  @doc """
  A page has found out that the files are read again, as one has changed: ask until that is
  done. Does nothing when `state` is another.
  """
  def follow(%{assigns: %{test_files: files}} = socket, "reading") do
    socket = assign(socket, :test_files, %{files | state: "reading"})

    if is_map_key(socket.assigns.test_timers, :test_files),
      do: socket,
      else: later(socket, :test_files, @reading_ms)
  end

  def follow(socket, _state), do: socket

  @doc "The classes that are loaded, and after them those of the test files that are not."
  def with_tests(rows, %{classes: classes}) do
    loaded = Enum.reject(rows, &unloaded?/1)
    names = MapSet.new(loaded, & &1["name"])

    loaded ++
      for %{"name" => name} = row <- Enum.uniq_by(classes, & &1["name"]), name not in names do
        Map.merge(row, %{"unloaded" => true, "is_test" => row["tests"] not in [nil, []]})
      end
  end

  @doc "Whether a row is a class that is only in a test file."
  def unloaded?(row), do: row["unloaded"] == true

  @doc "Whether there is a class of that name, and it is only in a test file."
  def unloaded?(rows, class), do: Enum.any?(rows, &(&1["name"] == class and unloaded?(&1)))

  @doc "What to say where nothing was found but something may be missing, else `nil`."
  def unsure(%{state: "ready"}), do: nil
  def unsure(%{state: "failed"}), do: "The project's tests could not be read."
  def unsure(_reading), do: "The project's tests aren't read yet."

  @doc "The same where something is counted."
  def uncounted("ready"), do: nil
  def uncounted(_state), do: "The project's tests aren't counted yet."

  # ── Loading them ────────────────────────────────────────────────────────────

  @doc """
  Load all test files, or the one class `of` with what it needs, and then run `next`: a
  class, `:all`, or `:nothing`. When another load runs, that one goes on, and what this one is
  for comes after it.
  """
  def start(socket, of, next) do
    params = %{background: true, run: TestRuns.new_run_id(), class: of}
    socket = assign(socket, tests_error: nil, test_next: next)

    case Facade.dispatch(:load_tests, params, RequestContext.build(socket)) do
      {:ok, load} ->
        # Asked at once, as LiveView then drops the answer to an earlier question: that one
        # may not know of this load, which would look as if it had ended.
        socket |> assign(:test_load, load) |> read_load()

      other ->
        assign(socket, tests_error: Code.error_text(other), test_next: nil)
    end
  end

  @doc "Stop the load after the file it is at. What is loaded stays."
  def stop(%{assigns: %{test_load: %{"run" => run}}} = socket) do
    socket = assign(socket, :test_next, nil)

    case Facade.dispatch(:cancel_tests, %{run: run}, RequestContext.build(socket)) do
      {:ok, _stopped} -> read_load(socket)
      other -> assign(socket, :tests_error, Code.error_text(other))
    end
  end

  def stop(socket), do: socket

  @doc "Whether the test files are being loaded, by this page or another."
  def loading?(%{test_load: %{"state" => state}}),
    do: state in ["starting", "compiling", "loading"]

  def loading?(_none), do: false

  @doc """
  Take over how far the load is. Answers `{:ended, load, socket}` once, when a load that the
  page has shown is over, and otherwise `{:goes_on, socket}`.
  """
  def took_load(%{assigns: before} = socket, {:ok, {:value, %{"load" => load}}}) do
    socket = assign(socket, :test_load, load)

    cond do
      loading?(socket.assigns) -> {:goes_on, later(socket, :test_load, @loading_ms)}
      loading?(before) -> {:ended, load, socket}
      true -> {:goes_on, socket}
    end
  end

  # Not known is not over.
  def took_load(socket, _not_answered) do
    if loading?(socket.assigns),
      do: {:goes_on, later(socket, :test_load, @failed_ms)},
      else: {:goes_on, socket}
  end

  @doc "How far it is."
  def progress(%{"stopping" => true}), do: "Stopping…"
  def progress(%{"state" => "compiling"} = load), do: "Compiling #{of_all(load)}"
  def progress(%{"state" => "loading"} = load), do: "Loading #{of_all(load)}"
  def progress(_starting), do: "Looking for what to load…"

  defp of_all(%{"done" => done, "total" => total}), do: "#{done} of #{total} files…"

  # ── Timers ──────────────────────────────────────────────────────────────────

  defp later(socket, what, ms) do
    socket = stop_timer(socket, what)
    timer = Process.send_after(self(), {:ask, what}, ms)
    assign(socket, :test_timers, Map.put(socket.assigns.test_timers, what, timer))
  end

  defp stop_timer(%{assigns: %{test_timers: timers}} = socket, what) do
    {timer, timers} = Map.pop(timers, what)
    if timer, do: Process.cancel_timer(timer)
    assign(socket, :test_timers, timers)
  end
end
