# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Tests do
  @moduledoc """
  Tests in `/next`: running all of them or those of one class, and what came of it.

  `BtAttachWeb.Live.TestRuns` runs and stops them. It knows the last run only;
  this module keeps the last result of every class, so running one class again does
  not lose what is known about the others.

  Where the project's application runs, the tests run in a program of their own (BT-7485), with
  what isn't saved, unless the page is told to run them here. Otherwise they run inside the
  system the page is attached to. When a supervisor of the project runs there, a test that
  starts or stops something by the same name would hit it: `start/2` then asks first.

  The workspace has the runs, those of the agent too (BT-7497). The page hears of each that
  starts, and follows them one after the other (`look/1`). Each class has its result as soon as
  its tests have ended (`told/3`).

  An edit can touch any test, so it makes every earlier result an old one (BT-7473). The
  workspace announces each class and Erlang module that it loads or removes, whoever edited
  it. `heard/3` numbers these, `compare/2` says which of them are edits, and a result is old
  when its run began before the last one.
  """

  use BtAttachWeb, :html

  import Phoenix.LiveView, only: [start_async: 3]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.ClassList
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Components
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.TestFiles
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.TestRuns

  def init_assigns do
    %{
      # What `TestRuns` reads and writes.
      test_results: nil,
      tests_error: nil,
      tests_running: false,
      test_op_run: nil,
      test_tag: nil,
      test_watched: nil,
      # What was run last: a class, a list of classes, or `:all`.
      test_of: nil,
      # How far the run is, as the workspace has it, and the classes that have their result.
      test_run: nil,
      test_taken: [],
      # The names of the runs that the page has followed or needn't; nil before it asked.
      test_known: nil,
      # Where the last run was and how long it took.
      test_last: nil,
      # Whether to run them in the running program although the application runs there.
      test_here: false,
      # How many loads of code the page has heard of, how many of them when the last run
      # began, and which one was the last edit.
      test_heard: 0,
      test_at: 0,
      test_edit: 0,
      # The classes heard of since they were last read, with the number of the last news and
      # whether tests ran then.
      test_news: %{},
      # The list of the test classes: its filter, and the groups that are folded.
      test_filter: "",
      test_closed: MapSet.new(),
      # The last result of each class, by name; nil for a failure of no class.
      test_runs: %{},
      # Whether to run them although the application runs: `%{of: _, running: names}`,
      # or `running: :unknown`. With `after_load: true` it came when a load had ended, maybe
      # while another page was open, and so waits there until it is answered.
      test_ask: nil,
      # Whether the answer to that was yes. It holds for a run after a load, too.
      test_sure: false,
      # Whether it was to run them in a program of their own.
      test_apart: false,
      # Whether the last thing done was a load that worked, and what it warned about.
      test_loaded: false,
      test_warnings: []
    }
  end

  @doc """
  Forget what was run and loaded: another system may be there after a reconnect. What was to
  run after a load doesn't run any more.
  """
  def forget(socket) do
    kept = [
      :test_runs,
      :test_news,
      :test_ask,
      :test_sure,
      :test_apart,
      :test_here,
      :test_known,
      :test_last,
      :test_loaded,
      :test_warnings
    ]

    socket
    |> assign(Map.take(init_assigns(), [:tests_error | kept]))
    |> assign(test_next: nil, test_load: nil)
  end

  # ── Edits ───────────────────────────────────────────────────────────────────

  @doc """
  The workspace has loaded or removed a class (`:class`) or loaded an Erlang module
  (`:native`), as `event` says.
  """
  def heard(%{assigns: %{test_heard: heard}} = socket, :native, event) do
    if Map.get(event, :replaced, true),
      do: assign(socket, test_heard: heard + 1, test_edit: heard + 1),
      else: socket
  end

  def heard(%{assigns: %{test_heard: heard, test_news: news} = a} = socket, :class, event) do
    class = with name when name != nil <- Map.get(event, :className), do: to_string(name)
    news = Map.put(news, class, %{at: heard + 1, running: tests_run?(a)})
    assign(socket, test_heard: heard + 1, test_news: news)
  end

  @doc """
  The classes were read again, and were `before`: those with other code are edits. That a class
  was loaded says little, as a load of tests loads every class of the project again, and
  announces each twice.
  """
  def compare(%{assigns: %{rows: rows, test_news: news, test_heard: heard} = a} = socket, before) do
    unread = %{at: heard + 1, running: tests_run?(a)}

    edits =
      for {class, row} <- edited(before, rows, news),
          %{at: at, running: running} = Map.get(news, class, unread),
          # A test can make a class, which has no file.
          not running or row["source_file"] not in [nil, ""],
          do: at

    assign(socket,
      test_news: %{},
      test_edit: Enum.max([a.test_edit | edits]),
      test_heard: Enum.max([heard | edits])
    )
  end

  # `:test` in the Workspace panel runs as a command.
  defp tests_run?(a), do: a.tests_running or a.work_load != nil

  # The first time there is nothing to compare with.
  defp edited([], _rows, _news), do: []

  defp edited(before, rows, news) do
    {files, before} = Enum.split_with(before, &TestFiles.unloaded?/1)
    before = Map.new(before, &{&1["name"], &1})
    now = for row <- rows, not TestFiles.unloaded?(row), into: %{}, do: {row["name"], row}
    # Loaded for the first time, a class of a test file is no edit.
    new = Map.drop(now, Enum.map(files, & &1["name"]))

    for {class, row} <- Map.merge(new, before),
        is_map_key(before, class) != is_map_key(now, class) or
          other_code?(before[class]["code_md5"], now[class]["code_md5"], class, news),
        do: {class, row}
  end

  # A class without a module has none, nor has any in an older workspace: its news has to do.
  defp other_code?(_before, none, class, news) when none in [nil, :null],
    do: is_map_key(news, class)

  defp other_code?(before, now, _class, _news), do: before != now

  @doc "Fold or unfold a group of the list."
  def toggle(socket, key) do
    update(socket, :test_closed, fn closed ->
      if MapSet.member?(closed, key),
        do: MapSet.delete(closed, key),
        else: MapSet.put(closed, key)
    end)
  end

  # ── Running ─────────────────────────────────────────────────────────────────

  @doc """
  Run the tests of `of`: a class, `:all`, or `:failed` for the classes with a failed test.
  Those that are not loaded are loaded first. Asks when they would run beside what the project
  has started, or when that is not known.
  """
  def start(socket, :failed) do
    case failed_classes(socket.assigns) do
      [] -> {:noreply, socket}
      classes -> start(socket, classes)
    end
  end

  def start(%{assigns: %{role: :owner}} = socket, of),
    do:
      socket
      |> assign(test_sure: false, test_apart: false)
      |> unless_running(of, false, &go/2)

  # Is refused, and says so.
  def start(socket, of), do: go(socket, of)

  defp unless_running(socket, of, after_load, then) do
    case if(own?(socket.assigns), do: [], else: application(socket)) do
      [] ->
        then.(socket, of)

      running ->
        ask = %{of: of, running: running, after_load: after_load}
        {:noreply, assign(socket, :test_ask, ask)}
    end
  end

  @doc "Run what the question on the page is about."
  def start_asked(%{assigns: %{test_ask: %{of: of}}} = socket),
    do: socket |> assign(:test_sure, true) |> go(of)

  def start_asked(socket), do: {:noreply, socket}

  @doc "Run that in a program of its own."
  def start_apart(%{assigns: %{test_ask: %{of: of}}} = socket),
    do: socket |> assign(:test_apart, true) |> go(of)

  def start_apart(socket), do: {:noreply, socket}

  @doc "Change where the tests run while the application runs."
  def switch(socket), do: socket |> keep() |> update(:test_here, &(not &1))

  # Whether they run in a program of their own if nothing is asked.
  defp own?(state), do: application?(state) and not state.test_here

  defp application?(state),
    do: state.application_runs or match?(%{state: "starting"}, state.application)

  @doc "Don't run what the question on the page is about."
  def keep(socket), do: assign(socket, :test_ask, nil)

  @doc "Another page is turned to: the question goes, unless it came after a load."
  def leave(%{assigns: %{test_ask: %{after_load: true}}} = socket), do: socket
  def leave(socket), do: keep(socket)

  # The supervisors that run and are not Beamtalk's own, those that no other one of
  # them holds. Read for every run, as the application may have been started since.
  defp application(%{assigns: %{rows: rows}} = socket) do
    case Facade.dispatch(:processes, %{}, RequestContext.build(socket)) do
      {:ok, nodes, cut} when is_list(nodes) ->
        own = for %{"source_origin" => "stdlib", "name" => name} <- rows, do: name
        found = Enum.filter(nodes, &(&1["isSupervisor"] == true and &1["class"] not in own))
        pids = MapSet.new(found, & &1["pid"])

        top =
          for %{"parentPid" => parent} = node <- found, parent not in pids do
            node["class"] || node["registeredName"] || "A supervisor"
          end

        cond do
          top != [] -> Enum.uniq(top)
          application?(socket.assigns) -> ["The application"]
          cut == true -> :unknown
          true -> []
        end

      _ ->
        :unknown
    end
  end

  defp go(%{assigns: a} = socket, of) do
    socket = assign(socket, test_ask: nil, test_loaded: false)

    cond do
      a.role != :owner -> run(socket, of)
      of == :all and not all_loaded?(a) -> {:noreply, TestFiles.start(socket, nil, :all)}
      TestFiles.unloaded?(a.rows, of) -> {:noreply, TestFiles.start(socket, of, of)}
      true -> run(socket, of)
    end
  end

  defp all_loaded?(%{rows: rows, test_files: files}),
    do: files.state == "ready" and not_loaded(rows) == []

  defp run(socket, of) do
    # `finish/2` can so tell a result from none. The earlier ones stay until then, also when
    # the run is stopped or fails.
    socket =
      assign(socket,
        test_of: of,
        test_results: nil,
        test_run: nil,
        test_taken: [],
        test_at: socket.assigns.test_heard,
        test_loaded: false
      )

    a = socket.assigns
    program = if a.test_apart or (own?(a) and not a.test_sure), do: "own", else: "running"
    socket = TestRuns.run(socket, if(of != :all, do: List.wrap(of)), program)
    {:noreply, know(socket, [socket.assigns.test_op_run])}
  end

  # ── The runs of the workspace ───────────────────────────────────────────────

  @doc """
  Look for a run that the page doesn't know, to follow it. What had ended when the page was
  opened isn't shown: whether there was an edit since isn't known.
  """
  def look(socket) do
    ctx = RequestContext.build(socket)
    start_async(socket, :test_known, fn -> Facade.dispatch(:test_runs, %{}, ctx) end)
  end

  @doc "The answer to `look/1`."
  def looked(socket, {:ok, {:ok, runs}}) do
    socket =
      if socket.assigns.test_known,
        do: socket,
        else:
          know(
            socket,
            for(%{"state" => state} = run when state != "running" <- runs, do: run["run"])
          )

    new = Enum.reject(runs, &(&1["run"] in socket.assigns.test_known or part?(&1["of"])))

    # The oldest first. The others follow when it is over.
    case {socket.assigns.tests_running, List.last(new)} do
      {false, %{} = run} -> follow(socket, run)
      _busy_or_none -> socket
    end
  end

  # An older workspace doesn't have them.
  def looked(socket, _failed), do: socket

  # One case of one test is no result of the class.
  defp part?(of), do: is_list(of) and Enum.any?(of, &String.contains?(&1, ">>"))

  defp follow(socket, run) do
    socket
    |> assign(
      test_of: of_run(run),
      test_results: nil,
      test_run: run,
      test_taken: [],
      test_at: socket.assigns.test_heard
    )
    |> know([run["run"]])
    |> TestRuns.follow(run)
  end

  defp of_run(%{"of" => nil}), do: :all
  defp of_run(%{"of" => [class]}), do: class
  defp of_run(%{"of" => classes}), do: classes

  defp know(socket, runs),
    do: update(socket, :test_known, &Enum.uniq(runs ++ (&1 || [])))

  @doc "How far the run with the tag `tag` is. The classes that have ended get their results."
  def told(%{assigns: %{test_tag: tag, tests_running: true} = a} = socket, tag, run) do
    socket = socket |> TestRuns.told(run) |> know([run["run"]])

    case run["classes_ended"] -- a.test_taken do
      [] ->
        assign(socket, test_run: run)

      ended ->
        socket
        |> assign(test_run: run, test_taken: run["classes_ended"])
        |> take(ended, tests_of(run, ended, a.rows), a.test_at, run["program"])
    end
  end

  def told(socket, _earlier, _run), do: socket

  defp tests_of(run, classes, rows) do
    known = loaded_classes(rows)
    Enum.filter(run["tests"], &(class_of(&1, known) in classes))
  end

  # ── Loading ─────────────────────────────────────────────────────────────────

  @doc "Load the test files."
  def load_files(socket),
    do: {:noreply, socket |> assign(:test_loaded, false) |> TestFiles.start(nil, :nothing)}

  @doc "Stop the run, or the load."
  def stop(%{assigns: assigns} = socket) do
    if TestFiles.loading?(assigns),
      do: {:noreply, TestFiles.stop(socket)},
      else: {:noreply, TestRuns.stop(socket)}
  end

  @doc "Go on after the load of the test files that this page has shown has ended."
  def loaded(socket, load) do
    next = socket.assigns.test_next
    socket = socket |> assign(:test_next, nil) |> Code.load_rows() |> TestFiles.read_files()
    result = load["result"] || %{}
    errors = result["errors"] || []

    socket =
      assign(socket,
        # The earlier results are of the code before the load.
        test_runs: if(load["of"], do: socket.assigns.test_runs, else: %{}),
        # Not when a file failed: that is said as an error.
        test_loaded: load["state"] == "finished" and errors == [] and load["of"] == nil,
        test_seen: load["run"],
        test_warnings: warnings(socket, result["warnings"])
      )

    rows = socket.assigns.rows

    cond do
      next == nil or load["state"] != "finished" ->
        {:noreply, socket}

      # The load of another page or of one class went before this one.
      next in [:all, :nothing] and load["of"] != nil ->
        {:noreply, TestFiles.start(socket, nil, next)}

      next == :all and loaded_classes(rows) != [] ->
        run_loaded(socket, :all)

      next in [:all, :nothing] ->
        {:noreply, socket}

      not TestFiles.unloaded?(rows, next) ->
        run_loaded(socket, next)

      load["of"] in [nil, next] ->
        {:noreply, socket}

      true ->
        {:noreply, TestFiles.start(socket, next, next)}
    end
  end

  # The load can have taken a while, and the application may have been started since.
  defp run_loaded(%{assigns: %{test_sure: true}} = socket, of), do: run(socket, of)
  defp run_loaded(socket, of), do: unless_running(socket, of, true, &run/2)

  @doc "Take over what `TestRuns` was answered, once a run has ended. Another one may wait."
  def finish(socket), do: socket |> ended() |> look()

  defp ended(%{assigns: %{test_results: nil}} = socket), do: assign(socket, :test_run, nil)

  defp ended(%{assigns: %{test_results: run, test_at: at} = a} = socket) do
    socket =
      assign(socket,
        test_results: nil,
        test_run: nil,
        test_last: %{program: run["program"], took: run["duration"]}
      )

    if run["state"] == "finished" do
      take(socket, a.test_of, run["tests"], at, run["program"])
    else
      # Of a class that has not ended there is no result.
      classes = run["classes_ended"]
      take(socket, classes, tests_of(run, classes, a.rows), at, run["program"])
    end
  end

  @doc """
  Take over the `tests` of a run of `of` in `program`, before which the page had heard of `at`
  loads.
  """
  def take(socket, of, tests, at, program \\ "running") do
    %{rows: rows, test_runs: earlier} = socket.assigns
    known = loaded_classes(rows)

    {earlier, ran} =
      if is_binary(of) do
        {earlier, %{of => tests}}
      else
        classes = if of == :all, do: known, else: of
        none = Map.new(classes, &{&1, []})
        earlier = if of == :all, do: %{}, else: earlier
        {earlier, Map.merge(none, Enum.group_by(tests, &class_of(&1, known)))}
      end

    homes = homes(socket, ran)

    ran =
      Map.new(ran, fn {class, tests} ->
        {class, rows |> result(class, tests, homes, at) |> Map.put(:program, program)}
      end)

    # The result is said now, and not that a load came before it.
    assign(socket, test_runs: Map.merge(earlier, ran), test_loaded: false)
  end

  # A class whose tests crashed as a whole is one failure, with its name for a test's.
  defp class_of(%{"class" => class}, _known) when class not in [nil, ""], do: class
  defp class_of(%{"name" => name}, known), do: if(name in known, do: name)

  defp result(rows, class, tests, homes, at) do
    # Where the others come from isn't looked up: there can be hundreds.
    inherits? = is_binary(class) and between(rows, class) != []

    [failed, passed, skipped] =
      for status <- ["fail", "pass", "skip"] do
        for %{"status" => ^status, "name" => name} = test <- tests do
          to =
            if inherits? and status != "fail",
              do: Paths.uses(name),
              else: to(class, name, homes)

          %{name: name, class: class, to: to, detail: test["detail"]}
        end
      end

    %{
      at: at,
      total: length(tests),
      passed: length(passed),
      failed: length(failed),
      skipped: length(skipped),
      failures: failed,
      passes: Enum.sort_by(passed, & &1.name),
      skips: Enum.sort_by(skipped, & &1.name)
    }
  end

  defp to(nil, _name, _homes), do: nil
  defp to(class, class, _homes), do: Paths.class(class)

  defp to(class, name, homes),
    do: Paths.method(Map.get(homes, {class, name}, class), "instance", name)

  # The class that has a failed test, when that is an abstract test class above the
  # one that ran it. Many can fail for one cause, so each name is looked up once.
  defp homes(%{assigns: %{rows: rows}} = socket, ran) do
    inherited =
      for {class, tests} when is_binary(class) <- ran,
          %{"status" => "fail", "name" => name} when name != class <- tests,
          [_ | _] = above <- [between(rows, class)],
          do: {class, name, above}

    have =
      inherited
      |> Enum.map(&elem(&1, 1))
      |> Enum.uniq()
      |> Map.new(&{&1, implementors(socket, &1)})

    for {class, name, above} <- inherited,
        home = Enum.find([class | above], &(&1 in have[name])),
        into: %{},
        do: {{class, name}, home}
  end

  defp implementors(socket, selector) do
    case Facade.dispatch(:implementors, %{selector: selector}, RequestContext.build(socket)) do
      {:value, %{"sites" => sites}} when is_list(sites) ->
        for %{"class" => name} = site <- sites, site["class_side"] != true, do: name

      _ ->
        []
    end
  end

  # The superclasses of a test class below `TestCase`, nearest first.
  defp between(rows, class),
    do: rows |> Code.ancestors(class) |> Enum.reverse() |> Enum.take_while(&(&1 != "TestCase"))

  # ── What a load warned about ────────────────────────────────────────────────

  # The workspace gives a warning as text: what is wrong, " in <file> at line <n>"
  # when it is about a place, and a hint on a line of its own.
  @place ~r/\A(?<text>.*) [iI]n (?<file>\S.*\.(?:bt|erl)) at line (?<line>\d+)\z/s

  defp warnings(%{assigns: %{rows: rows}} = socket, texts) when is_list(texts) do
    found = for text <- texts, is_binary(text), do: warning(rows, text)

    # Many can be about one class, so the methods of each are read once.
    have =
      for %{class: class, selector: selector} when is_binary(selector) <- found,
          uniq: true,
          do: class

    have = Map.new(have, &{&1, methods(socket, &1)})
    Enum.map(found, &Map.merge(&1, about(&1, have)))
  end

  defp warnings(_socket, _none), do: []

  defp warning(rows, text) do
    {said, hint} =
      case String.split(text, "\nHint: ", parts: 2) do
        [said, hint] -> {said, hint}
        [said] -> {said, nil}
      end

    case Regex.named_captures(@place, said) do
      %{"text" => what, "file" => file, "line" => line} ->
        class = Enum.find_value(rows, &(in_file?(&1["source_file"], file) && &1["name"]))

        %{
          text: what,
          hint: hint,
          at: "#{relative(rows, file)}:#{line}",
          class: class,
          selector: class && selector(class, what)
        }

      nil ->
        %{text: said, hint: hint, at: nil, class: nil, selector: nil}
    end
  end

  defp in_file?(known, file) when is_binary(known) and known != "",
    do: known == file or String.ends_with?(file, "/" <> known)

  defp in_file?(_none, _file), do: false

  # `file` below the folder that all files of the project are in.
  defp relative(rows, file) do
    project =
      for %{"source_origin" => "project", "source_file" => "/" <> _ = known} <- rows,
          do: known |> Path.dirname() |> Path.split()

    root = Enum.reduce(project, file |> Path.dirname() |> Path.split(), &common/2)
    file |> Path.split() |> Enum.drop(length(root)) |> Path.join()
  end

  defp common([same | a], [same | b]), do: [same | common(a, b)]
  defp common(_a, _b), do: []

  defp selector(class, text) do
    case Regex.run(~r/\AMethod '([^']+)' in (\w+)/, text) do
      [_, selector, ^class] -> selector
      _ -> nil
    end
  end

  # The method when the warning names it, and otherwise the class: the workspace does
  # not tell which method a line of the file is in.
  defp about(%{class: nil}, _have), do: %{name: nil, to: nil}

  defp about(%{class: class, selector: selector}, have) do
    case for {side, selector_of} <- Map.get(have, class, []), selector_of == selector, do: side do
      [side] ->
        %{
          name: Components.site_label(%{class: class, side: side, selector: selector}),
          to: Paths.method(class, side, selector)
        }

      _ ->
        %{name: class, to: Paths.class(class)}
    end
  end

  defp methods(socket, class) do
    for side <- ["instance", "class"],
        {:value, %{"protocols" => protocols}} when is_list(protocols) <- [
          Facade.dispatch(
            :browse_protocols,
            %{class: class, side: side},
            RequestContext.build(socket)
          )
        ],
        %{"selectors" => methods} <- protocols,
        method <- methods,
        uniq: true,
        do: {side, method["selector"]}
  end

  # ── What is shown ───────────────────────────────────────────────────────────

  @doc "The classes that can be run, loaded or not, by name."
  def classes(rows),
    do: for(%{"is_test" => true, "name" => name} <- rows, do: name) |> Enum.sort()

  defp loaded_classes(rows), do: rows |> Enum.reject(&TestFiles.unloaded?/1) |> classes()

  @doc "Whether there is something to load, as far as that is known."
  def loadable?(%{rows: rows, test_files: files}) do
    not_loaded(rows) != [] or files.broken != [] or
      (classes(rows) == [] and TestFiles.unsure(files) != nil)
  end

  @doc "Those of them that are not loaded."
  def not_loaded(rows), do: rows |> Enum.filter(&TestFiles.unloaded?/1) |> classes()

  @doc "Whether `class` can be run."
  def test_class?(rows, class),
    do: Enum.any?(rows, &(&1["name"] == class and &1["is_test"] == true))

  @doc "The classes that can be run and have a failed test, by name."
  def failed_classes(%{rows: rows, test_runs: runs}),
    do: Enum.filter(loaded_classes(rows), &match?(%{failed: failed} when failed > 0, runs[&1]))

  @doc """
  The result of `of` (a class, or `:all` for what is known of all of them), or nil. `ran` is
  how many classes it is of, and `old` how many of them ran before the last edit.
  """
  def result_of(%{test_runs: runs} = state, of) when is_binary(of),
    do: with(%{} = run <- runs[of], do: Map.merge(run, %{ran: 1, old: old(state, run)}))

  def result_of(%{test_runs: runs, rows: rows} = state, :all) do
    classes = classes(rows)

    case Map.take(runs, [nil | classes]) do
      none when none == %{} ->
        # Everything was run and there was nothing to run.
        nil

      runs ->
        for {_class, run} <- Enum.sort(runs),
            reduce: %{total: 0, passed: 0, failed: 0, skipped: 0, ran: 0, old: 0} do
          sum ->
            run = Map.merge(run, %{ran: 1, old: old(state, run)})
            Map.new(sum, fn {key, n} -> {key, n + run[key]} end)
        end
        |> Map.put(:left, Enum.count(classes, &(not is_map_key(runs, &1))))
    end
  end

  defp old(%{test_edit: edit}, %{at: at}), do: if(at < edit, do: 1, else: 0)

  @doc "What to say of the tests of `of`, as `{tone, text}`, or nil when nothing is known."
  def said(assigns, of) do
    all? = of == :all
    unsure = TestFiles.unsure(assigns.test_files)

    cond do
      all? and none?(assigns) -> {"mute", unsure || "The project has no tests."}
      all? and assigns.test_loaded -> {"good", "#{class_count(classes(assigns.rows))} loaded."}
      said = known(assigns, of) -> said
      all? -> not_loaded_text(assigns)
      TestFiles.unloaded?(assigns.rows, of) -> {"mute", "Not loaded yet."}
      true -> nil
    end
  end

  defp class_count([_]), do: "1 test class"
  defp class_count(classes), do: "#{length(classes)} test classes"

  # Where nothing is known but how many there are.
  defp only_count(%{of: :all, state: %{rows: rows}}) do
    if classes(rows) != [], do: {"mute", "#{rows |> classes() |> class_count()}."}
  end

  defp only_count(_one), do: nil

  # What there is before anything was run, and what a load that did not get to its end left.
  defp not_loaded_text(%{rows: rows, test_load: load}) do
    count = rows |> classes() |> class_count()
    ended = if load["state"] == "stopped", do: "Stopped. "

    case length(not_loaded(rows)) do
      0 ->
        nil

      left ->
        {"mute", "#{ended}#{count}, #{left_text(left, count(rows))} A run loads them first."}
    end
  end

  defp count(rows), do: rows |> classes() |> length()
  defp left_text(left, all), do: left_note(left, all) <> "."
  defp left_note(all, all), do: "not loaded yet"
  defp left_note(left, _all), do: "#{left} not loaded yet"

  # Nothing to run, and nothing was.
  defp none?(%{rows: rows, test_runs: runs}), do: classes(rows) == [] and runs == %{}

  defp known(assigns, of) do
    case result_of(assigns, of) do
      nil ->
        nil

      %{failed: failed} = r when failed > 0 ->
        {"bad", "#{failed} of #{Changes.count(r.total, "test")} failed." <> besides(r)}

      %{total: 0} = r ->
        {"mute", "No tests in it." <> besides(r)}

      r ->
        {if(r.old > 0, do: "mute", else: "good"),
         "#{Changes.count(r.passed, "test")} passed." <> besides(r)}
    end
  end

  # What a short sentence would hide.
  defp besides(r) do
    skipped = if r.skipped > 0, do: " #{r.skipped} skipped."
    left = if (r[:left] || 0) > 0, do: " #{classes_text(r.left)} not run."
    "#{skipped}#{left}#{old_text(r)}"
  end

  defp old_text(%{old: 0}), do: nil
  defp old_text(%{old: ran, ran: ran}), do: " That was before the last edit."
  defp old_text(%{old: old}), do: " #{classes_text(old)} ran before the last edit."

  defp classes_text(1), do: "1 class"
  defp classes_text(n), do: "#{n} classes"

  # Whether the run that is going on includes `of` and that has not ended, or the load that it
  # comes after.
  defp running?(%{tests_running: true, test_of: now, test_taken: taken}, of),
    do: of == :all or (covers?(now, of) and of not in taken)

  defp running?(%{test_next: nil}, _of), do: false

  defp running?(%{test_next: next} = state, of),
    do: TestFiles.loading?(state) and (of == :all or next in [:all, of])

  # Whether a run of `now` is one of `of` too.
  defp covers?(now, of), do: now in [:all, of] or (is_list(now) and of in now)

  # One thing at a time.
  defp busy?(state), do: state.tests_running or TestFiles.loading?(state)

  attr :of, :any, required: true, doc: "a class, `:all`, or `:failed` for those that failed"
  attr :id, :string, required: true
  attr :state, :map, required: true, doc: "the page's assigns"
  attr :text, :string, default: nil, doc: "what the button says, where it is not only a sign"

  @doc """
  Run and, while they run, stop. One button, so that it keeps the focus; a second
  click right after the first is not taken for a stop.
  """
  def control(assigns) do
    assigns =
      assign(assigns,
        running: stops?(assigns),
        label: "#{label(assigns)} #{where(assigns.state, assigns.of not in [:all, :failed])}"
      )

    ~H"""
    <button
      :if={@state.role == :owner}
      id={@id}
      type="button"
      class={["run", if(@text, do: "btn", else: "icon")]}
      phx-click={
        cond do
          @running -> "tests_stop"
          @of == :all -> "run_tests"
          @of == :failed -> "run_failed_tests"
          true -> "run_test_class"
        end
      }
      phx-value-class={is_binary(@of) && @of}
      phx-throttle="400"
      disabled={(busy?(@state) and not @running) or (@of == :all and none?(@state) and not @running)}
      title={if @running, do: "Stop the tests", else: @label}
      aria-label={if @running, do: "Stop the tests", else: @label}
    >
      <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
        <path :if={!@running} d="M4 2.2v9.6L12 7z" fill="currentColor" />
        <rect :if={@running} x="3" y="3" width="8" height="8" rx="1.5" fill="currentColor" />
      </svg>
      {@text}
    </button>
    """
  end

  defp label(%{of: :all}), do: "Run all tests"

  defp label(%{of: :failed, state: state}),
    do:
      "Run the failed ones: the tests of #{state |> failed_classes() |> length() |> classes_text()}"

  defp label(%{of: class}), do: "Run the tests of #{class}"

  # Whether the button is there to stop what runs: with two for more than one class, the one
  # that started it.
  defp stops?(%{of: :failed, state: state}), do: state.tests_running and is_list(state.test_of)

  defp stops?(%{of: of, text: text, state: state}),
    do:
      running?(state, of) and not (text != nil and state.tests_running and is_list(state.test_of))

  attr :of, :any, required: true
  attr :state, :map, required: true
  attr :where, :boolean, default: true, doc: "whether to say where they would run"

  @doc "One line: that they run, or what came of it, and before a run where it would be."
  def outcome(assigns) do
    running = running?(assigns.state, assigns.of)

    assigns =
      assign(assigns,
        running: running,
        # The load of one class shows on its page and on that of all tests.
        loading:
          TestFiles.loading?(assigns.state) and
            (assigns.of == :all or assigns.state.test_load["of"] == assigns.of or running),
        said: said(assigns.state, assigns.of) || if(not assigns.where, do: only_count(assigns))
      )

    ~H"""
    <span role="status">
      <span :if={@loading} class="mute">{TestFiles.progress(@state.test_load)}</span>
      <span :if={@running && !@loading} class="mute">Running…{progress(@state, @of)}</span>
      <span :if={!@running && !@loading && @said} class={elem(@said, 0)}>{elem(@said, 1)}</span>
      <span :if={!@running && !@loading && !@said && @where && @state.role == :owner} class="mute">
        {if @of == :all, do: "They run", else: "Runs"} {where(@state, @of != :all)}
      </span>
    </span>
    """
  end

  defp where(state, one?) do
    cond do
      not own?(state) -> "in the running system"
      one? -> "in a program of its own"
      true -> "in a program of their own"
    end
  end

  defp progress(%{test_run: %{"planned" => planned, "total" => total}, test_of: now}, of)
       when planned > 0 and of in [:all, now],
       do: " #{total} of #{Changes.count(planned, "test")}"

  defp progress(_state, _of), do: nil

  # The id of the control that runs `of` on the page of all tests.
  defp button(class) when is_binary(class), do: "run-" <> class
  defp button(classes) when is_list(classes), do: "run-failed"
  defp button(_all), do: "run-tests"

  attr :of, :any, required: true
  attr :state, :map, required: true

  attr :back, :string, default: "#run-tests", doc: "what has the focus again afterwards"

  @doc "The question before a run in the system in which the application runs."
  def question(assigns) do
    ~H"""
    <Components.ask
      :if={@state.test_ask && @state.test_ask.of == @of}
      id="ask-tests"
      title={asked(@state.test_ask.running)}
      yes="Run them here"
      doing="Starting…"
      click="run_tests_asked"
      no="Don't run"
      keep="keep_tests"
      back={@back}
    >
      <p>
        The tests run beside it in the same system. One that starts or stops something by the same name, or changes data they share, does that to what is running.
        <button type="button" class="link" phx-click="run_tests_apart">
          Run them in a program of their own
        </button>
      </p>
    </Components.ask>
    """
  end

  defp asked(:unknown), do: "Whether the application is running here could not be read."
  defp asked([one]), do: "#{one} is running here."
  defp asked([one, two]), do: "#{one} and #{two} are running here."
  defp asked([one | more]), do: "#{one} and #{length(more)} other supervisors are running here."

  attr :state, :map, required: true
  attr :class, :string, default: nil

  @doc "Loads the test classes from disk, and while that goes on, stops it."
  def load(assigns) do
    assigns = assign(assigns, :loading, TestFiles.loading?(assigns.state))

    ~H"""
    <button
      :if={@state.role == :owner and not (@loading and @state.test_load["stopping"] == true)}
      type="button"
      class={["link", @class]}
      phx-click={if @loading, do: "tests_stop", else: "load_tests"}
      phx-throttle="400"
      disabled={@state.tests_running}
    >
      {if @loading, do: "Stop loading", else: "Load from disk"}
    </button>
    """
  end

  @doc "How many warnings the last load gave, for a line that has no room for them."
  def warned(%{test_warnings: warnings}), do: Changes.count(length(warnings), "warning")

  attr :of, :any, required: true
  attr :state, :map, required: true

  @doc "Why the tests of a class did not run, and each one that failed, as a link to it."
  def failures(assigns) do
    tests = if r = result_of(assigns.state, assigns.of), do: r.failures, else: []
    assigns = assign(assigns, tests: tests, causes: causes(tests))

    ~H"""
    <.troubles of={@of} state={@state} />
    <.said_once causes={@causes} />
    <.failed tests={@tests} causes={@causes} />
    """
  end

  # What many of the failed `tests` have in common: those whose detail begins with the same
  # line, with all lines that begin the detail of each.
  defp causes(tests) do
    causes =
      for {[line | _], [_, _, _ | _] = group} <-
            Enum.group_by(tests, &Enum.take(lines(&1), 1), &lines/1),
          line != "",
          do: %{lines: Enum.reduce(group, &shared/2), count: length(group)}

    Enum.sort_by(causes, &{-&1.count, &1.lines})
  end

  defp lines(%{detail: detail}), do: String.split(detail || "", "\n")

  defp shared([same | a], [same | b]), do: [same | shared(a, b)]
  defp shared(_a, _b), do: []

  # What is left to say of `test` below its common cause.
  defp own_detail(%{detail: detail} = test, causes) do
    [line | _] = lines = lines(test)

    case Enum.find(causes, &(hd(&1.lines) == line)) do
      nil -> detail
      cause -> lines |> Enum.drop(length(cause.lines)) |> Enum.join("\n")
    end
  end

  attr :causes, :list, required: true

  defp said_once(assigns) do
    ~H"""
    <div :for={%{lines: [line | more], count: count} <- @causes} class="cause failed">
      <strong>{Changes.count(count, "test")}:</strong> <Components.words text={line} />
      <details
        :if={more != []}
        id={"cause-#{:erlang.phash2(line)}"}
        phx-mounted={JS.ignore_attributes(["open"])}
      >
        <summary class="small">More</summary>
        <Components.detail text={Enum.join(more, "\n")} />
      </details>
    </div>
    """
  end

  # Why they did not run.
  defp troubles(assigns) do
    assigns =
      assign(assigns,
        error:
          (assigns.of == :all or covers?(assigns.state.test_of, assigns.of)) &&
            assigns.state.tests_error,
        unloaded: load_trouble(assigns.state, assigns.of)
      )

    ~H"""
    <Components.trouble :if={@error}><Components.words text={@error} /></Components.trouble>
    <Components.trouble :for={line <- @unloaded}><Components.words text={line} /></Components.trouble>
    """
  end

  # The detail says what was expected, what came, and the line.
  defp failed(assigns) do
    ~H"""
    <div :for={test <- @tests} class="failed">
      <.link :if={test.to} patch={test.to} class="link mono">{test.name}</.link>
      <span :if={!test.to} class="mono">{test.name}</span>
      <Components.detail :if={(detail = own_detail(test, @causes)) != ""} text={detail} />
    </div>
    """
  end

  # Why the last load did not bring all it was for. It stays until that is loaded, also for a
  # page that was opened later.
  defp load_trouble(%{test_load: %{"of" => of} = load} = state, shown)
       when shown == :all or of in [nil, shown] do
    missing = if of, do: Enum.filter([of], &TestFiles.unloaded?(state.rows, &1))
    missing = missing || Enum.filter(state.rows, &TestFiles.unloaded?/1)

    old? = missing == [] and state.test_files.broken == [] and load["run"] != state.test_seen

    if old? or TestFiles.loading?(state) do
      []
    else
      files = for error <- get_in(load, ["result", "errors"]) || [], do: file_error(error)
      why = load["error"]
      if(why, do: ["The load ended early: #{why}"], else: []) ++ files
    end
  end

  defp load_trouble(_state, _of), do: []

  defp file_error(error) do
    at = Enum.reject([relative_path(error["path"]), error["line"]], &is_nil/1)
    Enum.join([Enum.join(at, ":"), error["message"]], ": ")
  end

  # Below the project's `test` or `src`.
  defp relative_path(nil), do: nil

  defp relative_path(path) do
    segments = Path.split(path)

    case Enum.find_index(Enum.reverse(segments), &(&1 in ["test", "src"])) do
      nil -> path
      at -> segments |> Enum.take(-(at + 1)) |> Path.join()
    end
  end

  attr :page, :map, required: true
  attr :state, :map, required: true

  @doc """
  On the page of a class of the project: the tests that name it, to be run from here. On that
  of a test: the classes that it names.
  """
  def section(%{page: %{tests: %{by: by, of: of} = tests}} = assigns) do
    test? = test_class?(assigns.state.rows, assigns.page.name)
    unloaded = not_loaded(assigns.state.rows)

    assigns =
      assign(assigns,
        test?: test?,
        of: if(test?, do: of, else: []),
        by: Enum.split(by, 8),
        count: length(by),
        left: Enum.count(by, &(&1 in unloaded)),
        # What was run or loaded last from here.
        last:
          [assigns.state.test_load["of"] | List.wrap(assigns.state.test_of)]
          |> Enum.uniq()
          |> Enum.filter(&(&1 in by)),
        asked: with(%{of: asked} <- assigns.state.test_ask, true <- asked in by, do: asked),
        unsure: TestFiles.uncounted(tests.state)
      )

    ~H"""
    <div :if={@of != []} class="sec">
      <h2>What it tests</h2>
      <div class="flow">
        <.link :for={class <- @of} patch={Paths.class(class)} class="sel mono">{class}</.link>
      </div>
    </div>
    <div :if={elem(@by, 0) != [] or not @test?} class="sec">
      <h2>
        Tests <span :if={@left > 0} class="note small">{left_note(@left, @count)}</span>
      </h2>
      <div>
        <.question :if={@asked} of={@asked} state={@state} back={"#" <> button(@asked)} />
        <.runs classes={elem(@by, 0)} state={@state} />
        <details
          :if={elem(@by, 1) != []}
          id={"tests-of-#{@page.name}"}
          phx-mounted={JS.ignore_attributes(["open"])}
        >
          <summary>All {@count}</summary>
          <.runs classes={elem(@by, 1)} state={@state} />
        </details>
        <.failures :for={class <- @last} of={class} state={@state} />
        <p :if={@unsure} class="mute small">{@unsure}</p>
        <p :if={@by == {[], []} and @unsure == nil} class="mute">No test names it.</p>
      </div>
    </div>
    """
  end

  def section(assigns), do: ~H""

  attr :classes, :list, required: true
  attr :state, :map, required: true

  # Test classes, each with its button and what came of it.
  defp runs(assigns) do
    ~H"""
    <div class="tests">
      <div :for={class <- @classes} class="test">
        <.control of={class} id={"run-#{class}"} state={@state} />
        <.link patch={Paths.class(class)} class="link">{class}</.link>
        <.brief of={class} state={@state} />
      </div>
    </div>
    """
  end

  attr :state, :map, required: true

  @doc "The number of failed tests, for the tab. None when nothing failed."
  def tally(assigns) do
    assigns = assign(assigns, r: result_of(assigns.state, :all))

    ~H"""
    <span
      :if={@r && @r.failed > 0}
      class={["count", "failing", @r.old == @r.ran && "old"]}
      title={"#{Changes.count(@r.failed, "test")} failed.#{old_text(@r)}"}
    >{@r.failed}<span class="sr"> failed</span></span>
    """
  end

  attr :state, :map, required: true
  attr :shown, :string, required: true, doc: "the class that is on the page, or `nil`"

  @doc "The test classes for the list on the left, each with what came of its tests."
  def list(%{state: state} = assigns) do
    groups =
      state.rows
      |> Enum.filter(&(&1["is_test"] == true))
      |> ClassList.test_groups(
        state.places,
        state.test_filter,
        state.test_closed,
        state.project,
        failed_classes(state)
      )

    unloaded = MapSet.new(not_loaded(state.rows))

    groups =
      for group <- groups do
        rows =
          for row <- group.rows do
            {tone, note, more} = short(state, row.name, row.name in unloaded)
            to = Paths.tests(row.name)
            %{name: row.name, depth: 0, to: to, note: note, tone: tone, more: more}
          end

        %{group | rows: rows}
      end

    assigns = assign(assigns, groups: groups, none: TestFiles.unsure(state.test_files))

    ~H"""
    <Components.filter
      id="test-filter"
      label="Filter test classes"
      name="q"
      value={@state.test_filter}
      event="filter_tests"
    />
    <ClassList.drawn
      groups={@groups}
      shown={@shown && Paths.tests(@shown)}
      toggle="toggle_tests"
      none={@none || "Nothing matches."}
    />
    """
  end

  # The result of `class` in a word or two.
  defp short(%{tests_running: true, test_of: now} = state, class, unloaded?) do
    if covers?(now, class) and class not in state.test_taken,
      do: {nil, "running", nil},
      else: short(%{state | tests_running: false}, class, unloaded?)
  end

  defp short(state, class, unloaded?) do
    case result_of(state, class) do
      nil when unloaded? -> {nil, "not loaded", nil}
      nil -> {nil, "not run", nil}
      %{total: 0} -> {nil, "no tests", nil}
      %{failed: n} = r when n > 0 -> {if(r.old == 0, do: "bad"), "#{n} failed", aged(r)}
      %{passed: 0} = r -> {nil, "skipped", aged(r)}
      r -> {if(r.old == 0, do: "good"), "passed", aged(r)}
    end
  end

  defp aged(%{old: 0}), do: nil
  defp aged(_old), do: ", old"

  attr :state, :map, required: true

  # Where the tests run, and the other choice there is while the application runs.
  defp place(assigns) do
    assigns = assign(assigns, own: own?(assigns.state), choice: application?(assigns.state))

    ~H"""
    <p class="mute small">
      {if @own,
        do: "Tests run in a program of their own, with your unsaved changes.",
        else: "Tests run in the running program."}
      <button :if={@choice} type="button" class="link" phx-click="switch_tests">
        {if @own, do: "Run them in the running program", else: "Run them in a program of their own"}
      </button>
    </p>
    """
  end

  defp last_text(%{program: program, took: took}) do
    where = if program == "own", do: "in a program of its own", else: "in the running program"
    "Last run: #{:erlang.float_to_binary(took / 1, decimals: 1)} s, #{where}."
  end

  attr :state, :map, required: true

  @doc "The page of all tests, and that of the tests of one class."
  def page(%{state: %{place: :test_class, params: %{"class" => class}}} = assigns) do
    assigns =
      assign(assigns,
        class: class,
        known: test_class?(assigns.state.rows, class),
        r: result_of(assigns.state, class),
        unsure: TestFiles.unsure(assigns.state.test_files)
      )

    ~H"""
    <section>
      <div class="title">
        <h1>{@class}</h1>
        <%= if @known do %>
          <.control of={@class} id="run-class" state={@state} />
          <.outcome of={@class} state={@state} where={false} />
          <.link patch={Paths.class(@class)} class="link end">Open the code</.link>
        <% end %>
      </div>
      <p :if={!@known} class="mute">{@unsure || "There is no test class of this name."}</p>
      <%= if @known do %>
        <.question of={@class} state={@state} back="#run-class" />
        <p
          :if={@r == nil and said(@state, @class) == nil and not running?(@state, @class)}
          class="mute"
        >
          Not run on this page yet.
        </p>
        <p :if={@r} class="mute small">
          Ran in {if @r.program == "own", do: "a program of its own", else: "the running program"}.
        </p>
        <.failures of={@class} state={@state} />
        <div :if={@r && @r.passes != []} class="sec">
          <h2>Passed</h2>
          <div class="flow">
            <.link :for={test <- @r.passes} patch={test.to} class="sel mono">{test.name}</.link>
          </div>
        </div>
        <div :if={@r && @r.skips != []} class="sec">
          <h2>Skipped</h2>
          <div>
            <div :for={test <- @r.skips}>
              <.link patch={test.to} class="link mono">{test.name}</.link>
              <span class="mute small">{test.detail}</span>
            </div>
          </div>
        </div>
      <% end %>
    </section>
    """
  end

  def page(assigns) do
    failed = failed_classes(assigns.state)

    # Failures of no class.
    others = if r = assigns.state.test_runs[nil], do: r.failures, else: []
    all = others ++ Enum.flat_map(failed, &assigns.state.test_runs[&1].failures)
    assigns = assign(assigns, failed: failed, others: others, causes: causes(all))

    ~H"""
    <section>
      <div class="title">
        <h1>Tests</h1>
        <span class="line">
          <.control of={:all} id="run-tests" state={@state} text="Run all" />
          <.control
            :if={@failed != []}
            of={:failed}
            id="run-failed"
            state={@state}
            text="Run the failed ones"
          />
        </span>
        <.outcome of={:all} state={@state} where={false} />
        <.load state={@state} class="end" />
      </div>
      <.place :if={@state.role == :owner} state={@state} />
      <p class="mute small">
        <span :if={@state.test_last}>{last_text(@state.test_last)}</span>
        Runs started in a terminal aren't shown here.
      </p>
      <.question
        of={@state.test_ask && @state.test_ask.of}
        state={@state}
        back={"#" <> button(@state.test_ask && @state.test_ask.of)}
      />
      <.troubles of={:all} state={@state} />
      <.said_once causes={@causes} />
      <.failed tests={@others} causes={@causes} />
      <div :for={class <- @failed} class="failed-class">
        <div class="test">
          <.control of={class} id={"run-#{class}"} state={@state} />
          <.link patch={Paths.tests(class)} class="link name">{class}</.link>
          <.brief of={class} state={@state} />
        </div>
        <.failed tests={result_of(@state, class).failures} causes={@causes} />
      </div>
      <details
        :if={@state.test_warnings != []}
        class="def"
        id="test-warnings"
        phx-mounted={JS.ignore_attributes(["open"])}
      >
        <summary>{warned(@state)} when they were loaded</summary>
        <div :for={warning <- @state.test_warnings} class="warned small">
          <.link :if={warning.to} patch={warning.to} class="link mono">{warning.name}</.link>
          <span>{warning.text}</span>
          <span :if={warning.hint} class="mute">{warning.hint}</span>
          <span :if={warning.at} class="mute mono">{warning.at}</span>
        </div>
      </details>
      <p :if={classes(@state.rows) != [] and TestFiles.unsure(@state.test_files)} class="mute small">
        {TestFiles.unsure(@state.test_files)} There may be more than these.
      </p>
      <p :for={file <- @state.test_files.broken} class="amber small">
        <span class="mono">{relative_path(file)}</span>
        has an error, so something in it may be missing here.
      </p>
    </section>
    """
  end

  # The result of one class among many.
  defp brief(assigns) do
    state = assigns.state
    loading? = TestFiles.loading?(state) and state.test_load["of"] == assigns.of
    assigns = assign(assigns, r: result_of(state, assigns.of), loading: loading?)

    ~H"""
    <span :if={@loading} class="mute small">{TestFiles.progress(@state.test_load)}</span>
    <span :if={running?(@state, @of) and @state.tests_running} class="mute small">Running…</span>
    <span
      :if={@r && !running?(@state, @of)}
      class={[
        "small",
        cond do
          @r.failed > 0 -> "bad"
          @r.passed > 0 and @r.old == 0 -> "good"
          true -> "mute"
        end
      ]}
    >
      {brief_text(@r)}{aged(@r)}
    </span>
    """
  end

  defp brief_text(%{total: 0}), do: "no tests"

  defp brief_text(r) do
    for(
      {n, word} when n > 0 <- [{r.failed, "failed"}, {r.passed, "passed"}, {r.skipped, "skipped"}],
      do: "#{n} #{word}"
    )
    |> Enum.join(", ")
  end
end
