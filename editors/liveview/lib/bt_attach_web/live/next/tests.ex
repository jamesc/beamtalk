# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Tests do
  @moduledoc """
  Tests in `/next`: running all of them or those of one class, and what came of it.

  `BtAttachWeb.Live.TestRunner` runs and stops them. It knows the last run only;
  this module keeps the last result of every class, so running one class again does
  not lose what is known about the others.

  Tests run inside the system the page is attached to. When a supervisor of the
  project runs there, the application probably does, and a test that starts or stops
  something by the same name would hit it: `start/2` then asks first.
  """

  use BtAttachWeb, :html

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Components
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.TestFiles
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.TestRunner

  def init_assigns do
    %{
      # What `TestRunner` reads and writes.
      test_classes: nil,
      test_results: nil,
      tests_error: nil,
      tests_error_owner: nil,
      tests_warning: nil,
      tests_running: false,
      tests_discover_keep_error: false,
      test_op_run: nil,
      # What was run last: a class or `:all`.
      test_of: nil,
      # The last result of each class, by name; nil for a failure of no class.
      test_runs: %{},
      # Whether to run them although the application runs: `%{of: _, running: names}`,
      # or `running: :unknown`. With `after_load: true` it came when a load had ended, maybe
      # while another page was open, and so waits there until it is answered.
      test_ask: nil,
      # Whether the answer to that was yes. It holds for a run after a load, too.
      test_sure: false,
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
    kept = [:test_runs, :test_ask, :test_sure, :test_loaded, :test_warnings]

    socket
    |> assign(Map.take(init_assigns(), kept ++ [:tests_error, :tests_warning]))
    |> assign(test_next: nil, test_load: nil)
  end

  # ── Running ─────────────────────────────────────────────────────────────────

  @doc """
  Run the tests of `of`, or `:all`. Those that are not loaded are loaded first. Asks when
  the application of the project runs in the same system, or when that is not known.
  """
  def start(%{assigns: %{role: :owner}} = socket, of),
    do: socket |> assign(:test_sure, false) |> unless_running(of, false, &go/2)

  # Is refused, and says so.
  def start(socket, of), do: go(socket, of)

  defp unless_running(socket, of, after_load, then) do
    case application(socket) do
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

        if top == [] and cut == true, do: :unknown, else: Enum.uniq(top)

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
    socket = assign(socket, test_of: of, test_results: nil)

    case of do
      :all -> TestRunner.handle_event("run_tests", %{}, socket)
      class -> TestRunner.handle_event("run_test_class", %{"class" => class}, socket)
    end
  end

  # ── Loading ─────────────────────────────────────────────────────────────────

  @doc "Load the test files."
  def load_files(socket),
    do: {:noreply, socket |> assign(:test_loaded, false) |> TestFiles.start(nil, :nothing)}

  @doc "Stop the run, or the load."
  def stop(%{assigns: assigns} = socket, params) do
    if TestFiles.loading?(assigns),
      do: {:noreply, TestFiles.stop(socket)},
      else: TestRunner.handle_event("tests_stop", params, socket)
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

  @doc "Take over what `TestRunner` was answered, once a run has ended."
  def finish(%{assigns: %{test_results: nil}} = socket), do: socket

  def finish(%{assigns: %{test_of: of, test_results: results, rows: rows}} = socket) do
    tests = results["tests"] || []
    known = loaded_classes(rows)

    {earlier, ran} =
      if of == :all do
        none = for class <- known, into: %{}, do: {class, []}
        {%{}, Map.merge(none, Enum.group_by(tests, &class_of(&1, known)))}
      else
        {socket.assigns.test_runs, %{of => tests}}
      end

    homes = homes(socket, ran)
    ran = Map.new(ran, fn {class, tests} -> {class, result(class, tests, homes)} end)
    assign(socket, test_runs: Map.merge(earlier, ran), test_results: nil)
  end

  # A class whose tests crashed as a whole is one failure, with its name for a test's.
  defp class_of(%{"class" => class}, _known) when class not in [nil, ""], do: class
  defp class_of(%{"name" => name}, known), do: if(name in known, do: name)

  defp result(class, tests, homes) do
    count = fn status -> Enum.count(tests, &(&1["status"] == status)) end

    %{
      total: length(tests),
      passed: count.("pass"),
      failed: count.("fail"),
      skipped: count.("skip"),
      failures:
        for %{"status" => "fail", "name" => name} = test <- tests do
          %{
            name: name,
            class: class,
            to: to(class, name, homes),
            detail: test["detail"]
          }
        end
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

  @doc "The result of `of` (a class, or `:all` for what is known of all of them), or nil."
  def result_of(%{test_runs: runs}, of) when is_binary(of), do: runs[of]

  def result_of(%{test_runs: runs, rows: rows}, :all) do
    classes = classes(rows)

    case Map.take(runs, [nil | classes]) do
      none when none == %{} ->
        # Everything was run and there was nothing to run.
        nil

      runs ->
        for {_class, run} <- Enum.sort(runs),
            reduce: %{total: 0, passed: 0, failed: 0, skipped: 0, failures: [], left: 0} do
          sum ->
            Map.merge(sum, run, fn
              :failures, a, b -> a ++ b
              _key, a, b -> a + b
            end)
        end
        |> Map.put(:left, Enum.count(classes, &(not is_map_key(runs, &1))))
    end
  end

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
      0 -> nil
      left -> {"mute", "#{ended}#{count}, #{left_text(left, count(rows))}"}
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
        {"good", "#{Changes.count(r.passed, "test")} passed." <> besides(r)}
    end
  end

  # What a short sentence would hide.
  defp besides(r) do
    skipped = if r.skipped > 0, do: " #{r.skipped} skipped."
    left = if (r[:left] || 0) > 0, do: " #{classes_text(r.left)} not run."
    "#{skipped}#{left}"
  end

  defp classes_text(1), do: "1 class"
  defp classes_text(n), do: "#{n} classes"

  # Whether the run that is going on includes `of`, or the load that it comes after.
  defp running?(%{tests_running: true, test_of: now}, of), do: of == :all or now in [:all, of]
  defp running?(%{test_next: nil}, _of), do: false

  defp running?(%{test_next: next} = state, of),
    do: TestFiles.loading?(state) and (of == :all or next in [:all, of])

  # One thing at a time.
  defp busy?(state), do: state.tests_running or TestFiles.loading?(state)

  attr :of, :any, required: true, doc: "a class, or `:all`"
  attr :id, :string, required: true
  attr :state, :map, required: true, doc: "the page's assigns"

  @doc """
  Run and, while they run, stop. One button, so that it keeps the focus; a second
  click right after the first is not taken for a stop.
  """
  def control(assigns) do
    assigns =
      assign(assigns,
        running: running?(assigns.state, assigns.of),
        label:
          if(assigns.of == :all, do: "Run all tests", else: "Run the tests of #{assigns.of}") <>
            " in the running system"
      )

    ~H"""
    <button
      :if={@state.role == :owner}
      id={@id}
      type="button"
      class="icon run"
      phx-click={
        cond do
          @running -> "tests_stop"
          @of == :all -> "run_tests"
          true -> "run_test_class"
        end
      }
      phx-value-class={@of != :all && @of}
      phx-throttle="400"
      disabled={(busy?(@state) and not @running) or (@of == :all and none?(@state) and not @running)}
      title={if @running, do: "Stop the tests", else: @label}
      aria-label={if @running, do: "Stop the tests", else: @label}
    >
      <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
        <path :if={!@running} d="M4 2.2v9.6L12 7z" fill="currentColor" />
        <rect :if={@running} x="3" y="3" width="8" height="8" rx="1.5" fill="currentColor" />
      </svg>
    </button>
    """
  end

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
      <span :if={@running && !@loading} class="mute">Running…</span>
      <span :if={!@running && !@loading && @said} class={elem(@said, 0)}>{elem(@said, 1)}</span>
      <span :if={!@running && !@loading && !@said && @where && @state.role == :owner} class="mute">
        {if @of == :all, do: "They run", else: "Runs"} in the running system
      </span>
    </span>
    """
  end

  # The id of the control that runs `of` on the page of all tests.
  defp button(class) when is_binary(class), do: "run-" <> class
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
        <span class="mono">beamtalk test</span> in a terminal runs them apart.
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

  @doc "Why they did not run, and each test that failed, as a link to it."
  def failures(assigns) do
    assigns =
      assign(assigns,
        failures: if(r = result_of(assigns.state, assigns.of), do: r.failures, else: []),
        error:
          (assigns.of == :all or assigns.state.test_of in [:all, assigns.of]) &&
            assigns.state.tests_error,
        unloaded: load_trouble(assigns.state, assigns.of)
      )

    ~H"""
    <Components.trouble :if={@error}><Components.words text={@error} /></Components.trouble>
    <Components.trouble :for={line <- @unloaded}><Components.words text={line} /></Components.trouble>
    <div :for={test <- @failures} class="failed">
      <.link :if={test.to} patch={test.to} class="link mono">{if @of == :all and
                                                                   test.name != test.class,
                                                                 do: "#{test.class} » "}{test.name}</.link>
      <span :if={!test.to} class="mono">{test.name}</span>
      <p class="mono small">{test.detail}</p>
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
          [assigns.state.test_of, assigns.state.test_load["of"]]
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
  attr :mark, :boolean, default: false, doc: "whether those that are not loaded say so"

  # Test classes, each with its button and what came of it.
  defp runs(assigns) do
    # Where none is loaded, the page says it once.
    left = if assigns.mark, do: not_loaded(assigns.state.rows), else: []
    left = if length(left) == length(assigns.classes), do: [], else: left
    assigns = assign(assigns, left: MapSet.new(left))

    ~H"""
    <div class="tests">
      <div :for={class <- @classes} class="test">
        <.control of={class} id={"run-#{class}"} state={@state} />
        <.link patch={Paths.class(class)} class="link">{class}</.link>
        <.brief of={class} state={@state} left={class in @left} />
      </div>
    </div>
    """
  end

  attr :state, :map, required: true

  @doc "The page of all tests."
  def page(assigns) do
    ~H"""
    <section>
      <div class="title">
        <h1>Tests</h1>
        <.control of={:all} id="run-tests" state={@state} />
        <.outcome of={:all} state={@state} where={false} />
        <.load state={@state} class="end" />
      </div>
      <p :if={@state.role == :owner} class="mute small">
        They run in the running system, not in one of their own.
      </p>
      <.question
        of={@state.test_ask && @state.test_ask.of}
        state={@state}
        back={"#" <> button(@state.test_ask && @state.test_ask.of)}
      />
      <.failures of={:all} state={@state} />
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
      <.runs classes={classes(@state.rows)} state={@state} mark />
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
      :if={@left and @r == nil and not running?(@state, @of) and not @loading}
      class="mute small"
    >not loaded</span>
    <span
      :if={@r && !running?(@state, @of)}
      class={[
        "small",
        cond do
          @r.failed > 0 -> "bad"
          @r.passed > 0 -> "good"
          true -> "mute"
        end
      ]}
    >
      {brief_text(@r)}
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
