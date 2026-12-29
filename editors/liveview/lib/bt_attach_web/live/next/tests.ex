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
      # What was run last: a class, `:all`, or `:load`.
      test_of: nil,
      # The last result of each class, by name; nil for a failure of no class.
      test_runs: %{},
      # Whether to run them although the application runs: `%{of: _, running: names}`,
      # or `running: :unknown`.
      test_ask: nil,
      # Whether the last thing done was a load that worked, and what it warned about.
      test_loaded: false,
      test_warnings: []
    }
  end

  @doc "Forget what was run and loaded: another system may be there after a reconnect."
  def forget(socket) do
    kept = [:test_runs, :test_ask, :test_loaded, :test_warnings, :tests_error, :tests_warning]
    assign(socket, Map.take(init_assigns(), kept))
  end

  # ── Running ─────────────────────────────────────────────────────────────────

  @doc """
  Run the tests of `of`, or `:all`, or `:load` them from disk. Asks before a run when
  the application of the project runs in the same system, or when that is not known.
  """
  def start(socket, :load), do: go(socket, :load)

  def start(%{assigns: %{role: :owner}} = socket, of) do
    case application(socket) do
      [] -> go(socket, of)
      running -> {:noreply, assign(socket, :test_ask, %{of: of, running: running})}
    end
  end

  # Is refused, and says so.
  def start(socket, of), do: go(socket, of)

  @doc "Run what the question on the page is about."
  def start_asked(%{assigns: %{test_ask: %{of: of}}} = socket), do: go(socket, of)
  def start_asked(socket), do: {:noreply, socket}

  def keep(socket), do: assign(socket, :test_ask, nil)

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

  defp go(socket, of) do
    socket =
      assign(socket,
        test_of: of,
        test_ask: nil,
        test_loaded: false,
        # So that `finish/2` can tell a result from none. The earlier ones stay until
        # then, also when the run is stopped or fails.
        test_results: nil
      )

    {event, params} =
      case of do
        :all -> {"run_tests", %{}}
        :load -> {"load_tests", %{}}
        class -> {"run_test_class", %{"class" => class}}
      end

    TestRunner.handle_event(event, params, socket)
  end

  @doc "Take over what `TestRunner` was `answered`, once a run or a load has ended."
  def finish(%{assigns: %{test_of: :load}} = socket, {:ok, {:load, {:ok, loaded}}}) do
    socket = Code.load_rows(socket)

    # The earlier results are of the code before the load.
    assign(socket,
      test_runs: %{},
      # Not when a file failed: that is said as an error.
      test_loaded: Map.get(loaded, "errors", []) == [],
      test_warnings: warnings(socket, Map.get(loaded, "warnings"))
    )
  end

  def finish(%{assigns: %{test_of: :load}} = socket, _answered), do: Code.load_rows(socket)
  def finish(%{assigns: %{test_results: nil}} = socket, _answered), do: socket

  def finish(%{assigns: %{test_of: of, test_results: results, rows: rows}} = socket, _answered) do
    tests = results["tests"] || []
    known = classes(rows)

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

  @doc "The loaded classes that can be run, by name."
  def classes(rows),
    do: for(%{"is_test" => true, "name" => name} <- rows, do: name) |> Enum.sort()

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
    cond do
      of == :all and none?(assigns) and assigns.test_loaded -> {"mute", "There are none on disk."}
      of == :all and none?(assigns) -> {"mute", "None are loaded."}
      of == :all and assigns.test_loaded -> {"good", loaded_text(classes(assigns.rows))}
      true -> known(assigns, of)
    end
  end

  defp loaded_text([_]), do: "1 test class loaded."
  defp loaded_text(classes), do: "#{length(classes)} test classes loaded."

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

  # Whether the run that is going on includes `of`.
  defp running?(%{tests_running: running, test_of: now}, of),
    do: running and (of == :all or now in [:all, of])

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
      disabled={
        (@state.tests_running and not @running) or (@of == :all and none?(@state) and not @running)
      }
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
    assigns =
      assign(assigns,
        running: running?(assigns.state, assigns.of),
        said: said(assigns.state, assigns.of)
      )

    ~H"""
    <span role="status">
      <span :if={@running} class="mute">
        {if @state.test_of == :load, do: "Loading…", else: "Running…"}
      </span>
      <span :if={!@running && @said} class={elem(@said, 0)}>{elem(@said, 1)}</span>
      <span :if={!@running && !@said && @where && @state.role == :owner} class="mute">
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

  @doc "Loads the test classes from disk."
  def load(assigns) do
    ~H"""
    <button
      :if={@state.role == :owner}
      type="button"
      class={["link", @class]}
      phx-click="load_tests"
      disabled={@state.tests_running}
    >
      Load from disk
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
            assigns.state.tests_error
      )

    ~H"""
    <Components.trouble :if={@error}><Components.words text={@error} /></Components.trouble>
    <div :for={test <- @failures} class="failed">
      <.link :if={test.to} patch={test.to} class="link mono">{if @of == :all and
                                                                   test.name != test.class,
                                                                 do: "#{test.class} » "}{test.name}</.link>
      <span :if={!test.to} class="mono">{test.name}</span>
      <p class="mono small">{test.detail}</p>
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
      <div class="tests">
        <div :for={class <- classes(@state.rows)} class="test">
          <.control of={class} id={"run-#{class}"} state={@state} />
          <.link patch={Paths.class(class)} class="link">{class}</.link>
          <.brief of={class} state={@state} />
        </div>
      </div>
    </section>
    """
  end

  # The result of one class among many.
  defp brief(assigns) do
    assigns = assign(assigns, r: result_of(assigns.state, assigns.of))

    ~H"""
    <span :if={running?(@state, @of)} class="mute small">Running…</span>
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
