# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Tests do
  @moduledoc """
  Tests in `/next`: running all of them or those of one class, and what came of it.

  `BtAttachWeb.Live.TestRunner` runs and stops them. It knows the last run only;
  this module keeps the last result of every class, so running one class again does
  not lose what is known about the others.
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
      test_runs: %{}
    }
  end

  # ── Running ─────────────────────────────────────────────────────────────────

  @doc "Run the tests of `of`, or `:all`, or `:load` them from disk."
  def start(socket, of) do
    runs = socket.assigns.test_runs

    socket =
      assign(socket,
        test_of: of,
        # So that `finish/1` can tell a result from none.
        test_results: nil,
        test_runs:
          case of do
            :all -> %{}
            :load -> runs
            class -> Map.delete(runs, class)
          end
      )

    {event, params} =
      case of do
        :all -> {"run_tests", %{}}
        :load -> {"load_tests", %{}}
        class -> {"run_test_class", %{"class" => class}}
      end

    TestRunner.handle_event(event, params, socket)
  end

  @doc "Take over what `TestRunner` answered, once a run or a load has ended."
  def finish(%{assigns: %{test_of: :load}} = socket), do: Code.load_rows(socket)
  def finish(%{assigns: %{test_results: nil}} = socket), do: socket

  def finish(%{assigns: %{test_of: of, test_results: results, rows: rows}} = socket) do
    tests = results["tests"] || []

    runs =
      if of == :all do
        none = for class <- classes(rows), into: %{}, do: {class, []}

        tests
        |> Enum.group_by(&if(&1["class"] not in [nil, ""], do: &1["class"]))
        |> then(&Map.merge(none, &1))
      else
        Map.put(socket.assigns.test_runs, of, tests)
      end

    ran =
      for {class, tests} <- runs, into: %{} do
        # Only what was just run needs its failures looked up.
        {class, if(is_list(tests), do: result(socket, class, tests), else: tests)}
      end

    assign(socket, test_runs: ran, test_results: nil)
  end

  defp result(socket, class, tests) do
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
            to: class && Paths.method(home(socket, class, name), "instance", name),
            detail: test["detail"]
          }
        end
    }
  end

  # The class that has the test: an abstract test class may, for those below it.
  defp home(%{assigns: %{rows: rows}} = socket, class, selector) do
    with [_ | _] = above <- between(rows, class),
         {:value, %{"sites" => sites}} when is_list(sites) <-
           Facade.dispatch(:implementors, %{selector: selector}, RequestContext.build(socket)) do
      have = for %{"class" => name} = site <- sites, site["class_side"] != true, do: name
      Enum.find([class | above], class, &(&1 in have))
    else
      _ -> class
    end
  end

  # The superclasses of a test class below `TestCase`, nearest first.
  defp between(rows, class),
    do: rows |> Code.ancestors(class) |> Enum.reverse() |> Enum.take_while(&(&1 != "TestCase"))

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
    if of == :all and none?(assigns), do: {"mute", "None are loaded."}, else: known(assigns, of)
  end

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
        label: if(assigns.of == :all, do: "Run all tests", else: "Run the tests of #{assigns.of}")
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

  @doc "One line: that they run, or what came of it."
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
    </span>
    """
  end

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
    <Components.trouble :if={@error}>{@error}</Components.trouble>
    <div :for={test <- @failures} class="failed">
      <.link :if={test.to} patch={test.to} class="link mono">{if @of == :all, do: "#{test.class} » "}{test.name}</.link>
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
        <.outcome of={:all} state={@state} />
        <button
          :if={@state.role == :owner}
          type="button"
          class="link end"
          phx-click="load_tests"
          disabled={@state.tests_running}
        >
          Load from disk
        </button>
      </div>
      <.failures of={:all} state={@state} />
      <p :if={@state.tests_warning} class="mute lines">{@state.tests_warning}</p>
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
