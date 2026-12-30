# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.WorkspaceEvalAsyncTest do
  @moduledoc """
  BT-5081: a Workspace / REPL eval runs off the LiveView process, so a long or
  hung eval no longer freezes the tab, a Stop control interrupts it, and a
  timed-out call shows an error and leaves the tab usable.

  The client's `eval/2` blocks until the test releases it, which is exactly
  what a hung workspace call looked like when the LiveView awaited it inline:
  any `render`/`render_click` on the view would then block behind the eval.
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias BtAttachWeb.SessionProbe
  alias BtAttachWeb.StubWorkspaceClient

  defmodule SlowClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def start_session(session_id, meta), do: SessionProbe.record(session_id, meta)

    # Blocks until the test says what the eval returns (`:release` → ok, or the
    # exact reply term), or `interrupt/1` is called.
    def eval(_pid, _code) do
      test = Application.fetch_env!(:bt_attach, :eval_async_test_pid)
      send(test, {:eval_started, self()})

      receive do
        {:finish, reply} -> reply
        :interrupted -> {:error, :interrupted, "", []}
      end
    end

    # BT-5189: a test run that blocks until the test releases it (or the task
    # running it is killed by Stop).
    def run_tests(_class, run) do
      send(
        Application.fetch_env!(:bt_attach, :eval_async_test_pid),
        {:tests_started, self(), run}
      )

      receive do
        {:finish, reply} -> reply
      end
    end

    # BT-5728: Stop stops the run through the `cancel-tests` op.
    def cancel_tests(run) do
      send(Application.fetch_env!(:bt_attach, :eval_async_test_pid), {:cancel_tests, run})
      {:ok, 1}
    end

    def list_bindings(_pid) do
      send(Application.fetch_env!(:bt_attach, :eval_async_test_pid), :bindings_read)
      []
    end

    def interrupt(_pid) do
      test = Application.fetch_env!(:bt_attach, :eval_async_test_pid)
      send(test, :interrupt_called)

      case Application.get_env(:bt_attach, :eval_async_eval_pid) do
        pid when is_pid(pid) -> send(pid, :interrupted)
        _ -> :ok
      end

      :ok
    end
  end

  setup do
    {:ok, _} = SessionProbe.start_link()
    {:ok, _} = StubWorkspaceClient.start_state()
    Application.put_env(:bt_attach, :workspace_client, SlowClient)
    Application.put_env(:bt_attach, :eval_async_test_pid, self())

    on_exit(fn ->
      Application.delete_env(:bt_attach, :workspace_client)
      Application.delete_env(:bt_attach, :eval_async_test_pid)
      Application.delete_env(:bt_attach, :eval_async_eval_pid)
      StubWorkspaceClient.stop_state(2_000)
    end)

    :ok
  end

  defp mount_cockpit(conn) do
    {:ok, view, _html} = live(conn, "/old-screens")
    render_async(view, 5_000)
    view
  end

  test "a hung eval does not block the LiveView: the tab still answers and shows Stop", %{
    conn: conn
  } do
    view = mount_cockpit(conn)

    view |> form("#eval-form", %{"expr" => "[true] whileTrue"}) |> render_submit()
    assert_receive {:eval_started, eval_task}, 1_000

    # If the eval ran inside the LiveView process, this render would never return.
    html = render(view)
    assert html =~ ~s(id="eval-stop")
    assert html =~ "evaluating"

    # Other interactions are served while the eval is still running.
    assert render_click(view, "toggle_browser", %{}) =~ "bt-cockpit"

    # Finishing the eval folds its result and clears the running state.
    send(eval_task, {:finish, {:ok, 42, "", []}})
    html = render_async(view, 5_000)
    refute html =~ ~s(id="eval-stop")
    assert html =~ "42"
  end

  test "Stop interrupts the running eval and the tab shows the interrupted error", %{conn: conn} do
    view = mount_cockpit(conn)

    view |> form("#eval-form", %{"expr" => "[true] whileTrue"}) |> render_submit()
    assert_receive {:eval_started, eval_task}, 1_000
    Application.put_env(:bt_attach, :eval_async_eval_pid, eval_task)

    view |> element("#eval-stop") |> render_click()
    assert_receive :interrupt_called, 1_000

    html = render_async(view, 5_000)
    refute html =~ ~s(id="eval-stop")
    assert html =~ "ws-result err"
  end

  test "a second eval while one runs is queued and runs after it, in order", %{conn: conn} do
    view = mount_cockpit(conn)

    view |> form("#eval-form", %{"expr" => "1"}) |> render_submit()
    assert_receive {:eval_started, first}, 1_000

    view |> form("#eval-form", %{"expr" => "2"}) |> render_submit()
    refute_receive {:eval_started, _}, 100

    send(first, {:finish, {:ok, 1, "", []}})
    assert_receive {:eval_started, second}, 1_000
    send(second, {:finish, {:ok, 2, "", []}})
    assert render_async(view, 5_000) =~ "2"
  end

  test "the eval queue is capped: a submit past the cap is refused with a message", %{conn: conn} do
    view = mount_cockpit(conn)
    cap = BtAttachWeb.Live.Dock.max_eval_queue()

    view |> form("#eval-form", %{"expr" => "0"}) |> render_submit()
    assert_receive {:eval_started, first}, 1_000

    for n <- 1..cap, do: view |> form("#eval-form", %{"expr" => "#{n}"}) |> render_submit()
    html = view |> form("#eval-form", %{"expr" => "overflow"}) |> render_submit()
    assert html =~ "Too many evaluations are waiting"

    # Drain: the running eval plus exactly `cap` queued ones run; the refused one never does.
    Application.put_env(:bt_attach, :eval_async_eval_pid, first)
    send(first, {:finish, {:ok, 0, "", []}})

    for _ <- 1..cap do
      assert_receive {:eval_started, next}, 2_000
      send(next, {:finish, {:ok, 1, "", []}})
    end

    render_async(view, 5_000)
    refute_receive {:eval_started, _}, 200
  end

  test "Stop also cancels the evals queued behind the running one", %{conn: conn} do
    view = mount_cockpit(conn)

    view |> form("#eval-form", %{"expr" => "1"}) |> render_submit()
    assert_receive {:eval_started, first}, 1_000
    Application.put_env(:bt_attach, :eval_async_eval_pid, first)
    view |> form("#eval-form", %{"expr" => "2"}) |> render_submit()

    view |> element("#eval-stop") |> render_click()
    render_async(view, 5_000)
    refute_receive {:eval_started, _}, 200
  end

  test "an eval that timed out shows an error, interrupts the runaway, and leaves the tab usable",
       %{conn: conn} do
    view = mount_cockpit(conn)

    view |> form("#eval-form", %{"expr" => "[true] whileTrue"}) |> render_submit()
    assert_receive {:eval_started, eval_task}, 1_000

    send(eval_task, {:finish, {:error, {:unreachable, :timeout}, "", []}})
    html = render_async(view, 5_000)

    assert html =~ "did not respond in time"
    # The call timed out, so the session is interrupted rather than left running.
    assert_receive :interrupt_called, 1_000
    refute html =~ ~s(id="eval-stop")

    # Usable afterwards: a fresh eval runs.
    view |> form("#eval-form", %{"expr" => "1 + 1"}) |> render_submit()
    assert_receive {:eval_started, next}, 1_000
    send(next, {:finish, {:ok, 2, "", []}})
    assert render_async(view, 5_000) =~ "2"
  end

  test "a REPL eval clears the composer at submit, not when it finishes", %{conn: conn} do
    view = mount_cockpit(conn)

    render_hook(view, "repl_eval", %{"expr" => "1 + 1"})
    assert_receive {:eval_started, eval_task}, 1_000

    # Already cleared while the eval is still running, so text typed into the
    # composer meanwhile is not wiped when the result lands.
    assert_push_event(view, "repl_set_input", %{text: ""})

    send(eval_task, {:finish, {:ok, 2, "", []}})
    render_async(view, 5_000)
    refute_push_event(view, "repl_set_input", %{text: ""}, 50)
  end

  test "bindings are re-read once the eval finishes (a mid-eval push reads stale state)", %{
    conn: conn
  } do
    view = mount_cockpit(conn)
    flush_bindings_reads()
    # The mount read pushed one; drop it so the one below is the eval's.
    assert_push_event(view, "lint_refresh", %{})

    view |> form("#eval-form", %{"expr" => "x := 1"}) |> render_submit()
    assert_receive {:eval_started, eval_task}, 1_000
    refute_receive :bindings_read, 50

    send(eval_task, {:finish, {:ok, 1, "", []}})
    render_async(view, 5_000)
    assert_received :bindings_read
    # BT-6877: the editors re-check their text against the new names.
    assert_push_event(view, "lint_refresh", %{})
  end

  defp flush_bindings_reads do
    receive do
      :bindings_read -> flush_bindings_reads()
    after
      0 -> :ok
    end
  end

  test "workspace DOWN clears the REPL stream and eval state", %{conn: conn} do
    view = mount_cockpit(conn)

    view |> form("#eval-form", %{"expr" => "1"}) |> render_submit()
    assert_receive {:eval_started, task}, 1_000
    assert render(view) =~ ~s(id="eval-stop")

    state = :sys.get_state(view.pid)
    ref = state.socket.assigns.session_monitor
    send(view.pid, {:DOWN, ref, :process, self(), :killed})

    html = render(view)
    refute html =~ ~s(id="eval-stop")
    assigns = :sys.get_state(view.pid).socket.assigns
    assert assigns.eval_queue == []
    assert assigns.eval_running == false
    assert assigns.repl_seq == 0

    # The cancelled task's late result must not fold into the reset UI.
    send(task, {:finish, {:ok, 1, "", []}})
    render_async(view, 1_000)
    assert :sys.get_state(view.pid).socket.assigns.eval_running == false
  end

  # BT-5189: internal evals (renames, pokes, flushes) queue behind a running
  # user eval, so Stop and the pending indicator must be in view from every
  # dock tab, not only inside the Workspace pane.
  test "Stop and the pending count are visible from another dock tab", %{conn: conn} do
    view = mount_cockpit(conn)

    view |> form("#eval-form", %{"expr" => "1"}) |> render_submit()
    assert_receive {:eval_started, first}, 1_000
    Application.put_env(:bt_attach, :eval_async_eval_pid, first)
    view |> form("#eval-form", %{"expr" => "2"}) |> render_submit()

    html = render_click(view, "dock_tab", %{"tab" => "transcript"})
    assert html =~ ~s(id="eval-activity")
    assert html =~ "1 waiting"

    view |> element("#eval-activity-stop") |> render_click()
    assert_receive :interrupt_called, 1_000
    html = render_async(view, 5_000)
    refute html =~ ~s(id="eval-activity")
    assert html =~ "1 waiting evaluation was cancelled"
    refute_receive {:eval_started, _}, 200
  end

  test "a running test run has a Stop that ends it and frees the controls", %{conn: conn} do
    view = mount_cockpit(conn)

    render_click(view, "run_tests", %{})
    assert_receive {:tests_started, task, run}, 1_000
    assert is_binary(run) and run != ""
    ref = Process.monitor(task)
    html = render(view)
    assert html =~ ~s(id="tests-stop")

    html = view |> element("#tests-stop") |> render_click()
    # BT-5728: Stop is the `cancel_tests` op naming this run, not a signal to a
    # workspace process.
    assert_receive {:cancel_tests, ^run}, 1_000
    assert_receive {:DOWN, ^ref, :process, ^task, _}, 1_000
    refute html =~ ~s(id="tests-stop")
    assert html =~ "Test run stopped."
    refute :sys.get_state(view.pid).socket.assigns.tests_running
  end

  # BT-6777: saving a class definition compiles it off the LiveView, so the class's
  # own `ClassLoaded` push, and the refresh it schedules, can be handled before the
  # compile's result. Whichever comes first, the "Compiled" banner stays for the
  # save's own refresh and goes at the next one.
  describe "the Compiled banner of a definition save and the refreshes around it" do
    test "the save's own refresh runs before the result: the next refresh clears the banner", %{
      conn: conn
    } do
      {view, eval_task} = save_definition(conn)

      push_class_loaded(view, :Counter)
      refute await_source_refresh(view) =~ "Compiled Counter"
      assert finish_compile(view, eval_task) =~ "Compiled Counter"

      refute refresh_now(view) =~ "Compiled Counter"
    end

    test "the push comes before the result and its refresh after it", %{conn: conn} do
      {view, eval_task} = save_definition(conn)

      # The refresh waits 60 ms, so it normally runs after the result. If it runs
      # first, the outcome is the same.
      push_class_loaded(view, :Counter)
      finish_compile(view, eval_task)
      assert await_source_refresh(view) =~ "Compiled Counter"

      refute refresh_now(view) =~ "Compiled Counter"
    end

    test "the push comes after the result", %{conn: conn} do
      {view, eval_task} = save_definition(conn)

      assert finish_compile(view, eval_task) =~ "Compiled Counter"
      push_class_loaded(view, :Counter)
      assert await_source_refresh(view) =~ "Compiled Counter"

      refute refresh_now(view) =~ "Compiled Counter"
    end

    test "another class's refresh during the compile is not taken for the save's own", %{
      conn: conn
    } do
      {view, eval_task} = save_definition(conn)

      push_class_loaded(view, :Ledger)
      await_source_refresh(view)
      assert finish_compile(view, eval_task) =~ "Compiled Counter"
      push_class_loaded(view, :Counter)
      assert await_source_refresh(view) =~ "Compiled Counter"

      refute refresh_now(view) =~ "Compiled Counter"
    end

    test "the banner stays on a method tab opened during the compile", %{conn: conn} do
      view = mount_cockpit(conn)
      tab = "method:Counter:instance:increment"
      view |> element(~s(div[phx-value-class="Counter"])) |> render_click()
      view |> element(~s(div[phx-value-selector="increment"])) |> render_click()

      # The method was saved earlier, and someone else has changed it since.
      render_hook(view, "save_method", %{
        "tab" => tab,
        "class" => "Counter",
        "selector" => "increment",
        "source" => "increment => 1"
      })

      StubWorkspaceClient.update_compiled_source("Counter", "increment", "increment => 2")
      refresh_now(view)

      render_click(view, "browser_open_definition", %{"class" => "Counter"})
      eval_task = submit_definition(view)
      assert render_click(view, "tab_select", %{"id" => tab}) =~ "increment =&gt; 2"

      assert finish_compile(view, eval_task) =~ "Compiled Counter"
      push_class_loaded(view, :Counter)
      assert await_source_refresh(view) =~ "Compiled Counter"
    end

    test "a failed compile leaves nothing behind for the next save", %{conn: conn} do
      {view, eval_task} = save_definition(conn)
      push_class_loaded(view, :Counter)
      await_source_refresh(view)
      send(eval_task, {:finish, {:error, :compile_failed, "", []}})
      refute render_async(view, 5_000) =~ "Compiled Counter"

      eval_task = submit_definition(view)
      assert finish_compile(view, eval_task) =~ "Compiled Counter"
      push_class_loaded(view, :Counter)
      assert await_source_refresh(view) =~ "Compiled Counter"
    end
  end

  # Open Counter's definition tab and save it. The compile runs until the test
  # finishes `eval_task`.
  defp save_definition(conn) do
    view = mount_cockpit(conn)
    render_click(view, "browser_open_definition", %{"class" => "Counter"})
    {view, submit_definition(view)}
  end

  defp submit_definition(view) do
    render_hook(view, "save_method", %{
      "tab" => "def:Counter",
      "class" => "Counter",
      "selector" => "",
      "source" => "Actor subclass: Counter\n  state: value = 1"
    })

    assert_receive {:eval_started, eval_task}, 1_000
    eval_task
  end

  defp finish_compile(view, eval_task) do
    send(eval_task, {:finish, {:ok, :Counter, "", []}})
    render_async(view, 5_000)
  end

  # The push the workspace sends when `class` was loaded. The view schedules a refresh.
  defp push_class_loaded(view, class) do
    :erlang.trace(view.pid, true, [:receive, {:tracer, self()}])

    send(
      view.pid,
      {:beamtalk_announcement, make_ref(), :ClassLoaded, :handler, %{className: class}}
    )
  end

  # The page after the scheduled refresh: `render/1` queues behind it.
  defp await_source_refresh(view) do
    pid = view.pid
    assert_receive {:trace, ^pid, :receive, :do_source_refresh}, 5_000
    :erlang.trace(pid, false, [:receive])
    render(view)
  end

  defp refresh_now(view) do
    send(view.pid, :do_source_refresh)
    render(view)
  end
end
