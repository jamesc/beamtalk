# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.TestRunsTest do
  @moduledoc """
  Finding, running and stopping tests, without a page: a socket made by hand, whose tasks
  do not run, is given their answers (BT-2597, BT-2599, BT-5728, BT-5827).
  """
  use ExUnit.Case, async: false

  alias BtAttach.Facade
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.TestRuns
  alias BtAttachWeb.StubWorkspaceClient

  setup do
    Application.put_env(:bt_attach, :workspace_client, StubWorkspaceClient)
    {:ok, _} = StubWorkspaceClient.start_state()

    on_exit(fn ->
      Application.delete_env(:bt_attach, :workspace_client)
      StubWorkspaceClient.stop_state(2_000)
    end)

    :ok
  end

  # Not connected, so `start_async` and `cancel_async` do nothing.
  defp base_socket(overrides \\ %{}) do
    assigns =
      Map.merge(
        %{
          __changed__: %{},
          current_user: nil,
          role: :owner,
          session_id: "sess-1",
          session_pid: self(),
          test_classes: nil,
          test_results: nil,
          tests_error: nil,
          tests_error_owner: nil,
          tests_running: false,
          tests_discover_keep_error: false
        },
        overrides
      )

    %Phoenix.LiveView.Socket{
      assigns: assigns,
      private: %{live_temp: %{}, lifecycle: %Phoenix.LiveView.Lifecycle{}}
    }
  end

  describe "handle_async(:test_discover, …) — test discovery failure handling (BT-2599)" do
    test "a successful discovery clears any stale error and stores the catalogue" do
      classes = [%{"class" => "FooTest", "selectors" => ["testOne"]}]
      socket = base_socket(%{tests_error: "stale error"})

      {:noreply, socket} = TestRuns.handle_async(:test_discover, {:ok, {:ok, classes}}, socket)

      assert socket.assigns.test_classes == classes
      assert socket.assigns.tests_error == nil
    end

    test "a dispatch error degrades to tests_error and keeps the nil sentinel (not [])" do
      socket = base_socket(%{test_classes: [%{"class" => "Stale"}]})

      {:noreply, socket} =
        TestRuns.handle_async(:test_discover, {:ok, {:error, :workspace_unreachable}}, socket)

      assert socket.assigns.test_classes == nil
      assert socket.assigns.tests_error != nil
    end

    test "an unexpected reply shape degrades rather than crashing" do
      socket = base_socket()

      {:noreply, socket} = TestRuns.handle_async(:test_discover, {:ok, :bogus}, socket)

      assert socket.assigns.test_classes == nil
      assert socket.assigns.tests_error =~ "unexpected_test_result"
    end

    test "a successful re-discovery honours keep_error?: true (partial-load banner survives)" do
      socket =
        base_socket(%{
          tests_error: "2 test file(s) failed to load: boom",
          tests_discover_keep_error: true
        })

      {:noreply, socket} =
        TestRuns.handle_async(:test_discover, {:ok, {:ok, []}}, socket)

      assert socket.assigns.tests_error == "2 test file(s) failed to load: boom"
      # The transient flag is always cleared after the fold, win or lose.
      assert socket.assigns.tests_discover_keep_error == false
    end

    test "a cancelled discovery (rapid double-refresh) is a no-op" do
      socket = base_socket(%{test_classes: nil})

      assert {:noreply, ^socket} =
               TestRuns.handle_async(:test_discover, {:exit, :cancelled}, socket)
    end

    test "the simulated list_tests crash actually raises through the same dispatch discover_test_classes/1 makes, and the resulting {:exit, …} degrades gracefully" do
      # `StubWorkspaceClient.set_list_tests_raise/1` is the crash path
      # `discover_test_classes/1`'s off-socket `fn -> Facade.dispatch(:list_tests,
      # …) end` would hit inside its `:test_discover` `start_async` task. A
      # disconnected socket's `start_async` never actually invokes that
      # function (`Phoenix.LiveView.Async.run_async_task/5` no-ops when
      # `connected?/1` is false), so exercising the raise itself — rather
      # than only asserting the downstream `{:exit, …}` fold on a
      # hand-constructed reason — means calling the SAME dispatch
      # `discover_test_classes/1` builds directly. This is the direct-unit-test
      # half of the coverage; `BtAttachWeb.WorkspaceTestsPaneTest`'s
      # full-LiveView "a discovery crash degrades to tests_error" test
      # exercises the real off-socket Task/handle_async round trip end-to-end.
      StubWorkspaceClient.set_list_tests_raise(true)
      socket = base_socket()
      ctx = RequestContext.build(socket)

      assert_raise RuntimeError, "simulated list_tests crash", fn ->
        Facade.dispatch(:list_tests, %{}, ctx)
      end

      # The crash caught by `Phoenix.LiveView.Async`'s task wrapper reaches
      # `handle_async(:test_discover, {:exit, reason}, socket)` as some
      # `reason` term (the exact shape isn't this module's concern — see
      # `Phoenix.LiveView.Async.to_exit/3` — only that ANY reason degrades
      # to a `tests_error` rather than propagating).
      {:noreply, socket} =
        TestRuns.handle_async(:test_discover, {:exit, %RuntimeError{message: "boom"}}, socket)

      assert socket.assigns.test_classes == nil
      assert socket.assigns.tests_error =~ "discovery failed unexpectedly"
      assert socket.assigns.tests_discover_keep_error == false
    end
  end

  describe "handle_async(:test_op, …) — class-scoped vs full test runs (BT-2597)" do
    test "a successful full run (class: nil) stores the results and clears tests_running" do
      socket = base_socket(%{tests_running: true})
      result = %{"passed" => 2, "failed" => 0, "total" => 2, "tests" => []}

      {:noreply, socket} =
        TestRuns.handle_async(:test_op, {:ok, {:run, {:ok, result}}}, socket)

      assert socket.assigns.test_results == result
      assert socket.assigns.tests_running == false
      assert socket.assigns.tests_error == nil
    end

    test "a successful class-scoped run stores the results the same way as a full run" do
      socket = base_socket(%{tests_running: true})
      result = %{"passed" => 1, "failed" => 0, "total" => 1, "tests" => []}

      {:noreply, socket} =
        TestRuns.handle_async(:test_op, {:ok, {:run, {:ok, result}}}, socket)

      assert socket.assigns.test_results == result
      assert socket.assigns.tests_running == false
    end

    test "a run dispatch error surfaces as tests_error and clears stale results" do
      socket = base_socket(%{tests_running: true, test_results: %{"passed" => 9}})

      {:noreply, socket} =
        TestRuns.handle_async(:test_op, {:ok, {:run, {:error, :unauthorized}}}, socket)

      assert socket.assigns.test_results == nil
      assert socket.assigns.tests_running == false
      assert socket.assigns.tests_error != nil
    end

    test "a cancelled run/load (rapid double-action) is a no-op" do
      socket = base_socket(%{tests_running: true})

      assert {:noreply, ^socket} = TestRuns.handle_async(:test_op, {:exit, :cancelled}, socket)
    end

    test "a crashed run/load degrades to tests_error and clears stale results" do
      socket = base_socket(%{tests_running: true, test_results: %{"passed" => 1}})

      {:noreply, socket} = TestRuns.handle_async(:test_op, {:exit, :boom}, socket)

      assert socket.assigns.tests_running == false
      assert socket.assigns.test_results == nil
      assert socket.assigns.tests_error == "The test run failed unexpectedly."
    end
  end

  # Reports each `cancel_tests` to the test process: Stop sends it off the
  # socket process, so a test waits for it with `assert_receive`.
  defmodule CancelNotifyClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def cancel_tests(run) do
      send(Application.fetch_env!(:bt_attach, :test_runs_test_pid), {:cancel_tests, run})
      {:ok, 1}
    end
  end

  # Reports each `cancel_tests` with the task sending it, then holds it until
  # the test sends that task `:go`.
  defmodule BlockingCancelClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def cancel_tests(run) do
      send(
        Application.fetch_env!(:bt_attach, :test_runs_test_pid),
        {:cancel_tests, run, self()}
      )

      receive do
        :go -> {:ok, 1}
      after
        5_000 -> {:ok, 0}
      end
    end
  end

  # Reports each `cancel_tests` with the task sending it, then answers what the
  # test sends that task as `{:answer, reply}`.
  defmodule AnsweredCancelClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def cancel_tests(run) do
      send(
        Application.fetch_env!(:bt_attach, :test_runs_test_pid),
        {:cancel_tests, run, self()}
      )

      receive do
        {:answer, reply} -> reply
      after
        5_000 -> {:ok, 0}
      end
    end
  end

  # BT-5728: Stop is the `cancel_tests` op naming this socket's run, never a
  # signal to a workspace process.
  describe "Stop (BT-5728)" do
    setup do
      Application.put_env(:bt_attach, :workspace_client, CancelNotifyClient)
      Application.put_env(:bt_attach, :test_runs_test_pid, self())
      on_exit(fn -> Application.delete_env(:bt_attach, :test_runs_test_pid) end)
      :ok
    end

    test "a stop sends cancel_tests for the running run and frees the controls" do
      socket = base_socket(%{tests_running: true, test_op_run: "run-1"})

      socket = TestRuns.stop(socket)

      assert_receive {:cancel_tests, "run-1"}, 1_000
      refute socket.assigns.tests_running
      assert socket.assigns.test_op_run == nil
      assert socket.assigns.tests_error == "Test run stopped."
    end

    test "a new run waits for the previous run's cancel before it is sent" do
      me = self()

      cancel =
        spawn(fn ->
          receive do
            :go -> send(me, :cancelled)
          end
        end)

      runner =
        spawn(fn -> TestRuns.run_op(fn run -> send(me, {:sent, run}) end, "run-2", cancel) end)

      # Not sent while the cancel is still going.
      refute_receive {:sent, _}, 100
      send(cancel, :go)
      assert_receive :cancelled, 1_000
      assert_receive {:sent, "run-2"}, 1_000
      refute Process.alive?(runner)
    end

    test "a first run sends at once" do
      me = self()
      TestRuns.run_op(fn run -> send(me, {:sent, run}) end, "run-1", nil)
      assert_receive {:sent, "run-1"}, 1_000
    end

    test "a stop with nothing running sends nothing" do
      socket = TestRuns.stop(base_socket())

      refute_receive {:cancel_tests, _}, 100
      assert socket.assigns.tests_error == nil
    end

    # A -> B -> C: C waits for the latest cancel (B's), so that one must not
    # end before A's has, or A could still be running when C is sent.
    test "each cancel ends only after the one before it, so a new run waits for all" do
      Application.put_env(:bt_attach, :workspace_client, BlockingCancelClient)
      socket = base_socket(%{tests_running: true, test_op_run: "run-1"})

      socket = TestRuns.run(socket, nil)
      assert_receive {:cancel_tests, "run-1", first}, 1_000
      run_2 = socket.assigns.test_op_run

      socket = TestRuns.run(socket, nil)
      assert_receive {:cancel_tests, ^run_2, second}, 1_000
      assert socket.assigns.test_cancel == second

      # Stop chains on the same way, while the first two are still held.
      run_3 = socket.assigns.test_op_run
      socket = TestRuns.stop(socket)
      assert_receive {:cancel_tests, ^run_3, third}, 1_000
      assert socket.assigns.test_cancel == third

      # Answered out of order, each still ends only after the one before it.
      second_ref = Process.monitor(second)
      third_ref = Process.monitor(third)
      send(third, :go)
      send(second, :go)
      refute_receive {:DOWN, ^third_ref, _, _, _}, 100
      refute_receive {:DOWN, ^second_ref, _, _, _}, 0

      send(first, :go)
      assert_receive {:DOWN, ^second_ref, _, _, _}, 1_000
      assert_receive {:DOWN, ^third_ref, _, _, _}, 1_000
    end

    test "a new run stops the one still going, even if its own task never runs" do
      socket = base_socket(%{tests_running: true, test_op_run: "run-1"})

      socket = TestRuns.run(socket, nil)

      # The cancel is started by the LiveView process, not the new run's task
      # (which a later replace or Stop could kill first, and which never runs
      # on this unconnected test socket), so it is sent regardless.
      assert_receive {:cancel_tests, "run-1"}, 1_000

      assert socket.assigns.tests_running
      assert is_binary(socket.assigns.test_op_run)
      refute socket.assigns.test_op_run == "run-1"
    end
  end

  # BT-5827 / BT-5826: a cancel ends only once the workspace has answered it,
  # and it runs under the app's Task.Supervisor.
  describe "cancel tasks (BT-5826, BT-5827)" do
    setup do
      Application.put_env(:bt_attach, :workspace_client, AnsweredCancelClient)
      Application.put_env(:bt_attach, :test_runs_test_pid, self())
      on_exit(fn -> Application.delete_env(:bt_attach, :test_runs_test_pid) end)
      :ok
    end

    @timeout {:error, {:unreachable, :timeout}}

    # `task` is waiting on its `cancel_tests` for `run`: answer that one, and
    # every resend, with a timeout until the task ends.
    defp answer_timeouts(task, run) do
      ref = Process.monitor(task)
      send(task, {:answer, @timeout})
      await_resends(task, run, ref)
    end

    defp await_resends(task, run, ref) do
      receive do
        {:cancel_tests, ^run, ^task} ->
          send(task, {:answer, @timeout})
          await_resends(task, run, ref)

        {:DOWN, ^ref, _, _, _} ->
          :ok
      after
        6_000 -> flunk("the cancel neither resent nor ended")
      end
    end

    test "a cancel that timed out is sent again, and the next run waits for its answer" do
      socket = base_socket(%{tests_running: true, test_op_run: "run-1"})
      socket = TestRuns.run(socket, nil)
      assert_receive {:cancel_tests, "run-1", task}, 1_000
      assert socket.assigns.test_cancel == task

      me = self()
      spawn(fn -> TestRuns.run_op(fn run -> send(me, {:sent, run}) end, "run-2", task) end)

      # The workspace did not answer in time: the run may still start there,
      # so the cancel is sent again rather than counted as done.
      send(task, {:answer, @timeout})
      assert_receive {:cancel_tests, "run-1", ^task}, 2_000
      refute_received {:sent, _}

      send(task, {:answer, {:ok, 1}})
      assert_receive {:sent, "run-2"}, 1_000
    end

    # BT-5830: the workspace could not record the stop (too many held), so a
    # run not yet registered may still start: that is no answer either.
    test "a stop the workspace could not record is sent again, and the next run waits" do
      socket = base_socket(%{tests_running: true, test_op_run: "run-1"})
      socket = TestRuns.run(socket, nil)
      assert_receive {:cancel_tests, "run-1", task}, 1_000
      assert socket.assigns.test_cancel == task

      me = self()
      spawn(fn -> TestRuns.run_op(fn run -> send(me, {:sent, run}) end, "run-2", task) end)

      not_recorded =
        {:beamtalk_error, :stop_not_recorded, :TestRunner, :undefined,
         "The test run's stop could not be recorded on this node", :undefined, %{}}

      send(task, {:answer, {:error, not_recorded}})
      assert_receive {:cancel_tests, "run-1", ^task}, 2_000
      refute_received {:sent, _}

      send(task, {:answer, {:ok, 0}})
      assert_receive {:sent, "run-2"}, 1_000
    end

    test "a definite refusal is not sent again" do
      socket = base_socket(%{tests_running: true, test_op_run: "run-1"})
      TestRuns.stop(socket)
      assert_receive {:cancel_tests, "run-1", task}, 1_000
      ref = Process.monitor(task)

      send(task, {:answer, {:error, :unauthorized}})
      assert_receive {:DOWN, ^ref, _, _, :normal}, 1_000
      refute_received {:cancel_tests, _, _}
    end

    test "a cancel task runs under BtAttach.TaskSupervisor" do
      socket = base_socket(%{tests_running: true, test_op_run: "run-1"})
      socket = TestRuns.stop(socket)
      assert_receive {:cancel_tests, "run-1", task}, 1_000

      assert task in Task.Supervisor.children(BtAttach.TaskSupervisor)
      assert socket.assigns.test_cancel == task
      send(task, {:answer, {:ok, 1}})
    end

    test "once the LiveView that started it has gone, an unanswered cancel gives up" do
      me = self()

      owner =
        spawn(fn ->
          socket = base_socket(%{tests_running: true, test_op_run: "run-1"})
          socket = TestRuns.stop(socket)
          send(me, {:cancel, socket.assigns.test_cancel})
        end)

      assert_receive {:cancel, task}, 1_000
      ref = Process.monitor(task)
      owner_ref = Process.monitor(owner)
      assert_receive {:DOWN, ^owner_ref, _, _, _}, 1_000

      for _ <- 1..3 do
        assert_receive {:cancel_tests, "run-1", ^task}, 6_000
        send(task, {:answer, @timeout})
      end

      assert_receive {:DOWN, ^ref, _, _, {:shutdown, {:unstopped, ["run-1"]}}}, 6_000
    end

    # The workspace never answers: the cancel gives up rather than hold every
    # later run for good, and the run waiting for it is not sent. The runs it
    # could not stop are cancelled again before the next run.
    test "a cancel that never gets an answer gives up, and the next run is held back and says why" do
      Application.put_env(:bt_attach, :test_cancel_give_up_ms, 600)
      on_exit(fn -> Application.delete_env(:bt_attach, :test_cancel_give_up_ms) end)

      socket = base_socket(%{tests_running: true, test_op_run: "run-1"})
      socket = TestRuns.run(socket, nil)
      assert_receive {:cancel_tests, "run-1", task}, 1_000

      me = self()

      spawn(fn ->
        send(me, {:op, TestRuns.run_op(fn run -> send(me, {:sent, run}) end, "run-2", task)})
      end)

      answer_timeouts(task, "run-1")

      assert_receive {:op, {:unstopped, ["run-1"]}}, 1_000
      refute_received {:sent, _}
      # This process is the socket's owner here: it is told too.
      assert_receive {:test_runs_unstopped, ["run-1"]}, 1_000

      {:noreply, socket} =
        TestRuns.handle_async(:test_op, {:ok, {:unstopped, ["run-1"]}}, socket)

      refute socket.assigns.tests_running
      assert socket.assigns.tests_error =~ "could not be stopped"
      assert socket.assigns.test_unstopped == ["run-1"]

      # Run again: "run-1" is cancelled again first.
      Application.delete_env(:bt_attach, :test_cancel_give_up_ms)
      socket = TestRuns.run(socket, nil)
      assert_receive {:cancel_tests, "run-1", retry}, 1_000
      assert socket.assigns.test_cancel == retry
      assert socket.assigns.test_unstopped == []
      send(retry, {:answer, {:ok, 1}})
    end

    # Reconnect re-binds the session: the run still going is stopped, and the
    # cancel chain is kept, so the next run waits for every earlier cancel.
    test "stop_for_rebind stops the run in flight and keeps the cancel chain" do
      earlier = spawn(fn -> Process.sleep(:infinity) end)

      socket =
        base_socket(%{tests_running: true, test_op_run: "run-1", test_cancel: earlier})

      socket = TestRuns.stop_for_rebind(socket)
      assert_receive {:cancel_tests, "run-1", task}, 1_000
      send(task, {:answer, {:ok, 1}})

      refute socket.assigns.tests_running
      assert socket.assigns.test_op_run == nil
      assert socket.assigns.test_cancel == task

      # The new cancel still ends only after the earlier one.
      ref = Process.monitor(task)
      refute_receive {:DOWN, ^ref, _, _, _}, 100
      Process.exit(earlier, :kill)
      assert_receive {:DOWN, ^ref, _, _, _}, 1_000
    end
  end
end
