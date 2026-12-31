# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.TestRuns do
  @moduledoc """
  Runs the project's tests, and stops them (BT-2557). The workspace has the runs (BT-7497,
  `start-tests`), so one goes on when the page is closed, and the page can follow one that
  another client started.

  A run can take minutes, so the page follows it in a task (`:test_op`). That sends the page
  `{:test_run, tag, run}` for how far it is, where `tag` has to be `test_tag`; the page passes
  the task's answer to `handle_async/3`, and `handle_info/2` what a stop that failed says. One
  run is followed at a time: an earlier one of this page is stopped before the next is sent.
  """

  import Phoenix.Component, only: [assign: 2]
  import Phoenix.LiveView, only: [start_async: 3, cancel_async: 3]

  require Logger

  alias BtAttach.Facade
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.RequestContext

  # BT-5827: shown when a run is held back because an earlier one could not be
  # confirmed stopped.
  @unstopped_error "The previous test run could not be stopped: the workspace did not " <>
                     "answer, so it may still be running. Run again to retry."

  @stopped "Test run stopped."

  @doc false
  # A cancel task gave up on `runs` (BT-5827); see `cancel_runs/4`.
  def handle_info({:test_runs_unstopped, runs}, socket) when is_list(runs),
    do: {:noreply, note_unstopped(socket, runs)}

  # BT-2597: the off-socket test run/load (`start/2`)
  # completed. The task tags its dispatch result `{:run, _}` or `{:load, _}` so
  # the right result-application path runs; either way the op is no longer in
  # flight, so the controls re-enable.
  # BT-5827: the cancel before this run could not confirm an earlier run
  # stopped, so this one was not sent. Say so; the next run or Stop cancels
  # those runs again first.
  def handle_async(:test_op, {:ok, {:unstopped, runs}}, socket) do
    {:noreply,
     socket
     |> note_unstopped(runs)
     |> assign(
       tests_running: false,
       test_op_run: nil,
       test_results: nil,
       tests_error: @unstopped_error
     )}
  end

  def handle_async(:test_op, {:ok, {:run, dispatch_result}}, socket) do
    {:noreply,
     socket
     |> apply_test_result(dispatch_result)
     |> assign(tests_running: false, test_op_run: nil, test_watched: nil)}
  end

  # A newer run/load `cancel_async`-ed this one. Safe as a no-op only because
  # every `cancel_async(:test_op, …)` is immediately followed by a paired
  # `start_async(:test_op, …)` (in `start/2`) that has
  # already set `tests_running: true` — so the replacement task owns the running
  # state. A future standalone `cancel_async(:test_op, …)` (e.g. a Cancel button)
  # would need to reset `tests_running` itself.
  def handle_async(:test_op, {:exit, :cancelled}, socket), do: {:noreply, socket}

  def handle_async(:test_op, {:exit, reason}, socket) do
    Logger.error("test run/load crashed: #{inspect(reason)}", domain: [:beamtalk, :liveview])

    # Clear any prior run's results so a stale pass/fail table can't sit beside
    # the crash banner (a torn read), as in `apply_test_result/2`.
    {:noreply,
     assign(socket,
       tests_running: false,
       test_op_run: nil,
       test_watched: nil,
       test_results: nil,
       tests_error: "The test run failed unexpectedly."
     )}
  end

  # How often the page hears of a run, in milliseconds.
  @tell_ms 500
  # A run of thousands of tests is told less often: each answer has all that ended.
  @tests_a_ms 4

  @doc """
  Run the tests of the classes `of`, or all with nil, in the `program` `"own"` or `"running"`. An
  earlier run of this page is stopped first.
  """
  def run(socket, of, program) do
    ctx = RequestContext.build(socket)
    page = self()

    start(socket, fn run ->
      # Off the LiveView process — capture only `ctx`, never `socket`.
      params = %{run: run, of: of, program: program}

      {:run,
       with({:ok, kept} <- Facade.dispatch(:start_tests, params, ctx)) do
         to_its_end(kept, run, page, ctx)
       end}
    end)
  end

  @doc "Follow a run of `test_runs`, which another client has started."
  def follow(socket, %{"number" => number, "run" => run}) do
    ctx = RequestContext.build(socket)
    page = self()
    tag = new_run_id()

    socket
    |> assign(tests_running: true, tests_error: nil, test_tag: tag, test_watched: run)
    |> start_async(:test_op, fn ->
      {:run,
       with({:ok, kept} <- Facade.dispatch(:test_run, %{number: number, wait: 0}, ctx)) do
         to_its_end(kept, tag, page, ctx)
       end}
    end)
  end

  defp to_its_end(%{"state" => "running", "number" => number} = kept, tag, page, ctx) do
    send(page, {:test_run, tag, kept})
    wait = max(@tell_ms, div(kept["total"], @tests_a_ms))

    with {:ok, kept} <- Facade.dispatch(:test_run, %{number: number, wait: wait}, ctx),
         do: to_its_end(kept, tag, page, ctx)
  end

  defp to_its_end(kept, _tag, _page, _ctx), do: {:ok, kept}

  @doc "How far the run is. It can be under the name of another client, which a stop then needs."
  def told(socket, %{"run" => run}), do: assign(socket, test_watched: run)

  # Start a run/load in the `:test_op` task under a fresh run id, which the
  # op carries to the workspace so `stop/1` can stop it by name
  # (BT-5728). A run still going is stopped first: only the latest one runs.
  def start(socket, op) do
    run = new_run_id()
    # A run still going is stopped first. The cancel is started here, in its
    # own supervised task that this process does not link to, so a later
    # replace or Stop that kills the new run's task cannot lose it. Each cancel
    # task ends only after the one before it (`test_cancel`), so waiting for
    # the latest waits for them all: the new run's task waits for it before
    # sending, so every earlier run, however many replaces back, has been
    # stopped by then. A cancel ends only once the workspace has answered it
    # (BT-5827: one that timed out is sent again). Nothing here blocks the
    # socket.
    socket = cancel_previous_run(socket)
    cancel = socket.assigns[:test_cancel]

    socket
    |> assign(
      tests_running: true,
      tests_error: nil,
      test_op_run: run,
      test_tag: run,
      test_watched: nil
    )
    |> cancel_async(:test_op, :cancelled)
    |> start_async(:test_op, fn -> run_op(op, run, cancel) end)
  end

  # Start the cancel of the run still going, if any, and of every run an
  # earlier cancel could not confirm stopped (`test_unstopped`), and keep its
  # task pid in `test_cancel`. The task runs under `BtAttach.TaskSupervisor`
  # (BT-5826).
  defp cancel_previous_run(socket) do
    runs = Enum.uniq(List.wrap(socket.assigns[:test_op_run]) ++ unstopped(socket))

    case runs do
      [] ->
        socket

      _ ->
        ctx = RequestContext.build(socket)
        pending = socket.assigns[:test_cancel]
        owner = self()

        {:ok, pid} =
          Task.Supervisor.start_child(BtAttach.TaskSupervisor, fn ->
            cancel_runs(runs, ctx, pending, owner)
          end)

        assign(socket, test_cancel: pid, test_unstopped: [])
    end
  end

  defp unstopped(socket), do: socket.assigns[:test_unstopped] || []

  @doc false
  # The session is being bound again (Reconnect, BT-5827): stop the run still
  # going, as a new run would, and drop its task. `test_cancel` and
  # `test_unstopped` are kept, so the first run after the re-bind still waits
  # for every cancel before it.
  def stop_for_rebind(socket) do
    socket
    |> cancel_previous_run()
    |> cancel_async(:test_op, :cancelled)
    |> assign(tests_running: false, test_op_run: nil, test_watched: nil)
  end

  @doc false
  # A cancel task gave up on `runs`: the workspace never answered, so they may
  # still be running (BT-5827). The next run or Stop cancels them again
  # before anything else is sent.
  def note_unstopped(socket, runs) do
    assign(socket, test_unstopped: Enum.uniq(unstopped(socket) ++ runs))
  end

  @doc false
  # The body of a `:test_op` task: wait for the previous run's cancel task
  # (`cancel`, or nil) to finish, then send the new run. If that cancel could
  # not confirm every earlier run stopped, the new run is not sent: the task
  # answers `{:unstopped, runs}` instead. Public only so a test can check the
  # order.
  def run_op(op, run, cancel) do
    case await_cancel(cancel) do
      [] -> op.(run)
      runs -> {:unstopped, runs}
    end
  end

  # Wait for the cancel task `pid` (or nil) to end; answer the runs it could
  # not confirm stopped.
  defp await_cancel(pid) when is_pid(pid), do: await_cancel(pid, Process.monitor(pid))
  defp await_cancel(nil), do: []

  defp await_cancel(pid, ref) do
    receive do
      {:DOWN, ^ref, :process, ^pid, {:shutdown, {:unstopped, runs}}} -> runs
      {:DOWN, ^ref, :process, ^pid, _} -> []
    end
  end

  # Stop: stop the run on the workspace, drop the task, and say so. A no-op
  # when nothing is running.
  @doc "Stop the run, on the workspace too."
  def stop(%{assigns: %{tests_running: true} = assigns} = socket) do
    socket
    # The name that it runs under stops it for all who want it.
    |> assign(test_op_run: assigns[:test_watched] || assigns.test_op_run)
    |> cancel_previous_run()
    |> cancel_async(:test_op, :cancelled)
    |> assign(
      tests_running: false,
      test_op_run: nil,
      test_watched: nil,
      test_results: nil,
      tests_error: @stopped
    )
  end

  def stop(socket), do: socket

  # How long to wait before each resend of a `cancel_tests` the workspace did
  # not answer; the last is repeated for as long as the resends go on.
  @cancel_retry_ms [250, 500, 1_000, 2_000, 5_000]
  # How long a cancel keeps resending while its LiveView is open, before it
  # gives up and reports the run as not confirmed stopped. Configurable
  # (`:test_cancel_give_up_ms`) so a test need not wait a minute.
  @cancel_give_up_ms 60_000
  # Resends once the LiveView that started the cancel has gone: no later run
  # of its waits for it any more.
  @orphan_cancel_attempts 3

  # The body of a cancel task. The run/load is a workspace call that outlives
  # its task: cancelling the task alone would leave it running for up to 10
  # minutes. The `cancel_tests` op stops it on the workspace, or keeps it from
  # starting if the request has not got there yet (BT-5728). It goes off the
  # socket process, since a slow or wedged workspace is when Stop is used and
  # nothing here needs its answer. The task then waits for the cancel before
  # it (`pending`, or nil), so it ends only once every earlier cancel has.
  #
  # A run the workspace never answered for (BT-5827) is not counted as
  # stopped: the task tells the LiveView (`{:test_runs_unstopped, runs}`, so
  # its next run or Stop cancels them again) and ends with
  # `{:shutdown, {:unstopped, runs}}`, so a run waiting for it is not sent
  # (`run_op/3`) and a later cancel carries them on. `pending` is monitored
  # before anything else, so its outcome is not lost if it ends meanwhile.
  defp cancel_runs(runs, ctx, pending, owner) do
    pending_ref = if is_pid(pending), do: Process.monitor(pending)
    own = Enum.reject(runs, &(stop_run(&1, ctx, owner) == :ok))
    earlier = if is_pid(pending), do: await_cancel(pending, pending_ref), else: []

    case Enum.uniq(own ++ earlier) do
      [] ->
        :ok

      unstopped ->
        send(owner, {:test_runs_unstopped, unstopped})
        exit({:shutdown, {:unstopped, unstopped}})
    end
  end

  # Send `cancel_tests` for `run` until the workspace answers it: `:ok`, or
  # `:unstopped` if it never did. An unreachable workspace (a timeout above
  # all: the request may still be queued there, so the run may still start)
  # does not count as an answer (BT-5827), and neither does a workspace that
  # could not record the stop (`stop_not_recorded`, BT-5830: the run may not
  # have registered yet, so it may still start): the op is sent again after a
  # pause, for up to `give_up_ms/0` while the LiveView is open and
  # `@orphan_cancel_attempts` times once it has gone. Any other error is a
  # definite answer (an RBAC denial, say) that resending cannot change. A
  # failure is logged, never raised.
  defp stop_run(run, ctx, owner) do
    deadline = System.monotonic_time(:millisecond) + give_up_ms()
    stop_run(run, ctx, owner, deadline, @cancel_retry_ms, @orphan_cancel_attempts)
  end

  defp stop_run(run, ctx, owner, deadline, [delay | rest] = delays, orphan_left) do
    with {:error, reason} <- send_cancel(run, ctx) do
      orphan_left = if Process.alive?(owner), do: orphan_left, else: orphan_left - 1
      now = System.monotonic_time(:millisecond)

      cond do
        not resend?(reason) ->
          log_cancel_failure(run, reason)
          :ok

        orphan_left > 0 and now + delay < deadline ->
          Logger.warning(
            "stopping test run #{run} got no answer (#{inspect(reason)}); sending it again",
            domain: [:beamtalk, :liveview]
          )

          Process.sleep(delay)
          next = if rest == [], do: delays, else: rest
          stop_run(run, ctx, owner, deadline, next, orphan_left)

        true ->
          log_cancel_failure(run, reason)
          :unstopped
      end
    else
      _ -> :ok
    end
  end

  # Whether a `cancel_tests` error is no answer, so the op is sent again: no
  # reply from the workspace, or a stop it could not record (a
  # `#beamtalk_error{}` of kind `stop_not_recorded`, BT-5830).
  defp resend?({:unreachable, _}), do: true
  defp resend?({:beamtalk_error, :stop_not_recorded, _, _, _, _, _}), do: true
  defp resend?(_), do: false

  # The op itself; a raise (a broken client) is a definite answer too.
  defp send_cancel(run, ctx) do
    Facade.dispatch(:cancel_tests, %{run: run}, ctx)
  rescue
    e -> {:error, {:raised, e}}
  end

  defp give_up_ms,
    do: Application.get_env(:bt_attach, :test_cancel_give_up_ms, @cancel_give_up_ms)

  defp log_cancel_failure(run, reason) do
    Logger.warning("stopping test run #{run} failed: #{inspect(reason)}",
      domain: [:beamtalk, :liveview]
    )
  end

  @doc "An id that a run or a load can be stopped by."
  def new_run_id, do: 18 |> :crypto.strong_rand_bytes() |> Base.url_encode64(padding: false)

  # Apply the end of a run to the socket. Pure (no dispatch).
  # An error (incl. a non-Owner RBAC denial) surfaces as `tests_error` and clears any
  # stale results. A run that was stopped, or broke, has what it found until then.
  defp apply_test_result(socket, {:ok, %{"state" => "stopped"} = result}),
    do: assign(socket, test_results: result, tests_error: @stopped)

  defp apply_test_result(socket, {:ok, %{"state" => "failed"} = result}),
    do: assign(socket, test_results: result, tests_error: result["error"])

  defp apply_test_result(socket, {:ok, result}) when is_map(result),
    do: assign(socket, test_results: result, tests_error: nil)

  defp apply_test_result(socket, {:error, reason}),
    do:
      assign(socket,
        test_results: nil,
        tests_error: FacadeError.render(reason)
      )

  defp apply_test_result(socket, _other),
    do:
      assign(socket,
        test_results: nil,
        tests_error: FacadeError.render(:unexpected_test_result)
      )
end
