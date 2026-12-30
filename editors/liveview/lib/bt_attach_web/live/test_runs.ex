# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.TestRuns do
  @moduledoc """
  Runs the project's tests in the workspace, and stops them (BT-2557). A run can take
  minutes, so it is a task of the page (`:test_op`), as is finding the tests (`:test_discover`);
  the page passes their answers to `handle_async/3`, and `handle_info/2` what a stop that failed
  says. Only the last run counts: an earlier one is stopped before the next is sent.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3]
  import Phoenix.LiveView, only: [start_async: 3, cancel_async: 3]

  require Logger

  alias BtAttach.Facade
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.RequestContext

  # BT-5827: shown when a run is held back because an earlier one could not be
  # confirmed stopped.
  @unstopped_error "The previous test run could not be stopped: the workspace did not " <>
                     "answer, so it may still be running. Run again to retry."

  @doc false
  # A cancel task gave up on `runs` (BT-5827); see `cancel_runs/4`.
  def handle_info({:test_runs_unstopped, runs}, socket) when is_list(runs),
    do: {:noreply, note_unstopped(socket, runs)}

  # BT-2599: the off-socket test-catalogue discovery (`discover_test_classes/1` →
  # `list_tests`, `:read`) completed. We fold the raw dispatch outcome onto the
  # socket through the pure `apply_test_classes/3` helper — the same path the
  # load-tests re-discovery uses — so the async and sync callers agree. The
  # `keep_error?` flag (set by the partial-load re-discovery) rides a transient
  # assign so a *successful* re-discovery doesn't clear a partial-load banner.
  def handle_async(:test_discover, {:ok, result}, socket) do
    keep_error? = socket.assigns[:tests_discover_keep_error] || false

    {:noreply,
     socket
     |> apply_test_classes(result, keep_error?)
     |> assign(:tests_discover_keep_error, false)}
  end

  # A newer discovery (rapid double-refresh / open-then-refresh) `cancel_async`-ed
  # this one — a no-op, mirroring the `:git_load` / `:test_op` cancellation. The
  # replacement task already reset `test_classes` to the nil sentinel, so the
  # pane stays in its "discovering" state until that newer result lands.
  def handle_async(:test_discover, {:exit, :cancelled}, socket), do: {:noreply, socket}

  # The discovery task crashed/exited. Degrade to a `tests_error` rather than
  # taking down the socket (matching the `:git_load` / `:test_op` crash handlers).
  # Leave `test_classes` at the nil sentinel so the pane shows only the error —
  # not the misleading "No TestCase subclasses" empty-state — and retries on the
  # next open/refresh.
  #
  # BT-3358: an uncancelled tab-open discovery can crash after a `:test_op`
  # result already set `tests_error` — same clobber risk `apply_test_classes/3`
  # guards against, so this must not overwrite a `:run_load`-owned error either.
  def handle_async(:test_discover, {:exit, reason}, socket) do
    Logger.error("test discovery crashed: #{inspect(reason)}", domain: [:beamtalk, :liveview])

    socket = assign(socket, test_classes: nil, tests_discover_keep_error: false)

    if socket.assigns[:tests_error_owner] == :run_load do
      {:noreply, socket}
    else
      {:noreply,
       assign(socket,
         tests_error: "Couldn't discover tests — the discovery failed unexpectedly.",
         tests_error_owner: :discover
       )}
    end
  end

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
       tests_error: @unstopped_error,
       tests_error_owner: :run_load
     )}
  end

  def handle_async(:test_op, {:ok, {:run, dispatch_result}}, socket) do
    {:noreply,
     socket
     |> apply_test_result(dispatch_result)
     |> assign(tests_running: false, test_op_run: nil)}
  end

  # A newer run/load `cancel_async`-ed this one. Safe as a no-op only because
  # every `cancel_async(:test_op, …)` is immediately followed by a paired
  # `start_async(:test_op, …)` (in `start/2`) that has
  # already set `tests_running: true` — so the replacement task owns the running
  # state. A future standalone `cancel_async(:test_op, …)` (e.g. a Cancel button)
  # would need to reset `tests_running` itself. Mirrors the `:git_load` no-op.
  def handle_async(:test_op, {:exit, :cancelled}, socket), do: {:noreply, socket}

  def handle_async(:test_op, {:exit, reason}, socket) do
    Logger.error("test run/load crashed: #{inspect(reason)}", domain: [:beamtalk, :liveview])

    # Clear any prior run's results so a stale pass/fail table can't sit beside
    # the crash banner (a torn read) — matching the `:git_load` crash handler and
    # the `apply_test_result/2` dispatch-error path.
    {:noreply,
     assign(socket,
       tests_running: false,
       test_op_run: nil,
       test_results: nil,
       tests_error: "The test run failed unexpectedly.",
       tests_error_owner: :run_load
     )}
  end

  # ── Test-runner pane data source (BT-2557) ──────────────────────────────────

  # Discover the live image's TestCase subclasses + selectors (`list_tests`,
  # `:read`). Although `:read` reflection is usually fast, it is still a blocking
  # workspace RPC: against a slow/unresponsive node the ~5s timeout would stall
  # the LiveView process (first Tests-tab open / every manual Refresh). So it
  # runs off-socket in a `:test_discover` `start_async` task, mirroring the test
  # run/load `:test_op` (BT-2597) and the git panel's `:git_load` (BT-2590). A
  # rapid double-refresh / open-then-refresh `cancel_async`-es the prior probe so
  # only the latest result wins; the result lands in
  # `handle_async(:test_discover, …)`. The `test_classes` nil sentinel is
  # preserved meanwhile so the pane shows its "discovering" state rather than the
  # misleading "No TestCase subclasses" empty-state.
  # `keep_error?` is set by the load-tests re-discovery path: a partial load has
  # already populated `tests_error` with its compile-error summary, and a
  # *successful* discovery must NOT clear it (it would swallow the partial-load
  # banner). The flag rides a transient assign that `handle_async/3` consumes.
  # Public: `BtAttachWeb.Live.Dock`'s `ensure_test_classes/1` (BT-3295, the
  # `dock_tab`/`:test` meta-command lazy-load) calls it directly.
  def discover_test_classes(socket, keep_error? \\ false) do
    ctx = RequestContext.build(socket)

    socket
    |> assign(:tests_discover_keep_error, keep_error?)
    |> cancel_async(:test_discover, :cancelled)
    |> start_async(:test_discover, fn ->
      # Off the LiveView process — capture only `ctx`, never `socket`.
      Facade.dispatch(:list_tests, %{}, ctx)
    end)
  end

  # Apply a completed `list_tests` dispatch to the socket. Pure (no dispatch);
  # shared by `handle_async(:test_discover, …)` so the async path and the
  # load-tests re-discovery agree (mirrors `apply_test_result/2` and
  # `apply_git_status/2`). A dispatch failure / RBAC denial renders a
  # `tests_error` rather than crashing the pane, mirroring `apply_changes/2`.
  #
  # On success we normally clear `tests_error` (a stale failure heals), but when
  # `keep_error?` is true (a partial load is showing its compile-error summary)
  # we leave `tests_error` intact so the banner survives the re-discovery.
  #
  # BT-3358: `run_tests`/`load_tests` never cancel an already-in-flight
  # tab-open `:test_discover` task (there is no reason to — discovery isn't
  # itself owner-gated and a `run_tests` doesn't need fresher classes), so
  # that stale discovery's `handle_async` can land *after* a `:test_op`
  # result already set `tests_error`. `tests_error_owner` names whoever wrote
  # the CURRENT `tests_error`: only touch it here when it isn't `:run_load` —
  # a discovery result (success or failure, below) must never overwrite a
  # fresher run/load error, whichever order the two async tasks finish in.
  defp apply_test_classes(socket, {:ok, classes}, keep_error?) when is_list(classes) do
    socket = assign(socket, :test_classes, classes)

    cond do
      socket.assigns[:tests_error_owner] == :run_load -> socket
      keep_error? -> socket
      true -> assign(socket, tests_error: nil, tests_error_owner: nil)
    end
  end

  defp apply_test_classes(socket, {:error, reason}, _keep_error?) do
    # Leave the catalogue as the nil sentinel (not []) so the pane shows only
    # the error — not the misleading "No TestCase subclasses" empty-state —
    # and so re-opening the tab retries discovery (a transient failure heals).
    if socket.assigns[:tests_error_owner] == :run_load do
      assign(socket, :test_classes, nil)
    else
      assign(socket,
        test_classes: nil,
        tests_error: FacadeError.render(reason),
        tests_error_owner: :discover
      )
    end
  end

  defp apply_test_classes(socket, _other, _keep_error?) do
    if socket.assigns[:tests_error_owner] == :run_load do
      assign(socket, :test_classes, nil)
    else
      assign(socket,
        test_classes: nil,
        tests_error: FacadeError.render(:unexpected_test_result),
        tests_error_owner: :discover
      )
    end
  end

  # Run all tests (`class` = nil) or a single class (`run_tests`, `:change`).
  #
  # BT-2597: the run compiles + evaluates user code on the workspace node, which
  # can take seconds for a large suite — so it runs off-socket in a `:test_op`
  # `start_async` task (mirroring the git panel's `:git_load`, BT-2590) rather
  # than blocking the LiveView process. A rapid second action `cancel_async`-es
  # the in-flight op so only the latest result wins. The result lands in
  # `handle_async(:test_op, …)`; `tests_running` disables the controls meanwhile.
  @doc "Run the tests of `class`, or all with nil. An earlier run is stopped first."
  def run(socket, class) do
    ctx = RequestContext.build(socket)

    start(socket, fn run ->
      # Off the LiveView process — capture only `ctx`, never `socket`.
      {:run, Facade.dispatch(:run_tests, %{class: class, run: run}, ctx)}
    end)
  end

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
      tests_error_owner: nil,
      tests_warning: nil,
      test_op_run: run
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
    |> assign(tests_running: false, test_op_run: nil)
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
  def stop(%{assigns: %{tests_running: true}} = socket) do
    socket
    |> cancel_previous_run()
    |> cancel_async(:test_op, :cancelled)
    |> assign(
      tests_running: false,
      test_op_run: nil,
      test_results: nil,
      tests_error: "Test run stopped.",
      tests_error_owner: :run_load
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

  # Apply a completed `run_tests` dispatch to the socket. Pure (no dispatch);
  # shared by `handle_async/3` so the async path and any future sync caller agree
  # (mirrors `apply_git_status/2`). An error (incl. a non-Owner RBAC denial)
  # surfaces as `tests_error` and clears any stale results.
  defp apply_test_result(socket, {:ok, result}) when is_map(result),
    do: assign(socket, test_results: result, tests_error: nil, tests_error_owner: nil)

  defp apply_test_result(socket, {:error, reason}),
    do:
      assign(socket,
        test_results: nil,
        tests_error: FacadeError.render(reason),
        tests_error_owner: :run_load
      )

  defp apply_test_result(socket, _other),
    do:
      assign(socket,
        test_results: nil,
        tests_error: FacadeError.render(:unexpected_test_result),
        tests_error_owner: :run_load
      )
end
