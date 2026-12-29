# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
defmodule BtAttachWeb.StubWorkspaceClient do
  @moduledoc """
  A fully-stubbed workspace client for integration-testing the LiveView mount
  and UI flow without a real workspace node (BT-2554).

  Implements the complete workspace client interface: connection management
  (connect, start_session), facade dispatch ops (eval, save, flush, changes,
  browse, etc.), and pure utility functions (render_term, render_error, etc.).

  State is held in a per-test Agent so that multiple LiveView mounts (eval on
  one, browse on another) share the same simulated workspace.
  """

  defmodule State do
    @moduledoc false
    defstruct defined_classes: MapSet.new(),
              changes: %{},
              # BT-2566: the compiled body per `{class, selector}`, recorded on
              # `save_method/4`. In production `browse_method_source` returns the
              # current *image* body, which after a `>>` compile is the compiled
              # body — so the stub serves this over the hardcoded on-disk body.
              compiled_sources: %{},
              # `{class, selector}` of methods taken out of the image, so a test can
              # remove one that a page shows (`remove_method/2`).
              removed_methods: MapSet.new(),
              fail_method_source: false,
              fail_lists: false,
              shadowed_alias: false,
              more_aliases: [],
              # BT-2655: an in-image class-definition skeleton override per class,
              # recorded so a test can make the image's `browse_class_definition`
              # body diverge from the hardcoded on-disk skeleton (modelling a `>>`
              # header recompile / external edit). `reload_file/1` drops the override
              # for the reverted class so the served body falls back to disk.
              compiled_definitions: %{},
              # BT-2590: the simulated `autoflush` flag (default off) and seeded
              # git panel results, so a test can exercise the post-save refresh
              # gate and the async git load without a real workspace node.
              autoflush: false,
              project: nil,
              project_texts: %{},
              # BT-5204: the opts of the most recent `flush/1`, so a test can
              # assert the scope and confirmation the caller sent.
              last_flush_opts: nil,
              # BT-5825: Processes pane data, seeded by `put_tree/3`/`put_nodes/1`.
              trees: %{},
              tree_truncated: false,
              nodes: [],
              # BT-5791: whether `change_history/0` reports the pending view cut.
              changes_truncated: false,
              # BT-5206: warnings the next `save_method/4` replies with (nil = none).
              save_warnings: nil,
              # What a saved method reads as afterwards (nil = as it was sent).
              saved_source: nil,
              # BT-5206: the summary the next `flush/1` answers (nil = the canned
              # clean one), so a test can drive the conflicts path.
              flush_summary: nil,
              git_status: nil,
              git_log: nil,
              # BT-2597: seeded test-runner pane results so the async run/load
              # path (`start_async(:test_op, …)` → `handle_async`) can be
              # exercised without a real workspace node. `nil` = use the canned
              # default; a test can override to drive error/partial-load paths.
              test_classes: nil,
              run_tests_result: nil,
              load_tests_result: nil,
              # What is in the test files (`put_test_files/2`), and the load of them that
              # belongs to the workspace (`put_test_load/1`).
              test_files: %{"state" => "ready", "classes" => [], "broken" => []},
              test_load: nil,
              test_load_held: false,
              load_project_result: nil,
              application: nil,
              start_application_result: nil,
              # BT-2598: seeded `reload_file` result (nil = derive class from path)
              # so a test can drive the revert reload error path.
              reload_file_result: nil,
              # BT-2598: `{class, selector}` pairs forced to report `disk_differs`
              # WITHOUT a ChangeLog entry — models an image that differs from disk
              # because disk changed under it (an external edit), distinct from an
              # unflushed in-memory edit (which `changes` carries and the revert
              # guard blocks on). A `reload_file` for the class clears them.
              forced_disk_differs: MapSet.new(),
              # BT-2634: seeded workspace bindings (`{name, term}` pairs) so a
              # LiveView test can establish a supervisor binding and drive the full
              # Inspect → children-render → drill-through path against the stub. `[]`
              # = no bindings (the default, matching a fresh session).
              bindings: [],
              # What `keep_run/1` was given (BT-7376), and what the three calls fail with.
              kept_runs: [],
              kept_runs_error: nil,
              # BT-2636: seeded net-vs-disk diff strings per `{class, selector}`,
              # surfaced by `change_history` so the Changes-pane disclosure caret +
              # structured diff render can be driven without a real workspace.
              change_diffs: %{},
              # BT-3195: fully custom ChangeLog rows appended to `change_history`'s
              # derived-from-`changes` list, in insertion order. `save_method/4`
              # keys its `changes` map by `{class, selector}`, so it can't express two
              # rows sharing `{class, selector}` but differing by `kind`/`side`. `seed_change_row/1` seeds one directly instead. `[]` = no extra
              # rows (the default; every other stub test is unaffected).
              extra_changes: [],
              revert_unanswered: false,
              # BT-2619: a one-shot barrier for the async mount-load reads. When a
              # test arms the gate (`arm_mount_gate/0`), the FIRST `browse_classes`
              # call (the mount-load task's first read) blocks until the test calls
              # `release_mount_gate/0` — letting the test deterministically deliver a
              # live push BEFORE the async mount fold runs, the BT-2619 race. The gate
              # disarms itself on first use, so the subsequent push-refresh reads (and
              # the now-released mount reads) never block.
              mount_gate: nil,
              mount_gate_consumed: false,
              # BT-3358: a one-shot barrier for `list_tests` (the `:test_discover`
              # task's read), armed via `arm_discover_gate/0` and released via
              # `release_discover_gate/0` — mirrors `mount_gate` above, scoped to
              # the Tests-pane discovery vs. `:test_op` (`run_tests`/`load_tests`)
              # race instead of the mount-load race.
              discover_gate: nil,
              discover_gate_consumed: false,
              # BT-2661: optional full override for `browse_classes` so a test can
              # drive the origin-filter default against a custom set (e.g. a
              # stdlib-only workspace for the empty-project → "all" fallback). `nil`
              # uses the canned `base ++ defined_classes` rows.
              browse_classes_override: nil,
              # BT-2666: seeded `implementors_of/1` rows per selector so the
              # go-to-definition flow (single/multiple/none) can be driven. `%{}`
              # = no implementors (every selector resolves to an empty list).
              implementors: %{},
              # ADR 0105 Phase 1 (BT-2779): seeded reload-induced findings
              # (already in `BtAttach.Workspace.reload_findings/0`'s
              # normalized shape) so a test can drive the workspace/cockpit
              # UI panel without a real workspace node. `[]` = no findings
              # (the default, matching a fresh session).
              reload_findings: [],
              # BT-3238: seeded `browse_categories/1` responses per class (`%{}` =
              # every class reports `has_dividers: false, categories: []`, the
              # default no-source/no-dividers shape) and a forced next
              # `save_section/3` result (`nil` = report success).
              categories: %{},
              section_save_result: nil,
              # BT-3303: seeded `inspect_value/1` field maps and `pid_stats/1`
              # snapshots for a `{:beamtalk_object, class, _module, pid}` handle,
              # keyed by `to_string(class)` (mirroring the existing
              # `EmptySup`/`DeadSup` supervisor-keyed pattern in `inspect_value/1`
              # above). `%{}` = every class keeps the prior default `{:ok, %{}}` —
              # every existing test that never seeds a class is unaffected. Lets a
              # test give an inspected object real fields (so a window/docked-pane
              # drill has something non-empty to follow) and real pid-stats chips,
              # without inventing a second test double.
              object_fields: %{},
              pid_stats_by_class: %{},
              # ADR 0169: seeded `senders_of/1` rows per selector and the
              # `symbol_index/1` classes, for `/next`'s method page and search.
              senders: %{},
              symbols: [],
              # ADR 0169: the reply of the next `save_method/4`/`eval/2`
              # (nil = the canned success), so a refusal can be driven.
              save_result: nil,
              eval_result: nil,
              calls: []
  end

  @doc "Start the state Agent for a test. Call in setup."
  def start_state do
    Agent.start(fn -> %State{} end, name: __MODULE__.State)
  end

  @doc "Stop the state Agent. Call in on_exit."
  def stop_state(timeout \\ 100) do
    case Agent.stop(__MODULE__.State, :normal, timeout) do
      :ok -> :ok
      {:error, :no_process} -> :ok
      {:error, :timeout} -> raise "StubWorkspaceClient.State timed out shutting down"
    end
  end

  defp get(key), do: Agent.get(__MODULE__.State, &Map.get(&1, key))
  defp put(key, val), do: Agent.update(__MODULE__.State, &Map.put(&1, key, val))
  defp update(key, fun), do: Agent.update(__MODULE__.State, &Map.update!(&1, key, fun))
  defp record(entry), do: update(:calls, &[entry | &1])

  # ── Connection management ────────────────────────────────────────────────

  def connect, do: :ok

  # ADR 0097: the desktop-attach `/readiness` handshake target. A canned
  # "always reachable" report — tests exercising the failure taxonomy
  # (`readiness_controller_test.exs`) use their own small fake clients instead
  # of this shared stub, since they need to drive distinct error reasons.
  def readiness do
    {:ok,
     %{
       runtime_version: "stub",
       protocol_version: "2.0",
       otp_release: "stub",
       erts_version: "stub"
     }}
  end

  def start_session(_session_id, _meta) do
    # A stand-in session pid that STAYS alive until the per-test state Agent
    # goes away (BT-5081). The LiveView now monitors its session pid and shows a
    # "workspace lost" banner (disabling evals) when it dies, so an
    # immediately-exiting stub pid would put every test into that state. With no
    # state Agent running it falls back to a short-lived process.
    case Process.whereis(__MODULE__.State) do
      nil ->
        spawn(fn -> :ok end)

      agent ->
        spawn(fn ->
          ref = Process.monitor(agent)

          receive do
            {:DOWN, ^ref, :process, _pid, _reason} -> :ok
          after
            60_000 -> :ok
          end
        end)
    end
  end

  def session_alive?(_pid), do: true
  def close_session(_pid), do: :ok

  # BT-5199: the Inspector's "Kill actor" and the actor list. `kill` records the
  # call; `actors` answers whatever `put_actors/1` seeded.
  def kill_actor(term), do: record({:kill_actor, term}) && :ok

  def supervision(_term),
    do: get(:supervision) || {:ok, %{name: nil, supervisor: nil, starts_again: false}}

  @doc "Test helper: seed what `supervision/1` answers."
  def set_supervision(result), do: put(:supervision, result)

  def actors do
    record(:actors)
    with nil <- get(:actors_failure), do: {:ok, get(:actors) || []}
  end

  # BT-7386: the actors that ended with an error.
  def crashes do
    with crashes when is_list(crashes) <- get(:crashes) || [], do: {:ok, crashes}
  end

  # A list, or the error of a workspace that can't say.
  def put_crashes(crashes), do: put(:crashes, crashes)
  def subscribe_crashes(_pid), do: record({:subscribe_crashes}) && :ok

  def actors_soon, do: actors()

  @doc "Test helper: `actors` answers this error, or as ever after `nil`."
  def fail_actors(error), do: put(:actors_failure, error)

  # BT-5825: the Processes pane's supervision tree (per scope) and node list.
  def supervision_tree, do: tree("default")
  def system_supervision_tree, do: tree("system")

  defp tree(scope) do
    record({:supervision_tree, scope})
    {:ok, Map.get(get(:trees) || %{}, scope, []), get(:tree_truncated) == true}
  end

  def nodes, do: {:ok, get(:nodes) || []}

  @doc "Test helper (BT-5825): seed the rows `supervision_tree(scope)` answers."
  def put_tree(scope, rows, truncated \\ false) when is_list(rows) do
    update(:trees, fn trees -> Map.put(trees || %{}, scope, rows) end)
    put(:tree_truncated, truncated)
  end

  @doc "Test helper (BT-5825): seed the rows `nodes/0` answers."
  def put_nodes(rows) when is_list(rows), do: put(:nodes, rows)

  @doc "Test helper (BT-5199): seed the actor list the `actors` op answers."
  def put_actors(actors) when is_list(actors), do: put(:actors, actors)

  # ── Subscription ops ─────────────────────────────────────────────────────

  def subscribe_transcript(_pid), do: :ok
  def unsubscribe_transcript(_pid), do: :ok
  # BT-5206: every exit path drops the pid from every stream through one call.
  def unsubscribe_all(pid), do: record({:unsubscribe_all, pid}) && :ok
  def subscribe_bindings(_pid), do: :ok
  def unsubscribe_bindings(_pid), do: :ok
  # BT-2598: the class-lifecycle push stream. Records the subscribe so a test can
  # assert it is wired at mount; returns :ok (the real facade's success reply).
  def subscribe_classes(_pid), do: record({:subscribe_classes}) && :ok
  def unsubscribe_classes(_pid), do: :ok
  # ADR 0105 Phase 1 (BT-2779): the reload-check push stream. Records the
  # subscribe so a test can assert it is wired at mount, mirroring
  # `subscribe_classes/1`.
  def subscribe_reload_check(_pid), do: record({:subscribe_reload_check}) && :ok
  def unsubscribe_reload_check(_pid), do: :ok
  # BT-3303: record the (un)subscribe so a test can prove the reference-counted
  # unsubscribe logic (`Inspector.unwatch_window/2`, `pid_watched_elsewhere?/3`,
  # `docked_pid_watched_by_window?/2`) actually did or didn't call through for a
  # given `{term, pid}` pair — e.g. that closing one of two windows watching the
  # same actor pid does NOT unsubscribe while the sibling still watches it.
  def subscribe_object_changes(term, pid),
    do: record({:subscribe_object_changes, term, pid}) && :ok

  def unsubscribe_object_changes(term, pid),
    do: record({:unsubscribe_object_changes, term, pid}) && :ok

  # ── Eval + session ops ───────────────────────────────────────────────────

  def interrupt(_pid), do: :ok

  def attach_session(_session_pid, _client_pid), do: :ok

  def eval(_pid, code) do
    record({:eval, code})

    case Map.get(get(:eval_results) || %{}, code) || get(:eval_result) || extract_class_name(code) do
      reply when tuple_size(reply) == 4 ->
        reply

      {:ok, class_name} ->
        update(:defined_classes, &MapSet.put(&1, class_name))
        {:ok, class_name, "", []}

      :error ->
        {:ok, "stub-result", "", []}
    end
  end

  @doc "Test helper: the four-element reply every later `eval/2` gives."
  def put_eval_result(reply) when tuple_size(reply) == 4, do: put(:eval_result, reply)

  @doc "Test helper: the reply `eval/2` gives for each of these texts."
  def put_eval_results(replies) when is_map(replies), do: put(:eval_results, replies)

  @doc """
  Test helper (BT-2619): drop all eval-defined classes so a subsequent
  `browse_classes` returns only the canned base rows. Lets a test make the mount
  load's source read STALER than a fresher live push.
  """
  def clear_defined_classes, do: put(:defined_classes, MapSet.new())

  def list_bindings(pid) when is_pid(pid) do
    if get(:fail_bindings), do: {:error, :unreachable}, else: get(:bindings) || []
  end

  def name_term(pid, name, term) when is_pid(pid) do
    record({:name_term, name, term})

    case get(:name_term_result) || :ok do
      :ok ->
        update(:bindings, &List.keystore(&1 || [], name, 0, {name, term}))
        :ok

      refused ->
        refused
    end
  end

  def lend(owner, lent) when is_pid(owner) do
    record({:lend, lent})
    :ok
  end

  # As `beamtalk_workspace_kept_runs` does, without its limits.
  def keep_run(sealed) do
    get(:kept_runs_error) || update(:kept_runs, &(&1 ++ [sealed]))
  end

  def kept_runs, do: get(:kept_runs_error) || {:ok, get(:kept_runs)}
  def forget_runs, do: get(:kept_runs_error) || put(:kept_runs, [])

  @doc "Test helper: what the workspace answers when it is asked for the kept runs."
  def set_kept_runs(runs), do: put(:kept_runs, runs)

  @doc "Test helper: what each call about the kept runs fails with."
  def fail_kept_runs(error), do: put(:kept_runs_error, error)

  @doc "Test helper: what `name_term/3` answers instead of naming the term."
  def put_name_term_result(result), do: put(:name_term_result, result)

  @doc "Test helper (BT-2634): seed the workspace bindings the bindings pane reads."
  def put_bindings(pairs) when is_list(pairs), do: put(:bindings, pairs)

  @doc """
  Test helper (BT-2619): force `list_bindings/1` to return `{:error, :unreachable}`
  so a test can drive the bindings push-refresh ERROR path (the "errored early push
  must not lock out a successful mount fold" edge case).
  """
  def fail_bindings(flag) when is_boolean(flag), do: put(:fail_bindings, flag)

  # BT-2634: a supervisor's inspection content is its children / supervision tree
  # (drillable child handles), not actor instance vars. The stub keys variants off
  # the supervisor's class so tests can exercise each path:
  #
  #   * `EmptySup`  → a live supervisor with no running children (empty-state path)
  #   * `DeadSup`   → a dead/unreachable supervisor (structured error path)
  #   * any other   → a representative tree: a worker actor (drillable, leaf), a
  #     nested supervisor child (drillable, re-inspectable as its own supervisor),
  #     and a foreign OTP process (rendered but NOT drillable, `handle: :null`).
  def inspect_value({:beamtalk_supervisor, class, _module, pid} = _term) when is_pid(pid) do
    case to_string(class) do
      "EmptySup" ->
        {:ok, {:supervisor_children, [], false}}

      "DeadSup" ->
        {:error,
         {:beamtalk_error, :stale_handle, :Inspector, :children, "supervisor is not alive"}}

      "CutSup" ->
        {:ok, {:supervisor_children, stub_supervisor_children(), true}}

      _ ->
        {:ok, {:supervisor_children, stub_supervisor_children(), false}}
    end
  end

  # BT-3303: an actor object's inspection content — its instance fields — keyed
  # by class so a test can seed a real (non-empty) fields map instead of the
  # catch-all `{:ok, %{}}` below. Unseeded classes keep that empty-fields
  # default, so no existing test (none of which seed a class) is affected.
  def inspect_value({:beamtalk_object, class, _module, pid} = _term) when is_pid(pid) do
    case Map.get(get(:object_fields) || %{}, to_string(class)) do
      nil -> {:ok, %{}}
      fields -> {:ok, fields}
    end
  end

  def inspect_value(_term), do: {:ok, %{}}

  @doc """
  Test helper (BT-3303): seed `inspect_value/1`'s fields-map response for a
  `{:beamtalk_object, class, _module, pid}` handle whose class is `class` (a
  string or atom, matched via `to_string/1`). `fields` is the binary/atom-keyed
  live-term map the real `inspect` op returns — pass an object-valued entry to
  drive a further drill from the seeded row. Unseeded classes keep the default
  `{:ok, %{}}` (empty fields, nothing to drill).
  """
  def seed_inspect_value(class, fields) when is_map(fields) do
    update(:object_fields, fn map -> Map.put(map || %{}, to_string(class), fields) end)
  end

  # BT-2634: representative supervisor children (binary-keyed rows, mirroring
  # `beamtalk_process_navigation:child_handles/1`). The nested supervisor child
  # carries a live `{:beamtalk_supervisor, …}` handle so a drill re-inspects it as
  # its own supervisor; the worker carries a `{:beamtalk_object, …}` handle; the
  # foreign process has `handle: :null` so it renders but is not drillable.
  defp stub_supervisor_children do
    [
      %{
        "label" => "Counter",
        "className" => "Counter",
        "kind" => "beamtalkActor",
        "pid" => "<0.310.0>",
        "registeredName" => :null,
        "childCount" => 0,
        "isSupervisor" => false,
        "handle" => {:beamtalk_object, :Counter, :"Elixir.Counter", stub_pid()}
      },
      %{
        "label" => "WorkerPool",
        "className" => "WorkerPool",
        "kind" => "beamtalkSupervisor",
        "pid" => "<0.311.0>",
        "registeredName" => :WorkerPool,
        "childCount" => 2,
        "isSupervisor" => true,
        "handle" => {:beamtalk_supervisor, :WorkerPool, :"Elixir.WorkerPool", stub_pid()}
      },
      %{
        "label" => "logger_std_h",
        "className" => :null,
        "kind" => "otpProcess",
        "pid" => "<0.312.0>",
        "registeredName" => :logger_std_h,
        "childCount" => 0,
        "isSupervisor" => false,
        "handle" => :null
      }
    ]
  end

  # A stable, alive pid for stub child handles (the test node's own pid — always
  # alive, so `inspectable?/1`'s `is_pid/1` guard passes and a drill is exercised).
  defp stub_pid, do: self()

  @doc """
  Stub supervisor children listing (BT-2634). Mirrors
  `BtAttach.Workspace.supervisor_children/1`: returns the representative child rows
  for a live supervisor pid.
  """
  def supervisor_children(sup_pid) when is_pid(sup_pid),
    do: {:ok, stub_supervisor_children(), false}

  defp extract_class_name(code) do
    case Regex.run(~r/(?:Actor|Object)\s+subclass:\s+(\w+)/, code) do
      [_, name] -> {:ok, name}
      _ -> :error
    end
  end

  # ── Write-surface: save / flush / changes ─────────────────────────────────

  def save_method(
        class,
        selector,
        source,
        side \\ "instance",
        author \\ "liveview",
        base_version \\ nil
      ) do
    {:value, %{"version" => running}} = browse_method_source(class, side, selector)

    cond do
      refusal = get(:save_result) ->
        record({:save, class, selector, side}) && refusal

      base_version not in [nil, running] ->
        {:error, stale_edit()}

      true ->
        save_method_ok(class, selector, source, side, author)
    end
  end

  # As the workspace refuses an edit made from an out-of-date copy.
  defp stale_edit do
    {:beamtalk_error, :stale_edit, :Workspace, :undefined, "It has changed since",
     "Nothing was saved.", %{}}
  end

  defp version(source) when source in [nil, "stub => nil"], do: "none"
  defp version(source), do: "v#{:erlang.phash2(source)}"

  @doc "Test helper: the reply of every later `save_method/4` (nil = success)."
  def put_save_result(reply), do: put(:save_result, reply)

  defp save_method_ok(class, selector, source, side, _author) do
    record({:save, class, selector, side})

    update(:changes, fn changes ->
      Map.put(changes, {class, selector}, "src/#{Macro.underscore(class)}.bt")
    end)

    # BT-2566: remember the compiled body so a later `browse_method_source/3`
    # returns the image body (as production does) rather than the on-disk stub.
    saved = get(:saved_source) || source
    update(:compiled_sources, &Map.put(&1, {class, selector}, saved))

    case get(:save_warnings) do
      [_ | _] = warnings -> {:ok, class, warnings}
      _ -> {:ok, class}
    end
  end

  @doc """
  Test helper (BT-5206): the next `save_method/4` replies `{:ok, class, warnings}`,
  as the workspace does when the compiler warns, or the method is live but its
  ChangeLog entry could not be recorded.
  """
  def put_save_warnings(warnings) when is_list(warnings), do: put(:save_warnings, warnings)

  @doc "Test helper: a method saved later reads as `source`, as the workspace formats it."
  def put_saved_source(source), do: put(:saved_source, source)

  @doc """
  Test helper (BT-3321): drop every recorded `:changes` entry WITHOUT the
  bookkeeping `flush/0` does (no summary, doesn't touch `compiled_sources`).
  Lets a test manufacture a mount-load task's `changes` read resolving to a
  staler snapshot than a save that already landed — mirroring
  `clear_defined_classes/0`'s role in the equivalent `browser_classes` race
  test. Since the mount gate only delays the task's *first* read, its
  `changes` read genuinely runs after the save either way; this doesn't
  simulate the read happening earlier, just gives it different (stale) data
  to see, which exercises the same loaded-flag fold branch.
  """
  def clear_changes, do: put(:changes, %{})

  def flush(opts \\ []) do
    put(:last_flush_opts, opts)
    changes = get(:changes)
    put(:changes, %{})

    summary =
      get(:flush_summary) ||
        %{
          flushed: map_size(changes),
          files: Map.values(changes) |> Enum.uniq(),
          conflicts: [],
          skipped: []
        }

    {:ok, summary}
  end

  @doc """
  Test helper (BT-5206): the next `flush/1` answers `summary`, so a test can drive
  the conflicts path (`conflicts: [%{"file" => ..., "reason" => ...}]`).
  """
  def put_flush_summary(summary) when is_map(summary), do: put(:flush_summary, summary)

  @doc "Test helper: the opts of the most recent `flush/1` (nil before any)."
  def last_flush_opts, do: get(:last_flush_opts)

  def change_history do
    record({:change_history})
    diffs = get(:change_diffs) || %{}

    derived =
      get(:changes)
      |> Enum.map(fn {{class, selector}, _file} ->
        %{
          class: class,
          selector: selector,
          kind: "method",
          intent: "durable",
          flushable: true,
          flushed: false,
          author_kind: "liveview",
          # BT-2636: seeded net-vs-disk diff so a test can drive the Changes-pane
          # disclosure caret + structured `unified_diff` render. nil by default.
          diff: Map.get(diffs, {class, selector})
        }
      end)
      |> Enum.reverse()

    rows = BtAttach.Workspace.mark_buried(derived ++ get(:extra_changes))
    {:ok, rows, get(:changes_truncated) == true}
  end

  @doc "`change_history/0` with what `set_turns/1` was given (BT-7372)."
  def changes_and_turns do
    with {:ok, rows, cut} <- change_history() do
      undone? = Enum.any?(calls(), &match?({:revert_entries, _}, &1))
      {turns, later} = get(:turns) || {BtAttach.Agent.Turns.none(), nil}

      if undone? and later == :unreadable,
        do: {:error, :timeout},
        else: {:ok, rows, cut, if(undone? and later != nil, do: later, else: turns)}
    end
  end

  @doc """
  Test helper: what was changed for each question to an agent, and what that is once
  `revert_entries/1` was called: `:unreadable` if the list can't be read then.
  """
  def set_turns(turns, later \\ nil), do: put(:turns, {turns, later})

  @doc "Test helper: make `change_history/0` report the workspace cut the list (BT-5791)."
  def set_changes_truncated(truncated) when is_boolean(truncated),
    do: put(:changes_truncated, truncated)

  @doc "Test helper: seed the net-vs-disk diff string for a `{class, selector}`."
  def set_change_diff(class, selector, diff) when is_binary(diff) do
    update(:change_diffs, fn diffs -> Map.put(diffs || %{}, {class, selector}, diff) end)
  end

  @doc """
  Test helper (BT-3195): append one fully custom ChangeLog row to
  `change_history`'s result, after the rows derived from `:changes`. `row` must
  already be in the LiveView's expected shape (the same keys `entry_to_row/1`
  produces for a real workspace: `class`, `selector`, `kind`, `intent`,
  `flushable`, `flushed`, `author_kind`, `diff`, and optionally `side`) — this
  helper does no shaping of its own, unlike `seed_change/2`, so a test can drive
  scenarios the `{class, selector}`-keyed `:changes` map can't represent, e.g. a
  same-selector instance-side and class-side row active simultaneously (ADR
  0112, BT-3187's shadow-key fix).
  """
  def seed_change_row(row) when is_map(row) do
    update(:extra_changes, fn rows -> rows ++ [row] end)
  end

  # ADR 0105 Phase 1 (BT-2779): current live snapshot of reload-induced
  # findings, mirroring `change_history/0`'s `{:ok, list}` contract.
  def reload_findings do
    if get(:fail_lists), do: {:error, :timeout}, else: {:ok, get(:reload_findings) || []}
  end

  @doc """
  Test helper: seed the reload-findings panel with `findings` (already in
  `BtAttach.Workspace.reload_findings/0`'s normalized shape — a list of
  `%{owner:, changed_class:, selector:, classification:, severity:,
  category:, message:, note:, sites: [%{method:, line:}]}` maps).
  """
  def put_reload_findings(findings) when is_list(findings), do: put(:reload_findings, findings)

  # BT-2590: the workspace `autoflush` flag, read at mount. Defaults to `false`
  # (matching the production default), so a per-method save in a test patches the
  # image only and the post-save git refresh is skipped — unless a test flips it
  # via `set_autoflush/1`.
  def autoflush, do: if(get(:fail_lists), do: {:error, :timeout}, else: get(:autoflush) || false)

  # BT-5204: the `info` operation's reply, in `BtAttach.Workspace.info/0`'s shape.
  def info do
    {:ok,
     %{
       version: %{
         runtime_version: "stub",
         protocol_version: "2.0",
         otp_release: "stub",
         erts_version: "stub"
       },
       node: "stub@localhost",
       workspace_id: "stub",
       settings: %{autoflush: autoflush()},
       project: project()
     }}
  end

  def project, do: get(:project)

  def project_text(name) do
    case get(:project_texts)[name] do
      nil ->
        {:error, {:beamtalk_error, :file_not_found, :Workspace, "The project has no such text"}}

      text ->
        {:ok, %{text: text, truncated: false}}
    end
  end

  @doc "Test helper: the texts that `project_text/1` answers, by name."
  def set_project_texts(texts), do: put(:project_texts, texts)

  # BT-7373: how the application is; `start_application` answers as scripted.
  def application, do: get(:application)

  def start_application do
    record({:start_application})
    started = get(:start_application_result)
    with {:ok, application} <- started, do: put(:application, application)
    started
  end

  # The project `my_app` with one dependency, which needs another, and the library.
  def packages do
    {:ok,
     get(:packages) ||
       [
         package("my_app", %{"class_count" => 3, "dependencies" => ["HTTP"]}),
         package("HTTP", %{
           "version" => "0.3.0",
           "class_count" => 1,
           "dependencies" => ["json"],
           "description" => "An HTTP client.",
           "licenses" => ["Apache-2.0", "MIT"],
           "repository" => "https://example.test/me/http",
           "documentation" => "https://docs.example.test/http/",
           "fetched_from" => "https://example.test/other/http"
         }),
         package("json", %{"fetched_from" => "https://example.test/me/json"}),
         package("stdlib", %{"class_count" => 133})
       ]}
    |> unless_failing()
  end

  defp package(name, facts) do
    Map.merge(
      %{
        "name" => name,
        "version" => "1.0.0",
        "class_count" => 0,
        "dependencies" => [],
        "description" => :null,
        "licenses" => [],
        "repository" => :null,
        "documentation" => :null,
        "fetched_from" => :null
      },
      facts
    )
  end

  @doc "Test helper: set the rows of `packages/0`."
  def set_packages(rows), do: put(:packages, rows)

  @doc "Test helper: set the workspace's project, or `nil` for none."
  def set_project(project), do: put(:project, project)
  def set_application(application), do: put(:application, application)
  def set_start_application(result), do: put(:start_application_result, result)

  @doc "Test helper: set the simulated `autoflush` flag."
  def set_autoflush(flag) when is_boolean(flag), do: put(:autoflush, flag)

  # ── New File + Revert ────────────────────────────────────────────────────

  @doc """
  BT-3329: tracks the created class into `:defined_classes` (mirroring
  `eval/2`'s `subclass:` extraction) so a subsequent `browse_classes` reflects
  it — needed for a test to reproduce the `ClassModals`/`new_class`
  direct-write race against the mount-load fold's `browser_classes` read the
  same way the `eval`-driven push tests above already do.
  """
  def new_class(source, path, _author \\ "liveview") do
    case extract_class_name(source) do
      {:ok, class_name} -> update(:defined_classes, &MapSet.put(&1, class_name))
      :error -> :ok
    end

    case get(:save_warnings) do
      [_ | _] = warnings -> {:ok, path, warnings}
      _ -> {:ok, path}
    end
  end

  # Records the call and drops the newest seeded change it names.
  def revert(class, selector, side) do
    record({:revert, class, selector, side})

    update(:extra_changes, fn rows ->
      {before, rest} =
        Enum.split_while(
          rows,
          &(&1.class != class or Map.get(&1, :side) != side or
              BtAttach.Workspace.revert_selector(&1) != selector)
        )

      before ++ Enum.drop(rest, 1)
    end)

    {:ok, class}
  end

  # Rows by an agent go, except the ones `put_left/1` says were left alone.
  def revert_entries(seqs) do
    record({:revert_entries, seqs})
    left = get(:left) || []
    stays = Enum.map(left, &{&1.class, &1.selector})

    update(:extra_changes, fn rows ->
      Enum.reject(rows, &(&1.author_kind == "agent" and {&1.class, &1.selector} not in stays))
    end)

    if get(:revert_unanswered),
      do: {:error, {:unreachable, :timeout}},
      else: {:ok, length(seqs) - length(left), left}
  end

  @doc "Test helper: `revert_entries/1` undoes, but its answer doesn't come."
  def lose_revert_answer, do: put(:revert_unanswered, true)

  @doc "Test helper: what `revert_entries/1` leaves alone."
  def put_left(left), do: put(:left, left)

  # BT-2598: reload a reverted .bt file from disk into the image. Records the call
  # (so a test can assert the revert reloads) and returns the class name(s) the
  # path defines — derived from the path basename, mirroring the real reload's
  # `{:ok, [class_name], warnings}` shape. A seeded override drives the error/refresh paths.
  def reload_file(path) do
    record({:reload_file, path})

    # Model the disk→image reload: the image is reset to the on-disk body, so any
    # tracked in-memory `>>` patch for this class is dropped and a subsequent
    # `browse_method_source` serves the on-disk stub again (image == disk).
    class = class_name_for_path(path)

    update(:compiled_sources, fn sources ->
      sources |> Enum.reject(fn {{c, _sel}, _src} -> c == class end) |> Map.new()
    end)

    # BT-2655: drop any in-image class-definition override for the reverted class so
    # `browse_class_definition` serves the on-disk skeleton again (image == disk).
    update(:compiled_definitions, fn defs -> Map.delete(defs, class) end)

    update(:changes, fn changes ->
      changes |> Enum.reject(fn {{c, _sel}, _file} -> c == class end) |> Map.new()
    end)

    update(:forced_disk_differs, fn forced ->
      forced |> Enum.reject(fn {c, _sel} -> c == class end) |> MapSet.new()
    end)

    get(:reload_file_result) || {:ok, [class], []}
  end

  @doc "Test helper: seed the simulated `reload_file` result."
  def set_reload_file(result), do: put(:reload_file_result, result)

  @doc """
  Test helper: force `browse_method_source` to report `disk_differs: true` for
  `{class, selector}` WITHOUT a ChangeLog entry (BT-2598) — an image that differs
  from disk because disk changed under it. A `reload_file/1` for the class clears
  it. Unlike `seed_change/2`, this does NOT trip the revert pending-edit guard.
  """
  def seed_disk_differs(class, selector) do
    update(:forced_disk_differs, &MapSet.put(&1, {class, selector}))
  end

  @doc """
  Test helper: seed a pending ChangeLog entry for `{class, selector}` (BT-2598) —
  a saved-but-unflushed in-memory edit. This DOES appear in `change_history/0` and
  trips the revert pending-edit guard.
  """
  def seed_change(class, selector) do
    update(:changes, &Map.put(&1, {class, selector}, "src/#{Macro.underscore(class)}.bt"))
  end

  @doc """
  Test helper (BT-2655): override the in-image method body served by
  `browse_method_source/3` for `{class, selector}` (modelling a `>>` recompile /
  external edit reloaded into the image). `reload_file/1` drops it for the class so
  a revert's reload serves the on-disk stub body again (image == disk).
  """
  def update_compiled_source(class, selector, source) when is_binary(source) do
    update(:compiled_sources, &Map.put(&1, {class, selector}, source))
  end

  @doc "Test helper: take a method out of the image, as an edit elsewhere would."
  def remove_method(class, selector),
    do: update(:removed_methods, &MapSet.put(&1, {class, selector}))

  @doc "Test helper: `browse_method_source/3` fails, as when the class does not answer."
  def fail_method_source(fail?), do: update(:fail_method_source, fn _ -> fail? end)

  @doc "Test helper: the lists and the setting that stand beside the classes and changes can't be read."
  def fail_lists(fail?), do: update(:fail_lists, fn _ -> fail? end)

  defp unless_failing(reply), do: if(get(:fail_lists), do: {:badrpc, :timeout}, else: reply)

  @doc "Test helper: the standard library has an alias `Tree` too, and it comes first."
  def shadow_alias(shadow?), do: update(:shadowed_alias, fn _ -> shadow? end)

  @doc "Test helper: these type aliases are there too."
  def add_aliases(rows), do: update(:more_aliases, fn _ -> rows end)

  defp shadowed({:value, rows}) do
    rows = rows ++ get(:more_aliases)

    tree = %{
      "name" => "Tree",
      "expansion" => "Integer",
      "package" => "stdlib",
      "source_origin" => "stdlib"
    }

    {:value, if(get(:shadowed_alias), do: [tree | rows], else: rows)}
  end

  # `src/git_gate3.bt` -> "GitGate3": strip dir + extension, then CamelCase from the
  # snake_case basename the LiveView derives a path from (`Macro.underscore`).
  defp class_name_for_path(path) do
    path
    |> Path.basename(".bt")
    |> Macro.camelize()
  end

  # ── Git panel (BT-2586, BT-2590) ──────────────────────────────────────────
  # A clean working tree by default; a test can seed status/log via the helpers.

  def git_status do
    record({:git_status})
    get(:git_status) || {:ok, default_git_status()}
  end

  def git_log(count) do
    record({:git_log, count})
    get(:git_log) || {:ok, []}
  end

  def git_diff(path) do
    record({:git_diff, path})
    # BT-2636: a seeded diff drives the Git-pane structured `unified_diff` render;
    # the default empty result keeps the existing "No textual diff" empty state.
    get(:git_diff_result) || {:ok, %{worktree: "", staged: ""}}
  end

  @doc "Test helper: seed the `git_diff/1` result (e.g. a unified-diff string)."
  def set_git_diff(result), do: put(:git_diff_result, result)
  def git_stage(path), do: record({:git_stage, path}) && {:ok, nil}
  def git_unstage(path), do: record({:git_unstage, path}) && {:ok, nil}
  def git_commit(message), do: record({:git_commit, message}) && {:ok, nil}
  def git_revert_file(path), do: record({:git_revert_file, path}) && {:ok, nil}

  def git_revert_file(path, shown) do
    record({:git_revert_file, path, shown})

    case get(:git_diff_result) do
      {:ok, %{version: now}} when now != shown ->
        {:error,
         {:beamtalk_error, :stale_diff, :Git, :git_revert_file, "#{path} has changed", :undefined,
          %{}}}

      _ ->
        {:ok, nil}
    end
  end

  @doc "Test helper: seed the simulated `git_status` result."
  def set_git_status(result), do: put(:git_status, result)

  @doc "Test helper: seed the simulated `git_log` result."
  def set_git_log(result), do: put(:git_log, result)

  defp default_git_status do
    %{branch: "main", upstream: nil, ahead: 0, behind: 0, files: []}
  end

  # ── Test-runner pane (BT-2557, async in BT-2597) ──────────────────────────
  # Canned catalogue + run/load results so the Tests pane's `start_async`
  # (`:test_op`) path can be driven without a real workspace node. Each can be
  # overridden via the `set_*` helpers to exercise error / partial-load paths.

  def list_tests do
    record({:list_tests})
    await_discover_gate()

    # BT-2599: simulate a discovery crash so the `:test_discover` async task hits
    # its `{:exit, …}` clause (degrade-to-error rather than crash the socket).
    if get(:list_tests_raise), do: raise("simulated list_tests crash")

    get(:test_classes) || {:ok, default_test_classes()}
  end

  def run_tests(class, run) do
    record({:run_tests, class})
    put(:test_run_id, run)
    get(:run_tests_result) || {:ok, default_run_result()}
  end

  def load_tests(run) do
    record({:load_tests})
    put(:test_run_id, run)

    if holder = get(:load_tests_hold) do
      send(holder, {:loading, self()})
      receive do: (:go_on -> :ok)
    end

    get(:load_tests_result) || {:ok, default_load_result()}
  end

  @doc """
  Test helper: the classes of the project's test files, as the workspace gives them, each with
  its methods as `{selector, source, sends, names}`. One that `browse_classes` has is loaded.
  """
  def put_test_files(classes, state \\ "ready", broken \\ []),
    do: put(:test_files, %{"state" => state, "classes" => classes, "broken" => broken})

  @doc "A class for `put_test_files/3`."
  def test_file_class(name, methods, over \\ %{}) do
    Map.merge(
      %{
        "name" => name,
        "superclass" => "TestCase",
        "comment" => "What #{name} is for.",
        "abstract" => false,
        "source_file" => "test/#{String.downcase(name)}.bt",
        "source_origin" => "project",
        "line" => 1,
        "tests" => for({"test" <> _ = selector, _, _, _} <- methods, do: selector),
        "methods" => methods
      },
      over
    )
  end

  def project_tests(params) do
    record({:project_tests, params})
    files = get(:test_files)
    {:value, rows} = browse_classes()
    loaded = for row <- rows, do: row["name"]
    unloaded = Enum.reject(files["classes"], &(&1["name"] in loaded))

    told =
      case params do
        %{"kind" => "classes"} ->
          %{"classes" => for(class <- unloaded, do: file_row(class, false))}

        %{"kind" => "class", "class" => name} ->
          class = Enum.find(unloaded, &(&1["name"] == name))
          %{"class" => class && file_row(class, true)}

        %{"kind" => "senders", "selector" => selector} ->
          %{
            "sites" =>
              for class <- unloaded,
                  {method, _source, sends, _names} <- class["methods"],
                  selector in sends do
                %{"class" => class["name"], "method" => method, "class_side" => false}
              end
          }

        %{"kind" => "tests-of", "class" => name} ->
          names = fn class -> for({_, _, _, names} <- class["methods"], n <- names, do: n) end

          %{
            "tests" =>
              for class <- files["classes"], name in names.(class) do
                %{
                  "class" => class["name"],
                  "loaded" => class["name"] in loaded,
                  "tests" => class["tests"]
                }
              end,
            "names" =>
              Enum.flat_map(files["classes"], &if(&1["name"] == name, do: names.(&1), else: []))
          }

        %{"kind" => "load"} ->
          %{"load" => next_test_load()}
      end

    {:value, told |> Map.merge(Map.take(files, ["state", "broken"]))}
  end

  defp in_file_only?(name) do
    {:value, rows} = browse_classes()

    Enum.any?(get(:test_files)["classes"], &(&1["name"] == name)) and
      not Enum.any?(rows, &(&1["name"] == name))
  end

  defp file_row(class, source?) do
    methods =
      for {selector, source, _sends, _names} <- class["methods"] do
        row = %{"selector" => selector, "class_side" => false, "line" => 3}
        if source?, do: Map.put(row, "source", source), else: row
      end

    row = %{class | "methods" => methods}

    if source?,
      do: Map.put(row, "definition", "#{class["superclass"]} subclass: #{class["name"]}"),
      else: row
  end

  def start_loading_tests(run, class) do
    record({:start_loading_tests, class})

    case {get(:test_load), get(:load_tests_result)} do
      {%{"state" => state} = load, _} when state in ["starting", "compiling", "loading"] ->
        {:ok, load}

      {_, {:error, _} = error} ->
        error

      _ ->
        load = %{"run" => run, "of" => class, "state" => "starting", "done" => 0, "total" => 0}
        load = Map.put(load, "stopping", false)
        put(:test_load, load)
        {:ok, load}
    end
  end

  @doc "Test helper: the workspace's load as it is now, which stays so."
  def put_test_load(load) do
    put(:test_load, load)
    put(:test_load_held, true)
  end

  @doc "Test helper: a load that was started stays at its start."
  def hold_test_load(flag \\ true), do: put(:test_load_held, flag)

  # A load that runs is over when it is asked for the next time.
  defp next_test_load do
    case get(:test_load) do
      %{"state" => state} = load when state in ["starting", "compiling", "loading"] ->
        if get(:test_load_held) do
          load
        else
          {:ok, result} = get(:load_tests_result) || {:ok, default_load_result()}
          load = Map.merge(load, %{"state" => "finished", "result" => result})
          put(:test_load, load)
          load
        end

      load ->
        load
    end
  end

  def load_project(_pid, run) do
    record({:load_project})
    put(:test_run_id, run)

    get(:load_project_result) ||
      {:ok,
       %{"classes" => [], "errors" => [], "summary" => "Reloaded 0 of 0 files", "warnings" => []}}
  end

  @doc "Test helper: what `load_project` answers."
  def set_load_project(result), do: put(:load_project_result, result)

  # BT-5728: the test-runner Stop, recorded so a test can prove Stop is an op.
  def cancel_tests(run),
    do: record({:cancel_tests, run}) && (get(:cancel_tests_result) || {:ok, 1})

  def set_cancel_tests(result), do: put(:cancel_tests_result, result)

  @doc "Test helper (BT-5728): the run id the last `run_tests`/`load_tests` carried."
  def last_test_run_id, do: get(:test_run_id)

  @doc "Test helper: seed the simulated `list_tests` result."
  def set_test_classes(result), do: put(:test_classes, result)

  @doc "Test helper: make `list_tests` raise (drives the `:test_discover` `{:exit, …}` path)."
  def set_list_tests_raise(flag), do: put(:list_tests_raise, flag)

  @doc "Test helper: seed the simulated `run_tests` result."
  def set_run_tests(result), do: put(:run_tests_result, result)

  @doc "Test helper: seed the simulated `load_tests` result."
  def set_load_tests(result), do: put(:load_tests_result, result)

  @doc "Test helper: hold every later load until its process, told to `pid`, gets `:go_on`."
  def hold_load_tests(pid), do: put(:load_tests_hold, pid)

  defp default_test_classes do
    [%{"class" => "StubDemoTest", "selectors" => ["testOne", "testTwo"]}]
  end

  defp default_run_result do
    %{
      "total" => 2,
      "passed" => 1,
      "failed" => 1,
      "skipped" => 0,
      "duration" => 0.05,
      "tests" => [
        %{"name" => "testOne", "class" => "StubDemoTest", "status" => "pass", "detail" => ""},
        %{"name" => "testTwo", "class" => "StubDemoTest", "status" => "fail", "detail" => "boom"}
      ]
    }
  end

  defp default_load_result do
    %{"classes" => ["StubDemoTest"], "errors" => [], "summary" => "Reloaded 1 of 1 files"}
  end

  # ── Browse ops ───────────────────────────────────────────────────────────

  @doc """
  Test helper (BT-2619): arm the one-shot mount-load barrier. The next
  `browse_classes` call (the async mount-load task's first read) will block until
  `release_mount_gate/0` is called, so a test can deliver a live push BEFORE the
  async mount fold runs and assert the fold does not clobber it.
  """
  def arm_mount_gate do
    # `start_link` (not `start`) so the gate is linked to the test process and dies
    # with it — no orphaned Agent accumulating across the suite.
    {:ok, gate} = Agent.start_link(fn -> false end)
    put(:mount_gate, gate)
    put(:mount_gate_consumed, false)
    :ok
  end

  @doc "Test helper (BT-2619): release the armed mount-load barrier (see `arm_mount_gate/0`)."
  def release_mount_gate do
    case get(:mount_gate) do
      nil -> :ok
      gate -> if Process.alive?(gate), do: Agent.update(gate, fn _ -> true end), else: :ok
    end
  end

  # Block on the armed gate (if any). Only the FIRST read to reach the gate waits;
  # `:mount_gate_consumed` marks it spent so later reads (the push refresh, the
  # released mount reads) pass straight through. The gate ref itself is kept until
  # the test releases it, so `release_mount_gate/0` can find it.
  defp await_mount_gate do
    case get(:mount_gate) do
      nil ->
        :ok

      gate ->
        consumed = get(:mount_gate_consumed)

        if consumed do
          :ok
        else
          put(:mount_gate_consumed, true)
          wait_for_release(gate)
        end
    end
  end

  defp wait_for_release(gate) do
    if Process.alive?(gate) and Agent.get(gate, & &1) == false do
      Process.sleep(5)
      wait_for_release(gate)
    else
      :ok
    end
  end

  @doc """
  Test helper (BT-3358): arm a one-shot barrier on `list_tests`. The next
  `list_tests` call (a `:test_discover` task's read — e.g. a Tests-tab-open
  discovery) blocks until `release_discover_gate/0`, so a test can fire
  `run_tests`/`load_tests` and let their `:test_op` complete (setting
  `tests_error`) BEFORE the still-in-flight tab-open discovery's own fold
  runs — deterministically reproducing the race `apply_test_classes/3`'s
  `tests_error_owner` guard protects against. Mirrors `arm_mount_gate/0`.
  """
  def arm_discover_gate do
    {:ok, gate} = Agent.start_link(fn -> false end)
    put(:discover_gate, gate)
    put(:discover_gate_consumed, false)
    :ok
  end

  @doc "Test helper (BT-3358): release the armed discovery barrier (see `arm_discover_gate/0`)."
  def release_discover_gate do
    case get(:discover_gate) do
      nil -> :ok
      gate -> if Process.alive?(gate), do: Agent.update(gate, fn _ -> true end), else: :ok
    end
  end

  # Mirrors `await_mount_gate/0`: only the FIRST `list_tests` call blocks.
  defp await_discover_gate do
    case get(:discover_gate) do
      nil ->
        :ok

      gate ->
        consumed = get(:discover_gate_consumed)

        if consumed do
          :ok
        else
          put(:discover_gate_consumed, true)
          wait_for_release(gate)
        end
    end
  end

  @doc """
  Test helper (BT-2661): override the full `browse_classes` result so a test can
  drive the origin-filter default against a custom class set — e.g. a bare /
  stdlib-only workspace (no project-origin classes) for the empty-project → "all"
  fallback. `nil` (the default) uses the canned `base ++ defined_classes` set.
  Pass a plain list of row maps; it is wrapped in the `{:value, _}` reply shape.
  """
  def set_browse_classes(rows) when is_list(rows) or is_nil(rows),
    do: put(:browse_classes_override, rows)

  def browse_classes do
    await_mount_gate()

    case get(:browse_classes_override) do
      nil -> {:value, default_browse_classes()}
      rows -> {:value, rows}
    end
  end

  defp default_browse_classes do
    base = [
      # BT-2642: project rows carry the project package name (`project_package_name/0`
      # in the backend), so the editor header's project package badge can be reached
      # by navigation. The class tree still hides project badges; the header shows them.
      %{
        "name" => "Counter",
        "source_file" => "src/counter.bt",
        "source_origin" => "project",
        "package" => "exdura"
      },
      # BT-2578: a native: class in the tree so the System Browser's "Erlang
      # backend" badge + native pane can be reached by real navigation.
      %{
        "name" => "Subprocess",
        "source_file" => "src/subprocess.bt",
        "source_origin" => "project",
        "package" => "exdura"
      },
      # BT-2605: a class whose header carries leading modifiers (`sealed typed`),
      # so the editor's class/method modifier badges can be reached by navigation.
      %{
        "name" => "Ledger",
        "source_file" => "src/ledger.bt",
        "source_origin" => "project",
        "package" => "exdura"
      },
      # BT-2641: dependency classes so the class-tree's "DEP · <pkg>" badge can be
      # reached by navigation — one with a known package, one without.
      %{
        "name" => "HttpClient",
        "source_file" => "deps/http/src/http_client.bt",
        "source_origin" => "dependency",
        "package" => "HTTP"
      },
      %{
        "name" => "Orphan",
        "source_file" => "deps/orphan.bt",
        "source_origin" => "dependency"
      },
      # BT-2642: a stdlib class so the editor header's STDLIB badge can be reached
      # by navigation.
      %{
        "name" => "Object",
        "source_file" => "stdlib/src/object.bt",
        "source_origin" => "stdlib",
        "package" => "beamtalk"
      }
    ]

    extra =
      get(:defined_classes)
      |> Enum.map(fn name ->
        %{
          "name" => name,
          "source_file" => "src/#{Macro.underscore(name)}.bt",
          "source_origin" => "project",
          "package" => "exdura"
        }
      end)

    base ++ extra
  end

  def browse_protocols(class, side) do
    selectors =
      cond do
        side == "instance" and class == "Subprocess" ->
          # BT-2578: `self delegate` facade methods on the native: class.
          [%{"selector" => "readLine"}, %{"selector" => "writeLine:"}]

        side == "instance" and
            (class == "Counter" or class == "Ledger" or
               MapSet.member?(get(:defined_classes), class)) ->
          # BT-2714: `value` carries the xref `synthetic` tag (a compiler-derived
          # accessor) so the System Browser's `derived` badge can be reached by
          # navigation; `increment` is a hand-written `indexed` method for contrast.
          [
            # BT-2735: synthetic rows carry the resolved `signature`/`doc` the
            # backend adds only for `synthetic` selectors, so the method-row
            # hover (`title`) reads VS Code-style. `value` has a signature but no
            # doc (exercises the signature-only hover); `withValue:` carries both.
            %{
              "selector" => "value",
              "source_status" => "synthetic",
              "signature" => "value -> Integer",
              "doc" => nil
            },
            # A hand-written `indexed` method for contrast: no signature/doc on the
            # row, so its hover falls back to the bare selector.
            %{"selector" => "increment", "source_status" => "indexed"},
            # BT-2714: `withValue:` is a compiler-derived copy-setter — synthetic in
            # BOTH the protocol list AND `browse_method_source` (source null, doc +
            # signature resolved), so opening it exercises the read-only derived pane.
            %{
              "selector" => "withValue:",
              "source_status" => "synthetic",
              "signature" => "withValue: aValue -> Counter",
              "doc" =>
                "Compiler-derived copy-setter.\n\nReturns a copy of the Counter with the `value` slot replaced by the argument."
            }
          ]

        true ->
          []
      end

    removed = get(:removed_methods)
    selectors = Enum.reject(selectors, &MapSet.member?(removed, {class, &1["selector"]}))

    {:value, %{"protocols" => [%{"name" => "all", "selectors" => selectors}]}}
  end

  def browse_method_source(class, side, selector) do
    if get(:fail_method_source),
      do: {:error, :unreachable},
      else: read_method_source(class, side, selector)
  end

  defp read_method_source(class, _side, selector) do
    {disk_source, doc, signature, status} =
      case selector do
        "increment" ->
          {"increment => self.value := self.value + 1",
           "Increment the counter by one.\n\n## Examples\n```beamtalk\nc increment\n```\n\n@see Ledger (what counts too)\n@see Missing",
           "increment -> Counter", "indexed"}

        "value" ->
          # A method with a signature but no `///` doc — exercises the no-doc path.
          # Intentionally modelled as `indexed` here (though `browse_protocols`
          # tags it `synthetic` for the derived-badge test) so the existing
          # badge-only tests still get a real editable source body; use
          # `withValue:` below for the full read-only-pane / synthetic path.
          {"value => self.value", nil, "value -> Integer", "indexed"}

        "withValue:" ->
          # BT-2714: a compiler-derived copy-setter. The backend keeps `source`
          # null (no editable body) but resolves the real doc + signature the same
          # way `:help` does — modelled here so the read-only derived pane has a
          # doc block to render.
          {nil,
           "Compiler-derived copy-setter.\n\nReturns a copy of the Counter with the `value` slot replaced by the argument.",
           "withValue: aValue -> Counter", "synthetic"}

        _ ->
          {"stub => nil", nil, nil, "indexed"}
      end

    # BT-2566: in production `browse_method_source` returns the current *image*
    # body, which after a `save_method` `>>` compile is the compiled body. Serve
    # the tracked compiled source when one exists, falling back to the on-disk stub.
    source = Map.get(get(:compiled_sources), {class, selector}, disk_source)

    # A saved-but-unflushed method has an image body that diverges from disk, so a
    # re-browse reports `disk_differs: true` (BT-2565). The backend's `disk_differs`
    # is a load-time snapshot, not a live diff. A test can also force divergence
    # *without* a ChangeLog entry (BT-2598: an image that differs from disk because
    # disk changed under it, e.g. an external edit) via `seed_disk_differs/2`.
    disk_differs =
      Map.has_key?(get(:changes), {class, selector}) or
        MapSet.member?(get(:forced_disk_differs), {class, selector})

    {:value,
     %{
       "source" => source,
       "version" => version(source),
       "doc" => doc,
       "signature" => signature,
       "source_status" => status,
       "origin" => "both",
       "disk_differs" => disk_differs,
       # BT-2578: methods on the stubbed native: class are `self delegate` facades,
       # so they carry the native_delegate flag the "→ Erlang implementation" jump
       # keys off; ordinary classes' methods do not.
       "native_delegate" => class == "Subprocess"
     }}
  end

  def browse_class_definition(class) do
    cond do
      # BT-2605: simulate a transient workspace failure so the editor's
      # keep-prior-badges-on-failure fallback can be exercised. Mirrors the real
      # `{:error, _}` the facade returns when the workspace is unreachable.
      get(:fail_class_definition) -> {:error, :unreachable}
      # Only in a test file.
      in_file_only?(class) -> {:error, {:beamtalk_error, :class_not_found, class}}
      true -> browse_class_definition_ok(class)
    end
  end

  @doc "BT-2605: force `browse_class_definition/1` to fail (transient-outage simulation)."
  def fail_class_definition(flag) when is_boolean(flag), do: put(:fail_class_definition, flag)

  @doc """
  Test helper (BT-2655): seed an in-image class-definition skeleton override for
  `class` so `browse_class_definition/1` serves it over the hardcoded on-disk
  skeleton (modelling a header recompile / external edit). `reload_file/1` drops
  it, so a revert's reload makes the served body fall back to the on-disk skeleton.
  """
  def seed_class_definition(class, definition) when is_binary(definition) do
    update(:compiled_definitions, &Map.put(&1, class, definition))
  end

  defp browse_class_definition_ok(class) do
    definition = Map.get(get(:compiled_definitions), class, "Object subclass: #{class}")

    {:value,
     %{
       "class" => class,
       "definition" => definition,
       # `Sampled` stands in for a class without a source: a default is known to be
       # there, and its text is not.
       "state" => [
         %{"name" => "limit", "default" => "10", "has_default" => true},
         %{"name" => "probe", "default" => :null, "has_default" => class == "Sampled"}
       ],
       "comment" => "The #{class} class.\n\n## Overview\nA stubbed class comment.",
       # BT-2578: `Subprocess` / `Headless` stand in for native: classes (ADR
       # 0056) so the System Browser's "Erlang backend" badge + native pane can be
       # exercised (`Subprocess` has shipped source, `Headless` does not); every
       # other stubbed class is ordinary (native: false).
       "native" => class in ["Subprocess", "Headless"],
       "backing_module" => native_backing(class),
       # BT-2605/BT-2629: reflected class modifiers (sealed/typed/abstract),
       # mirroring the real op-4 result keys (booleans from runtime reflection, NOT
       # parsed from the `definition` skeleton). `Ledger` is sealed, `Vector` typed,
       # `Shape` abstract; every other stubbed class carries neither.
       # (`browse_class_definition` answers for any class name, so `Shape`/`Vector`
       # need not be in the class tree to be opened.)
       "sealed" => class == "Ledger",
       "typed" => class == "Vector",
       "abstract" => class == "Shape",
       # BT-2639: `is_protocol` is a runtime-reflection boolean on op 4, gating
       # the def-tab protocol action row. `Printable` stands in for a protocol
       # class object (ADR 0068); every other stubbed class is ordinary.
       "is_protocol" => class == "Printable",
       "origin" => "both",
       "disk_differs" => false
     }}
  end

  defp native_backing("Subprocess"), do: "beamtalk_subprocess"
  defp native_backing("Headless"), do: "beamtalk_headless"
  defp native_backing(_), do: nil

  # BT-2578: the backing Erlang source of a native: class. `Subprocess` returns a
  # readable stdlib module + a `handle_call` clause map; `Headless` exercises the
  # "source not available" empty state (a `.beam`-only build, `content: nil`).
  def browse_native_source(class, selector \\ nil, side \\ "instance")

  def browse_native_source("Subprocess", selector, side) do
    {:value,
     %{
       "class" => "Subprocess",
       "backing_module" => "beamtalk_subprocess",
       "source_file" => "apps/beamtalk_stdlib/src/beamtalk_subprocess.erl",
       "source_origin" => "stdlib",
       "editable" => false,
       "content" => "handle_call({readLine, []}, From, State) ->\n    {noreply, State}.\n",
       "clauses" => [%{"selector" => "readLine", "line" => 1}],
       # The real op returns the Erlang atom `null` for "no matching clause", which
       # arrives over distribution as `:null` — NOT `nil`. The stub must mirror
       # that so the LiveView's normalisation is actually exercised (BT-2578).
       "selected_clause" =>
         if(selector == "readLine", do: %{"selector" => "readLine", "line" => 1}, else: :null),
       "selected_function" =>
         case {side, selector} do
           {"instance", "readLine"} ->
             %{"name" => "handle_call", "arity" => 3, "line" => 1, "end_line" => 2}

           {"class", "run:"} ->
             %{"name" => "run", "arity" => 1, "line" => 1, "end_line" => 1}

           _ ->
             :null
         end
     }}
  end

  def browse_native_source("Headless", _selector, _side) do
    # `.beam`-only build: the Erlang op returns the `null` atom for the absent
    # source path / content / clause, delivered as `:null` over distribution —
    # mirror it so the empty-state path is exercised on the real wire shape.
    {:value,
     %{
       "class" => "Headless",
       "backing_module" => "beamtalk_headless",
       "source_file" => :null,
       "source_origin" => "stdlib",
       "editable" => false,
       "content" => :null,
       "clauses" => [],
       "selected_clause" => :null,
       "selected_function" => :null
     }}
  end

  def browse_native_source(class, _selector, _side),
    do: {:error, "class `#{class}` is not native-backed"}

  # BT-2648: a loaded package's hand-written native Erlang modules. Returns a
  # dependency module with readable source (openable), a stdlib module, and a
  # `.beam`-only dependency module (not openable — the empty-state path).
  def browse_native_modules do
    {:value,
     [
       %{
         "module" => "beamtalk_http_client",
         "source_file" => "deps/beamtalk_http/native/beamtalk_http_client.erl",
         "package" => "http",
         "source_origin" => "dependency",
         "openable" => true
       },
       %{
         "module" => "beamtalk_http_stripped",
         # `.beam`-only: no readable source → not openable (the `:null` atom is
         # how the Erlang op delivers an absent path over distribution).
         "source_file" => :null,
         "package" => "http",
         "source_origin" => "dependency",
         "openable" => false
       },
       %{
         "module" => "beamtalk_subprocess",
         "source_file" => "apps/beamtalk_stdlib/src/beamtalk_subprocess.erl",
         "package" => "stdlib",
         "source_origin" => "stdlib",
         "openable" => true
       }
       # NOTE: `beamtalk_project_native` (the BT-2670 editable project native) is
       # intentionally NOT listed here — adding a project-origin module would flip
       # the Native browser's default origin filter away from its All fallback,
       # which two BT-2656/BT-2661 list tests assert. The editable native is opened
       # directly by module via `browser_open_native_module` in the BT-2670 tests,
       # which only reads `browse_native_module_source/1`, not this enumeration.
     ]}
    |> unless_failing()
  end

  # BT-2903 (ADR 0108 Phase 8): every loaded package's declared `type`
  # aliases. A project alias, a public dependency alias, and a stdlib alias —
  # deliberately no internal-from-a-dependency row, since the seeding-boundary
  # exclusion (ADR 0108 Implementation) means the real op never returns one;
  # the LiveView layer has nothing to filter and must not attempt to.
  def browse_type_aliases do
    {:value,
     [
       %{
         "name" => "RestartStrategy",
         "expansion" => "#temporary | #transient | #permanent",
         "doc" => "Restart strategy for a supervised child.",
         "source_file" => "src/restart_strategy.bt",
         "internal" => false,
         "package" => "my_app",
         "source_origin" => "project"
       },
       %{
         "name" => "JsonValue",
         "expansion" => "String | Number | Boolean | Nil | List | Dictionary",
         "doc" => :null,
         "source_file" => "src/json_value.bt",
         "internal" => false,
         "package" => "json",
         "source_origin" => "dependency"
       },
       %{
         "name" => "TimeoutMs",
         "expansion" => "Integer",
         "doc" => :null,
         "source_file" => "apps/beamtalk_stdlib/src/timeout.bt",
         "internal" => false,
         "package" => "stdlib",
         "source_origin" => "stdlib"
       },
       # ADR 0164: a parametric, recursive alias (`params` + `recursive`).
       %{
         "name" => "Tree",
         "params" => ["T"],
         "recursive" => true,
         "expansion" => "T | List(Tree(T))",
         "doc" => :null,
         "source_file" => "src/tree.bt",
         "internal" => false,
         "package" => "my_app",
         "source_origin" => "project"
       }
     ]}
    |> shadowed()
    |> unless_failing()
  end

  # BT-3314: the read-only source view for a declared type alias, keyed by
  # `name` (+ `package`, unused by these fixtures since none of the three
  # `browse_type_aliases/0` rows share a name). Mirrors that op's three
  # origins: a project alias (real content), a dependency/stdlib alias (no
  # live path cache — `content: :null`, the honest empty state).
  def browse_alias_source("RestartStrategy", _package) do
    {:value,
     %{
       "name" => "RestartStrategy",
       "package" => "my_app",
       "source_file" => "src/restart_strategy.bt",
       "source_origin" => "project",
       "editable" => false,
       "content" => "type RestartStrategy = #temporary | #transient | #permanent\n"
     }}
  end

  def browse_alias_source("JsonValue", _package) do
    {:value,
     %{
       "name" => "JsonValue",
       "package" => "json",
       "source_file" => "src/json_value.bt",
       "source_origin" => "dependency",
       "editable" => false,
       "content" => :null
     }}
  end

  def browse_alias_source("TimeoutMs", _package) do
    {:value,
     %{
       "name" => "TimeoutMs",
       "package" => "stdlib",
       "source_file" => "apps/beamtalk_stdlib/src/timeout.bt",
       "source_origin" => "stdlib",
       "editable" => false,
       "content" => :null
     }}
  end

  def browse_alias_source(name, _package),
    do: {:error, "type alias `#{name}` not found"}

  # BT-2648: the read-only native pane keyed by a standalone native module.
  # BT-2668: the real `browse_native_module_source` op returns the ABSOLUTE on-disk
  # path (e.g. `/home/.../_build/.../*.erl`), so the stub mirrors that — the
  # LiveView relativises it to `deps/beamtalk_http/native/beamtalk_http_client.erl`
  # for display (never the `/home/...` host path) via `clean_native_path/1`.
  def browse_native_module_source("beamtalk_http_client") do
    {:value,
     %{
       "class" => :null,
       "backing_module" => "beamtalk_http_client",
       "source_file" =>
         "/home/agent/source/proj/_build/default/deps/beamtalk_http/native/beamtalk_http_client.erl",
       "source_origin" => "dependency",
       "editable" => false,
       "content" => "handle_call({get, [Url]}, _From, State) ->\n    {reply, ok, State}.\n",
       "clauses" => [%{"selector" => "get", "line" => 1}],
       "selected_clause" => :null
     }}
  end

  def browse_native_module_source("beamtalk_http_stripped") do
    {:value,
     %{
       "class" => :null,
       "backing_module" => "beamtalk_http_stripped",
       "source_file" => :null,
       "source_origin" => "dependency",
       "editable" => false,
       "content" => :null,
       "clauses" => [],
       "selected_clause" => :null
     }}
  end

  # BT-2659: the backing module of the stubbed native: class `Subprocess`. Lets the
  # "Open native source →" link on the native class-definition tab open the full
  # module `.erl` as a read-only tab (distinct from the inline BT-2578 pane).
  def browse_native_module_source("beamtalk_subprocess") do
    {:value,
     %{
       "class" => :null,
       "backing_module" => "beamtalk_subprocess",
       "source_file" => "apps/beamtalk_stdlib/src/beamtalk_subprocess.erl",
       "source_origin" => "stdlib",
       "editable" => false,
       "content" => "handle_call({spawn, [Cmd]}, _From, State) ->\n    {reply, ok, State}.\n",
       "clauses" => [%{"selector" => "spawn:", "line" => 1}],
       "selected_clause" => :null
     }}
  end

  # BT-2670: a project-owned native module — `editable: true` so the LiveView opens
  # it as an editable tab (the Owner can compile + reload + write-back via
  # `save_native_source/2`). Mirrors the real op: a project-origin module with
  # readable on-disk content advertises `editable`.
  def browse_native_module_source("beamtalk_project_native") do
    {:value,
     %{
       "class" => :null,
       "backing_module" => "beamtalk_project_native",
       "source_file" => "/home/agent/source/proj/native/beamtalk_project_native.erl",
       "source_origin" => "project",
       "editable" => true,
       "content" => "-module(beamtalk_project_native).\n-export([go/0]).\n\ngo() -> ok.\n",
       "clauses" => [],
       "selected_clause" => :null
     }}
  end

  # BT-2732: a native module that backs an actor class via ADR 0056 `native:` +
  # `self delegate` (here `beamtalk_atomic_counter` backs `AtomicCounter`). Opened
  # directly by module so the Callers view can be exercised against a
  # delegate-backed native.
  def browse_native_module_source("beamtalk_atomic_counter") do
    {:value,
     %{
       "class" => :null,
       "backing_module" => "beamtalk_atomic_counter",
       "source_file" => "apps/beamtalk_stdlib/src/beamtalk_atomic_counter.erl",
       "source_origin" => "stdlib",
       "editable" => false,
       "content" =>
         "-module(beamtalk_atomic_counter).\n-export([init/1]).\n\ninit(_) -> {ok, #{}}.\n",
       "clauses" => [],
       "selected_clause" => :null
     }}
  end

  def browse_native_module_source(module),
    do: {:error, "module `#{module}` not found"}

  # BT-3238: the divider-grouped method view. No dividers by default (matching
  # `has_dividers: false`, the every-class-unaffected case); a test seeds a
  # class's category rows via `seed_categories/2`.
  def browse_categories(class) do
    case Map.get(get(:categories) || %{}, class) do
      nil -> {:value, %{"has_dividers" => false, "categories" => []}}
      seeded -> {:value, seeded}
    end
  end

  @doc """
  Test helper (BT-3238): seed `browse_categories/1`'s response for `class`.
  `view` is the raw `%{"has_dividers" => _, "categories" => [...]}` map.
  """
  def seed_categories(class, view) when is_binary(class) and is_map(view) do
    update(:categories, fn map -> Map.put(map || %{}, class, view) end)
  end

  # BT-3238: add/rename a `// === Name ===` section divider. Records the call
  # for assertions and, by default, reports success. A test can force a
  # structured failure via `set_section_save/1`.
  def save_section(class, new_name, opts) do
    record({:save_section, class, new_name, opts})

    case get(:section_save_result) do
      nil -> {:value, %{"class" => class, "source_file" => "src/#{class}.bt", "ok" => true}}
      result -> result
    end
  end

  @doc "Test helper (BT-3238): force the next `save_section/3` result."
  def set_section_save(result), do: put(:section_save_result, result)

  # BT-2670: save (edit → compile → reload → write-back) a project-owned native.
  # Records the call for assertions and, by default, reports a clean compile. A
  # test can force a structured compile error via `set_native_save/1` or model a
  # server-side read-only rejection via the `:error` form. The workspace re-derives
  # project ownership server-side; the stub mirrors the success/error wire shapes.
  def save_native_source(module, source) do
    record({:save_native_source, module, source})

    case get(:native_save_result) do
      nil ->
        {:value, %{"module" => module, "source_file" => "native/#{module}.erl", "ok" => true}}

      result ->
        result
    end
  end

  @doc """
  Test helper (BT-2670): force the next `save_native_source/2` result — a compile
  error (`{:value, %{"errors" => [...]}}`) or a server-side rejection
  (`{:error, reason}`). `nil` (the default) reports a clean compile.
  """
  def set_native_save(result), do: put(:native_save_result, result)

  # ── Navigation ops ───────────────────────────────────────────────────────

  def senders_of(selector),
    do: unless_failing({:value, %{"sites" => Map.get(get(:senders) || %{}, selector, [])}})

  @doc "Test helper: seed the `senders_of/1` rows for a selector, shaped as `set_implementors/2`'s."
  def set_senders(selector, rows) when is_binary(selector) and is_list(rows) do
    update(:senders, fn map -> Map.put(map || %{}, selector, rows) end)
  end

  # BT-2495 / BT-2666: implementor sites for a selector. Empty by default; a test
  # can seed per-selector rows via `set_implementors/2` so the go-to-definition
  # flow (single → open method tab, several → popover, none → no-op flash) can be
  # exercised without a real workspace node.
  def implementors_of(selector) do
    record({:implementors, selector})
    rows = Map.get(get(:implementors) || %{}, selector, [])
    unless_failing({:value, %{"sites" => rows}})
  end

  # BT-4455: go-to-definition's keyword-selector resolver. The stub joins the
  # keyword parts of the (single-line) send around the clicked token, which is
  # enough to drive the LiveView flow; the real recognizer is covered by the
  # Erlang `nav-query` tests.
  def keyword_selector_at(code, context \\ %{}) do
    text = code <> Map.get(context, :suffix, "")

    case Regex.scan(~r/([A-Za-z_][A-Za-z0-9_]*:)(?!=)/, text) do
      [] -> {:value, %{"selector" => nil}}
      parts -> {:value, %{"selector" => parts |> Enum.map(&Enum.at(&1, 1)) |> Enum.join()}}
    end
  end

  @doc """
  Test helper (BT-2666): seed the `implementors_of/1` rows for a selector. Each
  row is a `{class, side, selector}` site map in the `nav-query` shape (`"class"`,
  `"class_side"`, `"method"`, …).
  """
  def set_implementors(selector, rows) when is_binary(selector) and is_list(rows) do
    update(:implementors, fn map -> Map.put(map || %{}, selector, rows) end)
  end

  # BT-2639: the protocol-definition action row. Return canned rows for the known
  # `Printable` protocol so the UI flow (popover render + navigable rows) can be
  # exercised, and empty otherwise. `required_methods` rows are selectors
  # (navigable → Implementors); `conforming_classes` rows are class names
  # (navigable → open class).
  def required_methods_of("Printable") do
    {:value,
     %{
       "sites" => [
         %{
           "class" => "Printable",
           "class_side" => false,
           "method" => "printOn:",
           "line" => nil,
           "source_file" => nil,
           "source_origin" => "stdlib"
         }
       ]
     }}
  end

  def required_methods_of(_protocol), do: {:value, %{"sites" => []}}

  def conforming_classes_of("Printable") do
    {:value,
     %{
       "sites" => [
         %{
           "class" => "Counter",
           "class_side" => false,
           "method" => nil,
           "line" => nil,
           "source_file" => nil,
           "source_origin" => "project"
         }
       ]
     }}
    |> unless_failing()
  end

  def conforming_classes_of(_protocol), do: {:value, %{"sites" => []}}

  # The methods and fields whose types name an alias. Dependencies stand first here,
  # as the workspace answers by name.
  def type_users_of("RestartStrategy") do
    row = %{"class_side" => false, "method" => nil, "field" => nil, "line" => 3}

    {:value,
     %{
       "sites" => [
         Map.merge(row, %{"class" => "HttpClient", "method" => "restart:"}),
         Map.merge(row, %{"class" => "Ledger", "field" => "strategy"}),
         Map.merge(row, %{"class" => "Ledger", "class_side" => true, "method" => "with:"})
       ]
     }}
    |> unless_failing()
  end

  def type_users_of(_name), do: {:value, %{"sites" => []}}

  # BT-2669: the native-module "Callers" view (reverse of "go to native
  # source"). Return canned caller rows for the known `beamtalk_subprocess`
  # module so the UI flow (Callers popover render + navigable rows that open the
  # calling Beamtalk method) can be exercised, and empty otherwise. Rows reuse
  # the senders/implementors site-row shape.
  def callers_of_native_module("beamtalk_subprocess") do
    {:value,
     %{
       "sites" => [
         %{
           "class" => "Subprocess",
           "class_side" => false,
           "method" => "spawn:",
           "line" => 12,
           "source_file" => nil,
           "source_origin" => "stdlib"
         }
       ]
     }}
  end

  # BT-2732: a native module that backs an actor class (`beamtalk_atomic_counter`
  # backs `AtomicCounter`) surfaces that class's ADR 0056 `self delegate` methods
  # as callers — the delegate rows the server-side nav op merges in alongside any
  # explicit FFI callers. Same site-row shape, so the popover renders them like
  # the FFI rows and each opens the delegating Beamtalk method.
  def callers_of_native_module("beamtalk_atomic_counter") do
    {:value,
     %{
       "sites" => [
         %{
           "class" => "AtomicCounter",
           "class_side" => false,
           "method" => "increment",
           "line" => 61,
           "source_file" => nil,
           "source_origin" => "stdlib"
         },
         %{
           "class" => "AtomicCounter",
           "class_side" => false,
           "method" => "incrementBy:",
           "line" => 71,
           "source_file" => nil,
           "source_origin" => "stdlib"
         }
       ]
     }}
  end

  def callers_of_native_module(_module), do: unless_failing({:value, %{"sites" => []}})

  def symbol_index(_scope) do
    if pid = get(:symbols_hold) do
      send(pid, {:symbols_wait, self()})
      receive do: (:go_on -> :ok)
    end

    {:value, %{"classes" => get(:symbols) || []}}
  end

  @doc "Tell `pid` when the names are asked for, and answer once it says `:go_on`."
  def hold_symbols(pid), do: put(:symbols_hold, pid)

  @doc "Test helper: seed the classes `symbol_index/1` answers."
  def set_symbols(classes) when is_list(classes), do: put(:symbols, classes)

  def complete(_pid, code), do: record({:complete, code}) && {:ok, []}

  # BT-2555: live-image hover docs for the CodeMirror editors. The stub returns
  # docs for a known class name so the UI flow can be exercised, and "" otherwise
  # (the no-tooltip path).
  #
  # BT-4344: the op answers Markdown — the `:help` layout as an indented code
  # block, a method's `///` doc-comment as authored. `Fetcher` hovers a method
  # whose doc-comment has an `## Options` section (and author text that must be
  # escaped, not interpreted).
  def hover(pid, code, context \\ %{}) do
    record({:hover, pid, code, context})

    cond do
      String.contains?(code, "Fetcher") ->
        {:ok,
         "    == Fetcher class >> fetch:options: ==\n      fetch: url options: opts\n\n" <>
           "Fetch <b>url</b>.\n\n## Options\n- `timeout` — milliseconds\n- `retries` — count"}

      String.contains?(code, "Counter") ->
        {:ok, "    == Counter < Actor ==\n    The Counter class."}

      true ->
        {:ok, ""}
    end
  end

  # BT-2556/BT-3297: live parse-only diagnostics for the CodeMirror editors'
  # lint source. The stub reports no diagnostics for any buffer (the "clean
  # parse" default); a test driving the squiggle path itself lives in the
  # `:playwright` browser suite (`workspace_browser_test.exs`), which exercises
  # the real compiler — this stub only needs to answer the shape so
  # `BtAttachWeb.Live.SystemBrowser`'s `diagnostics` event has something to
  # dispatch to without a real workspace node.
  def diagnostics(_pid, _code, _mode), do: {:ok, []}

  # BT-7041: a statement on each line, or what `put_statements/1` says. The real
  # rule is the compiler's.
  def statements(_pid, code) do
    case get(:statements) do
      nil -> {:ok, String.split(code, "\n", trim: true)}
      split when is_function(split) -> split.(code)
      reply -> reply
    end
  end

  @doc "Test helper: what every later `statements/2` answers, or a function of the text."
  def put_statements(reply), do: put(:statements, reply)

  # BT-7358: as the fixture says that the workspace and the terminal are tested with.
  @commands Path.expand(
              "../../../../runtime/apps/beamtalk_workspace/test/fixtures/repl_commands.json",
              __DIR__
            )
  @external_resource @commands
  @commands @commands |> File.read!() |> :json.decode()

  def command(line) do
    listed = %{"kind" => "commands", "commands" => @commands["commands"]}

    case get(:command) || Enum.find(@commands["cases"], &(String.trim(&1["line"]) == line)) do
      {:error, _} = error -> error
      _ when line == ":help" -> {:ok, listed}
      %{"answer" => answer} -> {:ok, Map.reject(answer, fn {_, value} -> value == :null end)}
      nil -> raise "repl_commands.json has no case for #{line}"
    end
  end

  @doc "Test helper: the error that every later `command/1` answers."
  def put_command_error(reason), do: put(:command, {:error, reason})

  def erlang_help(module, function),
    do: record({:erlang_help, module, function}) && {:ok, "Erlang module: #{module}\n"}

  # BT-7358: a text that ends in a colon goes on, or what `put_input_finished/1`
  # says. The real rule is the compiler's.
  def input_finished(_pid, code) do
    get(:input_finished) || {:ok, not String.ends_with?(code, ":")}
  end

  @doc "Test helper: what every later `input_finished/2` answers."
  def put_input_finished(reply), do: put(:input_finished, reply)

  # BT-4583: with a `source_path` the stub answers one info diagnostic naming
  # the path, so a LiveView test can see which file the request was scoped to.
  def diagnostics(_pid, _code, _mode, source_path),
    do:
      {:ok,
       [%{"from" => 0, "to" => 0, "severity" => "info", "message" => "scope: " <> source_path}]}

  # ── Structural refactors (BT-5728) ───────────────────────────────────────
  #
  # Each records its structured params (so a test can prove a removal or rename
  # reached its op with the names as values, never an `eval`) and answers a
  # clean success (no ChangeLog warnings).

  def remove_method(class, selector, side, _author \\ "liveview"),
    do: record({:remove_method, class, selector, side}) && {:ok, []}

  def remove_class(class, _author \\ "liveview"),
    do: record({:remove_class, class}) && {:ok, get(:save_warnings) || []}

  def rename_class(class, new_name, _author \\ "liveview"),
    do: record({:rename_class, class, new_name}) && {:ok, []}

  def rename_method(class, selector, new_selector, side, _author \\ "liveview"),
    do: record({:rename_method, class, selector, new_selector, side}) && {:ok, []}

  # BT-3303: a live actor's pid-stats snapshot, keyed by class (mirroring
  # `inspect_value/1` above) so a test can seed real chip values instead of the
  # catch-all `{:ok, %{}}`. Unseeded classes keep that empty default.
  def pid_stats({:beamtalk_object, class, _module, pid} = _term) when is_pid(pid) do
    case Map.get(get(:pid_stats_by_class) || %{}, to_string(class)) do
      nil -> {:ok, %{}}
      {:error, _} = refused -> refused
      stats -> {:ok, stats}
    end
  end

  def pid_stats(_term), do: {:ok, %{}}

  @doc """
  Test helper (BT-3303): seed `pid_stats/1`'s response for a
  `{:beamtalk_object, class, _module, pid}` handle whose class is `class` (a
  string or atom). `stats` is the binary-keyed snapshot map (`status`,
  `queue_depth`, `memory_bytes`, `reductions`, …) the real `pid_stats` op
  returns. Unseeded classes keep the default `{:ok, %{}}`.
  """
  def seed_pid_stats(class, stats) when is_map(stats) do
    update(:pid_stats_by_class, fn map -> Map.put(map || %{}, to_string(class), stats) end)
  end

  @doc """
  Test helper (BT-7386): `pid_stats/1` of an actor of `class` refuses its pid, as the node
  does when the actor has ended, and for a system actor that runs.
  """
  def refuse_pid(class) do
    refused = {:error, %{kind: :unknown_actor, message: "Invalid actor PID: <0.971.0>"}}
    update(:pid_stats_by_class, fn map -> Map.put(map || %{}, to_string(class), refused) end)
  end

  # ── Pure utilities (delegated to real Workspace) ─────────────────────────

  def render_term(value), do: BtAttach.Workspace.render_term(value)
  def render_error(reason), do: BtAttach.Workspace.render_error(reason)
  def format_value(json), do: BtAttach.Workspace.format_value(json)
  def format_flush_summary(summary), do: BtAttach.Workspace.format_flush_summary(summary)
  def inspectable?(term), do: BtAttach.Workspace.inspectable?(term)
  def node_name, do: :stub_node@localhost

  # ── Call recording ───────────────────────────────────────────────────────

  def calls, do: get(:calls)

  @doc "Test helper: reset the recorded call log (BT-2590)."
  def clear_calls, do: put(:calls, [])
end
