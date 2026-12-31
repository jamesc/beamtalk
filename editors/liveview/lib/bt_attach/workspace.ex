# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Workspace do
  @moduledoc """
  Attach-topology client for a running Beamtalk workspace BEAM node.

  This is the entire surface the Phoenix side needs to talk to the workspace:
  it joins the workspace's Erlang distribution mesh with the shared cookie,
  then drives the workspace via `:rpc` and native cross-node message passing.

  Topology (BT-2394): **Attach** — Phoenix runs as its own BEAM node and
  connects to the workspace node over Erlang distribution, the same way
  Livebook attaches to a remote node. No new wire protocol: we reuse the exact
  same curated op layer the WebSocket handler (`beamtalk_ws_handler`) calls.

  ## Term contract, not JSON (BT-2399)

  Eval goes through the term-returning op-layer seam
  (`beamtalk_repl_ops:request/3`), which returns a live Erlang term
  (`op_result()`), *not* the JSON the browser receives. Over distribution that
  means `Counter spawn` hands back a real, messageable remote pid wrapped in a
  `{:beamtalk_object, class, module, pid}` tuple, not a flattened display
  string. JSON encoding stays at the WebSocket transport edge only. See
  `docs/development/repl-op-term-contract.md`.

  Display (`render_term/1`) is a *separate* concern from the data path: it
  reuses the workspace's own formatter (`beamtalk_repl_ops:render/2`) — the
  same one the browser WebSocket protocol uses — so the LiveView shows
  byte-identical values to the Phase-1 browser workspace, surface-consistent for
  free, while `eval/2` still returns the live term.

  ## Subscriptions (BT-2399 facade)

  Transcript (and the other live push streams) are subscribed through the stable
  `beamtalk_repl_subscriptions` facade rather than by casting
  `{subscribe, self()}` tuples at gen_servers (which is what the BT-2394 spike
  did as a shortcut). Because the LiveView pid is location-transparent over
  distribution, the facade's explicit-pid form registers the LiveView's own pid
  and the workspace pushes `{:transcript_output, text}` messages to it directly.

  Configuration comes from the environment so this stays decoupled from the
  workspace's own config:

    * `BT_WORKSPACE_NODE`        — e.g. `beamtalk_workspace_spike@localhost`
    * `BT_WORKSPACE_COOKIE_FILE` — path of a file holding the workspace
      cookie, normally the workspace's own `~/.beamtalk/workspaces/<id>/cookie`
      (what `bin/server <id>` and the desktop broker pass), or a mounted
      secret such as `/run/secrets/bt_cookie`
    * `BT_WORKSPACE_COOKIE`      — the cookie itself; still accepted for
      deployments that provision it this way, but the application moves it out
      of the OS environment when it starts, so no process it starts inherits it
      (BT-5730); processes started before the application (the release
      scripts) still see it. Prefer the file.

  ## Self node name (ADR 0097 Implementation §1a)

  `ensure_distributed/0` self-assigns this front's own distribution sname.
  With no `BT_ATTACH_NODE_SUFFIX` set, it falls back to today's
  `bt_attach_<unique_integer>@localhost` — fine for the single-workspace
  `just web` flow, where at most one front runs per dev machine. The desktop
  broker (BT-2985) sets `BT_ATTACH_NODE_SUFFIX` to the workspace id so a crash
  → respawn or a second window re-derives a related name; per-process entropy
  (the OS pid) is *always* appended on top of that id so two separate front
  processes attached to the **same** workspace can never collide on epmd —
  an id-only seed would collide deterministically in exactly that scenario.

  ## Short names over plain TCP only (BT-5729)

  This front starts its own distribution with short names over plain TCP on
  this host (`dist_start_options/0`), so it can only reach a node whose name
  is `name@host` with a short host part. A node started with a long name
  (`-name name@host.example.com` or `name@10.0.0.5`) cannot be reached that
  way, and every `RELEASE_DISTRIBUTION=tls` release is such a node: its
  `RELEASE_HOST` must be fully qualified or an IP address (ADR 0126 §9 item 2).
  `connect/0` refuses such a target before starting distribution, with
  `{:error, {:long_name_target, node}}` (`describe_connect_error/1` words it,
  `readiness/0` reports it too), rather than failing the handshake later as a
  misleading bad cookie. Attaching to a TLS node is not supported; use the
  release's own `remote_console` there. The refusal applies only while this
  front is not distributed yet or runs with short names: a front an operator
  started with long names (`RELEASE_DISTRIBUTION=name`) can still reach a
  long-named plain-TCP workspace, so it is not refused.

  ## Readiness handshake (ADR 0097 Implementation §1c)

  `readiness/0` is the RPC target behind the desktop-attach `GET /readiness`
  endpoint: it forces `connect/0` plus one cheap call (the `info` operation's
  version report, BT-2991, BT-5204) and distinguishes *why* an unreachable workspace failed —
  `:epmd_absent` (this node couldn't even publish itself to the local epmd),
  `:bad_cookie` (epmd knows the target node but the dist handshake was
  rejected), `:workspace_too_old` (the workspace answers but lacks the operation
  layer, BT-5206), or `:dead_workspace` (epmd has no record of the target node at
  all) — so the broker can surface a precise error before opening a window,
  and the version report lets it warn/refuse on a runtime/protocol mismatch.
  """

  alias BtAttach.Agent.Turns

  require Logger

  @default_epmd_port 4369

  # Every call into the workspace is bounded (BT-5081): `:rpc.call/4` waits
  # forever, so one hung workspace call froze the whole LiveView process.
  # `:erpc.call/5` takes a timeout; we fold its exceptions back into the
  # `{:badrpc, reason}` shape every caller already matches on, so a timeout
  # surfaces as `{:unreachable, :timeout}` like any other unreachable reply.
  #
  # Timeout tiers, chosen from what the call does:
  #   * `@rpc_timeout` (10 s)       — protocol decode, subscribe, pid probes and
  #     other reads: each is a single in-memory lookup on the workspace; 10 s is
  #     far above a healthy round-trip yet short enough that a wedged
  #     workspace shows an error quickly.
  #   * `@rpc_interactive_timeout` (5 s) — completion / hover: keystroke-driven,
  #     a late answer is worthless, so fail fast.
  #   * `@rpc_long_timeout` (60 s)  — compile / load / reload / flush / git /
  #     test-discovery: real work (erlc, file IO, `git`) that is bounded but
  #     slower than a lookup.
  #   * `@rpc_eval_timeout` (35 s) — evaluating code. The runtime itself caps an
  #     eval at 30 s (`beamtalk_repl_shell:eval/2` is a
  #     `gen_server:call(…, 30000)`), so 35 s lets that bound fire first and
  #     report a timeout, with a little slack for the distribution round-trip;
  #     a larger value here would never be reached. Evals the user typed run off
  #     the LiveView process (so the tab stays usable and Stop can interrupt
  #     them sooner); a timed-out eval is interrupted so the runaway worker does
  #     not keep the session busy.
  @rpc_timeout 10_000
  @rpc_interactive_timeout 5_000
  # The conversation with the agent waits for it, and pages wait for the conversation. Also
  # for what a page asks as it opens and can do without.
  @rpc_lend_timeout 3_000
  @rpc_long_timeout 60_000
  @rpc_eval_timeout 35_000
  # BT-5129: a whole test run is bounded by the suite, not by a lookup; the old
  # unbounded call became a 60 s cut-off. Runs are off-process (`tests_running`).
  @rpc_test_run_timeout 600_000

  @doc "The timeout (ms) an eval's workspace call waits."
  def rpc_eval_timeout, do: @rpc_eval_timeout

  @doc """
  Interrupt the evaluation running in `session_pid` (the Workspace panel's Stop
  control). Idempotent: with no eval running the runtime replies `:ok`. The
  call goes to the session gen_server, which stays responsive while its eval
  worker runs, so it works mid-eval.
  """
  def interrupt(session_pid) when is_pid(session_pid) do
    case dispatch_simple("interrupt", %{}, session_pid) do
      {:status, :ok} -> :ok
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc "The configured workspace node name as an atom."
  def node_name do
    System.get_env("BT_WORKSPACE_NODE", "beamtalk_workspace_spike@localhost")
    |> String.to_atom()
  end

  @doc """
  Ensure this Phoenix node is distributed, shares the workspace cookie, and is
  connected to the workspace node. Idempotent — safe to call on every mount.

  Returns `:ok`, or `{:error, {:long_name_target, node}}` if the target node
  has a long name and this front is not distributed yet or uses short names,
  so cannot reach it, such as a `RELEASE_DISTRIBUTION=tls` release (BT-5729;
  checked first, so nothing is started or sent), `{:error, :epmd_absent}` if this node could not even
  publish itself to the local epmd (ADR 0097 Implementation §1c),
  `{:error, {:cookie_unreadable, path, reason}}` if `BT_WORKSPACE_COOKIE_FILE`
  names a file that cannot be read or is empty (BT-5730), or
  `{:error, {:connect_failed, node, reason}}` if distribution started fine but
  the target workspace node didn't accept the connection.
  """
  def connect do
    target = node_name()

    if long_name_node?(target) and not long_names_self?() do
      {:error, {:long_name_target, target}}
    else
      with :ok <- ensure_distributed(),
           :ok <- set_cookie() do
        case Node.connect(target) do
          true -> :ok
          reason -> {:error, {:connect_failed, target, reason}}
        end
      end
    end
  end

  @doc """
  Whether `node`'s host part is a long name: fully qualified (it has a `.`,
  which an IPv4 address also has) or an IPv6 address (it has a `:`). This
  front, a short-names node, cannot connect to such a node, and every
  `RELEASE_DISTRIBUTION=tls` release node is one (BT-5729).
  """
  @spec long_name_node?(node()) :: boolean()
  def long_name_node?(node) when is_atom(node) do
    case String.split(Atom.to_string(node), "@", parts: 2) do
      [_name, host] -> String.contains?(host, [".", ":"])
      _ -> false
    end
  end

  # Whether this node already runs distribution with long names
  # (`:net_kernel.longnames/0` is `true`; it is `false` for short names and
  # `:ignored` when distribution is off, in which case `ensure_distributed/0`
  # would start short names).
  defp long_names_self?, do: Node.alive?() and :net_kernel.longnames() == true

  @doc """
  A sentence for the user explaining a `connect/0` error. The long-name case
  says why the front cannot attach and what to do instead; others fall back
  to `inspect/1` of the reason.
  """
  @spec describe_connect_error(term()) :: String.t()
  def describe_connect_error({:long_name_target, node}) do
    "#{node} uses a long node name (as every RELEASE_DISTRIBUTION=tls release does). " <>
      "This attach front connects only with short names over plain TCP distribution " <>
      "on this host, so it cannot attach to that node. Attach to a workspace on this " <>
      "host, or use the release's own `remote_console` for a TLS-distributed node."
  end

  def describe_connect_error(reason), do: inspect(reason)

  @doc """
  Full connectivity check for the desktop-attach `/readiness` endpoint (ADR
  0097 Implementation §1c). Calls `connect/0` (rather than re-implementing its
  steps, so the two can never drift) plus one cheap RPC — the workspace's
  version report (the `info` operation, BT-2991, BT-5204) — and classifies failure
  into the taxonomy the endpoint surfaces:

    * `{:error, :epmd_absent}`   — no local dist name server to publish to.
    * `{:error, :bad_cookie}`    — epmd knows the target node; dist handshake
                                   rejected (mismatched cookie).
    * `{:error, :cookie_unreadable}` — `BT_WORKSPACE_COOKIE_FILE` names a file
                                   this front cannot read, or an empty one
                                   (BT-5730); nothing was sent to the workspace.
    * `{:error, {:long_name_target, node}}` — `BT_WORKSPACE_NODE` (`node`) has
                                   a long name, such as a `RELEASE_DISTRIBUTION=tls`
                                   release, which this short-names, plain-TCP
                                   front cannot reach (BT-5729); nothing was
                                   started or sent.
    * `{:error, :workspace_too_old}` — the workspace is running but predates the
                                    operation layer this front calls
                                    (`beamtalk_repl_ops:request/3` is `undef`, or
                                    the `info` op is unknown), so no other call
                                    would work either (BT-5206). Restart it from a
                                    Beamtalk install that matches this front.
    * `{:error, :dead_workspace}` — epmd has no record of the target node, the
                                    workspace died between connect and RPC, or
                                    (the rare `:ignored` case) this node's own
                                    distribution unexpectedly went away between
                                    `connect/0`'s two internal calls — a local
                                    dist failure, not the target's epmd being
                                    absent, so it is *not* reported as
                                    `:epmd_absent`.

  Returns `{:ok, version_report}` (the `info` operation's `version`) on success.
  """
  def readiness do
    case connect() do
      :ok ->
        readiness_rpc()

      {:error, :epmd_absent} = err ->
        err

      {:error, {:cookie_unreadable, _path, _reason}} ->
        {:error, :cookie_unreadable}

      {:error, {:long_name_target, _node}} = err ->
        err

      {:error, {:connect_failed, node, false}} ->
        {:error, classify_unreachable(node)}

      {:error, {:connect_failed, _node, :ignored}} ->
        # :ignored means this node's own dist went away, not the workspace's —
        # see the taxonomy doc above. No better bucket exists, so it's folded
        # into :dead_workspace.
        {:error, :dead_workspace}
    end
  end

  @doc """
  Create a fresh, workspace-supervised REPL session. Each LiveView mount gets
  its own session, so two browser tabs have isolated bindings (proven in the
  BT-2394 spike: tab1 `x = 100`, tab2 `x = 999`). Session state — bindings and
  loaded classes — persists across evals within the session for the lifetime of
  the LiveView process.

  Returns the remote session pid, or `{:error, reason}`.
  """
  def start_session(session_id) when is_binary(session_id) do
    start_session(session_id, %{kind: "liveview"})
  end

  @doc """
  Create a fresh session carrying origin/debug metadata.

  `meta` is a map surfaced by `Workspace sessions` / `Session info` on the
  workspace side; the LiveView passes `kind: "liveview"` plus, where known, the
  Phoenix `node` and authenticated `user`, so an operator can see which front
  (and which user) opened a session. The `kind` is normalised on the workspace
  side, so an unexpected value is harmless.
  """
  def start_session(session_id, meta) when is_binary(session_id) and is_map(meta) do
    case rpc(:beamtalk_repl_ops, :start_session, [session_id, meta]) do
      {:ok, pid} when is_pid(pid) -> pid
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      {:error, reason} -> {:error, reason}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Attach `client_pid` (the LiveView process) to `session_pid` on the workspace
  (BT-5081, BT-5012 lifecycle).

  The workspace session monitors the client: while one is attached it never
  idles out, and when the last goes away (the front crashed, or was SIGKILLed
  by the desktop shell and so never ran `terminate/2`) the session counts as
  *detached* and the workspace's idle reaping covers it. Without this the
  runtime treats a never-attached session as permanently active, so a killed
  front's sessions leaked and could block workspace idle shutdown.
  """
  def attach_session(session_pid, client_pid) when is_pid(session_pid) and is_pid(client_pid) do
    case rpc(:beamtalk_repl_ops, :attach_session, [session_pid, client_pid]) do
      :ok -> :ok
      # BT-5084: `attach` is a call; `gone` means the session stopped (its idle
      # period ran out) between the caller finding it and attaching.
      :gone -> {:error, :gone}
      # BT-5129: a busy shell timed out answering; it is alive, so the caller
      # must not treat it as gone and discard the live session.
      :timeout -> {:error, :timeout}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Stop a workspace-supervised session started by `start_session/1`.

  The session is owned by the workspace's `beamtalk_session_sup`, so it does not
  go away just because the LiveView process exits; we must ask the workspace to
  terminate it or it leaks one orphaned session per mount/reconnect. Goes
  through the `close` operation (BT-5199) — the same runtime path VS Code and
  the CLI REPL use — dispatched with `session_pid` as the session to close.
  Idempotent and best-effort: a session that is already gone still answers
  `:ok`, and an unreachable workspace returns `{:error, {:unreachable, _}}` —
  non-fatal at the call site (the LiveView is terminating anyway).
  """
  def close_session(session_pid) when is_pid(session_pid) do
    case dispatch_simple("close", %{}, session_pid) do
      {:status, :ok} -> :ok
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Kill the actor behind the inspected `term` through the `kill` operation
  (BT-5199) — the Inspector's "Kill actor" action. Answers `:ok`, or
  `{:error, reason}`: a `#beamtalk_error{}` when the workspace refuses (a
  system actor such as `Transcript`, an actor that already stopped),
  `{:error, :not_inspectable}` for a term that is not a pid-backed object.
  """
  def kill_actor({:beamtalk_object, _class, _module, pid} = _term) when is_pid(pid) do
    # The op takes the live pid itself: no client-side `pid_to_list`.
    case dispatch_simple("kill", %{"actor" => pid}) do
      {:status, :ok} -> :ok
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  def kill_actor(_term), do: {:error, :not_inspectable}

  @doc """
  What stopping the actor behind `term` would do: the `name` it is registered under,
  the `supervisor` it is a child of, and whether that `starts_again` (`nil` when the
  supervisor did not say).
  """
  def supervision({:beamtalk_object, _class, _module, pid}) when is_pid(pid) do
    case dispatch_simple("process-info", %{"pid" => pid, "supervision" => true}) do
      {:value, %{"supervisor" => supervisor, "startsAgain" => again} = info} ->
        name = info["registeredName"]

        {:ok,
         %{
           name: if(is_binary(name), do: name),
           supervisor: if(is_binary(supervisor), do: supervisor),
           starts_again: if(is_boolean(again), do: again)
         }}

      {:value, %{"alive" => false}} ->
        {:error, :not_inspectable}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  def supervision(_term), do: {:error, :not_inspectable}

  @doc """
  List the running actors through the `actors` operation (BT-5199): one map per
  actor (`pid`, `class`, `module`, `spawned_at`, and `system` for a
  runtime-started one), plus `pid_text`, the pid as the workspace node prints
  it (`<0.123.0>`, the form every other surface shows; the operation supplies
  it), `queue_depth`, the messages that wait for it, and `doing`, the function
  it is in, or `null` while it only waits for a message. Answers `{:ok, actors}` or `{:error, reason}`.
  """
  def actors, do: actors_reply(dispatch_simple("actors", %{}))

  @doc "`actors/0` for a page that can do without: it waits 3 s at most."
  def actors_soon,
    do: actors_reply(request_op("actors", %{}, self(), @rpc_lend_timeout))

  defp actors_reply({:actors, actors}) when is_list(actors), do: {:ok, actors}
  defp actors_reply({:error, reason}), do: {:error, reason}
  defp actors_reply({:badrpc, reason}), do: {:error, {:unreachable, reason}}
  defp actors_reply(other), do: {:error, {:unexpected_reply, other}}

  @doc """
  Check whether a workspace session pid is still alive (BT-2410 Wave 4).

  Used by the resume path: before re-binding a reconnecting LiveView to a session
  the Phoenix-side registry still remembers, we confirm the remote session
  process actually exists — the workspace could have restarted between the
  disconnect and the reconnect, leaving the registry entry stale.

  Answered on the workspace node by `beamtalk_repl_ops:session_alive/1`
  (BT-5202), where the pid is local: one check of the session supervisor's
  children that does not depend on any other session answering. Returns a
  boolean; an unreachable workspace counts as not-alive (resume falls back to a
  fresh session).
  """
  def session_alive?(session_pid) when is_pid(session_pid) do
    case rpc(:beamtalk_repl_ops, :session_alive, [session_pid]) do
      alive when is_boolean(alive) -> alive
      _ -> false
    end
  end

  @doc """
  Evaluate a Beamtalk expression in `session_pid` through the curated op layer's
  term-returning seam (`beamtalk_repl_ops:request/3`, BT-2399).

  Returns the **live Erlang term** the workspace produced — no JSON. The term
  contract is the only coupling between Phoenix and the workspace:

    * success → `{:ok, term, output, warnings}`
    * error   → `{:error, reason_term, output, warnings}` where `reason_term` is
      the structured `#beamtalk_error{}` record (a tuple tagged `:beamtalk_error`,
      so no shared `.hrl` is needed)

  `output` is captured stdout (`String.t/0`) and `warnings` is a list of
  `%{message: String.t(), hint: String.t() | nil}` maps: the compiler's warning
  message and, kept as its own field (BT-4449), the diagnostic's hint (e.g.
  `"missing: class defaultPort"`). Warnings the runtime raises itself (class
  collisions) arrive as plain binaries and get `hint: nil`.

  > #### Connected exit (BT-2688) {: .info}
  > A `Program exit:` in this connected session makes the op layer return a
  > `{:script_exit, code, output, warnings}` term. It is **not consumed here yet**
  > — it falls through to `{:error, {:unexpected_reply, _}, …}` below — matching
  > the protocol field doc ("no consumer reads it yet"). Wiring this shape into a
  > clean exit-code surface is part of **BT-2691** (connected-mode `beamtalk run`);
  > add a `{:script_exit, …}` arm here when that lands.
  """
  def eval(session_pid, expression) when is_pid(session_pid) and is_binary(expression) do
    case dispatch_eval(session_pid, expression) do
      {:ok, value, output, warnings} ->
        {:ok, value, to_string(output), Enum.map(warnings, &normalize_warning/1)}

      # Term contract: eval may attach captured output + warnings to an error.
      {:error, reason, output, warnings} ->
        {:error, reason, to_string(output), Enum.map(warnings, &normalize_warning/1)}

      {:error, reason} ->
        {:error, reason, "", []}

      {:badrpc, reason} ->
        {:error, {:unreachable, eval_timeout_reason(reason)}, "", []}

      # The op contract is a small tagged union; treat anything else as a data
      # error rather than letting a CaseClauseError crash the LiveView.
      other ->
        {:error, {:unexpected_reply, other}, "", []}
    end
  end

  # The runtime's own 30 s eval call times out inside the remote process, which
  # `:erpc` reports as an exit carrying `{:timeout, _}` rather than its own
  # `:timeout`. Fold both into `:timeout` so the caller sees one shape and knows
  # to interrupt the still-running worker.
  defp eval_timeout_reason({:EXIT, {:timeout, _}}), do: :timeout
  defp eval_timeout_reason(reason), do: reason

  # A workspace warning is a compiler-port `#{message, hint?}` map (BT-4449) or
  # a runtime-raised plain binary; both become one `%{message, hint}` shape.
  defp normalize_warning(%{message: message} = warning) do
    %{message: to_string(message), hint: warning |> Map.get(:hint) |> optional_string()}
  end

  defp normalize_warning(message), do: %{message: to_string(message), hint: nil}

  defp optional_string(nil), do: nil
  defp optional_string(value), do: to_string(value)

  # ── browse-surface: reading the code (ADR 0096, BT-2488) ──────

  @doc """
  List every class in scope as `ClassRow`s
  (ADR 0096 op 1, `browse-classes`). Each row carries `name`, `superclass`,
  `category`, first-line `comment`, `sealed`/`abstract`/`internal`,
  `source_file`, and `origin` (`both` | `static` | `runtime` — the image/disk
  divergence tag, never merged away).

  Returns the live `{:value, rows}` term verbatim — the rows are already a
  wire-shaped JSON value, so no JSON crosses the Attach path here either.
  Returns `{:error, reason}` on a dispatch failure.
  """
  @spec browse_classes() :: {:value, term()} | {:error, term()}
  def browse_classes, do: dispatch_browse("browse-classes", %{})

  @doc """
  Return the selectors of `class`/`side` grouped by protocol for the System
  Browser protocol + selector panes (ADR 0096 op 2, `browse-protocols`). `side`
  is `"instance"` | `"class"`. Each selector row carries `line`,
  `source_status` (xref tag — `indexed` | `synthetic` | `unindexed_runtime_fun`),
  and `origin`. An unknown class / bad side comes back as a structured
  `#beamtalk_error{}` (`{:error, reason}`).
  """
  @spec browse_protocols(String.t(), String.t()) :: {:value, term()} | {:error, term()}
  def browse_protocols(class, side) when is_binary(class) and is_binary(side),
    do: dispatch_browse("browse-protocols", %{"class" => class, "side" => side})

  @doc """
  Return one method's image-accurate source for the method-source
  pane (ADR 0096 op 3, `browse-method-source`). The result carries `source`
  (`null` for a sourceless runtime method), `source_status`, `origin`, and
  `disk_differs` (`true` when the live/patched body differs from the static/disk
  source — an unflushed `>>` patch; `null` when there is no static source to
  compare). `{:error, reason}` for an unknown class.
  """
  @spec browse_method_source(String.t(), String.t(), String.t()) ::
          {:value, term()} | {:error, term()}
  def browse_method_source(class, side, selector)
      when is_binary(class) and is_binary(side) and is_binary(selector) do
    dispatch_browse("browse-method-source", %{
      "class" => class,
      "side" => side,
      "selector" => selector
    })
  end

  @doc """
  Return `class`'s definition for the page of the class
  (ADR 0096 op 4, `browse-class-definition`): the class header `definition`
  (`null` for a file-less ClassBuilder class), `state` slots (name + default,
  field reflection — no user code), full `comment`, `origin`, and
  `disk_differs`. `{:error, reason}` for an unknown class.
  """
  @spec browse_class_definition(String.t()) :: {:value, term()} | {:error, term()}
  def browse_class_definition(class) when is_binary(class),
    do: dispatch_browse("browse-class-definition", %{"class" => class})

  @doc """
  Return `class`'s methods grouped by `// === Name ===` section-divider
  category for its grouped methods (BT-3238,
  `browse-categories`) — the same shared, canonical divider recognizer
  (`source_analysis::method_category::categorize_methods`) the LSP's
  `documentSymbol` outline already uses (BT-2601), read fresh from the
  class's on-disk `.bt` source.

  The result carries `has_dividers` (`false` when the class has no dividers
  at all, or no on-disk source to read — the gate callers use to fall back to
  the existing flat/protocol-grouped rendering, matching the LSP's own gate)
  and `categories`: a list of `%{"name" => name_or_nil, "methods" =>
  [%{"selector" => _, "side" => "instance" | "class"}]}` maps in source
  order, with `name == nil` for the implicit leading group (methods before
  the first divider). `{:error, reason}` for an unknown class.
  """
  @spec browse_categories(String.t()) :: {:value, term()} | {:error, term()}
  def browse_categories(class) when is_binary(class),
    do: dispatch_browse("browse-categories", %{"class" => class})

  @doc """
  Return the backing Erlang source of a `native:` class for the IDE's
  read-only native pane (BT-2578, `browse-native-source`). The result carries
  `backing_module`, `source_file` (`null` when the `.erl` is not shipped),
  `source_origin`, `editable` (`project` ⇒ `true`), `content` (`null` =
  "source not available"), and a best-effort `handle_call` clause line-map
  (`clauses`). When `selector` is given, `selected_clause` points at the matching
  clause (or `null` — the delegate's work may live in `handle_info`), and
  `selected_function` (`name`, `arity`, `line`, `end_line`) at the Erlang code that the
  method on `side` runs, a `handle_call` clause or not. A non-native
  class comes back as a structured `#beamtalk_error{}` (`{:error, reason}`).
  """
  @spec browse_native_source(String.t(), String.t() | nil, String.t()) ::
          {:value, term()} | {:error, term()}
  def browse_native_source(class, selector \\ nil, side \\ "instance")

  def browse_native_source(class, nil, _side) when is_binary(class),
    do: dispatch_browse("browse-native-source", %{"class" => class})

  def browse_native_source(class, selector, side)
      when is_binary(class) and is_binary(selector) and is_binary(side),
      do:
        dispatch_browse("browse-native-source", %{
          "class" => class,
          "selector" => selector,
          "side" => side
        })

  @doc """
  Return the Erlang source of a standalone native `module` for the System
  Browser's read-only native pane (BT-2648). Unlike `browse_native_source/2`
  (which resolves a `native:` class's backing module), this keys directly on a
  loaded native module surfaced by `browse_native_modules/0` — a dependency's
  hand-written `.erl` with no Beamtalk class to back it. Same result shape as
  `browse_native_source/2` (`backing_module`, `source_file`, `source_origin`,
  `content` = `null` when not shipped, `clauses`); `class` is `null`. An unknown
  module comes back as a structured `#beamtalk_error{}` (`{:error, reason}`).
  """
  @spec browse_native_module_source(String.t()) :: {:value, term()} | {:error, term()}
  def browse_native_module_source(module) when is_binary(module),
    do: dispatch_browse("browse-native-source", %{"module" => module})

  @doc """
  List a loaded package's hand-written native Erlang modules for the System
  Browser's native-modules section (BT-2648, `browse-native-modules`). Each row
  carries `module`, `source_file` (`null` when no readable `.erl` — not
  openable), `package`, `source_origin` (`project`/`dependency`/`stdlib`), and
  `openable`. The auto-generated `bt@{pkg}@{class}` class facades are excluded —
  those are already in `browse_classes/0`. Returns the live `{:value, rows}` term
  verbatim; `{:error, reason}` on a dispatch failure.
  """
  @spec browse_native_modules() :: {:value, term()} | {:error, term()}
  def browse_native_modules, do: dispatch_browse("browse-native-modules", %{})

  @doc """
  List every loaded package's declared `type` aliases for the IDE's
  "Type Aliases" section (ADR 0108 Phase 8, BT-2903, `browse-type-aliases`).
  Each row carries `name`, `expansion` (the alias's right-hand side, rendered
  to Beamtalk display form), `doc` (`null` when undocumented), `source_file`,
  `internal`, `package`, and `source_origin` (`project`/`dependency`/`stdlib`).

  Aliases erase entirely at compile time (no BEAM module, no live process) —
  unlike `browse_classes/0`, there is nothing live to reflect on, so rows come
  from each package's compiled `.app`-file metadata instead. A dependency's
  `internal` alias is excluded at the seeding boundary (never returned as a
  row at all — ADR 0108 Implementation), mirroring how `internal` classes are
  never resolvable cross-package; it is not filtered client-side.

  Returns the live `{:value, rows}` term verbatim; `{:error, reason}` on a
  dispatch failure.
  """
  @spec browse_type_aliases() :: {:value, term()} | {:error, term()}
  def browse_type_aliases, do: dispatch_browse("browse-type-aliases", %{})

  @doc """
  Return the read-only source of a declared type alias for the System
  Browser's "Type Aliases" panel (BT-3314, `browse-alias-source`). Keyed by
  `name` and (since aliases are not deduped across packages —
  `browse_type_aliases/0`'s no-dedupe note) an optional `package` to
  disambiguate a same-named alias declared by more than one package.

  Unlike `browse_native_source/2`, a `type Name = ...` declaration produces
  no BEAM module (aliases erase entirely at compile time), so there is no
  compiled-module path to recover an absolute file location from at read
  time. Project-owned aliases resolve against the workspace's own recorded
  project root; stdlib/dependency aliases have no such live path cache (a
  build-time-only concept) and degrade to `content: null` — the same honest
  "source not available" empty state `browse_native_source/2` uses for a
  `.beam`-only module. `editable` is always `false` (read-only, no save op
  exists). An unknown alias name/package pair comes back as a structured
  `#beamtalk_error{}`.
  """
  @spec browse_alias_source(String.t(), String.t() | nil) :: {:value, term()} | {:error, term()}
  def browse_alias_source(name, package \\ nil)

  def browse_alias_source(name, nil) when is_binary(name),
    do: dispatch_browse("browse-alias-source", %{"name" => name})

  def browse_alias_source(name, package) when is_binary(name) and is_binary(package),
    do: dispatch_browse("browse-alias-source", %{"name" => name, "package" => package})

  # ── navigation-surface: senders/implementors + symbol index ─────────────────
  #
  # BT-2495: two navigation aids ride the SAME term-returning
  # read ops the LSP/MCP navigation channel already exposes (ADR 0096 thin facade,
  # no new runtime work) — `nav-query` (senders/implementors call sites, backed by
  # the maintained `beamtalk_xref` index, BT-2201/BT-2239) and `nav-symbols` (the
  # bulk class+method outline, BT-2244). Both go through `dispatch_browse/2`, so a
  # `{:badrpc, :nodedown}` degrades to `{:error, {:unreachable, _}}` like every
  # other Attach read, and the `{:value, _}` rows arrive live (no JSON edge).

  @doc """
  Return the call sites that **send** `selector` (`nav-query` `kind=senders`,
  BT-2495) — the Senders popover's data source. Each row in the `"sites"` list
  carries `class`, `class_side`, `method`, `line`, and `source_file`
  (`null` for a sourceless class). Backed by the `beamtalk_xref` index, so an
  unknown selector resolves to an empty site list, not an error.

  Returns the live `{:value, %{"sites" => rows}}` term verbatim, or
  `{:error, reason}` on a dispatch failure.
  """
  @spec senders_of(String.t()) :: {:value, term()} | {:error, term()}
  def senders_of(selector) when is_binary(selector),
    do: dispatch_browse("nav-query", %{"kind" => "senders", "selector" => selector})

  @doc """
  Return the classes that **implement** `selector` (`nav-query`
  `kind=implementors`, BT-2495) — the Implementors popover's data source. One row
  per implementing class/metaclass in `"sites"` (`class`, `class_side`, `method`,
  `line`, `source_file`). Like `senders_of/1`, an unknown selector yields an
  empty list rather than an error.
  """
  @spec implementors_of(String.t()) :: {:value, term()} | {:error, term()}
  def implementors_of(selector) when is_binary(selector),
    do: dispatch_browse("nav-query", %{"kind" => "implementors", "selector" => selector})

  @doc """
  Return the full keyword selector of the send whose keyword part ends `code`
  (`nav-query` `kind=keyword_selector`, BT-4455) — go-to-definition's resolver.
  `context` carries the same editor text the `hover` op takes: `:before`, `:suffix`
  (both default `""`). The op runs the **same** recognizer as hover
  (`beamtalk_repl_editor_context:keyword_send_at/3`), so the two cannot drift.

  Returns the live `{:value, %{"selector" => selector | nil}}` term verbatim
  (`nil` when no send resolves), or `{:error, reason}` on a dispatch failure.
  """
  @spec keyword_selector_at(String.t(), %{optional(:before | :suffix) => String.t()}) ::
          {:value, term()} | {:error, term()}
  def keyword_selector_at(code, context \\ %{}) when is_binary(code) and is_map(context),
    do:
      dispatch_browse("nav-query", %{
        "kind" => "keyword_selector",
        "code" => code,
        "before" => Map.get(context, :before, ""),
        "suffix" => Map.get(context, :suffix, "")
      })

  @doc """
  Return the **conforming classes** of a protocol (`nav-query`
  `kind=conforming_classes`, BT-2639). `protocol` is the protocol name. Each `"sites"` row carries `class` (a conforming class),
  `class_side` (`false`), `method` (`null` — a class, not a selector), and
  `source_file`. Conformance is structural (BT-1611): an unknown / non-protocol name yields an empty list rather than an error.
  """
  @spec conforming_classes_of(String.t()) :: {:value, term()} | {:error, term()}
  def conforming_classes_of(protocol) when is_binary(protocol),
    do: dispatch_browse("nav-query", %{"kind" => "conforming_classes", "class" => protocol})

  @doc """
  Return the methods and fields that have a type with `name` in it (`nav-query`
  `kind=type_users`), `name` being that of a type alias or a class. A `"sites"` row of a
  method is as for `senders_of/1`; a row of a field has `field`, and its `method` is `null`.
  """
  @spec type_users_of(String.t()) :: {:value, term()} | {:error, term()}
  def type_users_of(name) when is_binary(name),
    do: dispatch_browse("nav-query", %{"kind" => "type_users", "class" => name})

  @doc """
  Return the Beamtalk methods that **call** native (Erlang) module `module`
  (`nav-query` `kind=callers_of_native_module`, BT-2669) — the reverse of
  "go to native source", backing the "Callers" affordance on the native-module
  viewer. `module` is the native module name (e.g. `"lists"`). Each `"sites"`
  row carries `class`, `class_side`, `method`, `line`, and `source_file`,
  reusing the senders/implementors row shape so the IDE's popover renders them
  unchanged. Backed by the `beamtalk_xref` reverse FFI index, so a module with
  no Beamtalk callers (or an unknown/unloaded module) resolves to an empty site
  list, not an error.
  """
  @spec callers_of_native_module(String.t()) :: {:value, term()} | {:error, term()}
  def callers_of_native_module(module) when is_binary(module),
    do:
      dispatch_browse("nav-query", %{
        "kind" => "callers_of_native_module",
        "module" => module
      })

  @doc """
  Return the workspace symbol outline (`nav-symbols`, BT-2495) — the
  index over every loaded class **and** its locally-defined selectors. The result
  carries `"classes"` (one row per class: `name`, `source_file`, `line`, and a
  `methods` list of `%{"selector", "class_side", "line"}`), the single read that
  "Go to anything" filters to match classes + selectors.

  `scope` is `"all"` (every loaded class, including REPL-only / source-less — the
  default so a freshly-defined class is findable) or `"user"`
  (source-backed classes only). Returns the live `{:value, %{"classes" => rows}}`
  term verbatim, or `{:error, reason}`.
  """
  @spec symbol_index(String.t()) :: {:value, term()} | {:error, term()}
  def symbol_index(scope \\ "all") when is_binary(scope),
    do: dispatch_browse("nav-symbols", %{"scope" => scope})

  # ── completion-surface: backend-driven autocomplete (BT-2544) ───────────────

  @doc """
  Return backend completion candidates for `code` — the current editor line up
  to the caret — in `session_pid`'s live context (BT-2544). This is the
  CodeMirror editors' autocomplete data source.

  Reuses the REPL `complete` op (BT-783), so the IDE shares the CLI REPL's
  receiver-aware ranking rather than forking it: a bare prefix completes class
  names / keywords; a recognised receiver (`Integer `, a bound actor variable)
  completes its selectors. Binding-aware completion works because `session_pid`
  is passed as the op's session, so instance-method completion resolves the
  session's live bindings (BT-1045). Completion runs **no user code** (pure
  reflection / index), consistent with the facade's `:read` capability — so the
  Observer role completes too.

  `code` is the line text up to the caret; the op infers receiver + prefix from
  it. The cursor offset is the end of that text, passed so the op takes its
  context-aware path (BT-783).

  Returns the live `{completions, _}` term as `{:ok, [String.t()]}` (ranked,
  possibly empty), or `{:error, reason}` on a dispatch failure — JSON never
  crosses the Attach path here either.
  """
  @spec complete(pid(), String.t()) :: {:ok, [String.t()]} | {:error, term()}
  def complete(session_pid, code) when is_pid(session_pid) and is_binary(code) do
    case dispatch_complete(session_pid, code) do
      {:completions, list} when is_list(list) ->
        {:ok, Enum.map(list, &to_string/1)}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Return live-image hover documentation for `code` — the editor line up to the
  hovered token — in `session_pid`'s live context (BT-2555). This is the
  CodeMirror editors' hover data source.

  Reuses the `hover` op, which resolves the hovered token against the **live
  class registry** (a class name → its docs, a `Receiver selector` pair → that
  method's docs) and formats it via `beamtalk_repl_docs` — the same live doc
  engine the CLI REPL `:help` uses. Because it reads the running image rather
  than on-disk source, hover covers REPL-defined and live-patched classes the
  static LSP hover (`hover_provider.rs`) cannot see. Hover runs **no user code**
  (pure reflection), consistent with the facade's `:read` capability.

  `session_pid` is passed as the op's session so an instance receiver that is a
  bound variable classifies (BT-1045), mirroring `complete/2`.

  `context` carries optional editor text around the hovered token (BT-4343):
  `:before` (the lines above `code`'s line) and `:suffix` (the text after the
  token). When the token is a keyword part (`fetch:`), the op needs the whole
  send — possibly split across lines — to resolve its full keyword selector
  (`fetch:options:`). Both default to `""`.

  `context` may also carry `:class` and `:side` (`"instance"` | `"class"`) —
  the class whose method is edited (BT-4463). A `self` / `super` receiver then
  resolves against that class (`super` against its superclass); without them
  `self` / `super` do not resolve.

  Returns the formatted markdown as `{:ok, String.t()}` (`""` when nothing
  resolves — the client then shows no tooltip), or `{:error, reason}` on a
  dispatch failure — JSON never crosses the Attach path here either.
  """
  @spec hover(pid(), String.t(), %{
          optional(:before | :suffix | :class | :side) => String.t()
        }) ::
          {:ok, String.t()} | {:error, term()}
  def hover(session_pid, code, context \\ %{})
      when is_pid(session_pid) and is_binary(code) and is_map(context) do
    case dispatch_hover(session_pid, code, context) do
      {:docs, docs} when is_binary(docs) ->
        {:ok, docs}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Return parse-only diagnostics for `code` — the full editor buffer — via the
  `diagnostics` op (BT-2556). This is the CodeMirror editors' `@codemirror/lint`
  data source.

  Reuses the compiler's **side-effect-free** `diagnostics` path (the Rust port's
  `diagnostics` command behind `beamtalk_compiler:diagnostics/2`): the buffer is
  parsed and semantically checked for DIAGNOSIS ONLY — it generates no code,
  installs no module, mutates no image state, appends nothing to the ChangeLog,
  and runs no user code. That makes it safe to fire on every keystroke and
  consistent with the facade's `:read` capability (the Observer sees diagnostics).

  Like `complete/2` and `hover/2`, the check runs in `session_pid`'s context:
  the op reads the session's and the workspace's binding names and the session's
  type aliases, as an eval would (BT-6877), so a bound name is not flagged.
  `mode` selects the parse grammar (BT-2569): `"expression"` (default — a
  top-level script, the Workspace + REPL editors) or `"method"` (a bare method
  body — a method that is edited, where the `=>` body separator is not
  a valid top-level token; method mode is parse-only, so semantic checks run on
  Compile).

  Each diagnostic is normalised to a binary-keyed map
  `%{"from" => byte_offset, "to" => byte_offset, "severity" => bin, "message" => bin}`
  — `start`/`end` are renamed to `from`/`to` so the client maps straight onto a
  CodeMirror `Diagnostic`. Returns `{:ok, [map()]}` (possibly empty), or
  `{:error, reason}` on a dispatch failure — JSON never crosses the Attach path.
  """
  @spec diagnostics(pid(), String.t(), String.t()) ::
          {:ok, [map()]} | {:error, term()}
  def diagnostics(session_pid, code, mode \\ "expression")
      when is_pid(session_pid) and is_binary(code) and is_binary(mode) do
    case dispatch_diagnostics(session_pid, code, mode) do
      {:diagnostics, list} when is_list(list) ->
        {:ok, Enum.map(list, &normalize_diagnostic/1)}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  # Project one backend diagnostic term (atom-keyed `%{message, severity, start,
  # end}`, byte offsets) onto the binary-keyed wire shape the client consumes,
  # renaming `start`/`end` to `from`/`to` (CodeMirror's `Diagnostic` field names).
  defp normalize_diagnostic(diag) when is_map(diag) do
    %{
      "from" => Map.get(diag, :start, 0),
      "to" => Map.get(diag, :end, 0),
      "severity" => to_string(Map.get(diag, :severity, "error")),
      "message" => to_string(Map.get(diag, :message, ""))
    }
  end

  # Defensive fallback (symmetry with `normalize_test_entry/1`): a non-map
  # diagnostic from an unexpected compiler-port path degrades to an empty,
  # zero-span diagnostic rather than raising a FunctionClauseError that would
  # bypass the `diagnostics` handler's catch-all and crash the LiveView socket.
  defp normalize_diagnostic(_other) do
    %{"from" => 0, "to" => 0, "severity" => "error", "message" => ""}
  end

  @doc """
  The parts of `code` to evaluate one after the other in one session, for the
  result of each (`statements` op, BT-7041). Parses only: nothing is run.
  """
  @spec statements(pid(), String.t()) :: {:ok, [String.t()]} | {:error, term()}
  def statements(session_pid, code) when is_pid(session_pid) and is_binary(code) do
    case request_op("statements", %{"code" => code}, session_pid, @rpc_timeout) do
      {:value, %{"statements" => [_ | _] = statements}} -> {:ok, statements}
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  # Longer than the workspace itself waits for its compiler.
  @input_finished_timeout 2_000

  @doc """
  Whether `code` needs no further line, by the rule of the terminal's prompt
  (`input-finished` op, BT-7358). Parses only: nothing is run.
  """
  @spec input_finished(pid(), String.t()) :: {:ok, boolean()} | {:error, term()}
  def input_finished(session_pid, code) when is_pid(session_pid) and is_binary(code) do
    case request_op("input-finished", %{"code" => code}, session_pid, @input_finished_timeout) do
      {:value, %{"finished" => finished}} when is_boolean(finished) -> {:ok, finished}
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  What the line `line`, which starts with a colon, means (`command` op, BT-7358): a map
  with a `"kind"`, as `docs/repl-protocol.md` lists them. Nothing is run.
  """
  @spec command(String.t()) :: {:ok, map()} | {:error, term()}
  def command(line) when is_binary(line) do
    case dispatch_simple("command", %{"line" => line}) do
      {:value, %{"kind" => _} = answer} ->
        {:ok, Map.new(answer, fn {k, v} -> {k, null_to_nil(v)} end)}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  The documentation of the Erlang module `module`, or of its function `function`
  (`erlang-help` op).
  """
  @spec erlang_help(String.t(), String.t() | nil) :: {:ok, String.t()} | {:error, term()}
  def erlang_help(module, function) when is_binary(module) do
    case dispatch_simple(
           "erlang-help",
           %{"module" => module} |> maybe_put_param("function", function)
         ) do
      {:docs, text} when is_binary(text) -> {:ok, text}
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  What is in the project's test files, whether they are loaded or not: the `project-tests` op
  (BT-7374) with `params` as the op takes them. The answer has `"state"`: while it is `"reading"`,
  what is missing may still be there.
  """
  @spec project_tests(map()) :: {:value, map()} | {:error, term()} | {:badrpc, term()}
  def project_tests(%{"kind" => _} = params) do
    with {:value, told} <- dispatch_browse("project-tests", params), do: {:value, nils_in(told)}
  end

  @doc """
  Run tests via the `test` / `test-all` ops (BT-2557).

  `class` is `nil` to run every loaded `TestCase` subclass (`test-all`), or a
  binary class name to run a single class (`test`). Tests compile + **evaluate**
  user code (mutating the image), so the facade gates this op as `:change`
  (Owner-only) — the same gate the eval form uses. Runs through the attached
  session/facade, never a shelled-out `beamtalk test`.

  Returns `{:ok, result}` where `result` is a normalised, string-keyed map
  `%{"total","passed","failed","skipped","duration","tests" => [entry]}` and each
  entry is `%{"name","class","status","detail"}` (`detail` is the assertion
  message for a failure, the reason for a skip, or `""`). Returns `{:error,
  reason}` on a dispatch failure or a structured test-run error.

  `run` (BT-5728) is an id the run can be stopped by (`cancel_tests/1`), or
  `nil` for a run that cannot be stopped.
  """
  @spec run_tests(String.t() | nil, String.t() | nil) :: {:ok, map()} | {:error, term()}
  def run_tests(class, run \\ nil)
      when (is_binary(class) or is_nil(class)) and (is_binary(run) or is_nil(run)) do
    reply =
      case class do
        nil -> dispatch_simple("test-all", %{} |> maybe_put_param("run", run))
        name -> dispatch_simple("test", %{"class" => name} |> maybe_put_param("run", run))
      end

    case reply do
      {:test_results, result} when is_map(result) ->
        {:ok, normalize_test_result(result)}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Load the project's `test/` files into the live image via the `load-tests` op
  (BT-2557) — the test-runner pane's "Load tests" affordance.

  Plain project loads default to `include_tests=false`, so a freshly-opened
  image holds only `src/` classes and the runner catalogue is empty. This op
  delegates to the shared `sync_project/2` with `include_tests=true`, compiling
  and loading the `test/` `.bt` files (mutating the image), so the facade gates
  it `:change` (Owner-only) — the same gate `run_tests` uses.

  Returns `{:ok, %{"classes" => [binary], "errors" => [map], "summary" =>
  binary}}` (plus `"warnings" => [binary]` when the load has any, BT-5839) on
  success, or `{:error, reason}` on a dispatch failure. `run`
  (BT-5728) is an id the load can be stopped by, as for `run_tests/2`.
  """
  @spec load_tests(String.t() | nil) :: {:ok, map()} | {:error, term()}
  def load_tests(run \\ nil) when is_binary(run) or is_nil(run) do
    case dispatch_simple("load-tests", %{} |> maybe_put_param("run", run)) do
      {:value, %{"classes" => _} = result} ->
        {:ok, result}

      {:value, other} ->
        {:error, {:unexpected_reply, other}}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Start a load of the project's tests that belongs to the workspace (BT-7374): it goes on when
  the page that asked for it is closed. `class` names the one test class to load, with what it
  needs; `nil` loads all. Answers the load that runs now, which is another one when that was
  there first, as `project_tests/1` has it for the kind `load`.
  """
  @spec start_loading_tests(String.t(), String.t() | nil) :: {:ok, map()} | {:error, term()}
  def start_loading_tests(run, class)
      when is_binary(run) and (is_binary(class) or is_nil(class)) do
    params = maybe_put_param(%{"run" => run, "background" => true}, "class", class)

    case dispatch_simple("load-tests", params) do
      {:value, %{"load" => %{} = load}} -> {:ok, nils_in(load)}
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Load what changed of the project on disk, as `:sync` of the terminal does (BT-7358,
  `load-project`). `cancel_tests/1` stops the load by `run`. Answers as `load_tests/1`.
  """
  @spec load_project(pid(), String.t() | nil) :: {:ok, map()} | {:error, term()}
  def load_project(session_pid, run \\ nil)
      when is_pid(session_pid) and (is_binary(run) or is_nil(run)) do
    case dispatch_simple("load-project", maybe_put_param(%{}, "run", run), session_pid) do
      {:load_project, classes, errors, summary, warnings} ->
        {:ok,
         %{
           "classes" => classes,
           "errors" => errors,
           "summary" => summary,
           "warnings" => warnings
         }}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Stop the test run or load started with id `run` (`run_tests/2`,
  `load_tests/1`) through the `cancel-tests` operation (BT-5728): the workspace
  kills the process running it, and the waiting request answers an
  `interrupted` error. A run that has not reached the workspace yet never
  starts. Answers `{:ok, stopped}` (how many running processes were stopped, 0
  when the run had already finished) or `{:error, reason}`.
  """
  @spec cancel_tests(String.t()) :: {:ok, non_neg_integer()} | {:error, term()}
  def cancel_tests(run) when is_binary(run) do
    case dispatch_simple("cancel-tests", %{"run" => run}) do
      {:value, %{"stopped" => stopped}} when is_integer(stopped) -> {:ok, stopped}
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  # Project a backend `TestResult` term (atom-keyed, live `tests` list) onto a
  # string-keyed wire map the LiveView can render directly.
  defp normalize_test_result(result) when is_map(result) do
    %{
      "total" => Map.get(result, :total, 0),
      "passed" => Map.get(result, :passed, 0),
      "failed" => Map.get(result, :failed, 0),
      "skipped" => Map.get(result, :skipped, 0),
      "duration" => Map.get(result, :duration, 0.0),
      "tests" => Enum.map(Map.get(result, :tests, []), &normalize_test_entry/1)
    }
  end

  # One per-case entry: `name`/`status`/`class` arrive as atoms over distribution;
  # `detail` carries the failure message (`:error`) or skip reason (`:reason`).
  defp normalize_test_entry(entry) when is_map(entry) do
    %{
      "name" => to_string(Map.get(entry, :name, "")),
      "class" => to_string(Map.get(entry, :class, "")),
      "status" => to_string(Map.get(entry, :status, "")),
      "detail" => test_entry_detail(entry)
    }
  end

  # Defensive fallback: the test runner always returns well-shaped entry maps
  # today, but a non-map entry from some unexpected failure path must degrade to
  # a rendered "fail" row rather than raising a FunctionClauseError that would
  # crash the LiveView socket with no user-visible diagnosis.
  defp normalize_test_entry(other) do
    %{
      "name" => inspect(other),
      "class" => "",
      "status" => "fail",
      "detail" => "Unexpected entry shape from test runner"
    }
  end

  defp test_entry_detail(entry) do
    cond do
      Map.has_key?(entry, :error) -> stringify_detail(Map.get(entry, :error))
      Map.has_key?(entry, :reason) -> stringify_detail(Map.get(entry, :reason))
      true -> ""
    end
  end

  defp stringify_detail(detail) when is_binary(detail), do: detail
  defp stringify_detail(detail), do: inspect(detail)

  # Dispatch a term op (workspace-global: discovery, test runs, actors,
  # sessions, kill; plus `close`, which names its session). For the global ops
  # `self()` is passed as `request/3`'s SessionPid only to satisfy its arity —
  # they do not read session bindings — mirroring
  # `dispatch_browse/2`. Unlike `dispatch_browse/2`, which normalises everything
  # to `{:value, _} | {:error, _}`, this returns the op-result term VERBATIM (no
  # JSON edge): **callers own the op-specific term-shape match** (`run_tests/2`
  # matches `{:test_results, _}`). A new
  # caller must match its op's own result tag, not assume browse-style normalising.
  # A whole test run is bounded by the suite, not a lookup (BT-5129), and a load by the
  # project (BT-7358); a run id stops either. An application starts in its own time
  # (BT-7373). The other simple ops stay on the long tier.
  defp simple_op_timeout(op)
       when op in ["test", "test-all", "load-tests", "load-project", "start-application"],
       do: @rpc_test_run_timeout

  # BT-5199: a session close runs from a terminating LiveView; against a hung
  # workspace it must give up quickly.
  defp simple_op_timeout("close"), do: @rpc_interactive_timeout
  # BT-5202: interrupt keeps the single-lookup timeout it had as a direct call.
  defp simple_op_timeout("interrupt"), do: @rpc_timeout
  # BT-5728: Stop runs on the LiveView process and must not hang it.
  defp simple_op_timeout("cancel-tests"), do: @rpc_interactive_timeout
  defp simple_op_timeout(_op), do: @rpc_long_timeout

  # `session_pid` is `request/3`'s SessionPid: `self()` for the workspace-global
  # ops, the session to close for `close` (BT-5199).
  defp dispatch_simple(op, params, session_pid \\ self())
       when is_binary(op) and is_map(params) and is_pid(session_pid) do
    request_op(op, params, session_pid, simple_op_timeout(op))
  end

  defp maybe_put_param(params, _key, nil), do: params
  defp maybe_put_param(params, key, value) when is_binary(value), do: Map.put(params, key, value)

  # Dispatch a browse op through the op layer's request entry point
  # (`beamtalk_repl_ops:request/3`). The browse ops ignore the session pid (they
  # are workspace-global reflection), so `self()` is passed only to satisfy `request/3`'s arity. The `{:value, _}`
  # term is returned verbatim — `encode/2` (JSON) is never invoked, so the
  # wire-shaped rows arrive live over distribution (BT-2399 / ADR 0096).
  defp dispatch_browse(op, params, timeout \\ @rpc_long_timeout)
       when is_binary(op) and is_map(params) do
    case request_op(op, params, self(), timeout) do
      {:value, value} -> {:value, value}
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  # Dispatch `eval` through the op layer's request entry point. `request/3`
  # returns the `op_result()` term directly — JSON encoding (`encode/2`) is
  # never invoked.
  defp dispatch_eval(session_pid, expression) do
    # Flat protocol: `code` is a top-level param, NOT nested under `"params"`
    # (see `request_op/4`).
    request_op("eval", %{"code" => expression}, session_pid, @rpc_eval_timeout)
  end

  # Build the `complete` request as a flat map (`code` + `cursor` top-level,
  # mirroring `dispatch_eval`), and send it with one `request/3` call, which dispatches
  # through the term-returning op layer so the `{completions, _}` term arrives
  # live (no JSON edge). `session_pid` is passed as `request/3`'s SessionPid so
  # the op resolves the session's bindings for instance-method completion
  # (BT-1045); `cursor` (the byte length of the line prefix) makes the op take
  # its context-aware path (BT-783) rather than bare-prefix completion.
  defp dispatch_complete(session_pid, code) do
    params = %{"code" => code, "cursor" => byte_size(code)}
    request_op("complete", params, session_pid, @rpc_interactive_timeout)
  end

  # Build the `hover` request as a flat map (`code` top-level, mirroring
  # `dispatch_complete`), and send it with one `request/3` call, which dispatches through
  # the term-returning op layer so the `{docs, _}` term arrives live (no JSON
  # edge). `session_pid` is passed as `request/3`'s SessionPid so the op
  # resolves the session's bindings for receiver classification (BT-1045).
  #
  # Unlike `dispatch_complete`, no `cursor` is sent: completion uses `cursor`'s
  # presence to switch between bare-prefix and context-aware modes (BT-783),
  # whereas hover always resolves the hovered token against its line context, so
  # the distinction does not apply here.
  defp dispatch_hover(session_pid, code, context) do
    before = Map.get(context, :before, "")
    suffix = Map.get(context, :suffix, "")
    {class, side} = hover_scope(context)

    params =
      %{"code" => code, "before" => before, "suffix" => suffix}
      |> maybe_put_param("class", class)
      |> maybe_put_param("side", side)

    request_op("hover", params, session_pid, @rpc_interactive_timeout)
  end

  # BT-4463: the edited method's class and side, only when its editor sent
  # both.
  defp hover_scope(%{class: class, side: side}) when is_binary(class) and is_binary(side),
    do: {class, side}

  defp hover_scope(_context), do: {nil, nil}

  # Build the `diagnostics` request as a flat map (`code` + `mode` top-level),
  # and send it with one `request/3` call, which dispatches through the term-returning op
  # layer so the `{diagnostics, _}` term arrives live (no JSON edge). `mode`
  # (BT-2569) selects the parse grammar.
  defp dispatch_diagnostics(session_pid, code, mode) do
    request_op("diagnostics", %{"code" => code, "mode" => mode}, session_pid, @rpc_timeout)
  end

  @doc """
  Render a result *term* as a string for the page, surface-consistent with the
  Phase-1 browser workspace.

  Display is a separate concern from the data path: `eval/2` returns the live
  term, and this stringifies it via the workspace's own
  `beamtalk_repl_ops:render/2` (`term_to_json/1`) — the exact formatter the browser
  WebSocket protocol uses — so values render byte-identically across surfaces. A
  spawned actor renders as the browser's `#Actor<…>` display while the live,
  messageable remote pid remains in the term `eval/2` returned.

  Falls back to `render_locally/1` only if the workspace formatter is
  unreachable, so the pane degrades gracefully rather than crashing.
  """
  def render_term(value) do
    case rpc(:beamtalk_repl_ops, :render, [:value, value]) do
      {:badrpc, _reason} -> render_locally(value)
      json -> format_value(json)
    end
  end

  @doc """
  Render `term` without the workspace: `inspect/1`, unless a Beamtalk value is
  anywhere in it. Only the workspace knows which fields of a value are secret
  (`class secretFields`, BT-6812), so without it none is shown.
  """
  def render_locally(term) do
    if holds_value?(term),
      do: "(not shown: the workspace did not answer)",
      else: inspect(term)
  end

  defp holds_value?(%{:"$beamtalk_class" => _}), do: true

  defp holds_value?(map) when is_map(map),
    do: map |> Map.to_list() |> Enum.any?(&holds_value?/1)

  defp holds_value?([head | tail]), do: holds_value?(head) or holds_value?(tail)
  defp holds_value?(tuple) when is_tuple(tuple), do: tuple |> Tuple.to_list() |> holds_value?()
  defp holds_value?(_leaf), do: false

  @doc """
  Batched `render_term/1` (BT-5081): render every term in `terms` with ONE
  workspace round-trip, preserving order. The bindings pane used to make one
  `term_to_json` RPC per binding on every `BindingChanged` push; a session
  with many bindings meant N sequential distribution round-trips inside the
  LiveView process.

  The remote side is `beamtalk_repl_ops:render(:values, terms)`, which maps the
  same formatter over the list. If the batch fails
  (unreachable workspace, or one term the formatter rejects) each term falls
  back to `render_term/1`, so a single bad term still degrades only itself.
  """
  def render_terms([]), do: []

  def render_terms(terms) when is_list(terms) do
    case rpc(:beamtalk_repl_ops, :render, [:values, terms]) do
      jsons when is_list(jsons) and length(jsons) == length(terms) ->
        Enum.map(jsons, &format_value/1)

      _failed ->
        render_terms_fallback(terms)
    end
  end

  @doc """
  The names of the classes of `terms`, in order, or `nil` for each when the
  workspace does not answer. `term_class/1` tells the kinds that this side can see.
  """
  def class_names([]), do: []

  def class_names(terms) when is_list(terms) do
    case rpc(:beamtalk_repl_ops, :render, [:classes, terms]) do
      names when is_list(names) and length(names) == length(terms) -> names
      _failed -> Enum.map(terms, fn _ -> nil end)
    end
  end

  # BT-5129: the per-term fallback used to cost up to one full RPC timeout per
  # binding. Bound the whole fallback by one `@rpc_timeout` budget: once spent
  # (an unreachable workspace), the rest degrade to `render_locally/1`.
  defp render_terms_fallback(terms) do
    deadline = System.monotonic_time(:millisecond) + @rpc_timeout

    Enum.map(terms, fn term ->
      if System.monotonic_time(:millisecond) < deadline,
        do: render_term(term),
        else: render_locally(term)
    end)
  end

  @doc """
  Render a `term_to_json/1` value (the same JSON-ready value the browser
  serialises) to a display string using the canonical, surface-shared rules from
  `beamtalk_repl_protocol::format::format_value` (Rust, BT-2086 — Plain mode), so
  the LiveView pane matches the CLI / MCP / browser byte-for-byte:

    * scalars render verbatim (strings already carry `#Actor<…>`, float text, …)
    * lists render as Beamtalk list literals `#(a, b, c)`
    * maps render as `{k: v, …}`

  Pure (no RPC), so it is unit-tested directly without a live workspace.
  """
  def format_value(json) when is_binary(json), do: json
  def format_value(json) when is_integer(json), do: Integer.to_string(json)
  def format_value(true), do: "true"
  def format_value(false), do: "false"
  def format_value(nil), do: "nil"
  def format_value(json) when is_float(json), do: Float.to_string(json)

  def format_value(json) when is_list(json) do
    "#(" <> Enum.map_join(json, ", ", &format_value/1) <> ")"
  end

  def format_value(json) when is_map(json) do
    "{" <> Enum.map_join(json, ", ", fn {k, v} -> "#{k}: #{format_value(v)}" end) <> "}"
  end

  def format_value(json), do: inspect(json)

  @doc """
  Render an error reason as a user-facing message. Local, never a remote call:
  see `BtAttach.ErrorMessage` (BT-5728).
  """
  defdelegate render_error(reason), to: BtAttach.ErrorMessage, as: :render

  @doc """
  Subscribe the given `pid` (the LiveView process) to the workspace's Transcript
  push stream through the BT-2399 subscription facade.

  Over Erlang distribution the LiveView pid is location-transparent, so the
  facade's explicit-pid form registers it as the subscriber on the workspace
  node. The LiveView then receives `{:transcript_output, text}` messages
  directly — no polling, no `{subscribe, self()}` cast at the gen_server, no
  extra protocol.
  """
  def subscribe_transcript(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :subscribe, [:transcript, pid])
  end

  @doc "Unsubscribe `pid` from the Transcript push stream via the facade."
  def unsubscribe_transcript(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :unsubscribe, [:transcript, pid])
  end

  @doc """
  Unsubscribe `pid` from every live push stream (transcript, actors, classes,
  bindings, flush, reload_check) through the subscription facade (BT-5206).

  The one call a LiveView makes on any exit path, so a stream added later is
  covered without every exit path being edited to name it. Per-object change
  subscriptions (`subscribe_object_changes/2`) are keyed by the watched actor and
  are dropped separately.
  """
  def unsubscribe_all(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :unsubscribe_all, [pid])
  end

  @doc """
  Subscribe the given `pid` (the LiveView process) to the workspace's
  bindings-changed push stream through the BT-2399 subscription facade.

  Like the Transcript stream, this uses the facade's explicit-pid form so the
  LiveView's own location-transparent pid is registered as the subscriber (not
  the short-lived RPC proxy). The bindings stream is a *signal* stream and, since
  BT-2531, rides the SystemAnnouncer bus: it pushes the native
  `{:beamtalk_announcement, sub_ref, :BindingChanged, handler, event}` message
  after a workspace variable is assigned — a refresh trigger, not the data itself.
  On that signal the LiveView re-reads the current bindings via `list_bindings/1`,
  so the pane stays live without polling. The bus prunes the subscription on dist
  disconnect; the LiveView re-subscribes on its next (re)mount.
  """
  def subscribe_bindings(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :subscribe, [:bindings, pid])
  end

  @doc "Unsubscribe `pid` from the bindings-changed push stream via the facade."
  def unsubscribe_bindings(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :unsubscribe, [:bindings, pid])
  end

  @doc """
  Subscribe the given `pid` (the LiveView process) to the workspace's
  class-lifecycle push stream through the BT-2399 subscription facade (BT-2598).

  Like the Transcript/bindings streams, this uses the facade's explicit-pid form
  so the LiveView's own location-transparent pid is registered as the subscriber
  (not the short-lived RPC proxy). The `classes` stream rides the SystemAnnouncer
  bus and pushes the native
  `{:beamtalk_announcement, sub_ref, :ClassLoaded | :ClassRemoved, handler, event}`
  message whenever a class is (re)loaded or torn down — a *refresh trigger*, not
  the data itself. A hot redefinition (an in-memory `>>` patch, an MCP
  `save_method`, or the disk→image reload after a git revert) is itself a
  `ClassLoaded`, so any source change reaches the subscriber. On that signal the
  page reads what it shows again, which also covers other sessions and edits from
  outside. The stream also carries `:ChangeLogChanged`: read
  the ChangeLog again (BT-6951). The bus prunes the subscription on dist
  disconnect; the LiveView re-subscribes on its next (re)mount.
  """
  def subscribe_classes(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :subscribe, [:classes, pid])
  end

  @doc "Unsubscribe `pid` from the class-lifecycle push stream via the facade."
  def unsubscribe_classes(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :unsubscribe, [:classes, pid])
  end

  @doc """
  Subscribe `pid` to the reload-check push stream (ADR 0105 Phase 1,
  BT-2779), mirroring `subscribe_classes/1` exactly. The subscriber receives
  a native `{:beamtalk_announcement, sub_ref, :ReloadCheckCompleted,
  handler, event}` message whenever `beamtalk_repl_loader_recheck:maybe_trigger_recheck/4`
  has something for a live surface to act on — a dependent re-check ran, or
  a caller's stale findings were cleared because its own source changed
  (including a `Workspace changes revert:` re-install). On that signal the
  LiveView applies the event's `checkedOwners`/`findings` (clearing-by-
  replacement, ADR 0105 §Mechanism step 4) to its own `reload_findings`
  assign — no extra round-trip needed, unlike the `bindings`/`classes`
  streams, since the announcement already carries the new state, not just a
  refresh trigger. The bus prunes the subscription on dist disconnect; the
  LiveView re-subscribes on its next (re)mount.
  """
  def subscribe_reload_check(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :subscribe, [:reload_check, pid])
  end

  @doc """
  Tell `pid` when an actor ends with an error: it gets `:beamtalk_crashes_changed`, at most
  about once a second, and reads `crashes/0` again (BT-7386). It ends with `pid`.
  """
  def subscribe_crashes(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :subscribe_crashes, [pid])
  end

  @doc """
  The last actors that ended with an error, the newest first (`beamtalk_workspace_crashes`,
  BT-7386), or `{:error, reason}`, as from a workspace that is older than this list.
  """
  def crashes do
    case rpc(:beamtalk_repl_ops, :crashes, []) do
      %{entries: entries} when is_list(entries) -> {:ok, entries}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  What runs in the workspace, and what of it needs a look (`beamtalk_workspace_running`,
  BT-7572): the project's actors with the supervisors above them. A workspace that can't say
  answers `{:error, :workspace_too_old}`, and has `actors/0` only.
  """
  def running, do: running(:default)

  @doc "`running/0` with what the runtime itself runs, too. The facade gates it to Owners."
  def running_system, do: running(:system)

  defp running(scope) do
    case rpc(:beamtalk_repl_ops, :running, [scope]) do
      %{rows: rows} = running when is_list(rows) -> {:ok, running}
      {:badrpc, {:EXIT, {:undef, _stack}}} -> {:error, :workspace_too_old}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc "Unsubscribe `pid` from the reload-check push stream via the facade."
  def unsubscribe_reload_check(pid) when is_pid(pid) do
    rpc(:beamtalk_repl_subscriptions, :unsubscribe, [:reload_check, pid])
  end

  @doc """
  Subscribe the given `subscriber` (the LiveView process) to *per-object* state
  changes on the inspected actor `term` — the live push of
  Phase 3 (ADR 0095 §5, BT-2489).

  Unlike the system-wide Transcript/bindings streams, this watches a single
  actor: after each committed state write the subscriber receives
  `{:object_changed, pid, changed_slots}` — a *refresh trigger* (mirroring the
  bindings stream), on which the LiveView re-issues `inspect_value/1` and
  `pid_stats/1` to read the fresh snapshot, keeping actor opacity intact.

  Opt-in by subscription: the runtime only *publishes* while at least one watcher
  is registered for the pid (see `beamtalk_object_watch`), so an unwatched actor's
  dispatch pays only a single cheap membership read. The watched actor pid is
  extracted from the object handle; only pid-backed objects are watchable (the
  `inspectable?/1` contract). Returns `{:error, :not_inspectable}` for any other
  term.

  A live consumer must re-issue `subscribe_object_changes/2` on dist reconnect
  (the watch server is supervised; a crash resets its subscription table and
  remote subscribers are not re-armed automatically — see `beamtalk_object_watch`).
  """
  def subscribe_object_changes({:beamtalk_object, _class, _module, pid} = _term, subscriber)
      when is_pid(pid) and is_pid(subscriber) do
    rpc(:beamtalk_repl_subscriptions, :subscribe_object, [pid, subscriber])
  end

  def subscribe_object_changes(_term, subscriber) when is_pid(subscriber),
    do: {:error, :not_inspectable}

  @doc "Unsubscribe `subscriber` from per-object state changes on the actor `term`."
  def unsubscribe_object_changes({:beamtalk_object, _class, _module, pid} = _term, subscriber)
      when is_pid(pid) and is_pid(subscriber) do
    rpc(:beamtalk_repl_subscriptions, :unsubscribe_object, [pid, subscriber])
  end

  def unsubscribe_object_changes(_term, subscriber) when is_pid(subscriber),
    do: {:error, :not_inspectable}

  @doc """
  Read live process metrics for the inspected actor `term` via the `pid-stats`
  read op (ADR 0095 §5, BT-2489) — message queue depth, memory, reductions,
  scheduling status, and current function. The companion read to the per-object
  change stream: the Inspector pane re-issues it on each `{:object_changed, ...}`
  push (or a refresh timer) to keep the process-health line live.

  Like `inspect_value/1`, the op takes the live pid itself and formats it on the
  workspace node, where it is local. Returns `{:ok, stats_map}` (binary-keyed
  metrics) or `{:error, reason}`; `{:error, :not_inspectable}` for a
  non-pid-backed term.
  """
  def pid_stats({:beamtalk_object, _class, _module, pid} = _term) when is_pid(pid) do
    dispatch_pid_stats_result(dispatch_pid_stats(pid))
  end

  def pid_stats(_term), do: {:error, :not_inspectable}

  @doc """
  Give `term` the name `name` in the session, as `name := term` does, without
  evaluating anything. `:ok`, or `{:error, reason}` for text that is no name and
  for a session that is busy or gone.
  """
  def name_term(session_pid, name, term) when is_pid(session_pid) and is_binary(name) do
    case rpc(:beamtalk_repl_ops, :session_bind, [session_pid, name, term]) do
      :ok -> :ok
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Lend `{name, term}` pairs to the agent for as long as the process `owner` lives
  (`beamtalk_workspace_lent_names`, BT-7371): all of them, or none with an error.

  What went wrong is not passed on as it came: it can have the terms in it, with the
  fields that were declared secret.
  """
  def lend(owner, lent) when is_pid(owner) and is_list(lent) do
    case rpc(:beamtalk_repl_ops, :lend, [owner, lent], @rpc_lend_timeout) do
      :ok -> :ok
      {:error, reason} -> {:error, reason}
      {:badrpc, {:EXIT, {:undef, _stack}}} -> {:error, :workspace_too_old}
      {:badrpc, :timeout} -> {:error, :timeout}
      _ -> {:error, :noconnection}
    end
  end

  @doc "Keep an encrypted run (`BtAttachWeb.Live.Next.Runs`, BT-7376)."
  def keep_run(sealed) when is_binary(sealed),
    do: runs(rpc(:beamtalk_repl_ops, :keep_run, [sealed], @rpc_lend_timeout))

  @doc "The encrypted runs that are kept, the oldest first."
  def kept_runs, do: runs(rpc(:beamtalk_repl_ops, :kept_runs, [], @rpc_lend_timeout))

  @doc "Forget the runs that are kept."
  def forget_runs, do: runs(rpc(:beamtalk_repl_ops, :forget_runs, [], @rpc_lend_timeout))

  defp runs(:ok), do: :ok
  defp runs({:ok, kept}) when is_list(kept), do: {:ok, kept}
  defp runs({:error, reason}), do: {:error, reason}
  defp runs({:badrpc, {:EXIT, {:undef, _stack}}}), do: {:error, :workspace_too_old}
  defp runs(_other), do: {:error, :noconnection}

  @doc """
  List the current workspace bindings for `session_pid` as `{name, term}` pairs.

  Reads the session's live binding map through the operation layer's
  `session_bindings/1` (BT-5202, ADR 0085): the values are **live Erlang
  terms** — a bound `Counter spawn` is a real `{:beamtalk_object, class, module,
  pid}` handle, not a flattened display string — so the Inspector can follow them
  by reference. Display rendering is a separate concern handled by the caller via
  `render_term/1`.

  Returns a name-sorted list of `{name :: String.t(), term}` tuples, or
  `{:error, reason}` if the workspace is unreachable or the shell returns an
  unexpected shape (the call site renders the error rather than crashing).
  """
  def list_bindings(session_pid) when is_pid(session_pid) do
    case rpc(:beamtalk_repl_ops, :session_bindings, [session_pid]) do
      {:ok, bindings} when is_map(bindings) ->
        bindings
        |> Enum.map(fn {name, term} -> {to_string(name), term} end)
        |> Enum.sort_by(fn {name, _term} -> name end)

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @typedoc """
  The single classification a live workspace term falls into (BT-2635).

    * `{:ref, ref_kind}` — a live, drillable handle (object, supervisor,
      or bare pid). `ref_kind` is the concrete tag (`:object | :supervisor |
      :pid`) so a caller that must route by target keeps the
      distinction; every ref is `inspectable?` and chips as `"ref"`.
    * `{:scalar, scalar_kind}` — a genuine scalar / container value. `scalar_kind`
      is `:integer | :float | :string | :boolean | :list | :map | :atom`, enough
      to drive every existing per-type chip without re-matching the raw term.
    * `:value` — an unrecognised term (e.g. a name-resolving proxy with no pid, a
      tuple we do not model). NOT a live handle and NOT a known scalar.
  """
  @type term_class ::
          {:ref, :object | :supervisor | :pid}
          | {:scalar, :integer | :float | :string | :boolean | :list | :map | :atom}
          | :value

  @doc """
  THE single source of truth for inspector term classification (BT-2635).

  Every "is this a live, drillable handle?" / "what kind of value is this?"
  decision derives from this one function: `inspectable?/1` and `inspect_value/1`
  here, and `term_kind/1` / `scalar_kind/1` in the LiveView (via
  `Workspace.term_class/1`). Adding a new live-handle tag is therefore a
  one-line change here — it does not silently regress to `"value"` in three
  other places, the failure mode this issue removes.

  Live handles (`{:ref, _}`), in tag order:

    * `{:beamtalk_object, class, module, pid}` (`beamtalk.hrl`) — a messageable
      actor handle. A name-resolving proxy carries `{:registered, name}` in the
      identity slot (ADR 0079) with no pid to `sys:get_state/2`, so it is NOT a
      ref (falls through to `:value`, preserving its non-drillable status).
    * `{:beamtalk_supervisor, class, module, pid}` (`beamtalk_supervisor.erl`) —
      a pid-backed supervisor; drillable into its supervision children (BT-2634).
    * a bare `pid` (`is_pid/1`) — a raw process handle. Recognised as a live ref;
      deep pid *content* is a follow-up (see `inspect_value/1`).

  Scalars classify EXACTLY as before. Booleans are matched before the atom guard
  (`is_boolean` ⊂ `is_atom`) so `true`/`false` are `{:scalar, :boolean}`, not
  `{:scalar, :atom}`.
  """
  @spec term_class(term()) :: term_class()
  def term_class({:beamtalk_object, _class, _module, pid}) when is_pid(pid), do: {:ref, :object}

  def term_class({:beamtalk_supervisor, _class, _module, pid}) when is_pid(pid),
    do: {:ref, :supervisor}

  def term_class(pid) when is_pid(pid), do: {:ref, :pid}
  def term_class(term) when is_integer(term), do: {:scalar, :integer}
  def term_class(term) when is_float(term), do: {:scalar, :float}
  def term_class(term) when is_binary(term), do: {:scalar, :string}
  def term_class(term) when is_boolean(term), do: {:scalar, :boolean}
  def term_class(term) when is_list(term), do: {:scalar, :list}
  def term_class(term) when is_map(term), do: {:scalar, :map}
  def term_class(term) when is_atom(term), do: {:scalar, :atom}
  def term_class(_term), do: :value

  @doc """
  True when `term` is a live, drillable handle — the reference-following case.
  Derives from `term_class/1` (BT-2635): any `{:ref, _}` is inspectable, every
  other term is not.

  Over distribution a `#beamtalk_object{}` arrives as `{:beamtalk_object, class,
  module, pid_or_ref}` (see `beamtalk.hrl`); only pid-backed objects are
  drillable, so a name-resolving proxy (`{:registered, name}`, ADR 0079) is not
  inspectable. Supervisor handles (`{:beamtalk_supervisor, …, pid}`) and
  bare pids are pid-backed live refs too, so they are inspectable.
  """
  def inspectable?(term) do
    case term_class(term) do
      {:ref, _kind} -> true
      _ -> false
    end
  end

  @doc """
  Inspect a live object `term` through the read-surface `inspect` op (ADR 0085),
  returning its structured instance fields as a live-term map.

  This is the reference-following primitive: given a `{:beamtalk_object, class,
  module, pid}` handle held in the LiveView, it extracts the real remote pid and
  drives `beamtalk_repl_ops:dispatch("inspect", ...)`, which reads the actor's
  live state and returns only its user-visible fields (`{:inspect, fields_map}`).
  Because the fields are themselves live terms, an object-valued slot is again a
  `{:beamtalk_object, ...}` tuple the caller can drill into recursively — the
  whole point of carrying terms, not JSON, to the LiveView.

    * success → `{:ok, fields :: map()}` (or `{:ok, binary}` for a non-tagged
      raw state value the workspace stringified)
    * error   → `{:error, reason_term}` (`#beamtalk_error{}` or a structured
      reason); the caller renders it via `render_error/1`

  Returns `{:error, :not_inspectable}` for any term that is not a live handle, so
  the caller never has to guess the term shape.

  Dispatch is driven by `term_class/1` (BT-2635): the tag-recognition lives in
  ONE place, while each concrete ref target keeps its own content behaviour —
  objects read instance fields, supervisors list children (BT-2634), and bare
  pids return a graceful minimal result (their deep content is a follow-up).
  """
  def inspect_value(term) do
    case term_class(term) do
      {:ref, :object} -> inspect_object(object_pid(term))
      {:ref, :supervisor} -> inspect_supervisor(object_pid(term))
      {:ref, :pid} -> inspect_pid(term)
      _ -> {:error, :not_inspectable}
    end
  end

  @doc """
  Whether a field of `inspect_value/1` was declared secret: the workspace answers this text in
  place of its value (`beamtalk_actor_redaction:redacted/0`).
  """
  @spec redacted?(term()) :: boolean()
  def redacted?(value), do: value == "[redacted]"

  # The pid slot of a `{:beamtalk_object | :beamtalk_supervisor, _, _, pid}` handle.
  defp object_pid({_tag, _class, _module, pid}) when is_pid(pid), do: pid

  # Inspect a live actor handle through the read-surface `inspect` op (ADR 0085).
  #
  # The op takes the live pid itself (BT-5205) and works out the node-local
  # `<0.X.Y>` text on the workspace node. Formatting a *remote* pid here on the
  # Phoenix node would emit `<N.X.Y>` (N = the workspace's index in *our* dist
  # table), which the workspace's `list_to_pid/1` cannot resolve.
  defp inspect_object(pid) when is_pid(pid) do
    dispatch_inspect_result(dispatch_inspect(pid))
  end

  # A supervisor's meaningful inspection content is its CHILDREN / supervision
  # tree, not gen_server instance vars — a supervisor pid is NOT an actor backed
  # by `sys:get_state/2`, so routing it through the actor `inspect` op above would
  # error (BT-2634). Route it to the supervision-tree path instead: list its direct
  # children as drillable rows (each carrying a live `{:beamtalk_supervisor, ...}` /
  # `{:beamtalk_object, ...}` handle so the Inspector can drill into a child as its
  # own reference, ADR 0095). Returns `{:ok, {:supervisor_children, rows, truncated}}` — a
  # tagged result the LiveView renders as a children view, distinct from the
  # actor instance-field table. A dead/unreachable supervisor degrades to
  # `{:error, reason}` (rendered as a clear empty state, never a crash).
  defp inspect_supervisor(pid) when is_pid(pid) do
    case supervisor_children(pid) do
      {:ok, rows, truncated} -> {:ok, {:supervisor_children, rows, truncated}}
      {:error, reason} -> {:error, reason}
    end
  end

  # A bare pid is recognised as a live ref (BT-2635) rather than a `"value"`, but
  # its deep content (e.g. `sys:get_state`) is a follow-up: there is
  # no actor/object contract guaranteeing a pid is a gen_server, so probing state
  # could hang or crash. Return the same graceful minimal process-info snapshot.
  defp inspect_pid(pid) when is_pid(pid), do: inspect_process_info(pid)

  # Cheap, crash-free minimal inspection of a bare pid:
  # read a few `process_info` chips ON the workspace node (where the pid is
  # local) and return them as a binary-keyed field map. A dead or unreachable
  # process degrades to `{:ok, %{}}` (a clean empty state, consistent with how
  # BT-2633 degraded supervisors before children content existed) rather than an
  # error — the term IS a live handle, there is just nothing more to show yet.
  defp inspect_process_info(pid) when is_pid(pid) do
    case dispatch_simple("process-info", %{"pid" => pid}) do
      {:value, %{"alive" => true} = info} ->
        {:ok, Map.take(info, ~w(status message_queue_len memory reductions))}

      # A dead pid (`alive: false`), a refusal or an unreachable workspace
      # degrades to an empty field set, never a crash.
      _ ->
        {:ok, %{}}
    end
  end

  @doc """
  List a supervisor's direct children as drillable inspection rows (BT-2634, ADR
  0095 supervisor-aware inspection).

  `sup_pid` is the live remote supervisor pid (extracted from a
  `{:beamtalk_supervisor, class, module, pid}` handle held in the LiveView).
  Dispatched as the `children` operation (BT-5205), which takes the live pid and
  classifies each direct child and mints a **live child handle** for it — the
  reference the Inspector drills into. Static and `DynamicSupervisor` children come back through
  the same `which_children` path, so they render uniformly.

  Each row is the runtime's binary-keyed child map (`label`, `className`, `kind`,
  `pid`, `registeredName`, `childCount`, `isSupervisor`, `handle`). The `handle`
  is a live `{:beamtalk_supervisor | :beamtalk_object, class, module, pid}` term
  for a Beamtalk child, or `:null` for a foreign / restarting child (which renders
  but is not drillable).

  Returns `{:ok, rows, truncated}` (the empty list for a supervisor with no
  running children). `truncated` is the runtime's own flag: true when the
  `children` op cut the list at its cap, so the Inspector can say the rows are
  not the whole supervisor. The cap itself is never copied here.

  Returns `{:error, reason_term}` for a dead/unreachable supervisor (a
  structured `#beamtalk_error{}`), so the caller renders a clear empty state.
  """
  @spec supervisor_children(pid()) :: {:ok, [map()], boolean()} | {:error, term()}
  def supervisor_children(sup_pid) when is_pid(sup_pid) do
    case dispatch_simple("children", %{"supervisor" => sup_pid}) do
      {:children, %{"children" => rows} = reply} when is_list(rows) ->
        {:ok, rows, Map.get(reply, "truncated", false) == true}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  # ── write-surface: method-level edit / save / flush (ADR 0082, BT-2409) ─────

  @doc """
  Save (durably patch) a single method on a class in the attached workspace,
  through the write-surface (ADR 0082, Wave 3).

  This is what "Accept" does: it dispatches the `save-method`
  operation, the one implementation of "save this method" that MCP's
  `save_method` tool and wire clients share. The class, selector and body travel
  as structured params, so nothing is escaped into, or re-parsed as, Beamtalk
  source; the operation compiles the body, flushes it into the live BEAM module
  and records it in the workspace's change history (the ChangeLog coherence
  criterion) in one step.

  `selector` is the method selector (e.g. `"increment"` or `"at:put:"`), `source`
  the method definition body, and `side` the side it belongs to: `"instance"`
  or `"class"` (BT-5421 — a class-side tab must say so, or the
  method compiles onto the instance side). `author` is the ChangeLog author, kind
  `human`: the facade sets it from the signed-in user (`BtAttach.AuditAuthor`,
  BT-5728). Both are required (BT-5805): a caller that left the author out
  would record an anonymous `"liveview"` edit.

  `base_version` is the `"version"` that `browse_method_source/3` answered for the
  source the edit started from, or `"none"` for a new method. The workspace then
  refuses the save when something else runs now (error kind `stale_edit`, ADR
  0169). With `nil` the save replaces whatever runs.

  Returns:

    * success → `{:ok, class}` where `class` is the class-name binary the install
      confirmed, or `{:ok, class, warnings}` when the method is live and there is
      something to say about it: a compiler warning about its class (BT-6757; a
      hint is on a line of its own), that its ChangeLog entry could not be
      recorded, so `flush` will not write it (BT-5206), or a finding of
      `beamtalk lint`, as `%{lint: text}` (BT-7491)
    * error   → `{:error, reason_term}` where `reason_term` is the structured
      `#beamtalk_error{}` for a failed compile/save (rendered via
      `render_error/1`), or `{:unreachable, _}` if the workspace is gone

  The term contract is the only coupling: no JSON crosses the Attach path.
  """
  def save_method(
        class,
        selector,
        source,
        side,
        author,
        base_version \\ nil
      )
      when is_binary(class) and is_binary(selector) and is_binary(source) and
             side in ["instance", "class"] and is_binary(author) and
             (is_nil(base_version) or is_binary(base_version)) do
    params = %{
      "class" => class,
      "selector" => selector,
      "source" => source,
      "side" => side,
      "author" => author,
      "author_kind" => "human"
    }

    params = maybe_put_param(params, "base_version", base_version)
    edited(dispatch_browse("save-method", params))
  end

  # What an edit of a class answers: its name, and what there is to say about it.
  defp edited({:value, %{"class" => class} = saved}), do: saved(class, saved)
  defp edited(other), do: edit_error(other)

  # `{:ok, name}`, with what there is to say about the saved code: the warnings, then what
  # `beamtalk lint` finds in it (BT-7491), as `BtAttachWeb.Live.Warnings` takes them.
  defp saved(name, reply) do
    warnings = reply |> Map.get("warnings", []) |> Enum.map(&to_string/1)
    lints = reply |> Map.get("lints", []) |> Enum.map(&%{lint: to_string(&1)})

    case warnings ++ lints do
      [] -> {:ok, to_string(name)}
      notes -> {:ok, to_string(name), notes}
    end
  end

  @doc """
  Create a brand-new class from a source String at a target path (ADR 0082
  Phase 5 `Workspace newClass:at:`, BT-2293). This is the IDE's
  "New Class" action — the in-memory class install + a durable
  `kind: "new-class"` ChangeLog entry; the `.bt` file itself is written later on
  `flush/0`.

  Dispatches the `save-class` operation. `source` is the class definition (e.g.
  `"Object subclass: Greeter"`), `path` the in-project target (e.g.
  `"src/Greeter.bt"`, as the LiveView derives from the class name). `author` is
  the ChangeLog author, kind `human`, as for `save_method/5`.

  Returns:

    * success → `{:ok, path}` — the path the new class is bound to (the created
      class objects are not surfaced; the path is the actionable identity); or
      `{:ok, path, warnings}` when the class is live and the compiler warns about
      it, its ChangeLog entry could not be recorded, so `flush` will not write
      the file, or `beamtalk lint` finds something, as for `save_method/6`
    * error   → `{:error, reason_term}` — a structured `#beamtalk_error{}` for a
      bad path / name clash / compile failure, or `{:unreachable, _}` if the
      workspace is gone
  """
  def new_class(source, path, author)
      when is_binary(source) and is_binary(path) and is_binary(author) do
    params = %{
      "source" => source,
      "path" => path,
      "author" => author,
      "author_kind" => "human"
    }

    case dispatch_browse("save-class", params) do
      {:value, %{"path" => path_bin} = saved} ->
        saved(path_bin, saved)

      other ->
        edit_error(other)
    end
  end

  @doc """
  Give `class` the comment `comment`, plain text without the `///` (BT-7490,
  `save-class-comment`). It runs at once, and `flush/0` writes it to the file.

  `base_version` is the `"comment_version"` that `browse_class_definition/1` answered for
  the comment the edit started from; with another one there now it is refused as
  `stale_edit`. With `nil` it replaces whatever there is. Answers as `save_method/6` does.
  """
  def save_class_comment(class, comment, base_version, author)
      when is_binary(class) and is_binary(comment) and is_binary(author) and
             (is_nil(base_version) or is_binary(base_version)) do
    params = %{
      "class" => class,
      "comment" => comment,
      "author" => author,
      "author_kind" => "human"
    }

    params = maybe_put_param(params, "base_version", base_version)
    edited(dispatch_browse("save-class-comment", params))
  end

  @doc """
  The text of the project's file `path` with its unsaved change (BT-7490, `read-file`), the
  `version` that `save_file/4` takes, and whether a change of it is unsaved. The workspace
  refuses code and the files that it keeps closed.
  """
  @spec read_file(String.t()) ::
          {:ok, %{path: String.t(), text: String.t(), version: String.t(), unsaved: boolean()}}
          | {:error, term()}
  def read_file(path) when is_binary(path) do
    case dispatch_browse("read-file", %{"path" => path}) do
      {:value, %{"path" => path, "text" => text, "version" => version} = reply} ->
        {:ok, %{path: path, text: text, version: version, unsaved: reply["unsaved"] == true}}

      other ->
        edit_error(other)
    end
  end

  @doc """
  Give the project's file `path` the text `text`, or make the file (BT-7490, `save-file`). It
  waits in memory until `flush/0` writes it. `base_version` is the version of the text the
  edit started from, and `nil` for a file that isn't there; with another text there by now
  it is refused as `stale_edit`.
  """
  @spec save_file(String.t(), String.t(), String.t() | nil, String.t()) ::
          {:ok, String.t()} | {:error, term()}
  def save_file(path, text, base_version, author)
      when is_binary(path) and is_binary(text) and is_binary(author) and
             (is_nil(base_version) or is_binary(base_version)) do
    reply =
      dispatch_browse(
        "save-file",
        %{"path" => path, "text" => text, "author" => author, "author_kind" => "human"}
        |> maybe_put_param("base_version", base_version)
      )

    case reply do
      {:value, %{"path" => path}} -> {:ok, path}
      other -> edit_error(other)
    end
  end

  @doc """
  Revert one pending in-memory change by its `(class, selector)` (ADR 0082
  Phase 5 `Workspace changes revert:`, BT-2293). This is the ChangeLog viewer's
  per-entry "revert" action: it undoes the most recent active entry for that
  target. A changed or removed method gets its prior body back; an added method
  or a new class is removed; a removed class or a rename is restored; a redefined
  class gets its earlier source back. For a class-level entry, which has no
  selector, pass its kind (see `revert_selector/1`).

  `side` disambiguates a same-selector instance-side entry from a class-side
  one (ADR 0112, BT-3187) — e.g. an unflushed instance-side patch to `#foo` and
  a later class-side `removeSelector: #foo`, both active — which are otherwise
  indistinguishable by `(class, selector)` alone; without it the highest-`seq`
  entry wins regardless of which row the owner actually clicked "revert" on.
  Pass the `side` binary (`"instance"` / `"class"`) carried by the
  `change_history/0` row being reverted, or `nil` when it is not known (a
  new-class row has no side).

  Dispatches the `revert-method` operation. `class` and `selector` are the
  binaries carried by a `change_history/0` row.

  Returns `{:ok, class}` on a successful revert, or `{:error, reason_term}` for
  an entry that cannot be reverted (no recoverable prior source, no active entry,
  or an edit made since would be lost) / an unreachable workspace.
  """
  def revert(class, selector, side \\ nil) when is_binary(class) and is_binary(selector) do
    # `side` is optional on the wire: a row with no recorded side (a new-class
    # row) omits it, so the operation falls back to the highest-seq entry for
    # `(class, selector)`. An absent param is omitted, never sent as `nil`, which
    # `wire_params/1` would turn into the string "nil".
    params =
      %{"class" => class, "selector" => selector}
      |> maybe_put_param("side", side_param(side))

    case dispatch_browse("revert-method", params) do
      {:value, %{"class" => class_bin}} -> {:ok, to_string(class_bin)}
      other -> edit_error(other)
    end
  end

  @doc """
  Undo the unsaved ChangeLog entries with the sequence numbers `seqs` in one step
  (`Workspace changes revertAll:`), such as `agent_seqs` of the `change_history/0`
  rows. What someone else edited since is left alone.

  Returns `{:ok, reverted, left}`: how many entries were undone, and the targets
  that were left alone as `%{class, selector, reason}` maps (`selector` is `nil`
  for a whole class, and the `class` of a file is its path). When a later edit is the reason, `edited_by` says whose it is:
  "human" or "agent".
  """
  def revert_entries(seqs) when is_list(seqs) do
    case dispatch_browse("revert-entries", %{"seqs" => seqs}) do
      {:value, %{"reverted" => reverted, "left" => left}} when is_list(left) ->
        {:ok, reverted, targets_left(left)}

      other ->
        edit_error(other)
    end
  end

  @doc """
  Make the undone edits of methods with the sequence numbers `seqs` again, those that
  `revert_entries/1` was given. Returns `{:ok, methods, left}`, `left` as there: a method that
  was edited since the undo, and what is no edit of a method.
  """
  def put_back_entries(seqs) when is_list(seqs) do
    case dispatch_browse("put-back-entries", %{"seqs" => seqs}) do
      {:value, %{"put_back" => count, "left" => left}} when is_list(left) ->
        {:ok, count, targets_left(left)}

      other ->
        edit_error(other)
    end
  end

  defp targets_left(left) do
    for %{"class" => class, "selector" => selector, "reason" => reason} = left <- left do
      # What was left can be a file, which has no class: its path is its name.
      name = left["file"] || class
      target = %{class: name, selector: null_to_nil(selector), reason: reason}
      if by = left["edited_by"], do: Map.put(target, :edited_by, by), else: target
    end
  end

  @doc """
  From now on the workspace records with `turn` each change that is made on the connections
  with `key`, until `close_turn/1` or the end of `owner` (ADR 0169 Decision 4).
  """
  @spec open_turn(String.t(), String.t(), pid()) :: :ok | {:error, term()}
  def open_turn(key, turn, owner),
    do:
      agent_turn(dispatch_browse("agent-turn", %{"key" => key, "turn" => turn, "owner" => owner}))

  @spec close_turn(String.t()) :: :ok | {:error, term()}
  def close_turn(key), do: agent_turn(dispatch_browse("agent-turn", %{"key" => key}))

  @doc """
  What a save would write now (ADR 0169 Amendment 6): all of the changes that wait, or only
  `"file"`, a file that isn't code. A class or method that goes or has another name is among
  them only with `"confirm_destructive"`, except for a removed method. Each change has
  `:epoch` and `:seq`, which name it, `:what` it is for people, `:files`, the `:turns` it was
  made for, with those it was made on top of, and whether it `:removes?`.
  """
  @spec plan_save(map()) :: {:ok, %{changes: [map()], left: [map()]}} | {:error, term()}
  def plan_save(scope) do
    case dispatch_browse("plan-save", scope) do
      {:value, %{"entries" => entries, "skipped" => skipped}} ->
        left = for %{"reason" => why} = entry <- skipped, do: left_out(planned_text(entry), why)
        {:ok, %{changes: Enum.map(entries, &planned/1), left: left}}

      other ->
        edit_error(other)
    end
  end

  defp left_out(name, "destructive"),
    do: %{name: name, reason: "a removal or a new name stays out of this save"}

  defp left_out(name, why), do: %{name: name, reason: why}

  defp planned(entry) do
    %{
      epoch: entry["epoch"],
      seq: entry["seq"],
      what: planned_text(entry),
      files: entry["files"],
      turns: Enum.map([entry["turn"] | entry["on_top_of"]], &null_to_nil/1),
      removes?: entry["removes"]
    }
  end

  defp planned_text(%{"kind" => kind, "class" => class} = entry) do
    side = if entry["side"] == "class", do: " class"
    method = "#{class}#{side} » #{entry["selector"]}"

    case kind do
      "file" -> files(entry)
      "new-class" -> "#{class}, a new class"
      "class-def" -> "#{class}, its definition or comment"
      "remove-class" -> "#{class}, removed with its file #{files(entry)}"
      "rename-class" -> "#{class}, until now #{entry["old_class"]}, in #{files(entry)}"
      "remove-method" -> "#{method}, removed"
      "rename-method" -> "#{method}, until now #{entry["old_selector"]}, in #{files(entry)}"
      _ -> method
    end
  end

  # A new name is written into every file that uses the old one.
  defp files(entry), do: Enum.join(entry["files"], ", ")

  @doc """
  What a commit of `"files"` with `"message"`, on a `"new_branch"` if there is one, would do
  now (ADR 0169 Amendment 6). Each change has `:what` it is for people, and as `:turns` the
  questions that an agent changed the file for, or nil if it isn't an agent's work alone.
  `:main?` is also true if no remote says which branch is the main one.
  """
  @spec plan_commit(map()) :: {:ok, map()} | {:error, term()}
  def plan_commit(given) do
    params = %{"message" => given["message"], "files" => given["files"]}
    new = given["new_branch"]
    params = if new, do: Map.put(params, "new_branch", new), else: params

    case dispatch_browse("plan-commit", params) do
      {:value, %{"operation" => operation, "files" => files} = plan} ->
        {:ok,
         %{
           changes:
             for(
               %{"path" => path, "change" => change, "turns" => turns} <- files,
               do: %{what: commit_text(path, change), turns: null_to_nil(turns)}
             ),
           message: operation["message"],
           branch: plan["branch"],
           new_branch?: plan["new_branch"],
           main?: plan["on_main"],
           hooks: plan["hooks"],
           permit: operation
         }}

      other ->
        edit_error(other)
    end
  end

  # The remote has a minute for each of two questions, and git some time around them.
  @rpc_plan_push_timeout :timer.minutes(4)

  @doc """
  Where a push of the branch would go now, and what it would send (ADR 0169 Amendment 6), for a pull
  request with the `"title"` and the `"text"` given. Each change is a commit, with its `:files`, whose
  names begin at `:top`, and as `:turns` the question that the agent made it for, or nil. This asks the
  remote.
  """
  @spec plan_push(map()) :: {:ok, map()} | {:error, term()}
  def plan_push(given) do
    case dispatch_browse("plan-push", with_ssh_agent(given), @rpc_plan_push_timeout) do
      {:value, %{"operation" => operation, "commits" => commits} = plan} ->
        {:ok,
         %{
           changes:
             for %{"id" => id, "subject" => subject, "turn" => turn} = commit <- commits do
               id = String.slice(id, 0, 10)
               turn = null_to_nil(turn)
               more = if commit["more"], do: ", and more text"

               %{
                 id: id,
                 what: "#{id} #{subject}#{more}",
                 turns: turn && [turn],
                 files: commit["files"]
               }
             end,
           title: null_to_nil(operation["title"]),
           text: null_to_nil(operation["text"]),
           branch: plan["branch"],
           remote: plan["remote"],
           address: plan["address"],
           hooks: plan["hooks"],
           top: plan["top"],
           prefix: plan["prefix"],
           permit: operation
         }}

      other ->
        edit_error(other)
    end
  end

  defp commit_text(path, "added"), do: "#{path}, new"
  defp commit_text(path, "deleted"), do: "#{path}, deleted"
  defp commit_text(path, _changed), do: path

  @doc """
  Allow the agent with `key` to have this carried out once, while it works on `turn`. It has
  a minute for it.
  """
  @spec permit(String.t(), String.t(), {:save | :commit | :push, map()}) :: :ok | {:error, term()}
  def permit(key, turn, {kind, operation}) do
    kind = to_string(kind)
    params = %{"key" => key, "turn" => turn, "kind" => kind, "operation" => operation}

    case dispatch_browse("agent-permit", params) do
      {:value, %{"kind" => ^kind}} -> :ok
      other -> edit_error(other)
    end
  end

  defp agent_turn({:value, %{"turn" => _}}), do: :ok
  defp agent_turn(other), do: edit_error(other)

  @doc """
  What `revert_entries/1` left alone, and why, as a line of text. `you` is what the person
  is called in it.
  """
  def left_text(left, you \\ "you have")

  def left_text(%{edited_by: "human"} = left, you), do: left_line(left, "#{you} edited it since")

  def left_text(%{edited_by: "agent"} = left, _you),
    do: left_line(left, "an agent has edited it since")

  def left_text(left, _you), do: left_line(left, left.reason)

  defp left_line(%{class: class, selector: nil}, why), do: "#{class}: #{why}"
  defp left_line(%{class: class, selector: selector}, why), do: "#{class} » #{selector}: #{why}"

  @doc """
  What `revert/3` takes as the selector of a `changes/0` row, or `nil` for a kind
  of change that has no undo here.

  A change of a whole class has no selector, so its kind stands for it. Several can
  be pending for one name, such as a removed class and a new one of the same name,
  and each row must undo its own.

  A method's changes share its selector, and `revert/3` undoes the newest. So a row
  with a newer one above it (`buried`, see `mark_buried/1`), such as a rename and
  then an edit of the renamed method, has no undo until that one is undone.

  A row with `hidden_with` is undone with `revert_entries/1` and those numbers instead:
  `revert/3` would only drop the try that hides it.
  """
  def revert_selector(%{buried: true}), do: nil

  def revert_selector(%{kind: kind})
      when kind in ["new-class", "class-def", "rename-class", "remove-class"],
      do: kind

  def revert_selector(%{kind: kind, selector: selector})
      when kind in ["instance", "class", "remove-method", "rename-method"],
      do: selector

  def revert_selector(_row), do: nil

  @doc """
  Reload a `.bt` file from disk into the live image (BT-2598) — the disk→image
  reload after a content-mutating git op (a `git revert` /
  `git restore -- <path>`), so the live image matches the reverted working tree
  (image == disk, git-first / disk-as-source-of-truth, BT-2585).

  Dispatches the `reload-file` operation: it re-installs the file's classes via
  hot redefinition (which fires a `ClassLoaded` announcement on the `classes`
  stream, so subscribed surfaces refresh their open windows) and repopulates the
  workspace_meta class-source cache. `path` is the project-relative `.bt` path
  git just restored.

  Returns `{:ok, [class_name], [warning]}` (the reloaded class-name binaries
  and the reload's warning texts, such as a protocol recheck that kept the
  classes on the old provisions, BT-5776) or `{:error, reason_term}` (a
  structured `#beamtalk_error{}` for a compile failure / missing file, or
  `{:unreachable, _}` if the workspace is gone).
  """
  def reload_file(path) when is_binary(path) do
    case dispatch_browse("reload-file", %{"path" => path}) do
      {:value, %{"classes" => class_names} = value} when is_list(class_names) ->
        warnings = Map.get(value, "warnings", [])
        {:ok, Enum.map(class_names, &to_string/1), Enum.map(warnings, &to_string/1)}

      other ->
        edit_error(other)
    end
  end

  # ── Structural refactors (BT-5728) ───────────────────────────────────────

  @doc """
  Remove a method from a class (`removeSelector:`, ADR 0112) through the
  `remove-method` operation: `side` `"class"` removes the class-side method. The
  names are params, never spliced into Beamtalk source; the workspace looks the
  class up and runs the primitive `removeSelector:` runs, so the refusal
  (`selector_not_found`, …) and the ChangeLog entry are the message's.

  `author` is the ChangeLog author, kind `human`, as for `save_method/5`.

  Returns `{:ok, warnings}` — `warnings` lists why the removal's ChangeLog entry
  could not be recorded (empty when it was) — or `{:error, reason_term}`.
  """
  @spec remove_method(String.t(), String.t(), String.t(), String.t()) ::
          {:ok, [String.t()]} | {:error, term()}
  def remove_method(
        class,
        selector,
        side,
        author
      )
      when is_binary(class) and is_binary(selector) and side in ["instance", "class"] and
             is_binary(author) do
    refactor_result(
      dispatch_browse("remove-method", %{
        "class" => class,
        "selector" => selector,
        "side" => side,
        "author" => author,
        "author_kind" => "human"
      })
    )
  end

  @doc """
  Remove a class from memory (`removeFromSystem`, ADR 0113) through the
  `remove-class` operation; its file is deleted by a later confirmed flush.
  Returns as `remove_method/4` does.
  """
  @spec remove_class(String.t(), String.t()) :: {:ok, [String.t()]} | {:error, term()}
  def remove_class(class, author)
      when is_binary(class) and is_binary(author) do
    refactor_result(
      dispatch_browse("remove-class", %{
        "class" => class,
        "author" => author,
        "author_kind" => "human"
      })
    )
  end

  @doc """
  Rename a class (`renameTo:`, ADR 0114) through the `rename-class` operation.
  Returns as `remove_method/4` does.
  """
  @spec rename_class(String.t(), String.t(), String.t()) ::
          {:ok, [String.t()]} | {:error, term()}
  def rename_class(class, new_name, author)
      when is_binary(class) and is_binary(new_name) and is_binary(author) do
    refactor_result(
      dispatch_browse("rename-class", %{
        "class" => class,
        "new_name" => new_name,
        "author" => author,
        "author_kind" => "human"
      })
    )
  end

  @doc """
  Rename a method (`renameSelector:to:`, ADR 0114) through the `rename-method`
  operation: `side` `"class"` renames the class-side method. Returns as
  `remove_method/4` does.
  """
  @spec rename_method(String.t(), String.t(), String.t(), String.t(), String.t()) ::
          {:ok, [String.t()]} | {:error, term()}
  def rename_method(
        class,
        selector,
        new_selector,
        side,
        author
      )
      when is_binary(class) and is_binary(selector) and is_binary(new_selector) and
             side in ["instance", "class"] and is_binary(author) do
    refactor_result(
      dispatch_browse("rename-method", %{
        "class" => class,
        "selector" => selector,
        "new_selector" => new_selector,
        "side" => side,
        "author" => author,
        "author_kind" => "human"
      })
    )
  end

  defp refactor_result({:value, %{} = value}),
    do: {:ok, value |> Map.get("warnings", []) |> Enum.map(&to_string/1)}

  defp refactor_result(other), do: edit_error(other)

  # The runtime accepts `:instance` / `:class` as well as the wire binaries.
  defp side_param(side) when is_nil(side), do: nil
  defp side_param(side) when is_atom(side), do: Atom.to_string(side)
  defp side_param(side) when is_binary(side), do: side
  # Anything else is sent as text, so the operation refuses it with a structured
  # `invalid_argument` rather than this process raising.
  defp side_param(side), do: inspect(side)

  # An editing operation's non-success reply. Its `{:error, reason}` is already a
  # structured `#beamtalk_error{}` (the operation structures it), or
  # `{:unreachable, _}` from `dispatch_browse/2`; anything else is a contract break.
  defp edit_error({:error, reason}), do: {:error, reason}
  defp edit_error(other), do: {:error, {:unexpected_reply, other}}

  @doc """
  Flush the workspace's pending durable changes to disk (ADR 0082 `Workspace
  flush`). This is the "Save All to Disk" action — it replays the ChangeLog
  entries written by `save_method/5` into their `.bt` source files.

  Dispatches the `flush` operation, the one implementation of flush that the
  wire protocol and MCP's `flush` tool share, so the destructive-flush
  confirmation rules are the operation's, not this module's. It returns a
  `FlushResult`-shaped summary on success (never raises on a normal conflict) or
  a structured `#beamtalk_error{}` on a hard runtime error. The summary's
  `conflicts` / `skipped` lists carry recoverable conditions (external-edit
  conflicts, non-flushable stdlib patches, withheld destructive entries) for the
  caller to render.

  `opts` scope and confirm the flush, mirroring the operation's params:

    * `:class`, `:file`, `:kind` — at most one; scope the flush to one class, one
      source file or one ChangeEntry kind (e.g. `"new-class"`)
    * `:selector` — scope the flush to one method selector, alone or with
      `:class` (not with `:file` or `:kind`)
    * `:confirm_destructive` — `true` also applies pending Tier 2 entries
      (`remove-class`, `rename-class`, `rename-method`) within that scope;
      anything but the boolean `true` leaves them withheld (reported in `skipped`)

  Returns `{:ok, summary_map}` (binary keys: `"flushed"`, `"files"`,
  `"newClasses"`, `"removedClasses"`, `"skipped"`, `"conflicts"`) or
  `{:error, reason_term}`.
  """
  def flush(opts \\ []) when is_list(opts) do
    params =
      for {key, param} <- [
            class: "class",
            file: "file",
            kind: "kind",
            selector: "selector",
            confirm_destructive: "confirm_destructive"
          ],
          (value = Keyword.get(opts, key)) != nil,
          into: %{},
          do: {param, value}

    case dispatch_browse("flush", params) do
      {:value, summary} when is_map(summary) -> {:ok, summary}
      other -> edit_error(other)
    end
  end

  @doc """
  Read the workspace's `autoflush` setting (ADR 0082 Phase 4, BT-2290) — whether a
  per-method save writes through to disk immediately (`true`) or only patches the
  live image until an explicit `flush/0` (`false`, the default).

  Read through `info/0` (one `info` operation). A setting that could not be
  read is `{:error, reason}`, never `false`: the page says that it does not know.
  """
  @spec autoflush() :: boolean() | {:error, term()}
  def autoflush do
    with {:ok, %{settings: %{autoflush: on}}} <- info(), do: on
  end

  @doc """
  The workspace's project: its name, the packages it depends on itself, without those
  that came with them, the class that starts its application, and which of `README.md`
  and `AGENTS.md` it has, and the version of Beamtalk that runs it. `nil` without one, or when the workspace does not say.
  """
  @spec project() ::
          %{
            name: String.t(),
            dependencies: [String.t()] | nil,
            supervisor: String.t() | nil,
            texts: [String.t()],
            beamtalk: String.t() | nil
          }
          | nil
  def project do
    case info() do
      {:ok, %{project: %{} = project, version: version}} ->
        Map.put(project, :beamtalk, version[:runtime_version])

      _other ->
        nil
    end
  end

  @doc """
  The project's `README.md` or `AGENTS.md`, through the `project-text` operation, which
  reads no other file and cuts a long one.
  """
  @spec project_text(String.t()) ::
          {:ok, %{text: String.t(), truncated: boolean()}} | {:error, term()}
  def project_text(name) do
    case dispatch_browse("project-text", %{"name" => name}) do
      {:value, %{"text" => text} = reply} when is_binary(text) ->
        {:ok, %{text: text, truncated: reply["truncated"] == true}}

      {:error, _} = error ->
        error

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  How the project's application is (BT-7373): its `state` (`"starting"`, `"running"`,
  `"stopped"`, `"failed"` or `"not_started"`), its `name`, the `reason` in a line and the
  whole `report` if it doesn't run, and the environment variables that the report says are
  `missing`; and the name its `workspace` was opened by, if that isn't the project's own.
  It has no `name` if only a package that the project needs didn't start. `nil` for a
  project without one, or from a workspace too old to say.
  """
  @spec application() :: map() | nil | {:error, term()}
  def application do
    case info() do
      {:ok, %{application: %{} = application, workspace_id: id}} ->
        Map.put(application, :workspace, chosen_name(id))

      {:ok, _none} ->
        nil

      {:error, reason} ->
        {:error, reason}
    end
  end

  # An id that Beamtalk made up from the project's folder has 12 hex digits.
  defp chosen_name(id) when is_binary(id), do: if(id =~ ~r/\A[0-9a-f]{12}\z/, do: nil, else: id)
  defp chosen_name(_unknown), do: nil

  @doc """
  Start the project's application if it doesn't run, through the `start-application`
  operation. Answers how it is then, as `application/0` does.
  """
  @spec start_application() :: {:ok, map() | nil} | {:error, term()}
  def start_application do
    case dispatch_simple("start-application", %{}) do
      {:value, application} when is_map(application) ->
        {:ok, normalize_application(application)}

      {:error, reason} ->
        {:error, reason}

      {:badrpc, reason} ->
        {:error, {:unreachable, reason}}

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  The loaded packages, through the `packages` operation (BT-7367): binary-keyed maps with
  `name`, `version`, `class_count`, `dependencies`, and what each says about itself in
  `description`, `licenses`, `repository` and `documentation`. `fetched_from` is the page
  of the repository that a dependency came from, and `fetched_commit` the commit.
  `repository_directory` is where in its `repository` the package is, unless at the top. An
  older workspace has only the first four.
  """
  @spec packages() :: {:ok, [map()]} | {:error, term()}
  def packages do
    case dispatch_browse("packages", %{}) do
      {:value, %{"packages" => rows}} when is_list(rows) -> {:ok, rows}
      {:error, _} = error -> error
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  The start of the `README.md` of a loaded package, through the `package-readme` operation,
  or `nil` if it has none. The package's authors wrote it.
  """
  @spec package_readme(String.t()) ::
          {:ok, %{text: String.t(), truncated: boolean()} | nil} | {:error, term()}
  def package_readme(package) do
    case dispatch_browse("package-readme", %{"package" => package}) do
      {:value, %{"text" => text} = reply} when is_binary(text) ->
        {:ok, %{text: text, truncated: reply["truncated"] == true}}

      {:value, %{"text" => none}} when none in [nil, :null] ->
        {:ok, nil}

      {:error, _} = error ->
        error

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  @doc """
  Snapshot the live supervision tree (ADR 0092, BT-5825) in the `default` scope: the
  workspace tree with runtime plumbing filtered, the `process-tree` operation. The rows
  are the ones MCP's `supervision_tree` shows: binary-keyed maps with `pid`,
  `registeredName`, `kind`, `class`, `childCount`, `isSupervisor` and
  `parentPid`. The workspace answers at most 500 (BT-5821).

  Returns `{:ok, rows, truncated}`, where `truncated` is the workspace's own
  flag, or `{:error, reason}`.
  """
  @spec supervision_tree() :: {:ok, [map()], boolean()} | {:error, term()}
  def supervision_tree, do: tree_result(dispatch_browse("process-tree", %{}))

  defp tree_result({:value, %{"nodes" => rows} = reply}) when is_list(rows),
    do: {:ok, rows, Map.get(reply, "truncated", false) == true}

  defp tree_result({:error, _} = error), do: error
  defp tree_result(other), do: {:error, {:unexpected_reply, other}}

  @doc """
  The workspace's identity and settings, through the `info` operation: its
  version report, node name, workspace id, the settings a client needs and its
  project (`nil` without one).

  Returns `{:ok, %{version: map, node: binary, workspace_id: binary,
  settings: %{autoflush: boolean}, project: %{name: binary,
  dependencies: [binary] | nil, supervisor: binary | nil, texts: [binary]} | nil,
  application: map | nil}}` (`application/0`)
  or `{:error, reason}`. `version` has the
  `beamtalk_version:get/0` keys (`:runtime_version`, `:protocol_version`,
  `:otp_release`, `:erts_version`).
  """
  @spec info() :: {:ok, map()} | {:error, term()}
  def info do
    # A cheap read: the short timeout, so the readiness probe stays quick.
    case request_op("info", %{}, self(), @rpc_timeout) do
      {:value, info} when is_map(info) -> {:ok, normalize_info(info)}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> edit_error(other)
    end
  end

  @version_keys Map.new(
                  ~w(runtime_version protocol_version otp_release erts_version),
                  &{&1, String.to_atom(&1)}
                )

  # The wire shape has binary keys. The version report keeps the atom keys the
  # readiness endpoint and its callers have always read; the rest is atomised
  # by name, never from remote text.
  defp normalize_info(info) do
    version =
      info
      |> Map.get("version", %{})
      |> Map.new(fn {key, value} -> {version_key(key), value} end)

    settings = Map.get(info, "settings", %{})

    %{
      version: version,
      node: Map.get(info, "node"),
      workspace_id: Map.get(info, "workspace_id"),
      settings: %{autoflush: Map.get(settings, "autoflush") == true},
      project: normalize_project(Map.get(info, "project")),
      application: normalize_application(Map.get(info, "application"))
    }
  end

  defp normalize_application(%{"state" => state} = application)
       when is_binary(state) and state != "none" do
    %{
      state: state,
      name: application["name"],
      reason: application["reason"],
      report: application["report"],
      missing: application["missing"] || []
    }
  end

  # No application, or a workspace too old to say.
  defp normalize_application(_none), do: nil

  # `dependencies` is nil when the workspace is too old to say which ones it has.
  defp normalize_project(%{"name" => name} = project) when is_binary(name) do
    dependencies = project["dependencies"]
    supervisor = project["supervisor"]

    %{
      name: name,
      dependencies: if(is_list(dependencies), do: dependencies),
      supervisor: if(is_binary(supervisor), do: supervisor),
      texts: List.wrap(project["texts"])
    }
  end

  # No project, or a workspace too old to say.
  defp normalize_project(_none), do: nil

  defp version_key(key), do: Map.get(@version_keys, key, key)

  @doc """
  List the workspace's active change history (ADR 0082 `Workspace changes`) — the
  per-method ChangeLog entries that are dirty (installed in memory, not yet
  flushed to disk). This is the ChangeLog-coherence view: after `save_method/5`,
  the saved `(class, selector)` should appear here.

  Dispatches the `changes` operation: up to 500 ChangeLog entries (pending ones
  kept first, BT-5728) in a **single round trip**, the same entries that back the `change_log.bt` / `change_entry.bt`
  value objects, as wire-shaped maps (binary keys, `null` for an absent value).
  Each is read into an atom-keyed map by field name, then we keep only the
  entries flagged `active` (current epoch, not orphaned, not yet flushed — the
  exact `Workspace changes` predicate) and render display rows newest-first.

  Returns `{:ok, rows, truncated}`: the list of row maps, and whether the
  pending view itself may be cut (BT-5791), so the Changes pane can say so: the
  reply's `pending_truncated`. Returns
  `{:error, reason}` if the workspace is unreachable or returns an unexpected
  shape.
  """
  def change_history do
    with {:ok, rows, cut, _turns} <- changes_and_turns(), do: {:ok, rows, cut}
  end

  @doc """
  `change_history/0`, and what was changed for each question to an agent
  (`BtAttach.Agent.Turns.read/4`), from the same reply.
  """
  def changes_and_turns do
    case dispatch_browse("changes", %{}) do
      {:value, %{"entries" => entries} = reply} when is_list(entries) ->
        entries = Enum.map(entries, &entry_from_wire/1)
        open = Map.get(reply, "open_turns", [])
        defined = Map.get(reply, "defined_classes", %{})
        turns = Turns.read(entries, undone_with(entries), open, defined)
        {:ok, pending_rows(entries), Map.get(reply, "pending_truncated") == true, turns}

      {:error, _reason} = error ->
        error

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  # A ChangeEntry as the `changes` operation sends it (binary keys, `null` for
  # an absent value) read into the atom-keyed map `pending_rows/1` renders from.
  # Keys are mapped by name from a fixed list, so remote text never makes an atom.
  @entry_keys Map.new(
                ~w(seq className selector kind side intent flushable authorKind sourceFile
                   orphan priorEpoch flushed active shadowed clean diff oldClass oldSelector files
                   holdsAutoflush hiddenByTries turn loggedAt file),
                &{&1, String.to_atom(&1)}
              )

  # A changed file has no class. Its path stands in for one, as what it is called.
  defp entry_from_wire(entry) when is_map(entry) do
    entry =
      for {key, value} <- entry, atom = Map.get(@entry_keys, key), into: %{} do
        {atom, null_to_nil(value)}
      end

    if entry[:kind] in ["file", :file],
      do: Map.put(entry, :className, entry[:file] || entry[:sourceFile] || ""),
      else: entry
  end

  defp null_to_nil(:null), do: nil
  defp null_to_nil(value), do: value

  # The same for every value in an answer.
  defp nils_in(%{} = map), do: Map.new(map, fn {key, value} -> {key, nils_in(value)} end)
  defp nils_in(list) when is_list(list), do: Enum.map(list, &nils_in/1)
  defp nils_in(value), do: null_to_nil(value)

  @doc """
  Current live snapshot of reload-induced findings (ADR 0105 Phase 1,
  BT-2779): every `beamtalk_recheck:finding()` currently recorded for any
  caller class, via the `reload-findings` operation — already
  flattened and deterministically sorted by the findings store itself
  (`{owner, selector, message}`). The page's first-load counterpart to the
  `reload_check` push stream
  (`subscribe_reload_check/1`), the same relationship `change_history/0` has
  to `subscribe_classes/1`.

  Returns `{:ok, [map()]}` (possibly empty), or `{:error, reason}` on a
  dispatch failure, mirroring `change_history/0`. Each map uses the same
  field names + line-based call-site references the LSP/REPL surfaces
  render from — not the byte-offset span the workspace re-check computed it
  against, since there is no on-disk-position mapping for that span (see
  `beamtalk_recheck.erl`'s `finding()` doc) and every other surface already
  works from the site's xref-recorded line instead.
  """
  @spec reload_findings() :: {:ok, [map()]} | {:error, term()}
  def reload_findings do
    case dispatch_browse("reload-findings", %{}) do
      {:value, %{"findings" => findings}} when is_list(findings) ->
        {:ok, Enum.map(findings, &(&1 |> finding_from_wire() |> normalize_finding()))}

      {:error, _reason} = error ->
        error

      other ->
        {:error, {:unexpected_reply, other}}
    end
  end

  # One finding as the `reload-findings` operation sends it (the wire shape the
  # `reload_check` push frame also uses: camelCase keys, `null` for absent) read
  # into the atom-keyed map `normalize_finding/1` takes.
  defp finding_from_wire(finding) when is_map(finding) do
    %{
      owner: Map.get(finding, "owner"),
      changed_class: Map.get(finding, "changedClass"),
      selector: Map.get(finding, "selector"),
      classification: Map.get(finding, "classification"),
      severity: Map.get(finding, "severity"),
      category: null_to_nil(Map.get(finding, "category")),
      message: Map.get(finding, "message"),
      note: null_to_nil(Map.get(finding, "note")),
      sites:
        for site <- Map.get(finding, "sites", []) do
          %{
            method: Map.get(site, "method"),
            class_side: Map.get(site, "classSide") == true,
            line: Map.get(site, "line", 0)
          }
        end
    }
  end

  @doc """
  Normalize one `beamtalk_recheck:finding()` map (atom keys, straight off
  `:rpc.call/4`) into the shape `reload_findings/0` and the LiveView's
  `ReloadCheckCompleted` handler both render from. Public because the
  `handle_info` clause for the live push (`normalize_reload_event/1`) needs
  the exact same per-finding shape `reload_findings/0`'s initial read uses —
  the panel must render identically regardless of which path populated it.
  """
  @spec normalize_finding(map()) :: map()
  def normalize_finding(finding) when is_map(finding) do
    %{
      owner: to_string(Map.get(finding, :owner)),
      changed_class: to_string(Map.get(finding, :changed_class)),
      selector: to_string(Map.get(finding, :selector)),
      classification: to_string(Map.get(finding, :classification)),
      severity: to_string(Map.get(finding, :severity)),
      category: nilify(Map.get(finding, :category)),
      message: to_string(Map.get(finding, :message)),
      note: nilify(Map.get(finding, :note)),
      sites: Enum.map(Map.get(finding, :sites, []), &normalize_site/1)
    }
  end

  defp normalize_site(site) when is_map(site) do
    %{
      method: to_string(Map.get(site, :method)),
      class_side: Map.get(site, :class_side) == true,
      line: Map.get(site, :line, 0)
    }
  end

  @doc """
  Normalize a `'ReloadCheckCompleted'` announcement payload (ADR 0105 Phase
  1, BT-2779 — built by `beamtalk_repl_loader_recheck:publish_recheck_outcome/5`)
  into `{changed_class, checked_owners, findings}`: `changed_class` as a
  binary, `checked_owners` as a list of binaries, `findings` normalized via
  `normalize_finding/1`.

  The LiveView's `handle_info` clause applies these via clearing-by-
  replacement (ADR 0105 §Mechanism step 4) **scoped to `{owner,
  changed_class}`**, not to owner alone: drop every currently-held finding
  whose `owner` is in `checked_owners` *and* whose `changed_class` matches
  this event's, then append `findings`. Scoping by owner alone would let one
  changed class's reload silently discard a *different* changed class's
  still-valid finding for the same caller (a caller broken by two
  independently-reloading dependencies must keep both findings until each
  is independently fixed) — mirrors
  `beamtalk_workspace_findings_store`'s `origin_key()` server-side.
  """
  @spec normalize_reload_event(map()) :: {String.t(), [String.t()], [map()]}
  def normalize_reload_event(event) when is_map(event) do
    changed_class = event |> Map.get(:changedClass) |> to_string()
    owners = event |> Map.get(:checkedOwners, []) |> Enum.map(&to_string/1)
    findings = event |> Map.get(:findings, []) |> Enum.map(&normalize_finding/1)
    {changed_class, owners, findings}
  end

  # Erlang's "missing value" idiom (`undefined`) crosses `:rpc.call/4` as the
  # atom `:undefined`, distinct from Elixir's own `nil` — normalise both to
  # `nil` for the template.
  defp nilify(nil), do: nil
  defp nilify(:undefined), do: nil
  defp nilify(value), do: to_string(value)

  @doc """
  Working-tree git status for the workspace project root (ADR 0082, BT-2586).

  Dispatches the `git-status`
  operation (BT-5205; a shell-out to system `git` parsed into typed maps), so it
  runs where the `.bt` working tree lives. Returns
  `{:ok, status_map}` where `status_map` has `:branch`, `:upstream`, `:ahead`,
  `:behind` and `:files` (each `%{path:, index:, worktree:}`), or `{:error,
  reason}` when the workspace is unreachable, the project is not a git repo, or
  `git` is absent.
  """
  def git_status do
    case dispatch_browse("git-status", %{}) do
      {:value, %{"files" => files} = status} when is_list(files) ->
        {:ok,
         %{
           branch: null_to_nil(Map.get(status, "branch")),
           upstream: null_to_nil(Map.get(status, "upstream")),
           ahead: Map.get(status, "ahead", 0),
           behind: Map.get(status, "behind", 0),
           truncated: Map.get(status, "truncated", false),
           files: Enum.map(files, &git_file_from_wire/1)
         }}

      other ->
        git_result_error(other)
    end
  end

  defp git_file_from_wire(file) when is_map(file) do
    %{
      path: Map.get(file, "path"),
      index: git_state(Map.get(file, "index")),
      worktree: git_state(Map.get(file, "worktree"))
    }
  end

  # The status words `beamtalk_git` produces, as literals: remote text never
  # makes an atom, and a word this node does not know stays text. A test
  # (`workspace_git_states_test.exs`) reads `beamtalk_git.erl` and fails when it
  # names a word that is not here.
  @git_states %{
    "unmodified" => :unmodified,
    "modified" => :modified,
    "added" => :added,
    "deleted" => :deleted,
    "renamed" => :renamed,
    "copied" => :copied,
    "unmerged" => :unmerged,
    "type_changed" => :type_changed,
    "untracked" => :untracked,
    "ignored" => :ignored
  }

  @doc false
  def git_state_words, do: Map.keys(@git_states)

  defp git_state(word), do: Map.get(@git_states, word, word)

  # A refusal or failure from a git operation (`dispatch_browse/2` has already
  # turned a badrpc into `{:error, {:unreachable, _}}`), or a reply of the wrong
  # shape.
  defp git_result_error({:error, reason}), do: {:error, reason}
  defp git_result_error(other), do: {:error, {:unexpected_reply, other}}

  @doc """
  Unified diff for a single path: working-tree-vs-HEAD and staged-vs-HEAD.

  `path` must be relative to the project root with no `..` segment; the
  operation refuses anything else (`{:error, %BeamtalkError{kind:
  :invalid_argument}}`-shaped term). Output is capped at 1 MiB per side.

  Returns `{:ok, %{worktree: binary, staged: binary, truncated: boolean}}` (diff
  text passed through verbatim; `truncated` is true when the workspace cut a side
  at 1 MiB), or `{:error, reason}`.
  """
  def git_diff(path) when is_binary(path) do
    case dispatch_browse("git-diff", %{"path" => path}) do
      {:value, %{"worktree" => worktree, "staged" => staged} = diff}
      when is_binary(worktree) and is_binary(staged) ->
        # A string, or nothing when the working-tree side was cut.
        version = if is_binary(diff["version"]), do: diff["version"]

        {:ok,
         %{
           worktree: worktree,
           staged: staged,
           truncated: Map.get(diff, "truncated", false),
           version: version
         }}

      other ->
        git_result_error(other)
    end
  end

  @doc """
  The most recent `count` commits as `{:ok, [%{sha:, short_sha:, subject:,
  author:, ts:}]}`, or `{:error, reason}`. The workspace caps `count` at 500.
  """
  def git_log(count) when is_integer(count) and count > 0 do
    case dispatch_browse("git-log", %{"count" => count}) do
      {:value, %{"commits" => commits}} when is_list(commits) ->
        {:ok, Enum.map(commits, &git_commit_from_wire/1)}

      other ->
        git_result_error(other)
    end
  end

  @commit_keys %{
    "sha" => :sha,
    "short_sha" => :short_sha,
    "subject" => :subject,
    "author" => :author,
    "ts" => :ts
  }

  defp git_commit_from_wire(commit) when is_map(commit) do
    for {key, value} <- commit, atom = Map.get(@commit_keys, key), into: %{}, do: {atom, value}
  end

  @doc "Stage a single path (`git add`). Returns `{:ok, nil}` or `{:error, reason}`."
  def git_stage(path) when is_binary(path),
    do: git_mutation_result(dispatch_browse("git-stage", %{"path" => path}))

  @doc "Unstage a single path (`git restore --staged`). Returns `{:ok, nil}` or `{:error, reason}`."
  def git_unstage(path) when is_binary(path),
    do: git_mutation_result(dispatch_browse("git-unstage", %{"path" => path}))

  @doc """
  Commit the staged index with `message` (`git commit -m`). Invokes system `git`
  so hooks/signing/config apply. The message travels as one structured param,
  never through a shell. Returns `{:ok, nil}` or `{:error, reason}`.

  `branch` is the one that was shown (`""` for none). When another is checked out by
  now, nothing is committed and the error is `stale_branch`.
  """
  def git_commit(message, branch) when is_binary(message) and is_binary(branch),
    do:
      git_mutation_result(
        dispatch_browse("git-commit", %{"message" => message, "branch" => branch})
      )

  @doc """
  The branch that is checked out, the remote a push of it goes to and that remote's
  default branch as far as it is known without asking it (`name`, `remote`, `main`), how
  many commits are still to push (`unpushed`), the address where the pushed branch
  becomes a pull request (`page`) and the push as a line for the terminal (`command`):
  `{:ok, map}`, each nil if there is none, or `{:error, reason}`.
  """
  def git_branch do
    case dispatch_browse("git-branch", %{}) do
      {:value, %{"branch" => name, "unpushed" => unpushed} = value} ->
        {:ok,
         %{
           name: null_to_nil(name),
           remote: null_to_nil(value["remote"]),
           main: null_to_nil(value["main"]),
           unpushed: unpushed,
           page: null_to_nil(value["page"]),
           command: null_to_nil(value["command"])
         }}

      other ->
        git_result_error(other)
    end
  end

  # The workspace gives a push 15 min and the calls before it 2 min in all, and its answer
  # to one that took longer has to arrive as well.
  @rpc_push_timeout :timer.minutes(18)

  @doc """
  Push `branch`, which has to be the one that is checked out, to its remote. Returns
  `{:ok, %{pushed:, remote:, main:, page:}}`; `pushed` is false when it is the remote's
  default branch and `main_too` is false, and nothing was sent then.

  The workspace has no ssh agent in its environment, so it gets the address of this
  front's.
  """
  def git_push(branch, main_too) when is_binary(branch) and is_boolean(main_too) do
    params = %{"branch" => branch, "main_too" => main_too}

    case dispatch_browse("git-push", with_ssh_agent(params), @rpc_push_timeout) do
      {:value, %{"pushed" => pushed, "remote" => remote} = value} ->
        {:ok,
         %{
           pushed: pushed,
           remote: remote,
           main: null_to_nil(value["main"]),
           page: null_to_nil(value["page"])
         }}

      other ->
        git_result_error(other)
    end
  end

  defp with_ssh_agent(params) do
    case System.get_env("SSH_AUTH_SOCK") do
      socket when socket in [nil, ""] -> params
      socket -> Map.put(params, "ssh_auth_sock", socket)
    end
  end

  @doc """
  Make the branch `name` and go to it (`git switch --create`), with what is not
  committed. A name that is taken is refused. Returns `{:ok, %{name:, hook:}}`, where
  `hook` is what the repository's hook printed when it failed after that, or nil.
  """
  def git_new_branch(name) when is_binary(name) do
    case dispatch_browse("git-new-branch", %{"name" => name}) do
      {:value, %{"branch" => made, "hook" => hook}} ->
        {:ok, %{name: made, hook: null_to_nil(hook)}}

      other ->
        git_result_error(other)
    end
  end

  @doc """
  Discard a working-tree change for a single path (`git restore --`) — the
  human counterpart to the agent ChangeLog `revert:`. Returns `{:ok, nil}` or
  `{:error, reason}`.
  """
  def git_revert_file(path) when is_binary(path),
    do: git_mutation_result(dispatch_browse("git-revert-file", %{"path" => path}))

  @doc """
  `git_revert_file/1`, but only what the diff with version `shown` showed. When the
  file has changed since, nothing is discarded and the error is `stale_diff`.
  """
  def git_revert_file(path, shown) when is_binary(path) and is_binary(shown) do
    params = %{"path" => path, "shown" => shown}
    git_mutation_result(dispatch_browse("git-revert-file", params))
  end

  # The mutating git ops all answer `{:value, _}`; callers get `{:ok, nil}`.
  defp git_mutation_result({:value, _}), do: {:ok, nil}
  defp git_mutation_result(other), do: git_result_error(other)

  @doc false
  # Pure: reduce the raw change-entry value maps to the pending view and render
  # display rows newest-first. The pending view is active AND not shadowed, so
  # repeated patches/reverts of one method collapse to the latest entry — one
  # row per dirty method, matching `ChangeLog activeEntries` on every other
  # surface (BT-2574). Unit-tested directly (no RPC).
  def pending_rows(entries) when is_list(entries) do
    agent_seqs = agent_seqs(entries)
    file_seqs = file_seqs(entries)
    turns = Turns.of_methods(entries)

    # Autoflush is on and waits (ADR 0169 Decision 4).
    holds_autoflush = Enum.any?(entries, &(Map.get(&1, :holdsAutoflush, false) == true))

    entries
    |> Enum.filter(&pending_entry?/1)
    |> Enum.map(fn entry ->
      entry
      |> entry_to_row()
      |> Map.put(:agent_seqs, Map.get(agent_seqs, owner(entry), []))
      |> Map.put(:file_seqs, if(file?(entry), do: file_seqs[entry.className], else: []))
      |> Map.put(:holds_autoflush, holds_autoflush)
      |> Map.put(:hidden_with, hidden_with(entry))
      |> Map.put(:turns, Map.get(turns, Turns.key(entry), []))
    end)
    |> Enum.reverse()
    |> mark_buried()
  end

  @doc """
  Set `buried` on each of `rows`, newest first: whether a newer row changes the same
  method. A row without a side may be about either one.
  """
  def mark_buried(rows) do
    {rows, _newer} =
      Enum.map_reduce(rows, [], fn row, newer ->
        {Map.put(row, :buried, Enum.any?(newer, &same_method?(&1, row))), [row | newer]}
      end)

    rows
  end

  defp same_method?(%{selector: selector}, _row) when selector in [nil, "(class)"], do: false

  defp same_method?(a, b) do
    a.class == b.class and a.selector == b.selector and
      (a[:side] == b[:side] or nil in [a[:side], b[:side]])
  end

  # For an edit that later tries of the same method hide: its `seq` and theirs, which are
  # undone together. Undoing the newest alone would bring the edit back. `nil` for any
  # other entry.
  defp hidden_with(%{hiddenByTries: [_ | _] = tries, seq: seq}), do: [seq | tries]
  defp hidden_with(_entry), do: nil

  # What agents changed in each class and is not saved. That includes edits with no
  # row of their own, because a later edit replaced them or the method is back to
  # what the file says: undoing the agent's work undoes those too.
  defp agent_seqs(entries) do
    with_it = undone_with(entries)

    entries
    |> Enum.filter(&match?(%{active: true, authorKind: "agent"}, &1))
    |> Enum.group_by(&owner/1, &with_it[&1.seq])
    |> Map.new(fn {class, seqs} -> {class, seqs |> List.flatten() |> Enum.uniq()} end)
  end

  # A class can have the name of a file, such as `LICENSE`.
  defp owner(entry), do: {file?(entry), entry[:className]}

  defp file?(entry), do: to_string(entry[:kind]) == "file"

  # Every unsaved edit of a file, whoever made it. Undoing its row takes all of them back, so
  # that the file is as it is on disk.
  defp file_seqs(entries) do
    entries
    |> Enum.filter(&(file?(&1) and &1[:active] == true))
    |> Enum.group_by(& &1.className, & &1.seq)
  end

  # The numbers that undo each unsaved entry, its own first.
  #
  # Somebody's later tries of the same method go with it when the last one says what the
  # file says. Such a try has no row, and with it left in place the workspace would leave
  # the agent's edit too, for the next save to write. A try that says something else is
  # that person's work and stays.
  defp undone_with(entries) do
    as_in_file = for %{clean: true, seq: seq} <- entries, into: MapSet.new(), do: seq

    for %{active: true, seq: seq} = entry <- entries, into: %{} do
      tries = Map.get(entry, :hiddenByTries) || []
      {seq, if(List.last(tries) in as_in_file, do: [seq | tries], else: [seq])}
    end
  end

  # A change entry belongs in the pending view when it is active (current epoch,
  # not orphaned, not flushed), NOT shadowed by a newer entry for the same
  # `(class, selector)`, and NOT clean (still differs from disk). `shadowed`
  # collapses repeated patches/reverts of one method to its latest entry; `clean`
  # drops a method reverted back to its on-disk body ("disappear when clean",
  # BT-2575). Both mirror `ChangeLog activeEntries`, so the pane stays consistent
  # with `Workspace changes` on every other surface. Older workspace builds may
  # not emit these flags; absence defaults to not-shadowed / not-clean.
  #
  # An edit that only a later try shadows stays in the view: a save writes the edit, not
  # the try.
  defp pending_entry?(%{active: true} = entry) do
    hidden_with(entry) != nil or
      (Map.get(entry, :shadowed, false) != true and Map.get(entry, :clean, false) != true)
  end

  defp pending_entry?(_), do: false

  # Conflicts of a file that was written all the same.
  @written_conflicts ~w(old_file_kept flush_marker_failed)

  @doc """
  The conflicts of a `FlushResult` summary as an error message, or `nil` when it
  has none (BT-5206). A flush that returns conflicts did not write those files, or
  did not finish with them (their `detail` then says what is left to do), so a
  caller shows this in place of its success message. Keys are atoms, or
  strings.
  """
  @spec format_flush_conflicts(term()) :: String.t() | nil
  def format_flush_conflicts(summary) when is_map(summary) do
    case summary |> summary_field(:conflicts, []) |> List.wrap() do
      [] ->
        nil

      conflicts ->
        {written, unwritten} =
          Enum.split_with(
            conflicts,
            &(conflict_field(&1, :reason, "unknown") in @written_conflicts)
          )

        not_written =
          Enum.map_join(unwritten, "; ", fn conflict ->
            file = conflict_field(conflict, :file, "?")
            "#{file} (#{conflict_field(conflict, :reason, "unknown")})"
          end)

        unfinished =
          Enum.map(written, fn conflict ->
            file = conflict_field(conflict, :file, "?")
            "#{file}: #{conflict_field(conflict, :detail, "written, but not finished")}"
          end)

        ["Flush found #{length(conflicts)} conflict(s)"]
        |> maybe_append(unwritten != [], "not written: #{not_written}")
        |> Kernel.++(unfinished)
        |> Enum.join("; ")
    end
  end

  def format_flush_conflicts(_other), do: nil

  defp conflict_field(conflict, key, default) when is_map(conflict),
    do: conflict |> summary_field(key, default) |> to_string()

  defp conflict_field(_conflict, _key, default), do: default

  defp summary_field(map, key, default) do
    Map.get(map, key, Map.get(map, Atom.to_string(key), default))
  end

  defp maybe_append(parts, false, _text), do: parts
  defp maybe_append(parts, true, text), do: parts ++ [text]

  # Render one ChangeEntry value map (atom-keyed, read from the `changes`
  # operation's wire map by `entry_from_wire/1`) to a display row. `className` and
  # `selector` arrive as binaries (`selector` is `nil` for a new-class entry);
  # `to_string/1` renders either form verbatim. We read
  # every key defensively with a default so a future field addition can't crash
  # the pane.
  defp entry_to_row(entry) when is_map(entry) do
    %{
      class: to_string(Map.get(entry, :className, "")),
      selector: present_selector(Map.get(entry, :selector)),
      kind: to_string(Map.get(entry, :kind, "")),
      intent: to_string(Map.get(entry, :intent, "")),
      flushable: Map.get(entry, :flushable, false) == true,
      flushed: Map.get(entry, :flushed, false) == true,
      author_kind: to_string(Map.get(entry, :authorKind, "")),
      diff: present_diff(Map.get(entry, :diff)),
      # Every file the change still has to be written to (`PendingFile`).
      files: Map.get(entry, :files) || [],
      # `Workspace moveClass:to:` is logged as a rename that keeps the name.
      moved: moved?(entry),
      # What a renamed method or class was called.
      was: was(entry),
      # ADR 0112 (BT-3187): "instance"/"class", or nil for a sideless
      # (new-class) entry. Threaded back into `revert/3` by the ChangeLog
      # viewer's per-row revert button so a same-selector instance-side/
      # class-side pair is not ambiguous.
      side: present_side(Map.get(entry, :side))
    }
  end

  defp was(%{kind: kind} = entry) do
    case to_string(kind) do
      "rename-method" -> entry[:oldSelector]
      "rename-class" -> entry[:oldClass]
      _ -> nil
    end
    |> then(&if(&1, do: to_string(&1)))
  end

  defp was(_entry), do: nil

  defp moved?(entry) do
    to_string(entry[:kind]) == "rename-class" and entry[:oldClass] != nil and
      to_string(entry[:oldClass]) == to_string(entry[:className])
  end

  # ChangeLog selector is nil for a new-class entry; show a placeholder.
  defp present_selector(nil), do: "(class)"
  defp present_selector(value), do: to_string(value)

  # The net on-disk → in-memory unified diff (BT-2575), or nil when the runtime
  # computed none (clean, or not computable). `nil` over distribution arrives as
  # the atom `nil`; anything non-binary degrades to nil so the pane never renders
  # a junk value.
  defp present_diff(diff) when is_binary(diff) and diff != "", do: diff
  defp present_diff(_), do: nil

  # ChangeEntry `side` (ADR 0112, BT-3187) arrives as the atom `nil` (a
  # sideless new-class entry), or `instance`/`class`. Render the atom
  # verbatim as a binary for the row/`revert/3`; keep `nil` as `nil` (not the
  # string `"nil"`) so it round-trips as "no side constraint".
  defp present_side(nil), do: nil
  defp present_side(side), do: to_string(side)

  defp dispatch_inspect_result(result) do
    case result do
      {:inspect, fields} when is_map(fields) -> {:ok, fields}
      {:inspect, other} -> {:ok, other}
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  # Dispatch `inspect` through the op layer. `request/3` returns the `{:inspect, _}` term
  # directly — JSON encoding (`encode/2`) is never invoked, so the fields stay
  # live terms with their messageable pids intact.
  defp dispatch_inspect(pid) when is_pid(pid) do
    # inspect ignores SessionPid; pass self() purely to satisfy request/3.
    request_op("inspect", %{"actor" => pid}, self(), @rpc_timeout)
  end

  defp dispatch_pid_stats_result(result) do
    case result do
      # The pid-stats op returns `{:value, stats_map}` (already wire-shaped,
      # binary-keyed) — the dist path returns the term directly, no JSON encode.
      {:value, stats} when is_map(stats) -> {:ok, stats}
      {:error, reason} -> {:error, reason}
      {:badrpc, reason} -> {:error, {:unreachable, reason}}
      other -> {:error, {:unexpected_reply, other}}
    end
  end

  # Build the `pid-stats` request as a flat map (`actor` top-level, mirroring
  # `dispatch_inspect/1`), and send it with one `request/3` call, which dispatches through
  # the term-returning op layer so the metrics map stays a live term.
  defp dispatch_pid_stats(pid) when is_pid(pid) do
    # pid-stats ignores SessionPid; pass self() to satisfy request/3.
    request_op("pid-stats", %{"actor" => pid}, self(), @rpc_timeout)
  end

  # ── internals ─────────────────────────────────────────────────────────────

  # Returns `:ok`, or `{:error, :epmd_absent}` if the local epmd isn't
  # reachable — the lazy `:net_kernel.start/2` this uses (unlike an `erl
  # -sname` boot) does not auto-start epmd, so probing first turns that
  # failure into a classifiable error instead of the `raise` below (ADR 0097
  # Implementation §1c names this failure mode explicitly).
  defp ensure_distributed do
    if Node.alive?() do
      :ok
    else
      if epmd_reachable?() do
        name = attach_sname()

        # Two connected mounts can both pass Node.alive?/0 and race here; the
        # loser sees {:error, {:already_started, _}}, which is fine.
        # BT-5067: bind the distribution listener to loopback (ADR 0125/0126)
        # before it opens; the kernel reads this env at listener start.
        # BT-5127: unless the operator opted out with a non-loopback
        # ERL_EPMD_ADDRESS (same rule as the Rust `loopback_dist_args/0`).
        if loopback_dist?(System.get_env("ERL_EPMD_ADDRESS")) do
          interface = loopback_interface(:init.get_argument(:proto_dist))
          :ok = :application.set_env(:kernel, :inet_dist_use_interface, interface)
        end

        case :net_kernel.start(name, dist_start_options()) do
          {:ok, _pid} -> :ok
          {:error, {:already_started, _pid}} -> :ok
          {:error, reason} -> raise "failed to start distributed node: #{inspect(reason)}"
        end
      else
        {:error, :epmd_absent}
      end
    end
  end

  @doc """
  Whether the distribution listener should be pinned to loopback, given the
  operator's `ERL_EPMD_ADDRESS` (BT-5127, BT-5185).

  The value is epmd's comma-separated address list. Each entry is trimmed and
  blank entries are skipped. The pin is dropped only when some entry parses as
  an IP address that is not loopback (strictly: an IPv6 `%zone` suffix is
  ignored and an IPv4-mapped address counts as its IPv4 address); unset,
  blank, loopback (`127.0.0.0/8`, `::1`, `localhost`) and unparseable values
  pin, so a typo fails closed. Same rule as Rust
  `beamtalk_workspace::loopback_dist_for/1`; both are pinned to
  `tests/conformance/loopback_dist_conformance.json`.
  """
  def loopback_dist?(nil), do: true

  def loopback_dist?(epmd_address) when is_binary(epmd_address) do
    epmd_address
    |> String.split(",")
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.all?(&(not non_loopback_ip?(&1)))
  end

  defp non_loopback_ip?(entry) do
    [address | _zone] = String.split(entry, "%", parts: 2)

    case :inet.parse_strict_address(String.to_charlist(address)) do
      {:ok, ip} -> not loopback_ip?(ip)
      {:error, _} -> false
    end
  end

  @doc """
  The loopback address to pin the distribution listener to, given this VM's
  `:init.get_argument(:proto_dist)`: IPv6 loopback for an IPv6 distribution
  (`inet6_tcp`/`inet6_tls`, whose listener an IPv4 interface cannot bind),
  else IPv4 loopback. Same rule as Rust `beamtalk_workspace::loopback_interface_for`;
  both are pinned to the `interface_cases` of
  `tests/conformance/loopback_dist_conformance.json`.
  """
  def loopback_interface({:ok, protos}) do
    if Enum.any?(for(args <- protos, arg <- args, do: to_string(arg)), &(&1 =~ "inet6_")),
      do: {0, 0, 0, 0, 0, 0, 0, 1},
      else: {127, 0, 0, 1}
  end

  def loopback_interface(_), do: {127, 0, 0, 1}

  defp loopback_ip?({127, _, _, _}), do: true
  defp loopback_ip?({0, 0, 0, 0, 0, 0, 0, 1}), do: true
  defp loopback_ip?({0, 0, 0, 0, 0, 0xFFFF, hi, _lo}), do: Bitwise.bsr(hi, 8) == 127
  defp loopback_ip?(_), do: false

  @doc """
  Options this front passes to `:net_kernel.start/2` when it lazily turns
  distribution on (ADR 0097 Implementation §1a). Exposed (not `defp`) purely
  so the start config is unit-testable without real distribution.

  `hidden: true` makes the front a **hidden** node (the programmatic
  equivalent of `erl -hidden`; BT-3616, ADR 0126 §9 item 5). A connection
  from a hidden node is itself hidden, so on the workspace node the front
  never appears in `erlang:nodes/0` / `Node connected`, never raises
  `NodeUp`/`NodeDown` (`beamtalk_node_monitor`'s `net_kernel:monitor_nodes/1`
  reports visible nodes only), is excluded from shape-skew checks, and never
  joins the workspace's `global` mesh. Nothing in the attach path needs a
  visible connection: every Facade op is an explicit `:rpc.call/4` to
  `node_name/0`, and `global:`-scoped names are resolved on the workspace
  node inside those RPCs, never on this front.
  """
  def dist_start_options, do: %{name_domain: :shortnames, hidden: true}

  defp set_cookie do
    case workspace_cookie() do
      {:ok, token} ->
        Node.set_cookie(node_name(), String.to_atom(token))
        :ok

      :empty ->
        :ok

      :unset ->
        Logger.warning(
          "Neither BT_WORKSPACE_COOKIE_FILE nor BT_WORKSPACE_COOKIE is set; relying on ~/.erlang.cookie"
        )

        :ok

      {:error, path, reason} ->
        Logger.error(
          "Cannot use the workspace cookie file #{path}: #{describe_cookie_error(reason)}"
        )

        {:error, {:cookie_unreadable, path, reason}}
    end
  end

  defp describe_cookie_error(:empty), do: "it is empty"
  defp describe_cookie_error(reason), do: to_string(:file.format_error(reason))

  @cookie_key {__MODULE__, :env_cookie}

  @doc """
  The cookie to present to the workspace (BT-5730).

  `BT_WORKSPACE_COOKIE_FILE` names a file holding it (trailing whitespace is
  ignored; a leading `~` is expanded, since not every shell expands it in an
  assignment). Without it, a `BT_WORKSPACE_COOKIE` value is used, after
  `adopt_cookie_env/0` has moved it out of the OS environment. Returns
  `{:ok, token}`, `:empty` for an explicitly empty `BT_WORKSPACE_COOKIE`,
  `:unset`, or `{:error, path, reason}` when the file cannot be read or is
  empty (`reason` is then `:empty`).
  """
  @spec workspace_cookie() ::
          {:ok, String.t()} | :empty | :unset | {:error, String.t(), File.posix() | :empty}
  def workspace_cookie do
    adopt_cookie_env()

    case System.get_env("BT_WORKSPACE_COOKIE_FILE") do
      path when path not in [nil, ""] ->
        path = Path.expand(path)

        case File.read(path) do
          {:ok, body} ->
            case String.trim(body) do
              "" -> {:error, path, :empty}
              token -> {:ok, token}
            end

          {:error, reason} ->
            {:error, path, reason}
        end

      _ ->
        case :persistent_term.get(@cookie_key, nil) do
          nil -> :unset
          "" -> :empty
          token -> {:ok, token}
        end
    end
  end

  @doc """
  Move a `BT_WORKSPACE_COOKIE` value from the OS environment into this node's
  memory, so no process this front starts (a port, `System.cmd/3`) inherits
  the cookie (BT-5730). Called at application start and before each cookie
  read; a no-op when the variable is unset.
  """
  @spec adopt_cookie_env() :: :ok
  def adopt_cookie_env do
    case System.get_env("BT_WORKSPACE_COOKIE") do
      nil ->
        :ok

      token ->
        :persistent_term.put(@cookie_key, token)
        System.delete_env("BT_WORKSPACE_COOKIE")
    end
  end

  @doc """
  Whether a workspace cookie is configured, from either source. For the test
  helper, which runs after `adopt_cookie_env/0` has cleared the variable.
  """
  @spec cookie_configured?() :: boolean()
  def cookie_configured? do
    match?({:ok, _}, workspace_cookie())
  end

  @doc false
  # Tests only: the cookie adopted from the environment (or `nil`), so a test
  # can restore it with `restore_adopted_cookie/1` after changing it.
  def adopted_cookie, do: :persistent_term.get(@cookie_key, nil)

  @doc false
  # Tests only: put back what `adopted_cookie/0` returned.
  def restore_adopted_cookie(nil) do
    :persistent_term.erase(@cookie_key)
    :ok
  end

  def restore_adopted_cookie(token) do
    :persistent_term.put(@cookie_key, token)
    :ok
  end

  @doc """
  This front's self-assigned distribution sname (ADR 0097 Implementation
  §1a). Exposed (not `defp`) purely so its pure naming logic — no
  distribution/network I/O — is unit-testable in isolation.

  With `suffix` unset/empty, keeps today's collision-avoidance-by-luck
  behaviour: `bt_attach_<unique_integer>@localhost`. With a suffix (the
  desktop broker passes the workspace id via `BT_ATTACH_NODE_SUFFIX`),
  per-process entropy (`os_pid`, defaulting to this VM's OS pid) is always
  appended — an id-only seed would collide deterministically when two fronts
  attach to the *same* workspace (a second window, a second broker instance,
  or a crash→respawn racing the dying front's epmd deregistration).
  """
  def attach_sname(
        suffix \\ System.get_env("BT_ATTACH_NODE_SUFFIX"),
        os_pid \\ System.pid()
      )

  def attach_sname(suffix, _os_pid) when suffix in [nil, ""] do
    :"bt_attach_#{System.unique_integer([:positive])}@localhost"
  end

  def attach_sname(suffix, os_pid) do
    :"bt_attach_#{suffix}_#{os_pid}@localhost"
  end

  @doc """
  The epmd port this front talks to: `ERL_EPMD_PORT` when it holds a valid
  non-zero port, else epmd's default 4369 (BT-5652).

  A workspace started under a private epmd (`ERL_EPMD_PORT=<n>`) registers
  there, so the readiness probe must look at the same port or the front never
  attaches. Same rule as Rust `beamtalk_workspace::epmd::parse_epmd_port`: a
  blank, non-numeric, zero or out-of-range value falls back to the default.
  """
  def epmd_port, do: parse_epmd_port(System.get_env("ERL_EPMD_PORT"))

  @doc false
  def parse_epmd_port(value) when is_binary(value) do
    case Integer.parse(String.trim(value)) do
      {port, ""} when port in 1..65_535 -> port
      _ -> @default_epmd_port
    end
  end

  def parse_epmd_port(_), do: @default_epmd_port

  # Raw TCP probe of the local epmd port — cheaper and more reliable than
  # inferring epmd absence from :net_kernel.start/2's opaque error reasons.
  # Exposed (not `defp`) with injectable host/port so tests can point it at a
  # throwaway listener/closed port instead of the real system epmd.
  @doc false
  def epmd_reachable?(host \\ ~c"localhost", port \\ epmd_port()) do
    case :gen_tcp.connect(host, port, [:binary, active: false], 500) do
      {:ok, socket} ->
        :gen_tcp.close(socket)
        true

      {:error, _reason} ->
        false
    end
  end

  @doc """
  Classify why `Node.connect(target_node)` returned `false`, given an
  `:net_adm.names/0`-shaped result — `:bad_cookie` if epmd still knows about
  `target_node` (so the dist handshake itself was rejected), `:dead_workspace`
  if epmd has no record of it at all, `:epmd_absent` if the names query itself
  failed. Exposed (not `defp`) so the pure classification is unit-testable
  against a fabricated names list, without a real epmd/workspace.

  The default queries epmd via the explicit `:localhost` host, not the
  zero-arg `:net_adm.names/0` form — that form resolves via
  `inet:gethostname/0` (the machine's *real* hostname), which fails outright
  on hosts where the local hostname doesn't cleanly self-resolve for an epmd
  TCP query (confirmed on a WSL2 sandbox, plausible on other containers/CI
  runners/some macOS mDNS setups). Since the catch-all below is
  `{:error, _} -> :epmd_absent`, a bare `:net_adm.names()` failure there
  silently collapsed `:bad_cookie` and `:dead_workspace` into `:epmd_absent`
  even though epmd was reachable and correctly enumerable via `:localhost`
  (BT-3003).
  """
  def classify_unreachable(target_node, epmd_names \\ :net_adm.names(:localhost))

  def classify_unreachable(_target_node, {:error, _reason}), do: :epmd_absent

  def classify_unreachable(target_node, {:ok, names}) do
    short_name =
      target_node
      |> Atom.to_string()
      |> String.split("@")
      |> List.first()
      |> String.to_charlist()

    if List.keymember?(names, short_name, 0), do: :bad_cookie, else: :dead_workspace
  end

  # The one cheap call behind `readiness/0` — the workspace's version report from
  # the `info` operation (BT-2991, BT-5204). An unreachable result here (workspace died
  # between `Node.connect/1` succeeding and this call landing) reports the
  # same `:dead_workspace` reason as epmd never having heard of the node.
  defp readiness_rpc do
    case info() do
      {:ok, %{version: report}} when is_map(report) ->
        {:ok, report}

      # BT-5206: a workspace older than this front has no operation layer (or no
      # `info` op in it), so the call lands as `undef` or `unknown_op`. Name that,
      # rather than reporting a workspace that is plainly running as dead.
      {:error, {:unreachable, {:EXIT, {:undef, [{:beamtalk_repl_ops, _, _, _} | _]}}}} ->
        {:error, :workspace_too_old}

      {:error, err}
      when is_tuple(err) and tuple_size(err) > 1 and elem(err, 0) == :beamtalk_error ->
        if elem(err, 1) == :unknown_op,
          do: {:error, :workspace_too_old},
          else: {:error, :dead_workspace}

      {:error, {:unreachable, _reason}} ->
        {:error, :dead_workspace}

      # Defensive catch-all matching the rest of this module's degrade-
      # gracefully contract (e.g. eval/2's `other -> {:unexpected_reply, _}`):
      # a future shape change should surface as a clean :dead_workspace 503, not
      # crash the /readiness controller with a CaseClauseError.
      _other ->
        {:error, :dead_workspace}
    end
  end

  # The one request entry point (BT-5201): hand the workspace an op name and a
  # flat params map, get back the `op_result()` term from
  # `beamtalk_repl_ops:request/3`. The `protocol_msg()` record and the
  # decode/get_params prelude stay on the workspace node.
  #
  # `wire_params/1` first gives the map the shape a decoded WebSocket frame has
  # (binary keys; atoms, `nil` included, as the strings JSON would carry: `nil` is
  # the string `"nil"`, so callers omit an absent param rather than pass `nil`), with
  # the OTP `:json` module, so a handler cannot tell this caller from the
  # WebSocket. The result is returned verbatim, `{:badrpc, _}` included.
  defp request_op(op, params, session_pid, timeout)
       when is_binary(op) and is_map(params) and is_pid(session_pid) do
    rpc(:beamtalk_repl_ops, :request, [op, wire_params(params), session_pid], timeout)
  end

  # A live pid is the one value JSON cannot carry and a distribution client can
  # send (BT-5205): the pid ops (`kill`, `inspect`, `pid-stats`, `children`,
  # `process-info`) take it as is, so this node never formats a remote pid. A
  # top-level pid param skips the round-trip and is restored under its string key.
  defp wire_params(params) do
    {pids, plain} = Enum.split_with(params, fn {_key, value} -> is_pid(value) end)

    decoded =
      plain |> Map.new() |> :json.encode() |> :erlang.iolist_to_binary() |> :json.decode()

    Map.merge(decoded, Map.new(pids, fn {key, pid} -> {to_string(key), pid} end))
  end

  defp rpc(mod, fun, args, timeout \\ @rpc_timeout) do
    erpc(mod, fun, args, timeout, true)
  end

  # `:rpc.call/4` set up the distribution connection on demand; `:erpc.call/5`
  # does not, and answers `{:erpc, :noconnection}` for a node this one has not
  # connected to yet (the first call of a process that never ran `connect/0`).
  # Connect once and retry so the bounded call keeps the old call's behaviour.
  defp erpc(mod, fun, args, timeout, retry?) do
    :erpc.call(node_name(), mod, fun, args, timeout)
  catch
    :error, {:erpc, :noconnection} when retry? ->
      if Node.alive?() and Node.connect(node_name()) == true do
        erpc(mod, fun, args, timeout, false)
      else
        {:badrpc, :noconnection}
      end

    :error, {:erpc, reason} ->
      {:badrpc, reason}

    :error, {:exception, reason, stack} ->
      {:badrpc, {:EXIT, {reason, stack}}}

    :exit, {:exception, reason} ->
      {:badrpc, {:EXIT, reason}}

    :exit, {:signal, reason} ->
      {:badrpc, reason}

    :exit, reason ->
      {:badrpc, {:EXIT, reason}}

    :throw, value ->
      value
  end
end
