# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.WorkspaceConnectTest do
  @moduledoc """
  Direct unit tests for `BtAttach.Workspace.connect/0`, `readiness/0`, and the
  private `ensure_distributed/0` + `set_cookie/0` helpers behind them (BT-3309).

  None of these three functions go through `BtAttach.Workspace.rpc/3` — they
  drive real distribution primitives directly (`Node.alive?/0`,
  `Node.connect/1`, `Node.set_cookie/2`, `:net_kernel.start/2`,
  `:gen_tcp.connect/4`), so `workspace_rpc_test.exs`'s `:rpc`-only meck cannot
  shape their branches. This sandbox also has no real epmd on the standard
  port and this BEAM isn't distributed (confirmed empirically — see the "no
  local epmd" describe block below), so `:workspace`-tagged
  `readiness/0` in `workspace_test.exs` is the only place these functions were
  previously exercised at all.

  `Node` is meck'd for the whole file (every test needs deterministic control
  over `alive?/0` / `connect/1` / `set_cookie/2` rather than depending on this
  sandbox's incidental non-distributed state) with `:passthrough`, so a test
  that doesn't override a given function gets its real (here: not-alive,
  disconnected) behaviour. `:net_kernel` and `:gen_tcp` are meck'd only in the
  describe block that needs to fake a reachable local epmd, to keep their
  blast radius as small as possible.

  `async: false`, like `workspace_rpc_test.exs` and
  `workspace_classify_unreachable_hostname_test.exs`: meck globally replaces
  each mocked module for the whole VM, and ExUnit runs every `async: true`
  module to completion before any `async: false` module starts, so there is no
  interleaving with other suites' real distribution/RPC calls.
  """
  use ExUnit.Case, async: false

  alias BtAttach.Workspace

  setup do
    :meck.new(Node, [:unstick, :passthrough])
    # :meck.unload/0 (no args), not :meck.unload(Node): meck ties a mock's
    # lifecycle to its owning process and auto-unloads when that process
    # exits, which has already happened by the time on_exit runs (a separate
    # runner process) — see workspace_classify_unreachable_hostname_test.exs's
    # moduledoc. The no-arg form tolerates an already-gone mock; the 1-arg
    # form raises {not_mocked, _} on it.
    on_exit(fn -> :meck.unload() end)
    # BT-5730: these tests drive the cookie through BT_WORKSPACE_COOKIE, so
    # clear the file setting (which wins) and the cookie the app adopted at
    # boot, and put both back afterwards.
    adopted = Workspace.adopted_cookie()
    cookie_file = System.get_env("BT_WORKSPACE_COOKIE_FILE")
    Workspace.restore_adopted_cookie(nil)
    System.delete_env("BT_WORKSPACE_COOKIE_FILE")

    on_exit(fn ->
      Workspace.restore_adopted_cookie(adopted)
      if cookie_file, do: System.put_env("BT_WORKSPACE_COOKIE_FILE", cookie_file)
    end)

    :ok
  end

  describe "connect/0 — ensure_distributed/0 already :ok (Node.alive? true)" do
    test "Node.connect succeeds -> :ok (set_cookie's unset-env branch runs)" do
      previous_cookie = System.get_env("BT_WORKSPACE_COOKIE")
      System.delete_env("BT_WORKSPACE_COOKIE")

      on_exit(fn ->
        if previous_cookie, do: System.put_env("BT_WORKSPACE_COOKIE", previous_cookie)
      end)

      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(Node, :connect, fn _node -> true end)

      assert Workspace.connect() == :ok
    end

    test "Node.connect returns false -> connect_failed/false (set_cookie's empty-token branch runs)" do
      previous_cookie = System.get_env("BT_WORKSPACE_COOKIE")
      System.put_env("BT_WORKSPACE_COOKIE", "")

      on_exit(fn ->
        if previous_cookie,
          do: System.put_env("BT_WORKSPACE_COOKIE", previous_cookie),
          else: System.delete_env("BT_WORKSPACE_COOKIE")
      end)

      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(Node, :connect, fn _node -> false end)

      assert Workspace.connect() ==
               {:error, {:connect_failed, Workspace.node_name(), false}}
    end

    test "Node.connect returns :ignored -> connect_failed/:ignored (set_cookie sets the real cookie)" do
      previous_cookie = System.get_env("BT_WORKSPACE_COOKIE")
      System.put_env("BT_WORKSPACE_COOKIE", "sometoken")

      on_exit(fn ->
        if previous_cookie,
          do: System.put_env("BT_WORKSPACE_COOKIE", previous_cookie),
          else: System.delete_env("BT_WORKSPACE_COOKIE")
      end)

      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(Node, :connect, fn _node -> :ignored end)
      :meck.expect(Node, :set_cookie, fn _node, :sometoken -> true end)

      assert Workspace.connect() ==
               {:error, {:connect_failed, Workspace.node_name(), :ignored}}
    end
  end

  # BT-5729: this front is a short-names, plain-TCP node, so it cannot reach a
  # long-named node, and every RELEASE_DISTRIBUTION=tls release is one. The
  # connect is refused up front, before distribution starts or anything is
  # sent, rather than failing the handshake as a bad cookie.
  describe "connect/0 — a long-named (TLS release) target is refused (BT-5729)" do
    setup do
      previous = System.get_env("BT_WORKSPACE_NODE")

      on_exit(fn ->
        if previous,
          do: System.put_env("BT_WORKSPACE_NODE", previous),
          else: System.delete_env("BT_WORKSPACE_NODE")
      end)

      :ok
    end

    for target <- ["app@node1.example.com", "app@10.0.0.5", "app@fd00::5"] do
      test "#{target} is refused before distribution starts, and readiness says why" do
        System.put_env("BT_WORKSPACE_NODE", unquote(target))
        node = String.to_atom(unquote(target))

        # Not distributed yet: ensure_distributed/0 would start short names.
        :meck.expect(Node, :alive?, fn -> false end)
        :meck.expect(Node, :connect, fn _node -> flunk("must not connect") end)

        assert Workspace.connect() == {:error, {:long_name_target, node}}
        assert Workspace.readiness() == {:error, {:long_name_target, node}}

        message = Workspace.describe_connect_error({:long_name_target, node})
        assert message =~ unquote(target)
        assert message =~ "RELEASE_DISTRIBUTION=tls"
        assert message =~ "short names over plain TCP"
      end
    end

    test "a short-names front refuses a long-named target" do
      System.put_env("BT_WORKSPACE_NODE", "app@node1.example.com")
      :meck.new(:net_kernel, [:unstick, :passthrough])
      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(:net_kernel, :longnames, fn -> false end)
      :meck.expect(Node, :connect, fn _node -> flunk("must not connect") end)

      assert Workspace.connect() == {:error, {:long_name_target, :"app@node1.example.com"}}
    end

    # A front an operator started with long names (RELEASE_DISTRIBUTION=name)
    # can reach a long-named plain-TCP workspace, so it is not refused.
    test "a long-names front connects to a long-named target" do
      System.put_env("BT_WORKSPACE_NODE", "app@node1.example.com")
      previous_cookie = System.get_env("BT_WORKSPACE_COOKIE")
      System.put_env("BT_WORKSPACE_COOKIE", "")

      on_exit(fn ->
        if previous_cookie,
          do: System.put_env("BT_WORKSPACE_COOKIE", previous_cookie),
          else: System.delete_env("BT_WORKSPACE_COOKIE")
      end)

      :meck.new(:net_kernel, [:unstick, :passthrough])
      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(:net_kernel, :longnames, fn -> true end)
      :meck.expect(Node, :connect, fn :"app@node1.example.com" -> true end)

      assert Workspace.connect() == :ok
    end

    test "a short-named target is not a long name" do
      refute Workspace.long_name_node?(:beamtalk_workspace_demo@localhost)
      refute Workspace.long_name_node?(:app@myhost)
      refute Workspace.long_name_node?(:nonode@nohost)
      assert Workspace.long_name_node?(:"app@host.example.com")
    end

    test "other connect errors are described by inspect/1" do
      assert Workspace.describe_connect_error(:epmd_absent) == ":epmd_absent"
    end
  end

  describe "connect/0 — BT_WORKSPACE_COOKIE_FILE cannot be used (BT-5730)" do
    test "a missing file fails the connect, and readiness says why" do
      missing = Path.join(System.tmp_dir!(), "bt5730-none-#{System.unique_integer([:positive])}")
      System.put_env("BT_WORKSPACE_COOKIE_FILE", missing)
      on_exit(fn -> System.delete_env("BT_WORKSPACE_COOKIE_FILE") end)

      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(Node, :connect, fn _node -> flunk("must not connect without the cookie") end)

      assert Workspace.connect() == {:error, {:cookie_unreadable, missing, :enoent}}
      assert Workspace.readiness() == {:error, :cookie_unreadable}
    end

    test "an empty file fails the connect" do
      path = Path.join(System.tmp_dir!(), "bt5730-empty-#{System.unique_integer([:positive])}")
      File.write!(path, "\n")
      System.put_env("BT_WORKSPACE_COOKIE_FILE", path)

      on_exit(fn ->
        System.delete_env("BT_WORKSPACE_COOKIE_FILE")
        File.rm(path)
      end)

      :meck.expect(Node, :alive?, fn -> true end)
      assert Workspace.connect() == {:error, {:cookie_unreadable, path, :empty}}
    end
  end

  describe "connect/0 and readiness/0 — no local epmd" do
    # No mocking here beyond the file-wide Node passthrough: this sandbox
    # genuinely has neither a live epmd on the standard port nor a
    # distributed BEAM (confirmed with `Node.alive?/0` and
    # `Workspace.epmd_reachable?/0` directly), so `ensure_distributed/0` takes
    # its real not-alive + epmd-unreachable path with no mocking required —
    # the same "against an unreachable workspace" philosophy
    # `workspace_test.exs` uses for the RPC wrappers.
    test "connect/0 reports epmd_absent" do
      assert Workspace.connect() == {:error, :epmd_absent}
    end

    test "readiness/0 reports epmd_absent" do
      assert Workspace.readiness() == {:error, :epmd_absent}
    end
  end

  describe "readiness/0 — connect_failed branches" do
    test "connect_failed/false is classified via classify_unreachable/1" do
      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(Node, :connect, fn _node -> false end)

      # classify_unreachable/1's own default arg queries the real
      # :net_adm.names(:localhost) — which fails in this sandbox's no-epmd
      # environment the same way connect/0's own epmd probe does, so the
      # taxonomy folds this to :epmd_absent (classify_unreachable/2's branch
      # matrix against a scripted epmd_names list is unit-tested directly in
      # workspace_test.exs).
      assert Workspace.readiness() == {:error, :epmd_absent}
    end

    test "connect_failed/:ignored folds into :dead_workspace" do
      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(Node, :connect, fn _node -> :ignored end)

      assert Workspace.readiness() == {:error, :dead_workspace}
    end
  end

  describe "readiness/0 — connect :ok, readiness_rpc/0 branches" do
    setup do
      :meck.new(:erpc, [:unstick, :passthrough])
      on_exit(fn -> :meck.unload() end)
      :meck.expect(Node, :alive?, fn -> true end)
      :meck.expect(Node, :connect, fn _node -> true end)
      :ok
    end

    # Each expect below passes through any call that isn't the expected
    # `info` request rather than a bare match failure, so a stray call
    # from elsewhere (e.g. a leftover SessionRegistry reap timer — the same
    # residual hazard workspace_rpc_test.exs's moduledoc documents) degrades
    # to a harmless real badrpc instead of crashing an unrelated process.
    test "a badrpc version report is :dead_workspace" do
      :meck.expect(:erpc, :call, fn
        _node, :beamtalk_repl_ops, :request, ["info", _params, _pid], _timeout ->
          {:badrpc, :mock_scripted}

        node, mod, fun, args, timeout ->
          :meck.passthrough([node, mod, fun, args, timeout])
      end)

      assert Workspace.readiness() == {:error, :dead_workspace}
    end

    # BT-5206: a workspace older than this front has no operation layer, so the
    # `info` call lands as `undef` (no `beamtalk_repl_ops:request/3`) or, with the
    # layer but no `info` op, as `unknown_op`. Both say "too old", not "dead".
    test "an undef beamtalk_repl_ops:request/3 is :workspace_too_old, not :dead_workspace" do
      :meck.expect(:erpc, :call, fn
        _node, :beamtalk_repl_ops, :request, ["info", _params, _pid], _timeout ->
          {:badrpc,
           {:EXIT, {:undef, [{:beamtalk_repl_ops, :request, ["info", %{}, self()], []}]}}}

        node, mod, fun, args, timeout ->
          :meck.passthrough([node, mod, fun, args, timeout])
      end)

      assert Workspace.readiness() == {:error, :workspace_too_old}
    end

    test "an unknown_op reply to info is :workspace_too_old" do
      :meck.expect(:erpc, :call, fn
        _node, :beamtalk_repl_ops, :request, ["info", _params, _pid], _timeout ->
          {:error, {:beamtalk_error, :unknown_op, :REPL, "Unknown operation: info", nil, %{}}}

        node, mod, fun, args, timeout ->
          :meck.passthrough([node, mod, fun, args, timeout])
      end)

      assert Workspace.readiness() == {:error, :workspace_too_old}
    end

    test "an undef in some other module stays :dead_workspace" do
      :meck.expect(:erpc, :call, fn
        _node, :beamtalk_repl_ops, :request, ["info", _params, _pid], _timeout ->
          {:badrpc, {:EXIT, {:undef, [{:some_other, :thing, [], []}]}}}

        node, mod, fun, args, timeout ->
          :meck.passthrough([node, mod, fun, args, timeout])
      end)

      assert Workspace.readiness() == {:error, :dead_workspace}
    end

    test "a version-report map succeeds with :ok" do
      report = %{
        runtime_version: "1.2.3",
        protocol_version: 4,
        otp_release: "27",
        erts_version: "15"
      }

      info = %{
        "version" => Map.new(report, fn {key, value} -> {Atom.to_string(key), value} end),
        "node" => "workspace@host",
        "workspace_id" => "ws-1",
        "settings" => %{"autoflush" => false}
      }

      :meck.expect(:erpc, :call, fn
        _node, :beamtalk_repl_ops, :request, ["info", _params, _pid], _timeout -> {:value, info}
        node, mod, fun, args, timeout -> :meck.passthrough([node, mod, fun, args, timeout])
      end)

      assert Workspace.readiness() == {:ok, report}
    end

    test "a wholly unrecognised version-report reply degrades to :dead_workspace" do
      :meck.expect(:erpc, :call, fn
        _node, :beamtalk_repl_ops, :request, ["info", _params, _pid], _timeout -> :odd
        node, mod, fun, args, timeout -> :meck.passthrough([node, mod, fun, args, timeout])
      end)

      assert Workspace.readiness() == {:error, :dead_workspace}
    end
  end

  describe "ensure_distributed/0 (via connect/0) — epmd reachable, :net_kernel.start/2 branches" do
    # Node.alive?/0 is left on its real (not-alive) passthrough here — the
    # branch under test is the *other* side of `ensure_distributed/0`'s outer
    # `if`, reached only when this node isn't already distributed.
    setup do
      :meck.new(:gen_tcp, [:unstick, :passthrough])
      :meck.new(:net_kernel, [:unstick, :passthrough])

      on_exit(fn -> :meck.unload() end)

      # Fake a reachable local epmd on the real port only (4369, or whatever
      # ERL_EPMD_PORT names, BT-5652) — every other host/port (e.g.
      # workspace_test.exs's own throwaway-listener tests, had they run
      # concurrently) passes through to the real :gen_tcp.
      epmd_port = Workspace.epmd_port()

      :meck.expect(:gen_tcp, :connect, fn
        _host, ^epmd_port, _opts, _timeout -> {:ok, :fake_epmd_socket}
        host, port, opts, timeout -> :meck.passthrough([host, port, opts, timeout])
      end)

      :meck.expect(:gen_tcp, :close, fn
        :fake_epmd_socket -> :ok
        socket -> :meck.passthrough([socket])
      end)

      :ok
    end

    # :net_kernel.start/2 succeeding does not make this BEAM *really*
    # distributed (only the mock reported success), so the subsequent real
    # Node.connect/1 call still reports :ignored — that outcome is incidental
    # to this test (real distribution state, not scripted); what's under test
    # is that ensure_distributed/0 reached :ok and let connect/0 proceed
    # past it to the Node.connect/1 call at all.
    test "net_kernel.start/2 succeeding lets ensure_distributed/0 proceed" do
      :meck.expect(:net_kernel, :start, fn _name, _opts -> {:ok, self()} end)

      assert {:error, {:connect_failed, _node, :ignored}} = Workspace.connect()
    end

    # BT-3616 / ADR 0126 §9 item 5: the front must start as a *hidden* node
    # so it never shows up in the workspace's visible `nodes()`, never fires
    # NodeUp/NodeDown and is excluded from shape-skew checks. Pins the actual
    # arguments ensure_distributed/0 hands to :net_kernel, not just the
    # public dist_start_options/0 helper, so a regression back to the visible
    # `start/1` list form fails here.
    test "starts distribution as a hidden shortnames node" do
      test_pid = self()

      # Pin the not-yet-distributed branch explicitly (rather than relying on
      # this VM's incidental state, which an ambient epmd plus an earlier test
      # can flip) and stub the follow-on connect: only the start args matter.
      :meck.expect(Node, :alive?, fn -> false end)
      :meck.expect(Node, :connect, fn _node -> true end)

      :meck.expect(:net_kernel, :start, fn name, opts ->
        send(test_pid, {:net_kernel_start, name, opts})
        {:ok, self()}
      end)

      assert :ok = Workspace.connect()

      assert_received {:net_kernel_start, name, opts}
      assert "bt_attach_" <> _ = Atom.to_string(name)
      assert %{hidden: true, name_domain: :shortnames} = opts
      assert Workspace.dist_start_options() == opts

      # BT-5067: the listener must be loopback-bound, not all interfaces.
      assert :application.get_env(:kernel, :inet_dist_use_interface) == {:ok, {127, 0, 0, 1}}
    end

    test "loopback_dist?/1 honours the ERL_EPMD_ADDRESS opt-out (BT-5127)" do
      assert Workspace.loopback_dist?(nil)
      assert Workspace.loopback_dist?("")
      assert Workspace.loopback_dist?("  ")
      assert Workspace.loopback_dist?("127.0.0.1")
      refute Workspace.loopback_dist?("10.0.0.5")
    end

    test "net_kernel.start/2 racing to :already_started is treated as success" do
      :meck.expect(:net_kernel, :start, fn _name, _opts ->
        {:error, {:already_started, self()}}
      end)

      assert {:error, {:connect_failed, _node, :ignored}} = Workspace.connect()
    end

    test "net_kernel.start/2 failing for any other reason raises" do
      :meck.expect(:net_kernel, :start, fn _name, _opts -> {:error, :some_reason} end)

      assert_raise RuntimeError, ~r/failed to start distributed node/, fn ->
        Workspace.connect()
      end
    end
  end
end
