# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.RuntimeTest do
  @moduledoc """
  The real Beamtalk runtime and the pinned `agents` package inside this front, beside
  a real workspace (BT-7277). The other `:workspace` tests run in the same node,
  before and after, so they would notice if it disturbed the front.
  """
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  alias BtAttach.Agent.{Installation, Runtime}
  alias BtAttach.Workspace

  @moduletag :workspace
  @moduletag timeout: 120_000

  setup_all do: BtAttach.AgentSetup.files!()

  setup do
    assert :ok = Workspace.connect()
    server = start_supervised!({Runtime, name: __MODULE__, find: &BtAttach.AgentSetup.find/0})
    {:ok, server: server}
  end

  defp workspace(module, function, args),
    do: :erpc.call(Workspace.node_name(), module, function, args, 5_000)

  test "runs in the front, and its links and log stay as they were", %{server: server} do
    telemetry = :code.which(:telemetry)

    assert {:ok, %Installation{} = installation} = Runtime.ensure_started(server)
    assert Runtime.ensure_started(server) == {:ok, installation}

    # The package answers.
    settings =
      apply(:beamtalk_class_dispatch, :class_send, [:ClaudeBackend, :"settingsFrom:", [%{}]])

    assert is_map(settings)

    # The front's own modules win, and its log still works.
    assert :code.which(:telemetry) == telemetry
    assert capture_log(fn -> require(Logger) && Logger.error("still here") end) =~ "still here"

    # The workspace sees a hidden node and nothing of this runtime.
    assert Node.list() == []
    refute node() in workspace(:erlang, :nodes, [])

    pid = Process.whereis(:beamtalk_runtime_sup)
    assert is_pid(pid) and node(pid) == node()
    assert workspace(:erlang, :whereis, [:beamtalk_runtime_sup]) != pid
  end

  test "hot code loading in the workspace goes on, and stays there", %{server: server} do
    assert {:ok, _} = Runtime.ensure_started(server)

    session = Workspace.start_session("agent-runtime-#{System.unique_integer([:positive])}")
    on_exit(fn -> Workspace.close_session(session) end)

    define = "Object subclass: AgentRuntimeProbe\n  class answer => "
    assert {:ok, _, _, _} = Workspace.eval(session, define <> "1")
    assert {:ok, 1, _, _} = Workspace.eval(session, "AgentRuntimeProbe answer")
    assert {:ok, _, _, _} = Workspace.eval(session, define <> "2")
    assert {:ok, 2, _, _} = Workspace.eval(session, "AgentRuntimeProbe answer")

    assert apply(:beamtalk_class_registry, :class_exists, [:AgentRuntimeProbe]) == false
  end

  test "an ended runtime is noticed and started again", %{server: server} do
    assert {:ok, _} = Runtime.ensure_started(server)
    ref = Runtime.monitor()

    log =
      capture_log(fn ->
        Application.stop(:beamtalk_runtime)
        assert_receive {:DOWN, ^ref, :process, _pid, _reason}, 5_000
        # The server has had its own message by the time it answers this one.
        :sys.get_state(server)
      end)

    assert log =~ "runtime in the IDE ended"
    assert {:ok, _} = Runtime.ensure_started(server)
    assert is_pid(Process.whereis(:beamtalk_runtime_sup))
  end

  test "a failure is a sentence, and the next call tries again" do
    failing = fn -> {:error, {:not_installed, "Install Beamtalk."}} end
    server = start_supervised!({Runtime, name: :failing_runtime, find: failing}, id: :failing)

    assert capture_log(fn ->
             assert Runtime.ensure_started(server) ==
                      {:error, {:not_installed, "Install Beamtalk."}}
           end) =~ "The agent can't start (not_installed)"
  end

  @tag :tmp_dir
  test "a start that failed halfway leaves no program behind that a later one would keep",
       %{server: server, tmp_dir: dir} do
    assert {:ok, %{exec: exec} = installation} = Runtime.ensure_started(server)
    assert System.get_env("BEAMTALK_EXEC_PORT_BIN") == exec

    # The old installation, with a package that can't be loaded.
    File.write!(Path.join(dir, "bt@agents@broken.beam"), "no beam")
    {:ok, files} = BtAttach.Agent.Files.find()

    opts = [
      name: :halfway_runtime,
      find: fn -> {:ok, %{installation | exec: "/old/beamtalk-exec"}} end,
      files: fn -> {:ok, %{files | agents: dir}} end
    ]

    halfway = start_supervised!({Runtime, opts}, id: :halfway)

    capture_log(fn ->
      assert {:error, {:start_failed, _}} = Runtime.ensure_started(halfway)
    end)

    assert System.get_env("BEAMTALK_EXEC_PORT_BIN") == "/old/beamtalk-exec"

    next = [name: :next_runtime, find: fn -> {:ok, installation} end]
    assert {:ok, _} = Runtime.ensure_started(start_supervised!({Runtime, next}, id: :next))
    assert System.get_env("BEAMTALK_EXEC_PORT_BIN") == exec
  end
end
