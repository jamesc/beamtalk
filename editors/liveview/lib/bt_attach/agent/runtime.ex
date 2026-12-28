# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Runtime do
  @moduledoc """
  Starts the Beamtalk runtime and the `agents` package in the front's own node, on
  first use (ADR 0169 Decision 2, BT-7277).

  This process exists only while the agent is switched on (`BtAttach.Agent`), and
  nothing is looked for or loaded before the first `ensure_started/0`. The code is the
  front's own (`BtAttach.Agent.Files`); only two programs come from the machine
  (`BtAttach.Agent.Installation`).

  How it stays out of the front's way:

    * The directories go to the **end** of the code path, so a
      module the front has, too (`telemetry`), stays the front's.
    * A release loads no code on demand. So the runtime's modules are loaded here, and
      the runtime then loads the classes itself.
    * The applications start as `:temporary`: when one of them ends, the front goes
      on. The next `ensure_started/0` starts it again.
    * The front's node is hidden (`BtAttach.Workspace`), so the runtime's node
      monitor, its `pg` groups and the workspace's do not see each other. The
      workspace's own classes are never loaded here.

  The runtime does **not** end what runs on it: an actor and its subprocess are no
  part of its supervision tree. Whoever holds a conversation has to watch the
  runtime (`monitor/0`) and end it.
  """

  use GenServer

  alias BtAttach.Agent.{Files, Installation}

  require Logger

  # Modules of the Beamtalk runtime, on the code path only once it is started.
  @compile {:no_warn_undefined, [:beamtalk_module_activation, :beamtalk_class_registry]}

  @supervisor :beamtalk_runtime_sup

  # The program that this module named to the runtime, if it did.
  @exec :agent_exec

  @doc false
  def start_link(opts) do
    GenServer.start_link(__MODULE__, opts, name: Keyword.get(opts, :name, __MODULE__))
  end

  @doc """
  Have the runtime and the package running. Answers the installation in use, or
  `{:error, {reason, sentence}}` with a sentence for the person; a failure is
  not remembered, so the next call tries again. The first call takes about a second:
  never call it from a LiveView process.
  """
  @spec ensure_started(GenServer.server()) ::
          {:ok, Installation.t()} | {:error, {atom(), String.t()}}
  def ensure_started(server \\ __MODULE__) do
    GenServer.call(server, :ensure_started, :infinity)
  catch
    :exit, {:noproc, _} -> {:error, {:off, "The agent is switched off in this IDE."}}
  end

  @doc "Monitor the running runtime: the caller gets a `:DOWN` when it ends."
  @spec monitor() :: reference()
  def monitor, do: Process.monitor(@supervisor)

  @doc "The running runtime, to monitor it from another process."
  @spec whereis() :: pid() | atom()
  def whereis, do: Process.whereis(@supervisor) || @supervisor

  @impl true
  def init(opts) do
    Logger.metadata(domain: [:beamtalk, :liveview])

    {:ok,
     %{
       installation: nil,
       monitor: nil,
       find: Keyword.get(opts, :find, &Installation.find/0),
       files: Keyword.get(opts, :files, &Files.find/0)
     }}
  end

  @impl true
  def handle_call(:ensure_started, _from, %{installation: nil} = state) do
    case start(state) do
      {:ok, installation} ->
        {:reply, {:ok, installation}, %{state | installation: installation, monitor: monitor()}}

      {:error, {reason, sentence}} = error ->
        Logger.warning("The agent can't start (#{reason}): #{sentence}")
        {:reply, error, state}
    end
  end

  def handle_call(:ensure_started, _from, state), do: {:reply, {:ok, state.installation}, state}

  @impl true
  def handle_info({:DOWN, ref, :process, _pid, reason}, %{monitor: ref} = state) do
    Logger.warning("The Beamtalk runtime in the IDE ended: #{inspect(reason)}")
    {:noreply, %{state | installation: nil, monitor: nil}}
  end

  def handle_info(_message, state), do: {:noreply, state}

  defp start(%{find: find, files: files}) do
    began = System.monotonic_time(:millisecond)

    with {:ok, dirs} <- files.(),
         {:ok, installation} <- find.(),
         :ok <- load_runtime(dirs),
         :ok <- start_applications(installation),
         :ok <- load_package(dirs.agents) do
      took = System.monotonic_time(:millisecond) - began
      Logger.info("The Beamtalk runtime for the agent started in #{took} ms")
      {:ok, installation}
    end
  end

  # The Erlang modules only: a class registers itself when it is loaded, so the
  # runtime has to be up by then. Loads nothing twice.
  defp load_runtime(dirs) do
    Enum.each([dirs.runtime, dirs.stdlib], &:code.add_pathz(String.to_charlist(&1)))

    beams =
      Path.wildcard("#{dirs.runtime}/*.beam") ++ Path.wildcard("#{dirs.stdlib}/beamtalk_*.beam")

    # A fixed set of names, the front's own files.
    case :code.ensure_modules_loaded(
           for b <- beams, do: String.to_atom(Path.basename(b, ".beam"))
         ) do
      :ok -> :ok
      {:error, [{module, reason} | _]} -> start_failed("#{module}: #{inspect(reason)}")
    end
  end

  defp start_applications(installation) do
    # The runtime starts every subprocess through this program.
    # A later start may have found another installation; only the person's own value stays.
    # Which value is ours is noted at once, since the start can still fail.
    if System.get_env("BEAMTALK_EXEC_PORT_BIN") in [
         nil,
         "",
         Application.get_env(:bt_attach, @exec)
       ] do
      Application.put_env(:bt_attach, @exec, installation.exec)
      System.put_env("BEAMTALK_EXEC_PORT_BIN", installation.exec)
    end

    # A runtime that ended leaves the stdlib application marked as started, without
    # its classes: it has to start again after the runtime.
    if Process.whereis(@supervisor) == nil, do: Application.stop(:beamtalk_stdlib)

    case Application.ensure_all_started(:beamtalk_stdlib, :temporary) do
      {:ok, _started} -> :ok
      {:error, reason} -> start_failed(inspect(reason))
    end
  end

  defp load_package(ebin) do
    case :beamtalk_module_activation.activate_ebin(String.to_charlist(ebin)) do
      {:ok, []} ->
        if :beamtalk_class_registry.class_exists(:ClaudeBackend),
          do: :ok,
          else: start_failed("ClaudeBackend is not in #{ebin}")

      {:ok, [{module, reason} | _]} ->
        start_failed("#{module}: #{inspect(reason)}")
    end
  end

  defp start_failed(detail) do
    {:error,
     {:start_failed,
      "The IDE's own Beamtalk runtime did not start (#{detail}). Please report it as a bug."}}
  end
end
