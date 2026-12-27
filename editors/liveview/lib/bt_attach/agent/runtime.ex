# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Runtime do
  @moduledoc """
  Starts the Beamtalk runtime and the `agents` package in the front's own node, on
  first use (ADR 0169 Decision 2, BT-7277).

  This process exists only while the agent is switched on (`BtAttach.Agent`), and
  nothing is found, compiled or loaded before the first `ensure_started/0`.

  How it stays out of the front's way:

    * The installation's directories go to the **end** of the code path, so a
      module the front has, too (`telemetry`), stays the front's.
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

  alias BtAttach.Agent.{Installation, Package}

  require Logger

  # Modules of the installed Beamtalk, on the code path only once it is started.
  @compile {:no_warn_undefined, [:beamtalk_module_activation, :beamtalk_class_registry]}

  @supervisor :beamtalk_runtime_sup

  @doc false
  def start_link(opts) do
    GenServer.start_link(__MODULE__, opts, name: Keyword.get(opts, :name, __MODULE__))
  end

  @doc """
  Have the runtime and the package running. Answers the installation in use, or
  `{:error, {reason, sentence}}` with a sentence for the person; a failure is
  not remembered, so the next call tries again. The first call can take several
  seconds: never call it from a LiveView process.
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
     %{installation: nil, monitor: nil, find: Keyword.get(opts, :find, &Installation.find/0)}}
  end

  @impl true
  def handle_call(:ensure_started, _from, %{installation: nil} = state) do
    case start(state.find) do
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

  defp start(find) do
    began = System.monotonic_time(:millisecond)

    with :ok <- interactive(),
         {:ok, installation} <- find.(),
         {:ok, ebin} <- Package.ebin(installation),
         :ok <- start_applications(installation),
         :ok <- load_or_discard(ebin) do
      took = System.monotonic_time(:millisecond) - began
      Logger.info("The Beamtalk runtime for the agent started in #{took} ms")
      {:ok, installation}
    end
  end

  # A release loads its code at boot and nothing later, unless rel/env.sh.eex (or
  # env.bat.eex) saw that the agent is switched on.
  defp interactive do
    case :code.get_mode() do
      :interactive ->
        :ok

      :embedded ->
        {:error,
         {:embedded,
          "This IDE was started before the agent was switched on, or with " <>
            "RELEASE_MODE=embedded. Start it again."}}
    end
  end

  defp start_applications(installation) do
    Enum.each(installation.ebins, &:code.add_pathz(String.to_charlist(&1)))

    # As the CLI does for the nodes it starts, so that the helper needn't be on PATH.
    if System.get_env("BEAMTALK_EXEC_PORT_BIN") in [nil, ""],
      do: System.put_env("BEAMTALK_EXEC_PORT_BIN", installation.exec)

    # A runtime that ended leaves the stdlib application marked as started, without
    # its classes: it has to start again after the runtime.
    if Process.whereis(@supervisor) == nil, do: Application.stop(:beamtalk_stdlib)

    # The first module decides: code from a newer Erlang/OTP than the front's does
    # not load, and the application would only say that it could not start.
    with {:module, _} <- :code.ensure_loaded(:beamtalk_runtime_app),
         {:ok, _started} <- Application.ensure_all_started(:beamtalk_stdlib, :temporary) do
      :ok
    else
      {:error, :badfile} ->
        {:error,
         {:newer_otp,
          "The Beamtalk at #{installation.beamtalk} was built for a newer Erlang/OTP than " <>
            "this IDE runs on (#{System.otp_release()}). Update the IDE."}}

      {:error, reason} ->
        {:error,
         {:start_failed,
          "The Beamtalk runtime of #{installation.version} did not start in the IDE: " <>
            "#{inspect(reason)}"}}
    end
  end

  defp load_or_discard(ebin) do
    with {:error, _} = error <- load_package(ebin) do
      Package.discard(ebin)
      error
    end
  end

  defp load_package(ebin) do
    case :beamtalk_module_activation.activate_ebin(String.to_charlist(ebin)) do
      # A directory that is gone has no errors either.
      {:ok, []} ->
        if :beamtalk_class_registry.class_exists(:ClaudeBackend),
          do: :ok,
          else: {:error, {:load_failed, "The agent's code was not found in #{ebin}. Ask again."}}

      {:ok, [{module, reason} | _] = errors} ->
        {:error,
         {:load_failed,
          "The agent's code did not load (#{length(errors)} modules, first #{module}: " <>
            "#{inspect(reason)}). Updating Beamtalk usually helps."}}
    end
  end
end
