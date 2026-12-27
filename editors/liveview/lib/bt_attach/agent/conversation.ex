# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Conversation do
  @moduledoc """
  The one conversation with the agent (ADR 0169 Decision 2, BT-7277).

  It belongs to the front and not to a browser tab: closing a tab does not stop the
  agent, and every tab shows the same conversation. It is kept in memory only.
  Stopping the front ends it, and the agent with it.

  `snapshot/0` is all there is to show, `subscribe/0` sends `{:agent, snapshot}`
  whenever that changes. A snapshot is a map:

    * `:status`: `:idle`, `:running` or `:stopping`;
    * `:entries`, oldest first: `%{id, kind, ...}` with kind `:question`, `:text`,
      `:error` or `:note` (`:text`), or `:step` (`:label`, `:what`, `:state`,
      `:result`).
  """

  use GenServer

  alias BtAttach.Agent.{Claude, Worker}

  require Logger

  @topic "agent:conversation"
  # The oldest entries go first. Claude Code keeps the whole session itself.
  @max_entries 500
  @max_prompt 100_000

  defstruct status: :idle,
            entries: [],
            next: 1,
            session: nil,
            worker: nil,
            opts: []

  def start_link(opts) do
    GenServer.start_link(__MODULE__, opts, name: Keyword.get(opts, :name, __MODULE__))
  end

  @doc "Ask a question. One at a time: `{:error, :busy}` while the agent works."
  @spec ask(GenServer.server(), String.t()) :: :ok | {:error, :busy | :empty | :too_long}
  def ask(server \\ __MODULE__, prompt) when is_binary(prompt),
    do: GenServer.call(server, {:ask, String.trim(prompt)})

  @doc "Stop the agent and what it evaluates in the workspace."
  @spec stop(GenServer.server()) :: :ok
  def stop(server \\ __MODULE__), do: GenServer.call(server, :stop)

  @doc "Forget the conversation; the next question starts another one."
  @spec clear(GenServer.server()) :: :ok | {:error, :busy}
  def clear(server \\ __MODULE__), do: GenServer.call(server, :clear)

  @spec snapshot(GenServer.server()) :: %{status: atom(), entries: [map()]}
  def snapshot(server \\ __MODULE__), do: GenServer.call(server, :snapshot)

  def subscribe, do: Phoenix.PubSub.subscribe(BtAttach.PubSub, @topic)

  @impl true
  def init(opts) do
    # So that `terminate/2` runs when the front stops.
    Process.flag(:trap_exit, true)
    {:ok, %__MODULE__{opts: opts}}
  end

  @impl true
  def handle_call(:snapshot, _from, state), do: {:reply, view(state), state}

  def handle_call({:ask, ""}, _from, state), do: {:reply, {:error, :empty}, state}

  def handle_call({:ask, prompt}, _from, state) when byte_size(prompt) > @max_prompt,
    do: {:reply, {:error, :too_long}, state}

  def handle_call({:ask, prompt}, _from, %{status: :idle} = state) do
    state = add(state, %{kind: :question, text: prompt})

    worker =
      case state.worker do
        nil ->
          Worker.start(prompt, state.session, state.opts)

        {pid, _ref, _guard} = worker ->
          Worker.ask(pid, prompt)
          worker
      end

    {:reply, :ok, publish(%{state | status: :running, worker: worker})}
  end

  def handle_call({:ask, _prompt}, _from, state), do: {:reply, {:error, :busy}, state}

  def handle_call(:stop, _from, %{status: :running, worker: {_pid, _ref, guard}} = state) do
    Worker.stop(guard)
    {:reply, :ok, publish(%{state | status: :stopping})}
  end

  def handle_call(:stop, _from, state), do: {:reply, :ok, state}

  def handle_call(:clear, _from, %{status: :idle} = state) do
    end_worker(state.worker)
    {:reply, :ok, publish(%__MODULE__{opts: state.opts, next: state.next})}
  end

  def handle_call(:clear, _from, state), do: {:reply, {:error, :busy}, state}

  @impl true
  def handle_info({:agent_message, pid, message}, %{worker: {pid, _, _}} = state) do
    state = if id = message["session_id"], do: %{state | session: id}, else: state

    case Claude.entries(message) do
      [] -> {:noreply, state}
      entries -> {:noreply, entries |> Enum.reduce(state, &take/2) |> publish()}
    end
  end

  def handle_info({:agent_turn, pid, how}, %{worker: {pid, _, _}, status: :running} = state) do
    state = finish_steps(state)

    state =
      case how do
        :ok -> state
        {:error, sentence} -> add(state, %{kind: :error, text: sentence})
      end

    {:noreply, publish(%{state | status: :idle})}
  end

  def handle_info({:agent_ended, pid, sentence}, %{worker: {pid, ref, _}, status: :running} = s) do
    Process.demonitor(ref, [:flush])
    state = add(finish_steps(%{s | worker: nil}), %{kind: :error, text: sentence})
    {:noreply, publish(%{state | status: :idle})}
  end

  def handle_info({:DOWN, ref, :process, _pid, reason}, %{worker: {_, ref, _}} = state) do
    state = finish_steps(%{state | worker: nil})

    state =
      case state.status do
        :idle ->
          state

        :stopping ->
          add(state, %{
            kind: :note,
            text: "Stopped. What the agent changed until then is under Changes."
          })

        :running ->
          Logger.error("The agent's process ended: #{inspect(reason)}")

          add(state, %{
            kind: :error,
            text: "The agent ended unexpectedly. Ask again to start it anew."
          })
      end

    {:noreply, publish(%{state | status: :idle})}
  end

  def handle_info(_message, state), do: {:noreply, state}

  @impl true
  def terminate(_reason, state), do: end_worker(state.worker)

  # Wait for the guard: it is done when the agent's process group is gone.
  defp end_worker(nil), do: :ok

  defp end_worker({_pid, ref, guard}) do
    Process.demonitor(ref, [:flush])
    guard_ref = Process.monitor(guard)
    Worker.stop(guard)

    receive do
      {:DOWN, ^guard_ref, :process, _, _} -> :ok
    after
      4_000 -> :ok
    end
  end

  defp take({:text, text}, state), do: add(state, %{kind: :text, text: text})

  defp take({:step, id, step}, state),
    do: add(state, Map.merge(step, %{kind: :step, use: id, state: :running, result: ""}))

  defp take({:step_done, id, how, result}, state) do
    update_steps(state, &(&1.use == id), &%{&1 | state: how, result: result})
  end

  # A step whose end was not reported: the agent was stopped or failed in it.
  defp finish_steps(state),
    do: update_steps(state, &(&1.state == :running), &%{&1 | state: :stopped})

  defp update_steps(state, match?, change) do
    entries =
      Enum.map(state.entries, fn entry ->
        if entry.kind == :step and match?.(entry), do: change.(entry), else: entry
      end)

    %{state | entries: entries}
  end

  defp add(state, entry) do
    entries = Enum.take([Map.put(entry, :id, state.next) | state.entries], @max_entries)
    %{state | entries: entries, next: state.next + 1}
  end

  defp view(state), do: %{status: state.status, entries: Enum.reverse(state.entries)}

  defp publish(state) do
    if Process.whereis(BtAttach.PubSub),
      do: Phoenix.PubSub.local_broadcast(BtAttach.PubSub, @topic, {:agent, view(state)})

    state
  end
end
