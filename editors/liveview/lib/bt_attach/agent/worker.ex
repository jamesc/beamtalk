# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Worker do
  @moduledoc """
  Runs one Claude Code process for `BtAttach.Agent.Conversation`, which starts and
  monitors it.

  It waits for the agent most of the time, so nothing else is asked of it. It tells
  the conversation, always with its own pid:

    * `{:agent_message, pid, message}`: a message of Claude Code, unchanged;
    * `{:agent_turn, pid, :ok | {:error, sentence}}`: a question is answered, and it
      takes the next one;
    * `{:agent_ended, pid, sentence}`: it could not go on, and takes no other;
    * and it exits when the agent is gone.

  The agent's process belongs to neither the runtime nor this process, and would
  outlive both. So a second process, the guard, ends it: when it is asked to
  (`stop/1`), and when the worker, the conversation or the Beamtalk runtime ends.
  If the whole front is killed, the watchdog of `beamtalk-exec` ends it.
  """

  alias BtAttach.Agent.{Backend, Claude, Installation, Runtime, Target}

  # A process that waits for the next question holds a few hundred MB. The session is
  # not lost with it: the next question resumes it.
  @idle_ms 30 * 60 * 1000

  defstruct [:conversation, :guard, :guard_ref, :backend, checked: false, said: nil]

  @doc "Start one that answers `prompt`. `session` is the one to go on with, or nil."
  def start(prompt, session, opts \\ []) do
    conversation = self()
    guard = spawn(fn -> guard_start(conversation) end)
    {pid, ref} = spawn_monitor(fn -> run(conversation, guard, prompt, session, opts) end)
    send(guard, {:watch, pid})
    {pid, ref, guard}
  end

  @doc "Ask the next question of a worker that has answered the one before."
  def ask(pid, prompt), do: send(pid, {:ask, prompt})

  @doc "End the agent, whatever it is doing. The worker notices and exits."
  def stop(guard), do: send(guard, :stop)

  # ── The guard ────────────────────────────────────────────────────────────

  defp guard_start(conversation) do
    Process.monitor(conversation)

    receive do
      {:watch, worker} ->
        Process.monitor(worker)
        guard(worker, nil)
    end
  end

  # Whichever of the three goes down first ends the agent.
  defp guard(worker, backend) do
    receive do
      {:backend, backend, runtime} ->
        Process.monitor(runtime)
        send(worker, :guarded)
        guard(worker, backend)

      reason when reason == :stop or elem(reason, 0) == :DOWN ->
        if backend, do: Backend.stop(backend)
    end
  end

  # ── The worker ───────────────────────────────────────────────────────────

  defp run(conversation, guard, prompt, session, opts) do
    state = %__MODULE__{
      conversation: conversation,
      guard: guard,
      guard_ref: Process.monitor(guard)
    }

    case start_agent(state, session, opts) do
      {:ok, state} -> turn(state, prompt)
      {:error, sentence} -> ended(state, sentence)
    end
  end

  defp start_agent(state, session, opts) do
    runtime = Keyword.get(opts, :runtime, Runtime)

    with {:ok, claude} <- Keyword.get(opts, :claude, &Claude.find/0).(),
         {:ok, target} <- Keyword.get(opts, :target, &Target.find/0).(),
         {:ok, %Installation{} = installation} <- Runtime.ensure_started(runtime),
         config = Claude.config(claude, installation, target, session),
         nil <- Claude.problem_in_settings(Backend.settings(config), config) do
      worker = self()
      backend = Backend.new(target.project, config, &send(worker, {:said, &1}))
      send(state.guard, {:backend, backend, Runtime.whereis()})

      # Stopped while the runtime was starting: nobody else would end this one.
      receive do
        :guarded ->
          :ok

        {:DOWN, ref, :process, _pid, _reason} when ref == state.guard_ref ->
          Backend.stop(backend)
          exit(:normal)
      end

      case unless_stopped(state, fn ->
             Backend.start_session(backend, Claude.start_timeout_ms() + 5_000)
           end) do
        :ok -> {:ok, %{state | backend: backend}}
        {:error, error} -> {:error, Claude.sentence(error, last_said(nil))}
      end
    else
      {:error, {_reason, sentence}} ->
        {:error, sentence}

      key when is_binary(key) ->
        {:error, "The agent was not started: the setting #{key} did not arrive as it was meant."}
    end
  end

  # A CLI that fails before the first question says why in a `result`.
  defp last_said(said) do
    receive do
      {:said, message} -> last_said(failure_text(message) || said)
    after
      0 -> said
    end
  end

  defp turn(state, prompt) do
    case unless_stopped(state, fn -> Backend.ask(state.backend, prompt) end) do
      :ok -> follow(%{state | said: nil})
      {:error, error} -> ended(state, Claude.sentence(error, nil))
    end
  end

  defp follow(state) do
    ended = unless_stopped(state, fn -> Backend.step(state.backend) end)

    case relay(state) do
      {:ok, state} ->
        case ended do
          :more -> follow(state)
          :ok -> answered(state, :ok)
          {:error, error} -> failed(state, error)
        end

      {:error, sentence} ->
        ended(state, sentence)
    end
  end

  # A turn that failed leaves the program running, unless it is what failed.
  defp failed(state, error) do
    sentence = Claude.sentence(error, state.said)

    if error.kind == "port_exit",
      do: ended(state, sentence),
      else: answered(state, {:error, sentence})
  end

  defp answered(state, how) do
    send(state.conversation, {:agent_turn, self(), how})

    receive do
      {:ask, prompt} -> turn(state, prompt)
      {:DOWN, ref, :process, _pid, _reason} when ref == state.guard_ref -> :ok
    after
      @idle_ms -> :ok
    end
  end

  # The guard ends the actor under a running call, which then raises or exits.
  defp unless_stopped(state, call) do
    call.()
  catch
    kind, reason ->
      receive do
        {:DOWN, ref, :process, _pid, _reason} when ref == state.guard_ref -> exit(:normal)
      after
        1_000 -> :erlang.raise(kind, reason, __STACKTRACE__)
      end
  end

  defp ended(state, sentence), do: send(state.conversation, {:agent_ended, self(), sentence})

  # What `step` made the agent say. The first `init` decides if it goes on.
  defp relay(state) do
    receive do
      {:said, %{"type" => "system", "subtype" => "init"} = init} ->
        send(state.conversation, {:agent_message, self(), init})
        problem = Claude.problem_in_init(init)

        cond do
          Claude.disconnected?(init) ->
            {:error,
             "The agent could not connect to the workspace, so it was stopped. " <>
               "Check that the workspace runs, then ask again."}

          problem ->
            {:error, "The agent was stopped before it did anything: #{problem}."}

          true ->
            relay(%{state | checked: true})
        end

      {:said, %{"type" => type}} when type in ["assistant", "user"] and not state.checked ->
        {:error, "The agent was stopped: it did not say which tools it has."}

      {:said, message} ->
        send(state.conversation, {:agent_message, self(), message})
        relay(%{state | said: failure_text(message) || state.said})
    after
      0 -> {:ok, state}
    end
  end

  defp failure_text(%{"type" => "result"} = result) do
    case result do
      %{"errors" => [_ | _] = errors} -> Enum.map_join(errors, "; ", &to_text/1)
      %{"result" => text} when is_binary(text) and text != "" -> text
      _ -> nil
    end
  end

  defp failure_text(_message), do: nil

  defp to_text(text) when is_binary(text), do: text
  defp to_text(other), do: inspect(other)
end
