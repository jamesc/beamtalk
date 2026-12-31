# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Worker do
  @moduledoc """
  Runs one Claude Code process for `BtAttach.Agent.Conversation`, which starts and
  monitors it.

  It waits for the agent most of the time, so nothing else is asked of it. It tells
  the conversation, always with its own pid:

    * `{:agent_message, pid, message}`: a message of Claude Code, unchanged;
    * `{:agent_withdrew, pid, id}`: Claude Code took a question back;
    * `{:agent_steers, pid, boolean}`: whether it takes a message in the middle of a turn;
    * `{:agent_failed_before, pid, sentence}`: how a part of the turn failed, right before the
      message that it goes on with;
    * `{:agent_given, pid, id, key}`: Claude Code has the message `id` of `give/4`, and calls
      it `key`. A message `message_read` or `message_taken_back` with that key follows before
      the turn ends, unless the program ends;
    * `{:agent_not_given, pid, id}`: it was not sent, and won't be;
    * `{:agent_turn, pid, :ok | {:error, sentence}}`: a question is answered, and it
      takes the next one;
    * `{:agent_forgot, pid}`: Claude Code no longer has the session;
    * `{:agent_refused_model, pid}`: the turn that ends next failed because of the model;
    * `{:agent_ended, pid, sentence}`: it could not go on, and takes no other;
    * and it exits when the agent is gone.

  When Claude Code asks for permission, the worker calls the conversation with
  `{:may, pid, request, reading}` and passes the answer on. `:wait` means that the person
  decides, and `answer/3` brings that later.

  The agent's process belongs to neither the runtime nor this process, and would
  outlive both. So a second process, the guard, ends it: when it is asked to
  (`stop/1`), and when the worker, the conversation or the Beamtalk runtime ends.
  If the whole front is killed, the watchdog of `beamtalk-exec` ends it.
  """

  alias BtAttach.Agent.{
    Backend,
    Choice,
    Claude,
    ClosedFiles,
    Installation,
    Operation,
    ProjectFile,
    Runtime,
    Servers,
    Target
  }

  alias BtAttach.Workspace

  # A process that waits for the next question holds a few hundred MB. The session is
  # not lost with it: the next question resumes it.
  @idle_ms 30 * 60 * 1000

  # The first wait before asking again for a server that was still connecting. Each further
  # one is twice as long.
  @look_ms 2_000

  defstruct [
    :conversation,
    :guard,
    :guard_ref,
    :backend,
    :turn_ms,
    :idle_ms,
    :began,
    :servers,
    # The key of this program's connection, and whether the workspace has a question under it.
    :key,
    open?: false,
    # The question that is worked on, and what waits for an answer that needs a permit.
    turn: nil,
    planned: %{},
    reading: [],
    project: nil,
    # When to ask for the state of the person's servers again, and how long to wait then.
    look_at: nil,
    look_after: nil,
    look_ms: nil,
    checked: false,
    said: nil,
    # For how long questions had been open when the time for the turn began.
    waited: 0,
    # How a part of this turn failed, and which messages it had read by then.
    broke: nil
  ]

  @doc """
  Start one that answers `question`: a text, its pictures, and the id under which the
  workspace records what is changed for it (`BtAttach.Workspace.open_turn/3`). `session` is the one to go on
  with, or nil, and `opts[:given]` the model and the effort, and `opts[:servers]` the
  person's own MCP servers. They stay the same as long as it runs.
  """
  def start(question, session, opts \\ []) do
    conversation = self()
    guard = spawn(fn -> guard_start(conversation) end)
    {pid, ref} = spawn_monitor(fn -> run(conversation, guard, question, session, opts) end)
    send(guard, {:watch, pid})
    {pid, ref, guard}
  end

  @doc "Ask the next question of a worker that has answered the one before."
  def ask(pid, question), do: send(pid, {:ask, question})

  @doc """
  Give the turn that runs another message. If the turn has ended by then, it is dropped:
  whatever has no answer when `:agent_turn` comes was not sent.
  """
  @spec give(pid(), pos_integer(), String.t(), [BtAttach.Agent.Picture.t()]) :: term()
  def give(pid, id, text, pictures), do: send(pid, {:give, id, {text, pictures}})

  @doc "Ask for such a message back, by its key."
  @spec take_back(pid(), String.t()) :: term()
  def take_back(pid, key), do: send(pid, {:take_back, key})

  @doc "What the person decided about a question that was told to wait."
  @spec answer(pid(), String.t(), :allow | {:deny, String.t()}) :: term()
  def answer(pid, id, answer), do: send(pid, {:answer, id, answer})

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

  defp run(conversation, guard, question, session, opts) do
    state = %__MODULE__{
      conversation: conversation,
      guard: guard,
      guard_ref: Process.monitor(guard),
      key: Base.encode16(:crypto.strong_rand_bytes(16), case: :lower),
      servers: Keyword.get_lazy(opts, :servers, &Servers.none/0),
      turn_ms: Keyword.get_lazy(opts, :turn_ms, &default_turn_ms/0),
      idle_ms: Keyword.get(opts, :idle_ms, @idle_ms),
      look_ms: Keyword.get(opts, :look_ms, @look_ms)
    }

    case start_agent(state, session, opts) do
      {:ok, state} -> turn(state, question)
      {:error, sentence} -> ended(state, sentence)
    end
  end

  defp default_turn_ms do
    {:ok, ms} = BtAttach.Agent.turn_ms(nil)
    ms
  end

  defp start_agent(state, session, opts) do
    runtime = Keyword.get(opts, :runtime, Runtime)
    given = Keyword.get(opts, :given, Choice.none())

    with {:ok, claude} <- Keyword.get(opts, :claude, &Claude.find/0).(),
         {:ok, target} <- Keyword.get(opts, :target, &Target.find/0).(),
         {:ok, %Installation{} = installation} <- Runtime.ensure_started(runtime),
         {:ok, reading} <- Installation.reading_tools(installation),
         {:ok, [_ | _] = closed} <- closed(opts),
         start = {claude, installation, target, session, closed, given, state.servers, state.key},
         {:ok, backend} <- quietly(fn -> new_backend(start) end) do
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
        :ok -> {:ok, %{state | backend: backend, reading: reading, project: target.project}}
        {:error, error} -> {:error, explain(state, error, last_said(nil))}
      end
    else
      {:error, {_reason, sentence}} ->
        {:error, sentence}

      {:error, sentence} when is_binary(sentence) ->
        {:error, sentence}

      {:ok, []} ->
        {:error, "The agent was not started: the rules for files with keys are missing."}

      key when is_binary(key) ->
        {:error, "The agent was not started: the setting #{key} did not arrive as it was meant."}
    end
  end

  # Checks the config, and hands it to a new actor, which starts nothing yet.
  defp new_backend({claude, installation, target, session, closed, given, servers, key}) do
    config = Claude.config(claude, installation, target, session, closed, given, servers, key)

    with nil <- Claude.problem_in_settings(Backend.settings(config), config) do
      worker = self()
      {:ok, Backend.new(target.project, config, &send(worker, {:said, &1}))}
    end
  end

  # The config can hold keys. An error in here would carry them into the log, as an argument
  # of the call that failed.
  defp quietly(call) do
    call.()
  catch
    _kind, _reason ->
      {:error, "The agent was not started: its settings could not be handed over."}
  end

  defp closed(opts) do
    case Keyword.fetch(opts, :closed) do
      :error -> ClosedFiles.rules()
      given -> given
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

  defp turn(state, {text, pictures, turn}) do
    state = open(state, turn)

    # What is changed now would be recorded with the question before.
    if state.open? == :another do
      ended(state, "The workspace doesn't answer, so the question was not sent. Ask again.")
    else
      case unless_stopped(state, fn -> Backend.ask(state.backend, text, pictures) end) do
        :ok -> follow(%{state | said: nil, broke: nil, began: now(), waited: 0})
        {:error, error} -> ended(state, explain(state, error, nil))
      end
    end
  end

  # From here on the workspace records the agent's changes with this question. The end of this
  # process ends that, too. If the workspace can't be told, they are recorded without one.
  defp open(state, turn) do
    case Workspace.open_turn(state.key, turn, self()) do
      :ok -> %{state | open?: true, turn: turn, planned: %{}}
      {:error, _} -> %{state | open?: state.open? && :another, turn: turn, planned: %{}}
    end
  end

  # Not later than the conversation hears that the question is answered.
  defp close(state) do
    case state.open? && Workspace.close_turn(state.key) do
      :ok -> %{state | open?: false}
      _ -> state
    end
  end

  defp follow(state) do
    ended = unless_stopped(state, fn -> Backend.step(state.backend) end)

    case relay(state) do
      {:ok, state} ->
        case ended do
          :more ->
            if too_long?(state) do
              # Ended from here, it still says what it had read.
              Backend.stop(state.backend)
              last_read(state)
              ended(state, too_long(state))
            else
              state |> look_again() |> follow()
            end

          :ok ->
            answered(state, :ok)

          {:error, error} ->
            failed(state, error)
        end

      {:error, sentence} ->
        ended(state, sentence)
    end
  end

  # Which of the tools of the person's servers only read. Until Claude Code has said it, all
  # of them count as writing.
  defp look(state) do
    if Servers.names(state.servers) != [],
      do: unless_stopped(state, fn -> Backend.ask_mcp_status(state.backend) end)

    %{state | look_at: nil}
  end

  defp look_again(state) do
    if state.look_at && now() >= state.look_at, do: look(state), else: state
  end

  # A server that connects later has no marks in the answer that came before.
  defp looked(state, message) do
    states = Map.take(Claude.states(message), Servers.names(state.servers))

    if "pending" in Map.values(states) do
      wait = state.look_after || state.look_ms
      %{state | look_at: now() + wait, look_after: wait * 2}
    else
      %{state | look_at: nil, look_after: nil}
    end
  end

  defp now, do: System.monotonic_time(:millisecond)

  # Asks how long it waited only when it matters.
  defp too_long?(state) do
    over = now() - state.began - state.turn_ms
    over > 0 and over > waited(state) - state.waited
  end

  defp waited(state), do: unless_stopped(state, fn -> Backend.waited_ms(state.backend) end)

  defp too_long(state) do
    "The agent was stopped: it worked for #{max(1, div(state.turn_ms, 60_000))} minutes. " <>
      "Ask it to go on if you want that."
  end

  # A turn that failed leaves the program running, unless it is what failed.
  defp failed(state, error) do
    sentence = explain(state, error, state.said)

    # A program that was told to resume a session it doesn't have is of no more use.
    if error.kind in ["port_exit", "unknown_session"],
      do: ended(state, sentence),
      else: answered(state, {:error, sentence})
  end

  # Without this every later question would ask for the lost session again.
  defp explain(state, error, said) do
    if error.kind == "unknown_session", do: send(state.conversation, {:agent_forgot, self()})
    if Claude.model_refused?(said), do: send(state.conversation, {:agent_refused_model, self()})
    # Not after the sentence is made: it is cut there, and a key with it.
    {error, said} = Servers.hide(state.servers, [error, said]) |> List.to_tuple()
    Claude.sentence(error, said)
  end

  defp answered(state, how) do
    state = close(state)
    send(state.conversation, {:agent_turn, self(), how})
    idle(state)
  end

  defp idle(state) do
    receive do
      {:ask, question} -> turn(state, question)
      # Too late for the turn that has ended, and not meant for the next one.
      {:give, _id, _message} -> idle(state)
      {:take_back, _key} -> idle(state)
      {:DOWN, ref, :process, _pid, _reason} when ref == state.guard_ref -> :ok
    after
      # Not without telling: the next question may be on its way here.
      state.idle_ms -> if retire(state) == :busy, do: idle(state), else: :ok
    end
  end

  defp retire(state) do
    GenServer.call(state.conversation, {:retire, self()}, :infinity)
  catch
    # The conversation has ended, and with it this one.
    :exit, _ -> :ok
  end

  # The guard ends the actor under a running call, which then raises or exits.
  defp unless_stopped(state, call) do
    call.()
  catch
    kind, reason ->
      receive do
        {:DOWN, ref, :process, _pid, _reason} when ref == state.guard_ref ->
          last_read(state)
          exit(:normal)
      after
        1_000 -> :erlang.raise(kind, reason, __STACKTRACE__)
      end
  end

  # What the agent had read when it was ended must not be sent again.
  defp last_read(state) do
    receive do
      {:said, %{"type" => "message_read"} = message} ->
        send(state.conversation, {:agent_message, self(), message})
        last_read(state)
    after
      0 -> :ok
    end
  end

  defp ended(state, sentence) do
    close(state)
    send(state.conversation, {:agent_ended, self(), sentence})
  end

  # What `step` made the agent say. The first `init` decides if it goes on.
  defp relay(state) do
    receive do
      {:said, %{"type" => "system", "subtype" => "init"} = init} ->
        send(state.conversation, {:agent_message, self(), init})
        problem = Claude.problem_in_init(init, Servers.names(state.servers))

        cond do
          Claude.disconnected?(init) ->
            {:error,
             "The agent could not connect to the workspace, so it was stopped. " <>
               "Check that the workspace runs, then ask again."}

          problem ->
            {:error, "The agent was stopped before it did anything: #{problem}."}

          true ->
            steers? = unless_stopped(state, fn -> Backend.steers?(state.backend) end)
            send(state.conversation, {:agent_steers, self(), steers?})
            relay(look(%{state | checked: true, look_after: nil}))
        end

      {:said, %{"type" => type}}
      when type in ["assistant", "user", "permission_request"] and not state.checked ->
        {:error, "The agent was stopped: it did not say which tools it has."}

      # Never logged: the input can hold anything.
      {:said, %{"type" => "permission_request", "request_id" => id} = request} ->
        # What the file is takes a look at the disk, for which the conversation doesn't wait.
        # So does what a save or a commit would do.
        request = request |> ProjectFile.mark(state.project) |> Operation.mark(state.project)
        state = planned(state, id, request)
        # The conversation can be busy with lending, and never waits for this process.
        may = {:may, self(), request, state.reading}

        case GenServer.call(state.conversation, may, :infinity) do
          :wait -> relay(state)
          answer -> state |> tell(id, answer) |> relay()
        end

      {:said, %{"type" => "permission_withdrawn", "request_id" => id}} ->
        send(state.conversation, {:agent_withdrew, self(), id})
        relay(%{state | planned: Map.delete(state.planned, id)})

      {:answer, id, answer} ->
        state |> tell(id, answer) |> relay()

      # Not before the `init` of the program was looked at. Until then it stays in line.
      {:give, id, {text, pictures}} when state.checked ->
        case unless_stopped(state, fn -> Backend.steer(state.backend, text, pictures) end) do
          {:ok, key} -> send(state.conversation, {:agent_given, self(), id, key})
          {:error, _error} -> send(state.conversation, {:agent_not_given, self(), id})
        end

        relay(state)

      # One that can't be taken back any more was read, or goes with the program. Both are
      # reported anyway.
      {:take_back, key} ->
        _ = unless_stopped(state, fn -> Backend.take_back(state.backend, key) end)
        relay(state)

      # Whoever writes on is there, so the time for the turn starts over.
      {:said, %{"type" => "message_read", "message_id" => key} = message} ->
        state = went_on(state, key)
        send(state.conversation, {:agent_message, self(), message})
        relay(%{state | began: now(), waited: waited(state)})

      {:said, %{"type" => "mcp_status"} = message} ->
        send(state.conversation, {:agent_message, self(), message})
        relay(looked(state, message))

      {:said, message} ->
        send(state.conversation, {:agent_message, self(), Servers.hide(state.servers, message)})
        relay(failure(state, message))
    after
      0 -> {:ok, state}
    end
  end

  defp planned(state, id, %{operation: {:ok, %{kind: kind, permit: permit}}}),
    do: put_in(state.planned[id], {kind, permit})

  defp planned(state, _id, _request), do: state

  @no_permit "Nothing was done: the workspace didn't take the permission. Try again, and only one " <>
               "at a time."

  # The workspace hears of it first: the tool goes on as soon as it has the answer.
  defp tell(state, id, answer) do
    {planned, rest} = Map.pop(state.planned, id)

    answer =
      with :allow <- answer,
           {kind, permit} <- planned,
           {:error, _reason} <- Workspace.permit(state.key, state.turn, {kind, permit}),
           do: {:deny, @no_permit},
           else: (_ -> answer)

    unless_stopped(state, fn -> Backend.answer(state.backend, id, answer) end)
    %{state | planned: rest}
  end

  # What failed before this message was read is over, unless the message is part of it.
  defp went_on(%{broke: nil} = state, _key), do: %{state | said: nil}

  defp went_on(%{broke: {sentence, keys}} = state, key) do
    if key in keys do
      state
    else
      send(state.conversation, {:agent_failed_before, self(), sentence})
      %{state | said: nil, broke: nil}
    end
  end

  # What a part of the turn said that went well is no reason for what fails after it.
  defp failure(state, %{"type" => "result", "is_error" => false} = result)
       when not is_map_key(result, "subtype") or :erlang.map_get("subtype", result) == "success",
       do: %{state | said: nil, broke: nil}

  defp failure(state, %{"type" => "result"} = result) do
    said = failure_text(result)
    [shown] = Servers.hide(state.servers, [said || "It gave no reason."])
    broke = "Claude Code failed before it read your next message: #{String.slice(shown, 0, 500)}"
    keys = List.wrap(result["user_message_uuids"])
    %{state | said: said || state.said, broke: {broke, keys}}
  end

  defp failure(state, _message), do: state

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
