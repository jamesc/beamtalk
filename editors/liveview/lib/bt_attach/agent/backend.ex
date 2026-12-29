# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Backend do
  @moduledoc """
  The one place that talks to `ClaudeBackend` of the `agents` package, an actor in
  the Beamtalk runtime of this node (`BtAttach.Agent.Runtime`, which has to run).

  A Beamtalk String is `{:beamtalk_string, binary}`. A plain binary as a key is
  another key than the one `agents` looks up, so everything that goes in is
  converted here, and everything that comes out is converted back.
  """

  require Logger

  # Modules of the installed Beamtalk, on the code path only once it is started.
  @compile {:no_warn_undefined, [:beamtalk_class_dispatch, :beamtalk_message_dispatch]}

  @opaque t :: tuple()

  @doc "Start the actor. `on_event` gets each of the agent's messages, in the calling process of `step/1`."
  @spec new(String.t(), map(), (map() -> any())) :: t()
  def new(directory, config, on_event) do
    callback = fn event ->
      on_event.(from_beamtalk(event)["raw"])
      nil
    end

    :beamtalk_class_dispatch.class_send(:ClaudeBackend, :"start:config:onEvent:", [
      to_beamtalk(directory),
      to_beamtalk(config),
      callback
    ])
  end

  @doc "The settings `agents` understood from `config`, by name."
  @spec settings(map()) :: %{String.t() => term()}
  def settings(config) do
    :ClaudeBackend
    |> :beamtalk_class_dispatch.class_send(:"settingsFrom:", [to_beamtalk(config)])
    |> from_beamtalk()
    |> Map.new(fn {name, value} -> {to_string(name), value} end)
  end

  @doc "Start the program. It can take as long as `readTimeoutMs`."
  def start_session(backend, timeout_ms),
    do: result(patiently(backend, timeout_ms, :startSession, []))

  @doc "Send a question with its pictures; `step/1` follows the answer."
  @spec ask(t(), String.t(), [BtAttach.Agent.Picture.t()]) :: :ok | {:error, map()}
  def ask(backend, prompt, pictures) do
    question = [to_beamtalk(""), to_beamtalk(prompt), given(pictures), to_beamtalk("IDE")]
    result(patiently(backend, 15_000, :"startTurn:prompt:pictures:title:", question))
  end

  @doc "Whether this program takes a message in the middle of a turn, and says when it read it."
  @spec steers?(t()) :: boolean()
  def steers?(backend), do: patiently(backend, 15_000, :canSteer, [])

  @doc """
  Give the turn that runs another message. The reply has its id. The agent reads it at its
  next step: `step/1` then gives a message of type `message_read` with that id, and the turn
  does not end before. After an error nothing was sent.
  """
  @spec steer(t(), String.t(), [BtAttach.Agent.Picture.t()]) ::
          {:ok, String.t()} | {:error, map()}
  def steer(backend, text, pictures) do
    arguments = [to_beamtalk(text), given(pictures)]

    case patiently(backend, 15_000, :"steer:pictures:", arguments) do
      %{"$beamtalk_class": :Result, isOk: true, okValue: id} -> {:ok, from_beamtalk(id)}
      failed -> result(failed)
    end
  end

  @doc """
  Ask for such a message back. `step/1` says what came of it: `message_taken_back`, or
  `message_read` if the agent was faster.
  """
  @spec take_back(t(), String.t()) :: :ok | {:error, map()}
  def take_back(backend, id),
    do: result(patiently(backend, 15_000, :"takeBack:", [to_beamtalk(id)]))

  # Bytes are a plain binary in Beamtalk, too.
  defp given(pictures) do
    for %{data: data, kind: kind} <- pictures do
      :beamtalk_class_dispatch.class_send(:AgentPicture, :"bytes:mediaType:", [
        data,
        to_beamtalk(kind)
      ])
    end
  end

  @doc "Wait up to a second for the next message: `:more`, or how the turn ended."
  @spec step(t()) :: :more | :ok | {:error, map()}
  def step(backend) do
    case patiently(backend, 15_000, :streamStep, []) do
      nil -> :more
      ended -> result(ended)
    end
  end

  @doc """
  Answer a permission question. An answer that comes too late is no failure of its own: the
  question is no longer open, or the program ended, which `step/1` reports.
  """
  @spec answer(t(), String.t(), :allow | {:deny, String.t()}) :: :ok
  def answer(backend, id, :allow), do: say(backend, :"allowPermission:", [id])
  def answer(backend, id, {:deny, why}), do: say(backend, :"denyPermission:message:", [id, why])

  defp say(backend, selector, arguments) do
    case result(patiently(backend, 15_000, selector, Enum.map(arguments, &to_beamtalk/1))) do
      :ok -> :ok
      {:error, %{kind: "unknown_request"}} -> :ok
      {:error, %{kind: kind}} -> Logger.warning("The agent did not get an answer: #{kind}")
    end
  end

  @doc """
  Ask which MCP servers there are, and which of their tools only read. The answer is a
  message of type `mcp_status`, if there is one, and from then on a permission question
  about such a tool has `"read_only"`. A program that has ended is reported by `step/1`.
  """
  @spec ask_mcp_status(t()) :: :ok
  def ask_mcp_status(backend) do
    case result(patiently(backend, 15_000, :askMcpStatus, [])) do
      :ok ->
        :ok

      {:error, %{kind: "not_running"}} ->
        :ok

      {:error, %{kind: kind}} ->
        Logger.warning("The agent was not asked for its servers: #{kind}")
    end
  end

  @doc "For how long questions were open in this turn, in milliseconds."
  @spec waited_ms(t()) :: non_neg_integer()
  def waited_ms(backend), do: patiently(backend, 15_000, :permissionWaitMs, [])

  @doc """
  End the actor and with it the agent's process group. It works without the runtime,
  too, which may be what is ending.
  """
  @spec stop(t()) :: :ok
  def stop({:beamtalk_object, _class, _module, pid}) do
    GenServer.stop(pid, :normal, 15_000)
  catch
    :exit, _ -> :ok
  end

  def alive?({:beamtalk_object, _class, _module, pid}), do: Process.alive?(pid)

  # An actor call waits 5 seconds unless it is told how long.
  defp patiently(backend, timeout_ms, selector, arguments) do
    send_to(backend, :"perform:withArguments:timeout:", [selector, arguments, timeout_ms])
  end

  defp send_to(receiver, selector, arguments),
    do: :beamtalk_message_dispatch.send(receiver, selector, arguments)

  # A Beamtalk Result. The error is an `AgentError`: what kind, and what the program wrote.
  defp result(%{"$beamtalk_class": :Result, isOk: true}), do: :ok

  defp result(%{"$beamtalk_class": :Result, errReason: error}) do
    {:error,
     %{
       kind: from_beamtalk(send_to(error, :kind, [])),
       text: from_beamtalk(send_to(error, :displayString, [])),
       stderr: from_beamtalk(send_to(error, :stderr, []))
     }}
  end

  @doc false
  def to_beamtalk(value) when is_binary(value), do: {:beamtalk_string, value}
  def to_beamtalk(value) when is_list(value), do: Enum.map(value, &to_beamtalk/1)

  def to_beamtalk(value) when is_map(value),
    do: Map.new(value, fn {k, v} -> {to_beamtalk(k), to_beamtalk(v)} end)

  def to_beamtalk(value), do: value

  @doc false
  def from_beamtalk({:beamtalk_string, value}), do: value
  def from_beamtalk(value) when is_list(value), do: Enum.map(value, &from_beamtalk/1)

  def from_beamtalk(value) when is_map(value) and not is_struct(value),
    do: Map.new(value, fn {k, v} -> {from_beamtalk(k), from_beamtalk(v)} end)

  def from_beamtalk(value), do: value
end
