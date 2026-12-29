# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Lent do
  @moduledoc """
  A live object that goes along with a question (BT-7371). The agent has a session of its
  own, so it gets a name for the object that every session of the workspace knows.

  The name is made here and can't be guessed: it is in no list, and whoever has it can read
  the object. It is lent when the question is sent, and not before. What is taken out of the
  box until then never had one.

  **Names go by themselves.** The workspace lends to a process and watches it
  (`beamtalk_workspace_lent_names`). `owner/0` starts one for each question. It ends with
  the conversation (`give_back/1`), with the process that started it, and with this front,
  whatever ends that, or the connection.

  **Nothing big is lent.** The workspace copies the object whenever its name is used, and
  sending a big one could hold up the conversation.
  """

  alias BtAttach.{ErrorMessage, Facade}

  @typedoc """
  An object with its name. The object itself is behind a function, so that no report of a
  crash and no log prints it: it has the fields that were declared secret.
  """
  @type t :: %{name: String.t(), object: (-> term())}

  # How many objects a conversation has at once, as in `beamtalk_workspace_lent_names`, how
  # big those of one question may be together, and how long the workspace may take.
  @most 20
  @most_bytes 8_000_000
  @wait_ms 3_500

  @letters Enum.concat(?a..?z, ?0..?9)

  # The form is the workspace's (`beamtalk_workspace_lent_names`), which refuses another.
  @doc "The object with a new name."
  @spec new(term()) :: t()
  def new(object) do
    {letters, _seed} =
      Enum.map_reduce(1..12, :crypto.rand_seed_s(), fn _, seed ->
        {n, seed} = :rand.uniform_s(length(@letters), seed)
        {Enum.at(@letters, n - 1), seed}
      end)

    %{name: "asked_#{letters}", object: fn -> object end}
  end

  @doc "How many objects a conversation has at once."
  @spec most() :: pos_integer()
  def most, do: @most

  @doc "The process that a question's names belong to. It ends with the caller."
  @spec owner() :: pid()
  def owner do
    conversation = self()

    spawn(fn ->
      ref = Process.monitor(conversation)

      receive do
        {:DOWN, ^ref, :process, _, _} -> :ok
        :give_back -> :ok
      end
    end)
  end

  @doc "End such a process, and with it the names."
  @spec give_back(pid()) :: :ok
  def give_back(owner) do
    send(owner, :give_back)
    :ok
  end

  @doc """
  Lend all of these objects, or say why not. After an error the caller ends `owner`: the
  workspace may have been too late, and lend them after all.
  """
  @spec lend(pid(), [t()]) :: :ok | {:error, String.t()}
  def lend(_owner, lent) when length(lent) > @most,
    do: {:error, "No more than #{@most} objects go along with a question."}

  def lend(owner, lent) do
    # In a process that can be ended: the timeout of a remote call doesn't hold while the
    # connection takes no more bytes.
    {pid, ref} = spawn_monitor(fn -> exit({:lent, lend_now(owner, lent)}) end)

    receive do
      {:DOWN, ^ref, :process, _, {:lent, result}} -> result
      {:DOWN, ^ref, :process, _, _} -> {:error, "The object could not be lent."}
    after
      @wait_ms ->
        Process.demonitor(ref, [:flush])
        Process.exit(pid, :kill)
        {:error, ErrorMessage.render(:timeout)}
    end
  end

  defp lend_now(owner, lent) do
    pairs = for one <- lent, do: {one.name, one.object.()}

    if :erlang.external_size(pairs) > @most_bytes,
      do: {:error, "The object is too big. Point at a part of it."},
      else: dispatch(owner, pairs)
  end

  defp dispatch(owner, pairs) do
    # Only the person who owns this front has an agent (`BtAttach.Agent.status/0`).
    case Facade.dispatch(:lend, %{owner: owner, lent: pairs}, %{role: :owner}) do
      :ok -> :ok
      {:error, reason} -> {:error, ErrorMessage.render(reason)}
    end
  end
end
