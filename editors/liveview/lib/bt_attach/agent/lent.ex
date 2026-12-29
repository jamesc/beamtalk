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
  (`beamtalk_workspace_lent_names`). `owner/0` starts one for a conversation. It ends with
  the conversation (`give_back/1`), with the process that started it, and with this front,
  whatever ends that, or the connection.
  """

  alias BtAttach.{ErrorMessage, Facade}

  @typedoc """
  An object with its name. The object itself is behind a function, so that no report of a
  crash and no log prints it: it has the fields that were declared secret.
  """
  @type t :: %{name: String.t(), object: (-> term())}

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

  @doc "The process that a conversation's names belong to. It ends with the caller."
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
  @spec give_back(pid() | nil) :: :ok
  def give_back(nil), do: :ok

  def give_back(owner) do
    send(owner, :give_back)
    :ok
  end

  @doc "Lend all of these objects, or none and say why not."
  @spec lend(pid(), [t()]) :: :ok | {:error, String.t()}
  def lend(owner, lent) do
    pairs = for one <- lent, do: {one.name, one.object.()}

    # Only the person who owns this front has an agent (`BtAttach.Agent.status/0`).
    case Facade.dispatch(:lend, %{owner: owner, lent: pairs}, %{role: :owner}) do
      :ok -> :ok
      {:error, reason} -> {:error, ErrorMessage.render(reason)}
    end
  end
end
