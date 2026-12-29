# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Memory do
  @moduledoc """
  How full the agent's memory of the conversation is (BT-7342).

  Claude Code reports with each answer how many tokens the model read for it, and with
  the end of a turn how many the model can hold. Before the memory is full, Claude Code
  sums the conversation up by itself. It doesn't report when it does that, so the front
  sets it (`window/0`), to what Claude Code does anyway where a model can hold more. As
  long as one of the numbers is missing, there is nothing to show.
  """

  @window 400_000

  # `model` is the one that gave the last answer; another one can hold more or less.
  defstruct used: nil, holds: nil, model: nil, summing: false

  @type t :: %__MODULE__{}

  @doc "The number of tokens for which Claude Code is told to make room."
  @spec window() :: pos_integer()
  def window, do: @window

  @doc "Take over what a message of Claude Code says about it."
  @spec take(t(), map()) :: t()
  # What a helper of the agent read is not in this conversation.
  def take(memory, %{"parent_tool_use_id" => parent}) when parent != nil, do: memory

  def take(memory, %{"type" => "assistant", "message" => %{"model" => model, "usage" => usage}})
      when is_binary(model) and is_map(usage) do
    read =
      for name <- ~w(input_tokens cache_creation_input_tokens cache_read_input_tokens),
          is_integer(usage[name]),
          do: usage[name]

    used = Enum.sum(read)

    cond do
      # Claude Code's own words, such as an error.
      String.starts_with?(model, "<") or used == 0 -> memory
      model == memory.model -> %{memory | used: used}
      true -> %{memory | used: used, model: model, holds: nil}
    end
  end

  def take(%{model: model} = memory, %{"type" => "result", "modelUsage" => %{} = models})
      when model != nil do
    # The same model with its larger window is `name[1m]` here.
    holds =
      Enum.find_value([model, model <> "[1m]"], fn name ->
        case models[name] do
          %{"contextWindow" => holds} when is_integer(holds) and holds > 0 -> holds
          _ -> nil
        end
      end)

    %{memory | holds: holds || memory.holds}
  end

  def take(memory, %{"type" => "system", "subtype" => "status"} = message),
    do: %{memory | summing: message["status"] == "compacting"}

  # How much is left of it, the next answer says.
  def take(memory, message),
    do: if(summed_up?(message), do: %{memory | used: nil, summing: false}, else: memory)

  @doc "The next question goes to another model: how much that one can hold isn't known yet."
  @spec other_model(t()) :: t()
  def other_model(memory), do: %{memory | holds: nil}

  @doc "Whether Claude Code says that it has summed the conversation up."
  @spec summed_up?(map()) :: boolean()
  def summed_up?(message),
    do: match?(%{"type" => "system", "subtype" => "compact_boundary"}, message)

  @doc "The tokens in use, and for how many there is room, or nil."
  @spec shown(t()) :: %{used: pos_integer(), room: pos_integer()} | nil
  def shown(%{used: used, holds: holds}) when used != nil and holds != nil,
    do: %{used: used, room: min(holds, @window)}

  def shown(_memory), do: nil
end
