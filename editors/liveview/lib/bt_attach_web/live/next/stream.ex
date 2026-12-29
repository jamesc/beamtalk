# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Stream do
  @moduledoc """
  What the one stream of `/next`'s panel is made of (BT-7359): what the person ran, and
  the conversation with the agent, in the order in which it happened.

  It also has the guesses behind two links: *Ask the agent instead* at what was run, and
  *Run it instead* at what was asked. A guess only offers the link and never does anything:
  what the box does with a text, the person has chosen before.
  """

  # Longer than this, a text of the agent is folded. It is more than shows then.
  @long_chars 600
  @long_lines 12

  # Words of a sentence that are hardly ever a name in code.
  @words ~w(an the is are was were be why how what which where when who does did should
    could would can please me my it its this that these there you your we with and or if)

  @type run :: %{:id => integer(), optional(atom()) => term()}
  @type said :: %{:id => integer(), :at => integer(), :kind => atom(), optional(atom()) => term()}
  @type block :: {:run, run()} | {:said, said()} | {:steps, [said()]}

  @doc """
  The blocks of the stream, oldest first. What the agent did without a word in between is
  one block of steps, however many there are.

  Both lists are in their order already. A run has its place by its `id` and what was said
  by its `at`: both are `System.unique_integer([:positive, :monotonic])` of this node.
  """
  @spec blocks([run()], [said()]) :: [block()]
  def blocks(runs, said) do
    (Enum.map(runs, &{&1.id, {:run, &1}}) ++ Enum.map(said, &{&1.at, {:said, &1}}))
    |> Enum.sort_by(&elem(&1, 0))
    |> Enum.map(&elem(&1, 1))
    |> Enum.chunk_by(fn
      {:said, %{kind: :step}} -> :steps
      {_, entry} -> entry
    end)
    |> Enum.map(fn
      [{:said, %{kind: :step}} | _] = steps -> {:steps, Enum.map(steps, &elem(&1, 1))}
      [block] -> block
    end)
  end

  @doc "How a block of steps went, in one word: the worst of them, or `:running`."
  @spec state([said()]) :: atom()
  def state(steps) do
    states = MapSet.new(steps, & &1.state)
    Enum.find([:running, :failed, :refused, :stopped, :ok], :ok, &(&1 in states))
  end

  @doc "Whether a text of the agent is folded at first."
  @spec long?(String.t()) :: boolean()
  def long?(text),
    do: String.length(text) > @long_chars or length(String.split(text, "\n")) > @long_lines

  @doc "Whether what was run, and gave an error, reads like a question to the agent."
  @spec prose?(String.t()) :: boolean()
  def prose?(text) do
    text = without_strings(text)
    words = String.split(text)

    not assignment?(text) and length(words) > 1 and
      (String.ends_with?(String.trim(text), "?") or
         Enum.any?(words, &(bare(&1) in @words)) or
         (length(words) > 3 and Enum.all?(words, &(&1 =~ ~r/\A\p{L}[\p{L}'’-]*[.,!]?\z/u))))
  end

  @doc """
  Whether what was asked reads like code. `names` are the names that code can begin with
  here: the classes, and what the person has given a name.
  """
  @spec code?(String.t(), Enumerable.t()) :: boolean()
  def code?(text, names) do
    text = without_strings(text)

    assignment?(text) or
      (not prose?(text) and length(String.split(text)) > 1 and begins_as_code?(text, names))
  end

  defp assignment?(text), do: text =~ ~r/\A\s*[a-z_]\w*\s*:=\s*\S/

  defp begins_as_code?(text, names) do
    case Regex.run(~r/\A\s*(?:([A-Za-z_]\w*)|\d|\#[\(\{\w]|[\(\[\{"])/, text) do
      [_, name] -> name in names
      [_] -> true
      nil -> false
    end
  end

  # What stands in a string or a comment says nothing about the text around it.
  defp without_strings(text),
    do: Regex.replace(~r/"(?:[^"\\]|\\.)*"|\/\/[^\n]*/s, text, ~s(""))

  defp bare(word), do: word |> String.downcase() |> String.trim_trailing(",")
end
