# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Near do
  @moduledoc """
  The near names of an error in the panel of `/next` (BT-7377): "Did you mean `Account`?",
  where a click on the name corrects what was run.

  The workspace looks for the names and gives them with the error
  (`details.near`, see `docs/development/repl-op-term-contract.md`).
  """

  @type offer :: %{name: String.t(), code: String.t()}

  @doc """
  The near names of `error`, each with `code` corrected by it. A name that `code` does not
  have, because the mistake is in a method it calls, is not offered.
  """
  @spec offers(String.t(), tuple()) :: [offer()]
  def offers(code, {:error, reason, _output, _warnings}) do
    case reason do
      {:beamtalk_error, _, _, _, _, _, %{near: %{name: wrong, near: names}}} ->
        for name <- names, right = corrected(code, wrong, name), do: %{name: name, code: right}

      _ ->
        []
    end
  end

  # A keyword message is written in parts: `at:put:` as `x at: 1 put: 2`.
  defp corrected(code, wrong, right) do
    pairs = Enum.zip(words(wrong), words(right))
    changed = for {from, to} <- pairs, from != to, do: from

    # `x: 1 x: 2` for `x:y:`: which of the two is wrong can't be seen by its name.
    if length(words(wrong)) == length(words(right)) and
         Enum.all?(changed, fn part -> Enum.count(words(wrong), &(&1 == part)) == 1 end) do
      Enum.reduce_while(pairs, code, fn
        {same, same}, code -> {:cont, code}
        {from, to}, code -> replaced(code, from, to)
      end)
    end
  end

  defp words(name), do: Regex.scan(~r/[^:]+:?/, name) |> List.flatten()

  defp replaced(code, from, to) do
    # Not a part of a longer name, nor `x:` of `x:=`.
    name = Regex.escape(from)
    ends = if String.ends_with?(from, ":"), do: "(?!=)", else: "(?![\\w:]|\\s*:=)"

    # A variable can have the name of a unary message, and `code` is only one statement: only
    # what stands after a receiver, or the `;` of a cascade, is surely the message.
    starts =
      if String.ends_with?(from, ":") or from =~ ~r/\A[[:upper:]]/u,
        do: "(?<!\\w)",
        else: "(?<=[\\w)\\]}\"][ \\t]|;|; )"

    word = Regex.compile!(starts <> name <> ends, "u")

    # What stands in a string is no message. The same length keeps the places.
    bare = Regex.replace(~r/"(?:[^"\\]|\\.)*"/s, code, &String.duplicate("\"", byte_size(&1)))
    found = word |> Regex.scan(bare, return: :index) |> Enum.map(&hd/1)

    # Twice the same message: another receiver may well have it. A class is wrong each time.
    if found == [] or (length(found) > 1 and not (from =~ ~r/\A[[:upper:]]/u)) do
      {:halt, nil}
    else
      {:cont,
       found
       |> Enum.reverse()
       |> Enum.reduce(code, fn {at, size}, code ->
         binary_part(code, 0, at) <>
           to <> binary_part(code, at + size, byte_size(code) - at - size)
       end)}
    end
  end

  @doc """
  `text` in pieces: each name between backticks as `{:code, name}`, and as `{:name, name}`
  when it is one of `names` and follows the "Did you mean".
  """
  @spec parts(String.t(), [String.t()]) :: [String.t() | {:code | :name, String.t()}]
  def parts(text, names \\ []) do
    {pieces, _asked?} =
      ~r/`[^`\n]+`/
      |> Regex.split(text, include_captures: true, trim: true)
      |> Enum.map_reduce(false, fn piece, asked? ->
        case Regex.run(~r/\A`([^`\n]+)`\z/, piece) do
          [_, name] -> {{if(asked? and name in names, do: :name, else: :code), name}, asked?}
          nil -> {piece, asked? or piece =~ "Did you mean "}
        end
      end)

    pieces
  end
end
