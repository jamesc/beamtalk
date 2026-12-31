# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Operation do
  @moduledoc """
  What a tool of the agent would do that needs a permit: `flush`, which saves (ADR 0169
  Amendment 6).

  The agent's connection may not save. So when its tool asks, the workspace is asked what a
  save would write now (`mark/1`), the person or the settings decide about just that
  (`BtAttach.Agent.Permission`), and the workspace is told what was allowed
  (`BtAttach.Workspace.permit/3`). The tool then has it carried out. What the call says counts
  only for the question.

  Two cases of a save have a key of their own in `[agent.may]` (`judge/2`): `removals`, when
  a class or a method is gone or has another name, and `others_changes`, when something
  wasn't changed in this conversation, or was changed on top of what wasn't and isn't saved.
  """

  alias BtAttach.{ErrorMessage, Workspace}

  @typedoc """
  `:changes` are those of the question, oldest first, each with `:mine?` once it is judged,
  `:left` what stays unsaved and why, and `:permit` what the workspace is told.
  """
  @type t :: %{
          kind: :save,
          changes: [map()],
          left: [map()],
          file: String.t() | nil,
          permit: map()
        }

  @doc """
  The request of Claude Code with what it would do under `:operation`, or a sentence for the
  agent why it can't be done. Nothing that comes from outside can set that: its own keys are
  texts.
  """
  @spec mark(map()) :: map()
  def mark(%{"tool_name" => "mcp__beamtalk__flush"} = request) do
    input = request["tool_input"] || %{}
    operation = if is_map(input), do: save(input), else: {:error, "The input is no object."}
    Map.put(request, :operation, operation)
  end

  def mark(request), do: request

  defp save(input) do
    given = Map.reject(input, fn {_name, value} -> value == nil end)

    cond do
      Enum.any?(~w(class selector kind), &is_map_key(given, &1)) ->
        {:error,
         "Nothing was saved: code is saved all at once here. Leave out `class`, `selector` and " <>
           "`kind`. `file` saves one file that isn't code."}

      not is_boolean(Map.get(given, "confirm_destructive", false)) ->
        {:error, "Nothing was saved: `confirm_destructive` has to be true or false."}

      true ->
        scope = Map.take(given, ~w(file confirm_destructive))

        case Workspace.plan_save(scope) do
          {:ok, %{changes: changes, left: left}} ->
            permit = Map.put(scope, "entries", Enum.map(changes, &[&1.epoch, &1.seq]))

            {:ok,
             %{kind: :save, changes: changes, left: left, file: given["file"], permit: permit}}

          {:error, why} ->
            {:error, "Nothing was saved: #{ErrorMessage.render(why)}"}
        end
    end
  end

  @doc """
  The request with the special cases that its operation is, as keys of `[agent.may]` under
  `:cases`. `turns` are the questions of this conversation.
  """
  @spec judge(map(), [String.t()]) :: map()
  def judge(%{operation: {:ok, operation}} = request, turns) do
    changes =
      for change <- operation.changes,
          do: Map.put(change, :mine?, Enum.all?([change.turn | change.on_top_of], &(&1 in turns)))

    cases =
      for {key, true} <- [
            {"removals", Enum.any?(changes, & &1.removes?)},
            {"others_changes", not Enum.all?(changes, & &1.mine?)}
          ],
          do: key

    Map.merge(request, %{operation: {:ok, %{operation | changes: changes}}, cases: cases})
  end

  def judge(request, _turns), do: request
end
