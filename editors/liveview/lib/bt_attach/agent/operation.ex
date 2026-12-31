# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Operation do
  @moduledoc """
  What a tool of the agent would do that needs a permit: `flush`, which saves, `commit`,
  which can make a branch first, and `push`, which sends the branch to its remote and prepares a
  pull request (ADR 0169 Amendment 6).

  The agent's connection may do neither. So when its tool asks, the workspace is asked what
  would happen now (`mark/2`), the person or the settings decide about just that
  (`BtAttach.Agent.Permission`), and the workspace is told what was allowed
  (`BtAttach.Workspace.permit/3`). The tool then has it carried out. What the call says counts
  only for the question.

  Special cases have a key of their own in `[agent.may]` (`judge/2`): `removals`, when a save
  takes a class or a method out of the files or gives it another name; `others_changes`, when
  something wasn't changed in this conversation, or was changed on top of what wasn't and isn't
  saved, or when a file of a commit isn't the agent's alone, or when a commit that would be pushed
  isn't the agent's of this conversation; and `main_branch`, when a commit goes to the main
  branch, or nobody says which that is.

  A file that the agent may not read is refused in a commit, and in each commit of a push,
  whatever is set. The workspace refuses a push to the main branch.
  """

  alias BtAttach.Agent.{Permission, ProjectFile}
  alias BtAttach.{ErrorMessage, IdeConfig, Workspace}

  # The limit of the workspace, before each name is looked at.
  @max_files 100

  @typedoc """
  `:changes` are those of the question, each with `:mine?` once it is judged, and `:permit` is
  what the workspace is told. Of a save, `:left` is what stays unsaved and why; of a commit,
  `:hooks` are those that will run. Of a push, `:address` is where it goes, without a sign-in.
  """
  @type t ::
          %{
            kind: :save,
            changes: [map()],
            left: [map()],
            file: String.t() | nil,
            permit: map()
          }
          | %{
              kind: :commit,
              changes: [map()],
              message: String.t(),
              branch: String.t(),
              new_branch?: boolean(),
              main?: boolean(),
              hooks: [String.t()],
              permit: map()
            }
          | %{
              kind: :push,
              changes: [map()],
              title: String.t() | nil,
              text: String.t() | nil,
              branch: String.t(),
              remote: String.t(),
              address: String.t(),
              hooks: [String.t()],
              permit: map()
            }

  @doc """
  The request of Claude Code with what it would do under `:operation`, or a sentence for the
  agent why it can't be done. Nothing that comes from outside can set that: its own keys are
  texts.
  """
  @spec mark(map(), Path.t() | nil) :: map()
  def mark(%{"tool_name" => "mcp__beamtalk__" <> tool} = request, project)
      when tool in ~w(flush commit push) do
    input = request["tool_input"] || %{}

    operation =
      cond do
        not is_map(input) -> {:error, "The input is no object."}
        # A push would ask the remote first, with the person's sign-in.
        off = Permission.turned_off(%{tool: tool}, IdeConfig.agent_may()) -> off_as_error(off)
        tool == "flush" -> input |> given() |> save()
        tool == "commit" -> input |> given() |> commit(project)
        true -> input |> given() |> push(project)
      end

    Map.put(request, :operation, operation)
  end

  def mark(request, _project), do: request

  defp off_as_error({:deny, why}), do: {:error, why}

  defp given(input), do: Map.reject(input, fn {_name, value} -> value == nil end)

  defp commit(%{"message" => message, "files" => [_ | _] = files} = given, project)
       when is_binary(message) do
    new = given["new_branch"]

    cond do
      Enum.drop(files, @max_files) != [] ->
        {:error,
         "Nothing was committed: more than #{@max_files} files. The person can commit them."}

      not Enum.all?(files, &is_binary/1) or not (is_nil(new) or is_binary(new)) ->
        {:error, "Nothing was committed: `files` is a list of paths, `new_branch` a name."}

      closed = Enum.find(files, &(not ProjectFile.open?(&1, project))) ->
        {:error,
         "Nothing was committed: #{inspect(closed)} can hold keys, or its name doesn't say. " <>
           "Leave it out. The person can commit it."}

      true ->
        case Workspace.plan_commit(Map.take(given, ~w(message files new_branch))) do
          {:ok, plan} -> {:ok, Map.put(plan, :kind, :commit)}
          {:error, why} -> {:error, "Nothing was committed: #{ErrorMessage.render(why)}"}
        end
    end
  end

  defp commit(_given, _project),
    do: {:error, "Nothing was committed: it needs a `message` and `files`."}

  defp push(given, project) do
    with true <- Enum.all?(~w(title text), &(is_nil(given[&1]) or is_binary(given[&1]))),
         {:ok, plan} <- Workspace.plan_push(Map.take(given, ~w(title text))),
         {plan, where} =
           Map.split(plan, ~w(kind changes title text branch remote address hooks permit)a),
         nil <- closed_in(plan.changes, where, project) do
      {:ok, plan |> Map.put(:kind, :push) |> Map.update!(:changes, &without_files/1)}
    else
      false ->
        {:error, "Nothing was pushed: `title` and `text` have to be texts."}

      {:error, why} ->
        {:error, "Nothing was pushed: #{ErrorMessage.render(why)}"}

      {commit, file} ->
        {:error,
         "Nothing was pushed: the commit #{commit} has #{inspect(file)}, which can hold keys, or " <>
           "its name doesn't say. A file that a later commit removes counts too. " <>
           "The person can push it."}
    end
  end

  defp without_files(changes), do: Enum.map(changes, &Map.delete(&1, :files))

  # The first closed file with its commit. The names begin at the folder of the repository, of
  # which the project can be a part.
  defp closed_in(changes, %{top: top, prefix: prefix}, project) do
    Enum.find_value(changes, fn %{id: id, files: files} ->
      if closed = Enum.find(files, &(not open?(&1, top, prefix, project))), do: {id, closed}
    end)
  end

  defp open?(file, top, prefix, project) do
    ProjectFile.open?(file, top) and
      (not String.starts_with?(file, prefix) or
         ProjectFile.open?(String.replace_prefix(file, prefix, ""), project))
  end

  defp save(given) do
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
    changes = for change <- operation.changes, do: Map.put(change, :mine?, mine?(change, turns))
    cases = for {key, true} <- special(operation), do: key
    cases = if Enum.all?(changes, & &1.mine?), do: cases, else: cases ++ ["others_changes"]

    Map.merge(request, %{operation: {:ok, %{operation | changes: changes}}, cases: cases})
  end

  def judge(request, _turns), do: request

  defp mine?(%{turns: nil}, _turns), do: false
  defp mine?(%{turns: of}, turns), do: Enum.all?(of, &(&1 in turns))

  defp special(%{kind: :save, changes: changes}),
    do: [{"removals", Enum.any?(changes, & &1.removes?)}]

  defp special(%{kind: :commit, main?: main?}), do: [{"main_branch", main?}]
  # A push to the main branch is refused.
  defp special(%{kind: :push}), do: []
end
