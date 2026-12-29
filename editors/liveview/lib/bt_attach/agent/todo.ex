# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Todo do
  @moduledoc """
  The agent's to-do list, as Claude Code reports it (BT-7342).

  The agent keeps the list with four tools of Claude Code, which change nothing else. A
  task counts here once its tool has answered, since only then has it an id. Whatever has
  another form than expected is left out: the panel shows a shorter list, never a wrong one.
  """

  @tools ~w(TaskCreate TaskGet TaskList TaskUpdate)
  @states %{"pending" => :open, "in_progress" => :now, "completed" => :done}
  @max_tasks 100
  @max_text 300

  # `asked` has the uses of the tools that were not answered yet, by their id.
  defstruct tasks: [], asked: %{}

  @type task :: %{
          id: String.t(),
          text: String.t(),
          doing: String.t() | nil,
          state: :open | :now | :done
        }
  @type t :: %__MODULE__{tasks: [task()], asked: map()}

  @doc "The tools that keep the list."
  @spec tools() :: [String.t()]
  def tools, do: @tools

  @doc "Take over what a message of Claude Code says about the list."
  @spec take(t(), map()) :: t()
  def take(todo, %{"type" => "assistant", "message" => %{"content" => content}})
      when is_list(content) do
    uses =
      for %{"type" => "tool_use", "id" => id, "name" => name, "input" => %{} = input} <- content,
          name in ["TaskCreate", "TaskUpdate"],
          into: %{},
          do: {id, {name, input}}

    %{todo | asked: Map.merge(todo.asked, uses)}
  end

  def take(todo, %{"type" => "user", "message" => %{"content" => content}} = message)
      when is_list(content) do
    results =
      for %{"type" => "tool_result", "tool_use_id" => id} = result <- content, do: {id, result}

    # What the tool gave is told once for a message, so of several nobody knows whose it is.
    given = if match?([_], results), do: message["tool_use_result"]

    Enum.reduce(results, todo, fn {id, result}, todo ->
      {use, asked} = Map.pop(todo.asked, id)
      todo = %{todo | asked: asked}
      if use && result["is_error"] != true, do: answered(todo, use, given, result), else: todo
    end)
  end

  def take(todo, _message), do: todo

  @doc "After a turn: a list that is done is over."
  @spec settle(t()) :: t()
  def settle(todo) do
    if Enum.all?(todo.tasks, &(&1.state == :done)),
      do: %__MODULE__{},
      else: %{todo | asked: %{}}
  end

  defp answered(todo, {"TaskCreate", input}, given, result) do
    id = created(given) || created_in_words(result["content"])
    text = text(input["subject"])

    if id && text && length(todo.tasks) < @max_tasks do
      task = %{id: id, text: text, doing: doing(input), state: :open}
      %{todo | tasks: Enum.reject(todo.tasks, &(&1.id == id)) ++ [task]}
    else
      todo
    end
  end

  defp answered(todo, {"TaskUpdate", _input}, %{"success" => false}, _result), do: todo

  # Claude Code also takes the other two names for `taskId`, and puts them right itself.
  defp answered(todo, {"TaskUpdate", input}, _given, _result) do
    id = id(input["taskId"] || input["id"] || input["task_id"])

    if input["status"] == "deleted" do
      %{todo | tasks: Enum.reject(todo.tasks, &(&1.id == id))}
    else
      %{todo | tasks: Enum.map(todo.tasks, &if(&1.id == id, do: change(&1, input), else: &1))}
    end
  end

  defp change(task, input) do
    %{
      task
      | text: text(input["subject"]) || task.text,
        doing: doing(input) || task.doing,
        state: @states[input["status"]] || task.state
    }
  end

  defp created(%{"task" => %{"id" => id}}), do: id(id)
  defp created(_given), do: nil

  defp created_in_words([%{"type" => "text", "text" => text}]), do: created_in_words(text)

  defp created_in_words(text) when is_binary(text) do
    case Regex.run(~r/\ATask #(\d+) created\b/, text) do
      [_, id] -> id
      nil -> nil
    end
  end

  defp created_in_words(_content), do: nil

  defp id(id) when is_binary(id) and id != "", do: id
  defp id(id) when is_integer(id), do: Integer.to_string(id)
  defp id(_other), do: nil

  defp doing(input), do: text(input["activeForm"] || input["active_form"])

  defp text(text) when is_binary(text) do
    case text |> String.replace(~r/\s+/u, " ") |> String.trim() do
      "" -> nil
      text -> String.slice(text, 0, @max_text)
    end
  end

  defp text(_other), do: nil
end
