# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.TodoTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Todo

  defp use_of(id, name, input),
    do: %{"type" => "tool_use", "id" => id, "name" => name, "input" => input}

  defp says(uses), do: %{"type" => "assistant", "message" => %{"content" => uses}}

  defp gave(results, given \\ nil) do
    content =
      for {id, text, error?} <- results,
          do: %{
            "type" => "tool_result",
            "tool_use_id" => id,
            "content" => text,
            "is_error" => error?
          }

    %{"type" => "user", "message" => %{"content" => content}, "tool_use_result" => given}
  end

  defp list(messages), do: Enum.reduce(messages, %Todo{}, &Todo.take(&2, &1))

  defp created(id, input),
    do: [
      says([use_of("u" <> id, "TaskCreate", input)]),
      gave([{"u" <> id, "", false}], %{"task" => %{"id" => id}})
    ]

  defp updated(input), do: [says([use_of("x", "TaskUpdate", input)]), gave([{"x", "", false}])]

  test "tasks come, change and go" do
    begun =
      created("1", %{"subject" => " Read\n it ", "activeForm" => "Reading it"}) ++
        created("2", %{"subject" => "Change it"})

    assert list(begun).tasks == [
             %{id: "1", text: "Read it", doing: "Reading it", state: :open},
             %{id: "2", text: "Change it", doing: nil, state: :open}
           ]

    # Also by the names that Claude Code puts right.
    for name <- ~w(taskId id task_id) do
      todo =
        list(begun ++ updated(%{name => "2", "status" => "in_progress", "active_form" => "Now"}))

      assert %{state: :now, doing: "Now", text: "Change it"} = List.last(todo.tasks)
    end

    assert [%{id: "2"}] = list(begun ++ updated(%{"taskId" => "1", "status" => "deleted"})).tasks
  end

  test "several at once are told apart by their words only" do
    uses = for n <- 1..2, do: use_of("u#{n}", "TaskCreate", %{"subject" => "Task #{n}"})
    words = for n <- 1..2, do: {"u#{n}", "Task ##{n} created successfully: Task #{n}", false}
    assert [%{id: "1", text: "Task 1"}, %{id: "2"}] = list([says(uses), gave(words)]).tasks

    # Not one id for both.
    results = [{"u1", "", false}, {"u2", "", false}]
    assert list([says(uses), gave(results, %{"task" => %{"id" => "7"}})]).tasks == []
  end

  test "what failed, is unknown or has another form changes nothing" do
    begun = created("1", %{"subject" => "Read it"})

    for more <- [
          [says([use_of("x", "TaskUpdate", %{"taskId" => "1", "status" => "completed"})])],
          [
            says([use_of("x", "TaskUpdate", %{"taskId" => "1", "status" => "completed"})]),
            gave([{"x", "", false}], %{"success" => false})
          ],
          [
            says([use_of("x", "TaskUpdate", %{"taskId" => "1", "status" => "completed"})]),
            gave([{"x", "no such task", true}])
          ],
          updated(%{"taskId" => "9", "status" => "completed"}),
          updated(%{"taskId" => "1", "status" => "odd", "subject" => 3}),
          created("2", %{"subject" => ["x"]}),
          [says([use_of("x", "TaskCreate", nil)]), gave([{"x", nil, false}], "text")],
          [%{"type" => "result"}]
        ] do
      assert [%{id: "1", text: "Read it", state: :open}] = list(begun ++ more).tasks
    end
  end

  test "a list that is done is over with the turn" do
    todo = list(created("1", %{"subject" => "Read it"}))
    assert Todo.settle(todo).tasks == todo.tasks

    todo =
      list(
        created("1", %{"subject" => "Read it"}) ++
          updated(%{"taskId" => "1", "status" => "completed"})
      )

    assert [_] = todo.tasks
    assert Todo.settle(todo) == %Todo{}
  end
end
