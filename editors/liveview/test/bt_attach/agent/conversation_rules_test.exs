# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ConversationRulesTest do
  @moduledoc """
  What the conversation makes of its worker's messages and of the person's answers. This
  test plays the worker. `BtAttach.Agent.ConversationTest` has the real one, with the
  runtime and a workspace.
  """
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Conversation

  setup do
    test = self()

    # The first thing a worker does is to look for `claude`: here it stays, and passes on
    # what it is told.
    claude = fn ->
      send(test, {:worker, self()})
      pass_on(test)
    end

    server = start_supervised!({Conversation, name: __MODULE__, claude: claude})
    {:ok, server: server}
  end

  defp pass_on(test), do: pass_on(test, Process.monitor(test))

  defp pass_on(test, ref) do
    receive do
      {:end, result} ->
        result

      {:DOWN, ^ref, :process, _, _} ->
        exit(:normal)

      message ->
        send(test, {:told, message})
        pass_on(test, ref)
    end
  end

  defp ask(server, prompt \\ "Why?") do
    assert :ok = Conversation.ask(server, prompt)
    assert_receive {:worker, worker}
    worker
  end

  defp may(server, worker, id, tool, input \\ %{}) do
    request = %{
      "request_id" => id,
      "tool_name" => "mcp__beamtalk__" <> tool,
      "tool_input" => input
    }

    GenServer.call(server, {:may, worker, request, ["read_method"]})
  end

  defp says(server, worker, message), do: send(server, {:agent_message, worker, message})

  defp uses(server, worker, id) do
    use = %{"type" => "tool_use", "id" => id, "name" => "mcp__beamtalk__test", "input" => %{}}
    says(server, worker, %{"type" => "assistant", "message" => %{"content" => [use]}})
  end

  defp result(server, worker, id, text) do
    result = %{
      "type" => "tool_result",
      "tool_use_id" => id,
      "is_error" => true,
      "content" => text
    }

    says(server, worker, %{"type" => "user", "message" => %{"content" => [result]}})
  end

  defp ids(server), do: Enum.map(Conversation.snapshot(server).questions, & &1.id)
  defp last(server), do: List.last(Conversation.snapshot(server).entries)

  test "a worker without questions may go, but not when one is on its way to it",
       %{server: server} do
    worker = ask(server)
    assert GenServer.call(server, {:retire, worker}) == :busy
    send(server, {:agent_turn, worker, :ok})
    assert GenServer.call(server, {:retire, worker}) == :ok

    # The next question gets a new one, and the old one's end is no error.
    next = ask(server, "And now?")
    assert next != worker
    Process.exit(worker, :kill)
    assert %{status: :running, entries: entries} = Conversation.snapshot(server)
    assert Enum.map(entries, & &1.kind) == [:question, :question]
  end

  test "one question at a time, and none that is empty or endless", %{server: server} do
    assert Conversation.ask(server, "  ") == {:error, :empty}
    assert Conversation.ask(server, String.duplicate("a", 100_001)) == {:error, :too_long}
    assert %{status: :idle, mode: :ask, entries: []} = Conversation.snapshot(server)

    ask(server)
    assert Conversation.ask(server, "And?") == {:error, :busy}
    assert Conversation.clear(server) == {:error, :busy}
    assert %{status: :running, entries: [%{text: "Why?"}]} = Conversation.snapshot(server)
  end

  test "each open question gets its own answer", %{server: server} do
    worker = ask(server)
    assert may(server, worker, "r", "read_method") == :allow
    assert may(server, worker, "a", "evaluate", %{"code" => "1"}) == :wait
    assert may(server, worker, "b", "save_method") == :wait
    assert ids(server) == ["a", "b"]

    assert Conversation.answer(server, "b", {:no, "Not that one."}) == :ok
    assert_receive {:told, {:answer, "b", {:deny, no}}}
    assert no =~ "Not that one."
    assert Conversation.answer(server, "a", :once) == :ok
    assert_receive {:told, {:answer, "a", :allow}}

    assert Conversation.answer(server, "a", :once) == {:error, :gone}
    assert may(server, worker, "c", "evaluate", %{"code" => "2"}) == :wait
  end

  test "a kind is allowed for the rest of the turn only", %{server: server} do
    worker = ask(server)
    for id <- ["a", "b"], do: assert(may(server, worker, id, "evaluate") == :wait)
    assert may(server, worker, "c", "save_method") == :wait

    assert Conversation.answer(server, "a", :kind) == :ok
    for id <- ["a", "b"], do: assert_receive({:told, {:answer, ^id, :allow}})
    assert ids(server) == ["c"]
    assert may(server, worker, "d", "evaluate") == :allow

    send(server, {:agent_turn, worker, :ok})
    assert %{status: :idle, questions: []} = Conversation.snapshot(server)
    assert Conversation.ask(server, "Next?") == :ok
    assert_receive {:told, {:ask, "Next?"}}
    assert may(server, worker, "e", "evaluate") == :wait
  end

  test "Auto allows what is open and says what it means; Ask holds again", %{server: server} do
    worker = ask(server)
    assert may(server, worker, "a", "evaluate") == :wait

    assert Conversation.set_mode(server, :auto) == :ok
    assert_receive {:told, {:answer, "a", :allow}}
    assert %{kind: :note, text: "Auto: " <> _} = last(server)
    assert may(server, worker, "b", "evaluate") == :allow

    assert Conversation.set_mode(server, :ask) == :ok
    assert may(server, worker, "c", "evaluate") == :wait

    # Taken back by the agent.
    send(server, {:agent_withdrew, worker, "c"})
    assert ids(server) == []
  end

  test "a new conversation starts in Ask, with nothing of the old one", %{server: server} do
    worker = ask(server)
    :ok = Conversation.set_mode(server, :auto)
    send(server, {:agent_turn, worker, {:error, "The limit is used up."}})
    assert %{kind: :error, text: "The limit is used up."} = last(server)

    assert Conversation.clear(server) == :ok
    assert %{mode: :ask, status: :idle, entries: []} = Conversation.snapshot(server)
  end

  test "a refused step is not a failed one, and one without an end was stopped",
       %{server: server} do
    worker = ask(server)
    for id <- ["no", "bad", "open"], do: uses(server, worker, id)
    result(server, worker, "no", BtAttach.Agent.Permission.refusal(nil))
    result(server, worker, "bad", "3 tests failed")
    send(server, {:agent_turn, worker, :ok})

    states = for %{kind: :step} = step <- Conversation.snapshot(server).entries, do: step.state
    assert states == [:refused, :failed, :stopped]
  end

  test "a stop ends the open question, and nothing is allowed after it", %{server: server} do
    # Stop asks the guard, which has nothing to end yet. The worker of this test stays.
    worker = ask(server)
    assert may(server, worker, "a", "evaluate") == :wait
    assert Conversation.stop(server) == :ok
    assert %{status: :stopping, questions: []} = Conversation.snapshot(server)
    assert {:deny, _} = may(server, worker, "b", "read_method")

    Process.exit(worker, :kill)
    assert eventually_idle(server) =~ "Stopped."
  end

  test "an agent that can't start or dies says so, and can be asked again", %{server: server} do
    worker = ask(server)
    send(worker, {:end, {:error, {:not_installed, "Install Claude Code."}}})
    assert eventually_idle(server) == "Install Claude Code."

    worker = ask(server)
    Process.exit(worker, :kill)
    assert eventually_idle(server) =~ "ended unexpectedly"
    ask(server)
  end

  defp eventually_idle(server, tries \\ 200) do
    case Conversation.snapshot(server) do
      %{status: :idle} ->
        last(server).text

      _ when tries > 0 ->
        Process.sleep(5)
        eventually_idle(server, tries - 1)
    end
  end
end
