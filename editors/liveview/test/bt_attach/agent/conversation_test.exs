# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ConversationTest do
  @moduledoc """
  A whole conversation, through the real `agents` package, `beamtalk-exec` and
  `beamtalk-mcp`, with a real workspace. Only Claude Code is a stand-in
  (`test/support/agent/claude`), which refuses any other command line than ours.
  """
  use ExUnit.Case, async: false

  alias BtAttach.Agent.{Conversation, Installation, Runtime}
  alias BtAttach.Workspace

  @checkout Path.expand("../../../../../target/debug/beamtalk", __DIR__)
  @stand_in Path.expand("../../support/agent/claude", __DIR__)

  @moduletag :workspace
  @moduletag :tmp_dir
  @moduletag timeout: 120_000

  defp find do
    env = System.get_env()

    if File.regular?(@checkout) and env["BEAMTALK_CLI_PATH"] in [nil, ""],
      do: Installation.find(Map.put(env, "BEAMTALK_CLI_PATH", @checkout)),
      else: Installation.find(env)
  end

  setup_all do
    on_exit(fn ->
      for app <- [:beamtalk_stdlib, :beamtalk_runtime], do: Application.stop(app)
    end)
  end

  setup %{tmp_dir: dir} do
    assert :ok = Workspace.connect()
    claude = Path.join(dir, "claude")
    File.cp!(@stand_in, claude)

    start_supervised!({Runtime, name: __MODULE__.Runtime, find: &find/0})
    opts = [name: __MODULE__, runtime: __MODULE__.Runtime, claude: fn -> {:ok, claude} end]
    server = start_supervised!({Conversation, opts})
    Conversation.subscribe()
    {:ok, server: server}
  end

  # The snapshots until `done?` accepts one.
  defp until(done?) do
    receive do
      {:agent, snapshot} -> if done?.(snapshot), do: snapshot, else: until(done?)
    after
      40_000 -> flunk("the agent did not get there")
    end
  end

  defp answer(server, prompt) do
    assert :ok = Conversation.ask(server, prompt)
    until(&(&1.status == :idle))
  end

  defp started(dir), do: dir |> Path.join("started.json") |> File.read!() |> Jason.decode!()

  defp alive?(pid),
    do: match?({_, 0}, System.cmd("kill", ["-0", "#{pid}"], stderr_to_stdout: true))

  defp wait_until(condition, tries \\ 100) do
    cond do
      condition.() -> :ok
      tries == 0 -> flunk("it did not happen")
      true -> Process.sleep(50) && wait_until(condition, tries - 1)
    end
  end

  defp last(snapshot), do: List.last(snapshot.entries)

  test "questions and answers, one program, a clean environment", %{server: server, tmp_dir: dir} do
    System.put_env("BT_AGENT_TEST_SECRET", "s3cret")
    on_exit(fn -> System.delete_env("BT_AGENT_TEST_SECRET") end)

    assert %{
             entries: [%{kind: :question, text: "hëllo"}, %{kind: :text, text: "You said: hëllo"}]
           } =
             answer(server, "hëllo")

    %{"pid" => pid, "env" => env, "cwd" => cwd} = started(dir)

    refute Map.values(env) |> Enum.any?(&(&1 =~ "s3cret"))
    # Python adds LC_CTYPE itself.
    assert Map.keys(env) -- ~w(HOME PATH USER LOGNAME LANG LC_ALL LC_CTYPE TMPDIR TMP TEMP PWD SHLVL _) ==
             []

    assert File.regular?(Path.join(cwd, "beamtalk.toml"))

    assert %{entries: entries} = answer(server, "again")
    assert length(entries) == 4
    assert started(dir)["pid"] == pid

    assert Conversation.snapshot(server).entries == entries
    assert Conversation.ask(server, "  ") == {:error, :empty}
  end

  test "an edit is made in the workspace and recorded as an agent's, a save is refused",
       %{server: server} do
    class = "AgentEdit#{System.unique_integer([:positive])}"
    source = Jason.encode!(%{code: "Object subclass: #{class}\n  class answer => 42"})

    assert %{entries: [_, %{kind: :step, state: :ok, label: "evaluate"} = step, _]} =
             answer(server, "mcp evaluate #{source}")

    assert step.what == "Object subclass: #{class}"

    session = Workspace.start_session("agent-test-#{System.unique_integer([:positive])}")
    on_exit(fn -> Workspace.close_session(session) end)
    assert {:ok, 42, _, _} = Workspace.eval(session, "#{class} answer")

    author =
      "((Workspace changes entries detect: [:e | e className =:= #{class} name]) author) printString"

    assert {:ok, author, _, _} = Workspace.eval(session, author)
    assert inspect(author) =~ "agent"

    assert %{entries: entries} = answer(server, "mcp flush {}")
    assert %{state: :failed, result: result} = Enum.find(entries, &(&1[:label] == "flush"))
    assert result =~ "needs save access"
  end

  test "a stop ends the program at once, what it evaluates, too, and the session goes on",
       %{server: server, tmp_dir: dir} do
    file = Path.join(dir, "count")

    code =
      "1 to: 200 do: [:i | Erlang file write_file: \"#{file}\" with: i printString. " <>
        "Erlang timer sleep: 50]"

    assert :ok = Conversation.ask(server, "mcp evaluate " <> Jason.encode!(%{code: code}))
    wait_until(fn -> File.exists?(file) end)
    assert Conversation.ask(server, "more") == {:error, :busy}
    pid = started(dir)["pid"]

    assert :ok = Conversation.stop(server)
    assert until(&(&1.status == :idle)) |> last() |> Map.take([:kind]) == %{kind: :note}
    wait_until(fn -> not alive?(pid) end)

    Process.sleep(200)
    count = File.read!(file)
    Process.sleep(400)
    assert File.read!(file) == count

    assert %{entries: entries} = answer(server, "still there?")
    assert %{kind: :step, state: :stopped} = Enum.at(entries, 1)
    assert ["--resume", "session-1"] = started(dir)["argv"] |> Enum.drop(12) |> Enum.take(2)
  end

  test "nothing outlives the conversation or the runtime", %{server: server, tmp_dir: dir} do
    # A program that ignores a polite request to end.
    assert :ok = Conversation.ask(server, "hang")
    until(&match?(%{kind: :step}, last(&1)))
    pid = started(dir)["pid"]
    ExUnit.CaptureLog.capture_log(fn -> Application.stop(:beamtalk_runtime) end)
    assert last(until(&(&1.status == :idle))).kind == :error
    wait_until(fn -> not alive?(pid) end)

    assert :ok = Conversation.ask(server, "hang")
    until(&match?(%{kind: :step, state: :running}, last(&1)))
    assert (pid2 = started(dir)["pid"]) != pid
    stop_supervised!(Conversation)
    # beamtalk-exec asks first, and then ends the whole process group.
    wait_until(fn -> not alive?(pid2) end)
  end

  test "an agent with anything more than it should have is ended", %{server: server, tmp_dir: dir} do
    for {init, problem} <- [
          {%{tools: ["Read", "Bash"]}, "it has the tool Bash"},
          {%{mcp_servers: [%{name: "mail", status: "connected"}]}, "it has the MCP server mail"}
        ] do
      entry = last(answer(server, "init " <> Jason.encode!(init)))
      assert entry.kind == :error and entry.text =~ problem
      pid = started(dir)["pid"]
      wait_until(fn -> not alive?(pid) end)
    end

    failed = %{mcp_servers: [%{name: "beamtalk", status: "failed"}]}
    entry = last(answer(server, "init " <> Jason.encode!(failed)))
    assert entry.text =~ "could not connect to the workspace"
    assert last(answer(server, "noinit")).text =~ "did not say which tools it has"
  end

  test "failures are sentences, and the next question works", %{server: server, tmp_dir: dir} do
    assert last(answer(server, "error Not logged in · Please run /login")).text =~ "sign in"
    assert last(answer(server, "error You've hit your limit · resets 3pm")).text =~ "resets 3pm"
    assert last(answer(server, "exit")).text =~ "Ask again"
    assert last(answer(server, "fine")).text == "You said: fine"

    File.rm!(Path.join(dir, "claude"))
    assert :ok = Conversation.clear(server)
    until(&(&1.entries == []))
    assert last(answer(server, "gone")).kind == :error
  end
end
