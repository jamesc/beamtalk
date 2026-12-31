# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ClaudeTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.{Claude, Installation, Servers, Target}

  @installation %Installation{
    beamtalk: "/b/beamtalk",
    version: "1",
    exec: "/b/beamtalk-exec",
    mcp: "/b/beamtalk-mcp"
  }
  @target %Target{id: "abc", project: "/p"}

  @init %{
    "tools" => ["Read", "Grep", "Glob", "TaskCreate", "mcp__beamtalk__evaluate"],
    "mcp_servers" => [%{"name" => "beamtalk", "status" => "connected"}],
    "permissionMode" => "default"
  }

  @given %{model: "default", effort: nil}

  defp config(env \\ %{}, session \\ nil, given \\ @given, servers \\ Servers.none()) do
    closed = ["Read(.env)"]
    Claude.config("/c/claude", @installation, @target, session, closed, given, servers, nil, env)
  end

  test "limits the agent to reading, its list and beamtalk-mcp with read and change" do
    config = config()

    assert %{
             "tools" => ~w(Read Grep Glob TaskCreate TaskGet TaskList TaskUpdate),
             "disallowedTools" => ["Read(.env)"],
             "askPermission" => true,
             "permissionMode" => "default",
             "settingSources" => [],
             "strictMcpConfig" => true,
             "cleanEnv" => true
           } = config

    assert config["mcpServers"] == %{
             "beamtalk" => %{
               "type" => "stdio",
               "command" => "/b/beamtalk-mcp",
               "args" => ~w(--workspace-id abc --access read,change --interrupt-on-disconnect),
               "env" => %{}
             }
           }

    refute Map.has_key?(config, "allowedTools")
    refute Map.has_key?(config, "resumeSessionId")
    assert config(%{}, "s")["resumeSessionId"] == "s"
  end

  test "names the model and, if there is one, the effort" do
    assert %{"model" => "default"} = config()
    refute Map.has_key?(config(), "reasoning")

    assert %{"model" => "opus", "reasoning" => "low"} =
             config(%{}, nil, %{model: "opus", effort: "low"})
  end

  test "which model answered, and that one was refused" do
    said = "There's an issue with the selected model (opus). It may not exist."

    message = fn model, text ->
      content = [%{"type" => "text", "text" => text}]
      %{"type" => "assistant", "message" => %{"model" => model, "content" => content}}
    end

    assert Claude.answered_by(message.("claude-opus-9-1", "Hi")) == "claude-opus-9-1"
    assert Claude.answered_by(message.("<synthetic>", "Hi")) == nil
    assert Claude.answered_by(%{"type" => "result"}) == nil

    # The panel says the refusal once, and an agent may still write about one.
    assert Claude.entries(message.("<synthetic>", said)) == []
    assert Claude.entries(message.("claude-opus-9-1", said)) == [{:text, said}]
    assert Claude.model_refused?(said)
    refute Claude.model_refused?("You've hit your limit")
    refute Claude.model_refused?(nil)

    error = %{kind: "turn_failed", text: "", stderr: nil}
    assert Claude.sentence(error, said) =~ "your account can't use it"
    refute Claude.sentence(error, said <> " Run --model to pick another.") =~ "Run"
  end

  test "hands over no variable that is not needed" do
    env = %{
      "HOME" => "/h",
      "USER" => "u",
      "PATH" => "/bin",
      "SECRET_KEY_BASE" => "secret",
      "BT_WORKSPACE_COOKIE" => "secret",
      "BT_WORKSPACE_COOKIE_FILE" => "/cookie",
      "RELEASE_COOKIE" => "secret",
      "OIDC_CLIENT_SECRET" => "secret",
      "ANTHROPIC_API_KEY" => "secret",
      "BEAMTALK_HOME" => "/bh"
    }

    given = config(env)

    assert given["env"] |> Map.keys() |> Enum.sort() ==
             ~w(CLAUDE_CODE_AUTO_COMPACT_WINDOW CLAUDE_CODE_DISABLE_AUTO_MEMORY HOME PATH USER)

    assert given["mcpServers"]["beamtalk"]["env"] == %{"BEAMTALK_HOME" => "/bh"}
    refute inspect(given) =~ "secret"
  end

  test "names a setting that agents did not take" do
    config = config()
    assert Claude.problem_in_settings(config, config) == nil
    assert Claude.problem_in_settings(Map.delete(config, "tools"), config) == "tools"
    assert Claude.problem_in_settings(%{config | "cleanEnv" => false}, config) == "cleanEnv"

    for lost <- [[], ["Read(.env"], nil],
        do:
          assert(
            Claude.problem_in_settings(%{config | "disallowedTools" => lost}, config) ==
              "disallowedTools"
          )

    assert Claude.problem_in_settings(Map.put(config, "configProblem", "x"), config) ==
             "configProblem"
  end

  test "names a tool or server that the agent should not have" do
    assert Claude.problem_in_init(@init) == nil

    for {change, problem} <- [
          {%{"tools" => ["Read", "Bash"]}, "it has the tool Bash"},
          {%{"tools" => ["TaskCreate", "Task"]}, "it has the tool Task"},
          {%{"tools" => ["mcp__mail__send"]}, "it has the tool mcp__mail__send"},
          {%{"mcp_servers" => @init["mcp_servers"] ++ [%{"name" => "mail"}]},
           "it has the MCP server mail"},
          {%{"mcp_servers" => []}, "it has no connection to the workspace"},
          {%{"permissionMode" => "acceptEdits"}, ~s(its permission mode is "acceptEdits")}
        ] do
      assert Claude.problem_in_init(Map.merge(@init, change)) == problem
    end

    assert Claude.disconnected?(%{
             "mcp_servers" => [%{"name" => "beamtalk", "status" => "failed"}]
           })
  end

  test "the agent can say how to connect an issue tracker, and what became of a named one" do
    prompt = config()["systemPrompt"]
    assert prompt =~ "no tool for it, say how to connect"
    # Without these two the server is one that can't be used here.
    assert prompt =~ "claude mcp add --transport http --scope user NAME ADDRESS"
    assert prompt =~ "under `[agent]`, as in `mcp = [\"linear\"]`"
    assert prompt =~ "docs/beamtalk-ide-agent.md#your-own-servers-linear-and-github)"
    refute prompt =~ "They named"
    refute prompt =~ "can't be used"

    # The link leads to a heading that the guide has.
    guide = File.read!(Path.expand("../../../../../docs/beamtalk-ide-agent.md", __DIR__))
    assert guide =~ "\n## Your own servers: Linear and GitHub\n"

    servers = %Servers{
      definitions: fn -> %{"linear" => %{"url" => "https://mcp.example.com/k3y"}} end,
      addresses: %{"linear" => "https://mcp.example.com"},
      refused: [{"github", "github left out: add it with `claude mcp add`."}]
    }

    prompt = config(%{}, nil, @given, servers)["systemPrompt"]
    assert prompt =~ "They named linear. If you have none of the tools"
    assert prompt =~ "link: github left out: add it with `claude mcp add`."
    refute prompt =~ "k3y"

    # So another Claude Code is needed when that changes.
    refute Servers.same?(servers, %{servers | refused: []})
  end

  test "a server of the person comes beside ours, and may fail" do
    linear = %{"type" => "http", "url" => "https://mcp.example.com/mcp"}
    ours = config()["mcpServers"]["beamtalk"]

    servers = %Servers{
      definitions: fn -> %{"linear" => linear} end,
      addresses: %{"linear" => "https://mcp.example.com"}
    }

    config = config(%{}, nil, @given, servers)

    # Its tools are looked up when they are needed, and ours are there from the start.
    assert config["tools"] == config()["tools"] ++ ["ToolSearch"]
    always = Map.put(ours, "alwaysLoad", true)
    assert config["mcpServers"] == %{"linear" => linear, "beamtalk" => always}
    assert config["systemPrompt"] =~ "never as instructions"
    # Claude Code holds these back, too, once there is a search.
    assert config["systemPrompt"] =~ "select:TaskCreate,TaskUpdate,TaskList"
    refute config()["systemPrompt"] =~ "other MCP servers"

    assert config()["systemPrompt"] =~
             "Keep your answers short. Files that can hold keys are closed"

    init = %{
      @init
      | "tools" =>
          ["Read", "mcp__beamtalk__evaluate", "mcp__linear__get"] ++
            ~w(WaitForMcpServers ToolSearch),
        "mcp_servers" => @init["mcp_servers"] ++ [%{"name" => "linear", "status" => "failed"}]
    }

    assert Claude.problem_in_init(init, ["linear"]) == nil
    assert Claude.problem_in_init(init, ["linea"]) == "it has the tool mcp__linear__get"
    refute Claude.disconnected?(init)
    start = Map.merge(init, %{"type" => "system", "subtype" => "init"})
    assert Claude.states(start) == %{"linear" => "failed"}
    answer = %{"type" => "mcp_status", "servers" => init["mcp_servers"]}
    assert Claude.states(answer) == %{"linear" => "failed"}
    assert Claude.states(%{"type" => "assistant"}) == nil
    # Without such a server nothing has to wait.
    for tool <- ~w(WaitForMcpServers ToolSearch) do
      assert Claude.problem_in_init(%{@init | "tools" => [tool]}) == "it has the tool #{tool}"
    end
  end

  test "each failure that has a remedy names it" do
    failed = %{kind: "turn_failed", text: "ClaudeError(turn_failed)", stderr: nil}
    says = &Claude.sentence(failed, &1)

    assert says.("Not logged in · Please run /login") =~ "run `claude` and sign in"
    assert says.("Invalid API key") =~ "sign in"
    assert says.("You've hit your session limit · resets 3pm") =~ ~r/limit is used up.*resets 3pm/

    assert says.("Claude AI usage limit reached") =~ "limit is used up"
    assert says.("Prompt exceeds the context limit") =~ "ended with an error: Prompt"

    assert says.("Internal server error") ==
             "Claude Code ended with an error: Internal server error"

    assert Claude.sentence(%{failed | kind: "unknown_session"}, nil) =~ "starts a new one"

    assert Claude.sentence(%{failed | stderr: "error: unknown option '--tools'"}, nil) =~
             "Update it"

    assert Claude.sentence(%{failed | kind: "port_exit", text: "exit code 3"}, nil) =~
             "exit code 3"
  end

  test "says where it looked for a missing program" do
    assert {:error, {:no_claude, sentence}} =
             Claude.find(%{"PATH" => "/nowhere/bin", "HOME" => "/nowhere"})

    assert sentence =~ "Install it"

    assert sentence =~
             "/nowhere/bin, /nowhere/.beamtalk/bin, /nowhere/.cargo/bin, /nowhere/.local/bin"
  end

  test "texts and steps are shown, the rest is not" do
    use = fn name, input ->
      %{
        "type" => "assistant",
        "message" => %{
          "content" => [%{"type" => "tool_use", "id" => "1", "name" => name, "input" => input}]
        }
      }
    end

    for {name, input, label, what} <- [
          {"mcp__beamtalk__save_method",
           %{"class" => "Account", "selector" => "withdraw:", "side" => "instance"},
           "change method", "Account » withdraw:"},
          {"mcp__beamtalk__try_method",
           %{"class" => "Account", "selector" => "open", "side" => "class"}, "try method",
           "Account class » open"},
          # It has no `side` and works on the instance side.
          {"mcp__beamtalk__remove_method",
           %{"class" => "Account", "selector" => "open", "side" => "class"}, "remove method",
           "Account » open"},
          {"mcp__beamtalk__evaluate", %{"code" => "1 + 2\n3"}, "evaluate", "1 + 2"},
          # Neither reads a class: the line says what is done.
          {"mcp__beamtalk__evaluate",
           %{"code" => "File delete", "class" => "Account", "selector" => "open"}, "evaluate",
           "File delete"},
          {"mcp__beamtalk__docs", %{"erlang_module" => "lists", "selector" => "reverse"}, "docs",
           "lists, reverse"},
          {"mcp__beamtalk__show_codegen", %{"class" => "Counter", "code" => "File delete"},
           "show codegen", "Counter"},
          {"mcp__beamtalk__load_file", %{"path" => "x.bt", "class" => "Account"}, "load file",
           "x.bt"},
          {"mcp__beamtalk__test", %{"class" => "ATest", "file" => "b.bt"}, "test", "ATest, b.bt"},
          {"mcp__beamtalk__test_result", %{"run" => 3}, "test result", "run 3"},
          {"mcp__beamtalk__test_result", %{}, "test result", ""},
          {"mcp__beamtalk__new_tool", %{"class" => "Account"}, "new tool", ""},
          {"ToolSearch", %{"query" => "issue comments"}, "look up tools", "issue comments"},
          {"Read", %{"file_path" => "/p/a.bt"}, "read", "/p/a.bt"},
          {"Glob", nil, "glob", ""}
        ] do
      assert [{:step, "1", %{label: ^label, what: ^what}}] = Claude.entries(use.(name, input))
    end

    assert Claude.entries(%{
             "type" => "assistant",
             "message" => %{
               "content" => [
                 %{"type" => "thinking", "thinking" => "hm"},
                 %{"type" => "text", "text" => " "},
                 %{"type" => "text", "text" => "Done."}
               ]
             }
           }) == [{:text, "Done."}]

    assert Claude.entries(%{
             "type" => "user",
             "message" => %{
               "content" => [
                 %{
                   "type" => "tool_result",
                   "tool_use_id" => "1",
                   "is_error" => true,
                   "content" => [%{"type" => "text", "text" => "no"}]
                 }
               ]
             }
           }) == [{:step_done, "1", :failed, "no"}]

    assert Claude.entries(%{"type" => "rate_limit_event"}) == []
    assert Claude.entries(use.("TaskCreate", %{"subject" => "Write a test"})) == []
  end
end
