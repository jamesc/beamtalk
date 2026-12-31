# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.SettingsTest do
  @moduledoc """
  The settings page of `/next` (BT-7483), with an `ide.toml` and a Claude Code of its own,
  whose servers and keys are made up.
  """
  use BtAttachWeb.ConnCase, async: false

  import BtAttachWeb.WorkspaceDirectory
  import Phoenix.LiveViewTest

  alias BtAttach.Agent.Conversation
  alias BtAttach.IdeConfig
  alias BtAttachWeb.StubWorkspaceClient, as: Stub

  @moduletag :tmp_dir

  @key "made-up-key-0123456789"
  @written """
  # Mine
  [oidc]
  client_secret_env = "SECRET" # stays

  [agent]
  provider = "claude"  # on
  mcp = ["linear"]

  [agent.may]
  push = "off"
  """

  setup %{conn: conn, tmp_dir: dir} = context do
    directory = workspace_directory(dir)
    File.write!(Path.join(directory, "metadata.json"), Jason.encode!(%{project_path: dir}))
    names = ~w(BT_IDE_CONFIG CLAUDE_CONFIG_DIR BT_IDE_AGENT_MODEL)
    before = Map.new(names, &{&1, System.get_env(&1)})
    file = Path.join(dir, "ide.toml")
    System.put_env(%{"BT_IDE_CONFIG" => file, "CLAUDE_CONFIG_DIR" => dir})
    File.write!(file, @written)

    http = %{"type" => "http", "headers" => %{"Authorization" => "Bearer " <> @key}}

    servers = %{
      "linear" => Map.put(http, "url", "https://linear.example.com/mcp"),
      "github" => Map.put(http, "url", "https://github.example.com/#{@key}"),
      "files" => %{"type" => "stdio", "command" => @key}
    }

    File.write!(Path.join(dir, ".claude.json"), Jason.encode!(%{mcpServers: servers}))

    {:ok, _} = Stub.start_state()
    Application.put_env(:bt_attach, :workspace_client, Stub)

    kept =
      Map.new(
        [:agent, :agent_deny_read, :agent_settings],
        &{&1, Application.get_env(:bt_attach, &1)}
      )

    endpoint = Application.get_env(:bt_attach, BtAttachWeb.Endpoint)

    on_exit(fn ->
      System.put_env(before)
      Application.put_all_env(bt_attach: Map.to_list(kept))
      Application.put_env(:bt_attach, BtAttachWeb.Endpoint, endpoint)

      for key <- [:workspace_client, :oidc, :settings_shown],
          do: Application.delete_env(:bt_attach, key)

      Stub.stop_state(2_000)
    end)

    # All of the cases, as if the agent could do each of them.
    unless context[:as_shipped],
      do: Application.put_env(:bt_attach, :settings_shown, Map.keys(IdeConfig.agent_may()))

    {:ok, conn: conn, toml: file}
  end

  defp open(conn) do
    {:ok, view, _html} = live(conn, "/next/settings")
    view
  end

  defp pick(view, label, value),
    do: view |> element(~s(.settings .seg[aria-label="#{label}"] button), value) |> render_click()

  defp on(view, label),
    do: view |> element(~s(.settings .seg[aria-label="#{label}"] button.on)) |> render()

  defp tick(view, event, name),
    do: element(view, ~s(button.tick[phx-click="settings_#{event}"][phx-value-name="#{name}"]))

  test "each choice is written into the file, whose rest stays", %{conn: conn, toml: file} do
    view = open(conn)
    assert on(view, "Agent") =~ "On"
    assert on(view, "Start in") =~ "Asks first"
    assert on(view, "Push, prepare a pull request") =~ "Off"
    assert on(view, "Save") =~ "Ask"

    pick(view, "Default model", "Opus")
    assert on(view, "Default model") =~ "Opus"
    pick(view, "Default effort", "Extra high")
    pick(view, "Start in", "Auto")
    assert render(view) =~ "can run any command as you, and nobody asks you first"
    pick(view, "Save", "Allow")
    view |> form("#settings-minutes", %{minutes: " 45 "}) |> render_submit()

    assert IdeConfig.agent_model() == "opus"
    assert IdeConfig.agent_effort() == "xhigh"
    assert IdeConfig.agent_start() == :auto
    assert IdeConfig.agent_turn_minutes() == "45"
    assert %{"save" => :allow, "push" => :off, "commit" => :ask} = IdeConfig.agent_may()

    pick(view, "Default model", "Your account's")
    assert IdeConfig.agent_model() == nil
    pick(view, "Agent", "Off")
    assert IdeConfig.agent() == "off"

    text = File.read!(file)
    for line <- ["# Mine", ~s(client_secret_env = "SECRET" # stays)], do: assert(text =~ line)
    assert text =~ ~r/provider = "off"\s+# on/
  end

  test "each case is a row with three choices", %{conn: conn} do
    view = open(conn)

    for key <- Map.keys(IdeConfig.agent_may()), value <- ~w(allow off ask) do
      button = ~s(button[phx-click="settings_may"][phx-value-key="#{key}"])
      view |> element(~s(#{button}[phx-value-to="#{value}"])) |> render_click()
      assert to_string(IdeConfig.agent_may()[key]) == value
    end
  end

  @tag :as_shipped
  test "only what the agent can do has a row, and the other values stay", context do
    %{conn: conn, toml: file} = context
    File.write!(file, @written <> "save = \"allow\"\ncommit = \"Allow\"\n")
    view = open(conn)
    assert has_element?(view, ".settings", "After a server of yours was used")
    # No agent runs here, so a server in use waits for no message.
    refute has_element?(view, ".server", "from your next message on")
    # Whoever builds one of the cases adds its key here and in `@shown`.
    shown =
      ~w(files save commit beamtalk_toml running_files removals others_changes main_branch)

    for key <- Map.keys(IdeConfig.agent_may()),
        do: assert(has_element?(view, ~s([phx-value-key="#{key}"])) == key in shown, key)

    assert has_element?(view, ".settings h3", "Change files and class comments")
    assert has_element?(view, ".settings", ~s(commit = "Allow"))
    view |> element(~s([phx-value-key="files"][phx-value-to="off"])) |> render_click()
    assert IdeConfig.agent_rights()["files"] == :off

    render_hook(view, "settings_may", %{"key" => "push", "to" => "allow"})
    pick(view, "Default model", "Opus")
    assert %{"push" => :off, "save" => :allow, "commit" => :ask} = IdeConfig.agent_may()
    assert File.read!(file) =~ ~s(commit = "Allow")
  end

  test "servers are taken and left by name, and each shows why it can't be used", context do
    %{conn: conn, toml: file} = context
    view = open(conn)
    html = render(view)
    assert html =~ "https://github.example.com"
    assert html =~ "files left out: not a remote server."
    refute html =~ @key
    assert has_element?(view, ~s(button.tick[phx-value-name="files"][disabled]))

    # Trust is asked only for one that is used.
    refute has_element?(tick(view, "trust", "github"))
    view |> tick("use", "github") |> render_click()
    assert IdeConfig.agent_mcp() == ["linear", "github"]
    view |> tick("trust", "github") |> render_click()
    assert IdeConfig.agent_mcp_trusted() == ["github"]
    refute File.read!(file) =~ @key

    # What a second click of a double click sends: nothing more happens.
    out = %{"name" => "github", "on" => "false"}
    render_hook(view, "settings_use", out)
    render_hook(view, "settings_use", out)
    assert IdeConfig.agent_mcp() == ["linear"]
    # Used again later, it isn't trusted without a word.
    assert IdeConfig.agent_mcp_trusted() == []
  end

  test "trust doesn't come back with the name, and is taken away whole", context do
    %{conn: conn, toml: file} = context
    trusted = ~s(mcp_trusted = ["github", "linear", "linear"])
    File.write!(file, "[agent]\nmcp = [\"linear\"]\n#{trusted}\n")
    view = open(conn)
    # What it means is said at the switch (ADR 0169 Amendment 6).
    assert has_element?(view, ".server", ~r/without questions, and what\s+you set to\s+Allow/)
    view |> tick("trust", "linear") |> render_click()
    assert IdeConfig.agent_mcp_trusted() == ["github"]
    view |> tick("use", "github") |> render_click()
    assert IdeConfig.agent_mcp() == ["linear", "github"]
    assert IdeConfig.agent_mcp_trusted() == []
  end

  test "without a project the servers of the file can still be taken out", context do
    %{conn: conn, toml: file, tmp_dir: dir} = context
    File.write!(file, "[agent]\nmcp = [\"linear\"]\nmcp_trusted = [\"linear\"]\n")
    File.write!(Path.join([dir, "workspaces", "abc", "metadata.json"]), "{}")
    view = open(conn)
    assert has_element?(view, ".settings .amber", "can't find the project")
    view |> tick("trust", "linear") |> render_click()
    assert IdeConfig.agent_mcp_trusted() == []
    view |> tick("use", "linear") |> render_click()
    assert IdeConfig.agent_mcp() == []
  end

  test "all settings are of one state of the file, and one that is gone opens nothing", context do
    %{toml: file} = context
    File.write!(file, "[agent]\nstart = \"auto\"\ndeny_read = [\"secrets/**\"]\n")
    assert {:ok, %{start: :auto, closed: closed}} = BtAttach.Agent.settings()
    assert Enum.any?(closed, &(&1 =~ "secrets/**"))

    # An editor that empties the file before it writes it, or puts it away.
    for broken <- [fn -> File.write!(file, "") end, fn -> File.rm!(file) end] do
      broken.()
      assert {:error, _why} = BtAttach.Agent.settings()
      assert Application.get_env(:bt_attach, :agent_deny_read) == ["secrets/**"]
      assert %{start: :confirm, closed: ^closed} = BtAttach.Agent.last_settings()
    end

    # Taken out on the page or by hand, the table stays.
    File.write!(file, "[agent]\ndeny_read = []\n")
    assert {:ok, _} = BtAttach.Agent.settings()
    assert Application.get_env(:bt_attach, :agent_deny_read) == []
  end

  test "a pattern closes files, and only what the person added is taken out", %{conn: conn} do
    view = open(conn)
    assert render(view) =~ ".envrc"
    view |> form("#settings-close-0", %{pattern: " secrets/** "}) |> render_submit()
    assert IdeConfig.agent_deny_read() == ["secrets/**"]
    view |> element(".patterns button") |> render_click()
    assert IdeConfig.agent_deny_read() == []
  end

  test "an old click on Take out leaves what somebody wrote since", %{conn: conn, toml: file} do
    File.write!(file, "[agent]\ndeny_read = [\"secrets/**\"]\n")
    view = open(conn)
    # Not a list, by mistake.
    File.write!(file, "[agent]\ndeny_read = \"secrets/**\"\n")
    view |> element(".patterns button") |> render_click()
    assert IdeConfig.agent_deny_read() == "secrets/**"
    # And the page shows it no longer.
    refute has_element?(view, ".patterns button")
  end

  test "what a browser sends otherwise changes nothing", %{conn: conn, toml: file} do
    view = open(conn)

    for {event, params} <- [
          {"set", %{"key" => "mcp", "to" => "x"}},
          {"set", %{"key" => "model", "to" => "gpt"}},
          {"set", %{"key" => "provider", "to" => "other"}},
          {"set", %{"key" => "start"}},
          {"minutes", %{"minutes" => "0"}},
          {"minutes", %{"minutes" => ["1"]}},
          {"may", %{"key" => "force", "to" => "allow"}},
          {"may", %{"key" => "push", "to" => "always"}},
          {"may", %{"key" => ["push"], "to" => "allow"}},
          {"use", %{"name" => "nobody", "on" => "true"}},
          {"use", %{"name" => "files", "on" => "true"}},
          {"use", %{"name" => "github", "on" => "maybe"}},
          {"trust", %{"name" => "github", "on" => "true"}},
          {"trust", %{"name" => "files", "on" => "true"}},
          {"close", %{"pattern" => ""}},
          {"close", %{"pattern" => "a)\nb"}},
          {"reopen", %{"pattern" => 1}},
          {"else", %{}}
        ] do
      render_hook(view, "settings_" <> event, params)
      assert File.read!(file) == @written, "#{event} #{inspect(params)}"
    end

    render_hook(view, "settings_minutes", %{"minutes" => "0"})
    assert has_element?(view, ".trouble", "1 to 1440 minutes")
  end

  test "a file that can't be read is said, with the line, and stays", %{conn: conn, toml: file} do
    broken = "[agent]\nmodel = #{@key}\n"
    File.write!(file, broken)
    view = open(conn)
    assert has_element?(view, ".trouble", "line 2")
    refute render(view) =~ @key
    refute has_element?(view, ".settings [phx-click]")

    render_hook(view, "settings_set", %{"key" => "model", "to" => "opus"})
    assert File.read!(file) == broken
  end

  test "what isn't understood is named", %{conn: conn, toml: file} do
    File.write!(file, "[agent]\nturn_minutes = \"x\"\n[agent.may]\npush = \"Allow\"\n")
    view = open(conn)
    assert has_element?(view, ".settings", ~s(push = "Allow"))
    assert has_element?(view, ".settings .amber", "1 to 1440 minutes")
  end

  test "a value of the environment is shown as such", %{conn: conn} do
    System.put_env("BT_IDE_AGENT_MODEL", "haiku")
    view = open(conn)
    assert on(view, "Default model") =~ "Haiku"
    assert has_element?(view, ~s(.seg[aria-label="Default model"] button[disabled]), "Opus")
    assert has_element?(view, ".settings", "BT_IDE_AGENT_MODEL in the environment")
  end

  test "a conversation that runs is told", %{conn: conn, tmp_dir: dir} do
    Application.put_env(:bt_attach, :agent, "claude")

    start_supervised!(
      {Conversation,
       claude: fn -> {:error, "no"} end,
       kept: fn -> Path.join(dir, "kept") end,
       settings: &BtAttach.Agent.settings/0}
    )

    view = open(conn)
    # Busy, as when it lends an object: the page doesn't wait for it.
    :ok = :sys.suspend(Conversation)
    pick(view, "Default model", "Sonnet")
    assert on(view, "Default model") =~ "Sonnet"
    :ok = :sys.resume(Conversation)
    assert Conversation.snapshot().default.model == "sonnet"
    view |> form("#settings-close-0", %{pattern: "secrets/**"}) |> render_submit()
    Conversation.snapshot()
    # The front refuses it for pictures and texts from now on, too.
    assert Application.get_env(:bt_attach, :agent_deny_read) == ["secrets/**"]
  end

  describe "only to look" do
    defp nothing_changes(view, file) do
      refute has_element?(view, ~s{.settings [phx-click^="settings_"]:not([disabled])})

      for {event, params} <- [
            {"set", %{"key" => "start", "to" => "auto"}},
            {"may", %{"key" => "push", "to" => "allow"}},
            {"use", %{"name" => "github", "on" => "true"}},
            {"trust", %{"name" => "linear", "on" => "true"}},
            {"close", %{"pattern" => "x"}},
            {"reopen", %{"pattern" => "x"}},
            {"minutes", %{"minutes" => "5"}}
          ],
          do: render_hook(view, "settings_" <> event, params)

      assert File.read!(file) == @written
    end

    test "beyond this machine, also while no agent is on", %{conn: conn, toml: file} do
      endpoint = Application.get_env(:bt_attach, BtAttachWeb.Endpoint)

      Application.put_env(
        :bt_attach,
        BtAttachWeb.Endpoint,
        Keyword.put(endpoint, :http, ip: {0, 0, 0, 0}, port: 4002)
      )

      for agent <- [nil, "claude"] do
        Application.put_env(:bt_attach, :agent, agent)
        view = open(conn)
        assert has_element?(view, ".settings", "reached from other machines")
        nothing_changes(view, file)
      end
    end

    test "with a sign-in, and an Observer doesn't see the owner's", %{conn: conn, toml: file} do
      Application.put_env(:bt_attach, :oidc, %{
        issuer: "https://idp.example.com",
        client_id: "id",
        redirect_uri: "https://ide/callback",
        groups_claim: "groups",
        client_secret: @key,
        roles: %{"owner" => ["owners"], "observer" => ["observers"]}
      })

      Application.put_env(:bt_attach, :session_ttl_secs, 3600)
      on_exit(fn -> Application.delete_env(:bt_attach, :session_ttl_secs) end)

      for {group, sees?} <- [{"owners", true}, {"observers", false}] do
        view = conn |> signed_in(group) |> open()

        html = render(view)
        assert html =~ "https://idp.example.com"
        refute html =~ @key
        assert html =~ "linear.example.com" == sees?
        assert html =~ "Settings file" == sees?
        nothing_changes(view, file)
      end

      # The path isn't in the sentence for a file that can't be read, either.
      File.rm!(file)
      File.mkdir!(file)
      view = conn |> signed_in("observers") |> open()
      assert has_element?(view, ".trouble", "The settings can't be read")
      refute render(view) =~ "ide.toml"
    end

    defp signed_in(conn, group) do
      Plug.Test.init_test_session(conn, %{
        "bt_user" => %{"sub" => "alice", "groups" => [group]},
        "bt_logged_in_at" => System.system_time(:second),
        "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
      })
    end
  end
end
