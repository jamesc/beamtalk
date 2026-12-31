# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.EventsTest do
  @moduledoc """
  Every event that `/next` knows, sent as a browser can send it whatever the page offers
  (ADR 0091 Decision 4): by an Observer, who may only read, and with parts missing or of
  another kind. The events are compared with the source, so that a new one can't be left out.
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias BtAttach.Facade
  alias BtAttachWeb.StubWorkspaceClient, as: Stub

  # Tells the test which functions of the workspace client were called.
  defmodule Watched do
    for {name, arity} <- Stub.__info__(:functions) do
      args = Macro.generate_arguments(arity, __MODULE__)

      def unquote(name)(unquote_splicing(args)) do
        send(Application.fetch_env!(:bt_attach, :events_test), {:called, unquote(name)})
        Stub.unquote(name)(unquote_splicing(args))
      end
    end
  end

  @method %{"class" => "Counter", "side" => "instance", "selector" => "increment"}
  @key "Counter instance increment"
  @failed %{state: "failed", name: "bank", reason: "No", report: "No", missing: []}

  # Where each event means something, with what a browser sends. In this order, as some
  # need what another one opened.
  @code [
    {"toggle_list", %{}},
    {"filter_classes", %{"q" => "Cou"}},
    {"class_order", %{"order" => "name"}},
    {"toggle_group", %{"key" => "project"}},
    {"filter_methods", %{"q" => "inc"}},
    {"inherited", %{"on" => "true"}},
    {"filter_uses", %{"q" => "inc"}},
    {"complete", %{"code" => "Cou"}},
    {"hover", %{"code" => "Counter", "before" => "", "suffix" => "", "tab_id" => "next"}},
    {"diagnostics", %{"code" => "x", "mode" => "method", "tab_id" => "next"}},
    {"find", %{}},
    {"find_search", %{"q" => "Cou"}},
    {"find_close", %{}},
    {"edit", %{"what" => "method"}},
    {"draft", %{"source" => "increment => 2"}},
    {"discard_draft", %{"key" => @key}},
    {"edit", %{"what" => "method"}},
    {"cancel_edit", %{}},
    {"edit", %{"what" => "method"}},
    {"accept", %{"source" => "increment => 2", "over" => "v1"}},
    {"structure", %{"what" => "new-class"}},
    {"structure_typed", %{"name" => "Ledger2", "superclass" => "Object"}},
    {"structure_submit", %{"name" => "Ledger2", "superclass" => "Object"}},
    :again,
    {"structure", %{"what" => "rename-class"}},
    {"structure_submit", %{"name" => "Counter2"}},
    :again,
    {"structure", %{"what" => "rename-method"}},
    {"structure_submit", %{"name" => "increment2"}},
    {"structure_close", %{}},
    :again,
    {"remove", Map.put(@method, "what", "method")},
    :again,
    {"remove", %{"what" => "class", "class" => "Counter"}},
    {"goto_definition", %{"token" => "increment", "code" => "", "before" => "", "suffix" => ""}},
    {"find_go", %{"q" => "Integer"}},
    :again,
    {"page_close", %{}},
    {"load_project", %{}},
    {"start_application", %{}},
    {"reconnect", %{}},
    {"back_seen", %{}}
  ]

  # The page of a class, and the panel beside it.
  @panel [
    {"edit", %{"what" => "comment"}},
    {"accept", %{"source" => "Counts."}},
    {"print", %{"code" => "3 + 4"}},
    {"stop", %{}},
    {"work_try", %{"code" => "3 + 4"}},
    {"work_unfold", %{"id" => "1"}},
    {"work_again", %{"id" => "1"}},
    {"work_near", %{"id" => "1", "name" => "size"}},
    {"work_clear", %{}},
    {"work_fold", %{}},
    {"work_show", %{}},
    {"box_switch", %{}},
    {"box", %{"mode" => "run"}},
    {"run_said", %{"id" => "1"}},
    {"agent_about", %{"id" => "1"}},
    {"agent_ask", %{"prompt" => "Hello"}}
  ]

  @object [
    {"send", %{"message" => "increment"}},
    {"keep_answer", %{}},
    {"ask_stop_object", %{}},
    {"keep_object", %{}},
    {"ask_stop_object", %{}},
    {"stop_object", %{}},
    {"clear_transcript", %{}}
  ]

  @changes [
    {"toggle_change", %{"key" => @key}},
    {"fold_changes", %{}},
    {"show_file", %{"path" => "src/a.bt"}},
    {"commits", %{}},
    {"toggle_file", %{"path" => "src/a.bt"}},
    {"commit", %{"message" => "Mine"}},
    {"look_at_branch", %{}},
    {"new_branch", %{}},
    {"keep_branch", %{}},
    {"new_branch", %{}},
    {"make_branch", %{"name" => "mine"}},
    {"push_branch", %{"branch" => "main"}},
    {"keep_push", %{}},
    {"push_main", %{"branch" => "main"}},
    {"ask_discard_file", %{"path" => "src/a.bt"}},
    {"keep_file", %{}},
    {"ask_discard_file", %{"path" => "src/a.bt"}},
    {"discard_file", %{}},
    {"save_confirmed", %{"key" => @key}},
    {"undo", %{"key" => @key}},
    {"undo_turn", %{"turn" => "t1"}},
    {"undo_agent", %{}},
    {"put_back", %{}},
    {"draft_kept", %{"class" => "Counter"}},
    {"save", %{}}
  ]

  @tests [
    {"load_tests", %{}},
    {"run_tests", %{}},
    {"run_tests_asked", %{}},
    {"run_failed_tests", %{}},
    {"filter_tests", %{"q" => "Dem"}},
    {"toggle_tests", %{"key" => "project"}},
    {"keep_tests", %{}},
    {"tests_stop", %{}},
    {"run_test_class", %{"class" => "CounterTest"}}
  ]

  @scenes [
    {"/next/code/Counter/instance/increment", @code},
    {"/next/code/Counter", @panel},
    {"/next/objects/c", @object},
    {"/next/objects/0.901.0", [{"name_object", %{"name" => "d"}}, {"replace_name", %{}}]},
    {"/next/objects",
     [
       {"system_processes", %{}},
       {"find_running", %{"q" => "c"}},
       {"toggle_running", %{"key" => "/Counter"}}
     ]},
    {"/next/changes", @changes},
    {"/next/file/new.md", [{"edit", %{"what" => "file"}}, {"accept", %{"source" => "New."}}]},
    {"/next/tests", @tests},
    {"/next/transcript", [{"settings", %{}}]}
  ]

  # Stop, the commands of the panel and the agent have tests of their own.
  @not_here ~w(cancel_tests forget_runs git_push git_unstage interrupt keep_run lend load_project
               load_tests)a

  setup %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, Watched)
    Application.put_env(:bt_attach, :events_test, self())

    Application.put_env(:bt_attach, :oidc, %{
      issuer: "https://idp",
      client_id: "id",
      redirect_uri: "https://ide/callback",
      groups_claim: "groups",
      client_secret: "x",
      roles: %{"owner" => ["owners"], "observer" => ["observers"]}
    })

    Application.put_env(:bt_attach, :session_ttl_secs, 3600)
    {:ok, _} = Stub.start_state()

    on_exit(fn ->
      for key <- [:workspace_client, :events_test, :oidc, :session_ttl_secs],
          do: Application.delete_env(:bt_attach, key)

      Stub.stop_state(2_000)
    end)

    {:ok, conn: conn}
  end

  defp as(conn, group) do
    Plug.Test.init_test_session(conn, %{
      "bt_user" => %{"sub" => "alice", "groups" => [group]},
      "bt_logged_in_at" => System.system_time(:second),
      "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
    })
  end

  # Something to act on: an object with a name, an actor without one, a change, a file, and
  # an application that did not start.
  defp fill do
    [{named, one}, {_unnamed, two}] = for n <- [1, 901], do: actor(n)
    Stub.put_actors([one, two])
    Stub.put_bindings([{"c", named}])

    change = %{
      class: "Counter",
      side: "instance",
      kind: "instance",
      intent: "durable",
      flushable: true,
      flushed: false,
      diff: "@@ -1 +1 @@\n-increment => 1\n+increment => 2\n"
    }

    Stub.seed_change_row(Map.merge(change, %{selector: "increment", author_kind: "human"}))

    Stub.seed_change_row(
      Map.merge(change, %{selector: "reset", author_kind: "agent", agent_seqs: [2]})
    )

    file = %{path: "src/a.bt", index: :modified, worktree: :modified}
    Stub.set_git_status({:ok, %{branch: "main", truncated: false, files: [file]}})
    diff = %{staged: "", worktree: "@@ -1 +1 @@\n+x\n", truncated: false, version: "v1"}
    Stub.set_git_diff({:ok, diff})
    Stub.set_application(@failed)
  end

  defp actor(n) do
    pid = spawn(fn -> Process.sleep(:infinity) end)
    on_exit(fn -> Process.exit(pid, :kill) end)

    {{:beamtalk_object, :Counter, :bt@counter, pid},
     %{pid: pid, pid_text: "<0.#{n}.0>", class: :Counter, module: :bt@counter, system: false}}
  end

  # Every event the page has a clause for, in the source.
  defp known do
    source = File.read!("lib/bt_attach_web/live/next_live.ex")

    named =
      for [_, name] <- Regex.scan(~r/def handle_event\(\s*"(\w+)",/, source), do: name

    listed =
      for [_, names] <-
            Regex.scan(~r/def handle_event\(event,.*when event in \[([^\]]*)\]/, source),
          [_, name] <- Regex.scan(~r/"(\w+)"/, names),
          do: name

    MapSet.new(named ++ listed)
  end

  defp play(conn, {path, events}) do
    {:ok, view, _html} = live(conn, path)

    for event <- events do
      case event do
        :again -> render_patch(view, path)
        {name, params} -> render_hook(view, name, params)
      end

      render_async(view)
    end
  end

  defp plain(events), do: Enum.reject(events, &(&1 == :again))

  defp called(sofar \\ []) do
    receive do
      {:called, name} -> called([name | sofar])
    after
      0 -> Enum.uniq(sofar)
    end
  end

  # The functions of the workspace client that `Facade` calls for `op`.
  defp of_facade(capabilities) do
    source = File.read!("lib/bt_attach/facade.ex")

    for op <- Facade.ops(),
        Facade.capability(op) in capabilities,
        [clause] <-
          Regex.scan(~r/^  defp invoke\(\s*:#{op}\b.*?(?=^  defp |\z)/ms, source),
        [_, name] <- Regex.scan(~r/client\(\)\.(\w+)/, clause),
        uniq: true,
        do: String.to_atom(name)
  end

  test "each event the page knows is sent here" do
    sent = for {_path, events} <- @scenes, {name, _params} <- plain(events), uniq: true, do: name
    known = known()
    assert MapSet.size(known) > 60

    assert known |> MapSet.difference(MapSet.new(sent)) |> Enum.to_list() == []

    assert sent
           |> MapSet.new()
           |> MapSet.difference(known)
           |> Enum.reject(&String.starts_with?(&1, "agent_")) == []
  end

  test "whatever an Observer sends, nothing that changes something reaches the workspace", %{
    conn: conn
  } do
    fill()
    writes = of_facade([:change, :save, :admin])
    for scene <- @scenes, do: conn |> as("observers") |> play(scene)
    called = called()

    assert :browse_classes in called
    assert Enum.filter(called, &(&1 in writes)) == []
  end

  # The other side of the test above: what is sent there is what an Owner changes things with.
  test "the same from an Owner reaches it", %{conn: conn} do
    fill()
    writes = of_facade([:change, :save, :admin])
    for scene <- @scenes, do: conn |> as("owners") |> play(scene)
    called = called()
    reached = Enum.filter(called, &(&1 in writes))

    # Those that a page only calls while something runs, with an agent, on a front without
    # a sign-in (the push), or never.
    assert Enum.sort(writes -- reached) == @not_here
  end

  describe "an event with parts missing or of another kind" do
    for {path, events} <- @scenes do
      @scene {path, events}
      test "leaves the page up on #{path}", %{conn: conn} do
        fill()
        {path, events} = @scene
        conn = as(conn, "owners")
        {:ok, view, _html} = live(conn, path)

        broken =
          for {name, params} <- Enum.uniq(plain(events)),
              odd <- odd(params),
              reduce: {view, []} do
            {view, broken} ->
              try do
                render_hook(view, name, odd)
                render_async(view)
                {view, broken}
              catch
                :exit, _ ->
                  {:ok, view, _html} = live(conn, path)
                  {view, [{name, odd} | broken]}
              end
          end
          |> elem(1)

        assert broken == []
      end
    end
  end

  # Without any part, without each of them, and with each as something else.
  defp odd(params) do
    [%{}, %{"value" => ""}] ++
      for {key, _} <- params, other <- [:gone, nil, 42, "", %{"a" => 1}, ["a"]] do
        if other == :gone, do: Map.delete(params, key), else: Map.put(params, key, other)
      end
  end
end
