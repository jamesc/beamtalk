# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.AgentTest do
  @moduledoc """
  The agent's side of the panel in `/next` (BT-7277), against a conversation that this
  test plays. The real one is in `BtAttach.Agent.ConversationTest`.
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias BtAttach.Agent.Conversation
  alias BtAttachWeb.Live.Next.Agent
  alias BtAttachWeb.StubWorkspaceClient, as: Stub

  # Answers as the conversation does, and tells the test what was asked of it.
  defmodule Played do
    use GenServer

    def start_link({test, snapshot}),
      do: GenServer.start_link(__MODULE__, {test, snapshot}, name: Conversation)

    @impl true
    def init(state), do: {:ok, state}

    @impl true
    def handle_call(:snapshot, _from, {_, snapshot} = state), do: {:reply, snapshot, state}

    def handle_call(call, _from, {test, _} = state) do
      send(test, {:asked, call})
      {:reply, Application.get_env(:bt_attach, :played_reply, :ok), state}
    end
  end

  @default %{model: nil, effort: nil}
  @idle %{
    status: :idle,
    mode: :ask,
    questions: [],
    waiting: [],
    todo: [],
    memory: nil,
    summing: false,
    entries: [],
    choice: @default,
    default: @default,
    answered: nil,
    used: [],
    servers: []
  }

  setup %{conn: conn} do
    {:ok, _} = Stub.start_state()
    Application.put_env(:bt_attach, :workspace_client, Stub)
    before = Application.get_env(:bt_attach, :agent)
    Application.put_env(:bt_attach, :agent, "claude")

    on_exit(fn ->
      Application.delete_env(:bt_attach, :played_reply)
      Application.put_env(:bt_attach, :agent, before)
      Application.delete_env(:bt_attach, :workspace_client)
      Stub.stop_state(2_000)
    end)

    {:ok, conn: conn}
  end

  defp open(conn, snapshot \\ @idle) do
    start_supervised!({Played, {self(), snapshot}})
    {:ok, view, _html} = live(conn, "/next")
    view
  end

  defp publish(view, over) do
    message = {:agent, Map.merge(@idle, Map.new(over))}
    Phoenix.PubSub.local_broadcast(BtAttach.PubSub, "agent:conversation", message)
    render(view)
  end

  defp asks(tool, input, kind \\ nil) do
    label = String.replace(tool, "_", " ")
    %{id: "q1", tool: tool, label: label, what: "", kind: kind || tool, input: input}
  end

  defp code(text), do: asks("evaluate", %{"code" => text}, :code)

  test "a tool of a server of the person, and what follows from its use", %{conn: conn} do
    view = open(conn)
    look = "mcp__linear__get_issue"
    input = %{"id" => "BT-1", "team" => %{"key" => "BT"}}
    question = %{asks(look, input) | label: "linear: get issue"}
    html = publish(view, status: :running, questions: [question])
    assert html =~ "linear: get issue"
    # All of what is sent.
    assert html =~ "id: BT-1"
    assert html =~ "team: {"
    refute html =~ "can run without another question"

    html = publish(view, status: :running, used: ["linear"], questions: [code("1")])
    assert html =~ "linear was used here."

    html = publish(view, status: :running, mode: :auto, used: ["linear"], questions: [code("1")])
    assert html =~ "linear was used here, so Auto asks."
    assert html =~ "asks until a new conversation"

    # The question of another server says it, too, but not why Auto asks: it always does.
    question = %{question | kind: "mcp__github__get_me", label: "github: get me"}
    used = ["linear", "github"]
    html = publish(view, status: :running, mode: :auto, used: used, questions: [question])
    assert html =~ "linear was used here."

    step = %{kind: :step, state: :running, result: "", label: "linear: add comment"}
    step = Map.merge(step, %{id: 7, what: "body: One", sent: "body: One\nTwo\u202E"})
    linear = %{name: "linear", address: "https://mcp.linear.app", state: "needs-auth"}
    publish(view, status: :running, entries: [step], servers: [linear])
    assert view |> element("#step-7 .given") |> render() =~ "One\nTwo⟨U+202E⟩"
    assert view |> element("#agent-choice") |> render() =~ "linear: not signed in"

    # Characters that don't show can carry a text out, or turn the line around.
    unseen = "id: BT-1" <> <<0xE0068::utf8, 0xE0069::utf8, 0x202E::utf8>>
    publish(view, status: :running, entries: [%{step | what: unseen, sent: unseen}])
    shown = "id: BT-1⟨U+E0068⟩⟨U+E0069⟩⟨U+202E⟩"
    assert view |> element("#step-7 summary") |> render() =~ shown
    assert view |> element("#step-7 .given") |> render() =~ shown
    refute html =~ "changes everything without asking"

    publish(view, status: :idle)
    Application.put_env(:bt_attach, :played_reply, {:error, :brings_in})
    assert view |> form("#agent-form", %{prompt: "/linear:x"}) |> render_submit() =~ "Not sent"
  end

  describe "the model and the effort" do
    defp named(view), do: view |> element("#agent-choice summary") |> render()
    defp option(view, name), do: element(view, "#agent-choice .seg button", name)

    test "it names what is asked for, and then what answered", %{conn: conn} do
      view = open(conn)
      assert named(view) =~ "Default model"
      opus = %{model: "opus", effort: "xhigh"}
      publish(view, choice: opus)
      assert named(view) =~ "Opus · Extra high"

      for {full, short} <- [
            {"claude-opus-9-1-20990101", "Opus 9.1 ·"},
            {"claude-sonnet-9", "Sonnet 9 ·"},
            {"claude-haiku-9-20990101", "Haiku 9 ·"},
            {"claude-9-old", "claude-9-old ·"},
            {"other/model", "other/model ·"}
          ] do
        publish(view, choice: opus, answered: full)
        assert named(view) =~ short
        assert view |> element("#agent-choice .pop") |> render() =~ full
      end

      publish(view, default: %{model: "claude-opus-9-1", effort: "low"})
      assert named(view) =~ "Opus 9.1 · Low"
      assert has_element?(view, "#agent-choice button.on", "Default (claude-opus-9-1)")
      assert has_element?(view, "#agent-choice button.on", "Default (Low)")
    end

    test "each is chosen without the other", %{conn: conn} do
      view = open(conn, %{@idle | choice: %{model: "opus", effort: "low"}})
      view |> option("Sonnet") |> render_click()
      assert_receive {:asked, {:choose, change}}
      assert change == %{model: "sonnet"}
      view |> option("Max") |> render_click()
      assert_receive {:asked, {:choose, change}}
      assert change == %{effort: "max"}
      view |> element("#agent-choice [aria-label=Model] button", "Default") |> render_click()
      assert_receive {:asked, {:choose, change}}
      assert change == %{model: nil}

      render_hook(view, "agent_choose", %{"what" => "mode", "name" => "auto"})
      refute_received {:asked, _}
    end
  end

  describe "who has it" do
    test "without the setting the page has no trace of it", %{conn: conn} do
      Application.put_env(:bt_attach, :agent, nil)
      view = open(conn)
      refute has_element?(view, "#agent-side")
      refute has_element?(view, ".work-bar .seg")

      publish(view, entries: [%{id: 1, kind: :text, text: "Secret"}])
      refute render(view) =~ "Secret"
      render_click(view, "agent_ask", %{"prompt" => "hi"})
      render_click(view, "panel", %{"side" => "agent"})
      refute_receive {:asked, _}, 50
    end

    # Today there are Observers only with OIDC, and then nobody has an agent.
    test "an Observer never does, whatever they send" do
      start_supervised!({Played, {self(), @idle}})
      socket = %Phoenix.LiveView.Socket{assigns: Map.merge(assigns(), %{role: :observer})}

      assert Agent.follow(socket).assigns.agent == nil
      assert Agent.take(socket, @idle).assigns.agent == nil

      for {event, params} <- [{"ask", %{"prompt" => "x"}}, {"mode", %{"mode" => "auto"}}],
          do: Agent.event(socket, event, params)

      refute_receive {:asked, _}, 50
    end

    defp assigns, do: Map.merge(%{__changed__: %{}, current_user: nil}, Agent.init_assigns())
  end

  test "asking, and what comes back", %{conn: conn} do
    view = open(conn)
    assert has_element?(view, "#agent-side[hidden]")
    view |> element(".work-bar button", "Agent") |> render_click()
    refute has_element?(view, "#agent-side[hidden]")

    view |> form("#agent-form", prompt: "Why is it 3?") |> render_submit()
    assert_receive {:asked, {:ask, "Why is it 3?"}}
    assert_push_event(view, "agent_asked", %{})

    step = %{id: 2, kind: :step, use: "u", tool: "evaluate", label: "evaluate", what: "1 + 2"}

    publish(view,
      status: :running,
      entries: [
        %{id: 1, kind: :question, text: "Why is it 3?"},
        Map.merge(step, %{state: :ok, result: "3"}),
        %{id: 3, kind: :text, text: "Because of `Counter`. <script>alert(1)</script>"},
        %{id: 4, kind: :error, text: "Sign in."}
      ]
    )

    assert view |> element(".said.step summary") |> render() =~ "1 + 2"
    assert view |> element(".said.step .given") |> render() =~ "3"
    refute render(view) =~ "<script>alert(1)"
    assert view |> element(".said.error") |> render() =~ "Sign in."
    assert has_element?(view, ".work-bar .dot.running")

    view |> element("#agent-stop") |> render_click()
    assert_receive {:asked, :stop}
  end

  test "a tab that is opened while the agent works shows it", %{conn: conn} do
    view = open(conn, %{@idle | status: :running, questions: [code("1")]})
    refute render(view) =~ "used here"
    refute has_element?(view, "#agent-side[hidden]")
    assert view |> element(".work-bar .count") |> render() =~ "1"
    render_patch(view, "/next/changes")
    assert has_element?(view, "#agent-ask-q1")
  end

  test "code waits for an answer: once, for the turn, or no", %{conn: conn} do
    view = open(conn)
    publish(view, status: :running, questions: [code("Counter spawn")])
    assert view |> element("#agent-ask-q1 .bt-code") |> render() =~ "spawn"

    view |> element("#agent-ask-q1 button", "Allow once") |> render_click()
    assert_receive {:asked, {:answer, "q1", :once}}
    view |> element("#agent-ask-q1 button", "Allow all code for this turn") |> render_click()
    assert_receive {:asked, {:answer, "q1", :kind}}
    view |> form("#agent-no-q1", said: "Use a test") |> render_submit()
    assert_receive {:asked, {:answer, "q1", {:no, "Use a test"}}}
  end

  test "long code can be allowed only once all of it was shown", %{conn: conn} do
    view = open(conn)
    text = Enum.map_join(1..40, "\n", &"line#{&1}")
    publish(view, status: :running, questions: [code(text)])

    assert render(view) =~ "24 more lines are hidden."
    refute render(view) =~ "line40"
    refute has_element?(view, "#agent-ask-q1 button", "Allow")
    render_click(view, "agent_allow", %{"id" => "q1", "for" => "once"})
    refute_receive {:asked, _}, 50

    view |> element("#agent-ask-q1 button", "Show all") |> render_click()
    assert render(view) =~ "line40"
    view |> element("#agent-ask-q1 button", "Allow once") |> render_click()
    assert_receive {:asked, {:answer, "q1", :once}}
  end

  test "an edit is a difference to the method that runs now", %{conn: conn} do
    Stub.update_compiled_source("Counter", "value", "value =>\n  self.value")
    view = open(conn)
    input = %{"class" => "Counter", "selector" => "value", "body" => "value =>\n  42"}
    publish(view, status: :running, questions: [asks("save_method", input)])

    assert view |> element("#agent-ask-q1 .remove") |> render() =~ "self.value"
    assert view |> element("#agent-ask-q1 .add") |> render() =~ "42"
    assert view |> element("#agent-ask-q1") |> render() =~ "Counter » value"
    assert has_element?(view, "#agent-ask-q1 button", "Allow “save method” for this turn")

    # Edited elsewhere while the question waits.
    Stub.update_compiled_source("Counter", "value", "value =>\n  42")
    send(view.pid, :next_code)
    assert view |> element("#agent-ask-q1") |> render() =~ "The same as what runs now"
  end

  # `#value` and `value` are the same method to beamtalk-mcp. Shown as a new one, the
  # question would hide that a method is replaced.
  test "a selector with a # is compared with the method it replaces", %{conn: conn} do
    Stub.update_compiled_source("Counter", "value", "value =>\n  self.value")
    view = open(conn)
    input = %{"class" => "Counter", "selector" => "#value", "body" => "value =>\n  42"}
    publish(view, status: :running, questions: [asks("save_method", input)])

    refute view |> element("#agent-ask-q1") |> render() =~ "New method"
    assert view |> element("#agent-ask-q1 .remove") |> render() =~ "self.value"
    assert view |> element("#agent-ask-q1") |> render() =~ "Counter » value"
  end

  # What the workspace does is in `keep_unmentioned` of `beamtalk-compiler-port`.
  test "an edit says what stays and shows only what goes", %{conn: conn} do
    Stub.update_compiled_source(
      "Counter",
      "value",
      "/// The count.\n@expect unused\nvalue -> Integer =>\n  x := 1.\n  x"
    )

    view = open(conn)

    shown = fn body, version ->
      input = %{"class" => "Counter", "selector" => "value", "body" => body}
      input = if version, do: Map.put(input, "base_version", version), else: input
      publish(view, status: :running, questions: [asks("save_method", input)])
      html = view |> element("#agent-ask-q1") |> render()
      removed = LazyHTML.from_fragment(html) |> LazyHTML.query(".remove") |> LazyHTML.text()
      publish(view, status: :running, questions: [])
      {html, removed}
    end

    {html, removed} = shown.("value -> Integer =>\n  2", nil)
    assert html =~ "Its comment and `@expect` are kept"
    refute removed =~ "The count" or removed =~ "@expect"
    assert removed =~ "x := 1."

    # Its own comment replaces the old one, and only the directive stays.
    {html, removed} = shown.("/// The number.\nvalue -> Integer =>\n  2", nil)
    assert html =~ "Its `@expect` is kept"
    assert removed =~ "The count" and not (removed =~ "@expect")

    # With the version it started from, the text replaces all of the method.
    {html, removed} = shown.("value -> Integer =>\n  2", "abc")
    refute html =~ "kept"
    assert removed =~ "The count" and removed =~ "@expect"

    # A body alone says nothing about the rest, with a version or without.
    for version <- [nil, "abc"] do
      {html, removed} = shown.("x := 2.\nx", version)
      assert html =~ "Its header, comment and `@expect` are kept"
      assert String.trim(removed) == "Removed: x := 1."
    end

    # Over a body, a directive belongs to the first statement: the method's own stays.
    {html, removed} = shown.("@expect type\nx := 1.\nx", nil)
    assert html =~ "Its header, comment and `@expect` are kept"
    assert removed == ""

    # The spaces in a string are part of it; those of a further line belong to the layout.
    Stub.update_compiled_source("Counter", "value", "value =>\n  \"a\n  b\"")
    {html, _} = shown.("\"a\nb\"", nil)
    refute html =~ "The same as what runs now"

    Stub.update_compiled_source("Counter", "value", "value =>\n  self a\n    ifTrue: [1]")
    {html, _} = shown.("self a\n  ifTrue: [1]", nil)
    assert html =~ "The same as what runs now"
  end

  # These tools work on the instance side only, whatever `side` says.
  test "the class side is named only when the tool works on it", %{conn: conn} do
    view = open(conn)
    input = %{"class" => "Counter", "selector" => "reset", "side" => "class"}

    for tool <- ~w(remove_method rename_method) do
      publish(view, status: :running, questions: [asks(tool, input)])
      html = view |> element("#agent-ask-q1") |> render()
      assert html =~ "Counter » reset"
      assert html =~ "side: class"
      publish(view, status: :running, questions: [])
    end

    publish(view, status: :running, questions: [asks("try_method", input)])
    html = view |> element("#agent-ask-q1") |> render()
    assert html =~ "Counter class » reset"
    refute html =~ "side: class"
  end

  test "an input that the tool doesn't read is no part of the heading", %{conn: conn} do
    view = open(conn)

    for {tool, reads} <- [{"evaluate", "code"}, {"load_file", "path"}] do
      input = %{reads => "File delete", "class" => "Counter", "selector" => "reset"}
      publish(view, status: :running, questions: [asks(tool, input)])
      html = view |> element("#agent-ask-q1") |> render()
      refute html =~ "Counter »"
      assert html =~ "File delete"
      assert html =~ "class: Counter"
      assert html =~ "selector: reset"
      publish(view, status: :running, questions: [])
    end
  end

  test "a question shows every input of every tool, also one it doesn't know", %{conn: conn} do
    view = open(conn)
    tools = "test/fixtures/agent_tools.json" |> File.read!() |> Jason.decode!()

    for {tool, inputs} <- tools["more"] do
      # A value of its own for each, so that each has to be there.
      input = Map.new(["surprise" | inputs], &{&1, "value-of-#{&1}"})
      publish(view, status: :running, questions: [asks(tool, input)])

      if has_element?(view, "#agent-ask-q1 button", "Show all to decide"),
        do: view |> element("#agent-ask-q1 button", "Show all to decide") |> render_click()

      html = view |> element("#agent-ask-q1") |> render()
      assert html =~ "surprise: value-of-surprise", tool

      # `base_version` is said in words where it matters ("Its comment … kept").
      for name <- inputs -- ["base_version"],
          do: assert(html =~ "value-of-#{name}", "#{tool} hides #{name}")

      publish(view, status: :running, questions: [])
    end
  end

  test "an error that the code gave, and a no, are told apart in words", %{conn: conn} do
    view = open(conn)
    step = %{kind: :step, tool: "evaluate", label: "evaluate", what: "1/0", result: "x"}

    entries = [
      Map.merge(step, %{id: 1, use: "a", state: :failed}),
      Map.merge(step, %{id: 2, use: "b", state: :refused})
    ]

    publish(view, entries: entries)
    assert view |> element("#step-1 summary") |> render() =~ "gave an error"
    assert view |> element("#step-2 summary") |> render() =~ "not allowed"
  end

  test "the to-do list is one line, with all of it behind a click", %{conn: conn} do
    view = open(conn)
    refute has_element?(view, "#agent-todo")

    todo = [
      %{id: "1", text: "Read it", doing: "Reading it", state: :done},
      %{id: "2", text: "Change it", doing: "Changing it", state: :now},
      %{id: "3", text: "Test it", doing: nil, state: :open}
    ]

    line = fn -> view |> element("#agent-todo summary") |> render() end
    publish(view, status: :running, todo: todo)
    assert line.() =~ "Changing it"
    assert line.() =~ "1 of 3"
    assert has_element?(view, "#agent-todo summary .dot.running")
    assert has_element?(view, "#agent-todo li", "Test it")

    # The turn is over: nothing of it is being done now.
    publish(view, todo: todo)
    assert line.() =~ "Change it"
    refute has_element?(view, "#agent-todo .dot.running")

    publish(view, status: :running, todo: Enum.map(todo, &%{&1 | state: :done}))
    assert line.() =~ "3 of 3"
  end

  test "how full its memory is: a ring, louder when it is nearly full", %{conn: conn} do
    view = open(conn)
    refute has_element?(view, "#agent-memory")

    publish(view, memory: %{used: 62_400, room: 200_000})
    line = fn -> view |> element("#agent-memory summary") |> render() end
    assert line.() =~ "31% full"
    refute has_element?(view, "#agent-memory.loud")
    assert view |> element("#agent-memory .pop") |> render() =~ "62k of 200k tokens"

    publish(view, status: :running, summing: true, memory: %{used: 180_000, room: 200_000})
    assert has_element?(view, "#agent-memory.loud summary", "90%")
    assert view |> element("#agent-now") |> render() =~ "Summing the conversation up"
    assert render(view) =~ "The agent sums the conversation up"
    # A new one can only start when the turn is over.
    refute has_element?(view, "#agent-memory button")

    publish(view, memory: %{used: 180_000, room: 200_000})
    view |> element("#agent-memory button", "New conversation") |> render_click()
    assert_receive {:asked, :clear}
  end

  test "the mode, and a new conversation", %{conn: conn} do
    view = open(conn, %{@idle | entries: [%{id: 1, kind: :note, text: "Hello"}]})
    view |> element(".work-bar button", "Agent") |> render_click()
    assert view |> element(".box-row > .seg .on") |> render() =~ "Ask"
    view |> element(".box-row > .seg button", "Auto") |> render_click()
    assert_receive {:asked, {:set_mode, :auto}}
    view |> element("button", "New conversation") |> render_click()
    assert_receive {:asked, :clear}
  end

  test "a refused question stays in the box, and says why", %{conn: conn} do
    view = open(conn)
    Application.put_env(:bt_attach, :played_reply, {:error, :too_many})
    view |> form("#agent-form", prompt: "Again") |> render_submit()
    assert render(view) =~ "No more messages can wait."
    assert_push_event(view, "agent_not_asked", %{})
    # The box waits for an answer to this, too.
    Application.put_env(:bt_attach, :played_reply, {:error, :empty})
    view |> form("#agent-form", prompt: " ") |> render_submit()
    assert_push_event(view, "agent_not_asked", %{})
  end

  test "a message that waits is shown, and can be changed, taken back and sent", context do
    view = open(context.conn)
    message = %{id: 7, text: "Then\ntest it", held: false}
    publish(view, status: :running, waiting: [message])
    assert view |> element("#agent-next-7") |> render() =~ "Next"
    refute has_element?(view, "#agent-next-7 [title=Send]")
    # Another one can be written.
    view |> form("#agent-form", prompt: "And save") |> render_submit()
    assert_receive {:asked, {:ask, "And save"}}

    publish(view, waiting: [%{message | held: true}])
    assert view |> element("#agent-next-7") |> render() =~ "Not sent"
    view |> element("#agent-next-7 [title=Send]") |> render_click()
    assert_receive {:asked, {:release, 7}}
    view |> element("#agent-next-7 [title='Take back']") |> render_click()
    assert_receive {:asked, {:take_back, 7}}
    refute_push_event(view, "agent_text", %{})

    Application.put_env(:bt_attach, :played_reply, {:ok, "Then\ntest it"})
    view |> element("#agent-next-7 [title^=Change]") |> render_click()
    assert_push_event(view, "agent_text", %{text: "Then\ntest it"})

    # It was sent in the meantime.
    Application.put_env(:bt_attach, :played_reply, {:error, :gone})
    view |> element("#agent-next-7 [title^=Change]") |> render_click()
    refute_push_event(view, "agent_text", %{})
    render_hook(view, "agent_send", %{"id" => "x"})
    assert_receive {:asked, {:release, nil}}

    Application.put_env(:bt_attach, :played_reply, {:error, :brings_in})
    assert render_hook(view, "agent_send", %{"id" => "7"}) =~ "Ask for it in words instead."
  end

  test "a conversation that is gone does not take the page down", %{conn: conn} do
    view = open(conn)
    stop_supervised!(Played)
    view |> form("#agent-form", prompt: "Again") |> render_submit()
    assert render(view) =~ "The agent doesn&#39;t answer."
  end

  describe "what a question shows" do
    defp whole?(parts), do: elem(Agent.cut(parts), 1) == nil

    test "one very long line is hidden in part, too" do
      long = String.duplicate("a", 5_000)

      assert {[{:code, nil, [line]}], "The rest of a long line" <> _} =
               Agent.cut([{:code, nil, [long]}])

      assert String.length(line) < 1_000
      assert whole?([{:code, nil, ["short"]}])
    end

    test "the lines of all parts count together" do
      parts = [{:code, nil, List.duplicate("a", 10)}, {:text, nil, List.duplicate("b", 10)}]
      assert {[{:code, _, ten}, {:text, _, six}], "4 more lines are hidden."} = Agent.cut(parts)
      assert {length(ten), length(six)} == {10, 6}
    end

    test "characters that hide or turn text are spelled out", %{conn: conn} do
      view = open(conn)
      publish(view, status: :running, questions: [code("a \u202E b\u200B")])
      html = view |> element("#agent-ask-q1") |> render()
      assert html =~ "⟨U+202E⟩"
      assert html =~ "⟨U+200B⟩"
    end

    test "every argument is there", %{conn: conn} do
      view = open(conn)
      input = %{"class" => "A", "selector" => "x", "if_absent" => "File delete", "why" => "so"}
      publish(view, status: :running, questions: [asks("remove_method", input, :code)])
      html = view |> element("#agent-ask-q1") |> render()
      assert html =~ "Runs if there is no such method"
      assert html =~ "delete"
      assert html =~ "why: so"
    end
  end
end
