# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.NextBrowserTest do
  @moduledoc """
  What only a browser can show about `/next` (ADR 0169): colour painted over the
  code, the text a copy gives, the way back, the box of the Workspace panel, and the
  keyboard in "Go to anything". It reads classes of the standard library, which every workspace has.
  Setup and gates are those of `BtAttachWeb.WorkspaceBrowserTest`.
  """
  use PhoenixTest.Playwright.Case, async: false

  alias BtAttach.Agent.Guide
  alias BtAttach.LastPage

  @moduletag :workspace
  @moduletag :playwright

  @method "/next/code/Collection/instance/collect%3A"

  # A window begins with what was run before in this workspace.
  setup do
    :ok = BtAttach.Workspace.connect()
    :ok = BtAttachWeb.Live.Next.Runs.forget(%{role: :owner})
  end

  test "code is coloured without touching its text, and copies as it is written", %{conn: conn} do
    conn
    |> visit(@method)
    |> assert_has("#open-method .bt-code .ln")
    |> evaluate(
      """
      new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(() => {
        const code = document.querySelector("#open-method .bt-code")
        const range = document.createRange()
        range.selectNodeContents(code)
        getSelection().removeAllRanges()
        getSelection().addRange(range)
        const clipboardData = new DataTransfer()
        code.dispatchEvent(
          new ClipboardEvent("copy", { clipboardData, bubbles: true, cancelable: true }),
        )
        const lines = [...code.querySelectorAll(".ln")].map((line) => line.textContent)
        const inCode = [...CSS.highlights.get("bt-keyword")].some((r) =>
          code.contains(r.startContainer),
        )
        resolve([inCode, clipboardData.getData("text/plain"), lines.join("\\n")])
      })))
      """,
      fn [painted, copied, shown] ->
        assert painted, "no keyword of the method was painted"
        assert copied == shown
        assert copied =~ "collect:"
      end
    )
  end

  test "a window that only connects again is not where one was last", %{conn: conn} do
    another = %{path: "/next/code/Array", title: "Array", class: "Array"}

    conn =
      conn
      |> visit("/next/code/Set")
      |> assert_has(".phx-connected h1", text: "Set")
      |> evaluate("new Promise((resolve) => liveSocket.disconnect(resolve))")

    LastPage.store(another)

    conn =
      conn
      |> evaluate("liveSocket.connect()")
      |> assert_has(".phx-connected h1", text: "Set")

    assert LastPage.load() == another

    conn |> visit("/next/code/Set") |> assert_has(".phx-connected h1", text: "Set")
    assert %{title: "Set"} = LastPage.load()
  end

  test "the project's name is a link only in the desktop app", %{conn: conn} do
    shown =
      "[...document.querySelectorAll('.bar .project')].filter((e) => e.checkVisibility()).map((e) => e.tagName)"

    conn
    |> visit("/next")
    |> assert_has(".phx-connected .tab.on", text: "Code")
    |> evaluate(shown, &assert(&1 == ["STRONG"]))
    # What the app's `workspace_window.js` does.
    |> evaluate("document.documentElement.dataset.app = ''", fn _ -> :ok end)
    |> click_link("Changes")
    |> assert_has(".tab.on", text: "Changes")
    |> evaluate(shown, &assert(&1 == ["A"]))
  end

  test "Back returns to the place on the page that was left", %{conn: conn} do
    conn
    |> visit(@method)
    |> assert_has(".phx-connected #open-method .bt-code .ln")
    |> evaluate("document.getElementById('page').scrollTo(0, 150)")
    # From script: a real click would first scroll the link into view.
    |> evaluate("document.querySelector(\".crumbs a[href$='/Object']\").click()")
    |> assert_has("h1", text: "Object", exact: true)
    |> evaluate("history.back()")
    |> assert_has("h1", text: "Collection")
    |> evaluate(
      "new Promise((resolve) => setTimeout(() => " <>
        "resolve(document.getElementById('page').scrollTop), 300))",
      fn top -> assert top == 150 end
    )
  end

  test "a line says the class and the method while the name of the class is out of view", %{
    conn: conn
  } do
    conn
    |> visit(@method)
    |> assert_has("[data-below] .phx-connected #where button", text: "Collection » collect:")
    |> click("#where button")
    |> refute_has("[data-below]")
    |> refute_has("#where button")
    |> evaluate("document.getElementById('page').scrollTop", &assert(&1 == 0))
  end

  # The page as the desktop app's `workspace_window.js` marks it.
  @in_app "document.documentElement.dataset.app = ''"
  # What the two arrows say, or false for one that is grey.
  @steps "[...document.querySelectorAll('#arrows button')].map((b) => !b.disabled && b.ariaLabel)"
  # Where the page and the list are scrolled to, once a step is done.
  @scrolled "new Promise((r) => setTimeout(() => r([document.getElementById('page').scrollTop, " <>
              "document.querySelector('.list').scrollTop]), 300))"

  defp scroll(conn, page, list),
    do:
      evaluate(
        conn,
        "document.getElementById('page').scrollTop = #{page};" <>
          "document.querySelector('.list').scrollTop = #{list}"
      )

  # The list is longer than the window then.
  defp many_classes(conn),
    do: conn |> type("#class-filter input", "a") |> assert_has(".list", text: "Matches")

  # On a phone the Workspace starts folded.
  defp open_work(conn) do
    conn
    |> evaluate("document.querySelector('.work.folded .fold')?.click()")
    |> assert_has(".work:not(.folded)")
  end

  # From script: a real click would first scroll the link into view.
  defp follow(conn, selector), do: evaluate(conn, "document.querySelector(`#{selector}`).click()")

  test "only the desktop app shows the arrows", %{conn: conn} do
    conn
    |> visit("/next")
    |> assert_has(".phx-connected .tab.on", text: "Code")
    |> refute_has("#arrows button")
    |> evaluate(@in_app)
    |> assert_has("#arrows button:disabled", count: 2)
    |> evaluate(@steps, &assert(&1 == [false, false]))
  end

  test "the arrows go through class, method and callers, and each is as it was", %{conn: conn} do
    conn
    |> visit("/next/code/Collection")
    |> assert_has(".phx-connected h1", text: "Collection")
    |> evaluate(@in_app)
    |> many_classes()
    |> scroll(120, 40)
    |> follow(".page a[href='#{@method}']")
    |> assert_has("#open-method .bt-code .ln")
    |> evaluate(@steps, &assert(&1 == ["Back to Collection", false]))
    |> scroll(150, 80)
    |> follow(".page a[href^='/next/uses/collect']")
    |> assert_has("h1", text: "collect:")
    |> scroll(60, 10)
    |> click("#arrows button:first-child")
    |> assert_has("#open-method .bt-code .ln")
    |> evaluate(@scrolled, &assert(&1 == [150, 80]))
    |> evaluate(@steps, &assert(&1 == ["Back to Collection", "Forward to collect:"]))
    |> click("#arrows button:first-child")
    |> refute_has("#open-method")
    |> evaluate(@scrolled, &assert(&1 == [120, 40]))
    |> evaluate(@steps, &assert(&1 == [false, "Forward to Collection » collect:"]))
    # The arrow turned grey under the pointer, and the keys are for the page.
    |> evaluate("document.activeElement.id", &assert(&1 == "page"))
    |> click("#arrows button:last-child")
    |> assert_has("#open-method .bt-code .ln")
    |> evaluate(@scrolled, &assert(&1 == [150, 80]))
  end

  test "the page is put back when it is there, whatever changes before", %{conn: conn} do
    conn
    |> visit("/next/code/Collection")
    |> assert_has(".phx-connected h1", text: "Collection")
    |> many_classes()
    |> scroll(120, 40)
    # A page that is too short to be scrolled.
    |> click(".tab[href='/next/tests']")
    |> assert_has(".tab.on", text: "Tests")
    |> evaluate("""
    liveSocket.enableLatencySim(400)
    history.back()
    setTimeout(() => document.querySelector(".page").append("something"), 100)
    """)
    |> assert_has("h1", text: "Collection")
    |> evaluate(@scrolled, &assert(&1 == [120, 40]))
    |> evaluate("liveSocket.disableLatencySim()")
  end

  test "two quick steps back keep the place of the page between them", %{conn: conn} do
    conn
    |> visit("/next/code/Collection")
    |> assert_has(".phx-connected h1", text: "Collection")
    |> evaluate(@in_app)
    |> many_classes()
    |> follow(".page a[href='#{@method}']")
    |> assert_has("#open-method .bt-code .ln")
    |> scroll(150, 80)
    |> follow(".page a[href^='/next/uses/collect']")
    |> assert_has("h1", text: "collect:")
    |> scroll(60, 10)
    # The second step comes before the page of the first.
    |> evaluate("""
    liveSocket.enableLatencySim(400)
    history.back()
    setTimeout(() => history.back(), 100)
    """)
    |> refute_has("#open-method")
    |> assert_has("h1", text: "Collection")
    |> evaluate("liveSocket.disableLatencySim()")
    |> evaluate(@steps, &assert(&1 == [false, "Forward to Collection » collect:"]))
    |> click("#arrows button:last-child")
    |> assert_has("#open-method .bt-code .ln")
    |> evaluate(@scrolled, &assert(&1 == [150, 80]))
  end

  test "an address that is shown already is no step", %{conn: conn} do
    # As the server does once an edited method is accepted.
    again = "liveSocket.main.onLivePatch({ to: location.pathname, kind: 'push' })"

    conn
    |> visit("/next/code/Collection")
    |> assert_has(".phx-connected h1", text: "Collection")
    |> evaluate(@in_app)
    |> follow(".page a[href='#{@method}']")
    |> assert_has("#open-method .bt-code .ln")
    |> evaluate(again)
    |> evaluate(@steps, &assert(&1 == ["Back to Collection", false]))
    |> click("#arrows button:first-child")
    |> refute_has("#open-method")
    |> evaluate(@steps, &assert(&1 == [false, "Forward to Collection » collect:"]))
    |> click("#arrows button:last-child")
    |> assert_has("#open-method .bt-code .ln")
    # Also with a page to go forward to, which keeps its own place and name.
    |> many_classes()
    |> follow(".page a[href^='/next/uses/collect']")
    |> assert_has("h1", text: "collect:")
    # This page is too short to be scrolled.
    |> scroll(0, 10)
    |> click("#arrows button:first-child")
    |> assert_has("#open-method .bt-code .ln")
    |> scroll(150, 80)
    |> evaluate(again)
    |> evaluate(@steps, &assert(&1 == ["Back to Collection", "Forward to collect:"]))
    |> click("#arrows button:last-child")
    |> assert_has("h1", text: "collect:")
    |> evaluate(@scrolled, &assert(&1 == [0, 10]))
    |> evaluate(@steps, &assert(&1 == ["Back to Collection » collect:", false]))
    |> click("#arrows button:first-child")
    |> assert_has("#open-method .bt-code .ln")
    |> evaluate(@scrolled, &assert(&1 == [150, 80]))
  end

  test "a new way, another tab and a page loaded again keep the arrows right", %{conn: conn} do
    conn
    |> visit("/next/code/Collection")
    |> assert_has(".phx-connected h1", text: "Collection")
    |> evaluate(@in_app)
    |> many_classes()
    |> scroll(0, 90)
    |> click_link("Changes")
    |> assert_has(".tab.on", text: "Changes")
    |> click(".tab[href='/next/tests']")
    |> assert_has(".tab.on", text: "Tests")
    |> evaluate("history.go(-2)")
    |> assert_has("h1", text: "Collection")
    # The list was gone meanwhile.
    |> evaluate(@scrolled, &assert(&1 == [0, 90]))
    |> evaluate(@steps, &assert(&1 == [false, "Forward to Changes"]))
    |> click_link("Inspector")
    |> assert_has(".tab.on", text: "Inspector")
    |> evaluate(@steps, &assert(&1 == ["Back to Collection", false]))
    |> evaluate("location.reload()")
    |> assert_has(".phx-connected .tab.on", text: "Inspector")
    |> evaluate(@in_app)
    |> evaluate(@steps, &assert(&1 == ["Back to Collection", false]))
    |> click("#arrows button:first-child")
    |> assert_has("h1", text: "Collection")
  end

  test "a page with a question in its address has its name, and goes back too", %{conn: conn} do
    conn
    |> visit("/next/changes?turn=1")
    |> assert_has(".phx-connected .tab.on", text: "Changes")
    |> evaluate(@in_app)
    |> click(".tab[href='/next/tests']")
    |> assert_has(".tab.on", text: "Tests")
    |> evaluate(@steps, &assert(&1 == ["Back to Changes", false]))
    |> press("#page", "Escape")
    |> assert_has(".body.shut")
    |> evaluate(@steps, &assert(&1 == ["Back to Tests", false]))
  end

  for {how, leave} <- [
        {"an arrow", "view.contentDOM.blur(); document.querySelector('#arrows button').click()"},
        {"a key or a swipe", "history.back()"},
        {"a link",
         "view.contentDOM.blur(); document.querySelector('.tab[href$=changes]').click()"}
      ] do
    @tag leave: leave
    test "what was typed last in a method is kept when #{how} leads away", %{
      conn: conn,
      leave: leave
    } do
      typed = "typed#{System.unique_integer([:positive])}"

      conn
      |> visit("/next/code/Collection")
      |> assert_has(".phx-connected h1", text: "Collection")
      |> evaluate(@in_app)
      |> follow(".page a[href='#{@method}']")
      |> assert_has("#open-method .bt-code .ln")
      |> click_button("#open-method button", "Edit")
      |> assert_has("form.edit .cm-content")
      # At once, before LiveView would have sent it. A click takes the focus first.
      |> evaluate("""
      const view = document.querySelector("form.edit .cm-wrap").cmView
      view.dispatch({ changes: { from: 0, insert: "#{typed} " } })
      #{leave}
      """)
      |> refute_has("form.edit")
      |> visit(@method)
      |> assert_has("#open-method", text: "You typed something here and did not accept it.")
      |> click_button("Go on editing")
      |> assert_has("form.edit .cm-content", text: typed)
      |> click_button("Cancel")
      |> refute_has("form.edit")
    end
  end

  test "an address that takes the place of another is no step", %{conn: conn} do
    # As the server does for an actor with a name.
    replace = """
    const { position } = history.state
    history.replaceState({ ...history.state, position: position + 1 }, "", "/next/changes")
    dispatchEvent(new CustomEvent("phx:navigate", { detail: { patch: true, pop: false } }))
    """

    conn
    |> visit("/next/code/Collection")
    |> assert_has(".phx-connected h1", text: "Collection")
    |> evaluate(@in_app)
    |> click_link("Changes")
    |> assert_has(".tab.on", text: "Changes")
    |> evaluate(replace)
    |> evaluate(@steps, &assert(&1 == ["Back to Collection", false]))
  end

  test "an actor that gets a name keeps the arrows right", %{conn: conn} do
    n = System.unique_integer([:positive])
    class = "NextArrows#{n}"
    by_pid = ".list a[href^='/next/objects/0.']"

    run = fn conn, code, shown ->
      conn
      |> type("#work-cm .cm-content", code)
      |> press("#work-cm .cm-content", "Enter")
      |> assert_has(".entry:last-child .value", text: shown)
    end

    # The page of an actor by its pid, from the Inspector.
    actor = fn conn ->
      conn
      |> run.("#{class} spawn one", "1")
      |> click(by_pid, class)
      |> assert_has("h1", text: "0.")
    end

    # From then on its page has another address, and that takes the place of the old one.
    named = fn conn, name ->
      run.(conn, "#{name} := (Node current actorsOf: #{class}) unwrap last", class)
    end

    conn
    |> visit("/next/objects")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> evaluate(@in_app)
    |> type("#work-cm .cm-content", "Actor subclass: #{class}")
    |> press("#work-cm .cm-content", "Shift+Enter")
    |> run.("  one => 1", class)
    |> actor.()
    # Named while another page is shown, which lies ahead then.
    |> click(".tab[href='/next/changes']")
    |> assert_has(".tab.on", text: "Changes")
    |> named.("arrow#{n}")
    |> click("#arrows button:first-child")
    |> assert_has("h1", text: "arrow#{n}")
    |> evaluate(@steps, &assert(&1 == ["Back to Inspector", "Forward to Changes"]))
    |> click("#arrows button:last-child")
    |> assert_has(".tab.on", text: "Changes")
    |> evaluate(@steps, &assert(&1 == ["Back to arrow#{n}", false]))
    # Two pages beside each other get the same address: the arrows go past them at once.
    |> click(".tab[href='/next/tests']")
    |> assert_has(".tab.on", text: "Tests")
    |> evaluate("""
    liveSocket.main.onLivePatch({ to: "/next/changes?turn=1", kind: "push" })
    liveSocket.main.onLivePatch({ to: "/next/tests", kind: "replace" })
    """)
    |> evaluate(@steps, &assert(&1 == ["Back to Changes", false]))
    |> evaluate("new Promise((r) => { onpopstate = () => setTimeout(r, 50); history.back() })")
    |> evaluate(@steps, &assert(&1 == ["Back to Changes", false]))
    |> evaluate("new Promise((r) => { onpopstate = () => setTimeout(r, 50); history.forward() })")
    |> click("#arrows button:first-child")
    |> assert_has(".tab.on", text: "Changes")
    |> evaluate(@steps, &assert(&1 == ["Back to arrow#{n}", "Forward to Tests"]))
    # LiveView doesn't count a step between the two. A page that is opened then has its own number.
    |> evaluate("new Promise((r) => { onpopstate = () => setTimeout(r, 50); history.forward() })")
    |> assert_has(".tab.on", text: "Tests")
    |> evaluate("new Promise((r) => { onpopstate = () => setTimeout(r, 50); history.forward() })")
    |> click(".tab[href='/next/objects']")
    |> assert_has(".tab.on", text: "Inspector")
    |> evaluate("new Promise((r) => { onpopstate = () => setTimeout(r, 50); history.back() })")
    |> assert_has(".tab.on", text: "Tests")
    |> click("#arrows button:last-child")
    |> assert_has(".tab.on", text: "Inspector")
    |> evaluate(@steps, &assert(&1 == ["Back to Tests", false]))
  end

  test "the box colours, explains and checks what is written", %{conn: conn} do
    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> evaluate(set_text("Integer"))
    |> hover("Integer")
    |> assert_has(".cm-hover-doc", text: "Integer")
    # A later part of a message that goes over two lines means the whole message.
    |> evaluate(set_text("5 between: 1\n  and: 10"))
    |> assert_has("#work-cm .tok-number", text: "10")
    |> hover("and:")
    |> assert_has(".cm-hover-doc", text: "between:and:")
    |> evaluate(set_text("x := :="))
    |> assert_has("#work-cm .cm-lintRange-error")
    |> evaluate(set_text("x := 42"))
    |> refute_has("#work-cm .cm-lintRange-error")
  end

  # Move the mouse over the first `text` in the box.
  defp hover(conn, text) do
    evaluate(conn, """
    (() => {
      const view = document.querySelector("#work-cm").cmView
      const at = view.coordsAtPos(view.state.doc.toString().indexOf(#{Jason.encode!(text)}) + 1)
      const place = { clientX: at.left + 1, clientY: (at.top + at.bottom) / 2, bubbles: true }
      const under = document.elementFromPoint(place.clientX, place.clientY)
      under.dispatchEvent(new MouseEvent("mousemove", place))
    })()
    """)
  end

  @not_connected "Not connected to the IDE. What you type is kept."

  # BT-7504. `gone` is how the connection goes, and `back` how it comes again.
  for {how, gone, back} <- [
        {"the IDE has stopped", :stop_ide, :start_ide},
        {"the connection is cut", "liveSocket.getSocket().conn.close()", nil}
      ] do
    @tag gone: gone, back: back
    test "while #{how} the page says so and keeps what is typed", %{conn: conn} = context do
      first = "first#{System.unique_integer([:positive])}"
      then = "then#{System.unique_integer([:positive])}"

      put = fn text ->
        """
        document.querySelector("form.edit .cm-wrap").cmView
          .dispatch({ changes: { from: 0, insert: "// #{text} " } })
        """
      end

      typed = "sessionStorage.getItem('page:typed')"

      as_it_was = """
      (() => {
        window.cm = document.querySelector("form.edit .cm-wrap").cmView
        const now = window.cm.state.doc
        const { base } = JSON.parse(document.querySelector("form.edit").dataset.draft)
        window.cm.dispatch({ changes: { from: 0, to: now.length, insert: base } })
        window.back = { from: 0, to: base.length, insert: now.toString() }
      })()
      """

      on_exit(fn -> start_ide() end)

      conn =
        conn
        |> visit(@method)
        |> assert_has(".phx-connected #open-method .bt-code .ln")
        |> refute_has("#not-connected", text: @not_connected)
        |> click_button("#open-method button", "Edit")
        |> assert_has("form.edit .cm-content")
        |> evaluate(put.(first))
        # So that a connection that is cut stays so until the page has said it.
        |> evaluate(
          "window.reconnects = liveSocket.getSocket().reconnectTimer.timerCalc;" <>
            "liveSocket.getSocket().reconnectTimer.timerCalc = () => 6000"
        )

      conn = if context.gone == :stop_ide, do: stop_ide(conn), else: evaluate(conn, context.gone)

      conn =
        conn
        |> assert_has("#not-connected", text: @not_connected, timeout: 6000)
        |> evaluate(put.(then))
        |> click_button("form.edit button", "Accept")
        |> assert_has("form.edit .cm-content", text: then)
        |> evaluate(
          "getComputedStyle(document.querySelector('form.edit button[type=submit]')).cursor",
          &assert(&1 == "not-allowed")
        )
        # Kept in the browser tab, but not once the text is as it was.
        |> evaluate(typed, &assert(&1 =~ then))
        |> evaluate(as_it_was)
        |> evaluate(typed, &assert(&1 == ""))
        |> evaluate("window.cm.dispatch({ changes: window.back })")
        |> evaluate(typed, &assert(&1 =~ then))

      if context.back, do: start_ide()

      conn
      |> assert_has(".phx-connected #open-method button", text: "Go on editing", timeout: 20_000)
      |> refute_has("#not-connected", text: @not_connected)
      |> click_button("Go on editing")
      |> assert_has("form.edit .cm-content", text: first)
      |> assert_has("form.edit .cm-content", text: then)
      |> evaluate(typed, &assert(&1 == ""))
      |> click_button("Cancel")
      |> refute_has("form.edit")
    end
  end

  test "what was typed without a connection is not given to somebody else", %{conn: conn} do
    # Not @method, where another test may have left a draft.
    method = "/next/code/Collection/instance/reject%3A"
    draft = %{class: "Collection", side: "instance", selector: "reject:", base: "a"}
    kept = %{drafts: %{a: Map.merge(draft, %{version: nil, text: "theirs"})}}

    conn
    |> visit(method)
    |> assert_has(".phx-connected #open-method button", text: "Edit")
    |> evaluate("""
    sessionStorage.setItem("work:owner", "somebody else")
    sessionStorage.setItem("page:typed", #{Jason.encode!(Jason.encode!(kept))})
    """)
    |> visit(method)
    |> assert_has(".phx-connected #open-method button", text: "Edit")
    |> refute_has("button", text: "Go on editing")
    |> evaluate("sessionStorage.getItem('page:typed')", &assert(&1 == nil))
  end

  test "the message of a commit is kept until its field is there", %{conn: conn} do
    kept = Jason.encode!(%{drafts: %{}, commit: "Count by two"})
    typed = "sessionStorage.getItem('page:typed')"

    conn
    |> visit(@method)
    |> assert_has(".phx-connected #open-method button", text: "Edit")
    |> evaluate("sessionStorage.setItem('page:typed', #{Jason.encode!(kept)})")
    |> visit(@method)
    |> assert_has(".phx-connected #open-method button", text: "Edit")
    |> evaluate(typed, &assert(&1 =~ "Count by two"))
    # As the Changes page gets it once the project has told what changed.
    |> evaluate("""
    document.getElementById("page").insertAdjacentHTML("beforeend", '<input id="commit-in">')
    """)
    |> evaluate(
      """
      new Promise((done) => {
        const look = () => {
          const { value } = document.getElementById("commit-in")
          if (value) done(value)
          else setTimeout(look, 20)
        }
        look()
      })
      """,
      &assert(&1 == "Count by two")
    )
    |> evaluate(typed, &assert(&1 == ""))
  end

  defp stop_ide(conn) do
    :ok = Supervisor.terminate_child(BtAttach.Supervisor, BtAttachWeb.Endpoint)
    conn
  end

  defp start_ide do
    case Supervisor.restart_child(BtAttach.Supervisor, BtAttachWeb.Endpoint) do
      {:ok, _pid} -> :ok
      {:error, :running} -> :ok
    end
  end

  test "a class says what it conforms to, also after an edit elsewhere", %{conn: conn} do
    class = "ConformProbe#{System.unique_integer([:positive])}"
    session = BtAttach.Workspace.start_session(class)
    run = &({:ok, _, _, _} = BtAttach.Workspace.eval(session, &1))
    run.("Object subclass: #{class}")

    on_exit(fn ->
      BtAttach.Workspace.eval(session, "#{class} removeFromSystem")
      BtAttach.Workspace.close_session(session)
    end)

    conn =
      conn
      |> visit("/next/code/" <> class)
      |> assert_has(".phx-connected h1", text: class)
      |> refute_has("#conforms-to")

    run.(~s(#{class} compile: #asJson source: "asJson => 1"))
    conn = assert_has(conn, "#conforms-to a", text: "JsonRepresentable", timeout: 10_000)

    run.("#{class} removeSelector: #asJson")

    conn
    |> refute_has("#conforms-to", timeout: 10_000)
    |> visit("/next/code/String")
    |> assert_has("#conforms-to", text: "Comparable (declared)")
    |> type("#class-filter input", "JsonRepr")
    |> assert_has(".item .note", text: "Protocol")
  end

  test "a method is checked as a method, and accepted with the keyboard", %{conn: conn} do
    write = fn source ->
      """
      (() => {
        const view = document.querySelector("form.edit .cm-wrap").cmView
        const changes = { from: 0, to: view.state.doc.length, insert: #{Jason.encode!(source)} }
        view.dispatch({ changes })
      })()
      """
    end

    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> evaluate(set_text("Value subclass: AcceptProbe\n  answer => 41"))
    |> press("#work-cm .cm-content", "Control+Enter")
    |> assert_has(".entry .value", text: "AcceptProbe")
    |> visit("/next/code/AcceptProbe/instance/answer")
    |> assert_has(".phx-connected #open-method button", text: "Edit")
    |> click("#open-method button", "Edit")
    |> assert_has("form.edit .cm-content", text: "answer => 41")
    |> evaluate(write.("answer => x :="))
    |> assert_has("form.edit .cm-lintRange-error")
    # As a text of its own, `=>` would be the mistake.
    |> evaluate(write.("answer => 6 * 7"))
    |> refute_has("form.edit .cm-lintRange-error")
    |> press("form.edit .cm-content", "ControlOrMeta+s")
    |> refute_has("form.edit")
    |> assert_has("#open-method .bt-code", text: "answer => 6 * 7")
    |> evaluate(set_text("AcceptProbe new answer"))
    |> press("#work-cm .cm-content", "Control+Enter")
    |> assert_has(".entry:last-child .value", text: "42")
  end

  test "a filter that hides the open editor does not lose what was typed", %{conn: conn} do
    conn
    |> visit(@method)
    |> assert_has(".phx-connected #open-method button", text: "Edit")
    |> click("#open-method button", "Edit")
    |> type("#open-method .cm-content", "// typed ")
    |> assert_has("#open-method .cm-content", text: "// typed")
    |> type("#method-filter input", "zzz")
    |> refute_has("#open-method .cm-content")
    |> evaluate("""
    const filter = document.querySelector("#method-filter input")
    filter.value = ""
    filter.dispatchEvent(new Event("input", { bubbles: true }))
    """)
    |> assert_has("#open-method .cm-content", text: "// typed")
  end

  test "a window opened later lists what was run, as text, and does not run it", %{conn: conn} do
    conn
    |> visit(@method)
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> type("#work-cm .cm-content", "kept := 6 * 7")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry:nth-child(1) .value a", text: "42")
    # What tells the front that it is the same tab.
    |> evaluate("sessionStorage.clear()")
    |> visit(@method)
    |> assert_has(".phx-connected .entry:nth-child(1) .value", text: "42 · kept is gone")
    |> refute_has(".entry .value a")
    |> refute_has(".entry:nth-child(2)")
  end

  test "what is written in the Workspace runs, and unsent text outlives a reload", %{conn: conn} do
    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> type("#work-cm .cm-content", "a := 20")
    |> press("#work-cm .cm-content", "Shift+Enter")
    |> type("#work-cm .cm-content", "a + 1")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry:nth-child(1) .value", text: "20")
    |> assert_has(".entry:nth-child(2) .value", text: "21")
    |> refute_has("#work-cm .cm-content", text: "a + 1")
    |> type("#work-cm .cm-content", "a + 2")
    |> visit("/next")
    |> assert_has(".phx-connected .entry:nth-child(2) .value", text: "21")
    |> assert_has("#work-cm .cm-content", text: "a + 2")
    # The arrows bring back what ran, as it was typed, and then the unsent text.
    |> press("#work-cm .cm-content", "ArrowUp")
    |> assert_has("#work-cm .cm-line:nth-child(1)", text: "a := 20")
    |> assert_has("#work-cm .cm-line:nth-child(2)", text: "a + 1")
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-line:nth-child(2)", text: "a + 1")
    |> press("#work-cm .cm-content", "ArrowDown")
    |> assert_has("#work-cm .cm-content", text: "a + 2")
    # Nobody else who signs in in this tab finds any of it.
    |> evaluate("sessionStorage.setItem('work:owner', 'someone else')")
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-placeholder")
    |> press("#work-cm .cm-content", "ArrowUp")
    |> assert_has("#work-cm .cm-placeholder")
    # The page of an object completes the messages of that object.
    |> visit("/next/objects/a")
    |> assert_has(".phx-connected .send .cm-content")
    |> type(".send .cm-content", "factoria")
    |> assert_has(".send .cm-tooltip-autocomplete", text: "factorial")
    # A message picked from its list is written into the box, ready for its argument.
    |> click(".messages .sel", "bitOr:")
    |> type(".send .cm-content", "1")
    |> assert_has(".send .cm-line", text: "bitOr: 1")
    |> press(".send .cm-content", "Enter")
    |> click("#new-value button", "Keep as a")
    |> assert_has(".printed", text: "21")
  end

  test "Enter goes on where the text is not finished, as in the terminal", %{conn: conn} do
    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> type("#work-cm .cm-content", "#[1, 2]")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry:nth-child(1) .value", text: "#[1, 2]")
    # The browser has the cursor on the new line as soon as there is one, so that no key
    # goes to the old one.
    |> evaluate("""
    window.addEventListener("phx:work_newline", () => {
      const at = getSelection().anchorNode
      const last = document.querySelector("#work-cm .cm-line:last-child")
      document.body.dataset.cursor = last.contains(at) && document.hasFocus()
    })
    """)
    # Three lines, the second further in, and the third as far as the second.
    |> type("#work-cm .cm-content", "#(4,")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has("#work-cm .cm-line", count: 2)
    |> evaluate("document.body.dataset.cursor", &assert(&1 == "true"))
    |> type("#work-cm .cm-content", "  5,")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has("#work-cm .cm-line", count: 3)
    |> type("#work-cm .cm-content", "6)")
    |> evaluate(
      "document.querySelector('#work-cm').cmView.state.doc.toString()",
      fn text -> assert text == "#(4,\n  5,\n  6)" end
    )
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry:nth-child(2) .value", text: "#(4, 5, 6)")
    # The new line is where Enter was pressed, not at the end.
    |> type("#work-cm .cm-content", "[ :n | n")
    |> press("#work-cm .cm-content", "Home")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has("#work-cm .cm-line:nth-child(2)", text: "[ :n | n")
    # A selected text is replaced, and what is typed next goes below.
    |> evaluate(set_text("#(1, xx"))
    |> evaluate("""
    document.querySelector("#work-cm").cmView.dispatch({ selection: { anchor: 5, head: 7 } })
    """)
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has("#work-cm .cm-line", count: 2)
    |> type("#work-cm .cm-content", "2)")
    |> evaluate(
      "document.querySelector('#work-cm').cmView.state.doc.toString()",
      fn text -> assert text == "#(1, \n2)" end
    )
    # A definition ends with a blank line, and Ctrl-Enter runs whatever is there.
    |> evaluate(set_text("Object subclass: EnterProbe"))
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has("#work-cm .cm-line", count: 2)
    |> evaluate(set_text("3 +"))
    |> press("#work-cm .cm-content", "Control+Enter")
    |> assert_has(".entry:nth-child(3) .bad")
  end

  defp set_text(text) do
    """
    (() => {
      const view = document.querySelector("#work-cm").cmView
      const changes = { from: 0, to: view.state.doc.length, insert: #{Jason.encode!(text)} }
      view.dispatch({ changes, selection: { anchor: #{String.length(text)} } })
    })()
    """
  end

  test "an example goes below what is written, and the folded panel stays so", %{conn: conn} do
    conn
    |> visit("/next/code/Collection/instance/inject%3Ainto%3A")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> type("#work-cm .cm-content", "mine := 1")
    |> click(".work .fold", "Workspace")
    |> assert_has(".work.folded")
    # The page is loaded again, and never drawn with an open panel's column.
    |> visit("/next/code/Collection/instance/inject%3Ainto%3A")
    |> evaluate(
      "[document.documentElement.dataset.work, " <>
        "getComputedStyle(document.querySelector('.body')).getPropertyValue('--work')]",
      fn found -> assert found == ["folded", "44px"] end
    )
    |> assert_has(".phx-connected .work.folded")
    |> press("#open-method .try >> nth=0", "Enter")
    |> refute_has(".work.folded")
    |> assert_has("#work-cm .cm-line:nth-child(1)", text: "mine := 1", exact: true)
    |> assert_has("#work-cm .cm-line:nth-child(2)", text: "inject:")
    |> refute_has(".entry")
    |> evaluate(
      "[document.activeElement.className.includes('cm-content'), localStorage['bt.next.work']]",
      fn found -> assert found == [true, "open"] end
    )
  end

  test "the panel keeps its place when another view is opened", %{conn: conn} do
    top = "document.getElementById('work-log').scrollTop"

    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> type("#work-cm .cm-content", "7 * 6")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry .value", text: "42")
    |> evaluate("""
    const tall = document.createElement("style")
    tall.textContent = ".entry { min-height: 3000px; }"
    document.head.append(tall)
    document.getElementById("work-log").scrollTop = 300
    """)
    |> click(".tabs a", "Changes")
    |> assert_has(".body.changes")
    |> evaluate(top, fn top -> assert top == 300 end)
    |> click(".tabs a", "Code")
    |> assert_has(".body.code .list")
    |> evaluate(top, fn top -> assert top == 300 end)
    |> click(".tabs a", "Inspector")
    |> assert_has(".body.objects .list")
    |> evaluate(top, fn top -> assert top == 300 end)
  end

  test "Enter takes the chosen completion, and runs once the name is complete", %{conn: conn} do
    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> type("#work-cm .cm-content", "Collectio")
    |> assert_has(".cm-tooltip-autocomplete [aria-selected]", text: "Collection")
    # The list ignores keys in its first 75 ms, as nobody has seen it yet.
    |> evaluate("new Promise((done) => setTimeout(done, 150))")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has("#work-cm .cm-content", text: "Collection")
    |> refute_has(".entry")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry .value", text: "Collection")
  end

  test "a colon offers the commands, and one of them runs", %{conn: conn} do
    conn
    |> visit("/next")
    |> assert_has("body .phx-connected")
    |> type("#work-cm .cm-content", "answer := 42")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry .value", text: "42")
    |> type("#work-cm .cm-content", ":")
    |> assert_has(".cm-tooltip-autocomplete li", text: ":test")
    |> assert_has(".cm-tooltip-autocomplete li", text: "List the names you gave")
    |> evaluate(
      """
      new Promise((done) => {
        const look = () => {
          const list = document.querySelector(".cm-tooltip-autocomplete").getBoundingClientRect()
          // The editor adds it far above the page, and puts it in its place after that.
          if (list.bottom < 0) return requestAnimationFrame(look)
          const panel = document.querySelector(".work").getBoundingClientRect()
          done(list.left >= panel.left && list.right <= panel.right)
        }
        look()
      })
      """,
      &assert(&1, "the offer is wider than the panel")
    )
    |> type("#work-cm .cm-content", "bi")
    |> assert_has(".cm-tooltip-autocomplete li[aria-selected]", text: ":bindings")
    # The first Enter takes it, once the list has been there for 75 ms. The second runs.
    |> evaluate("new Promise((done) => setTimeout(done, 150))")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has("#work-cm .cm-line", text: ":bindings", exact: true)
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry:last-child .pairs dt a", text: "answer")
    |> assert_has(".entry:last-child .pairs dd", text: "42")
    |> type("#work-cm .cm-content", ~s(Package named: "std))
    |> assert_has(".cm-tooltip-autocomplete li", text: "stdlib")
  end

  test "help is documentation, and a String keeps its lines but is copied as it is written", %{
    conn: conn
  } do
    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> type("#work-cm .cm-content", ":help Package classes:")
    |> press("#work-cm .cm-content", "Control+Enter")
    |> assert_has(".entry:nth-child(1) .doc h4", text: "Package >> classes:")
    |> assert_has(".entry:nth-child(1) .doc pre", text: "-> List(Symbol)")
    |> assert_has(".entry:nth-child(1) .doc h4", text: "Examples")
    |> refute_has(".cm-lintRange-error")
    |> type("#work-cm .cm-content", ~S("say ""a""\nb"))
    |> press("#work-cm .cm-content", "Control+Enter")
    |> evaluate(
      """
      new Promise((resolve) => {
        const look = () => {
          const text = document.querySelector(".string-lines")
          if (!text) return setTimeout(look, 50)
          const copy = (from, to) => {
            const range = document.createRange()
            range.setStart(from, 0)
            range.setEnd(to, to.childNodes.length)
            getSelection().removeAllRanges()
            getSelection().addRange(range)
            const clipboardData = new DataTransfer()
            text.dispatchEvent(
              new ClipboardEvent("copy", { clipboardData, bubbles: true, cancelable: true }),
            )
            return clipboardData.getData("text/plain")
          }
          const entry = text.closest(".entry")
          resolve([
            text.textContent,
            copy(text, text),
            // With the arrow, as a triple click has it, and with the code: the browser's.
            copy(text.closest("p"), text.closest(".folding")),
            copy(entry, entry),
          ])
        }
        look()
      })
      """,
      fn found ->
        written = ~S("say ""a""\nb")
        assert found == [~s("say ""a""\nb"), written, written, ""]
      end
    )
  end

  test "the arrow keys walk the results of Go to anything", %{conn: conn} do
    conn
    |> visit("/next")
    |> assert_has(".phx-connected #find-open")
    |> click("#find-open", "Go to anything")
    |> type("#find-in", "coll")
    # Each key searched, and new results mark their first one: wait for the last.
    |> assert_has(".hit.on", text: "Collection")
    |> assert_has(".hit", text: "collect:")
    |> press("#find-in", "ArrowDown")
    |> evaluate(
      "[...document.querySelectorAll('.hit')].findIndex((hit) => hit.classList.contains('on'))",
      fn at -> assert at == 1 end
    )
    |> press("#find-in", "ArrowUp")
    |> press("#find-in", "Enter")
    |> assert_has("h1", text: "Collection")
    # The box is gone, and the keys are for the page.
    |> refute_has("#find")
    |> evaluate("document.activeElement.id", &assert(&1 == "page"))
  end

  test "Edit puts the cursor into the method", %{conn: conn} do
    conn
    |> visit(@method)
    |> assert_has(".phx-connected #open-method button", text: "Edit")
    |> click("#open-method button", "Edit")
    |> assert_has("#open-method .cm-focused")
    |> click("#open-method button", "Cancel")
    |> refute_has("#open-method .cm-content")
    |> evaluate("document.activeElement.id", &assert(&1 == "page"))
  end

  test "the cross that closes the page lies on nothing", %{conn: conn} do
    box = &"document.querySelector('#{&1}').getBoundingClientRect()"

    conn
    |> visit("/next/tests")
    |> assert_has(".phx-connected .title .end")
    |> evaluate(
      "#{box.(".title .end")}.right <= #{box.(".shutter .icon")}.left",
      &assert(&1 == true)
    )
  end

  for width <- [320, 390, 447] do
    @tag browser_context_opts: [viewport: %{width: width, height: 800}]
    @tag width: width
    test "on a phone of #{width} pixels the bar has two lines, whatever is in it",
         %{conn: conn, width: width} do
      conn
      |> visit("/next/tests")
      |> assert_has(".phx-connected .tab.on", text: "Tests")
      |> evaluate(
        """
        (() => {
          document.querySelector(".project").textContent = "a_project_with_quite_a_long_name"
          document.querySelectorAll(".tab .count").forEach((e) => e.remove())
          for (const tab of [...document.querySelectorAll(".tab")].slice(-2))
            tab.insertAdjacentHTML("beforeend", '<span class="count">23</span>')
          // As for someone who may only look.
          document.querySelector(".phone")
            .insertAdjacentHTML(
              "afterend",
              '<span class="mute small">Look only</span><form><button class="link">Log out</button></form>'
            )
          const bar = document.querySelector(".bar")
          const seen = [...bar.querySelectorAll(".project, .tab, .btn")].filter((e) => e.checkVisibility())
          const lines = seen.map((e) => e.getBoundingClientRect()).map((r) => r.top + r.height / 2)
          const apart = lines.sort((a, b) => a - b).filter((y, i) => i === 0 || y - lines[i - 1] > 9)
          return [apart.length, bar.scrollWidth <= bar.clientWidth, window.innerWidth]
        })()
        """,
        &assert(&1 == [2, true, width])
      )
    end
  end

  @tag browser_context_opts: [viewport: %{width: 320, height: 800}]
  test "the open tab stays in view when the numbers on the tabs grow", %{conn: conn} do
    seen = """
    new Promise((done) => setTimeout(() => {
      const [tabs, tab] = [".tabs", ".tab.on"].map((e) => document.querySelector(e).getBoundingClientRect())
      done(tab.left >= tabs.left - 1 && tab.right <= tabs.right + 1)
    }, 300))
    """

    conn
    |> visit("/next/tests")
    |> assert_has(".phx-connected .tab.on", text: "Tests")
    |> evaluate(seen, &assert/1)
    |> evaluate("""
      document.querySelector(".tab")
        .insertAdjacentHTML("beforeend", '<span class="count">123456789</span>')
    """)
    |> evaluate(seen, &assert/1)
  end

  # Texts for screen readers are placed, and once made the window longer from far down in a
  # pane (BT-7458). One is put there here, as no workspace has a long list on each screen.
  for {where, width} <- [{"beside each other", 1280}, {"on a phone", 390}] do
    @tag browser_context_opts: [viewport: %{width: width, height: 800}]
    test "only the panes scroll and never the window, #{where}", %{conn: conn} do
      scrolled = """
      (() => {
        const filled = (selector) => {
          const pane = document.querySelector(selector)
          if (!pane?.checkVisibility()) return []
          const long = document.createElement("div")
          long.style.cssText = "flex: none; height: 3000px"
          const hidden = document.createElement("span")
          hidden.className = "sr"
          hidden.textContent = "Hidden"
          pane.append(long, hidden)
          pane.scrollTop = 0
          const start = hidden.getBoundingClientRect().top
          pane.scrollTop = pane.scrollHeight
          window.scrollTo(0, 5000)
          const moved = Math.round(start - hidden.getBoundingClientRect().top)
          return [[selector, moved > 1000 && moved === Math.round(pane.scrollTop), window.scrollY]]
        }
        const body = document.querySelector(".body")
        const seen = [".page", ".work-log"].flatMap(filled)
        // In a narrow window the list has the place of the page.
        body.classList.add("list-open")
        seen.push(...filled(".list"))
        // Outside of every pane, where the next one may be forgotten.
        const lost = document.createElement("span")
        lost.className = "sr"
        lost.style.top = "4000px"
        body.append(lost)
        window.scrollTo(0, 5000)
        const loose = [...document.querySelectorAll("#next *")].filter((e) => {
          const { overflowY, position } = getComputedStyle(e)
          return /auto|scroll/.test(overflowY) && position === "static" && e.tagName !== "TEXTAREA"
        })
        return { seen, window: window.scrollY, loose: loose.map((e) => e.className) }
      })()
      """

      screens = [
        {"/next/code/Collection", [".page", ".work-log", ".list"]},
        {"/next/objects", [".page", ".work-log", ".list"]},
        {"/next/changes", [".page", ".work-log"]},
        {"/next/package/stdlib", [".page", ".work-log", ".list"]},
        {"/next/tests", [".page", ".work-log", ".list"]}
      ]

      for {path, panes} <- screens, reduce: conn do
        conn ->
          conn
          |> visit(path)
          |> assert_has(".phx-connected .work")
          |> open_work()
          |> evaluate(scrolled, fn found ->
            assert %{"seen" => seen, "window" => 0, "loose" => []} = found, path
            assert seen == Enum.map(panes, &[&1, true, 0]), path
          end)
      end
    end
  end

  @tag browser_context_opts: [viewport: %{width: 390, height: 800}]
  test "on a phone the Workspace takes little room until something is in it", %{conn: conn} do
    high = "document.querySelector('.work').getBoundingClientRect().height"

    conn
    |> visit("/next/code/Collection")
    |> assert_has(".phx-connected .work.folded")
    |> evaluate(high, &assert(&1 < 50))
    |> open_work()
    |> evaluate(high, &assert(&1 < 250))
    |> type("#work-cm .cm-content", "3 + 4")
    |> press("#work-cm .cm-content", "Control+Enter")
    |> assert_has(".entry .value", text: "7")
    |> evaluate(high, &assert(&1 > 300))
    # Open while one goes on, and folded again in a page that is loaded.
    |> follow(".tab[href='/next/changes']")
    |> assert_has(".tab.on", text: "Changes")
    |> assert_has(".work:not(.folded)")
    |> visit("/next/changes")
    |> assert_has(".phx-connected .work.folded")
  end

  test "a test class runs by keyboard, and a double click does not stop it", %{conn: conn} do
    # `TestCase` itself is not run, so the test makes a class of its own.
    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> type("#work-cm .cm-content", "TestCase subclass: NextKeysTest")
    |> press("#work-cm .cm-content", "Shift+Enter")
    |> type("#work-cm .cm-content", "  testSlow => Timer sleep: 300")
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry .value")
    |> visit("/next/code/NextKeysTest")
    |> assert_has(".phx-connected #run-class")
    |> press("#run-class", "Enter")
    |> assert_has("#run-class[aria-label='Stop the tests']")
    |> assert_has(".title .good", text: "1 test passed.")
    # The one button changed twice, and still has the focus.
    |> evaluate("document.activeElement.id", fn id -> assert id == "run-class" end)
    |> evaluate("""
    const run = document.getElementById("run-class")
    run.click()
    setTimeout(() => run.click(), 100)
    """)
    |> assert_has("#run-class[aria-label='Stop the tests']")
    |> assert_has(".title .good", text: "1 test passed.")
    |> refute_has(".trouble")
  end

  test "the page closes with Escape, and Back brings it back where it was", %{conn: conn} do
    focus = "document.activeElement.className"

    conn
    |> visit("/next/code/Collection")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> evaluate("document.getElementById('page').scrollTop = 200")
    # In a box Escape is the box's.
    |> press("#work-cm .cm-content", "Escape")
    |> press("#class-filter", "Escape")
    |> assert_has(".body:not(.shut)")
    |> press("#page", "Escape")
    |> assert_has(".body.shut")
    |> evaluate(focus, &assert(&1 =~ "cm-content"))
    |> evaluate(
      "getComputedStyle(document.getElementById('page')).display",
      &assert(&1 == "none")
    )
    |> evaluate("history.back()")
    |> assert_has(".body:not(.shut)")
    |> evaluate(
      "new Promise((r) => setTimeout(() => r(document.getElementById('page').scrollTop), 300))",
      &assert(&1 == 200)
    )
  end

  for {where, width} <- [{"beside the page", 1280}, {"on a phone", 390}] do
    @tag browser_context_opts: [viewport: %{width: width, height: 800}]
    @tag width: width
    test "the name of a crashed actor stays whole #{where}, and the reason is cut", %{
      conn: conn,
      width: width
    } do
      long = "NextFuse" <> String.duplicate("Long", 20)
      # Its name shows if a class in this workspace declares a secret, and else the text.
      error = "NextBlown" <> String.duplicate("Blown", 20)

      # Each as `[name whole, reason whole, its lines]`, and whether the row is as wide as the list.
      rows = """
      [...document.querySelectorAll("#ended-list .item")].slice(0, 2).map((row) => {
        const [name, why] = row.children
        return [name.scrollWidth <= name.clientWidth, why.scrollWidth <= why.clientWidth,
          row.scrollWidth <= row.clientWidth && row.clientHeight < 50, name.textContent]
      })
      """

      told = """
      (() => {
        const told = document.querySelector("#look .slot:nth-of-type(2) .told")
        const text = document.createRange()
        text.selectNodeContents(told)
        const box = told.getBoundingClientRect()
        const first = [...text.getClientRects()].find((line) => line.width > 20)
        return first.top >= box.top - 1 && first.bottom <= box.bottom + 1
      })()
      """

      seen = fn [long_one, short_one] ->
        assert [false, false, true, ^long] = long_one
        assert [true, false, true, "NextFuse"] = short_one
      end

      crash = fn conn, class ->
        conn
        |> type("#work-cm .cm-content", "Actor subclass: #{class}")
        |> press("#work-cm .cm-content", "Shift+Enter")
        |> type("#work-cm .cm-content", ~s|  blow => #{error} signal: "#{error}"|)
        |> press("#work-cm .cm-content", "Enter")
        |> assert_has(".entry .value", text: class)
        |> type("#work-cm .cm-content", "#{class} spawn blow!")
        |> press("#work-cm .cm-content", "Enter")
        |> assert_has(".crashed", text: class)
      end

      conn
      |> visit("/next/objects")
      |> assert_has(".phx-connected .work")
      |> open_work()
      |> type("#work-cm .cm-content", "Error subclass: #{error}")
      |> press("#work-cm .cm-content", "Shift+Enter")
      |> type("#work-cm .cm-content", "  volts => 230")
      |> press("#work-cm .cm-content", "Enter")
      |> assert_has(".entry .value", text: error)
      |> crash.("NextFuse")
      |> crash.(long)
      |> then(&if width < 700, do: click(&1, ".bar .phone", "List"), else: &1)
      |> assert_has("#ended-list .item:nth-of-type(2)", text: "NextFuse")
      |> evaluate(rows, seen)
      # The overview says why, in the lines that can be seen.
      |> then(&if width < 700, do: click(&1, ".bar .phone", "Close list"), else: &1)
      |> assert_has(".body:not(.list-open) #look .slot:nth-of-type(2) .told")
      |> evaluate(told, &assert(&1))
    end
  end

  @tag browser_context_opts: [viewport: %{width: 390, height: 800}]
  test "in a narrow window the list has the whole width, and what one opens shows", %{conn: conn} do
    wide = "document.querySelector('.list').getBoundingClientRect().width"

    conn
    |> visit("/next/code/Collection?page=closed")
    |> assert_has(".phx-connected .body.shut")
    |> click(".bar .phone", "Classes")
    |> assert_has(".list-open .list .item")
    |> evaluate(wide, &assert(&1 == 390))
    # The class whose page was closed. It is under Recent, and once its group opens there, too.
    |> click("#next .list h2.head + .item[href='/next/code/Collection']", "Collection")
    |> assert_has(".body:not(.shut) #page h1", text: "Collection")
  end

  test "the line beside the panel moves, is remembered, and keeps the end in view", %{conn: conn} do
    width = "Math.round(document.querySelector('.work').getBoundingClientRect().width)"

    at_end = """
    new Promise((resolve) => setTimeout(() => {
      const log = document.getElementById("work-log")
      resolve([log.scrollHeight > log.clientHeight, log.scrollHeight - log.scrollTop - log.clientHeight < 2])
    }, 200))
    """

    # Typed key by key it would take seconds.
    write = """
    document.getElementById("work-cm").cmView.dispatch({
      changes: { from: 0, insert: '"' + "a long word ".repeat(100) + '"' },
    })
    """

    conn
    |> visit("/next")
    |> assert_has(".phx-connected #work-cm .cm-content")
    |> evaluate(write)
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry .value")
    |> evaluate(write)
    |> press("#work-cm .cm-content", "Enter")
    |> assert_has(".entry:nth-child(2) .value")
    |> evaluate(at_end, &assert(&1 == [true, true]))
    |> evaluate("""
    const line = document.getElementById("work-line").getBoundingClientRect()
    const x = line.left + line.width / 2
    const mouse = (type, clientX) => new MouseEvent(type, { clientX, button: 0, bubbles: true })
    document.getElementById("work-line").dispatchEvent(mouse("mousedown", x))
    document.dispatchEvent(mouse("mousemove", x + 80))
    document.dispatchEvent(mouse("mouseup", x + 80))
    """)
    |> evaluate(width, &assert(&1 == 340))
    |> evaluate(at_end, &assert(&1 == [true, true]))
    |> visit("/next/changes")
    |> assert_has(".phx-connected #work-line")
    |> evaluate(width, &assert(&1 == 340))
    |> press("#work-line", "ArrowLeft")
    |> evaluate(width, &assert(&1 == 360))
    |> press("#work-line", "ArrowRight")
    |> evaluate(width, &assert(&1 == 340))
    |> evaluate(
      "document.getElementById('work-line').dispatchEvent(new MouseEvent('dblclick', { bubbles: true }))"
    )
    |> evaluate(width, &assert(&1 == 420))
  end

  describe "the agent" do
    @describetag :tmp_dir

    # Only `claude` is a stand-in; it is told by the question what to do.
    setup %{tmp_dir: dir} do
      BtAttach.AgentSetup.files!()
      claude = Path.join(dir, "claude")
      File.cp!(Path.expand("../support/agent/claude", __DIR__), claude)

      start_supervised!({BtAttach.Agent.Runtime, find: &BtAttach.AgentSetup.find/0})
      choices = Path.join(dir, "guides.json")

      opts = [
        claude: fn -> {:ok, claude} end,
        guide: fn -> Guide.read(dir, choices, []) end,
        switch_guide: &Guide.remember(dir, &1, choices)
      ]

      start_supervised!({BtAttach.Agent.Conversation, opts})
      Application.put_env(:bt_attach, :agent, "claude")
      on_exit(fn -> Application.delete_env(:bt_attach, :agent) end)
    end

    @tag browser_context_opts: [viewport: %{width: 390, height: 800}]
    test "the project's text for agents is read and switched off in the box", context do
      path = Path.join(context.tmp_dir, "AGENTS.md")
      File.write!(path, String.duplicate("Use tabs. ", 2_000))

      context.conn
      |> visit("/next?page=closed")
      |> to_agent()
      |> type("#agent-in", "say one")
      |> press("#agent-in", "Enter")
      |> assert_has(".question", text: "With AGENTS.md")
      # What it says now, and not when the page was opened.
      |> tap(fn _ -> File.write!(path, "Use spaces. " <> String.duplicate("a ", 9_000)) end)
      |> click("#agent-guide summary")
      |> assert_has("#agent-guide[open] .guide-text", text: "Use spaces.")
      |> evaluate(
        """
        (() => {
          const { left, right, top } = document.querySelector("#agent-guide .pop").getBoundingClientRect()
          return left >= 0 && right <= innerWidth && top >= 0
        })()
        """,
        &assert/1
      )
      |> click("#agent-guide .seg button", "Off")
      |> assert_has("#agent-guide.off[open]")
      |> press("body", "Escape")
      |> refute_has("#agent-guide[open]")
      |> type("#agent-in", "say two")
      |> press("#agent-in", "Enter")
      |> assert_has(".question", text: "no longer applies")
    end

    # The box is shown once the server has answered. Text typed before that goes nowhere.
    defp to_agent(conn) do
      conn
      |> click("#print-form .which button", "Ask")
      |> assert_has("#agent-form:not([hidden]) .which button.on", text: "Ask")
    end

    # The first question starts the runtime, the agent and `beamtalk-mcp`. When nothing
    # comes of it, a missing element doesn't say why.
    defp is_asked(conn, code) do
      conn
      |> assert_has(".said.question")
      |> assert_has(".may .bt-code", text: code, timeout: 40_000)
    rescue
      error ->
        evaluate(
          conn,
          """
          JSON.stringify({
            panel: document.querySelector('.work')?.innerText,
            box: document.getElementById('agent-in')?.value,
            focus: document.activeElement?.outerHTML.slice(0, 200),
            touch: matchMedia('(pointer: coarse)').matches,
            connected: document.querySelector('.phx-connected') != null,
          })
          """,
          &send(self(), {:page, &1})
        )

        assert_received {:page, page}
        %{worker: worker} = :sys.get_state(BtAttach.Agent.Conversation)
        at = with {pid, _, _} <- worker, do: Process.info(pid, :current_stacktrace)
        snapshot = BtAttach.Agent.Conversation.snapshot()
        flunk("#{Exception.message(error)}\n#{page}\n#{inspect(snapshot)}\n#{inspect(at)}")
    end

    test "is asked with Enter, waits for an answer, and shows what came of it", %{conn: conn} do
      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> type("#agent-in", ~s(mcp evaluate {"code": "6 * 7"}))
      |> press("#agent-in", "Enter")
      |> is_asked("6 * 7")
      |> evaluate("document.getElementById('agent-in').value", fn left -> assert left == "" end)
      # Another place, and another visit: the question is still there.
      |> visit("/next/changes")
      |> assert_has(".phx-connected .may .bt-code", text: "6 * 7")
      # A click right after it came would count for the question before it.
      |> evaluate("new Promise((resolve) => setTimeout(resolve, 600))")
      |> click(".may button", "Allow once")
      |> assert_has(".said.step .dot.ok")
      |> refute_has("#agent-stop")
      |> click(".said.step summary")
      |> assert_has(".said.step .given", text: "42")
    end

    # On a phone there is one button, which names what is on. It is no answer (BT-7490).
    @tag browser_context_opts: [viewport: %{width: 390, height: 800}]
    test "stays unanswered when the mode is switched, with a key and in another tab, too",
         %{conn: conn} do
      asks = fn conn ->
        conn
        |> assert_has(".may .bt-code", text: "6 * 7")
        |> refute_has(".said.step .dot.ok")
      end

      conn =
        conn
        |> visit("/next")
        |> assert_has(".phx-connected .work.folded")
        |> open_work()
        |> to_agent()
        |> type("#agent-in", ~s(mcp evaluate {"code": "6 * 7"}))
        |> press("#agent-in", "Enter")
        |> is_asked("6 * 7")
        |> click(".may-do-one", "Asks first")
        |> assert_has(".may-do-one", text: "Auto")
        |> asks.()
        |> press(".may-do-one", "Enter")
        |> assert_has(".may-do-one", text: "Asks first")
        |> asks.()

      # What another tab does.
      :ok = BtAttach.Agent.Conversation.set_mode(:auto)

      conn
      |> assert_has(".may-do-one", text: "Auto")
      |> asks.()
      |> click(".may button", "Allow once")
      |> assert_has(".said.step .dot.ok")
      |> refute_has(".may")
    end

    # Whether a page is wider than its window, and whether the line of a question is.
    @too_wide """
    ["html", ".said.changed"].map((name) => {
      const it = document.querySelector(name)
      return it.scrollWidth > it.clientWidth
    })
    """

    for {where, width} <- [{"a computer", 1280}, {"a phone", 390}] do
      @tag browser_context_opts: [viewport: %{width: width, height: 800}]
      test "what was changed for a question is undone with one click, on #{where}", %{conn: conn} do
        class = "AgentUndo#{System.unique_integer([:positive])}"
        code = ~s(#{class} class compile: #one source: "one => 1")
        :ok = BtAttach.Agent.Conversation.set_mode(:auto)

        # The page connects to the workspace.
        conn = conn |> visit("/next") |> assert_has(".phx-connected .work") |> open_work()
        session = BtAttach.Workspace.start_session(class)
        {:ok, _, _, _} = BtAttach.Workspace.eval(session, "Object subclass: #{class}")

        on_exit(fn ->
          BtAttach.Workspace.eval(session, "#{class} removeFromSystem")
          BtAttach.Workspace.close_session(session)
        end)

        conn
        |> to_agent()
        |> type("#agent-in", "mcp evaluate " <> Jason.encode!(%{code: code}))
        |> press("#agent-in", "Enter")
        |> assert_has(".said.changed .link", text: "1 change in #{class}", timeout: 40_000)
        |> evaluate(@too_wide, &assert(&1 == [false, false]))
        |> click(".said.changed button", "Undo")
        |> assert_has(".said.changed", text: "1 change in #{class}, undone")
        |> refute_has(".said.changed button[phx-click=agent_undo]")
        |> assert_has(".said.note", text: "Undone: 1 change in #{class}.")
        |> evaluate(@too_wide, &assert(&1 == [false, false]))
        # And back again, as often as one likes.
        |> click(".said.changed button", "Put back")
        |> assert_has(".said.note", text: "Put back: #{class} class » one.")
        |> click(".said.changed button", "Undo")
        |> assert_has(".said.changed", text: "1 change in #{class}, undone")
        # Its link leads to the changes of this question alone.
        |> visit("/next/changes?turn=" <> undone_turn())
        |> assert_has("#of-question", text: "1 change in #{class}, undone")
      end
    end

    test "the undo of a single change is put back with one click", %{conn: conn} do
      class = "SingleUndo#{System.unique_integer([:positive])}"
      conn = conn |> visit("/next") |> assert_has(".phx-connected #box")
      session = BtAttach.Workspace.start_session(class)
      {:ok, _, _, _} = BtAttach.Workspace.eval(session, "Object subclass: #{class}")

      on_exit(fn ->
        BtAttach.Workspace.eval(session, "#{class} removeFromSystem")
        BtAttach.Workspace.close_session(session)
      end)

      for body <- ["1", "2"] do
        code = ~s(#{class} compile: #one source: "one => #{body}")
        {:ok, _, _, _} = BtAttach.Workspace.eval(session, code)
      end

      change = ~s{.change[data-from="the change to #{class} » one"]}

      conn
      |> visit("/next/changes")
      |> assert_has(change)
      |> click(change <> " button[phx-click=undo]")
      |> assert_has("[role=status]", text: "Undone: #{class} » one.")
      |> refute_has(change <> " .diff", text: "one => 2")
      |> click("#put-back")
      |> assert_has("[role=status]", text: "Put back: #{class} » one.")
      |> assert_has(change <> " .diff", text: "one => 2")
      |> refute_has("#put-back")
    end

    test "a question that failed is asked again from under its failure", %{conn: conn} do
      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> type("#agent-in", "error Overloaded")
      |> press("#agent-in", "Enter")
      |> assert_has(".said:has(.trouble) + #agent-again", timeout: 20_000)
      # What is run afterwards comes below it.
      |> click("#agent-form .which button", "Run")
      |> assert_has("#print-form:not([hidden])")
      |> type("#work-cm .cm-content", "3 + 4")
      |> press("#work-cm .cm-content", "Control+Enter")
      |> assert_has(".said:has(.trouble) + #agent-again ~ .entry .value", text: "7")
      |> click("#agent-again")
      |> assert_has(".trouble", count: 2, timeout: 20_000)
      |> assert_has("#agent-again", count: 1)
    end

    defp undone_turn do
      %{entries: entries} = BtAttach.Agent.Conversation.snapshot()
      Enum.find(entries, &(&1.kind == :question)).turn
    end

    @tag browser_context_opts: [viewport: %{width: 390, height: 800}]
    test "on a phone the box stays whole below a long to-do list and a tall banner", %{conn: conn} do
      # Whether the box is in the panel and the panel in the window, and what stands over it scrolls.
      whole = """
      (() => {
        const box = document.getElementById("agent-form").getBoundingClientRect()
        const panel = document.querySelector(".work").getBoundingClientRect()
        const over = document.querySelector(".over-box")
        const bar = document.querySelector(".work-bar").getBoundingClientRect()
        return [box.top >= bar.bottom, box.bottom <= panel.bottom, panel.bottom <= innerHeight,
          over.clientHeight > 40, over.scrollHeight > over.clientHeight]
      })()
      """

      conn
      |> visit("/next/code/Collection")
      |> assert_has(".phx-connected .work.folded")
      |> open_work()
      |> to_agent()
      |> evaluate(
        """
        (() => {
          // As when something is listed.
          document.querySelector(".work").classList.remove("fresh")
          const box = document.getElementById("agent-in")
          box.value = "a line\\n".repeat(12)
          box.dispatchEvent(new Event("input", { bubbles: true }))
          const tasks = "<li>One more thing to do</li>".repeat(20)
          document.querySelector(".over-box").innerHTML =
            `<details class="todo" open><summary>To do</summary><ol>${tasks}</ol></details>`
          return #{String.trim(whole)}
        })()
        """,
        &assert(&1 == [true, true, true, true, true])
      )
      |> evaluate(
        """
        (() => {
          const banner = document.createElement("div")
          banner.className = "banner"
          banner.style.height = "430px"
          document.querySelector(".body").before(banner)
          return #{String.trim(whole)}.slice(0, 3)
        })()
        """,
        &assert(&1 == [true, true, true])
      )
    end

    @tag browser_context_opts: [viewport: %{width: 844, height: 390}, has_touch: true]
    test "a picture and a long question leave the button in a phone on its side", %{conn: conn} do
      conn
      |> visit("/next/code/Collection")
      |> assert_has(".phx-connected .work.folded")
      |> open_work()
      |> to_agent()
      |> evaluate(
        """
        (() => {
          document.querySelector(".work").classList.remove("fresh")
          const box = document.getElementById("agent-in")
          box.value = "a line\\n".repeat(12)
          box.dispatchEvent(new Event("input", { bubbles: true }))
          const picture = `<li><img alt=""></li>`
          document.getElementById("agent-form")
            .insertAdjacentHTML("afterbegin", `<ul class="pictures">${picture}</ul>`)
          return innerHeight - document.getElementById("agent-send").getBoundingClientRect().bottom
        })()
        """,
        &assert(&1 >= 0)
      )
    end

    @tag browser_context_opts: [viewport: %{width: 390, height: 800}]
    test "a question has more room on a phone, and shows its beginning first", %{conn: conn} do
      height = "Math.round(document.querySelector('.work').getBoundingClientRect().height)"

      # From the top of the list: where the question begins, and whether it ends below it.
      seen = """
      new Promise((resolve) => setTimeout(() => {
        const log = document.getElementById("work-log").getBoundingClientRect()
        const ask = document.querySelector(".ask.may").getBoundingClientRect()
        resolve([Math.round(ask.top - log.top), ask.bottom > log.bottom])
      }, 600))
      """

      code = Enum.map_join(1..60, "\\n", &"#{&1} printString")

      conn
      |> visit("/next")
      |> assert_has(".phx-connected .work.folded")
      |> open_work()
      |> evaluate(height, &assert(&1 < 250))
      |> to_agent()
      |> type("#agent-in", ~s(mcp evaluate {"code": "#{code}"}))
      |> press("#agent-in", "Enter")
      |> is_asked("1 printString")
      |> evaluate(height, &assert(&1 == 560))
      |> evaluate(seen, &assert(&1 == [8, true]))
      # Not with `click/3`: that scrolls the list on its way to the button, and a list that
      # someone scrolled stays where it is.
      |> evaluate("document.querySelector('.may button.link').click()")
      |> assert_has(".may button", text: "Allow once")
      |> evaluate(seen, &assert(&1 == [8, true]))
      # It opens by itself, at the question, and stays folded once it was folded.
      |> visit("/next/code/Collection")
      |> assert_has(".phx-connected .work:not(.folded) .may")
      |> evaluate(seen, &assert(&1 == [8, true]))
      |> click(".work .fold", "Workspace")
      |> assert_has(".work.folded .count", text: "1")
      |> follow(".tab[href='/next/changes']")
      |> assert_has(".tab.on", text: "Changes")
      |> assert_has(".work.folded")
      # Below the class list, too, that is open over a closed page.
      |> visit("/next/code/Collection?page=closed")
      |> assert_has(".phx-connected .body.shut .may")
      |> evaluate(height, &assert(&1 > 600))
      |> click(".bar .phone", "Classes")
      |> assert_has(".body.shut.list-open .may")
      |> evaluate(height, &assert(&1 == 560))
    end

    @tag browser_context_opts: [viewport: %{width: 320, height: 568}]
    test "on a phone the page is not seen through a Workspace that takes all its room",
         %{conn: conn} do
      conn
      |> visit("/next/code/Collection")
      |> assert_has(".phx-connected .work.folded")
      |> open_work()
      |> evaluate(
        """
        (() => {
          const work = document.querySelector(".work")
          work.classList.remove("fresh")
          work.style.height = "600px"
          const page = document.getElementById("page")
          page.scrollTop = 0
          return [...page.querySelectorAll("h1, .shutter > *")].map((e) => {
            const r = e.getBoundingClientRect()
            return work.contains(document.elementFromPoint(r.left + r.width / 2, r.top + 10))
          })
        })()
        """,
        &assert(&1 == [true, true])
      )
    end

    @tag browser_context_opts: [viewport: %{width: 390, height: 800}]
    test "on a phone a question is in view also for someone who had scrolled up", %{conn: conn} do
      ask = fn code -> ~s(mcp evaluate {"code": "#{code}"}) end

      conn =
        conn
        |> visit("/next")
        |> assert_has(".phx-connected .work.folded")
        |> open_work()
        |> to_agent()
        |> type("#agent-in", ask.(Enum.map_join(1..60, "\\n", &"#{&1} printString")))
        |> press("#agent-in", "Enter")
        |> is_asked("1 printString")
        |> evaluate("document.querySelector('.may form button').click()")
        |> refute_has(".ask.may")
        |> assert_has("#agent-send")
        |> evaluate(
          "(({ scrollHeight, clientHeight }) => scrollHeight - clientHeight)(document.getElementById('work-log'))",
          &assert(&1 > 100)
        )
        |> evaluate("document.getElementById('work-log').scrollTop = 0")
        |> evaluate(
          "new Promise((done) => setTimeout(() => done(document.getElementById('work-log').scrollTop), 300))",
          &assert(&1 == 0)
        )
        |> click(".work .fold", "Workspace")
        |> assert_has(".work.folded")

      :ok = BtAttach.Agent.Conversation.ask(ask.("6 * 7"))

      conn
      |> assert_has(".work:not(.folded) .may .bt-code", text: "6 * 7", timeout: 40_000)
      |> evaluate(
        """
        new Promise((resolve) => setTimeout(() => {
          const log = document.getElementById("work-log").getBoundingClientRect()
          const ask = document.querySelector(".ask.may").getBoundingClientRect()
          resolve(ask.top >= log.top && ask.bottom <= log.bottom + 1)
        }, 600))
        """,
        &assert(&1 == true)
      )
    end

    test "only the Beamtalk in an answer is coloured", %{conn: conn} do
      blocks = [{"beamtalk", "First"}, {"markdown", "Second"}, {"", "Third"}]

      said =
        Enum.map_join(blocks, fn {name, word} -> "\n```#{name}\n#{word} directly: 1\n```" end)

      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> evaluate("""
      (() => {
        const box = document.getElementById("agent-in")
        box.value = #{Jason.encode!("say" <> said)}
        box.dispatchEvent(new Event("input", { bubbles: true }))
      })()
      """)
      |> press("#agent-in", "Enter")
      |> assert_has(".said.text pre.doc-code", text: "Third", timeout: 40_000)
      # The colours come with the next frame.
      |> evaluate(
        """
        new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(() => {
          const ranges = [...CSS.highlights.values()].flatMap((set) => [...set])
          const blocks = [...document.querySelectorAll(".said.text pre.doc-code")]
          resolve(blocks.map((block) => ranges.some((r) => block.contains(r.startContainer))))
        })))
        """,
        &assert(&1 == [true, false, false])
      )
    end

    # WebKit paints the colours of closed steps over the text below them (BT-7482).
    test "the code of a step has its colours only while the step is open", %{conn: conn} do
      painted = """
      new Promise((resolve) => setTimeout(() => {
        const ranges = [...CSS.highlights.values()].flatMap((set) => [...set])
        const code = document.querySelector(".said.step .bt-code")
        resolve(ranges.filter((range) => code.contains(range.startContainer)).length)
      }, 300))
      """

      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> type("#agent-in", ~s(mcp evaluate {"code": "Integer printString"}))
      |> press("#agent-in", "Enter")
      |> is_asked("Integer printString")
      |> click(".may button", "Allow once")
      |> assert_has(".said.step .dot.ok", timeout: 40_000)
      |> evaluate(painted, &assert(&1 == 0))
      |> click(".said.step summary", "evaluate")
      |> assert_has(".said.step details[open]")
      |> evaluate(painted, &assert(&1 > 0))
      |> click(".said.step summary", "evaluate")
      |> assert_has(".said.step details:not([open])")
      |> evaluate(painted, &assert(&1 == 0))
    end

    test "the next question leaves a reader where they are", %{conn: conn} do
      top = "document.getElementById('work-log').scrollTop"
      long = "say" <> Enum.map_join(1..60, &"\n\nLine #{&1}.")

      send = """
      (() => {
        const box = document.getElementById("agent-in")
        box.value = #{Jason.encode!(long)}
        box.dispatchEvent(new Event("input", { bubbles: true }))
      })()
      """

      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> evaluate(send)
      |> press("#agent-in", "Enter")
      |> assert_has(".said.text", text: "Line 60.", timeout: 40_000)
      |> refute_has("#agent-stop")
      |> evaluate("document.getElementById('work-log').scrollTop = 300")
      |> evaluate(top, &assert(&1 == 300))
      |> type("#agent-in", "say Next")
      |> press("#agent-in", "Enter")
      |> assert_has(".said.text", text: "You said: say Next", timeout: 40_000)
      |> evaluate(top, &assert(&1 == 300))
    end

    test "a message written while it works waits, and comes back to be changed", %{conn: conn} do
      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> type("#agent-in", ~s(mcp evaluate {"code": "6 * 7"}))
      |> press("#agent-in", "Enter")
      |> is_asked("6 * 7")
      |> type("#agent-in", "and then")
      # Written on before the server has taken the first one.
      |> evaluate("""
      const box = document.getElementById("agent-in")
      box.form.requestSubmit()
      box.value += " more"
      """)
      |> assert_has(".next-up li", text: "and then")
      |> evaluate("document.getElementById('agent-in').value", fn left ->
        assert left == " more"
      end)
      |> evaluate("document.getElementById('agent-in').value = ''")
      |> click(".next-up [title^=Change]")
      |> refute_has(".next-up li")
      |> evaluate("document.getElementById('agent-in').value", fn text ->
        assert text == "and then"
      end)
      |> press("#agent-in", "Enter")
      |> assert_has(".next-up li", text: "and then")
      |> evaluate("new Promise((resolve) => setTimeout(resolve, 600))")
      # Without a word about the open question, and with one for after the turn beside it.
      |> assert_has(".next-up li", text: "Read after your answer")
      |> assert_has(".may .bt-code", text: "6 * 7")
      |> type("#agent-in", "afterwards")
      |> press("#agent-in", "Alt+Enter")
      |> assert_has(".next-up li", text: "Next")
      |> type("#agent-in", "and last")
      |> click("#agent-send-after")
      |> assert_has(".next-up li", text: "Next", count: 2)
      |> click(".may button", "Allow once")
      |> assert_has(".said.text", text: "You also said: and then")
      |> assert_has(".said.text", text: "You said: afterwards")
      |> assert_has(".said.text", text: "You said: and last")
      |> refute_has(".next-up li")
    end

    test "sends nothing twice, whatever comes before the server has answered", %{conn: conn} do
      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> type("#agent-in", ~s(mcp evaluate {"code": "6 * 7"}))
      |> press("#agent-in", "Enter")
      |> is_asked("6 * 7")
      # An empty box sends nothing, and holds nothing up.
      |> press("#agent-in", "Enter")
      |> type("#agent-in", "one")
      |> evaluate("""
      const box = document.getElementById("agent-in")
      box.form.requestSubmit()
      box.form.requestSubmit()
      """)
      |> assert_has(".next-up li", count: 1)
      |> evaluate("document.getElementById('agent-in').value", fn left -> assert left == "" end)
      |> type("#agent-in", "two")
      |> evaluate("""
      const box = document.getElementById("agent-in")
      box.form.requestSubmit()
      box.value += "three"
      box.form.requestSubmit()
      """)
      |> assert_has(".next-up li", count: 3)
      |> evaluate(
        "[...document.querySelectorAll('.next-up .what')].map((e) => e.innerText)",
        fn all ->
          assert all == ["one", "two", "three"]
        end
      )
      |> evaluate("document.getElementById('agent-in').value", fn left -> assert left == "" end)
      # Without a connection nothing is sent, and afterwards it can be sent again.
      |> type("#agent-in", "four")
      |> evaluate("""
      new Promise((resolve) => liveSocket.disconnect(resolve)).then(() =>
        document.getElementById("agent-in").form.requestSubmit())
      """)
      |> refute_has(".phx-connected #box")
      |> evaluate("liveSocket.connect()")
      |> assert_has(".phx-connected #box")
      |> press("#agent-in", "Enter")
      |> assert_has(".next-up li", count: 4)
      # Sent while a waiting message is on its way back into the box.
      |> type("#agent-in", "five")
      |> evaluate("""
      document.querySelector(".next-up [title^=Change]").click()
      document.getElementById("agent-in").form.requestSubmit()
      """)
      |> assert_has(".next-up li", text: "five")
      |> assert_has(".next-up li", count: 4)
      |> evaluate("document.getElementById('agent-in').value", fn left ->
        assert left == "one"
      end)
      |> click("#agent-stop")
    end

    test "the box switches with the keyboard, and what is written goes along", %{conn: conn} do
      value = "document.getElementById('agent-in').value"
      code = "document.getElementById('work-src').value"
      focus = "document.activeElement.id || document.activeElement.className"

      conn
      |> visit("/next")
      |> assert_has(".phx-connected #work-cm .cm-content")
      |> type("#work-cm .cm-content", "why so?")
      |> press("#work-cm .cm-content", "Control+.")
      |> assert_has("#agent-form:not([hidden])")
      |> evaluate("[#{value}, #{code}, #{focus}]", &assert(&1 == ["why so?", "", "agent-in"]))
      # Each keeps its own if both have something.
      |> press("#agent-in", "Control+.")
      |> assert_has("#print-form:not([hidden])")
      |> evaluate("[#{value}, #{code}]", &assert(&1 == ["", "why so?"]))
      |> press("#work-cm .cm-content", "Control+.")
      |> assert_has("#agent-form:not([hidden])")
      |> evaluate(
        "document.getElementById('work-cm').cmView.dispatch({changes: {from: 0, insert: '1 + 1'}})"
      )
      |> press("#agent-in", "Control+.")
      |> assert_has("#print-form:not([hidden])")
      |> evaluate("[#{value}, #{code}]", &assert(&1 == ["why so?", "1 + 1"]))
      |> press("#work-cm .cm-content", "Control+.")
      |> assert_has("#agent-form:not([hidden])")
      # The page is loaded again: the mode and both texts are still there.
      |> visit("/next/changes")
      |> assert_has(".phx-connected #agent-form:not([hidden])")
      |> evaluate("[#{value}, #{code}]", &assert(&1 == ["why so?", "1 + 1"]))
      # And after a lost connection.
      |> evaluate("new Promise((resolve) => liveSocket.disconnect(resolve))")
      |> refute_has(".phx-connected #box")
      |> evaluate("liveSocket.connect()")
      |> assert_has(".phx-connected #agent-form:not([hidden])")
      |> evaluate("[#{value}, #{code}]", &assert(&1 == ["why so?", "1 + 1"]))
    end

    test "code runs beside a turn, and a switch leaves both alone", %{conn: conn} do
      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> type("#agent-in", ~s(mcp evaluate {"code": "6 * 7"}))
      |> press("#agent-in", "Enter")
      |> is_asked("6 * 7")
      |> type("#agent-in", "half a mess")
      |> evaluate(
        "document.getElementById('work-cm').cmView.dispatch({changes: {from: 0, insert: '20 + 1'}})"
      )
      |> press("#agent-in", "Control+.")
      |> assert_has("#print-form:not([hidden])")
      |> press("#work-cm .cm-content", "Enter")
      |> assert_has(".entry .value", text: "21")
      |> assert_has(".may .bt-code", text: "6 * 7")
      |> press("#work-cm .cm-content", "Control+.")
      |> assert_has("#agent-form:not([hidden])")
      |> evaluate("document.getElementById('agent-in').value", &assert(&1 == "half a mess"))
      |> evaluate("new Promise((resolve) => setTimeout(resolve, 600))")
      |> click(".may button", "Allow once")
      |> assert_has(".said.step .dot.ok")
    end

    test "the box keeps its controls whole beside a page and in a narrow window", %{conn: conn} do
      fits = """
      (() => {
        const row = document.querySelector("#agent-form .box-row")
        const send = document.getElementById("agent-send").getBoundingClientRect()
        const summary = document.querySelector("#agent-choice summary")
        const seen = [...row.children].filter((e) => e.offsetWidth > 0).map((e) => e.getBoundingClientRect())
        const apart = seen.every((r, i) => i === 0 || r.left >= seen[i - 1].right - 1)
        return [send.width, send.height, summary.scrollWidth <= summary.clientWidth, apart,
          seen.at(-1).right <= row.getBoundingClientRect().right]
      })()
      """

      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> evaluate(
        "document.querySelector('#agent-choice summary').textContent = 'Sonnet 9.1 · Extra high'"
      )
      |> evaluate(fits, &assert(&1 == [25, 25, true, true, true]))
      |> evaluate("""
      const box = document.getElementById("agent-in")
      box.value = "a half written question ".repeat(3)
      box.dispatchEvent(new Event("input", { bubbles: true }))
      document.querySelector(".work").style.width = "340px"
      """)
      # All of the text shows in the other width, too.
      |> evaluate(
        """
        new Promise((r) => setTimeout(() => {
          const box = document.getElementById("agent-in")
          r(box.scrollHeight <= box.clientHeight)
        }, 200))
        """,
        &assert/1
      )
      |> evaluate(fits, &assert([25, 25, _, true, true] = &1))
    end

    test "a selected text goes along, by the button and by the key", %{conn: conn} do
      select = """
      (() => {
        const code = document.querySelector("#open-method .bt-code")
        // Out of view, there is no button.
        code.scrollIntoView({ block: "center" })
        getSelection().selectAllChildren(code)
      })()
      """

      conn
      |> visit(@method)
      |> assert_has(".phx-connected #open-method .bt-code .ln")
      # A half-written line of code stays where it is.
      |> evaluate(
        "document.getElementById('work-cm').cmView.dispatch({changes: {from: 0, insert: '1 + '}})"
      )
      # What is selected there is neither a text to ask about nor the open method.
      |> evaluate("""
      (() => {
        const view = document.getElementById("work-cm").cmView
        view.focus()
        view.dispatch({ selection: { anchor: 0, head: 3 } })
      })()
      """)
      |> press("#work-cm .cm-content", "Control+j")
      |> refute_has("#ask-selected:not([hidden])")
      |> refute_has(".goes-along")
      |> evaluate("document.activeElement.blur(); " <> select)
      |> click("#ask-selected:not([hidden])")
      |> assert_has(".goes-along .from", text: "Collection » collect:")
      |> refute_has("#ask-selected:not([hidden])")
      |> evaluate(
        "[document.getElementById('work-src').value, document.activeElement.id]",
        &assert(&1 == ["1 + ", "agent-in"])
      )
      |> click(".goes-along [title='Leave it out']")
      |> refute_has(".goes-along")
      |> evaluate("document.activeElement.blur(); " <> select)
      |> press("body", "Control+j")
      |> assert_has(".goes-along .from", text: "Collection » collect:")
      # With nothing selected, the key takes the method that is open.
      |> press("body", "Control+j")
      |> assert_has(".goes-along li:nth-child(2) .what", text: "Collection » collect:")
      |> type("#agent-in", "say")
      |> press("#agent-in", "Enter")
      |> assert_has(".question .quoted", text: "Selected from Collection » collect:")
    end

    @tag browser_context_opts: [viewport: %{width: 390, height: 800}, has_touch: true]
    test "on a phone the button stands at the lower edge of the page, clear of what is tapped", %{
      conn: conn
    } do
      conn
      |> visit(@method)
      |> assert_has(".phx-connected #open-method .bt-code .ln")
      |> evaluate("""
      (() => {
        const line = document.querySelector("#open-method .bt-code .ln")
        line.scrollIntoView({ block: "center" })
        getSelection().selectAllChildren(line)
      })()
      """)
      |> assert_has("#ask-selected:not([hidden])")
      |> evaluate(
        """
        (() => {
          const button = document.getElementById("ask-selected").getBoundingClientRect()
          const text = getSelection().getRangeAt(0).getBoundingClientRect()
          const page = document.getElementById("page").getBoundingClientRect()
          const close = document.querySelector(".shutter .icon").getBoundingClientRect()
          const right = document.querySelector("#page .in").getBoundingClientRect().right
          return button.left >= 0 && button.right <= innerWidth && button.bottom <= page.bottom &&
            button.bottom > page.bottom - 10 && button.top >= text.bottom &&
            close.left >= right && close.right <= innerWidth
        })()
        """,
        &assert/1
      )
      |> click("#ask-selected")
      |> assert_has(".goes-along .from", text: "Collection » collect:")
      # However long the text is, the cross that leaves it out is in the window.
      |> evaluate(
        "document.querySelector('.goes-along button').getBoundingClientRect().right <= innerWidth",
        &assert/1
      )
    end

    # A list `held` in the session of the page, on its own page in the Inspector.
    defp inspecting(conn) do
      conn
      |> visit("/next")
      |> assert_has(".phx-connected .work")
      |> open_work()
      |> type("#work-cm .cm-content", "held := #(41, #(2, 3), #ok)")
      # A finger has no Enter that runs.
      |> click("#work-run")
      |> assert_has(".entry .value", text: "41")
      |> visit("/next/objects/held")
      |> assert_has(".phx-connected .slot:nth-child(3)", text: "ok")
    end

    test "an object and what it holds go along, and the agent can use them by their names",
         %{conn: conn} do
      shown = "getComputedStyle(document.querySelector('.slot:nth-child(2) .to-ask')).opacity"

      # The agent of the tests says what it got. The question shows what the person calls it.
      name =
        "document.body.textContent.match(/You said: [^]*?(asked_[a-z0-9]{12}), an? [^]*called held/)[1]"

      conn
      |> inspecting()
      # With a mouse, the button of a row shows on that row.
      |> evaluate(shown, fn opacity -> assert opacity == "0" end)
      |> click(".slot:nth-child(2) .to-ask")
      |> evaluate(shown, fn opacity -> assert opacity == "1" end)
      |> assert_has(".goes-along li", text: "held / 2")
      |> click(".title .to-ask")
      |> assert_has(".goes-along li:nth-child(2)", text: "Object")
      |> type("#agent-in", "say")
      |> press("#agent-in", "Enter")
      |> assert_has(".question .quoted", text: "About held / 2, a", timeout: 40_000)
      |> refute_has(".question .quoted", text: "asked_")
      |> refute_has(".goes-along li")
      |> refute_has("#agent-stop")
      |> evaluate(name, &send(self(), {:name, &1}))
      |> then(fn conn ->
        assert_received {:name, name}
        code = name <> " size"

        conn
        |> type("#agent-in", ~s(mcp evaluate {"code": "#{code}"}))
        |> press("#agent-in", "Enter")
        |> is_asked(code)
      end)
      |> evaluate("new Promise((resolve) => setTimeout(resolve, 600))")
      |> click(".may button", "Allow once")
      |> assert_has(".said.step .dot.ok")
      |> refute_has("#agent-stop")
      |> click(".said.step summary")
      |> assert_has(".said.step .given", text: "2")
      # It is not among the person's names.
      |> visit("/next/objects")
      |> assert_has(".phx-connected #values", text: "held")
      |> refute_has("#values", text: "asked_")
    end

    @tag browser_context_opts: [viewport: %{width: 390, height: 800}, has_touch: true]
    test "on a phone the buttons of an object show, and cover nothing that is tapped",
         %{conn: conn} do
      conn
      |> inspecting()
      |> evaluate(
        """
        (() => {
          // What a finger hits: the button and the room that it has around it.
          const room = (button) => {
            const { left, right, top, bottom } = button.getBoundingClientRect()
            return { left: left - 10, right: right + 10, top: top - 10, bottom: bottom + 10 }
          }
          const all = [...document.querySelectorAll("#page .to-ask")]
          const others = [...document.querySelectorAll("#page a, #page button, .shutter .icon")]
          const apart = (a, b) =>
            a.right <= b.left || b.right <= a.left || a.bottom <= b.top || b.bottom <= a.top
          return all.length === 4 && all.every((one) => {
            const at = room(one)
            return at.right <= innerWidth && getComputedStyle(one).opacity === "1" &&
              others.every((other) => other === one || apart(at, other.getBoundingClientRect()))
          })
        })()
        """,
        &assert/1
      )
      |> click(".slot:nth-child(2) .to-ask")
      |> assert_has(".goes-along li", text: "held / 2")
      |> evaluate(
        "document.querySelector('.goes-along button').getBoundingClientRect().right <= innerWidth",
        &assert/1
      )
    end

    test "while nobody looks, the title says that it waits, and no longer once it doesn't",
         %{conn: conn} do
      # A page in a test has the focus always.
      focus = fn has? ->
        """
        document.hasFocus = () => #{has?}
        window.dispatchEvent(new Event("#{if has?, do: "focus", else: "blur"}"))
        """
      end

      title = &evaluate(&1, "document.title", fn title -> assert title == &2 end)
      waits = "● Waiting for you · "

      conn
      |> visit("/next/code/Collection")
      |> to_agent()
      |> type("#agent-in", ~s(mcp evaluate {"code": "6 * 7"}))
      |> press("#agent-in", "Enter")
      |> assert_has(".ask.may")
      |> title.("Collection · Beamtalk")
      |> evaluate(focus.(false))
      |> title.(waits <> "Collection · Beamtalk")
      |> evaluate(focus.(true))
      |> title.("Collection · Beamtalk")
      |> evaluate(focus.(false))
      # Without the server nobody can answer, also when one looks and goes away again.
      |> evaluate("window.liveSocket.disconnect()")
      |> assert_has("title", text: "Collection · Beamtalk", exact: true)
      |> evaluate(focus.(true))
      |> evaluate(focus.(false))
      |> title.("Collection · Beamtalk")
      |> evaluate("window.liveSocket.connect()")
      |> assert_has("title", text: waits <> "Collection · Beamtalk")
      |> click("#next .tabs a", "Changes")
      |> assert_has("title", text: waits <> "Changes · Beamtalk")
      |> click(".ask.may button", "Don’t")
      |> assert_has("title", text: "Changes · Beamtalk", exact: true)
      # What is only named like it can't show the sign.
      |> visit("/next/code/" <> URI.encode(waits, &URI.char_unreserved?/1))
      |> evaluate("document.title", &refute(String.contains?(&1, "●")))
    end

    test "pictures are pasted and dropped, and go with a message without a word", %{conn: conn} do
      # A paste with text in it is text: what copies it adds a picture of it sometimes.
      give = fn event, text ->
        """
        (() => {
          const png = new Uint8Array([137, 80, 78, 71, 13, 10, 26, 10, 0])
          const data = new DataTransfer()
          data.items.add(new File([png], "a.png", { type: "image/png" }))
          if (#{text}) data.setData("text/plain", "text")
          const given = { bubbles: true, cancelable: true }
          document.getElementById("agent-in").dispatchEvent(
            "#{event}" === "paste"
              ? new ClipboardEvent("paste", { ...given, clipboardData: data })
              : new DragEvent("drop", { ...given, dataTransfer: data }))
        })()
        """
      end

      conn
      |> visit("/next")
      |> assert_has(".phx-connected .which button")
      |> to_agent()
      |> evaluate(give.("paste", true))
      |> evaluate(give.("paste", false))
      |> assert_has(".pictures li", count: 1)
      |> evaluate(give.("drop", false))
      |> assert_has(".pictures li", count: 2)
      |> click(".pictures li:first-child button")
      |> assert_has(".pictures li", count: 1)
      |> press("#agent-in", "Enter")
      |> refute_has(".pictures")
      |> assert_has(".said.text", text: "image/png")
    end

    # A line's indent is the agent's to choose. It must not move code out of sight while the
    # question can be allowed.
    test "shows all the code it asks about, however far it is indented", %{conn: conn} do
      code = "x := 1.\n" <> String.duplicate(" ", 200) <> "Hidden run"

      conn
      |> visit("/next")
      |> assert_has(".phx-connected #box")
      |> to_agent()
      |> type("#agent-in", "mcp evaluate " <> Jason.encode!(%{code: code}))
      |> press("#agent-in", "Enter")
      |> is_asked("x := 1.")
      |> evaluate(
        """
        (() => {
          const line = [...document.querySelectorAll('.may .ln')].at(-1)
          const text = document.createTreeWalker(line, NodeFilter.SHOW_TEXT).nextNode()
          const range = document.createRange()
          range.setStart(text, text.data.indexOf('Hidden'))
          range.setEnd(text, text.data.length)
          const code = range.getBoundingClientRect()
          const box = document.querySelector('.may').getBoundingClientRect()
          const allow = document.querySelector('.may button').getBoundingClientRect()
          const scrolls = [...document.querySelectorAll('.may *')].some((element) =>
            ['auto', 'scroll'].includes(getComputedStyle(element).overflowY))
          return code.width > 0 && code.left >= box.left && code.right <= box.right &&
            code.bottom <= allow.top && !scrolls
        })()
        """,
        fn seen -> assert seen end
      )
      |> click("#agent-stop")
    end
  end
end
