# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.NextWorkspaceTest do
  @moduledoc """
  `/next` against a real workspace (BT-2407, BT-2410): what is run, edited, renamed and undone
  is so in the workspace, each tab has a session of its own, and an Observer changes nothing.

  Needs a workspace and its cookie:

      beamtalk workspace create e2e --background --persistent
      export BT_WORKSPACE_NODE=beamtalk_workspace_e2e@localhost
      export BT_WORKSPACE_COOKIE_FILE=~/.beamtalk/workspaces/e2e/cookie
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  @moduletag :workspace

  # A window begins with what was run before in this workspace.
  setup do
    :ok = BtAttach.Workspace.connect()
    :ok = BtAttachWeb.Live.Next.Runs.forget(%{role: :owner})
  end

  defp open(conn, path) do
    {:ok, view, _html} = live(conn, path)
    refute has_element?(view, ".banner")
    view
  end

  # Run `code` in the Workspace panel: the text of the last value, or `{:bad, text}`.
  defp run(view, code) do
    view |> form("#print-form", code: code) |> render_submit()
    settle(view)
    entry = &(view |> element(".entry:last-child " <> &1) |> render() |> text())

    if has_element?(view, ".entry:last-child .bad"),
      do: {:bad, entry.(".bad")},
      else: entry.(".value")
  end

  defp text(html),
    do:
      html
      |> LazyHTML.from_fragment()
      |> LazyHTML.text()
      |> String.trim_leading("→ ")
      |> String.trim()

  defp settle(view) do
    render_async(view, 30_000)
    if has_element?(view, "#work-stop"), do: settle(view)
  end

  defp tab(conn), do: tab(conn, "tab-#{System.unique_integer([:positive])}")
  defp tab(conn, token), do: put_connect_params(conn, %{"workspace_token" => token})
  defp session(view), do: :sys.get_state(view.pid).socket.assigns.session_pid

  # News of the workspace comes a moment after what caused it.
  defp eventually(fun, tries \\ 120) do
    cond do
      fun.() -> true
      tries == 0 -> false
      true -> Process.sleep(50) && eventually(fun, tries - 1)
    end
  end

  # A class that only this test knows, without a file.
  defp a_class(view, methods \\ "  answer => 41") do
    name = "Probe#{System.unique_integer([:positive])}"
    assert run(view, "Value subclass: #{name}\n#{methods}") =~ name
    on_exit(fn -> BtAttach.Workspace.remove_class(name, "test") end)
    name
  end

  test "what is run gives its value, keeps its names, and says what went wrong", %{conn: conn} do
    view = open(conn, "/next")
    assert run(view, "x := 40") == "40"
    assert run(view, "x + 2") == "42"
    assert {:bad, refused} = run(view, "42 noSuchMessage")
    assert refused =~ "noSuchMessage"
    refute refused =~ "beamtalk_error"
  end

  test "the Transcript is shown as it is written", %{conn: conn} do
    view = open(conn, "/next/transcript")
    line = "written #{System.unique_integer([:positive])}"
    run(view, ~s|Transcript show: "#{line}"|)
    assert eventually(fn -> has_element?(view, ".log", line) end)
  end

  test "two tabs don't see each other's names", %{conn: conn} do
    [one, two] = for _ <- 1..2, do: conn |> tab() |> open("/next")
    run(one, "x := 100")
    run(two, "x := 999")
    assert run(one, "x + 1") == "101"
    assert run(two, "x + 1") == "1000"
  end

  test "a tab that comes back finds its names", %{conn: conn} do
    conn = tab(conn, "back-#{System.unique_integer([:positive])}")
    view = open(conn, "/next")
    run(view, "y := 7")
    session = session(view)
    GenServer.stop(view.pid)

    again = open(conn, "/next")
    assert session(again) == session
    assert run(again, "y * 6") == "42"
    assert again |> open_objects() |> has_element?(".list a", "y")
  end

  defp open_objects(view) do
    render_patch(view, "/next/objects")
    view
  end

  test "the session of a tab that stays away ends", %{conn: conn} do
    view = conn |> tab() |> open("/next")
    session = session(view)
    assert BtAttach.Workspace.session_alive?(session)
    GenServer.stop(view.pid)
    assert eventually(fn -> not BtAttach.Workspace.session_alive?(session) end)
  end

  test "an accepted edit runs, is listed, and is undone", %{conn: conn} do
    view = open(conn, "/next")
    class = a_class(view)
    render_patch(view, "/next/code/#{class}/instance/answer")
    view |> element("#open-method button", "Edit") |> render_click()
    view |> form("form.edit", source: "answer => 42 +") |> render_submit()
    assert has_element?(view, "form.edit .trouble", "Not accepted")
    assert run(view, "#{class} new answer") == "41"

    view |> form("form.edit", source: "answer => 43") |> render_submit()
    refute has_element?(view, "form.edit")
    assert run(view, "#{class} new answer") == "43"

    render_patch(view, "/next/changes")
    assert has_element?(view, ".change", "#{class} » answer")
    render_hook(view, "undo", %{"key" => "#{class} instance answer"})
    assert run(view, "#{class} new answer") == "41"
  end

  test "a method and a class get another name, and go", %{conn: conn} do
    view = open(conn, "/next")
    class = a_class(view, "  answer => 41\n  other => 1")
    on_exit(fn -> BtAttach.Workspace.remove_class(class <> "New", "test") end)

    render_patch(view, "/next/code/#{class}/instance/answer")
    render_hook(view, "structure", %{"what" => "rename-method"})
    view |> form("#structure-form", name: "reply") |> render_submit()
    assert run(view, "#{class} new reply") == "41"

    render_patch(view, "/next/code/#{class}/instance/other")
    method = %{"class" => class, "side" => "instance", "selector" => "other"}
    render_hook(view, "remove", Map.put(method, "what", "method"))
    assert {:bad, _} = run(view, "#{class} new other")

    render_patch(view, "/next/code/#{class}")
    render_hook(view, "structure", %{"what" => "rename-class"})
    view |> form("#structure-form", name: class <> "New") |> render_submit()
    assert run(view, "#{class}New new reply") == "41"

    render_patch(view, "/next/code/#{class}New")
    render_hook(view, "remove", %{"what" => "class", "class" => class <> "New"})
    assert {:bad, _} = run(view, "#{class}New new reply")
  end

  test "the workspace accepts a new name and a removal that were confirmed for the disk", %{
    conn: conn
  } do
    view = open(conn, "/next")
    class = a_class(view)
    new = class <> "New"
    on_exit(fn -> BtAttach.Workspace.remove_class(new, "test") end)

    render_patch(view, "/next/code/#{class}")
    render_hook(view, "structure", %{"what" => "rename-class"})
    view |> form("#structure-form", name: new) |> render_submit()
    save_confirmed(view, "#{new} instance rename-class")
    assert run(view, "#{new} new answer") == "41"

    render_patch(view, "/next/code/#{new}")
    render_hook(view, "remove", %{"what" => "class", "class" => new})
    save_confirmed(view, "#{new} instance remove-class")
    assert {:bad, _} = run(view, "#{new} new answer")
  end

  # The classes here have no file, so the workspace accepts it and has nothing to write.
  defp save_confirmed(view, key) do
    render_patch(view, "/next/changes")

    view
    |> element(~s(button[phx-click="save_confirmed"][phx-value-key="#{key}"]))
    |> render_click()

    assert has_element?(view, "#page [role=status]", "Nothing was written.")
    refute has_element?(view, "#page [role=alert], #page .bad, #page .trouble")
  end

  test "an actor shows what it holds, also after a message changed it", %{conn: conn} do
    view = open(conn, "/next")
    name = "Tally#{System.unique_integer([:positive])}"
    on_exit(fn -> BtAttach.Workspace.remove_class(name, "test") end)
    run(view, "Actor subclass: #{name}\n  state: count = 5\n  up => self.count := self.count + 1")
    run(view, "t := #{name} spawn")
    render_patch(view, "/next/objects/t")
    assert has_element?(view, "#page", "count")
    assert has_element?(view, "#page", "5")
    view |> form("#send-form", message: "up") |> render_submit()
    settle(view)
    assert eventually(fn -> view |> element("#page") |> render() =~ ~r/>\s*6\s*</ end)
  end

  describe "an Observer" do
    setup do
      Application.put_env(:bt_attach, :oidc, %{
        issuer: "https://idp",
        client_id: "id",
        redirect_uri: "https://ide/callback",
        groups_claim: "groups",
        client_secret: "x",
        roles: %{"owner" => ["owners"], "observer" => ["observers"]}
      })

      Application.put_env(:bt_attach, :session_ttl_secs, 3600)

      on_exit(fn ->
        for key <- [:oidc, :session_ttl_secs], do: Application.delete_env(:bt_attach, key)
      end)
    end

    defp observer(conn) do
      Plug.Test.init_test_session(conn, %{
        "bt_user" => %{"sub" => "bob", "groups" => ["observers"]},
        "bt_logged_in_at" => System.system_time(:second),
        "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
      })
    end

    test "reads the code, and what they send to change it is refused", %{conn: conn} do
      view = conn |> observer() |> open("/next/code/Collection/instance/collect%3A")
      assert has_element?(view, "#open-method .bt-code", "collect:")
      refute has_element?(view, "#print-form")

      before = method_source()
      render_hook(view, "print", %{"code" => "Transcript show: 1"})
      render_async(view, 30_000)
      refute has_element?(view, ".entry .value")
      method = %{"class" => "Collection", "side" => "instance", "selector" => "collect:"}
      render_hook(view, "remove", Map.put(method, "what", "method"))
      assert has_element?(view, ".trouble", "Not authorized")
      render_hook(view, "remove", %{"what" => "class", "class" => "Collection"})
      assert method_source() == before
    end

    defp method_source,
      do: BtAttach.Workspace.browse_method_source("Collection", "instance", "collect:")
  end
end
