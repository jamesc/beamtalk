# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.EditorTest do
  @moduledoc """
  What the code editor of `/next` asks for while one types: completions, what a name is, and
  what is wrong. What the edit belongs to is what this page has open, never what the browser
  says (BT-4463, BT-4583), and what comes back is no markup of the author's (BT-4344).
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias BtAttachWeb.StubWorkspaceClient, as: Stub

  # Says what it was asked, and finds the same thing wrong in everything.
  defmodule Asked do
    use BtAttachWeb.StubClientOverrides

    def complete(_pid, code, _self), do: told({:complete, code}, [%{"label" => "increment"}])
    def diagnostics(_pid, code, mode), do: told({:diagnostics, code, mode}, [%{"from" => 0}])

    def diagnostics(_pid, code, mode, path),
      do: told({:diagnostics, code, mode, path}, [%{"from" => 0}])

    defp told(what, answer) do
      send(Application.fetch_env!(:bt_attach, :editor_test), what)
      {:ok, answer}
    end
  end

  defmodule Down do
    use BtAttachWeb.StubClientOverrides
    def connect, do: {:error, {:connect_failed, :ws@host, false}}
  end

  defmodule Silent do
    use BtAttachWeb.StubClientOverrides
    def complete(_pid, _code, _self), do: {:error, {:unreachable, :timeout}}
    def hover(_pid, _code, _context), do: {:error, {:unreachable, :timeout}}
    def diagnostics(_pid, _code, _mode), do: {:error, {:unreachable, :timeout}}
  end

  setup do
    {:ok, _} = Stub.start_state()
    Application.put_env(:bt_attach, :editor_test, self())
    client(Asked)

    on_exit(fn ->
      for key <- [:workspace_client, :editor_test], do: Application.delete_env(:bt_attach, key)
      Stub.stop_state(2_000)
    end)
  end

  defp client(module), do: Application.put_env(:bt_attach, :workspace_client, module)

  defp open(conn, path \\ "/next/code/Counter/instance/increment") do
    {:ok, view, _html} = live(conn, path)
    view
  end

  defp hovered do
    {:hover, _pid, _code, context} = Enum.find(Stub.calls(), &match?({:hover, _, _, _}, &1))
    context
  end

  test "completions and what is wrong come from the workspace", %{conn: conn} do
    view = open(conn)
    render_hook(view, "complete", %{"code" => "Counter inc"})
    assert_reply(view, %{"completions" => [%{"label" => "increment"}]})
    assert_received {:complete, "Counter inc"}

    render_hook(view, "diagnostics", %{"code" => "x :="})
    assert_reply(view, %{"diagnostics" => [%{"from" => 0}]})
  end

  test "`self` is the class of the open edit, whatever the browser says", %{conn: conn} do
    view = open(conn)
    sent = %{"code" => "self make", "tab_id" => "next", "class" => "Evil", "side" => "class"}

    render_hook(view, "hover", sent)
    assert Map.take(hovered(), [:class, :side]) == %{}

    render_hook(view, "edit", %{"what" => "method"})
    render_hook(view, "hover", sent)
    assert Map.take(hovered(), [:class, :side]) == %{class: "Counter", side: "instance"}

    # The box of the Workspace panel edits no class.
    for other <- [Map.delete(sent, "tab_id"), %{sent | "tab_id" => "def:Evil"}] do
      render_hook(view, "hover", other)
      assert Map.take(hovered(), [:class, :side]) == %{}
    end
  end

  test "no file that the browser names is given to the compiler", %{conn: conn} do
    view = open(conn)
    render_hook(view, "edit", %{"what" => "method"})

    for tab <- ["next", "def:Counter", 42, nil] do
      render_hook(view, "diagnostics", %{
        "code" => "x",
        "mode" => "method",
        "tab_id" => tab,
        "source_path" => "/etc/passwd"
      })

      assert_received {:diagnostics, "x", "method"}
      refute_received {:diagnostics, _, _, _}
    end
  end

  test "what a name is comes as text with our own tags only", %{conn: conn} do
    view = open(conn)
    render_hook(view, "hover", %{"code" => "Fetcher fetch:", "before" => 42, "suffix" => []})
    assert_reply(view, %{"hover" => hover})
    assert hover =~ ~s(<pre class="doc-code"><code>== Fetcher class &gt;&gt; fetch:options: ==)
    assert hover =~ ~s(<h4 class="doc-h">Options</h4>)
    assert hover =~ "Fetch &lt;b&gt;url&lt;/b&gt;."
    refute hover =~ "<b>"
  end

  test "the text is checked again once a name was given in this session", %{conn: conn} do
    view = open(conn)
    ours = :sys.get_state(view.pid).socket.assigns.session_id
    given = &send(view.pid, {:beamtalk_announcement, nil, :BindingChanged, nil, %{sessionId: &1}})

    given.("another")
    render(view)
    refute_push_event(view, "lint_refresh", %{}, 50)
    given.(ours)
    assert_push_event(view, "lint_refresh", %{})
  end

  test "without an answer nothing is shown", %{conn: conn} do
    for {client, sent} <- [
          {Down, %{"code" => "Counter"}},
          {Silent, %{"code" => "Counter"}},
          {Asked, %{"code" => 42}},
          {Asked, %{}}
        ] do
      client(client)
      view = open(conn)
      render_hook(view, "complete", sent)
      assert_reply(view, %{"completions" => []})
      render_hook(view, "hover", sent)
      assert_reply(view, %{"hover" => ""})
      render_hook(view, "diagnostics", sent)
      assert_reply(view, %{"diagnostics" => []})
    end
  end
end
