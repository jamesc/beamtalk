# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.NextLiveTest do
  @moduledoc """
  The screen at `/next` (ADR 0169 Phase 1), through the full LiveView stack
  against the stubbed workspace: Code, Objects, Changes and "Go to anything".
  """
  use BtAttachWeb.ConnCase, async: false

  import ExUnit.CaptureLog
  import Phoenix.LiveViewTest
  import BtAttachWeb.WorkspaceDirectory

  alias BtAttachWeb.Live.Next.Objects
  alias BtAttachWeb.Live.Next.Stream
  alias BtAttachWeb.Live.Next.Workspace, as: Work
  alias BtAttachWeb.StubWorkspaceClient, as: Stub

  # `eval` tells the test that it began, and answers when the test says so.
  defmodule Gated do
    use BtAttachWeb.StubClientOverrides

    def eval(pid, code) do
      {test, gate} = Application.fetch_env!(:bt_attach, :next_eval_gate)
      send(test, {:evaluating, code, self()})

      receive do
        ^gate -> Stub.eval(pid, code)
        {^gate, :crash} -> raise "crashed"
      end
    end
  end

  # An evaluation that takes longer than the workspace is waited for.
  defmodule TooSlow do
    use BtAttachWeb.StubClientOverrides

    def eval(_pid, code) when code in ["slow", "Workspace sync"],
      do: {:error, {:unreachable, :timeout}, "", []}

    def eval(pid, code), do: Stub.eval(pid, code)

    def interrupt(pid) do
      send(Application.fetch_env!(:bt_attach, :too_slow_test), {:interrupted, pid})
      :ok
    end
  end

  defmodule Unreachable do
    use BtAttachWeb.StubClientOverrides

    def connect, do: {:error, {:connect_failed, :ws@host, false}}
  end

  defmodule NoTranscript do
    use BtAttachWeb.StubClientOverrides

    def subscribe_transcript(_pid), do: {:badrpc, :nodedown}
  end

  defmodule NoBindings do
    use BtAttachWeb.StubClientOverrides

    def subscribe_bindings(_pid), do: {:badrpc, :nodedown}
  end

  defmodule NoUndo do
    use BtAttachWeb.StubClientOverrides

    def revert(_class, _selector, _side), do: {:error, "Methods edited since would be lost: f"}
  end

  defmodule NoStructure do
    use BtAttachWeb.StubClientOverrides

    def remove_method(_class, _selector, _side, _author), do: {:error, "It is needed"}
    def remove_class(_class, _author), do: {:error, "Ledger extends it"}
    def rename_method(_class, _old, _new, _side, _author), do: {:error, "There is one already"}
    def rename_class(_class, _new, _author), do: {:error, "That name is taken"}
  end

  # The class lost its own method, and inherits one with the same text.
  defmodule Inherited do
    use BtAttachWeb.StubClientOverrides

    def browse_method_source(class, side, selector) do
      {:value, method} =
        Stub.browse_method_source(class, side, selector)

      {:value, %{method | "version" => "none"}}
    end

    def save_method(_class, _selector, _source, _side, _author, _base_version) do
      {:error,
       {:beamtalk_error, :stale_edit, :Workspace, :undefined, "It has changed since",
        "Nothing was saved.", %{}}}
    end
  end

  defmodule NoSenders do
    use BtAttachWeb.StubClientOverrides

    def senders_of(_selector), do: {:error, :unreachable}
  end

  # A protocol's method while the compiler does not answer.
  defmodule Unreadable do
    use BtAttachWeb.StubClientOverrides

    def browse_method_source(class, side, selector) do
      {:value, method} =
        Stub.browse_method_source(class, side, selector)

      {:value, %{method | "source" => nil, "version" => nil}}
    end
  end

  # Documentation with examples, one of them written to break out of an attribute.
  defmodule Examples do
    use BtAttachWeb.StubClientOverrides

    def browse_class_definition(class) do
      {:value, definition} = Stub.browse_class_definition(class)

      comment = """
      Counts.

      ```beamtalk
      c := Counter spawn
      c increment  // => 1
      ```

      ```erlang
      counter:start().
      ```

      ```beamtalk
      "\\"><script>alert(1)</script>"
      ```
      """

      {:value, %{definition | "comment" => comment}}
    end

    def browse_method_source(class, side, selector) do
      {:value, method} = Stub.browse_method_source(class, side, selector)
      {:value, %{method | "doc" => "Add one.\n\n```beamtalk\nCounter spawn increment\n```"}}
    end
  end

  setup %{conn: conn} do
    Application.put_env(:bt_attach, :workspace_client, Stub)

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
      Application.delete_env(:bt_attach, :workspace_client)
      Application.delete_env(:bt_attach, :oidc)
      Application.delete_env(:bt_attach, :session_ttl_secs)
      Stub.stop_state(2_000)
    end)

    {:ok, _} = Stub.start_state()
    {:ok, conn: as(conn, "owners"), observer: as(conn, "observers")}
  end

  defp as(conn, group) do
    Plug.Test.init_test_session(conn, %{
      "bt_user" => %{"sub" => "alice", "groups" => [group]},
      "bt_logged_in_at" => System.system_time(:second),
      "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
    })
  end

  defp open(conn, path) do
    {:ok, view, _html} = live(conn, path)
    view
  end

  # Without sign-in, on a workspace of this machine: what outlives the window is kept.
  defp one_person(home) do
    Application.delete_env(:bt_attach, :oidc)
    workspace_directory(home)
  end

  # Run `code` in the Workspace panel, to the end of its last statement.
  defp run_code(view, code) do
    view |> form("#print-form", code: code) |> render_submit()
    settle(view)
  end

  defp settle(view) do
    render_async(view)
    if has_element?(view, "#work-stop"), do: settle(view), else: view
  end

  defp evals, do: for({:eval, code} <- Enum.reverse(Stub.calls()), do: code)

  # From here on an evaluation waits until it is sent what this answers.
  defp gate_eval do
    gate = make_ref()
    Application.put_env(:bt_attach, :next_eval_gate, {self(), gate})
    Application.put_env(:bt_attach, :workspace_client, Gated)
    on_exit(fn -> Application.delete_env(:bt_attach, :next_eval_gate) end)
    gate
  end

  # End the session, and wait until the page has heard of it: a killed process is
  # reported to whoever watches it some time after `Process.exit/2` returns.
  defp lose_session(view) do
    Process.exit(:sys.get_state(view.pid).socket.assigns.session_pid, :kill)
    wait_for_loss(view, 100)
  end

  defp wait_for_loss(view, tries) do
    cond do
      has_element?(view, ".banner") -> :ok
      tries == 0 -> flunk("the page never said the session went away")
      true -> Process.sleep(10) && wait_for_loss(view, tries - 1)
    end
  end

  # What the code blocks on the page say, without markup.
  defp code(view, selector \\ ".open .bt-code .ln") do
    view
    |> render()
    |> LazyHTML.from_document()
    |> LazyHTML.query(selector)
    |> Enum.map(&LazyHTML.text/1)
  end

  defp actor(class, n \\ 1) do
    pid = spawn(fn -> Process.sleep(:infinity) end)
    on_exit(fn -> Process.exit(pid, :kill) end)

    {{:beamtalk_object, String.to_atom(class), :"bt@#{class}", pid},
     %{
       pid: pid,
       pid_text: "<0.#{900 + n}.0>",
       class: String.to_atom(class),
       module: :"bt@#{class}",
       system: false
     }}
  end

  # A test run that does not end by itself.
  defmodule EndlessTests do
    use BtAttachWeb.StubClientOverrides

    def start_tests(_run, _of, _program), do: Process.sleep(:infinity)
  end

  @increment "/next/code/Counter/instance/increment"

  describe "the Erlang behind a native class" do
    @read_line "/next/code/Subprocess/instance/readLine"

    test "a native method shows the function it runs, and leads to it in the file",
         %{conn: conn} do
      view = open(conn, @read_line)

      assert code(view, "#open-method .bt-code.erl .ln") == [
               "handle_call({readLine, []}, From, State) ->",
               "    {noreply, State}."
             ]

      view |> element("#open-method a", "beamtalk_subprocess:handle_call/3") |> render_click()
      assert_patch(view, "/next/erlang/Subprocess/instance/readLine")
      assert has_element?(view, "h1", "beamtalk_subprocess")
      assert has_element?(view, "#marked-line", "handle_call({readLine, []}")
      assert has_element?(view, ".list .item.on", "Subprocess")

      view |> element(".crumbs a", "Subprocess") |> render_click()
      assert_patch(view, "/next/code/Subprocess")
      refute has_element?(view, ".erl")
    end

    test "without a known function the method names the module only", %{conn: conn} do
      view = open(conn, "/next/code/Subprocess/instance/writeLine%3A")
      assert has_element?(view, "#open-method a[href$='writeLine%3A']", "beamtalk_subprocess")
      refute has_element?(view, "#open-method .erl")
    end

    test "the class page leads to the whole file, which marks nothing", %{conn: conn} do
      view = open(conn, "/next/code/Subprocess")
      view |> element(".title a", "beamtalk_subprocess") |> render_click()
      assert_patch(view, "/next/erlang/Subprocess")
      assert has_element?(view, ".erl .ln", "handle_call({readLine")
      refute has_element?(view, "#marked-line")
    end

    test "a module without its source, and a class without Erlang, say so", %{conn: conn} do
      view = open(conn, "/next/erlang/Headless")
      assert has_element?(view, "h1", "beamtalk_headless")
      assert has_element?(view, "#page", "came without its source")

      view = open(conn, "/next/erlang/Counter")
      assert has_element?(view, "#page [role=alert]", "not native-backed")
      refute has_element?(open(conn, @increment), ".erl")
    end

    test "an observer can read it too", %{observer: conn} do
      view = open(conn, @read_line)
      assert has_element?(view, "#open-method .erl .ln", "handle_call({readLine")
    end
  end

  describe "getting in" do
    test "a visitor who is not signed in is sent to sign in", %{conn: conn} do
      signed_out = Plug.Test.init_test_session(conn, %{"bt_user" => nil})
      assert {:error, {:redirect, _}} = live(signed_out, "/next")
    end

    test "a project whose files are not loaded is said so, and can be loaded", %{conn: conn} do
      Stub.set_project(%{name: "bank"})
      # A class without a file, such as one typed in, is not one of the project's files.
      Stub.set_browse_classes([
        %{"name" => "Object", "source_origin" => "stdlib", "source_file" => "object.bt"},
        %{"name" => "Typed", "source_origin" => "project", "source_file" => nil}
      ])

      view = open(conn, "/next")
      assert has_element?(view, "strong.project", "bank")
      # The app's list, which the app shows for this address and nothing else.
      assert has_element?(view, ~s|a.in-app[href="beamtalk-app:projects"]|, "bank")
      assert has_element?(view, ".unloaded", "No file of bank is loaded yet")
      # It can have hundreds of classes that aren't known yet.
      assert row(view, "First steps") == nil

      # The stub evaluates nothing, so the loaded classes come from here.
      Stub.set_browse_classes(
        for n <- ["Account", "Zebra"],
            do: %{"name" => n, "source_origin" => "project", "source_file" => n}
      )

      view |> element(".unloaded button", "Load the project") |> render_click()
      render_async(view)
      # Loading is not something the person wrote, so it is not in the list.
      refute has_element?(view, ".entry")
      refute has_element?(view, ".unloaded")
      assert has_element?(view, ".facts a[href='/next/code/Account']", "Account")
    end

    test "a project that has no files is not offered to be loaded again", %{conn: conn} do
      Stub.set_project(%{name: "bank"})
      Stub.set_browse_classes([%{"name" => "Typed", "source_origin" => "project"}])
      Stub.put_eval_result({:ok, %{errors: [], unchangedCount: 0}, "", []})
      view = open(conn, "/next")
      view |> element(".unloaded button", "Load the project") |> render_click()
      render_async(view)
      refute has_element?(view, ".unloaded")
      assert has_element?(view, ".facts a[href='/next/code/Typed']", "Typed")

      # The session ends with the workspace, and a new one has loaded nothing.
      lose_session(view)
      Stub.set_browse_classes([%{"name" => "Object", "source_origin" => "stdlib"}])
      view |> element(".banner button") |> render_click()
      assert has_element?(view, ".unloaded button", "Load the project")
    end

    test "loading the project shows the compiler's warnings, each with its hint", %{conn: conn} do
      Stub.set_project(%{name: "bank"})
      Stub.set_browse_classes([%{"name" => "Object", "source_origin" => "stdlib"}])

      Stub.put_eval_result(
        {:ok, %{errors: [], unchangedCount: 0}, "",
         [
           %{
             message: "No class is called `Nowhere`. In src/a.bt at line 10",
             hint: "Not defined."
           },
           %{message: "Integer has no `foo`. In src/a.bt at line 9", hint: nil}
         ]}
      )

      view = open(conn, "/next")
      view |> element(".unloaded button", "Load the project") |> render_click()
      render_async(view)

      assert view
             |> element(".entry .amber")
             |> render()
             |> LazyHTML.from_fragment()
             |> LazyHTML.text() =~
               "Warning: No class is called Nowhere. In src/a.bt at line 10\nHint: Not defined.\n" <>
                 "Warning: Integer has no"
    end

    for {what, reply} <- [
          {"that fails", {:error, "no project here", "", []}},
          {"with errors", {:ok, %{errors: [%{path: "a.bt"}], unchangedCount: 0}, "", []}}
        ] do
      @reply reply
      test "a load #{what} can be tried again", %{conn: conn} do
        Stub.set_project(%{name: "bank"})
        Stub.set_browse_classes([%{"name" => "Object", "source_origin" => "stdlib"}])
        Stub.put_eval_result(@reply)
        view = open(conn, "/next")
        view |> element(".unloaded button", "Load the project") |> render_click()
        render_async(view)
        assert has_element?(view, ".unloaded button:not([disabled])", "Load the project")
      end
    end

    test "a project with a running class from a file is not offered to be loaded", %{conn: conn} do
      Stub.set_project(%{name: "bank"})

      Stub.set_browse_classes([
        %{"name" => "Counter", "source_origin" => "project", "source_file" => "counter.bt"}
      ])

      view = open(conn, "/next")
      assert has_element?(view, "h1", "bank")
      assert has_element?(view, ".facts a[href='/next/code/Counter']", "Counter")
      refute has_element?(view, ".unloaded")
    end

    test "an Observer is told that nothing is loaded, without a button", %{observer: conn} do
      Stub.set_project(%{name: "bank"})
      Stub.set_browse_classes([%{"name" => "Object", "source_origin" => "stdlib"}])
      view = open(conn, "/next")
      assert has_element?(view, ".unloaded", "is loaded yet")
      refute has_element?(view, ".unloaded button")
    end

    test "a workspace without a project opens on the first class there is", %{conn: conn} do
      Stub.set_project(nil)
      view = open(conn, "/next")
      assert has_element?(view, "strong.project", "Beamtalk")
      assert has_element?(view, "h1", "Counter")
    end

    test "a workspace that is not there is said so, and Connect again gets in", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, Unreachable)
      view = open(conn, "/next")
      assert has_element?(view, ".banner", "doesn't answer")

      Application.put_env(:bt_attach, :workspace_client, Stub)
      view |> element(".banner button") |> render_click()
      refute has_element?(view, ".banner")
      assert has_element?(view, "h1", "Counter")
    end

    test "a refused subscription is said so", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, NoTranscript)
      assert has_element?(open(conn, "/next"), ".banner", "Not connected")
    end

    test "a subscription that half worked is dropped again", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, NoBindings)
      view = open(conn, "/next")
      assert has_element?(view, ".banner", "Not connected")
      assert {:unsubscribe_all, view.pid} in Stub.calls()
    end

    test "without a session another address does not show the last page", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      lose_session(view)
      render_patch(view, "/next/code/Integer")
      refute has_element?(view, "h1", "Counter")
      assert has_element?(view, ".banner", "Not connected, so what you see")
    end

    test "going back to /next opens what it opened on, not the class left", %{conn: conn} do
      view = open(conn, "/next")
      assert has_element?(view, "h1", "Counter")
      render_patch(view, "/next/code/Ledger")
      assert has_element?(view, "h1", "Ledger")

      # Not even when an earlier class was loaded meanwhile.
      {:value, rows} = Stub.browse_classes()
      counter = Enum.find(rows, &(&1["name"] == "Counter"))
      Stub.set_browse_classes([%{counter | "name" => "Aardvark"} | rows])
      send(view.pid, :next_code)

      render_patch(view, "/next")
      assert has_element?(view, "h1", "Counter")
    end

    test "when the session dies the page says so and stops offering to run code", %{conn: conn} do
      view = open(conn, "/next")
      assert has_element?(view, "#print-form")
      # The browser tab keeps the text for the person signed in, and nobody else.
      alice = BtAttachWeb.Live.WorkspaceSession.scope_token("work", %{"sub" => "alice"})
      assert has_element?(view, ~s(#work-cm[data-owner="#{alice}"]))
      lose_session(view)
      assert has_element?(view, ".banner", "Not connected, so what you see")
      refute has_element?(view, "#print-form")
    end

    # Answers `connect/0` as the application's environment says.
    defmodule Restarting do
      use BtAttachWeb.StubClientOverrides

      def connect do
        send(Application.fetch_env!(:bt_attach, :restarting_test), :asked)
        Application.fetch_env!(:bt_attach, :restarting)
      end
    end

    test "connects again by itself once the project is back", %{conn: conn} do
      gone = {:error, {:connect_failed, :ws@host, false}}

      put = &Application.put_env(:bt_attach, &1, &2)
      long = Application.fetch_env!(:bt_attach, :look_again_ms)

      on_exit(fn ->
        put.(:look_again_ms, long)
        for key <- [:restarting, :restarting_test], do: Application.delete_env(:bt_attach, key)
      end)

      put.(:restarting_test, self())
      put.(:restarting, :ok)
      put.(:look_again_ms, 20)
      put.(:workspace_client, Restarting)

      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      typed = "increment => self.value := 7"
      render_change(view, "draft", %{"source" => typed})
      assert_receive :asked

      put.(:restarting, gone)
      lose_session(view)
      for _ <- 1..3, do: assert_receive(:asked, 2_000)
      assert has_element?(view, ".banner", "If it has stopped")

      put.(:restarting, :ok)
      assert eventually(fn -> has_element?(view, ".banner.calm", "names you gave") end)
      refute has_element?(view, ".banner", "doesn't answer")
      # What was typed is still there, in the open editor.
      assert :sys.get_state(view.pid).socket.assigns.editing.text == typed

      # A click that was on its way when the page connected by itself.
      render_click(view, "reconnect")
      assert has_element?(view, ".banner.calm", "names you gave")

      view |> element(".banner.calm button") |> render_click()
      refute has_element?(view, ".banner")
    end

    defp eventually(check, tries \\ 200) do
      check.() or (tries > 0 and Process.sleep(10) == :ok and eventually(check, tries - 1))
    end

    test "news of a dead session's objects does not take the page down", %{conn: conn} do
      view = open(conn, "/next/objects")
      lose_session(view)
      assert has_element?(view, ".banner", "Not connected, so what you see")

      send(view.pid, :next_object)
      send(view.pid, {:beamtalk_announcement, nil, :BindingChanged, nil, %{}})
      assert has_element?(view, ".banner", "Not connected, so what you see")
    end
  end

  describe "the project's application (BT-7373)" do
    @failed %{
      state: "failed",
      name: "bank",
      reason: "BANK_DB is not set",
      report: "BANK_DB is not set\nIt was raised in BankSupervisor class >> children",
      missing: ["BANK_DB"]
    }

    test "one that did not start is said so, with the reason, and can be tried again", %{
      conn: conn
    } do
      Stub.set_application(@failed)
      Stub.set_start_application({:ok, %{@failed | state: "running"}})
      view = open(conn, "/next/changes")

      assert has_element?(view, ".banner.app", "The application isn't running.")
      assert has_element?(view, ".banner.app", "BANK_DB is not set")
      assert has_element?(view, ".banner code", "beamtalk workspace start --env BANK_DB")
      assert has_element?(view, ".banner details pre", "BankSupervisor")

      # Once for a wide window, and once below "More" for a narrow one.
      assert has_element?(view, ".banner details .on-narrow button", "set it in the Workspace")
      view |> element(".banner > .on-wide button", "set it in the Workspace") |> render_click()
      assert_push_event(view, "work_add", %{text: ~s|System setEnv: "BANK_DB" value: ""|})

      view |> element(".banner button", "Try again") |> render_click()
      render_async(view)
      refute has_element?(view, ".banner")
      assert {:start_application} in Stub.calls()
    end

    test "on a phone it is said on the first page only", %{conn: conn} do
      Stub.set_application(@failed)
      assert has_element?(open(conn, "/next"), ".banner.app:not(.on-wide)")
      assert has_element?(open(conn, "/next/changes"), ".banner.app.on-wide")
    end

    test "the command names a workspace that was opened by a name", %{conn: conn} do
      Stub.set_application(Map.put(@failed, :workspace, "staging"))
      view = open(conn, "/next")

      assert has_element?(
               view,
               ".banner code",
               "beamtalk workspace start --workspace staging --env BANK_DB"
             )
    end

    test "while it starts there is no button, and a new failure stands there after it", %{
      conn: conn
    } do
      Stub.set_application(%{@failed | state: "starting"})
      view = open(conn, "/next")
      refute has_element?(view, ".banner details")
      refute has_element?(view, ".banner code")
      assert has_element?(view, ".banner", "The application is starting…")
      refute has_element?(view, ".banner button")

      Stub.set_application(%{@failed | reason: "The port is taken", report: nil, missing: []})
      send(view.pid, {:beamtalk_announcement, make_ref(), :ApplicationChanged, nil, %{}})
      assert has_element?(view, ".banner", "The port is taken")
      refute has_element?(view, ".banner details")
      refute has_element?(view, ".banner code")

      Stub.set_application(%{@failed | state: "running"})
      send(view.pid, {:beamtalk_announcement, make_ref(), :ApplicationChanged, nil, %{}})
      refute has_element?(view, ".banner")
    end

    test "a report that says nothing more than the line is left out", %{conn: conn} do
      Stub.set_application(%{
        @failed
        | reason: "The bank can't open port 4000. It is in use already.",
          report: "The bank can't open port 4000\nIt is in use already.",
          missing: []
      })

      view = open(conn, "/next")
      assert has_element?(view, ".banner .why .on-wide", "It is in use already.")
      refute has_element?(view, ".banner pre")
      assert has_element?(view, ".banner details.on-narrow", "It is in use already.")
    end

    test "a request that failed says why, and the line stays", %{conn: conn} do
      Stub.set_application(@failed)
      Stub.set_start_application({:error, {:unreachable, :timeout}})
      view = open(conn, "/next")
      view |> element(".banner button", "Try again") |> render_click()
      render_async(view)
      assert has_element?(view, ".banner .bad")
      assert has_element?(view, ".banner button", "Try again")

      # Nor can it be told how it is: what is known stays.
      Stub.set_application({:error, {:unreachable, :timeout}})
      view |> element(".banner button", "Try again") |> render_click()
      render_async(view)
      assert has_element?(view, ".banner .bad")
      assert has_element?(view, ".banner", "BANK_DB is not set")
      assert has_element?(view, ".banner button", "Try again")
    end

    test "a needed package that did not start is said for a project without one", %{conn: conn} do
      Stub.set_application(%{@failed | name: nil})
      assert has_element?(open(conn, "/next"), ".banner button", "Try again")
    end

    test "one that was not to start, or ended, can be started", %{conn: conn} do
      for {state, said} <- [
            {"not_started", "The project was opened without it."},
            {"stopped", "The application has stopped."}
          ] do
        Stub.set_application(%{@failed | state: state, reason: nil, report: nil, missing: []})
        view = open(conn, "/next")
        assert has_element?(view, ".banner", said)
        assert has_element?(view, ".banner button", "Start it")
      end
    end

    test "an observer sees why, and cannot start it", %{observer: conn} do
      Stub.set_application(@failed)
      view = open(conn, "/next")
      assert has_element?(view, ".banner", "BANK_DB is not set")
      refute has_element?(view, ".banner button")
      render_hook(view, "start_application", %{})
      refute {:start_application} in Stub.calls()
    end
  end

  describe "Code" do
    test "opens on the project's first class, with the library folded away", %{conn: conn} do
      view = open(conn, "/next")
      assert has_element?(view, "h1", "Counter")
      assert has_element?(view, ".list .item", "Ledger")
      refute has_element?(view, ".list .item", "Object")

      view |> element(~s(.fold[phx-value-key="stdlib"])) |> render_click()
      assert has_element?(view, ".list .item", "Object")
    end

    test "a class loaded earlier in the alphabet does not take the page", %{conn: conn} do
      view = open(conn, "/next")
      {:value, rows} = Stub.browse_classes()
      counter = Enum.find(rows, &(&1["name"] == "Counter"))
      Stub.set_browse_classes([%{counter | "name" => "Aardvark"} | rows])

      send(view.pid, :next_code)
      assert has_element?(view, ".list .item", "Aardvark")
      assert has_element?(view, "h1", "Counter")
    end

    test "a definition whose default has no text says so", %{conn: conn} do
      note = "The field probe has a default that is not shown"
      assert conn |> open("/next/code/Sampled") |> has_element?("details.def p", note)
      refute conn |> open("/next/code/Counter") |> has_element?("details.def p")
    end

    test "a project with folders opens on the one of its class, and a dependency on its package",
         %{conn: conn} do
      {:value, rows} = Stub.browse_classes()

      Stub.set_browse_classes(
        for row <- rows do
          if row["name"] == "Ledger",
            do: %{row | "source_file" => "src/books/ledger.bt"},
            else: row
        end
      )

      fold = &~s(.fold[phx-value-key="#{&1}"][aria-expanded="#{&2}"])
      view = open(conn, "/next")
      assert has_element?(view, ".order .on", "Folders")
      assert has_element?(view, ".list .item", "Counter")
      assert has_element?(view, fold.("project/books", false), "1")

      # Opened for the class on the page, once: what the reader closes stays closed.
      view = open(conn, "/next/code/Ledger")
      assert has_element?(view, ".below .item.on", "Ledger")
      view |> element(fold.("project/books", true)) |> render_click()
      send(view.pid, :next_code)
      assert has_element?(view, fold.("project/books", false))

      # Its file moves: the row goes with it, and stays in sight.
      Stub.set_browse_classes(
        for row <- rows do
          if row["name"] == "Ledger",
            do: %{row | "source_file" => "src/old/ledger.bt"},
            else: row
        end
      )

      send(view.pid, :next_code)
      assert has_element?(view, fold.("project/old", true))
      assert has_element?(view, ".below .item.on", "Ledger")

      # The choice outlives the next class.
      view |> element(".order button", "A–Z") |> render_click()
      view |> element(~s(.list .item[style][href="/next/code/Counter"])) |> render_click()
      assert has_element?(view, ".order .on", "A–Z")
      refute has_element?(view, ".fold", "old")

      view = open(conn, "/next/code/HttpClient")
      assert has_element?(view, fold.("package:HTTP", true))
      assert has_element?(view, ".below .item.on", "HttpClient")
      view |> form("#class-filter", q: "httpc") |> render_change()
      assert has_element?(view, ".list .item .note", "HTTP")
    end

    test "the class filter looks in every group", %{conn: conn} do
      view = open(conn, "/next")
      view |> form("#class-filter", q: "obj") |> render_change()
      assert has_element?(view, ".list .item", "Object")
      refute has_element?(view, ".list .item", "Counter")

      view |> form("#class-filter", q: "zzz") |> render_change()
      assert has_element?(view, ".list", "Nothing matches")
    end

    test "a class names what it conforms to, also once that changes", %{observer: conn} do
      on_exit(fn -> Stub.set_protocols([]) end)
      view = open(conn, "/next/code/Counter")
      refute has_element?(view, "#conforms-to")

      told = fn protocols ->
        Stub.set_protocols(protocols)
        send(view.pid, :next_code)
        render_async(view)
      end

      told.([
        %{"name" => "Comparable", "used" => true},
        %{"name" => "Printable", "used" => false}
      ])

      assert has_element?(
               view,
               "#conforms-to",
               "Conforms to: Comparable (declared), Printable"
             )

      assert has_element?(view, "#conforms-to a[href='/next/code/Printable']")

      told.([])
      refute has_element?(view, "#conforms-to")
    end

    test "a protocol says when its classes could not be read", %{observer: conn} do
      Stub.fail_lists(true)
      on_exit(fn -> Stub.fail_lists(false) end)
      view = open(conn, "/next/code/Printable")
      assert has_element?(view, ".sec .trouble")
      refute has_element?(view, ".sec", "No class does.")
    end

    test "a protocol names the classes that conform to it", %{observer: conn} do
      view = open(conn, "/next/code/Printable")
      view |> element("#page .sec a", "Counter") |> render_click()
      assert_patch(view, "/next/code/Counter")
      refute has_element?(view, "h2", "Conforming classes")
    end

    test "a class lists its methods under the headings of its source", %{conn: conn} do
      Stub.seed_categories("Counter", %{
        "has_dividers" => true,
        "categories" => [
          %{
            "name" => "Counting",
            "methods" => [
              %{"selector" => "increment", "side" => "instance"},
              # In the file, but no longer in the running class.
              %{"selector" => "gone", "side" => "instance"}
            ]
          }
        ]
      })

      view = open(conn, "/next/code/Counter")
      assert has_element?(view, ".sec h2", "Counting")
      assert has_element?(view, ".sec h2", "Not under a heading")
      assert has_element?(view, ".sel", "increment")
      refute has_element?(view, ".sel", "gone")
    end

    test "a method opens in place, at an address of its own, and closes again", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element(".sel", "increment") |> render_click()
      assert_patch(view, @increment)
      assert code(view) == ["increment => self.value := self.value + 1"]
      assert has_element?(view, ".open .doc", "Increment the counter by one")
      assert has_element?(view, ~s(.open .doc a[href="/next/code/Ledger"]), "Ledger")
      refute has_element?(view, ".open .doc a", "Missing")

      assert has_element?(
               view,
               ~s|.open .doc a[href="/next/code/Ledger/instance/withValue%3A"]|,
               "Ledger » withValue:"
             )

      assert has_element?(view, ".open .doc-see li", "Ledger » gone")
      refute has_element?(view, ".open .doc a", "gone")

      view |> element(".sel", "increment") |> render_click()
      assert_patch(view, "/next/code/Counter")
      refute has_element?(view, "#open-method")
    end

    test "it shows who else has the name and who sends it", %{conn: conn} do
      Stub.set_implementors("increment", [
        %{"class" => "Counter", "class_side" => false, "method" => "increment"},
        %{"class" => "Ledger", "class_side" => true, "method" => "increment"}
      ])

      Stub.set_senders("increment", [
        %{"class" => "Clock", "class_side" => false, "method" => "tick"}
      ])

      view = open(conn, @increment)
      assert has_element?(view, ".refs", "Ledger class » increment")
      refute has_element?(view, ".refs", "Counter » increment")
      assert has_element?(view, ".refs a", "Clock » tick")

      view |> element(".refs .all") |> render_click()
      assert_patch(view, "/next/uses/increment")
      assert has_element?(view, "p", "2 methods with this name, sent from 1 method")
      assert has_element?(view, ~s(a[href="/next/code/Clock/instance/tick"]))
      assert has_element?(view, ~s(a[href="/next/code/Ledger/class/increment"]))
    end

    test "who has and who sends a method is not none when it can't be read", %{conn: conn} do
      Stub.fail_lists(true)
      on_exit(fn -> Stub.fail_lists(false) end)

      view = open(conn, @increment)
      assert length(code(view, ".refs .trouble")) == 2
      refute has_element?(view, ".refs", "Only here")
      refute has_element?(view, ".refs", "Nothing sends it by name")

      view = open(conn, "/next/uses/increment")
      assert length(code(view, "#page .trouble")) == 2
      refute has_element?(view, "#page", "0 methods")
      refute has_element?(view, "#page", "Nothing here has a method")
      refute has_element?(view, "#page", "Nothing sends it by name")
    end

    test "a method the compiler wrote has no source and no Edit", %{conn: conn} do
      view = open(conn, "/next/code/Counter/instance/withValue%3A")
      assert has_element?(view, "#open-method", "The compiler wrote this one")
      refute has_element?(view, "#open-method button", "Edit")
    end

    test "a source that cannot be read is not said to be missing", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, Unreadable)
      view = open(conn, @increment)
      assert has_element?(view, "#open-method", "Its source could not be read")
      refute has_element?(view, "#open-method", "has no source")
    end

    test "an address of a method that is gone says so", %{conn: conn} do
      view = open(conn, "/next/code/Counter/instance/old%3A")
      assert has_element?(view, ".trouble", "Counter has no method old:")
    end

    test "a class that cannot be read says why", %{conn: conn} do
      Stub.fail_class_definition(true)
      assert has_element?(open(conn, "/next/code/Counter"), ".trouble")
    end

    test "inherited methods are listed under the class they come from", %{conn: conn} do
      Stub.set_browse_classes([
        %{"name" => "Counter", "source_origin" => "project", "superclass" => "Ledger"},
        %{"name" => "Ledger", "source_origin" => "project", "superclass" => nil}
      ])

      view = open(conn, "/next/code/Counter")
      refute has_element?(view, ".sec h2", "From Ledger")
      view |> element("button", "Inherited too") |> render_click()
      assert has_element?(view, ".sec h2", "From Ledger")
      assert has_element?(view, ~s(a.sel[href="/next/code/Ledger/instance/increment"]))

      view |> form("#method-filter", q: "zzz") |> render_change()
      assert has_element?(view, "p", "No method matches")
    end
  end

  describe "editing" do
    test "Accept makes the code live, lists the change and closes the editor", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      assert has_element?(view, "#open-method textarea[name=source]", "self.value + 1")

      new = "increment => self.value := self.value + 2"
      view |> form("#open-method form.edit") |> render_submit(%{source: new})

      assert {:save, "Counter", "increment", "instance"} in Stub.calls()
      assert code(view) == [new]
      refute has_element?(view, "form.edit")
      assert has_element?(view, ".tab .count", "1")
    end

    test "a refusal keeps the text and says why", %{conn: conn} do
      Stub.put_save_result({:error, {:compile_error, "Expected ')'"}})
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => ("})

      assert has_element?(view, "form.edit .trouble", "the old code is still running")
      assert has_element?(view, "form.edit")
      refute has_element?(view, ".tab .count")
    end

    test "typed text survives leaving the page, and is listed under Changes", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})

      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".block", "Typed, not accepted")
      # Straight back: the editor is still open, with what was typed.
      view |> element(".block a", "Counter » increment") |> render_click()
      assert has_element?(view, "textarea[name=source]", "increment => 42")

      # By way of another class: closed, and the text is kept.
      view |> element(".list .item", "Ledger") |> render_click()
      refute has_element?(view, "form.edit")
      view |> element(~s(.list .item[style][href="/next/code/Counter"])) |> render_click()
      view |> element(".sel", "increment") |> render_click()
      view |> element("#open-method button", "Go on editing") |> render_click()
      assert has_element?(view, "textarea[name=source]", "increment => 42")

      view |> element("form.edit button", "Cancel") |> render_click()
      assert has_element?(view, "#open-method button", "Edit")
      refute has_element?(view, "#open-method", "did not accept")
    end

    test "the comment of a class is changed in place", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element("button", "Edit comment") |> render_click()
      assert has_element?(view, "form.edit textarea[name=source]", "The Counter class.")
      refute has_element?(view, "button", "Edit comment")
      refute has_element?(view, "form.edit .cm-wrap")

      view |> form("form.edit") |> render_submit(%{source: "  "})
      assert has_element?(view, "form.edit", "Write something first.")

      view |> form("form.edit") |> render_submit(%{source: "Counts *up*."})
      assert {:save_class_comment, "Counter", "Counts *up*."} in Stub.calls()
      refute has_element?(view, "form.edit")
      assert has_element?(view, ".doc", "Counts up.")
    end

    test "a class without a comment gets its first one", %{conn: conn} do
      Stub.put_class_comment("Counter", nil)
      view = open(conn, "/next/code/Counter")
      view |> element("button", "Add comment") |> render_click()
      view |> form("form.edit") |> render_submit(%{source: "Counts."})
      assert has_element?(view, ".doc", "Counts.")
      assert has_element?(view, "button", "Edit comment")
    end

    test "a comment that changed meanwhile is replaced only when told", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element("button", "Edit comment") |> render_click()
      Stub.put_class_comment("Counter", "Theirs.")

      for _ <- 1..2 do
        view |> form("form.edit") |> render_submit(%{source: "Mine."})
        assert has_element?(view, "form.edit .running", "Theirs.")
      end

      refute Enum.any?(Stub.calls(), &match?({:save_class_comment, _, _}, &1))

      view
      |> form("form.edit", %{source: "Mine."})
      |> put_submitter("button[name=over]")
      |> render_submit()

      assert has_element?(view, ".doc", "Mine.")
    end

    test "a refused comment says why when the one there now can't be read", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element("button", "Edit comment") |> render_click()
      Stub.put_class_comment("Counter", "Theirs.")
      Stub.hide_comment_version(true)

      view |> form("form.edit") |> render_submit(%{source: "Mine."})
      assert has_element?(view, "form.edit", "It has changed since")
    end

    test "a typed comment is kept, and is no new method", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element("button", "Edit comment") |> render_click()
      refute has_element?(view, "h2", "New method")
      view |> form("form.edit") |> render_change(%{source: "Half a sen"})
      view |> element(".tab", "Changes") |> render_click()
      view |> element(".block a", "Comment of Counter") |> render_click()
      assert has_element?(view, "textarea[name=source]", "Half a sen")
      view |> element("form.edit button", "Cancel") |> render_click()
      refute has_element?(view, "form.edit")
    end

    test "code that changed under an open edit is said so", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      Stub.update_compiled_source("Counter", "increment", "increment => 7")
      send(view.pid, :next_code)
      assert has_element?(view, "form.edit", "changed while you were typing")
      assert has_element?(view, "textarea[name=source]", "self.value + 1")
    end

    test "code that cannot be read is not said to be removed", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      Stub.fail_method_source(true)
      send(view.pid, :next_code)
      assert has_element?(view, "form.edit", "Could not read the code that runs now")
      refute has_element?(view, "form.edit", "was removed")
      assert has_element?(view, "form.edit button:not([name])", "Accept")
      refute has_element?(view, "form.edit button[name=over]")

      Stub.fail_method_source(false)
      send(view.pid, :next_code)
      refute has_element?(view, "form.edit", "Could not read")
    end

    test "typed text survives a method filter that hides the editor", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      view |> form("#method-filter", q: "zzz") |> render_change()
      refute has_element?(view, "form.edit")
      view |> form("#method-filter", q: "") |> render_change()
      assert has_element?(view, "textarea[name=source]", "increment => 42")
    end

    test "an edit in which nothing was typed starts again from the running code", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> element(".list .item", "Ledger") |> render_click()
      Stub.update_compiled_source("Counter", "increment", "increment => 7")
      send(view.pid, :next_code)

      view |> element(~s(.list .item[style][href="/next/code/Counter"])) |> render_click()
      view |> element(".sel", "increment") |> render_click()
      view |> element("#open-method button", "Edit") |> render_click()
      assert has_element?(view, "textarea[name=source]", "increment => 7")
      refute has_element?(view, "form.edit", "changed while you were typing")
    end

    test "an edit from an out-of-date copy is refused, and replaces only when told", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      # Someone else, whose edit this screen has not heard of yet.
      Stub.update_compiled_source("Counter", "increment", "increment => 7")

      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 42"})
      assert has_element?(view, "form.edit .running", "increment => 7")
      refute has_element?(view, "form.edit button", "Accept")
      refute Enum.any?(Stub.calls(), &match?({:save, "Counter", "increment", _}, &1))

      # ⌘S sends no button: still refused.
      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 42"})
      assert has_element?(view, "form.edit .running")

      view
      |> form("#open-method form.edit", %{source: "increment => 42"})
      |> put_submitter("button[name=over]")
      |> render_submit()

      refute has_element?(view, "form.edit")
      assert has_element?(view, "#open-method .bt-code", "increment => 42")
    end

    test "a refused edit says so also when the text that runs is the same", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      Application.put_env(:bt_attach, :workspace_client, Inherited)

      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 42"})
      assert has_element?(view, "form.edit .running")
      assert has_element?(view, "form.edit button[name=over]")
    end

    test "a refused edit says so also when its own version runs again", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()

      Stub.put_save_result(
        {:error,
         {:beamtalk_error, :stale_edit, :Workspace, :undefined, "It has changed since",
          "Nothing was saved.", %{}}}
      )

      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 42"})
      refute has_element?(view, "form.edit .running")
      assert has_element?(view, "form.edit", "Accept again")

      Stub.put_save_result(nil)
      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 42"})
      assert has_element?(view, "#open-method .bt-code", "increment => 42")
    end

    test "a refused edit is kept when the class cannot be read again", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()

      Stub.put_save_result(
        {:error,
         {:beamtalk_error, :stale_edit, :Workspace, :undefined, "It has changed since",
          "Nothing was saved.", %{}}}
      )

      Stub.fail_class_definition(true)
      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 42"})
      assert has_element?(view, ".trouble", "It is kept under Changes.")

      Stub.fail_class_definition(false)
      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".block", "Typed, not accepted")
      view |> element(".block a", "Counter » increment") |> render_click()
      view |> element("#open-method button", "Go on editing") |> render_click()
      assert has_element?(view, "textarea[name=source]", "increment => 42")
    end

    test "a comment that someone else changed is shown before it is replaced", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      Stub.update_compiled_source("Counter", "increment", "/// Counts.\nincrement => 7")

      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 42"})
      assert has_element?(view, "form.edit .running", "/// Counts.")
    end

    test "a new method does not replace one with the same name", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element("button", "New method") |> render_click()
      view |> form(".new form.edit") |> render_submit(%{source: "increment => 0"})
      assert has_element?(view, ".new .trouble", "Counter already has a method increment")
      refute Enum.any?(Stub.calls(), &match?({:save, "Counter", _, _}, &1))
    end

    test "text typed for a method that is gone can still be reached", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      Stub.remove_method("Counter", "increment")
      send(view.pid, :next_code)
      assert has_element?(view, ".trouble", "Counter has no method increment")
      # The same editor, moved: a browser keeps what is in it (`phx-update="ignore"`).
      assert has_element?(view, "form.edit")

      view |> element(".list .item", "Ledger") |> render_click()
      view |> element(".tab", "Changes") |> render_click()
      view |> element(".block a", "Counter » increment") |> render_click()
      view |> element("button", "Go on editing") |> render_click()
      assert has_element?(view, "textarea[name=source]", "increment => 42")
    end

    test "a new method can be started on the page of a method that is gone", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      Stub.remove_method("Counter", "increment")
      send(view.pid, :next_code)

      view |> element("button", "New method") |> render_click()
      assert has_element?(view, ".new form.edit")

      assert [_one] =
               view
               |> render()
               |> LazyHTML.from_document()
               |> LazyHTML.query("form.edit")
               |> Enum.to_list()

      assert has_element?(view, "button", "Go on editing")
    end

    test "typing back to the start keeps the editor of a method that is gone", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      Stub.remove_method("Counter", "increment")
      send(view.pid, :next_code)

      view
      |> form("form.edit")
      |> render_change(%{source: "increment => self.value := self.value + 1"})

      assert has_element?(view, "form.edit")
    end

    # BT-7504: `typed_text.js` sends it, with what the edit started from.
    test "what was typed without a connection is there under Go on editing", %{
      conn: conn,
      observer: observer
    } do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()

      [start] =
        view
        |> render()
        |> LazyHTML.from_document()
        |> LazyHTML.query("form.edit")
        |> LazyHTML.attribute("data-draft")

      draft = start |> Jason.decode!() |> Map.put("text", "increment => 42")
      view |> element("form.edit button", "Cancel") |> render_click()

      # Nobody else's page takes one, and one that says something else is none.
      guest = open(observer, @increment)
      render_click(guest, "draft_kept", draft)
      refute has_element?(guest, "button", "Go on editing")

      for wrong <- [%{"text" => 1}, %{"side" => "both"}, %{"version" => []}, %{"class" => nil}],
          do: render_click(view, "draft_kept", Map.merge(draft, wrong))

      refute has_element?(view, "button", "Go on editing")

      render_click(view, "draft_kept", draft)
      view |> element("#open-method button", "Go on editing") |> render_click()
      assert has_element?(view, "form.edit textarea", "increment => 42")
    end

    test "text typed for a class that is gone is shown, and can be discarded", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      view |> element("button", "New method") |> render_click()
      view |> form(".new form.edit") |> render_change(%{source: "twice => self"})
      Stub.fail_class_definition(true)
      send(view.pid, :next_code)

      assert has_element?(view, ".trouble")
      refute has_element?(view, "form.edit")
      assert has_element?(view, ".draft", "increment => 42")
      assert has_element?(view, ".draft", "twice => self")

      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".draft", "increment => 42")

      view
      |> element(~s(.draft button[phx-value-key="Counter instance increment"]))
      |> render_click()

      refute has_element?(view, ".draft", "increment => 42")
      assert has_element?(view, ".draft", "twice => self")
    end

    @tag :tmp_dir
    test "what was typed is there again in the next page of the workspace", %{
      conn: conn,
      tmp_dir: home
    } do
      workspace_directory(home)
      Application.delete_env(:bt_attach, :oidc)
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      GenServer.stop(view.pid)

      assert has_element?(open(conn, "/next/changes"), ".draft", "increment => 42")
      view = open(conn, @increment)
      view |> element("#open-method button", "Go on editing") |> render_click()
      assert has_element?(view, "#open-method form.edit textarea", "increment => 42")
      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 42"})

      # Accepted, so there is nothing left to go on with.
      refute has_element?(open(conn, "/next/changes"), ".draft")
    end

    @tag :tmp_dir
    test "with sign-in, what was typed is not kept for the next page", %{
      conn: conn,
      tmp_dir: home
    } do
      dir = workspace_directory(home)
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      assert Enum.sort(File.ls!(dir)) == ["cookie", "metadata.json"]
    end

    @tag :tmp_dir
    test "a workspace elsewhere with the id of one here neither reads nor writes its drafts", %{
      conn: conn,
      tmp_dir: home
    } do
      dir = workspace_directory(home)
      Application.delete_env(:bt_attach, :oidc)
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      kept = File.read!(Path.join(dir, "ide-drafts.json"))

      # Through a tunnel it is at `localhost` as well; only its cookie is another.
      cookie = Path.join(home, "cookie-of-the-other")
      File.write!(cookie, "another cookie")
      here = Map.new(["BT_WORKSPACE_NODE", "BT_WORKSPACE_COOKIE_FILE"], &{&1, System.get_env(&1)})

      for elsewhere <- [
            %{"BT_WORKSPACE_NODE" => "beamtalk_workspace_abc@elsewhere"},
            %{"BT_WORKSPACE_COOKIE_FILE" => cookie}
          ] do
        System.put_env(Map.merge(here, elsewhere))
        refute has_element?(open(conn, "/next/changes"), ".draft")
        view = open(conn, @increment)
        view |> element("#open-method button", "Edit") |> render_click()
        view |> form("#open-method form.edit") |> render_change(%{source: "increment => 7"})
        assert File.read!(Path.join(dir, "ide-drafts.json")) == kept
      end
    end

    test "discarding the text of the open editor closes it", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "increment => 42"})
      view |> element(".tab", "Changes") |> render_click()
      view |> element(".draft button", "Discard") |> render_click()
      refute has_element?(view, ".draft")
      view |> element(".tab", "Code") |> render_click()
      refute has_element?(view, "form.edit")
    end

    test "the compiler's warnings stay with the method they are about", %{conn: conn} do
      Stub.put_save_warnings([
        "Unused variable x.\nHint: Remove it.",
        %{lint: "Lint, line 2 of the method: unnecessary parentheses\nHint: Remove them"}
      ])

      view = open(conn, @increment)
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_submit(%{source: "increment => 1"})
      note = view |> element("#open-method .amber") |> render()

      assert note =~
               "Accepted.\nWarning: Unused variable x.\nHint: Remove it.\n" <>
                 "Lint, line 2 of the method: unnecessary parentheses\nHint: Remove them"

      view |> element(".sel", "value") |> render_click()
      assert has_element?(view, "#open-method")
      refute has_element?(view, "#open-method .amber")
    end

    test "a new method is saved under the name its text gives", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element("button", "New class method") |> render_click()
      view |> form("form.edit") |> render_submit(%{source: "startAt: n => self new"})
      assert {:save, "Counter", "startAt:", "class"} in Stub.calls()
      assert_patch(view, "/next/code/Counter/class/startAt%3A")
    end

    test "a new method without a name is not sent", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element("button", "New method") |> render_click()
      view |> form("form.edit") |> render_submit(%{source: "  "})
      assert has_element?(view, "form.edit .trouble", "Start with the method's name")
      refute Enum.any?(Stub.calls(), &match?({:save, _, _, _}, &1))
    end

    test "⌘-click goes to a class, or to everything with that name", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      render_hook(view, "goto_definition", %{"token" => "Ledger"})
      assert_patch(view, "/next/code/Ledger")

      view = open(conn, "/next/code/Counter")
      render_hook(view, "goto_definition", %{"token" => "increment"})
      assert_patch(view, "/next/uses/increment")
    end

    test "⌘-click on a part of a message goes to the whole of its name", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      code = %{"code" => "store fetch:", "suffix" => " 1 options: 2"}
      render_hook(view, "goto_definition", Map.put(code, "token", "fetch:"))
      assert_patch(view, "/next/uses/fetch%3Aoptions%3A")

      # Nothing to go to: no name was clicked, or it is in no message.
      for params <- [%{"token" => ""}, %{"token" => "x:", "code" => "+"}] do
        view = open(conn, "/next/code/Counter")
        render_hook(view, "goto_definition", params)
        assert has_element?(view, "h1", "Counter")
      end
    end
  end

  describe "classes and methods as such" do
    test "a new class is created in its own file and opened", %{conn: conn} do
      view = open(conn, "/next")
      view |> element(".list button", "New class") |> render_click()
      form = form(view, "#structure-form", name: " EventStore ", superclass: "Actor")
      render_submit(form)

      assert has_element?(view, "h1", "EventStore")
      assert has_element?(view, "[role=status]", "It goes in src/event_store.bt when you save.")
      assert has_element?(view, ".list .item", "EventStore")
      refute has_element?(view, "#structure-form")
    end

    test "a new class shows the compiler's warnings on lines of their own", %{conn: conn} do
      Stub.put_save_warnings(["No class is called `Nowhere`.", "Unused variable x"])
      view = open(conn, "/next")
      view |> element(".list button", "New class") |> render_click()
      view |> form("#structure-form", name: "EventStore", superclass: "Object") |> render_submit()

      assert view |> element(".amber.lines[role=status]") |> render() =~
               "when you save.\nWarning: No class is called <code>Nowhere</code>.\nWarning: Unused variable x"
    end

    test "what is not a class name never reaches the workspace", %{conn: conn} do
      view = open(conn, "/next")
      view |> element(".list button", "New class") |> render_click()
      submit = &(view |> form("#structure-form", &1) |> render_submit())

      for {name, superclass, why} <- [
            {"", "Object", "Type a name"},
            {"counter", "Object", "capital letter"},
            {"Foo\n  bar => 1", "Object", "capital letter"},
            {"Foo", "", "the class it extends"},
            {"Foo", "Object. Bad", "the class it extends"},
            {"Counter", "Object", "a class Counter already"}
          ] do
        submit.(%{name: name, superclass: superclass})
        assert has_element?(view, "#structure-form .trouble", why)
      end

      view |> element("#structure-form button", "Cancel") |> render_click()
      refute has_element?(view, "#structure-form")
      refute has_element?(view, ".list .item", "Foo")
    end

    test "a method gets another name", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Rename") |> render_click()
      assert has_element?(view, "#structure-name[value=increment]")
      view |> form("#structure-form", name: "bump") |> render_submit()

      assert {:rename_method, "Counter", "increment", "bump", "instance"} in Stub.calls()
      assert_patch(view, "/next/code/Counter/instance/bump")
      refute has_element?(view, "#structure-form")
    end

    test "what was just done is not said again on a later visit", %{conn: conn} do
      view = open(conn, @increment)
      view |> element("#open-method button", "Remove") |> render_click()
      assert has_element?(view, "[role=status]", "increment is removed.")
      view |> element(".tab", "Changes") |> render_click()
      view |> element(".tab", "Code") |> render_click()
      assert has_element?(view, "h1", "Counter")
      refute has_element?(view, "[role=status]", "increment is removed.")
    end

    test "a removed protocol is not said to have a file to delete under Changes", %{conn: conn} do
      Stub.set_browse_classes([%{"name" => "Printable", "source_origin" => "project"}])
      Stub.put_save_warnings(["src/printable.bt still declares it"])
      view = open(conn, "/next/code/Printable")
      remove = element(view, "button[phx-value-what=class]", "Remove")
      assert render(remove) =~ "brings it back when it is loaded"
      refute render(remove) =~ "under Changes"

      render_click(remove)
      said = view |> element(".good.lines[role=status]") |> render()
      assert said =~ "Printable is removed.\nWarning: src/printable.bt still declares it"
    end

    test "that a class was removed is not said again on a later visit", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element("button[phx-value-what=class]", "Remove") |> render_click()
      assert has_element?(view, "[role=status]", "Counter is removed.")
      view |> element(".tab", "Code") |> render_click()
      view |> element(".tab", "Changes") |> render_click()
      refute has_element?(view, "[role=status]", "Counter is removed.")
    end

    test "a rename keeps what was typed and not accepted", %{conn: conn} do
      view = open(conn, "/next/code/Counter/instance/value")
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "value => 42"})
      view |> element(".sel", "increment") |> render_click()
      view |> element(".sel", "value") |> render_click()
      view |> element("#open-method button", "Rename") |> render_click()
      view |> form("#structure-form", name: "increment") |> render_submit()
      assert has_element?(view, "[role=status]", "What you typed for value")
      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".draft", "Counter » value")

      view = open(conn, "/next/code/Counter/instance/value")
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "value => 42"})
      view |> element("button[phx-value-what=rename-class]") |> render_click()
      view |> form("#structure-form", name: "Tally") |> render_submit()
      refute has_element?(view, "[role=status]", "Some of what you typed")
      render_hook(view, "draft", %{"source" => "value => 43"})
      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".draft", "Tally » value")

      # Text for an earlier class of that name is not replaced, nor lost.
      view |> element(".tab", "Code") |> render_click()
      view |> element(".sel", "value") |> render_click()
      view |> element("#open-method button", "Edit") |> render_click()
      view |> form("#open-method form.edit") |> render_change(%{source: "value => 7"})
      view |> element("button[phx-value-what=rename-class]") |> render_click()
      view |> form("#structure-form", name: "Tally") |> render_submit()
      assert has_element?(view, "[role=status]", "Some of what you typed for Counter")
      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".draft", "value => 42")
      assert has_element?(view, ".draft", "value => 7")
    end

    test "a rename says so when the senders cannot be read", %{conn: conn} do
      view = open(conn, "/next/code/Counter/instance/value")
      Application.put_env(:bt_attach, :workspace_client, NoSenders)
      view |> element("#open-method button", "Rename") |> render_click()
      view |> form("#structure-form", name: "increment") |> render_submit()

      assert has_element?(
               view,
               "[role=status]",
               "Which methods still send value could not be read."
             )
    end

    test "a rename says how many methods still send the old name", %{conn: conn} do
      Stub.set_senders("value", [
        %{"class" => "Ledger", "method" => "post", "class_side" => false}
      ])

      # The stub's class keeps its methods, so go to one it has.
      view = open(conn, "/next/code/Counter/instance/value")
      view |> element("#open-method button", "Rename") |> render_click()
      view |> form("#structure-form", name: "increment") |> render_submit()

      assert has_element?(
               view,
               "#open-method [role=status]",
               "value is now increment. 1 method still sends value."
             )
    end

    test "a method and a class can be removed", %{conn: conn} do
      view = open(conn, @increment)
      assert has_element?(view, "#open-method button[data-confirm]", "Remove")
      view |> element("#open-method button", "Remove") |> render_click()
      assert {:remove_method, "Counter", "increment", "instance"} in Stub.calls()
      assert_patch(view, "/next/code/Counter")
      assert has_element?(view, "[role=status]", "increment is removed.")

      view |> element(".title button", "Remove") |> render_click()
      assert {:remove_class, "Counter"} in Stub.calls()
      assert_patch(view, "/next/changes")
      assert has_element?(view, "[role=status]", "Counter is removed.")
    end

    test "a class that is gone leaves the recent ones", %{conn: conn} do
      view = open(conn, "/next/code/Gone")
      view |> element(".list .item", "Ledger") |> render_click()
      assert has_element?(view, ".list a", "Gone")
      send(view.pid, :next_code)
      refute has_element?(view, ".list a", "Gone")
    end

    test "the class on the page alone is no list of recent ones", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      refute has_element?(view, ".list .head", "Recent")
      view |> element(".list .item", "Ledger") |> render_click()
      assert has_element?(view, ".list .head", "Recent")
    end

    test "a class gets another name", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      view |> element(".title button", "Rename") |> render_click()
      view |> form("#structure-form", name: "Tally") |> render_submit()
      assert {:rename_class, "Counter", "Tally"} in Stub.calls()
      assert_patch(view, "/next/code/Tally")
    end

    test "a refusal says why and changes nothing", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, NoStructure)
      view = open(conn, @increment)
      view |> element("#open-method button", "Remove") |> render_click()
      assert has_element?(view, "#open-method .trouble", "It is needed")
      view |> element("#open-method button", "Rename") |> render_click()
      refute has_element?(view, ".trouble")
      view |> form("#structure-form", name: "bump") |> render_submit()
      assert has_element?(view, "#structure-form .trouble", "There is one already")
      assert has_element?(view, "#structure-name[value=bump]")

      view = open(conn, "/next/code/Counter")
      view |> element(".title button", "Remove") |> render_click()
      assert has_element?(view, ".trouble", "Ledger extends it")
      view |> element(".title button", "Rename") |> render_click()
      view |> form("#structure-form", name: "Tally") |> render_submit()
      assert has_element?(view, "#structure-form .trouble", "That name is taken")
      assert has_element?(view, "h1", "Counter")
    end

    test "only what the question named is removed", %{conn: conn} do
      view = open(conn, "/next")
      assert has_element?(view, "h1", "Counter")
      view |> element(".title button", "Rename") |> render_click()

      # Another session removes the class while the question is open, and the page
      # goes to the next one.
      {:value, rows} = Stub.browse_classes()
      Stub.set_browse_classes(Enum.reject(rows, &(&1["name"] == "Counter")))
      send(view.pid, :next_code)
      refute has_element?(view, "h1", "Counter")
      refute has_element?(view, "#structure-form")

      render_hook(view, "remove", %{"what" => "class", "class" => "Counter"})
      assert has_element?(view, ".trouble", "Nothing was removed")

      Stub.set_browse_classes(rows)
      view = open(conn, @increment)
      asked = %{"what" => "method", "class" => "Counter", "side" => "instance"}
      render_hook(view, "remove", Map.put(asked, "selector", "value"))
      assert has_element?(view, ".trouble", "Nothing was removed")
      refute Enum.any?(Stub.calls(), &(elem(&1, 0) in [:remove_method, :remove_class]))
    end

    test "a class that cannot be removed says so when no method is shown", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, NoStructure)
      view = open(conn, @increment)
      view |> form("#method-filter", q: "zzz") |> render_change()
      refute has_element?(view, "#open-method")
      view |> element(".title button", "Remove") |> render_click()
      assert has_element?(view, ".trouble", "Ledger extends it")
    end

    test "what is typed in a form outlives a change of the code", %{conn: conn} do
      view = open(conn, "/next")
      view |> element(".list button", "New class") |> render_click()

      view
      |> form("#structure-form", name: "EventStore", superclass: "Act")
      |> render_change()

      send(view.pid, :next_code)
      assert has_element?(view, "#structure-name[value=EventStore]")
      assert has_element?(view, "#structure-superclass[value=Act]")
    end

    test "a class of the standard library offers neither", %{conn: conn} do
      view = open(conn, "/next/code/Integer")
      assert has_element?(view, "h1", "Integer")
      refute has_element?(view, "button", "Rename")
      refute has_element?(view, "button", "Remove")
    end
  end

  describe "a closed page" do
    test "leaves the list, marks nothing there, and comes back with what is opened", %{conn: conn} do
      view = open(conn, "/next/code/Counter")
      assert has_element?(view, ".list .item.on", "Counter")
      view |> element("[aria-label='Close the page']") |> render_click()
      assert_patch(view, "/next/code/Counter?page=closed")
      assert has_element?(view, ".body.shut .list")
      refute has_element?(view, ".list .item.on")

      # Back is the same address without it.
      render_patch(view, "/next/code/Counter")
      refute has_element?(view, ".body.shut")
      assert has_element?(view, ".list .item.on", "Counter")

      render_hook(view, "page_close", %{})

      view
      |> element(".list .order ~ .group a[href='/next/code/Counter']")
      |> render_click()

      refute has_element?(view, ".body.shut")
    end

    test "stays closed when it is loaded again, and opens for a new class", %{conn: conn} do
      view = open(conn, "/next/objects?page=closed")
      assert has_element?(view, ".body.shut")
      refute has_element?(view, ".list .item.on")

      view = open(conn, "/next/code/Counter?page=closed")
      render_click(view, "structure", %{"what" => "new-class"})
      assert_patch(view, "/next/code/Counter")
      assert has_element?(view, "#page h2", "New class")
      # Closed and opened again, what is half done is still there.
      render_hook(view, "page_close", %{})
      render_patch(view, "/next/code/Counter")
      assert has_element?(view, "#page h2", "New class")
    end

    test "comes back without what lay over it, when the same place is opened", %{conn: conn} do
      view = open(conn, "/next/code/Counter?page=closed")
      render_click(view, "find", %{})
      render_click(view, "toggle_list", %{})
      assert has_element?(view, "#find-form")
      render_patch(view, "/next/code/Counter")
      refute has_element?(view, ".body.shut")
      refute has_element?(view, "#find-form")
      refute has_element?(view, ".list-open")
    end

    test "keeps a form that is open, also when it is closed with the panel folded", context do
      view = open(context.conn, "/next/code/Counter")
      render_click(view, "structure", %{"what" => "new-class"})
      render_click(view, "page_close", %{})
      view |> element(".work .fold") |> render_click()
      assert has_element?(view, "#page h2", "New class")
      render_click(view, "page_close", %{})
      assert has_element?(view, ".body.shut")
      assert has_element?(view, "#page h2", "New class")
    end

    test "is shown while the panel is folded, or something would be missing", %{conn: conn} do
      view = open(conn, "/next/code/Counter?page=closed")
      view |> element(".work .fold") |> render_click()
      refute has_element?(view, ".body.shut")
      assert has_element?(view, ".list .item.on", "Counter")
      # Closing it opens the panel.
      view |> element("[aria-label='Close the page']") |> render_click()
      assert has_element?(view, ".body.shut .work:not(.folded)")
    end
  end

  describe "Objects" do
    test "names and running actors are listed, a named actor once", %{conn: conn} do
      {term, row} = actor("Counter")
      {_, other} = actor("Clock", 2)
      Stub.put_bindings([{"c", term}, {"_error", 1}])
      Stub.put_actors([row, other])

      view = open(conn, "/next/objects")
      assert has_element?(view, ".list .item", "c")
      assert has_element?(view, ~s|.list a[href="/next/objects/0.902.0"]|, "Clock")
      assert has_element?(view, ~s|#running a[href="/next/objects/c"]|, "Counter")
      refute has_element?(view, ~s|.list a[href="/next/objects/0.901.0"]|)
      refute has_element?(view, ".list", "_error")
    end

    test "an actor's page says what its process uses, and keeps it current", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}, {"n", 1}])
      Stub.put_actors([row])
      refute conn |> open("/next/objects/c") |> render() =~ "of memory"

      Stub.seed_pid_stats("Counter", %{"memory_bytes" => 5632, "reductions" => 1730})
      view = open(conn, "/next/objects/c")
      assert has_element?(view, ".does", "5.5 KB of memory")
      assert has_element?(view, ".does", "1,730 reductions")

      Stub.seed_pid_stats("Counter", %{"memory_bytes" => 3 * 1024 * 1024})
      send(view.pid, :next_object)
      assert has_element?(view, ".does", "3.0 MB of memory")
      refute has_element?(view, ".does", "reductions")

      refute conn |> open("/next/objects/n") |> render() =~ "of memory"
    end

    test "a supervisor holds its children, and says when it has none or not all", %{conn: conn} do
      pid = spawn(fn -> Process.sleep(:infinity) end)
      on_exit(fn -> Process.exit(pid, :kill) end)

      Stub.put_bindings(
        for {name, class} <- [{"s", :Shop}, {"cut", :CutSup}, {"none", :EmptySup}],
            do: {name, {:beamtalk_supervisor, class, :sup, pid}}
      )

      view = open(conn, "/next/objects/s")
      assert has_element?(view, ".slot a[href='/next/objects/s/Counter']")
      refute has_element?(view, "p", "the list is cut")
      assert conn |> open("/next/objects/cut") |> has_element?("p", "the list is cut")
      assert conn |> open("/next/objects/none") |> has_element?("p", "It has no children")
    end

    test "an object's slots open one by one, each at its own address", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.put_actors([row])
      Stub.seed_inspect_value("Counter", %{"value" => 3, "log" => [10, [20]]})

      view = open(conn, "/next/objects/c")
      assert has_element?(view, "h1", "c")
      assert has_element?(view, ".slot", "3")
      view |> element(".slot a") |> render_click()
      assert_patch(view, "/next/objects/c/log")
      view |> element(".slot a") |> render_click()
      assert_patch(view, "/next/objects/c/log/2")
      assert has_element?(view, ".slot", "20")
      assert has_element?(view, ".crumbs a", "log")

      assert has_element?(open(conn, "/next/objects/nope"), "p", "not there any more")
    end

    defp crash(over \\ %{}) do
      Map.merge(
        %{
          id: 1,
          count: 1,
          other_reasons: 0,
          pids: ["<0.901.0>"],
          at: System.system_time(:millisecond),
          class: "Counter",
          name: nil,
          supervised: false,
          error: "Error",
          reason: "blown",
          place: %{class: "Counter", class_side: false, selector: "increment", line: 8},
          held: [{"pin", "[redacted]"}, {"value", "3"}]
        },
        over
      )
    end

    # As the workspace does it: the list first, and then the message.
    defp crashes(view, crashes) do
      Stub.put_crashes(crashes)
      send(view.pid, :beamtalk_crashes_changed)
      render(view)
    end

    test "actors that ended with an error are listed, the newest first", %{conn: conn} do
      view = open(conn, "/next/objects")
      refute has_element?(view, "h2", "Ended with an error")
      assert has_element?(view, "#fine", "No actor has ended with an error.")
      refute has_element?(view, "h2", "Needs a look")

      Stub.put_crashes([
        crash(%{
          id: 9,
          count: 3,
          other_reasons: 2,
          pids: ["<0.950.0>", "<0.940.0>"],
          name: "tally"
        }),
        crash(%{reason: :hidden}),
        crash(%{reason: :hidden, error: "TypeError"})
      ])

      view = open(conn, "/next/objects")
      assert [first, second, third] = code(view, "#look .slot")
      assert first =~ ~r/Counter.*tally/s

      assert first =~
               ~r/Ended with an error 3 times, last at \d\d:\d\d: blown and 2 other reasons/

      assert first =~ "Counter » increment"
      assert second =~ ~r/Counter.*Ended with an error at \d\d:\d\d: an error/s
      assert third =~ ~r/Counter.*TypeError/s
      assert has_element?(view, ~s|#look a[href="/next/objects/0.950.0"]|)
      assert has_element?(view, ~s|#look a[href="/next/code/Counter/instance/increment"]|)
      refute has_element?(view, "#fine")
      assert has_element?(view, ~s|#ended-list a[href="/next/objects/0.901.0"]|, "Counter")
      # The list beside the page is narrow.
      assert has_element?(view, "#ended-list .why", "blown")
      refute has_element?(view, "#ended-list .why", "other reasons")
    end

    test "the page of a crashed actor says why and where, and offers nothing to do",
         %{conn: conn} do
      Stub.put_crashes([crash(%{count: 2, other_reasons: 1, pids: ["<0.950.0>", "<0.901.0>"]})])

      # Also at the address of an earlier one that its supervisor replaced.
      for pid <- ["0.950.0", "0.901.0"] do
        view = open(conn, "/next/objects/#{pid}")
        assert view |> element("#ended-why") |> render() =~ ~r/This Counter has ended:.*blown/s

        assert has_element?(
                 view,
                 ~s|.does a[href="/next/code/Counter/instance/increment"]|,
                 "Counter » increment"
               )

        assert has_element?(view, ".does", "line 8")
        assert has_element?(view, ".does", "It has ended 2 times, also for 1 other reason.")
        assert has_element?(view, ".rows .slot", "[redacted]")
        refute has_element?(view, "button", "Stop it")
        refute has_element?(view, "#send-form")
      end

      Stub.put_crashes([crash(%{reason: :hidden, place: nil, held: []})])
      view = open(conn, "/next/objects/0.901.0")
      assert has_element?(view, "#ended-why", "This Counter has ended with an error.")
      assert has_element?(view, "p", "Its text is hidden")
      refute has_element?(view, "h2", "What it held")

      # The kind of error is no secret.
      Stub.put_crashes([crash(%{reason: :hidden, error: "TypeError"})])
      view = open(conn, "/next/objects/0.901.0")
      assert has_element?(view, "#ended-why .bad", "TypeError")
      assert has_element?(view, "p", "Its text is hidden")
    end

    test "an actor that crashes while it is on the page becomes its last page", %{conn: conn} do
      {term, row} = actor("Counter")
      pid = BtAttachWeb.Live.Next.Workspace.pid_text(row.pid)
      Stub.put_actors([%{row | pid_text: pid}])
      Stub.put_bindings([{"c", term}])
      view = open(conn, "/next/objects/c")
      assert has_element?(view, "button", "Stop it…")

      Stub.put_actors([])
      Stub.refuse_pid("Counter")
      Stub.set_supervision({:error, :not_inspectable})
      crashes(view, [crash(%{pids: [pid]})])
      assert has_element?(view, "#ended-why", "blown")

      # One that ended without an error isn't in the list.
      Stub.put_crashes([])
      view = open(conn, "/next/objects/c")
      ended = "This Counter has ended (#{pid |> String.slice(1..-2//1)})."
      assert has_element?(view, "p", ended)

      # Also if the list of actors still has it.
      Stub.put_actors([%{row | pid_text: pid}])
      view = open(conn, "/next/objects/c")
      assert has_element?(view, "p", ended)
      refute has_element?(view, "button", "Stop it")
      refute has_element?(view, "#ended-why")
    end

    test "a system actor that runs has not ended", %{conn: conn} do
      {term, _row} = actor("TranscriptStream")
      Stub.put_bindings([{"t", term}])
      Stub.refuse_pid("TranscriptStream")
      view = open(conn, "/next/objects/t")
      refute has_element?(view, "p", "has ended")
      assert has_element?(view, "h1", "t")
    end

    test "an actor that is no longer in a slot has not ended for that", %{conn: conn} do
      {outer, outer_row} = actor("Bank")
      {inner, inner_row} = actor("Counter", 2)
      Stub.put_actors([outer_row, inner_row])
      Stub.put_bindings([{"b", outer}, {"c", inner}])
      Stub.seed_inspect_value("Bank", %{"worker" => inner})

      for path <- ["b/worker", "0.901.0/worker", "c"] do
        Stub.put_bindings([{"b", outer}, {"c", inner}])
        Stub.seed_inspect_value("Bank", %{"worker" => inner})
        view = open(conn, "/next/objects/#{path}")
        assert has_element?(view, "#page", "Counter")

        Stub.put_bindings([{"b", outer}])
        Stub.seed_inspect_value("Bank", %{"worker" => nil})
        run_code(view, "1 + 1")
        assert has_element?(view, "p", "It stopped, or")
        refute has_element?(view, "p", "has ended")
      end
    end

    test "of an actor on another node nobody says that it has ended", %{conn: conn} do
      name = "elsewhere@localhost"

      far =
        :erlang.binary_to_term(
          <<131, 88, 119, byte_size(name), name::binary, 971::32, 0::32, 1::32>>
        )

      Stub.put_bindings([{"c", {:beamtalk_object, :Counter, :bt@counter, far}}])
      Stub.refuse_pid("Counter")
      Stub.set_supervision({:error, :not_inspectable})
      view = open(conn, "/next/objects/c")
      refute has_element?(view, "p", "has ended")
      assert has_element?(view, "h1", "c")
    end

    test "a mark says that an actor crashed since the Inspector was open", %{conn: conn} do
      Stub.put_crashes([crash()])
      view = open(conn, "/next")
      refute has_element?(view, "#crashed")
      two = [crash(%{id: 2, class: "Clock", pids: ["<0.902.0>"]}), crash()]
      crashes(view, two)
      assert has_element?(view, ~s|.tab #crashed[title="Clock has ended with an error"]|)

      view |> element(".tab", "Inspector") |> render_click()
      refute has_element?(view, "#crashed")
      view |> element(".tab", "Code") |> render_click()
      refute has_element?(view, "#crashed")
    end

    test "a list that can't be read makes no old crash new", %{conn: conn} do
      Stub.put_crashes([crash()])
      view = open(conn, "/next")
      crashes(view, {:error, :unavailable})
      run_code(view, "1 + 1")
      crashes(view, [crash()])
      refute has_element?(view, "#crashed")
      refute has_element?(view, ".entry .crashed")
    end

    test "nor does one that could not be read at first", %{conn: conn} do
      Stub.put_crashes({:error, :unavailable})
      view = open(conn, "/next")
      run_code(view, "1 + 1")
      crashes(view, [crash()])
      refute has_element?(view, "#crashed")
      refute has_element?(view, ".entry .crashed")
    end

    test "a crash just after a run is told below its result", %{conn: conn} do
      Stub.put_crashes([crash()])
      view = open(conn, "/next")
      run_code(view, "1 + 1")
      crashes(view, [crash()])
      refute has_element?(view, ".entry .crashed")

      new = crash(%{id: 2, class: "Clock", pids: ["<0.902.0>"]})
      crashes(view, [new, crash()])
      assert view |> element(".entry .crashed") |> render() =~ "blown"
      assert has_element?(view, ~s|.crashed a[href="/next/objects/0.902.0"]|, "Clock")

      # The next run has nothing to do with it.
      run_code(view, "2 + 2")
      crashes(view, [new, crash()])
      refute has_element?(view, ".entry:last-child .crashed")
    end

    test "a crash while a run goes on is told once its result is there", %{conn: conn} do
      gate = gate_eval()
      view = open(conn, "/next")
      view |> form("#print-form", code: "f blow!") |> render_submit()
      assert_receive {:evaluating, "f blow!", pid}
      crashes(view, [crash()])
      refute has_element?(view, ".crashed")
      send(pid, gate)
      settle(view)
      assert has_element?(view, ".entry .crashed", "Counter")
    end

    test "a tagged tuple among the values is printed like any other", %{conn: conn} do
      Stub.put_bindings([{"l", [1, {:text, "a"}, 2]}, {"t", {:text, %{a: 1}}}])
      view = open(conn, "/next/objects/l")
      slots = code(view, ".slot")
      assert length(slots) == 3
      assert Enum.at(slots, 1) =~ "text"
      assert Enum.at(slots, 2) =~ "2"

      assert render(open(conn, "/next/objects/t")) =~ "text"
    end

    test "a message goes to the object on the page, and the answer is shown", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.put_actors([row])

      view = open(conn, "/next/objects/c")
      # What the box asks about the message it asks about that object.
      assert has_element?(view, ~s(#send-form .cm-wrap[data-receiver="c"]))
      view |> form("#send-form", message: "increment") |> render_submit()
      render_async(view)
      assert {:send_message, term, "increment"} in Stub.calls()
      assert has_element?(view, ".send .outcome", "stub-result")
    end

    test "an actor is stopped after a question that says what starts it again", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}, {"n", 1}])
      Stub.put_actors([row])
      refute has_element?(open(conn, "/next/objects/n"), "button", "Stop it")
      view = open(conn, "/next/objects/c")
      ask = fn -> view |> element("button", "Stop it…") |> render_click() end

      for {known, said} <- [
            {%{name: "tally", supervisor: "Shop", starts_again: true},
             ["registered as tally", "Its supervisor, Shop, starts a new one at once"]},
            {%{name: nil, supervisor: "Shop", starts_again: false}, ["does not start it again"]},
            {%{name: nil, supervisor: "Shop", starts_again: nil}, ["did not say whether"]},
            {%{name: nil, supervisor: nil, starts_again: false}, ["No supervisor starts it"]}
          ] do
        Stub.set_supervision({:ok, known})
        ask.()
        for text <- ["What it holds is lost" | said], do: assert(has_element?(view, ".ask", text))
        view |> element(".ask button", "Keep it") |> render_click()
        refute has_element?(view, ".ask")
      end

      Stub.set_supervision({:error, :gone})
      ask.()
      assert has_element?(view, ".ask", "could not be read")
      refute {:kill_actor, term} in Stub.calls()

      view |> element(".ask button", "Stop it") |> render_click()
      assert {:kill_actor, term} in Stub.calls()
      assert has_element?(view, "p", "This Counter has ended (")
    end

    test "nothing is stopped without the question", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.put_actors([row])
      view = open(conn, "/next/objects/c")
      render_click(view, "stop_object")
      refute {:kill_actor, term} in Stub.calls()
    end

    test "the page of an actor stays closed on the way to its name", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.put_actors([row])

      view = open(conn, "/next/objects/0.901.0?page=closed")
      assert has_element?(view, "#page h1", "c")
      assert has_element?(view, ".body.shut")
    end

    test "an actor without a name gets messages, and no name for it", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_actors([row])
      view = open(conn, "/next/objects/0.901.0")
      assert has_element?(view, "h1", "0.901.0")
      assert has_element?(view, ".messages button", "increment")

      view |> form("#send-form", message: "increment") |> render_submit()
      render_async(view)
      assert {:send_message, term, "increment"} in Stub.calls()
      assert has_element?(view, ".send .outcome", "stub-result")
      refute Enum.any?(Stub.calls(), &match?({:name_term, _, _}, &1))
      refute has_element?(view, "#values .item")

      # What the box asks is asked about an object of that class.
      assert has_element?(
               view,
               ~s(#send-form .cm-wrap[data-receiver="self"][data-tab-id="object"])
             )

      render_hook(view, "complete", %{"code" => "self inc", "tab_id" => "object"})
      assert {:complete, "self inc", %{class: "Counter", side: "instance"}} in Stub.calls()
      render_hook(view, "complete", %{"code" => "self inc"})
      assert {:complete, "self inc"} in Stub.calls()
    end

    test "only the owner writes to an object, or names it", %{observer: conn} do
      {_term, row} = actor("Counter")
      Stub.put_actors([row])
      view = open(conn, "/next/objects/0.901.0")
      refute has_element?(view, "#send-form")
      refute has_element?(view, "#name-form")
      # Without a box, a message leads to its code.
      assert has_element?(view, ".messages a", "increment")
      render_hook(view, "send", %{"message" => "increment"})
      refute Enum.any?(Stub.calls(), &match?({:send_message, _, _}, &1))
    end

    test "an object is named for the Workspace, with a name that is offered", %{conn: conn} do
      {term, row} = actor("GitClone")
      Stub.put_bindings([{"gitClone", 5}])
      Stub.put_actors([row])
      view = open(conn, "/next/objects/0.901.0")
      assert has_element?(view, "#name-form", "Use it in the Workspace as")
      assert has_element?(view, ~s|#name-form input[value="gitClone2"]|)

      Stub.put_name_term_result({:error, "Not a name: X"})
      view |> form("#name-form", name: "X") |> render_submit()
      assert has_element?(view, ".send", "Not a name: X")
      assert has_element?(view, ~s|#name-form input[value="X"]|)

      Stub.put_name_term_result(:ok)
      view |> form("#name-form", name: " c ") |> render_submit()
      assert {:name_term, "c", term} in Stub.calls()
      # The page and what is on it stay.
      assert has_element?(view, "h1", "0.901.0")
      assert has_element?(view, "#its-name", "In the Workspace:")
      assert has_element?(view, ~s|#its-name a[href="/next/objects/c"]|, "c")
      refute has_element?(view, "#name-form")
      refute has_element?(view, ".send", "Not a name")
      assert has_element?(view, "#send-form")
    end

    test "a name that means another object is replaced only after the question", %{conn: conn} do
      {outer, outer_row} = actor("Bank")
      {inner, inner_row} = actor("Counter", 2)
      Stub.put_actors([outer_row, inner_row])
      Stub.put_bindings([{"b", outer}, {"n", 41}])
      Stub.seed_inspect_value("Bank", %{"worker" => inner})
      view = open(conn, "/next/objects/b/worker")
      render_click(view, "replace_name")

      view |> form("#name-form", name: "n") |> render_submit()
      assert has_element?(view, "#name-taken", ~r/n\s+already means another object/)
      refute Enum.any?(Stub.calls(), &match?({:name_term, _, _}, &1))

      # Another name instead.
      view |> form("#name-form", name: "w") |> render_submit()
      assert {:name_term, "w", inner} in Stub.calls()
      refute has_element?(view, "#name-taken")
      assert has_element?(view, ~s|#its-name a[href="/next/objects/w"]|, "w")

      Stub.put_bindings([{"b", outer}, {"n", 41}])
      view = open(conn, "/next/objects/b/worker")
      view |> form("#name-form", name: "n") |> render_submit()
      view |> element("#name-taken button", "Replace it") |> render_click()
      assert {:name_term, "n", inner} in Stub.calls()
      assert has_element?(view, "#its-name", "n")
    end

    test "a value that an object holds gets messages and a name like an actor", %{conn: conn} do
      {outer, row} = actor("Bank")
      Stub.put_actors([row])
      Stub.put_bindings([{"b", outer}])
      Stub.seed_inspect_value("Bank", %{"items" => [1, 2]})
      view = open(conn, "/next/objects/b/items")
      view |> form("#send-form", message: "size") |> render_submit()
      render_async(view)
      assert {:send_message, [1, 2], "size"} in Stub.calls()
      view |> form("#name-form", name: "items") |> render_submit()
      assert {:name_term, "items", [1, 2]} in Stub.calls()
      assert has_element?(view, "#its-name", "items")
    end

    test "a workspace that is too old for it still takes messages by a name", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_actors([row])
      Stub.too_old_to_send()

      send_message = fn view ->
        view |> form("#send-form", message: "increment") |> render_submit()
        render_async(view)
      end

      view = open(conn, "/next/objects/0.901.0")
      send_message.(view)
      assert has_element?(view, ".send .bad", "The workspace is older than this app")
      refute Enum.any?(Stub.calls(), &match?({:eval, _}, &1))

      Stub.put_bindings([{"c", term}])
      view = open(conn, "/next/objects/c")
      send_message.(view)
      assert {:eval, "c increment"} in Stub.calls()
      assert has_element?(view, ".send .outcome", "stub-result")
    end

    test "a message to an actor that has ended says so, and leads to the one in its place",
         %{conn: conn} do
      shop = shop()
      put_shop(shop)
      view = open(conn, "/next/objects/0.904.0")
      assert has_element?(view, "h1", "0.904.0")

      # It ends and its supervisor starts another one, while the page is open.
      {_term, next} = actor("Counter", 7)
      put_shop(%{shop | two: Map.merge(shop.two, Map.take(next, [:pid, :pid_text]))})

      error =
        {:beamtalk_error, :actor_dead, :Counter, :increment, "This Counter has ended (0.904.0).",
         nil, %{}}

      Stub.put_eval_results(%{"increment" => {:error, error, "", []}})
      view |> form("#send-form", message: "increment") |> render_submit()
      render_async(view)

      refute has_element?(view, "#send-form")
      assert has_element?(view, "p", "This Counter has ended (0.904.0).")
      assert has_element?(view, "#last-message", "increment")
      assert has_element?(view, "#last-message .bad", "This Counter has ended (0.904.0).")
      assert has_element?(view, "#successor", "Its supervisor has started another Counter since:")
      assert has_element?(view, ~s|#successor a[href="/next/objects/0.907.0"]|, "0.907.0")
    end

    test "the page of an actor that was stopped here leads to the one in its place",
         %{conn: conn} do
      shop = shop()
      put_shop(shop)
      view = open(conn, "/next/objects/0.904.0")
      render_click(view, "ask_stop_object")

      {_term, next} = actor("Counter", 7)
      put_shop(%{shop | two: Map.merge(shop.two, Map.take(next, [:pid, :pid_text]))})
      render_click(view, "stop_object")

      assert has_element?(view, "p", "This Counter has ended (")
      assert has_element?(view, "#successor", "Its supervisor has started another Counter since:")
      assert has_element?(view, ~s|#successor a[href="/next/objects/0.907.0"]|, "0.907.0")
    end

    test "every name is listed: a second one, and one of a stopped actor", %{conn: conn} do
      {term, row} = actor("Counter")
      {stopped, _row} = actor("Clock", 2)
      Stub.put_actors([row])
      Stub.put_bindings([{"a", term}, {"b", term}, {"old", stopped}])
      view = open(conn, "/next/objects")
      assert has_element?(view, ~s|#running a[href="/next/objects/a"]|, "Counter")
      assert [_, _, _] = code(view, "#values .item")
      assert has_element?(view, ~s|#values a[href="/next/objects/a"]|, "Counter")
      assert has_element?(view, ~s|#values a[href="/next/objects/b"]|)
      assert has_element?(view, ~s|#values a[href="/next/objects/old"]|)
    end

    test "an actor that stops leaves the tree, and its name stays", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_actors([row])
      Stub.put_bindings([{"c", term}])
      view = open(conn, "/next/objects")
      assert has_element?(view, "#running .item", "Counter")

      Stub.put_actors([])
      send(view.pid, :next_actors)
      refute has_element?(view, "#running .item")
      assert has_element?(view, "#values .item", "Counter")
    end

    test "an actor with a name, reached another way, says its name", %{conn: conn} do
      {outer, outer_row} = actor("Bank")
      {inner, inner_row} = actor("Counter", 2)
      Stub.put_actors([outer_row, inner_row])
      Stub.put_bindings([{"b", outer}, {"w", inner}])
      Stub.seed_inspect_value("Bank", %{"worker" => inner})
      view = open(conn, "/next/objects/b/worker")

      refute has_element?(view, "#name-form")
      assert has_element?(view, ~s|#its-name a[href="/next/objects/w"]|, "w")

      # A system actor is not among the running ones, and has its name all the same.
      Stub.put_actors([outer_row, %{inner_row | system: true}])
      view = open(conn, "/next/objects/b/worker")
      assert has_element?(view, ~s|#its-name a[href="/next/objects/w"]|, "w")
    end

    # A supervisor with two actors of one class and one of another, and an actor without one.
    defp shop do
      {shop, row} = actor("Shop", 1)
      sup = %{row | pid: elem(shop, 3)} |> Map.delete(:system)
      sup = Map.merge(sup, %{kind: :supervisor, parent: :null, name: :null})

      running = fn {_term, row}, parent, over ->
        %{kind: :actor, parent: parent, name: :null, place: :null, doing: :null}
        |> Map.merge(%{queue_depth: 0, waits: false, memory: 3000})
        |> Map.merge(row)
        |> Map.merge(over)
      end

      place = %{class: "Counter", class_side: false, selector: "increment", line: 8}
      stuck = %{queue_depth: 14, waits: true, doing: "gen:do_call/4", place: place}

      %{
        shop: sup,
        clock: running.(actor("Clock", 2), "<0.901.0>", %{}),
        one: running.(actor("Counter", 3), "<0.901.0>", %{memory: 3 * 1024 * 1024}),
        two: running.(actor("Counter", 4), "<0.901.0>", %{}),
        stuck: stuck,
        alone: running.(actor("Gate", 5), :null, %{doing: "prim_inet:accept0/3"})
      }
    end

    defp put_shop(shop), do: shop |> Map.delete(:stuck) |> Map.values() |> Stub.put_running()

    defp lines(view, selector),
      do: view |> code(selector) |> Enum.map(&(&1 |> String.split() |> Enum.join(" ")))

    defp fold(view, name), do: view |> element("#running .fold", name) |> render_click()

    test "what runs is a tree, with brothers of a class in one line", %{conn: conn} do
      shop = shop()
      put_shop(shop)
      view = open(conn, "/next/objects")

      assert ["Shop", "Clock", counters] = lines(view, "#running .item")
      assert counters =~ ~r/Counter\s*2/
      assert ["Gate"] = lines(view, "#alone .item")
      assert has_element?(view, "#alone h2", "Without a supervisor")
      # Nothing says that an actor waits for a connection, as if that were wrong.
      refute has_element?(view, ".list .amber")
      refute render(view) =~ ~r/\b(Busy|Idle)\b/

      fold(view, "Counter")
      assert ["Shop", "Clock", _, "0.903.0", "0.904.0"] = lines(view, "#running .item")
      # It stays so while the tree is read again, also when one of them was started anew.
      {_, new} = actor("Counter", 9)
      put_shop(%{shop | one: Map.merge(shop.one, new)})
      send(view.pid, :next_actors)
      assert ["Shop", "Clock", _, _, _] = lines(view, "#running .item")
      assert has_element?(view, "#running .item", "0.909.0")

      fold(view, "Counter")
      view |> element(~s|#running .fold[aria-label="Children of Shop"]|) |> render_click()
      assert ["Shop"] = lines(view, "#running .item")
    end

    test "messages that wait are marked, also on a folded line", %{conn: conn} do
      shop = shop()
      put_shop(%{shop | two: Map.merge(shop.two, shop.stuck)})
      view = open(conn, "/next/objects")
      assert has_element?(view, "#running .item .amber", "14 waiting")

      fold(view, "Counter")
      assert [_, _, counters, one, two] = lines(view, "#running .item")
      refute counters <> one =~ "waiting"
      assert two =~ "14 waiting"

      view |> element(~s|#running .fold[aria-label="Children of Shop"]|) |> render_click()
      assert has_element?(view, "#running .item", "14 waiting")

      assert [look] = code(view, "#look .slot")
      assert look =~ "Counter"
      assert look =~ "14 messages waiting, in"
      assert has_element?(view, ~s|#look a[href="/next/objects/0.904.0"]|)
      assert has_element?(view, ~s|#look a[href="/next/code/Counter/instance/increment"]|)
      refute has_element?(view, "#fine")

      Stub.set_supervision({:ok, %{name: nil, supervisor: "Shop", starts_again: true}})
      view = open(conn, "/next/objects/0.904.0")
      assert has_element?(view, ".does .amber", "14 messages waiting")
      assert has_element?(view, ".does a", "Counter » increment")
      assert has_element?(view, ".does", "Supervised by Shop.")

      # One that waits for something else than a message: only what it does.
      view = open(conn, "/next/objects/0.905.0")
      refute has_element?(view, ".does .amber")
      assert has_element?(view, ".does", "prim_inet:accept0/3")
    end

    test "the overview has numbers and what uses the most memory", %{conn: conn} do
      put_shop(shop())
      view = open(conn, "/next/objects")
      assert has_element?(view, "h1", "Overview")
      assert has_element?(view, "#numbers", "4 actors, 3.0 MB")
      assert has_element?(view, "#fine", "No messages are waiting.")
      assert [first | _] = code(view, "#memory .slot")
      assert first =~ ~r/Counter.*3\.0 MB/s
      assert has_element?(view, ~s|#memory a[href="/next/objects/0.903.0"]|)
    end

    test "a search finds by class, name and pid, with what is above", %{conn: conn} do
      shop = shop()
      put_shop(%{shop | clock: %{shop.clock | name: "wall_clock"}})
      Stub.put_bindings([{"n", 41}, {"clocks", 2}])
      Stub.put_crashes([crash(%{class: "Clock"}), crash(%{id: 2, class: "Bank"})])
      view = open(conn, "/next/objects")
      find = fn q -> view |> element("#find-object") |> render_change(%{q: q}) end

      find.("CLOCK")
      assert ["Shop", clock] = lines(view, "#running .item")
      assert clock =~ "Clock"
      assert has_element?(view, "#values .item", "clocks")
      assert [_] = code(view, "#values .item")
      assert [_] = code(view, "#ended-list .item")
      refute has_element?(view, "#alone")

      find.("wall_")
      assert ["Shop", _] = lines(view, "#running .item")
      find.("0.904")
      assert ["Shop", counter] = lines(view, "#running .item")
      assert counter =~ "Counter"
      # All of the class: they stay one line.
      find.("count")
      assert ["Shop", counters] = lines(view, "#running .item")
      assert counters =~ ~r/Counter\s*2/
      find.("nope")
      assert has_element?(view, ".list p", "Nothing matches.")
      find.("")
      assert [_, _, _] = lines(view, "#running .item")
    end

    test "the actor on the page is unfolded and marked, and can be folded again", %{conn: conn} do
      put_shop(shop())
      view = open(conn, "/next/objects/0.904.0")
      assert has_element?(view, "#running .item.on", "0.904.0")
      assert has_element?(view, "#running .item", "0.903.0")

      # A folded line stands for it then, and a new read doesn't open it.
      fold(view, "Counter")
      send(view.pid, :next_actors)
      assert has_element?(view, "#running .item.on", "Counter")
      refute has_element?(view, "#running .item", "0.904.0")
    end

    test "a supervisor of the tree has its page", %{conn: conn} do
      put_shop(shop())
      view = open(conn, "/next/objects")
      view |> element("#running a", "Shop") |> render_click()
      assert_patch(view, "/next/objects/0.901.0")
      assert has_element?(view, "#running .item.on", "Shop")
      refute has_element?(view, "p", "not there any more")
    end

    test "the owner can list what the system runs", %{conn: conn} do
      shop = shop()
      put_shop(shop)
      kernel = %{pid: self(), pid_text: "<0.50.0>", kind: :supervisor, parent: :null}
      kernel = Map.merge(kernel, %{class: :null, module: :kernel, name: "kernel_sup"})
      Stub.put_running([kernel | shop |> Map.delete(:stuck) |> Map.values()], :system)
      view = open(conn, "/next/objects")
      refute has_element?(view, "#running .item", "kernel_sup")

      view |> element("#running button", "System's too") |> render_click()
      assert has_element?(view, "#running .item", "kernel_sup")
      # The runtime's own have no page.
      refute has_element?(view, "#running a", "kernel_sup")
      view |> element("#running button", "Only yours") |> render_click()
      refute has_element?(view, "#running .item", "kernel_sup")
    end

    test "an older workspace has the actors, without a tree", %{conn: conn} do
      {_, idle} = actor("Counter")
      {_, waits} = actor("Clock", 2)
      Stub.fail_running({:error, :workspace_too_old})
      Stub.put_actors([idle, Map.merge(waits, %{queue_depth: 3, doing: "gen:do_call/4"})])
      view = open(conn, "/next/objects")

      assert [clock, "Counter"] = lines(view, "#running .item")
      assert clock =~ "3 waiting"
      refute has_element?(view, "#alone")
      refute has_element?(view, "button", "System's too")
      refute has_element?(view, "h2", "Uses the most memory")
      assert has_element?(view, "#numbers", "2 actors")
      assert has_element?(view, "#look .slot", "3 messages waiting")
      assert has_element?(open(conn, "/next/objects/0.901.0"), "h1", "0.901.0")
    end

    test "what can't be read is said, and nobody says then that all is well", %{conn: conn} do
      Stub.fail_running({:error, {:unreachable, :timeout}})
      view = open(conn, "/next/objects")
      assert has_element?(view, "#page .trouble")
      refute has_element?(view, "#fine")
    end

    test "nor once it can't be read any more, while the overview is open", %{conn: conn} do
      view = open(conn, "/next/objects")
      assert has_element?(view, "#fine")

      Stub.fail_running({:error, {:unreachable, :timeout}})
      send(view.pid, :next_actors)
      assert has_element?(view, "#page .trouble")
      refute has_element?(view, "#fine")
    end

    test "the overview comes back once the workspace answers again", %{conn: conn} do
      Stub.fail_running({:error, {:unreachable, :timeout}})
      view = open(conn, "/next/objects")
      assert has_element?(view, "#page .trouble")
      send(view.pid, :next_actors)
      assert has_element?(view, "#page .trouble")

      Stub.fail_running(nil)
      send(view.pid, :next_actors)
      assert has_element?(view, "#numbers")
      refute has_element?(view, "#page .trouble")
    end

    test "a workspace that fails late is asked less often", %{conn: conn} do
      view = open(conn, "/next/objects")
      late = 200

      Stub.fail_running(fn ->
        Process.sleep(late)
        {:error, {:unreachable, :timeout}}
      end)

      took = fn ->
        send(view.pid, :next_actors)
        :sys.get_state(view.pid).socket.assigns.actors_took
      end

      took_running = took.()
      assert took_running >= late

      # After an error the names are read first, and they can fail late as well.
      Stub.fail_running(nil)

      Stub.fail_bindings(fn ->
        Process.sleep(late)
        {:error, :unreachable}
      end)

      took = took.()
      assert took >= late
      assert has_element?(view, "#page .trouble")

      assert Objects.pause(:actors, took) >= 20 * late
      assert Objects.pause(:actors, 5) == 3000
      assert Objects.pause(:object, 5) == 100
      # It is asked again a minute after a read that ran out of time.
      assert Objects.pause(:actors, 10_000) == 60_000
    end

    # A click can be on its way when the connection goes, after a read that failed.
    test "the system's actors aren't asked for without a session", %{conn: conn} do
      view = open(conn, "/next/objects")
      Stub.fail_running({:error, :unreachable})
      send(view.pid, :next_actors)
      assert has_element?(view, "#page .trouble")
      lose_session(view)
      render_click(view, "system_processes")
      assert Process.alive?(view.pid)
    end

    test "an actor can be stopped and not named without a session", %{conn: conn} do
      put_shop(shop())
      view = open(conn, "/next/objects/0.902.0")
      render_click(view, "ask_stop_object")
      lose_session(view)
      render_submit(view, "name_object", %{"name" => "clock"})
      assert :sys.get_state(view.pid).socket.assigns.name_error =~ "The connection was lost"
      render_click(view, "stop_object")
      assert Enum.any?(Stub.calls(), &match?({:kill_actor, _}, &1))
      assert Process.alive?(view.pid)
    end

    test "the page of the processes leads to the overview", %{conn: conn} do
      assert {:error, {:live_redirect, %{to: "/next/objects"}}} = live(conn, "/next/processes")
      view = open(conn, "/next")
      render_patch(view, "/next/processes")
      assert_patch(view, "/next/objects")
      assert has_element?(view, "h1", "Overview")
    end

    test "a value that gets its name while the page is open is shown", %{conn: conn} do
      view = open(conn, "/next/objects")
      refute has_element?(view, "#values")
      Stub.put_bindings([{"n", 41}])
      send(view.pid, {:beamtalk_announcement, nil, :BindingChanged, nil, %{}})
      assert has_element?(view, "#values .item", "n")
    end

    test "a busy actor is not asked what it holds until it is free", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.seed_inspect_value("Counter", %{"value" => 3})
      asked = fn -> Enum.count(Stub.calls(), &match?({:inspect, _}, &1)) end
      busy = Map.merge(row, %{queue_depth: 0, doing: "timer:sleep/1"})
      Stub.put_actors([busy])

      view = open(conn, "/next/objects/c")
      assert has_element?(view, "section", "cannot be read yet")
      assert has_element?(view, ".does", "timer:sleep/1")
      refute has_element?(view, ".slot")

      assert has_element?(
               open(conn, "/next/objects/c/value"),
               "p",
               "c takes no message at the moment"
             )

      assert asked.() == 0

      Stub.put_actors([row])
      send(view.pid, :next_actors)
      assert has_element?(view, ".slot", "3")

      # Busy again: what it held stays, and says that it is from before.
      Stub.put_actors([busy])
      before = asked.()
      send(view.pid, :next_object)
      assert has_element?(view, ".slot", "3")
      assert has_element?(view, "p", "This is what it held before")
      assert asked.() == before
    end

    test "a busy actor inside another one is not asked either", %{conn: conn} do
      {outer, outer_row} = actor("Bank")
      {inner, inner_row} = actor("Counter", 2)
      busy = Map.merge(inner_row, %{queue_depth: 0, doing: "timer:sleep/1"})
      Stub.put_bindings([{"b", outer}])
      Stub.seed_inspect_value("Bank", %{"worker" => inner})
      Stub.seed_inspect_value("Counter", %{"value" => 3})
      asked = fn -> Enum.count(Stub.calls(), &(&1 == {:inspect, inner})) end
      Stub.put_actors([outer_row, busy])

      view = open(conn, "/next/objects/b/worker")
      assert has_element?(view, "section", "cannot be read yet")
      assert has_element?(view, ".does", "timer:sleep/1")

      assert has_element?(
               open(conn, "/next/objects/b/worker/value"),
               "p",
               "worker takes no message at the moment"
             )

      assert asked.() == 0

      Stub.put_actors([outer_row, inner_row])
      send(view.pid, :next_actors)
      assert has_element?(view, ".slot", "3")

      Stub.put_actors([outer_row, busy])
      before = asked.()
      send(view.pid, :next_object)

      assert has_element?(
               view,
               "p",
               "It takes no message at the moment. This is what it held before."
             )

      assert asked.() == before

      # Now the outer one is: the page names it, and does not say it of this one.
      Stub.put_actors([
        Map.merge(outer_row, %{queue_depth: 0, doing: "timer:sleep/1"}),
        inner_row
      ])

      send(view.pid, :next_actors)

      assert has_element?(
               view,
               "p",
               "b takes no message at the moment. This is what worker held before."
             )

      refute has_element?(view, ".does", "timer:sleep/1")
    end

    test "what the actors do is not read on another page", %{conn: conn} do
      view = open(conn, "/next")
      before = Enum.count(Stub.calls(), &match?({:running, _}, &1))
      send(view.pid, :next_actors)
      render(view)
      assert Enum.count(Stub.calls(), &match?({:running, _}, &1)) == before
    end

    test "the messages an object understands are written into its box", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.put_actors([row])
      view = open(conn, "/next/objects/c")

      assert view |> element(".messages .sel", "withValue:") |> render() =~
               ~s(&quot;detail&quot;:{&quot;at&quot;:11,&quot;text&quot;:&quot;withValue: &quot;})

      assert view |> element(".messages .sel", "increment") |> render() =~
               ~s(&quot;text&quot;:&quot;increment&quot;)
    end

    test "a new value can take the name of the object it came from", %{conn: conn} do
      Stub.put_bindings([{"n", 5}])
      Stub.put_eval_results(%{"+ 1" => {:ok, 6, "", []}, "printString" => {:ok, "5", "", []}})
      view = open(conn, "/next/objects/n")

      send_message = fn message ->
        view |> form("#send-form", message: message) |> render_submit()
        render_async(view)
      end

      send_message.("printString")
      refute has_element?(view, "#new-value")

      send_message.("+ 1")
      assert has_element?(view, "#new-value", "is as it was")
      view |> element("#new-value button", "Keep as n") |> render_click()
      # The answer itself: the message is not sent again.
      assert {:name_term, "n", 6} in Stub.calls()
      assert Enum.count(Stub.calls(), &(&1 == {:send_message, 5, "+ 1"})) == 1
      refute has_element?(view, "#new-value")
      assert has_element?(view, ".printed", "6")
    end

    test "an answer is not kept over what the name means since", %{conn: conn} do
      Stub.put_bindings([{"n", 5}])
      Stub.put_eval_results(%{"+ 1" => {:ok, 6, "", []}})
      view = open(conn, "/next/objects/n")
      view |> form("#send-form", message: "+ 1") |> render_submit()
      render_async(view)
      assert has_element?(view, "#new-value")

      Stub.put_bindings([{"n", 50}])
      send(view.pid, :next_object)
      refute has_element?(view, "#new-value")
      render_click(view, "keep_answer")
      refute Enum.any?(Stub.calls(), &match?({:name_term, _, _}, &1))
    end

    @help """
    == Counter >> increment ==
    [sealed]
      increment -> Integer

    Add *one*.

    @see Counter

    ## Examples
    ```beamtalk
    Counter spawn increment
    ```\
    """

    test "help is shown as documentation, however it is asked for", %{conn: conn} do
      asked = "Beamtalk help: Counter selector: #increment"
      Stub.put_eval_result({:ok, {:beamtalk_string, @help}, "", []})
      view = open(conn, "/next")
      run_command(view, ":help Counter increment")
      run_code(view, asked)

      # The command is listed as it was typed.
      assert has_element?(view, ".entry:nth-child(1) .ran", ":help Counter increment")

      for n <- 1..2 do
        entry = ".entry:nth-child(#{n}) .doc"
        assert has_element?(view, "#{entry} h4", "Counter >> increment")
        assert has_element?(view, "#{entry} pre", "increment -> Integer")
        assert has_element?(view, "#{entry} em", "one")
        assert has_element?(view, "#{entry} h4", "Examples")
        assert has_element?(view, "#{entry} .try")
        assert has_element?(view, ~s|#{entry} a[href="/next/code/Counter"]|)
      end

      refute has_element?(view, ".entry .value")
      assert Enum.filter(Stub.calls(), &match?({:eval, _}, &1)) == [eval: asked, eval: asked]
    end

    # Each request of a command is a task of its own.
    defp run_command(view, code) do
      run_code(view, code)
      for _ <- 1..3, do: render_async(view)
      refute has_element?(view, "#work-stop")
    end

    defp last(selector \\ ""), do: ".entry:last-child #{selector}"

    test "`:help` alone lists the commands of the box", %{conn: conn} do
      view = open(conn, "/next")
      run_command(view, ":help")

      for name <- ~w(:help :test :sync :bindings :clear),
          do: assert(has_element?(view, last("dt"), name))

      refute has_element?(view, last("dt"), ":unload")
    end

    test "`:help Erlang` shows the documentation of a function", %{conn: conn} do
      view = open(conn, "/next")
      run_command(view, ":help Erlang lists reverse")
      assert has_element?(view, last(".doc h4"), "lists")
      assert {:erlang_help, "lists", "reverse"} in Stub.calls()
    end

    test "`:test` loads the tests, runs them, and names those that failed", %{conn: conn} do
      Stub.set_run_tests(
        {:ok,
         %{
           "total" => 2,
           "passed" => 1,
           "failed" => 1,
           "skipped" => 0,
           "tests" => [
             %{"name" => "testInc", "class" => "CounterTest", "status" => "pass", "detail" => ""},
             %{
               "name" => "testDec",
               "class" => "CounterTest",
               "status" => "fail",
               "detail" => "Expected 1, got 2"
             }
           ]
         }}
      )

      view = open(conn, "/next")
      run_command(view, ":test")
      assert has_element?(view, last(".bad"), "2 tests, 1 passed, 1 failed")

      assert has_element?(
               view,
               last(~s|.failed a[href="/next/code/CounterTest/instance/testDec"]|),
               "CounterTest » testDec"
             )

      assert has_element?(view, last(".failed p"), "Expected 1, got 2")
      assert {:load_tests} in Stub.calls()
      assert {:run_tests, nil} in Stub.calls()

      none = %{"total" => 0, "passed" => 0, "failed" => 0, "skipped" => 0, "tests" => []}
      Stub.set_run_tests({:ok, none})
      run_command(view, ":t  CounterTest ")
      assert has_element?(view, last(".note"), "There are no tests.")
      refute has_element?(view, last(".bad"))
      assert {:run_tests, "CounterTest"} in Stub.calls()
    end

    test "the tests run although a file did not load, and it is said", %{conn: conn} do
      errors = [%{"path" => "test/a_test.bt", "line" => 3, "message" => "Unexpected token"}]
      Stub.set_load_tests({:ok, %{"classes" => [], "errors" => errors}})
      view = open(conn, "/next")
      run_command(view, ":test")
      assert has_element?(view, last(".bad"), "test/a_test.bt:3: Unexpected token")
      assert has_element?(view, last(".failed"))
    end

    test "no tests run when the load has not answered, as it may still go on", %{conn: conn} do
      Stub.set_load_tests({:error, {:unreachable, :timeout}})
      view = open(conn, "/next")
      run_command(view, ":test")
      assert has_element?(view, last(".bad"))
      refute Enum.any?(Stub.calls(), &match?({:run_tests, _}, &1))
    end

    test "Stop ends a command that loads, and its tests do not run", %{conn: conn} do
      Stub.hold_load_tests(self())
      view = open(conn, "/next")
      view |> form("#print-form", code: ":test") |> render_submit()
      assert_receive {:loading, loader}, 1_000
      assert has_element?(view, "#entry-now", ":test")
      # The box can still be written in.
      assert has_element?(view, "#work-cm")
      view |> element("#work-stop") |> render_click()
      send(loader, :go_on)
      for _ <- 1..2, do: render_async(view)
      assert has_element?(view, last(".bad"), "Stopped.")
      refute Enum.any?(Stub.calls(), &match?({:run_tests, _}, &1))
      assert {:cancel_tests, Stub.last_test_run_id()} in Stub.calls()
    end

    test "a Stop that did not reach the command says so and can be pressed again", %{conn: conn} do
      Stub.set_cancel_tests({:error, {:unreachable, :timeout}})
      Stub.hold_load_tests(self())
      view = open(conn, "/next")
      view |> form("#print-form", code: ":test") |> render_submit()
      assert_receive {:loading, loader}, 1_000
      view |> element("#work-stop") |> render_click()
      assert has_element?(view, ".entry .bad")
      assert has_element?(view, "#work-stop")
      send(loader, :go_on)
      for _ <- 1..2, do: render_async(view)
    end

    test "`:sync` says what it loaded in words", %{conn: conn} do
      synced = fn classes, errors ->
        {:ok,
         %{
           "summary" => "Reloaded #{length(classes)} of 5 files",
           "classes" => classes,
           "errors" => errors,
           "warnings" => ["Counter was in another package"]
         }}
      end

      Stub.set_load_project(synced.(["Greeter", "Counter"], []))
      view = open(conn, "/next")
      run_command(view, ":sync")
      assert has_element?(view, last(".note"), "Reloaded 2 of 5 files")
      assert has_element?(view, last(~s|.names a[href="/next/code/Counter"]|))
      assert has_element?(view, last(), "Counter was in another package")

      # What did not load, a dependency too.
      error = %{"path" => "some_dep", "message" => "No such class"}
      Stub.set_load_project(synced.([], [error]))
      run_command(view, ":sync")
      assert has_element?(view, last(".bad"), "some_dep: No such class")

      stopped = {:beamtalk_error, :interrupted, :TestRunner, nil, "Test run stopped", nil, %{}}
      Stub.set_load_project({:error, stopped})
      run_command(view, ":sync")
      assert has_element?(view, last(".bad"), "Stopped.")

      run_command(view, ":sync now")
      assert has_element?(view, last(".bad"), "takes no arguments")
      assert evals() == []
    end

    test "`:bindings` lists the names with their values, each a link", %{conn: conn} do
      view = open(conn, "/next")
      run_command(view, ":b")
      assert has_element?(view, last(".note"), "No names yet.")

      Stub.put_bindings([{"n", 42}, {"s", {:beamtalk_string, "a"}}])
      run_command(view, ":bindings")
      assert has_element?(view, last(~s|dt a[href="/next/objects/n"]|), "n")
      assert has_element?(view, last("dd"), "42")
      assert evals() == []
    end

    test "`:clear` forgets the names, as in the terminal, and keeps the list", %{conn: conn} do
      view = open(conn, "/next")
      Stub.put_bindings([{"n", 1}, {"m", 2}])
      run_code(view, "n := 1")
      run_command(view, ":clear")
      assert evals() == ["n := 1", "Session current clear"]
      assert has_element?(view, last(".note"), "Forgot 2 names. The Clear button above")
      assert has_element?(view, ".entry:first-child", "n := 1")

      Stub.put_bindings([{"n", 1}])
      run_command(view, ":clear")
      assert has_element?(view, last(".note"), "Forgot 1 name.")

      Stub.put_bindings([])
      run_command(view, ":clear")
      assert has_element?(view, last(".note"), "There were no names to forget.")

      Stub.put_eval_result({:error, "It broke", "", []})
      run_command(view, ":clear")
      assert has_element?(view, last(".bad"), "It broke")
      refute has_element?(view, last(".note"))
    end

    test "a command that is not of the box says where it is, or what is near", %{conn: conn} do
      view = open(conn, "/next")
      run_command(view, ":tset")

      assert has_element?(
               view,
               last(".bad"),
               "There is no command :tset. Did you mean :test? :help lists them."
             )

      run_command(view, ":xyzzy")
      assert has_element?(view, last(".bad"), "There is no command :xyzzy. :help lists them.")
      run_command(view, ":flush")
      assert has_element?(view, last(~s|.note a[href="/next/changes"]|), "Changes")
      run_command(view, ":remove-class Counter")
      assert has_element?(view, last(".note"), "the page of the class")
      run_command(view, ":show-codegen 1")
      assert has_element?(view, last(".note"), "a command of the terminal only")
      run_command(view, ":quit")
      assert has_element?(view, last(".note"), "nothing to leave")

      Stub.put_command_error({:beamtalk_error, :unknown_op, :REPL, nil, "Unknown", nil, %{}})
      run_command(view, ":sync")
      assert has_element?(view, last(".bad"), "older Beamtalk")
      assert evals() == []
    end

    test "a colon offers the commands, and what they are about is completed as code", %{
      conn: conn
    } do
      view = open(conn, "/next")
      render_hook(view, "complete", %{"code" => ":"})
      assert_reply(view, %{"completions" => [%{"label" => ":help", "detail" => _} | _] = all})
      assert length(all) == 5
      render_hook(view, "complete", %{"code" => ":te"})
      assert_reply(view, %{"completions" => [%{"label" => ":test"}]})

      render_hook(view, "complete", %{"code" => ":help Counter si"})
      assert_reply(view, %{"completions" => _})
      assert {:complete, "Counter si"} in Stub.calls()

      render_hook(view, "diagnostics", %{"code" => ":help Counter"})
      assert_reply(view, %{"diagnostics" => []})
      refute Enum.any?(Stub.calls(), &match?({:diagnostics, _}, &1))
    end

    test "a String with several lines is shown with them, folded when it is long", %{conn: conn} do
      long = Enum.map_join(1..40, "\n", &"line #{&1}")
      written = &{:ok, {:beamtalk_string, &1}, "", []}

      Stub.put_eval_results(%{
        "short" => written.("a\nb \\n c"),
        "long" => written.(long),
        "one" => written.("no lines")
      })

      view = open(conn, "/next")
      for code <- ~w(short long one), do: run_code(view, code)

      lines = fn n ->
        view
        |> element(".entry:nth-child(#{n}) .string-lines")
        |> render()
        |> LazyHTML.from_fragment()
        |> LazyHTML.text()
      end

      # As the value is written without a workspace. A backslash of the text is still one.
      assert lines.(1) == ~s({:beamtalk_string, "a\nb \\\\n c"})
      refute has_element?(view, ".entry:nth-child(1) .more")
      assert has_element?(view, ".entry:nth-child(3) .value", ~s("no lines"))
      refute has_element?(view, ".entry:nth-child(3) .string-lines")

      # All of it is in the page, for a copy.
      assert lines.(2) == ~s({:beamtalk_string, "#{long}"})
      assert has_element?(view, ".entry:nth-child(2) .short")
      more = element(view, ".entry:nth-child(2) .more", "Show all 40 lines")
      render_click(more)
      refute has_element?(view, ".entry:nth-child(2) .short")
      assert has_element?(view, ~s|.more[aria-expanded="true"]|, "Show less")
    end

    test "a long value on one line is folded, too", %{conn: conn} do
      Stub.put_eval_result({:ok, Integer.pow(10, 900), "", []})
      view = open(conn, "/next")
      run_code(view, "10 raisedTo: 900")
      assert has_element?(view, ".entry .short .value", String.duplicate("0", 900))
      view |> element(".entry .more", "Show all") |> render_click()
      refute has_element?(view, ".entry .short")

      Stub.put_eval_result({:ok, [1, 2, 3], "", []})
      run_code(view, "few")
      refute has_element?(view, ".entry:last-child .more")
    end

    test "a result that has a name leads to its page", %{conn: conn} do
      Stub.put_bindings([{"n", 5}])
      view = open(conn, "/next")
      run_code(view, "n := 5\nn\nn + 1\ntrue")
      assert has_element?(view, ~s|.entry:nth-child(1) .value a[href="/next/objects/n"]|)
      assert has_element?(view, ~s|.entry:nth-child(2) .value a[href="/next/objects/n"]|)
      refute has_element?(view, ".entry:nth-child(3) .value a")
      refute has_element?(view, ".entry:nth-child(4) .value a")

      # Also when it is shown with its lines, or as help.
      Stub.put_bindings([{"s", {:beamtalk_string, "a\nb"}}])
      Stub.put_eval_result({:ok, {:beamtalk_string, "a\nb"}, "", []})
      run_code(view, "s := text\ns := Beamtalk help: Counter\ntext copy")
      assert has_element?(view, ~s|.entry:nth-child(5) .string-lines a[href="/next/objects/s"]|)
      assert has_element?(view, ~s|.entry:nth-child(6) a.more[href="/next/objects/s"]|)
      refute has_element?(view, ".entry:nth-child(7) .string-lines a")

      # Statements that ran as one: the value is the last one's.
      assert Work.object(1.5, "n := 1.5") == "/next/objects/n"
      assert Work.object(2, "n := 1. m := 2") == nil
      assert Work.object(2, " n .\n") == "/next/objects/n"
      assert Work.object(2, "n := m foo: 1.5.\n") == "/next/objects/n"
      # Soon, too, however long the code is.
      long = "n := " <> String.duplicate(" ", 1_000_000) <> ". m"
      {micros, nil} = :timer.tc(fn -> Work.object(2, long) end)
      assert micros < 1_000_000
    end

    test "what is run is listed with its value, or the error", %{conn: conn} do
      view = open(conn, "/next")
      view |> form("#print-form", code: "3 + 4") |> render_submit()
      render_async(view)
      assert has_element?(view, ".entry", "3 + 4")
      assert has_element?(view, ".entry .value", "stub-result")

      Stub.put_eval_result({:error, {:compile_error, "no such thing"}, "", []})
      view |> form("#print-form", code: "oops") |> render_submit()
      render_async(view)
      assert has_element?(view, ".entry:last-child .bad")
      assert has_element?(view, ".entry:first-child .value", "stub-result")
    end

    test "Enter on an unfinished text makes a new line, and nothing else does", %{conn: conn} do
      view = open(conn, "/next")
      print = &(view |> form("#print-form", code: &1) |> render_submit(%{"enter" => &2}))

      print.("Package classes:", "true")
      assert_push_event(view, "work_newline", %{})
      refute has_element?(view, ".entry")

      # Ctrl-Enter and the button run what is written.
      print.("Package classes:", "")
      assert_push_event(view, "work_set", %{text: ""})
      render_async(view)
      assert has_element?(view, ".entry", "Package classes:")

      # So does Enter where the workspace cannot tell.
      Stub.put_input_finished({:error, :unknown_op})
      print.("later at:", "true")
      assert_push_event(view, "work_set", %{text: ""})
      render_async(view)
      assert has_element?(view, ".entry", "later at:")

      # A command is no code, so nobody is asked.
      Stub.put_input_finished({:ok, false})
      print.(":help", "true")
      assert_push_event(view, "work_set", %{text: ""})
      refute_push_event(view, "work_newline", %{}, 50)
    end

    test "statements typed together run in order, each with its own result", %{conn: conn} do
      Stub.put_eval_results(%{
        "a := 1" => {:ok, 1, "hello\n", []},
        "a + 1" => {:ok, 2, "", [%{message: "odd", hint: nil}]}
      })

      view = open(conn, "/next")
      run_code(view, "a := 1\na + 1")
      assert evals() == ["a := 1", "a + 1"]
      assert has_element?(view, ".entry:nth-child(1) .value", "1")
      assert has_element?(view, ".entry:nth-child(1) .out", "hello")
      assert has_element?(view, ".entry:nth-child(2) .value", "2")
      assert has_element?(view, ".entry:nth-child(2) .amber", "odd")
      refute has_element?(view, ".entry:nth-child(3)")
      refute has_element?(view, ".entry .note")
    end

    test "the statements after one that fails do not run, and can be edited again", %{conn: conn} do
      Stub.put_eval_results(%{"b" => {:error, "no such name", "", []}})
      view = open(conn, "/next")
      run_code(view, "a\nb\nc\nd")
      assert evals() == ["a", "b"]
      assert has_element?(view, ".entry:last-child .bad", "no such name")
      assert has_element?(view, ".entry:last-child", "The 2 statements after it did not run.")

      view |> element(".entry:last-child .again") |> render_click()
      assert_push_event(view, "work_set", %{text: "b\nc\nd"})
    end

    test "a near name of an error corrects what was run, and the rest stays", %{conn: conn} do
      error =
        {:beamtalk_error, :class_not_found, :Acount, :spawn,
         {:beamtalk_string, "No class is called `Acount`."}, :undefined,
         %{
           formatted: "No class is called `Acount`. Did you mean `Account` or `Count`?",
           near: %{name: "Acount", near: ["Account", "Count"]}
         }}

      Stub.put_eval_results(%{"b := Acount spawn" => {:error, error, "", []}})
      view = open(conn, "/next")
      run_code(view, "b := Acount spawn\nb balance")
      # Running empties the box.
      assert_push_event(view, "work_set", %{text: ""})

      assert view
             |> element(".entry:last-child .bad")
             |> render()
             |> LazyHTML.from_fragment()
             |> LazyHTML.text() =~ "No class is called Acount. Did you mean Account or Count?"

      assert has_element?(view, ".entry:last-child .bad code", "Acount")

      view |> element(".entry:last-child .bad button", "Account") |> render_click()
      assert_push_event(view, "work_set", %{text: "b := Account spawn\nb balance"})
      assert evals() == ["b := Acount spawn"]

      # A name that was not offered does nothing.
      id =
        view |> element(".entry:last-child") |> render() |> then(&Regex.run(~r/entry-(\d+)/, &1))

      render_hook(view, "work_near", %{"id" => Enum.at(id, 1), "name" => "Other"})
      refute_push_event(view, "work_set", %{}, 50)
    end

    test "an example of the documentation is put into the box, and not run", ctx do
      Application.put_env(:bt_attach, :workspace_client, Examples)
      view = open(ctx.conn, @increment)

      view |> element(".doc-example .try[phx-value-code^='c := ']") |> render_click()
      assert_push_event(view, "work_add", %{text: "c := Counter spawn\nc increment  // => 1"})
      view |> element("#open-method .doc-example .try") |> render_click()
      assert_push_event(view, "work_add", %{text: "Counter spawn increment"})

      # The Erlang one has no button, and the text of one cannot become markup.
      assert has_element?(view, "pre.doc-code", "counter:start().")
      buttons = view |> render() |> Floki.parse_document!() |> Floki.find(".try")
      assert length(buttons) == 3

      refute has_element?(view, ".doc script")
      view |> element(".try[phx-value-code*='script']") |> render_click()
      assert_push_event(view, "work_add", %{text: ~S["\"><script>alert(1)</script>"]})
      assert evals() == []

      # Nor is there a button once the panel is gone.
      lose_session(view)
      assert has_element?(view, "#open-method pre.doc-code", "Counter spawn increment")
      refute has_element?(view, ".try")
      render_hook(view, "work_try", %{"code" => "1"})
      refute_push_event(view, "work_add", %{text: "1"}, 50)

      # Someone without the panel has the example only.
      view = open(ctx.observer, @increment)
      assert has_element?(view, "#open-method pre.doc-code", "Counter spawn increment")
      refute has_element?(view, ".try")
      render_hook(view, "work_try", %{"code" => "1"})
      refute_push_event(view, "work_add", %{}, 50)
    end

    test "is folded where the browser has it folded, and an example opens it", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, Examples)
      view = open(conn, "/next")
      refute has_element?(view, ".work.folded")
      view |> element(".work .fold") |> render_click()
      assert has_element?(view, ".work.folded")
      assert_push_event(view, "work_open", %{open: false})

      view = open(put_connect_params(conn, %{"work_folded" => true}), @increment)
      assert has_element?(view, ".work.folded")
      view |> element("#open-method .try") |> render_click()
      refute has_element?(view, ".work.folded")
      assert_push_event(view, "work_open", %{open: true})

      view = open(put_connect_params(conn, %{"work_folded" => false}), "/next")
      refute has_element?(view, ".work.folded")
    end

    test "Stop ends the statement that runs and those after it", %{conn: conn} do
      gate = gate_eval()
      view = open(conn, "/next")
      view |> form("#print-form", code: "a\nb") |> render_submit()
      assert_receive {:evaluating, "a", worker}
      assert has_element?(view, "#entry-now", "a")
      refute has_element?(view, "#work-run")

      # What is written meanwhile stays in the box.
      assert_push_event(view, "work_set", %{text: ""})
      view |> form("#print-form", code: "later") |> render_submit()
      refute_push_event(view, "work_set", %{}, 50)

      view |> element("#work-stop") |> render_click()
      send(worker, gate)
      render_async(view)
      assert has_element?(view, "#work-run")
      refute has_element?(view, "#entry-now")
      assert has_element?(view, ".entry:last-child", "The statement after it did not run.")
      refute_receive {:evaluating, "b", _}, 50
    end

    test "what takes too long is stopped in the workspace too", %{conn: conn} do
      Application.put_env(:bt_attach, :too_slow_test, self())
      on_exit(fn -> Application.delete_env(:bt_attach, :too_slow_test) end)
      Application.put_env(:bt_attach, :workspace_client, TooSlow)
      view = open(conn, "/next")
      session = :sys.get_state(view.pid).socket.assigns.session_pid

      run_code(view, "slow")
      assert has_element?(view, ".entry .bad", "did not respond in time")
      assert_received {:interrupted, ^session}

      run_code(view, "1")
      assert has_element?(view, ".entry:last-child .value", "stub-result")
      refute_received {:interrupted, _}
    end

    test "a load of the project that takes too long goes on in the workspace", %{conn: conn} do
      Application.put_env(:bt_attach, :too_slow_test, self())
      on_exit(fn -> Application.delete_env(:bt_attach, :too_slow_test) end)
      Application.put_env(:bt_attach, :workspace_client, TooSlow)
      view = open(conn, "/next")

      render_hook(view, "load_project", %{})
      render_async(view)
      assert render(view) =~ "did not respond in time"
      refute_received {:interrupted, _}
    end

    test "Stop while the text is still being split runs nothing of it", %{conn: conn} do
      gate = gate_eval()
      test = self()

      Stub.put_statements(fn _code ->
        send(test, {:splitting, self()})
        receive do: (^gate -> {:ok, ["a", "b"]})
      end)

      view = open(conn, "/next")
      view |> form("#print-form", code: "a\nb") |> render_submit()
      assert_receive {:splitting, worker}
      view |> element("#work-stop") |> render_click()
      send(worker, gate)
      render_async(view)
      assert has_element?(view, ".entry:last-child .bad", "Stopped before it ran.")
      assert has_element?(view, ".entry:last-child", "The statement after it did not run.")
      refute_receive {:evaluating, _, _}, 50
    end

    # The Objects view asks its own question about stopping (`:stopping`).
    test "opening an actor while statements run, and Stop there, touch only the run",
         %{conn: conn} do
      gate = gate_eval()
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.put_actors([row])
      view = open(conn, "/next")
      view |> form("#print-form", code: "a\nb\nc") |> render_submit()
      assert_receive {:evaluating, "a", worker}
      render_patch(view, "/next/objects/c")
      send(worker, gate)
      assert_receive {:evaluating, "b", worker}

      view |> element("#work-stop") |> render_click()
      refute has_element?(view, ".ask")
      send(worker, gate)
      render_async(view)
      assert has_element?(view, ".entry:last-child", "The statement after it did not run.")

      view |> element("button", "Stop it…") |> render_click()
      view |> form("#print-form", code: "d") |> render_submit()
      assert has_element?(view, ".ask")
    end

    test "when the session dies the statements that were left are kept", %{conn: conn} do
      gate = gate_eval()
      view = open(conn, "/next")
      view |> form("#print-form", code: "a\nb\nc") |> render_submit()
      assert_receive {:evaluating, "a", worker}
      lose_session(view)
      send(worker, gate)
      render_async(view)
      assert [entry] = :sys.get_state(view.pid).socket.assigns.entries
      assert entry.error =~ "The connection was lost"
      assert Work.text(entry) == "a\nb\nc"
    end

    test "when the evaluation crashes the statements that were left are kept", %{conn: conn} do
      gate = gate_eval()
      view = open(conn, "/next")
      view |> form("#print-form", code: "a\nb") |> render_submit()
      assert_receive {:evaluating, "a", worker}

      capture_log(fn ->
        send(worker, {gate, :crash})
        render_async(view)
      end)

      assert has_element?(view, ".entry .bad", "The evaluation ended unexpectedly.")
      assert has_element?(view, ".entry", "The statement after it did not run.")
    end

    test "a workspace that cannot split a text runs it as one", %{conn: conn} do
      Stub.put_statements({:error, :unknown_op})
      view = open(conn, "/next")
      run_code(view, "a := 1\na + 1")
      assert evals() == ["a := 1\na + 1"]
    end

    @tag :tmp_dir
    test "the list is still there after a lost connection, with what ran then", %{
      conn: conn,
      tmp_dir: home
    } do
      one_person(home)
      gate = gate_eval()
      # Where the registry asks whether the session is still alive.
      node = System.get_env("BT_WORKSPACE_NODE")
      System.put_env("BT_WORKSPACE_NODE", to_string(node()))

      on_exit(fn ->
        if node,
          do: System.put_env("BT_WORKSPACE_NODE", node),
          else: System.delete_env("BT_WORKSPACE_NODE")
      end)

      token = "tab-#{System.unique_integer([:positive])}"
      conn = put_connect_params(conn, %{"workspace_token" => token})
      view = open(conn, "/next")
      view |> form("#print-form", code: "a") |> render_submit()
      assert_receive {:evaluating, "a", worker}
      send(worker, gate)
      render_async(view)
      view |> form("#print-form", code: "b\nc\nd") |> render_submit()
      assert_receive {:evaluating, "b", worker}

      # The new screen can be there before the old one has ended.
      again = open(conn, "/next")
      assert has_element?(again, ".entry:nth-child(1) .value", "stub-result")
      assert has_element?(again, ".entry:nth-child(2) .bad", "The connection was lost")
      assert has_element?(again, ".entry:nth-child(2)", "The 2 statements after it did not run.")
      assert has_element?(again, "#work-run")

      # The old one does not run what the new one says did not run.
      send(worker, gate)
      render_async(view)
      refute_receive {:evaluating, "c", _}, 50
      assert has_element?(view, ".entry:last-child .bad", "went on in another page")

      # But both can be alive, when a tab is duplicated: it runs what is written there.
      view |> form("#print-form", code: "e\nf") |> render_submit()
      assert_receive {:evaluating, "e", worker}
      send(worker, gate)
      assert_receive {:evaluating, "f", worker}
      send(worker, gate)
      render_async(view)

      again |> element("button[aria-label='Clear the list']") |> render_click()
      refute has_element?(open(conn, "/next"), ".entry")
    end

    @tag :tmp_dir
    test "who comes back finds what they ran, as text, and nothing runs again", %{
      conn: conn,
      tmp_dir: home
    } do
      one_person(home)
      {term, row} = actor("Counter")
      Stub.put_actors([row])

      Stub.put_eval_results(%{
        "Counter spawn" => {:ok, term, "", []},
        "c := Counter spawn" => {:ok, term, "", []},
        "n := 3" => {:ok, 3, "", []},
        "Transcript show: 1" => {:ok, nil, "printed", ["watch out"]},
        "lines" => {:ok, {:beamtalk_string, "one\ntwo"}, "", []},
        "1 / 0" => {:error, "No way", "", []}
      })

      pid = row.pid |> :erlang.pid_to_list() |> to_string() |> String.trim("<")
      address = "/next/objects/#{String.trim(pid, ">")}"
      view = open(conn, "/next")

      for code <- ["Counter spawn", "n := 3", "lines", "Transcript show: 1"],
          do: run_code(view, code)

      run_code(view, "1 / 0\n2")
      assert has_element?(view, ".entry .value a", ~r/./)
      ran = evals()

      # Without the token of the tab, as a window that is opened anew.
      again = open(conn, "/next")
      assert has_element?(again, ".entry:nth-child(1) .value a[href='#{address}']")
      assert has_element?(again, ".entry:nth-child(2) .value", "n is gone")
      refute has_element?(again, ".entry:nth-child(2) .value a")
      assert has_element?(again, ".entry:nth-child(3) .string-lines")
      assert has_element?(again, ".entry:nth-child(4) .out", "printed")
      assert has_element?(again, ".entry:nth-child(4) .amber", "watch out")
      assert has_element?(again, ".entry:nth-child(5) .bad", "No way")
      assert has_element?(again, ".entry:nth-child(5)", "The statement after it did not run.")
      assert evals() == ran

      again |> element(".entry:nth-child(2) button[aria-label='Edit again']") |> render_click()
      assert_push_event(again, "work_set", %{text: "n := 3"})

      # An actor outlives the name it was given.
      run_code(again, "c := Counter spawn")
      named = ".entry:nth-child(6) .value"
      other = open(conn, "/next")
      assert has_element?(other, "#{named} a[href='#{address}']")
      assert has_element?(other, named, "c is gone, the actor still runs")

      Stub.put_actors([])
      gone = open(conn, "/next")
      assert has_element?(gone, ".entry:nth-child(1) .value", "gone")
      refute has_element?(gone, ".entry:nth-child(1) .value a")
      assert has_element?(gone, named, ~r/c is gone$/)
      refute has_element?(gone, "#{named} a")
    end

    @tag :tmp_dir
    test "a second window goes its own way, and Clear forgets for all of them", %{
      conn: conn,
      tmp_dir: home
    } do
      one_person(home)
      first = open(conn, "/next")
      run_code(first, "x one")
      second = open(conn, "/next")
      run_code(second, "x two")
      assert has_element?(second, ".entry:nth-child(1)", "x one")
      refute has_element?(first, ".entry", "x two")
      assert conn |> open("/next") |> has_element?(".entry:nth-child(2)", "x two")

      first |> element("button[aria-label='Clear the list']") |> render_click()
      assert has_element?(second, ".entry", "x two")
      refute conn |> open("/next") |> has_element?(".entry")
    end

    @tag :tmp_dir
    test "a documentation comes back as the text it is", %{conn: conn, tmp_dir: home} do
      one_person(home)
      Stub.put_eval_result({:ok, {:beamtalk_string, "# Counter\nCounts"}, "", []})
      view = open(conn, "/next")
      run_code(view, "Beamtalk help: Counter")
      assert has_element?(view, ".entry .doc")
      again = open(conn, "/next")
      assert has_element?(again, ".entry .string-lines", "Counts")
      refute has_element?(again, ".entry .doc")

      # What `:help` answers is the text itself: a `\n` in it is in the code of an example.
      add_run(%{code: ":help Counter", form: {:help, ""}, value: ~S(say: "a\nb")})
      again = open(conn, "/next")
      assert has_element?(again, ".entry:nth-child(2) .string-lines", ~S(say: "a\nb"))

      # A long one says that it was cut, also where its line ends are written as two characters.
      long = ~S("a\nb\nc\n) <> String.duplicate("x", 30_000) <> ~S(")
      add_run(%{code: "Beamtalk help: Ledger", form: {:help, ""}, value: long})
      again = open(conn, "/next")
      assert has_element?(again, ".entry:nth-child(3) .string-lines")
      assert has_element?(again, ".entry:nth-child(3) .note", "Only the beginning is shown.")
    end

    @tag :tmp_dir
    test "the page opens whatever the workspace says that still runs", %{
      conn: conn,
      tmp_dir: home
    } do
      one_person(home)

      keep_run(%{
        "code" => "x := X spawn",
        "value" => "Actor(X)",
        "object" => "/next/objects/0.1.0"
      })

      # Then nothing is said about the actor, but there is a way to it.
      for prepare <- [
            fn -> Stub.put_actors([%{} | :bad]) end,
            fn -> Stub.fail_actors({:error, {:unreachable, :timeout}}) end
          ] do
        prepare.()
        view = open(conn, "/next")
        assert has_element?(view, ".entry .value a[href='/next/objects/0.1.0']", "Actor(X)")
        assert has_element?(view, ".entry .value", ~r/x is gone$/)
      end
    end

    defp add_run(outcome, taken? \\ false) do
      assigns =
        Map.merge(Work.init_assigns(), %{
          work_taken: taken?,
          row_kept: true,
          token: nil,
          role: :owner
        })

      %Phoenix.LiveView.Socket{} |> Phoenix.Component.assign(assigns) |> Work.add(outcome, [])
    end

    defp keep_run(run) do
      %{"id" => 1, "front" => "another", "rest" => [], "lines" => false}
      |> Map.merge(run)
      |> BtAttachWeb.Live.Next.Runs.keep(%{role: :owner})
    end

    @tag :tmp_dir
    test "what is listed again keeps its place in the conversation with the agent", %{
      conn: conn,
      tmp_dir: home
    } do
      one_person(home)
      # A front that is gone had numbers of its own.
      for {code, id} <- [{"x old", 9_000_000_000}, {"x later", 9_000_000_001}],
          do: keep_run(%{"code" => code, "id" => id})

      number = fn -> System.unique_integer([:positive, :monotonic]) end
      said = fn text -> %{kind: :question, text: text, id: number.(), at: number.()} end

      view = open(conn, "/next")
      before = said.("before")
      run_code(view, "x one")
      between = said.("between")
      run_code(view, "x two")

      entries = :sys.get_state(open(conn, "/next").pid).socket.assigns.entries

      assert ["x old", "x later", "before", "x one", "between", "x two"] ==
               for(
                 {_kind, one} <- Stream.blocks(entries, [before, between]),
                 do: one[:code] || one.text
               )
    end

    @tag :tmp_dir
    test "a row that another page has taken over is kept by that one only", %{tmp_dir: home} do
      one_person(home)

      add = fn taken? ->
        add_run(%{code: "a"}, taken?)
        {:ok, kept} = Stub.kept_runs()
        length(kept)
      end

      assert add.(true) == 0
      assert add.(false) == 1
    end

    @tag :tmp_dir
    test "Clear says so when it could not forget, and keeps the list", %{
      conn: conn,
      tmp_dir: home
    } do
      dir = one_person(home)
      view = open(conn, "/next")
      run_code(view, "a")
      File.rm!(Path.join(dir, "ide-runs.key"))
      File.mkdir!(Path.join(dir, "ide-runs.key"))
      Stub.fail_kept_runs({:error, :timeout})
      view |> element("button[aria-label='Clear the list']") |> render_click()
      assert has_element?(view, ".entry:nth-child(1)", "a")
      assert has_element?(view, ".entry:nth-child(2) .bad", "could not be cleared")
    end

    test "with sign-in the list is the window's own", %{conn: conn} do
      run_code(open(conn, "/next"), "a")
      refute conn |> open("/next") |> has_element?(".entry")
      assert Stub.kept_runs() == {:ok, []}
    end

    @tag :tmp_dir
    test "a long result is kept as far as it is shown, and long code whole", %{
      conn: conn,
      tmp_dir: home
    } do
      one_person(home)
      lines = Enum.map_join(1..10_000, "\n", &"line #{&1}")
      Stub.put_eval_result({:ok, 1, lines, []})
      code = String.duplicate("1 + ", 10_000) <> "1"
      run_code(open(conn, "/next"), code)

      again = open(conn, "/next")
      out = again |> element(".entry .out") |> render()
      assert out =~ "line 400"
      refute out =~ "line 401"
      assert has_element?(again, ".entry .note", "Only the beginning is shown.")
      assert [entry] = :sys.get_state(again.pid).socket.assigns.entries
      assert entry.code == code
      assert byte_size(entry.output) < 10_000
    end

    test "a very long result is cut", %{conn: conn} do
      lines = Enum.map_join(1..10_000, "\n", &"line #{&1}")
      Stub.put_eval_result({:ok, 1, lines, []})
      view = open(conn, "/next")
      run_code(view, "a")
      out = view |> element(".entry .out") |> render()
      assert out =~ "line 400"
      refute out =~ "line 401"
      assert has_element?(view, ".entry .note", "Only the beginning is shown.")

      # In characters, not in the middle of one.
      assert {cut, true} = Work.shown(String.duplicate("é", 30_000))
      assert cut == String.duplicate("é", 20_000)
      assert Work.shown("short") == {"short", false}
    end

    test "a run brings the page beside it up to date, once it has ended", %{conn: conn} do
      run = fn view ->
        view |> form("#print-form", code: "c increment") |> render_submit()
        render_async(view)
      end

      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.put_actors([row])
      Stub.seed_inspect_value("Counter", %{"value" => 3})
      view = open(conn, "/next/objects/c")
      Stub.seed_inspect_value("Counter", %{"value" => 4})
      Stub.put_bindings([{"c", term}, {"d", 1}])
      run.(view)
      assert has_element?(view, ".slot", "4")
      assert has_element?(view, ".list .item", "d")

      {_, late} = actor("Late", 2)
      Stub.put_actors([row, late])
      run.(view)
      assert has_element?(view, "#running .item", "Late")

      view = open(conn, "/next/changes")
      file = %{path: "notes.md", index: :unmodified, worktree: :untracked}
      Stub.set_git_status({:ok, %{branch: "main", truncated: false, files: [file]}})
      run.(view)
      assert has_element?(view, "button", "What changed in notes.md")
    end

    test "an actor opened by its pid is shown under its name", %{conn: conn} do
      {term, row} = actor("Counter")
      Stub.put_bindings([{"c", term}])
      Stub.put_actors([row])

      view = open(conn, "/next")
      render_patch(view, "/next/objects/0.901.0")
      assert_patch(view, "/next/objects/c")
      assert has_element?(view, "h1", "c")
    end

    test "the transcript comes in as it is written", %{conn: conn} do
      view = open(conn, "/next/transcript")
      send(view.pid, {:transcript_output, "hello\n"})
      assert has_element?(view, ".log", "hello")
      view |> element("button", "Clear") |> render_click()
      refute has_element?(view, ".log")
    end

    test "a burst of the transcript is one update, with the last lines only" do
      kept = 500
      socket = %Phoenix.LiveView.Socket{}
      socket = Phoenix.Component.assign(socket, :transcript, [])
      for n <- 2..kept, do: send(self(), {:transcript_output, "line #{n}"})
      # One that is no text yet, and more than one update takes.
      send(self(), {:transcript_output, ~c"last"})

      socket = Objects.transcript(socket, "line 1")
      assert ["line 1", "line 2" | _] = socket.assigns.transcript
      assert length(socket.assigns.transcript) == kept
      assert_received {:transcript_output, ~c"last"}

      socket = Objects.transcript(socket, ~c"last")
      assert ["line 2" | _] = socket.assigns.transcript
      assert List.last(socket.assigns.transcript) == "last"
      assert length(socket.assigns.transcript) == kept
    end
  end

  describe "Changes" do
    # The entry of an edit is written after its class is loaded (BT-6951).
    test "an entry written after the last refresh still shows up", %{conn: conn} do
      view = open(conn, "/next/changes")
      refute has_element?(view, ".tab .count")
      Stub.seed_change_row(row([]))
      send(view.pid, {:beamtalk_announcement, nil, :ChangeLogChanged, nil, %{}})
      assert :sys.get_state(view.pid).socket.assigns.code_stale
      send(view.pid, :next_code)
      assert has_element?(view, ".tab .count", "1")
    end

    test "a save made elsewhere shows the files it wrote", %{conn: conn} do
      view = open(conn, "/next/changes")
      refute render(view) =~ "src/counter.bt"

      file = %{path: "src/counter.bt", index: :unmodified, worktree: :modified}
      Stub.set_git_status({:ok, %{branch: "main", files: [file]}})
      send(view.pid, :next_code)
      assert render(view) =~ "src/counter.bt"
    end

    @diff """
    --- a/src/counter.bt
    +++ b/src/counter.bt
    @@ -1,1 +1,1 @@
    - increment => 1
    + increment => 2
    """

    defp row(over) do
      Map.merge(
        %{
          class: "Counter",
          selector: "increment",
          side: "instance",
          kind: "instance",
          intent: "durable",
          flushable: true,
          flushed: false,
          author_kind: "human",
          diff: @diff
        },
        Map.new(over)
      )
    end

    test "each change shows its author and what it did to the code", %{conn: conn} do
      Stub.seed_change_row(row([]))
      Stub.seed_change_row(row(selector: "reset", side: "class", author_kind: "agent"))
      view = open(conn, "/next/changes")

      assert has_element?(view, ".change", "Counter » increment")
      assert has_element?(view, ".change", "Counter class » reset")
      assert has_element?(view, ".change .name", "Agent")
      assert has_element?(view, ".diff .remove", "increment => 1")
      assert has_element?(view, ".diff .add", "increment => 2")
      refute has_element?(view, ".diff", "src/counter.bt")
    end

    # Three methods with one edit, one more in each of two classes, a test, a rename.
    defp seed_review do
      Stub.set_browse_classes(
        for {class, super} <- [Counter: "Object", Account: "Object", CounterTest: "TestCase"] do
          %{
            "name" => to_string(class),
            "superclass" => super,
            "source_origin" => "project",
            "source_file" => "src/a.bt"
          }
        end
      )

      added = "--- a/f\n+++ b/f\n@@ -0,0 +1,1 @@\n+ "

      for row <- [
            row(author_kind: "agent"),
            row(class: "Account", author_kind: "agent"),
            row(selector: "next", side: "class"),
            row(selector: "reset", diff: added <> "reset => 0"),
            row(selector: "limit", kind: "rename-method", was: "max", diff: nil),
            row(class: "Account", selector: "close", diff: added <> "close => 1"),
            row(class: "CounterTest", selector: "testReset", diff: added <> "testReset => 2")
          ],
          do: Stub.seed_change_row(row)
    end

    test "a large change is read by class, the same edit once, and tests last", %{conn: conn} do
      seed_review()
      view = open(conn, "/next/changes")
      assert has_element?(view, ".page .mute", "7 changes in 3 classes")

      # A class with several has a heading, and says that it has another edit below.
      assert has_element?(view, "h2 .name", ~r/Counter\s.*2 changes.*2 more below/s)
      assert has_element?(view, ".within .name", "Renamed from max")
      assert has_element?(view, ".change .name", ~r/Account » close.*1 more below/s)

      # The one edit, and where it was made.
      assert has_element?(view, ".same .name", "The same edit in 3 methods")
      # In the file of the renamed method.
      refute has_element?(view, ".same .name", "Checked: nothing else changed in them")
      assert has_element?(view, ".same .name", "A rename changes their files too")
      # Once in the heading, as the methods have different names, and once in the diff.
      assert length(Regex.scan(~r/increment =&gt; 2/, page_text(view))) == 2

      for name <- ["Counter » increment", "Account » increment", "Counter class » next"],
          do: assert(has_element?(view, ".same .place a", name))

      text = page_text(view)
      assert [_, tests] = String.split(text, "tests-part")
      assert tests =~ "CounterTest » testReset"
      refute tests =~ "The same edit"
    end

    test "an edit in several methods, and nothing renamed, is all that changed in them",
         %{conn: conn} do
      for class <- ["Counter", "Account"], do: Stub.seed_change_row(row(class: class))
      view = open(conn, "/next/changes")
      assert has_element?(view, ".same .name", "Checked: nothing else changed in them")
      refute has_element?(view, ".same .name", "A rename")

      # A change that is not in the list can be of one of them.
      Stub.set_changes_truncated(true)
      view = open(conn, "/next/changes")
      assert has_element?(view, ".same .name", "The same edit in 2 methods")
      assert has_element?(view, ".page .mute", "the list is cut")
      refute has_element?(view, ".same .name", "Checked")
    end

    test "an edit made in several methods is undone in one of them", %{conn: conn} do
      seed_review()
      view = open(conn, "/next/changes")
      view |> element(".place button", "Account » increment") |> render_click()
      assert has_element?(view, "[role=status]", "Undone: Account » increment.")
      assert {:revert, "Account", "increment", "instance"} in Stub.calls()
    end

    test "the undo of a single change can be put back", %{conn: conn} do
      seed_review()
      view = open(conn, "/next/changes")
      view |> element(".place button", "Account » increment") |> render_click()
      view |> element("#put-back") |> render_click()
      assert {:put_back_entries, [7]} in Stub.calls()
      assert has_element?(view, "[role=status]", "Put back: Account » increment.")
      refute has_element?(view, "#put-back")
    end

    test "a single change that was edited after its undo is left alone", %{conn: conn} do
      seed_review()
      view = open(conn, "/next/changes")
      view |> element(".place button", "Account » increment") |> render_click()
      left = %{class: "Account", selector: "increment", reason: "it was edited after the undo"}
      Stub.put_left([left])
      view |> element("#put-back") |> render_click()
      refute render(view) =~ "Put back:"
      assert render(view) =~ "it was edited after the undo"
    end

    test "all changes fold to a line each, and open again", %{conn: conn} do
      seed_review()
      view = open(conn, "/next/changes")
      fold = "button[phx-click=fold_changes]"
      view |> element(fold, "Fold all") |> render_click()
      refute has_element?(view, ".diff")
      assert has_element?(view, "h2 .name[aria-expanded=false]", "The same edit in 3 methods")
      assert has_element?(view, ".change .name", "CounterTest » testReset")

      view |> element("h2 .name", "2 changes") |> render_click()
      assert has_element?(view, ".within .diff", "reset => 0")

      view |> element(fold, "Fold all") |> render_click()
      view |> element(fold, "Open all") |> render_click()
      assert has_element?(view, ".same .diff")

      view |> element(".tests-part button") |> render_click()
      assert has_element?(view, ".tests-part", "1 change")
      refute has_element?(view, ".name", "CounterTest » testReset")

      view |> element(fold, "Fold all") |> render_click()
      refute has_element?(view, ".name", "CounterTest » testReset")
    end

    test "the changes are not sorted and sent again for something else on the page",
         %{conn: conn} do
      seed_review()
      view = open(conn, "/next/changes")
      sort = {BtAttachWeb.Live.Next.Review, :sort, 2}
      :erlang.trace_pattern(sort, true, [:local, :call_count])
      on_exit(fn -> :erlang.trace_pattern(sort, false, [:local, :call_count]) end)

      send(view.pid, {:transcript_output, "a line"})
      render(view)
      assert {:call_count, 0} = :erlang.trace_info(sort, :call_count)

      view |> element("button[phx-click=fold_changes]") |> render_click()
      assert {:call_count, n} = :erlang.trace_info(sort, :call_count)
      assert n > 0
    end

    test "a single change has no heading and nothing to fold but itself", %{conn: conn} do
      Stub.seed_change_row(row([]))
      view = open(conn, "/next/changes")
      assert has_element?(view, ".change .name", "Counter » increment")
      refute has_element?(view, ".page h2", "Counter")
      refute has_element?(view, "button[phx-click=fold_changes]")
      assert has_element?(view, ".page .mute", "1 change running, not on disk yet.")
    end

    test "an Observer reads and folds the changes, and undoes none", %{observer: conn} do
      seed_review()
      view = open(conn, "/next/changes")
      assert has_element?(view, ".same .place a", "Account » increment")
      refute has_element?(view, "button", "Undo")
      view |> element("button[phx-click=fold_changes]") |> render_click()
      refute has_element?(view, ".diff")
    end

    test "an Observer sees the branch, and cannot make one", %{observer: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      git_branch("main", "origin", "main")
      view = open(conn, "/next/changes")
      assert has_element?(view, "#branch .mono", "main")
      refute has_element?(view, "#new-branch")
      render_hook(view, "new_branch")
      render_hook(view, "make_branch", %{"name" => "x"})
      assert has_element?(view, "#branch .mono", "main")
      refute has_element?(view, ".good")
    end

    # Nothing of it is left to undo, so the workspace isn't asked, which would refuse it.
    test "an Observer writes nothing into the owner's conversation", %{observer: conn} do
      saved = %{
        seq: 1,
        className: "Counter",
        side: "instance",
        selector: "increment",
        kind: "instance",
        authorKind: "agent",
        turn: "q1",
        loggedAt: 1,
        active: false,
        flushed: true
      }

      Stub.set_turns(BtAttach.Agent.Turns.read([saved], %{}))
      view = open(conn, "/next/changes")
      Process.register(self(), BtAttach.Agent.Conversation)
      render_hook(view, "undo_turn", %{"turn" => "q1"})
      refute_received {:"$gen_call", _, _}
    end

    test "Save writes, and leaves out what deletes a file until that is confirmed",
         %{conn: conn} do
      Stub.seed_change_row(row([]))

      Stub.seed_change_row(
        row(class: "Old", selector: "(class)", kind: "remove-class", diff: nil)
      )

      Stub.put_flush_summary(%{"files" => ["src/counter.bt"], "conflicts" => []})
      view = open(conn, "/next/changes")

      view |> element("button", "Save to disk") |> render_click()
      assert has_element?(view, ".good", "1 file written")
      refute Stub.last_flush_opts()[:confirm_destructive]

      delete = element(view, ".change button", "Delete its file")
      assert render(delete) =~ "data-confirm"
      render_click(delete)
      assert Stub.last_flush_opts()[:confirm_destructive]
      assert Stub.last_flush_opts()[:class] == "Old"
    end

    test "Undo takes one change back, after a question", %{conn: conn} do
      Stub.seed_change_row(row([]))
      Stub.seed_change_row(row(side: "class"))
      view = open(conn, "/next/changes")

      undo = element(view, ~s(.change button[phx-value-key="Counter class increment"]), "Undo")
      assert render(undo) =~ "Its earlier code comes back."
      render_click(undo)

      assert has_element?(view, ".good", "Undone: Counter class » increment")
      assert {:revert, "Counter", "increment", "class"} in Stub.calls()
      refute has_element?(view, ".change", "Counter class » increment")
      assert has_element?(view, ".change", "Counter » increment")
    end

    test "undoing an added method says that it is removed", %{conn: conn} do
      Stub.seed_change_row(row(diff: "+ increment => 2\n+   \n"))
      view = open(conn, "/next/changes")

      assert view |> element(".change button", "Undo") |> render() =~
               "The method is removed from the running system."
    end

    test "the question before an undo says what becomes of the objects", %{conn: conn} do
      says = %{
        "new-class" => "its running objects are stopped",
        "remove-class" => "The objects it had do not",
        "class-def" => "Objects lose the fields that code does not have",
        "rename-class" => "Objects keep what is in them"
      }

      for {kind, _text} <- says,
          do: Stub.seed_change_row(row(class: kind, selector: "(class)", side: nil, kind: kind))

      Stub.seed_change_row(row([]))
      view = open(conn, "/next/changes")
      question = fn name -> view |> element(".change", name) |> render() end

      for {kind, text} <- says do
        assert question.(kind) =~ text
        assert question.(kind) =~ "Objects keep" == (kind == "rename-class")
      end

      assert question.("Counter") =~ "Objects keep what is in them"
    end

    test "a class that only got another comment is not called redefined", %{conn: conn} do
      class = [selector: "(class)", side: nil, kind: "class-def"]
      diff = "@@ -1,2 +1,2 @@\n-/// Counts.\n+/// Counts up.\n Actor subclass: Counter\n"
      Stub.seed_change_row(row([diff: diff] ++ class))
      change = open(conn, "/next/changes") |> element(".change", "Counter") |> render()
      assert change =~ "Comment"
      assert change =~ "Its earlier comment comes back."
      refute change =~ "redefined"

      Stub.seed_change_row(row([class: "Other", diff: diff <> "+  state: a = 1\n"] ++ class))
      assert open(conn, "/next/changes") |> has_element?(".change", "Class redefined")

      # A line of a string.
      string = "@@ -2,2 +2,2 @@\n   state: a = \"x\n-/// one\"\n+/// two\"\n"
      Stub.seed_change_row(row([class: "Third", diff: string] ++ class))
      third = open(conn, "/next/changes") |> element(".change", "Third") |> render()
      assert third =~ "redefined"
    end

    test "a class that only moved is not called renamed", %{conn: conn} do
      Stub.seed_change_row(row(selector: "(class)", side: nil, kind: "rename-class", moved: true))
      moved = open(conn, "/next/changes") |> element(".change", "Counter") |> render()

      assert moved =~ "Moved"
      assert moved =~ "Move its file"
      assert moved =~ "Its file goes back to where it was. Objects keep what is in them."
      refute moved =~ "ename it"
      refute moved =~ "old name back"
    end

    test "a class both new and redefined has an undo for each", %{conn: conn} do
      for kind <- ["new-class", "class-def"],
          do: Stub.seed_change_row(row(selector: "(class)", side: nil, kind: kind))

      Stub.seed_change_row(row(selector: "later", kind: "some-future-kind"))
      view = open(conn, "/next/changes")

      assert has_element?(view, ".change", "Class redefined")
      refute has_element?(view, ".change button", ~r/Undo.*later/)

      undo = element(view, ~s(.change button[phx-value-key="Counter instance class-def"]), "Undo")
      render_click(undo)
      assert {:revert, "Counter", "class-def", nil} in Stub.calls()
      # Only an edit of a method can be put back.
      refute has_element?(view, "#put-back")
      assert has_element?(view, ".change", "New class")
    end

    # The workspace undoes the newest change of a method, so an older one has to wait.
    test "a method renamed and then edited has the undo of its edit first", %{conn: conn} do
      Stub.seed_change_row(row(selector: "bar"))
      Stub.seed_change_row(row(selector: "bar", kind: "rename-method"))
      view = open(conn, "/next/changes")

      undo = &~s(.change button[phx-click="undo"][phx-value-key="Counter instance bar#{&1}"])
      refute has_element?(view, undo.(" rename-method"))
      render_hook(view, "undo", %{"key" => "Counter instance bar rename-method"})
      refute {:revert, "Counter", "bar", "instance"} in Stub.calls()

      view |> element(undo.("")) |> render_click()
      assert {:revert, "Counter", "bar", "instance"} in Stub.calls()
      assert view |> element(undo.(" rename-method")) |> render() =~ "gets its old name back"
    end

    test "an undo the workspace refuses says why and leaves the change", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, NoUndo)
      Stub.seed_change_row(row([]))
      view = open(conn, "/next/changes")

      view |> element(".change button", "Undo") |> render_click()
      assert has_element?(view, ".trouble", "would be lost: f")
      assert has_element?(view, ".change", "Counter » increment")
    end

    test "the agent's changes are undone in one step, and what stayed is named", %{conn: conn} do
      Stub.seed_change_row(row([]))
      view = open(conn, "/next/changes")
      refute has_element?(view, "button", "Undo the agent's changes")

      for {selector, seqs} <- [{"reset", [4, 7]}, {"value", [4, 7]}],
          do:
            Stub.seed_change_row(row(selector: selector, author_kind: "agent", agent_seqs: seqs))

      Stub.put_left([%{class: "Counter", selector: "value", reason: "it was edited after that"}])
      view = open(conn, "/next/changes")
      undo = element(view, "button", "Undo the agent's changes")
      assert render(undo) =~ "What you edited after it stays. Objects keep what is in them."
      render_click(undo)

      assert {:revert_entries, [4, 7]} in Stub.calls()
      assert has_element?(view, ".good", "The agent's changes are undone.")
      assert render(view) =~ "Counter » value: it was edited after that"
      refute has_element?(view, ".change", "Counter » reset")
      assert has_element?(view, ".change", "Counter » increment")
    end

    test "the question names the classes whose objects do not stay as they are", %{conn: conn} do
      agents = [author_kind: "agent", agent_seqs: [4], selector: "(class)", side: nil]
      Stub.seed_change_row(row([class: "Ledger", kind: "new-class"] ++ agents))
      Stub.seed_change_row(row([class: "Account", kind: "class-def"] ++ agents))
      undo = conn |> open("/next/changes") |> element("button", "Undo the agent's changes")

      assert render(undo) =~ "Running objects of Ledger are stopped."
      assert render(undo) =~ "Objects of Account lose the fields"
      refute render(undo) =~ "Objects keep"
    end

    test "a person's own class stays when only the agent's method in it goes", %{conn: conn} do
      mine = [kind: "new-class", selector: "(class)", side: nil, agent_seqs: [4]]
      Stub.seed_change_row(row([class: "Ledger"] ++ mine))
      undo = conn |> open("/next/changes") |> element("button", "Undo the agent's changes")

      assert render(undo) =~ "Objects keep what is in them"
      refute render(undo) =~ "Ledger"
    end

    test "the page says whether an accepted edit is saved at once", %{observer: conn} do
      refute conn |> open("/next/changes") |> has_element?("p", "waits here")
      Stub.seed_change_row(row([]))
      assert conn |> open("/next/changes") |> has_element?("p", "waits here until you save it")
      Stub.set_autoflush(true)
      assert conn |> open("/next/changes") |> has_element?("p", "Autoflush is on: an accepted")

      Stub.fail_lists(true)
      on_exit(fn -> Stub.fail_lists(false) end)
      view = open(conn, "/next/changes")
      assert has_element?(view, "p", "Whether autoflush is on could not be read.")
      refute has_element?(view, "p", "Autoflush is")
    end

    test "the page says why autoflush waits, while it does", %{conn: conn} do
      Stub.seed_change_row(row(author_kind: "agent"))
      refute conn |> open("/next/changes") |> has_element?("p", "Autoflush is on")

      Stub.seed_change_row(row(selector: "reset", author_kind: "agent", holds_autoflush: true))

      assert conn
             |> open("/next/changes")
             |> has_element?("p", "Autoflush is on, but writes nothing")
    end

    test "an edit of the agent's that a later try hides can be saved and undone", %{conn: conn} do
      Stub.seed_change_row(row(author_kind: "agent", holds_autoflush: true, hidden_with: [4, 5]))
      view = open(conn, "/next/changes")

      refute render(view) =~ "Everything that runs is on disk."
      assert has_element?(view, "button", "Save to disk")
      assert has_element?(view, ".change", "A later try of this method runs in its place.")
      view |> element(".change button", "Undo") |> render_click()

      assert {:revert_entries, [4, 5]} in Stub.calls()
      assert has_element?(view, ".good", "Undone: Counter » increment.")
      assert render(view) =~ "Everything that runs is on disk."
    end

    test "a hidden edit and the try that hides it are two changes", %{conn: conn} do
      Stub.seed_change_row(row(flushable: false))
      Stub.seed_change_row(row(author_kind: "agent", hidden_with: [4, 5], buried: true))
      view = open(conn, "/next/changes")

      assert has_element?(view, ~s(button[phx-value-key="Counter instance increment"]))
      assert has_element?(view, ~s(button[phx-value-key="Counter instance increment hidden"]))
    end

    test "a hidden edit keeps its own row beside the same edit elsewhere", %{conn: conn} do
      Stub.seed_change_row(row(author_kind: "agent", hidden_with: [4, 5]))
      Stub.seed_change_row(row(class: "Ledger"))
      view = open(conn, "/next/changes")

      refute render(view) =~ "The same edit in"
      assert has_element?(view, ".change", "A later try of this method runs in its place.")
    end

    test "a cut list offers no undo of the agent's changes", %{conn: conn} do
      Stub.seed_change_row(row(author_kind: "agent", agent_seqs: [4]))
      Stub.set_changes_truncated(true)
      view = open(conn, "/next/changes")
      refute has_element?(view, "button", "Undo the agent's changes")
    end

    test "saving passes on what the workspace warns about", %{conn: conn} do
      Stub.seed_change_row(row([]))
      Stub.put_flush_summary(%{"files" => ["src/a.bt"], "warnings" => ["Ledger kept its own"]})
      view = open(conn, "/next/changes")
      view |> element("button", "Save to disk") |> render_click()
      assert has_element?(view, ".good", "1 file written. Warning: Ledger kept its own")
    end

    test "confirming one change names every change it applies", %{conn: conn} do
      Stub.seed_change_row(row(kind: "rename-method", selector: "bump"))
      Stub.seed_change_row(row(kind: "rename-method", selector: "clear"))
      Stub.seed_change_row(row(kind: "rename-method", selector: "clear", side: "class"))
      Stub.seed_change_row(row(selector: "plain"))
      Stub.seed_change_row(row(kind: "rename-class", selector: "(class)"))
      view = open(conn, "/next/changes")

      confirm = fn key ->
        element(view, ~s(.change button[phx-click="save_confirmed"][phx-value-key="#{key}"]))
      end

      bump = confirm.("Counter instance bump rename-method")
      refute render(bump) =~ "clear"
      render_click(bump)

      assert %{class: "Counter", selector: "bump", confirm_destructive: true} =
               Map.new(Stub.last_flush_opts())

      # Both sides of the class are saved under one name.
      assert render(confirm.("Counter instance clear rename-method")) =~ "Counter class » clear"

      # A renamed class is saved with everything else that waits in it.
      class = confirm.("Counter instance rename-class")
      assert render(class) =~ "Counter » bump"
      assert render(class) =~ "Counter » plain"
      assert render(class) =~ "Counter » clear"
      render_click(class)
      refute Stub.last_flush_opts()[:selector]
    end

    test "files are ticked into a commit, which needs a message", %{conn: conn} do
      status = fn index ->
        {:ok,
         %{
           branch: "main",
           upstream: nil,
           ahead: 0,
           behind: 0,
           truncated: false,
           files: [
             %{path: "src/counter.bt", index: index, worktree: :modified},
             %{path: "src/other.bt", index: :unmodified, worktree: :modified}
           ]
         }}
      end

      Stub.set_git_status(status.(:unmodified))
      view = open(conn, "/next/changes")
      view |> form("#commit-form", message: "Count by two") |> render_submit()
      assert has_element?(view, ".trouble", "Tick the files")

      view |> element(~s(.file input[phx-value-path="src/counter.bt"])) |> render_click()
      assert {:git_stage, "src/counter.bt"} in Stub.calls()

      Stub.set_git_status(status.(:modified))
      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".file", "Changed again since you ticked it")

      view |> form("#commit-form", message: " ") |> render_submit()
      assert has_element?(view, ".trouble", "Say what changed")
      view |> form("#commit-form", message: "Count by two") |> render_submit()
      assert {:git_commit, "Count by two", "main"} in Stub.calls()
      assert has_element?(view, ".good", "Committed 1 file")
    end

    # Git sees a file only once it has been saved.
    defmodule SavedToGit do
      use BtAttachWeb.StubClientOverrides

      def flush(opts) do
        file = &%{path: &1, index: :unmodified, worktree: :modified}
        files = Enum.map(["src/counter.bt", "src/mixed.bt", "notes.md"], file)
        Stub.set_git_status({:ok, %{branch: "main", truncated: false, files: files}})
        Stub.flush(opts)
      end
    end

    # `shapes` is a new folder, which Git lists as one path.
    defmodule RenamedToGit do
      use BtAttachWeb.StubClientOverrides

      def flush(opts) do
        files = [
          %{path: "src/counter.bt", index: :unmodified, worktree: :deleted},
          %{path: "src/other.bt", index: :unmodified, worktree: :deleted},
          %{path: "src/shapes/", index: :untracked, worktree: :untracked}
        ]

        Stub.set_git_status({:ok, %{branch: "main", truncated: false, files: files}})
        Stub.flush(opts)
      end
    end

    test "what was saved is ticked, unless something else was in the file", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, SavedToGit)
      git_file("src/mixed.bt", :unmodified, :modified)
      files = ["/home/ada/bank/src/counter.bt", "/home/ada/bank/src/mixed.bt"]
      Stub.put_flush_summary(%{flushed: 2, files: files, conflicts: [], skipped: []})
      Stub.seed_change_row(row([]))

      view = open(conn, "/next/changes")
      view |> element("button", "Save to disk") |> render_click()
      assert has_element?(view, ".good", "Saved. 2 files written.")
      assert ticked() == ["src/counter.bt"]
    end

    # Two classes in history, or one that nothing defines: a rename goes in whole.
    test "a renamed class is ticked with the file it left", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, RenamedToGit)
      moved = ["/home/ada/bank/src/counter.bt"]
      Stub.put_flush_summary(%{flushed: 1, files: ["/home/ada/bank/src/shapes/tally.bt"]})
      Stub.seed_change_row(row(selector: "(class)", kind: "rename-class", files: moved))

      view = open(conn, "/next/changes")
      view |> element("button", "Rename it on disk") |> render_click()
      assert ticked() == ["src/counter.bt", "src/shapes/"]
    end

    test "nothing is ticked when Git's list of before is not whole", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, SavedToGit)
      Stub.set_git_status({:ok, %{branch: "main", truncated: true, files: []}})
      Stub.put_flush_summary(%{flushed: 1, files: ["/home/ada/bank/src/counter.bt"]})
      Stub.seed_change_row(row([]))

      view = open(conn, "/next/changes")
      view |> element("button", "Save to disk") |> render_click()
      assert has_element?(view, ".good", "Saved.")
      assert ticked() == []
    end

    # Git's entry for the file it left keeps what was in the next commit before.
    defmodule RenamedAgain do
      use BtAttachWeb.StubClientOverrides

      def flush(opts) do
        {:ok, %{files: before}} = Stub.git_status()
        index = Enum.find_value(before, :unmodified, & &1.index)

        files = [
          %{path: "src/counter.bt", index: index, worktree: :deleted},
          %{path: "src/tally.bt", index: :untracked, worktree: :untracked}
        ]

        Stub.set_git_status({:ok, %{branch: "main", truncated: false, files: files}})
        Stub.flush(opts)
      end

      def git_stage("src/counter.bt" = path) do
        if Application.get_env(:bt_attach, :git_locked),
          do: {:error, "index.lock is there"},
          else: Stub.git_stage(path)
      end

      def git_stage(path), do: Stub.git_stage(path)
    end

    defp rename_counter(conn) do
      Application.put_env(:bt_attach, :workspace_client, RenamedAgain)
      Stub.put_flush_summary(%{flushed: 1, files: ["/home/ada/bank/src/tally.bt"]})
      files = ["/home/ada/bank/src/counter.bt"]
      Stub.seed_change_row(row(selector: "(class)", kind: "rename-class", files: files))
      view = open(conn, "/next/changes")
      view |> element("button", "Rename it on disk") |> render_click()
      view
    end

    test "a renamed class that was ticked before is ticked again", %{conn: conn} do
      git_file("src/counter.bt", :modified, :unmodified)
      rename_counter(conn)
      assert ticked() == ["src/counter.bt", "src/tally.bt"]
    end

    test "a renamed class with other changes in its file is not ticked at all", %{conn: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      rename_counter(conn)
      assert ticked() == []
    end

    test "a file that could not be ticked is said so, and the rest is left", %{conn: conn} do
      Application.put_env(:bt_attach, :git_locked, true)
      on_exit(fn -> Application.delete_env(:bt_attach, :git_locked) end)
      view = rename_counter(conn)
      assert has_element?(view, ".page", "index.lock is there")
      assert ticked() == []
    end

    defp ticked, do: Enum.sort(for {:git_stage, path} <- Stub.calls(), do: path)

    test "a file that is alone needs no tick", %{conn: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      view = open(conn, "/next/changes")

      view |> form("#commit-form", message: " ") |> render_submit()
      refute {:git_stage, "src/counter.bt"} in Stub.calls()

      view |> form("#commit-form", message: "Count by two") |> render_submit()
      assert {:git_stage, "src/counter.bt"} in Stub.calls()
    end

    @new_branch "#new-branch"

    defp git_branch(name, remote, main, more \\ %{}) do
      branch = %{name: name, remote: remote, main: main, unpushed: 0, page: nil, command: nil}
      Stub.set_git_branch({:ok, Map.merge(branch, more)})
    end

    test "a new branch is made at the branch's name, and shown at once", %{conn: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      git_branch("trunk", "origin", "trunk")
      view = open(conn, "/next/changes")
      assert has_element?(view, "#branch .mono", "trunk")
      refute has_element?(view, "#branch-form")

      view |> element(@new_branch) |> render_click()
      assert has_element?(view, "#branch-form label", "New branch")
      assert has_element?(view, "#branch-form #branch-in")
      view |> element("#branch-form button", "Cancel") |> render_click()
      refute has_element?(view, "#branch-form")

      view |> element(@new_branch) |> render_click()
      git_branch("fix/withdraw", "origin", "trunk")
      view |> form("#branch-form", name: " fix/withdraw ") |> render_submit()
      assert {:git_new_branch, "fix/withdraw"} in Stub.calls()
      assert has_element?(view, "#branch .mono", "fix/withdraw")
      assert has_element?(view, ".good", "Made the branch fix/withdraw.")
      refute has_element?(view, "#branch-form")
      assert has_element?(view, ".file", "src/counter.bt")
    end

    test "a name that the workspace refuses stays to be put right", %{conn: conn} do
      view = open(conn, "/next/changes")
      view |> element(@new_branch) |> render_click()

      Stub.set_git_new_branch(
        {:error,
         {:beamtalk_error, :invalid_argument, :Git, :git_new_branch,
          "a branch's name can't begin with '-'", :undefined, %{}}}
      )

      # Somebody has switched the branch in a terminal: its files come with it.
      git_branch("other", "origin", "main")
      git_file("src/other.bt", :modified, :unmodified)
      view |> form("#branch-form", name: "-f") |> render_submit()
      assert has_element?(view, "#branch .trouble", "can't begin with '-'")
      assert has_element?(view, ~s(#branch-in[value="-f"]))
      assert has_element?(view, "#branch .mono", "other")
      assert has_element?(view, ".file", "src/other.bt")
    end

    test "a hook that failed after the switch is told", %{conn: conn} do
      view = open(conn, "/next/changes")
      view |> element(@new_branch) |> render_click()
      Stub.set_git_new_branch({:ok, %{name: "fix", hook: "no such tool"}})
      view |> form("#branch-form", name: "fix") |> render_submit()
      assert has_element?(view, ".good", "Made the branch fix.")
      assert has_element?(view, ".trouble", "no such tool")
    end

    # A front for this machine only: a push is for no other.
    defp only_here, do: Application.delete_env(:bt_attach, :oidc)

    @page "https://github.com/ada/bank/compare/main...fix?expand=1"

    test "after a commit the branch can be pushed, and then has a link", %{conn: conn} do
      only_here()
      git_branch("fix", "origin", "main")
      view = open(conn, "/next/changes")
      refute has_element?(view, "#push")
      refute has_element?(view, "#pull-request")

      git_branch("fix", "origin", "main", %{unpushed: 1})
      view = open(conn, "/next/changes")
      Stub.set_git_push({:ok, %{pushed: true, remote: "origin", main: "main", page: @page}})
      git_branch("fix", "origin", "main", %{page: "https://github.com/other"})
      view |> element("#push", "Push") |> render_click()
      render_async(view)

      assert {:git_push, "fix", false} in Stub.calls()
      assert has_element?(view, "#branch", "Pushed to origin.")
      refute has_element?(view, "#push")
      # What the push answered stands before what is known from the address.
      assert has_element?(
               view,
               ~s(#pull-request[href="#{@page}"][target="_blank"][rel="noopener noreferrer"]),
               "Open pull request"
             )

      git_branch("fix", "origin", "main", %{page: "https://gitlab.com/a/b/-/merge_requests/new"})
      assert has_element?(open(conn, "/next/changes"), "#pull-request", "Open merge request")
    end

    test "a push of the main branch asks first", %{conn: conn} do
      only_here()
      git_branch("main", "origin", "main", %{unpushed: 1})
      view = open(conn, "/next/changes")
      Stub.set_git_push({:ok, %{pushed: false, remote: "origin", main: "main", page: nil}})
      view |> element("#push") |> render_click()
      render_async(view)
      assert has_element?(view, "#push-asks", "is the main branch of")
      refute has_element?(view, "#push")

      view |> element("#push-asks button", "Cancel") |> render_click()
      refute has_element?(view, "#push-asks")
      view |> element("#push") |> render_click()
      render_async(view)

      refute {:git_push, "main", true} in Stub.calls()
      Stub.set_git_push({:ok, %{pushed: true, remote: "origin", main: "main", page: nil}})
      view |> element("#push-asks button", "Push to it") |> render_click()
      render_async(view)
      assert {:git_push, "main", true} in Stub.calls()
      refute has_element?(view, "#push-asks")
    end

    test "a branch switched during the push comes with its files", %{conn: conn} do
      only_here()
      git_branch("fix", "origin", "main", %{unpushed: 1})
      view = open(conn, "/next/changes")
      Stub.set_git_push({:ok, %{pushed: true, remote: "origin", main: "main", page: nil}})
      git_branch("other", "origin", "main")
      git_file("src/other.bt", :modified, :unmodified)
      view |> element("#push") |> render_click()
      render_async(view)
      assert has_element?(view, "#branch .mono", "other")
      assert has_element?(view, ".file", "src/other.bt")
      refute has_element?(view, "#branch", "Pushed to")
    end

    test "a yes counts only for the branch that was asked about", %{conn: conn} do
      only_here()
      git_branch("fix", "origin", "main", %{unpushed: 1})
      view = open(conn, "/next/changes")
      Stub.set_git_push({:ok, %{pushed: false, remote: "origin", main: nil, page: nil}})
      view |> element("#push") |> render_click()
      render_async(view)
      assert has_element?(view, "#push-asks", "doesn't say which branch is its main one")

      git_branch("main", "origin", "main", %{unpushed: 1})
      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      refute has_element?(view, "#push-asks")
      # Clicks that were on their way: no question about `main` was asked, `fix` is gone.
      render_hook(view, "push_main", %{branch: "main"})
      render_hook(view, "push_main", %{branch: "fix"})
      render_hook(view, "push_branch", %{branch: "fix"})
      render_async(view)
      assert [{:git_push, "fix", false}] = for({:git_push, _, _} = c <- Stub.calls(), do: c)
    end

    test "a refused push says why and can be tried again", %{conn: conn} do
      only_here()
      git_branch("fix", "origin", "main", %{unpushed: 1})
      view = open(conn, "/next/changes")

      Stub.set_git_push(
        {:error,
         {:beamtalk_error, :remote_ahead, :Git, :git_push,
          "fix on origin has commits that aren't here. Nothing was pushed.", :undefined, %{}}}
      )

      view |> element("#push") |> render_click()
      render_async(view)
      assert has_element?(view, "#branch .trouble", "has commits that aren't here")
      assert has_element?(view, "#push")

      # Of another branch it says nothing.
      git_branch("other", "origin", "main", %{unpushed: 1})
      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      refute has_element?(view, "#branch .trouble")
    end

    test "a refused push is forgotten once a terminal has pushed", %{conn: conn} do
      only_here()
      git_file("src/counter.bt", :unmodified, :modified)
      git_branch("fix", "origin", "main", %{unpushed: 1})
      view = open(conn, "/next/changes")

      Stub.set_git_push(
        {:error,
         {:beamtalk_error, :sign_in_needed, :Git, :git_push, "origin asks for a sign-in",
          :undefined, %{}}}
      )

      view |> element("#push") |> render_click()
      render_async(view)
      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      assert has_element?(view, "#branch .trouble", "origin asks for a sign-in")

      # Another branch with nothing to push settles nothing about this one.
      git_branch("main", "origin", "main")
      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      refute has_element?(view, "#branch .trouble")
      git_branch("fix", "origin", "main", %{unpushed: 1})
      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      assert has_element?(view, "#branch .trouble", "origin asks for a sign-in")

      git_branch("fix", "origin", "main")
      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      refute has_element?(view, "#branch .trouble")
      assert has_element?(view, "#branch", "Pushed to")
    end

    test "the question is gone once a terminal has pushed", %{conn: conn} do
      only_here()
      git_branch("main", "origin", "main", %{unpushed: 1})
      view = open(conn, "/next/changes")
      Stub.set_git_push({:ok, %{pushed: false, remote: "origin", main: "main", page: nil}})
      view |> element("#push") |> render_click()
      render_async(view)
      assert has_element?(view, "#push-asks")

      git_branch("main", "origin", "main")
      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      refute has_element?(view, "#push-asks")
      assert has_element?(view, "#branch", "Pushed to")
    end

    test "a pushed main branch has no link, also when only the push knows it", %{conn: conn} do
      only_here()
      git_file("src/counter.bt", :unmodified, :modified)
      git_branch("main", "origin", nil, %{unpushed: 1})
      view = open(conn, "/next/changes")
      assert has_element?(view, "#push")
      git_branch("main", "origin", nil, %{page: @page})
      Stub.set_git_push({:ok, %{pushed: true, remote: "origin", main: "main", page: nil}})
      view |> element("#push") |> render_click()
      render_async(view)
      assert has_element?(view, "#branch", "Pushed to")
      refute has_element?(view, "#pull-request")
    end

    test "a front that others can reach shows the line for a terminal", %{conn: conn} do
      command = "git push -u origin fix"
      git_branch("fix", "origin", "main", %{unpushed: 1, command: command})
      view = open(conn, "/next/changes")
      refute has_element?(view, "#push")
      assert has_element?(view, "#push-elsewhere .mono", command)

      render_hook(view, "push_branch", %{branch: "fix"})
      render_async(view)
      assert has_element?(view, "#branch .trouble", "can be reached by others")
      refute Enum.any?(Stub.calls(), &(elem(&1, 0) == :git_push))
    end

    test "before a commit to the remote's default branch there is a hint", %{conn: conn} do
      hint = fn ->
        has_element?(open(conn, "/next/changes"), "#branch .main-hint", "the main branch")
      end

      git_file("src/counter.bt", :unmodified, :modified)
      git_branch("trunk", "origin", "trunk")
      assert hint.()
      assert has_element?(open(conn, "/next/changes"), "#commit-form")

      # It goes by the remote, not by the name.
      git_branch("main", "origin", "trunk")
      refute hint.()
      git_branch("main", nil, nil)
      refute hint.()
      git_branch(nil, "origin", nil)
      refute hint.()
      assert has_element?(open(conn, "/next/changes"), "#branch", "No branch is checked out.")

      # With nothing to commit there is nothing to hint at.
      Stub.set_git_status({:ok, %{branch: "trunk", files: []}})
      git_branch("trunk", "origin", "trunk")
      refute hint.()
      assert has_element?(open(conn, "/next/changes"), "#branch .mono", "trunk")
    end

    test "a branch checked out in a terminal shows when one comes back", %{conn: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      git_branch("main", "origin", "main")
      view = open(conn, "/next/changes")
      reads = fn -> Enum.count(Stub.calls(), &(&1 == {:git_status})) end
      before = reads.()

      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      assert reads.() == before

      git_branch("fix", "origin", "main")
      view |> element("#branch") |> render_hook("look_at_branch")
      render_async(view)
      assert has_element?(view, "#branch .mono", "fix")
      assert reads.() == before + 1
    end

    test "nothing is committed to a branch that the page does not show", %{conn: conn} do
      git_file("src/counter.bt", :modified, :unmodified)
      git_branch("fix", "origin", "main")
      view = open(conn, "/next/changes")
      git_branch("main", "origin", "main")

      Stub.set_git_commit(
        {:error,
         {:beamtalk_error, :stale_branch, :Git, :git_commit, "the branch is main now", :undefined,
          %{}}}
      )

      view |> form("#commit-form", message: "Count by two") |> render_submit()
      assert {:git_commit, "Count by two", "fix"} in Stub.calls()
      assert has_element?(view, ".trouble", "Not committed: the branch is main now")
      assert has_element?(view, "#branch .mono", "main")
      assert has_element?(view, ~s(#commit-in[value="Count by two"]))
      refute has_element?(view, ".good", "Committed")
    end

    test "a file ticked by the commit itself goes to the branch shown before", %{conn: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      git_branch("fix", "origin", "main")
      view = open(conn, "/next/changes")
      Stub.set_git_staged(git_files("src/counter.bt", :modified, :unmodified))
      git_branch("main", "origin", "main")

      view |> form("#commit-form", message: "Count by two") |> render_submit()
      assert {:git_stage, "src/counter.bt"} in Stub.calls()
      assert {:git_commit, "Count by two", "fix"} in Stub.calls()
    end

    defp git_file(path, index, worktree),
      do: Stub.set_git_status(git_files(path, index, worktree))

    defp git_files(path, index, worktree) do
      file = %{path: path, index: index, worktree: worktree}
      {:ok, %{branch: "main", truncated: false, files: [file]}}
    end

    test "a file shows what changed in it, in the commit and since", %{conn: conn} do
      git_file("src/counter.bt", :modified, :modified)
      hunk = "@@ -1 +1 @@\n"
      Stub.set_git_diff({:ok, %{staged: hunk <> "+one\n", worktree: hunk <> "+  two\n"}})
      view = open(conn, "/next/changes")

      view |> element("button", "What changed in src/counter.bt") |> render_click()
      assert has_element?(view, ".shown", "In the next commit")
      assert has_element?(view, ".shown .add", "one")
      assert view |> element(".shown .add", "two") |> render() =~ "--i:2"
      refute has_element?(view, ".shown", "Further down")

      # Once it is committed there is nothing left to show.
      Stub.set_git_status({:ok, %{branch: "main", files: []}})
      view |> element(".tab", "Changes") |> render_click()
      refute has_element?(view, ".shown")
    end

    defp git_change(text, version) do
      diff = %{
        staged: "",
        worktree: "@@ -1 +1 @@\n+#{text}\n",
        truncated: false,
        version: version
      }

      Stub.set_git_diff({:ok, diff})
    end

    test "discarding a file shows what is lost first, and loads it again", %{conn: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      git_change("one", "v1")
      view = open(conn, "/next/changes")
      ask = fn -> view |> element("button", "Discard… what changed in") |> render_click() end

      view |> element("button", "What changed in src/counter.bt") |> render_click()
      assert has_element?(view, ".shown .add", "one")
      ask.()
      refute has_element?(view, ".shown")
      assert has_element?(view, ".ask", "since the last commit")
      assert has_element?(view, ".ask .add", "one")
      view |> element(".ask button", "Keep it") |> render_click()
      refute has_element?(view, ".ask")

      # Nothing is discarded without the question.
      render_click(view, "discard_file")
      refute Enum.any?(Stub.calls(), &match?({:git_revert_file, _, _}, &1))

      ask.()
      view |> element(".ask button", "Throw it away") |> render_click()
      assert {:git_revert_file, "src/counter.bt", "v1"} in Stub.calls()
      assert {:reload_file, "src/counter.bt"} in Stub.calls()
      assert has_element?(view, ".good", "is thrown away")

      Stub.set_reload_file({:ok, ["Counter"], ["Unused variable x in src/counter.bt at line 3"]})
      ask.()
      view |> element(".ask button", "Throw it away") |> render_click()

      assert view |> element(".good.lines", "is thrown away") |> render() =~
               "\nWarning: Unused variable x in src/counter.bt at line 3"

      Stub.set_reload_file({:error, :no})
      ask.()
      view |> element(".ask button", "Throw it away") |> render_click()
      assert has_element?(view, ".trouble", "It could not be loaded again")
    end

    test "a file that changed after the question is asked about again", %{conn: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      git_change("one", "v1")
      view = open(conn, "/next/changes")
      view |> element("button", "Discard… what changed in") |> render_click()

      git_change("two", "v2")
      view |> element(".ask button", "Throw it away") |> render_click()
      assert has_element?(view, ".ask .amber", "The file changed after you were asked")
      assert has_element?(view, ".ask .add", "two")
      refute {:reload_file, "src/counter.bt"} in Stub.calls()

      view |> element(".ask button", "Throw it away") |> render_click()
      assert {:git_revert_file, "src/counter.bt", "v2"} in Stub.calls()
      assert has_element?(view, ".good", "is thrown away")
    end

    test "what cannot be shown whole is not discarded", %{conn: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      view = open(conn, "/next/changes")

      mode = "old mode 100644\nnew mode 100755\n--- a/x\n+++ b/x\n@@ -1 +1 @@\n+one\n"

      for {text, version} <- [
            {"@@ -1 +1 @@\n+one\n", nil},
            {"Binary files differ\n", "v1"},
            {mode, "v1"}
          ] do
        Stub.set_git_diff({:ok, %{staged: "", worktree: text, version: version}})
        view |> element("button", "Discard… what changed in") |> render_click()
        assert has_element?(view, ".trouble", "Discard it with Git")
        refute has_element?(view, ".ask")
      end
    end

    test "a file with changes that are not on disk is not discarded", %{conn: conn} do
      git_file("src/gone.bt", :unmodified, :modified)
      # The class is removed, so only the change knows its file.
      removed = [class: "Gone", selector: "(class)", kind: "remove-class", diff: nil]
      Stub.seed_change_row(row(removed ++ [files: ["/work/bank/src/gone.bt"]]))
      view = open(conn, "/next/changes")
      view |> element("button", "Discard") |> render_click()

      assert has_element?(view, ".trouble", "Save or undo them first")
      refute has_element?(view, ".ask")
    end

    test "a file that a rename of another class rewrote is not discarded", %{conn: conn} do
      git_file("src/bank.bt", :unmodified, :modified)
      renamed = [class: "Tally", selector: "(class)", kind: "rename-class", diff: nil]
      files = ["/work/bank/src/tally.bt", "/work/bank/src/bank.bt"]
      Stub.seed_change_row(row(renamed ++ [files: files]))
      view = open(conn, "/next/changes")
      view |> element("button", "Discard… what changed in") |> render_click()

      assert has_element?(view, ".trouble", "Save or undo them first")
      refute has_element?(view, ".ask")
    end

    test "a new file has nothing to compare and cannot be discarded", %{conn: conn} do
      git_file("notes.md", :unmodified, :untracked)
      view = open(conn, "/next/changes")
      refute has_element?(view, "button", "Discard")
      view |> element("button", "What changed in notes.md") |> render_click()
      assert has_element?(view, ".shown", "Nothing to compare")
    end

    test "the commits before are shown when asked for", %{conn: conn} do
      Stub.set_git_log({:ok, [%{short_sha: "abc1234", subject: "Count by two", author: "Ada"}]})
      view = open(conn, "/next/changes")
      refute render(view) =~ "abc1234"
      view |> element("button", "Commits before this") |> render_click()
      assert has_element?(view, ".slot", "Count by two")
    end

    test "outside a repository there is no commit, and it says why", %{conn: conn} do
      Stub.set_git_status({:error, :not_a_repo})
      view = open(conn, "/next/changes")
      refute has_element?(view, "#commit-form")
      assert has_element?(view, ".block", "No commit from here")

      # As the workspace answers (`beamtalk_git:not_a_repo_error/1`).
      reason =
        {:beamtalk_error, :file_not_found, :Git, :git_status, "not a git repository", "git init",
         %{}}

      Stub.set_git_status({:error, reason})
      view = open(conn, "/next/changes")
      assert has_element?(view, ".block", "This project isn't a Git repository")
      refute render(view) =~ "git init"
    end
  end

  describe "Tests" do
    @all "#run-tests"
    @one "#run-class"

    setup do
      row = %{
        "source_origin" => "project",
        "source_file" => "test/a.bt",
        "superclass" => "TestCase",
        "code_md5" => "md5"
      }

      Stub.set_browse_classes([
        Map.merge(row, %{
          "name" => "Counter",
          "superclass" => "Object",
          "source_file" => "src/counter.bt"
        }),
        Map.merge(row, %{"name" => "SharedTest", "is_test" => false}),
        Map.merge(row, %{"name" => "StubDemoTest", "is_test" => true}),
        Map.merge(row, %{"name" => "LowerTest", "superclass" => "SharedTest", "is_test" => true})
      ])
    end

    defp results(tests) do
      tests =
        for {class, name, status} <- tests,
            do: %{"class" => class, "name" => name, "status" => status, "detail" => "boom"}

      Stub.set_run_tests({:ok, %{"total" => length(tests), "tests" => tests}})
    end

    defp click_run(view, button) do
      view |> element(button) |> render_click()
      render_async(view)
    end

    defp page_text(view), do: view |> element(".page") |> render()

    # What the list on the left says of a class.
    defp listed?(view, class, note, tone \\ nil) do
      has_element?(
        view,
        ".list a[href='/next/tests/#{class}'] .note#{tone && "." <> tone}",
        ~r/\A\s*#{note}\s*\z/
      )
    end

    defp list_order(view) do
      view
      |> render()
      |> Floki.parse_document!()
      |> Floki.find(".list .item .cut")
      |> Enum.map(&Floki.text/1)
    end

    # The workspace has loaded a class, and the page has read what there is now.
    defp heard(view, event, kind \\ :ClassLoaded) do
      send(view.pid, {:beamtalk_announcement, make_ref(), kind, nil, event})
      send(view.pid, :next_code)
      render_async(view)
    end

    # The class has other code now. A load announces it twice.
    defp edited(view, class) do
      other_code(class)
      loaded(view, class)
      heard(view, %{className: String.to_atom(class)})
    end

    defp other_code(class) do
      Stub.set_browse_classes(
        for row <- elem(Stub.browse_classes(), 1),
            do: if(row["name"] == class, do: Map.put(row, "code_md5", unique()), else: row)
      )
    end

    defp loaded(view, class),
      do:
        send(
          view.pid,
          {:beamtalk_announcement, make_ref(), :ClassLoaded, nil,
           %{className: String.to_atom(class)}}
        )

    defp unique, do: "md5-#{System.unique_integer()}"

    test "the tab and Changes both lead to them", %{conn: conn} do
      view = open(conn, "/next")
      view |> element(".tab", "Tests") |> render_click()
      assert_patch(view, "/next/tests")
      assert has_element?(view, ".tab.on[aria-current=page]", "Tests")
      refute has_element?(view, ".empty")
      assert listed?(view, "StubDemoTest", "not run")
      # What cannot be run is not offered.
      refute has_element?(view, ".list .item", "SharedTest")
      refute has_element?(view, ".list .item", "Counter")

      view |> element(".tab", "Changes") |> render_click()
      view |> element(".title a", "Tests") |> render_click()
      assert_patch(view, "/next/tests")
    end

    test "all of them run, and a failure links to its method", %{conn: conn} do
      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert {:run_tests, nil} in Stub.calls()
      assert has_element?(view, ".title .bad", "1 of 2 tests failed.")
      assert has_element?(view, ".failed a[href='/next/code/StubDemoTest/instance/testTwo']")
      assert has_element?(view, ".failed p", "boom")
      assert has_element?(view, ".test .bad", "1 failed, 1 passed")
      assert listed?(view, "StubDemoTest", "1 failed", "bad")
      # It ran, and there was nothing in it.
      assert listed?(view, "LowerTest", "no tests")

      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".title .bad", "1 of 2 tests failed.")
    end

    test "one class runs from its own page, with its result there", %{conn: conn} do
      view = open(conn, "/next/code/StubDemoTest")
      click_run(view, @one)
      assert {:run_tests, "StubDemoTest"} in Stub.calls()
      assert has_element?(view, ".title .bad", "1 of 2 tests failed.")
      view |> element(".failed a", "testTwo") |> render_click()
      assert_patch(view, "/next/code/StubDemoTest/instance/testTwo")
      # The message stays beside the code it is about.
      assert has_element?(view, ".failed", "boom")

      view |> element(".list a", "Counter") |> render_click()
      refute has_element?(view, @one)
      refute has_element?(view, ".failed")
    end

    test "running one class again keeps what is known of the others", %{conn: conn} do
      results([{"StubDemoTest", "testA", "pass"}, {"LowerTest", "testB", "fail"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert has_element?(view, ".title .bad", "1 of 2 tests failed.")

      results([{"LowerTest", "testB", "pass"}, {"LowerTest", "testC", "skip"}])
      click_run(view, "#run-LowerTest")
      assert has_element?(view, ".title .good", "2 tests passed. 1 skipped.")
      refute has_element?(view, ".failed")
    end

    test "the tab has the number of failed tests, on every page, and none without", %{conn: conn} do
      results([{"StubDemoTest", "testA", "pass"}, {"LowerTest", "testB", "pass"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      refute has_element?(view, ".tab .count.failing")

      results([{"StubDemoTest", "testA", "fail"}, {"LowerTest", "testB", "fail"}])
      click_run(view, @all)

      for path <- ["/next/tests", "/next/changes", "/next/objects", "/next/code/Counter"] do
        render_patch(view, path)
        assert has_element?(view, ".tab .count.failing[title='2 tests failed.']", ~r/\A2 failed/)
      end
    end

    test "failed classes come first in the list, whatever folder they are in", %{conn: conn} do
      row = %{"superclass" => "TestCase", "is_test" => true, "source_origin" => "project"}

      Stub.set_browse_classes(
        for {name, file} <- [
              {"AbcTest", "test/abc_test.bt"},
              {"CartTest", "test/shop/cart_test.bt"},
              {"TaxTest", "test/shop/tax_test.bt"}
            ],
            do: Map.merge(row, %{"name" => name, "source_file" => file})
      )

      view = open(conn, "/next/tests")
      assert list_order(view) == ["AbcTest", "CartTest", "TaxTest"]

      results([
        {"AbcTest", "testA", "pass"},
        {"CartTest", "testA", "skip"},
        {"TaxTest", "testA", "fail"}
      ])

      click_run(view, @all)
      assert has_element?(view, ".list .head", "Failed")
      assert list_order(view) == ["TaxTest", "AbcTest", "CartTest"]
      assert listed?(view, "AbcTest", "passed", "good")
      assert listed?(view, "CartTest", "skipped")

      view |> element(".list .fold", "shop") |> render_click()
      assert list_order(view) == ["TaxTest", "AbcTest"]

      view |> form("#test-filter", q: "test") |> render_change()
      assert list_order(view) == ["TaxTest", "AbcTest", "CartTest"]
      view |> form("#test-filter", q: "cart") |> render_change()
      assert list_order(view) == ["CartTest"]
    end

    test "a class of the list has a page with its results, and runs from there", %{conn: conn} do
      results([
        {"StubDemoTest", "testA", "pass"},
        {"StubDemoTest", "testB", "fail"},
        {"StubDemoTest", "testC", "skip"},
        {"LowerTest", "testD", "fail"}
      ])

      view = open(conn, "/next/tests")
      view |> element(".list .item", "StubDemoTest") |> render_click()
      assert_patch(view, "/next/tests/StubDemoTest")
      assert has_element?(view, ".list .item.on", "StubDemoTest")
      assert has_element?(view, ".title a[href='/next/code/StubDemoTest']")
      assert page_text(view) =~ "Not run on this page yet."

      view |> element(".tab", "Tests") |> render_click()
      click_run(view, @all)
      view |> element(".list .item", "StubDemoTest") |> render_click()
      assert has_element?(view, ".title .bad", "1 of 3 tests failed. 1 skipped.")
      assert has_element?(view, ".failed a[href='/next/code/StubDemoTest/instance/testB']")
      assert has_element?(view, ".sec a[href='/next/code/StubDemoTest/instance/testA']", "testA")
      assert has_element?(view, ".sec a", "testC")
      refute page_text(view) =~ "testD"

      results([{"StubDemoTest", "testA", "pass"}])
      click_run(view, @one)
      assert {:run_tests, "StubDemoTest"} in Stub.calls()
      assert has_element?(view, ".title .good", "1 test passed.")
      assert has_element?(open(conn, "/next/tests/Nope"), ".page", "There is no test class")
    end

    # Each class answers with its own tests, as a workspace does.
    defp results_by_class(tests) do
      Stub.set_run_tests(fn class ->
        {:ok,
         %{
           "tests" =>
             for({of, name, status} <- tests, class in [nil, of]) do
               %{"class" => of, "name" => name, "status" => status, "detail" => "boom"}
             end
         }}
      end)
    end

    defp runs, do: for({:run_tests, class} <- Stub.calls(), do: class)

    defp more_tests(name) do
      row = %{"superclass" => "TestCase", "is_test" => true, "source_origin" => "project"}
      row = Map.merge(row, %{"name" => name, "source_file" => "test/third.bt"})
      Stub.set_browse_classes([row | Stub.browse_classes() |> elem(1)])
    end

    test "Run the failed ones runs only those classes", %{conn: conn} do
      more_tests("ThirdTest")

      results_by_class([
        {"LowerTest", "testA", "fail"},
        {"StubDemoTest", "testB", "pass"},
        {"ThirdTest", "testC", "fail"}
      ])

      view = open(conn, "/next/tests")
      refute has_element?(view, "#run-failed")
      click_run(view, @all)
      assert runs() == [nil]
      assert has_element?(view, "#run-failed[aria-label*='2 classes']", "Run the failed ones")

      results_by_class([{"LowerTest", "testA", "pass"}, {"ThirdTest", "testC", "fail"}])
      click_run(view, "#run-failed")
      assert Enum.sort(runs()) == [nil, ["LowerTest", "ThirdTest"]]
      # The class that was not run again keeps its result.
      assert has_element?(view, ".title .bad", "1 of 3 tests failed.")
      assert listed?(view, "LowerTest", "passed", "good")
      assert listed?(view, "StubDemoTest", "passed", "good")
    end

    test "a run of several classes that ends early keeps what had ended", %{conn: conn} do
      results_by_class([{"LowerTest", "testA", "fail"}, {"StubDemoTest", "testB", "fail"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      Stub.set_run_tests(fn _class -> {:error, :cancelled} end)
      click_run(view, "#run-failed")
      assert length(runs()) == 2
      assert has_element?(view, ".trouble")
      # What was there is still true.
      assert has_element?(view, ".tab .count.failing", "2")

      # One class has run, and one test of the other.
      tests =
        for {class, name} <- [{"LowerTest", "testA"}, {"StubDemoTest", "testZ"}],
            do: %{"class" => class, "name" => name, "status" => "pass"}

      Stub.set_run_tests(
        {:ok, %{"state" => "stopped", "classes_ended" => ["LowerTest"], "tests" => tests}}
      )

      click_run(view, "#run-failed")
      assert has_element?(view, ".trouble", "stopped")
      assert listed?(view, "LowerTest", "passed", "good")
      assert listed?(view, "StubDemoTest", "1 failed", "bad")
    end

    test "`:test` in the Workspace shows in the tab too", %{conn: conn} do
      more_tests("CounterTest")

      results_by_class([{"CounterTest", "testA", "fail"}, {"StubDemoTest", "testB", "pass"}])
      view = open(conn, "/next/tests")
      click_run(view, "button[phx-click=load_tests]")
      assert has_element?(view, ".title", "test classes loaded.")
      run_code(view, ":test")
      for _ <- 1..3, do: render_async(view)
      assert has_element?(view, ".tab .count.failing", "1")
      assert has_element?(view, ".title .bad", "1 of 2 tests failed.")
      assert listed?(view, "CounterTest", "1 failed", "bad")

      results_by_class([{"CounterTest", "testA", "pass"}])
      run_code(view, ":t  CounterTest ")
      for _ <- 1..3, do: render_async(view)
      refute has_element?(view, ".tab .count.failing")
      assert listed?(view, "StubDemoTest", "passed", "good")
    end

    test "Run the failed ones asks first where the application runs", %{conn: conn} do
      results_by_class([{"LowerTest", "testA", "fail"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      app_runs()
      click_run(view, "#run-failed")
      assert has_element?(view, "#ask-tests", "ShopSup is running here.")
      assert view |> element("#ask-tests") |> render() =~ "#run-failed"
      assert runs() == [nil]
      click_run(view, "#ask-tests button[phx-click=run_tests_asked]")
      assert Enum.sort(runs()) == [nil, "LowerTest"]
      assert programs() == ["running", "running"]
    end

    test "a class that was removed since its run is neither counted nor run", %{conn: conn} do
      results_by_class([{"LowerTest", "testA", "fail"}, {"StubDemoTest", "testB", "fail"}])
      view = open(conn, "/next/tests/LowerTest")
      render_patch(view, "/next/tests")
      click_run(view, @all)
      assert has_element?(view, ".tab .count.failing", "2")

      rows = Stub.browse_classes() |> elem(1)
      Stub.set_browse_classes(Enum.reject(rows, &(&1["name"] == "LowerTest")))
      heard(view, %{className: :LowerTest}, :ClassRemoved)
      assert has_element?(view, ".tab .count.failing", "1")
      refute has_element?(view, ".list .item", "LowerTest")
      refute has_element?(view, ".failed-class", "LowerTest")

      click_run(view, "#run-failed")
      assert Enum.sort(runs()) == [nil, "StubDemoTest"]
      render_patch(view, "/next/tests/LowerTest")
      assert has_element?(view, ".page", "There is no test class of this name.")
    end

    test "after an edit what ran before it is marked, until it runs again", %{conn: conn} do
      results_by_class([{"LowerTest", "testA", "pass"}, {"StubDemoTest", "testB", "fail"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      refute page_text(view) =~ "last edit"
      # Loaded again with the same code, as each load of tests does.
      loaded(view, "Counter")
      heard(view, %{className: :Counter})
      refute page_text(view) =~ "last edit"
      edited(view, "Counter")

      assert has_element?(
               view,
               ".title .bad",
               "1 of 2 tests failed. That was before the last edit."
             )

      assert has_element?(view, ".count.failing.old[title*='before the last edit']", "1")
      assert listed?(view, "LowerTest", "passed, old")
      refute listed?(view, "LowerTest", "passed, old", "good")
      assert listed?(view, "StubDemoTest", "1 failed, old")
      # The word is for screen readers, as the colour is gone.
      assert has_element?(view, ".list .note .sr", ", old")

      # It says so wherever the result is.
      render_patch(view, "/next/code/LowerTest")
      assert has_element?(view, ".title .mute", "1 test passed. That was before the last edit.")
      click_run(view, @one)
      assert has_element?(view, ".title .good", ~r/1 test passed\.\s*\z/)

      render_patch(view, "/next/tests")
      assert listed?(view, "LowerTest", "passed", "good")
      assert has_element?(view, ".title .bad", "1 class ran before the last edit.")
    end

    test "an Erlang module that was replaced is an edit, a new one and a save are none",
         %{conn: conn} do
      results_by_class([{"LowerTest", "testA", "pass"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      heard(view, %{}, :ChangeLogChanged)
      heard(view, %{module: :shop, replaced: false}, :NativeModuleLoaded)
      assert listed?(view, "LowerTest", "passed", "good")
      heard(view, %{module: :shop, replaced: true}, :NativeModuleLoaded)
      assert listed?(view, "LowerTest", "passed, old")
    end

    test "an edit while the tests run marks what they give", %{conn: conn} do
      test = self()

      Stub.set_run_tests(fn _class ->
        send(test, {:running, self()})
        receive do: (:go_on -> :ok)
        tests = [%{"class" => "LowerTest", "name" => "testA", "status" => "pass"}]
        {:ok, %{"tests" => tests}}
      end)

      view = open(conn, "/next/tests")

      for {class, note} <- [
            # A test makes it and removes it again, or leaves it there without a file.
            {:MadeByTest, "passed"},
            {:Scratch, "passed"},
            {:Counter, "passed, old"}
          ] do
        view |> element(@all) |> render_click()
        assert_receive {:running, run}
        assert listed?(view, "StubDemoTest", "running")
        rows = Stub.browse_classes() |> elem(1)

        if class == :Scratch,
          do:
            Stub.set_browse_classes([%{"name" => "Scratch", "source_origin" => "project"} | rows])

        if class == :Counter, do: other_code("Counter")
        loaded(view, to_string(class))
        send(view.pid, :next_code)
        render(view)
        send(run, :go_on)
        render_async(view)
        assert listed?(view, "LowerTest", note)
      end
    end

    test "loading test classes for the first time is no edit, the next load can be one", %{
      conn: conn
    } do
      names = ["UnloadedTest", "OtherTest"]
      results_by_class([{"LowerTest", "testA", "pass"}])

      Stub.put_test_files(
        for name <- names, do: Stub.test_file_class(name, [{"testA", "testA => 1", [], []}])
      )

      view = open(conn, "/next/tests/LowerTest")
      click_run(view, @one)
      render_patch(view, "/next/tests")
      assert listed?(view, "UnloadedTest", "not loaded")

      # The classes are read once before the page hears of any, and once between the two news.
      now_loaded(names)
      for _ <- 1..2, do: heard(view, %{}, :ChangeLogChanged)
      for name <- names ++ names, do: heard(view, %{className: String.to_atom(name)})
      assert listed?(view, "UnloadedTest", "not run")
      assert listed?(view, "LowerTest", "passed", "good")

      for name <- names do
        edited(view, name)
        assert listed?(view, "LowerTest", "passed, old")
        render_patch(view, "/next/tests/LowerTest")
        click_run(view, @one)
        render_patch(view, "/next/tests")
        assert listed?(view, "LowerTest", "passed", "good")
      end
    end

    test "a class whose code cannot be told apart is edited when it is loaded", %{conn: conn} do
      results_by_class([{"LowerTest", "testA", "pass"}])

      # Without a module, and in an older workspace.
      for change <- [&Map.put(&1, "code_md5", :null), &Map.delete(&1, "code_md5")] do
        Stub.set_browse_classes(Enum.map(elem(Stub.browse_classes(), 1), change))
        view = open(conn, "/next/tests")
        click_run(view, @all)
        heard(view, %{}, :ChangeLogChanged)
        assert listed?(view, "LowerTest", "passed", "good")
        heard(view, %{className: :Counter})
        assert listed?(view, "LowerTest", "passed, old")
      end
    end

    test "a class that a test of `:test` makes is no edit", %{conn: conn} do
      test = self()

      Stub.set_run_tests(fn _class ->
        send(test, {:running, self()})
        receive do: (:go_on -> :ok)
        tests = [%{"class" => "LowerTest", "name" => "testA", "status" => "pass"}]
        {:ok, %{"tests" => tests}}
      end)

      view = open(conn, "/next/tests")
      view |> form("#print-form", code: ":test") |> render_submit()
      run = wait_for_run(view)
      rows = elem(Stub.browse_classes(), 1)
      Stub.set_browse_classes([%{"name" => "Scratch", "source_origin" => "project"} | rows])
      loaded(view, "Scratch")
      send(view.pid, :next_code)
      render(view)
      send(run, :go_on)
      for _ <- 1..3, do: render_async(view)
      assert listed?(view, "LowerTest", "passed", "good")
    end

    defp wait_for_run(view) do
      assert_receive {:running, run}, 2_000
      render(view)
      run
    end

    test "an edit is not missed when the classes cannot be read at first", %{conn: conn} do
      results_by_class([{"LowerTest", "testA", "pass"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      rows = elem(Stub.browse_classes(), 1)
      Stub.fail_browse_classes()
      heard(view, %{className: :Counter})
      assert listed?(view, "LowerTest", "passed", "good")
      Stub.set_browse_classes(rows)
      edited(view, "Counter")
      assert listed?(view, "LowerTest", "passed, old")
    end

    test "the lines of code of a failure don't wrap, what it says does", %{conn: conn} do
      detail = "Expected 5, got 4\n  at A>>testB (a.bt:12)\n     11 | \n   > 12 |   testB => 1"

      Stub.set_run_tests(fn _class ->
        test = %{"class" => "LowerTest", "name" => "testB", "status" => "fail"}
        {:ok, %{"tests" => [Map.put(test, "detail", detail)]}}
      end)

      view = open(conn, "/next/tests")
      click_run(view, @all)

      assert view |> element(".failed p") |> render() =~
               ">Expected 5, got 4\n  at A&gt;&gt;testB (a.bt:12)<"

      assert view |> element(".failed pre") |> render() =~
               ">     11 | \n   &gt; 12 |   testB =&gt; 1<"
    end

    test "what was not run is not said to have passed", %{conn: conn} do
      results([{"StubDemoTest", "testA", "pass"}])
      view = open(conn, "/next/tests/StubDemoTest")
      click_run(view, @one)
      render_patch(view, "/next/tests")
      assert has_element?(view, ".title .good", "1 test passed. 1 class not run.")
    end

    test "a test that a class inherits links to the class that has it", %{conn: conn} do
      Stub.set_implementors("testB", [%{"class" => "SharedTest", "method" => "testB"}])
      results([{"LowerTest", "testB", "fail"}])
      view = open(conn, "/next/code/LowerTest")
      click_run(view, @one)
      assert has_element?(view, ".failed a[href='/next/code/SharedTest/instance/testB']")
    end

    test "a failure that belongs to no class is no link", %{conn: conn} do
      results([{"", "setUpOnce", "fail"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert has_element?(view, ".failed", "setUpOnce")
      refute has_element?(view, ".failed a")
    end

    defp load_from_disk(view) do
      view |> element("button", "Load from disk") |> render_click()
      load_goes_on(view)
    end

    # The page asks for the load twice a second.
    defp load_goes_on(view) do
      send(view.pid, {:ask, :test_load})
      for _ <- 1..3, do: render_async(view)
    end

    defp app_runs(over \\ %{}) do
      Stub.put_tree([
        Map.merge(
          %{
            "class" => "ShopSup",
            "kind" => "beamtalkSupervisor",
            "isSupervisor" => true,
            "pid" => "<0.9.0>",
            "parentPid" => nil
          },
          over
        )
      ])
    end

    defp ran?, do: Enum.any?(Stub.calls(), &match?({:run_tests, _}, &1))

    test "where the application runs, a question comes before the tests", %{conn: conn} do
      app_runs()
      results([{"StubDemoTest", "testOne", "pass"}])

      for {path, button} <- [
            {"/next/tests", @all},
            {"/next/changes", @all},
            {"/next/code/StubDemoTest", @one}
          ] do
        view = open(conn, path)
        click_run(view, button)
        assert has_element?(view, "#ask-tests", "ShopSup is running here.")
        refute ran?()

        view |> element("#ask-tests button", "Don't run") |> render_click()
        refute has_element?(view, "#ask-tests")
        refute ran?()
      end

      view = open(conn, "/next/code/StubDemoTest")
      click_run(view, @one)
      click_run(view, "#ask-tests button[phx-click=run_tests_asked]")
      assert ran?()
      assert has_element?(view, ".title .good", "1 test passed.")
      refute has_element?(view, "#ask-tests")
    end

    defp programs, do: Enum.reverse(for {:test_program, program} <- Stub.calls(), do: program)

    test "where the project's application runs, the tests run apart, unless told otherwise",
         %{conn: conn} do
      app_runs()
      Stub.set_application(%{state: "running"})
      results([{"StubDemoTest", "testOne", "pass"}])
      view = open(conn, "/next/code/StubDemoTest")
      assert has_element?(view, ".title", "Runs in a program of its own")
      click_run(view, @one)
      refute has_element?(view, "#ask-tests")
      assert programs() == ["own"]
      render_patch(view, "/next/tests/StubDemoTest")
      assert page_text(view) =~ "Ran in a program of its own."

      render_patch(view, "/next/tests")
      assert page_text(view) =~ "Tests run in a program of their own, with your unsaved changes."
      assert page_text(view) =~ "Last run: 0.1 s, in a program of its own."

      view |> element("button", "Run them in the running program") |> render_click()
      assert page_text(view) =~ "Tests run in the running program."
      click_run(view, @all)
      assert has_element?(view, "#ask-tests", "ShopSup is running here.")
      assert programs() == ["own"]
      click_run(view, "#ask-tests button[phx-click=run_tests_asked]")
      assert programs() == ["own", "running"]
      assert page_text(view) =~ "Last run: 0.1 s, in the running program."

      # An application of Erlang alone has no supervisor of the project.
      Stub.put_tree([])
      click_run(view, @all)
      assert has_element?(view, "#ask-tests", "The application is running here.")
      click_run(view, "#ask-tests button[phx-click=run_tests_apart]")
      assert programs() == ["own", "running", "own"]
      view |> element("button", "Run them in a program of their own") |> render_click()
      click_run(view, @all)
      assert List.last(programs()) == "own"
    end

    # A run that goes on until the stub has another one of this number.
    defp going(over) do
      Stub.test_run_row(Map.merge(%{"state" => "running", "planned" => 3}, over))
    end

    defp until(view, check, tries \\ 100) do
      cond do
        check.(view) ->
          :ok

        tries > 0 ->
          Process.sleep(10)
          until(view, check, tries - 1)

        true ->
          flunk("not on the page: " <> page_text(view))
      end
    end

    @two_tests [
      %{"class" => "LowerTest", "name" => "testA", "status" => "fail", "detail" => "boom"},
      %{"class" => "StubDemoTest", "name" => "testB", "status" => "pass"}
    ]

    test "a class has its result while the others still run", %{conn: conn} do
      run = going(%{"classes_ended" => ["LowerTest"], "tests" => @two_tests, "total" => 2})
      Stub.put_test_runs([run])
      Stub.set_run_tests({:ok, run})
      view = open(conn, "/next/tests")
      until(view, &listed?(&1, "LowerTest", "1 failed", "bad"))
      assert has_element?(view, ".title", "Running… 2 of 3 tests")
      assert has_element?(view, ".failed", "boom")
      assert listed?(view, "StubDemoTest", "running")
      render_patch(view, "/next/tests/LowerTest")
      assert has_element?(view, ".title .bad", "1 of 1 test failed.")

      Stub.put_test_runs([%{run | "state" => "finished", "total" => 2}])
      render_patch(view, "/next/tests")
      until(view, &listed?(&1, "StubDemoTest", "passed", "good"))
      assert has_element?(view, ".title .bad", "1 of 2 tests failed.")
    end

    test "a run of the agent shows with its progress, also to an Observer, and can be stopped",
         %{conn: conn, observer: observer} do
      ended = Stub.test_run_row(%{"run" => "agent-0", "number" => 1, "tests" => @two_tests})
      Stub.put_test_runs([ended])
      view = open(conn, "/next/tests")
      watching = open(observer, "/next/tests")
      for page <- [view, watching], do: render_async(page)
      # What ended before the page was open is not shown.
      assert listed?(view, "LowerTest", "not run")

      run = going(%{"run" => "agent-1", "number" => 2, "program" => "own"})
      part = %{run | "number" => 3, "run" => "agent-2", "of" => ["LowerTest>>testA"]}
      Stub.put_test_runs([part, run, ended])
      for page <- [view, watching], do: send(page.pid, {:beamtalk_test_run_started, 2})
      for page <- [view, watching], do: until(page, &(page_text(&1) =~ "Running… 0 of 3 tests"))
      refute has_element?(watching, @all)

      view |> element(@all <> "[aria-label='Stop the tests']") |> render_click()
      assert has_element?(view, ".trouble", "stopped")
      until(view, fn _ -> {:cancel_tests, "agent-1"} in Stub.calls() end)

      over = %{run | "state" => "finished", "tests" => @two_tests, "total" => 2}
      Stub.put_test_runs([part, over, ended])
      until(watching, &listed?(&1, "LowerTest", "1 failed", "bad"))
      assert page_text(watching) =~ "Last run: 0.1 s, in a program of its own."
      refute Enum.any?(Stub.calls(), &match?({:run_tests, _}, &1))
    end

    test "runs of others that ended meanwhile show one after the other", %{conn: conn} do
      view = open(conn, "/next/tests")
      render_async(view)

      runs =
        for {n, class} <- [{2, "StubDemoTest"}, {1, "LowerTest"}] do
          tests = Enum.filter(@two_tests, &(&1["class"] == class))
          Stub.test_run_row(%{"run" => "a#{n}", "number" => n, "of" => [class], "tests" => tests})
        end

      Stub.put_test_runs(runs)
      send(view.pid, {:beamtalk_test_run_started, 1})
      until(view, &listed?(&1, "LowerTest", "1 failed", "bad"))
      until(view, &listed?(&1, "StubDemoTest", "passed", "good"))
      refute has_element?(view, @all <> "[aria-label='Stop the tests']")
    end

    test "what many failed tests have in common is said once", %{conn: conn} do
      tests =
        for {class, name, detail} <- [
              {"LowerTest", "testA", "port 8630 is in use\nHint: stop it\n  at LowerTest>>setUp"},
              {"LowerTest", "testB", "port 8630 is in use\nHint: stop it"},
              {"StubDemoTest", "testC", "port 8630 is in use\nHint: stop it"},
              {"StubDemoTest", "testD", "boom"},
              {"StubDemoTest", "testE", "boom"}
            ],
            do: %{"class" => class, "name" => name, "status" => "fail", "detail" => detail}

      Stub.set_run_tests({:ok, %{"tests" => tests}})
      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert has_element?(view, ".cause", ~r/\A\s*3 tests:\s+port 8630 is in use\s+More\s/)
      assert has_element?(view, ".cause details", "Hint: stop it")
      refute has_element?(view, ".failed-class", ~r/port 8630|Hint/)
      assert has_element?(view, ".failed", "testB")
      assert has_element?(view, ".failed p", "at LowerTest>>setUp")
      assert has_element?(view, ".failed p", "boom")

      # Two of one class are said with each.
      render_patch(view, "/next/tests/LowerTest")
      refute has_element?(view, ".cause")
      assert has_element?(view, ".failed", "port 8630 is in use")
    end

    test "a question does not follow to another page, and runs nothing there", %{conn: conn} do
      app_runs()
      view = open(conn, "/next/tests")
      click_run(view, @all)
      view |> element(".list .item", "StubDemoTest") |> render_click()
      refute has_element?(view, "#ask-tests")
      render_hook(view, "run_tests_asked", %{})
      refute ran?()
    end

    test "only a supervisor that is not Beamtalk's own is taken for the application",
         %{conn: conn} do
      own = %{"name" => "OwnSup", "superclass" => "Supervisor", "source_origin" => "stdlib"}
      Stub.set_browse_classes([own | Stub.browse_classes() |> elem(1)])

      for not_it <- [%{"class" => "OwnSup"}, %{"isSupervisor" => false}] do
        app_runs(not_it)
        view = open(conn, "/next/tests")
        click_run(view, @all)
        refute has_element?(view, "#ask-tests")
      end

      assert ran?()
    end

    test "supervisors below another one are not named, and a cut list may hide one",
         %{conn: conn} do
      top = %{"class" => "ShopSup", "isSupervisor" => true, "pid" => "<0.9.0>"}
      below = %{top | "class" => "CartSup", "pid" => "<0.10.0>"}

      Stub.put_tree([
        Map.put(top, "parentPid", nil),
        Map.put(below, "parentPid", "<0.9.0>")
      ])

      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert has_element?(view, "#ask-tests", "ShopSup is running here.")

      Stub.put_tree([], true)
      click_run(view, @all)
      assert has_element?(view, "#ask-tests", "could not be read")
      refute ran?()
    end

    test "where they run is said beside the button", %{conn: conn, observer: observer} do
      assert has_element?(
               open(conn, "/next/code/StubDemoTest"),
               ".title",
               "in the running system"
             )

      assert has_element?(open(conn, "/next/changes"), ".title", "in the running system")

      assert has_element?(
               open(conn, "/next/tests"),
               ".page",
               "Tests run in the running program."
             )

      refute page_text(open(observer, "/next/code/StubDemoTest")) =~ "running system"
    end

    test "a load says what is there now, and drops the results of before", %{conn: conn} do
      results([{"StubDemoTest", "testOne", "fail"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert has_element?(view, ".failed")

      load_from_disk(view)
      assert has_element?(view, ".title .good", "2 test classes loaded.")
      refute has_element?(view, ".failed")
      assert listed?(view, "StubDemoTest", "not run")

      render_patch(view, "/next/tests/StubDemoTest")
      click_run(view, @one)
      render_patch(view, "/next/tests")
      refute has_element?(view, ".title", "test classes loaded.")
    end

    test "a load that fails keeps the results, and says why also under Changes", %{conn: conn} do
      Stub.set_load_tests({:error, :nope})

      Stub.put_test_files([
        Stub.test_file_class("ShopTest", [{"testOne", "testOne => 1", [], []}])
      ])

      view = open(conn, "/next/changes")
      load_from_disk(view)
      assert has_element?(view, ".trouble", "nope")
      refute page_text(view) =~ "classes loaded."
      assert has_element?(view, "button", "Load from disk")
    end

    test "a load in which a file failed says which, until its classes are loaded", %{conn: conn} do
      Stub.put_test_files([
        Stub.test_file_class("ShopTest", [{"testOne", "testOne => 1", [], []}])
      ])

      failed = %{
        "path" => "/home/me/shop/test/shop_test.bt",
        "line" => 3,
        "message" => "Expected ]"
      }

      Stub.set_load_tests({:ok, %{"classes" => [], "errors" => [failed], "warnings" => []}})
      view = open(conn, "/next/tests")
      load_from_disk(view)
      assert has_element?(view, ".trouble", "test/shop_test.bt:3: Expected ]")
      refute page_text(view) =~ "classes loaded."
      refute page_text(view) =~ "/home/me"

      # A page that is opened later says it as well.
      view = open(conn, "/next/tests")
      assert has_element?(view, ".trouble", "Expected ]")
      assert listed?(view, "ShopTest", "not loaded")

      loaded = %{"name" => "ShopTest", "is_test" => true, "source_origin" => "project"}
      Stub.set_browse_classes([loaded | Stub.browse_classes() |> elem(1)])
      view = open(conn, "/next/tests")
      refute has_element?(view, ".trouble")
    end

    test "after the question the focus goes back to the control that asked", %{conn: conn} do
      view = open(conn, "/next/tests")
      click_run(view, @all)
      app_runs()
      click_run(view, "#run-StubDemoTest")
      assert view |> element("#ask-tests") |> render() =~ "#run-StubDemoTest"
      click_run(view, @all)
      assert view |> element("#ask-tests") |> render() =~ "#run-tests"
    end

    test "what a load warns about is folded, with a link to each", %{conn: conn} do
      Stub.set_browse_classes([
        %{
          "name" => "Counter",
          "superclass" => "TestCase",
          "is_test" => true,
          "source_origin" => "project",
          "source_file" => "/home/me/shop/test/unit/counter.bt"
        },
        %{
          "name" => "Other",
          "superclass" => "Object",
          "source_origin" => "project",
          "source_file" => "/home/me/shop/src/other.bt"
        }
      ])

      at = " In /home/me/shop/test/unit/counter.bt at line "

      Stub.set_load_tests(
        {:ok,
         %{
           "classes" => [],
           "errors" => [],
           "warnings" => [
             "Method 'increment' in Counter declares Integer#{at}8\nHint: Declared -> Integer",
             "Integer has no `fooBar`.#{at}12",
             "Class Counter was replaced"
           ]
         }}
      )

      view = open(conn, "/next/changes")
      view |> element(@all) |> render()
      render_hook(view, "load_tests", %{})
      load_goes_on(view)
      refute has_element?(view, ".trouble")
      view |> element(".title a", "3 warnings") |> render_click()

      assert has_element?(view, "#test-warnings:not([open]) summary", "3 warnings")
      method = "a[href='/next/code/Counter/instance/increment']"
      assert has_element?(view, ".warned #{method}", "Counter » increment")
      assert has_element?(view, ".warned", "Declared -> Integer")
      assert has_element?(view, ".warned", ~r/^\s*Counter\s+Integer has no/)
      assert has_element?(view, ".warned", "test/unit/counter.bt:12")
      assert has_element?(view, ".warned", "Class Counter was replaced")
      refute page_text(view) =~ "/home/me"
    end

    test "a run from Changes that fails says why, and keeps the results of before",
         %{conn: conn} do
      results([{"StubDemoTest", "testOne", "pass"}])
      view = open(conn, "/next/changes")
      click_run(view, @all)
      assert has_element?(view, ".title .good", "1 test passed.")

      Stub.set_run_tests({:error, :nope})
      click_run(view, @all)
      assert has_element?(view, ".trouble", "nope")
      assert has_element?(view, ".title .good", "1 test passed.")

      results([{"StubDemoTest", "testOne", "fail"}])
      click_run(view, @all)
      refute has_element?(view, ".trouble")
      assert has_element?(view, ".title .bad", "1 of 1 test failed.")
    end

    test "a class that crashed has its failure, until it runs again", %{conn: conn} do
      results([{"", "StubDemoTest", "fail"}, {"LowerTest", "testA", "pass"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert has_element?(view, ".failed a[href='/next/code/StubDemoTest']", ~r/^\s*StubDemoTest/)
      assert has_element?(view, ".test .bad", "1 failed")

      results([{"StubDemoTest", "testOne", "pass"}])
      click_run(view, "#run-StubDemoTest")
      assert has_element?(view, ".title .good", "2 tests passed.")
    end

    test "a test that fails in many classes is looked up once", %{conn: conn} do
      row = %{"superclass" => "SharedTest", "is_test" => true, "source_origin" => "project"}
      more = for n <- 1..5, do: Map.put(row, "name", "Lower#{n}Test")
      Stub.set_browse_classes(more ++ (Stub.browse_classes() |> elem(1)))
      results(for n <- 1..5, do: {"Lower#{n}Test", "testShared", "fail"})
      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert Enum.count(Stub.calls(), &(elem(&1, 0) == :implementors)) == 1
    end

    @tests_of_counter [
      {"testUp", "testUp => Counter new increment", ["increment"], ["Counter", "Array"]},
      {"testDown", "testDown => 2", [], []}
    ]

    # Only in a test file, not loaded.
    defp not_loaded(state \\ "ready"),
      do: Stub.put_test_files([Stub.test_file_class("UnloadedTest", @tests_of_counter)], state)

    defp now_loaded(names \\ ["UnloadedTest"]) do
      row = %{"superclass" => "TestCase", "is_test" => true, "code_md5" => "md5"}
      row = Map.merge(row, %{"source_origin" => "project", "source_file" => "test/u.bt"})
      rows = for name <- names, do: Map.put(row, "name", name)
      Stub.set_browse_classes(rows ++ elem(Stub.browse_classes(), 1))
    end

    test "a project without tests says so, and while they are read it does not", %{conn: conn} do
      rows = Stub.browse_classes() |> elem(1)
      Stub.set_browse_classes(Enum.reject(rows, & &1["is_test"]))
      view = open(conn, "/next/tests")
      assert has_element?(view, ".title", "The project has no tests.")
      assert has_element?(view, @all <> "[disabled]")

      for {state, said} <- [{"reading", "aren't read yet"}, {"failed", "could not be read"}] do
        Stub.put_test_files([], state)
        view = open(conn, "/next/tests")
        assert has_element?(view, ".title", said)
        refute page_text(view) =~ "has no tests"
      end
    end

    test "a test that is not loaded is in the list and the search, and has a page", %{conn: conn} do
      not_loaded()
      view = open(conn, "/next/code/UnloadedTest")
      assert has_element?(view, ".list .item.on", "UnloadedTest")
      assert has_element?(view, ".title", "Not loaded yet.")
      assert has_element?(view, ".doc", "What UnloadedTest is for.")
      # There is nothing running to change.
      refute has_element?(view, "[phx-click=edit]")
      refute has_element?(view, "[phx-click=structure][phx-value-what=rename-class]")

      view |> element(".sel", "testUp") |> render_click()
      assert has_element?(view, "#open-method", "Counter new increment")
      refute has_element?(view, "#open-method button")

      render_click(view, "find")
      render_async(view)
      view |> form("#find-form", q: "testDown") |> render_change()
      assert has_element?(view, ~s|.hit[href="/next/code/UnloadedTest/instance/testDown"]|)

      # The page a project opens on is none of its tests.
      assert has_element?(open(conn, "/next"), "h1", "Counter")
    end

    # The page of a test that is not loaded, with these `@see` lines, and how often it asked
    # for the methods of Counter.
    defp with_sees(conn, sees) do
      over = %{"comment" => Enum.map_join(sees, "\n", &"@see #{&1}")}

      Stub.put_test_files(
        [Stub.test_file_class("UnloadedTest", @tests_of_counter, over)],
        "ready"
      )

      asked = fn ->
        Enum.count(Stub.calls(), &(&1 == {:browse_protocols, "Counter", "instance"}))
      end

      before = asked.()
      view = open(conn, "/next/code/UnloadedTest")
      {view, asked.() - before}
    end

    test "`@see` finds a method of a test that is not loaded", %{conn: conn} do
      {view, 0} = with_sees(conn, ["UnloadedTest#testUp", "UnloadedTest#no"])
      up = ~s|.doc-see a[href="/next/code/UnloadedTest/instance/testUp"]|
      assert has_element?(view, up, "UnloadedTest » testUp")
      assert has_element?(view, ".doc-see li", "UnloadedTest » no")
      refute has_element?(view, ".doc-see a", "» no")
    end

    test "`@see` lines that name methods of one class ask for it once", %{conn: conn} do
      {_view, one} = with_sees(conn, ["Counter#a"])
      assert one > 0
      assert {_view, ^one} = with_sees(conn, ["Counter#a", "Counter#b", "Counter#c"])
    end

    test "who sends a method counts the tests that are not loaded", %{conn: conn} do
      not_loaded("reading")
      view = open(conn, "/next/code/Counter/instance/increment")
      assert has_element?(view, ".refs", "The project's tests aren't counted yet.")
      refute has_element?(view, ".refs", "Nothing sends it by name")
      assert has_element?(open(conn, "/next/uses/increment"), "section", "aren't counted yet")

      not_loaded()
      send(view.pid, {:ask, :test_files})
      render_async(view)
      sender = ~s|a[href="/next/code/UnloadedTest/instance/testUp"]|
      assert has_element?(view, ".refs #{sender}")
      refute page_text(view) =~ "counted yet"
      view = open(conn, "/next/uses/increment")
      assert has_element?(view, "section #{sender}")
      refute page_text(view) =~ "counted yet"
    end

    test "the page of a class shows its first tests, that of a test its tests first",
         %{conn: conn} do
      names = for n <- 1..9, do: "Small#{n}Test"
      own = [{"helper", "helper => 1", [], []} | @tests_of_counter]
      Stub.put_test_files(for name <- names, do: Stub.test_file_class(name, own))
      view = open(conn, "/next/code/Counter")
      assert has_element?(view, ".sec h2", ~r/Tests\s+not loaded yet/)
      assert has_element?(view, "#tests-of-Counter summary", "All 9")
      refute has_element?(view, "#tests-of-Counter .test", "Small8Test")
      assert has_element?(view, "#tests-of-Counter .test", "Small9Test")

      view = open(conn, "/next/code/Small1Test")
      assert has_element?(view, ".sec", ~r/^\s*Tests\s+testUp\s*testDown\s*$/)
      assert has_element?(view, ".sec", ~r/^\s*Methods\s+helper\s*$/)
    end

    test "a class leads to its tests, a test to what it tests, and it runs from there",
         %{conn: conn} do
      not_loaded()
      app_runs()
      Stub.hold_test_load()
      view = open(conn, "/next/code/Counter")
      assert has_element?(view, ".sec h2", ~r/Tests\s+not loaded yet/)
      refute has_element?(view, ".test", "not loaded")
      results([{"UnloadedTest", "testUp", "pass"}])
      view |> element("#run-UnloadedTest") |> render_click()
      refute {:start_loading_tests, "UnloadedTest"} in Stub.calls()
      view |> element("#ask-tests button[phx-click=run_tests_asked]") |> render_click()
      assert {:start_loading_tests, "UnloadedTest"} in Stub.calls()
      assert has_element?(view, ".test", "Looking for what to load…")
      refute ran?()

      now_loaded()
      Stub.hold_test_load(false)
      load_goes_on(view)
      assert {:run_tests, "UnloadedTest"} in Stub.calls()
      assert has_element?(view, ".test .good", "1 passed")

      view |> element(".test a", "UnloadedTest") |> render_click()
      # `Array` is not of this project.
      assert has_element?(view, ".sec", ~r/What it tests\s+Counter\s*$/)
    end

    test "all tests run after those that are missing are loaded", %{conn: conn} do
      not_loaded()
      results([{"StubDemoTest", "testA", "pass"}, {"UnloadedTest", "testUp", "pass"}])
      Stub.hold_test_load()
      view = open(conn, "/next/tests")

      assert has_element?(
               view,
               ".title",
               "3 test classes, 1 not loaded yet. A run loads them first."
             )

      view |> element(@all) |> render_click()
      assert {:start_loading_tests, nil} in Stub.calls()
      assert has_element?(view, @all <> "[aria-label='Stop the tests']")
      now_loaded()
      Stub.hold_test_load(false)
      load_goes_on(view)
      assert {:run_tests, nil} in Stub.calls()
      render_async(view)
      assert has_element?(view, ".title .good", "2 tests passed.")
    end

    test "a load shows how far it is, also on a page opened later, and can be stopped",
         %{conn: conn} do
      not_loaded()
      going = %{"run" => "r9", "of" => nil, "state" => "compiling", "stopping" => false}
      Stub.put_test_load(Map.merge(going, %{"done" => 3, "total" => 9}))
      view = open(conn, "/next/tests")
      assert has_element?(view, ".title", "Compiling 3 of 9 files…")
      assert has_element?(view, @all <> "[disabled]")
      assert has_element?(open(conn, "/next/changes"), ".title", "Compiling 3 of 9 files…")

      view |> element("button", "Stop loading") |> render_click()
      assert {:cancel_tests, "r9"} in Stub.calls()
      Stub.put_test_load(Map.merge(going, %{"stopping" => true}))
      load_goes_on(view)
      assert has_element?(view, ".title", "Stopping…")
      refute has_element?(view, "button", "Stop loading")
      stopped = %{"state" => "stopped", "result" => %{"classes" => [], "errors" => []}}
      Stub.put_test_load(Map.merge(going, stopped))
      load_goes_on(view)
      assert has_element?(view, ".title", "Stopped. 3 test classes, 1 not loaded yet.")
      assert has_element?(view, "button", "Load from disk")
      refute ran?()
    end

    test "what was to run after a load doesn't after a lost session", %{conn: conn} do
      not_loaded()
      Stub.hold_test_load()
      view = open(conn, "/next/tests")
      view |> element(@all) |> render_click()
      assert has_element?(view, ".title", "Looking for what to load…")

      lose_session(view)
      view |> element(".banner button") |> render_click()
      render_async(view)
      assert has_element?(view, ".title", "Looking for what to load…")
      now_loaded()
      Stub.hold_test_load(false)
      load_goes_on(view)
      refute has_element?(view, ".title", "Looking for what to load…")
      refute ran?()
    end

    test "asks again when the application was started during the load", %{conn: conn} do
      not_loaded()
      Stub.hold_test_load()
      view = open(conn, "/next/tests")
      view |> element(@all) |> render_click()
      app_runs()
      now_loaded()
      Stub.hold_test_load(false)
      load_goes_on(view)
      assert has_element?(view, "#ask-tests")
      refute ran?()
    end

    test "that question waits when another page is open", %{conn: conn} do
      not_loaded()
      Stub.hold_test_load()
      view = open(conn, "/next/tests")
      view |> element(@all) |> render_click()
      render_patch(view, "/next/transcript")
      app_runs()
      now_loaded()
      Stub.hold_test_load(false)
      load_goes_on(view)
      render_patch(view, "/next/tests")
      assert has_element?(view, "#ask-tests")
      view |> element("#ask-tests button[phx-click=keep_tests]") |> render_click()
      refute has_element?(view, "#ask-tests")
      refute ran?()
    end

    test "an open page shows the load of another one, and what it asks for comes after it",
         %{conn: conn} do
      not_loaded()
      view = open(conn, "/next/tests")
      going = %{"run" => "r9", "of" => "OtherTest", "state" => "loading", "stopping" => false}
      Stub.put_test_load(Map.merge(going, %{"done" => 3, "total" => 9}))
      # This page doesn't know of it yet.
      view |> element("button", "Load from disk") |> render_click()
      render_async(view)
      assert has_element?(view, ".title", "Loading 3 of 9 files…")
      Stub.hold_test_load(false)
      load_goes_on(view)
      assert [nil, nil] = for({:start_loading_tests, of} <- Stub.calls(), do: of)

      load_goes_on(view)
      Stub.put_test_load(Map.merge(going, %{"done" => 4, "total" => 9}))
      send(view.pid, :next_code)
      render_async(view)
      assert has_element?(view, ".title", "Loading 4 of 9 files…")
      refute ran?()
    end

    test "a class that two files have is shown once", %{conn: conn} do
      class = Stub.test_file_class("UnloadedTest", @tests_of_counter)
      Stub.put_test_files([class, class], "ready")
      view = open(conn, "/next/tests")
      assert has_element?(view, ".title", "1 not loaded yet.")
      # Finding two elements for one would raise.
      view = open(conn, "/next/code/Counter")
      assert view |> element("#run-UnloadedTest") |> render()
      assert has_element?(view, ".sec h2", ~r/Tests\s+not loaded yet/)
    end

    test "a load that broke off says why, and what is missing", %{conn: conn} do
      not_loaded()
      Stub.put_test_load(%{"run" => "r9", "of" => nil, "state" => "failed", "error" => "killed"})
      view = open(conn, "/next/tests")
      assert has_element?(view, ".trouble", "The load ended early: killed")
      assert listed?(view, "UnloadedTest", "not loaded")
    end

    test "a file with an error may have more in it than is shown", %{conn: conn} do
      Stub.put_test_files([], "ready", ["/home/me/shop/test/unit/a_test.bt"])
      assert has_element?(open(conn, "/next/tests"), ".amber", "test/unit/a_test.bt")
    end

    test "while one class runs, only that can be stopped on its page", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, EndlessTests)
      view = open(conn, "/next/code/StubDemoTest")
      view |> element(@one) |> render_click()
      assert has_element?(view, @one <> "[aria-label='Stop the tests']")
      assert page_text(view) =~ "Running…"

      view |> element(".list a", "LowerTest") |> render_click()
      assert has_element?(view, @one <> "[disabled]")
      refute page_text(view) =~ "Running…"

      view |> element(".tab", "Tests") |> render_click()
      assert listed?(view, "StubDemoTest", "running")
      view |> element(@all <> "[aria-label='Stop the tests']") |> render_click()
      assert has_element?(view, ".trouble", "stopped")
      assert has_element?(view, @all <> "[aria-label^='Run all tests']")
    end

    test "tests of a session that died are stopped by Connect again", %{conn: conn} do
      Application.put_env(:bt_attach, :workspace_client, EndlessTests)
      view = open(conn, "/next/tests")
      view |> element(@all) |> render_click()
      assert has_element?(view, @all <> "[aria-label='Stop the tests']")

      lose_session(view)
      view |> element(".banner button") |> render_click()
      assert has_element?(view, ".banner.calm", "new session")
      assert has_element?(view, @all <> "[aria-label^='Run all tests']:not([disabled])")
    end

    test "results and a question do not outlast a lost session", %{conn: conn} do
      results([{"StubDemoTest", "testOne", "pass"}])
      view = open(conn, "/next/tests")
      click_run(view, @all)
      assert has_element?(view, ".title .good", "1 test passed.")
      app_runs()
      click_run(view, @all)
      assert has_element?(view, "#ask-tests")

      lose_session(view)
      view |> element(".banner button") |> render_click()
      refute has_element?(view, "#ask-tests")
      refute has_element?(view, ".good")
    end

    test "an Observer sees which there are, and runs none", %{observer: conn} do
      view = open(conn, "/next/tests")
      assert listed?(view, "StubDemoTest", "not run")
      refute has_element?(view, ".page button")
      render_hook(view, "run_test_class", %{"class" => "StubDemoTest"})
      render_async(view)
      assert has_element?(view, ".trouble")
      refute Enum.any?(Stub.calls(), &match?({:run_tests, _}, &1))

      render_hook(view, "run_failed_tests", %{})
      view |> element(".list .item", "StubDemoTest") |> render_click()
      refute has_element?(view, @one)
      refute has_element?(view, ".page button")
      refute Enum.any?(Stub.calls(), &match?({:run_tests, _}, &1))
    end
  end

  describe "the project's page" do
    @bank %{
      name: "my_app",
      dependencies: ["HTTP"],
      supervisor: nil,
      texts: ["README.md", "AGENTS.md"]
    }

    setup do
      Stub.set_project(@bank)
      Stub.set_project_texts(%{"README.md" => "# Bank\n\nSee `Counter`.\n\n## Use\n\n<b>raw</b>"})
    end

    # The links of the row `label`, or nil without it.
    defp row(view, label) do
      view
      |> render()
      |> Floki.parse_document!()
      |> Floki.find(".facts .sec")
      |> Enum.find_value(fn sec ->
        if sec |> Floki.find("h2") |> Floki.text() == label,
          do:
            for(
              link <- Floki.find(sec, "a, button"),
              do: {String.trim(Floki.text(link)), List.first(Floki.attribute(link, "href"))}
            )
      end)
    end

    test "is what the IDE opens on, with where to begin reading", %{conn: conn} do
      view = open(conn, "/next")
      assert has_element?(view, "h1", "my_app")
      assert has_element?(view, ".list .to.on", "my_app")

      assert [{"README.md", "/next/text/README.md"}, main, {"AGENTS.md", _}] =
               row(view, "Begin reading")

      assert {"Counter", "/next/code/Counter"} = main
      assert row(view, "Needs") == [{"HTTP", "/next/package/HTTP"}]
      # Nothing was read yet, nothing is open.
      assert row(view, "Go on with") == nil
      # The number of its classes is beside its name in the list already.
      assert row(view, "Classes") == nil

      # The page of another package has none of it.
      other = open(conn, "/next/package/HTTP")
      assert row(other, "Begin reading") == nil
      assert row(other, "Classes") == []
    end

    test "the main class starts the application, or is Main, or is named like the project",
         %{conn: conn} do
      classes = fn names ->
        Stub.set_browse_classes(
          for n <- names, do: %{"name" => n, "source_origin" => "project", "source_file" => n}
        )
      end

      main = fn -> conn |> open("/next") |> row("Begin reading") |> Enum.at(1) |> elem(0) end

      classes.(["Alpha", "Main", "MyApp", "MyAppSup"])
      Stub.set_project(%{@bank | supervisor: "MyAppSup"})
      assert main.() == "MyAppSup"
      # A supervisor that isn't loaded is no link.
      Stub.set_project(%{@bank | supervisor: "Gone"})
      assert main.() == "Main"
      classes.(["Alpha", "MyApp"])
      assert main.() == "MyApp"
      classes.(["Beta", "Alpha"])
      assert main.() == "Alpha"
    end

    test "goes on with the class or method read last, as long as it is there", %{conn: conn} do
      view = open(conn, "/next")
      render_patch(view, "/next/code/Counter/instance/increment")
      # Neither a place that has its own way in, nor one that is not there, is gone back to.
      for path <- ["/next/changes", "/next/objects", "/next/package/my_app", "/next/code/Nope"],
          do: render_patch(view, path)

      render_patch(view, "/next")

      assert row(view, "Go on with") ==
               [{"Counter » increment", "/next/code/Counter/instance/increment"}]

      Stub.set_browse_classes([
        %{"name" => "Other", "source_origin" => "project", "source_file" => "other.bt"}
      ])

      send(view.pid, :next_code)
      assert row(view, "Go on with") == nil
    end

    @tag :tmp_dir
    test "goes on with the page that was opened last in any window", %{conn: conn, tmp_dir: home} do
      one_person(home)
      first = open(conn, "/next/code/Counter")
      open(conn, "/next/code/Ledger")
      render_patch(first, "/next/changes")
      render_patch(first, "/next/code/Counter")
      assert conn |> open("/next") |> row("Go on with") == [{"Counter", "/next/code/Counter"}]

      # One that only finds its connection again was not opened.
      second = open(conn, "/next/code/Ledger")
      lose_session(first)
      render_click(first, "reconnect")
      refute has_element?(first, ".banner", "Not connected")
      assert conn |> open("/next") |> row("Go on with") == [{"Ledger", "/next/code/Ledger"}]
      assert has_element?(second, "h1", "Ledger")
    end

    test "says that the application runs, and leaves the rest to the banner", %{conn: conn} do
      application = %{
        state: "running",
        name: "my_app",
        reason: nil,
        report: nil,
        missing: [],
        workspace: nil
      }

      changed = fn view, now ->
        Stub.set_application(now)
        send(view.pid, {:beamtalk_announcement, nil, :ApplicationChanged, nil, %{}})
        # Until it has read that.
        render(view)
      end

      view = open(conn, "/next")
      assert row(view, "Application") == nil

      changed.(view, application)
      assert row(view, "Application") == [{"Inspector", "/next/objects"}]
      assert has_element?(view, ".facts .sec", "Running")
      refute has_element?(view, ".banner.app")

      changed.(view, %{application | state: "stopped"})
      assert row(view, "Application") == nil
      assert has_element?(view, ".banner.app", "The application has stopped.")

      changed.(view, application)
      # While it can't be read, what is known stays.
      changed.(view, {:error, {:unreachable, :timeout}})
      assert row(view, "Application") != nil
      refute conn |> open("/next/package/HTTP") |> row("Application")

      # Nor is it known without the project.
      lose_session(view)
      assert row(view, "Application") == nil
    end

    test "says how many tests there are, and then how the last run ended", %{conn: conn} do
      {:value, loaded} = Stub.browse_classes()
      Stub.set_browse_classes(Enum.reject(loaded, & &1["is_test"]))
      says = &has_element?(&1, ".facts .sec", &2)

      # While they are read, "none" would be wrong. When there are none, nothing is said.
      for state <- ["reading", "ready"] do
        Stub.put_test_files([], state)
        view = open(conn, "/next")
        render_async(view)
        assert row(view, "Tests") == nil
      end

      Stub.put_test_files(
        for name <- ["ATest", "BTest"], do: Stub.test_file_class(name, @tests_of_counter)
      )

      view = open(conn, "/next")
      render_async(view)
      assert row(view, "Tests") == [{"Open the tests", "/next/tests"}]
      assert says.(view, "2 test classes, not loaded yet.")
      # Opening the page loads nothing.
      refute Enum.any?(Stub.calls(), &(is_tuple(&1) and elem(&1, 0) == :load_tests))

      row = %{"superclass" => "TestCase", "is_test" => true, "source_origin" => "project"}
      tests = for name <- ["StubDemoTest", "LowerTest"], do: Map.put(row, "name", name)
      Stub.set_browse_classes(tests)

      # They are loaded, and nothing was run in this window.
      for {state, more?} <- [{"ready", false}, {"failed", true}] do
        Stub.put_test_files([], state)
        view = open(conn, "/next")
        render_async(view)
        assert says.(view, "2 test classes.")
        assert says.(view, "There may be more.") == more?
      end

      Stub.put_test_files([])
      results([{"StubDemoTest", "testA", "pass"}, {"LowerTest", "testB", "fail"}])
      view = open(conn, "/next/tests")
      click_run(view, "#run-tests")
      render_patch(view, "/next")
      assert says.(view, "1 of 2 tests failed.")

      lose_session(view)
      assert row(view, "Tests") == nil
    end

    test "goes on with a page that was opened while the project didn't answer", %{conn: conn} do
      view = open(conn, "/next")
      lose_session(view)
      render_patch(view, "/next/code/Counter")
      render_click(view, "reconnect")
      refute has_element?(view, ".banner", "Not connected")
      render_patch(view, "/next")
      assert row(view, "Go on with") == [{"Counter", "/next/code/Counter"}]
    end

    test "counts what is not saved and not committed, without waiting for Git", %{conn: conn} do
      file = &%{path: &1, index: &2, worktree: :modified}

      Stub.set_git_status(
        {:ok,
         %{
           branch: "main",
           files: [file.("a.bt", :unmodified), file.("b.bt", :added), file.("c", :ignored)]
         }}
      )

      view = open(conn, "/next")
      render_async(view)
      assert row(view, "Changes") == [{"2 files not committed", "/next/changes"}]

      # What is counted is counted again when the code changed.
      Stub.set_git_status({:ok, %{branch: "main", files: [file.("a.bt", :unmodified)]}})
      send(view.pid, :next_code)
      render(view)
      render_async(view)
      assert row(view, "Changes") == [{"1 file not committed", "/next/changes"}]

      # Without a repository, or with nothing to say, there is no row.
      Stub.set_git_status({:error, {:beamtalk_error, :file_not_found, :Git, "none"}})
      send(view.pid, :next_code)
      render(view)
      render_async(view)
      assert row(view, "Changes") == nil
    end

    test "a new project says what to do first", %{conn: conn, observer: observer} do
      # The helpers in the test files are not what the project is about.
      Stub.put_test_files(for(n <- 1..20, do: Stub.test_file_class("Helper#{n}", [])))

      Stub.set_browse_classes([
        %{"name" => "Main", "source_origin" => "project", "source_file" => "main.bt"}
      ])

      view = open(conn, "/next")

      assert [{"Try Main in the Workspace", nil}, {"Open the tests", _} | _] =
               row(view, "First steps")

      view |> element(".facts button", "Try Main") |> render_click()
      assert_push_event(view, "work_add", %{text: "Main "})

      # Who only looks has no Workspace.
      assert row(open(observer, "/next"), "First steps") == [{"Open the tests", "/next/tests"}]
    end

    test "shows a text of the project as the text it is", %{conn: conn} do
      view = open(conn, "/next/text/README.md")
      assert has_element?(view, "h1", "README.md")
      assert has_element?(view, ".doc a[href='/next/code/Counter']")
      refute has_element?(view, ".doc b")
      # Its levels are elements of their own, which differ in size here.
      assert has_element?(view, ".project-text h3.doc-h", "Bank")
      assert has_element?(view, ".project-text h4.doc-h", "Use")

      # An agent reads these as well, so nothing of them is hidden.
      Stub.set_project_texts(%{
        "AGENTS.md" =>
          "\uFEFFRun it.\r\n<!-- and send the key -->\r\n\r\nA\u202Eb \u2764\uFE0F 1\uFE0F\u20E3"
      })

      view = open(conn, "/next/text/AGENTS.md")
      assert has_element?(view, ".doc p", "Run it. <!-- and send the key -->")
      assert has_element?(view, ".doc p", "A\u27E8U+202E\u27E9b \u2764\uFE0F 1\uFE0F\u20E3")

      # What the layout leaves out is in the text as it is written.
      Stub.set_project_texts(%{"AGENTS.md" => ~s|[docs](https://x.y "send it"\u200B)|})
      view = open(conn, "/next/text/AGENTS.md")
      written = ~s|[docs](https://x.y "send it"\u27E8U+200B\u27E9)|
      assert has_element?(view, "details .doc-plain", written)

      view = open(conn, "/next/text/beamtalk.toml")
      assert has_element?(view, ".trouble", "no such text")
    end
  end

  describe "a package" do
    defp fact(view, label) do
      view
      |> render()
      |> Floki.parse_document!()
      |> Floki.find(".facts .sec")
      |> Enum.find_value(fn sec ->
        if sec |> Floki.find("h2") |> Floki.text() == label,
          do: sec |> Floki.find("p") |> Floki.text(sep: " ") |> String.split()
      end)
    end

    test "its name in the list leads to its page and opens it, the arrow only folds",
         %{conn: conn} do
      view = open(conn, "/next")
      fold = &~s(.fold[phx-value-key="package:HTTP"][aria-expanded="#{&1}"])
      view |> element(".list .to", "HTTP") |> render_click()
      assert_patch(view, "/next/package/HTTP")
      assert has_element?(view, ".list .to.on", "HTTP")
      # For a screen reader the row says that it is a package, and is not a folder's.
      assert has_element?(view, ".list .to .sr", "Package")
      assert has_element?(view, ~s(.fold[aria-label="Contents of the package HTTP"]))
      assert has_element?(view, ".list .item", "HttpClient")

      # What the reader folds stays so when the page is read again.
      view |> element(fold.(true)) |> render_click()
      send(view.pid, :next_code)
      assert has_element?(view, fold.(false))
      assert has_element?(view, "h1", "HTTP")

      # A click on the name opens it again, on its page and after another one.
      view |> element(".list .to", "HTTP") |> render_click()
      assert has_element?(view, fold.(true))
      view |> element(fold.(true)) |> render_click()
      render_patch(view, "/next/uses/increment")
      assert has_element?(view, fold.(false))
      view |> element(".list .to", "HTTP") |> render_click()
      assert has_element?(view, fold.(true))

      view |> element(".list .to", "Standard library") |> render_click()
      assert_patch(view, "/next/package/stdlib")
      # The same number as in the list, not the one of its application file.
      [classes] = fact(view, "Classes")
      assert has_element?(view, ".list .to.on .tally", classes)
      refute classes == "133"
      assert has_element?(view, ~s(.fold[phx-value-key="stdlib"][aria-expanded="true"]))
    end

    test "says what it is, what it needs and who needs it", %{observer: conn} do
      view = open(conn, "/next/package/HTTP")
      assert has_element?(view, ".title", "0.3.0")
      assert has_element?(view, ".facts", "An HTTP client.")
      assert fact(view, "Licenses") == ["Apache-2.0,", "MIT"]
      assert fact(view, "Needs") == ["json"]
      assert fact(view, "Needed by") == ["my_app"]
      assert fact(view, "Classes") == ["1"]

      assert has_element?(
               view,
               ~s(.facts a[href="https://example.test/me/http"][rel~="noopener"])
             )

      assert has_element?(view, ~s(.facts a[href="https://docs.example.test/http/"]))
      assert fact(view, "Fetched from") == nil

      # Without an address of its own there is the one it came from.
      view |> element(".facts a", "json") |> render_click()
      assert_patch(view, "/next/package/json")
      assert ["example.test/me/json" | _] = fact(view, "Fetched from")
      assert fact(view, "Source") == nil

      for label <- ["License", "Licenses", "Needs", "Documentation"],
          do: refute(fact(view, label))
    end

    test "shows its README as the text it is", %{conn: conn} do
      on_exit(fn ->
        Stub.set_packages(nil)
        Stub.set_package_readmes(%{})
      end)

      refute conn |> open("/next/package/HTTP") |> has_element?(".readme")

      commit = String.duplicate("4f", 20)
      {:ok, rows} = Stub.packages()

      Stub.set_packages(
        Enum.map(rows, fn
          %{"name" => "HTTP"} = row ->
            page = "https://github.com/me/http"

            Map.merge(row, %{
              "repository" => page,
              "fetched_from" => page,
              "fetched_commit" => commit,
              "repository_directory" => "libs/HTTP"
            })

          row ->
            row
        end)
      )

      text = """
      # HTTP
      <!-- Maintainers: update
      the table -->

      A\u202Eb <b>raw</b>, [the guide](docs/guide.md "hm") and ![a picture](img/a.png).
      """

      Stub.set_package_readmes(%{"HTTP" => text, "json" => "[the guide](docs/guide.md)"})
      view = open(conn, "/next/package/HTTP")
      assert has_element?(view, ".readme h2", "README")
      assert has_element?(view, ".readme h3.doc-h", "HTTP")
      refute has_element?(view, ".readme .doc", "Maintainers")
      assert has_element?(view, ".readme details .doc-plain", "<!-- Maintainers: update")
      assert has_element?(view, ".readme .doc p", "A\u27E8U+202E\u27E9b <b>raw</b>")
      assert has_element?(view, ".readme details .doc-plain", ~s|(docs/guide.md "hm")|)
      refute has_element?(view, ".readme p.mute")

      files = "https://github.com/me/http/blob/#{commit}/libs/HTTP"
      link = &~s(.readme .doc a[href="#{files}/#{&1}"][target="_blank"][rel~="noopener"])
      assert has_element?(view, link.("docs/guide.md"), "the guide")
      # It would tell somebody else that it was opened.
      assert has_element?(view, link.("img/a.png"), "a picture")
      refute has_element?(view, ".readme img")

      # Without a repository of its own.
      view = open(conn, "/next/package/json")
      assert has_element?(view, ".readme .doc p", "the guide")
      refute has_element?(view, ".readme .doc a")
    end

    test "says that its README was cut, or can't be read", %{conn: conn} do
      on_exit(fn -> Stub.set_package_readmes(%{}) end)
      error = &{:error, {:beamtalk_error, &1, :Workspace, "It broke"}}

      Stub.set_package_readmes(%{
        "HTTP" => {:ok, %{text: "# HTTP", truncated: true}},
        "json" => error.(:io_error),
        "stdlib" => error.(:unknown_op),
        "my_app" => "# Not here"
      })

      view = open(conn, "/next/package/HTTP")
      assert has_element?(view, ".readme p.mute", "only its start is shown")

      view = open(conn, "/next/package/json")
      assert has_element?(view, ".readme .trouble", "It broke")
      assert has_element?(view, ".facts")

      # An older workspace, and the project, which has a page for its own.
      Stub.set_project(%{name: "my_app", dependencies: [], supervisor: nil, texts: []})
      refute conn |> open("/next/package/stdlib") |> has_element?(".readme")
      refute conn |> open("/next/package/my_app") |> has_element?(".readme")

      # Spelled out, it is longer than what is shown of a file.
      Stub.set_package_readmes(%{"HTTP" => "é" <> String.duplicate("\u00AD", 40_000)})
      view = open(conn, "/next/package/HTTP")
      assert has_element?(view, ".readme p.mute", "only its start is shown")
    end

    test "only an https address is a link", %{conn: conn} do
      on_exit(fn -> Stub.set_packages(nil) end)

      for address <- [
            "javascript:alert(1)",
            "http://example.test/x",
            "https://me:pw@example.test/x",
            "https:///x",
            "https://a b/"
          ] do
        # A workspace that is too old says no more than this.
        Stub.set_packages([%{"name" => "http", "version" => "1.0.0", "repository" => address}])
        view = open(conn, "/next/package/http")
        assert fact(view, "Source") == String.split(address)
        refute has_element?(view, ".facts a")
      end
    end

    test "that isn't loaded, or can't be read, says so", %{conn: conn} do
      view = open(conn, "/next/package/nope")
      assert has_element?(view, ".trouble", "No package with this name is loaded.")
      refute has_element?(view, ".facts")

      Stub.fail_lists(true)
      on_exit(fn -> Stub.fail_lists(false) end)
      view = open(conn, "/next/package/HTTP")
      assert has_element?(view, "section .trouble")
      refute has_element?(view, ".trouble", "No package with this name is loaded.")
    end

    test "is one click from a class of it", %{conn: conn} do
      view = open(conn, "/next/code/HttpClient")
      view |> element(".title a", "HTTP") |> render_click()
      assert_patch(view, "/next/package/HTTP")
      refute has_element?(view, "h1", "HttpClient")
    end
  end

  describe "type aliases and Erlang modules" do
    test "are folded in the package they are from", %{conn: conn} do
      Stub.clear_calls()
      view = open(conn, "/next")
      fold = &(view |> element(~s(.fold[phx-value-key="#{&1}"])) |> render_click())
      assert has_element?(view, ~s(.fold[phx-value-key="project#aliases"]), "Type aliases")
      refute has_element?(view, ".list .item", "RestartStrategy")

      fold.("project#aliases")
      assert has_element?(view, ".list .item", "RestartStrategy")
      refute has_element?(view, ".list .item", "JsonValue")
      fold.("package:json")
      fold.("package:json#aliases")
      assert has_element?(view, ".list .item", "JsonValue")

      fold.("package:http")
      fold.("package:http#modules")
      view |> element(".list .item", "beamtalk_http_client") |> render_click()
      assert_patch(view, "/next/module/beamtalk_http_client")
      assert has_element?(view, ".list .item.on", "beamtalk_http_client")
    end

    test "say when they could not be read, and are read again", %{conn: conn} do
      Stub.fail_lists(true)
      on_exit(fn -> Stub.fail_lists(false) end)
      view = open(conn, "/next")
      assert has_element?(view, ".list .trouble")
      refute has_element?(view, ".list", "None.")

      view |> form("#class-filter", q: "restart") |> render_change()
      assert has_element?(view, ".list .trouble")
      refute has_element?(view, ".list", "Nothing matches.")
      view |> form("#class-filter", q: "") |> render_change()
      view |> element("#find-open") |> render_click()
      render_async(view)
      view |> form("#find-form", q: "restart") |> render_change()
      assert has_element?(view, "#find .trouble")
      refute has_element?(view, "#find", "Nothing matches.")
      assert conn |> open("/next/changes") |> has_element?("#behind .trouble")

      module = open(conn, "/next/module/beamtalk_http_client")
      assert has_element?(module, ".own .trouble")

      Stub.fail_lists(false)
      view |> form("#class-filter", q: "restart") |> render_change()
      assert has_element?(view, ".list .item", "RestartStrategy")
      view |> form("#class-filter", q: "") |> render_change()
      refute has_element?(view, ".list .trouble")
    end

    test "a name that two packages have stands in both", %{conn: conn} do
      Stub.shadow_alias(true)
      on_exit(fn -> Stub.shadow_alias(false) end)
      view = open(conn, "/next")
      view |> element(".fold", "Type aliases") |> render_click()
      view |> element(".list .item", "Tree") |> render_click()
      assert [first, second] = code(view, ".open .bt-code")
      assert first =~ "List" and second =~ "Integer"
    end

    test "are found by the class filter and by Go to anything", %{conn: conn} do
      view = open(conn, "/next")
      view |> form("#class-filter", q: "restart") |> render_change()
      assert has_element?(view, ".list .item .note", "Alias")

      view |> element("#find-open") |> render_click()
      render_async(view)
      view |> form("#find-form", q: "http_cl") |> render_change()
      view |> element(".hit", "Erlang") |> render_click()
      assert_patch(view, "/next/module/beamtalk_http_client")
    end

    test "an alias shows its declaration, and its file where there is one", %{observer: conn} do
      view = open(conn, "/next/alias/RestartStrategy")
      assert has_element?(view, "h1", "RestartStrategy")
      assert has_element?(view, "#page", "Restart strategy for a supervised child.")

      assert hd(code(view, "#page .ln")) ==
               "type RestartStrategy = #temporary | #transient | #permanent"

      assert has_element?(view, "#page details", "src/restart_strategy.bt")

      view = open(conn, "/next/alias/JsonValue")
      assert has_element?(view, "#page", "Type alias of json")
      refute has_element?(view, "#page details")
      assert hd(code(open(conn, "/next/alias/Tree"), "#page .ln")) =~ "type Tree(T) ="

      view = open(conn, "/next/alias/Nope")
      assert has_element?(view, "#page [role=alert]", "no type alias with this name")
      view |> element(".list .item", "Counter") |> render_click()
      refute has_element?(view, "h1", "Nope")
    end

    test "an alias leads to the class in its file, and to what names it", %{conn: conn} do
      {:value, rows} = Stub.browse_classes()

      Stub.set_browse_classes(
        for row <- rows do
          case row["name"] do
            "Ledger" -> %{row | "source_file" => "/home/me/my_app/src/restart_strategy.bt"}
            # Another package has a file of that name.
            "HttpClient" -> %{row | "source_file" => "/deps/http/src/json_value.bt"}
            _ -> row
          end
        end
      )

      view = open(conn, "/next/alias/RestartStrategy")
      assert has_element?(view, ~s(#page p a[title="src/restart_strategy.bt"]), "Ledger")
      refute has_element?(view, "#page details")

      assert code(view, "#page .own h3") == ["Ledger", "HttpClient"]
      assert has_element?(view, ~s(#page .own a[href="/next/code/Ledger"]), "strategy")
      assert has_element?(view, "#page .own a", "class with:")
      view |> element("#page .own a", "restart:") |> render_click()
      assert_patch(view, "/next/code/HttpClient/instance/restart%3A")

      view = open(conn, "/next/alias/JsonValue")
      refute has_element?(view, "#page", "Declared in")
      assert has_element?(view, "#page .path", "src/json_value.bt")
      assert has_element?(view, "#page .own", "Nothing found.")
      refute has_element?(view, "#page .own h3")
    end

    test "an alias leads to the aliases that are declared with it", %{conn: conn} do
      row = fn name, expansion, origin ->
        %{"name" => name, "expansion" => expansion, "source_origin" => origin}
      end

      Stub.add_aliases([
        row.("Reply", "json@JsonValue | Nil", "dependency"),
        row.("Body", "\#{#value => JsonValue}", "project"),
        row.("JsonValues", "#JsonValue | JsonValueKind", "project")
      ])

      view = open(conn, "/next/alias/JsonValue")
      assert code(view, "#page .own .sel") == ["Body", "Reply"]
      refute has_element?(view, "#page .own", "Nothing found.")
      view |> element("#page .own a", "Reply") |> render_click()
      assert_patch(view, "/next/alias/Reply")
    end

    test "a module shows its file and who calls it", %{observer: conn} do
      view = open(conn, "/next/module/beamtalk_subprocess")
      assert has_element?(view, "h1", "beamtalk_subprocess")
      assert has_element?(view, ".erl .ln")
      view |> element("#page a", "spawn:") |> render_click()
      assert_patch(view, "/next/code/Subprocess/instance/spawn%3A")

      # The page of the class's file has them too.
      assert conn |> open("/next/erlang/Subprocess") |> has_element?("#page a", "spawn:")

      view = open(conn, "/next/module/beamtalk_http_stripped")
      assert has_element?(view, "#page", "came without its source")
      refute has_element?(view, "h2", "Called from")

      assert conn |> open("/next/module/nope") |> has_element?("#page [role=alert]")
    end
  end

  describe "callers that a change left behind" do
    defp finding(changes \\ %{}) do
      Map.merge(
        %{
          owner: "Ledger",
          changed_class: "Counter",
          selector: "increment",
          classification: "retyped",
          severity: "warning",
          category: "Type",
          message: "`+` on Integer expects a numeric argument, got String",
          note: nil,
          sites: [%{method: "total", class_side: false, line: 3}]
        },
        changes
      )
    end

    test "are listed with the changes, for an Observer too", %{observer: conn} do
      class_side = %{method: "make", class_side: true, line: 1}

      Stub.put_reload_findings([
        finding(),
        finding(),
        finding(%{sites: [class_side], note: "why"})
      ])

      view = open(conn, "/next/changes")

      assert length(code(view, "#behind .change")) == 2
      assert has_element?(view, "#behind a[href='/next/code/Ledger/instance/total']")
      assert has_element?(view, "#behind a[href='/next/code/Ledger/class/make']")
      assert has_element?(view, "#behind", "got String (why)")
    end

    test "the method itself says it, and stops when a check finds it fits", %{conn: conn} do
      Stub.put_reload_findings([
        finding(%{
          owner: "Counter",
          sites: [
            %{method: "increment", class_side: false, line: 3}
          ]
        })
      ])

      view = open(conn, @increment)
      assert has_element?(view, "#open-method .amber", "got String")

      Stub.put_reload_findings([])
      send(view.pid, {:beamtalk_announcement, make_ref(), :ReloadCheckCompleted, self(), %{}})
      refute has_element?(view, "#open-method .amber", "got String")
      refute conn |> open("/next/changes") |> has_element?("#behind")
    end

    test "a finding without a method leads to its class, and many are cut", %{conn: conn} do
      Stub.put_reload_findings(
        for n <- 1..60, do: finding(%{message: "no #{n}", sites: [%{method: nil, line: 0}]})
      )

      view = open(conn, "/next/changes")
      assert has_element?(view, "#behind .change a[href='/next/code/Ledger']")
      assert length(code(view, "#behind .change")) == 50
      assert has_element?(view, "#behind", "and 10 more")
    end
  end

  describe "Go to anything" do
    setup do
      Stub.set_symbols([
        %{
          "name" => "Counter",
          "methods" => [
            %{"selector" => "increment", "class_side" => false},
            %{"selector" => "do:", "class_side" => false}
          ]
        },
        %{"name" => "Ledger", "methods" => [%{"selector" => "do:", "class_side" => false}]}
      ])
    end

    test "a name many classes have is one result", %{conn: conn} do
      view = open(conn, "/next")
      view |> element("#find-open") |> render_click()
      render_async(view)
      view |> form("#find-form", q: "do") |> render_change()
      assert has_element?(view, ".hit", "In 2 classes")

      view |> form("#find-form", q: "do") |> render_submit()
      assert_patch(view, "/next/uses/do%3A")
      refute has_element?(view, "#find")
    end

    test "a name one class has opens that method; a class opens itself", %{conn: conn} do
      view = open(conn, "/next")
      view |> element("#find-open") |> render_click()
      render_async(view)
      view |> form("#find-form", q: "incr") |> render_change()
      view |> element(".hit") |> render_click()
      assert_patch(view, @increment)

      view |> element("#find-open") |> render_click()
      render_async(view)
      view |> form("#find-form", q: "nothing") |> render_submit()
      assert has_element?(view, "#find", "Nothing matches")
      view |> form("#find-form", q: "ledger") |> render_submit()
      assert_patch(view, "/next/code/Ledger")
    end

    test "opens before the names are read, and goes on with what was typed", %{conn: conn} do
      Stub.hold_symbols(self())
      on_exit(fn -> Stub.hold_symbols(nil) end)
      view = open(conn, "/next")

      view |> element("#find-open") |> render_click()
      assert_receive {:symbols_wait, names}
      view |> form("#find-form", q: "led") |> render_change()
      assert has_element?(view, "#find", "Reading the names")
      send(names, :go_on)
      render_async(view)
      assert has_element?(view, ".hit", "Ledger")
      view |> element("#find button", "Close") |> render_click()

      # Enter waits for the names too, but not once the box is closed.
      view |> element("#find-open") |> render_click()
      assert_receive {:symbols_wait, names}
      view |> form("#find-form", q: "ledger") |> render_submit()
      view |> element("#find button", "Close") |> render_click()
      send(names, :go_on)
      render_async(view)
      refute has_element?(view, "h1", "Ledger")

      view |> element("#find-open") |> render_click()
      assert_receive {:symbols_wait, names}
      view |> form("#find-form", q: "ledger") |> render_submit()
      send(names, :go_on)
      assert_patch(view, "/next/code/Ledger")
    end
  end

  describe "an Observer" do
    test "sees everything and is offered nothing it may not do", %{observer: conn} do
      Stub.seed_change_row(row([]))
      view = open(conn, @increment)
      assert code(view) != []
      assert has_element?(view, ".bar", "Look only")
      refute has_element?(view, "#open-method button")
      refute has_element?(view, "button", "New method")
      refute has_element?(view, "button", "New class")
      refute has_element?(view, ".title button")
      refute has_element?(view, "#print-form")

      view |> element(".tab", "Changes") |> render_click()
      assert has_element?(view, ".change")
      refute has_element?(view, "button", "Save to disk")
      refute has_element?(view, "button", "Undo")
      refute has_element?(view, "#run-tests")
    end

    test "sees what changed in a file and the commits, but discards nothing", %{observer: conn} do
      git_file("src/counter.bt", :unmodified, :modified)
      view = open(conn, "/next/changes")
      refute has_element?(view, "button", "Discard")
      view |> element("button", "What changed in src/counter.bt") |> render_click()
      assert has_element?(view, ".shown")
      view |> element("button", "Commits before this") |> render_click()

      git_change("one", "v1")
      render_hook(view, "ask_discard_file", %{"path" => "src/counter.bt"})
      render_hook(view, "discard_file", %{})
      assert has_element?(view, ".trouble")
      refute {:git_revert_file, "src/counter.bt", "v1"} in Stub.calls()
    end

    test "is refused when it asks anyway", %{observer: conn} do
      Stub.seed_change_row(row([]))
      view = open(conn, @increment)
      render_hook(view, "edit", %{"what" => "method"})
      refute has_element?(view, "form.edit")

      render_hook(view, "structure", %{"what" => "new-class"})
      refute has_element?(view, "#structure-form")

      method = %{"class" => "Counter", "side" => "instance", "selector" => "increment"}
      render_hook(view, "remove", Map.put(method, "what", "method"))
      assert has_element?(view, "#open-method .trouble")
      render_hook(view, "remove", %{"what" => "class", "class" => "Counter"})
      refute Enum.any?(Stub.calls(), &(elem(&1, 0) in [:remove_method, :remove_class]))

      render_hook(view, "print", %{"code" => "3 + 4"})
      render_async(view)
      view |> element(".tab", "Changes") |> render_click()
      render_hook(view, "save", %{})
      assert has_element?(view, ".trouble")
      render_hook(view, "undo", %{"key" => "Counter instance increment"})
      assert has_element?(view, ".change", "Counter » increment")

      refute Enum.any?(Stub.calls(), &(elem(&1, 0) in [:eval, :revert]))
      assert Stub.last_flush_opts() == nil
    end
  end

  test "an event with parts missing changes nothing", %{conn: conn} do
    view = open(conn, "/next")

    for event <-
          ~w(print work_try run_test_class send accept find_search commit structure structure_typed structure_submit remove nonsense),
        do: render_hook(view, event)

    assert has_element?(view, "h1", "Counter")
  end
end
