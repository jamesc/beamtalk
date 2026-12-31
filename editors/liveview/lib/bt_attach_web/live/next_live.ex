# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.NextLive do
  @moduledoc """
  The IDE's screens, at `/next` (ADR 0169), which `/` leads to: four views (Code,
  Objects, Changes and Tests) that work like pages in a browser.

  Every place has an address (`BtAttachWeb.Live.Next.Paths`) and
  `handle_params/3` is the one thing that decides what is on the page, so back,
  forward, reload and a pasted link all work. The views themselves are in
  `BtAttachWeb.Live.Next.*`; this module holds the session, the live updates and
  the event names.

  The workspace session is this tab's own (`BtAttachWeb.Live.WorkspaceSession`), and every read and write goes through
  `BtAttach.Facade`, which refuses what the signed-in role may not do.
  """

  use BtAttachWeb, :live_view

  require Logger

  import BtAttachWeb.Live.Next.Components

  alias BtAttach.Agent.Turns
  alias BtAttach.Facade
  alias BtAttach.Workspace
  alias BtAttachWeb.Live.EditorHelp
  alias BtAttachWeb.Live.Evaluation
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.Next.About
  alias BtAttachWeb.Live.Next.Agent
  alias BtAttachWeb.Live.Next.Aliases
  alias BtAttachWeb.Live.Next.Branch
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.ClassList
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Commands
  alias BtAttachWeb.Live.Next.Crashes
  alias BtAttachWeb.Live.Next.Files
  alias BtAttachWeb.Live.Next.Find
  alias BtAttachWeb.Live.Next.Home
  alias BtAttachWeb.Live.Next.Native
  alias BtAttachWeb.Live.Next.Near
  alias BtAttachWeb.Live.Next.Objects
  alias BtAttachWeb.Live.Next.Packages
  alias BtAttachWeb.Live.Next.Panel
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.Running
  alias BtAttachWeb.Live.Next.ProjectApplication
  alias BtAttachWeb.Live.Next.Review
  alias BtAttachWeb.Live.Next.Settings
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.Next.Structure
  alias BtAttachWeb.Live.Next.TestFiles
  alias BtAttachWeb.Live.Next.Tests
  alias BtAttachWeb.Live.Next.Texts
  alias BtAttachWeb.Live.Next.Workspace, as: Work
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.TestRuns
  alias BtAttachWeb.Live.Warnings
  alias BtAttachWeb.Live.WorkspaceSession

  # How long a burst of class loads is collected before the page is read again.
  @code_refresh_ms 150

  @view_of %{
    home: :code,
    class: :code,
    method: :code,
    erlang: :code,
    module: :code,
    alias: :code,
    package: :code,
    text: :code,
    file: :code,
    uses: :code,
    objects: :objects,
    object: :objects,
    transcript: :objects,
    changes: :changes,
    # Not `:settings` and `:tests`: the view is a class of the page's body, and those are
    # classes already.
    settings: :setup,
    tests: :testing,
    test_class: :testing
  }

  @new_session "Connected again, to a new session: names you gave to objects are gone."

  # ── The session ─────────────────────────────────────────────────────────────

  @impl true
  def mount(_params, _session, socket) do
    socket =
      assign(socket,
        page_title: "Beamtalk",
        view: :code,
        place: :home,
        home: nil,
        params: %{},
        attached: false,
        attach_error: nil,
        # Whether nothing answered there, so that starting the project helps.
        gone: false,
        lost: false,
        # The timer of the next try to connect, and what to say once it worked.
        looking: nil,
        back: nil,
        token: nil,
        session_id: nil,
        session_pid: nil,
        list_open: false,
        # The address without what follows a `?`, and whether the page there is closed.
        path: nil,
        address: nil,
        closed: false,
        code_stale: false,
        loading: false,
        synced: false,
        running: nil
      )
      |> assign(Work.init_assigns())
      |> assign(Code.init_assigns())
      |> assign(Objects.init_assigns())
      |> assign(Crashes.init_assigns())
      |> assign(Changes.init_assigns())
      |> assign(Files.init_assigns())
      |> assign(Branch.init_assigns())
      |> assign(Find.init_assigns())
      |> assign(Structure.init_assigns())
      |> assign(Tests.init_assigns())
      |> assign(TestFiles.init_assigns())
      |> assign(Agent.init_assigns())
      |> assign(Settings.init_assigns())
      |> assign(Home.init_assigns())
      |> assign(ProjectApplication.init_assigns())

    if connected?(socket),
      do:
        {:ok,
         socket
         |> assign(:token, WorkspaceSession.token(socket))
         |> Work.restore_open()
         |> Code.restore_drafts()
         |> Home.restore()
         |> Agent.follow()
         |> attach()},
      else: {:ok, socket}
  end

  # `tries` counts the tries without a click since the running system went away.
  defp attach(socket, tries \\ 0) do
    with {:ok, session_id, pid, _origin} <- WorkspaceSession.acquire(socket),
         :ok <- subscribe(socket, pid) do
      WorkspaceSession.attach_client(pid)

      socket
      |> assign(attached: true, attach_error: nil, lost: false, synced: false)
      |> assign(session_id: session_id, session_pid: pid, watched: nil)
      |> WorkspaceSession.monitor(pid)
      # A run that the lost session started must not report to this one.
      |> TestRuns.stop_for_rebind()
      |> Tests.forget()
      |> Work.resume()
      |> Code.load_rows()
      |> TestFiles.read()
      |> Changes.load()
      |> Changes.load_findings()
      |> Crashes.load()
      |> ProjectApplication.load()
    else
      failure -> socket |> assign(:attached, false) |> failed(failure) |> look_again(tries)
    end
  end

  # What the banner says to whoever points at it.
  defp lost_detail(lost, error) do
    names = if lost, do: "Names you gave to objects may be gone."
    [error, names] |> Enum.reject(&is_nil/1) |> Enum.join(" ")
  end

  defp failed(socket, {:error, kind, message}),
    do: assign(socket, attach_error: message, gone: kind == :gone)

  @longest_wait 30_000

  # Try again by itself, less and less often: a project that stays stopped is asked
  # twice a minute.
  defp look_again(socket, tries) do
    if socket.assigns.looking, do: Process.cancel_timer(socket.assigns.looking)
    first = Application.get_env(:bt_attach, :look_again_ms, 2_000)
    wait = min(first * Integer.pow(2, min(tries, 10)), max(first, @longest_wait))
    assign(socket, :looking, Process.send_after(self(), {:look_again, tries + 1}, wait))
  end

  # The names and the transcript are half of the Objects view, so without them
  # there is no page; a missed push about classes or callers only leaves the page to
  # be read again on the next visit.
  defp subscribe(socket, pid) do
    ctx = RequestContext.build(socket)

    with :ok <- Facade.dispatch(:subscribe_transcript, %{pid: self()}, ctx),
         :ok <- Facade.dispatch(:subscribe_bindings, %{pid: self()}, ctx) do
      Facade.dispatch(:subscribe_classes, %{pid: self()}, ctx)
      Facade.dispatch(:subscribe_reload_check, %{pid: self()}, ctx)
      :ok
    else
      other ->
        WorkspaceSession.abandon(socket.assigns.token, pid)
        {:error, :session, WorkspaceSession.subscribe_error(other)}
    end
  end

  @impl true
  def terminate(_reason, %{assigns: %{attached: true} = assigns}),
    do: WorkspaceSession.leave(assigns.token, assigns.session_pid, assigns.watched)

  def terminate(_reason, _socket), do: :ok

  # ── Places ──────────────────────────────────────────────────────────────────

  @closed "?page=closed"

  @impl true
  # What was a page of its own, and is in the list of the Inspector now (BT-7572).
  def handle_params(_params, _uri, %{assigns: %{live_action: :processes}} = socket),
    do: {:noreply, push_patch(socket, to: Paths.objects(), replace: true)}

  # `?page=closed` is the same place without its page, so Back brings the page back and a
  # reload keeps it closed. Nothing on the page is read again or given up.
  def handle_params(params, uri, socket) do
    {closed, params} = Map.pop(params, "page")
    %{path: path, query: query} = URI.parse(uri)
    a = socket.assigns
    only? = a.path == path and a.closed != (closed == "closed")
    address = if query, do: "#{path}?#{query}", else: path
    socket = assign(socket, path: path, address: address, closed: closed == "closed")
    # What lies over the page goes all the same.
    if only?,
      do: {:noreply, socket |> assign(:list_open, false) |> Find.close()},
      else: go_to(params, socket)
  end

  defp go_to(params, socket) do
    place = socket.assigns.live_action

    socket =
      assign(socket,
        place: place,
        view: Map.fetch!(@view_of, place),
        params: params,
        list_open: false
      )

    {:noreply,
     socket
     |> Find.close()
     |> Structure.close()
     |> Crashes.look()
     |> clear_unread()
     # Also without the project: what is set here isn't the project's.
     |> settings(place)
     |> Code.forget_package()
     |> read()
     |> Home.keep()
     |> Code.leave_note()
     |> Tests.leave()
     |> Changes.leave()}
  end

  # Without a session nothing can be read, and what the last place showed must not
  # stand under the address of this one.
  defp clear_unread(%{assigns: %{attached: true}} = socket), do: socket

  defp clear_unread(socket),
    do:
      assign(socket,
        page: nil,
        method: nil,
        erlang: nil,
        alias: nil,
        package: nil,
        text: nil,
        uses: nil,
        object: nil
      )

  defp settings(socket, :settings), do: socket |> Settings.show() |> title("Settings")
  defp settings(socket, _place), do: Settings.leave(socket)

  # Read what the current place shows. Called again whenever the image changed.
  defp read(%{assigns: %{attached: false}} = socket), do: socket

  defp read(%{assigns: %{place: place, params: params}} = socket) do
    socket = if place == :object, do: socket, else: Objects.leave(socket)
    socket = if place in [:erlang, :module], do: socket, else: assign(socket, :erlang, nil)
    socket = if place == :alias, do: socket, else: assign(socket, :alias, nil)
    socket = if place in [:home, :package], do: socket, else: assign(socket, :package, nil)
    socket = if place in [:text, :file], do: socket, else: assign(socket, :text, nil)

    socket =
      if @view_of[place] == :objects,
        do: socket |> Objects.load() |> Crashes.load(),
        else: socket

    socket = socket |> read(place, params) |> Code.leave_editor() |> Structure.leave()
    TestFiles.follow(socket, Code.tests_state(socket.assigns))
  end

  defp read(%{assigns: %{project: %{name: name}}} = socket, :home, _params),
    do: read(socket, :package, %{"name" => name})

  # Without a project `/next` keeps the class it opened on: another class being loaded is no reason
  # to move the reader, nor to bring Back somewhere else.
  defp read(%{assigns: %{rows: rows, home: home}} = socket, :home, _params) do
    class =
      if Enum.any?(rows, &(&1["name"] == home)), do: home, else: Code.first_class(rows)

    socket = assign(socket, home: class, package: nil)

    if class,
      do: read(socket, :class, %{"class" => class}),
      else: socket |> assign(page: nil, method: nil, uses: nil) |> title("Code")
  end

  defp read(socket, :class, %{"class" => class}),
    do: socket |> Code.show_class(class) |> title(class)

  defp read(socket, :method, %{"class" => class, "side" => side, "selector" => selector}) do
    side = if side == "class", do: "class", else: "instance"
    socket |> Code.show_class(class, {side, selector}) |> title("#{class} » #{selector}")
  end

  defp read(socket, :erlang, %{"class" => class} = params) do
    method =
      with %{"side" => side, "selector" => selector} <- params,
           do: {if(side == "class", do: "class", else: "instance"), selector},
           else: (_ -> nil)

    socket |> Native.show_file(class, method) |> Code.reveal(class) |> title("#{class} in Erlang")
  end

  defp read(socket, :module, %{"module" => module}),
    do: socket |> Native.show_module(module) |> title(module)

  defp read(socket, :alias, %{"name" => name}),
    do: socket |> Aliases.show(name) |> title(name)

  defp read(socket, :package, %{"name" => name}) do
    socket = socket |> Packages.show(name) |> title(name)
    if Home.own?(socket.assigns.project, name), do: Home.count(socket), else: socket
  end

  defp read(socket, :text, %{"name" => name}),
    do: socket |> Texts.show(name) |> title(name)

  defp read(socket, :file, %{"path" => parts}) do
    path = Enum.join(parts, "/")
    socket |> Texts.show_file(path) |> title(path)
  end

  defp read(socket, :uses, %{"selector" => selector}),
    do: socket |> Code.show_uses(selector) |> title(selector)

  defp read(socket, :tests, _params),
    do:
      socket
      |> assign(page: nil, method: nil, uses: nil)
      |> TestFiles.look_for_load()
      |> title("Tests")

  defp read(socket, :test_class, %{"class" => class}),
    do: socket |> read(:tests, %{}) |> title("Tests of #{class}")

  defp read(socket, :object, %{"path" => [_ | _] = path}),
    do: read_object(socket, path, Objects.by_name(socket.assigns, path))

  defp read(socket, :settings, _params), do: socket

  defp read(socket, :transcript, _params),
    do: socket |> Objects.follow() |> title("Transcript")

  defp read(socket, :changes, _params),
    do:
      socket
      |> Changes.load()
      |> Changes.load_findings()
      |> Changes.load_autoflush()
      |> Changes.load_git()
      |> title("Changes")

  defp read(socket, _objects, _params),
    do: socket |> Objects.follow() |> title("Inspector")

  # An actor with a name has one page, whichever way it was opened.
  defp read_object(socket, path, path),
    do: socket |> Objects.show(path) |> Objects.follow() |> title(List.last(path))

  defp read_object(socket, _path, named),
    do:
      push_patch(socket,
        to: Paths.object(named) <> if(socket.assigns.closed, do: @closed, else: ""),
        replace: true
      )

  # No name looks like the sign of a waiting agent, which begins with a dot (`agent_waits.js`).
  defp title(socket, title), do: assign(socket, :page_title, String.replace(title, "●", ""))

  # ── Events ──────────────────────────────────────────────────────────────────

  @impl true
  # The page may have connected by itself meanwhile.
  def handle_event("reconnect", _params, %{assigns: %{attached: true}} = socket),
    do: {:noreply, socket}

  def handle_event("reconnect", _params, socket), do: {:noreply, back(socket, 0)}
  def handle_event("back_seen", _params, socket), do: {:noreply, assign(socket, :back, nil)}

  def handle_event("start_application", _params, %{assigns: %{role: :owner}} = socket),
    do: {:noreply, ProjectApplication.start(socket)}

  def handle_event("toggle_list", _params, socket),
    do: {:noreply, update(socket, :list_open, &(not &1))}

  # Code

  def handle_event("filter_classes", %{"q" => q}, socket) when is_binary(q) do
    # Once when a search begins, not again with every key when it can't be read.
    begins = String.trim(q) != "" and String.trim(socket.assigns.class_filter) == ""
    socket = if begins, do: Code.retry_others(socket), else: socket
    {:noreply, assign(socket, :class_filter, q)}
  end

  def handle_event("class_order", %{"order" => order}, socket)
      when order in ["folders", "tree", "az"],
      do: {:noreply, assign(socket, :class_order, order)}

  def handle_event("toggle_group", %{"key" => key}, socket) when is_binary(key),
    do: {:noreply, Code.toggle_group(socket, key)}

  def handle_event("filter_methods", %{"q" => q}, socket) when is_binary(q),
    do: {:noreply, assign(socket, :method_filter, q)}

  def handle_event("inherited", %{"on" => on}, socket),
    do: {:noreply, Code.toggle_inherited(socket, on == "true")}

  def handle_event("filter_uses", %{"q" => q}, socket) when is_binary(q),
    do: {:noreply, assign(socket, :uses_filter, q)}

  def handle_event("edit", %{"what" => what}, %{assigns: %{role: :owner}} = socket),
    do: {:noreply, Code.edit(socket, what)}

  def handle_event("draft", %{"source" => source}, socket),
    do: {:noreply, Code.keep_draft(socket, source)}

  # What was typed while the page had no connection.
  # The answer lets the browser tab forget its copy.
  def handle_event("draft_kept", draft, %{assigns: %{role: :owner}} = socket),
    do: {:reply, %{}, Code.take_draft(socket, draft)}

  def handle_event("discard_draft", %{"key" => key}, socket) when is_binary(key),
    do: {:noreply, Code.discard_draft(socket, key)}

  def handle_event("cancel_edit", _params, socket), do: {:noreply, Code.cancel_edit(socket)}

  def handle_event("accept", %{"source" => source} = params, socket) do
    case Code.accept(socket, source, params["over"]) do
      {:saved, class, side, selector, socket} ->
        {:noreply,
         socket
         |> Code.load_rows()
         |> Changes.load()
         |> push_patch(to: Code.place(class, side, selector))}

      {:refused, socket} ->
        {:noreply, socket}
    end
  end

  # Classes and methods as such: a new class, another name, or gone.

  def handle_event("structure", %{"what" => what}, %{assigns: %{role: :owner}} = socket),
    do: {:noreply, socket |> assign(:list_open, false) |> Structure.open(what) |> page_back()}

  def handle_event("structure_close", _params, socket), do: {:noreply, Structure.close(socket)}

  def handle_event("structure_typed", params, socket),
    do: {:noreply, Structure.typed(socket, params)}

  def handle_event("structure_submit", params, socket),
    do: socket |> Structure.submit(params) |> go()

  def handle_event("remove", %{"what" => _} = params, socket),
    do: socket |> Structure.remove(params) |> go()

  # The code editor asks for completions, hovers and squiggles under these names.
  # The handler finds the class that `self` means in `:tabs`, by the editor's tab
  # id: here there is one editor, whose class the open edit names.
  def handle_event(event, params, socket) when event in ["complete", "hover", "diagnostics"] do
    # A command such as `:help Counter` is not code, so nothing is wrong with it.
    case {event, command?(params)} do
      {"diagnostics", true} -> {:reply, %{"diagnostics" => []}, socket}
      {"complete", true} -> complete_command(params, socket)
      _ -> editor_event(event, params, socket)
    end
  end

  # ⌘-click in the editor: the class, or everything that has the selector.
  def handle_event("goto_definition", %{"token" => token} = params, socket)
      when is_binary(token) do
    if Enum.any?(socket.assigns.rows, &(&1["name"] == token)) do
      {:noreply, push_patch(socket, to: Paths.class(token))}
    else
      case EditorHelp.selector(socket, token, params) do
        nil -> {:noreply, socket}
        selector -> {:noreply, push_patch(socket, to: Paths.uses(selector))}
      end
    end
  end

  # Go to anything

  def handle_event("find", _params, %{assigns: %{attached: true}} = socket),
    do: {:noreply, Find.open(socket)}

  def handle_event("find_close", _params, socket), do: {:noreply, Find.close(socket)}

  def handle_event("find_search", %{"q" => q}, socket) when is_binary(q),
    do: {:noreply, Find.search(socket, q)}

  def handle_event("find_go", %{"q" => q}, socket) when is_binary(q) do
    {to, socket} = Find.enter(socket, q)
    {:noreply, if(to, do: push_patch(socket, to: to), else: socket)}
  end

  # Objects

  def handle_event("load_project", _params, socket),
    do:
      {:noreply,
       socket
       |> run(:load, "Workspace sync")
       |> then(&assign(&1, :loading, &1.assigns.running == :load))}

  # `enter` is there when the Enter key sent the text, and only then an unfinished
  # one gets a new line instead: Ctrl-Enter and the button always run.
  def handle_event("print", %{"code" => code} = params, %{assigns: %{running: running}} = socket)
      when is_binary(code) do
    if params["enter"] == "true" and unfinished?(socket, code) do
      {:noreply, push_event(socket, "work_newline", %{})}
    else
      case run(socket, :print, code) do
        # Nothing to run, or something runs already.
        %{assigns: %{running: ^running}} = socket -> {:noreply, socket}
        socket -> {:noreply, push_event(socket, "work_set", %{text: ""})}
      end
    end
  end

  def handle_event("work_fold", _params, socket),
    do: {:noreply, Work.open(socket, not socket.assigns.work_open)}

  def handle_event("work_show", _params, socket), do: {:noreply, Work.open(socket, true)}

  def handle_event("page_close", _params, %{assigns: a} = socket) do
    if work?(a.attached, a.role) and not shut?(a) do
      socket = socket |> Work.open(true) |> push_event("page_closed", %{})
      # With the panel folded, the address can say so already. Going there again would read
      # the place anew, and give up a form that is open.
      {:noreply, if(a.closed, do: socket, else: push_patch(socket, to: a.path <> @closed))}
    else
      {:noreply, socket}
    end
  end

  def handle_event("box", %{"mode" => mode}, socket) when mode in ["run", "ask"],
    do: {:noreply, Panel.box(socket, String.to_existing_atom(mode), move: true)}

  def handle_event("box_switch", _params, socket),
    do: {:noreply, Panel.box(socket, Panel.other(socket), move: true)}

  # Code of the conversation, in the person's own session. The text in the box stays.
  def handle_event("run_said", %{"id" => id}, socket) do
    case Agent.code_of(socket.assigns, id) do
      nil -> {:noreply, socket}
      code -> {:noreply, socket |> run(:print, code) |> Panel.box(:run)}
    end
  end

  # The panel opens for it, and what it is about must not go because of that.
  def handle_event("agent_about", params, socket) do
    socket = if shut?(socket.assigns), do: socket, else: page_back(socket)
    {:noreply, Agent.event(socket, "about", params)}
  end

  def handle_event("agent_" <> event, params, socket),
    do: {:noreply, Agent.event(socket, event, params)}

  def handle_event("settings", _params, socket),
    do: {:noreply, push_patch(socket, to: Paths.settings())}

  def handle_event("settings_" <> event, params, socket),
    do: {:noreply, Settings.event(socket, event, params)}

  def handle_event("work_clear", _params, socket),
    do: {:noreply, Work.clear(socket)}

  def handle_event("work_unfold", %{"id" => id}, socket),
    do: {:noreply, Work.unfold(socket, id)}

  def handle_event("work_again", %{"id" => id}, socket) do
    case Enum.find(socket.assigns.entries, &(to_string(&1.id) == id)) do
      nil ->
        {:noreply, socket}

      entry ->
        {:noreply, socket |> Panel.box(:run) |> push_event("work_set", %{text: Work.text(entry)})}
    end
  end

  # A near name of an error: what was run, with that name, to be run or changed.
  def handle_event("work_near", %{"id" => id, "name" => name}, socket) do
    with %{near: near} = entry <- Enum.find(socket.assigns.entries, &(to_string(&1.id) == id)),
         %{code: code} <- Enum.find(near, &(&1.name == name)) do
      text = Work.text(%{entry | code: code})
      {:noreply, socket |> Panel.box(:run) |> push_event("work_set", %{text: text})}
    else
      _ -> {:noreply, socket}
    end
  end

  # An example of the documentation: it is put into the box, and never run.
  def handle_event("work_try", %{"code" => code}, socket) when is_binary(code) do
    if work?(socket.assigns.attached, socket.assigns.role),
      do:
        {:noreply,
         socket
         |> Panel.box(:run)
         |> push_event("work_add", %{text: code})},
      else: {:noreply, socket}
  end

  def handle_event("send", %{"message" => message}, socket) when is_binary(message) do
    case socket.assigns.object do
      %{gone: false, path: path, term: term, receiver: receiver} ->
        if String.trim(message) == "",
          do: {:noreply, socket},
          else:
            {:noreply,
             run(socket, {:send, path, message, term}, "#{receiver || "self"} #{message}")}

      _ ->
        {:noreply, socket}
    end
  end

  def handle_event("keep_answer", _params, %{assigns: %{role: :owner}} = socket),
    do: {:noreply, Objects.keep_answer(socket)}

  def handle_event("name_object", %{"name" => name}, %{assigns: %{role: :owner}} = socket)
      when is_binary(name),
      do: {:noreply, Objects.name_object(socket, name)}

  def handle_event("replace_name", _params, %{assigns: %{role: :owner}} = socket),
    do: {:noreply, Objects.replace_name(socket)}

  def handle_event("stop", _params, %{assigns: %{running: running, session_pid: pid}} = socket)
      when running != nil and is_pid(pid) do
    # Also said while the text is split and between two statements, when there is
    # nothing to interrupt.
    socket = assign(socket, :work_stopped, true)

    ctx = RequestContext.build(socket)

    # Files that a command loads, and its tests, do not run in the session.
    cancelled =
      if load = socket.assigns.work_load,
        do: Facade.dispatch(:cancel_tests, %{run: load}, ctx),
        else: {:ok, 0}

    interrupted = Facade.dispatch(:interrupt, %{session_pid: pid}, ctx)

    # What was not stopped goes on, so it is said, and Stop is still there to press again.
    case if(match?({:ok, _}, cancelled), do: interrupted, else: cancelled) do
      :ok ->
        {:noreply, socket}

      other ->
        socket
        |> Work.add(%{code: "", error: Code.error_text(other)}, [])
        |> Work.pending(socket.assigns.pending, socket.assigns.pending_rest)
        |> then(&{:noreply, &1})
    end
  end

  def handle_event("ask_stop_object", _params, socket), do: {:noreply, Objects.ask_stop(socket)}
  def handle_event("keep_object", _params, socket), do: {:noreply, Objects.keep(socket)}
  def handle_event("stop_object", _params, socket), do: {:noreply, Objects.stop(socket)}

  def handle_event("system_processes", _params, %{assigns: %{role: :owner}} = socket),
    do: {:noreply, Objects.toggle_system(socket)}

  def handle_event("find_running", %{"q" => q}, socket) when is_binary(q),
    do: {:noreply, Objects.find(socket, q)}

  def handle_event("toggle_running", %{"key" => key}, socket) when is_binary(key),
    do: {:noreply, Objects.toggle(socket, key)}

  def handle_event("clear_transcript", _params, socket),
    do: {:noreply, assign(socket, :transcript, [])}

  # Changes

  def handle_event("toggle_change", %{"key" => key}, socket) when is_binary(key),
    do: {:noreply, Changes.toggle(socket, key)}

  def handle_event("save", _params, socket), do: {:noreply, Changes.save(socket)}

  def handle_event("save_confirmed", %{"key" => key}, socket),
    do: {:noreply, Changes.save_confirmed(socket, key)}

  def handle_event("fold_changes", _params, %{assigns: assigns} = socket) do
    keys = assigns.changes |> Review.sort(assigns.rows) |> Review.keys()
    {:noreply, Changes.fold_all(socket, keys)}
  end

  def handle_event("undo", %{"key" => key}, socket), do: {:noreply, Changes.undo(socket, key)}

  # It also writes into the owner's conversation, which the workspace knows nothing of.
  def handle_event("undo_turn", %{"turn" => turn}, %{assigns: %{role: :owner}} = socket)
      when is_binary(turn),
      do: {:noreply, Changes.undo_shown(socket, turn)}

  def handle_event("undo_agent", _params, socket), do: {:noreply, Changes.undo_agent(socket)}

  def handle_event("put_back", _params, %{assigns: %{role: :owner}} = socket),
    do: {:noreply, Changes.put_back_shown(socket)}

  def handle_event("show_file", %{"path" => path}, socket) when is_binary(path),
    do: {:noreply, Files.toggle(socket, path)}

  def handle_event("ask_discard_file", %{"path" => path}, socket) when is_binary(path),
    do: {:noreply, Files.ask_discard(socket, path)}

  def handle_event("keep_file", _params, socket), do: {:noreply, Files.keep(socket)}
  def handle_event("discard_file", _params, socket), do: {:noreply, Files.discard(socket)}

  def handle_event("commits", _params, socket), do: {:noreply, Files.toggle_commits(socket)}

  def handle_event("toggle_file", %{"path" => path}, socket) when is_binary(path),
    do: {:noreply, Changes.toggle_file(socket, path)}

  def handle_event("commit", %{"message" => message}, socket) when is_binary(message),
    do: {:noreply, Changes.commit(socket, message)}

  def handle_event("new_branch", _params, socket), do: {:noreply, Branch.ask(socket)}

  def handle_event("push_branch", params, socket),
    do: {:noreply, Branch.push(socket, params["branch"])}

  def handle_event("push_main", params, socket),
    do: {:noreply, Branch.push(socket, params["branch"], true)}

  def handle_event("keep_push", _params, socket), do: {:noreply, Branch.keep(socket)}
  def handle_event("keep_branch", _params, socket), do: {:noreply, Branch.cancel(socket)}
  def handle_event("look_at_branch", _params, socket), do: {:noreply, Branch.look(socket)}

  def handle_event("make_branch", %{"name" => name}, socket) when is_binary(name),
    do: {:noreply, Branch.make(socket, name)}

  # Tests

  def handle_event("run_tests", _params, socket), do: Tests.start(socket, :all)
  def handle_event("run_failed_tests", _params, socket), do: Tests.start(socket, :failed)
  def handle_event("load_tests", _params, socket), do: Tests.load_files(socket)
  def handle_event("run_tests_asked", _params, socket), do: Tests.start_asked(socket)
  def handle_event("keep_tests", _params, socket), do: {:noreply, Tests.keep(socket)}

  def handle_event("run_test_class", %{"class" => class}, socket) when is_binary(class),
    do: Tests.start(socket, class)

  def handle_event("tests_stop", _params, socket), do: Tests.stop(socket)

  def handle_event("filter_tests", %{"q" => q}, socket) when is_binary(q),
    do: {:noreply, assign(socket, :test_filter, q)}

  def handle_event("toggle_tests", %{"key" => key}, socket) when is_binary(key),
    do: {:noreply, Tests.toggle(socket, key)}

  # A message with parts missing or of another kind: ignored, not a crash.
  def handle_event(_event, _params, socket), do: {:noreply, socket}

  defp go({:ok, to, socket}), do: {:noreply, push_patch(socket, to: to)}
  defp go({:refused, socket}), do: {:noreply, socket}

  # ── Running code ────────────────────────────────────────────────────────────
  #
  # One evaluation at a time, off this process, so the page stays usable while it
  # runs and Stop can reach it. What was typed in the Workspace panel runs one
  # statement after the other, each with a result of its own, up to the first that
  # fails.

  defp run(%{assigns: %{running: nil, session_pid: pid}} = socket, kind, code) when is_pid(pid) do
    if String.trim(code) == "" do
      socket
    else
      ctx = RequestContext.build(socket)
      socket = socket |> assign(:running, kind) |> Crashes.ran(where(kind))

      if kind == :print,
        do:
          socket
          |> Work.start(code)
          |> start_async(:run, fn -> {:statements, statements(pid, code, ctx)} end),
        else: start_async(socket, :run, fn -> evaluate(pid, kind, code, ctx) end)
    end
  end

  defp run(socket, _kind, _code), do: socket

  defp where({:send, _path, _message, _term}), do: :send
  defp where(kind), do: kind

  # The next of the statements that were typed together.
  defp run_next(%{assigns: %{session_pid: pid}} = socket, [code | rest]) do
    socket = Work.pending(socket, code, rest)
    ctx = RequestContext.build(socket)

    if Work.taken?(socket),
      do: not_run(socket, "Did not run: the session went on in another page."),
      else:
        socket
        |> Crashes.ran(:print)
        |> start_async(:run, fn -> evaluate(pid, :print, code, ctx) end)
  end

  # End the row of statements before the pending one.
  defp not_run(%{assigns: %{pending: code, pending_rest: rest}} = socket, why),
    do: socket |> Work.add(%{code: code, error: why}, rest) |> ran()

  # A command is no code, and what a workspace cannot tell runs as it is written.
  defp unfinished?(%{assigns: %{session_pid: pid}} = socket, code) do
    is_pid(pid) and String.trim(code) != "" and not Commands.command?(code) and
      Facade.dispatch(
        :input_finished,
        %{session_pid: pid, code: code},
        RequestContext.build(socket)
      ) == {:ok, false}
  end

  # A workspace that cannot tell runs the text as one piece. A command is no code.
  defp statements(pid, code, ctx) do
    case not Commands.command?(code) and
           Facade.dispatch(:statements, %{session_pid: pid, code: code}, ctx) do
      {:ok, [_ | _] = statements} -> statements
      _ -> [code]
    end
  end

  defp evaluate(pid, kind, code, ctx) do
    if kind == :print and Commands.command?(code),
      do: {:command, Commands.ask(pid, code, ctx)},
      else: evaluate_code(pid, kind, code, ctx)
  end

  defp evaluate_code(pid, kind, code, ctx) do
    case answer(pid, kind, code, ctx) do
      # Every file of the project is loaded, which only a sync can say.
      {:ok, %{errors: [], unchangedCount: _} = term, output, warnings} when kind == :load ->
        {:synced, {code, {:ok, Workspace.render_term(term)}, output, warnings}}

      {:ok, term, output, warnings} ->
        {{code, Work.object(term, code), term}, {:ok, Workspace.render_term(term)}, output,
         warnings}

      {:error, _reason, output, warnings} = error ->
        {{:failed, code, Near.offers(code, error)},
         {:error, FacadeError.render_eval_error(error)}, output, warnings}

      other ->
        {code, {:error, Code.error_text(other)}, nil, []}
    end
  end

  # A load goes on when the page stopped waiting: stopped half way, it would leave some
  # classes new and others old, and the next one would begin again from the start.
  defp answer(pid, :load, code, ctx),
    do: Facade.dispatch(:eval, %{session_pid: pid, code: code}, ctx)

  # `code` has the name of the object in front, or `self` if it has none.
  defp answer(pid, {:send, _path, message, term}, code, ctx) do
    case Evaluation.send_to(pid, term, message, ctx) do
      {:error, :workspace_too_old, _, _} = error ->
        if String.starts_with?(code, "self "), do: error, else: Evaluation.run(pid, code, ctx)

      answer ->
        answer
    end
  end

  defp answer(pid, _kind, code, ctx), do: Evaluation.run(pid, code, ctx)

  @impl true
  def handle_async(:look, _result, %{assigns: %{attached: true}} = socket),
    do: {:noreply, socket}

  def handle_async(:look, {:ok, {tries, :ok}}, socket), do: {:noreply, back(socket, tries)}

  def handle_async(:look, {:ok, {tries, failure}}, socket),
    do: {:noreply, socket |> failed(failure) |> look_again(tries)}

  def handle_async(:look, {:exit, _reason}, socket), do: {:noreply, look_again(socket, 0)}

  def handle_async(:count_git, result, socket), do: {:noreply, Home.counted(socket, result)}
  def handle_async(:look_at_branch, result, socket), do: {:noreply, Branch.looked(socket, result)}
  def handle_async(:push_branch, result, socket), do: {:noreply, Branch.pushed(socket, result)}

  def handle_async(:find_index, result, socket) do
    {to, socket} = Find.loaded(socket, result)
    {:noreply, if(to, do: push_patch(socket, to: to), else: socket)}
  end

  # The session it ran in is gone, and the list says so already.
  def handle_async(:run, _result, %{assigns: %{running: nil}} = socket), do: {:noreply, socket}

  def handle_async(:run, {:ok, {:statements, [code | rest]}}, socket) do
    if socket.assigns.work_stopped,
      do:
        {:noreply,
         socket |> Work.add(%{code: code, error: "Stopped before it ran."}, rest) |> ran()},
      else: {:noreply, run_next(socket, [code | rest])}
  end

  def handle_async(:run, {:ok, {:synced, outcome}}, socket),
    do: handle_async(:run, {:ok, outcome}, assign(socket, :synced, true))

  # One request after the other, so that Stop ends a command between two of them too.
  def handle_async(:run, {:ok, {:command, %{requests: [_ | _]} = state}}, socket) do
    if socket.assigns.work_stopped do
      handle_async(:run, {:ok, {:command, Commands.stopped(state)}}, socket)
    else
      ctx = RequestContext.build(socket)
      load = TestRuns.new_run_id()

      {:noreply,
       socket
       |> assign(work_load: load, work_heard: socket.assigns.test_heard)
       |> start_async(:run, fn -> {:command, Commands.step(state, load, ctx)} end)}
    end
  end

  def handle_async(:run, {:ok, {:command, state}}, socket) do
    socket = if state[:synced], do: assign(socket, :synced, true), else: socket

    # `:test` shows with the others.
    socket =
      case state[:tested] do
        {of, tests} -> Tests.take(socket, of, tests, socket.assigns.work_heard)
        nil -> socket
      end

    listed(socket, Commands.outcome(state), nil)
  end

  def handle_async(:run, {:ok, {ran, result, output, warnings}}, socket) do
    {code, object, answer, near} =
      case ran do
        {:failed, code, near} -> {code, nil, nil, near}
        {code, object, term} -> {code, object, {:ok, term}, []}
        code -> {code, nil, nil, []}
      end

    outcome = %{
      code: code,
      object: object,
      form: with({:ok, term} <- answer, do: Work.form(code, term)),
      value: with({:ok, value} <- result, do: value, else: (_ -> nil)),
      error: with({:error, error} <- result, do: error, else: (_ -> nil)),
      near: near,
      output: if(is_binary(output) and output != "", do: output),
      warnings: Warnings.block(warnings)
    }

    listed(socket, outcome, answer)
  end

  def handle_async(:run, {:exit, reason}, socket) do
    Logger.error("evaluation task crashed: #{inspect(reason)}", domain: [:beamtalk, :liveview])

    {:noreply,
     socket
     |> assign(running: nil, loading: false, work_load: nil)
     |> Work.add(
       %{code: socket.assigns.pending || "", error: "The evaluation ended unexpectedly."},
       socket.assigns.pending_rest
     )}
  end

  def handle_async(:start_application, result, socket),
    do: {:noreply, ProjectApplication.started(socket, result)}

  def handle_async(:test_op, result, socket) do
    {:noreply, socket} = TestRuns.handle_async(:test_op, result, socket)
    {:noreply, Tests.finish(socket)}
  end

  def handle_async(:test_files, result, socket) do
    case TestFiles.took_files(socket, result) do
      {true, %{assigns: %{view: :code}} = socket} -> {:noreply, socket |> Find.again() |> read()}
      {true, socket} -> {:noreply, Find.again(socket)}
      {false, socket} -> {:noreply, socket}
    end
  end

  def handle_async(:test_load, result, socket) do
    case TestFiles.took_load(socket, result) do
      {:ended, load, socket} -> Tests.loaded(socket, load)
      {:goes_on, socket} -> {:noreply, socket}
    end
  end

  # What ran has given `outcome`; the next statement goes on, or nothing runs.
  defp listed(socket, outcome, answer) do
    # Stop or a mistake ends the row of statements.
    rest = socket.assigns.pending_rest
    goes_on? = rest != [] and outcome[:error] == nil and not socket.assigns.work_stopped

    socket =
      case socket.assigns.running do
        {:send, path, message, _term} ->
          if match?(%{path: ^path}, socket.assigns.object),
            do: Objects.sent(socket, outcome, message, answer),
            else: socket

        # Loading the project is not something the person wrote; what is wrong is shown.
        :load when outcome.error == nil and outcome.warnings == nil ->
          socket

        _print ->
          Work.add(socket, outcome, if(goes_on?, do: [], else: rest))
      end
      |> Crashes.ended()

    if goes_on?, do: {:noreply, run_next(socket, rest)}, else: {:noreply, ran(socket)}
  end

  defp ran(socket) do
    socket = assign(socket, running: nil, work_load: nil)
    if socket.assigns.loading, do: loaded(socket), else: after_run(socket)
  end

  # What ran may have changed what is on the page. Changed classes and unsaved
  # changes are announced by the workspace; objects and files are not.
  defp after_run(%{assigns: %{view: :objects}} = socket), do: Objects.refresh(socket)

  defp after_run(%{assigns: %{view: :changes}} = socket),
    do: socket |> Changes.load_autoflush() |> Changes.load_git()

  defp after_run(socket), do: socket

  defp loaded(socket),
    do: socket |> assign(:loading, false) |> Code.load_rows() |> read()

  # ── Live updates ────────────────────────────────────────────────────────────

  @impl true
  def handle_info({:transcript_output, text}, socket),
    do: {:noreply, Objects.transcript(socket, text)}

  def handle_info({:beamtalk_announcement, _ref, :BindingChanged, _handler, event}, socket) do
    if Map.get(event, :sessionId) in [nil, socket.assigns.session_id] do
      # An editor checks its text only when it changes, and a name in it can be known now.
      socket = push_event(socket, "lint_refresh", %{})
      {:noreply, if(socket.assigns.view == :objects, do: Objects.refresh(socket), else: socket)}
    else
      {:noreply, socket}
    end
  end

  # An edit is in the ChangeLog only after its `ClassLoaded`, and an undo or a save
  # may load no class at all, so both kinds of news count (BT-6951).
  def handle_info({:beamtalk_announcement, _ref, change, _handler, event}, socket)
      when change in [:ClassLoaded, :ClassRemoved, :NativeModuleLoaded, :ChangeLogChanged] do
    # A save, for one, changes the ChangeLog and no code.
    socket =
      case change do
        :ChangeLogChanged -> socket
        :NativeModuleLoaded -> Tests.heard(socket, :native, event)
        _class -> Tests.heard(socket, :class, event)
      end

    if socket.assigns.code_stale do
      {:noreply, socket}
    else
      Process.send_after(self(), :next_code, @code_refresh_ms)
      {:noreply, assign(socket, :code_stale, true)}
    end
  end

  # The project's application started, failed to, or is about to (BT-7373).
  def handle_info({:beamtalk_announcement, _ref, :ApplicationChanged, _handler, _event}, socket) do
    socket = ProjectApplication.load(socket)
    {:noreply, if(socket.assigns.view == :objects, do: Objects.refresh(socket), else: socket)}
  end

  # A change was checked against its callers: some may not fit any more, or fit again.
  def handle_info(
        {:beamtalk_announcement, _ref, :ReloadCheckCompleted, _handler, _event},
        socket
      ),
      do: {:noreply, Changes.load_findings(socket)}

  def handle_info({:agent, snapshot}, socket), do: {:noreply, Agent.take(socket, snapshot)}

  def handle_info(:next_code, socket) do
    socket =
      socket
      |> assign(:code_stale, false)
      |> Code.load_rows()
      |> TestFiles.read_files()
      # The classes may come from a load that another page has started.
      |> TestFiles.look_for_load()
      |> Changes.load()
      |> Agent.compare_again()

    case socket.assigns.view do
      :code -> {:noreply, read(socket)}
      # A save made elsewhere takes changes off the list and puts files under Git.
      :changes -> {:noreply, Changes.load_git(socket)}
      _objects_or_tests -> {:noreply, socket}
    end
  end

  # An actor has ended with an error, and may be on the page.
  def handle_info(:beamtalk_crashes_changed, %{assigns: %{attached: true}} = socket) do
    socket = Crashes.changed(socket)
    {:noreply, if(socket.assigns.view == :objects, do: Objects.refresh(socket), else: socket)}
  end

  def handle_info({:ask, :test_files}, socket), do: {:noreply, TestFiles.read_files(socket)}
  def handle_info({:ask, :test_load}, socket), do: {:noreply, TestFiles.read_load(socket)}

  def handle_info({:object_changed, pid, _slots}, socket),
    do: {:noreply, Objects.changed(socket, pid)}

  def handle_info(:next_object, socket), do: {:noreply, Objects.refresh(socket)}
  def handle_info(:next_actors, socket), do: {:noreply, Objects.read_actors(socket)}

  def handle_info({:test_runs_unstopped, _runs} = message, socket),
    do: TestRuns.handle_info(message, socket)

  def handle_info({:DOWN, ref, :process, _pid, _reason}, socket) do
    if ref == socket.assigns[:session_monitor],
      do:
        {:noreply,
         socket
         |> assign(
           attached: false,
           lost: true,
           # Whether the project still answers is known after the next try.
           gone: false,
           attach_error: nil,
           session_pid: nil,
           running: nil,
           loading: false,
           back: nil
         )
         |> Work.lost()
         |> look_again(0)},
      else: {:noreply, socket}
  end

  # The page can be used while the answer is waited for.
  def handle_info({:look_again, tries}, %{assigns: %{attached: false}} = socket),
    do: {:noreply, start_async(socket, :look, fn -> {tries, WorkspaceSession.reachable()} end)}

  def handle_info(_message, socket), do: {:noreply, socket}

  # Connect, and draw the page from what runs now. The session of before may still be
  # there; if not, the names given in it are gone, which the page then says.
  defp back(%{assigns: %{lost: lost, session_id: before}} = socket, tries) do
    socket = attach(socket, tries)

    if socket.assigns.attached do
      new = lost and socket.assigns.session_id != before
      socket |> assign(:back, if(new, do: @new_session)) |> read() |> Home.keep_new()
    else
      socket
    end
  end

  # Only the Workspace panel takes commands, and its box is no tab.
  defp command?(%{"code" => code} = params) when is_binary(code),
    do: params["tab_id"] == nil and Commands.command?(code)

  defp command?(_params), do: false

  defp complete_command(%{"code" => code} = params, socket) do
    case Commands.offer(code, RequestContext.build(socket)) do
      nil -> editor_event("complete", %{params | "code" => Commands.subject(code)}, socket)
      offered -> {:reply, %{"completions" => offered}, socket}
    end
  end

  defp editor_event("complete", params, socket),
    do: {:reply, EditorHelp.complete(socket, params, self_is(socket.assigns, params)), socket}

  defp editor_event("hover", params, socket),
    do: {:reply, EditorHelp.hover(socket, params, self_is(socket.assigns, params)), socket}

  defp editor_event("diagnostics", params, socket),
    do: {:reply, EditorHelp.diagnostics(socket, params), socket}

  # What `self` is where the question comes from: the class of the open edit, or the object
  # on the page.
  defp self_is(%{editing: %{key: {class, side, _}}}, %{"tab_id" => "next"}),
    do: %{class: class, side: side}

  defp self_is(%{object: %{self: %{} = self}}, %{"tab_id" => "object"}), do: self
  defp self_is(_assigns, _params), do: %{}

  # ── For the template ────────────────────────────────────────────────────────

  attr :to, :string, required: true
  attr :on, :boolean, required: true
  slot :inner_block, required: true

  defp tab(assigns) do
    ~H"""
    <.link patch={@to} class={["tab", @on && "on"]} aria-current={@on && "page"}>
      {render_slot(@inner_block)}
    </.link>
    """
  end

  # What was just opened stands on the page.
  defp page_back(%{assigns: %{closed: true, path: path}} = socket),
    do: push_patch(socket, to: path)

  defp page_back(socket), do: socket

  # Whether the page is closed. Without the panel, or with it folded, nothing would be left.
  defp shut?(a), do: a.closed and a.work_open and work?(a.attached, a.role)

  # Whether the Workspace panel is on the page.
  defp work?(attached, role), do: attached and role == :owner

  attr :method, :map, required: true
  attr :editing, :any, required: true
  attr :error, :string, required: true
  attr :note, :string, required: true
  attr :running, :any, required: true
  attr :draft, :boolean, required: true
  attr :behind, :list, required: true, doc: "what `Changes.about/2` says"
  attr :owner, :boolean, required: true
  attr :try, :boolean, required: true, doc: "as of `doc/1`"
  attr :rows, :list, required: true, doc: "as of `doc/1`"
  # The open form when it renames this method, and whether the method can be renamed.
  attr :form, :any, required: true
  attr :structure_error, :any, required: true
  attr :ours, :boolean, required: true
  attr :ask, :boolean, required: true, doc: "whether there is an agent to ask about it"

  # One method, open in place: its comment, its code or the editor, and who has
  # and sends the same name.
  defp method(assigns) do
    ~H"""
    <.doc :if={!@editing} text={@method.doc} try={@try} rows={@rows} methods={@method.see} />
    <.editor :if={@editing} editing={@editing} error={@error} running={@running} />
    <.code
      :if={@method.source && !@editing}
      lines={@method.lines}
      label={"Source of #{@method.class} #{@method.selector}"}
    />
    <p :if={@method.source == nil and @method.error == nil and @method.signature} class="mono">
      {@method.signature}
    </p>
    <p :if={@method.source == nil and @method.error == nil} class="mute">
      {no_source(@method)}
    </p>
    <.behind
      :if={@method.erlang && !@editing}
      erlang={@method.erlang}
      to={Paths.erlang(@method.class, @method.side, @method.selector)}
    />
    <.trouble :if={@method.error}><.words text={@method.error} /></.trouble>
    <p :for={said <- @behind} class="amber lines" phx-no-format><.words text={said} /></p>
    <p :if={@note && !@editing} class="amber lines" role="status" phx-no-format><.words text={@note} /></p>
    <.structure_form :if={@form} form={@form} error={Structure.error(@structure_error, :form)} />
    <.trouble :if={why = Structure.error(@structure_error, :method)}><.words text={why} /></.trouble>
    <div :if={@owner and @method.source != nil and !@editing and !@form} class="line">
      <button type="button" class="btn" phx-click="edit" phx-value-what="method">
        {if @draft, do: "Go on editing", else: "Edit"}
      </button>
      <About.button :if={@ask} method={@method} />
      <span :if={@draft} class="amber small">You typed something here and did not accept it.</span>
      <span :if={@ours} class="end">
        <button type="button" class="link" phx-click="structure" phx-value-what="rename-method">
          Rename
        </button>
        <button
          type="button"
          class="link"
          phx-click="remove"
          phx-value-what="method"
          phx-value-class={@method.class}
          phx-value-side={@method.side}
          phx-value-selector={@method.selector}
          phx-disable-with="Removing…"
          data-confirm={"Remove #{@method.selector} from #{@method.class}? It is gone from the running system at once, and from the file when you save."}
        >
          Remove
        </button>
      </span>
    </div>
    <div class="refs">
      <div>
        <h3>
          {if @method.implementors.count < 2 and @method.implementors.error == nil,
            do: "Only here",
            else: "Also in"}
        </h3>
        <.trouble :if={@method.implementors.error}>
          <.words text={@method.implementors.error} />
        </.trouble>
        <.site_links sites={
          Enum.reject(
            @method.implementors.shown,
            &(&1.class == @method.class and &1.side == @method.side)
          )
        } />
      </div>
      <div>
        <h3>
          {if @method.senders.count == 0 and @method.senders.error == nil and
                TestFiles.uncounted(@method.senders.tests) == nil,
              do: "Nothing sends it by name",
              else: "Sent by"}
        </h3>
        <.trouble :if={@method.senders.error}><.words text={@method.senders.error} /></.trouble>
        <.site_links sites={@method.senders.shown} />
        <p :if={said = TestFiles.uncounted(@method.senders.tests)} class="mute small">{said}</p>
      </div>
      <.link patch={Paths.uses(@method.selector)} class="link all">
        Everything named <span class="mono">{@method.selector}</span>
      </.link>
    </div>
    """
  end

  # The class whose page, or whose Erlang file, is shown.
  defp shown_class(%{closed: true} = assigns),
    do: if(not shut?(assigns), do: shown_class(%{assigns | closed: false}))

  defp shown_class(%{page: %{name: class}}), do: class
  defp shown_class(%{erlang: %{class: class}}), do: class
  defp shown_class(_assigns), do: nil

  # The address of the row in the class list that is shown.
  defp shown_row(%{package: %{name: name}}), do: Paths.package(name)
  defp shown_row(%{alias: %{name: name}}), do: Paths.alias(name)
  defp shown_row(%{erlang: %{class: nil, module: module}}), do: Paths.module(module)

  defp shown_row(assigns),
    do: with(class when class != nil <- shown_class(assigns), do: Paths.class(class))

  attr :sites, :list, required: true, doc: "methods and fields, those of one class together"

  # Methods as links, a row for each class. A field leads to its class.
  defp by_class(assigns) do
    ~H"""
    <div :for={[%{class: class} | _] = sites <- Enum.chunk_by(@sites, & &1.class)} class="sec">
      <h3><.link patch={Paths.class(class)} class="link mono">{class}</.link></h3>
      <div class="flow">
        <.link
          :for={site <- sites}
          :if={site.selector}
          patch={Paths.method(site.class, site.side, site.selector)}
          class="sel mono"
        >{if site.side == "class", do: "class "}{site.selector}</.link>
        <.link
          :for={site <- sites}
          :if={site.selector == nil}
          patch={Paths.class(class)}
          class="sel mono"
        >{site.field} <span class="mute">field</span></.link>
      </div>
    </div>
    """
  end

  attr :erlang, :map, required: true
  attr :to, :string, required: true

  # The Erlang that a native method runs, or where to look for it.
  defp behind(assigns) do
    ~H"""
    <p class="mute small">
      In Erlang:
      <.link :if={@erlang.file?} patch={@to} class="link mono">{behind_name(@erlang)}</.link>
      <span :if={!@erlang.file?}>
        <span class="mono">{@erlang.module}</span>, which came without its source
      </span>
    </p>
    <.erlang :if={@erlang.lines != []} lines={@erlang.lines} label={behind_name(@erlang)} />
    """
  end

  defp behind_name(%{module: module, function: nil}), do: module
  defp behind_name(%{module: module, function: function}), do: "#{module}:#{function}"

  attr :editing, :map, required: true
  attr :error, :string, required: true
  # What runs now, when that is not what the edit started from; else nil.
  attr :running, :any, default: nil

  defp editor(assigns) do
    ~H"""
    <form
      id={"edit-#{@editing.rev}"}
      class="edit"
      phx-submit="accept"
      phx-change="draft"
      phx-hook="KeyboardShortcuts"
      data-shortcuts={Jason.encode!(%{"mod+s" => "submit"})}
      data-draft={Jason.encode!(@editing.start)}
      data-from={About.edited(@editing)}
    >
      <div
        id={"edit-cm-#{@editing.rev}"}
        class="cm-wrap"
        phx-hook="CmEditor"
        data-tab-id="next"
        data-focus="true"
        data-autocomplete="true"
        data-lint-mode="method"
        data-wrap="true"
      >
        <textarea
          id={"edit-src-#{@editing.rev}"}
          name="source"
          class="cm-field"
          aria-label="Source of the method"
          phx-update="ignore"
          phx-debounce="300"
        >{Phoenix.HTML.Form.normalize_value("textarea", @editing.text)}</textarea>
        <div id={"edit-host-#{@editing.rev}"} class="cm-host" phx-update="ignore"></div>
      </div>
      <.trouble :if={@error} phx-no-format>Not accepted, the old code is still running. <.words text={@error} /></.trouble>
      <div :if={@running} class="running" role="status">
        <p class="amber">{moved_on_text(@running)}</p>
        <.code :if={@running.lines != []} lines={@running.lines} label="The code that runs now" />
      </div>
      <div class="line">
        <button
          :if={@running && @running.version}
          type="submit"
          class="btn go"
          name="over"
          value={@running.version}
          phx-disable-with="Accepting…"
        >
          {if @running.lines == [], do: "Put it back with mine", else: "Replace it with mine"}
        </button>
        <button
          :if={!@running || !@running.version}
          type="submit"
          class="btn go"
          phx-disable-with="Accepting…"
        >
          Accept <.key letter="S" />
        </button>
        <button type="button" class="btn" phx-click="cancel_edit">Cancel</button>
        <span class="mute small">Live as soon as you accept it. On disk when you save.</span>
      </div>
    </form>
    """
  end

  attr :editing, :map, required: true
  attr :error, :string, required: true
  # As for `editor/1`, for the comment.
  attr :running, :any, required: true
  attr :of, :string, required: true, doc: "`comment` or `file`"

  # The comment of a class, or a file: text, so without the editor for code.
  defp text_editor(assigns) do
    ~H"""
    <form
      id={"edit-#{@editing.rev}"}
      class="edit"
      phx-submit="accept"
      phx-change="draft"
      phx-hook="KeyboardShortcuts"
      data-shortcuts={Jason.encode!(%{"mod+s" => "submit"})}
      data-draft={Jason.encode!(@editing.start)}
    >
      <textarea
        id={"edit-src-#{@editing.rev}"}
        name="source"
        class="field"
        aria-label={
          if @of == "file", do: elem(@editing.key, 0), else: "Comment of #{elem(@editing.key, 0)}"
        }
        rows={if @of == "file", do: 20, else: 5}
        phx-debounce="300"
        phx-update="ignore"
        phx-mounted={JS.focus()}
      >{Phoenix.HTML.Form.normalize_value("textarea", @editing.text)}</textarea>
      <.trouble :if={@error}>Not accepted. <.words text={@error} /></.trouble>
      <div :if={@running} class="running" role="status">
        <p class="amber">
          {if @running.lines == [],
            do: "The #{@of} was removed or emptied while you were typing. Yours is not accepted.",
            else: "The #{@of} changed while you were typing. Yours is not accepted. Now it says:"}
        </p>
        <.code :if={@running.lines != []} lines={@running.lines} label={"The #{@of} as it is now"} />
      </div>
      <div class="line">
        <button
          type="submit"
          class="btn go"
          name={@running && "over"}
          value={@running && @running.version}
          phx-disable-with="Accepting…"
        >
          <%= if @running do %>
            Use mine
          <% else %>
            Accept <.key letter="S" />
          <% end %>
        </button>
        <button type="button" class="btn" phx-click="cancel_edit">Cancel</button>
        <span class="mute small">
          <span :if={@of == "comment"}>Markdown, without the <code>///</code>.</span>
          On disk when you save.
        </span>
      </div>
    </form>
    """
  end

  attr :form, :map, required: true
  attr :error, :any, required: true

  # A new class, or another name for the class or method shown (`Structure`).
  defp structure_form(assigns) do
    ~H"""
    <form
      id="structure-form"
      class="edit"
      phx-change="structure_typed"
      phx-submit="structure_submit"
    >
      <div class="line">
        <label class="named">
          <span>{structure_label(@form.kind)}</span>
          <input
            id="structure-name"
            class="field mono"
            name="name"
            value={@form.name}
            autocomplete="off"
            autocapitalize="off"
            spellcheck="false"
            phx-mounted={JS.focus()}
          />
        </label>
        <label :if={@form.kind == :new_class} class="named">
          <span>Extends</span>
          <input
            id="structure-superclass"
            class="field mono"
            name="superclass"
            value={@form.superclass}
            autocomplete="off"
            autocapitalize="off"
            spellcheck="false"
          />
        </label>
      </div>
      <.trouble :if={@error}><.words text={@error} /></.trouble>
      <div class="line">
        <button type="submit" class="btn go" phx-disable-with="Working…">
          {structure_button(@form.kind)}
        </button>
        <button type="button" class="btn" phx-click="structure_close">Cancel</button>
        <span class="mute small">{structure_hint(@form.kind)}</span>
      </div>
    </form>
    """
  end

  defp structure_label(:new_class), do: "Name"
  defp structure_label(:file), do: "Path in the project"
  defp structure_label(_kind), do: "New name"

  defp structure_button(:new_class), do: "Create"
  defp structure_button(:file), do: "Open"
  defp structure_button(_kind), do: "Rename"

  defp structure_hint(:new_class), do: "Running at once. On disk when you save."
  defp structure_hint(:file), do: "Such as docs/guide.md, also a new one. Not for code."

  defp structure_hint(:rename_class),
    do: "Other classes that use the name are changed too. On disk when you save it."

  defp structure_hint(:rename_method),
    do: "Sends to self and super are changed too, others are not. On disk when you save it."

  defp no_source(%{derived: true}),
    do: "The compiler wrote this one, so there is no source to show."

  defp no_source(%{version: nil}), do: "Its source could not be read. Try again."
  defp no_source(_method), do: "The running system has no source for this one."

  defp moved_on_text(%{version: nil}),
    do: "Could not read the code that runs now, so it may differ from what you started from."

  defp moved_on_text(%{lines: []}),
    do: "The method was removed while you were typing. Yours is not accepted."

  defp moved_on_text(_running),
    do: "The method changed while you were typing. Yours is not accepted. Running now:"

  attr :drafts, :list, required: true, doc: "`Code.open_drafts/1`"

  # What was typed and not accepted, in full: also when there is no page left to
  # edit it on.
  defp drafts(assigns) do
    ~H"""
    <div :if={@drafts != []} class="block">
      <h2 class="part">Typed, not accepted</h2>
      <div :for={draft <- @drafts} class="draft">
        <div class="line">
          <.link patch={draft.to} class="link mono">{draft.label}</.link>
          <button
            type="button"
            class="link end"
            aria-label={"Discard what you typed for #{draft.label}"}
            phx-click="discard_draft"
            phx-value-key={draft.key}
          >
            Discard
          </button>
        </div>
        <.code
          lines={SourceLines.split(draft.text)}
          label={"What you typed for #{draft.label}"}
        />
      </div>
    </div>
    """
  end

  attr :class, :string, required: true
  attr :selectors, :list, required: true
  attr :send, :boolean, required: true, doc: "whether there is a box to put a message in"

  # The messages that a class adds. Picked, one is written into the box, ready for
  # its arguments; without a box it leads to its code.
  defp messages(assigns) do
    ~H"""
    <div class="flow">
      <%= for selector <- @selectors do %>
        <button
          :if={@send}
          type="button"
          class="sel mono"
          phx-click={JS.dispatch("bt:write", to: "#send-form .cm-wrap", detail: message(selector))}
        >{selector}</button>
        <.link :if={!@send} patch={Paths.method(@class, "instance", selector)} class="sel mono">{selector}</.link>
      <% end %>
    </div>
    """
  end

  # The text of a message without its arguments, and where the first one goes.
  defp message(selector) do
    case String.split(selector, ":", trim: true) do
      [_ | _] = parts when binary_part(selector, byte_size(selector), -1) == ":" ->
        %{text: Enum.map_join(parts, " ", &(&1 <> ": ")), at: byte_size(hd(parts)) + 2}

      _ ->
        # An operator takes an argument too.
        text = if selector =~ ~r/^\w/, do: selector, else: selector <> " "
        %{text: text, at: String.length(text)}
    end
  end

  attr :outcome, :map, required: true

  # What running a line of code gave.
  defp outcome(assigns) do
    ~H"""
    <div class="outcome mono" role="status">
      <span :if={@outcome.code != ""} class="mute">{@outcome.code}</span>
      <span :if={@outcome[:output]} class="out">{@outcome.output}</span>
      <.link :if={@outcome[:value] && @outcome[:object]} patch={@outcome.object} class="value link">
        {@outcome.value}
      </.link>
      <span :if={@outcome[:value] && !@outcome[:object]} class="value">{@outcome.value}</span>
      <span :if={@outcome[:error]} class="bad"><.words text={@outcome.error} /></span>
      <span :if={@outcome[:warnings]} class="amber"><.words text={@outcome.warnings} /></span>
    </div>
    """
  end

  attr :sent, :map, required: true

  # On the page of an object that has ended: what was sent to it, and what came back.
  defp last_message(assigns) do
    ~H"""
    <div :if={@sent} class="send" id="last-message">
      <h2 class="part">Your last message</h2>
      <.outcome outcome={@sent} />
    </div>
    """
  end

  attr :running, :map, required: true
  attr :object, :map, required: true

  defp successor(assigns) do
    assigns = assign(assigns, :row, Running.successor(assigns.running, assigns.object[:family]))

    ~H"""
    <p :if={@row} id="successor">
      Its supervisor has started another {@row.class} since:
      <.link
        patch={Running.path(@row)}
        class="link mono"
      >{@row.name || @row.root}</.link>
    </p>
    """
  end

  defp same_method?(%{side: side, selector: selector}, %{side: side, selector: selector}),
    do: true

  defp same_method?(_shown, _listed), do: false

  # Once all its files are loaded, a project without a class from a file has none.
  defp unloaded?(loading, synced, project, rows),
    do: loading or (not synced and Code.unloaded_project?(project, rows))
end
