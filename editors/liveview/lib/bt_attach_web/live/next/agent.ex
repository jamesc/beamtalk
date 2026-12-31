# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Agent do
  @moduledoc """
  The conversation with the coding agent in the panel of `/next` (ADR 0169, BT-7277; the
  panel itself is `Panel`):
  ask, watch the steps, answer what it wants to do, stop.

  Only an Owner of a front where the agent is switched on gets it; for everyone else
  `:agent` stays `nil` and the page has no trace of it. The conversation itself
  belongs to the front (`BtAttach.Agent.Conversation`), so every tab shows the same
  one and closing a tab ends nothing.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components,
    only: [
      clock: 1,
      code: 1,
      cross: 1,
      diff: 1,
      doc: 1,
      pencil: 1,
      trouble: 1,
      words: 1
    ]

  import Phoenix.LiveView,
    only: [allow_upload: 3, cancel_upload: 3, consume_uploaded_entry: 3, push_event: 3]

  alias BtAttach.Agent, as: Setting
  alias BtAttach.Agent.Choice
  alias BtAttach.Agent.Claude
  alias BtAttach.Agent.ClosedFiles
  alias BtAttach.Agent.Conversation
  alias BtAttach.Agent.Guide
  alias BtAttach.Agent.Permission
  alias BtAttach.Agent.Quoted
  alias BtAttach.Agent.Sent
  alias BtAttach.Agent.Picture
  alias BtAttach.Agent.PictureUpload
  alias BtAttach.Agent.Servers
  alias BtAttach.Agent.Tools
  alias BtAttach.Agent.Turns
  alias BtAttach.Facade
  alias BtAttach.Rbac
  alias BtAttachWeb.Live.Next.About
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Panel
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.RequestContext

  # What a question shows before *Show all*: lines as wide as the panel.
  @shown_lines 16
  @panel_width 56

  def init_assigns,
    do: %{
      # The conversation's latest snapshot; `nil` without an agent.
      agent: nil,
      # What each open question shows, by its id.
      agent_parts: %{},
      # The questions shown in full.
      agent_whole: MapSet.new(),
      agent_error: nil,
      # What goes with the next message of this page.
      agent_pictures: [],
      # The older conversations while they are listed, else `nil`.
      agent_older: nil,
      # What goes along with the next question (`About`), oldest first.
      agent_about: [],
      # The live objects that a text put back into the box names.
      agent_objects: []
    }

  @doc "Follow the conversation, if this page may have one."
  def follow(socket) do
    if allowed?(socket) do
      Conversation.subscribe()
      socket = with_pictures(socket)
      # What the box says of the project's guide is what goes along.
      call(fn -> Conversation.look_at_guide() end)

      case call(fn -> Conversation.snapshot() end) do
        %{} = snapshot -> take(socket, snapshot)
        _ -> socket
      end
    else
      socket
    end
  end

  defp with_pictures(socket) do
    allow_upload(socket, :agent_pictures,
      accept: Picture.extensions(),
      max_entries: Picture.max_count(),
      max_file_size: Picture.max_bytes(),
      auto_upload: true,
      writer: fn _name, _entry, _socket -> {PictureUpload, []} end,
      progress: &uploaded/3
    )
  end

  defp uploaded(:agent_pictures, %{done?: true} = entry, socket) do
    taken =
      consume_uploaded_entry(socket, entry, &{:ok, Picture.read(entry.client_name, &1.data)})

    full? = length(socket.assigns.agent_pictures) >= Picture.max_count()

    {:noreply,
     cond do
       not allowed?(socket) -> socket
       full? -> trouble(socket, refused(:too_many_files))
       true -> attach(socket, taken)
     end}
  end

  defp uploaded(:agent_pictures, _entry, socket), do: {:noreply, socket}

  defp attach(socket, {:ok, picture}) do
    picture = %{picture | id: "p#{System.unique_integer([:positive])}"}
    update(socket, :agent_pictures, &(&1 ++ [picture]))
  end

  defp attach(socket, {:error, reason}), do: trouble(socket, refused(reason))

  # Which ones to take off, only the person knows.
  defp too_many_pictures(socket) do
    if length(socket.assigns.agent_pictures) > Picture.max_count(),
      do: trouble(socket, refused(:too_many_files)),
      else: socket
  end

  defp refused(:too_large), do: "A picture can have 3.7 MB at most."
  defp refused(:too_wide), do: "A picture can have 8000 pixels on a side at most."
  defp refused(:closed), do: ClosedFiles.sentence()
  defp refused(:too_many_files), do: "#{Picture.max_count()} pictures at most go with a message."
  defp refused(_reason), do: "Only pictures can be added: PNG, JPEG, GIF or WebP."

  defp allowed?(%{assigns: assigns}),
    do: assigns[:role] == :owner and match?({:on, _}, Setting.status())

  # What the agent has committed is no change under Git any more, and the branch can be new.
  defp committed(%{assigns: %{view: :changes} = now} = socket, before) do
    if commits(now.agent) == commits(before.agent), do: socket, else: Changes.load_git(socket)
  end

  defp committed(socket, _before), do: socket

  defp commits(%{entries: entries}),
    do: for(%{tool: tool, state: :ok, id: id} when tool in ~w(commit push) <- entries, do: id)

  @doc "Take over a new snapshot."
  def take(socket, snapshot) do
    if allowed?(socket) do
      parts =
        Map.new(snapshot.questions, fn question ->
          {question.id, socket.assigns.agent_parts[question.id] || parts(question, socket)}
        end)

      socket
      |> assign(agent: snapshot, agent_parts: parts)
      # Another page asked something: that is what counts now.
      |> update(:agent_older, &if(snapshot.status == :idle, do: &1))
      |> update(:agent_whole, &MapSet.filter(&1, fn id -> is_map_key(parts, id) end))
      |> committed(socket.assigns)
    else
      socket
    end
  end

  @doc "Compare what is asked with the code that runs now, after that has changed."
  def compare_again(%{assigns: %{agent: %{questions: [_ | _]} = snapshot}} = socket),
    do: socket |> assign(:agent_parts, %{}) |> take(snapshot)

  def compare_again(socket), do: socket

  # ── Events ──────────────────────────────────────────────────────────────────

  @doc "What the person did in the panel. Refused, and logged, for anyone who has no agent."
  def event(socket, event, params) do
    %{user: user, role: role} = RequestContext.build(socket)

    if allowed?(socket) do
      # Not the text: a question to the agent is nobody else's business.
      Rbac.audit(user, :agent, role, :allow)
      socket |> assign(:agent_error, nil) |> handle(event, params)
    else
      Rbac.audit(user, :agent, role, :deny)
      if event == "ask", do: not_asked(socket), else: socket
    end
  end

  @brings_in "Not sent: `/name:` and `@name:` would bring in a server's text without a question " <>
               "to you. Ask for it in words instead."

  # Otherwise the question would go without a picture that is on its way here.
  defp handle(
         %{assigns: %{uploads: %{agent_pictures: %{entries: [_ | _]}}}} = socket,
         "ask",
         _params
       ),
       do: socket |> not_asked() |> trouble("A picture is still being read. Send again.")

  defp handle(socket, "ask", %{"prompt" => prompt} = params) when is_binary(prompt) do
    # The name of the button for it, which comes with the form.
    at = if is_map_key(params, "after"), do: :after, else: :now
    pictures = Enum.map(socket.assigns.agent_pictures, &%{&1 | id: nil})
    nothing? = String.trim(prompt) == "" and pictures == []
    text = if nothing?, do: "", else: About.quotes(socket.assigns.agent_about) <> prompt

    # Nothing is lent that the text doesn't name any more.
    before = Enum.filter(socket.assigns.agent_objects, &String.contains?(prompt, &1.name))
    objects = before ++ About.objects(socket.assigns.agent_about)

    case call(fn -> Conversation.ask(Conversation, text, pictures, objects, at) end) do
      :ok ->
        socket
        |> assign(agent_about: [], agent_pictures: [], agent_objects: [])
        |> push_event("agent_asked", %{})

      {:error, {:not_lent, sentence}} ->
        socket |> not_asked() |> trouble("Not sent: #{sentence}")

      {:error, :too_many_pictures} ->
        socket |> not_asked() |> trouble(refused(:too_many_files))

      {:error, :empty} ->
        not_asked(socket)

      {:error, :too_long} ->
        socket |> not_asked() |> trouble("This is too long to send.")

      {:error, :too_many} ->
        socket |> not_asked() |> trouble("No more messages can wait. Take one back first.")

      {:error, :brings_in} ->
        socket |> not_asked() |> trouble(@brings_in)

      :gone ->
        socket |> not_asked() |> gone()
    end
  end

  defp handle(socket, "undo", %{"turn" => turn}) when is_binary(turn) do
    case Changes.undo_turn(socket, turn) do
      {nil, socket} -> socket
      {error, socket} -> trouble(socket, error)
    end
  end

  defp handle(socket, "put_back", _params) do
    case Changes.put_back(socket) do
      {nil, socket} -> socket
      {error, socket} -> trouble(socket, error)
    end
  end

  defp handle(socket, "again", _params) do
    case call(fn -> Conversation.ask_again() end) do
      {:error, :brings_in} -> trouble(socket, @brings_in)
      :gone -> gone(socket)
      _ -> socket
    end
  end

  # What was run and was meant as a question. Once: a second click can be on its way
  # before the page shows that the first one counted.
  defp handle(socket, "instead", %{"id" => id}) do
    with %{} = entry <- run(socket, id),
         %{} = agent <- call(fn -> Conversation.snapshot() end),
         false <- asked?(agent, entry),
         :ok <- call(fn -> Conversation.ask(entry.code) end) do
      Panel.box(socket, :ask)
    else
      nil -> socket
      true -> Panel.box(socket, :ask)
      :gone -> gone(socket)
      {:error, :brings_in} -> trouble(socket, @brings_in)
      {:error, :too_many} -> trouble(socket, "No more messages can wait. Take one back first.")
      {:error, _} -> trouble(socket, "This can't be sent.")
    end
  end

  # Something goes along with the next question. What is written in the box stays.
  defp handle(socket, "about", params) do
    {about, why} = About.add(socket.assigns.agent_about, params, socket.assigns)

    socket
    |> assign(agent_about: about, agent_older: nil)
    |> Panel.box(:ask)
    |> assign(:agent_error, why)
  end

  defp handle(socket, "alone", %{"id" => id}),
    do: update(socket, :agent_about, &Enum.reject(&1, fn e -> e.id == number(id) end))

  # Back into the box of this page, to change it. Another page may have been faster.
  defp handle(socket, "edit", %{"id" => id}) do
    case take_back(socket, id) do
      {:ok, text, pictures, objects} ->
        pictures
        |> Enum.reduce(
          update(socket, :agent_objects, &Enum.uniq_by(&1 ++ objects, fn o -> o.name end)),
          &attach(&2, {:ok, &1})
        )
        |> Panel.box(:ask)
        |> push_event("agent_text", %{text: text})
        |> too_many_pictures()

      {:error, why} ->
        stays(socket, why)

      :gone ->
        gone(socket)
    end
  end

  # Files were chosen, dropped or pasted. Those that are refused are taken off at once.
  defp handle(%{assigns: %{uploads: %{agent_pictures: upload}}} = socket, "picked", _params) do
    refused =
      for entry <- upload.entries, [why | _] <- [upload_errors(upload, entry)], do: {entry, why}

    # With too many none goes: which ones to leave out, only the person knows.
    {gone, reasons} =
      case upload_errors(upload) do
        [] -> {Enum.map(refused, &elem(&1, 0)), Enum.map(refused, &elem(&1, 1))}
        reasons -> {upload.entries, reasons}
      end

    socket = Enum.reduce(gone, socket, &cancel_upload(&2, :agent_pictures, &1.ref))
    if reasons == [], do: socket, else: trouble(socket, refused(hd(reasons)))
  end

  defp handle(socket, "unpick", %{"id" => id}),
    do: update(socket, :agent_pictures, fn all -> Enum.reject(all, &(&1.id == id)) end)

  defp handle(socket, "drop", %{"id" => id}) do
    case take_back(socket, id) do
      {:error, why} -> stays(socket, why)
      :gone -> gone(socket)
      _ -> socket
    end
  end

  defp handle(socket, "send", %{"id" => id}) do
    case call(fn -> Conversation.release(number(id)) end) do
      {:error, :brings_in} -> trouble(socket, @brings_in)
      :gone -> gone(socket)
      _ -> socket
    end
  end

  defp handle(socket, "stop", _params), do: done(socket, fn -> Conversation.stop() end)

  defp handle(socket, "new", _params),
    do: socket |> assign(:agent_older, nil) |> done(fn -> Conversation.clear() end)

  defp handle(%{assigns: %{agent_older: nil}} = socket, "older", _params), do: list(socket)
  defp handle(socket, "older", _params), do: assign(socket, :agent_older, nil)

  defp handle(socket, "open", %{"id" => id}) when is_binary(id) do
    case call(fn -> Conversation.open(id) end) do
      :ok -> socket |> assign(:agent_older, nil) |> Panel.box(:ask)
      {:error, :busy} -> trouble(socket, "The agent is at work. Open it when it is done.")
      {:error, :gone} -> socket |> list() |> trouble("This conversation can't be read any more.")
      :gone -> gone(socket)
    end
  end

  defp handle(socket, "delete", %{"id" => id}) when is_binary(id) do
    case call(fn -> Conversation.delete(id) end) do
      :ok -> list(socket)
      {:error, :not_deleted} -> trouble(socket, "This conversation could not be deleted.")
      :gone -> gone(socket)
    end
  end

  defp handle(socket, "mode", %{"mode" => mode}) when mode in ["ask", "auto"],
    do: done(socket, fn -> Conversation.set_mode(String.to_existing_atom(mode)) end)

  # Opened on this page: what the file says now, and not when it was last looked at.
  defp handle(socket, "guide", _params), do: done(socket, fn -> Conversation.look_at_guide() end)

  defp handle(socket, "use_guide", %{"on" => on}) when on in ["true", "false"],
    do: done(socket, fn -> Conversation.use_guide(on == "true") end)

  # Only what was clicked: this page may not have seen the last change of the other one
  # yet. An empty value is *Default*.
  defp handle(socket, "choose", %{"what" => what, "name" => name})
       when what in ["model", "effort"] and is_binary(name) do
    change = %{String.to_existing_atom(what) => present(name)}
    done(socket, fn -> Conversation.choose(change) end)
  end

  defp handle(socket, "whole", %{"id" => id}) when is_binary(id),
    do: update(socket, :agent_whole, &if(known?(socket, id), do: MapSet.put(&1, id), else: &1))

  # Only for a question that was shown in full.
  defp handle(socket, "allow", %{"id" => id, "for" => how}) when how in ["once", "kind"] do
    if known?(socket, id) and whole?(socket.assigns, id),
      do: done(socket, fn -> Conversation.answer(id, String.to_existing_atom(how)) end),
      else: socket
  end

  defp handle(socket, "refuse", %{"question" => id} = params) when is_binary(id) do
    said = if is_binary(params["said"]), do: params["said"]
    done(socket, fn -> Conversation.answer(id, {:no, said}) end)
  end

  defp handle(socket, _event, _params), do: socket

  # What a message can't be taken back for.
  defp stays(socket, :read), do: trouble(socket, "The agent has already read this message.")

  defp stays(socket, :slow),
    do: trouble(socket, "Claude Code has not given this message back yet. Try again in a moment.")

  defp stays(socket, :gone), do: socket

  defp list(socket) do
    case call(fn -> Conversation.older() end) do
      older when is_list(older) -> assign(socket, :agent_older, older)
      _ -> gone(socket)
    end
  end

  defp run(socket, id), do: Enum.find(socket.assigns.entries, &(&1.id == number(id)))

  @doc "The code in the conversation under `id`: what a step ran, or what was asked."
  def code_of(%{agent: %{entries: entries}}, id) do
    case Enum.find(entries, &(&1.id == number(id))) do
      %{kind: :step, code: code} -> code
      %{kind: :question, text: text} -> text
      _ -> nil
    end
  end

  def code_of(_assigns, _id), do: nil

  @doc "Whether the text of a run was sent to the agent after it ran, or waits to be."
  def asked?(%{waiting: waiting, entries: said}, run) do
    text = String.trim(run.code)

    Enum.any?(waiting, &(&1.text == text)) or
      Enum.any?(said, &(&1.kind == :question and &1.text == text and &1.at > run.id))
  end

  # The box sends nothing more until it has an answer.
  defp not_asked(socket), do: push_event(socket, "agent_not_asked", %{})

  defp number(id) do
    case is_binary(id) && Integer.parse(id) do
      {number, ""} -> number
      _ -> nil
    end
  end

  defp present(""), do: nil
  defp present(name), do: name

  defp known?(socket, id), do: is_map_key(socket.assigns.agent_parts, id)

  defp done(socket, fun) do
    case call(fun) do
      :gone -> gone(socket)
      {:error, sentence} when is_binary(sentence) -> trouble(socket, sentence)
      _ -> socket
    end
  end

  defp gone(socket), do: trouble(socket, "The agent doesn't answer. Try again in a moment.")
  defp trouble(socket, text), do: assign(socket, :agent_error, text)

  # With a reload the connection ends at once, and this process only after the call.
  defp take_back(socket, id) do
    page = socket.transport_pid || self()
    call(fn -> Conversation.take_back(Conversation, number(id), page) end)
  end

  # The conversation restarts on its own; the page must not go down with it.
  defp call(fun) do
    fun.()
  catch
    :exit, _ -> :gone
  end

  # ── What a question shows ───────────────────────────────────────────────────

  @file_moved_on "The file is not as it was when the agent read it, so this will be refused"

  # All that the tool would get, in parts: `{:code | :diff | :text, title, lines}`.
  defp parts(%{tool: "save_method" = tool, input: %{"body" => body} = input}, socket)
       when is_binary(body) do
    others = others(tool, Map.delete(input, "base_version"), ["body"])

    case running(input, socket) do
      {:ok, source} ->
        {title, lines} = edit(source, body, input)
        [{:diff, title, lines} | others]

      {:new, title} ->
        [{:code, title, lines(body)} | others]
    end
  end

  defp parts(%{tool: "change_class_comment" = tool, input: %{"comment" => text} = input}, socket)
       when is_binary(text) do
    others = others(tool, Map.delete(input, "base_version"), ["comment"])

    case comment(input["class"], socket) do
      {:ok, comment} ->
        lines = difference(as_comment(comment), as_comment(text))
        same? = Enum.all?(lines, &(&1.kind == :context))
        [{:diff, if(same?, do: "The same as now"), lines} | others]

      {:new, title} ->
        [{:code, title, lines(as_comment(text))} | others]
    end
  end

  defp parts(%{tool: "change_file" = tool, input: %{"new_text" => new} = input}, socket)
       when is_binary(new) do
    others = others(tool, Map.delete(input, "base_version"), ~w(old_text new_text))
    # Without it the whole text is the new one, and with an empty one the workspace refuses.
    old = if is_binary(input["old_text"]), do: input["old_text"]

    case file(input["path"], socket) do
      {:ok, %{text: text, version: version}} ->
        {title, now} = in_file(text, old, new)
        title = if input["base_version"] == version, do: title, else: @file_moved_on
        lines = text |> difference(now, file_lines([text, now])) |> near()
        title = title || ends(text, now, lines)
        part = if lines == [], do: {:text, nil, [title]}, else: {:diff, title, lines}
        [part | others]

      {:new, title} ->
        passage = if old, do: [{:code, "In place of", lines(old)}], else: []
        title = if title == "New file", do: new_file(new), else: title
        passage ++ [{:code, title, file_lines([new]).(new)} | others]
    end
  end

  # All of what would be written. What isn't the agent's comes first.
  defp parts(%{operation: %{kind: :save, changes: changes, left: left}}, _socket) do
    {mine, others} = Enum.split_with(changes, & &1.mine?)

    for {title, lines} <- [
          {"Not from this conversation, or on top of such a change",
           Enum.map(others, &visible(&1.what))},
          {if(others == [], do: "Goes to the files", else: "From this conversation"),
           Enum.map(mine, &visible(&1.what))},
          {"Stays unsaved", Enum.map(left, &visible("#{&1.name}: #{&1.reason}"))}
        ],
        lines != [],
        do: {:text, title, lines}
  end

  defp parts(%{operation: %{kind: :commit, changes: changes} = commit}, _socket) do
    {mine, others} = Enum.split_with(changes, & &1.mine?)

    for {title, lines} <- [
          {if(commit.new_branch?, do: "To the new branch", else: "To the branch"),
           [visible(commit.branch)]},
          {"Message", shown_lines(commit.message)},
          {"Not the agent's work alone", Enum.map(others, &visible(&1.what))},
          {if(others == [], do: "Files", else: "From this conversation"),
           Enum.map(mine, &visible(&1.what))},
          {"Hooks that run and can change it", Enum.map(commit.hooks, &visible/1)}
        ],
        lines != [],
        do: {:text, title, lines}
  end

  defp parts(%{operation: %{kind: :push, changes: changes} = push}, _socket) do
    {mine, others} = Enum.split_with(changes, & &1.mine?)

    for {title, lines} <- [
          {"To", [visible(push.address)]},
          {"Branch", [visible(push.branch)]},
          {"Commits that the agent didn't make in this conversation",
           Enum.map(others, &visible(&1.what))},
          {if(others == [], do: "Commits", else: "From this conversation"),
           Enum.map(mine, &visible(&1.what))},
          {"Hooks that run", Enum.map(push.hooks, &visible/1)},
          {"Title of the pull request, which you open yourself", shown_lines(push.title)},
          {"Its text", shown_lines(push.text)}
        ],
        lines != [],
        do: {:text, title, lines}
  end

  # A tool of one of the person's servers: what is sent there is for people to read.
  defp parts(%{kind: "mcp__" <> _, input: input}, _socket) when is_map(input) do
    fields =
      for {name, text} <- Sent.fields(input),
          do: {if(Sent.long?(text), do: :written, else: :field), visible(name), lines(text)}

    {short, long} = Enum.split_with(fields, &(elem(&1, 0) == :field))
    short ++ long
  end

  defp parts(%{tool: tool, input: input}, _socket) when is_map(input) do
    code = Enum.filter(Tools.code(tool), &is_binary(input[&1]))
    Enum.map(code, &{:code, title(&1), lines(input[&1])}) ++ others(tool, input, code)
  end

  defp parts(_question, _socket), do: []

  defp shown_lines(nil), do: []
  defp shown_lines(text), do: text |> lines() |> Enum.map(&visible/1)

  # What its lines don't show.
  defp new_file(text) do
    windows = if line_ends(text) == [["\r\n"]], do: "with the line ends of Windows"

    ending =
      cond do
        text == "" -> nil
        not String.ends_with?(text, "\n") -> "without a line break at the end"
        text =~ ~r/\n\r?\n\z/ -> "with empty lines at the end"
        true -> nil
      end

    Enum.join(["New file" | Enum.filter([windows, ending], & &1)], ", ")
  end

  defp title("if_absent"), do: "Runs if there is no such method"
  defp title(_name), do: nil

  # The difference an edit makes. The workspace keeps what the text says nothing about
  # (`save-method` in beamtalk_repl_ops_edit): the comment and the `@expect`, unless there
  # is a `base_version`, and all of the header if the text is only the body. What is kept
  # is no part of the difference; the title names it.
  defp edit(source, body, input) do
    {above, method} = above(source)
    {own, _} = above(body)
    body_only? = not header?(body, bare(input["selector"]))

    kept =
      for {name, start} <- [{"comment", "///"}, {"`@expect`", "@expect"}],
          body_only? or input["base_version"] == nil,
          Enum.any?(above, &starts?(&1, start)),
          # On top of a body alone, a directive belongs to its first statement.
          (body_only? and start == "@expect") or not Enum.any?(own, &starts?(&1, start)),
          do: {name, start}

    above = Enum.reject(above, fn line -> Enum.any?(kept, &starts?(line, elem(&1, 1))) end)
    method = if body_only?, do: without_header(method), else: method
    lines = difference(Enum.join(above ++ method, "\n"), body)

    names = if(body_only?, do: ["header"], else: []) ++ Enum.map(kept, &elem(&1, 0))
    same? = Enum.all?(lines, &(&1.kind == :context))
    {if(same?, do: "The same as what runs now", else: kept_title(names)), lines}
  end

  defp kept_title([]), do: nil
  defp kept_title([name]), do: "Its #{name} is kept"

  defp kept_title(names) do
    {first, [last]} = Enum.split(names, -1)
    "Its #{Enum.join(first, ", ")} and #{last} are kept"
  end

  # The comments and directives over a method, and the rest.
  defp above(text) do
    text
    |> String.replace("\r\n", "\n")
    |> String.split("\n")
    |> Enum.split_while(&(String.trim(&1) == "" or starts?(&1, "//") or starts?(&1, "@expect")))
  end

  defp starts?(line, start), do: String.starts_with?(String.trim_leading(line), start)

  # Only a method without parameters can be given as its body alone. In doubt it counts as
  # the whole method, and then the difference shows more, not less.
  defp header?(body, selector) do
    {_, rest} = above(body)
    text = Enum.join(rest, "\n")

    not (selector =~ ~r/^\w+$/) or
      text =~ ~r/^\s*((class|sealed|internal)\s+)*#{Regex.escape(selector)}\s*(->[^=]*)?=>/
  end

  # The body, moved to the left edge as far as its first line is indented. A string over
  # several lines stays as it is: its spaces are part of the value.
  defp without_header(lines) do
    body = lines |> Enum.join("\n") |> String.split("=>", parts: 2) |> List.last()
    lines = body |> String.split("\n") |> Enum.drop_while(&(String.trim(&1) == ""))
    indent = lines |> List.first("") |> SourceLines.indent()
    string? = Enum.any?(lines, &(rem(length(String.split(&1, "\"")), 2) == 0))

    if string? do
      lines
    else
      for line <- lines,
          do: String.slice(line, min(indent, SourceLines.indent(line))..-1//1)
    end
  end

  # Everything that is not in the heading or shown as code.
  defp others(tool, input, shown) do
    named = heading(tool, input)
    # The instance side is what everyone expects, and what the tools do without it.
    input = if input["side"] == "instance", do: Map.delete(input, "side"), else: input

    lines =
      for {name, value} <- Enum.sort(Map.drop(input, named ++ shown)),
          line <- lines("#{name}: #{if is_binary(value), do: value, else: Jason.encode!(value)}"),
          do: line

    if lines == [], do: [], else: [{:text, nil, lines}]
  end

  defp running(%{"class" => class, "selector" => selector} = input, socket)
       when is_binary(class) and is_binary(selector) do
    side = if input["side"] == "class", do: "class", else: "instance"
    params = %{class: class, side: side, selector: bare(selector)}

    case Facade.dispatch(:browse_method_source, params, RequestContext.build(socket)) do
      {:value, %{"version" => "none"}} -> {:new, "New method"}
      {:value, %{"source" => source}} when is_binary(source) -> {:ok, source}
      _ -> {:new, "What runs now can't be read, so this is not compared with it"}
    end
  end

  defp running(_input, _socket), do: {:new, nil}

  # As it stands in the file, so that it doesn't look like code.
  defp as_comment(text) do
    text
    |> String.split(["\r\n", "\n", "\r"])
    |> Enum.map_join("\n", &String.trim_trailing("/// " <> &1))
  end

  defp comment(class, socket) when is_binary(class) do
    # `beamtalk-mcp` also takes the name with its package, `json@Parser`.
    name = class |> String.split("@") |> List.last()

    case Facade.dispatch(:browse_class_definition, %{class: name}, RequestContext.build(socket)) do
      {:value, %{"comment_version" => "none"}} -> {:new, "Its first comment"}
      {:value, %{"comment" => comment}} when is_binary(comment) -> {:ok, comment}
      _ -> {:new, "The comment as it is now can't be read, so this is not compared with it"}
    end
  end

  defp comment(_class, _socket), do: {:new, nil}

  defp file(path, socket) when is_binary(path) do
    case Facade.dispatch(:read_file, %{path: path}, RequestContext.build(socket)) do
      {:ok, file} -> {:ok, file}
      {:error, reason} when elem(reason, 1) == :file_not_found -> {:new, "New file"}
      _ -> {:new, "The file as it is now can't be read, so this is not compared with it"}
    end
  end

  defp file(_path, _socket), do: {:new, nil}

  # The text after the change, which the workspace makes in the same way: a passage has to be
  # there once.
  defp in_file(_text, nil, new), do: {nil, new}

  defp in_file(text, old, new) do
    case old != "" && String.split(text, old, parts: 3) do
      [start, rest] ->
        {nil, start <> new <> rest}

      _ ->
        {"The file doesn't have the text to replace exactly once, so this will be refused", new}
    end
  end

  # Lines are compared without their ends when each text has one kind of them, and then a
  # change of that is said. Otherwise a `\r` is spelled out on its line.
  defp ends(text, now, _lines) when text == now, do: "The same as now"
  defp ends(_text, _now, []), do: "Only the ends of lines change"

  defp ends(text, now, _lines) do
    last = &Regex.run(~r/[\r\n]*\z/, &1)

    if line_ends(text) != line_ends(now) or last.(text) != last.(now),
      do: "The ends of lines change, too"
  end

  defp line_ends(text), do: ~r/\r*\n/ |> Regex.scan(text) |> Enum.uniq()

  defp file_lines(texts) do
    if Enum.any?(texts, &(length(line_ends(&1)) > 1)),
      do: &(&1 |> String.trim_trailing("\n") |> visible() |> String.split("\n")),
      else: &lines/1
  end

  # The changed lines with three around them. A file can be long.
  @around 3

  defp near(lines) do
    changed = for {%{kind: kind}, at} <- Enum.with_index(lines), kind != :context, do: at

    shown =
      for at <- changed, near <- (at - @around)..(at + @around), into: MapSet.new(), do: near

    # Nothing is said of what is above the first or below the last of them.
    {first, last} = if changed == [], do: {0, -1}, else: Enum.min_max(shown)

    lines
    |> Enum.with_index()
    |> Enum.filter(fn {_line, at} -> at in first..last//1 end)
    |> Enum.chunk_by(fn {_line, at} -> at in shown end)
    |> Enum.flat_map(fn [{_line, at} | _] = run ->
      if at in shown,
        do: Enum.map(run, &elem(&1, 0)),
        else: [%{kind: :hunk, marker: "", text: "", indent: 0}]
    end)
  end

  # `beamtalk-mcp` takes a selector with or without a leading `#`.
  defp bare(selector), do: String.replace_prefix(selector, "#", "")

  @doc false
  def difference(before, now, lines \\ &lines/1) do
    for {kind, lines} <- compared(lines.(before), lines.(now)), line <- lines do
      {kind, marker} =
        case kind do
          :eq -> {:context, " "}
          :ins -> {:add, "+"}
          :del -> {:remove, "-"}
        end

      %{kind: kind, marker: marker, text: line, indent: SourceLines.indent(line)}
    end
  end

  # The time and the memory grow with the square of what differs, and the page waits for it.
  # So of long texts everything between the lines they begin and end with is old, then new.
  @compared 1_000

  defp compared(before, now) when length(before) + length(now) <= @compared,
    do: List.myers_difference(before, now)

  defp compared(before, now) do
    {start, before, now} = same(before, now)
    {finish, before, now} = same(Enum.reverse(before), Enum.reverse(now))
    [eq: start, del: Enum.reverse(before), ins: Enum.reverse(now), eq: Enum.reverse(finish)]
  end

  # The lines that both begin with, and the rest of each.
  defp same(before, now) do
    count = before |> Enum.zip(now) |> Enum.take_while(fn {a, b} -> a == b end) |> length()
    {Enum.take(before, count), Enum.drop(before, count), Enum.drop(now, count)}
  end

  # What doesn't show would let a question show something else than what runs.
  @doc false
  defdelegate visible(text), to: Quoted

  defp lines(text) do
    text
    |> String.replace("\r\n", "\n")
    |> String.trim_trailing("\n")
    |> visible()
    |> String.split("\n")
  end

  @doc "Whether all of a question is on the page. Nothing can be allowed before."
  def whole?(assigns, id) do
    id in assigns.agent_whole or elem(cut(assigns.agent_parts[id] || []), 1) == nil
  end

  @doc false
  # The first lines of `parts`, and what is left out: `nil`, or a sentence.
  def cut(parts) do
    {shown, {_room, left, clipped?}} =
      Enum.map_reduce(parts, {@shown_lines, 0, false}, fn {kind, title, lines}, acc ->
        {lines, acc} = Enum.flat_map_reduce(lines, acc, &cut_line/2)
        {{kind, title, lines}, acc}
      end)

    hidden =
      cond do
        left == 1 -> "1 more line is hidden."
        left > 1 -> "#{left} more lines are hidden."
        clipped? -> "The rest of a long line is hidden."
        true -> nil
      end

    {Enum.reject(shown, &match?({_, _, []}, &1)), hidden}
  end

  defp cut_line(_line, {0, left, clipped?}), do: {[], {0, left + 1, clipped?}}

  defp cut_line(line, {room, left, clipped?}) do
    text = if is_map(line), do: line.text, else: line
    rows = max(1, ceil(String.length(text) / @panel_width))

    if rows <= room do
      {[line], {room - rows, left, clipped?}}
    else
      text = String.slice(text, 0, room * @panel_width) <> "…"
      {[if(is_map(line), do: %{line | text: text}, else: text)], {0, left, clipped? or true}}
    end
  end

  # ── The panel ───────────────────────────────────────────────────────────────

  attr :agent, :map, required: true

  @doc "On every page: that the agent waits for an answer, or works."
  def news(%{agent: %{questions: [_ | _]}} = assigns),
    do: ~H|<span class="count" title="The agent asks">{length(@agent.questions)}</span>|

  def news(%{agent: %{status: :idle}} = assigns), do: ~H||
  def news(assigns), do: ~H|<span class="dot running" title="The agent works"></span>|

  attr :agent, :map, required: true

  @doc "What stands above the box: the agent's to-do list, and what waits to be sent."
  def over_box(assigns) do
    ~H"""
    <.todo :if={@agent.todo != []} tasks={@agent.todo} working={@agent.status != :idle} />
    <ul :if={@agent.waiting != []} class="next-up" aria-label="Messages the agent has not read yet">
      <.waiting :for={message <- @agent.waiting} message={message} agent={@agent} />
    </ul>
    """
  end

  attr :agent, :map, required: true
  attr :owner, :string, required: true, doc: "whose the text kept in the browser tab is"
  attr :hidden, :boolean, required: true
  attr :pictures, :list, required: true, doc: "what goes with the next message"
  attr :upload, :any, required: true
  slot :inner_block, required: true, doc: "the switch to the other mode"

  @doc "The box a question is written in."
  def box(assigns) do
    assigns = assign(assigns, at_once: at_once?(assigns.agent))

    ~H"""
    <form id="agent-form" class="work-form ask-box" phx-submit="agent_ask" hidden={@hidden}>
      <ul :if={@pictures != []} class="pictures" aria-label="Pictures for this message">
        <li :for={picture <- @pictures} id={"agent-#{picture.id}"}>
          <img src={Picture.address(picture)} alt={picture.name} title={picture.name} />
          <button
            type="button"
            class="icon"
            phx-click="agent_unpick"
            phx-value-id={picture.id}
            title="Remove"
            aria-label={"Remove #{picture.name}"}
          >
            <.cross />
          </button>
        </li>
      </ul>
      <label class="sr" for="agent-in">Ask the agent</label>
      <textarea
        id="agent-in"
        name="prompt"
        rows="1"
        placeholder="Ask the agent"
        title="Enter sends. New line: Shift+Enter"
        phx-hook="AgentBox"
        phx-focus="agent_guide"
        phx-update="ignore"
        data-owner={@owner}
      ></textarea>
      <label
        :if={@upload}
        class="icon pick"
        for={@upload.ref}
        title="Add a picture. You can also paste or drop one"
      >
        <span class="sr">Add a picture</span>
        <svg aria-hidden="true" width="16" height="16" viewBox="0 0 16 16">
          <path
            d="M2.5 3.5h11v9h-11zM3 11l3-3 2.5 2.5L10.5 8.5 13 11M10.2 6.1h.1"
            fill="none"
            stroke="currentColor"
            stroke-width="1.3"
            stroke-linecap="round"
            stroke-linejoin="round"
          />
        </svg>
      </label>
      <div class="box-row">
        {render_slot(@inner_block)}
        <div class="seg may-do" role="group" aria-label="What the agent may do without asking">
          <button
            :for={{mode, label, title} <- modes(@agent.used)}
            type="button"
            class={@agent.mode == mode && "on"}
            aria-pressed={to_string(@agent.mode == mode)}
            phx-click="agent_mode"
            phx-value-mode={mode}
            title={title}
          >
            {label}
          </button>
        </div>
        <%!-- Where there is no room for both: the one that is on, to switch. --%>
        <button
          :for={{mode, label, title} <- modes(@agent.used)}
          :if={@agent.mode == mode}
          type="button"
          class="may-do-one"
          phx-click="agent_mode"
          phx-value-mode={if mode == :ask, do: "auto", else: "ask"}
          title={title <> ". Click to switch"}
        >
          {label}
        </button>
        <.guide :if={@agent.guide} guide={@agent.guide} />
        <.memory :if={@agent.memory} memory={@agent.memory} idle={@agent.status == :idle} />
        <.choice agent={@agent} />
        <button
          :if={@agent.status != :idle}
          id="agent-stop"
          type="button"
          class="round stop"
          phx-click="agent_stop"
          disabled={@agent.status == :stopping}
          title="Stop the agent"
          aria-label="Stop the agent"
        >
          <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
            <rect x="3" y="3" width="8" height="8" rx="1.5" fill="currentColor" />
          </svg>
        </button>
        <button
          id="agent-send-after"
          hidden={not @at_once}
          type="submit"
          name="after"
          value="true"
          class="icon later"
          title="Send when the agent is done (Alt+Enter)"
          aria-keyshortcuts="Alt+Enter"
          aria-label="Send when the agent is done"
        >
          <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
            <path
              d="M3 2.5v4.5a2 2 0 0 0 2 2h6M8.3 6l3 3-3 3"
              fill="none"
              stroke="currentColor"
              stroke-width="1.5"
              stroke-linecap="round"
              stroke-linejoin="round"
            />
          </svg>
        </button>
        <button
          id="agent-send"
          type="submit"
          class={["round", @agent.status != :idle && "later"]}
          title={
            cond do
              @agent.status == :idle -> "Send (Enter)"
              @at_once -> "Send now: the agent reads it at its next step (Enter)"
              true -> "Send when the agent is done (Enter)"
            end
          }
          aria-label={
            cond do
              @agent.status == :idle -> "Send"
              @at_once -> "Send now"
              true -> "Send when the agent is done"
            end
          }
        >
          <.up />
        </button>
      </div>
      <span class="sr" role="status">{status(@agent)}</span>
    </form>
    <form :if={@upload} id="agent-pick" class="sr" phx-change="agent_picked" phx-submit="agent_picked">
      <.live_file_input upload={@upload} aria-label="Add a picture" />
    </form>
    """
  end

  attr :agent, :map, required: true
  attr :listed, :boolean, required: true, doc: "whether the older conversations are listed"

  @doc "The button to the older conversations. Only between turns."
  def to_older(assigns) do
    ~H"""
    <button
      :if={@agent.status == :idle}
      id="agent-to-older"
      type="button"
      class="icon"
      phx-click="agent_older"
      aria-pressed={to_string(@listed)}
      title="Older conversations"
      aria-label="Older conversations"
    >
      <svg aria-hidden="true" width="16" height="16" viewBox="0 0 16 16">
        <path
          d="M8 2.2a5.8 5.8 0 1 0 0 11.6A5.8 5.8 0 0 0 8 2.2ZM8 4.8V8l2.3 1.6"
          fill="none"
          stroke="currentColor"
          stroke-width="1.4"
          stroke-linecap="round"
          stroke-linejoin="round"
        />
      </svg>
    </button>
    """
  end

  attr :older, :list, required: true
  attr :error, :string, required: true

  @doc "The older conversations, in place of the stream and the box."
  def older(assigns) do
    ~H"""
    <div id="agent-older" class="older" phx-window-keydown="agent_older" phx-key="Escape">
      <.trouble :if={@error}><.words text={@error} /></.trouble>
      <p :if={@older == []} class="mute">There are no older conversations yet.</p>
      <ul :if={@older != []} aria-label="Older conversations">
        <li :for={one <- @older} id={"agent-older-#{one.id}"}>
          <button type="button" class="words" phx-click="agent_open" phx-value-id={one.id}>
            <span class="what">{one.title}</span>
            <time class="mute" datetime={DateTime.to_iso8601(DateTime.from_unix!(one.at))}>{clock(
              one.at
            )}</time>
          </button>
          <button
            type="button"
            class="icon"
            phx-click="agent_delete"
            phx-value-id={one.id}
            data-confirm={"Delete “#{one.title}”? Claude Code keeps a record of its own until it tidies up."}
            title="Delete"
            aria-label="Delete this conversation"
          >
            <.cross />
          </button>
        </li>
      </ul>
    </div>
    """
  end

  defp up(assigns) do
    ~H"""
    <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
      <path
        d="M7 12V2.5M3 6.3l4-4 4 4"
        fill="none"
        stroke="currentColor"
        stroke-width="1.7"
        stroke-linecap="round"
        stroke-linejoin="round"
      />
    </svg>
    """
  end

  attr :tasks, :list, required: true
  attr :working, :boolean, required: true

  # The agent's to-do list: closed it says what it does now, open it has all of it.
  defp todo(assigns) do
    assigns = assign(assigns, done: Enum.count(assigns.tasks, &(&1.state == :done)))

    ~H"""
    <details id="agent-todo" class="todo" phx-mounted={JS.ignore_attributes(["open"])}>
      <summary title="The agent’s to-do list">
        <span class={["dot", if(@done == length(@tasks), do: "ok", else: @working && "running")]}></span>
        <span class="sr">To-do list: </span>
        <span class="what">{present(@tasks, @working)}</span>
        <span class="mute">{@done} of {length(@tasks)}</span>
      </summary>
      <ol>
        <li :for={task <- @tasks} class={task.state == :done && "mute"}>
          <span class={["dot", dot(task.state, @working)]}></span>
          <span class="sr">{word_for(task.state)}: </span>
          <span>{task.text}</span>
        </li>
      </ol>
    </details>
    """
  end

  # What it does now, else what comes next, else the last that was done.
  defp present(tasks, working) do
    now = Enum.find(tasks, &(&1.state == :now))
    task = now || Enum.find(tasks, &(&1.state == :open)) || List.last(tasks)
    (working && now && now.doing) || task.text
  end

  defp dot(:done, _working), do: "ok"
  defp dot(:now, true), do: "running"
  defp dot(_state, _working), do: nil

  defp word_for(:done), do: "Done"
  defp word_for(:now), do: "Now"
  defp word_for(:open), do: "To do"

  # Whether what is sent now reaches the turn that runs.
  defp at_once?(agent), do: agent.status == :running and agent.steers

  attr :message, :map, required: true
  attr :agent, :map, required: true

  # A message that waits, on one line.
  defp waiting(assigns) do
    {quoted, text} = About.quoted(assigns.message.text, assigns.message.pictures)
    assigns = assign(assigns, quoted: quoted, text: text)

    # A command of Claude Code always waits for the end of the turn.
    assigns =
      assign(assigns,
        to_send:
          assigns.message.held or
            (at_once?(assigns.agent) and not assigns.message.given and
               not String.starts_with?(assigns.message.text, "/"))
      )

    ~H"""
    <li id={"agent-next-#{@message.id}"} aria-description={why_waiting(@message, @agent)}>
      <span class="mute" title={why_waiting(@message, @agent)}>
        {cond do
          @message.held -> "Not sent"
          @message.given and @agent.questions != [] -> "Read after your answer"
          @message.given -> "Not read yet"
          true -> "Next"
        end}
      </span>
      <span class="what" title={@text}>{@text}</span>
      <span :if={@quoted != ""} class="mute" title={@quoted}>+ context</span>
      <span :if={@message.pictures > 0} class="mute">+ {count(@message.pictures)}</span>
      <button
        :if={@to_send}
        type="button"
        class="icon"
        phx-click="agent_send"
        phx-value-id={@message.id}
        title={if @message.held, do: "Send", else: "Send now"}
        aria-label="Send this message"
      >
        <.up />
      </button>
      <button
        type="button"
        class="icon"
        phx-click="agent_edit"
        phx-value-id={@message.id}
        title="Change it in the box"
        aria-label="Change this message"
      >
        <.pencil />
      </button>
      <button
        type="button"
        class="icon"
        phx-click="agent_drop"
        phx-value-id={@message.id}
        title="Take back"
        aria-label="Take this message back"
      >
        <.cross />
      </button>
    </li>
    """
  end

  defp why_waiting(%{held: true}, _agent), do: nil

  defp why_waiting(%{given: true}, %{questions: [_ | _]}),
    do: "The agent reads it once you have answered its question. It is not an answer to that"

  defp why_waiting(%{given: true}, _agent), do: "The agent reads it at its next step"
  defp why_waiting(_message, _agent), do: "It is sent when the agent is done"

  # Both say how it is. Beside a question a verb would read as an answer to it.
  defp modes(used) do
    auto =
      if used == [],
        do: "The agent runs and changes everything without asking",
        else: "The agent asks until a new conversation, as it used #{Enum.join(used, " and ")}"

    [
      {:ask, "Asks first", "Before it changes something or runs code, the agent asks you"},
      {:auto, "Auto", auto}
    ]
  end

  attr :agent, :map, required: true

  # The model and the effort: closed it names them, open it changes them.
  defp choice(assigns) do
    ~H"""
    <details
      id="agent-choice"
      class="choice"
      phx-mounted={JS.ignore_attributes(["open"])}
      phx-click-away={close("#agent-choice")}
      phx-window-keydown={close("#agent-choice")}
      phx-key="Escape"
    >
      <summary title="Model and effort">
        <span class="sr">Model and effort: </span>{chosen(@agent)}
      </summary>
      <div class="pop">
        <.options
          what="model"
          title="Model"
          names={Choice.models()}
          now={@agent.choice.model}
          default={@agent.default.model}
        />
        <.options
          what="effort"
          title="Effort"
          names={Choice.efforts()}
          now={@agent.choice.effort}
          default={@agent.default.effort}
        />
        <p class="mute">
          {if @agent.answered, do: "The last answer came from #{@agent.answered}. "}Counts from your next message on.
        </p>
        <p :for={server <- @agent.servers} class="mute" title={server.address}>
          {server.name}: {server_state(server.state)}
        </p>
        <.link :if={@agent.servers == []} class="link" patch={Paths.settings() <> "#connections"}>
          Connect Linear or GitHub…
        </.link>
        <.link class="link" patch={Paths.settings()}>Settings</.link>
      </div>
    </details>
    """
  end

  @doc "What Claude Code says of a server, in words."
  def server_state("connected"), do: "connected"
  def server_state("needs-auth"), do: "not signed in"
  def server_state("failed"), do: "can't be reached"
  def server_state("pending"), do: "not connected yet"
  def server_state(other), do: other

  defp close(id), do: JS.remove_attribute("open", to: id)

  attr :guide, :map, required: true

  # The project's `AGENTS.md`: that it goes along, what it says, and the switch.
  defp guide(assigns) do
    goes? = Guide.version(assigns.guide) != nil
    some? = goes? and (assigns.guide.cut or assigns.guide.left_out != [])

    title =
      cond do
        some? -> "Only a part of #{assigns.guide.name} goes along"
        goes? -> "#{assigns.guide.name} goes along"
        true -> "#{assigns.guide.name} is not used"
      end

    # Four characters to a token, about.
    size = div(Guide.size(assigns.guide), 4)

    assigns =
      assign(assigns,
        size: size,
        goes?: goes?,
        title: title,
        loud: some? or assigns.guide.problem != nil
      )

    ~H"""
    <details
      id="agent-guide"
      class={["memory guide", @loud && "loud", !@goes? && "off"]}
      phx-mounted={JS.ignore_attributes(["open"])}
      phx-click-away={close("#agent-guide")}
      phx-window-keydown={close("#agent-guide")}
      phx-key="Escape"
    >
      <summary phx-click="agent_guide" title={@title}>
        <span class="sr">{@title}</span>
        <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
          <path
            d={"M3 1.5h5.5L11 4v8.5H3zM5 5.5h4M5 7.5h4M5 9.5h2.5" <> if(@goes?, do: "", else: "M1 1l12 12")}
            fill="none"
            stroke="currentColor"
            stroke-width="1.2"
            stroke-linejoin="round"
          />
        </svg>
      </summary>
      <div class="pop">
        <div class="guide-top">
          <strong>{@guide.name}</strong>
          <div class="seg" role="group" aria-label={"Whether #{@guide.name} is used"}>
            <button
              :for={{on, label} <- [{true, "On"}, {false, "Off"}]}
              type="button"
              class={@guide.on == on && "on"}
              aria-pressed={to_string(@guide.on == on)}
              phx-click="agent_use_guide"
              phx-value-on={to_string(on)}
            >
              {label}
            </button>
          </div>
        </div>
        <p :if={@guide.on} class="mute">
          This project’s text for agents. It goes along with your first question, and again when it
          has changed. It takes about {tokens(@size)} tokens of the agent’s memory, and can’t allow
          the agent anything.
        </p>
        <p :if={!@guide.on} class="mute">
          Not used in this project. What the agent has read of it stays in this conversation.
        </p>
        <p :if={@guide.problem} class="amber">{visible(@guide.problem)}</p>
        <p :if={@guide.cut} class="amber">
          Too long: only the first {div(Guide.most(), 1_000)} KB go along.
        </p>
        <p :for={why <- @guide.left_out} class="amber">{visible(why)}</p>
        <div
          :if={@guide.files != []}
          class="guide-text"
          tabindex="0"
          role="region"
          aria-label="Its text"
        >
          <%= for {file, n} <- Enum.with_index(@guide.files) do %>
            <p :if={n > 0} class="mute">{visible(file.name)}</p>
            <pre class="mono" phx-no-format>{visible(file.text)}</pre>
          <% end %>
        </div>
      </div>
    </details>
    """
  end

  # From here on the ring says its number, in the colour of a warning.
  @nearly_full 80

  attr :memory, :map, required: true
  attr :idle, :boolean, required: true

  # How full the agent's memory is: a small ring, and more on a click.
  defp memory(assigns) do
    percent = min(100, div(assigns.memory.used * 100, assigns.memory.room))
    assigns = assign(assigns, percent: percent, loud: percent >= @nearly_full)

    ~H"""
    <details
      id="agent-memory"
      class={["memory", @loud && "loud"]}
      phx-mounted={JS.ignore_attributes(["open"])}
      phx-click-away={close("#agent-memory")}
      phx-window-keydown={close("#agent-memory")}
      phx-key="Escape"
    >
      <summary title={"The agent’s memory is #{@percent}% full"}>
        <span class="sr">The agent’s memory is {@percent}% full</span>
        <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
          <circle cx="7" cy="7" r="5" />
          <circle cx="7" cy="7" r="5" pathLength="100" stroke-dasharray={"#{@percent} 100"} />
        </svg>
        <span :if={@loud} aria-hidden="true">{@percent}%</span>
      </summary>
      <div class="pop">
        <p>
          The agent’s memory of this conversation is {@percent}% full: {tokens(@memory.used)} of {tokens(
            @memory.room
          )} tokens.
        </p>
        <p class="mute">
          Shortly before it is full, Claude Code sums the conversation up by itself and goes on.
          Details can get lost. For something new, a new conversation is better.
        </p>
        <button :if={@idle} type="button" class="btn" phx-click="agent_new">New conversation</button>
      </div>
    </details>
    """
  end

  defp tokens(count) when count < 1_000, do: to_string(count)
  defp tokens(count), do: "#{div(count, 1_000)}k"

  attr :what, :string, required: true
  attr :title, :string, required: true
  attr :names, :list, required: true
  attr :now, :string, required: true
  attr :default, :string, required: true

  defp options(assigns) do
    ~H"""
    <div role="group" aria-label={@title}>
      <div class="mute">{@title}</div>
      <div class="seg">
        <button
          :for={name <- [nil | @names]}
          type="button"
          class={@now == name && "on"}
          aria-pressed={to_string(@now == name)}
          phx-click="agent_choose"
          phx-value-what={@what}
          phx-value-name={name || ""}
        >
          {if name, do: named(name), else: default(@default)}
        </button>
      </div>
    </div>
    """
  end

  defp default(nil), do: "Default"
  defp default(name), do: "Default (#{named(name)})"

  @doc "A model or an effort by its name on the page."
  def named("xhigh"), do: "Extra high"

  # A full name stays as it is.
  def named(name),
    do: if(name in (Choice.models() ++ Choice.efforts()), do: String.capitalize(name), else: name)

  # The model that answered, as soon as one has, and else the one that is asked for.
  defp chosen(%{choice: choice, default: default, answered: answered}) do
    model =
      cond do
        answered -> short(answered)
        name = choice.model || default.model -> short(name)
        true -> "Default model"
      end

    case choice.effort || default.effort do
      nil -> model
      effort -> "#{model} · #{named(effort)}"
    end
  end

  # `claude-opus-9-1-20990101` is `Opus 9.1`. A name of another form stays as it is.
  defp short("claude-" <> rest = full) do
    case Regex.run(~r/\A([a-z]+)-(\d+)(?:-(\d{1,2}))?(?:-\d{8})?(\[1m\])?\z/, rest) do
      [_, name, major | more] ->
        minor = Enum.at(more, 0, "")
        String.capitalize(name) <> " " <> major <> if(minor == "", do: "", else: "." <> minor)

      nil ->
        full
    end
  end

  defp short(name), do: named(name)

  defp status(%{questions: [_ | _]}), do: "The agent asks for permission"
  defp status(%{status: :idle}), do: ""
  defp status(%{status: :running, summing: true}), do: "The agent sums the conversation up"
  defp status(_agent), do: "The agent works"

  @doc false
  def changed(1), do: "1 unsaved change is the agent's"
  def changed(count), do: "#{count} unsaved changes are the agent's"

  attr :entry, :map, required: true
  attr :turns, :map, required: true
  attr :cut, :boolean, required: true
  attr :put_back, :map, default: nil, doc: "what the last undo took back"

  @doc "What was changed for a question, on one line, and *Undo* or *Put back*."
  def line(assigns) do
    targets = Map.get(assigns.turns.of, assigns.entry.turn, [])

    assigns =
      assign(assigns,
        said: Turns.said(targets),
        undo?: not assigns.cut and Turns.undoes?(targets),
        same: Turns.same(targets),
        stays: Turns.stays(targets),
        defines: assigns.turns |> Turns.defined(assigns.entry.turn) |> Turns.defines(targets),
        waits?: Enum.any?(targets, &(&1.state == :unsaved)),
        more: Turns.unsure(assigns.turns, assigns.entry.began, assigns.entry.ended)
      )

    ~H"""
    <div id={"agent-#{@entry.id}"} class="said changed" data-turn={@entry.turn}>
      <p :if={@said}>
        <.link :if={@waits?} patch={Paths.changes(@entry.turn)} class="link">{@said}</.link>
        <span :if={!@waits?} class="mute">{@said}</span>
        <button
          :if={@undo?}
          type="button"
          class="link"
          phx-click="agent_undo"
          phx-value-turn={@entry.turn}
          phx-disable-with="Undoing…"
          title={"Undo what is not saved of this. " <> Turns.keeps()}
        >
          Undo<span class="sr"> what was changed for this question</span>
        </button>
        <button
          :if={@put_back && @put_back.turn == @entry.turn}
          type="button"
          class="link"
          phx-click="agent_put_back"
          phx-disable-with="Putting back…"
        >
          Put back<span class="sr"> what was undone</span>
        </button>
      </p>
      <p :if={@same} class="mute small"><.words text={Changes.sentence(@same)} /></p>
      <p :if={@stays} class="mute small">{Changes.sentence(@stays)}</p>
      <p :if={@defines} class="mute small">{Changes.sentence(@defines)}</p>
      <p :if={@more > 0} class="mute small">{Turns.more(@more)}</p>
    </div>
    """
  end

  @doc "The entries of the conversation that have something to show."
  def shown(entries, turns) do
    Enum.reject(entries, fn
      %{kind: :changed, turn: turn} = entry ->
        not is_map_key(turns.of, turn) and Turns.defined(turns, turn) == [] and
          Turns.unsure(turns, entry.began, entry.ended) == 0

      _entry ->
        false
    end)
  end

  attr :entry, :map, required: true
  attr :rows, :list, required: true
  attr :idle, :boolean, required: true, doc: "whether something can be run now"

  @doc "One thing of the conversation: what was asked, said or done."
  def said(assigns) do
    ~H"""
    <div
      id={"agent-#{@entry.id}"}
      class={["said", @entry.kind]}
      role="group"
      aria-label={if @entry.kind == :question, do: "You asked", else: "The agent"}
      data-from={if @entry.kind == :question, do: "an earlier question", else: "the agent’s answer"}
    >
      <.entry entry={@entry} rows={@rows} idle={@idle} />
    </div>
    """
  end

  attr :entry, :map, required: true
  attr :rows, :list, required: true
  attr :idle, :boolean, required: true

  defp entry(%{entry: %{kind: :step}} = assigns) do
    ~H"""
    <details
      :if={@entry.result != "" or sent(@entry) != "" or @entry[:code] != nil}
      id={"step-#{@entry.id}"}
      phx-mounted={JS.ignore_attributes(["open"])}
    >
      <summary><.step entry={@entry} /></summary>
      <div :if={@entry[:code]} class="its-code">
        <.code lines={SourceLines.split(visible(@entry.code))} />
        <p class="mute small">
          {case @entry.state do
            :refused -> "This did not run."
            :stopped -> "This was stopped."
            _ -> "In the agent’s own session: it doesn’t know your names, nor you its."
          end}
          <button
            type="button"
            class="link small"
            phx-click="run_said"
            phx-value-id={@entry.id}
            disabled={!@idle}
          >
            Run it here
          </button>
        </p>
      </div>
      <p :if={sent(@entry) != ""} class="given mono mute" phx-no-format>{sent(@entry)}</p>
      <p :if={@entry.result != ""} class="given mono" phx-no-format>{@entry.result}</p>
    </details>
    <p :if={@entry.result == "" and sent(@entry) == "" and @entry[:code] == nil}>
      <.step entry={@entry} />
    </p>
    """
  end

  # Always all of it, however long it is and whatever comes after it.
  defp entry(%{entry: %{kind: :text}} = assigns),
    do: ~H"<.doc text={@entry.text} try={true} rows={@rows} named />"

  defp entry(%{entry: %{kind: :question}} = assigns) do
    {quoted, text} = About.quoted(assigns.entry.text, Map.get(assigns.entry, :pictures, 0))
    assigns = assign(assigns, quoted: quoted, text: text)

    ~H"""
    <p :if={@quoted != ""} class="quoted mono" phx-no-format><%= for {text?, part} <- About.parts(@quoted) do %><span class={text? && "text"}>{part}</span><% end %></p>
    <p :if={@text != ""} class="lines" phx-no-format>{@text}</p>
    <p :if={Map.get(@entry, :pictures, 0) > 0} class="mute small">{count(@entry.pictures)}</p>
    <p :if={@entry[:guide]} class="mute small">{with_guide(@entry)}</p>
    """
  end

  defp entry(%{entry: %{kind: :error}} = assigns),
    do: ~H|<.trouble><.words text={@entry.text} /></.trouble>|

  defp entry(assigns), do: ~H|<p class="lines">{@entry.text}</p>|

  defp with_guide(%{guide_gone: true, guide: name}), do: "#{name} no longer applies"
  defp with_guide(%{guide: name}), do: "With #{name}"

  defp count(1), do: "1 picture"
  defp count(pictures), do: "#{pictures} pictures"

  # All that went to one of the person's servers.
  defp sent(entry), do: visible(entry[:sent] || "")

  attr :steps, :list, required: true
  attr :state, :atom, required: true

  @doc "Several steps on one line."
  def steps(assigns) do
    count = Enum.count(assigns.steps, &(&1.state == assigns.state))

    assigns =
      assign(assigns,
        names: assigns.steps |> Enum.map(& &1.label) |> Enum.uniq(),
        count: if(count == 1, do: "one", else: count)
      )

    ~H"""
    <span class="step">
      <span class={["dot", @state]} title={state(@state)}></span><span class="sr">{state(@state)}: </span>
      <span>{length(@steps)} steps</span>
      <span class="mono mute">{Enum.join(@names, ", ")}</span>
      <span :if={Enum.any?(@steps, &other_commit?/1)} class="small amber">not the commit you allowed</span>
      <span :if={word = word(@state)} class={["small", @state == :failed && "bad"]}>{@count} {word}</span>
    </span>
    """
  end

  attr :entry, :map, required: true

  defp step(assigns) do
    ~H"""
    <span class="step">
      <span class={["dot", @entry.state]} title={state(@entry.state)}></span><span class="sr">{state(
        @entry.state
      )}: </span>
      <span>{@entry.label}</span>
      <span class="mono mute">{visible(@entry.what)}</span>
      <span :if={other_commit?(@entry)} class="small amber">not the commit you allowed</span>
      <span :if={word = word(@entry.state)} class={["small", @entry.state == :failed && "bad"]}>{word}</span>
    </span>
    """
  end

  # The answer of the tool (`crates/beamtalk-mcp/src/server/tools/flush.rs`) says what differs.
  defp other_commit?(%{tool: "commit", state: :ok, result: result}),
    do: result =~ "The commit isn't what was allowed"

  defp other_commit?(_step), do: false

  defp state(:running), do: "Running"
  defp state(:ok), do: "Done"
  defp state(:failed), do: "Failed"
  defp state(:refused), do: "Not allowed"
  defp state(:stopped), do: "Stopped"

  # An error is often what the agent wanted to see, so this says whose it is.
  defp word(:failed), do: "gave an error"
  defp word(:refused), do: "not allowed"
  defp word(:stopped), do: "stopped"
  defp word(_), do: nil

  attr :question, :map, required: true
  attr :parts, :list, required: true
  attr :whole, :boolean, required: true
  attr :more, :integer, required: true, doc: "how many questions wait behind this one"
  attr :used, :list, required: true, doc: "the person's own servers used so far"
  attr :auto, :boolean, required: true

  @doc "What the agent wants to do, for the person to decide."
  def question(assigns) do
    {parts, hidden} = if assigns.whole, do: {assigns.parts, nil}, else: cut(assigns.parts)
    # Not as `:parts`: showing all of them would then count as no change to the page,
    # which would go on showing the first lines, now with the buttons that allow.
    assigns = assign(assigns, shown: parts, hidden: hidden, before: before(assigns))

    ~H"""
    <div
      id={"agent-ask-" <> @question.id}
      class="ask may"
      role="group"
      aria-label="The agent asks for permission"
      data-end
    >
      <p>
        <strong>{if @question.tool == "evaluate",
          do: "Run code",
          else: heading_of(@question)}</strong>
        <span :if={subject = subject(@question)} class="mono">{subject}</span>
        <span :if={@more > 0} class="mute small">{@more} more after this</span>
      </p>
      <p :if={says = special(@question)} class="amber small">{says}</p>
      <p :if={@before != []} class="mute small">
        {Enum.join(@before, " and ")} {if length(@before) == 1, do: "was", else: "were"} used here{if @auto and
                                                                                                        not server?(
                                                                                                          @question
                                                                                                        ),
                                                                                                      do:
                                                                                                        ", so Auto asks"}.
      </p>
      <div :for={{kind, title, lines} <- @shown}>
        <p :if={title && kind != :field} class="mute small">{title}</p>
        <p :if={kind == :field} class="sent">
          <span class="mute small">{title}</span>
          <span class="lines" phx-no-format>{Enum.join(lines, "\n")}</span>
        </p>
        <.diff
          :if={kind == :diff}
          lines={lines}
          label="What would change"
          plain={@question.tool in ~w(change_file change_class_comment)}
        />
        <.code :if={kind == :code} lines={SourceLines.split(Enum.join(lines, "\n"))} />
        <p :if={kind == :text} class="mono lines" phx-no-format>{Enum.join(lines, "\n")}</p>
        <p :if={kind == :written} class="lines written" phx-no-format>{Enum.join(lines, "\n")}</p>
      </div>
      <p :if={@hidden} class="line">
        <span class="amber">{@hidden}</span>
        <button type="button" class="link" phx-click="agent_whole" phx-value-id={@question.id}>
          Show all to decide
        </button>
      </p>
      <p :if={@hidden == nil} class="line">
        <button
          type="button"
          class="btn"
          phx-click="agent_allow"
          phx-value-id={@question.id}
          phx-value-for="once"
        >
          Allow once
        </button>
        <button
          :if={not Permission.once?(@question.kind)}
          type="button"
          class="btn"
          phx-click="agent_allow"
          phx-value-id={@question.id}
          phx-value-for="kind"
          title={
            @question.kind != :code && not server?(@question) &&
              "What it edits or tests this way can run without another question"
          }
        >
          {if @question.kind == :code,
            do: "Allow all code for this turn",
            else: "Allow “#{@question.label}” for this turn"}
        </button>
      </p>
      <form id={"agent-no-" <> @question.id} class="line" phx-submit="agent_refuse">
        <input type="hidden" name="question" value={@question.id} />
        <input
          class="field"
          name="said"
          aria-label="What to tell the agent"
          placeholder="Tell it why, or what to do instead"
          autocomplete="off"
        />
        <button type="submit" class="btn">Don’t</button>
      </form>
    </div>
    """
  end

  # Why this asks although others may not (`BtAttach.Agent.Permission`).
  defp special(%{kind: "running_files"}),
    do: "This file can run commands, or tell an agent what to do."

  defp special(%{kind: "beamtalk_toml"}),
    do: "With another dependency, the next build runs code from it."

  defp special(%{cases: [_ | _] = cases, operation: operation}),
    do: Enum.map_join(cases, " ", &case_of(&1, operation))

  defp special(_question), do: nil

  defp case_of("removals", _save), do: "Code is gone from the files, or has another name there."

  defp case_of("others_changes", %{kind: :commit}),
    do: "It commits changes that aren't from this conversation."

  defp case_of("others_changes", %{kind: :push}),
    do:
      "It publishes commits that the agent didn't make in this conversation, or that a hook changed."

  defp case_of("others_changes", _save),
    do: "It saves changes that aren't from this conversation."

  defp case_of("main_branch", _commit),
    do: "This is the main branch, or no remote says which one is."

  # The servers whose texts may be behind a question. Its own is in its heading.
  defp before(%{used: used, question: question}) do
    case Servers.tool(question.kind) do
      {own, _tool} -> used -- [own]
      nil -> used
    end
  end

  # A tool of one of the person's own servers. Its name stays as it is written.
  defp server?(question), do: Servers.tool(question.kind) != nil

  defp heading_of(question),
    do: if(server?(question), do: question.label, else: String.capitalize(question.label))

  defp subject(%{tool: tool, input: input}) when is_map(input) do
    named = heading(tool, input)

    cond do
      "class" in named ->
        side = if "side" in named, do: " class"
        selector = if "selector" in named, do: " » #{bare(input["selector"])}"
        visible("#{input["class"]}#{side}#{selector}")

      "path" in named ->
        visible(input["path"])

      true ->
        nil
    end
  end

  defp subject(_question), do: nil

  # The inputs that the heading shows. Whatever isn't among them is shown below it.
  defp heading(tool, input) do
    names = Tools.heading(tool) -- ["side"]

    cond do
      names == ["path"] -> texts(names, input)
      "class" not in texts(names, input) -> []
      Claude.class_side?(tool, input) -> ["side" | texts(names, input)]
      true -> texts(names, input)
    end
  end

  defp texts(names, input), do: Enum.filter(names, &(is_binary(input[&1]) and input[&1] != ""))
end
