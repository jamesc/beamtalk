# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Changes do
  @moduledoc """
  The Changes view of `/next` (ADR 0169 Decision 1): what runs but is not on
  disk yet, which callers a change may have broken, saving or undoing it, and
  committing what was saved.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3, update: 3]

  alias BtAttach.Agent.Conversation
  alias BtAttach.Agent.Quoted
  alias BtAttach.Agent.Turns
  alias BtAttach.Facade
  alias BtAttach.Workspace
  alias BtAttachWeb.Live.Next.About
  alias BtAttachWeb.Live.Next.Branch
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Files
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.UnifiedDiff
  alias BtAttachWeb.Live.Warnings

  @objects_keep "Objects keep what is in them."

  # Changes that delete or move files: saving everything skips them, and each
  # one is saved on its own after a question (ADR 0113, ADR 0114).
  @confirmed %{
    "remove-class" => "Delete its file",
    "rename-class" => "Rename it on disk",
    "move-class" => "Move its file",
    "rename-method" => "Rename it on disk"
  }

  def init_assigns do
    %{
      changes: [],
      changes_cut: false,
      # What was changed for each question to an agent (`BtAttach.Agent.Turns`), and the
      # texts of those questions that are known.
      turns: Turns.none(),
      asked: %{},
      changes_error: nil,
      # Callers that a change left behind, as `findings/1`.
      findings: [],
      findings_error: nil,
      # Whether the workspace writes an accepted edit at once; nil until it was read,
      # `:unknown` when it could not be.
      autoflush: nil,
      closed_changes: MapSet.new(),
      saved: nil,
      save_error: nil,
      undone: nil,
      left: [],
      # What the last undo took back, for `put_back/1`: the edits of methods, the numbers of
      # their entries, and the question they were made for, if it was one.
      put_back: nil,
      git: nil,
      commit_message: "",
      commit_error: nil,
      committed: nil
    }
  end

  # ── What is not on disk ─────────────────────────────────────────────────────

  def load(socket) do
    case Facade.dispatch(:changes, %{turns: true}, RequestContext.build(socket)) do
      {:ok, rows, cut, turns} when is_list(rows) ->
        socket
        |> assign(
          turns: turns,
          changes: rows |> Enum.map(&change/1) |> with_applied(),
          changes_cut: cut == true,
          changes_error: nil
        )
        |> name_questions()

      other ->
        assign(socket, changes_error: Code.error_text(other))
    end
  end

  # Only for whom the agent works, as a question is nobody else's business.
  defp name_questions(%{assigns: %{agent: %{}, view: :changes} = assigns} = socket) do
    turns = Enum.flat_map(assigns.changes, & &1.turns) ++ List.wrap(of_turn(assigns.params))
    new = Enum.uniq(turns) -- Map.keys(assigns.asked)
    if new == [], do: socket, else: update(socket, :asked, &Map.merge(&1, questions(new)))
  end

  defp name_questions(socket), do: socket

  defp questions(turns) do
    for {turn, text} <- Conversation.questions(turns), into: %{}, do: {turn, in_short(text)}
  catch
    # The conversation restarts on its own.
    :exit, _ -> %{}
  end

  # What the person wrote, on one line.
  defp in_short(text) do
    {_quoted, text} = About.quoted(text, 1)
    text = text |> String.split() |> Enum.join(" ")

    cond do
      text == "" -> "a picture"
      String.length(text) > 80 -> String.slice(text, 0, 80) <> "…"
      true -> text
    end
  end

  @doc "The changes to show: all, or those that were made for one question."
  def shown(changes, nil), do: changes
  def shown(changes, turn), do: Enum.filter(changes, &(turn in &1.turns))

  @doc "Which question the changes are shown of, or nil."
  def of_turn(%{"turn" => turn}) when is_binary(turn), do: turn
  def of_turn(_params), do: nil

  @doc "What `Turns` says in part of a line, as a line of its own."
  def sentence(<<first::utf8, rest::binary>>), do: String.upcase(<<first::utf8>>) <> rest <> "."

  @doc "What was changed for the question the page shows (`of_turn/1`)."
  def targets(turns, turn), do: Map.get(turns.of, turn, [])

  @doc "The same in words, with what undoing would leave."
  def said_of(turns, turn) do
    targets = targets(turns, turn)

    [
      Turns.said(targets) || "nothing in the list",
      Turns.same(targets),
      Turns.stays(targets),
      turns |> Turns.defined(turn) |> Turns.defines(targets)
    ]
    |> Enum.reject(&is_nil/1)
    |> Enum.join("; ")
  end

  @doc "A question in words. One of another IDE, or of a conversation that is deleted, has none."
  def question(asked, turn) do
    case asked do
      %{^turn => text} -> "“#{text}”"
      _ -> "a question in another conversation"
    end
  end

  @doc """
  Read which callers do not fit what they call since it changed (ADR 0105). The
  workspace keeps the list: a caller is off it once it fits again.
  """
  def load_findings(socket) do
    case Facade.dispatch(:reload_findings, %{}, RequestContext.build(socket)) do
      {:ok, findings} when is_list(findings) ->
        assign(socket, findings: findings(findings), findings_error: nil)

      other ->
        assign(socket, findings: [], findings_error: Code.error_text(other))
    end
  end

  # One entry for each message about the same methods: a method that sends twice what
  # is gone has two findings that read the same.
  defp findings(findings) do
    findings
    |> Enum.map(fn finding ->
      sites =
        for %{method: method} = site <- finding.sites, method != nil do
          side = if site[:class_side], do: "class", else: "instance"
          %{class: finding.owner, side: side, selector: method}
        end

      %{
        class: finding.owner,
        sites: sites |> Enum.uniq() |> Enum.sort_by(&{&1.side, &1.selector}),
        message: finding.message,
        note: finding.note
      }
    end)
    |> Enum.uniq()
    |> Enum.sort_by(&{&1.class, &1.sites, &1.message})
  end

  @doc "What is said about the method shown, if a change left it behind."
  def about(findings, %{class: class, side: side, selector: selector}) do
    site = %{class: class, side: side, selector: selector}
    for finding <- findings, site in finding.sites, uniq: true, do: said(finding)
  end

  @doc "A finding in words."
  def said(%{message: message, note: nil}), do: message
  def said(%{message: message, note: note}), do: "#{message} (#{note})"

  def load_autoflush(socket) do
    on = Facade.dispatch(:autoflush, %{}, RequestContext.build(socket))
    assign(socket, :autoflush, if(is_boolean(on), do: on, else: :unknown))
  end

  @doc "When an accepted edit gets to its file, where that isn't plain from the page."
  def autoflush(on, changes) do
    cond do
      Enum.any?(changes, & &1.holds_autoflush) ->
        "Autoflush is on, but writes nothing until the agent's changes are saved or undone."

      on == :unknown ->
        "Whether autoflush is on could not be read."

      on ->
        "Autoflush is on: an accepted edit goes to its file at once."

      on == false and Enum.any?(changes, &(&1.kind == "file")) ->
        "What you accept waits here until you save it. Code runs already."

      on == false and changes != [] ->
        "What you accept runs at once, and waits here until you save it."

      true ->
        nil
    end
  end

  defp change(row) do
    method? = row.selector != "(class)"
    side = Map.get(row, :side) || "instance"
    lines = diff_lines(row.diff)
    # What the page calls it: a class that only moved keeps its name, and one that only
    # got another comment keeps its code.
    shown =
      cond do
        Map.get(row, :moved) -> "move-class"
        comment?(row.kind, lines) -> "class-comment"
        new_file?(row.kind, lines) -> "new-file"
        true -> row.kind
      end

    hidden_with = Map.get(row, :hidden_with)

    %{
      key: key(row, method?, side) <> if(hidden_with, do: " hidden", else: ""),
      class: row.class,
      selector: if(method?, do: row.selector),
      name: name(row, method?),
      what: what(shown, Map.get(row, :was)),
      was: Map.get(row, :was),
      by: if(row.author_kind == "agent", do: "Agent", else: "You"),
      to: open_path(row, method?, side),
      lines: lines,
      confirm: Map.get(@confirmed, shown),
      undo: if(row.kind == "file", do: "file", else: Workspace.revert_selector(row)),
      kind: row.kind,
      files: Map.get(row, :files, []),
      undoes: undoes(shown, lines),
      side: Map.get(row, :side),
      savable: row.flushable,
      agent_seqs: Map.get(row, :agent_seqs, []),
      # Of a file: every unsaved edit of it.
      file_seqs: Map.get(row, :file_seqs, []),
      # The questions to an agent that it was made for.
      turns: Map.get(row, :turns, []),
      # Set when a later try of the method runs in place of this change.
      hidden_with: hidden_with,
      holds_autoflush: Map.get(row, :holds_autoflush, false)
    }
  end

  # A class can wait both as new and as redefined, and a method both renamed and
  # edited, so the kind is in the key.
  defp key(%{kind: kind} = row, true, side) when kind in ["rename-method", "remove-method"],
    do: Enum.join([row.class, side, row.selector, kind], " ")

  defp key(row, true, side), do: Enum.join([row.class, side, row.selector], " ")
  defp key(row, false, side), do: Enum.join([row.class, side, row.kind], " ")

  # What confirming a change applies: a method's rename with everything else that
  # waits under that name, because the workspace saves both sides of the class; a
  # class's change with every other one of that class, because the workspace saves a
  # class as a whole. What was edited in a class that goes is not saved.
  defp with_applied(changes) do
    for change <- changes do
      applied =
        if change.selector,
          do:
            Enum.filter(changes, &(&1.class == change.class and &1.selector == change.selector)),
          else: saved_with(changes, change)

      Map.put(change, :applies, applied |> Enum.map(& &1.name) |> Enum.uniq())
    end
  end

  defp saved_with(changes, change) do
    [
      change
      | Enum.filter(
          changes,
          &(&1.class == change.class and
              (&1.confirm != nil or (&1.savable and change.what != "Class removed")))
        )
    ]
  end

  defp name(%{class: class, side: "class", selector: selector}, true),
    do: "#{class} class » #{selector}"

  defp name(%{class: class, selector: selector}, true), do: "#{class} » #{selector}"
  defp name(%{class: class}, false), do: class

  defp what("rename-" <> _, was) when is_binary(was), do: "Renamed from #{was}"
  defp what(kind, _was), do: what(kind)

  defp what("new-class"), do: "New class"
  defp what("class-comment"), do: "Comment"
  defp what("file"), do: "File"
  defp what("new-file"), do: "New file"
  defp what("class-def"), do: "Class redefined"
  defp what("remove-class"), do: "Class removed"
  defp what("remove-method"), do: "Method removed"
  defp what("rename-" <> _), do: "Renamed"
  defp what("move-class"), do: "Moved"
  defp what(_kind), do: nil

  # A redefinition that is only of the class's comment: the lines before the first other one.
  # Further down, a line that starts like this can be part of a string.
  defp comment?("class-def", lines) do
    {comment, rest} = Enum.split_while(lines, &String.starts_with?(&1.text, "///"))
    changed? = &(&1.kind != :context)
    Enum.any?(comment, changed?) and not Enum.any?(rest, changed?)
  end

  defp comment?(_kind, _lines), do: false

  # Of an empty file that got a text, it can't be told from here.
  defp new_file?("file", [_ | _] = lines),
    do: hd(lines).kind == :add and Enum.all?(lines, &(&1.kind in [:add, :note]))

  defp new_file?(_kind, _lines), do: false

  # What an undo does, and what becomes of the objects that are running.
  defp undoes("new-class", _lines),
    do: "The class is removed from the running system, and its running objects are stopped."

  defp undoes("remove-class", _lines), do: "The class comes back. The objects it had do not."

  defp undoes("file", _lines), do: "The text on disk counts again."
  defp undoes("new-file", _lines), do: "What isn't on disk of it is gone."

  defp undoes("class-comment", _lines), do: "Its earlier comment comes back. " <> @objects_keep

  defp undoes("class-def", _lines),
    do: "Its earlier code comes back. Objects lose the fields that code does not have."

  defp undoes("remove-" <> _, _lines), do: "It comes back. " <> @objects_keep
  defp undoes("move-class", _lines), do: "Its file goes back to where it was. " <> @objects_keep
  defp undoes("rename-" <> _, _lines), do: "It gets its old name back. " <> @objects_keep

  # A method that the file does not have has only new lines.
  defp undoes(kind, [_ | _] = lines) when kind in ["instance", "class"] do
    if Enum.all?(lines, &(&1.kind == :add)),
      do: "The method is removed from the running system. " <> @objects_keep,
      else: "Its earlier code comes back. " <> @objects_keep
  end

  defp undoes(_kind, _lines), do: "Its earlier code comes back. " <> @objects_keep

  defp open_path(%{kind: "file", class: path}, _method?, _side), do: Paths.file(path)
  defp open_path(%{kind: "remove-class"}, _method?, _side), do: nil
  defp open_path(%{kind: "remove-method", class: class}, _method?, _side), do: Paths.class(class)
  defp open_path(row, true, side), do: Paths.method(row.class, side, row.selector)
  defp open_path(row, false, _side), do: Paths.class(row.class)

  @doc """
  A unified diff as lines for `Next.Components.diff/1`, without its file headers.
  The workspace writes `gap`, a space, between the marker and the line; Git does not.
  """
  def diff_lines(diff, gap \\ " ") do
    lines =
      for %{kind: kind, marker: marker, content: text} <- UnifiedDiff.parse(diff),
          kind != :meta do
        text = String.replace_prefix(text, gap, "")
        # What the workspace says about the difference, and not where in the file it is.
        note = kind == :hunk && Regex.run(~r/\A@@ (?!-|line \d)(.+) @@\z/, text)

        if note,
          do: %{kind: :note, marker: "", text: List.last(note), indent: 0},
          else: %{kind: kind, marker: marker, text: text, indent: SourceLines.indent(text)}
      end

    # What doesn't show is spelled out, but not the line ends of a file from Windows.
    windows? = Enum.all?(lines, &(&1.kind in [:hunk, :note] or String.ends_with?(&1.text, "\r")))

    lines =
      for line <- lines do
        text = if windows?, do: String.trim_trailing(line.text, "\r"), else: line.text
        %{line | text: Quoted.visible(text)}
      end

    # A hunk's header stands for the lines left out before it; nothing is before the first.
    Enum.drop_while(lines, &(&1.kind == :hunk))
  end

  def toggle(socket, key) do
    update(socket, :closed_changes, fn closed ->
      if MapSet.member?(closed, key),
        do: MapSet.delete(closed, key),
        else: MapSet.put(closed, key)
    end)
  end

  @doc "Leave one line for each of `keys`, or open every change when that is so already."
  def fold_all(socket, keys) do
    update(socket, :closed_changes, fn closed ->
      if Enum.all?(keys, &(&1 in closed)),
        do: MapSet.new(),
        else: MapSet.union(closed, MapSet.new(keys))
    end)
  end

  # ── Saving ──────────────────────────────────────────────────────────────────

  @doc "Write every change to disk, except the ones that ask first."
  def save(socket), do: flush(socket, %{})

  @doc "Write one change that deletes or renames on disk."
  def save_confirmed(socket, key) do
    case Enum.find(socket.assigns.changes, &(&1.key == key and &1.confirm != nil)) do
      %{class: class, selector: nil} ->
        flush(socket, %{class: class, confirm_destructive: true})

      %{class: class, selector: selector} ->
        flush(socket, %{class: class, selector: selector, confirm_destructive: true})

      nil ->
        socket
    end
  end

  defp flush(socket, params) do
    before = load_git(socket).assigns.git
    # A rename leaves its old file, which the workspace doesn't count as written.
    waiting = Enum.flat_map(socket.assigns.changes, & &1.files)

    case Facade.dispatch(:flush, params, RequestContext.build(socket)) do
      {:ok, summary} ->
        socket
        |> tell(
          saved: saved_text(summary),
          save_error: Workspace.format_flush_conflicts(summary),
          committed: nil
        )
        |> load()
        |> load_git()
        |> tick_saved(List.wrap(summary["files"] || summary[:files]), waiting, before)

      other ->
        tell(socket, save_error: Code.error_text(other))
    end
  end

  @doc "Say what was done elsewhere that is now in the list."
  def say(socket, text),
    do: tell(socket, undone: text, committed: nil)

  # What was said about the last thing done goes when the next one is done.
  defp tell(socket, said) do
    socket
    |> assign(saved: nil, save_error: nil, undone: nil, left: [], put_back: nil)
    |> assign(said)
  end

  @doc "Drop what was said about the last thing done, once another view is shown."
  def leave(%{assigns: %{view: :changes}} = socket), do: socket

  def leave(socket),
    do: assign(socket, saved: nil, undone: nil, left: [], put_back: nil, committed: nil)

  # ── Undoing ─────────────────────────────────────────────────────────────────

  @doc """
  Take one change back out of the running system. The workspace refuses when that
  would lose something else, and its answer says what.
  """
  def undo(socket, key) do
    case Enum.find(socket.assigns.changes, &(&1.key == key and &1.undo != nil)) do
      nil -> socket
      change -> undo_change(socket, change)
    end
  end

  defp undo_change(socket, %{undo: "file", kind: "file", file_seqs: seqs, name: name}),
    do: undo_entries(socket, seqs, "Undone: #{name}.", [])

  # The tries that hide the change go with it.
  defp undo_change(socket, %{hidden_with: [_ | _] = seqs, name: name} = change),
    do: undo_entries(socket, seqs, "Undone: #{name}.", [change])

  defp undo_change(socket, %{class: class, undo: selector, side: side, name: name} = change) do
    params = %{class: class, selector: selector, side: side}

    case Facade.dispatch(:revert, params, RequestContext.build(socket)) do
      {:ok, _class, seqs} ->
        socket
        |> tell(undone: "Undone: #{name}.", put_back: to_put_back([change], seqs, nil))
        |> Code.load_rows()
        |> load()

      other ->
        tell(socket, save_error: Code.error_text(other))
    end
  end

  @doc """
  The unsaved entries that an agent made, which `undo_agent/1` takes back. None when
  the list is cut: undoing part of an agent's edits of a method would stop at one of
  them.
  """
  def agent_seqs(_changes, true), do: []
  def agent_seqs(changes, _cut), do: changes |> Enum.flat_map(& &1.agent_seqs) |> Enum.uniq()

  @doc """
  The question before `undo_agent/1`: what stays, and what becomes of the objects.
  """
  def agent_question(changes) do
    named = fn kind ->
      for %{kind: ^kind, class: class, by: "Agent", agent_seqs: [_ | _]} <- changes, do: class
    end

    objects =
      case {named.("new-class"), named.("class-def")} do
        {[], []} ->
          [@objects_keep]

        {new, redefined} ->
          [
            new != [] && "Running objects of #{Enum.join(new, ", ")} are stopped.",
            redefined != [] &&
              "Objects of #{Enum.join(redefined, ", ")} lose the fields the earlier code does not have."
          ]
      end

    ["Undo everything the agent changed that is not on disk? What you edited after it stays."]
    |> Enum.concat(Enum.filter(objects, & &1))
    |> Enum.join(" ")
  end

  @doc """
  Take back everything an agent changed and nobody saved, in one step. The workspace
  leaves alone what was edited since, and says which.
  """
  def undo_agent(%{assigns: %{changes: changes, changes_cut: cut}} = socket) do
    case agent_seqs(changes, cut) do
      [] -> socket
      seqs -> undo_entries(socket, seqs, "The agent's changes are undone.", agents(changes))
    end
  end

  defp agents(changes), do: Enum.filter(changes, &(&1.agent_seqs != []))

  @doc """
  Take back what was changed for one question to an agent and nobody saved. Its conversation
  shows what became of it, and the agent is told with the next question. Returns the reason,
  or nil, and the page.
  """
  def undo_turn(socket, turn) do
    ctx = RequestContext.build(socket)

    # Read again, as the page may show less than there is now.
    with {:ok, _rows, false, before} <- Facade.dispatch(:changes, %{turns: true}, ctx),
         {:ok, seqs} <- Turns.undoing(before, turn),
         reverted = revert(seqs, ctx),
         {:ok, undone, left, later} <- became(reverted, before, turn, ctx) do
      left = left ++ Turns.saved(before, turn) ++ Turns.only_defined(later, turn)
      if undone != [] or left != [], do: note(turn, undone, left)

      socket =
        socket
        |> tell(
          undone: if(undone != [], do: "Undone: #{names(undone)}."),
          left: Enum.map(left, &Workspace.left_text/1),
          put_back: to_put_back(undone, seqs_undone(reverted), turn)
        )
        |> Code.load_rows()
        |> load()

      {nil, socket}
    else
      {:ok, _rows, _cut, _turns} -> {not_undone({:error, :cut}), socket}
      other -> {not_undone(other), socket}
    end
  end

  # Not known when the answer didn't come.
  defp seqs_undone({:ok, _count, _left, seqs}), do: seqs
  defp seqs_undone(_no_answer), do: []

  # What was undone and what was left, both from one look at the list.

  # The undo has happened, so it is told also when the list can't be read in full again.
  defp became({:ok, count, left, _seqs}, before, turn, ctx) do
    case Facade.dispatch(:changes, %{turns: true}, ctx) do
      {:ok, _rows, false, later} -> {:ok, Turns.gone(before, later, turn), left, later}
      _ when count > 0 -> {:ok, Turns.not_left(before, left, turn), left, before}
      _ -> {:ok, [], left, before}
    end
  end

  # The workspace can have undone it although its answer didn't come, and can still be at it.
  defp became({:error, {:unreachable, _}}, before, turn, ctx) do
    with {:ok, _rows, false, later} <- Facade.dispatch(:changes, %{turns: true}, ctx),
         [_ | _] = undone <- Turns.gone(before, later, turn) do
      {:ok, undone, Turns.not_gone(before, undone, turn), later}
    else
      _ -> {:error, :not_known}
    end
  end

  defp became(refused, _before, _turn, _ctx), do: refused

  defp revert([], _ctx), do: {:ok, 0, [], []}
  defp revert(seqs, ctx), do: Facade.dispatch(:revert_entries, %{seqs: seqs}, ctx)

  defp not_undone({:error, :working}), do: "The agent still works on this. Stop it first."

  defp not_undone({:error, :cut}),
    do:
      "There are too many changes to know all that belong to this question. Undo them one by one."

  defp not_undone({:error, :not_known}),
    do:
      "The project did not answer, so it is not certain whether this was undone. Look at the changes before you try again."

  defp not_undone(other), do: Code.error_text(other)

  defp note(turn, undone, left) do
    {text, told} = Turns.undone(questions([turn])[turn], undone, left, &Workspace.left_text/2)
    Conversation.undone(turn, text, told)
  catch
    :exit, _ -> :ok
  end

  @doc "`undo_turn/2` on the page of the changes."
  def undo_shown(socket, turn) do
    case undo_turn(socket, turn) do
      {nil, socket} -> socket
      {error, socket} -> tell(socket, save_error: error)
    end
  end

  @doc """
  Make the edits again that the last undo took back, for as long as the page says what was
  undone. The workspace leaves alone what was edited since. Returns the reason, or nil, and
  the page.
  """
  def put_back(%{assigns: %{put_back: nil}} = socket), do: {nil, socket}

  def put_back(%{assigns: %{put_back: %{edits: edits, seqs: seqs, turn: turn}}} = socket) do
    case Facade.dispatch(:put_back_entries, %{seqs: seqs}, RequestContext.build(socket)) do
      {:ok, count, left} ->
        stays = Enum.map(left, &{&1.class, &1.selector})
        back = Enum.reject(edits, &({&1.class, &1.selector} in stays))
        if turn != nil and count > 0, do: note_back(turn, back)

        socket =
          socket
          |> tell(
            undone: if(count > 0, do: "Put back: #{names(back)}."),
            left: Enum.map(left, &Workspace.left_text/1)
          )
          |> Code.load_rows()
          |> load()

        {nil, socket}

      other ->
        {Code.error_text(other), socket}
    end
  end

  @doc "`put_back/1` on the page of the changes."
  def put_back_shown(socket) do
    case put_back(socket) do
      {nil, socket} -> socket
      # What was undone stays there, with the button to try once more.
      {error, socket} -> assign(socket, save_error: error, left: [])
    end
  end

  # Only edits of methods can be put back.
  defp to_put_back(_undone, [], _turn), do: nil

  defp to_put_back(undone, seqs, turn) do
    case Enum.filter(undone, & &1.selector) do
      [] -> nil
      edits -> %{edits: edits, seqs: seqs, turn: turn}
    end
  end

  defp names(targets), do: Enum.map_join(targets, ", ", & &1.name)

  defp note_back(turn, back) do
    {text, told} = Turns.put_back(questions([turn])[turn], back)
    Conversation.undone(turn, text, told)
  catch
    :exit, _ -> :ok
  end

  defp undo_entries(socket, seqs, undone, targets) do
    case Facade.dispatch(:revert_entries, %{seqs: seqs}, RequestContext.build(socket)) do
      {:ok, reverted, left, undone_seqs} ->
        socket
        |> tell(
          undone: if(reverted > 0, do: undone),
          left: Enum.map(left, &Workspace.left_text/1),
          put_back: if(reverted > 0, do: to_put_back(targets, undone_seqs, nil))
        )
        |> Code.load_rows()
        |> load()

      other ->
        tell(socket, save_error: Code.error_text(other))
    end
  end

  # Files, not changes: the workspace also counts edits that a later one replaced.
  defp saved_text(summary) do
    written =
      case length(List.wrap(summary["files"] || summary[:files])) do
        0 -> "Nothing was written."
        files -> "Saved. #{count(files, "file")} written."
      end

    # A class that moved and could not be loaded as its file now says.
    warnings = List.wrap(summary["warnings"] || summary[:warnings])
    Warnings.below(written, warnings)
  end

  def count(n, word, more \\ "s")
  def count(1, word, _more), do: "1 #{word}"
  def count(n, word, more), do: "#{n} #{word}#{more}"

  # ── Committing ──────────────────────────────────────────────────────────────

  @doc """
  Read what Git sees. Outside a repository (or without Git) `git` is
  `{:none, reason}` and the page offers no commit.
  """
  def load_git(socket) do
    git =
      case Facade.dispatch(:git_status, %{}, RequestContext.build(socket)) do
        {:ok, %{files: files} = status} ->
          rows =
            for %{path: path, index: index, worktree: worktree} <- in_git(files) do
              staged = index not in [:unmodified, :untracked, nil]

              %{
                path: path,
                in: staged,
                more: staged and worktree not in [:unmodified, nil],
                deleted: :deleted in [index, worktree],
                # Git can bring back only a file it knows.
                discard: worktree not in [:unmodified, :untracked, :ignored, nil]
              }
            end

          %{branch: status.branch, files: rows, cut: Map.get(status, :truncated) == true}

        {:error, reason} when elem(reason, 1) == :file_not_found ->
          {:none, "This project isn't a Git repository, so there's nothing to commit to."}

        other ->
          {:none, "No commit from here: #{Code.error_text(other)}"}
      end

    socket |> assign(:git, git) |> Branch.load() |> Files.again()
  end

  @doc "The files of a status that could be committed."
  def in_git(files), do: Enum.reject(files, &(&1.index == :ignored))

  @doc "Put `path` into the next commit, or take it out."
  def toggle_file(%{assigns: %{git: %{files: files}}} = socket, path) do
    ctx = RequestContext.build(socket)

    case Enum.find(files, &(&1.path == path)) do
      nil -> socket
      %{in: true, more: false} -> git(socket, Facade.dispatch(:git_unstage, %{path: path}, ctx))
      _ -> git(socket, Facade.dispatch(:git_stage, %{path: path}, ctx))
    end
  end

  def toggle_file(socket, _path), do: socket

  def commit(socket, message) do
    message = String.trim(message)
    # Before the tick, which reads Git again: this is the branch that the person saw.
    shown = Branch.shown(socket.assigns.branch)
    socket = socket |> assign(:commit_message, message) |> tick_only_file(message)

    cond do
      message == "" ->
        assign(socket, :commit_error, "Say what changed first.")

      not match?(%{files: _}, socket.assigns.git) or
          not Enum.any?(socket.assigns.git.files, & &1.in) ->
        if socket.assigns.commit_error,
          do: socket,
          else: assign(socket, :commit_error, "Tick the files to commit first.")

      true ->
        in_commit = Enum.count(socket.assigns.git.files, & &1.in)
        params = %{message: message, branch: shown}
        reply = Facade.dispatch(:git_commit, params, RequestContext.build(socket))
        socket = committed(socket, reply)

        if socket.assigns.commit_error,
          do: socket,
          else:
            assign(socket,
              commit_message: "",
              committed: "Committed #{count(in_commit, "file")}."
            )
    end
  end

  # Another branch was checked out since the page was read, in a terminal for example.
  defp committed(socket, {:error, reason} = refused) when elem(reason, 1) == :stale_branch do
    text = Code.error_text(refused)

    socket
    |> load_git()
    |> assign(
      committed: nil,
      commit_error: "Not committed: #{text}. If that is right, commit again."
    )
  end

  defp committed(socket, reply), do: git(socket, reply)

  # What was just saved goes into the next commit, and so does a file that is gone
  # because its class got another name. Not a file that Git listed before, unless it was
  # wholly ticked: there may be something in it that was not made here. If that is so for
  # the file a class left, nothing is ticked, or the class would be in the commit twice.
  # Without the whole list of before, nothing either.
  defp tick_saved(%{assigns: %{git: %{files: files}}} = socket, saved, waiting, %{
         files: before,
         cut: false
       }) do
    known = for file <- before, not ticked?(file), into: MapSet.new(), do: file.path

    ours =
      for file <- files,
          names = if(file.deleted, do: saved ++ waiting, else: saved),
          Enum.any?(names, &names?(file.path, &1)),
          do: file

    if Enum.any?(ours, &(&1.deleted and &1.path in known)) do
      socket
    else
      ours
      |> Enum.reject(&(ticked?(&1) or &1.path in known))
      |> Enum.reduce_while(socket, fn file, socket ->
        socket = toggle_file(socket, file.path)
        # The next one that works would take the message away.
        {if(socket.assigns.commit_error, do: :halt, else: :cont), socket}
      end)
    end
  end

  defp tick_saved(socket, _saved, _waiting, _before), do: socket

  defp ticked?(file), do: file.in and not file.more

  # Whether Git's `path` is the file `saved`. A folder that is new to Git is listed as
  # one path, `src/shapes/`.
  defp names?(path, saved) do
    saved = "/" <> String.replace(to_string(saved), "\\", "/")

    if String.ends_with?(path, "/"),
      do: String.contains?(saved, "/" <> path),
      else: String.ends_with?(saved, "/" <> path)
  end

  # With one changed file there is nothing to choose.
  defp tick_only_file(socket, ""), do: socket

  defp tick_only_file(%{assigns: %{git: %{files: [%{in: false} = file], cut: false}}} = s, _),
    do: toggle_file(s, file.path)

  defp tick_only_file(socket, _message), do: assign(socket, :commit_error, nil)

  defp git(socket, reply) do
    case reply do
      {:ok, _} -> socket |> assign(commit_error: nil, committed: nil) |> load_git()
      other -> assign(socket, commit_error: Code.error_text(other), committed: nil)
    end
  end
end
