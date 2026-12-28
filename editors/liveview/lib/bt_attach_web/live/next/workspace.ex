# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Workspace do
  @moduledoc """
  The Workspace panel of `/next` (BT-7041): where code is written and run, and the
  list of what was run. It stays beside every view, so it never changes because
  another place is opened, and the list is kept with the tab's session, so it is
  still there after a lost connection or a reload.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [chevron: 1, code: 1, doc: 1]
  import Phoenix.LiveView, only: [connected?: 1, get_connect_params: 1, push_event: 3]

  alias BtAttach.HelpText
  alias BtAttach.SessionRegistry
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines

  # The most entries the list keeps, and the most of one text it shows.
  @kept 200
  @shown_lines 400
  @shown_chars 20_000

  # A text with more lines than this is folded.
  @open_lines 15

  # What is listed. `pending` is what runs now, and `pending_rest` the statements
  # typed after it, which run next. All of it is kept with the session.
  @listed [:entries, :entries_dropped, :pending, :pending_rest]

  def init_assigns,
    do: %{
      entries: [],
      entries_dropped: 0,
      pending: nil,
      pending_rest: [],
      work_open: true,
      # The row of statements ends with the one that runs now.
      work_stopped: false,
      # The session has gone to another page, and had not when the row began.
      work_taken: false,
      row_kept: false
    }

  @doc "Open or fold the panel. The page keeps which in the browser (`next_page.js`)."
  def open(socket, open?),
    do: socket |> assign(:work_open, open?) |> push_event("work_open", %{open: open?})

  @doc "Begin as the browser has it: folded when it was left folded, else open."
  def restore_open(socket),
    do: assign(socket, :work_open, get_connect_params(socket)["work_folded"] != true)

  @doc """
  Add what a run gave at the end of the list; nothing runs then. `rest` are the
  statements typed after it that will not run.
  """
  def add(socket, outcome, rest) do
    entry =
      Map.merge(outcome, %{rest: rest, id: System.unique_integer([:positive, :monotonic])})

    all = socket.assigns.entries ++ [entry]
    dropped = max(length(all) - @kept, 0)

    socket
    |> assign(entries: Enum.drop(all, dropped), pending: nil, pending_rest: [])
    |> update(:entries_dropped, &(&1 + dropped))
    |> keep()
  end

  @doc "List `code` as what runs now, the start of a new row of statements."
  def start(socket, code) do
    socket = pending(socket, code, [])
    assign(socket, row_kept: not socket.assigns.work_taken, work_stopped: false)
  end

  @doc """
  Whether another page has taken the session up since this row of statements began.
  That page lists the rest of the row as not run, so it must not run.

  A row that began later goes on: both pages are alive when a tab was duplicated.
  """
  def taken?(%{assigns: %{work_taken: taken, row_kept: kept}}), do: taken and kept

  @doc "List `code` as what runs now, with `rest` to run after it."
  def pending(socket, code, rest),
    do: socket |> assign(pending: code, pending_rest: rest) |> keep()

  @doc "End what runs now, if anything does, without a result."
  def lost(%{assigns: %{pending: nil}} = socket), do: socket

  def lost(%{assigns: %{pending: code, pending_rest: rest}} = socket) do
    error = "The connection was lost while this ran, so its result is not known."
    add(socket, %{code: code, error: error}, rest)
  end

  def clear(socket), do: socket |> assign(entries: [], entries_dropped: 0) |> keep()

  @doc "Show all of the entry `id`, or fold it again."
  def unfold(socket, id) do
    socket
    |> update(:entries, fn entries ->
      for entry <- entries do
        if to_string(entry.id) == id,
          do: Map.update(entry, :unfolded, true, &(not &1)),
          else: entry
      end
    end)
    |> keep()
  end

  @doc """
  How the answer `term` of `code` is shown: `{:help, text}` as documentation, `:lines`
  as the lines of a String that has more than one, and `nil` as it is written.
  """
  def form(code, {:beamtalk_string, text}) when is_binary(text) do
    cond do
      HelpText.asks?(code) -> {:help, text}
      String.contains?(text, "\n") -> :lines
      true -> nil
    end
  end

  def form(_code, _term), do: nil

  @doc "The text to edit again: what was run, and what did not run because of it."
  def text(entry), do: Enum.join([entry.code | entry.rest], "\n")

  @doc "On a session taken up again, list what its last screen listed."
  def resume(%{assigns: %{entries: [], pending: nil, token: token}} = socket) do
    case SessionRegistry.work_stash(token) do
      nil -> socket
      work -> socket |> assign(work) |> lost()
    end
  end

  def resume(socket), do: keep(socket)

  defp keep(%{assigns: assigns} = socket) do
    if connected?(socket) do
      kept = SessionRegistry.stash_work(assigns.token, Map.take(assigns, @listed))
      assign(socket, :work_taken, kept == :taken)
    else
      socket
    end
  end

  @doc """
  The address of the object that running `code` answered: a running actor, or what
  `code` gave a name or read by its name. Another value has no address.
  """
  def object({:beamtalk_object, _class, _module, pid}, _code) when is_pid(pid) do
    # As the workspace itself writes the pid: seen from here, its first number is
    # the workspace's node.
    [_node, id, serial] = pid |> :erlang.pid_to_list() |> to_string() |> String.split(".")
    Paths.object(["0.#{id}.#{String.trim_trailing(serial, ">")}"])
  end

  def object(_term, code) do
    # A full stop with more behind it may start another statement, whose value this is.
    case Regex.run(~r/\A\s*([a-z]\w*)\s*(?::=(?:(?!\.\s+\S).)*)?\.?\s*\z/s, code) do
      [_, name] when name not in ~w(true false nil self super) -> Paths.object([name])
      _ -> nil
    end
  end

  attr :entries, :list, required: true
  attr :dropped, :integer, required: true
  attr :open, :boolean, required: true
  attr :running, :any, required: true
  attr :pending, :string, required: true
  attr :owner, :string, required: true, doc: "whose the text kept in the browser tab is"

  attr :side, :atom, default: :workspace, doc: "what is shown: `:workspace` or `:agent`"
  attr :rows, :list, required: true, doc: "the classes a documentation can link to"
  attr :agent, :map, default: nil, doc: "the agent's conversation; `nil` without an agent"
  slot :inner_block, doc: "the agent's side"

  def panel(assigns) do
    ~H"""
    <section class={["work", !@open && "folded"]} aria-label="Workspace">
      <div class="work-bar">
        <button
          type="button"
          class="fold"
          phx-click="work_fold"
          aria-expanded={to_string(@open)}
          aria-controls={if @side == :agent, do: "agent-side", else: "work-in"}
          aria-label={@agent && "Panel"}
        >
          <.chevron />
          <strong :if={!@agent}>Workspace</strong>
        </button>
        <div :if={@agent} class="seg" role="group" aria-label="Panel">
          <button
            :for={{side, label} <- [workspace: "Workspace", agent: "Agent"]}
            type="button"
            class={@open && @side == side && "on"}
            aria-pressed={to_string(@open and @side == side)}
            phx-click="panel"
            phx-value-side={side}
          >
            {label}<.news :if={side == :agent} agent={@agent} />
          </button>
        </div>
        <button :if={!@open} type="button" class="last mono" phx-click="work_fold" tabindex="-1">
          {last(List.last(@entries))}
        </button>
        <button
          :if={@open and @side == :agent and @agent.status == :idle and @agent.entries != []}
          type="button"
          class="link small end"
          phx-click="agent_new"
        >
          New conversation
        </button>
        <button
          :if={@open and @side == :workspace and @entries != []}
          type="button"
          class="icon end"
          phx-click="work_clear"
          title="Clear the list"
          aria-label="Clear the list"
        >
          <svg aria-hidden="true" width="16" height="16" viewBox="0 0 16 16">
            <path
              d="M8 2a6 6 0 1 0 0 12A6 6 0 0 0 8 2ZM3.8 3.8l8.4 8.4"
              fill="none"
              stroke="currentColor"
              stroke-width="1.4"
            />
          </svg>
        </button>
      </div>
      <div :if={@agent} class="work-in" id="agent-side" hidden={!@open or @side != :agent}>
        {render_slot(@inner_block)}
      </div>
      <div class="work-in" id="work-in" hidden={!@open or @side != :workspace}>
        <div class="work-log" id="work-log" phx-hook="WorkLog" role="log" aria-label="What was run">
          <p :if={@dropped > 0} class="mute small">{dropped(@dropped)}</p>
          <p :if={@entries == [] and @pending == nil} class="mute">
            What you run is listed here, with its result.
          </p>
          <div :for={entry <- @entries} id={"entry-#{entry.id}"} class="entry">
            <div :if={entry.code != ""} class="entry-code">
              <.source text={entry.code} />
              <button
                type="button"
                class="icon again"
                phx-click="work_again"
                phx-value-id={entry.id}
                title="Edit again"
                aria-label="Edit again"
              >
                <svg aria-hidden="true" width="15" height="15" viewBox="0 0 16 16">
                  <path
                    d="M10.8 2.7l2.5 2.5L5.6 13H3v-2.6zM9 4.5L11.5 7"
                    fill="none"
                    stroke="currentColor"
                    stroke-width="1.4"
                    stroke-linejoin="round"
                  />
                </svg>
              </button>
            </div>
            <.given :if={entry[:output]} class="out" text={entry.output} />
            <.answer :if={entry[:value]} entry={entry} rows={@rows} />
            <.given :if={entry[:error]} class="bad" text={entry.error} />
            <.given :if={entry[:warnings]} class="amber" text={entry.warnings} />
            <p :if={entry.rest != []} class="note mute small">
              {not_run(length(entry.rest))}
            </p>
          </div>
          <div :if={@pending} id="entry-now" class="entry" data-end>
            <div class="entry-code"><.source text={@pending} /></div>
            <p class="note now mute" aria-hidden="true">Running…</p>
          </div>
        </div>
        <form id="print-form" class="work-form run-box" phx-submit="print">
          <div
            id="work-cm"
            class="cm-wrap"
            phx-hook="CmEditor"
            data-autocomplete="true"
            data-wrap="true"
            data-run="true"
            data-owner={@owner}
            data-placeholder="Write Beamtalk here"
            data-label="Code to run. Enter runs it and Shift-Enter makes a new line; on a touch device Enter makes a new line and Control-Enter runs. To leave with the Tab key, press Escape first."
          >
            <textarea id="work-src" name="code" class="cm-field" phx-update="ignore"></textarea>
            <div id="work-host" class="cm-host" phx-update="ignore"></div>
            <div class="work-do">
              <button
                :if={@running == nil}
                id="work-run"
                type="submit"
                class="round"
                title="Run (Enter). New line: Shift+Enter"
                aria-label="Run"
              >
                <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
                  <path d="M4 2.2v9.6L12 7z" fill="currentColor" />
                </svg>
              </button>
              <button
                :if={@running != nil}
                id="work-stop"
                type="button"
                class="round stop"
                phx-click="stop"
                title="Stop"
                aria-label="Stop"
              >
                <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
                  <rect x="3" y="3" width="8" height="8" rx="1.5" fill="currentColor" />
                </svg>
              </button>
            </div>
          </div>
          <span class="sr" role="status">{if @running != nil, do: "Running"}</span>
        </form>
      </div>
    </section>
    """
  end

  attr :agent, :map, required: true

  # On every page: that the agent waits for an answer, or works.
  defp news(%{agent: %{questions: [_ | _]}} = assigns),
    do: ~H|<span class="count" title="The agent asks">{length(@agent.questions)}</span>|

  defp news(%{agent: %{status: :idle}} = assigns), do: ~H||
  defp news(assigns), do: ~H|<span class="dot running" title="The agent works"></span>|

  attr :text, :string, required: true

  defp source(assigns) do
    {text, cut?} = shown(assigns.text)
    assigns = assign(assigns, lines: SourceLines.split(text), cut?: cut?)

    ~H"""
    <div class="ran">
      <.code lines={@lines} />
      <.cut :if={@cut?} />
    </div>
    """
  end

  attr :entry, :map, required: true
  attr :rows, :list, required: true

  defp answer(%{entry: %{form: {:help, text}}} = assigns) do
    {text, cut?} = shown(text)
    assigns = assign(assigns, text: HelpText.to_markdown(text), cut?: cut?, lines: lines(text))

    ~H"""
    <.folding entry={@entry} lines={@lines}><.doc text={@text} try rows={@rows} /></.folding>
    <.cut :if={@cut?} />
    """
  end

  # The String as Beamtalk writes it, but with real line ends, which it can have too.
  # `code_paint.js` writes them as `\n` again when it is copied.
  defp answer(%{entry: %{form: :lines}} = assigns) do
    {text, cut?} = assigns.entry.value |> line_ends() |> shown()
    assigns = assign(assigns, text: text, cut?: cut?, lines: lines(text))

    ~H"""
    <.folding entry={@entry} lines={@lines}>
      <p class="given mono value lined" phx-no-format><span class="mute" aria-hidden="true">→ </span><span class="string-lines">{@text}</span></p>
    </.folding>
    <.cut :if={@cut?} />
    """
  end

  defp answer(assigns) do
    ~H"""
    <.given class="value" text={@entry.value} to={@entry[:object]} mark="→ " />
    """
  end

  # `\\n` is a backslash and an n.
  defp line_ends(literal) do
    Regex.replace(~r/\\(.)/s, literal, fn
      _, "n" -> "\n"
      escape, _ -> escape
    end)
  end

  defp lines(text), do: length(String.split(text, "\n"))

  attr :entry, :map, required: true
  attr :lines, :integer, required: true
  slot :inner_block, required: true

  # All of the text is in the page, so that a copy has all of it.
  defp folding(assigns) do
    assigns =
      assign(assigns, long?: assigns.lines > @open_lines, open?: assigns.entry[:unfolded] == true)

    ~H"""
    <div class={["folding", (@long? and not @open?) && "short"]} id={"answer-#{@entry.id}"}>
      {render_slot(@inner_block)}
    </div>
    <button
      :if={@long?}
      type="button"
      class="link small more"
      phx-click="work_unfold"
      phx-value-id={@entry.id}
      aria-expanded={to_string(@open?)}
      aria-controls={"answer-#{@entry.id}"}
    >
      {if @open?, do: "Show less", else: "Show all #{@lines} lines"}
    </button>
    """
  end

  attr :text, :string, required: true
  attr :class, :string, required: true
  attr :mark, :string, default: nil
  attr :to, :string, default: nil

  # One thing a run gave. A long one is cut: the page has to stay usable.
  defp given(assigns) do
    {text, cut?} = shown(assigns.text)
    assigns = assign(assigns, text: text, cut?: cut?)

    ~H"""
    <p class={["given mono", @class]} phx-no-format><span :if={@mark} class="mute" aria-hidden="true">{@mark}</span><.link :if={@to} patch={@to} class="link">{@text}</.link><span :if={!@to}>{@text}</span></p>
    <.cut :if={@cut?} />
    """
  end

  defp cut(assigns), do: ~H|<p class="note mute small">Only the beginning is shown.</p>|

  @doc false
  def shown(text) do
    # By bytes first: counting the characters of a very long text is slow too.
    start = binary_part(text, 0, min(byte_size(text), 4 * @shown_chars))

    start =
      start
      |> :unicode.characters_to_binary()
      |> case do
        whole when is_binary(whole) -> whole
        {_, valid, _} -> valid
      end
      |> String.slice(0, @shown_chars)

    start =
      case start |> String.split("\n", parts: @shown_lines + 1) |> Enum.split(@shown_lines) do
        {_all, []} -> start
        {lines, _more} -> Enum.join(lines, "\n")
      end

    {start, byte_size(start) < byte_size(text)}
  end

  defp dropped(1), do: "One older entry was dropped."
  defp dropped(count), do: "#{count} older entries were dropped."

  defp not_run(1), do: "The statement after it did not run."
  defp not_run(count), do: "The #{count} statements after it did not run."

  # What the folded panel says: the latest run on one line.
  defp last(nil), do: nil

  defp last(entry) do
    result = entry[:value] || entry[:error] || ""
    Enum.map_join([entry.code, result], "  →  ", &first_line/1)
  end

  defp first_line(text), do: text |> String.split("\n", parts: 2) |> hd() |> String.slice(0, 200)
end
