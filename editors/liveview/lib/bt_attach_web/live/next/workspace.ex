# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Workspace do
  @moduledoc """
  What is run in the panel of `/next` (BT-7041): the box code is written in, and the
  list of what was run. The panel (`Panel`) stays beside every view, so it never changes
  because another place is opened, and the list is kept with the tab's session, so it is
  still there after a lost connection or a reload.

  What was run is also kept as texts, until the workspace stops or the list is cleared, but
  not with sign-in or for a workspace on another machine (`BtAttachWeb.Live.Next.Runs`). A
  page without a list of its own begins with it, and then goes its own way. Nothing of it
  runs again.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components,
    only: [bubble: 1, code: 1, doc: 1, folding: 1, pencil: 1, words: 1]

  import Phoenix.LiveView, only: [connected?: 1, get_connect_params: 1, push_event: 3]

  alias BtAttach.Facade
  alias BtAttach.HelpText
  alias BtAttachWeb.Live.Next.Runs
  alias BtAttach.SessionRegistry
  alias BtAttachWeb.Live.Next.Commands
  alias BtAttachWeb.Live.Next.Crashes
  alias BtAttachWeb.Live.Next.Near
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.Values

  # The most entries the list keeps, and the most of one text it shows.
  @kept 200
  @shown_lines 400
  @shown_chars 20_000

  # A text with more lines than this is folded, and one line that takes about as many.
  @open_lines 15
  @open_chars 800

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
      # What the box does: `:run`, or `:ask` with an agent (`Panel`).
      box: :run,
      # The row of statements ends with the one that runs now.
      work_stopped: false,
      # What a load of the command that runs now is stopped by.
      work_load: nil,
      # `test_heard` of `Tests` when that request was sent.
      work_heard: 0,
      # The session has gone to another page, and had not when the row began.
      work_taken: false,
      row_kept: false
    }

  @doc "Open or fold the panel. The page keeps which in the browser (`next_page.js`)."
  def open(socket, open?),
    do: socket |> assign(:work_open, open?) |> push_event("work_open", %{open: open?})

  @doc "Begin as the browser has it: folded or open, and the box in its mode."
  def restore_open(socket) do
    params = get_connect_params(socket)
    box = if params["work_box"] == "ask", do: :ask, else: :run
    assign(socket, work_open: params["work_folded"] != true, box: box)
  end

  @doc """
  Add what a run gave at the end of the list; nothing runs then. `rest` are the
  statements typed after it that will not run.
  """
  def add(socket, outcome, rest) do
    entry =
      Map.merge(outcome, %{rest: rest, id: System.unique_integer([:positive, :monotonic])})

    all = socket.assigns.entries ++ [entry]
    dropped = max(length(all) - @kept, 0)

    socket =
      socket
      |> assign(entries: Enum.drop(all, dropped), pending: nil, pending_rest: [])
      |> update(:entries_dropped, &(&1 + dropped))
      |> keep()

    # Another page that has taken the session up has listed this row already.
    unless taken?(socket), do: Runs.keep(texts(entry), RequestContext.build(socket))
    socket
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

  @doc "Tell below the latest result that an actor has ended with an error (`Crashes`)."
  def crashed(%{assigns: %{entries: []}} = socket, _crashed), do: socket

  def crashed(socket, crashed) do
    socket
    |> update(
      :entries,
      &List.update_at(&1, -1, fn entry -> Map.put(entry, :crashed, crashed) end)
    )
    |> keep()
  end

  @doc "Clear the list, and forget what is kept, whichever page ran it."
  def clear(socket) do
    case Runs.forget(RequestContext.build(socket)) do
      :ok ->
        socket |> assign(entries: [], entries_dropped: 0) |> keep()

      # It would be listed again in the next window.
      :error ->
        id = System.unique_integer([:positive, :monotonic])
        error = "The list could not be cleared: the project doesn't answer. Try it again."

        socket
        |> update(:entries, &(&1 ++ [%{id: id, code: "", rest: [], error: error}]))
        |> keep()
    end
  end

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
      nil -> return(socket)
      work -> socket |> assign(work) |> lost()
    end
  end

  def resume(socket), do: keep(socket)

  # List what the person ran before, in a session that is gone.
  defp return(socket) do
    ctx = RequestContext.build(socket)

    case Runs.kept(ctx) do
      [] ->
        socket

      runs ->
        running = if Enum.any?(runs, & &1["object"]), do: running(ctx), else: []
        front = front()

        entries =
          runs
          |> Enum.with_index(-length(runs))
          |> Enum.map(fn {run, before} ->
            # The conversation with the agent has its place among the runs by such numbers,
            # and ends with its front. So what another front ran was before all of it.
            id = if run["front"] == front, do: run["id"], else: before
            run |> from_texts(running) |> Map.put(:id, id)
          end)

        socket |> assign(:entries, entries) |> keep()
    end
  end

  # Another one that has the same process number began at another time.
  defp front, do: "#{System.pid()} #{System.time_offset()}"

  # The addresses of the actors that still run.
  defp running(ctx) do
    case Facade.dispatch(:actors, %{soon: true}, ctx) do
      # `length/1` in the guard refuses a list without a proper end.
      {:ok, rows} when length(rows) >= 0 ->
        for %{pid: pid} when is_pid(pid) <- rows, do: address(pid)

      _ ->
        :unknown
    end
  end

  # The code is kept whole, because it can be edited again. A documentation is kept as the
  # String it is, not laid out: many of them would hold up the page that begins with them.
  defp texts(entry) do
    help? = match?({:help, _}, entry[:form])
    lines? = help? or entry[:form] == :lines
    # Cut as it is shown. `:help` answers with the text itself, not with a String as
    # Beamtalk writes it.
    literal? = lines? and (not help? or HelpText.asks?(entry.code))
    value = if literal?, do: line_ends(entry.value), else: entry[:value]

    %{
      "id" => entry.id,
      "front" => front(),
      "code" => entry.code,
      "rest" => entry.rest,
      "value" => cut_text(value),
      "error" => cut_text(entry[:error]),
      "output" => cut_text(entry[:output]),
      "warnings" => cut_text(entry[:warnings]),
      "lines" => lines?,
      "object" => entry[:object]
    }
  end

  defp from_texts(run, running) do
    object = run["object"]
    now = object && now(object, running)

    %{
      code: run["code"],
      rest: run["rest"],
      value: run["value"],
      error: run["error"],
      output: run["output"],
      warnings: run["warnings"],
      form: if(run["lines"] and run["value"] != nil, do: :text),
      # The page of one that may still run says whether it does.
      object: if(now in [:runs, :unknown], do: object),
      gone: now && gone(name(run["code"]), now)
    }
  end

  # How the object at an address is: what isn't an actor went with its name.
  defp now(object, running) do
    cond do
      not String.match?(Path.basename(object), ~r/\A\d/) -> :gone
      running == :unknown -> :unknown
      object in running -> :runs
      true -> :gone
    end
  end

  # A name went with the session that it was given in. An actor runs on without one.
  defp gone(nil, :gone), do: "gone"
  defp gone(nil, _actor), do: nil
  defp gone(name, :runs), do: "#{name} is gone, the actor still runs"
  defp gone(name, _gone_or_unknown), do: "#{name} is gone"

  # As much as is shown. The line after it has the page say that there was more.
  defp cut_text(nil), do: nil

  defp cut_text(text) do
    case shown(text) do
      {start, true} -> start <> "\n…"
      {_all, false} -> text
    end
  end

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
  def object({:beamtalk_object, _class, _module, pid}, _code) when is_pid(pid),
    do: address(pid)

  def object(_term, code) do
    if name = name(code), do: Paths.object([name])
  end

  # The name that `code` gives to what it answers, or that it only reads.
  defp name(code) do
    with [_, name | given] when name not in ~w(true false nil self super) <-
           Regex.run(~r/\A([a-z]\w*)\s*(?:\.|:=(.*))?\z/s, String.trim(code)),
         # A full stop with more behind it may start another statement, whose value this is.
         false <- Enum.any?(given, &(&1 =~ ~r/\.\s+\S/)) do
      name
    else
      _ -> nil
    end
  end

  @doc """
  A pid as the workspace itself writes it: seen from here, its first number is the
  workspace's node.
  """
  def pid_text(pid) do
    [_node, id, serial] = pid |> :erlang.pid_to_list() |> to_string() |> String.split(".")
    "<0.#{id}.#{serial}"
  end

  # The address of its page.
  defp address(pid), do: Paths.object([pid |> pid_text() |> Values.pid()])

  attr :entry, :map, required: true
  attr :rows, :list, required: true, doc: "the classes a documentation can link to"
  attr :about, :boolean, required: true, doc: "whether there is an agent to ask about it"
  slot :inner_block, doc: "what follows the result"

  @doc "One thing that was run, and what it gave."
  def entry(assigns) do
    ~H"""
    <div id={"entry-#{@entry.id}"} class="entry" role="group" aria-label="You ran">
      <div :if={@entry.code != ""} class="entry-code">
        <.source text={@entry.code} />
        <button
          :if={@about}
          type="button"
          class="icon again"
          phx-click="agent_about"
          phx-value-id={@entry.id}
          title="Ask about this"
          aria-label="Ask the agent about this"
        >
          <.bubble />
        </button>
        <button
          type="button"
          class="icon again"
          phx-click="work_again"
          phx-value-id={@entry.id}
          title="Edit again"
          aria-label="Edit again"
        >
          <.pencil />
        </button>
      </div>
      <.given :if={@entry[:output]} class="out" text={@entry.output} />
      <.answer :if={@entry[:value]} entry={@entry} rows={@rows} />
      <.failure :if={@entry[:error]} entry={@entry} />
      <.given :if={@entry[:warnings]} class="amber" text={@entry.warnings} />
      <Crashes.line :if={@entry[:crashed]} crashed={@entry.crashed} />
      <p :if={@entry.rest != []} class="note mute small">
        {not_run(length(@entry.rest))}
      </p>
      {render_slot(@inner_block)}
    </div>
    """
  end

  attr :code, :string, required: true

  @doc "What runs now."
  def now(assigns) do
    ~H"""
    <div id="entry-now" class="entry" data-end>
      <div class="entry-code"><.source text={@code} /></div>
      <p class="note now mute" aria-hidden="true">Running…</p>
    </div>
    """
  end

  attr :entry, :map, required: true

  # The error, in which a near name puts what was run, corrected, into the box.
  defp failure(%{entry: %{near: [_ | _] = near, error: error}} = assigns) do
    assigns = assign(assigns, parts: Near.parts(error, Enum.map(near, & &1.name)))

    ~H"""
    <p class="given mono bad" phx-no-format><.piece :for={part <- @parts} part={part} id={@entry.id} /></p>
    """
  end

  defp failure(assigns), do: ~H|<.given class="bad" text={@entry.error} />|

  defp piece(%{part: {:name, name}} = assigns) do
    assigns = assign(assigns, :name, name)

    ~H"""
    <button
      type="button"
      class="link"
      phx-click="work_near"
      phx-value-id={@id}
      phx-value-name={@name}
      title="Put the code into the box with this name"
      phx-no-format
    >{@name}</button>
    """
  end

  defp piece(%{part: {:code, name}} = assigns) do
    assigns = assign(assigns, :name, name)
    ~H|<code>{@name}</code>|
  end

  defp piece(assigns), do: ~H|{@part}|

  attr :running, :any, required: true
  attr :owner, :string, required: true, doc: "whose the text kept in the browser tab is"
  attr :placeholder, :string, required: true
  attr :hidden, :boolean, default: false
  slot :inner_block, doc: "what else stands in the box, on a line below the text"

  @doc "The box code is written and run in."
  def box(assigns) do
    ~H"""
    <form id="print-form" class="work-form run-box" phx-submit="print" hidden={@hidden}>
      <div
        id="work-cm"
        class="cm-wrap"
        phx-hook="CmEditor"
        data-autocomplete="true"
        data-wrap="true"
        data-run="true"
        data-owner={@owner}
        data-placeholder={@placeholder}
        data-label="Code to run. Enter runs it, or makes a new line while it is unfinished; Shift-Enter makes a new line and Control-Enter runs; on a touch device Enter always makes a new line. To leave with the Tab key, press Escape first."
      >
        <textarea id="work-src" name="code" class="cm-field" phx-update="ignore"></textarea>
        <input id="work-enter" type="hidden" name="enter" phx-update="ignore" />
        <div id="work-host" class="cm-host" phx-update="ignore"></div>
        <.run_button :if={@inner_block == []} running={@running} />
      </div>
      <div :if={@inner_block != []} class="box-row">
        {render_slot(@inner_block)}
        <.run_button running={@running} />
      </div>
      <span class="sr" role="status">{if @running != nil, do: "Running"}</span>
    </form>
    """
  end

  attr :running, :any, required: true

  defp run_button(assigns) do
    ~H"""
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
    """
  end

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

    assigns =
      assign(assigns,
        text: HelpText.to_markdown(text),
        cut?: cut?,
        lines: lines(text),
        open_lines: @open_lines
      )

    ~H"""
    <.folding
      id={"answer-#{@entry.id}"}
      long={@lines > @open_lines}
      open={@entry[:unfolded] == true}
      click="work_unfold"
      value={@entry.id}
      more={"Show all #{@lines} lines"}
    >
      <.doc text={@text} try rows={@rows} />
    </.folding>
    <.cut :if={@cut?} />
    <.link :if={@entry[:object]} patch={@entry.object} class="link small more">
      Open the String
    </.link>
    """
  end

  # The String as Beamtalk writes it, but with real line ends, which it can have too.
  # `code_paint.js` writes them as `\n` again when it is copied.
  # `:text` is one that is listed again, and has them already.
  defp answer(%{entry: %{form: form}} = assigns) when form in [:lines, :text] do
    value = assigns.entry.value
    {text, cut?} = shown(if form == :lines, do: line_ends(value), else: value)
    assigns = assign(assigns, text: text, cut?: cut?, lines: lines(text), open_lines: @open_lines)

    ~H"""
    <.folding
      id={"answer-#{@entry.id}"}
      long={@lines > @open_lines}
      open={@entry[:unfolded] == true}
      click="work_unfold"
      value={@entry.id}
      more={"Show all #{@lines} lines"}
    >
      <p class="given mono value lined" phx-no-format><span class="mute" aria-hidden="true">→ </span><span class="string-lines"><.link :if={@entry[:object]} patch={@entry.object} class="link">{@text}</.link><span :if={!@entry[:object]}>{@text}</span></span><span :if={@entry[:gone]} class="mute"> · {@entry.gone}</span></p>
    </.folding>
    <.cut :if={@cut?} />
    """
  end

  defp answer(%{entry: %{form: form}} = assigns) when is_tuple(form) do
    assigns = assign(assigns, lines: lines(assigns.entry.value), open_lines: @open_lines)

    ~H"""
    <.folding
      id={"answer-#{@entry.id}"}
      long={@lines > @open_lines}
      open={@entry[:unfolded] == true}
      click="work_unfold"
      value={@entry.id}
      more="Show all of it"
    >
      <Commands.answer form={@entry.form} />
    </.folding>
    """
  end

  defp answer(%{entry: %{value: value}} = assigns) do
    # Whether there is more than that says `byte_size/1` first, as `String.length/1` counts all.
    long? =
      lines(value) > @open_lines or
        (byte_size(value) > @open_chars and String.length(value) > @open_chars)

    assigns = assign(assigns, :long, long?)

    ~H"""
    <.folding
      id={"answer-#{@entry.id}"}
      long={@long}
      open={@entry[:unfolded] == true}
      click="work_unfold"
      value={@entry.id}
      more="Show all"
    >
      <.given class="value" text={@entry.value} to={@entry[:object]} mark="→ " gone={@entry[:gone]} />
    </.folding>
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

  attr :text, :string, required: true
  attr :class, :string, required: true
  attr :mark, :string, default: nil
  attr :to, :string, default: nil
  attr :gone, :string, default: nil

  # One thing a run gave. A long one is cut: the page has to stay usable.
  defp given(assigns) do
    {text, cut?} = shown(assigns.text)
    # What the program gave is shown as it is, backticks too.
    assigns = assign(assigns, text: text, cut?: cut?, said?: assigns.class in ["bad", "amber"])

    ~H"""
    <p class={["given mono", @class]} phx-no-format><span :if={@mark} class="mute" aria-hidden="true">{@mark}</span><.link :if={@to} patch={@to} class="link">{@text}</.link><span :if={!@to}><.words :if={@said?} text={@text} />{if !@said?, do: @text}</span><span :if={@gone} class="mute"> · {@gone}</span></p>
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

  @doc false
  def dropped(1), do: "One older entry was dropped."
  def dropped(count), do: "#{count} older entries were dropped."

  defp not_run(1), do: "The statement after it did not run."
  defp not_run(count), do: "The #{count} statements after it did not run."

  @doc "What the folded panel says: the latest run on one line."
  def last(nil), do: nil

  def last(entry) do
    result = entry[:value] || entry[:error] || ""
    Enum.map_join([entry.code, result], "  →  ", &first_line/1)
  end

  defp first_line(text), do: text |> String.split("\n", parts: 2) |> hd() |> String.slice(0, 200)
end
