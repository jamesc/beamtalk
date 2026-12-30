# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.About do
  @moduledoc """
  *Ask about this* (BT-7359, BT-7346): what goes along with the next question to the agent,
  because the person said so. It is a run, a class, a method, an unsaved change, a live object
  of the Inspector, an actor that ended with an error, or text that they selected.

  Of a class, a method and a change only the name goes along, and the agent looks up the rest
  with its tools. An object gets a name for the agent (`BtAttach.Agent.Lent`). All of it
  stands in front of the question as quoted lines. The agent is told what they are
  (`BtAttach.Agent.Claude`).
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [bubble: 1, cross: 1]

  alias BtAttach.Agent.Lent
  alias BtAttach.Agent.Quoted
  alias BtAttachWeb.Live.Next.Agent
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Crashes
  alias BtAttachWeb.Live.Next.Objects
  alias BtAttachWeb.Live.Next.Workspace

  # How many things go along with a question, and how much of each text of a run and of what
  # was selected.
  @most 5
  @quoted 2_000
  @selected 4_000

  # How the lines begin that have a text of others below them.
  @ended "About the ended "
  @from "Selected from "

  # The most characters of what the person calls an object.
  @called 200

  @all_of_it "The agent can read all of it, not only what the page shows, until a new " <>
               "conversation. Fields declared secret stay hidden"

  @type t :: %{:id => integer(), optional(atom()) => term()}

  @doc """
  Add what `params` name to `about`. `assigns` are those of the page. The second part of the
  answer says why nothing was added, or is nil: also when there was nothing to add.
  """
  @spec add([t()], map(), map()) :: {[t()], String.t() | nil}
  def add(about, params, assigns) do
    item = item(params, assigns)

    cond do
      item == nil or Enum.any?(about, &same?(&1, item)) -> {about, nil}
      length(about) >= @most -> {about, "No more than #{@most} go along at once."}
      true -> {about ++ [item], nil}
    end
  end

  # A run has its id from the list, and everything else gets one.
  defp item(%{"id" => id}, %{entries: runs}), do: Enum.find(runs, &(to_string(&1.id) == id))

  # What the key means without a selection: what is open on the page.
  defp item(%{"what" => "here"}, %{closed: true, work_open: true}), do: nil

  defp item(%{"what" => "here"}, %{view: :code, page: %{sections: _} = page} = a) do
    if a.method && Code.listed?(page, a.method),
      do: new(:method, %{name: name(a.method)}),
      else: new(:class, %{name: page.name})
  end

  defp item(%{"what" => "here"}, %{place: :object, object: %{ended: %{}}} = assigns),
    do: item(%{"what" => "crash"}, assigns)

  defp item(%{"what" => "here"}, %{place: :object} = assigns),
    do: item(%{"what" => "object"}, assigns)

  defp item(%{"what" => "object"} = params, assigns) do
    with %{term: term, what: what} = found <- Objects.pointed(assigns, params["slot"]) do
      new(:object, %{
        name: "#{article(what)} #{what}",
        from: found.from,
        pid: found.pid,
        lent: Lent.new(term)
      })
    end
  end

  # As it is on the page, also when the list has a newer one of the same actor by then.
  defp item(%{"what" => "crash"}, %{object: %{ended: %{pid: pid} = crash}}),
    do:
      new(:crash, %{
        name: crash.class,
        pid: pid,
        reason: Crashes.reason(crash),
        method: name(Crashes.method(crash)),
        line: crash.place[:line]
      })

  defp item(%{"what" => "class", "class" => class}, %{rows: rows}),
    do: if(class?(rows, class), do: new(:class, %{name: class}))

  defp item(%{"what" => "method", "class" => class, "side" => side, "selector" => selector}, a) do
    if class?(a.rows, class) and is_binary(selector) and selector =~ ~r/\A\S{1,200}\z/u,
      do: new(:method, %{name: name(%{class: class, side: side, selector: selector})})
  end

  defp item(%{"what" => "change", "key" => key}, %{changes: changes}) do
    with %{} = change <- Enum.find(changes, &(&1.key == key)),
         do: new(:change, %{name: change.name, what: change.what})
  end

  defp item(%{"what" => "text", "text" => text} = params, assigns) when is_binary(text) do
    from = if is_binary(params["from"]), do: one_line(params["from"]), else: ""
    from = if from == "", do: one_line(assigns.page_title), else: from

    # In the unit that `ask_about.js` cuts in: a letter can be several code points.
    {text, rest} = text |> String.codepoints() |> Enum.split(@selected)
    text = Enum.join(text)
    if String.trim(text) != "", do: new(:text, %{name: from, text: text, cut?: rest != []})
  end

  defp item(_params, _assigns), do: nil

  defp new(kind, item),
    do: Map.merge(item, %{kind: kind, id: System.unique_integer([:positive, :monotonic])})

  # Each has a name of its own. Two places can hold equal values.
  defp same?(%{kind: :object} = one, %{kind: :object} = other),
    do: one.from == other.from and one.lent.object.() === other.lent.object.()

  defp same?(%{kind: _} = one, %{kind: _} = other),
    do: Map.delete(one, :id) == Map.delete(other, :id)

  defp same?(one, other), do: one.id == other.id

  defp class?(rows, class), do: Enum.any?(rows, &(&1["name"] == class))

  defp article(<<first, _::binary>>) when first in ~c"AEIOUaeiou", do: "an"
  defp article(_what), do: "a"

  @doc "The live objects in `about`, to lend them to the agent."
  @spec objects([t()]) :: [Lent.t()]
  def objects(about), do: for(%{kind: :object, lent: lent} <- about, do: lent)

  defp one_line(text), do: text |> String.split() |> Enum.join(" ") |> String.slice(0, 200)

  @doc "A method, or a class if there is no selector, as the page and the question call it."
  def name(nil), do: nil
  def name(%{class: class, selector: nil}), do: class
  def name(%{class: class, side: "class", selector: selector}), do: "#{class} class » #{selector}"
  def name(%{class: class, selector: selector}), do: "#{class} » #{selector}"

  @doc "Where a text comes from that is selected in the editor."
  def edited(%{key: {class, "comment", nil}}), do: "the comment of #{class}, not accepted yet"
  def edited(%{key: {class, _side, nil}}), do: "a new method of #{class}, not accepted yet"

  def edited(%{key: {class, side, selector}}),
    do: "#{name(%{class: class, side: side, selector: selector})}, as it is being edited"

  # ── In front of the question ────────────────────────────────────────────────

  @doc """
  What goes along, as quoted lines in front of a question (`BtAttach.Agent.Quoted`).
  `quoted/2` finds them again.
  """
  @spec quotes([t()]) :: String.t()
  def quotes(about), do: about |> Enum.map(&told/1) |> Quoted.block()

  defp told(%{kind: :class, name: name}), do: "About the class #{name}"
  defp told(%{kind: :method, name: name}), do: "About the method #{name}"

  defp told(%{kind: :change, name: name, what: what}),
    do: "About the unsaved change to #{name}#{what && " (#{what})"}"

  # What the person calls it comes last: a key on the way to it can be any text. One that
  # doesn't show as it is stays out.
  defp told(%{kind: :object, name: name, lent: lent, pid: pid, from: from}) do
    called = if Quoted.plain_name?(from), do: ", called #{String.slice(from, 0, @called)}"
    "About the object #{lent.name}, #{name}#{pid && ", the actor #{pid}"}#{called}"
  end

  # The error is text that code made, so each line of it is marked, as of a selected text.
  defp told(%{kind: :crash, pid: pid, method: method, line: line} = one) do
    what = if Quoted.plain_name?(one.name), do: one.name, else: "actor"

    place =
      if method && Quoted.plain_name?(method), do: " in #{method}#{line && ", line #{line}"}"

    error = if one.reason, do: Enum.map(Quoted.lines(one.reason), &"> #{&1}"), else: []

    Enum.join(
      ["#{@ended}#{what} #{pid}, which ended with an error#{place}" | error],
      "\n"
    )
  end

  # Without a colon after the place, which would read as part of a selector.
  defp told(%{kind: :text} = one) do
    text = one.text <> if(one.cut?, do: " …", else: "")
    Enum.join(["#{@from}#{one.name}" | Enum.map(Quoted.lines(text), &"> #{&1}")], "\n")
  end

  defp told(run) do
    given =
      for {name, mark} <- [output: "", value: "→ ", error: "→ ", warnings: ""],
          text = run[name],
          do: mark <> clip(text)

    Enum.join([clip(run.code) | given], "\n")
  end

  defp clip(text) do
    {text, cut?} = Workspace.shown(text)

    if cut? or String.length(text) > @quoted,
      do: String.slice(text, 0, @quoted) <> " …",
      else: text
  end

  @doc """
  What went along with a message, and what the person wrote. An object is called what the
  person calls it: the name that the IDE lent it by is for the agent.
  """
  @spec quoted(String.t(), non_neg_integer()) :: {String.t(), String.t()}
  def quoted(text, pictures) do
    {quoted, rest} = Quoted.split(text)

    # With nothing after them they are what the person wrote, unless pictures are the question.
    case quoted != [] and Enum.drop_while(rest, &(&1 == "")) do
      rest when is_list(rest) and (rest != [] or pictures > 0) ->
        {Enum.map_join(quoted, "\n", &by_its_name/1), Enum.join(rest, "\n")}

      _ ->
        {"", text}
    end
  end

  @object ~r/\AAbout the object asked_[a-z0-9]{12}, (an? .+?)(?:, the actor <[\d.]+>)?(?:, called (.+))?\z/u

  defp by_its_name(line) do
    case Regex.run(@object, line, capture: :all_but_first) do
      [what, called] -> "About #{called}, #{what}"
      [what] -> "About #{what}"
      nil -> line
    end
  end

  @doc "What `quoted/2` found, in parts: the selected texts, without their marks, and the rest."
  @spec parts(String.t()) :: [{boolean(), String.t()}]
  def parts(quoted) do
    # Only behind the line that says where it is from: a run can print such lines, too.
    {lines, _in?} =
      quoted
      |> String.split("\n")
      |> Enum.map_reduce(false, fn
        "> " <> text, true -> {{true, text}, true}
        line, _in? -> {{false, line}, String.starts_with?(line, [@from, @ended])}
      end)

    lines
    |> Enum.chunk_by(&elem(&1, 0))
    |> Enum.map(fn [{text?, _} | _] = lines ->
      {text?, Enum.map_join(lines, "\n", &elem(&1, 1))}
    end)
  end

  # ── On the page ─────────────────────────────────────────────────────────────

  attr :about, :list, required: true

  @doc "What goes along with the next question, a line for each above the box."
  def marks(assigns) do
    ~H"""
    <ul class="next-up goes-along" aria-label="Goes along">
      <li :for={one <- @about} id={"agent-with-#{one.id}"}>
        <span class="mute">{word(one)}</span>
        <span class="what mono" title={hint(one)}>{Agent.visible(label(one))}</span>
        <span :if={one[:kind] in [:text, :object]} class="mute from">{one[:from] || one.name}</span>
        <span :if={one[:cut?]} class="amber">cut</span>
        <button
          type="button"
          class="icon"
          phx-click="agent_alone"
          phx-value-id={one.id}
          title="Leave it out"
          aria-label="Leave it out"
        >
          <.cross />
        </button>
      </li>
    </ul>
    """
  end

  defp word(%{kind: :change}), do: "Change"
  defp word(%{kind: :text}), do: "Selected"
  defp word(%{kind: :object}), do: "Object"
  defp word(%{kind: :crash}), do: "Ended"
  defp word(%{kind: _}), do: "About"
  defp word(_run), do: "With"

  defp label(%{kind: :text, text: text}), do: text |> String.trim() |> first_line()
  defp label(%{kind: _, name: name}), do: name
  defp label(run), do: first_line(run.code)

  defp hint(%{kind: :text, cut?: true}),
    do: "Only the first #{@selected} characters are sent along"

  defp hint(%{kind: :text, text: text}), do: Agent.visible(text)
  defp hint(%{kind: :object}), do: @all_of_it

  defp hint(%{kind: :crash}),
    do: "Its class, its error and where that happened are sent along, not what it held"

  defp hint(%{kind: _}), do: "Only its name is sent along. The agent looks up the rest"
  defp hint(_run), do: "Its code and its result are sent along"

  defp first_line(text), do: text |> String.split("\n", parts: 2) |> hd()

  attr :class, :string, default: nil
  attr :method, :map, default: nil
  attr :change, :map, default: nil
  attr :object, :string, default: nil, doc: "what the page calls the object on it"
  attr :slot, :string, default: nil, doc: "what the object holds under this name instead"
  attr :crash, :string, default: nil, doc: "the class of the ended actor on the page"

  @doc "The button at a class, a method, a change or a live object."
  def button(assigns) do
    {name, values} =
      case assigns do
        %{change: %{} = change} ->
          {"the change to #{change.name}", %{what: "change", key: change.key}}

        %{object: object, slot: slot} when object != nil ->
          {slot || object, %{what: "object", slot: slot}}

        %{crash: class} when class != nil ->
          {"the #{class} that has ended", %{what: "crash"}}

        %{method: %{} = m} ->
          {name(m), %{what: "method", class: m.class, side: m.side, selector: m.selector}}

        %{class: class} ->
          {class, %{what: "class", class: class}}
      end

    assigns =
      assign(assigns,
        name: name,
        title:
          "Ask about this" <> if(assigns.change || assigns.slot, do: "", else: " (⌘J or Ctrl+J)"),
        click: JS.push("agent_about", value: values)
      )

    ~H"""
    <button
      type="button"
      class="icon to-ask"
      phx-click={@click}
      title={@title}
      aria-label={"Ask the agent about #{@name}"}
    >
      <.bubble />
    </button>
    """
  end

  @doc "The button that comes up at a selected text, and the key (`ask_about.js`)."
  def selected(assigns) do
    assigns = assign(assigns, :most, @selected)

    ~H"""
    <button
      id="ask-selected"
      type="button"
      class="ask-selected"
      phx-hook="AskAbout"
      phx-update="ignore"
      data-most={@most}
      title="Ask about the selected text (⌘J or Ctrl+J)"
      hidden
    >
      <.bubble /> Ask about this
    </button>
    """
  end
end
