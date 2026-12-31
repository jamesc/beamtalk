# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Components do
  @moduledoc """
  The parts `/next` is built from: Beamtalk code, a diff, a list of links.

  Code is real text in the page, one element per line, with real links in it
  (ADR 0169 Decision 7). The `NextPage` hook paints the colours over that text
  and copies it without the elements' own line breaks; without JavaScript it is
  still readable and its links still work.
  """

  use BtAttachWeb, :html

  alias BtAttach.DocFormat
  alias BtAttachWeb.Live.Next.Near
  alias BtAttachWeb.Live.Next.Paths

  @doc """
  When something was: the time if it was today, or else the day. In the time of this machine,
  which is the person's.
  """
  def clock(seconds, now \\ :calendar.local_time()) do
    {{year, month, day}, {hour, minute, _}} =
      :calendar.system_time_to_local_time(seconds, :second)

    date = Date.new!(year, month, day)

    case now do
      {{^year, ^month, ^day}, _} -> "#{two(hour)}:#{two(minute)}"
      {{^year, _, _}, _} -> Calendar.strftime(date, "%-d %b")
      _ -> Calendar.strftime(date, "%-d %b %Y")
    end
  end

  defp two(number), do: number |> to_string() |> String.pad_leading(2, "0")

  attr :text, :string, required: true

  @doc "Why a test failed. The lines of code in it, which have numbers, don't wrap."
  def detail(assigns) do
    parts =
      (assigns.text || "")
      |> String.split("\n")
      |> Enum.chunk_by(&(&1 =~ ~r/^[ >]*\d+ \|/))
      |> Enum.map(&{hd(&1) =~ ~r/^[ >]*\d+ \|/, Enum.join(&1, "\n")})

    assigns = assign(assigns, parts: parts)

    ~H"""
    <%= for {code?, text} <- @parts do %>
      <pre :if={code?} class="mono small">{text}</pre>
      <p :if={!code?} class="mono small">{text}</p>
    <% end %>
    """
  end

  @doc "The arrow of a part that folds."
  def chevron(assigns) do
    ~H"""
    <svg class="chev" aria-hidden="true" width="10" height="10" viewBox="0 0 10 10">
      <path d="M3 1l4 4-4 4" fill="none" stroke="currentColor" stroke-width="1.5" />
    </svg>
    """
  end

  @doc "The pencil of a button that puts a text back into its box."
  def pencil(assigns) do
    ~H"""
    <svg aria-hidden="true" width="15" height="15" viewBox="0 0 16 16">
      <path
        d="M10.8 2.7l2.5 2.5L5.6 13H3v-2.6zM9 4.5L11.5 7"
        fill="none"
        stroke="currentColor"
        stroke-width="1.4"
        stroke-linejoin="round"
      />
    </svg>
    """
  end

  @doc "The arrow of a button that goes back. The other one is this one turned round."
  def way(assigns) do
    ~H"""
    <svg aria-hidden="true" width="15" height="15" viewBox="0 0 16 16">
      <path
        d="M13.5 8h-11M7 3.5 2.5 8 7 12.5"
        fill="none"
        stroke="currentColor"
        stroke-width="1.5"
        stroke-linecap="round"
        stroke-linejoin="round"
      />
    </svg>
    """
  end

  @doc "The bubble of a button that asks the agent about something."
  def bubble(assigns) do
    ~H"""
    <svg aria-hidden="true" width="15" height="15" viewBox="0 0 16 16">
      <path
        d="M3 2.7h10a1.3 1.3 0 0 1 1.3 1.3v5.6a1.3 1.3 0 0 1-1.3 1.3H7.6L4.6 13.6v-2.7H3a1.3 1.3 0 0 1-1.3-1.3V4A1.3 1.3 0 0 1 3 2.7Z"
        fill="none"
        stroke="currentColor"
        stroke-width="1.4"
        stroke-linejoin="round"
      />
    </svg>
    """
  end

  attr :lines, :list, required: true, doc: "`SourceLines.split/2` lines"
  attr :label, :string, default: nil

  def code(assigns) do
    ~H"""
    <div class="bt-code" role={@label && "group"} aria-label={@label}>
      <div :for={line <- @lines} class="ln" style={"--i:#{line.indent}"} phx-no-format><%= for segment <- line.segments do %><.segment segment={segment} /><% end %></div>
    </div>
    """
  end

  attr :text, :string, required: true, doc: "a doc comment, or `nil`"
  attr :try, :boolean, required: true, doc: "whether there is a Workspace to put an example in"
  attr :rows, :list, required: true, doc: "the classes a name can link to"

  attr :methods, :any,
    default: nil,
    doc: "the methods it links to, as of `Code.see/3`; if `nil`, their classes instead"

  attr :named, :boolean,
    default: false,
    doc: """
    for a text that is no doc comment: code that is a class's name opens it, a block
    without a language isn't Beamtalk, and an `@see` line is text
    """

  attr :all, :boolean, default: false, doc: "whether HTML comments are shown, too"
  attr :address, :any, default: nil, doc: "as of `DocFormat.to_html/2`"

  @doc "The documentation of a class or a method, or another text in Markdown."
  def doc(assigns) do
    control = if assigns.try, do: &try_it(%{__changed__: nil, code: &1})
    see = if not assigns.named, do: &see_link(assigns.rows, assigns.methods, &1)
    named = if assigns.named, do: &named_class(assigns.rows, &1)

    html =
      DocFormat.to_html(assigns.text,
        control: control,
        see: see || false,
        code_link: named,
        address: assigns.address,
        bare_code: if(assigns.named, do: :text, else: :beamtalk),
        comments: assigns.all
      )

    assigns = assign(assigns, :html, html)

    ~H"""
    <div :if={@html} class="doc">{@html}</div>
    """
  end

  defp see_link(rows, methods, see) do
    path =
      if see.selector && methods,
        do: methods[see.name],
        else: Enum.any?(rows, &(&1["name"] == see.class)) && Paths.class(see.class)

    if path do
      assigns = %{__changed__: nil, name: see.name, path: path}

      ~H"""
      <.link patch={@path} class="link" phx-no-format>{@name}</.link>
      """
    end
  end

  defp named_class(rows, name) do
    if Enum.any?(rows, &(&1["name"] == name)) do
      assigns = %{__changed__: nil, name: name}

      ~H"""
      <.link patch={Paths.class(@name)} class="named-class" phx-no-format><code>{@name}</code></.link>
      """
    end
  end

  defp try_it(assigns) do
    ~H"""
    <button
      type="button"
      class="icon try"
      phx-click="work_try"
      phx-value-code={@code}
      title="Try it in the Workspace"
      aria-label="Try it in the Workspace"
    >
      <svg aria-hidden="true" width="15" height="15" viewBox="0 0 16 16">
        <path
          d="M2 8h8M7 4.8L10.2 8 7 11.2M13.5 3v10"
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

  @doc "A cross, to take something away."
  def cross(assigns) do
    ~H"""
    <svg aria-hidden="true" width="14" height="14" viewBox="0 0 14 14">
      <path d="M3.5 3.5l7 7M10.5 3.5l-7 7" fill="none" stroke="currentColor" stroke-width="1.4" />
    </svg>
    """
  end

  @doc "A gear, for the settings."
  def gear(assigns) do
    ~H"""
    <svg
      aria-hidden="true"
      width="16"
      height="16"
      viewBox="0 0 16 16"
      fill="none"
      stroke="currentColor"
    >
      <circle cx="8" cy="8" r="4.1" stroke-width="1.4" />
      <circle cx="8" cy="8" r="1.4" stroke-width="1.2" />
      <path
        d="M8 1.3v2.4M8 12.3v2.4M1.3 8h2.4M12.3 8h2.4M3.3 3.3L5 5M11 11l1.7 1.7M3.3 12.7L5 11M11 5l1.7-1.7"
        stroke-width="1.6"
      />
    </svg>
    """
  end

  attr :letter, :string, required: true

  @doc "A key together with ⌘ or Ctrl, as this computer calls it: `next.css` shows one of the two."
  def key(assigns) do
    ~H"""
    <kbd class="key-cmd">⌘{@letter}</kbd><kbd class="key-ctrl">Ctrl+{@letter}</kbd>
    """
  end

  attr :id, :string, required: true
  attr :long, :boolean, required: true, doc: "whether there is anything to fold"
  attr :open, :boolean, required: true

  attr :click, :string,
    required: true,
    doc: "the event that folds and unfolds, with `value` as `id`"

  attr :value, :any, required: true
  attr :more, :string, required: true, doc: "what the button says while it is folded"
  slot :inner_block, required: true

  @doc "Something long, of which the beginning shows. All of it is in the page, so a copy has it."
  def folding(assigns) do
    ~H"""
    <div class={["folding", (@long and not @open) && "short"]} id={@id}>
      {render_slot(@inner_block)}
    </div>
    <button
      :if={@long}
      type="button"
      class="link small more"
      phx-click={@click}
      phx-value-id={@value}
      aria-expanded={to_string(@open)}
      aria-controls={@id}
    >
      {if @open, do: "Show less", else: @more}
    </button>
    """
  end

  attr :lines, :list, required: true, doc: "`Native.lines/1` lines"
  attr :label, :string, required: true
  attr :marked, :any, default: nil, doc: "the range of lines to point out, from 1"

  @doc "Erlang code. Its colours are in the page: `NextPage` paints Beamtalk only."
  def erlang(assigns) do
    ~H"""
    <div class="bt-code erl" role="group" aria-label={@label}>
      <div
        :for={{line, n} <- Enum.with_index(@lines, 1)}
        class={["ln", @marked && n in @marked && "marked"]}
        id={if @marked && n == @marked.first, do: "marked-line"}
        style={"--i:#{line.indent}"}
        phx-no-format
      ><%= for segment <- line.segments do %><.segment segment={segment} /><% end %></div>
    </div>
    """
  end

  attr :segment, :any, required: true

  defp segment(%{segment: {:token, kind, text}} = assigns) do
    assigns = assign(assigns, kind: kind, text: text)
    ~H|<span class={"tok-" <> @kind}>{@text}</span>|
  end

  defp segment(%{segment: {text, kind, name}} = assigns) do
    to = if kind == "class", do: Paths.class(name), else: Paths.uses(name)
    assigns = assign(assigns, text: text, to: to)
    ~H|<.link patch={@to} class="ref">{@text}</.link>|
  end

  defp segment(assigns), do: ~H|{@segment}|

  attr :lines, :list, required: true, doc: "`Changes.diff_lines/1` lines"
  attr :label, :string, required: true
  attr :plain, :boolean, default: false, doc: "whether it isn't Beamtalk, so has no colours"

  def diff(assigns) do
    ~H"""
    <div class={["bt-code diff", @plain && "other"]} role="group" aria-label={@label}>
      <%= for line <- @lines do %>
        <div :if={line.kind == :hunk} class="gap">Further down</div><div
          :if={line.kind == :note}
          class="gap"
        >
          ({line.text})
        </div><div
          :if={line.kind not in [:hunk, :note]}
          class={["ln", line.kind]}
          data-side={line.kind}
          style={"--i:#{line.indent}"}
          phx-no-format
        ><span class="mk" data-mark={line.marker}><span class="sr">{mark_word(line.kind)}</span></span>{line.text}</div>
      <% end %>
    </div>
    """
  end

  defp mark_word(:add), do: "Added: "
  defp mark_word(:remove), do: "Removed: "
  defp mark_word(_kind), do: ""

  attr :label, :string, required: true
  attr :name, :string, required: true
  attr :value, :string, required: true
  attr :event, :string, required: true
  attr :id, :string, required: true

  @doc "A filter box that asks the server on every pause in typing."
  def filter(assigns) do
    ~H"""
    <form id={@id} class="filter" phx-change={@event} phx-submit={@event}>
      <label class="sr" for={@id <> "-in"}>{@label}</label>
      <input
        id={@id <> "-in"}
        class="field"
        type="search"
        name={@name}
        value={@value}
        placeholder={@label}
        autocomplete="off"
        spellcheck="false"
        phx-debounce="120"
      />
    </form>
    """
  end

  attr :sites, :list, required: true

  @doc "Methods as links, `Class » selector`."
  def site_links(assigns) do
    ~H"""
    <.link
      :for={site <- @sites}
      patch={Paths.method(site.class, site.side, site.selector)}
      class="link mono"
    >{site_label(site)}</.link>
    """
  end

  def site_label(%{class: class, side: "class", selector: selector}),
    do: "#{class} class » #{selector}"

  def site_label(%{class: class, selector: selector}), do: "#{class} » #{selector}"

  attr :id, :string, required: true
  attr :title, :string, required: true
  attr :yes, :string, required: true
  attr :doing, :string, required: true, doc: "what the button says while it works"
  attr :click, :string, required: true
  attr :no, :string, default: "Keep it"
  attr :keep, :string, required: true, doc: "the event of the button that changes nothing"
  attr :back, :string, default: nil, doc: "what has the focus once the question is gone"
  slot :inner_block, required: true

  @doc "A question on the page itself, for one that shows more than a sentence."
  def ask(assigns) do
    ~H"""
    <div
      id={@id}
      class="ask"
      role="group"
      aria-labelledby={"#{@id}-title"}
      tabindex="-1"
      phx-mounted={JS.focus()}
      phx-remove={@back && JS.focus(to: @back)}
    >
      <p id={"#{@id}-title"} class="name">{@title}</p>
      {render_slot(@inner_block)}
      <div class="line">
        <button type="button" class="btn" phx-click={@click} phx-disable-with={@doing}>
          {@yes}
        </button>
        <button type="button" class="link" phx-click={@keep}>{@no}</button>
      </div>
    </div>
    """
  end

  attr :text, :string, required: true

  @doc "What the workspace or the compiler said, its names in backticks as code."
  def words(assigns) do
    ~H|<.word :for={part <- Near.parts(@text)} part={part} />|
  end

  defp word(%{part: {_, name}} = assigns) do
    assigns = assign(assigns, :name, name)
    ~H|<code>{@name}</code>|
  end

  defp word(assigns), do: ~H|{@part}|

  slot :inner_block, required: true
  attr :role, :string, default: "alert"

  @doc "Something went wrong, in the words the workspace used."
  def trouble(assigns) do
    ~H"""
    <p class="trouble" role={@role}>{render_slot(@inner_block)}</p>
    """
  end

  attr :current_user, :any, required: true
  attr :class, :string, required: true

  @doc """
  Log out (BT-5108): only when an auth gate is active. A real form
  so the CSRF token rides a DELETE (`/logout`); a plain link cannot.
  """
  def logout(assigns) do
    ~H"""
    <.form
      :if={@current_user && BtAttachWeb.Auth.auth_required?()}
      for={%{}}
      action={~p"/logout"}
      method="delete"
      id="logout-form"
      class="logout-form"
    >
      <button type="submit" class={@class} title="End this session">Log out</button>
    </.form>
    """
  end
end
