# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Panel do
  @moduledoc """
  The panel beside every view of `/next` (ADR 0169 Amendment 2, BT-7359): one stream of what
  the person ran and what they and the agent said, and one box that either runs a text or
  asks the agent, as its mode says.

  The parts are those of `Workspace` (what is run) and `Agent` (the conversation). Without
  an agent it is the Workspace alone, and nothing on it speaks of a mode.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [chevron: 1, trouble: 1, words: 1]
  import Phoenix.LiveView, only: [push_event: 3]

  alias BtAttachWeb.Live.Next.About
  alias BtAttachWeb.Live.Next.Agent
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.Stream
  alias BtAttachWeb.Live.Next.Workspace, as: Work

  @doc """
  Set what the box does, `:run` or `:ask`, and open the panel. With `move: true` a text that
  is written goes along, unless something is written in the other mode already
  (`agent_box.js`).
  """
  def box(socket, mode, opts \\ [])
  def box(%{assigns: %{agent: nil}} = socket, _mode, _opts), do: Work.open(socket, true)

  def box(socket, mode, opts) do
    socket
    |> assign(:box, mode)
    |> Work.open(true)
    |> push_event("box_switched", %{mode: mode, move: opts[:move] == true})
  end

  @doc "The other mode than now."
  def other(%{assigns: %{box: :run}}), do: :ask
  def other(_socket), do: :run

  attr :entries, :list, required: true
  attr :dropped, :integer, required: true
  attr :open, :boolean, required: true
  attr :running, :any, required: true
  attr :pending, :string, required: true
  attr :owner, :string, required: true, doc: "whose the text kept in the browser tab is"
  attr :rows, :list, required: true, doc: "the classes a documentation can link to"
  attr :box, :atom, required: true, doc: "what the box does: `:run` or `:ask`"
  attr :agent, :map, required: true, doc: "the agent's conversation; `nil` without an agent"
  attr :about, :list, required: true, doc: "what goes along with the next question"
  attr :parts, :map, required: true, doc: "what each open question shows"
  attr :whole, :any, required: true, doc: "the questions shown in full"
  attr :error, :string, required: true
  attr :older, :list, required: true, doc: "the older conversations, while they are listed"
  attr :pictures, :list, required: true, doc: "what goes with the next question"
  attr :upload, :any, required: true
  attr :turns, :map, required: true, doc: "what was changed for each question"
  attr :cut, :boolean, required: true, doc: "whether there are changes that are not in the list"
  attr :put_back, :map, required: true, doc: "what the last undo took back"
  attr :changed, :integer, required: true, doc: "how many unsaved changes are the agent's"

  def panel(assigns) do
    blocks =
      Stream.blocks(
        assigns.entries,
        if(assigns.agent, do: Agent.shown(assigns.agent.entries, assigns.turns), else: []),
        assigns.agent && assigns.agent.began
      )

    assigns =
      assign(assigns,
        blocks: blocks,
        last: List.last(blocks),
        ask?: assigns.agent != nil and assigns.box == :ask,
        run_instead: run_instead(assigns, List.last(blocks)),
        again: again(assigns),
        ask_instead: ask_instead(assigns, List.last(blocks))
      )

    ~H"""
    <section
      class={[
        "work",
        !@open && "folded",
        @blocks == [] && @pending == nil && @older == nil && "fresh"
      ]}
      aria-label="Workspace"
    >
      <div class="work-bar">
        <button
          type="button"
          class="fold"
          phx-click="work_fold"
          aria-expanded={to_string(@open)}
          aria-controls="work-in"
        >
          <.chevron />
          <strong>Workspace</strong>
          <Agent.news :if={@agent} agent={@agent} />
        </button>
        <button :if={!@open} type="button" class="last mono" phx-click="work_fold" tabindex="-1">
          {Work.last(List.last(@entries))}
        </button>
        <button
          :if={@open and @agent != nil and @agent.status == :idle and @agent.entries != []}
          type="button"
          class="link small end"
          phx-click="agent_new"
          title="This one is kept among the older ones. What you ran stays in the list."
        >
          New conversation
        </button>
        <Agent.to_older :if={@open and @agent != nil} agent={@agent} listed={@older != nil} />
        <button
          :if={@open and @entries != []}
          type="button"
          class="icon clear"
          phx-click="work_clear"
          title={
            if(@agent, do: "Clear what you ran from the list.", else: "Clear the list.") <>
              " The names you gave stay."
          }
          aria-label={if @agent, do: "Clear what you ran from the list", else: "Clear the list"}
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
      <div class="work-in" id="work-in" hidden={!@open}>
        <Agent.older :if={@agent != nil and @older != nil} older={@older} error={@error} />
        <div
          class={["work-log", @agent && "talk"]}
          id="work-log"
          phx-hook="WorkLog"
          hidden={@agent != nil and @older != nil}
          role="log"
          data-from="the Workspace"
          aria-label={if @agent, do: "What was run and asked", else: "What was run"}
        >
          <p :if={@dropped > 0} class="mute small">{Work.dropped(@dropped)}</p>
          <p :if={@blocks == [] and @pending == nil and @agent == nil} class="mute">
            What you run is listed here, with its result.
          </p>
          <p :if={@blocks == [] and @pending == nil and @agent != nil} class="mute">
            <strong>Run</strong>
            evaluates Beamtalk. <strong>Ask</strong>
            goes to Claude Code on your account; its edits are under Changes, to keep or undo.
            <span :if={@agent.guide && @agent.guide.on && !@agent.guide.problem}>
              This project’s {@agent.guide.name} goes along.
            </span>
          </p>
          <%= for block <- @blocks do %>
            <.block
              block={block}
              rows={@rows}
              agent={@agent}
              turns={@turns}
              cut={@cut}
              put_back={@put_back}
              working={block == @last and @agent != nil and @agent.status != :idle}
              ask_instead={@ask_instead}
              run_instead={@run_instead}
              again={@again}
              idle={@running == nil}
            />
          <% end %>
          <Work.now :if={@pending} code={@pending} />
          <Agent.question
            :for={question <- if(@agent, do: Enum.take(@agent.questions, 1), else: [])}
            question={question}
            parts={@parts[question.id] || []}
            whole={question.id in @whole}
            more={length(@agent.questions) - 1}
            used={@agent.used}
            auto={@agent.mode == :auto}
          />
          <p
            :if={@agent && @agent.status != :idle && @agent.questions == []}
            id="agent-now"
            class="note mute"
          >
            {now(@agent)}
          </p>
          <p
            :if={@agent != nil and @agent.status == :idle and @changed > 0 and said?(@last)}
            id="agent-changed"
            class="note"
          >
            <.link patch={Paths.changes()} class="link">{Agent.changed(@changed)}</.link>
          </p>
        </div>
        <Work.box
          :if={@agent == nil}
          running={@running}
          owner={@owner}
          placeholder="Write Beamtalk here"
        />
        <div
          :if={@agent}
          id="box"
          class={["one", if(@ask?, do: "asks", else: "runs")]}
          hidden={@older != nil}
        >
          <div class="over-box">
            <.trouble :if={@error}><.words text={@error} /></.trouble>
            <Agent.over_box agent={@agent} />
            <About.marks :if={@ask? and @about != []} about={@about} />
          </div>
          <Work.box running={@running} owner={@owner} placeholder="Run Beamtalk" hidden={@ask?}>
            <.modes ask={false} />
          </Work.box>
          <Agent.box
            agent={@agent}
            owner={@owner}
            hidden={!@ask?}
            pictures={@pictures}
            upload={@upload}
          >
            <.modes ask />
          </Agent.box>
          <span
            id="box-key"
            phx-hook="KeyboardShortcuts"
            data-scope="window"
            data-shortcuts={Jason.encode!(%{"mod+." => "box_switch"})}
          ></span>
        </div>
      </div>
    </section>
    """
  end

  defp now(%{status: :stopping}), do: "Stopping…"
  defp now(%{summing: true}), do: "Summing the conversation up, to make room…"
  defp now(_agent), do: "The agent works…"

  attr :ask, :boolean, required: true

  # In the form of each mode once, so that it stands in the box itself.
  defp modes(assigns) do
    ~H"""
    <div class="seg which" role="group" aria-label="What the box does">
      <button
        :for={
          {mode, label, title} <- [
            {:run, "Run", "Enter runs the text as Beamtalk"},
            {:ask, "Ask", "Enter sends the text to the agent"}
          ]
        }
        type="button"
        class={@ask == (mode == :ask) && "on"}
        aria-pressed={to_string(@ask == (mode == :ask))}
        phx-click="box"
        phx-value-mode={mode}
        title={title <> ". Switch: ⌘. or Ctrl+."}
      >
        {label}
      </button>
    </div>
    """
  end

  attr :block, :any, required: true
  attr :rows, :list, required: true
  attr :agent, :map, required: true
  attr :turns, :map, required: true
  attr :cut, :boolean, required: true
  attr :put_back, :map, required: true
  attr :working, :boolean, required: true, doc: "whether the agent is at this block now"
  attr :ask_instead, :any, required: true
  attr :run_instead, :any, required: true
  attr :again, :any, required: true, doc: "the failure whose question can be asked again"
  attr :idle, :boolean, required: true, doc: "whether something can be run now"

  defp block(%{block: {:run, entry}} = assigns) do
    assigns = assign(assigns, :entry, entry)

    ~H"""
    <Work.entry entry={@entry} rows={@rows} about={@agent != nil}>
      <button
        :if={@entry.id == @ask_instead}
        type="button"
        class="link small instead"
        phx-click="agent_instead"
        phx-value-id={@entry.id}
      >
        Ask the agent instead
      </button>
    </Work.entry>
    """
  end

  defp block(%{block: {:began, _at}} = assigns),
    do: ~H|<p id="agent-began" class="began mute small"><span>New conversation</span></p>|

  defp block(%{block: {:steps, [_, _ | _] = steps}, working: false} = assigns) do
    assigns = assign(assigns, steps: steps, first: hd(steps).id, state: Stream.state(steps))

    ~H"""
    <details id={"steps-#{@first}"} class="said steps" phx-mounted={JS.ignore_attributes(["open"])}>
      <summary><Agent.steps steps={@steps} state={@state} /></summary>
      <Agent.said :for={step <- @steps} entry={step} rows={@rows} idle={@idle} />
    </details>
    """
  end

  defp block(%{block: {:steps, steps}} = assigns) do
    assigns = assign(assigns, :steps, steps)

    ~H"""
    <Agent.said :for={step <- @steps} entry={step} rows={@rows} idle={@idle} />
    """
  end

  defp block(%{block: {:said, %{kind: :changed} = entry}} = assigns) do
    assigns = assign(assigns, :entry, entry)

    ~H"""
    <Agent.line entry={@entry} turns={@turns} cut={@cut} put_back={@put_back} />
    """
  end

  defp block(%{block: {:said, entry}} = assigns) do
    assigns = assign(assigns, :entry, entry)

    ~H"""
    <Agent.said entry={@entry} rows={@rows} idle={@idle} />
    <button
      :if={@entry.id == @run_instead}
      type="button"
      class="link small instead right"
      phx-click="run_said"
      phx-value-id={@entry.id}
      disabled={!@idle}
    >
      Run it instead
    </button>
    <button
      :if={@entry.id == @again}
      id="agent-again"
      type="button"
      class="link small instead"
      phx-click="agent_again"
      title="Sends your last question once more"
    >
      Try again
    </button>
    """
  end

  # Under the failure itself: what was run since is not what is tried again.
  defp again(%{agent: %{again: true, entries: said}}) do
    failure = said |> Enum.reverse() |> Enum.find(&(&1.kind == :error))
    failure && failure.id
  end

  defp again(_assigns), do: nil

  # The line of the question says it already.
  defp said?({:said, %{kind: :changed}}), do: false
  defp said?({kind, _}), do: kind in [:said, :steps]
  defp said?(nil), do: false

  # Both links are at the latest thing only. Further up, it was meant as it was.
  defp ask_instead(%{agent: %{} = agent}, {:run, %{error: error, code: code} = entry})
       when is_binary(error),
       do: if(Stream.prose?(code) and not Agent.asked?(agent, entry), do: entry.id)

  defp ask_instead(_assigns, _last), do: nil

  # The answer to it does not take the link away, only the next question or run does.
  defp run_instead(%{agent: %{entries: said}} = assigns, _last) do
    question = said |> Enum.reverse() |> Enum.find(&(&1.kind == :question))
    ran = List.last(assigns.entries)

    if question && (ran == nil or ran.id < question.at) &&
         Stream.code?(question.text, names(assigns)),
       do: question.id
  end

  defp run_instead(_assigns, _last), do: nil

  # The classes, and what the person gave a name in the runs that are listed.
  defp names(assigns) do
    given =
      for %{code: code} <- assigns.entries,
          [_, name] <- [Regex.run(~r/\A\s*([a-z_]\w*)\s*:=/, code)],
          do: name

    MapSet.new(given ++ Enum.map(assigns.rows, & &1["name"]))
  end
end
