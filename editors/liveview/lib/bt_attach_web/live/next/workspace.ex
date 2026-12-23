# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Workspace do
  @moduledoc """
  The Workspace panel of `/next` (BT-7041): where code is written and run, and the
  list of what was run. It stays beside every view, so it never changes because
  another place is opened.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [code: 1]

  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.SourceLines

  # The most entries the list keeps.
  @kept 200

  def init_assigns, do: %{entries: [], entries_dropped: 0, work_open: true, work_side: "bottom"}

  @doc "Add what a run gave at the end of the list."
  def add(socket, outcome) do
    entry = Map.put(outcome, :id, System.unique_integer([:positive, :monotonic]))
    all = socket.assigns.entries ++ [entry]
    dropped = max(length(all) - @kept, 0)

    socket
    |> assign(:entries, Enum.drop(all, dropped))
    |> update(:entries_dropped, &(&1 + dropped))
  end

  @doc "The address of the object a run answered, when it has one: a running actor."
  def object({:beamtalk_object, _class, _module, pid}) when is_pid(pid) do
    root = pid |> :erlang.pid_to_list() |> to_string() |> String.trim("<") |> String.trim(">")
    Paths.object([root])
  end

  def object(_term), do: nil

  attr :entries, :list, required: true
  attr :dropped, :integer, required: true
  attr :open, :boolean, required: true
  attr :side, :string, required: true
  attr :running, :any, required: true

  def panel(assigns) do
    ~H"""
    <section class={["work", @side, !@open && "folded"]} aria-label="Workspace">
      <div class="work-bar">
        <button
          type="button"
          class="fold"
          phx-click="work_fold"
          aria-expanded={to_string(@open)}
          aria-controls="work-in"
        >
          <svg class="chev" aria-hidden="true" width="10" height="10" viewBox="0 0 10 10">
            <path d="M3 1l4 4-4 4" fill="none" stroke="currentColor" stroke-width="1.5" />
          </svg>
          <strong>Workspace</strong>
        </button>
        <button :if={!@open} type="button" class="last mono" phx-click="work_fold" tabindex="-1">
          {last(List.last(@entries))}
        </button>
        <span :if={!@open and @entries == []} class="mute">Write and run Beamtalk</span>
        <span class="end line">
          <button :if={@open and @entries != []} type="button" class="link" phx-click="work_clear">
            Clear
          </button>
          <button :if={@open} type="button" class="link wide" phx-click="work_side">
            {if @side == "bottom", do: "Move to the right", else: "Move to the bottom"}
          </button>
        </span>
      </div>
      <div class="work-in" id="work-in" hidden={!@open}>
        <div class="work-log" id="work-log" phx-hook="WorkLog" role="log" aria-label="What was run">
          <p :if={@dropped > 0} class="mute small">{@dropped} older entries were dropped.</p>
          <p :if={@entries == []} class="mute">
            What you run is listed here, with its result.
          </p>
          <div :for={entry <- @entries} id={"entry-#{entry.id}"} class="entry">
            <div class="entry-code">
              <.code lines={SourceLines.split(entry.code)} />
              <button type="button" class="link again" phx-click="work_again" phx-value-id={entry.id}>
                Edit again
              </button>
            </div>
            <pre :if={entry[:output]} class="out mono">{entry.output}</pre>
            <p :if={entry[:value]} class="value mono" phx-no-format><span class="mute" aria-hidden="true">→ </span><.link :if={entry[:object]} patch={entry.object} class="link">{entry.value}</.link><span :if={!entry[:object]}>{entry.value}</span></p>
            <p :if={entry[:error]} class="bad mono">{entry.error}</p>
            <p :for={warning <- entry[:warnings] || []} class="amber mono">{warning}</p>
          </div>
        </div>
        <form id="print-form" class="work-form" phx-submit="print">
          <div
            id="work-cm"
            class="cm-wrap"
            phx-hook="CmEditor"
            data-autocomplete="true"
            data-wrap="true"
            data-run="true"
            data-placeholder="Write Beamtalk here"
          >
            <textarea id="work-src" name="code" class="cm-field" phx-update="ignore"></textarea>
            <div id="work-host" class="cm-host" phx-update="ignore"></div>
          </div>
          <div class="line">
            <button :if={@running == nil} type="submit" class="btn go">Run <kbd>⌘↵</kbd></button>
            <button :if={@running != nil} type="button" class="btn" phx-click="stop">Stop</button>
            <span :if={@running != nil} class="mute" role="status">Running…</span>
          </div>
        </form>
      </div>
    </section>
    """
  end

  # What the folded panel says: the latest run on one line.
  defp last(nil), do: nil

  defp last(entry) do
    result = entry[:value] || entry[:error] || ""
    Enum.map_join([entry.code, result], "  →  ", &first_line/1)
  end

  defp first_line(text), do: text |> String.split("\n") |> hd()
end
