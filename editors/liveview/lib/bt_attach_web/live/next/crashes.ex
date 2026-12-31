# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Crashes do
  @moduledoc """
  The actors that ended with an error, for the Inspector of `/next` (BT-7386).

  The workspace keeps the last of them (`beamtalk_workspace_crashes`) and says when there
  is another. All that is shown is text that it made: what is declared secret is left out
  there. The page of such an actor has the address that it had while it ran.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [clock: 1]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.About
  alias BtAttachWeb.Live.Next.Objects
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.Workspace, as: Work
  alias BtAttachWeb.Live.RequestContext

  # How long after a run a crash is still told below its result.
  @just_after_ms 2_000

  def init_assigns do
    %{
      crashes: [],
      # The number of the newest one when the Inspector was last open in this tab.
      crashes_seen: nil,
      # What ran last, when it ended, and the newest one when it began.
      crash_run: nil
    }
  end

  @doc """
  Read the list, and ask to hear of the next one. To ask again does no harm, and is needed
  once the process of the workspace that has the list was started again. If the workspace can't
  say, what is known stays: with an empty list, old crashes would look new the next time.
  """
  def load(socket) do
    ctx = RequestContext.build(socket)
    Facade.dispatch(:subscribe_crashes, %{pid: self()}, ctx)

    case Facade.dispatch(:crashes, %{}, ctx) do
      {:ok, crashes} ->
        # What was there before this tab is nothing new. The numbers of a new workspace start
        # again.
        newest = newest(crashes)
        seen = min(socket.assigns.crashes_seen || newest, newest)
        socket |> assign(crashes: crashes, crashes_seen: seen) |> look()

      _ ->
        socket
    end
  end

  @doc "On a page of the Inspector its list is there to see."
  def look(%{assigns: %{view: :objects, crashes: crashes}} = socket),
    do: assign(socket, :crashes_seen, newest(crashes))

  def look(socket), do: socket

  @doc "Those that came since the Inspector was open."
  def unseen(crashes, seen), do: Enum.filter(crashes, &(&1.id > (seen || 0)))

  @doc "There is another one."
  def changed(socket), do: socket |> load() |> tell()

  defp newest([]), do: 0
  defp newest([%{id: id} | _]), do: id

  # ── Below what was run ──────────────────────────────────────────────────────

  @doc """
  Something runs now: `what` is `:print` in the panel, `:send` on an object's page, or `:load`
  of the project, which is not listed.
  """
  # The list could not be read yet, so nobody could tell which of them are new.
  def ran(%{assigns: %{crashes_seen: nil}} = socket, _what), do: assign(socket, :crash_run, nil)

  def ran(socket, what) do
    from = newest(socket.assigns.crashes)
    assign(socket, :crash_run, %{what: what, from: from, ended: nil})
  end

  @doc "It has ended, and its result is listed."
  def ended(%{assigns: %{crash_run: %{ended: nil} = run}} = socket),
    do: socket |> assign(:crash_run, %{run | ended: now()}) |> tell()

  def ended(socket), do: socket

  # That it is because of the run is likely and not known, so the line says only when.
  defp tell(%{assigns: %{crash_run: %{ended: ended, from: from, what: what}}} = socket)
       when ended != nil do
    with true <- now() - ended <= @just_after_ms,
         [crash | more] <- unseen(socket.assigns.crashes, from) do
      told = %{
        class: crash.class,
        reason: reason(crash),
        to: path(crash),
        more: length(more)
      }

      case what do
        :print -> Work.crashed(socket, told)
        :send -> Objects.crashed(socket, told)
        :load -> socket
      end
    else
      _ -> socket
    end
  end

  defp tell(socket), do: socket

  defp now, do: System.monotonic_time(:millisecond)

  # ── One of them ─────────────────────────────────────────────────────────────

  @doc """
  What the list has about the actor with this pid, as the workspace prints it. `pid` in it is
  this one, also if its supervisor started others since.
  """
  def find(crashes, pid) do
    if crash = Enum.find(crashes, &(pid in &1.pids)), do: Map.put(crash, :pid, pid)
  end

  @doc "The address of its page."
  def path(crash), do: Paths.object([bare(crash)])

  defp bare(%{pids: [pid | _]}),
    do: pid |> String.trim_leading("<") |> String.trim_trailing(">")

  @doc "What it is called: its registered name, or its class."
  def called(%{name: nil, class: class}), do: class
  def called(%{name: name}), do: name

  @doc """
  Why it ended. Of a hidden text the kind of error is left, and nil if that says no more than
  that it was one.
  """
  def reason(%{reason: :hidden, error: "Error"}), do: nil
  def reason(%{reason: :hidden, error: kind}), do: kind
  def reason(%{reason: ""} = crash), do: crash.error
  def reason(%{reason: reason}), do: reason

  @doc "The method it happened in, or nil."
  def method(%{place: nil}), do: nil

  def method(%{place: place}) do
    side = if place.class_side, do: "class", else: "instance"
    %{class: place.class, side: side, selector: place.selector}
  end

  defp short(crash), do: (reason(crash) || "an error") <> others(crash, " and ")

  defp others(%{other_reasons: 0}, _before), do: ""
  defp others(%{other_reasons: 1}, before), do: before <> "1 other reason"
  defp others(%{other_reasons: count}, before), do: before <> "#{count} other reasons"

  attr :crashes, :list, required: true
  attr :seen, :integer, required: true

  @doc "The mark at the Inspector in the bar."
  def mark(assigns) do
    assigns =
      assign(assigns,
        title:
          case unseen(assigns.crashes, assigns.seen) do
            [] -> nil
            [%{class: class}] -> "#{class} has ended with an error"
            unseen -> "#{length(unseen)} actors have ended with an error"
          end
      )

    ~H"""
    <span :if={@title} id="crashed" class="dot failed" title={@title}>
      <span class="sr">{@title}</span>
    </span>
    """
  end

  attr :crashes, :list, required: true
  attr :more, :integer, required: true, doc: "how many the list leaves out"
  attr :object, :any, required: true, doc: "what is on the page, nil if the page is closed"

  @doc "The group in the list beside the page: it has room for one reason only."
  def group(assigns) do
    ~H"""
    <div :if={@crashes != []} class="group" id="ended-list">
      <h2 class="head">Ended with an error</h2>
      <.link
        :for={crash <- @crashes}
        patch={path(crash)}
        class={["item", match?(%{ended: %{id: id}} when id == crash.id, @object) && "on"]}
        title={short(crash)}
      >
        <span class={["cut", crash.name && "mono"]}>{called(crash)}</span>
        <span class="note why">{clock(div(crash.at, 1000))} {reason(crash) || "an error"}</span>
      </.link>
      <.link :if={@more > 0} patch={Paths.objects()} class="item mute small">and {@more} more</.link>
    </div>
    """
  end

  attr :crash, :map, required: true

  @doc "One of them on the overview, with the method that it happened in."
  def row(assigns) do
    assigns = assign(assigns, :method, method(assigns.crash))

    ~H"""
    <div class="slot look">
      <span class="who">
        <.link patch={path(@crash)} class="link">{@crash.class}</.link>
        <span class="mono mute">{@crash.name || bare(@crash)}</span>
      </span>
      <span class="short">
        {happened(@crash)}: {short(@crash)}<span :if={@method}>, in
        <.link
          patch={Paths.method(@method.class, @method.side, @method.selector)}
          class="link mono"
        >{About.name(@method)}</.link></span>
      </span>
    </div>
    """
  end

  defp happened(%{count: 1} = crash), do: "Ended with an error #{at(crash)}"

  defp happened(%{count: count} = crash),
    do: "Ended with an error #{count} times, last #{at(crash)}"

  # `at 10:09`, or the day: `on 3 Dec`.
  defp at(crash) do
    clock = clock(div(crash.at, 1000))
    if clock =~ ":", do: "at " <> clock, else: "on " <> clock
  end

  attr :object, :map, required: true
  attr :agent, :any, required: true
  attr :rows, :list, required: true, doc: "the classes that have a page"

  @doc "The page of an actor that ended with an error."
  def page(%{object: %{ended: crash}} = assigns) do
    assigns =
      assign(assigns,
        crash: crash,
        reason: reason(crash),
        method: method(crash),
        known: Enum.any?(assigns.rows, &(&1["name"] == crash.class))
      )

    ~H"""
    <div class="title">
      <h1 class="mono">{Enum.join(@object.path, " / ")}</h1>
      <.link :if={@known} patch={Paths.class(@crash.class)} class="link">{@crash.class}</.link>
      <span :if={!@known} class="mute">{@crash.class}</span>
      <About.button :if={@agent} crash={@crash.class} />
    </div>
    <p id="ended-why">
      This {@crash.class} has ended{if @reason, do: ":", else: " with an error."}
      <span :if={@reason} class="bad">{@reason}</span>
    </p>
    <p :if={@crash.reason == :hidden} class="mute">
      Its text is hidden: it may quote something that a class declares secret, or is very long.
      The log has it.
    </p>
    <p class="does mute">
      <span>{clock(div(@crash.at, 1000))}</span>
      <.link
        :if={@method}
        patch={Paths.method(@method.class, @method.side, @method.selector)}
        class="link mono"
      >{About.name(@method)}</.link>
      <span :if={@method && @crash.place.line}>line {@crash.place.line}</span>
      <span :if={@crash.count > 1}>
        It has ended {@crash.count} times{others(@crash, ", also for ")}.
      </span>
    </p>
    <div :if={@crash.held != []}>
      <h2 class="part">What it held at the end</h2>
      <div class="rows">
        <div :for={{name, value} <- @crash.held} class="slot">
          <span class="mono mute">{name}</span>
          <span class="mono">{value}</span>
        </div>
      </div>
    </div>
    """
  end

  attr :crashed, :map, required: true, doc: "what `tell/1` has noted"

  @doc "The line below what was run."
  def line(assigns) do
    ~H"""
    <p class="note small crashed">
      Since this ran, <.link patch={@crashed.to} class="link">{@crashed.class}</.link>
      has ended{if @crashed.reason, do: ":", else: " with an error."}
      <span :if={@crashed.reason} class="bad">{@crashed.reason}</span>
      <span :if={@crashed.more > 0} class="mute">and {@crashed.more} more</span>
    </p>
    """
  end
end
