# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.ProjectApplication do
  @moduledoc """
  The project's application on every view of `/next` (BT-7373). A project opens although
  its application doesn't start; then a line says so and why, with "Try again". It goes by
  itself once the application runs, whoever started it. The project's own page then says
  that it runs (`Home`).
  """

  use Phoenix.Component

  import Phoenix.LiveView, only: [start_async: 3]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.RequestContext

  @doc "`application` is one that doesn't run; `application_runs` whether there is one that does."
  def init_assigns, do: %{application: nil, application_error: nil, application_runs: false}

  @doc "Read how it is. If that can't be told now, what is known stays."
  def load(socket) do
    case read(socket) do
      {:error, _reason} -> socket
      application -> show(socket, application)
    end
  end

  defp read(socket), do: Facade.dispatch(:application, %{}, RequestContext.build(socket))

  defp show(socket, %{state: state} = application) when state != "running",
    do: assign(socket, application: application, application_runs: false)

  defp show(socket, running_or_none),
    do:
      assign(socket,
        application: nil,
        application_error: nil,
        application_runs: running_or_none != nil
      )

  @doc "Start it. That may take long, so the page doesn't wait for it."
  def start(%{assigns: %{application: %{state: state} = application}} = socket)
      when state != "starting" do
    ctx = RequestContext.build(socket)

    socket
    |> assign(
      application: Map.merge(application, %{state: "starting", before: application}),
      application_error: nil
    )
    |> start_async(:start_application, fn ->
      Facade.dispatch(:start_application, %{}, ctx)
    end)
  end

  def start(socket), do: socket

  @doc "The answer to `start/1`."
  def started(socket, {:ok, {:ok, application}}), do: socket |> show(application) |> load()
  def started(socket, {:ok, error}), do: failed(socket, Code.error_text(error))
  def started(socket, {:exit, _reason}), do: failed(socket, "The request ended unexpectedly.")

  # The start may go on although its answer never came, so it is read once more.
  defp failed(%{assigns: %{application: application}} = socket, why) do
    case load(assign(socket, :application, application[:before] || application)) do
      %{assigns: %{application: nil}} = socket -> socket
      socket -> assign(socket, :application_error, why)
    end
  end

  attr :application, :map, required: true
  attr :error, :string, required: true, doc: "why the request itself failed, if it did"
  attr :owner, :boolean, required: true
  attr :home, :boolean, required: true, doc: "whether this is the first page"

  # A narrow window has it on the first page only: there the first sentence and the button, and
  # the rest below "More".
  def banner(assigns) do
    {first, rest} = why(assigns.application)
    starting = assigns.application.state == "starting"

    assigns =
      assign(assigns,
        first: first,
        rest: rest,
        hint: not starting and assigns.owner and assigns.application.missing != [],
        report: not starting and more?(assigns.application)
      )

    ~H"""
    <section class={["banner app", !@home && "on-wide"]} aria-label="The application">
      <p :if={@application.state == "starting"} role="status">The application is starting…</p>
      <p :if={@application.state != "starting"} class="why" role="status">
        <strong>{title(@application.state)}</strong> {@first}
        <span :if={@rest} class="on-wide">{@rest}</span>
        <span :if={@error} class="bad">{@error}</span>
      </p>
      <button
        :if={@owner and @application.state != "starting"}
        type="button"
        class="btn"
        phx-click="start_application"
      >
        {if @application.state == "failed", do: "Try again", else: "Start it"}
      </button>
      <.hint :if={@hint} application={@application} class="on-wide" />
      <details :if={@report or @hint or @rest} class={["wide", !@report && "on-narrow"]}>
        <summary class="small">
          <span class="on-wide">The whole report</span><span class="on-narrow">More</span>
        </summary>
        <p :if={@rest} class="on-narrow">{@rest}</p>
        <.hint :if={@hint} application={@application} class="on-narrow" />
        <pre :if={@report} class="lines mono">{@application.report}</pre>
      </details>
    </section>
    """
  end

  attr :application, :map, required: true
  attr :class, :string, required: true

  defp hint(assigns) do
    ~H"""
    <p class={["small wide", @class]}>
      To pass {them(@application)} on from your terminal, run in the project's folder: <code>{command(@application)}</code>, or <button
        type="button"
        class="link"
        phx-click="work_try"
        phx-value-code={set(@application.missing)}
        phx-no-format
      >set {them(@application)} in the Workspace</button> and try again.
    </p>
    """
  end

  defp title("stopped"), do: "The application has stopped."
  defp title(_failed), do: "The application isn't running."

  # The first sentence, and the others.
  defp why(%{state: "failed", reason: reason}) when is_binary(reason) do
    case String.split(reason, ~r/(?<=[.!?]) (?=[A-Z])/, parts: 2) do
      [first, rest] -> {first, rest}
      [all] -> {all, nil}
    end
  end

  defp why(%{state: "not_started"}), do: {"The project was opened without it.", nil}
  defp why(_stopped), do: {nil, nil}

  # Whether the report says more than the line does.
  defp more?(%{report: report, reason: reason}),
    do: is_binary(report) and words(report) != words(reason || "")

  defp words(text), do: Regex.scan(~r/[\p{L}\p{N}]+/u, text)

  defp command(%{missing: names} = application) do
    workspace =
      with name when is_binary(name) <- application[:workspace], do: " --workspace #{name}"

    "beamtalk workspace start#{workspace}" <> Enum.map_join(names, &" --env #{&1}")
  end

  defp set(names), do: Enum.map_join(names, "\n", &~s|System setEnv: "#{&1}" value: ""|)

  defp them(%{missing: [_]}), do: "it"
  defp them(_several), do: "them"
end
