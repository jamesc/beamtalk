# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Application do
  @moduledoc """
  The project's application on every view of `/next` (BT-7373). A project opens although
  its application doesn't start; then a line says so and why, with "Try again". It goes by
  itself once the application runs, whoever started it.
  """

  use Phoenix.Component

  import Phoenix.LiveView, only: [start_async: 3]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.RequestContext

  def init_assigns, do: %{application: nil, application_error: nil}

  @doc "Read how it is. `nil` stands for one that runs, too: there is nothing to say."
  def load(socket) do
    case Facade.dispatch(:application, %{}, RequestContext.build(socket)) do
      %{state: "running"} -> assign(socket, application: nil, application_error: nil)
      %{state: _} = application -> assign(socket, :application, application)
      _none -> assign(socket, application: nil, application_error: nil)
    end
  end

  @doc "Start it. That may take long, so the page doesn't wait for it."
  def start(%{assigns: %{application: %{state: state} = application}} = socket)
      when state != "starting" do
    ctx = RequestContext.build(socket)

    socket
    |> assign(application: %{application | state: "starting"}, application_error: nil)
    |> start_async(:start_application, fn ->
      Facade.dispatch(:start_application, %{}, ctx)
    end)
  end

  def start(socket), do: socket

  @doc "The answer to `start/1`."
  def started(socket, {:ok, {:ok, _application}}), do: load(socket)
  def started(socket, {:ok, error}), do: socket |> load() |> failed(Code.error_text(error))

  def started(socket, {:exit, _reason}),
    do: socket |> load() |> failed("The request ended unexpectedly.")

  defp failed(%{assigns: %{application: nil}} = socket, _why), do: socket
  defp failed(socket, why), do: assign(socket, :application_error, why)

  attr :application, :map, required: true
  attr :error, :string, required: true, doc: "why the request itself failed, if it did"
  attr :owner, :boolean, required: true

  def banner(assigns) do
    ~H"""
    <section class="banner calm" aria-label="The application">
      <p :if={@application.state == "starting"} role="status">The application is starting…</p>
      <p :if={@application.state != "starting"} class="why" role="status">
        <strong>{title(@application.state)}</strong> {why(@application)}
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
      <p :if={@owner and @application.missing != []} class="small wide">
        To pass {them(@application)} on from your terminal, run in the project's folder: <code>{command(@application)}</code>, or <button
          type="button"
          class="link"
          phx-click="work_try"
          phx-value-code={set(@application.missing)}
          phx-no-format
        >set {them(@application)} in the Workspace</button> and try again.
      </p>
      <details :if={more?(@application)} class="wide">
        <summary class="small">The whole report</summary>
        <pre class="lines mono">{@application.report}</pre>
      </details>
    </section>
    """
  end

  defp title("stopped"), do: "The application has stopped."
  defp title(_failed), do: "The application isn't running."

  defp why(%{state: "failed", reason: reason}) when is_binary(reason), do: reason
  defp why(%{state: "not_started"}), do: "The project was opened without it."
  defp why(_stopped), do: nil

  # The report only repeats a reason that is all there is.
  defp more?(%{report: report, reason: reason}),
    do: is_binary(report) and String.trim(report) != reason

  defp command(%{missing: names} = application) do
    workspace =
      with name when is_binary(name) <- application[:workspace], do: " --workspace #{name}"

    "beamtalk workspace start#{workspace}" <> Enum.map_join(names, &" --env #{&1}")
  end

  defp set(names), do: Enum.map_join(names, "\n", &~s|System setEnv: "#{&1}" value: ""|)

  defp them(%{missing: [_]}), do: "it"
  defp them(_several), do: "them"
end
