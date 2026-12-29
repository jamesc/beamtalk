# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Texts do
  @moduledoc """
  The page of the project's `README.md` or `AGENTS.md` in `/next` (BT-7376). The workspace
  reads it, and no other file.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [doc: 1, trouble: 1]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.RequestContext

  @doc "Show the text `name`."
  def show(socket, name) do
    text =
      case Facade.dispatch(:project_text, %{name: name}, RequestContext.build(socket)) do
        {:ok, text} -> Map.merge(text, %{name: name, error: nil})
        other -> %{name: name, text: "", truncated: false, error: Code.error_text(other)}
      end

    assign(socket, text: text, page: nil, method: nil, uses: nil)
  end

  attr :text, :map, required: true, doc: "as of `show/2`"
  attr :try, :boolean, required: true, doc: "as of `Components.doc/1`"
  attr :rows, :list, required: true, doc: "as of `Components.doc/1`"

  def page(assigns) do
    ~H"""
    <section class="project-text">
      <div class="title">
        <h1>{@text.name}</h1>
      </div>
      <.trouble :if={@text.error}>{@text.error}</.trouble>
      <.doc text={@text.text} try={@try} rows={@rows} named />
      <p :if={@text.truncated} class="mute">The file goes on, but only its start is shown.</p>
    </section>
    """
  end
end
