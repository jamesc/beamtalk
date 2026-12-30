# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Texts do
  @moduledoc """
  The page of the project's `README.md` or `AGENTS.md` in `/next` (BT-7376). The workspace
  reads it, and no other file.

  The project can come from anywhere, and an agent reads these texts as well. So the page
  shows what a reader would otherwise not see of them: HTML comments, and characters that
  don't show or turn the text around. For whatever else its layout leaves out, the text can
  be seen as it is written.

  The page of a package shows its README with `body/1`, too, but without HTML comments:
  they are notes for those who write it. They are in the text as it is written.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [doc: 1, trouble: 1, words: 1]

  alias BtAttach.Agent.Quoted
  alias BtAttach.DocFormat
  alias BtAttach.Facade
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.RequestContext

  @doc "Show the text `name`."
  def show(socket, name) do
    text =
      case Facade.dispatch(:project_text, %{name: name}, RequestContext.build(socket)) do
        {:ok, text} -> text |> shown() |> Map.merge(%{name: name, error: nil})
        other -> %{name: name, text: "", truncated: false, error: Code.error_text(other)}
      end

    assign(socket, text: text, page: nil, method: nil, uses: nil)
  end

  # As much as the workspace reads of a file.
  @most 262_144

  @doc """
  A text by others as the page shows it: as of `visible/1`, and cut if it got much longer by
  that.
  """
  @spec shown(%{text: String.t(), truncated: boolean()}) :: map()
  def shown(%{text: text} = file) do
    text = visible(text)

    if byte_size(text) > @most,
      do: %{file | text: text |> binary_part(0, @most) |> whole(), truncated: true},
      else: %{file | text: text}
  end

  # Without the part of a character that a cut left at the end.
  defp whole(text) do
    case :unicode.characters_to_binary(text) do
      {:incomplete, whole, _part} -> whole
      whole -> whole
    end
  end

  @doc "A text by others with every character that doesn't show spelled out."
  # The mark a file can begin with, and a line's end in a file from Windows, say nothing.
  @spec visible(String.t()) :: String.t()
  def visible(text) do
    text =
      text
      |> String.replace_invalid()
      |> String.replace_prefix("\uFEFF", "")
      |> String.replace("\r\n", "\n")

    # Two of those characters belong to an emoji, after its sign or before a keycap.
    ~r/(?<=\p{So})\x{FE0F}|\x{FE0F}(?=\x{20E3})|(?<=[\p{So}\p{Sk}\x{FE0F}])\x{200D}(?=\p{So})/u
    |> Regex.split(text, include_captures: true)
    |> Enum.map_join(&if(&1 in ["\uFE0F", "\u200D"], do: &1, else: Quoted.visible(&1)))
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
      <.trouble :if={@text.error}><.words text={@text.error} /></.trouble>
      <.body text={@text} try={@try} rows={@rows} />
    </section>
    """
  end

  attr :text, :map, required: true, doc: "as of `shown/1`"
  attr :try, :boolean, required: true, doc: "as of `Components.doc/1`"
  attr :rows, :list, required: true, doc: "as of `Components.doc/1`"
  attr :address, :any, default: nil, doc: "as of `Components.doc/1`"

  attr :comments, :boolean, default: true, doc: "whether HTML comments are shown in it, too"

  @doc "A text by others: laid out, and as it is written."
  def body(assigns) do
    ~H"""
    <.doc text={@text.text} try={@try} rows={@rows} address={@address} named all={@comments} />
    <details
      :if={@text.text != ""}
      id="text-written"
      class="written"
      phx-mounted={JS.ignore_attributes(["open"])}
    >
      <summary>As written</summary>
      {DocFormat.plain(@text.text)}
    </details>
    <p :if={@text.truncated} class="mute">The file goes on, but only its start is shown.</p>
    """
  end
end
