# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Texts do
  @moduledoc """
  The page of a file of the project that isn't code in `/next`. `show/2` is for its
  `README.md` or `AGENTS.md` as it is on disk (BT-7376), which everybody may read.
  `show_file/2` is for any that the workspace doesn't keep closed, with its unsaved change,
  and only for the Owner, who can edit it here (BT-7490).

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
  alias BtAttachWeb.Live.Next.Paths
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

  # The version of a file that isn't there.
  @none "none"
  def none, do: @none

  @doc """
  Show the file `path` of the project, or that there is none yet. `source` is what the editor
  starts from; `version` is nil when the file can't be edited here.
  """
  def show_file(socket, path) do
    file = %{name: path, path: path, text: "", source: "", ends: nil, version: nil}
    file = Map.merge(file, %{truncated: false, unsaved: false, error: nil})

    text =
      case Facade.dispatch(:read_file, %{path: path}, RequestContext.build(socket)) do
        {:ok, %{text: text} = read} ->
          source = String.replace(text, "\r\n", "\n")

          known =
            Map.merge(
              %{source: source, ends: ends(text)},
              Map.take(read, [:path, :version, :unsaved])
            )

          shown(%{Map.merge(file, known) | text: text})

        {:error, reason} when elem(reason, 1) == :file_not_found ->
          %{file | version: @none}

        other ->
          %{file | error: Code.error_text(other)}
      end

    assign(socket, text: text, page: nil, method: nil, uses: nil)
  end

  # How the lines of a text end: `:lf` or `:crlf` all of them, or the text itself.
  defp ends(text) do
    cond do
      not String.contains?(text, "\r\n") -> :lf
      text =~ ~r/(?<!\r)\n/ -> {:mixed, text}
      true -> :crlf
    end
  end

  @doc """
  What was typed in the browser, with the ends of line that the file has. Where they are
  mixed, a line that stays keeps its own, and a new one gets that of most.
  """
  def written(text, typed) do
    typed = String.replace(typed, "\r\n", "\n")

    case text[:ends] do
      :crlf -> String.replace(typed, "\n", "\r\n")
      {:mixed, before} -> as_before(before, String.split(typed, "\n"))
      _ -> typed
    end
  end

  defp as_before(before, typed) do
    {rest, [last]} = before |> String.split("\n") |> Enum.split(-1)
    windows = Enum.count(rest, &String.ends_with?(&1, "\r"))
    most = if windows * 2 > length(rest), do: "\r\n", else: "\n"

    lines =
      Enum.map(rest, fn line ->
        if String.ends_with?(line, "\r"),
          do: {binary_part(line, 0, byte_size(line) - 1), "\r\n"},
          else: {line, "\n"}
      end)

    lines
    |> Enum.map(&elem(&1, 0))
    |> Kernel.++([last])
    |> List.myers_difference(typed)
    |> Enum.flat_map_reduce(Enum.map(lines, &elem(&1, 1)) ++ [most], fn
      {:eq, same}, ends ->
        {own, ends} = Enum.split(ends, length(same))
        {Enum.zip(same, own), ends}

      {:del, gone}, ends ->
        {[], Enum.drop(ends, length(gone))}

      {:ins, new}, ends ->
        {Enum.map(new, &{&1, most}), ends}
    end)
    |> elem(0)
    |> then(fn all ->
      {all, [{last, _}]} = Enum.split(all, -1)
      Enum.map_join(all, fn {line, ending} -> line <> ending end) <> last
    end)
  end

  # As much as a browser gets of a file: what the workspace reads of a text at most.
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

  attr :text, :map, required: true, doc: "as of `show/2` or `show_file/2`"
  attr :try, :boolean, required: true, doc: "as of `Components.doc/1`"
  attr :rows, :list, required: true, doc: "as of `Components.doc/1`"
  attr :owner, :boolean, required: true
  attr :draft, :boolean, required: true, doc: "whether something typed for it isn't accepted"
  attr :editing, :boolean, required: true
  slot :inner_block, required: true, doc: "the editor, while it is open"

  def page(assigns) do
    ~H"""
    <section class="project-text">
      <div class="title">
        <h1 class={@text[:path] && "mono"}>{@text.name}</h1>
        <span :if={@text[:unsaved]} class="amber small">Not saved yet</span>
        <span :if={@owner and not @editing} class="end">
          <.link :if={@text[:path] == nil} patch={Paths.file(@text.name)} class="link">
            Edit<span class="sr">{@text.name}</span>
          </.link>
          <button
            :if={@text[:version]}
            type="button"
            class="link"
            phx-click="edit"
            phx-value-what="file"
          >
            {edit_word(@text, @draft)}
          </button>
        </span>
      </div>
      <.trouble :if={@text.error}><.words text={@text.error} /></.trouble>
      <p :if={@text[:version] == none()} class="mute">There is no such file yet.</p>
      <p :if={@draft and not @editing} class="amber small">
        You typed something here and did not accept it.
      </p>
      <%= cond do %>
        <% @editing -> %>
          {render_slot(@inner_block)}
        <% markdown?(@text) -> %>
          <.body text={@text} try={@try} rows={@rows} />
        <% @text.text != "" -> %>
          <div class="written">{DocFormat.plain(@text.text)}</div>
          <.goes_on :if={@text.truncated} />
        <% true -> %>
      <% end %>
    </section>
    """
  end

  defp edit_word(_text, true), do: "Go on editing"
  defp edit_word(%{version: @none}, _draft), do: "Write it"
  defp edit_word(_text, _draft), do: "Edit"

  defp markdown?(%{name: name}), do: String.downcase(Path.extname(name)) == ".md"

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
    <.goes_on :if={@text.truncated} />
    """
  end

  defp goes_on(assigns) do
    ~H"""
    <p class="mute">The file goes on, but only its start is shown.</p>
    """
  end
end
