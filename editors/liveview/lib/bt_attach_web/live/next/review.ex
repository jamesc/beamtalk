# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Review do
  @moduledoc """
  The changes that are not on disk, in the order to read them (ADR 0169 Decision 4):
  class by class, then every edit that several methods have in common, once, then
  the tests. A class with one change is just that change, so a small change is a
  plain list.

  Every change is in exactly one place. An edit is shown once for several methods
  only when their diffs were compared: the same lines go and come, and nothing else
  changed in any of them. A rename can change methods without a row of their own, so
  when one writes to their files, that is said instead.
  """

  use Phoenix.Component

  import BtAttachWeb.Live.Next.Components

  alias BtAttachWeb.Live.Next.About
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.PendingFile

  # ── Sorting ─────────────────────────────────────────────────────────────────

  @doc """
  `changes` (of `Next.Changes`) as `%{code: groups, tests: groups}`. A group has a
  `:key` to fold it by and is a `:one` change, a `:class` with several, or the
  `:same` edit in several methods.
  """
  def sort(changes, rows) do
    classes = changes |> Enum.map(& &1.class) |> Enum.uniq()
    test_classes = Enum.filter(classes, &test?(rows, &1))
    {tests, code} = Enum.split_with(changes, &(&1.class in test_classes))
    %{code: groups(code, changes, rows, "code"), tests: groups(tests, changes, rows, "tests")}
  end

  # Also a class that only other test classes inherit from, which cannot run itself.
  # A class that is gone is not known to be one, and is read with the code.
  defp test?(rows, class), do: "TestCase" in Code.ancestors(rows, class)

  defp groups(changes, all, rows, part) do
    # A class that only moved is logged as a rename that keeps the name.
    renames = Enum.filter(all, &(&1.was && {&1.selector, &1.was} != {nil, &1.class}))

    same =
      changes
      |> Enum.filter(&comparable?(&1, all, renames))
      |> Enum.group_by(&edit(&1.lines))
      |> Enum.filter(fn {_edit, places} -> length(places) > 1 end)

    shown = for {_edit, places} <- same, place <- places, into: MapSet.new(), do: place.key

    below = same |> Enum.flat_map(&elem(&1, 1)) |> Enum.frequencies_by(& &1.class)

    classes =
      changes
      |> Enum.reject(&(&1.key in shown))
      |> by_class(below)
      |> Enum.sort_by(&if(Enum.any?(&1.changes, fn c -> c.what != nil end), do: 0, else: 1))

    # By name, so that undoing one of its places does not move an edit.
    classes ++
      (same |> Enum.map(&same(&1, part, renames, rows)) |> Enum.sort_by(&{heading(&1), &1.key}))
  end

  # In the order in which the classes come, which is the latest change first. `below`
  # counts the edits of a class that are shown once with those of other methods.
  defp by_class(changes, below) do
    in_class = Enum.group_by(changes, & &1.class)

    for class <- changes |> Enum.map(& &1.class) |> Enum.uniq() do
      more = Map.get(below, class, 0)

      case Enum.sort_by(in_class[class], &if(&1.what, do: 0, else: 1)) do
        [change] ->
          %{kind: :one, key: change.key, changes: [change], below: more}

        several ->
          %{kind: :class, key: "class:" <> class, class: class, changes: several, below: more}
      end
    end
  end

  # Only an edit of a method that is all that happened to it. A rename waits as a
  # change of its own beside the edit, under the new name also when the edit has the
  # old one, and what saving leaves out, or a later try hides, says so in its row.
  defp comparable?(change, all, renames) do
    change.selector != nil and change.what == nil and change.savable and change.lines != [] and
      change.hidden_with == nil and
      Enum.count(all, &(method(&1) == method(change))) == 1 and
      not Enum.any?(renames, &named_before?(&1, change))
  end

  defp method(change), do: {change.class, change.side, change.selector}

  defp named_before?(%{selector: nil} = rename, change), do: rename.was == change.class

  defp named_before?(rename, change),
    do: {rename.class, rename.side, rename.was} == method(change)

  # Whether a rename writes to a file of `change`: it may have changed the method, and
  # its row does not say which methods it changed.
  defp renamed_in?(change, renames, rows) do
    own = for %{"name" => name, "source_file" => file} <- rows, name == change.class, do: file
    Enum.any?(own ++ change.files, &PendingFile.touched?(renames, rows, &1))
  end

  # What goes and comes, without the lines around it: one list for each run of
  # lines, so an edit in two places of a method is not the same as in one.
  defp edit(lines) do
    lines
    |> Enum.chunk_by(&(&1.kind in [:add, :remove]))
    |> Enum.filter(&(hd(&1).kind in [:add, :remove]))
    |> Enum.map(fn run -> Enum.map(run, &{&1.kind, &1.text}) end)
  end

  defp same({edit, [first | others] = places}, part, renames, rows) do
    whole = Enum.all?(others, &(&1.lines == first.lines))

    %{
      kind: :same,
      key: "same:#{part}:#{:erlang.phash2(edit)}",
      changes: places,
      selector: if(Enum.all?(others, &(&1.selector == first.selector)), do: first.selector),
      whole: whole,
      renamed: Enum.any?(places, &renamed_in?(&1, renames, rows)),
      lines: if(whole, do: first.lines, else: only_changed(first.lines))
    }
  end

  defp only_changed(lines) do
    gap = %{kind: :hunk, marker: "", text: "", indent: 0}

    lines
    |> Enum.chunk_by(&(&1.kind in [:add, :remove]))
    |> Enum.filter(&(hd(&1).kind in [:add, :remove]))
    |> Enum.intersperse([gap])
    |> Enum.concat()
  end

  # ── Folding ─────────────────────────────────────────────────────────────────

  @doc "The keys that `Fold all` closes: one line is left for each class and each edit."
  def keys(%{code: code, tests: tests}), do: Enum.map(code ++ tests, & &1.key)

  # ── Showing ─────────────────────────────────────────────────────────────────

  # Sorted in the components, not in the page's template: a variable there is worked
  # out and sent again whenever anything on the page changes.

  attr :changes, :list, required: true
  attr :rows, :list, required: true
  attr :closed, :any, required: true, doc: "the keys that are folded"

  @doc "Folds all changes, or opens them; nothing when there is but one."
  def fold_all(assigns) do
    assigns = assign(assigns, :keys, assigns.changes |> sort(assigns.rows) |> keys())

    ~H"""
    <button :if={length(@keys) > 1} type="button" class="link" phx-click="fold_changes">
      {if Enum.all?(@keys, &(&1 in @closed)), do: "Open all", else: "Fold all"}
    </button>
    """
  end

  attr :changes, :list, required: true
  attr :rows, :list, required: true
  attr :closed, :any, required: true, doc: "the keys that are folded"
  attr :role, :atom, required: true

  attr :cut, :boolean, default: false, doc: "whether there are changes that are not in the list"
  attr :ask, :boolean, default: false, doc: "whether there is an agent to ask about one"
  attr :asked, :map, default: %{}, doc: "the texts of the questions to the agent"
  attr :of, :string, default: nil, doc: "the one question whose changes are shown, or nil"

  def list(assigns) do
    assigns = assign(assigns, :sorted, sort(assigns.changes, assigns.rows))

    ~H"""
    <.group
      :for={group <- @sorted.code}
      group={group}
      cut={@cut}
      closed={@closed}
      role={@role}
      ask={@ask}
      asked={@asked}
      of={@of}
    />
    <%= if @sorted.code != [] and @sorted.tests != [] do %>
      <h2 class="sort tests-part">
        <.fold key="tests" closed={@closed}>
          Tests <span class="mute small">{size(Enum.flat_map(@sorted.tests, & &1.changes))}</span>
        </.fold>
      </h2>
    <% end %>
    <%= if @sorted.code == [] or "tests" not in @closed do %>
      <.group
        :for={group <- @sorted.tests}
        group={group}
        cut={@cut}
        closed={@closed}
        role={@role}
        ask={@ask}
        asked={@asked}
        of={@of}
      />
    <% end %>
    """
  end

  defp size(changes) do
    {files, code} = Enum.split_with(changes, &(&1.kind == "file"))
    classes = code |> Enum.uniq_by(& &1.class) |> length()
    files = length(files)

    places =
      [
        (classes > 1 or (classes == 1 and files > 0)) && Changes.count(classes, "class", "es"),
        (files > 1 or (classes > 0 and files > 0)) && Changes.count(files, "file")
      ]
      |> Enum.filter(& &1)

    in_places = if places != [], do: " in " <> Enum.join(places, " and ")
    "#{Changes.count(length(changes), "change")}#{in_places}"
  end

  @doc "How much waits, for the line under the title."
  def total(changes) do
    # A file doesn't run.
    if Enum.any?(changes, &(&1.kind == "file")),
      do: "#{size(changes)}, not on disk yet.",
      else: "#{size(changes)} running, not on disk yet."
  end

  attr :key, :string, required: true
  attr :closed, :any, required: true
  slot :inner_block, required: true

  defp fold(assigns) do
    ~H"""
    <button
      type="button"
      class="fold name"
      phx-click="toggle_change"
      phx-value-key={@key}
      aria-expanded={to_string(@key not in @closed)}
    >
      <.chevron />{render_slot(@inner_block)}
    </button>
    """
  end

  attr :group, :map, required: true
  attr :cut, :boolean, required: true
  attr :closed, :any, required: true
  attr :role, :atom, required: true
  attr :ask, :boolean, required: true
  attr :asked, :map, required: true, doc: "the texts of the questions to the agent"
  attr :of, :string, required: true, doc: "the one question whose changes are shown, or nil"

  defp group(%{group: %{kind: :one}} = assigns) do
    ~H"""
    <.change
      :for={change <- @group.changes}
      change={change}
      below={@group.below}
      closed={@closed}
      role={@role}
      ask={@ask}
      asked={@asked}
      of={@of}
    />
    """
  end

  defp group(%{group: %{kind: :class}} = assigns) do
    ~H"""
    <div class="change">
      <h2 class="sort">
        <.fold key={@group.key} closed={@closed}>
          <span class="mono">{@group.class}</span>
          <span class="mute small">{size(@group.changes)}</span>
          <.below n={@group.below} />
        </.fold>
      </h2>
      <div :if={@group.key not in @closed} class="within">
        <.change
          :for={change <- @group.changes}
          change={change}
          closed={@closed}
          role={@role}
          ask={@ask}
          asked={@asked}
          of={@of}
          within
        />
      </div>
    </div>
    """
  end

  defp group(%{group: %{kind: :same}} = assigns) do
    assigns = assign(assigns, :by, assigns.group.changes |> Enum.map(& &1.by) |> Enum.uniq())

    ~H"""
    <div class="change same">
      <h2 class="sort">
        <.fold key={@group.key} closed={@closed}>
          <span class="mono">{heading(@group)}</span>
          <span class="small">The same edit in {length(@group.changes)} methods</span>
          <span class="mute small">{Enum.join(@by, ", ")}</span>
          <span :if={not @group.renamed and not @cut} class="good small">
            Checked: nothing else changed in them
          </span>
          <span :if={@group.renamed} class="mute small">A rename changes their files too</span>
        </.fold>
      </h2>
      <%= if @group.key not in @closed do %>
        <.diff lines={@group.lines} label="What changed in each of them" />
        <p :if={not @group.whole} class="mute small">The lines around it are not the same.</p>
        <div class="places">
          <div :for={change <- @group.changes} class="place">
            <.link patch={change.to} class="link mono">{place(change, @group)}</.link>
            <span :if={length(@by) > 1} class="mute small">{change.by}</span>
            <.questions change={change} asked={@asked} of={@of} />
            <About.button :if={@ask} change={change} />
            <.undo change={change} role={@role} />
          </div>
        </div>
      <% end %>
    </div>
    """
  end

  # Without the selector when the heading has it.
  defp place(change, %{selector: nil}), do: change.name
  defp place(%{class: class, side: "class"}, _group), do: "#{class} class"
  defp place(%{class: class}, _group), do: class

  defp heading(%{selector: selector}) when is_binary(selector), do: selector

  # Methods with different names: what is new says which edit it is.
  defp heading(%{lines: lines}) do
    said = for %{kind: kind, text: text} <- lines, String.trim(text) != "", do: {kind, text}

    case List.keyfind(said, :add, 0) || List.keyfind(said, :remove, 0) do
      {_kind, text} -> String.trim(text)
      nil -> "Empty lines"
    end
  end

  attr :change, :map, required: true
  attr :closed, :any, required: true
  attr :role, :atom, required: true
  attr :ask, :boolean, required: true
  attr :asked, :map, required: true, doc: "the texts of the questions to the agent"
  attr :of, :string, required: true, doc: "the one question whose changes are shown, or nil"
  attr :below, :integer, default: 0
  attr :within, :boolean, default: false, doc: "under its class, whose name is not said again"

  defp change(assigns) do
    ~H"""
    <div class="change" data-from={"the change to #{@change.name}"}>
      <div class="row">
        <.fold key={@change.key} closed={@closed}>
          <span class="mono">{if @within, do: short(@change), else: @change.name}</span>
          <span :if={@change.what} class="mute small">{@change.what}</span>
          <span class="mute small">{@change.by}</span>
          <.below n={@below} />
        </.fold>
        <.questions change={@change} asked={@asked} of={@of} />
        <span class="acts">
          <.link :if={@change.to} patch={@change.to} class="link">
            Open<span class="sr">{@change.name}</span>
          </.link>
          <About.button :if={@ask} change={@change} />
          <.undo change={@change} role={@role} />
          <button
            :if={@change.kind == "file" && @change.savable && @role == :owner}
            type="button"
            class="link"
            phx-click="save_file"
            phx-value-key={@change.key}
            title="Only this file. What else waits stays."
          >
            Save<span class="sr">{@change.name}</span>
          </button>
          <button
            :if={@change.confirm && @role == :owner}
            type="button"
            class="link"
            phx-click="save_confirmed"
            phx-value-key={@change.key}
            data-confirm={"#{@change.confirm}: #{Enum.join(@change.applies, ", ")}? This changes files on disk."}
          >
            {@change.confirm}
          </button>
        </span>
      </div>
      <.diff
        :if={@change.key not in @closed and @change.lines != []}
        lines={@change.lines}
        label={"What changed in #{@change.name}"}
        plain={@change.kind == "file"}
      />
      <p :if={@change.hidden_with} class="mute small">
        A later try of this method runs in its place. Saving writes this change.
      </p>
      <p :if={not @change.savable and @change.confirm == nil} class="mute small">
        No file of this project has it, so saving leaves it out.
      </p>
    </div>
    """
  end

  attr :change, :map, required: true
  attr :asked, :map, required: true, doc: "the texts of the questions to the agent"
  attr :of, :string, required: true, doc: "the one question whose changes are shown, or nil"

  # The latest one, and how many changed the method before it. When only the changes of one
  # question are shown, it stands above the list.
  defp questions(%{of: nil, change: %{turns: [_ | _] = turns}} = assigns) do
    assigns = assign(assigns, turn: List.last(turns), before: length(turns) - 1)

    ~H"""
    <.link
      patch={Paths.changes(@turn)}
      class="link small asked"
      title={"What was changed for #{Changes.question(@asked, @turn)}"}
    >
      {Changes.question(@asked, @turn)}
    </.link>
    <span :if={@before > 0} class="mute small">
      and {@before} {if @before == 1, do: "question", else: "questions"} before
    </span>
    """
  end

  defp questions(assigns), do: ~H""

  attr :n, :integer, required: true

  defp below(assigns) do
    ~H"""
    <span :if={@n > 0} class="mute small">{@n} more below</span>
    """
  end

  defp short(%{selector: nil, name: name}), do: name
  defp short(%{selector: selector, side: "class"}), do: "class » #{selector}"
  defp short(%{selector: selector}), do: selector

  attr :change, :map, required: true
  attr :role, :atom, required: true

  defp undo(assigns) do
    ~H"""
    <button
      :if={@change.undo && @role == :owner}
      type="button"
      class="link"
      phx-click="undo"
      phx-value-key={@change.key}
      phx-disable-with="Undoing…"
      data-confirm={"Undo #{@change.name}? #{@change.undoes}"}
    >
      Undo<span class="sr">{@change.name}</span>
    </button>
    """
  end
end
