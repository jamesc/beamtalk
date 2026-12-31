# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Running do
  @moduledoc """
  What runs, for the Inspector of `/next` (BT-7572): the tree in the list on the left, and
  the overview in the middle.

  The workspace says what runs, whose child each is and what needs a look
  (`beamtalk_workspace_running`). Here it is only folded, searched and drawn. A workspace
  that is older than that says which actors run and not whose they are: they are listed
  then without a tree.

  Brothers of the same class are one line with their number. A supervisor is open and such
  a line is folded until somebody says otherwise. What was said is kept by where the line
  stands, its name and the names above it, so it stays when a supervisor starts an actor
  again and that has another pid.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [chevron: 1]

  alias BtAttachWeb.Live.Next.About
  alias BtAttachWeb.Live.Next.Crashes
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Values

  # The most brothers that one open line shows.
  @brothers_shown 200
  # The most crashes in the list, which has other things to show.
  @ended_shown 5
  # How many with messages waiting the overview lists, those with the most first.
  @look_shown 20
  # From when on it is said how long an actor has been in the same call, in milliseconds. A
  # shorter time says nothing, as what runs is read every few seconds only.
  @told_after 5000

  @nothing %{
    rows: [],
    tree: true,
    actors: 0,
    memory: nil,
    look: [],
    most_memory: [],
    # Who worked the most since the last reading, which was so many milliseconds ago.
    busiest: [],
    over_ms: nil,
    # For the next reading.
    seen: nil
  }

  @doc "Nothing runs, as far as is known."
  def nothing, do: @nothing

  # ── What the workspace says ─────────────────────────────────────────────────

  @doc """
  The answer of the workspace, with the names that the session has for the actors: `names` is
  a map from pid to name.
  """
  def read(%{rows: rows} = said, names) do
    rows = for row <- rows, do: row(row, names)
    Map.merge(@nothing, %{said | rows: rows})
  end

  @doc "The same from the rows of `actors`, which an older workspace has."
  def read_actors(actors, names) do
    rows = for %{system: false} = actor <- actors, do: row(actor, names)
    look = rows |> Enum.filter(&(&1.waiting > 0)) |> Enum.sort_by(&(-&1.waiting))

    %{
      @nothing
      | rows: Enum.map(rows, &%{&1 | waits: &1.waiting > 0}),
        tree: false,
        actors: length(rows),
        look: Enum.map(look, & &1.id)
    }
  end

  defp row(%{pid: pid, pid_text: id} = row, names) do
    class = known(row[:class])
    kind = row[:kind] || :actor
    # What the runtime started has no page.
    page? = class != nil and kind != :process and row[:system] != true

    %{
      id: id,
      pid: pid,
      root: Values.pid(id),
      kind: kind,
      parent: known(row[:parent]),
      class: class && to_string(class),
      # What it is registered as, and what the session calls it.
      registered: known(row[:name]),
      name: names[pid],
      module: known(row[:module]),
      term: if(page?, do: term(kind, class, row.module, pid)),
      waiting: row[:queue_depth] || 0,
      waits: row[:waits] == true,
      doing: known(row[:doing]),
      place: known(row[:place]),
      memory: row[:memory],
      # How long it has been in the same call, and whether it was already when it was first read.
      for_ms: known(row[:for_ms]),
      at_least: row[:at_least] == true,
      long: row[:long] == true
    }
  end

  defp term(:supervisor, class, module, pid), do: {:beamtalk_supervisor, class, module, pid}
  defp term(_actor, class, module, pid), do: {:beamtalk_object, class, module, pid}

  defp known(none) when none in [nil, :null, :undefined], do: nil
  defp known(value), do: value

  @doc "The actors of the project."
  def actors(%{rows: rows}), do: for(%{kind: :actor, term: term} = row <- rows, term, do: row)

  @doc "What it is called where no pid stands beside it: its class, or what else is known."
  def label(%{class: class}) when class != nil, do: class
  def label(%{registered: name}) when name != nil, do: name
  def label(%{module: module}) when module != nil, do: to_string(module)
  def label(%{root: root}), do: root

  @doc """
  Where an actor that a supervisor started stands, to tell later which one took its place
  (`successor/2`). Nil for any other.
  """
  def family(running, pid) do
    case row_of(running, pid) do
      %{id: id, parent: parent, class: class} when parent != nil ->
        ids = for %{parent: ^parent, class: ^class, id: id} <- running.rows, do: id
        %{id: id, parent: parent, class: class, ids: ids}

      _ ->
        nil
    end
  end

  defp row_of(_running, nil), do: nil
  defp row_of(%{rows: rows}, pid), do: Enum.find(rows, &(&1.pid == pid))

  @doc "The one actor of that class that its supervisor has started since. Nil if there are more."
  def successor(running, %{parent: parent, class: class, ids: ids}) do
    since =
      for %{parent: ^parent, class: ^class} = row <- running.rows, row.id not in ids, do: row

    with [row] <- since, do: row, else: (_ -> nil)
  end

  def successor(_running, nil), do: nil

  @doc "The address of its page: by the name that the session has for it, if any. Nil without one."
  def path(%{term: nil}), do: nil
  def path(row), do: Paths.object([row.name || row.root])

  # ── The lines of the tree ───────────────────────────────────────────────────

  @doc """
  The lines to draw as `%{running: lines, alone: lines}`: the tree of the supervisors, and the
  actors that none started. Without a supervisor, or if nobody can say, all are `running`.

  `flipped` has the keys of the lines that are not as they are at first, `q` is what is
  searched, and `open` the pid of what is on the page.
  """
  def lines(running, flipped, q, open) do
    tree = tree(running.rows, String.downcase(String.trim(q)), flipped, open)
    {alone, below} = tree.children |> Map.get(nil, []) |> Enum.split_with(&(&1.kind == :actor))

    if tree.supervised?,
      do: %{running: brothers(below, "", 0, tree), alone: brothers(alone, "-", 0, tree)},
      else: %{running: brothers(alone, "", 0, tree), alone: []}
  end

  defp tree(rows, q, flipped, open) do
    ids = MapSet.new(rows, & &1.id)
    # One whose supervisor isn't listed stands on top.
    rows = for row <- rows, do: if(row.parent in ids, do: row, else: %{row | parent: nil})
    # Of all rows: a search that finds no supervisor moves no actor to another group.
    supervised? = supervised?(rows)
    found = if q != "", do: found(rows, q)
    rows = if found, do: Enum.filter(rows, &(&1.id in found)), else: rows

    %{
      children: Enum.group_by(rows, & &1.parent),
      supervised?: supervised?,
      q: q,
      flipped: flipped,
      open: open
    }
  end

  # Whether anything but actors stands on top.
  defp supervised?(rows), do: Enum.any?(rows, &(&1.parent == nil and &1.kind != :actor))

  # What is searched, with all that is above it.
  defp found(rows, q) do
    by_id = Map.new(rows, &{&1.id, &1})

    Enum.reduce(rows, MapSet.new(), fn row, found ->
      if matches?(row, q), do: with_parents(row, by_id, found), else: found
    end)
  end

  defp with_parents(nil, _by_id, found), do: found

  defp with_parents(row, by_id, found) do
    if row.id in found,
      do: found,
      else: with_parents(by_id[row.parent], by_id, MapSet.put(found, row.id))
  end

  defp matches?(row, q),
    do: Enum.any?([label(row), row.registered, row.name, row.id], &has?(&1, q))

  @doc "Whether the text has the lower-case `q` in it. Nil has nothing."
  def has?(nil, _q), do: false
  def has?(text, q), do: String.contains?(String.downcase(text), q)

  defp brothers(rows, above, depth, tree) do
    rows
    |> Enum.group_by(&label/1)
    |> Enum.sort_by(fn {label, _} -> {String.downcase(label), label} end)
    |> Enum.flat_map(fn
      {_label, [row]} -> one(row, single_key(above, row), label(row), depth, tree)
      {label, rows} -> many(rows, label, above, depth, tree)
    end)
  end

  defp single_key(above, row), do: above <> "/" <> label(row)
  defp many_key(above, label), do: above <> "/" <> label <> "*"
  defp member_key(many, row), do: many <> row.id

  defp one(row, key, title, depth, tree) do
    children = Map.get(tree.children, row.id, [])
    open = if children != [], do: open?(key, true, tree)

    line = %{
      line(key, title, depth)
      | open: open,
        to: path(row),
        pid: row.root,
        # Its registered name, unless that is what it is called here.
        note: if(row.registered != title, do: row.registered),
        waiting: waiting([row], if(open == false, do: tree)),
        long: long([row], if(open == false, do: tree)),
        page: on?(row, tree),
        on: on?(row, tree) or (open == false and hides_open?([row], tree))
    }

    [line | if(open, do: brothers(children, key, depth + 1, tree), else: [])]
  end

  defp many(rows, label, above, depth, tree) do
    key = many_key(above, label)
    # The search leads to one of them, or to all of this class.
    single? =
      tree.q != "" and
        Enum.any?(rows, &(is_map_key(tree.children, &1.id) or not has?(label, tree.q)))

    open = open?(key, single?, tree)
    count = length(rows)
    line = %{line(key, label, depth) | open: open, count: count}

    if open do
      rows = Enum.sort_by(rows, & &1.pid)
      waiting = rows |> Enum.filter(&(&1.waits or &1.long)) |> Enum.sort_by(&(-&1.waiting))

      first =
        MapSet.new(
          Enum.take(rows, @brothers_shown) ++ Enum.take(waiting, @brothers_shown),
          & &1.id
        )

      shown = Enum.filter(rows, &(&1.id in first or on?(&1, tree)))

      more = count - length(shown)

      [line | Enum.flat_map(shown, fn row -> member(row, key, depth + 1, tree) end)] ++
        if(more > 0,
          do: [%{line(key <> "+", "and #{more} more", depth + 1) | more: true}],
          else: []
        )
    else
      on = Enum.any?(rows, &on?(&1, tree)) or hides_open?(rows, tree)
      [%{line | waiting: waiting(rows, tree), long: long(rows, tree), on: on}]
    end
  end

  # Its class stands above it, so it is called by what is its own.
  defp member(row, key, depth, tree),
    do: one(row, member_key(key, row), row.name || row.registered || row.root, depth, tree)

  defp line(key, title, depth) do
    %{
      key: key,
      title: title,
      depth: depth,
      open: nil,
      count: nil,
      to: nil,
      pid: nil,
      note: nil,
      waiting: 0,
      long: nil,
      # Whether it is what is on the page, and whether it is marked: also if it hides that.
      page: false,
      on: false,
      more: false
    }
  end

  # In a search the lines are folded apart from how they stand without one.
  defp open?(key, at_first, tree), do: at_first != flip_key(key, tree.q) in tree.flipped

  defp flip_key(key, ""), do: key
  defp flip_key(key, _q), do: "?" <> key

  # How many messages wait for what a folded line hides: a mark doesn't go with folding.
  defp waiting(rows, nil), do: Enum.sum(for %{waits: true} = row <- rows, do: row.waiting)

  defp waiting(rows, tree) do
    below = Enum.flat_map(rows, &Map.get(tree.children, &1.id, []))
    waiting(rows, nil) + if(below == [], do: 0, else: waiting(below, tree))
  end

  # The longest call of these, if one takes long.
  defp long(rows, nil),
    do: Enum.max(for(%{long: true, for_ms: ms} <- rows, do: ms), fn -> nil end)

  defp long(rows, tree) do
    below = Enum.flat_map(rows, &Map.get(tree.children, &1.id, []))
    both = [long(rows, nil), if(below != [], do: long(below, tree))]
    both |> Enum.reject(&is_nil/1) |> Enum.max(fn -> nil end)
  end

  defp on?(row, tree), do: tree.open != nil and row.pid == tree.open

  # A folded line stands for what is on the page, if it hides that.
  defp hides_open?(_rows, %{open: nil}), do: false

  defp hides_open?(rows, tree) do
    below = Enum.flat_map(rows, &Map.get(tree.children, &1.id, []))
    below != [] and (Enum.any?(below, &on?(&1, tree)) or hides_open?(below, tree))
  end

  @doc "Fold or unfold the line `key`."
  def flip(flipped, key, q) do
    key = flip_key(key, String.trim(q))
    if key in flipped, do: MapSet.delete(flipped, key), else: MapSet.put(flipped, key)
  end

  @doc "What was folded in a search is of no use in another one."
  def search_again(flipped), do: MapSet.reject(flipped, &String.starts_with?(&1, "?"))

  @doc "Unfold what hides the process `pid`."
  def reveal(running, flipped, pid) do
    by_id = Map.new(running.rows, &{&1.id, &1})

    case Enum.find(running.rows, &(&1.pid == pid)) do
      nil ->
        flipped

      row ->
        {_key, shut, folded} = way(row, by_id, running)

        flipped
        |> MapSet.difference(MapSet.new(shut))
        |> MapSet.union(MapSet.new(folded))
    end
  end

  # The key of the line of `row`, the keys of the supervisors above it, and those of the lines
  # above it that stand for brothers.
  defp way(row, by_id, running) do
    parent = by_id[row.parent]

    {above, shut, folded} =
      if parent do
        {key, shut, folded} = way(parent, by_id, running)
        {key, [key | shut], folded}
      else
        {if(alone?(row, by_id, running), do: "-", else: ""), [], []}
      end

    label = label(row)

    brothers =
      Enum.count(running.rows, fn other ->
        label(other) == label and by_id[other.parent] == parent and
          (parent != nil or other.kind == :actor == (row.kind == :actor))
      end)

    if brothers > 1 do
      many = many_key(above, label)
      {member_key(many, row), shut, [many | folded]}
    else
      {single_key(above, row), shut, folded}
    end
  end

  defp alone?(%{kind: :actor}, by_id, running),
    do: Enum.any?(running.rows, &(by_id[&1.parent] == nil and &1.kind != :actor))

  defp alone?(_row, _by_id, _running), do: false

  # ── In the list ─────────────────────────────────────────────────────────────

  attr :running, :map, required: true
  attr :flipped, :any, required: true
  attr :q, :string, required: true
  attr :names, :list, required: true
  attr :crashes, :list, required: true
  attr :object, :any, required: true, doc: "what is on the page, nil if the page is closed"
  attr :system, :boolean, required: true, doc: "whether the runtime's own are listed, too"
  attr :owner, :boolean, required: true

  @doc "The groups of the list, below its search field."
  def list(assigns) do
    q = assigns.q |> String.trim() |> String.downcase()
    crashes = if q == "", do: assigns.crashes, else: Enum.filter(assigns.crashes, &ended?(&1, q))

    assigns =
      assign(assigns,
        lines: lines(assigns.running, assigns.flipped, assigns.q, on_page(assigns.object)),
        names: Enum.filter(assigns.names, &(q == "" or has?(&1.name, q) or has?(&1.what, q))),
        crashes: Enum.take(crashes, @ended_shown),
        more: max(length(crashes) - @ended_shown, 0),
        search?: q != ""
      )

    ~H"""
    <Crashes.group crashes={@crashes} more={@more} object={@object} />
    <div :if={@names != []} class="group" id="values">
      <h2 class="head">Your values</h2>
      <.link
        :for={name <- @names}
        patch={Paths.object([name.name])}
        class={["item", match?(%{path: [root | _]} when root == name.name, @object) && "on"]}
      >
        <span class="mono">{name.name}</span><span class="note">{name.what}</span>
      </.link>
    </div>
    <div :if={@lines.running != [] or not @search?} class="group" id="running">
      <div class="head line">
        <h2 class="sort">Running</h2>
        <button
          :if={@owner and @running.tree}
          type="button"
          class="link end"
          phx-click="system_processes"
          aria-pressed={to_string(@system)}
        >
          {if @system, do: "Only yours", else: "System's too"}
        </button>
      </div>
      <.line :for={line <- @lines.running} line={line} />
      <p :if={@lines.running == []} class="mute pad small">Nothing of yours.</p>
    </div>
    <div :if={@lines.alone != []} class="group" id="alone">
      <h2 class="head">Without a supervisor</h2>
      <.line :for={line <- @lines.alone} line={line} />
    </div>
    <p
      :if={@search? and @lines == %{running: [], alone: []} and @names == [] and @crashes == []}
      class="mute pad"
    >
      Nothing matches.
    </p>
    """
  end

  defp ended?(crash, q),
    do: has?(crash.class, q) or has?(crash.name, q) or Enum.any?(crash.pids, &has?(&1, q))

  @doc "The process that is on the page, also while the page shows something that it holds."
  def on_page(%{through: through}), do: Enum.find(through, & &1)
  def on_page(_object), do: nil

  attr :line, :map, required: true

  defp line(%{line: %{more: true}} = assigns) do
    ~H"""
    <p class="item mute small" style={"--d:#{@line.depth}"}>
      <span class="leaf">{@line.title}</span>
    </p>
    """
  end

  defp line(assigns) do
    ~H"""
    <div class={["item", @line.on && "on"]} style={"--d:#{@line.depth}"}>
      <button
        :if={@line.open != nil}
        type="button"
        class={["fold", @line.count == nil && "only"]}
        phx-click="toggle_running"
        phx-value-key={@line.key}
        aria-expanded={to_string(@line.open)}
        aria-label={@line.count == nil && "Children of #{@line.title}"}
      >
        <.chevron /><span :if={@line.count} class="cut">{@line.title}</span>
        <span :if={@line.count} class="tally">{@line.count}</span>
      </button>
      <.link
        :if={@line.count == nil and @line.to}
        patch={@line.to}
        title={"#{@line.title} #{@line.pid}"}
        aria-current={@line.page && "page"}
        class={["cut", @line.open == nil && "leaf", @line.title == @line.pid && "mono"]}
      >{@line.title}</.link>
      <span
        :if={@line.count == nil and @line.to == nil}
        title={@line.pid}
        class={["cut", @line.open == nil && "leaf", @line.title == @line.pid && "mono"]}
      >{@line.title}</span>
      <span :if={@line.note && @line.waiting == 0 && !@line.long} class="note why mono">
        {@line.note}
      </span>
      <span :if={@line.waiting > 0} class="note amber" title={messages(@line.waiting)}>
        <span class="dot look"></span>{Values.thousands(@line.waiting)} waiting
      </span>
      <span
        :if={@line.waiting == 0 and @line.long}
        class="note amber"
        title={"In the same call for #{time(@line.long)}"}
      >
        <span class="dot look"></span>{time(@line.long)} in a call
      </span>
    </div>
    """
  end

  # ── The overview ────────────────────────────────────────────────────────────

  attr :running, :map, required: true
  attr :crashes, :list, required: true
  attr :known, :boolean, required: true, doc: "whether the workspace could say what has crashed"

  @doc "What needs a look, and what uses the most memory."
  def overview(assigns) do
    by_id = Map.new(assigns.running.rows, &{&1.id, &1})
    of = fn ids -> for id <- ids, row = by_id[id], do: row end

    assigns =
      assign(assigns,
        look: of.(Enum.take(assigns.running.look, @look_shown)),
        more: max(length(assigns.running.look) - @look_shown, 0),
        most: of.(assigns.running.most_memory),
        busiest:
          for(
            %{pid_text: id, percent: percent} <- assigns.running.busiest,
            row = by_id[id],
            do: {row, percent}
          ),
        over: known(assigns.running.over_ms)
      )

    ~H"""
    <p class="mute" id="numbers">{numbers(@running)}</p>
    <p :if={@crashes == [] and @look == []} class="after" id="fine">
      <span :if={@known}>No actor has ended with an error.</span> No messages are waiting.
    </p>
    <div :if={@crashes != [] or @look != []}>
      <h2 class="part">Needs a look</h2>
      <div class="rows" id="look">
        <Crashes.row :for={crash <- @crashes} crash={crash} />
        <div :for={row <- @look} class="slot look">
          <.who row={row} />
          <span class="told">
            <%= if row.waits do %>
              {messages(row.waiting)}<.doing row={row} before=", in " />{lasts(row, " for ")}
            <% else %>
              {lasts(row, "In the same call for ")}<.doing row={row} before=", in " />
            <% end %>
          </span>
        </div>
        <p :if={@more > 0} class="mute small" id="look-more">
          {more_look(@more)} a look. The list marks them.
        </p>
      </div>
    </div>
    <div :if={@over} id="work">
      <h2 class="part">
        Works the most <span class="mute small">share of all the work {in_the_last(@over)}</span>
      </h2>
      <div class="rows">
        <div :for={{row, percent} <- @busiest} class="slot look">
          <.who row={row} />
          <span class="told">{percent} %<.doing row={row} before=", in " /></span>
        </div>
        <p :if={@busiest == []} class="mute">No actor did 1 % or more.</p>
      </div>
    </div>
    <div :if={@most != []}>
      <h2 class="part">Uses the most memory</h2>
      <div class="rows" id="memory">
        <div :for={row <- @most} class="slot look">
          <.who row={row} />
          <span>{size(row.memory)}</span>
        </div>
      </div>
    </div>
    """
  end

  attr :row, :map, required: true

  defp who(assigns) do
    ~H"""
    <span class="who">
      <.link patch={path(@row)} class="link">{label(@row)}</.link>
      <span class="mono mute">{@row.name || @row.registered || @row.root}</span>
    </span>
    """
  end

  attr :row, :map, required: true
  attr :before, :string, required: true

  @doc "What an actor does that isn't waiting for a message: the method of the project it is in."
  def doing(assigns) do
    assigns = assign(assigns, :method, Crashes.method(assigns.row))

    ~H"""
    <span :if={@method}>{@before}<.link
      patch={Paths.method(@method.class, @method.side, @method.selector)}
      class="link mono"
    >{About.name(@method)}</.link></span><span :if={@method == nil and @row.doing}>{@before}<span class="mono">{@row.doing}</span></span>
    """
  end

  defp numbers(%{actors: 0}), do: "No actors"

  defp numbers(%{actors: count, memory: memory}) do
    actors = if count == 1, do: "1 actor", else: "#{Values.thousands(count)} actors"
    if memory, do: "#{actors}, #{size(memory)}", else: actors
  end

  defp more_look(1), do: "1 more actor needs"
  defp more_look(count), do: "#{Values.thousands(count)} more actors need"

  @doc "How long an actor has been in the same call, after `before`. Nil if that says nothing."
  def lasts(%{for_ms: ms, at_least: at_least}, before) when ms != nil and ms >= @told_after,
    do: "#{before}#{if at_least, do: "at least "}#{time(ms)}"

  def lasts(_row, _before), do: nil

  @doc "A time in milliseconds, in words."
  def time(ms) when ms < 120_000, do: "#{round(ms / 1000)} s"
  def time(ms) when ms < 7_200_000, do: "#{div(ms, 60_000)} min"
  def time(ms), do: "#{div(ms, 3_600_000)} h"

  defp in_the_last(ms) when ms < 1500, do: "in the last second"
  defp in_the_last(ms), do: "in the last #{round(ms / 1000)} seconds"

  @doc "How many messages wait, in words."
  def messages(1), do: "1 message waiting"
  def messages(count), do: "#{Values.thousands(count)} messages waiting"

  @doc "A number of bytes in words."
  def size(bytes) when bytes < 1024, do: "#{bytes} bytes"
  def size(bytes) when bytes < 1024 * 1024, do: "#{Float.round(bytes / 1024, 1)} KB"
  def size(bytes), do: "#{Float.round(bytes / 1024 / 1024, 1)} MB"
end
