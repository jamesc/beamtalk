# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.RunningTest do
  @moduledoc "How the tree of what runs is folded, searched and kept (BT-7572)."
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Next.Running

  # `n` stands for the pid, and `parent` for that of the supervisor.
  defp row(n, class, parent \\ nil, over \\ %{}) do
    Map.merge(
      %{
        pid: pid(n),
        pid_text: text(n),
        kind: :actor,
        parent: if(parent, do: text(parent), else: :null),
        class: class,
        module: :"bt@#{class}",
        name: :null,
        system: false,
        queue_depth: 0,
        waits: false,
        doing: :null,
        place: :null,
        memory: 1000
      },
      over
    )
  end

  defp supervisor(n, class, parent \\ nil),
    do: n |> row(class, parent, %{kind: :supervisor}) |> Map.drop([:queue_depth, :waits, :memory])

  defp waiting(count), do: %{queue_depth: count, waits: true}
  defp text(n), do: "<0.#{n}.0>"
  # As the page writes it.
  defp number(n), do: "0.#{n}.0"
  defp pid(n), do: n |> text() |> to_charlist() |> :erlang.list_to_pid()

  defp read(rows, names \\ %{}),
    do: Running.read(%{rows: rows, actors: 0, memory: 0, look: [], most_memory: []}, names)

  defp running(rows, flipped \\ MapSet.new(), q \\ "", open \\ nil),
    do: Running.lines(read(rows), flipped, q, open).running

  defp shown(lines), do: Enum.map(lines, &{&1.depth, &1.title})

  test "the order is by name, whatever the workspace sends first" do
    rows = [
      supervisor(1, :Shop),
      row(5, :Zebra, 1),
      row(4, :ant, 1),
      row(3, :Bee, 1),
      supervisor(2, :Pool, 1),
      row(6, :Ant, 2)
    ]

    expected = [{0, "Shop"}, {1, "ant"}, {1, "Bee"}, {1, "Pool"}, {2, "Ant"}, {1, "Zebra"}]
    assert rows |> running() |> shown() == expected
    assert rows |> Enum.reverse() |> running() |> shown() == expected
  end

  test "without a supervisor there is one list" do
    rows = [row(1, :Clock), row(2, :Bank)]
    assert %{running: lines, alone: []} = Running.lines(read(rows), MapSet.new(), "", nil)
    assert shown(lines) == [{0, "Bank"}, {0, "Clock"}]
  end

  test "one whose supervisor isn't among the rows is listed all the same" do
    assert [{0, "Clock"}] == [row(1, :Clock, 99)] |> running() |> shown()
  end

  test "what was folded stays so when the supervisor and its actors have other pids" do
    rows = fn n -> [supervisor(n, :Shop), row(n + 1, :Clock, n), row(n + 2, :Clock, n)] end
    [_shop, clocks] = running(rows.(10))
    open = Running.flip(MapSet.new(), clocks.key, "")
    assert [_, _, {2, "0.11.0"}, {2, "0.12.0"}] = 10 |> rows.() |> running(open) |> shown()
    assert [_, _, {2, "0.21.0"}, {2, "0.22.0"}] = 20 |> rows.() |> running(open) |> shown()
    assert Running.flip(open, clocks.key, "") == MapSet.new()
  end

  test "of very many brothers those that wait and the open one are shown, too" do
    many = for n <- 1000..1499, do: row(n, :Job, 1)
    many = List.replace_at(many, 450, row(1450, :Job, 1, waiting(3)))
    rows = [supervisor(1, :Shop) | many]
    [_, jobs] = running(rows)
    assert {jobs.count, jobs.waiting, jobs.open} == {500, 3, false}

    [_, _ | lines] = running(rows, MapSet.new([jobs.key]), "", pid(1480))
    assert length(lines) == 203
    assert List.last(lines).title == "and 298 more"
    assert Enum.any?(lines, &(&1.title == number(1450) and &1.waiting == 3))
    assert Enum.any?(lines, &(&1.title == number(1480) and &1.on))
  end

  test "of very many brothers that all wait, the list shows a limited number" do
    many = for n <- 1000..1999, do: row(n, :Job, 1, waiting(n))
    rows = [supervisor(1, :Shop) | many]
    [_, jobs] = running(rows)
    [_, _ | lines] = running(rows, MapSet.new([jobs.key]))
    # The first of them, and those with the most messages.
    assert length(lines) == 401
    assert List.last(lines).title == "and 600 more"
    assert Enum.any?(lines, &(&1.title == number(1999)))
  end

  test "a search leaves an actor without a supervisor in its group" do
    rows = [supervisor(1, :Shop), row(2, :Clock, 1), row(3, :Gate), row(4, :Gate)]
    %{alone: [gates]} = Running.lines(read(rows), MapSet.new(), "", nil)
    assert %{running: [], alone: [found]} = Running.lines(read(rows), MapSet.new(), "gate", nil)
    assert {found.title, found.key} == {"Gate", gates.key}
  end

  test "a folded line is marked if it hides what is on the page" do
    rows = [
      supervisor(1, :Shop),
      supervisor(2, :Pool, 1),
      supervisor(3, :Pool, 1),
      row(4, :Job, 3)
    ]

    # The two pools are one line, folded at first.
    assert [%{on: false}, %{title: "Pool", on: true}] = running(rows, MapSet.new(), "", pid(4))
    [shop | _] = running(rows)
    shut = MapSet.new([shop.key])
    # Its own page is another one.
    assert [%{title: "Shop", on: true, page: false}] = running(rows, shut, "", pid(4))
    assert [%{title: "Shop", on: true, page: true} | _] = running(rows, shut, "", pid(1))
    assert [%{on: false}] = running(rows, shut)
  end

  test "to reveal an actor unfolds what is above it, and nothing else" do
    rows = [
      supervisor(1, :Shop),
      supervisor(2, :Pool, 1),
      supervisor(3, :Pool, 1),
      row(4, :Job, 3),
      row(5, :Job, 3),
      row(6, :Clock, 2),
      row(7, :Gate),
      row(8, :Gate)
    ]

    [%{key: shop} | _] = running(rows)
    shut = Running.flip(MapSet.new(), shop, "")
    assert [{0, "Shop"}] == rows |> running(shut) |> shown()

    revealed = Running.reveal(read(rows), shut, pid(5))

    assert rows |> running(revealed, "", pid(5)) |> shown() == [
             {0, "Shop"},
             {1, "Pool"},
             {2, number(2)},
             {3, "Clock"},
             {2, number(3)},
             {3, "Job"},
             {4, number(4)},
             {4, number(5)}
           ]

    # Also one that no supervisor has started.
    revealed = Running.reveal(read(rows), MapSet.new(), pid(8))
    assert [_, _, %{on: true}] = Running.lines(read(rows), revealed, "", pid(8)).alone
    assert Running.reveal(read(rows), shut, pid(99)) == shut
  end

  test "an actor is found by its number, with and without the brackets" do
    rows = [supervisor(1, :Shop), row(20, :Clock, 1), row(30, :Clock, 1)]

    for q <- ["0.30.0", "<0.30.0>"],
        do: assert({1, "Clock"} in shown(running(rows, MapSet.new(), q)))

    refute rows |> running(MapSet.new(), "0.40.0") |> shown() |> Enum.any?()
  end

  test "what is folded in a search is so only there" do
    rows = [supervisor(1, :Shop), row(2, :Clock, 1), row(3, :Clock, 1)]
    [shop | _] = running(rows, MapSet.new(), "clock")
    flipped = Running.flip(MapSet.new(), shop.key, "clock")
    assert [{0, "Shop"}] == rows |> running(flipped, "clock") |> shown()
    assert [{0, "Shop"}, {1, "Clock"}] == rows |> running(flipped) |> shown()
    assert Running.search_again(flipped) == MapSet.new()
  end

  test "an actor is called by the name that the session has for it" do
    running = read([row(2, :Clock), row(3, :Clock)], %{pid(3) => "wall"})
    [clocks] = Running.lines(running, MapSet.new(), "", nil).running
    lines = Running.lines(running, MapSet.new([clocks.key]), "", nil).running
    assert Enum.map(lines, & &1.title) == ["Clock", number(2), "wall"]
    assert List.last(lines).to == "/next/objects/wall"
    assert Enum.at(lines, 1).to == "/next/objects/0.2.0"
  end

  test "the overview lists a limited number of those with messages waiting" do
    overview = fn count ->
      rows = for n <- 1000..(999 + count), do: row(n, :Job, nil, waiting(5))
      said = %{rows: rows, actors: count, memory: 0, look: Enum.map(rows, & &1.pid_text)}
      running = Running.read(Map.put(said, :most_memory, []), %{})

      %{running: running, crashes: [], known: true, __changed__: nil}
      |> Running.overview()
      |> Phoenix.HTML.Safe.to_iodata()
      |> IO.iodata_to_binary()
      |> LazyHTML.from_fragment()
    end

    page = overview.(2000)
    assert page |> LazyHTML.query("#look .slot") |> Enum.count() == 20

    assert page |> LazyHTML.query("#look-more") |> LazyHTML.text() =~
             "1,980 more actors need a look"

    assert 20 |> overview.() |> LazyHTML.query("#look-more") |> Enum.empty?()
  end

  test "a folded line has the longest call of what it hides" do
    long = fn ms -> %{long: true, for_ms: ms} end
    rows = [row(1, :Job, nil, long.(6000)), row(2, :Job, nil, long.(61_000)), row(3, :Job, nil)]
    assert [%{count: 3, waiting: 0, long: 61_000}] = running(rows)
    assert [%{long: nil}] = running([row(3, :Job, nil, %{for_ms: 90_000})])
  end

  test "how long, in words, from five seconds on" do
    assert Enum.map([5400, 119_000, 120_000, 7_200_000], &Running.time/1) ==
             ["5 s", "119 s", "2 min", "2 h"]

    lasts = fn ms, at_least? -> Running.lasts(%{for_ms: ms, at_least: at_least?}, "for ") end
    assert lasts.(nil, false) == nil
    assert lasts.(4999, true) == nil
    assert lasts.(5000, false) == "for 5 s"
    assert lasts.(40_000, true) == "for at least 40 s"
  end

  test "sizes and counts in words" do
    assert Enum.map([12, 3000, 86 * 1024 * 1024], &Running.size/1) ==
             ["12 bytes", "2.9 KB", "86.0 MB"]

    assert Running.messages(1) == "1 message waiting"
    assert Running.messages(12_345) == "12,345 messages waiting"
  end
end
