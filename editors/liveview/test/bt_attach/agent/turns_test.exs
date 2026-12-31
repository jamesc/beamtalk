# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.TurnsTest do
  @moduledoc "What was changed for each question to an agent (BT-7372)."
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Turns

  defp entry(seq, selector, over \\ []) do
    Map.merge(
      %{
        seq: seq,
        className: "Counter",
        side: "instance",
        selector: selector,
        kind: "instance",
        authorKind: "agent",
        turn: "q1",
        loggedAt: seq * 10,
        active: true
      },
      Map.new(over)
    )
  end

  defp read(entries, open \\ [], defined \\ %{}) do
    undo = for %{active: true, seq: seq} <- entries, into: %{}, do: {seq, [seq]}
    Turns.read(entries, undo, open, defined)
  end

  defp mine(seq, selector, over \\ []),
    do: entry(seq, selector, [turn: nil, authorKind: "human"] ++ over)

  defp since(entries), do: Map.new(read(entries).of["q1"], &{&1.name, &1.since})

  defp said(entries), do: Turns.said(read(entries).of["q1"])

  test "a method counts once, and a class with each of its sides" do
    entries = [
      entry(1, nil, className: "Stack", kind: "new-class", side: nil),
      entry(2, "a"),
      entry(3, "a"),
      entry(4, "a", side: "class")
    ]

    assert said(entries) == "3 changes in Stack and Counter"
    turns = read(entries)
    assert Turns.undoing(turns, "q1") == {:ok, [1, 2, 3, 4]}
    assert Enum.map(turns.of["q1"], & &1.name) == ["Stack", "Counter » a", "Counter class » a"]
  end

  test "it says what became of them" do
    saved = [active: false, flushed: true]
    undone = [active: false]
    assert said([entry(1, "a")]) == "1 change in Counter"
    assert said([entry(1, "a", saved)]) == "1 change in Counter, saved"
    assert said([entry(1, "a", undone), entry(2, "b", undone)]) == "2 changes in Counter, undone"

    assert said([entry(1, "a"), entry(2, "b", saved), entry(3, "c", undone)]) ==
             "3 changes in Counter (1 saved, 1 undone)"

    assert said([entry(1, "a", active: false, priorEpoch: true)]) =~ "lost when the project"
    assert Turns.said([]) == nil

    many =
      for {class, seq} <- Enum.with_index(~w(A B C D E)), do: entry(seq, "a", className: class)

    assert said(many) == "5 changes in A, B, C and 2 more"
  end

  # BT-7507: "2 changes" led to a page with one.
  test "a method that was edited back to what is on disk is named" do
    same = [active: true, clean: true]
    entries = [entry(1, "a"), entry(2, "b"), entry(3, "b", same)]
    targets = read(entries).of["q1"]
    assert Turns.said(targets) == "2 changes in Counter"
    assert Turns.same(targets) == "`b` is as on disk again"

    # It is one, whoever edited it back.
    assert read([entry(1, "a"), entry(2, "b"), mine(3, "b", same)]).of["q1"] |> Turns.same() ==
             "`b` is as on disk again"

    three = [entry(1, "a"), entry(2, "b", same), entry(3, "c", same)]
    assert Turns.same(read(three).of["q1"]) == "`b` and `c` are as on disk again"

    all = read([entry(1, "a"), entry(2, "a", same)]).of["q1"]
    assert Turns.said(all) == "1 change in Counter, as on disk again"
    assert Turns.same(all) == nil
    assert Turns.same(read([entry(1, "a")]).of["q1"]) == nil
  end

  test "each question has its own, and who has none is counted in its time only" do
    entries = [
      entry(1, "a"),
      entry(2, "b", turn: "q2"),
      entry(3, "c", turn: nil),
      entry(4, "c", turn: nil),
      # A person's, and one that is gone.
      entry(5, "d", turn: nil, authorKind: "human"),
      entry(6, "e", turn: nil, active: false)
    ]

    turns = read(entries)
    assert Turns.undoing(turns, "q1") == {:ok, [1]}
    assert Turns.undoing(turns, "q2") == {:ok, [2]}
    assert Turns.undoing(turns, "other") == {:ok, []}
    assert Turns.unsure(turns, 10, 50) == 1
    assert Turns.unsure(turns, 10, nil) == 1
    assert Turns.unsure(turns, 45, 60) == 0
    assert Turns.unsure(turns, nil, 60) == 0
  end

  test "nothing is undone while an agent works on it" do
    assert Turns.undoing(read([entry(1, "a")], ["q1"]), "q1") == {:error, :working}
  end

  test "what was undone is read from the list, which has the sides" do
    before =
      read([
        entry(1, "a"),
        entry(2, "a", side: "class"),
        entry(3, "b", active: false, flushed: true)
      ])

    later = read([entry(1, "a", active: false), entry(2, "a", side: "class")])
    assert ["Counter » a"] = before |> Turns.gone(later, "q1") |> Enum.map(& &1.name)
    assert [%{selector: "b", reason: "it is saved already" <> _}] = Turns.saved(before, "q1")
  end

  test "what was saved in the meantime wasn't undone, also beside what was" do
    before = read([entry(1, "a"), entry(2, "b"), entry(3, "b"), entry(4, "c")])
    saved = [active: false, flushed: true]

    later =
      read([
        entry(1, "a", saved),
        entry(2, "b", active: false),
        entry(3, "b", saved),
        entry(4, "c", active: false)
      ])

    assert ["Counter » c"] = before |> Turns.gone(later, "q1") |> Enum.map(& &1.name)

    # An older entry that was saved already doesn't hide that a later one was undone.
    before = read([entry(1, "a", saved), entry(2, "a")])
    later = read([entry(1, "a", saved), entry(2, "a", active: false)])
    assert ["Counter » a"] = before |> Turns.gone(later, "q1") |> Enum.map(& &1.name)
  end

  test "what was edited since is known before the click" do
    entries = [entry(1, "a"), entry(2, "b"), entry(3, "c"), entry(4, "d")]

    later = [
      mine(5, "a"),
      # Another question to the agent, a try, and what is no longer there.
      entry(6, "b", turn: "q2"),
      mine(7, "c", intent: "ephemeral"),
      mine(8, "d", active: false),
      mine(9, "d", side: "class")
    ]

    assert since(entries ++ later) == %{
             "Counter » a" => :person,
             "Counter » b" => :agent,
             "Counter » c" => :try,
             "Counter » d" => nil
           }

    targets = read(entries ++ later).of["q1"]
    assert Turns.undoes?(targets)

    assert Turns.stays(targets) ==
             "you have edited 1 of them since and an agent has edited 1 of them since " <>
               "and a later try runs in place of 1 of them, they stay"

    # It was there before the question, or is saved by now.
    assert since([mine(1, "a"), entry(2, "a")]) == %{"Counter » a" => nil}
    assert since([entry(1, "a"), mine(2, "a", active: false, flushed: true)])["Counter » a"]

    alone = read([entry(1, "a"), mine(2, "a")]).of["q1"]
    refute Turns.undoes?(alone)
    assert Turns.stays(alone) == "you have edited it since, it stays"
    assert Turns.stays(read([entry(1, "a")]).of["q1"]) == nil
  end

  test "a class that was made, replaced, removed or renamed goes back as a whole" do
    for whole <- [
          [kind: "new-class", sourceFile: "src/counter.bt"],
          [kind: "class-def"],
          [kind: "rename-class", oldClass: "Old"]
        ] do
      entries = [entry(1, nil, whole), entry(2, "a"), entry(3, "a", className: "Other")]
      after_it = since(entries ++ [mine(4, "z")])
      assert after_it["Counter"] == :person, inspect(whole)
      assert after_it["Other » a"] == nil
    end

    # The header and fields of a class with a file are one part of it.
    header = entry(1, nil, kind: "class-def", sourceFile: "src/counter.bt")
    assert since([header, mine(2, "z")]) == %{"Counter" => nil}

    # A rename elsewhere rewrote this class.
    renamed = mine(2, "b", className: "Other", kind: "rename-method", files: ["src/counter.bt"])
    assert since([entry(1, "a", sourceFile: "src/counter.bt"), renamed])["Counter » a"] == :person
  end

  test "a class that evaluated code defined is said, for its question only" do
    turns = read([entry(1, "a"), entry(2, "a", turn: "q2")], [], %{"q1" => ["Stack", "Foo"]})
    assert Turns.defined(turns, "q2") == []
    classes = Turns.defined(turns, "q1")

    assert Turns.defines(classes, turns.of["q1"]) ==
             "also defined Foo and Stack, which Undo leaves"

    assert Turns.defines(classes, []) == "defined Foo and Stack, not in Changes"
    assert Turns.defines([], turns.of["q2"]) == nil
    assert [%{class: "Foo"}, %{class: "Stack"}] = Turns.only_defined(turns, "q1")
  end

  test "the agent is told what it lost, and what stays" do
    targets = read([entry(1, "a"), entry(2, "b")]).of["q1"]
    line = fn left, you -> "#{left.name}: #{you} it" end
    {text, told} = Turns.undone("Why?", targets, [%{name: "Counter » c"}], line)
    assert text =~ "Undone: 2 changes in Counter. This brings back the code, not what objects did"
    assert text =~ "Left as it is:\nCounter » c: you have it"
    assert told =~ "changed for “Why?”: Counter » a, Counter » b."
    assert told =~ "Left as it is:\nCounter » c: the person has it"

    assert {"Nothing was undone.\nLeft as it is:\nx: you have it", nil} =
             Turns.undone("Why?", [], [%{name: "x"}], line)
  end
end
