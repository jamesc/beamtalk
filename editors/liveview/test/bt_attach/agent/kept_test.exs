# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.KeptTest do
  use ExUnit.Case, async: true

  import Bitwise
  import ExUnit.CaptureLog

  alias BtAttach.Agent.Kept

  @moduletag :tmp_dir

  setup %{tmp_dir: dir}, do: {:ok, dir: Path.join(dir, "kept")}

  defp head(change \\ %{}),
    do:
      Map.merge(
        %{
          id: Kept.new_id(),
          at: 5,
          title: "Why?",
          session: "s1",
          used: [],
          version: "v1",
          guide: nil,
          guide_gone: false
        },
        change
      )

  @step %{kind: :step, tool: "test", label: "test", what: "A", use: "u", result: "héllo\n"}

  test "what is kept comes back, for its owner only", %{dir: dir} do
    head = head()

    entries = [
      %{kind: :question, text: "Why?\n\nReally", pictures: 2},
      Map.put(@step, :state, :ok),
      Map.put(@step, :state, :refused),
      Map.merge(@step, %{state: :ok, sent: "id: 1\ntext: all of it"}),
      Map.merge(@step, %{state: :ok, code: "1 + 2"}),
      %{kind: :text, text: "So."},
      %{kind: :note, text: "n"},
      %{kind: :error, text: "e"}
    ]

    assert :ok = Kept.store(dir, head, entries)
    assert Kept.load(dir, head.id) == {:ok, head, entries}
    assert Kept.list(dir) == [head]
    assert Kept.look(dir, head.id) == {:ok, head}
    assert (File.stat!(dir).mode &&& 0o777) == 0o700
    assert (File.stat!(Path.join(dir, head.id <> ".json")).mode &&& 0o777) == 0o600
  end

  test "a question has an end, at the latest where the next one begins", %{dir: dir} do
    head = head()
    asked = &%{kind: :question, text: &1, pictures: 0, turn: &2, began: &3}
    changed = &%{kind: :changed, turn: &1, began: &2, ended: &3}

    kept = [
      %{kind: :note, text: "n"},
      # An older IDE gave it no id.
      %{kind: :question, text: "Zero", pictures: 0},
      asked.("One", "t1", 10),
      %{kind: :text, text: "So."},
      asked.("Two", "t2", 20),
      changed.("t2", 20, 25),
      %{kind: :note, text: "Undone.", tell: "Undone."},
      asked.("Three", "t3", 30)
    ]

    Kept.store(dir, head, kept)
    {:ok, _, entries} = Kept.load(dir, head.id)

    assert entries ==
             Enum.take(kept, 4) ++
               [changed.("t1", 10, 20)] ++ Enum.drop(kept, 4) ++ [changed.("t3", 30, nil)]

    assert Kept.questions(dir, ["t3", "none"]) == %{"t3" => %{id: head.id, text: "Three"}}
    assert Kept.questions(dir, []) == %{}
    assert Kept.questions(nil, ["t3"]) == %{}
  end

  test "a question that came in the middle of a turn is part of it", %{dir: dir} do
    head = head()
    began = %{kind: :question, text: "One", pictures: 0, turn: "t1", began: 10}
    kept = [began, %{kind: :question, text: "And", pictures: 0}, %{kind: :text, text: "So."}]
    ended = &%{kind: :changed, turn: "t1", began: 10, ended: &1}

    # The end stands below all of it, whether another turn follows or not.
    Kept.store(dir, head, kept)
    assert {:ok, _, entries} = Kept.load(dir, head.id)
    assert entries == kept ++ [ended.(nil)]

    next = %{kind: :question, text: "Two", pictures: 0, turn: "t2", began: 20}
    Kept.store(dir, head, kept ++ [next])
    assert {:ok, _, entries} = Kept.load(dir, head.id)
    assert Enum.take(entries, 5) == kept ++ [ended.(20), next]
    assert Kept.questions(dir, ["t1"]) == %{"t1" => %{id: head.id, text: "One"}}
  end

  test "notes that were left are taken once, and go with their conversation", %{dir: dir} do
    head = head()
    Kept.store(dir, head, [])
    note = &%{kind: :note, text: &1, tell: "t"}
    :ok = Kept.leave_note(dir, head.id, note.("one"))
    :ok = Kept.leave_note(dir, head.id, note.("two\nlines"))
    assert (File.stat!(Path.join(dir, head.id <> ".notes")).mode &&& 0o777) == 0o600
    assert Kept.take_notes(dir, head.id) == [note.("one"), note.("two\nlines")]
    assert Kept.take_notes(dir, head.id) == []
    assert Kept.take_notes(nil, head.id) == []

    :ok = Kept.leave_note(dir, head.id, note.("three"))
    :ok = Kept.delete(dir, head.id)
    assert File.ls!(dir) == []
  end

  test "a step that ran does not run any more", %{dir: dir} do
    head = head()
    Kept.store(dir, head, [Map.put(@step, :state, :running)])
    assert {:ok, _, [%{state: :stopped}]} = Kept.load(dir, head.id)
  end

  test "the latest is first, and the oldest goes when there are too many", %{dir: dir} do
    for at <- 1..52, do: Kept.store(dir, head(%{at: at}), [])
    assert Enum.map(Kept.list(dir), & &1.at) == Enum.to_list(52..3//-1)
  end

  test "none stays that lacks a server used since, when it can't be written", %{dir: dir} do
    head = head(%{})
    bad = [%{kind: :text, text: <<255>>}]
    Kept.store(dir, head, [])

    log =
      ExUnit.CaptureLog.capture_log(fn ->
        Kept.store(dir, head, bad)
        assert {:ok, _, []} = Kept.load(dir, head.id)
        Kept.store(dir, %{head | used: ["linear"]}, bad)
        assert Kept.load(dir, head.id) == :error
      end)

    assert log =~ "can't be kept"
  end

  test "servers that were used stay with it; not knowing them is no none", %{dir: dir} do
    head = head(%{used: ["linear"]})
    Kept.store(dir, head, [])
    assert {:ok, %{used: ["linear"]}, []} = Kept.load(dir, head.id)

    for used <- [nil, "linear", [1]] do
      Kept.store(dir, %{head | used: used}, [])
      assert {:ok, %{used: :unknown}, []} = Kept.load(dir, head.id)
    end

    file = Path.join(dir, head.id <> ".json")
    File.write!(file, Jason.encode!(Map.delete(head, :used)) <> "\n[]")
    assert {:ok, %{used: :unknown}, []} = Kept.load(dir, head.id)
  end

  test "a file that makes no sense is left out, and an id is no path", %{dir: dir} do
    head = head()
    Kept.store(dir, head, [%{kind: :text, text: "x"}])
    file = Path.join(dir, head.id <> ".json")
    text = File.read!(file)

    # Copied under another name it would be in the list twice.
    File.write!(Path.join(dir, Kept.new_id() <> ".json"), text)

    for bad <- ["", "{}\n[]", "x\ny"],
        do: File.write!(Path.join(dir, Kept.new_id() <> ".json"), bad)

    assert Kept.list(dir) == [head]

    assert Kept.load(dir, "../kept/" <> head.id) == :error
    assert Kept.delete(dir, "../kept/" <> head.id) == :ok
    assert File.exists?(file)

    [first, _] = String.split(text, "\n", parts: 2)

    File.write!(
      file,
      first <> ~s(\n[{"kind":"text"},{"kind":"exit"},7,{"kind":"text","text":"y"}])
    )

    assert {:ok, _, [%{kind: :text, text: "y"}]} = Kept.load(dir, head.id)
    File.write!(file, first <> "\nnot json")
    assert Kept.load(dir, head.id) == :error

    assert Kept.delete(dir, head.id) == :ok
    refute File.exists?(file)
  end

  test "without a place for them nothing is kept, and a failure says no word of it", %{dir: dir} do
    assert Kept.store(nil, head(), []) == :ok
    assert Kept.list(nil) == []
    assert Kept.load(nil, Kept.new_id()) == :error
    assert Kept.delete(nil, Kept.new_id()) == :ok

    File.write!(dir, "a file")
    assert capture_log(fn -> Kept.store(dir, head(%{title: "secret"}), []) end) =~ "can't be kept"

    log =
      capture_log(fn -> Kept.store(dir, head(), [%{kind: :text, text: "secret" <> <<255>>}]) end)

    assert log =~ "not_text"
    refute log =~ "secret"
  end

  test "the first words are one short line" do
    assert Kept.title("  Why\n does   it?") == "Why does it?"
    # What goes along with a question is not its first words, unless there are no others.
    assert Kept.title("> 1 + 2\n> → 3\n\nWhy 3?") == "Why 3?"
    assert Kept.title("> 1 + 2\n\n") == "> 1 + 2"
    assert String.length(Kept.title(String.duplicate("long ", 1_000))) <= 120
    # One letter with any number of accents.
    assert byte_size(Kept.title("e" <> String.duplicate("\u0301", 20_000))) <= 480
  end

  test "a session keeps the servers that were used in it, and what can't be read is one", %{
    dir: dir
  } do
    assert Kept.used_in(dir, "s1") == []
    assert Kept.mark(dir, "s1", ["linear"]) == :ok
    assert Kept.mark(dir, "s1", ["linear", "a\nb"]) == :ok
    assert Kept.used_in(dir, "s1") == ["linear", "a\nb"]
    assert Kept.used_in(dir, "s2") == []
    assert Kept.list(dir) == []

    [file] = Path.wildcard(Path.join(dir, "*.used"))
    assert (File.stat!(file).mode &&& 0o777) == 0o600
    File.write!(file, "\"lin")
    assert Kept.used_in(dir, "s1") == ["a server"]
    File.rm!(file)
    File.mkdir!(file)
    assert Kept.used_in(dir, "s1") == ["a server"]
    assert capture_log(fn -> Kept.mark(dir, "s1", ["linear"]) end) =~ "can't be kept"

    assert Kept.mark(nil, "s1", ["linear"]) == :ok
    assert Kept.used_in(nil, "s1") == []
  end
end
