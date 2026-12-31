# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Turns do
  @moduledoc """
  What was changed for each question to an agent, read from the workspace's ChangeLog
  (ADR 0169 Decision 4, BT-7372), and what is said about it.

  The workspace records a change with a question only when that is certain. So there can be
  more changes of an agent than those of its questions, and the line says so.
  """

  @typedoc """
  A method or a class that was changed. `state` is what became of it: `:unsaved`, `:saved`,
  `:undone`, `:same`: it was edited back to what is on disk, so it isn't in Changes; or
  `:gone`: it was undone, or lost, before the project was last restarted.
  `unsaved` has the sequence numbers of its entries that are neither saved nor undone, and
  `undo` those of the entries that undo it. `since` says why that leaves it
  nevertheless: the person or an agent has edited it since, or a later try runs in its place.
  """
  @type target :: %{
          key: term(),
          class: String.t(),
          selector: String.t() | nil,
          name: String.t(),
          state: :unsaved | :saved | :undone | :same | :gone,
          unsaved: [non_neg_integer()],
          undo: [non_neg_integer()],
          since: nil | :person | :agent | :try
        }

  @typedoc """
  `unsure` is when each agent's change was made whose question isn't known, and `open` are the
  questions that an agent works on now. `there` has the numbers of their changes that are still
  there, saved or not. `defined` has the classes that code evaluated for a
  question defined: they are not among the changes, and undoing leaves them.
  """
  @type t :: %{
          of: %{String.t() => [target()]},
          unsure: [{integer(), String.t()}],
          open: [String.t()],
          there: MapSet.t(non_neg_integer()),
          defined: %{String.t() => [String.t()]}
        }

  @shown_classes 3

  @spec none() :: t()
  def none, do: %{of: %{}, unsure: [], open: [], there: MapSet.new(), defined: %{}}

  @doc "From the entries of the ChangeLog, oldest first. `undo` has what undoes each one."
  @spec read([map()], %{non_neg_integer() => [non_neg_integer()]}, [String.t()], %{
          String.t() => [String.t()]
        }) :: t()
  def read(entries, undo, open \\ [], defined \\ %{}) do
    all = entries

    of =
      entries
      |> Enum.filter(& &1[:turn])
      |> Enum.group_by(& &1.turn)
      |> Map.new(fn {turn, entries} -> {turn, targets(entries, undo, all)} end)

    unsure =
      for %{authorKind: "agent", loggedAt: at} = entry <- entries,
          entry[:turn] == nil,
          state(entry) in [:unsaved, :saved],
          do: {at, name(entry)}

    there =
      for entry <- entries,
          entry[:turn],
          state(entry) in [:unsaved, :saved],
          into: MapSet.new() do
        entry.seq
      end

    %{of: of, unsure: unsure, open: open, there: there, defined: defined}
  end

  # In the order in which they were first changed.
  defp targets(entries, undo, all) do
    by_key = Enum.group_by(entries, &key/1)
    set = Enum.filter(entries, &Map.has_key?(undo, &1.seq))
    with_it = set |> Enum.flat_map(&undo[&1.seq]) |> MapSet.new()
    others = Enum.filter(all, &(state(&1) in [:unsaved, :saved] and &1.seq not in with_it))
    # The latest edit of each, whoever made it, says whether it is as on disk.
    same = for %{active: true, clean: true} = e <- all, e[:shadowed] != true, do: key(e)

    for key <- entries |> Enum.map(&key/1) |> Enum.uniq() do
      [entry | _] = entries = by_key[key]
      states = Enum.map(entries, &state/1)
      state = Enum.find([:unsaved, :saved, :gone, :undone], &(&1 in states))

      %{
        key: key,
        class: to_string(entry.className),
        selector: selector(entry),
        name: name(entry),
        state: if(state == :unsaved and key in same, do: :same, else: state),
        unsaved: for(entry <- entries, state(entry) == :unsaved, do: entry.seq),
        undo: Enum.flat_map(entries, &Map.get(undo, &1.seq, [])),
        since: entries |> Enum.find(&(&1 in set)) |> since(set, others)
      }
    end
  end

  # Why the workspace would leave what `first` began to change, by its rules
  # (`beamtalk_workspace_revert_set`): somebody edited the same method since, or anything of
  # the class once the question had created, replaced, renamed or removed it. It is asked
  # nevertheless, and has the last word.
  defp since(nil, _set, _others), do: nil

  defp since(first, set, others) do
    whole =
      Enum.find(set, fn entry ->
        whole?(entry) and touches?(entry, first) and
          (not rename?(entry) or entry.seq >= first.seq)
      end)

    of_class = whole && Enum.filter(others, &(&1.seq > whole.seq and touches?(&1, whole)))

    same =
      Enum.filter(others, fn entry ->
        entry.seq > first.seq and
          (key(entry) == key(first) or (whole?(entry) and touches?(entry, first)))
      end)

    cond do
      of_class not in [nil, []] -> who(of_class)
      same == [] -> nil
      Enum.all?(same, &(to_string(&1[:intent]) == "ephemeral")) -> :try
      true -> who(same)
    end
  end

  defp who(entries),
    do: if(Enum.max_by(entries, & &1.seq)[:authorKind] == "agent", do: :agent, else: :person)

  defp rename?(entry), do: to_string(entry[:kind]) in ["rename-class", "rename-method"]

  # A definition of a class without a file replaces all of it.
  defp whole?(entry) do
    case to_string(entry[:kind]) do
      kind when kind in ["new-class", "remove-class", "rename-class", "rename-method"] -> true
      "class-def" -> entry[:sourceFile] == nil
      _ -> false
    end
  end

  # A rename also rewrites other classes, which it names by their files.
  defp touches?(entry, other) do
    entry.className == other.className or entry[:oldClass] == other.className or
      (rename?(entry) and other[:sourceFile] != nil and
         other.sourceFile in List.wrap(entry[:files]))
  end

  defp state(%{flushed: true}), do: :saved
  defp state(%{active: true}), do: :unsaved
  defp state(entry), do: if(entry[:priorEpoch] || entry[:orphan], do: :gone, else: :undone)

  @doc "What an entry changes: a side of a class and its method, or the class in one way."
  @spec key(map()) :: term()
  def key(entry), do: {entry[:className], entry[:side], selector(entry) || entry[:kind]}

  @doc "The questions for which each method or class has unsaved changes, by its `key/1`."
  @spec of_methods([map()]) :: %{term() => [String.t()]}
  def of_methods(entries) do
    entries
    |> Enum.filter(&(&1[:active] == true and &1[:turn] != nil))
    |> Enum.group_by(&key/1, & &1.turn)
    |> Map.new(fn {key, turns} -> {key, Enum.uniq(turns)} end)
  end

  defp selector(entry), do: if(entry[:selector], do: to_string(entry.selector))

  defp name(entry) do
    side = if entry[:side] in ["class", :class] and entry[:selector], do: " class"
    method = if entry[:selector], do: " » #{entry.selector}"
    "#{entry.className}#{side}#{method}"
  end

  # ── Undoing ─────────────────────────────────────────────────────────────────

  @doc "The sequence numbers that undo what is not saved of a question."
  @spec undoing(t(), String.t()) ::
          {:ok, [non_neg_integer()]} | {:error, :working}
  def undoing(turns, turn) do
    if turn in turns.open,
      do: {:error, :working},
      else: {:ok, turns.of |> Map.get(turn, []) |> Enum.flat_map(& &1.undo) |> Enum.uniq()}
  end

  @doc """
  What was undone of a question, from the ChangeLog before it and after it. What the workspace
  answers names no side of a class, so it can't say this for certain. What was saved in the
  meantime wasn't undone.
  """
  @spec gone(t(), t(), String.t()) :: [target()]
  def gone(before, later, turn) do
    for target <- Map.get(before.of, turn, []),
        target.unsaved != [],
        not Enum.any?(target.unsaved, &(&1 in later.there)),
        do: target
  end

  @doc """
  The same from what the workspace answered, when the ChangeLog can't be read after it. A
  method with the name of one that was left counts as left, too, on whichever side.
  """
  @spec not_left(t(), [map()], String.t()) :: [target()]
  def not_left(before, left, turn) do
    left = Enum.map(left, &{&1.class, &1.selector})

    for target <- Map.get(before.of, turn, []),
        target.unsaved != [],
        {target.class, target.selector} not in left,
        do: target
  end

  @doc """
  The others, as `saved/2` has them, when the workspace's answer didn't come: it may have left
  them, or not be done with them yet.
  """
  @spec not_gone(t(), [target()], String.t()) :: [map()]
  def not_gone(before, undone, turn) do
    for target <- Map.get(before.of, turn, []), target.unsaved != [], target not in undone do
      %{
        class: target.class,
        selector: target.selector,
        reason: "it is not certain whether it was undone"
      }
    end
  end

  @doc """
  What stays because it is saved already, with the reason, as
  `BtAttach.Workspace.revert_entries/1` has it.
  """
  @spec saved(t(), String.t()) :: [map()]
  def saved(turns, turn) do
    for %{state: :saved} = target <- Map.get(turns.of, turn, []) do
      reason = "it is saved already; Git can bring back the file"
      %{class: target.class, selector: target.selector, reason: reason}
    end
  end

  @doc """
  The classes that stay because no change was recorded for them, in the same form.
  """
  @spec only_defined(t(), String.t()) :: [map()]
  def only_defined(turns, turn) do
    for class <- defined(turns, turn),
        do: %{
          class: class,
          selector: nil,
          reason: "evaluated code defined it, so it is not in Changes"
        }
  end

  @doc "The classes that code evaluated for a question defined."
  @spec defined(t(), String.t()) :: [String.t()]
  def defined(turns, turn), do: turns.defined |> Map.get(turn, []) |> Enum.sort()

  @doc "Whether undoing takes something of these back."
  @spec undoes?([target()]) :: boolean()
  def undoes?(targets), do: Enum.any?(targets, &(&1.state == :unsaved and &1.since == nil))

  # ── What is said ────────────────────────────────────────────────────────────

  @doc "What was changed for a question, in a few words; nil if nothing was."
  @spec said([target()]) :: String.t() | nil
  def said([]), do: nil

  def said(targets) do
    text = "#{count(length(targets))} in #{classes(targets)}"

    states = Enum.frequencies_by(targets, & &1.state)
    # `same/1` names those that are as on disk.
    parts = for state <- [:saved, :undone, :gone], n = states[state], do: "#{n} #{word(state)}"

    cond do
      map_size(states) == 1 and not is_map_key(states, :unsaved) ->
        text <> ", " <> word(hd(targets).state)

      parts == [] ->
        text

      true ->
        "#{text} (#{Enum.join(parts, ", ")})"
    end
  end

  @doc """
  Which of them are as on disk again, and so not in Changes; nil if none is, or if `said/1`
  says it of all.
  """
  @spec same([target()]) :: String.t() | nil
  def same(targets) do
    case Enum.split_with(targets, &(&1.state == :same)) do
      {[], _others} ->
        nil

      {_all, []} ->
        nil

      {[one], _others} ->
        "`#{one.selector || one.class}` is as on disk again"

      {some, _others} ->
        "#{names(Enum.map(some, &"`#{&1.selector || &1.class}`"))} are as on disk again"
    end
  end

  defp word(:saved), do: "saved"
  defp word(:same), do: "as on disk again"
  defp word(:undone), do: "undone"
  defp word(:gone), do: "gone: undone, or lost when the project was restarted"

  @doc "Which of the unsaved ones undoing leaves, and why; nil if it leaves none."
  @spec stays([target()]) :: String.t() | nil
  def stays(targets) do
    left = Enum.filter(targets, &(&1.state == :unsaved and &1.since != nil))
    one? = length(targets) == 1

    said =
      for who <- [:person, :agent, :try], n = Enum.count(left, &(&1.since == who)), n > 0 do
        what = if one?, do: "it", else: "#{n} of them"

        case who do
          :person -> "you have edited #{what} since"
          :agent -> "an agent has edited #{what} since"
          :try -> "a later try runs in place of #{what}"
        end
      end

    if said != [],
      do: Enum.join(said, " and ") <> if(length(left) == 1, do: ", it stays", else: ", they stay")
  end

  @doc "That evaluated code defined classes, which undoing leaves; nil if it defined none."
  @spec defines([String.t()], [target()]) :: String.t() | nil
  def defines([], _targets), do: nil

  def defines(classes, targets) do
    names = names(classes)

    if targets == [],
      do: "defined #{names}, not in Changes",
      else: "also defined #{names}, which Undo leaves"
  end

  defp count(1), do: "1 change"
  defp count(n), do: "#{n} changes"

  defp classes(targets), do: targets |> Enum.map(& &1.class) |> Enum.uniq() |> names()

  defp names(classes) do
    case Enum.split(classes, @shown_classes) do
      {[name], []} -> name
      {names, []} -> Enum.join(Enum.drop(names, -1), ", ") <> " and " <> List.last(names)
      {names, more} -> Enum.join(names, ", ") <> " and #{length(more)} more"
    end
  end

  @doc """
  How many methods and classes an agent changed between these two times without it being
  known for which question.
  """
  @spec unsure(t(), integer() | nil, integer() | nil) :: non_neg_integer()
  def unsure(_turns, nil, _ended), do: 0

  # In Elixir's order `nil` is above every number, so without an end there is no limit.
  def unsure(turns, began, ended) do
    names = for {at, name} <- turns.unsure, at >= began and at <= ended, do: name
    names |> Enum.uniq() |> length()
  end

  @doc "That there are more, for the line."
  @spec more(non_neg_integer()) :: String.t()
  def more(1), do: "1 more change by an agent then; not certain that it is from this question."

  def more(n),
    do: "#{n} more changes by an agent then; not certain that they are from this question."

  @doc "What undoing does not do."
  def keeps, do: "This brings back the code, not what objects did in the meantime."

  @doc """
  What the conversation shows after an undo, and what the agent is told: nil if nothing
  was undone. `text` makes a line of what was left, with what the person is called in it.
  """
  @spec undone(String.t() | nil, [target()], [map()], (map(), String.t() -> String.t())) ::
          {String.t(), String.t() | nil}
  def undone(question, undone, left, text) do
    stays = fn you ->
      if left == [], do: [], else: ["Left as it is:" | Enum.map(left, &text.(&1, you))]
    end

    if undone == [] do
      {Enum.join(["Nothing was undone." | stays.("you have")], "\n"), nil}
    else
      first = "Undone: #{count(length(undone))} in #{classes(undone)}. #{keeps()}"
      names = Enum.map_join(undone, ", ", & &1.name)
      asked = if question, do: " for “#{question}”"

      told = [
        "Undone: the person took back what you changed#{asked}: #{names}."
        | stays.("the person has")
      ]

      {Enum.join([first | stays.("you have")], "\n"), Enum.join(told, "\n")}
    end
  end

  @doc "The same after the undo itself was undone, with the methods that were put back."
  @spec put_back(String.t() | nil, [%{name: String.t()}]) :: {String.t(), String.t()}
  def put_back(question, back) do
    names = Enum.map_join(back, ", ", & &1.name)
    asked = if question, do: " for “#{question}”"

    {"Put back: #{names}.",
     "Put back: the person took back the undo of what you changed#{asked}: #{names}."}
  end
end
