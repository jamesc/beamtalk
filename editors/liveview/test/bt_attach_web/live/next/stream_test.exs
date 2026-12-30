# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.StreamTest do
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Next.Stream

  @names ~w(Bank Account alice bank)

  defp said(at, kind, more \\ %{}), do: Map.merge(%{id: -at, at: at, kind: kind}, more)

  describe "blocks/2" do
    test "puts both lists in the order in which it happened" do
      runs = [%{id: 1, code: "a"}, %{id: 4, code: "b"}]
      said = [said(2, :question), said(3, :text), said(5, :question)]

      assert [
               run: %{code: "a"},
               said: %{at: 2},
               said: %{at: 3},
               run: %{code: "b"},
               said: %{at: 5}
             ] =
               Stream.blocks(runs, said)
    end

    test "takes steps together until something else comes between them" do
      said = [said(1, :step), said(2, :step), said(4, :step), said(5, :text), said(6, :step)]

      assert [steps: [%{at: 1}, %{at: 2}], run: _, steps: [%{at: 4}], said: _, steps: [%{at: 6}]] =
               Stream.blocks([%{id: 3, code: "mine"}], said)
    end

    test "a conversation begins below what was run before it, and says so only then" do
      assert [run: %{id: 1}, began: 3, run: %{id: 4}] =
               Stream.blocks([%{id: 1, code: "a"}, %{id: 4, code: "b"}], [], 3)

      assert [run: %{id: 4}] = Stream.blocks([%{id: 4, code: "b"}], [], 3)
      assert [run: %{id: 1}] = Stream.blocks([%{id: 1, code: "a"}], [], nil)
    end

    test "two runs of the same code stay two" do
      assert [run: %{id: 1}, run: %{id: 2}] =
               Stream.blocks([%{id: 1, code: "a"}, %{id: 2, code: "a"}], [])
    end
  end

  test "a block of steps says that one failed, and first of all that one runs" do
    state = fn states -> Stream.state(Enum.map(states, &%{state: &1})) end
    assert state.([:ok, :ok]) == :ok
    assert state.([:ok, :failed, :refused, :ok]) == :failed
    assert state.([:ok, :refused, :stopped]) == :refused
    assert state.([:failed, :running]) == :running
  end

  describe "the guesses" do
    @prose [
      "why does withdraw: allow a negative amount?",
      "show me the accounts",
      "withdraw: should refuse 0, too.",
      "Account is broken",
      "Bank spawn does nothing",
      "zeige mir alle Konten",
      "explain withdraw?",
      "what is \"x := 1\" for"
    ]

    @code [
      "b := Bank spawn",
      "a := 1. a + 1",
      "Bank spawn",
      "bank allAccounts size",
      "alice withdraw: 50",
      "3 + 4",
      "(1 to: 3) collect: [:i | i * 2]",
      "#(1, 2) size",
      "\"what is this\" size",
      "Bank spawn // why is this slow?"
    ]

    for text <- @prose do
      test "prose: #{text}" do
        assert Stream.prose?(unquote(text))
        refute Stream.code?(unquote(text), @names)
      end
    end

    for text <- @code do
      test "code: #{text}" do
        assert Stream.code?(unquote(text), @names)
        refute Stream.prose?(unquote(text))
      end
    end

    # A misspelt name is no question, and a word that could be either gets no link.
    test "neither" do
      for text <- ["bnak allAccounts size", "a + 1", "withdraw", "Bank", "", "  "] do
        refute Stream.prose?(text), text
        refute Stream.code?(text, @names), text
      end
    end
  end
end
