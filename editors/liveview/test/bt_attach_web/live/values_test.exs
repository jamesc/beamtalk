# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.ValuesTest do
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Values

  test "a value without parts is said in a word" do
    for {term, word} <- [
          {42, "number"},
          {3.14, "number"},
          {"hi", "string"},
          {true, "boolean"},
          {[1, 2], "collection"},
          {%{"a" => 1}, "map"},
          {:done, "value"}
        ],
        do: assert(Values.scalar_kind(term) == word)
  end

  test "reductions have a comma between thousands, and are nil when there are none" do
    for {count, text} <- [
          {0, "0"},
          {999, "999"},
          {1_234_567, "1,234,567"},
          {-1_234_567, "-1,234,567"}
        ],
        do: assert(Values.stat_reductions(%{"reductions" => count}) == text)

    for stats <- [%{}, %{"reductions" => "many"}, nil],
        do: assert(Values.stat_reductions(stats) == nil)
  end
end
