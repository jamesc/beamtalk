# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.QuotedTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Quoted

  # `beamtalk-mcp` compares its own with the same file (`others_text.rs`).
  @hidden "../../crates/beamtalk-mcp/tests/fixtures/hidden_characters.json"

  test "the characters that don't show are those of `beamtalk-mcp`" do
    ranges = @hidden |> File.read!() |> Jason.decode!()
    hidden = MapSet.new(ranges, fn [first, last] -> first..last end)

    # Those around each end of a range, which is where a difference would be.
    for [first, last] <- ranges,
        code <- [first - 1, first, last, last + 1],
        code >= 0 and code not in 0xD800..0xDFFF do
      text = <<code::utf8>>
      shown = Quoted.visible(text) == text
      assert shown == not Enum.any?(hidden, &(code in &1)), "U+#{Integer.to_string(code, 16)}"
    end

    every = for code <- 0..0x10FFFF, code not in 0xD800..0xDFFF, into: "", do: <<code::utf8>>
    count = every |> Quoted.visible() |> String.split("⟨U+") |> length()
    assert count - 1 == ranges |> Enum.map(fn [first, last] -> last - first + 1 end) |> Enum.sum()
  end
end
