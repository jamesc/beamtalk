# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.NearTest do
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Next.Near

  defp offers(code, wrong, near) do
    details = %{near: %{name: wrong, near: near}}
    reason = {:beamtalk_error, :does_not_understand, :Account, :s, "no", :undefined, details}

    for %{name: name, code: right} <- Near.offers(code, {:error, reason, "", []}),
        do: {name, right}
  end

  test "each name comes with the code it corrects" do
    assert offers("Acount new", "Acount", ["Account", "Count"]) ==
             [{"Account", "Account new"}, {"Count", "Count new"}]
  end

  test "a keyword message is corrected in its parts" do
    assert offers("d at: 1 putt: 2", "at:putt:", ["at:put:"]) == [{"at:put:", "d at: 1 put: 2"}]
    assert offers("b deposit 3", "deposit", ["deposit:"]) == [{"deposit:", "b deposit: 3"}]
    assert offers("b balance: 3", "balance:", ["balance"]) == [{"balance", "b balance 3"}]
  end

  test "only the whole name is replaced" do
    assert offers("cnt := b cnt. cntr", "cnt", ["count"]) ==
             [{"count", "cnt := b count. cntr"}]

    # The variable that is assigned keeps its name: the next statement uses it.
    assert offers("cnt:= b cnt\ncnt + 1", "cnt", ["count"]) == [
             {"count", "cnt:= b count\ncnt + 1"}
           ]

    # A variable, also one of an earlier statement, that has the name of the message.
    assert offers("b count + count", "count", ["counts"]) == [{"counts", "b counts + count"}]
    assert offers("b foo;cnt; bar", "cnt", ["count"]) == [{"count", "b foo;count; bar"}]
    # Another receiver may have the name, and a string is no message.
    assert offers("a cnt + b cnt", "cnt", ["count"]) == []

    assert offers("é say: \"é putt: 2, a cnt\" putt: 3", "say:putt:", ["say:put:"]) ==
             [{"say:put:", "é say: \"é putt: 2, a cnt\" put: 3"}]

    # `\\"` does not end a string.
    assert offers(~S|b say: "x \" Acount \" y" to: Acount|, "Acount", ["Account"]) ==
             [{"Account", ~S|b say: "x \" Acount \" y" to: Account|}]

    assert offers("Acount new: (Acount new)", "Acount", ["Account"]) ==
             [{"Account", "Account new: (Account new)"}]

    assert offers("(b at: 1) cnt", "cnt", ["count"]) == [{"count", "(b at: 1) count"}]
    assert offers("cnt + 1", "cnt", ["count"]) == []

    assert offers("x cnt: 1", "cnt", ["count"]) == []
    assert offers("cnt:=1", "cnt:", ["count:"]) == []
  end

  test "a name that the code does not have, or in other parts, is not offered" do
    assert offers("b run", "balence", ["balance"]) == []
    assert offers("d at: 1", "at:", ["at:put:"]) == []
    assert offers("d at: 1 at: 2", "at:at:", ["at:put:"]) == []
    assert Near.offers("b run", {:error, "no such name", "", []}) == []
    assert Near.offers("b run", {:error, :timeout, "", []}) == []
  end

  test "the names after the question are pieces of their own" do
    assert Near.parts("No `a`. Did you mean `at:`, `at:put:` or `b`?\nHint: x", [
             "at:",
             "at:put:",
             "b"
           ]) ==
             [
               "No ",
               {:code, "a"},
               ". Did you mean ",
               {:name, "at:"},
               ", ",
               {:name, "at:put:"},
               " or ",
               {:name, "b"},
               "?\nHint: x"
             ]
  end

  test "a text without the question is one piece" do
    assert Near.parts("No Account.", ["Account"]) == ["No Account."]
    assert Near.parts("No `Account`.", ["Account"]) == ["No ", {:code, "Account"}, "."]
    assert Near.parts("a ` b\n` c") == ["a ` b\n` c"]
  end
end
