# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.DocFormat.SeeTest do
  use ExUnit.Case, async: true

  alias BtAttach.DocFormat.See

  @fixture Path.expand(
             "../../../../../crates/beamtalk-cli/tests/fixtures/doc_see_cases.json",
             __DIR__
           )
  @external_resource @fixture

  # `beamtalk doc` and `:help` read the same cases (see the fixture).
  for %{"name" => name, "doc" => doc, "body" => body, "see" => see} <-
        @fixture |> File.read!() |> :json.decode() |> Map.fetch!("cases") do
    test "conformance: #{name}" do
      {body, sees} = See.split(unquote(doc))
      assert body == unquote(body)

      expected = unquote(Macro.escape(see))
      assert Enum.map(sees, &{&1.name, &1.rest}) == Enum.map(expected, &{&1["name"], rest(&1)})
      # What is no class or method is never a link.
      for {%{class: nil}, line} <- Enum.zip(sees, expected), do: refute(line["link"])
    end
  end

  defp rest(%{"about" => text}), do: {:about, text}
  defp rest(%{"then" => text}), do: {:then, text}
  defp rest(_line), do: nil

  test "a text that is not UTF-8" do
    assert {"a", [%{class: nil, name: <<255, "x">>}]} = See.split(<<"a\n@see ", 255, "x">>)
  end
end
