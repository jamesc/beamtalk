# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.ClassDefinitionTest do
  use ExUnit.Case, async: true

  alias BtAttach.ClassDefinition

  defp field(name, default, has_default),
    do: %{"name" => name, "default" => default, "has_default" => has_default}

  test "names the fields whose default has no text" do
    assert ClassDefinition.note(%{
             "state" => [
               field("limit", "10", true),
               field("probe", :null, true),
               field("name", :null, false)
             ]
           }) == "The field probe has a default that is not shown: its text is not known."

    assert ClassDefinition.note(%{"state" => [field("a", nil, true), field("b", nil, true)]}) =~
             "a, b"
  end

  test "says nothing when all of it is shown" do
    assert ClassDefinition.note(%{"state" => [field("limit", "10", true)]}) == nil
    assert ClassDefinition.note(%{"state" => []}) == nil
    # A workspace of before BT-6973 has no `has_default`.
    assert ClassDefinition.note(%{"state" => [%{"name" => "a", "default" => nil}]}) == nil
    assert ClassDefinition.note(%{}) == nil
  end
end
