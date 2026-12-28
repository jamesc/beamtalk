# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ChoiceTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Choice

  @none %{model: nil, effort: nil}

  test "what Default stands for" do
    assert Choice.default(nil, nil) == {:ok, @none}

    for name <- ["opus", "sonnet[1m]", "claude-opus-9-1", "eu.anthropic.claude-9:0", "a/b@c"],
        do: assert(Choice.default(name, "max") == {:ok, %{model: name, effort: "max"}})

    for bad <- ["", "--resume", "-p", "two words", "a\nb"],
        do: assert({:error, "The agent's model" <> _} = Choice.default(bad, nil))

    for bad <- ["", "ultracode", "High"],
        do: assert({:error, "The agent's effort" <> _} = Choice.default(nil, bad))
  end

  test "a model is always named, and an effort only if there is one" do
    default = %{model: "claude-opus-9-1", effort: "high"}
    assert Choice.given(@none, @none) == %{model: "default", effort: nil}
    assert Choice.given(@none, default) == default
    assert Choice.given(%{model: "haiku", effort: nil}, default) == %{default | model: "haiku"}
    assert Choice.given(%{model: nil, effort: "low"}, default) == %{default | effort: "low"}
  end

  @tag :tmp_dir
  test "it is remembered, and only what is offered is read", %{tmp_dir: dir} do
    path = Path.join(dir, "new/ide-agent.json")
    assert Choice.read(path) == @none
    assert Choice.read(nil) == @none

    choice = %{model: "opus", effort: "xhigh"}
    assert Choice.write(path, choice) == :ok
    assert Choice.read(path) == choice
    assert Choice.offered?(choice)
    refute Choice.offered?(%{choice | model: "--resume"})

    File.write!(path, ~s({"model": "--resume", "effort": "low"}))
    assert Choice.read(path) == %{model: nil, effort: "low"}

    for broken <- ["", "[]", "{"] do
      File.write!(path, broken)
      assert Choice.read(path) == @none
    end
  end
end
