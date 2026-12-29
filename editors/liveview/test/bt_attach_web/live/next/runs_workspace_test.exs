# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.RunsWorkspaceTest do
  @moduledoc """
  What a real workspace has of the runs that are kept in it (BT-7376): nothing that says
  what was run, and no operation that leads to them.
  """
  use ExUnit.Case, async: false

  alias BtAttach.Workspace
  alias BtAttachWeb.Live.Next.Runs

  @moduletag :workspace

  @marker "s3cret-marker-7376"
  @run %{
    "code" => "'#{@marker}'",
    "rest" => [],
    "id" => 7,
    "front" => "1 2",
    "lines" => false,
    "value" => @marker,
    "object" => nil
  }
  @ctx %{user: nil, role: :owner}
  @server :beamtalk_workspace_kept_runs

  setup do
    :ok = Workspace.connect()
    :ok = Runs.forget(@ctx)
    on_exit(fn -> Runs.forget(@ctx) end)
  end

  defp remote(mod, fun, args), do: :erpc.call(Workspace.node_name(), mod, fun, args, 10_000)

  test "the runs come back, until they are forgotten" do
    for n <- 1..3, do: Runs.keep(%{@run | "value" => "#{n}"}, @ctx)
    assert for(run <- Runs.kept(@ctx), do: run["value"]) == ["1", "2", "3"]
    Runs.forget(@ctx)
    assert Runs.kept(@ctx) == []
  end

  test "what the workspace has doesn't say what was run" do
    Runs.keep(@run, @ctx)
    assert [%{"value" => @marker}] = Runs.kept(@ctx)

    pid = remote(:erlang, :whereis, [@server])
    # What a report of a crash shows, and what any code in the node can ask for.
    seen = [
      remote(:sys, :get_status, [pid]),
      remote(:erlang, :process_info, [pid, [:messages, :dictionary, :current_stacktrace]])
    ]

    tables =
      for table <- remote(:ets, :all, []),
          remote(:ets, :info, [table, :protection]) in [:public, :protected],
          do: remote(:ets, :match_object, [table, :_, 100_000])

    refute :erlang.term_to_binary([seen, tables]) =~ @marker

    # Also not one that asks as the front does.
    assert {:ok, [sealed]} = remote(:beamtalk_repl_ops, :kept_runs, [])
    refute sealed =~ @marker
  end

  test "no operation leads there" do
    for op <- ~w(keep-run kept-runs forget-runs keep_run kept_runs forget_runs) do
      reply = remote(:beamtalk_repl_ops, :request, [op, %{}, self()])
      assert {:error, {:beamtalk_error, :unknown_op, _, _, _, _, _}} = reply
    end
  end
end
