# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.ApplicationOrderTest do
  @moduledoc "The agent's conversation uses the tasks at its start, and a page the agent (BT-7346)."
  use ExUnit.Case, async: true

  test "the agent starts after what it uses, and before the first page" do
    assert BtAttach.Application.in_order([:pubsub, :tasks], [:agent], :endpoint) ==
             [:pubsub, :tasks, :agent, :endpoint]

    # `which_children/1` has the last one first.
    names = for {name, _, _, _} <- Supervisor.which_children(BtAttach.Supervisor), do: name

    assert [BtAttachWeb.Endpoint, BtAttach.TaskSupervisor | _] =
             names -- [BtAttach.Agent.Conversation, BtAttach.Agent.Runtime]
  end
end
