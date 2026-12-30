# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Dock.ProcessesTest do
  @moduledoc "BT-5825: which processes the pane may show whom."
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Dock.Processes

  test "only an Owner may switch to the system scope; an unknown scope keeps the current one" do
    assert Processes.scope_for(:owner, "system", "default") == "system"
    assert Processes.scope_for(:observer, "system", "default") == "default"
    assert Processes.scope_for(:observer, "default", nil) == "default"
    assert Processes.scope_for(:owner, "bogus", "system") == "system"
    assert Processes.scope_for(:owner, nil, nil) == "default"
  end
end
