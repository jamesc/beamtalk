# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.AgentTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent

  @loopback {127, 0, 0, 1}

  test "off unless someone asked for it" do
    for nothing <- [nil, "", "off"] do
      assert Agent.decide(nothing, nil, @loopback) == {:off, :not_configured}
    end

    assert Agent.describe_off(:not_configured) == nil
  end

  test "on for the one known agent, on this machine only" do
    assert Agent.decide("claude", nil, @loopback) == {:on, :claude}
    assert Agent.decide("claude", nil, {0, 0, 0, 0, 0, 0, 0, 1}) == {:on, :claude}
    assert Agent.decide("claude", nil, {0, 0, 0, 0}) == {:off, :remote_bind}
    assert Agent.decide("claude", nil, nil) == {:off, :remote_bind}
  end

  test "never with a sign-in" do
    assert Agent.decide("claude", %{issuer: "https://idp"}, @loopback) == {:off, :oidc}
  end

  test "an unknown name is off, and the reason says which one is known" do
    assert {:off, reason} = Agent.decide("cluade", nil, @loopback)
    assert Agent.describe_off(reason) =~ ~s("cluade" is not a known agent)
    assert Agent.describe_off(:oidc) =~ "OIDC"
    assert Agent.describe_off(:remote_bind) =~ "BT_ATTACH_BIND_IP"
  end

  test "this front has no agent: no process, and the runtime says so" do
    assert Agent.status() == {:off, :not_configured}
    assert Process.whereis(BtAttach.Agent.Runtime) == nil
    assert {:error, {:off, _sentence}} = BtAttach.Agent.Runtime.ensure_started()
  end
end
