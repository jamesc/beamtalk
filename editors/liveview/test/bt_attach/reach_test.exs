# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.ReachTest do
  use ExUnit.Case, async: true

  alias BtAttach.Reach

  test "only a loopback address without a sign-in is for this machine only" do
    assert Reach.beyond(nil, {127, 0, 0, 1}) == nil
    assert Reach.beyond(nil, {0, 0, 0, 0, 0, 0, 0, 1}) == nil
    assert Reach.beyond(nil, {0, 0, 0, 0}) == :remote_bind
    assert Reach.beyond(nil, {192, 168, 0, 2}) == :remote_bind
    assert Reach.beyond(nil, nil) == :remote_bind
    assert Reach.beyond(%{issuer: "https://idp"}, {127, 0, 0, 1}) == :oidc
  end
end
