# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.AuditAuthorTest do
  use ExUnit.Case, async: true

  alias BtAttach.AuditAuthor

  test "no signed-in user is the plain liveview author" do
    assert AuditAuthor.for_user(nil) == "liveview"
  end

  test "a signed-in user is named by email, then preferred_username, then sub" do
    assert AuditAuthor.for_user(%{
             "sub" => "u-1",
             "preferred_username" => "alice",
             "email" => "alice@example.com"
           }) == "liveview:alice@example.com"

    assert AuditAuthor.for_user(%{"sub" => "u-1", "preferred_username" => "alice"}) ==
             "liveview:alice"

    assert AuditAuthor.for_user(%{"sub" => "u-1", "email" => ""}) == "liveview:u-1"
  end

  test "the dev sign-in is named like any other user" do
    assert AuditAuthor.for_user(%{"sub" => "dev", "email" => "dev@localhost", "dev" => true}) ==
             "liveview:dev@localhost"
  end

  test "claims with no usable identity fall back to liveview" do
    assert AuditAuthor.for_user(%{"sub" => 42}) == "liveview"
    assert AuditAuthor.for_user(%{}) == "liveview"
  end
end
