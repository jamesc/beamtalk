# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.AuditAuthorTest do
  use ExUnit.Case, async: true

  alias BtAttach.AuditAuthor

  test "no signed-in user is the plain liveview author" do
    assert AuditAuthor.for_user(nil) == "liveview"
  end

  test "a verified email names the user" do
    assert AuditAuthor.for_user(%{
             "sub" => "u-1",
             "email" => "alice@example.com",
             "email_verified" => true
           }) == "liveview:alice@example.com"
  end

  test "a verified email sent as the string \"true\" names the user (Cognito, BT-5805)" do
    assert AuditAuthor.for_user(%{
             "sub" => "u-1",
             "email" => "alice@example.com",
             "email_verified" => "true"
           }) == "liveview:alice@example.com"

    assert AuditAuthor.for_user(%{
             "sub" => "u-1",
             "email" => "alice@example.com",
             "email_verified" => "false"
           }) == "liveview:u-1"
  end

  test "an unverified email or a self-chosen username never names the user; sub does" do
    assert AuditAuthor.for_user(%{"sub" => "u-1", "email" => "alice@example.com"}) ==
             "liveview:u-1"

    assert AuditAuthor.for_user(%{
             "sub" => "u-1",
             "email" => "alice@example.com",
             "email_verified" => false,
             "preferred_username" => "alice"
           }) == "liveview:u-1"
  end

  test "the dev sign-in is named by its subject" do
    assert AuditAuthor.for_user(%{"sub" => "dev", "email" => "dev@localhost", "dev" => true}) ==
             "liveview:dev"
  end

  test "an integer subject is named, not dropped" do
    assert AuditAuthor.for_user(%{"sub" => 12_345}) == "liveview:12345"
  end

  test "claims with no usable identity fall back to liveview" do
    assert AuditAuthor.for_user(%{"sub" => ""}) == "liveview"
    assert AuditAuthor.for_user(%{}) == "liveview"
  end
end
