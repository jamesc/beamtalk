# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.ErrorMessageTest do
  @moduledoc """
  BT-5728: every user-visible error renders locally through
  `BtAttach.ErrorMessage.render/1`, never with a remote call, and never as an
  `inspect/1` dump of the reason.
  """
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

  alias BtAttach.ErrorMessage

  defp record(message, hint),
    do: {:beamtalk_error, :some_kind, :Counter, :foo, message, hint, %{}}

  describe "a structured #beamtalk_error{}" do
    test "renders its message (beamtalk_error:format/1 shape, no hint)" do
      assert ErrorMessage.render(record({:beamtalk_string, "Boom"}, :undefined)) == "Boom"
    end

    test "appends the hint on its own line" do
      assert ErrorMessage.render(record({:beamtalk_string, "Boom"}, {:beamtalk_string, "Try X"})) ==
               "Boom\nHint: Try X"
    end

    test "accepts raw-binary fields from a hand-built record" do
      assert ErrorMessage.render(record("Boom", "Try X")) == "Boom\nHint: Try X"
    end

    test "shows the workspace's formatted text when the reply carries it (BT-5801)" do
      # What `beamtalk_error:format/1` adds from the workspace (here the
      # `Reason:` line) reaches the user with no remote call.
      formatted = "Boom\nHint: Try X\nReason: #econnreset"

      reason =
        {:beamtalk_error, :signal, :Error, :signal, {:beamtalk_string, "Boom"},
         {:beamtalk_string, "Try X"}, %{signal_reason: :econnreset, formatted: formatted}}

      assert ErrorMessage.render(reason) == formatted
    end

    test "falls back to message and hint when the formatted text is absent or empty" do
      reason =
        {:beamtalk_error, :k, :C, :s, {:beamtalk_string, "Boom"}, :undefined, %{formatted: ""}}

      assert ErrorMessage.render(reason) == "Boom"
    end
  end

  describe "a non-structured reason reads as a sentence, not inspect/1" do
    test "reachability" do
      for reason <- [
            {:unreachable, :nodedown},
            {:unreachable, :noconnection},
            {:badrpc, :nodedown},
            :dead_workspace
          ] do
        assert ErrorMessage.render(reason) =~ "The workspace is not reachable", inspect(reason)
      end

      assert ErrorMessage.render({:unreachable, :timeout}) =~ "did not respond in time"
      assert ErrorMessage.render({:badrpc, :timeout}) =~ "did not respond in time"
    end

    test "facade short-circuits" do
      assert ErrorMessage.render(:unauthorized) =~ "Not authorized"
      assert ErrorMessage.render(:forbidden_op) == "Operation not permitted."
    end

    test "attach failures" do
      assert ErrorMessage.render({:connect_failed, :ws@host, false}) =~
               "The running system ws@host does not answer"

      assert ErrorMessage.render({:cookie_unreadable, "/x/cookie", :enoent}) =~ "/x/cookie"
    end

    test "a binary reason is already a message" do
      assert ErrorMessage.render("Native module x is not editable.") ==
               "Native module x is not editable."
    end

    test "a front-side local decision" do
      assert ErrorMessage.render(:not_inspectable) =~ "cannot be inspected"
      assert ErrorMessage.render({:unsupported_op, "save"}) =~ "does not support the save"
    end

    test "a non-distributed front is not blamed on the workspace" do
      assert ErrorMessage.render({:connect_failed, :ws@host, :ignored}) =~ "not distributed"
    end

    test "every reason that the front gives itself has a sentence" do
      for reason <- [
            :invalid_params,
            :unauthorized,
            :noconnection,
            :gone,
            :epmd_absent,
            :bad_cookie,
            :cookie_unreadable,
            :workspace_too_old
          ] do
        refute ErrorMessage.render(reason) =~ "Unexpected error", "#{reason}"
      end
    end

    test "a wrapped cause the sentence leaves out is logged" do
      log =
        capture_log(fn ->
          msg = ErrorMessage.render({:unreachable, {:EXIT, {:undef, [:frame]}}})
          assert msg =~ "failed while handling the request"
          refute msg =~ "undef"
        end)

      assert log =~ "{:undef, [:frame]}"
    end

    test "an unknown reason is shown by name" do
      assert ErrorMessage.render(:git_conflict) == "Unexpected error: git_conflict"
      assert ErrorMessage.render({:weird, 42}) == "Unexpected error: {:weird, 42}"
    end

    test "an unexpected reply is named as such" do
      capture_log(fn ->
        assert ErrorMessage.render({:unexpected_reply, :x}) =~ "does not understand"
      end)

      assert ErrorMessage.render(:unexpected_git_status) ==
               "The workspace sent a reply this app does not understand (unexpected_git_status)."
    end
  end
end
