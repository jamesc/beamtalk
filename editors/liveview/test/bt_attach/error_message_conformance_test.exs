# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.ErrorMessageConformanceTest do
  @moduledoc """
  BT-5728: `BtAttach.ErrorMessage.render/1` renders a `#beamtalk_error{}`
  locally. This holds it to the workspace's own `beamtalk_error:format/1` for
  the records it covers (message, with or without a hint), so the two cannot
  drift apart unnoticed. BT-5801: an op's error reply carries the workspace's
  formatted text, so the text `format/1` adds from the workspace (the
  class-side DNU hint, the `Reason:` line) is shown too. Needs a running
  workspace (`:workspace`).
  """
  use ExUnit.Case, async: false

  alias BtAttach.ErrorMessage
  alias BtAttach.Workspace

  # Excluded by default in test_helper.exs unless a workspace cookie is set.
  @moduletag :workspace

  setup do
    :ok = Workspace.connect()
    :ok
  end

  defp remote(mod, fun, args), do: :erpc.call(Workspace.node_name(), mod, fun, args, 5_000)

  test "renders a record exactly as beamtalk_error:format/1 does" do
    records = [
      {:beamtalk_error, :type_error, :Integer, :+, {:beamtalk_string, "Not a number"}, :undefined,
       %{}},
      {:beamtalk_error, :type_error, :Integer, :+, {:beamtalk_string, "Not a number"},
       {:beamtalk_string, "Pass an Integer"}, %{}},
      {:beamtalk_error, :io_error, :File, :undefined, "raw bytes", "raw hint", %{}},
      # Real records the workspace builds from its raw error vocabulary.
      remote(:beamtalk_repl_errors, :ensure_structured_error, [{:undefined_variable, "x"}]),
      remote(:beamtalk_repl_errors, :ensure_structured_error, [
        {:compile_error, [%{message: "Unexpected token", hint: "Close the bracket"}]}
      ])
    ]

    for record <- records do
      assert ErrorMessage.render(record) == remote(:beamtalk_error, :format, [record]),
             "ErrorMessage.render/1 differs from beamtalk_error:format/1 for #{inspect(record)}"
    end
  end

  # BT-5801: the two additions `format/1` makes from the workspace, through a
  # real `eval` reply, rendered with no remote call.
  test "renders an op's error reply with the workspace-only parts of format/1" do
    session = Workspace.start_session("conformance-#{System.unique_integer([:positive])}")
    assert is_pid(session)

    try do
      for {code, expected} <- [
            {"3 superclass", "is a class-side message"},
            {"Error signal: \"closed\" reason: #econnreset", "\nReason: "}
          ] do
        assert {:error, {:beamtalk_error, _, _, _, _, _, _} = reason, _out, _warnings} =
                 Workspace.eval(session, code)

        text = ErrorMessage.render(reason)
        assert text == remote(:beamtalk_error, :format, [reason]), code
        assert text =~ expected, code
      end
    after
      Workspace.close_session(session)
    end
  end
end
