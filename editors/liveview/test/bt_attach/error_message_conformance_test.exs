# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.ErrorMessageConformanceTest do
  @moduledoc """
  BT-5728: `BtAttach.ErrorMessage.render/1` renders a `#beamtalk_error{}`
  locally. This holds it to the workspace's own `beamtalk_error:format/1` for
  the records it covers (message, with or without a hint), so the two cannot
  drift apart unnoticed. Needs a running workspace (`:workspace`).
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
end
