# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Tool do
  @moduledoc """
  Runs the installed `beamtalk` for the agent: with the environment of
  `BtAttach.Agent.Environment`, and only for so long. A version manager's shim can
  wait for a download, and nobody would hear of it.

  When the time is up only the waiting ends, not the program: it is asked for its version
  and its place, and a shim may as well finish its download.
  """

  alias BtAttach.Agent.Environment

  @doc """
  What the program printed (errors included), or why it did not run to its end.

  `dir` is required because such a shim picks its version by the directory: every
  call for one installation has to run below the same one.
  """
  @spec run(String.t(), [String.t()], String.t(), pos_integer(), map()) ::
          {:ok, String.t()} | {:error, String.t()}
  def run(program, args, dir, timeout_ms, env \\ System.get_env()) do
    options = [cd: dir, env: Environment.for_tools(env), stderr_to_stdout: true]

    # `Task.shutdown/2` closes the program's output when the time is up.
    task =
      Task.async(fn ->
        try do
          System.cmd(program, args, options)
        rescue
          error in ErlangError -> {:not_run, inspect(error.original)}
        end
      end)

    case Task.yield(task, timeout_ms) || Task.shutdown(task, :brutal_kill) do
      {:ok, {:not_run, detail}} -> {:error, detail}
      {:ok, {out, 0}} -> {:ok, out}
      {:ok, {out, _status}} -> {:error, out}
      _ -> {:error, "it did not end within #{div(timeout_ms, 1000)} seconds"}
    end
  end
end
