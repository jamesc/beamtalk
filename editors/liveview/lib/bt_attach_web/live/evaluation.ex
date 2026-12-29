# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Evaluation do
  @moduledoc """
  Evaluate code in a session, for every place of the IDE that does. An evaluation that
  takes longer than the workspace is waited for is stopped there too: nobody would see
  what it gives, and until it ends the session runs nothing else (BT-5081, BT-7459).

  Not for what has to end once it began, such as the page's own button that loads the
  project. A load that someone types, such as `Workspace sync`, is code like any other here
  and is stopped, which can leave some classes new and others old; `:sync` is not. And only
  while the page is there: when it goes before the time is up, nobody stops the evaluation.
  """

  alias BtAttach.Facade

  @doc "What `Facade.dispatch(:eval, …)` answers. Not on the page's process, as it can take long."
  @spec run(pid(), String.t(), map()) :: term()
  def run(session_pid, code, ctx) do
    result = Facade.dispatch(:eval, %{session_pid: session_pid, code: code}, ctx)

    if match?({:error, {:unreachable, :timeout}, _output, _warnings}, result),
      do: Facade.dispatch(:interrupt, %{session_pid: session_pid}, ctx)

    result
  end
end
