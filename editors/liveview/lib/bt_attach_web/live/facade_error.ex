# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.FacadeError do
  @moduledoc """
  Renders a `BtAttach.Facade` result's error as a clear, user-facing message.
  Every reason (a facade short-circuit such as an RBAC denial, a structured
  `#beamtalk_error{}` from the workspace, an unreachable workspace) goes through
  the one local renderer, `BtAttach.ErrorMessage` (BT-5728).

  Extracted as a shared leaf module (BT-3291) so `BtAttachWeb.WorkspaceLive`
  and its extracted panes (e.g. `BtAttachWeb.Live.Inspector`) render the same
  facade-error copy rather than each keeping its own (AGENTS.md's
  no-duplicate-implementations rule).
  """

  alias BtAttach.ErrorMessage

  @spec render(term()) :: String.t()
  defdelegate render(reason), to: ErrorMessage

  @doc """
  Renders the error branch of an `eval` (`Facade.dispatch(:eval, ...)`)
  result, whichever of its two error shapes it took: a 4-tuple
  (`{:error, reason, output, warnings}`) from the eval contract itself, or
  a 2-tuple (`{:error, reason}`) from a facade short-circuit (RBAC denial /
  off-vocabulary op) that never reaches eval. Collapses the same
  two-clause dispatch that was duplicated at 9 call sites across the Live
  panes (BT-3318) into one shared helper.
  """
  @spec render_eval_error({:error, term(), term(), term()} | {:error, term()}) :: String.t()
  def render_eval_error({:error, reason, _output, _warnings}), do: render(reason)
  def render_eval_error({:error, reason}), do: render(reason)
end
