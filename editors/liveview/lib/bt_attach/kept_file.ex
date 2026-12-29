# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.KeptFile do
  @moduledoc """
  Where the IDE keeps what outlives its window: files in the directory of the workspace,
  beside its cookie and like it readable by their owner only, so they go when the
  workspace is deleted.

  A workspace on another machine has no directory here, and with sign-in several people
  share one: in both cases nothing is kept.
  """

  alias BtAttach.BeamtalkHome

  @doc "The file `name` of this workspace, or `nil` when nothing is kept."
  @spec path(String.t()) :: Path.t() | nil
  def path(name) do
    with nil <- Application.get_env(:bt_attach, :oidc),
         {:ok, _id, dir} <- BeamtalkHome.dir_of(BtAttach.Workspace.node_name()) do
      Path.join(dir, name)
    else
      _ -> nil
    end
  end
end
