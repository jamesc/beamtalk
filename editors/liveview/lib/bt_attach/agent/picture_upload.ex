# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.PictureUpload do
  @moduledoc """
  Takes an uploaded picture into memory. Otherwise it would go through a file in the
  directory for temporary files, which others on the computer may be able to read.

  LiveView ends an upload that gets larger than `max_file_size`.
  """

  @behaviour Phoenix.LiveView.UploadWriter

  @impl true
  def init(_opts), do: {:ok, []}

  @impl true
  def meta(chunks), do: %{data: chunks |> Enum.reverse() |> IO.iodata_to_binary()}

  @impl true
  def write_chunk(chunk, chunks), do: {:ok, [chunk | chunks]}

  @impl true
  def close(chunks, _reason), do: {:ok, chunks}
end
