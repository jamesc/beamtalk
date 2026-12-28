# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.AtomicFile do
  @moduledoc """
  Write a whole file so that a reader finds the old content or the new, never a part.
  """

  @doc """
  Replace what `path` holds: written beside it, then renamed. With a `:mode`, the file
  has it before anything is in it.
  """
  @spec write(Path.t(), iodata(), mode: non_neg_integer()) :: :ok | {:error, File.posix()}
  def write(path, content, opts \\ []) do
    # A name of its own: another IDE of the same workspace may write at this moment.
    tmp = "#{path}.#{System.pid()}.#{System.unique_integer([:positive])}.tmp"

    with :ok <- restrict(tmp, opts[:mode]),
         :ok <- File.write(tmp, content),
         :ok <- File.rename(tmp, path) do
      :ok
    else
      {:error, reason} ->
        _ = File.rm(tmp)
        {:error, reason}
    end
  end

  defp restrict(_tmp, nil), do: :ok
  defp restrict(tmp, mode), do: with(:ok <- File.write(tmp, ""), do: File.chmod(tmp, mode))
end
