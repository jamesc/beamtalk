# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.MixProjectTest do
  use ExUnit.Case, async: true

  # Without them `mix assets.setup` leaves the download to the tools' own tasks, which can
  # fail for want of a cached copy; no check of a pull request runs on macOS or Windows.
  test "esbuild has checksums of the configured version for every release platform" do
    {version, sums} = BtAttach.MixProject.esbuild()
    assert version == Application.fetch_env!(:esbuild, :version)

    assert Enum.sort(Map.keys(sums)) ==
             ~w(darwin-arm64 darwin-x64 linux-arm64 linux-x64 win32-x64)
  end
end
