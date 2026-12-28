# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.MixProjectTest do
  use ExUnit.Case, async: true

  # Without them `mix assets.setup` leaves the download to the tools' own tasks, which can
  # fail for want of a cached copy; no check of a pull request runs on macOS or Windows.
  test "the asset programs have checksums of the configured versions for every release platform" do
    targets = [
      tailwind: ~w(linux-arm64 linux-x64 macos-arm64 macos-x64 windows-x64.exe),
      esbuild: ~w(darwin-arm64 darwin-x64 linux-arm64 linux-x64 win32-x64)
    ]

    for {name, names} <- targets do
      {version, _, sums} = BtAttach.MixProject.programs()[name]
      assert version == Application.fetch_env!(name, :version)
      assert Enum.sort(Map.keys(sums)) == names
    end
  end
end
