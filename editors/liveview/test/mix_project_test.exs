# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.MixProjectTest do
  use ExUnit.Case, async: true

  # Without them `mix assets.setup` leaves the download to the tools' own tasks, which can
  # fail on macOS; no check of a pull request runs there.
  test "the checksums of the asset programs are those of the configured versions" do
    for {name, macos} <- [tailwind: "macos", esbuild: "darwin"] do
      {version, _, sums} = BtAttach.MixProject.programs()[name]
      assert version == Application.fetch_env!(name, :version)
      assert sums["#{macos}-arm64"] && sums["#{macos}-x64"]
    end
  end
end
