# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.MixProjectTest do
  use ExUnit.Case, async: true

  # Without them `mix assets.setup` leaves the download to Tailwind's own task, which
  # fails on macOS; no check of a pull request runs there.
  test "the checksums of Tailwind's programs are those of the configured version" do
    {version, sums} = BtAttach.MixProject.tailwind_sha256()
    assert version == Application.fetch_env!(:tailwind, :version)
    assert %{"macos-arm64" => _, "macos-x64" => _} = sums
  end
end
