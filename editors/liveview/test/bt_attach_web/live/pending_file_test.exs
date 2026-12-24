# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.PendingFileTest do
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.PendingFile

  test "a file is found by whole path segments, with either separator" do
    change = [%{class: "Counter"}]
    rows = &[%{"name" => "Counter", "source_file" => &1}]

    for file <- ["src/counter.bt", "/work/src/counter.bt", "C:\\work\\src\\counter.bt"] do
      assert PendingFile.touched?(change, rows.(file), "src/counter.bt")
    end

    refute PendingFile.touched?(change, rows.("/work/src/my_counter.bt"), "counter.bt")
  end
end
