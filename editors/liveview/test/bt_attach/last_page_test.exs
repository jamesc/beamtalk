# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.LastPageTest do
  use ExUnit.Case, async: true

  import Bitwise

  alias BtAttach.LastPage

  @moduletag :tmp_dir

  @page %{path: "/next/code/Counter", title: "Counter", class: "Counter"}

  test "the page stored last is the one that is loaded", %{tmp_dir: dir} do
    file = Path.join(dir, "last.json")
    assert LastPage.load(file) == nil

    LastPage.store(@page, file)
    assert LastPage.load(file) == @page

    uses = %{path: "/next/uses/value", title: "value", class: nil}
    LastPage.store(uses, file)
    assert LastPage.load(file) == uses
  end

  @tag skip: match?({:win32, _}, :os.type()) && "Windows has no file modes"
  test "only the owner can read the file", %{tmp_dir: dir} do
    file = Path.join(dir, "last.json")
    LastPage.store(@page, file)
    assert (File.stat!(file).mode &&& 0o777) == 0o600
  end

  test "a file that makes no sense, or leads out of the IDE, counts for nothing",
       %{tmp_dir: dir} do
    file = Path.join(dir, "last.json")

    for broken <- [
          "",
          "[]",
          ~s({"path": "/next/code/A"}),
          ~s({"path": "https://example.test/", "title": "A", "class": null}),
          ~s({"path": "/classic", "title": "A", "class": null}),
          ~s({"path": "/next/code/A", "title": 1, "class": null})
        ] do
      File.write!(file, broken)
      assert LastPage.load(file) == nil
    end
  end

  test "nothing is kept without a file" do
    assert LastPage.store(@page, nil) == :ok
    assert LastPage.load(nil) == nil
  end
end
