# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.DraftsTest do
  use ExUnit.Case, async: true

  import Bitwise
  import ExUnit.CaptureLog

  alias BtAttach.Drafts

  @moduletag :tmp_dir

  @value {"Counter", "instance", "value"}
  @new {"Counter", "class", nil}

  defp draft(text), do: %{base: "value => 1", version: "v1", text: text}

  test "what one page stores, another adds to and takes from", %{tmp_dir: dir} do
    file = Path.join(dir, "drafts.json")
    assert Drafts.load(file) == %{}

    Drafts.store([{@value, draft("value => \"é\"")}], file)
    Drafts.store([{@new, draft("make => self new")}], file)

    assert Drafts.load(file) == %{
             @value => draft("value => \"é\""),
             @new => draft("make => self new")
           }

    Drafts.store([{@value, nil}], file)
    assert Drafts.load(file) == %{@new => draft("make => self new")}
  end

  test "pages that store at the same time lose nothing", %{tmp_dir: dir} do
    file = Path.join(dir, "drafts.json")

    1..20
    |> Task.async_stream(&Drafts.store([{{"C#{&1}", "instance", "m"}, draft("x")}], file))
    |> Stream.run()

    assert map_size(Drafts.load(file)) == 20
  end

  @tag skip: match?({:win32, _}, :os.type()) && "Windows has no file modes"
  test "only the owner can read the file", %{tmp_dir: dir} do
    file = Path.join(dir, "drafts.json")
    Drafts.store([{@value, draft("x")}], file)
    assert (File.stat!(file).mode &&& 0o777) == 0o600
  end

  test "a file that can't be read or written costs a warning, not the page", %{tmp_dir: dir} do
    file = Path.join(dir, "drafts.json")

    for broken <- ["{", "{}"] do
      File.write!(file, broken)
      assert capture_log(fn -> assert Drafts.load(file) == %{} end) =~ file
    end

    File.write!(file, ~s([1, {"class": "Counter"}]))
    assert Drafts.load(file) == %{}

    missing = Path.join([dir, "missing", "drafts.json"])
    assert capture_log(fn -> :ok = Drafts.store([{@value, draft("x")}], missing) end) =~ missing
  end

  test "without a place for it, nothing is kept" do
    assert Drafts.store([{@value, draft("x")}], nil) == :ok
    assert Drafts.load(nil) == %{}
  end
end
