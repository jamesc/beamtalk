# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.RunsTest do
  # Not async: it sets what the front is configured with.
  use ExUnit.Case, async: false

  import Bitwise
  import BtAttachWeb.WorkspaceDirectory

  alias BtAttachWeb.Live.Next.Runs
  alias BtAttachWeb.StubWorkspaceClient, as: Stub

  @moduletag :tmp_dir

  @marker "s3cret-marker-7376"
  @run %{
    "id" => 7,
    "front" => "1 2",
    "code" => "Session current #{@marker}",
    "rest" => ["2"],
    "value" => @marker,
    "error" => nil,
    "output" => @marker,
    "warnings" => nil,
    "lines" => false,
    "object" => "/next/objects/x"
  }
  @ctx %{user: nil, role: :owner}

  setup %{tmp_dir: home} do
    Application.put_env(:bt_attach, :workspace_client, Stub)
    {:ok, _} = Stub.start_state()

    on_exit(fn ->
      Application.delete_env(:bt_attach, :oidc)
      Application.delete_env(:bt_attach, :workspace_client)
      Stub.stop_state(2_000)
    end)

    {:ok, key_file: Path.join(workspace_directory(home), "ide-runs.key")}
  end

  defp sealed do
    {:ok, all} = Stub.kept_runs()
    all
  end

  test "the runs come back in their order, until they are forgotten" do
    second = %{@run | "code" => "2"}
    assert Runs.keep(@run, @ctx) == :ok
    assert Runs.keep(second, @ctx) == :ok
    assert Runs.kept(@ctx) == [@run, second]

    assert Runs.forget(@ctx) == :ok
    assert Runs.kept(@ctx) == []
    assert sealed() == []
  end

  test "what the workspace gets doesn't say what was run", %{key_file: file} do
    Runs.keep(@run, @ctx)
    Runs.keep(@run, @ctx)

    [one, two] = sealed()
    for text <- [@marker, "Session", File.read!(file)], do: refute(one =~ text)
    # Nor that the same was run twice.
    assert one != two
  end

  test "with sign-in nothing is kept or read, and no key is made", %{key_file: file} do
    Runs.keep(@run, @ctx)
    before = sealed()
    File.rm!(file)
    Application.put_env(:bt_attach, :oidc, %{issuer: "https://idp.example.test"})

    ctx = %{user: %{"sub" => "alice"}, role: :owner}
    assert Runs.keep(@run, ctx) == :ok
    assert Runs.kept(ctx) == []
    assert Runs.forget(ctx) == :ok
    assert sealed() == before
    refute File.exists?(file)
  end

  test "a copy from before they were forgotten can't be read any more" do
    Runs.keep(@run, @ctx)
    copy = sealed()
    Runs.forget(@ctx)
    Runs.keep(%{@run | "code" => "new"}, @ctx)
    Stub.set_kept_runs(copy ++ sealed())
    assert [%{"code" => "new"}] = Runs.kept(@ctx)
  end

  test "forgetting works without an answer, and says so when it did not", %{key_file: file} do
    Runs.keep(@run, @ctx)
    Stub.fail_kept_runs({:error, :timeout})
    assert Runs.forget(@ctx) == :ok
    Stub.fail_kept_runs(nil)
    assert Runs.kept(@ctx) == []

    # A directory can't be deleted like a file, so the key stays.
    File.rm!(file)
    File.mkdir_p!(file)
    Stub.fail_kept_runs({:error, :timeout})
    assert Runs.forget(@ctx) == :error

    # The runs are gone, so it worked, but the key is still there.
    Stub.fail_kept_runs(nil)

    assert ExUnit.CaptureLog.capture_log(fn -> assert Runs.forget(@ctx) == :ok end) =~
             "but not their key"
  end

  test "a run that was changed, or makes no sense, is left out", %{key_file: file} do
    Runs.keep(@run, @ctx)
    [sealed] = sealed()
    size = byte_size(sealed) - 1
    <<start::binary-size(^size), last>> = sealed
    key = File.read!(file)

    odd =
      for run <- [%{@run | "value" => 1}, %{@run | "rest" => [nil]}, Map.delete(@run, "code"), []],
          do: Runs.seal(Jason.encode!(run), key)

    broken = [start <> <<bxor(last, 1)>>, "short", "", nil, Runs.seal("{", key)]
    # One that is repeated counts once.
    Stub.set_kept_runs(broken ++ odd ++ [sealed, sealed])
    assert Runs.kept(@ctx) == [@run]
  end

  test "an answer that isn't a list, or a much too long one, does no harm", %{key_file: file} do
    Runs.keep(@run, @ctx)
    [sealed] = sealed()

    for odd <- [[sealed | :bad], :bad, nil] do
      Stub.set_kept_runs(odd)
      assert Runs.kept(@ctx) == []
    end

    key = File.read!(file)
    Stub.set_kept_runs(for _ <- 1..5_000, do: Runs.seal(Jason.encode!(@run), key))
    assert length(Runs.kept(@ctx)) == 200

    # Two of them are more than all that is kept.
    large = String.duplicate("x", 1_100_000)
    Stub.set_kept_runs([sealed, large, large, sealed])
    assert length(Runs.kept(@ctx)) == 1
  end

  test "one that is too long leaves a note" do
    Runs.keep(%{@run | "code" => String.duplicate("1", 1_048_576)}, @ctx)
    assert [%{"code" => "", "error" => "This run was too long to be kept."}] = Runs.kept(@ctx)
  end

  test "the key is made once, for its owner only", %{key_file: file} do
    keys =
      1..8
      |> Enum.map(fn _ -> Task.async(fn -> Runs.key(file) end) end)
      |> Task.await_many()

    assert [<<_::binary-size(32)>>] = Enum.uniq(keys)
    assert Path.wildcard(file <> "*") == [file]

    unless match?({:win32, _}, :os.type()),
      do: assert((File.stat!(file).mode &&& 0o777) == 0o600)
  end

  @tag :capture_log
  test "a file that holds no key keeps nothing, and is left as it is", %{key_file: file} do
    File.write!(file, "short")
    assert Runs.key(file) == nil
    assert File.read!(file) == "short"
    assert Runs.key(Path.join([file <> "-missing", "ide-runs.key"])) == nil
    assert Runs.key(nil) == nil
  end
end
