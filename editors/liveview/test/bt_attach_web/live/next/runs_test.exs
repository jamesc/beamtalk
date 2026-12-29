# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.RunsTest do
  # Not async: it sets what the front is configured with.
  use ExUnit.Case, async: false

  import Bitwise

  alias BtAttachWeb.Live.Next.Runs
  alias BtAttachWeb.StubWorkspaceClient, as: Stub

  @moduletag :tmp_dir

  @marker "s3cret-marker-7376"
  @run %{
    "code" => "Session current #{@marker}",
    "rest" => ["2"],
    "value" => @marker,
    "error" => nil,
    "output" => @marker,
    "warnings" => nil,
    "form" => nil,
    "help" => nil,
    "object" => "/next/objects/x"
  }

  setup do
    Application.put_env(:bt_attach, :workspace_client, Stub)
    {:ok, _} = Stub.start_state()

    on_exit(fn ->
      Application.delete_env(:bt_attach, :oidc)
      Application.delete_env(:bt_attach, :workspace_client)
      Stub.stop_state(2_000)
    end)

    :ok
  end

  defp sign_in(issuer \\ "https://idp.example.test"),
    do: Application.put_env(:bt_attach, :oidc, %{issuer: issuer})

  defp as(sub), do: %{user: %{"sub" => sub}, role: :owner}

  test "the runs of a person come back in their order, until they are forgotten" do
    sign_in()
    second = %{@run | "code" => "2"}
    assert Runs.keep(@run, as("alice")) == :ok
    assert Runs.keep(second, as("alice")) == :ok
    assert Runs.kept(as("alice")) == [@run, second]

    assert Runs.forget(as("alice")) == :ok
    assert Runs.kept(as("alice")) == []
  end

  test "what the workspace gets says neither what was run nor by whom" do
    sign_in()
    Runs.keep(@run, as("alice"))
    Runs.keep(@run, as("alice"))

    [{whose, [one, two]}] = Map.to_list(Stub.all_kept_runs())
    kept = :erlang.term_to_binary(Stub.all_kept_runs())
    {_whose, secret} = Runs.key(as("alice").user)

    for text <- [@marker, "Session", "alice", secret], do: refute(kept =~ text)
    # Nor that the same was run twice.
    assert one != two
    assert byte_size(whose) == 32 and whose != secret
  end

  test "another person, another provider and another front have another key" do
    sign_in()
    Runs.keep(@run, as("alice"))
    [{whose, [sealed]}] = Map.to_list(Stub.all_kept_runs())

    assert Runs.kept(as("bob")) == []

    # Not even when the workspace hands over the runs of someone else.
    {bobs, _secret} = Runs.key(as("bob").user)
    Stub.keep_run(bobs, sealed)
    assert Runs.kept(as("bob")) == []

    sign_in("https://other.example.test")
    refute match?({^whose, _}, Runs.key(as("alice").user))
  end

  test "an account without a subject keeps nothing" do
    sign_in()

    for user <- [nil, %{}, %{"sub" => ""}, %{"sub" => 1}] do
      assert Runs.key(user) == nil
      assert Runs.keep(@run, %{user: user, role: :owner}) == :ok
      assert Runs.kept(%{user: user, role: :owner}) == []
    end

    assert Stub.all_kept_runs() == %{}
  end

  test "a run that was changed, or makes no sense, is left out" do
    sign_in()
    Runs.keep(@run, as("alice"))
    [{whose, [sealed]}] = Map.to_list(Stub.all_kept_runs())

    size = byte_size(sealed) - 1
    <<start::binary-size(size), last>> = sealed
    Stub.keep_run(whose, start <> <<bxor(last, 1)>>)
    Stub.keep_run(whose, "short")
    Stub.keep_run(whose, "")
    Runs.keep(%{@run | "value" => 1}, as("alice"))
    Runs.keep(%{@run | "rest" => [nil]}, as("alice"))
    Runs.keep(Map.delete(@run, "code"), as("alice"))

    assert Runs.kept(as("alice")) == [@run]
  end

  test "the key in a file is made once, for its owner only", %{tmp_dir: dir} do
    file = Path.join(dir, "ide-runs.key")

    keys =
      1..8
      |> Enum.map(fn _ -> Task.async(fn -> Runs.file_key(file) end) end)
      |> Task.await_many()

    assert [<<_::binary-size(32)>>] = Enum.uniq(keys)
    assert File.ls!(dir) == ["ide-runs.key"]

    unless match?({:win32, _}, :os.type()),
      do: assert((File.stat!(file).mode &&& 0o777) == 0o600)
  end

  @tag :capture_log
  test "a file that holds no key keeps nothing, and is left as it is", %{tmp_dir: dir} do
    file = Path.join(dir, "ide-runs.key")
    File.write!(file, "short")
    assert Runs.file_key(file) == nil
    assert File.read!(file) == "short"
    assert Runs.file_key(Path.join([dir, "missing", "ide-runs.key"])) == nil
    assert Runs.file_key(nil) == nil
  end
end
