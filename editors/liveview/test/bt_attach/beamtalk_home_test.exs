# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.BeamtalkHomeTest do
  @moduledoc """
  Elixir half of the `~/.beamtalk` root-dir conformance corpus (BT-5081); the
  Rust, Erlang and TypeScript halves are named in `BtAttach.BeamtalkHome`.
  """
  use ExUnit.Case, async: true

  alias BtAttach.BeamtalkHome

  @corpus Path.expand(
            "../../../../runtime/apps/beamtalk_runtime/test/fixtures/beamtalk_root_dir_conformance.json",
            __DIR__
          )

  @cases @corpus |> File.read!() |> :json.decode()

  for %{"name" => name, "env" => env, "root" => root, "workspaces" => workspaces} <- @cases do
    test "conformance: #{name}" do
      env = unquote(Macro.escape(env))
      # No fallback home: the fixture's env fully determines the result.
      # The corpus encodes "no result" as JSON null, which `:json` decodes to `:null`.
      assert BeamtalkHome.root_dir(env, fn -> nil end) ==
               if(unquote(root) == :null, do: nil, else: unquote(root))

      assert BeamtalkHome.workspaces_dir(env, fn -> nil end) ==
               if(unquote(workspaces) == :null, do: nil, else: unquote(workspaces))
    end
  end

  test "falls back to the OS home directory when HOME and USERPROFILE are unset" do
    assert BeamtalkHome.root_dir(%{}, fn -> "/os/home" end) == "/os/home/.beamtalk"
  end

  @tag :tmp_dir
  test "a workspace has a directory here only if it runs here", %{tmp_dir: workspaces} do
    dir = Path.join(workspaces, "abc")
    File.mkdir_p!(dir)
    File.write!(Path.join(dir, "metadata.json"), "{}")
    File.write!(Path.join(dir, "cookie"), "secret\n")
    find = &BeamtalkHome.dir_of(:"beamtalk_workspace_abc@#{&1}", workspaces, &2)

    {:ok, this} = :inet.gethostname()
    assert find.("localhost", {:ok, "secret"}) == {:ok, "abc", dir}
    assert find.(this, {:ok, "secret"}) == {:ok, "abc", dir}

    assert find.("elsewhere", {:ok, "secret"}) == :error
    # A tunnel puts another machine's workspace at `localhost`.
    for other <- [{:ok, "other"}, :unset, :empty, {:error, "cookie", :enoent}],
        do: assert(find.("localhost", other) == :error)
  end

  describe "workspace_env/2" do
    setup do
      root = Path.join(System.tmp_dir!(), "bt-home-#{System.unique_integer([:positive])}")
      on_exit(fn -> File.rm_rf!(root) end)
      {:ok, root: root, env: %{"BEAMTALK_HOME" => root}}
    end

    defp make_workspace(root, id, metadata, cookie \\ "s3cret\n") do
      dir = Path.join([root, "workspaces", id])
      File.mkdir_p!(dir)
      File.write!(Path.join(dir, "metadata.json"), metadata)
      File.write!(Path.join(dir, "cookie"), cookie)
    end

    test "resolves a workspace under BEAMTALK_HOME", %{root: root, env: env} do
      make_workspace(root, "ws1", ~s({"node_name": "beamtalk_ws1@localhost", "port": 1}))
      cookie_file = Path.join([root, "workspaces", "ws1", "cookie"])

      assert {:ok, "beamtalk_ws1@localhost", ^cookie_file} =
               BeamtalkHome.workspace_env("ws1", env)
    end

    # BT-5730: bin/server changes directory before the front reads the file,
    # so the path must not depend on the current directory.
    test "the cookie file path is absolute under a relative BEAMTALK_HOME", %{root: root} do
      make_workspace(root, "ws4", ~s({"node_name": "n@localhost"}))
      relative = Path.relative_to(root, File.cwd!(), force: true)
      assert Path.type(relative) == :relative

      assert {:ok, _, cookie_file} =
               BeamtalkHome.workspace_env("ws4", %{"BEAMTALK_HOME" => relative})

      assert Path.type(cookie_file) == :absolute
      assert cookie_file == Path.join([root, "workspaces", "ws4", "cookie"])
    end

    # BT-5730: the front gets the cookie file's path, never the cookie, so an
    # empty file is refused here rather than at the first connect.
    test "an empty cookie file is an error", %{root: root, env: env} do
      make_workspace(root, "ws3", ~s({"node_name": "n@localhost"}), "\n")
      assert {:error, msg} = BeamtalkHome.workspace_env("ws3", env)
      assert msg =~ "is empty"
    end

    test "parses metadata.json as JSON, not with a regex", %{root: root, env: env} do
      # A decoy `node_name` inside a string value fools a line-oriented sed.
      make_workspace(
        root,
        "ws2",
        ~s({"note": "\\"node_name\\": \\"decoy@host\\"", "node_name": "real@localhost"})
      )

      assert {:ok, "real@localhost", _} = BeamtalkHome.workspace_env("ws2", env)
    end

    test "a missing workspace is a clear error", %{env: env} do
      assert {:error, msg} = BeamtalkHome.workspace_env("nope", env)
      assert msg =~ "No workspace 'nope'"
    end

    test "malformed metadata and a missing node_name are errors", %{root: root, env: env} do
      make_workspace(root, "bad", "{not json")
      assert {:error, _} = BeamtalkHome.workspace_env("bad", env)

      make_workspace(root, "nonode", ~s({"port": 1}))
      assert {:error, msg} = BeamtalkHome.workspace_env("nonode", env)
      assert msg =~ "node_name"
    end

    test "an id cannot escape the workspaces directory", %{env: env} do
      assert {:error, _} = BeamtalkHome.workspace_env("../etc", env)
      assert {:error, _} = BeamtalkHome.workspace_env("", env)
    end
  end

  test "bin/server defers to BtAttach.BeamtalkHome instead of re-implementing the rule" do
    script = File.read!(Path.expand("../../rel/overlays/bin/server", __DIR__))
    assert script =~ "BtAttach.BeamtalkHome.print_workspace_env"
    refute script =~ "${HOME}/.beamtalk"
    refute script =~ ~s(sed -n 's/.*"node_name")
  end

  describe "bin/server executed against a stub release (BT-5128)" do
    # A real `bin/bt_attach eval` boots config/runtime.exs, which raises when
    # SECRET_KEY_BASE is unset. The stub reproduces exactly that precondition.
    @stub """
    #!/bin/sh
    if [ -z "${SECRET_KEY_BASE:-}" ]; then
      echo "environment variable SECRET_KEY_BASE is missing" >&2
      exit 1
    fi
    case "$1" in
      eval) printf 'bt_node@host\n/ws/cookie\n' ;;
      start) echo "started node=${BT_WORKSPACE_NODE} cookie_file=${BT_WORKSPACE_COOKIE_FILE} cookie=${BT_WORKSPACE_COOKIE-unset} skb=${SECRET_KEY_BASE}" ;;
    esac
    """

    setup do
      root = Path.join(System.tmp_dir!(), "bt5128-#{System.unique_integer([:positive])}")
      bin = Path.join(root, "bin")
      File.mkdir_p!(bin)
      File.cp!(Path.expand("../../rel/overlays/bin/server", __DIR__), Path.join(bin, "server"))
      File.write!(Path.join(bin, "bt_attach"), @stub)
      File.chmod!(Path.join(bin, "server"), 0o755)
      File.chmod!(Path.join(bin, "bt_attach"), 0o755)
      on_exit(fn -> File.rm_rf!(root) end)
      {:ok, bin: Path.join(bin, "server")}
    end

    test "zero-config `bin/server <id>` generates SECRET_KEY_BASE before the resolving eval",
         %{bin: bin} do
      env = [{"SECRET_KEY_BASE", nil}]
      {out, status} = System.cmd("sh", [bin, "ws1"], env: env, stderr_to_stdout: true)
      assert status == 0, out
      assert out =~ "started node=bt_node@host cookie_file=/ws/cookie cookie=unset skb="
      refute out =~ "skb=\n"
    end

    # BT-5730: `bin/server <id>` hands the front the workspace's cookie file,
    # and an inherited cookie value does not reach it (or its children).
    test "`bin/server <id>` passes a cookie file, never the cookie, in the environment",
         %{bin: bin} do
      {out, 0} =
        System.cmd("sh", [bin, "ws1"],
          env: [{"SECRET_KEY_BASE", "explicit"}, {"BT_WORKSPACE_COOKIE", "inherited"}],
          stderr_to_stdout: true
        )

      assert out =~ "cookie_file=/ws/cookie cookie=unset"
      refute out =~ "inherited"
    end

    test "an explicit SECRET_KEY_BASE is passed through untouched", %{bin: bin} do
      {out, 0} =
        System.cmd("sh", [bin, "ws1"],
          env: [{"SECRET_KEY_BASE", "explicit"}],
          stderr_to_stdout: true
        )

      assert out =~ "skb=explicit"
      refute out =~ "generated an ephemeral"
    end
  end
end
