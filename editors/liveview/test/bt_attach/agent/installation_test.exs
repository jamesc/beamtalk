# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.InstallationTest do
  @moduledoc """
  Finding the installed Beamtalk. A shell script stands in for `beamtalk`;
  `runtime_test.exs` uses the real one.
  """
  use ExUnit.Case, async: true

  alias BtAttach.Agent.{Files, Installation, Tool}

  @moduletag :tmp_dir
  @moduletag skip: match?({:win32, _}, :os.type()) and "the stand-in is a sh script"

  @own Mix.Project.config()[:version]

  defp install(dir, opts \\ []) do
    sysroot = Keyword.get(opts, :sysroot, dir)
    bin = Keyword.get(opts, :bin, Path.join(dir, "bin"))
    File.mkdir_p!(bin)

    for name <- ~w(beamtalk-exec beamtalk-mcp), do: File.write!(Path.join(bin, name), "")

    script(Path.join(bin, "beamtalk"), """
    case "$1" in
      --print-sysroot) echo "#{sysroot}" ;;
      --version) echo "beamtalk #{Keyword.get(opts, :version, @own <> "-dev+abc (2026-12-27)")}" ;;
    esac
    """)
  end

  defp script(path, body) do
    File.write!(path, "#!/bin/sh\n" <> body)
    File.chmod!(path, 0o755)
    path
  end

  defp find(beamtalk),
    do: Installation.find(%{"BEAMTALK_CLI_PATH" => beamtalk, "PATH" => "/usr/bin:/bin"})

  defp installed!(dir) do
    beamtalk = install(dir)
    File.mkdir_p!("#{dir}/lib/beamtalk/lib")
    {:ok, found} = find(beamtalk)
    found
  end

  describe "find/1" do
    test "an installation, found on PATH", %{tmp_dir: dir} do
      expected = installed!(dir)

      assert expected.version =~ @own
      assert expected.mcp == Path.join(dir, "bin/beamtalk-mcp")
      assert expected.exec == Path.join(dir, "bin/beamtalk-exec")

      path = "#{dir}/bin:/usr/bin:/bin"
      assert Installation.find(%{"PATH" => path}) == {:ok, expected}

      assert Installation.find(%{"PATH" => path, "BEAMTALK_CLI_PATH" => "beamtalk"}) ==
               {:ok, expected}
    end

    test "a source checkout", %{tmp_dir: dir} do
      beamtalk = install(dir, sysroot: "#{dir}/target", bin: "#{dir}/target/debug")
      assert {:ok, found} = find(beamtalk)
      assert found.exec == "#{dir}/target/debug/beamtalk-exec"
    end

    test "another version is refused, and the sentence says which one to update",
         %{tmp_dir: dir} do
      assert {:error, {:other_version, sentence}} = find(install(dir, version: "0.1.0"))
      assert sentence =~ "needs Beamtalk #{@own}, the version of this IDE"
      assert sentence =~ "is 0.1.0. Update Beamtalk."

      assert {:error, {:other_version, sentence}} = find(install(dir, version: "99.0.0-edge+a"))
      assert sentence =~ "is 99.0.0. Update the IDE."

      assert {:error, {:other_version, sentence}} = find(install(dir, version: "who knows"))
      assert sentence =~ "Install Beamtalk again."
    end

    test "a version manager's warning is not taken for the answer", %{tmp_dir: dir} do
      expected = installed!(dir)
      shim = script("#{dir}/shim", ~s(echo "mise WARN old" >&2; exec "#{dir}/bin/beamtalk" "$@"))

      assert {:ok, found} = find(shim)
      assert {found.version, found.mcp} == {expected.version, expected.mcp}
    end

    test "a program that hangs is given up", %{tmp_dir: dir} do
      hangs = script("#{dir}/hangs", "exec sleep 5")
      assert Tool.run(hangs, [], dir, 100) == {:error, "it did not end within 0 seconds"}
    end

    test "no Beamtalk says what to do", %{tmp_dir: dir} do
      assert {:error, {:not_installed, sentence}} =
               Installation.find(%{"BEAMTALK_CLI_PATH" => "#{dir}/none"})

      assert sentence =~ "Install it, or set BEAMTALK_CLI_PATH"
    end

    test "an incomplete or broken one is named", %{tmp_dir: dir} do
      beamtalk = install(dir)
      File.rm!("#{dir}/bin/beamtalk-mcp")
      assert {:error, {:unusable, sentence}} = find(beamtalk)
      assert sentence =~ "beamtalk-mcp is missing"

      broken = script("#{dir}/broken-beamtalk", "echo no library; exit 3")
      assert {:error, {:unusable, sentence}} = Installation.find(%{"BEAMTALK_CLI_PATH" => broken})
      assert sentence =~ "no library"

      File.chmod!(broken, 0o644)
      assert {:error, {:unusable, _}} = Installation.find(%{"BEAMTALK_CLI_PATH" => broken})
    end
  end

  test "a front built without the agent's code says so", %{tmp_dir: dir} do
    assert {:error, {:no_files, sentence}} = Files.find(dir)
    assert sentence =~ "built without the agent"

    for app <- ~w(beamtalk_runtime beamtalk_stdlib agents) do
      File.mkdir_p!("#{dir}/#{app}/ebin")
      File.write!("#{dir}/#{app}/ebin/#{app}.app", "")
    end

    assert {:ok, %{agents: agents}} = Files.find(dir)
    assert agents == "#{dir}/agents/ebin"
  end

  test "mix.exs pins the version of the agents package that Mix fetched" do
    [version] = Regex.run(~r/tag: "v([^"]+)"/, File.read!("mix.exs"), capture: :all_but_first)
    toml = File.read!("deps/beamtalk_agents/beamtalk.toml")
    assert toml =~ ~s(name = "agents")
    assert toml =~ ~s(version = "#{version}")
  end
end
