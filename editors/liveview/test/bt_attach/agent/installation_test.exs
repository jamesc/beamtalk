# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.InstallationTest do
  @moduledoc """
  Finding the installed Beamtalk and compiling the pinned `agents` source with it.
  A shell script stands in for `beamtalk`; `runtime_test.exs` uses the real one.
  """
  use ExUnit.Case, async: true

  alias BtAttach.Agent.{Installation, Package, Tool}

  @moduletag :tmp_dir
  @moduletag skip: match?({:win32, _}, :os.type()) and "the stand-in is a sh script"

  # A stand-in `beamtalk` whose `build` counts its runs in `builds`.
  defp install(dir, opts \\ []) do
    sysroot = Keyword.get(opts, :sysroot, dir)
    bin = Keyword.get(opts, :bin, Path.join(dir, "bin"))
    File.mkdir_p!(bin)

    for name <- ~w(beamtalk-exec beamtalk-mcp), do: File.write!(Path.join(bin, name), "")

    script(Path.join(bin, "beamtalk"), """
    case "$1" in
      --print-sysroot) echo "#{sysroot}" ;;
      --version) echo "beamtalk 9.9.9" ;;
      build)
        echo run >> "#{dir}/builds"
        env > "#{dir}/env"
        if [ -e "#{dir}/broken" ]; then echo "error: too old for this"; exit 1; fi
        mkdir -p _build/dev/ebin && ls src > _build/dev/ebin/agents.app ;;
    esac
    """)
  end

  defp script(path, body) do
    File.write!(path, "#!/bin/sh\n" <> body)
    File.chmod!(path, 0o755)
    path
  end

  defp ebins(lib, apps), do: for(app <- apps, do: Path.join([lib, app, "ebin"]))

  defp installed!(dir) do
    beamtalk = install(dir)

    Enum.each(
      ebins("#{dir}/lib/beamtalk/lib", ~w(beamtalk_runtime beamtalk_stdlib)),
      &File.mkdir_p!/1
    )

    {:ok, found} =
      Installation.find(%{"BEAMTALK_CLI_PATH" => beamtalk, "PATH" => "/usr/bin:/bin"})

    found
  end

  describe "find/1" do
    test "an installation, found on PATH", %{tmp_dir: dir} do
      expected = installed!(dir)

      assert expected.version == "beamtalk 9.9.9"
      assert expected.mcp == Path.join(dir, "bin/beamtalk-mcp")
      assert expected.exec == Path.join(dir, "bin/beamtalk-exec")

      assert expected.ebins ==
               ebins("#{dir}/lib/beamtalk/lib", ~w(beamtalk_runtime beamtalk_stdlib))

      assert Installation.find(%{"PATH" => "#{dir}/bin:/usr/bin:/bin"}) == {:ok, expected}
    end

    test "a source checkout", %{tmp_dir: dir} do
      beamtalk = install(dir, sysroot: "#{dir}/target", bin: "#{dir}/target/debug")
      built = ebins("#{dir}/runtime/_build/default/lib", ~w(beamtalk_runtime beamtalk_stdlib))
      classes = "#{dir}/runtime/apps/beamtalk_stdlib/ebin"
      Enum.each([classes | built], &File.mkdir_p!/1)

      assert {:ok, found} =
               Installation.find(%{"BEAMTALK_CLI_PATH" => beamtalk, "PATH" => "/usr/bin:/bin"})

      assert found.ebins == [classes | built]
      assert found.exec == "#{dir}/target/debug/beamtalk-exec"
    end

    test "a version manager's warning is not taken for the answer", %{tmp_dir: dir} do
      expected = installed!(dir)
      shim = script("#{dir}/shim", ~s(echo "mise WARN old" >&2; exec "#{dir}/bin/beamtalk" "$@"))

      assert {:ok, found} =
               Installation.find(%{"BEAMTALK_CLI_PATH" => shim, "PATH" => "/usr/bin:/bin"})

      assert {found.version, found.ebins} == {expected.version, expected.ebins}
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
      env = %{"BEAMTALK_CLI_PATH" => install(dir), "PATH" => "/usr/bin:/bin"}
      assert {:error, {:unusable, sentence}} = Installation.find(env)
      assert sentence =~ "apps/beamtalk_stdlib/ebin is missing"

      broken = script("#{dir}/broken-beamtalk", "echo no library; exit 3")
      assert {:error, {:unusable, sentence}} = Installation.find(%{"BEAMTALK_CLI_PATH" => broken})
      assert sentence =~ "no library"

      File.chmod!(broken, 0o644)
      assert {:error, {:unusable, _}} = Installation.find(%{"BEAMTALK_CLI_PATH" => broken})
    end
  end

  describe "Package.ebin/2" do
    setup %{tmp_dir: dir} do
      source = Path.join(dir, "source")
      File.mkdir_p!(Path.join(source, "src"))
      File.mkdir_p!(Path.join(source, "test"))
      File.write!(Path.join(source, "beamtalk.toml"), "[package]")
      File.write!(Path.join(source, "src/a.bt"), "a")
      File.write!(Path.join(source, "test/a_test.bt"), "t")
      {:ok, installed: installed!(dir), opts: [source: source, home: Path.join(dir, "home")]}
    end

    defp builds(dir), do: length(String.split(File.read!("#{dir}/builds")))

    test "compiles once, and again for other source or another beamtalk",
         %{tmp_dir: dir, installed: installed, opts: opts} do
      assert {:ok, ebin} = Package.ebin(installed, opts)
      assert File.read!(Path.join(ebin, "agents.app")) == "a.bt\n"
      assert Package.ebin(installed, opts) == {:ok, ebin}
      assert builds(dir) == 1

      # Nothing half-built is left, and none of the front's environment got in.
      assert Path.wildcard("#{opts[:home]}/cache/ide-agent/tmp-*") == []
      refute File.read!("#{dir}/env") =~ "MIX_"

      File.write!(Path.join(opts[:source], "src/a.bt"), "b")
      assert {:ok, other} = Package.ebin(installed, opts)
      assert other != ebin

      File.touch!(installed.beamtalk, 1_000_000_000)
      assert {:ok, _} = Package.ebin(installed, opts)
      assert builds(dir) == 3
    end

    test "a damaged result is compiled again", %{installed: installed, opts: opts} do
      assert {:ok, ebin} = Package.ebin(installed, opts)
      File.rm!(Path.join(ebin, "agents.app"))
      assert Package.ebin(installed, opts) == {:ok, ebin}
      assert File.regular?(Path.join(ebin, "agents.app"))
    end

    test "removes what has been unused for a week", %{installed: installed, opts: opts} do
      old = "#{opts[:home]}/cache/ide-agent/agents-old"
      File.mkdir_p!(old)
      File.touch!(old, System.os_time(:second) - 8 * 24 * 3600)
      File.mkdir_p!("#{opts[:home]}/cache/ide-agent/agents-recent")

      assert {:ok, _} = Package.ebin(installed, opts)
      refute File.exists?(old)
      assert File.exists?("#{opts[:home]}/cache/ide-agent/agents-recent")
    end

    test "a failed build says why, and is tried again",
         %{tmp_dir: dir, installed: installed, opts: opts} do
      File.write!("#{dir}/broken", "")
      assert {:error, {:build_failed, sentence}} = Package.ebin(installed, opts)
      assert sentence =~ "beamtalk 9.9.9"
      assert sentence =~ "too old for this"

      File.rm!("#{dir}/broken")
      assert {:ok, _} = Package.ebin(installed, opts)
    end

    test "no source and no home are errors, not crashes",
         %{tmp_dir: dir, installed: installed, opts: opts} do
      assert {:error, {:no_source, _}} =
               Package.ebin(installed, Keyword.put(opts, :source, "#{dir}/none"))

      gone = %{installed | beamtalk: "#{dir}/none"}
      assert {:error, {:build_failed, _}} = Package.ebin(gone, opts)

      assert {:error, {:no_home, _}} = Package.ebin(installed, Keyword.put(opts, :home, nil))
    end

    test "the pinned source is there, and is the version mix.exs names" do
      source = Package.source_dir()
      assert File.read!(Path.join(source, "beamtalk.toml")) =~ ~s(name = "agents")
      [version] = Regex.run(~r/tag: "v([^"]+)"/, File.read!("mix.exs"), capture: :all_but_first)
      assert File.read!(Path.join(source, "beamtalk.toml")) =~ ~s(version = "#{version}")
    end
  end
end
