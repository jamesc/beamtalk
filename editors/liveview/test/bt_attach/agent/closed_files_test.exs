# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ClosedFilesTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.{ClosedFiles, Quoted}

  # Reads the rules as `git` reads a `.gitignore`, which is the form that Claude Code's
  # documentation names. That Claude Code itself keeps to them is not shown here.
  @tag :tmp_dir
  test "which files are closed", %{tmp_dir: dir} do
    {:ok, rules} = ClosedFiles.rules(["secrets/**"])
    lines = Enum.map(rules, &(Regex.run(~r/\ARead\((.+)\)\z/, &1) |> List.last()))
    {_, 0} = System.cmd("git", ["init", "-q", dir])
    File.write!(Path.join(dir, ".gitignore"), Enum.join(lines, "\n"))

    closed? = fn path ->
      {_, status} = System.cmd("git", ["check-ignore", "-q", "--no-index", path], cd: dir)
      status == 0
    end

    for name <-
          ~w(.env .env.local .env.production prod.env prod.env.local .envrc server.pem server.key a.p12 a.pfx id_rsa
                   id_ed25519 .netrc .npmrc .pypirc .git-credentials),
        path <- [name, "deep/down/" <> name],
        do: assert(closed?.(path), path)

    assert closed?.("secrets/a/b.txt")

    for path <-
          ~w(.env.example deep/.env.sample .env.template prod.env.example id_rsa.pub src/env.bt
                   src/key.bt beamtalk.toml),
        do: refute(closed?.(path), path)
  end

  # The workspace refuses the same files for everybody (`beamtalk_workspace_text_files`).
  @conformance Path.expand(
                 "../../../../../tests/conformance/closed_files_conformance.json",
                 __DIR__
               )
  @external_resource @conformance

  test "the same files as in the workspace" do
    shared = @conformance |> File.read!() |> Jason.decode!()
    assert ClosedFiles.rules([]) == {:ok, Enum.map(shared["patterns"], &"Read(#{&1})")}

    patterns = ClosedFiles.patterns([])
    closed? = &ClosedFiles.closed_path?("/project", &1, patterns)
    assert Enum.reject(shared["closed"], closed?) == []
    assert Enum.filter(shared["open"], closed?) == []

    # And the same characters that don't show. A line break and a tab are none in a text.
    hidden = Enum.flat_map(shared["hidden"], fn [first, last] -> first..last end)
    chars = Enum.concat([0..0xD7FF, 0xE000..0x1FFFF, 0xDFF00..0xE10FF])
    shown? = &(Quoted.visible(<<&1::utf8>>) == <<&1::utf8>>)
    assert Enum.reject(chars, shown?) == hidden -- [?\t, ?\n]
    refute Enum.any?(hidden, &Quoted.plain_name?(<<"a", &1::utf8, ".md">>))
  end

  test "a person can close more, and nothing else" do
    {:ok, always} = ClosedFiles.rules(nil)
    assert ClosedFiles.rules([]) == {:ok, always}
    assert {:ok, rules} = ClosedFiles.rules(["my keys/*", "x"])
    assert rules == always ++ ["Read(my keys/*)", "Read(x)"]

    assert {:error, "The agent's deny_read has to be a list" <> _} = ClosedFiles.rules("*.db")

    for bad <- ["", " ", "a,b", "a)", "(a", "a\nb", "!.env", " !.env", " a", "#a", "a ", 1],
        do: assert({:error, "The agent's deny_read can't have" <> _} = ClosedFiles.rules([bad]))
  end

  test "the agent is told what it can't see" do
    {:ok, always} = ClosedFiles.rules(nil)
    assert ClosedFiles.about(always) =~ "such as `.npmrc`. If a question"
    {:ok, rules} = ClosedFiles.rules(["my keys/*", "x"])
    assert ClosedFiles.about(rules) =~ "such as `.npmrc`, and my keys/*, x. If a question"
  end

  test "which errors are a refusal by a rule" do
    assert ClosedFiles.refused?(
             "File is in a directory that is denied by your permission settings."
           )

    assert ClosedFiles.refused?("File is covered by a Read deny rule in your permission settings")
    refute ClosedFiles.refused?("EACCES: permission denied, open 'x'")
    refute ClosedFiles.refused?("File does not exist.")
  end
end
