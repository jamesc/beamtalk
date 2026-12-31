# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ProjectFileTest do
  @moduledoc "Which files the agent changes like any other (ADR 0169 Amendment 6, BT-7490)."
  use ExUnit.Case, async: true

  alias BtAttach.Agent.ProjectFile

  @moduletag :tmp_dir

  defp write(root, name, text) do
    path = Path.join(root, name)
    File.mkdir_p!(Path.dirname(path))
    File.write!(path, text)
  end

  test "texts that nothing runs", %{tmp_dir: dir} do
    for path <-
          ~w(README.md docs/guide.md docs/Guide.MD a.rst a.adoc LICENSE docs/NOTICE
                   changelog ./docs//guide.md test/fixtures/a.txt test/fixtures/x/a.txt) ++
            ["docs/über uns.md"],
        do: assert(ProjectFile.kind(path, dir) == :harmless, path)
  end

  test "whatever can run something or steer an agent", %{tmp_dir: dir} do
    for path <-
          ~w(AGENTS.md agents.md docs/AGENTS.md CLAUDE.md CLAUDE.local.md AGENTS.override.md
                   GEMINI.md SKILL.md docs/x.prompt.md a.instructions.md llms.md
                   .github/workflows/ci.md .claude/notes.md docs/.hidden.md
                   Makefile Justfile build.sh a.txt docs/a.txt data.json package.json README.md.sh
                   test/fixtures/CMakeLists.txt test/fixtures/requirements.txt
                   other/test/fixtures/a.txt test/fixtures/a.json LICENSE.sh
                   docs/../Makefile docs/../README.md ../README.md / . ~/README.md) ++
            [
              "",
              "README.md ",
              "README.md.",
              "docs./a.md",
              "a\\b.md",
              "a.md:x",
              "CLA\u200DUDE.md",
              "ＡＧＥＮＴＳ.md",
              "\u017Fkill.md",
              "a\nb.md",
              <<"a", 0xFF, ".md">>
            ],
        do: assert(ProjectFile.kind(path, dir) == :running_files, inspect(path))
  end

  test "a path that can't be told is not read", %{tmp_dir: dir} do
    of = fn tool, path ->
      %{"tool_name" => "mcp__beamtalk__" <> tool, "tool_input" => %{"path" => path}}
      |> ProjectFile.mark(dir)
      |> Map.fetch!(:file)
    end

    deep = String.duplicate("d/", 4000) <> "a.md"

    for path <- ["SECRET~1/x.txt", "a/../b.md", "a.md:x", "a\\b", "", "READ\u3164ME.md", deep] do
      assert of.("read_file", path) == :closed, inspect(path)
      assert of.("change_file", path) == :running_files, inspect(path)
    end

    assert of.("read_file", "build.sh") == :running_files
  end

  test "the project's own settings", %{tmp_dir: dir} do
    for path <- ~w(beamtalk.toml BEAMTALK.TOML ./beamtalk.toml packages/a/beamtalk.toml),
        do: assert(ProjectFile.kind(path, dir) == :beamtalk_toml, path)

    assert ProjectFile.kind("beamtalk.toml.md", dir) == :harmless
  end

  test "what can hold keys", %{tmp_dir: dir} do
    for path <- ~w(.env config/.ENV server.pem keys.pem/readme.md),
        do: assert(ProjectFile.kind(path, dir) == :closed, path)
  end

  test "what a text for agents brings in", %{tmp_dir: dir} do
    write(dir, "AGENTS.md", "See @docs/rules.md and @docs/not-there.md, or `@docs/code.md`.")
    write(dir, "CLAUDE.md", "@#{Path.join(dir, "docs/whole.md")}\n")
    write(dir, "docs/rules.md", "@more/deep.md")
    for name <- ~w(docs/more/deep.md docs/code.md), do: write(dir, name, "Text.")

    # Also a name in code: programs differ in what they take for that.
    for path <- ~w(docs/rules.md docs/RULES.md docs/not-there.md docs/whole.md docs/more/deep.md
                   docs/code.md),
        do: assert(ProjectFile.kind(path, dir) == :running_files, path)

    assert ProjectFile.kind("docs/other.md", dir) == :harmless
  end

  test "through a link, it is the file that the link leads to", %{tmp_dir: dir} do
    write(dir, "docs/rules.md", "Text.")
    write(dir, "AGENTS.md", "@short/rules.md")
    File.ln_s!("docs", Path.join(dir, "short"))
    assert ProjectFile.kind("docs/rules.md", dir) == :running_files
  end

  test "what a link in a dot-folder leads to is read there, too", %{tmp_dir: dir} do
    for path <- ~w(tools/commands/deploy.md tools/skill.md docs/a.md sub/x/b.md),
        do: write(dir, path, "Text.")

    for path <- ~w(.claude/skills/one sub/.agents), do: File.mkdir_p!(Path.join(dir, path))
    File.ln_s!("../tools/commands", Path.join(dir, ".claude/commands"))
    File.ln_s!("../../../tools/skill.md", Path.join(dir, ".claude/skills/one/SKILL.md"))
    File.ln_s!("../x", Path.join(dir, "sub/.agents/rules"))

    for path <- ~w(tools/commands/deploy.md tools/commands/new.md tools/Commands/new.md
                   tools/skill.md sub/x/b.md),
        do: assert(ProjectFile.kind(path, dir) == :running_files, path)

    for path <- ~w(docs/a.md tools/other.md),
        do: assert(ProjectFile.kind(path, dir) == :harmless, path)

    # More than is looked at.
    for n <- 1..2_001, do: write(dir, ".cache/#{n}", "")
    assert ProjectFile.kind("docs/a.md", dir) == :running_files
  end

  test "when that can't be said, no text is harmless", %{tmp_dir: dir} do
    assert ProjectFile.kind("README.md", dir, fn -> :unsure end) == :running_files

    write(dir, "AGENTS.md", String.duplicate("Long.\n", 400_000))
    assert ProjectFile.kind("README.md", dir) == :running_files
  end

  test "only the front says it, and only for these tools", %{tmp_dir: dir} do
    request = fn tool, input ->
      %{"tool_name" => "mcp__beamtalk__" <> tool, "tool_input" => input, "file" => "harmless"}
    end

    asked = request.("change_file", %{"path" => "Makefile"})
    assert ProjectFile.mark(asked, dir) == Map.put(asked, :file, :running_files)

    for {request, project} <- [
          {request.("change_file", %{"path" => 1}), dir},
          {request.("change_file", nil), dir},
          {request.("save_method", %{"path" => "README.md"}), dir},
          {asked, nil}
        ],
        do: assert(ProjectFile.mark(request, project) == request)
  end
end
