# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ProjectFile do
  @moduledoc """
  What the file is that the agent's `read_file` or `change_file` names (ADR 0169
  Amendment 6): closed, harmless, one that can run something or steers an agent, or
  `beamtalk.toml`. `BtAttach.Agent.Permission` decides by it.

  The lists are made for Beamtalk projects and can't be set. What isn't on the list of
  harmless files counts as one that can run something, and so does a name that isn't plain.
  The workspace has the last word on which file a path is, and refuses links.
  """

  alias BtAttach.Agent.{ClosedFiles, Guide, Quoted}

  @typedoc """
  `:closed` can hold keys. The two others besides `:harmless` are the special cases of
  `[agent.may]` with these names.
  """
  @type kind :: :closed | :harmless | :running_files | :beamtalk_toml

  @tools ~w(mcp__beamtalk__read_file mcp__beamtalk__change_file)

  @texts ~w(.md .rst .adoc)
  @bare ~w(license notice changelog readme)
  # Texts by name that a build reads.
  @build ~w(cmakelists.txt requirements.txt)
  # In the name of a text, between dots: programs that act for somebody read it as orders.
  @orders ~w(agent agents claude codex gemini qwen warp copilot-instructions instructions
             prompt skill llms conventions)

  @doc """
  The request of Claude Code with the kind of its file under `:file`, which nothing that
  comes from outside can set: its own keys are texts. Without a project there is none.
  """
  @spec mark(map(), Path.t() | nil) :: map()
  def mark(%{"tool_name" => tool, "tool_input" => %{"path" => path}} = request, project)
      when tool in @tools and is_binary(path) and is_binary(project) do
    # A change of a file that can't be told is a question; to read one is refused, as it can
    # be a closed one under another name.
    closed? = tool == "mcp__beamtalk__read_file" and not told?(path)
    Map.put(request, :file, if(closed?, do: :closed, else: kind(path, project)))
  end

  def mark(request, _project), do: request

  @doc "What the file `path` of `project` is."
  @spec kind(String.t(), Path.t(), (-> {:ok, [String.t()]} | :unsure)) :: kind()
  def kind(path, project, brought_in \\ nil) do
    parts = if short?(path) and String.valid?(path), do: parts(path), else: []
    name = Enum.join(parts, "/")

    cond do
      parts == [] or ".." in parts -> :running_files
      ClosedFiles.closed_path?(project, name, ClosedFiles.patterns()) -> :closed
      fold(List.last(parts)) == "beamtalk.toml" -> :beamtalk_toml
      not plain?(path, parts) -> :running_files
      not harmless?(Enum.map(parts, &fold/1)) -> :running_files
      true -> unless_brought_in(name, brought_in || fn -> look(project, name) end)
    end
  end

  @doc """
  Whether the file `path` of `project` may go into a commit of the agent's: what it may not read
  it can't publish either. One whose name can't be told may be such a file.
  """
  @spec open?(String.t(), Path.t() | nil) :: boolean()
  def open?(path, project) do
    is_binary(project) and told?(path) and
      not ClosedFiles.closed_path?(
        project,
        path |> parts() |> Enum.join("/"),
        ClosedFiles.patterns()
      )
  end

  # The limits of the workspace. The patterns are compared with each folder on the way.
  defp short?(path),
    do: byte_size(path) <= 1000 and length(:binary.matches(path, "/")) < 30

  defp told?(path) do
    parts = if short?(path) and String.valid?(path), do: parts(path), else: []
    parts != [] and ".." not in parts and plain?(path, parts)
  end

  # Not one that a system reads in another way: Windows drops a dot or a space at the end of
  # a name, and has short names with a `~`.
  defp plain?(path, parts),
    do:
      Quoted.plain_name?(path) and not (path =~ ~r/[\\:~]/) and
        not Enum.any?(parts, &String.ends_with?(&1, [".", " "]))

  defp parts(path), do: path |> String.split("/") |> Enum.reject(&(&1 in ["", "."]))

  # One name for the file system of macOS and Windows, and for the workspace, which folds
  # names in the same way.
  defp fold(name) do
    nfkc = &:unicode.characters_to_nfkc_binary/1
    name |> nfkc.() |> :string.casefold() |> nfkc.()
  end

  defp harmless?(parts) do
    name = List.last(parts)

    not Enum.any?(parts, &String.starts_with?(&1, ".")) and
      (name in @bare or text?(name) or fixture?(parts, name))
  end

  defp text?(name),
    do: Path.extname(name) in @texts and not Enum.any?(String.split(name, "."), &(&1 in @orders))

  defp fixture?(parts, name),
    do:
      Path.extname(name) == ".txt" and name not in @build and
        List.starts_with?(parts, ["test", "fixtures"])

  # Behind an `@` in an `AGENTS.md`, any text steers the agent.
  defp unless_brought_in(name, brought_in) do
    case brought_in.() do
      {:ok, names} ->
        if fold(name) in Enum.map(names, &fold/1), do: :running_files, else: :harmless

      :unsure ->
        :running_files
    end
  end

  defp look(project, name) do
    Guide.in_time(fn ->
      case Guide.link_leads_to?(project, name) do
        true -> {:ok, [name]}
        false -> Guide.brought_in(project, name)
        :unsure -> :unsure
      end
    end)
  end
end
