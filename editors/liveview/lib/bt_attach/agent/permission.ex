# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Permission do
  @moduledoc """
  What the front answers when Claude Code asks if it may use a tool (ADR 0169
  Decision 3). The agent is started the same way in both modes, and everything that is
  not a read in its project reaches this module.

  | | `:ask` | `:auto` | `:wary` |
  |---|---|---|---|
  | a tool of `beamtalk-mcp` that only reads | yes | yes | yes |
  | any other tool of `beamtalk-mcp` | the person decides | yes | the person decides |
  | `Read`, `Grep`, `Glob`, which ask only for files outside the project | no | no | no |
  | a tool of a server that the person named (`BtAttach.Agent.Servers`), marked as reading | the person decides | yes | yes |
  | any other tool of such a server | the person decides | the person decides | the person decides |
  | the tools for the agent's own to-do list | yes | yes | yes |
  | `ToolSearch`, if the person named a server: it only reads descriptions of tools | yes | yes | yes |
  | everything else, which it should not have | no | no | no |

  Such a server brings in what others wrote, and that can mislead the agent. Once one was
  used, `:auto` is `:wary` for the rest of the conversation (Amendment 1). The mark is the
  server's own word, which nobody checks.

  A call with an input that its tool doesn't have is refused in both modes: the tool would
  ignore it, and a question could show something else than what is done.

  Which tools only read says `beamtalk-mcp` itself (`Installation.reading_tools/1`).
  Two of these tools change what isn't code: `change_class_comment` and `change_file`. For
  them, `[agent.may]` / `files` in `ide.toml` says `"allow"` (no question in `:ask` either),
  `"off"` (refused in both modes), or `"ask"`, which is what the table says. A value or a
  file that can't be read asks in both modes, as it could say `"off"`.

  Two kinds of files are special (`BtAttach.Agent.ProjectFile`, Amendment 6), each with a
  key of its own there: `beamtalk_toml`, and `running_files` for what can run something or
  steers an agent. They ask in both modes, and `files = "allow"` changes nothing about that.
  With `"allow"` for the special one it is like any other file, and with `"off"` only it is
  refused.

  `read_file` is allowed without a question, like Claude Code's own `Read`, which has the
  same files closed. It is no reading tool of `beamtalk-mcp`, as it needs the access that
  changes take.

  This is consent and no wall: code that was allowed can do whatever the person can.
  """

  alias BtAttach.Agent.{Claude, Servers, Todo, Tools}

  @prefix "mcp__beamtalk__"

  # Tools that edit, load, test or undo, for the wording of a question only. What they
  # change or test can run code later. A tool that is not here counts as running code.
  @known ~w(save_method try_method save_class remove_method remove_class rename_class
            rename_method reload_class load_file load_project unload test interrupt
            enable_tracing disable_tracing enable_stats disable_stats supervision_tree
            change_class_comment change_file)

  # The tools that a key of `[agent.may]` is about, and the special cases with keys of
  # their own.
  @rights %{"change_class_comment" => "files", "change_file" => "files"}
  @special ~w(beamtalk_toml running_files)a
  @closed "Files that can hold keys are closed to you. Go on without this one."
  @off "The person turned this off in the settings. Go on without it."

  @outside "Only files of this project can be read here. Go on without this one."
  @not_offered "The IDE doesn't offer this tool. Use those of the `beamtalk` server."

  # They write a list of Claude Code's own, and nothing of the project.
  @list_tools Todo.tools()
  @tool_search Claude.tool_search()

  @type mode :: :ask | :auto
  @type rule :: mode() | :wary

  @typedoc """
  What *allow this kind* covers: one tool, or everything that runs code. A tool of one of
  the person's servers has its full name here, `mcp__<server>__<tool>`.
  """
  @type kind :: :code | String.t()

  @typedoc """
  What Claude Code asks, as `agents` hands it over, and what `ProjectFile.mark/2` found
  about its file.
  """
  @type request :: %{(String.t() | :file) => term()}

  @doc """
  The answer, or `{:ask, kind}`: the person has to decide. `reading` are the tools of
  `beamtalk-mcp` that only read, `servers` the names of the person's own servers, and `may`
  the values of `[agent.may]` (`BtAttach.IdeConfig.agent_rights/1`).
  """
  @spec decide(request(), rule(), MapSet.t(kind()), [String.t()], [String.t()], map()) ::
          :allow | {:deny, String.t()} | {:ask, kind()}
  def decide(request, mode, allowed, reading, servers \\ [], may \\ %{})

  def decide(%{"tool_name" => @prefix <> tool} = request, mode, allowed, _reading, _servers, may)
      when tool in ~w(read_file change_file) do
    input = request["tool_input"] || %{}
    # When it isn't known what the file is, it is the strictest.
    file = Map.get(request, :file, if(tool == "read_file", do: :closed, else: :running_files))
    asks? = file in @special and may[to_string(file)] != :allow
    kind = if asks?, do: to_string(file), else: tool

    cond do
      not is_map(input) -> {:deny, "The input of `#{tool}` has to be an object."}
      (unknown = Tools.unknown(tool, input)) != [] -> {:deny, no_input(tool, unknown)}
      file == :closed -> {:deny, @closed}
      tool == "read_file" -> :allow
      off?(tool, file, may) -> {:deny, @off}
      asks? -> {:ask, kind}
      MapSet.member?(allowed, kind) -> :allow
      may["files"] == :unknown -> {:ask, kind}
      mode == :auto or may["files"] == :allow -> :allow
      true -> {:ask, kind}
    end
  end

  def decide(%{"tool_name" => @prefix <> tool} = request, mode, allowed, reading, _servers, may) do
    input = request["tool_input"] || %{}
    kind = kind(tool, input)

    cond do
      tool in reading -> :allow
      not is_map(input) -> {:deny, "The input of `#{tool}` has to be an object."}
      (unknown = Tools.unknown(tool, input)) != [] -> {:deny, no_input(tool, unknown)}
      may[@rights[tool]] == :off -> {:deny, @off}
      MapSet.member?(allowed, kind) -> :allow
      may[@rights[tool]] == :unknown -> {:ask, kind}
      mode == :auto or may[@rights[tool]] == :allow -> :allow
      true -> {:ask, kind}
    end
  end

  def decide(%{"tool_name" => tool}, _mode, _allowed, _reading, _servers, _may)
      when tool in ~w(Read Grep Glob) do
    {:deny, @outside}
  end

  def decide(%{"tool_name" => tool}, _mode, _allowed, _reading, _servers, _may)
      when tool in @list_tools,
      do: :allow

  def decide(%{"tool_name" => @tool_search}, _mode, _allowed, _reading, [_ | _], _may),
    do: :allow

  def decide(%{"tool_name" => name} = request, mode, allowed, _reading, servers, _may) do
    with {server, _tool} <- Servers.tool(name),
         true <- server in servers do
      cond do
        not is_map(request["tool_input"] || %{}) -> {:deny, "The input has to be an object."}
        MapSet.member?(allowed, name) -> :allow
        mode in [:auto, :wary] and reads?(request) -> :allow
        true -> {:ask, name}
      end
    else
      _ -> {:deny, @not_offered}
    end
  end

  @doc "Whether the person turned off, in `may`, this tool or this kind of `file`."
  @spec off?(String.t(), atom(), map()) :: boolean()
  def off?(tool, file, may),
    do: :off in [may[@rights[tool]], file in @special && may[to_string(file)]]

  @doc "Whether this kind is only ever allowed once: a yes to one file says nothing of others."
  @spec once?(kind()) :: boolean()
  def once?(kind), do: kind in Enum.map(@special, &to_string/1)

  @doc "The answer to a question about what was turned off since it was asked."
  @spec turned_off() :: {:deny, String.t()}
  def turned_off, do: {:deny, @off}

  # Whether the server of a tool says that it only reads. Without a word it doesn't.
  defp reads?(request), do: request["read_only"] == true

  defp no_input(tool, unknown) do
    known = Enum.map_join(Tools.inputs()[tool], ", ", &"`#{&1}`")

    "Nothing was done: `#{tool}` has no input #{Enum.map_join(unknown, ", ", &inspect/1)}. " <>
      if(known == "", do: "It takes none.", else: "It takes #{known}.")
  end

  # `if_absent` is code that runs when there is no such method.
  defp kind("remove_method", %{"if_absent" => code}) when code not in [nil, ""], do: :code
  defp kind(tool, _input) when tool in @known, do: tool
  defp kind(_tool, _input), do: :code

  @no "The person said no to this. Don't try the same in another way."

  @doc """
  Whether a step failed because the person said no, or the front did. A call with a wrong
  input is not among them: that is the agent's mistake, which it can put right.
  """
  @spec refused?(String.t()) :: boolean()
  def refused?(result),
    do: String.starts_with?(result, [@no, @outside, @not_offered, @off, @closed])

  @doc "What the agent reads when the person said no, with their sentence if there is one."
  @spec refusal(String.t() | nil) :: String.t()
  def refusal(sentence) do
    @no <>
      case String.trim(sentence || "") do
        "" -> " Say what you need it for, or go on without it."
        said -> " They say: " <> said
      end
  end
end
