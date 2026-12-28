# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Servers do
  @moduledoc """
  The person's own MCP servers for the agent (ADR 0169 Amendment 1, BT-7343):

      # ide.toml
      [agent]
      mcp = ["linear", "github"]

  A name is the one that the server has in the person's own Claude Code. The definition is
  read from the file that `claude mcp add` writes, and only that of a named server. A
  project's `.mcp.json` is never read.

  A definition can hold a key, in its `headers` or in its address. It is kept in a
  function, so that no log and no crash report of this node shows it, and `hide/2` takes
  the keys out of what others write.
  """

  alias BtAttach.Agent.Target
  alias BtAttach.IdeConfig

  @enforce_keys [:definitions]
  defstruct [:definitions, addresses: %{}, refused: []]

  @typedoc """
  `definitions` gives what Claude Code gets, by name. `addresses` has the scheme and the host
  of each, `refused` a sentence for each name that is left out.
  """
  @type t :: %__MODULE__{
          definitions: (-> %{String.t() => map()}),
          addresses: %{String.t() => String.t()},
          refused: [{String.t(), String.t()}]
        }

  # Claude Code skips a server of its own that is named like one of its built-in ones.
  @reserved ~w(beamtalk workspace claude-in-chrome computer-use claude-artifacts anthropic-skills)

  @types ~w(http streamable-http sse)

  # What a remote server needs. A field that Claude Code learns later doesn't come along
  # unseen: `headersHelper`, for one, is a command.
  @fields ~w(type url headers oauth timeout)

  @doc "No server besides the workspace's."
  @spec none() :: t()
  def none, do: %__MODULE__{definitions: fn -> %{} end}

  @doc "Those that `ide.toml` names now, for the project of this front's workspace."
  @spec configured() :: t()
  def configured do
    case IdeConfig.agent_mcp() do
      none when none in [nil, []] ->
        none()

      names ->
        # Without a project the agent doesn't start, and says so itself.
        case Target.find() do
          {:ok, target} -> read(names, target.project)
          _ -> none()
        end
    end
  end

  @doc "The servers `names` as they are set up for `project`, in the person's own settings."
  @spec read(term(), String.t(), map()) :: t()
  def read(names, project, env \\ System.get_env()) do
    if is_list(names) and Enum.all?(names, &is_binary/1) do
      settings = settings(env)
      found = for name <- Enum.uniq(names), do: {name, definition(name, settings, project)}
      definitions = for {name, {:ok, definition}} <- found, into: %{}, do: {name, definition}

      %__MODULE__{
        definitions: fn -> definitions end,
        addresses: Map.new(definitions, fn {name, %{"url" => url}} -> {name, address(url)} end),
        refused: for({name, {:error, why}} <- found, do: {name, why})
      }
    else
      why = "The agent's `mcp` in ide.toml has to be a list of names, like [\"linear\"]."
      %{none() | refused: [{"mcp", why}]}
    end
  end

  defp settings(env) do
    home =
      Enum.find(
        [env["CLAUDE_CONFIG_DIR"], env["HOME"], env["USERPROFILE"]],
        &(&1 not in [nil, ""])
      )

    # Not a word of the file in an error: it holds more than the servers.
    with true <- is_binary(home),
         {:ok, json} <- File.read(Path.join(home, ".claude.json")),
         {:ok, %{} = settings} <- Jason.decode(json) do
      settings
    else
      {:error, :enoent} -> %{}
      _ -> :unreadable
    end
  end

  defp definition(name, settings, project) do
    cond do
      not name?(name) ->
        {:error,
         "#{inspect(name)} can't be used as the name of a server here. A name has letters, digits, " <>
           "`-` and single `_`, and isn't one that Claude Code or the IDE uses itself."}

      settings == :unreadable ->
        {:error,
         "#{name} was left out: the IDE can't read Claude Code's settings (.claude.json)."}

      true ->
        projects = get(settings, "projects")
        own = for dir <- [project, repository(project)], do: get(get(projects, dir), "mcpServers")

        case Enum.find_value(own ++ [get(settings, "mcpServers")], &get(&1, name)) do
          nil ->
            {:error,
             "#{name} was left out: your Claude Code has no server of this name for this project. " <>
               "Add it with `claude mcp add`; one from a project's .mcp.json or from " <>
               "your claude.ai account doesn't count."}

          definition ->
            usable(name, definition)
        end
    end
  end

  # A project can be a folder of a repository, and Claude Code may file what was added there
  # under the root.
  defp repository(dir) do
    cond do
      File.exists?(Path.join(dir, ".git")) -> dir
      Path.dirname(dir) == dir -> nil
      true -> repository(Path.dirname(dir))
    end
  end

  defp get(%{} = map, key), do: map[key]
  defp get(_other, _key), do: nil

  # `mcp__<server>__<tool>` is a tool's name, so a `__` could make one server look like another.
  defp name?(name) do
    name =~ ~r/\A[A-Za-z0-9-]+(_[A-Za-z0-9-]+)*\z/ and String.downcase(name) not in @reserved
  end

  defp usable(name, %{"type" => type, "url" => url} = definition)
       when type in @types and is_binary(url) do
    kept = Map.take(definition, @fields)

    cond do
      is_map_key(definition, "headersHelper") ->
        {:error,
         "#{name} was left out: it gets its key from a command (headersHelper), which the IDE doesn't run."}

      Enum.any?(texts(kept), &String.contains?(&1, "${")) ->
        {:error,
         "#{name} was left out: its settings have a variable (`${…}`), which the IDE doesn't fill in."}

      address(url) == nil ->
        {:error, "#{name} was left out: its address has to begin with https://."}

      here?(URI.parse(url).host) ->
        {:error,
         "#{name} was left out: it is on this machine, and only remote servers can be used."}

      true ->
        {:ok, kept}
    end
  end

  defp usable(name, _definition) do
    {:error,
     "#{name} was left out: only remote servers (http or sse) can be used here, and none that is a " <>
       "program on this machine."}
  end

  defp texts(value) when is_binary(value), do: [value]
  defp texts(value) when is_list(value), do: Enum.flat_map(value, &texts/1)
  defp texts(%{} = value), do: Enum.flat_map(value, fn {k, v} -> texts(k) ++ texts(v) end)
  defp texts(_value), do: []

  # The scheme and the host. The rest can hold a key.
  defp address(url) do
    case URI.new(url) do
      {:ok, %URI{scheme: scheme, host: host, port: port}}
      when scheme == "https" and is_binary(host) and host != "" ->
        host = if String.contains?(host, ":"), do: "[#{host}]", else: host
        "#{scheme}://#{host}#{if port != URI.default_port(scheme), do: ":#{port}"}"

      _ ->
        nil
    end
  end

  # A program on this machine could read files that are closed to the agent, or be
  # `beamtalk-mcp` with more access. A name that only resolves to this machine isn't caught.
  defp here?(host) do
    host = host |> String.downcase() |> String.trim_trailing(".")

    case :inet.parse_address(String.to_charlist(host)) do
      {:ok, {first, _, _, _}} -> first in [0, 127]
      {:ok, {0, 0, 0, 0, 0, 0, _, _}} -> true
      {:ok, {0, 0, 0, 0, 0, 0xFFFF, high, _}} -> div(high, 256) in [0, 127]
      _ -> host == "localhost" or String.ends_with?(host, ".localhost")
    end
  end

  @spec names(t()) :: [String.t()]
  def names(servers), do: Enum.sort(Map.keys(servers.addresses))

  @doc "Whether Claude Code would get the same from both."
  @spec same?(t(), t()) :: boolean()
  def same?(one, other), do: one.definitions.() == other.definitions.()

  @doc "The server that a tool belongs to, and the tool's own name: `mcp__<server>__<tool>`."
  @spec tool(term()) :: {String.t(), String.t()} | nil
  def tool("mcp__" <> rest) do
    case String.split(rest, "__", parts: 2) do
      [server, tool] when server != "" and tool != "" -> {server, tool}
      _ -> nil
    end
  end

  def tool(_name), do: nil

  @doc """
  Whether a question would bring in a text of such a server without a call that the front is
  asked about: one of its prompts (`/mcp__linear__…`, `/linear:…`) or resources (`@linear:…`).
  """
  @spec brings_in?(t(), String.t()) :: boolean()
  def brings_in?(servers, question) do
    case names(servers) do
      [] ->
        false

      names ->
        any = Enum.map_join(names, "|", &Regex.escape/1)

        question =~ ~r/\A\s*\/(mcp__|[^\s\/:]+:)/i or
          Regex.match?(Regex.compile!("@\"?(#{any}):", "i"), question)
    end
  end

  @doc "`value`, a text or a message, without the keys of these servers."
  @spec hide(t(), term()) :: term()
  def hide(servers, value) do
    case Enum.flat_map(servers.definitions.(), fn {_name, definition} -> secrets(definition) end) do
      [] -> value
      secrets -> without(value, secrets |> Enum.uniq() |> Enum.sort_by(&(-byte_size(&1))))
    end
  end

  defp without(text, secrets) when is_binary(text),
    do: String.replace(text, secrets, "[hidden]")

  defp without(list, secrets) when is_list(list), do: Enum.map(list, &without(&1, secrets))

  defp without(%{} = map, secrets) when not is_struct(map),
    do: Map.new(map, fn {key, value} -> {key, without(value, secrets)} end)

  defp without(value, _secrets), do: value

  # A header's value and its words ("Bearer KEY" can come back as the key alone), and of the
  # address whatever is long enough for a key. Short words would take holes out of any text.
  defp secrets(definition) do
    uri = URI.parse(definition["url"])

    headers =
      for text <- texts(Map.values(headers(definition))),
          part <- [text | String.split(text)],
          byte_size(part) >= 8,
          do: part

    asked =
      for pair <- String.split(uri.query || "", "&"), do: pair |> String.split("=") |> List.last()

    address =
      for part <-
            String.split(uri.userinfo || "", ":") ++ asked ++ String.split(uri.path || "", "/"),
          text <- [part, decoded(part)],
          byte_size(text) >= 12,
          do: text

    headers ++ address
  end

  defp headers(%{"headers" => %{} = headers}), do: headers
  defp headers(_definition), do: %{}

  defp decoded(text) do
    URI.decode(text)
  rescue
    ArgumentError -> text
  end
end
