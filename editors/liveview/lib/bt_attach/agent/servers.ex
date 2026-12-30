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

      {:error, why} ->
        %{none() | refused: [{"mcp", "No server of yours: #{why}."}]}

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
      why = "`mcp` in ide.toml has to be a list of names."
      %{none() | refused: [{"mcp", why}]}
    end
  end

  @typedoc """
  A server for the settings page: with `named?` it is in `ide.toml`, and `why` says why it can't
  be used. `address` is the scheme and the host.
  """
  @type offer :: %{
          name: String.t(),
          address: String.t() | nil,
          named?: boolean(),
          why: String.t() | nil
        }

  @doc """
  The servers that `ide.toml` names, and those that the person added to Claude Code for the
  project of this front's workspace, or for all.
  """
  @spec offered() :: {:ok, [offer()]} | {:error, String.t()}
  def offered do
    with {:ok, names} <- named(IdeConfig.agent_mcp()),
         {:ok, target} <- Target.find() do
      {:ok, offered(names, target.project)}
    else
      {:error, {_reason, sentence}} -> {:error, sentence}
      {:error, sentence} -> {:error, sentence}
    end
  end

  defp named(nil), do: {:ok, []}
  defp named(names) when is_list(names), do: {:ok, names}
  defp named({:error, why}), do: {:error, "No server of yours: #{why}."}
  defp named(_other), do: {:error, "`mcp` in ide.toml has to be a list of names."}

  @spec offered([String.t()], String.t(), map()) :: [offer()]
  def offered(names, project, env \\ System.get_env()) do
    settings = settings(env)

    added =
      for servers <- places(settings, project),
          is_map(servers),
          name <- Map.keys(servers),
          do: name

    for name <- Enum.sort(Enum.uniq(names ++ added)),
        do: offer(definition(name, settings, project), name, name in names)
  end

  defp offer({:ok, %{"url" => url}}, name, named?),
    do: %{name: name, address: address(url), named?: named?, why: nil}

  defp offer({:error, why}, name, named?),
    do: %{name: name, address: nil, named?: named?, why: why}

  # Where Claude Code has the servers for a project, the first one first.
  defp places(settings, project) do
    projects = get(settings, "projects")
    own = for dir <- [project, repository(project)], do: get(get(projects, dir), "mcpServers")
    own ++ [get(settings, "mcpServers")]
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

  # The panel has one line for each.
  defp definition(name, settings, project) do
    cond do
      not name?(name) ->
        {:error, "#{inspect(name)} left out: not a name to use here."}

      settings == :unreadable ->
        {:error, "#{name} left out: can't read .claude.json."}

      true ->
        case Enum.find_value(places(settings, project), &get(&1, name)) do
          nil -> {:error, "#{name} left out: add it with `claude mcp add`."}
          definition -> usable(name, definition)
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
        {:error, "#{name} left out: a command makes its key."}

      Enum.any?(texts(kept), &String.contains?(&1, "${")) ->
        {:error, "#{name} left out: its settings have a ${…}."}

      address(url) == nil ->
        {:error, "#{name} left out: it needs an https address."}

      here?(URI.parse(url).host) ->
        {:error, "#{name} left out: it is on this machine."}

      true ->
        {:ok, kept}
    end
  end

  defp usable(name, _definition), do: {:error, "#{name} left out: not a remote server."}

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

  @doc "Whether Claude Code would get the same from both. It is told what was left out, too."
  @spec same?(t(), t()) :: boolean()
  def same?(one, other),
    do: one.definitions.() == other.definitions.() and one.refused == other.refused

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

  @doc """
  A text of the project that goes along with a question, so that it can't bring in one of
  their resources either: its `@linear:…` becomes `@ linear:…`.
  """
  @spec bring_in_nothing(t(), String.t()) :: String.t()
  def bring_in_nothing(servers, text),
    do: if(brings_in?(servers, text), do: String.replace(text, "@", "@ "), else: text)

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

  # Headers that say what is wanted. Hiding their values would take words like
  # "pull_requests" out of what the agent says.
  @open_headers ~w(accept accept-language content-type user-agent
                   x-mcp-toolsets x-mcp-tools x-mcp-readonly x-mcp-lockdown)
  # The same in GitHub's address. For a company's own one they are hidden, too.
  @github "api.githubcopilot.com"
  @open_query ~w(toolsets= tools=)

  # A header's value and its words ("Bearer KEY" can come back as the key alone), and of the
  # address whatever is long enough for a key. Short words would take holes out of any text.
  defp secrets(definition) do
    uri = URI.parse(definition["url"])

    headers =
      for {name, value} <- headers(definition),
          String.downcase(name) not in @open_headers,
          text <- texts(value),
          part <- [text | String.split(text)],
          byte_size(part) >= 8,
          do: part

    # A key can have a `=` in it, so only the first one ends the name; or it has no name.
    asked =
      for pair <- String.split(uri.query || "", "&"),
          not (uri.host == @github and String.starts_with?(pair, @open_query)),
          part <- [pair, pair |> String.split("=", parts: 2) |> List.last()],
          do: part

    address =
      for part <-
            String.split(uri.userinfo || "", ":") ++ asked ++ path(uri),
          text <- [part, decoded(part)],
          byte_size(text) >= 12,
          do: text

    # The `=` at the end only fill it up, and can be missing where the key comes back.
    bare = Enum.map(headers ++ address, &String.trim_trailing(&1, "="))
    bare ++ Enum.map(bare, &URI.encode_www_form/1)
  end

  # It can end in the name of a set of tools: `/mcp/x/pull_requests`.
  defp path(%URI{host: @github, path: "/mcp/x/" <> _}), do: []
  defp path(uri), do: String.split(uri.path || "", "/")

  defp headers(%{"headers" => %{} = headers}), do: headers
  defp headers(_definition), do: %{}

  defp decoded(text) do
    URI.decode_www_form(text)
  rescue
    ArgumentError -> text
  end
end
