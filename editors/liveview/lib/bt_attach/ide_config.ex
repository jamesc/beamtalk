# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.IdeConfig do
  @moduledoc """
  Resolve the IDE's OIDC configuration once at boot (ADR 0091 Decision 1).

  Configuration is **read once at boot, never per start, and never on the
  workspace** — OIDC is a Phoenix-deployment concern. Non-secret config and the
  role map live in a persistent declarative file, `~/.beamtalk/ide.toml`; the
  **client secret** is resolved from an env var or a `chmod 600` file (never
  inline in TOML, never logged — ADR 0058 Principle 3). **Every key may be
  overridden by an env var** for 12-factor / k8s deployments.

  Resolution order per key: **env var → `ide.toml` → error/deny**.

  A *missing file* is fine if every required key is supplied by env (the
  12-factor path); a *present file* is the "configure once on a host" path.
  Either way config is set-once, not per-start.

  ## Enabled vs. disabled

  OIDC is **opt-in**. It is considered *requested* when any `BT_OIDC_*` env var
  is set, or when `ide.toml` contains an `[oidc]` table. When OIDC is **not**
  requested, `load/1` returns `{:ok, nil}` and the front runs unauthenticated —
  the unchanged zero-config localhost story (ADR 0020 Principle 3). When it
  **is** requested, every required key must resolve or boot fails closed
  (`{:error, _}` / `load!/1` raises) — never a partial, insecure config.

  ## Resolved shape

      %{
        issuer: "https://idp.example.com",
        client_id: "beamtalk-ide",
        redirect_uri: "https://ide.example.com/oidc/callback",
        groups_claim: "groups",
        client_secret: "•••",            # resolved; never logged
        roles: %{"owner" => [...], "observer" => [...]}  # for BT-2421, may be %{}
      }
  """

  import Bitwise, only: [&&&: 2]

  @default_groups_claim "groups"
  @default_secret_env "BT_OIDC_CLIENT_SECRET"

  @type t :: %{
          issuer: String.t(),
          client_id: String.t(),
          redirect_uri: String.t(),
          groups_claim: String.t(),
          client_secret: String.t(),
          roles: %{optional(String.t()) => [String.t()]}
        }

  @doc """
  Default config-file path: `$BT_IDE_CONFIG` if set, else `ide.toml` under the Beamtalk
  root directory (`~/.beamtalk`, or `$BEAMTALK_HOME` — see `BtAttach.BeamtalkHome`).
  """
  @spec default_path() :: String.t()
  def default_path do
    case System.get_env("BT_IDE_CONFIG") do
      path when is_binary(path) and path != "" -> path
      _ -> Path.join(BtAttach.BeamtalkHome.root_dir() || ".beamtalk", "ide.toml")
    end
  end

  @doc """
  Load + resolve OIDC config from `path` (default `default_path/0`) and the
  environment. Returns `{:ok, config}`, `{:ok, nil}` when OIDC is not requested,
  or `{:error, message}` (fail-closed) on an incomplete/invalid config.
  """
  @spec load(String.t()) :: {:ok, t() | nil} | {:error, String.t()}
  def load(path \\ default_path()) do
    with {:ok, file_map} <- read_file(path),
         %{} = oidc_file <- Map.get(file_map, "oidc", %{}) do
      if requested?(oidc_file) do
        resolve(oidc_file)
      else
        {:ok, nil}
      end
    else
      {:error, why} -> {:error, why}
      _ -> {:error, "`oidc` in ide.toml has to be a table, [oidc]"}
    end
  end

  @doc """
  Like `load/1` but raises on error — the boot-time entry point used from
  `runtime.exs`, where a misconfiguration must stop the system coming up
  (fail-closed) rather than serve an RCE-bearing tool with broken auth.
  """
  @spec load!(String.t()) :: t() | nil
  def load!(path \\ default_path()) do
    case load(path) do
      {:ok, config} -> config
      {:error, message} -> raise "Invalid IDE OIDC configuration: #{message}"
    end
  end

  @doc """
  The agent someone asked for (ADR 0169 Decision 2): `BT_IDE_AGENT`, else
  `[agent]` / `provider` in `ide.toml`, else `nil`. Only the setting:
  `BtAttach.Agent.status/0` decides whether it takes effect. A file that can't be
  read asks for nothing here; `load/1` reports it.
  """
  @spec agent(String.t()) :: String.t() | nil
  def agent(path \\ default_path()), do: lookup("provider", "BT_IDE_AGENT", agent_table(path))

  @doc """
  The longest time of one turn of the agent, as someone wrote it: minutes in
  `BT_IDE_AGENT_TURN_MINUTES`, else `[agent]` / `turn_minutes = "60"` in `ide.toml`,
  else `nil`. `BtAttach.Agent.turn_ms/1` reads it.
  """
  @spec agent_turn_minutes(source()) :: String.t() | nil
  def agent_turn_minutes(path \\ default_path()),
    do: written(lookup("turn_minutes", "BT_IDE_AGENT_TURN_MINUTES", agent_table(path)))

  # An empty text is what the settings page leaves of a value that somebody took back.
  defp written(""), do: nil
  defp written(value), do: value

  @doc "Whether `ide.toml` can be read, or a sentence that says why not. One that isn't there can."
  @spec readable(String.t()) :: :ok | {:error, String.t()}
  def readable(path \\ default_path()), do: with({:ok, _table} <- agent_now(path), do: :ok)

  @typedoc "Where a setting is read: the path of `ide.toml`, or its `[agent]` of `agent_now/1`."
  @type source :: String.t() | map()

  @doc """
  The table `[agent]` as it is now. Given to the functions below in place of the path, all of
  them read the same state of the file.
  """
  @spec agent_now(String.t()) :: {:ok, map()} | {:error, String.t()}
  def agent_now(path \\ default_path()),
    do: with({:ok, map} <- read_file(path), do: {:ok, table(map["agent"])})

  @doc "The variable of the environment that wins over the key `key` of `[agent]`, if it is set."
  @spec agent_variable(String.t()) :: String.t() | nil
  def agent_variable("provider"), do: if_set("BT_IDE_AGENT")

  def agent_variable(key) when key in ~w(turn_minutes model effort),
    do: if_set("BT_IDE_AGENT_#{String.upcase(key)}")

  # The others are read from the file alone.
  def agent_variable(_key), do: nil

  defp if_set(name), do: if(System.get_env(name) not in [nil, ""], do: name)

  @doc """
  The patterns of files that the agent may not read, besides those that are always closed:
  `[agent]` / `deny_read = ["..."]` in `ide.toml`, as it is written there, else `nil`.
  `BtAttach.Agent.ClosedFiles.rules/1` reads it.
  """
  @spec agent_deny_read(source()) :: term()
  def agent_deny_read(path \\ default_path()), do: agent_table(path)["deny_read"]

  @doc """
  The model and the effort of the agent, as someone wrote them: `BT_IDE_AGENT_MODEL` and
  `BT_IDE_AGENT_EFFORT`, else `[agent]` / `model = "..."` and `effort = "..."` in
  `ide.toml`, else `nil`. `BtAttach.Agent.Choice.default/2` reads them.
  """
  @spec agent_model(source()) :: String.t() | nil
  def agent_model(path \\ default_path()),
    do: written(lookup("model", "BT_IDE_AGENT_MODEL", agent_table(path)))

  @spec agent_effort(source()) :: String.t() | nil
  def agent_effort(path \\ default_path()),
    do: written(lookup("effort", "BT_IDE_AGENT_EFFORT", agent_table(path)))

  @doc """
  The person's own MCP servers for the agent: `[agent]` / `mcp = ["linear"]` in `ide.toml`,
  as it is written there, else `nil`, or `{:error, why}` for a file that can't be read.
  `BtAttach.Agent.Servers` reads it before each question, unlike the other settings.
  """
  @spec agent_mcp(String.t()) :: term() | {:error, String.t()}
  def agent_mcp(path \\ default_path()) do
    case read_file(path) do
      {:ok, %{"agent" => %{"mcp" => names}}} -> names
      {:ok, _} -> nil
      {:error, why} -> {:error, why}
    end
  end

  @doc """
  Whether a new conversation starts with *Asks first* or in *Auto*: `[agent]` / `start = "auto"`. All else
  is `:confirm`.
  """
  @spec agent_start(source()) :: :confirm | :auto
  def agent_start(path \\ default_path()),
    do: if(agent_table(path)["start"] == "auto", do: :auto, else: :confirm)

  @doc """
  The servers of `mcp` whose content the person trusts: `[agent]` / `mcp_trusted = ["linear"]`.
  """
  @spec agent_mcp_trusted(String.t()) :: [String.t()]
  def agent_mcp_trusted(path \\ default_path()), do: names(agent_table(path)["mcp_trusted"])

  @may ~w(files save commit push)
  # Cases of them that ask in Auto and with "allow" too (ADR 0169, Amendment 6).
  @special ~w(beamtalk_toml running_files removals others_changes main_branch)
  @rights @may ++ @special

  @doc """
  What the agent may do besides code, from `[agent.may]`: `:ask`, `:allow` or `:off` for each of
  `files`, `save`, `commit`, `push` and the special cases (ADR 0169 Amendment 6). One that isn't
  there, or isn't one of these words, is
  `:ask`, and so are all of a file that can't be read: nothing is ever `:allow` by a mistake.
  """
  @spec agent_may(String.t()) :: %{String.t() => :ask | :allow | :off}
  def agent_may(path \\ default_path()) do
    may = table(agent_table(path)["may"])
    Map.new(@may, &{&1, choice(may[&1])})
  end

  @doc """
  What counts for the agent now, `agent_may/1` with its special cases and its doubts: also
  `:unknown`, which asks in Auto too, where `:ask` for `files` doesn't. What can't be read could be an `:off`, so it is `:unknown`: a
  value that is none of the three; and all but an `:off` when the file can't be read, or a name
  in `[agent.may]` is none of these. Read before each question, as `agent_mcp/1`.
  """
  @spec agent_rights(String.t()) :: %{String.t() => :ask | :allow | :off | :unknown}
  def agent_rights(path \\ default_path()) do
    may =
      with {:ok, file} <- read_file(path),
           %{} = agent <- Map.get(file, "agent", %{}),
           %{} = may <- Map.get(agent, "may", %{}),
           do: may,
           else: (_ -> nil)

    clear? = may != nil and Map.keys(may) -- @rights == []

    Map.new(@rights, fn key ->
      value = Map.get(may || %{}, key, "ask")
      sure? = value == "off" or (clear? and known?(:may, key, value))
      {key, if(sure?, do: choice(value), else: :unknown)}
    end)
  end

  @doc """
  What the person chose for the tools of the server `name`, from `[agent.tools.NAME]`: the
  `choice` of each tool in one of the lists, and `others` for the rest. A tool in two lists has
  the stricter choice. All else is `:ask`. A table with a mistake in it allows nothing, as the
  mistake can be in the line that forbids something.
  """
  @spec agent_tools(String.t(), String.t()) :: %{
          others: :ask | :allow | :off,
          tools: %{String.t() => :ask | :allow | :off}
        }
  def agent_tools(name, path \\ default_path()) do
    chosen = path |> agent_table() |> Map.get("tools") |> table() |> Map.get(name) |> table()
    clear? = Enum.all?(chosen, fn {key, value} -> known?(:tools, key, value) end)
    limit = &if(clear? or &1 != :allow, do: &1, else: :ask)

    %{
      others: limit.(choice(chosen["others"])),
      # The later one wins.
      tools:
        for(
          choice <- [:allow, :ask, :off],
          tool <- names(chosen[to_string(choice)]),
          into: %{},
          do: {tool, limit.(choice)}
        )
    }
  end

  @doc "What stands in `[agent.may]` and isn't understood, as it is written."
  @spec agent_may_unclear(String.t()) :: [String.t()]
  def agent_may_unclear(path \\ default_path()) do
    case agent_table(path)["may"] do
      nil ->
        []

      %{} = may ->
        for {key, value} <- Enum.sort(may),
            not known?(:may, key, value),
            do: "#{key} = #{shown(value)}"

      other ->
        ["may = #{shown(other)}"]
    end
  end

  defp shown(value) when is_binary(value), do: inspect(value)
  defp shown(_value), do: "…"

  defp choice("allow"), do: :allow
  defp choice("off"), do: :off
  defp choice(_), do: :ask

  defp table(%{} = table), do: table
  defp table(_), do: %{}

  # One name that isn't in quotes makes the whole file unreadable, so a list has only texts.
  defp names(names) when is_list(names), do: names
  defp names(_), do: []

  @choices ~w(ask allow off)

  # What the IDE writes. Nothing about the sign-in is among it.
  defp known?(:agent, "start", value), do: value in ~w(confirm auto)

  defp known?(:agent, key, value) when key in ~w(provider model effort turn_minutes),
    do: is_binary(value)

  defp known?(:agent, key, value) when key in ~w(mcp mcp_trusted deny_read), do: texts?(value)
  defp known?(:may, key, value) when key in @rights, do: value in @choices
  defp known?(:tools, "others", value), do: value in @choices
  defp known?(:tools, key, value) when key in @choices, do: texts?(value)
  defp known?(_table, _key, _value), do: false

  defp texts?(value), do: is_list(value) and Enum.all?(value, &is_binary/1)

  @doc """
  Change values of the table at `path` in `ide.toml` (BT-7483): `["agent"]`, `["agent", "may"]` or
  `["agent", "tools", name]`. `change` gets the table as it is now and returns the values that get
  another one. All of them are written, or none, and nothing else in the file changes.

  `{:error, sentence}` if that can't be done, and then the file is as it was. Only the page calls
  this, for a click of the person. Nothing about the sign-in (`[oidc]`) can be written. The file is
  replaced by a new one with the same rights, without what else the system may keep beside it
  (extended attributes, access lists).
  """
  @spec change(
          [String.t(), ...],
          (map() -> %{String.t() => String.t() | [String.t()]}),
          String.t()
        ) ::
          :ok | {:error, String.t()}
  def change(table, change, file \\ default_path()) do
    # Two pages can be open. This is about this node's own, so no other one is asked.
    :global.trans({__MODULE__, self()}, fn -> change_now(table, change, file) end, [node()])
  end

  @by_hand "Change it by hand."

  defp change_now(table, change, file) do
    with {:ok, file} <- real_path(file, 10),
         {:ok, source, stat} <- to_change(file),
         {:ok, map} <- parsed(source),
         new = change.(table(get_in_tables(map, table))),
         :ok <- known(table, new),
         {:ok, text} <- put_all(source, table, new) do
      if text == source, do: :ok, else: replace(file, source, text, stat)
    else
      {:error, sentence} -> {:error, "#{sentence}. #{@by_hand}"}
      _ -> {:error, "The IDE can't change this ide.toml without touching the rest. #{@by_hand}"}
    end
  end

  defp get_in_tables(map, path), do: Enum.reduce(path, map, &Map.get(table(&2), &1))

  # What is no setting of the agent is a mistake of the caller.
  defp known(table, new) do
    kind =
      case table do
        ["agent"] -> :agent
        ["agent", "may"] -> :may
        ["agent", "tools", name] -> if name =~ ~r/\A[A-Za-z0-9_-]+\z/, do: :tools
        _ -> nil
      end

    if Enum.all?(new, fn {key, value} -> known?(kind, key, value) end),
      do: :ok,
      else: {:error, "The IDE doesn't write this into ide.toml"}
  end

  defp put_all(source, table, new) do
    Enum.reduce_while(Enum.sort(new), {:ok, source}, fn {key, value}, {:ok, source} ->
      case BtAttach.Toml.put(source, table, key, value) do
        {:ok, source} -> {:cont, {:ok, source}}
        :error -> {:halt, :error}
      end
    end)
  end

  # The file can be a link into the person's own dotfiles, and stays one. A `..` in a link is left
  # to the system: behind another link it doesn't lead where the text says.
  defp real_path(_file, 0), do: {:error, "ide.toml is a link that leads nowhere"}

  defp real_path(file, left) do
    case File.read_link(file) do
      {:ok, to} -> file |> Path.dirname() |> beside(to) |> real_path(left - 1)
      _ -> {:ok, file}
    end
  end

  defp beside(dir, to), do: if(Path.type(to) == :absolute, do: to, else: Path.join(dir, to))

  defp to_change(file) do
    with {:ok, %File.Stat{type: :regular, access: :read_write, links: 1} = stat} <-
           File.stat(file),
         {:ok, source} <- File.read(file) do
      {:ok, source, stat}
    else
      {:error, :enoent} ->
        {:ok, "", nil}

      # Only one of its names would get the new text.
      {:ok, %File.Stat{type: :regular, links: links}} when links > 1 ->
        {:error, "ide.toml has another name (a hard link)"}

      _ ->
        {:error, "ide.toml can't be written"}
    end
  end

  # As a whole: whoever reads the file meanwhile, or if this ends in the middle, has the old one.
  defp replace(file, source, text, stat) do
    part = "#{file}.#{Base.encode16(:crypto.strong_rand_bytes(6))}.new"
    mode = if stat, do: stat.mode &&& 0o777, else: 0o600

    with :ok <- File.mkdir_p(Path.dirname(file)),
         :ok <- File.write(part, "", [:exclusive]),
         :ok <- File.chmod(part, mode),
         :ok <- same_owner(part, stat),
         :ok <- File.write(part, text, [:sync]),
         {:ok, ^source, _stat} <- to_change(file),
         :ok <- File.rename(part, file) do
      :ok
    else
      problem ->
        File.rm(part)

        case problem do
          {:ok, _other, _stat} -> {:error, "ide.toml has just changed. Try again."}
          {:error, why} when is_binary(why) -> {:error, "#{why}. #{@by_hand}"}
          _ -> {:error, "ide.toml can't be written. #{@by_hand}"}
        end
    end
  end

  defp same_owner(_part, nil), do: :ok

  defp same_owner(part, %{uid: uid, gid: gid}) do
    case File.stat(part) do
      {:ok, %{uid: ^uid, gid: ^gid}} -> :ok
      _ -> {:error, "ide.toml belongs to another user or group"}
    end
  end

  defp agent_table(%{} = table), do: table
  defp agent_table(path), do: with({:ok, table} <- agent_now(path), do: table, else: (_ -> %{}))

  # ── resolution ──────────────────────────────────────────────────────────────

  # OIDC is requested if a file `[oidc]` table exists, or any BT_OIDC_* env is set.
  defp requested?(oidc_file) do
    oidc_file != %{} or
      Enum.any?(
        ~w(BT_OIDC_ISSUER BT_OIDC_CLIENT_ID BT_OIDC_REDIRECT_URI BT_OIDC_GROUPS_CLAIM
           BT_OIDC_CLIENT_SECRET),
        &(System.get_env(&1) not in [nil, ""])
      )
  end

  defp resolve(oidc_file) do
    # Reject an inline secret outright: the secret must come from env or a
    # chmod-600 file, never from the declarative (often VCS-tracked) TOML.
    if Map.has_key?(oidc_file, "client_secret") do
      {:error,
       "client_secret must not appear inline in ide.toml — use client_secret_env " <>
         "or client_secret_file (ADR 0058 Principle 3)"}
    else
      with {:ok, issuer} <- required("issuer", "BT_OIDC_ISSUER", oidc_file),
           {:ok, client_id} <- required("client_id", "BT_OIDC_CLIENT_ID", oidc_file),
           {:ok, redirect_uri} <- required("redirect_uri", "BT_OIDC_REDIRECT_URI", oidc_file),
           {:ok, secret} <- resolve_secret(oidc_file) do
        {:ok,
         %{
           issuer: issuer,
           client_id: client_id,
           redirect_uri: redirect_uri,
           groups_claim:
             optional("groups_claim", "BT_OIDC_GROUPS_CLAIM", oidc_file, @default_groups_claim),
           client_secret: secret,
           roles: roles(oidc_file)
         }}
      end
    end
  end

  # env var → file key → error. Returns trimmed non-empty value or an error.
  defp required(file_key, env_key, oidc_file) do
    case lookup(file_key, env_key, oidc_file) do
      value when is_binary(value) and value != "" ->
        {:ok, value}

      _ ->
        {:error,
         "missing required key '#{file_key}' (set #{env_key} or ide.toml [oidc].#{file_key})"}
    end
  end

  defp optional(file_key, env_key, oidc_file, default) do
    case lookup(file_key, env_key, oidc_file) do
      value when is_binary(value) and value != "" -> value
      _ -> default
    end
  end

  # env wins over file (ADR resolution order). File values must be strings.
  defp lookup(file_key, env_key, oidc_file) do
    case System.get_env(env_key) do
      value when is_binary(value) and value != "" ->
        value

      _ ->
        case Map.get(oidc_file, file_key) do
          value when is_binary(value) -> value
          _ -> nil
        end
    end
  end

  # ── client secret (env or chmod-600 file; never logged) ──────────────────────

  defp resolve_secret(oidc_file) do
    secret_env =
      optional("client_secret_env", "BT_OIDC_CLIENT_SECRET_ENV", oidc_file, @default_secret_env)

    # Asked for another name, the system raises.
    case if(secret_env =~ ~r/[=\0]/, do: nil, else: System.get_env(secret_env)) do
      value when is_binary(value) and value != "" ->
        {:ok, value}

      _ ->
        case Map.get(oidc_file, "client_secret_file") do
          file when is_binary(file) and file != "" ->
            read_secret_file(file)

          _ ->
            {:error, "no client secret: set #{secret_env} or ide.toml [oidc].client_secret_file"}
        end
    end
  end

  defp read_secret_file(file) do
    path = Path.expand(file)

    with {:ok, %File.Stat{mode: mode}} <- File.stat(path),
         :ok <- check_secret_perms(path, mode),
         {:ok, contents} <- File.read(path) do
      case String.trim(contents) do
        "" -> {:error, "client_secret_file is empty: #{path}"}
        secret -> {:ok, secret}
      end
    else
      {:error, :enoent} ->
        {:error, "client_secret_file not found: #{path}"}

      {:error, reason} when is_atom(reason) ->
        {:error, "cannot read client_secret_file #{path}: #{reason}"}

      {:error, message} ->
        {:error, message}
    end
  end

  # Refuse a group/other-readable secret file on Unix (the chmod-600 requirement).
  # On non-Unix (no POSIX mode bits we trust) we skip the check.
  defp check_secret_perms(path, mode) do
    if match?({:unix, _}, :os.type()) and (mode &&& 0o077) != 0 do
      {:error,
       "client_secret_file #{path} is group/other-accessible (mode #{Integer.to_string(mode &&& 0o777, 8)}); " <>
         "it must be chmod 600"}
    else
      :ok
    end
  end

  # ── roles (consumed by BT-2421; loaded here so the same loader owns it) ───────

  # The role map comes from `[oidc.roles]` in the file, with per-role env
  # overrides (BT_OIDC_ROLES_OWNER / _OBSERVER, comma/space-separated groups)
  # for the 12-factor path. An env value overrides the file's list for that role.
  defp roles(oidc_file) do
    file_roles =
      case Map.get(oidc_file, "roles") do
        %{} = table ->
          table
          |> Enum.flat_map(fn
            {role, groups} when is_binary(role) and is_list(groups) ->
              [{role, Enum.filter(groups, &is_binary/1)}]

            _ ->
              []
          end)
          |> Map.new()

        _ ->
          %{}
      end

    file_roles
    |> maybe_put_env_role("owner", "BT_OIDC_ROLES_OWNER")
    |> maybe_put_env_role("observer", "BT_OIDC_ROLES_OBSERVER")
  end

  defp maybe_put_env_role(roles, role, env_key) do
    case System.get_env(env_key) do
      value when is_binary(value) and value != "" ->
        groups = value |> String.split([",", " ", "\t"], trim: true)
        Map.put(roles, role, groups)

      _ ->
        roles
    end
  end

  # ── file IO ───────────────────────────────────────────────────────────────

  # Never include file *contents* in an error (may carry secrets).
  defp parsed(source) do
    case BtAttach.Toml.parse(source) do
      {:ok, map} ->
        {:ok, map}

      {:error, {kind, lineno, _raw}} ->
        {:error, "ide.toml parse error (#{kind}) at line #{lineno}"}
    end
  end

  # A missing file is not an error (12-factor path); other IO errors and parse
  # failures are.
  defp read_file(path) do
    case File.read(path) do
      {:ok, source} ->
        parsed(source)

      {:error, :enoent} ->
        {:ok, %{}}

      {:error, reason} ->
        {:error, "cannot read #{path}: #{reason}"}
    end
  end
end
