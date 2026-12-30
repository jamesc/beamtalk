# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ClosedFiles do
  @moduledoc """
  The files of a project that the agent may not read, because they hold keys (BT-7344).

  Claude Code reads files of the project without asking, so the front never hears of such
  a read and can't refuse it. It gives Claude Code these rules at the start instead. They
  bind Claude Code's `Read`; to `Grep` and `Glob` it applies them as well as it can. Code
  that the agent runs in the program is not bound by them.

  The person can add patterns in `ide.toml`, in the form of a `.gitignore` line:

      [agent]
      deny_read = ["secrets/**", "*.sqlite"]
  """

  # Names match in every folder of the project. `!` makes an exception from what is before
  # it, so the order counts.
  @patterns ~w(
    .env .env.* *.env *.env.* .envrc !*.env.example !*.env.sample !*.env.template
    *.pem *.key *.p12 *.pfx
    id_rsa id_dsa id_ecdsa id_ecdsa_sk id_ed25519 id_ed25519_sk
    .netrc .npmrc .pypirc .git-credentials
  )

  @doc "The patterns that are always closed."
  @spec fixed() :: [String.t()]
  def fixed, do: @patterns

  @doc "The rules for Claude Code, or a sentence for a setting that can't be meant."
  @spec rules(term()) :: {:ok, [String.t()]} | {:error, String.t()}
  def rules(more \\ Application.get_env(:bt_attach, :agent_deny_read)) do
    cond do
      not (is_nil(more) or is_list(more)) ->
        {:error, "The agent's deny_read has to be a list of patterns."}

      wrong = Enum.find(more || [], &(not usable?(&1))) ->
        {:error,
         "The agent's deny_read can't have #{inspect(wrong)}: a pattern is a text without " <>
           "commas and parentheses, and can't begin with a space, `!` or `#`."}

      true ->
        {:ok, Enum.map(@patterns ++ (more || []), &"Read(#{&1})")}
    end
  end

  @doc """
  What the agent is told of the rules. A search leaves such files out without a word, and
  then "not found in any file" would be wrong.
  """
  @spec about([String.t()]) :: String.t()
  def about(rules) do
    more =
      case rules -- Enum.map(@patterns, &"Read(#{&1})") do
        [] -> ""
        own -> ", and " <> Enum.map_join(own, ", ", &binary_part(&1, 5, byte_size(&1) - 6))
      end

    "Files that can hold keys are closed to you, and searches leave them out without " <>
      "saying so: `.env` files, private keys and certificates, login files such as " <>
      "`.npmrc`#{more}. If a question or a search could be about them, say that you can't see them."
  end

  # The rules go to Claude Code as one text, separated by commas. And a pattern of the
  # person may only close more.
  defp usable?(pattern),
    do: is_binary(pattern) and pattern =~ ~r/\A[^,()\s!#]([^,()\x00-\x1f]*[^,()\s])?\z/

  @doc """
  Whether a file called `name` is closed. The browser gives a chosen file's name without its
  folder, so a pattern with a folder in it can't tell.
  """
  @spec closed_name?(String.t(), term()) :: boolean()
  def closed_name?(name, more \\ Application.get_env(:bt_attach, :agent_deny_read)),
    do: name_closed?(name, patterns(more).names)

  defp name_closed?(name, patterns) do
    name = String.normalize(name, :nfc)

    Enum.reduce(patterns, false, fn
      {:open, regex}, closed -> closed and not (name =~ regex)
      {:close, regex}, closed -> closed or name =~ regex
    end)
  end

  @typedoc "What is closed, ready to be compared with many files."
  @opaque patterns :: %{names: [{:open | :close, Regex.t()}], ways: [{atom(), Regex.t()}]}

  @doc "The patterns for `closed_path?/3`, with those of the person."
  @spec patterns(term()) :: patterns()
  def patterns(more \\ Application.get_env(:bt_attach, :agent_deny_read)) do
    more = if is_list(more), do: Enum.filter(more, &usable?/1), else: []

    names =
      Enum.flat_map(@patterns ++ more, fn
        "!" <> pattern -> compiled(:open, pattern)
        pattern -> compiled(:close, pattern)
      end)

    %{names: names, ways: Enum.flat_map(more, &way/1)}
  end

  # From the home folder, from the top of the disk, or in the project.
  defp way("~/" <> pattern), do: compiled(:whole, "**/" <> pattern)
  defp way("//" <> pattern), do: compiled(:whole, pattern)
  defp way(pattern), do: compiled(:end, pattern)

  @doc """
  Whether the file `path` of the project at `root` is closed, by its own name or by that of a
  folder it is in. When a pattern can be read in two ways, it closes in both.
  """
  @spec closed_path?(Path.t(), Path.t(), patterns()) :: boolean()
  def closed_path?(root, path, patterns) do
    parts = Path.split(path)

    # Of the file and of each folder on the way: the name, and all the ends of its path.
    Enum.any?(1..length(parts), fn length ->
      way = Enum.take(parts, length)
      name_closed?(List.last(way), patterns.names) or way_closed?(root, way, patterns.ways)
    end)
  end

  # Only a pattern of the person can have a folder in it, and it can only close.
  defp way_closed?(_root, _way, []), do: false

  defp way_closed?(root, way, patterns) do
    ends =
      for from <- 0..(length(way) - 1),
          do: way |> Enum.drop(from) |> Enum.join("/") |> String.normalize(:nfc)

    whole =
      [root | way] |> Enum.join("/") |> String.trim_leading("/") |> String.normalize(:nfc)

    Enum.any?(patterns, fn
      {:whole, regex} -> whole =~ regex
      {:end, regex} -> Enum.any?(ends, &(&1 =~ regex))
    end)
  end

  # In a path of the project `**/` in front only says where the file can be, and so does `/`.
  # `./` and a `/` at the end say nothing.
  # macOS can give a name with its accents apart.
  defp compiled(kind, pattern) do
    glob =
      ~r/(?<![^\/])\*\*\/|\\.|\[[!^]?\]?(?:\[:\w+:\]|\\.|[^\]\\])*\]|./su
      |> Regex.scan(plain(kind, pattern))
      |> Enum.map_join(fn [part] -> glob(part) end)

    case Regex.compile("\\A" <> glob <> "\\z", "isu") do
      {:ok, regex} -> [{kind, regex}]
      # A range such as `[z-a]`, which has nothing in it, or a `[:name:]` that there isn't.
      {:error, _} -> []
    end
  end

  defp plain(:whole, pattern), do: simple(pattern)
  defp plain(_kind, pattern), do: String.replace_prefix(simple(pattern), "**/", "")

  defp simple(pattern) do
    pattern
    |> String.replace(~r/(?<![^\/])(\.?\/)+/, "")
    |> String.replace(~r/(?<![^\/])(\*\*\/)+/, "**/")
    |> String.replace(~r/(?<=.)\/+\z/s, "")
    |> String.normalize(:nfc)
  end

  defp glob("**/"), do: "(?:.*/)?"
  defp glob("*"), do: ".*"
  defp glob("?"), do: "."
  defp glob("\\" <> text) when text != "", do: Regex.escape(text)

  defp glob("[" <> rest) when rest != "" do
    {start, rest} =
      if rest =~ ~r/\A[!^]/, do: {"[^", binary_slice(rest, 1..-1//1)}, else: {"[", rest}

    inside = Regex.scan(~r/\[:\w+:\]|\\.|./su, binary_slice(rest, 0..-2//1))
    start <> Enum.map_join(inside, fn [part] -> in_class(part) end) <> "]"
  end

  defp glob(text), do: Regex.escape(text)

  # Only `-` between two others means something.
  defp in_class("-"), do: "-"
  # `[:digit:]`, which means the same in both.
  defp in_class("[:" <> _ = name), do: name
  defp in_class("\\" <> text) when text != "", do: in_class_escaped(text)
  defp in_class(text), do: in_class_escaped(text)

  defp in_class_escaped(text), do: if(text =~ ~r/\w/u, do: text, else: "\\" <> text)

  @doc """
  Whether an error of one of Claude Code's own tools says that a rule for a file refused
  it. Claude Code mostly reports that in a message of its own as well (`Claude.entries/1`),
  but not always. Should it say it in other words then, the panel shows those.
  """
  @spec refused?(String.t()) :: boolean()
  def refused?(result),
    do: result =~ ~r/\bden(y|ied)\b.*\bpermission settings\b/i

  @doc "What the panel says instead."
  def sentence, do: "Files that can hold keys are closed to the agent."
end
