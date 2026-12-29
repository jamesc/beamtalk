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
  def closed_name?(name, more \\ Application.get_env(:bt_attach, :agent_deny_read)) do
    more = if is_list(more), do: Enum.filter(more, &usable?/1), else: []

    Enum.reduce(@patterns ++ more, false, fn
      "!" <> pattern, closed -> closed and not matches?(name, pattern)
      pattern, closed -> closed or matches?(name, pattern)
    end)
  end

  # `**/` and `/` in front only say where the file can be. macOS can give a name with its
  # accents apart.
  defp matches?(name, pattern) do
    glob =
      ~r/\\.|\[[!^]?\]?(?:\[:\w+:\]|\\.|[^\]\\])*\]|./su
      |> Regex.scan(String.replace(pattern, ~r/\A(\*\*)?\//, "") |> String.normalize(:nfc))
      |> Enum.map_join(fn [part] -> glob(part) end)

    case Regex.compile("\\A" <> glob <> "\\z", "isu") do
      {:ok, regex} -> String.normalize(name, :nfc) =~ regex
      # A range such as `[z-a]`, which has nothing in it, or a `[:name:]` that there isn't.
      {:error, _} -> false
    end
  end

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
