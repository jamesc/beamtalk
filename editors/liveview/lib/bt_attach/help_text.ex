# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.HelpText do
  @moduledoc """
  The text that `Beamtalk help:` and `:help` answer, as Markdown for `BtAttach.DocFormat`
  in the Workspace panel of `/next` (BT-7357).

  The text is made for a terminal (`beamtalk_interface.erl`, and for Erlang
  `beamtalk_erlang_help.erl`): the doc comment in it
  is Markdown, but the lines around it are not.
  """

  @fence "~~~~~~~~"

  @doc "Whether what the statement `code` answers is a help text."
  @spec asks?(String.t()) :: boolean()
  def asks?(code),
    do: code =~ ~r/\A\s*(\w+\s*:=\s*)?Beamtalk\s+(help|erlangHelp):/

  @doc "A help text as Markdown. One of an unknown shape keeps its lines."
  @spec to_markdown(String.t()) :: String.t()
  def to_markdown(text) do
    [first | rest] = String.split(text, "\n")

    cond do
      match = Regex.run(~r/^== (.+) ==$/, first) ->
        {facts, rest} =
          Enum.split_while(rest, &(&1 =~ ~r/^(\[\w+\] ?)+$|^\(inherited from \S+\)$/))

        titled(match, paragraph(facts) ++ body(rest))

      match = Regex.run(~r/^Erlang module: (\S+)$/, first) ->
        titled(match, erlang_module(rest))

      match = Regex.run(~r/^(\w+:\S+)$/, first) ->
        titled(match, erlang_function(rest))

      true ->
        fenced("text", [first | rest])
    end
  end

  defp titled([_, name], parts), do: Enum.join(["## `#{name}`" | parts], "\n\n")

  # `beamtalk_erlang_help.erl`: the comment of the module, then its functions.
  defp erlang_module(lines) do
    lines = lines |> Enum.reverse() |> Enum.drop_while(&(&1 == ""))
    {functions, lines} = take_methods(lines, "Functions:")
    comment(Enum.reverse(lines)) ++ functions
  end

  # The specs and signatures, all indented, then the comment.
  defp erlang_function(lines) do
    case Enum.split_while(lines, &String.starts_with?(&1, "  ")) do
      {[], lines} -> comment(lines)
      {specs, lines} -> [fenced("signatures", unindented(specs)) | comment(lines)]
    end
  end

  defp unindented(lines), do: Enum.map(lines, &String.slice(&1, 2..-1//1))

  defp paragraph([]), do: []
  defp paragraph(facts), do: [Enum.join(facts, " ")]

  # A method: its signature, an empty line, and its comment. A comment of a class may
  # start with an indented line too, but not with one followed by an empty one alone.
  defp body(["  " <> signature]), do: [fenced("signatures", [signature])]

  defp body(["  " <> signature, "" | comment]),
    do: [fenced("signatures", [signature]) | comment(as_written(comment))]

  # A class: its comment, then its methods. Those are found from the end, since the
  # comment can have any line.
  defp body(lines) do
    {ends, lines} = lines |> Enum.reverse() |> Enum.split_while(&closing?/1)
    {class_side, lines} = take_methods(lines, "Class methods:")
    {instance_side, lines} = take_methods(lines, "Instance methods:")

    comment(as_written(Enum.reverse(lines))) ++
      instance_side ++ class_side ++ Enum.map(Enum.reverse(ends), &closing/1)
  end

  # The list `See also:` at the end of a comment is made of its `@see` lines
  # (`beamtalk_doc_see.erl`), which `DocFormat` makes links of.
  defp as_written(lines) do
    with {[_ | _] = sees, ["See also:" | rest]} <-
           lines |> Enum.reverse() |> Enum.split_while(&String.starts_with?(&1, "  ")) do
      sees = for see <- unindented(Enum.reverse(sees)), do: "@see " <> as_written_line(see)
      Enum.reverse(rest) ++ sees
    else
      _ -> lines
    end
  end

  defp as_written_line(see) do
    see = Regex.replace(~r/^([A-Z]\w*(?: class)?) >> (?=\S)/, see, "\\1#")
    Regex.replace(~r/^([A-Z]\w*(?:(?: class)?#\S+)?) - (.*)$/, see, "\\1 (\\2)")
  end

  defp comment(lines) do
    case lines |> Enum.join("\n") |> String.trim("\n") do
      "" -> []
      comment -> [comment]
    end
  end

  @inherited ~r/^(Inherited (?:class methods )?from \S+ \(\d+ methods\): )(.+)$/
  @more ~r/^Use (:help .+) for method details, or (Beamtalk help: .+) in code\.$/

  defp closing?(line), do: line =~ @inherited or line =~ @more

  defp closing(line) do
    line = Regex.replace(@inherited, line, "\\1`\\2`")
    Regex.replace(@more, line, "Use `\\1` for method details, or `\\2` in code.")
  end

  # The indented lines at the end, under `title`. `lines` begins with the last one.
  defp take_methods(lines, title) do
    case Enum.split_while(lines, &String.starts_with?(&1, "  ")) do
      {[_ | _] = methods, [^title | rest]} ->
        methods = methods |> Enum.reverse() |> unindented()
        {["### " <> String.trim_trailing(title, ":") | groups(methods)], rest}

      _ ->
        {[], lines}
    end
  end

  # The dividers of the source file (`=== Reading ===`) are titles.
  defp groups(methods) do
    methods
    |> Enum.chunk_by(&(group(&1) != nil))
    |> Enum.flat_map(fn [first | _] = lines ->
      if group(first), do: Enum.map(lines, &group/1), else: [fenced("signatures", lines)]
    end)
  end

  defp group("(uncategorized)"), do: "(uncategorized)"

  defp group(line) do
    case Regex.run(~r/^=== (.+) ===$/, line) do
      [_, name] -> "**#{name}**"
      nil -> nil
    end
  end

  defp fenced(kind, lines), do: "#{@fence} #{kind}\n#{Enum.join(lines, "\n")}\n#{@fence}"
end
