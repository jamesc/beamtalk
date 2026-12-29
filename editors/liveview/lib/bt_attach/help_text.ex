# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.HelpText do
  @moduledoc """
  Help in the Workspace panel of `/next` (BT-7357): what `:help` asks for, and the
  text that `Beamtalk help:` answers as Markdown for `BtAttach.DocFormat`.

  The text is made for a terminal (`beamtalk_interface.erl`, and for Erlang
  `beamtalk_erlang_help.erl`): the doc comment in it
  is Markdown, but the lines around it are not.
  """

  @help [":help", ":h", ":?"]
  @fence "~~~~~~~~"

  @say "`:help Counter` shows what a class is for and its methods, " <>
         "`:help Counter increment` one method, `:help Counter class` the class side, " <>
         "and `:help Erlang lists` an Erlang module."

  @doc """
  What a line that starts with a colon asks for, or `nil` for code: an expression to
  run, a text to show, or that there is no such command here.

  The forms of `:help` are those of the terminal (`help_request_for` in
  `repl_meta_commands.rs`); `help_command_cases.json` has the cases both are tested
  with.
  """
  @spec command(String.t()) :: {:run | :say | :unknown, String.t()} | nil
  def command(code) do
    code = String.trim(code)

    if code =~ ~r/\A:[\w?][^\n]*\z/ do
      case String.split(code) do
        [name] when name in @help ->
          {:say, @say}

        [name | args] when name in @help ->
          {:run, expression(args)}

        [name | _] ->
          {:unknown, "`#{name}` is not a command of this panel, only `:help` is."}
      end
    end
  end

  defp expression(["Erlang", module]), do: ~s(Beamtalk erlangHelp: "#{module}")

  defp expression(["Erlang", module, function | _]),
    do: ~s(Beamtalk erlangHelp: "#{module}" selector: ##{bare(function)})

  defp expression([class, "class"]), do: "Beamtalk help: #{class} class"
  defp expression([class, "class", selector | _]), do: method("#{class} class", selector)
  defp expression([class]), do: "Beamtalk help: #{class}"
  defp expression([class, selector | _]), do: method(class, selector)

  defp method(class, selector),
    do: "Beamtalk help: #{class} selector: ##{bare(selector)}"

  defp bare(selector), do: String.trim_leading(selector, "#")

  @doc "Whether what the statement `code` answers is a help text."
  @spec asks?(String.t()) :: boolean()
  def asks?(code),
    do:
      match?({:run, _}, command(code)) or
        code =~ ~r/\A\s*(\w+\s*:=\s*)?Beamtalk\s+(help|erlangHelp):/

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
    do: [fenced("signatures", [signature]) | comment(comment)]

  # A class: its comment, then its methods. Those are found from the end, since the
  # comment can have any line.
  defp body(lines) do
    {ends, lines} = lines |> Enum.reverse() |> Enum.split_while(&closing?/1)
    {class_side, lines} = take_methods(lines, "Class methods:")
    {instance_side, lines} = take_methods(lines, "Instance methods:")

    comment(Enum.reverse(lines)) ++
      instance_side ++ class_side ++ Enum.map(Enum.reverse(ends), &closing/1)
  end

  defp comment(lines) do
    case lines |> Enum.join("\n") |> String.trim("\n") do
      "" -> []
      comment -> [comment]
    end
  end

  @inherited ~r/^(Inherited (?:class methods )?from \S+ \(\d+ methods\): )(.+)$/
  @more ~r/^Use (Beamtalk help: .+) for method details\.$/

  defp closing?(line), do: line =~ @inherited or line =~ @more

  defp closing(line) do
    line = Regex.replace(@inherited, line, "\\1`\\2`")
    Regex.replace(@more, line, "Use `\\1` for method details.")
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
