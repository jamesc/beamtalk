# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.DocFormat do
  @moduledoc """
  Render a Beamtalk doc-comment as a small, safe HTML documentation block (BT-2558).

  `browse_class_definition` carries a class' comment and `browse_method_source` a
  method's `///` doc-comment (the same text `Beamtalk help:` / `help:selector:`
  reads). Both are Markdown. `beamtalk doc` renders them with a CommonMark parser;
  this module gives the same structure for what doc-comments use (BT-7213):

    * ATX (`#` .. `######`) and underlined headings
    * fenced and indented code blocks
    * bulleted and numbered lists, nested, with items that go on over more lines
      or hold other blocks
    * tables
    * block quotes, rules and paragraphs
    * the inline spans of `BtAttach.DocFormat.Inline`

  The blocks follow CommonMark, with these differences: a fence may be indented by
  any amount, a table may follow a line of text directly, and a list item's first
  paragraph is never put in a `<p>`, so a list is as compact with blank lines
  between its items as without.

  Every piece of author text is HTML-escaped, so a doc-comment can never inject
  HTML — the only tags emitted are the ones this module and `Inline` produce. HTML
  in a comment is shown as text, but an HTML comment is not shown, except in code. The
  result is a `Phoenix.HTML`-safe tuple, ready to render directly in
  a HEEx template.

  A caller can put a control of its own on each Beamtalk example (the `:control`
  option). It gets the example's text as written, not escaped, and answers a
  `Phoenix.HTML.Safe` value; a HEEx template escapes the text it is given.

  The `@see` lines are shown as one list at the end (`BtAttach.DocFormat.See`), and a
  caller can make a link of what each names (the `:see` option).
  """

  import BtAttach.DocFormat.Inline, only: [escape: 1]

  alias BtAttach.DocFormat.Inline
  alias BtAttach.DocFormat.See

  @typedoc "A `Phoenix.HTML`-safe value, or `nil` when there is nothing to render."
  @type safe :: {:safe, iodata()} | nil

  # See `to_html/2`. An ordinary README of 256 KiB takes 0.2 s.
  @small 2_048
  @most_ms 2_000
  @most_words 16_000_000
  @most_html 4_000_000

  # Stands for the start of an HTML comment that is to be shown.
  @comment "\x01"

  @doc """
  Render a doc-comment string to a safe HTML block.

  Returns `nil` for `nil` / blank input (the caller renders no doc block), or a
  `{:safe, iodata}` tuple otherwise.

  With `:control`, a fenced block marked `beamtalk` that has any code is wrapped
  in a `doc-example` element, with what the function answers for its code after it.

  With `:see`, a class or a method that an `@see` line names is shown as what the function
  answers for it (a `t:BtAttach.DocFormat.See.t/0`), or as text when that is `nil`. With
  `see: false`, for a text that is no doc-comment, these lines are text like any other.

  With `:code_link`, a span of code in a paragraph, a list or a table is shown as what the
  function answers for its text, or as code when that is `nil`. `beamtalk doc` has no such
  links, so this is for other texts than doc-comments.

  With `:address`, a link or a picture leads to what the function answers for the address it
  has in the text, and is only text when that is `nil`.

  A block of code is Beamtalk if its fence says `beamtalk`, and in a doc-comment also if it
  names no language. With `bare_code: :text`, for other texts, one without a language is
  not. A block that isn't Beamtalk has the class `other`, and the page doesn't colour it.

  With `comments: true`, an HTML comment is shown as text. A few other things are left
  out all the same, such as the title of a link, a cell without a heading and what is
  behind the language of a fence. `plain/1` leaves out nothing.

  The author can be anyone, and a small text can be made so that laying it out takes
  minutes or gigabytes. So a text over #{@small} bytes, or any with `:address`, whose answers
  can be longer than the text, is laid out in a process of its own, with a limit on its time
  and memory. One that goes over a limit is shown as it is written.
  """
  @spec to_html(binary() | nil,
          control: (binary() -> Phoenix.HTML.Safe.t()) | nil,
          see: (See.t() -> Phoenix.HTML.Safe.t() | nil) | false | nil,
          code_link: (binary() -> Phoenix.HTML.Safe.t() | nil) | nil,
          address: (binary() -> binary() | nil) | nil,
          comments: boolean(),
          bare_code: :beamtalk | :text
        ) :: safe()
  def to_html(doc, opts \\ [])
  def to_html(nil, _opts), do: nil

  def to_html(doc, opts) when is_binary(doc) do
    opts = Map.new(opts)

    cond do
      blank?(doc) -> nil
      byte_size(doc) <= @small and opts[:address] == nil -> {:safe, lay_out(doc, opts)}
      true -> {:safe, limited(fn -> lay_out(doc, opts) end) || as_written(doc)}
    end
  end

  defp lay_out(doc, %{comments: true} = opts) do
    doc
    |> String.replace(@comment, "\uFFFD")
    |> String.replace("<!--", @comment)
    |> lay_out(%{opts | comments: false})
    |> IO.iodata_to_binary()
    |> String.replace(@comment, "&lt;!--")
  end

  defp lay_out(doc, %{see: false} = opts), do: doc |> lines() |> blocks([]) |> render(opts)

  defp lay_out(doc, opts) do
    {body, sees} = See.split(doc)
    [lay_out(body, Map.put(opts, :see, false)), see_also(sees, opts)]
  end

  defp see_also([], _opts), do: []

  defp see_also(sees, opts) do
    [
      block({:heading, 2, "See also"}, opts),
      ["<ul class=\"doc-see\">", Enum.map(sees, &["<li>", see(&1, opts), "</li>"]), "</ul>"]
    ]
  end

  # Any other text can have code and links in it.
  defp see(%{class: nil, name: text}, opts), do: inline(text, opts)

  defp see(see, opts) do
    link = opts[:see] && opts[:see].(see)
    [if(link, do: Phoenix.HTML.Safe.to_iodata(link), else: escape(see.name)), rest(see, opts)]
  end

  defp rest(%{rest: nil}, _opts), do: []

  # A keyword selector has its colon.
  defp rest(%{rest: {:about, text}, name: name}, opts),
    do: [if(String.ends_with?(name, ":"), do: " ", else: ": "), inline(text, opts)]

  defp rest(%{rest: {:then, text}}, opts),
    do: [if(text =~ ~r/^[.,:;]/, do: "", else: " "), inline(text, opts)]

  @doc "The text as it is written, as safe HTML."
  @spec plain(binary()) :: {:safe, iodata()}
  def plain(doc), do: {:safe, as_written(doc)}

  defp as_written(doc), do: ["<div class=\"doc-plain\">", escape(doc), "</div>"]

  # What `make` answers, as a binary, or `nil` if it takes too much of anything.
  defp limited(make) do
    task =
      Task.Supervisor.async_nolink(BtAttach.TaskSupervisor, fn ->
        Process.flag(:max_heap_size, %{
          size: @most_words,
          kill: true,
          error_logger: false,
          include_shared_binaries: true
        })

        IO.iodata_to_binary(make.())
      end)

    case Task.yield(task, @most_ms) || Task.shutdown(task, :brutal_kill) do
      {:ok, html} when byte_size(html) <= @most_html -> html
      _too_much -> nil
    end
  end

  # Before a line that is known to go on with a paragraph, whatever it looks like: one
  # that a list item or a quote took without its indent or marker. So the levels
  # inside don't find it out again, each by parsing. `to_html/2` takes the character
  # out of the author's text.
  @lazy "\0"

  defp lines(doc), do: doc |> String.replace(@lazy, "\uFFFD") |> String.split(~r/\r\n|\r|\n/)

  # ── Block parsing ──────────────────────────────────────────────────────────

  # Each step takes one block's lines off the front. The content of a list item or
  # a quote is parsed by the same function, with its indent or marker taken off.
  defp blocks([], acc), do: Enum.reverse(acc)

  defp blocks([line | rest] = lines, acc) do
    cond do
      blank?(line) ->
        blocks(rest, acc)

      # The start of its paragraph was in a comment that ends only now.
      lazy?(line) ->
        {block, rest} = take_paragraph(lines, [])
        blocks(rest, [block | acc])

      fence = fence(line) ->
        {code, rest} = take_fenced(rest, fence, [])
        blocks(rest, [{:code, fence.language, code} | acc])

      indent(line) >= 4 ->
        {code, rest} = take_indented(lines, [])
        blocks(rest, [{:code, nil, code} | acc])

      rest = after_comment(lines) ->
        blocks(rest, acc)

      heading = heading(line) ->
        blocks(rest, [heading | acc])

      rule?(line) ->
        blocks(rest, [:rule | acc])

      marker = marker(line) ->
        {items, rest} = take_items(lines, marker, [])
        blocks(rest, [{:list, marker.start, items} | acc])

      quote?(line) ->
        {quoted, rest} = take_quote(lines, false, [])
        blocks(rest, [{:quote, blocks(quoted, [])} | acc])

      table?(lines) ->
        {table, rest} = take_table(lines)
        blocks(rest, [table | acc])

      true ->
        {block, rest} = take_paragraph(rest, [line])
        blocks(rest, [block | acc])
    end
  end

  # Up to the closing fence. An unclosed fence goes on to the end, so that its
  # content is shown.
  defp take_fenced([], _fence, acc), do: {join(Enum.reverse(acc)), []}

  defp take_fenced([line | rest], fence, acc) do
    if closes?(line, fence),
      do: {join(Enum.reverse(acc)), rest},
      else: take_fenced(rest, fence, [unindent(line, fence.indent) | acc])
  end

  # A blank line is part of indented code only when more of the code follows.
  defp take_indented(lines, acc) do
    {blank, rest} = Enum.split_while(lines, &blank?/1)

    case rest do
      [line | rest] ->
        if indent(line) >= 4,
          do: take_indented(rest, [unindent(line, 4) | Enum.map(blank, fn _ -> "" end) ++ acc]),
          else: {join(Enum.reverse(acc)), lines}

      [] ->
        {join(Enum.reverse(acc)), []}
    end
  end

  # The items that have the same kind of marker.
  defp take_items([line | rest] = lines, %{kind: kind} = first, acc) do
    case not rule?(line) and marker(line) do
      %{kind: ^kind} = marker ->
        {content, rest} = take_item(rest, marker.width, false, [marker.text])
        take_items(rest, first, [blocks(content, []) | acc])

      _ ->
        case blank?(line) && Enum.drop_while(rest, &blank?/1) do
          [_ | _] = next when acc != [] ->
            # Blank lines between two items; those after the last one end the list.
            if same_list?(hd(next), kind),
              do: take_items(next, first, acc),
              else: {Enum.reverse(acc), lines}

          _ ->
            {Enum.reverse(acc), lines}
        end
    end
  end

  defp take_items([], _first, acc), do: {Enum.reverse(acc), []}

  defp same_list?(line, kind), do: not rule?(line) and match?(%{kind: ^kind}, marker(line))

  # The lines of one item: those indented to its text, and a line that is not but
  # goes on with its paragraph. `open` is whether the lines so far are known to end
  # in a paragraph.
  defp take_item([], _width, _open, acc), do: {Enum.reverse(acc), []}

  defp take_item([line | rest] = lines, width, open, acc) do
    cond do
      blank?(line) ->
        next = Enum.find(rest, &(not blank?(&1)))

        if next && indent(next) >= width,
          do: take_item(rest, width, false, ["" | acc]),
          else: {Enum.reverse(acc), lines}

      indent(line) >= width ->
        line = unindent(line, width)
        take_item(rest, width, open and plain?(line), [line | acc])

      rest = after_comment(lines) ->
        take_item(rest, width, open, acc)

      lazy?(line) ->
        take_item(rest, width, true, [line | acc])

      # Any number is the next item's here, not only 1.
      marker(line) == nil and not starts_block?(lines) and (open or open?(acc)) ->
        take_item(rest, width, true, [@lazy <> line | acc])

      true ->
        {Enum.reverse(acc), lines}
    end
  end

  # `open` is as for `take_item/4`.
  defp take_quote([], _open, acc), do: {Enum.reverse(acc), []}

  defp take_quote([line | rest] = lines, open, acc) do
    cond do
      quote?(line) ->
        line = String.replace(line, ~r/^\s*> ?/, "")
        take_quote(rest, open and plain?(line), [line | acc])

      lazy?(line) ->
        take_quote(rest, true, [line | acc])

      not blank?(line) and after_comment(lines) == nil and not starts_block?(lines) and
          (open or open?(acc)) ->
        take_quote(rest, true, [@lazy <> line | acc])

      true ->
        {Enum.reverse(acc), lines}
    end
  end

  # Whether the line surely goes on with an open paragraph and leaves it open, for the
  # levels inside too: they take off more of the indent. With dashes and bars it may be
  # the second line of a table there, or an underline.
  defp plain?(line) do
    line = String.trim_leading(line)

    not (blank?(line) or line =~ ~r/^([|:\-\s]+|=+\s*)$/ or String.contains?(line, "<!--") or
           marker(line) != nil or starts_other?(line))
  end

  defp lazy?(line), do: String.starts_with?(line, @lazy)

  # Whether lines, the last one first, end in a paragraph that can go on. One with the
  # start of a comment can't: a later line may end the comment.
  defp open?([last | _] = lines) do
    text = if not blank?(last), do: lines |> Enum.reverse() |> blocks([]) |> last_paragraph()
    text != nil and not (String.contains?(text, "<!--") and in_comment?(lines))
  end

  defp in_comment?(lines) do
    line = Enum.find(lines, &(not lazy?(&1) and String.contains?(&1, ["<!--", "-->"])))
    line != nil and line =~ ~r/^[\s>*+\-\d.)]*<!--(?!.*-->)/
  end

  # The text of the paragraph that the blocks end in, or `nil`.
  defp last_paragraph(blocks) do
    case List.last(blocks) do
      {:paragraph, text} -> text
      {:list, _, items} -> last_paragraph(List.last(items))
      {:quote, blocks} -> last_paragraph(blocks)
      _ -> nil
    end
  end

  # A paragraph goes on to a blank line or another block. Indented code is no such
  # block: a wrapped line may be indented. `acc` has its lines, the last one first.
  defp take_paragraph([], acc), do: {paragraph(acc), []}

  defp take_paragraph([line | rest] = lines, acc) do
    cond do
      lazy?(line) -> take_paragraph(rest, [String.trim_leading(line, @lazy) | acc])
      # Before the others, so that a fence in a comment does not end the paragraph.
      rest = after_comment(lines) -> take_paragraph(rest, acc)
      line =~ ~r/^ {0,3}=+\s*$/ -> {{:heading, 1, text(acc)}, rest}
      line =~ ~r/^ {0,3}-+\s*$/ -> {{:heading, 2, text(acc)}, rest}
      blank?(line) or starts_block?(lines) -> {paragraph(acc), lines}
      true -> take_paragraph(rest, [line | acc])
    end
  end

  defp paragraph(lines), do: {:paragraph, text(lines)}

  # Two spaces or a backslash at the end of a line break it: the one newline in the text
  # that `Inline` gets.
  defp text([last | before]) do
    Enum.reduce(before, String.trim(last), fn line, text ->
      if line =~ ~r/(  |\\)$/,
        do: "#{line |> String.trim() |> String.trim_trailing("\\")}\n#{text}",
        else: "#{String.trim(line)} #{text}"
    end)
  end

  # Whether the first of the lines starts a block that ends a paragraph.
  defp starts_block?([line | _] = lines), do: starts_other?(line) or table?(lines)

  # The same but for a table: a row of a table may be all dashes.
  defp starts_other?(line) do
    fence(line) != nil or heading(line) != nil or rule?(line) or quote?(line) or
      interrupts?(marker(line))
  end

  # A line of prose can start with a number and a dot, so only 1 starts a list there.
  defp interrupts?(nil), do: false
  defp interrupts?(marker), do: marker.start in [nil, 1]

  # ── Tables ───────────────────────────────────────────────────────────────────

  defp table?([head, delimiters | _]) do
    indent(head) < 4 and String.contains?(head, "|") and
      delimiters =~ ~r/^\s*\|?\s*:?-+:?\s*(\|\s*:?-+:?\s*)*\|?\s*$/ and
      length(cells(head)) == length(cells(delimiters))
  end

  defp table?(_lines), do: false

  defp take_table([head, delimiters | rest]) do
    aligns = delimiters |> cells() |> Enum.map(&align/1)
    {rows, rest} = take_rows(rest, [])
    {{:table, aligns, cells(head), Enum.map(rows, &fit(cells(&1), aligns))}, rest}
  end

  defp take_rows([line | rest] = lines, acc) do
    if (blank?(line) or lazy?(line) or after_comment(lines)) || starts_other?(line),
      do: {Enum.reverse(acc), lines},
      else: take_rows(rest, [line | acc])
  end

  defp take_rows([], acc), do: {Enum.reverse(acc), []}

  # `\|` is a bar in a cell, in code too.
  defp cells(row) do
    row
    |> String.trim()
    |> String.replace(~r/^\||(?<!\\)\|$/, "")
    |> String.split(~r/(?<!\\)\|/)
    |> Enum.map(&(&1 |> String.trim() |> String.replace("\\|", "|")))
  end

  # A row has as many cells as the heading.
  defp fit(cells, aligns),
    do: Enum.take(cells ++ Enum.map(aligns, fn _ -> "" end), length(aligns))

  defp align(delimiter) do
    case {String.starts_with?(delimiter, ":"), String.ends_with?(delimiter, ":")} do
      {true, true} -> :center
      {false, true} -> :right
      _ -> nil
    end
  end

  # ── Rendering ────────────────────────────────────────────────────────────────

  defp render(blocks, opts), do: Enum.map(blocks, &block(&1, opts))

  defp block({:code, language, code}, opts) do
    control = opts[:control]
    beamtalk? = language == "beamtalk" or (language in [nil, ""] and opts[:bare_code] != :text)
    class = if beamtalk?, do: "doc-code", else: "doc-code other"
    pre = ["<pre class=\"", class, "\"><code>", escape(code), "</code></pre>"]

    if control != nil and language == "beamtalk" and not blank?(code) do
      control = code |> control.() |> Phoenix.HTML.Safe.to_iodata()
      ["<div class=\"doc-example\">", pre, control, "</div>"]
    else
      pre
    end
  end

  defp block({:heading, level, text}, opts) do
    tag = "h#{min(level + 2, 6)}"
    ["<", tag, " class=\"doc-h\">", Inline.html(text, nil, opts[:address]), "</", tag, ">"]
  end

  defp block({:list, nil, items}, opts),
    do: ["<ul class=\"doc-list\">", Enum.map(items, &item(&1, opts)), "</ul>"]

  defp block({:list, start, items}, opts) do
    start = if start != 1, do: " start=\"#{start}\"", else: ""
    ["<ol class=\"doc-list\"", start, ">", Enum.map(items, &item(&1, opts)), "</ol>"]
  end

  defp block({:table, aligns, head, rows}, opts) do
    [
      "<div class=\"doc-table\"><table><thead>",
      row("th", head, aligns, opts),
      "</thead><tbody>",
      Enum.map(rows, &row("td", &1, aligns, opts)),
      "</tbody></table></div>"
    ]
  end

  defp block({:quote, blocks}, opts),
    do: ["<blockquote class=\"doc-quote\">", render(blocks, opts), "</blockquote>"]

  defp block({:paragraph, text}, opts),
    do: ["<p class=\"doc-p\">", inline(text, opts), "</p>"]

  defp block(:rule, _opts), do: "<hr class=\"doc-rule\">"

  defp item([{:paragraph, text} | blocks], opts),
    do: [
      "<li>",
      inline(text, opts),
      render(blocks, opts),
      "</li>"
    ]

  defp item(blocks, opts), do: ["<li>", render(blocks, opts), "</li>"]

  defp row(tag, cells, aligns, opts) do
    cells =
      Enum.zip_with(cells, aligns, fn cell, align ->
        class = if align, do: " class=\"doc-#{align}\"", else: ""
        ["<", tag, class, ">", inline(cell, opts), "</", tag, ">"]
      end)

    ["<tr>", cells, "</tr>"]
  end

  defp inline(text, opts), do: Inline.html(text, opts[:code_link], opts[:address])

  # ── Lines ────────────────────────────────────────────────────────────────────

  defp blank?(line), do: String.trim(line) == ""

  defp join(lines), do: Enum.join(lines, "\n")

  # The columns of white space a line starts with; a tab goes to the next fourth.
  defp indent(line, column \\ 0)
  defp indent(<<" ", rest::binary>>, column), do: indent(rest, column + 1)
  defp indent(<<"\t", rest::binary>>, column), do: indent(rest, tab_stop(column))
  defp indent(_line, column), do: column

  # The line without its first `width` columns of white space, or as many as it has.
  defp unindent(line, width, column \\ 0)

  defp unindent(line, width, column) when column >= width,
    do: String.duplicate(" ", column - width) <> line

  defp unindent(<<" ", rest::binary>>, width, column), do: unindent(rest, width, column + 1)

  defp unindent(<<"\t", rest::binary>>, width, column),
    do: unindent(rest, width, tab_stop(column))

  defp unindent(line, _width, _column), do: line

  defp tab_stop(column), do: div(column, 4) * 4 + 4

  # The language is the first word after the fence.
  defp fence(line) do
    case Regex.run(~r/^\s*(`{3,}(?=[^`]*$)|~{3,})\s*(\S*)/, line) do
      [_, mark, language] -> %{mark: mark, language: language, indent: indent(line)}
      nil -> nil
    end
  end

  defp closes?(line, %{mark: mark}) do
    line = String.trim(line)
    String.starts_with?(line, mark) and String.trim(line, String.first(mark)) == ""
  end

  defp heading(line) do
    case Regex.run(~r/^ {0,3}(\#{1,6})(?:\s+(.*?))??(?:\s+\#+)?\s*$/, line) do
      [_, hashes | text] -> {:heading, String.length(hashes), Enum.join(text)}
      nil -> nil
    end
  end

  defp rule?(line), do: line =~ ~r/^ {0,3}([-*_])\s*(\1\s*){2,}$/

  defp quote?(line), do: line =~ ~r/^ {0,3}>/

  # The marker of a list item: its kind, the number of a numbered item, the columns
  # its text is indented by, and that text.
  defp marker(line) do
    case Regex.run(~r/^( {0,3})(?:([-*+])|(\d{1,9})([.)]))(\s+)(\S.*)$/, line) do
      [_, before, bullet, number, dot, space, text] ->
        # Text five or more columns after the marker is indented code.
        mark = before <> bullet <> number <> dot
        gap = indent(space, String.length(mark)) - String.length(mark)

        {gap, text} =
          if gap > 4, do: {1, String.duplicate(" ", gap - 1) <> text}, else: {gap, text}

        start = if number != "", do: String.to_integer(number)
        %{kind: bullet <> dot, start: start, width: String.length(mark) + gap, text: text}

      nil ->
        nil
    end
  end

  # The lines after an HTML comment that starts a line (`<!-- btskip: … -->`, a note to the
  # doc-example runner), with what is behind its end, or `nil` when the lines don't start
  # with one. `Inline` leaves out the others.
  defp after_comment([line | _] = lines) do
    if line =~ ~r/^\s*<!--/ do
      case Enum.drop_while(lines, &(not String.contains?(&1, "-->"))) do
        [last | rest] ->
          [_comment, after_it] = String.split(last, "-->", parts: 2)
          if blank?(after_it), do: rest, else: [String.trim_leading(after_it) | rest]

        [] ->
          nil
      end
    end
  end
end
