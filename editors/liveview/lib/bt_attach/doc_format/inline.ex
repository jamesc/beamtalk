# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.DocFormat.Inline do
  @moduledoc """
  The inline spans of a doc-comment (see `BtAttach.DocFormat`): `` `code` ``,
  `**bold**`, `*italic*` / `_italic_`, `~~struck~~`, `[text](url)`, `<url>` and
  `\\*` escapes. A newline in the text is a line break. An HTML comment is left out.

  The rules for what opens and closes emphasis are CommonMark's, so `a * b`,
  `snake_case_name` and `2*3*4` stay as they are.

  A link is made only for an `http:`, `https:` or `mailto:` address, and opens in a
  new tab, since the page it is on holds a session. Of any other link the text is
  shown: a path in a repository leads nowhere from the IDE. A caller that knows better
  can give another address for each (`address`). A picture is a link to it, too, and is
  never loaded.
  """

  @escapable ~c"!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~"
  @link ~r/^!?\[((?:\\.|`[^`]*`|\[[^\[\]]*\]|[^\[\]\\`])*+)\]\(\s*(?:<([^<>\n]*)>|((?:\\.|\([^()\s]*\)|[^()\s\\])*+))(?:\s+(?:"[^"]*"|'[^']*'))?\s*\)/

  @doc """
  The text as HTML, all of it escaped but for the tags of its spans.

  `class_link`, `code_link` and `address` are as the options of
  `BtAttach.DocFormat.to_html/2`.
  """
  @spec html(binary(), link, link, (binary() -> binary() | nil) | nil) :: iodata()
        when link: (binary() -> Phoenix.HTML.Safe.t() | nil) | nil
  def html(text, class_link \\ nil, code_link \\ nil, address \\ nil) do
    text
    |> scan(nil, "", [])
    |> Enum.map(&linked(&1, class_link, code_link, address))
    |> pair([])
    |> Enum.map(&node_html/1)
  end

  @doc "HTML-escape a text."
  @spec escape(binary()) :: binary()
  def escape(text), do: text |> Phoenix.HTML.html_escape() |> Phoenix.HTML.safe_to_string()

  # ── Nodes ────────────────────────────────────────────────────────────────────

  # Cut the text into nodes: `{:text, text}`, `{:html, iodata}` for a finished span,
  # and `{:run, character, count, opens?, closes?}` for a run that may be emphasis.
  # `{:class, name}` is the class an `@see` line names, `{:code, code}` a span of code, and
  # `{:link, label, url}` a link as it is written.
  # `before` is the character
  # before `text`, `plain` the text not yet in a node.
  defp scan("", _before, plain, nodes), do: Enum.reverse(flush(plain, nodes))

  defp scan(<<"\\", char, rest::binary>>, _before, plain, nodes) when char in @escapable,
    do: scan(rest, char, <<plain::binary, char>>, nodes)

  defp scan(<<"\n", rest::binary>>, _before, plain, nodes),
    do: scan(rest, ?\n, "", [{:html, "<br>"} | flush(plain, nodes)])

  # A name that goes on with `/`, or with `.` and a letter, is a path.
  defp scan(<<"@see", _::binary>> = text, before, plain, nodes) when before in [nil, ?\n] do
    case Regex.run(~r/^(@see\s+)([A-Z][A-Za-z0-9_]*)(?![A-Za-z0-9_\/]|\.[A-Za-z0-9_])/, text) do
      [all, see, class] ->
        scan(after_prefix(text, all), ?a, "", [{:class, class} | flush(plain <> see, nodes)])

      nil ->
        scan_char(text, before, plain, nodes)
    end
  end

  defp scan(<<"`", _::binary>> = text, _before, plain, nodes) do
    [ticks] = Regex.run(~r/^`+/, text)
    rest = after_prefix(text, ticks)

    # Not `String.split/3`, which looks for all of them first.
    case Regex.run(~r/(?<!`)#{ticks}(?!`)/, rest, return: :index) do
      [{at, size}] ->
        code = binary_part(rest, 0, at)
        rest = binary_part(rest, at + size, byte_size(rest) - at - size)
        scan(rest, ?`, "", [{:code, code} | flush(plain, nodes)])

      nil ->
        scan(rest, ?`, plain <> ticks, nodes)
    end
  end

  defp scan(<<char, _::binary>> = text, before, plain, nodes) when char in ~c"[!" do
    case Regex.run(@link, text) do
      [all, label | url] ->
        scan(after_prefix(text, all), ?), "", [
          {:link, label, url |> List.last() |> unescape()} | flush(plain, nodes)
        ])

      nil ->
        scan_char(text, before, plain, nodes)
    end
  end

  defp scan(<<"<!--", rest::binary>> = text, before, plain, nodes) do
    case :binary.split(rest, "-->") do
      [_comment, rest] -> scan(rest, before, plain, nodes)
      [_no_end] -> scan_char(text, before, plain, nodes)
    end
  end

  defp scan(<<"<", _::binary>> = text, before, plain, nodes) do
    with [all, url] <- Regex.run(~r/^<([a-zA-Z][a-zA-Z0-9+.-]*:[^\s<>]*)>/, text),
         true <- safe?(url) do
      node = {:html, link(escape(url), url)}
      scan(after_prefix(text, all), ?>, "", [node | flush(plain, nodes)])
    else
      _ -> scan_char(text, before, plain, nodes)
    end
  end

  defp scan(<<char, _::binary>> = text, before, plain, nodes) when char in ~c"*_~" do
    [run] = Regex.run(~r/^#{Regex.escape(<<char>>)}+/, text)
    rest = after_prefix(text, run)
    {opens, closes} = flanks(char, before, first(rest))
    count = byte_size(run)

    # `~` is struck text in pairs only.
    if char == ?~ and count != 2,
      do: scan(rest, char, plain <> run, nodes),
      else: scan(rest, char, "", [{:run, char, count, opens, closes} | flush(plain, nodes)])
  end

  defp scan(text, before, plain, nodes), do: scan_char(text, before, plain, nodes)

  defp scan_char(<<char::utf8, rest::binary>>, _before, plain, nodes),
    do: scan(rest, char, <<plain::binary, char::utf8>>, nodes)

  # Bytes that are not UTF-8 are for `escape/1` to deal with, as any other text.
  defp scan_char(<<byte, rest::binary>>, _before, plain, nodes),
    do: scan(rest, ??, <<plain::binary, byte>>, nodes)

  defp linked({:link, label, url}, _class_link, _code_link, address) do
    url = if address, do: address.(url) || "", else: url
    label = unlinked(label)
    # A picture without a description would be a link that nobody sees.
    {:html, link(if(String.trim(label) == "", do: escape(url), else: label), url)}
  end

  defp linked({:class, name}, class_link, _code_link, _address) do
    case class_link && class_link.(name) do
      nil -> {:text, name}
      link -> {:html, Phoenix.HTML.Safe.to_iodata(link)}
    end
  end

  defp linked({:code, code}, _class_link, code_link, _address) do
    case code_link && code_link.(code) do
      nil -> {:html, code(code)}
      link -> {:html, Phoenix.HTML.Safe.to_iodata(link)}
    end
  end

  defp linked(node, _class_link, _code_link, _address), do: node

  defp flush("", nodes), do: nodes
  defp flush(plain, nodes), do: [{:text, plain} | nodes]

  defp after_prefix(text, prefix),
    do: binary_part(text, byte_size(prefix), byte_size(text) - byte_size(prefix))

  defp first(<<char::utf8, _::binary>>), do: char
  defp first(_), do: nil

  # Whether a run can open and can close emphasis, by the characters around it.
  defp flanks(char, before, next) do
    left = not space?(next) and (not punctuation?(next) or space?(before) or punctuation?(before))

    right =
      not space?(before) and (not punctuation?(before) or space?(next) or punctuation?(next))

    if char == ?_,
      do:
        {left and (not right or punctuation?(before)), right and (not left or punctuation?(next))},
      else: {left, right}
  end

  defp space?(nil), do: true
  defp space?(char), do: <<char::utf8>> =~ ~r/^\s$/u

  defp punctuation?(nil), do: false
  defp punctuation?(char), do: <<char::utf8>> =~ ~r/^[\p{P}\p{S}]$/u

  # ── Emphasis ─────────────────────────────────────────────────────────────────

  # Pair each run that closes with the nearest one before it that opens. `done` has
  # the nodes so far, the last one first.
  defp pair([], done), do: Enum.reverse(done)

  defp pair([{:run, char, count, opens, true} = run | rest], done) do
    case Enum.split_while(done, &(not opens?(&1, run))) do
      {inner, [{:run, _, open_count, _, open_closes} | done]} ->
        used = if open_count >= 2 and count >= 2, do: 2, else: 1
        node = {:html, wrap(char, used, inner |> Enum.reverse() |> Enum.map(&node_html/1))}
        done = [node | left({:run, char, open_count - used, true, open_closes}, done)]
        pair(left({:run, char, count - used, opens, true}, rest), done)

      {_, []} ->
        pair(rest, [run | done])
    end
  end

  defp pair([node | rest], done), do: pair(rest, [node | done])

  defp left({:run, _, 0, _, _}, nodes), do: nodes
  defp left(run, nodes), do: [run | nodes]

  # When one of the two runs can both open and close, their lengths must not add up
  # to a multiple of 3, unless both are one: `*a**b*` is one emphasis.
  defp opens?({:run, char, count, true, closes}, {:run, char, close_count, close_opens, _}) do
    not (closes or close_opens) or rem(count + close_count, 3) != 0 or
      (rem(count, 3) == 0 and rem(close_count, 3) == 0)
  end

  defp opens?(_node, _run), do: false

  defp wrap(?~, _used, html), do: ["<del>", html, "</del>"]
  defp wrap(_char, 2, html), do: ["<strong>", html, "</strong>"]
  defp wrap(_char, 1, html), do: ["<em>", html, "</em>"]

  # ── Rendering ────────────────────────────────────────────────────────────────

  defp node_html({:text, text}), do: escape(text)
  defp node_html({:html, html}), do: html
  defp node_html({:run, char, count, _, _}), do: String.duplicate(<<char>>, count)

  # One space at each end sets off code that starts or ends with a backtick.
  defp code(code) do
    code = String.replace(code, "\n", " ")
    code = if code =~ ~r/^ .*\S.* $/, do: String.slice(code, 1..-2//1), else: code
    ["<code>", escape(code), "</code>"]
  end

  # A link has no other link in it. The author's own `<` is escaped, so what is taken
  # out here are the tags of `link/2`.
  defp unlinked(label),
    do: label |> html() |> IO.iodata_to_binary() |> String.replace(~r/<\/?a\b[^>]*>/, "")

  defp link(html, url) do
    if safe?(url),
      do: [
        "<a href=\"",
        escape(url),
        "\" target=\"_blank\" rel=\"noopener noreferrer\">",
        html,
        "</a>"
      ],
      else: html
  end

  defp safe?(url), do: url =~ ~r/^(https?:\/\/|mailto:)[^\s\x00-\x1f]+\z/i

  defp unescape(url), do: String.replace(url, ~r/\\([[:punct:]])/, "\\1")
end
