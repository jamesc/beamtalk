# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.DocFormatTest do
  @moduledoc """
  Unit tests for the doc-comment renderer (BT-2558). Runs in the
  bare `mix test` lane — pure functions, no workspace node.
  """
  use ExUnit.Case, async: true

  alias BtAttach.DocFormat

  defp escape(text), do: text |> Phoenix.HTML.html_escape() |> Phoenix.HTML.safe_to_string()

  # Render to a plain string for assertions.
  defp html(doc, opts \\ []) do
    case DocFormat.to_html(doc, opts) do
      nil -> nil
      safe -> Phoenix.HTML.safe_to_string(safe)
    end
  end

  test "a line that is an HTML comment is not shown, except in code" do
    doc =
      "Before.\n<!-- btskip: `agent` is not bound -->\n```beamtalk\nagent run\n<!-- kept -->\n```"

    shown = html(doc)

    assert shown =~ "Before."
    refute shown =~ "btskip"
    assert shown =~ "agent run"
    assert shown =~ "kept"
    assert html("Text:\n\n    <p>\n    <!-- indented -->\n    </p>") =~ "indented"
    assert html("Text that\n    <!-- note -->\n    goes on") =~ ">Text that goes on</p>"
    refute html("- item\n    <!-- note -->\n- more") =~ "note"
  end

  test "a comment is not shown wherever it starts and ends, except in code" do
    p = &~s(<p class="doc-p">#{&1}</p>)

    for {doc, shown} <- [
          {"a<!-- b --> c <!--d-->", p.("a c ")},
          {"<!-- a --> b", p.("b")},
          {"<!-- a --> <!-- b -->", ""},
          {"<!-- a\n\n- b\n--> c\n\nd", p.("c") <> p.("d")},
          {"a <!-- b\nc --> d", p.("a  d")},
          {"`<!-- a -->`", p.("<code>&lt;!-- a --&gt;</code>")},
          {"```text\n<!-- a -->\n```",
           ~s(<pre class="doc-code other"><code>&lt;!-- a --&gt;</code></pre>)},
          {"## A <!-- b -->", ~s(<h4 class="doc-h">A </h4>)},
          {"- a <!-- b -->\n- <!-- c -->\n- d",
           ~s(<ul class="doc-list"><li>a </li><li></li><li>d</li></ul>)},
          {"[<!-- a -->](mailto:a@b.c)",
           p.(
             ~s(<a href="mailto:a@b.c" target="_blank" rel="noopener noreferrer">mailto:a@b.c</a>)
           )},
          # Without an end it is none.
          {"a <!-- b", p.("a &lt;!-- b")}
        ],
        do: assert({doc, html(doc)} == {doc, shown})
  end

  test "with `comments`, a comment is shown as the text it is" do
    doc = "Before.\n<!-- do this -->\nAfter `<!--`.\n\n```\n<!-- code -->\n```"
    shown = doc |> DocFormat.to_html(comments: true) |> Phoenix.HTML.safe_to_string()
    assert shown =~ "Before. &lt;!-- do this --&gt; After <code>&lt;!--</code>."
    assert shown =~ "<code>&lt;!-- code --&gt;"
    refute shown =~ "\x01"
  end

  describe "a text made to be slow or large" do
    @kib 1024

    test "is shown as it is written, soon" do
      columns = String.duplicate("|a", 500)

      texts = [
        "#{columns}\n#{String.duplicate("|-", 500)}\n#{String.duplicate("a\n", 9 * @kib)}",
        String.duplicate("<!--\n", 50 * @kib),
        String.duplicate("*a_ ", 64 * @kib),
        String.duplicate(">", 256 * @kib)
      ]

      # At the same time, as each may take all of its time.
      shown =
        texts
        |> Enum.map(&Task.async(fn -> html(&1) end))
        |> Task.await_many(30_000)

      for {text, html} <- Enum.zip(texts, shown),
          do: assert(html == ~s(<div class="doc-plain">#{escape(text)}</div>))
    end

    test "is laid out as ever if it is only long" do
      text = "# Title\n\n" <> String.duplicate("Some *prose* with `code` in it.\n\n", 4 * @kib)
      assert html(text) =~ "<h3 class=\"doc-h\">Title</h3><p class=\"doc-p\">Some <em>prose</em>"
      # In one paragraph, too.
      spans = html(String.duplicate("`A` ", 8 * @kib))
      assert length(String.split(spans, "<code>A</code>")) == 8 * @kib + 1
    end
  end

  describe "a control on each Beamtalk example" do
    defp with_control(
           doc,
           control \\ &{:safe, ["<b>", String.length(&1) |> to_string(), "</b>"]}
         ),
         do: doc |> DocFormat.to_html(control: control) |> Phoenix.HTML.safe_to_string()

    test "is beside a fenced block marked beamtalk" do
      assert with_control("Text.\n\n```beamtalk\na := 1\na + 1\n```\nMore.") ==
               ~s(<p class="doc-p">Text.</p><div class="doc-example"><pre class="doc-code">) <>
                 ~s(<code>a := 1\na + 1</code></pre><b>12</b></div><p class="doc-p">More.</p>)

      for fence <- ["``` beamtalk", "  ```beamtalk", "```beamtalk title"],
          do: assert(with_control(fence <> "\nx\n```") =~ "<b>1</b>")
    end

    test "is on no other block, and leaves it as it is without the control" do
      for doc <- [
            "```erlang\nfoo().\n```",
            "```bash\nls\n```",
            "```\nplain\n```",
            "```beamtalkish\nx\n```",
            "```beamtalk\n\n```",
            "Examples\n\n    c increment",
            "# Head\n\n- `one`\n- two"
          ],
          do: assert(with_control(doc) == html(doc))
    end

    test "gets the text as written, while the page gets it escaped" do
      code = ~s|"<script>alert('x')</script>" & 'y'|
      test = self()

      out =
        with_control("```beamtalk\n#{code}\n```", fn text ->
          send(test, {:code, text})
          text
        end)

      assert_received {:code, ^code}
      refute out =~ "<script"
    end

    test "never puts the language of a block, or anything after it, on the page" do
      out = with_control("```beamtalk <img src=x onerror=alert(1)>\nx\n```")
      refute out =~ "img"
      assert out =~ "<b>1</b>"
      refute html("```<script>\nx\n```") =~ "script"
    end
  end

  describe "empty input" do
    test "nil renders nothing" do
      assert DocFormat.to_html(nil) == nil
    end

    test "blank / whitespace-only renders nothing" do
      assert DocFormat.to_html("") == nil
      assert DocFormat.to_html("   \n  \n") == nil
    end
  end

  describe "block structure" do
    test "a paragraph becomes a doc-p" do
      assert html("A simple sentence.") =~ ~s(<p class="doc-p">A simple sentence.</p>)
    end

    test "ATX headings render as capped doc headings" do
      out = html("## Examples")
      assert out =~ ~s(<h4 class="doc-h">Examples</h4>)
    end

    test "fenced code blocks render verbatim in a doc-code pre" do
      out = html("Intro text.\n\n```beamtalk\nc increment\n```")
      assert out =~ ~s(<p class="doc-p">Intro text.</p>)
      assert out =~ ~s(<pre class="doc-code"><code>c increment</code></pre>)
    end

    test "bare CR and CRLF line endings are normalised" do
      # Classic-Mac (\r) and Windows (\r\n) newlines split into clean blocks —
      # no trailing carriage returns left to misparse a heading or blank line.
      out = html("## Heading\r\rBody text.")
      assert out =~ ~s(<h4 class="doc-h">Heading</h4>)
      assert out =~ ~s(<p class="doc-p">Body text.</p>)

      out_crlf = html("## Heading\r\n\r\nBody text.")
      assert out_crlf =~ ~s(<h4 class="doc-h">Heading</h4>)
      assert out_crlf =~ ~s(<p class="doc-p">Body text.</p>)
    end

    test "unordered list items group into a single doc-list" do
      out = html("- first\n- second")
      assert out =~ ~s(<ul class="doc-list">)
      assert out =~ "<li>first</li>"
      assert out =~ "<li>second</li>"
      # One list, not one per item.
      assert out |> String.split("<ul") |> length() == 2
    end
  end

  describe "indented code blocks (BT-2650)" do
    test "a block in another language is not Beamtalk" do
      other = ~s(<pre class="doc-code other"><code>)

      for doc <- ["```markdown\n## Logger\n```", "```erlang\nfoo().\n```", "~~~text\nx\n~~~"] do
        assert html(doc) =~ other
        assert html(doc, bare_code: :text) =~ other
      end

      for opts <- [[], [bare_code: :text]],
          do:
            assert(html("```beamtalk\nx foo\n```", opts) =~ ~s(<pre class="doc-code"><code>x foo))
    end

    test "a block without a language is Beamtalk in a doc-comment only" do
      for doc <- ["```\nLogger directly: x\n```", "Text\n\n    Logger directly: x"] do
        assert html(doc) =~ ~s(<pre class="doc-code"><code>)
        assert html(doc, bare_code: :text) =~ ~s(<pre class="doc-code other"><code>)
      end
    end

    test "a 4-space-indented block renders as a doc-code pre" do
      out = html("Examples\n\n    c increment\n    c value")
      assert out =~ ~s(<p class="doc-p">Examples</p>)
      assert out =~ ~s(<pre class="doc-code"><code>c increment\nc value</code></pre>)
    end

    test "a tab-indented block renders as a doc-code pre" do
      out = html("Examples\n\n\tc increment")
      assert out =~ ~s(<pre class="doc-code"><code>c increment</code></pre>)
    end

    test "the common 4-space indent is stripped but inner indentation is preserved" do
      out = html("    line one\n        nested")
      assert out =~ ~s(<pre class="doc-code"><code>line one\n    nested</code></pre>)
    end

    test "an indented block mixed with paragraphs splits correctly" do
      out = html("Intro paragraph.\n\n    code here\n\nTrailing paragraph.")
      assert out =~ ~s(<p class="doc-p">Intro paragraph.</p>)
      assert out =~ ~s(<pre class="doc-code"><code>code here</code></pre>)
      assert out =~ ~s(<p class="doc-p">Trailing paragraph.</p>)
      # The trailing prose is a paragraph, not folded into the code block.
      refute out =~ ~s(Trailing paragraph.</code>)
    end

    test "a blank line interior to an indented block is preserved" do
      out = html("    first\n\n    second")
      assert out =~ ~s(<pre class="doc-code"><code>first\n\nsecond</code></pre>)
    end

    test "a blank between two indented blocks separated by prose is not pulled into the first" do
      # The blank after "first block" precedes a non-indented prose line, so it
      # ends the first code block — it must NOT be swallowed just because a later
      # indented block exists (the `Enum.find_value`/`false` lookahead bug).
      out = html("    first block\n\nregular prose\n\n    second block")
      assert out =~ ~s(<pre class="doc-code"><code>first block</code></pre>)
      assert out =~ ~s(<pre class="doc-code"><code>second block</code></pre>)
      assert out =~ ~s(<p class="doc-p">regular prose</p>)
      # No spurious trailing newline pulled into the first block.
      refute out =~ ~s(<code>first block\n</code>)
    end

    test "indented code escapes its contents" do
      out = html("    <b>not bold</b>")
      refute out =~ "<b>not bold</b>"
      assert out =~ ~s(<pre class="doc-code"><code>&lt;b&gt;not bold&lt;/b&gt;</code></pre>)
    end

    test "fenced code still works alongside the indented-code path" do
      out = html("```\nfenced code\n```")
      assert out =~ ~s(<pre class="doc-code"><code>fenced code</code></pre>)
    end

    test "a list item's indented text is not misread as code" do
      out = html("- item one\n- item two")
      assert out =~ ~s(<ul class="doc-list">)
      refute out =~ ~s(<pre class="doc-code">)
    end

    test "a ## Options section renders heading plus option bullets (BT-4341)" do
      out =
        html(
          "Fetch a URL with options.\n\n## Options\n- `#timeout` (Integer, default `5000`) — request timeout in milliseconds.\n- `#retries` (Integer, default `3`) — times to retry on failure."
        )

      assert out =~ ~s(<h4 class="doc-h">Options</h4>)
      assert out =~ ~s(<ul class="doc-list">)
      assert out =~ "<code>#timeout</code>"
      assert out =~ "<code>#retries</code>"
      assert out =~ "<code>5000</code>"
      assert out =~ "<code>3</code>"
    end
  end

  describe "@see lines" do
    defp see(doc, opts \\ []) do
      link = &if &1.class == "Actor" and &1.selector != "x", do: {:safe, ["[", &1.name, "]"]}
      {:safe, html} = DocFormat.to_html(doc, Keyword.put_new(opts, :see, link))
      IO.iodata_to_binary(html)
    end

    test "are one list at the end" do
      doc = """
      Text.

      @see Actor (for `x` and <b>)
      @see Actor#withTimeout: (for y)
      @see Actor - z
      @see Missing, too
      @see Actor#x
      @see docs/a.md

      ## Examples
      """

      assert see(doc) ==
               ~s(<p class="doc-p">Text.</p><h4 class="doc-h">Examples</h4>) <>
                 ~s(<h4 class="doc-h">See also</h4><ul class="doc-see">) <>
                 "<li>[Actor]: for <code>x</code> and &lt;b&gt;</li>" <>
                 "<li>[Actor » withTimeout:] for y</li><li>[Actor] - z</li>" <>
                 "<li>Missing, too</li><li>Actor » x</li><li>docs/a.md</li></ul>"

      refute see("Text.") =~ "See also"
    end

    test "without `:see` have no links, and with `see: false` are text" do
      assert html("@see <Actor>\n@see Object") =~ "<li>&lt;Actor&gt;</li><li>Object</li>"
      assert see("a\n@see Actor", see: false) == ~s(<p class="doc-p">a @see Actor</p>)
    end
  end

  test "`:code_link` makes a link of a span of code, and of nothing else" do
    link = &if &1 == "Actor", do: {:safe, ["[", &1, "]"]}

    html = fn text ->
      {:safe, html} = DocFormat.to_html(text, code_link: link)
      IO.iodata_to_binary(html)
    end

    assert html.("An `Actor`, an Actor and `Actor spawn`") =~
             "An [Actor], an Actor and <code>Actor spawn</code>"

    assert html.("- `Actor`") =~ "[Actor]"
    assert html.("| a |\n|---|\n| `Actor` |") =~ "[Actor]"
    refute html.("```\nActor\n```") =~ "["
    # A link has no other link in it.
    assert html.("[`Actor`](https://a.example)") =~ "<code>Actor</code></a>"
  end

  test "`:address` says where a link or a picture leads, wherever it is" do
    address = fn
      "nowhere" -> nil
      "script" -> "javascript:alert(1)"
      path -> "https://x.test/#{path}"
    end

    html = fn text ->
      {:safe, html} = DocFormat.to_html(text, address: address)
      IO.iodata_to_binary(html)
    end

    link = &~s(<a href="https://x.test/#{&1}" target="_blank" rel="noopener noreferrer">#{&2}</a>)

    for text <- ["[a](b)", "# [a](b)", "* [a](b)", "| [a](b) |\n| - |", "> [a](b)"],
        do: assert(html.(text) =~ link.("b", "a"))

    assert html.("![a](b.png)") =~ link.("b.png", "a")
    assert html.("![](b.png)") =~ link.("b.png", "https://x.test/b.png")
    assert html.("[![a](b.png)](c)") =~ ~s(<p class="doc-p">#{link.("c", "a")}</p>)
    # A small text whose links are long together is shown as it is written.
    assert DocFormat.to_html(String.duplicate("[](a)", 400),
             address: fn _ -> "https://x.test/" <> String.duplicate("b", 100_000) end
           ) == DocFormat.plain(String.duplicate("[](a)", 400))

    assert html.("[a](nowhere) [b](script)") == ~s(<p class="doc-p">a b</p>)
    refute html.("![a](b.png)") =~ "<img"
  end

  describe "lists" do
    test "an item goes on in the next line, indented by any amount or not at all" do
      for indent <- ["", " ", "  ", "    ", "        ", "\t"] do
        assert html("- one\n#{indent}goes on\n#{indent}and on\n- two") ==
                 ~s(<ul class="doc-list"><li>one goes on and on</li><li>two</li></ul>)
      end
    end

    test "nest, by indent" do
      assert html("- a\n  - b\n    goes on\n    1. c\n- d") ==
               ~s(<ul class="doc-list"><li>a<ul class="doc-list"><li>b goes on) <>
                 ~s(<ol class="doc-list"><li>c</li></ol></li></ul></li><li>d</li></ul>)
    end

    test "are numbered, from the number they start with" do
      assert html("1. one\n2. two\ngoes on\n3. three") ==
               ~s(<ol class="doc-list"><li>one</li><li>two goes on</li><li>three</li></ol>)

      assert html("3) x\n4) y") =~ ~s(<ol class="doc-list" start="3"><li>x</li>)
    end

    test "a wrapped line that starts with a number is no list, one that starts with 1. is" do
      assert html("removals (ADR\n0112) go on") ==
               ~s{<p class="doc-p">removals (ADR 0112) go on</p>}

      assert html("Steps:\n1. one") =~ "<ol"
    end

    test "are as compact with blank lines between the items, and end at other text" do
      assert html("- a\n\n- b\n\nText") ==
               ~s(<ul class="doc-list"><li>a</li><li>b</li></ul><p class="doc-p">Text</p>)

      assert html("- a\n* b") |> String.split("<ul") |> length() == 3
    end

    test "an item has other blocks: a paragraph, an example, a table" do
      assert html("- a\n\n  more\n- b") =~ ~s(<li>a<p class="doc-p">more</p></li><li>b</li>)
      assert html("- a\n\n      code") =~ ~s(<li>a<pre class="doc-code"><code>code</code></pre>)

      out = with_control("- a:\n  ```beamtalk\n  x foo:\n    1\n\n  y\n  ```\n  more\n- b")

      assert out =~
               ~s(<li>a:<div class="doc-example"><pre class="doc-code"><code>x foo:\n  1\n\ny</code>)

      assert out =~ ~s(</div><p class="doc-p">more</p></li><li>b</li>)
    end

    test "only a paragraph goes on without the indent, at any depth" do
      after_list = ~s(</li></ul><p class="doc-p">Text</p>)
      assert html("- | a |\n  |---|\n  | 1 |\nText") =~ "</table></div>" <> after_list
      assert html("- Title\n  ===\nText") =~ "Title</h3>" <> after_list
      assert html("> | a |\n> |---|\nText") =~ ~s(</blockquote><p class="doc-p">Text</p>)
      assert html("> a\n>\nText") =~ ~s(</blockquote><p class="doc-p">Text</p>)
      assert html("- a\n  - b\n    - c\n\n      more\nText") =~ ~s(<p class="doc-p">more Text</p>)
    end

    test "a line without the indent is text of the paragraph, even one like an underline" do
      assert html("- a\n===") =~ "<li>a ===</li>"
      assert html("> - a\n===\nb") =~ "<li>a === b</li>"
      refute html("> <!--a\nb | c- 1. \n    #  ---> \n<!--\nb | c\n#  ") =~ "\0"
      assert html("- - a\nx\n      - ```\ny") =~ ~r{</ul><p class="doc-p">y</p>$}
      assert html("> a\nb\n> | h |\n> |---|\ny") =~ ~r{</blockquote><p class="doc-p">y</p>$}
      assert html("> <!--\nb\n> -->") =~ ~s{</blockquote><p class="doc-p">b</p><blockquote}
      assert html("> a\n<!-- b\nc -->\nd") =~ ~r{>a</p></blockquote><p class="doc-p">d</p>$}
      assert html("- ```\n  <!--\n  ```\n  a\nb") =~ "a b"
      assert html("- a\0\n\0b") =~ "<li>a\uFFFD \uFFFDb</li>"
    end

    test "with ragged lines in one paragraph are quick at any depth" do
      for c <- ["c", "[:x | x]"] do
        doc = "- a\n  - a\n    - a\n" <> String.duplicate("b\n      #{c}\n  d\n", 60)
        {time, _} = :timer.tc(fn -> html(doc) end)
        assert time < 2_000_000
      end
    end

    test "code in an item ends with the item" do
      assert html("- a\n\n      x\nText") =~
               ~s(<code>x</code></pre></li></ul><p class="doc-p">Text</p>)

      assert html("- a\n  ```\n  x\nText") =~
               ~s(<code>x</code></pre></li></ul><p class="doc-p">Text</p>)
    end
  end

  describe "tables" do
    test "have a heading, rows of as many cells, and an alignment" do
      assert html("| A | B | C |\n|---|:-:|--:|\n| 1 | `x` | 3 | 4 |\n| 5 |\nText | too") ==
               ~s(<div class="doc-table"><table><thead><tr><th>A</th><th class="doc-center">B</th>) <>
                 ~s(<th class="doc-right">C</th></tr></thead><tbody><tr><td>1</td>) <>
                 ~s(<td class="doc-center"><code>x</code></td><td class="doc-right">3</td></tr>) <>
                 ~s(<tr><td>5</td><td class="doc-center"></td><td class="doc-right"></td></tr>) <>
                 ~s(<tr><td>Text</td><td class="doc-center">too</td><td class="doc-right"></td></tr>) <>
                 ~s(</tbody></table></div>)
    end

    test "need no bars at the ends, may follow text, and end at a blank line" do
      out = html("Modes:\na | b\n--|--\n1 | 2\n\nText")
      assert out =~ ~s(<p class="doc-p">Modes:</p><div class="doc-table">)
      assert out =~ ~s(<td>1</td><td>2</td></tr></tbody></table></div><p class="doc-p">Text</p>)
    end

    test "a bar in a cell is written with a backslash, in code too" do
      assert html("| a |\n|---|\n| `x \\| y` \\| z |") =~ "<td><code>x | y</code> | z</td>"
    end

    test "a row of dashes is a row" do
      out = html("| a | b |\n|---|---|\n| x | y |\n| - | - |")
      assert out =~ "<tr><td>x</td><td>y</td></tr><tr><td>-</td><td>-</td></tr>"
    end

    test "text with a bar is not one, nor are rows without a matching heading" do
      refute html("a | b\nc | d") =~ "<table"
      refute html("a | b | c\n---|---") =~ "<table"
    end

    test "escape the author's text" do
      out = html("| <b>a</b> |\n|---|\n| <img src=x> |")
      assert out =~ "&lt;b&gt;a&lt;/b&gt;"
      refute out =~ "<img"
    end
  end

  describe "other blocks" do
    test "a quote, a rule and an underlined heading" do
      assert html("> a\n> - b\ngoes on\n\nText") ==
               ~s(<blockquote class="doc-quote"><p class="doc-p">a</p><ul class="doc-list">) <>
                 ~s(<li>b goes on</li></ul></blockquote><p class="doc-p">Text</p>)

      assert html("a\n\n---\n\nb") =~ ~s(<hr class="doc-rule">)
      assert html("Title\n=====\nb") == ~s(<h3 class="doc-h">Title</h3><p class="doc-p">b</p>)
    end

    test "a comment over more lines is not shown; one that never ends is text" do
      assert html("a\n<!-- b\n```\nc -->\nd") == ~s(<p class="doc-p">a d</p>)
      assert html("<!-- b") == ~s(<p class="doc-p">&lt;!-- b</p>)
    end
  end

  describe "links" do
    test "to the web or a mail address open in a new tab" do
      assert html("See [the *docs*](https://a.b/c_(d)?e=1&f=2 \"t\").") ==
               ~s{<p class="doc-p">See <a href="https://a.b/c_(d)?e=1&amp;f=2" target="_blank" } <>
                 ~s(rel="noopener noreferrer">the <em>docs</em></a>.</p>)

      assert html("<https://a.b>") =~ ~s(<a href="https://a.b" )
      assert html("[m](mailto:a@b.c)") =~ ~s(<a href="mailto:a@b.c" )
    end

    test "have no other link or image in them" do
      for label <- ["![a](https://i.j)", "[a](https://i.j)", "<https://i.j>"] do
        out = html("[*b* #{label}](https://a.b)")
        assert length(String.split(out, "<a ")) == 2
        assert out =~ ~s(<a href="https://a.b" )
        assert out =~ ~r/<em>b<\/em> (a|https:\/\/i\.j)<\/a>/
      end
    end

    test "with any other address show their text only" do
      for url <- [
            "javascript:alert(1)",
            "JaVaScRiPt:alert(1)",
            "<java\tscript:alert(1)>",
            "\\javascript:alert(1)",
            "data:text/html,x",
            "vbscript:x",
            "file:///etc/passwd",
            "//evil.example",
            "docs/ADR/0001.md",
            "#part"
          ],
          do: assert(html("[text](#{url})") == ~s{<p class="doc-p">text</p>})

      refute html("<javascript:alert(1)>") =~ "<a"
    end

    test "cannot leave their attribute, nor hold a tag" do
      out = html(~s|[<b>x</b>](https://a.b/"onclick="alert(1)) [y](<https://a.b/ onx=1>)|)
      assert out =~ ~s{href="https://a.b/&quot;onclick=&quot;alert(1)"}
      assert out =~ "&lt;b&gt;x&lt;/b&gt;"
      assert length(String.split(out, "<a ")) == 2
    end

    test "are not made of a block's type or a list in the code" do
      assert html("`[a](https://b.c)` and #[1, 2](x y)") ==
               ~s{<p class="doc-p"><code>[a](https://b.c)</code> and #[1, 2](x y)</p>}
    end
  end

  test "no input makes any tag or attribute but the renderer's own" do
    :rand.seed(:exsss, {7, 2, 13})

    parts =
      ["<script>", "<img src=x onerror=y>", "\"", "'", "&", "[a](", "https://x.y", "javascript:z"] ++
        [")", "<", ">", "`", "**", "*", "_", "~~", "\\", "|", "|---|", "\n", "\n\n", "- ", "1. "] ++
        [
          "    ",
          "\t",
          "> ",
          "```",
          "```beamtalk ",
          "<!--",
          "-->",
          "# ",
          "text",
          " ",
          "é",
          <<0xE2>>
        ]

    own =
      ~r/<\/?(p|h[3-6]|ul|ol|li|pre|code|div|table|thead|tbody|tr|th|td|blockquote|strong|em|del)>|<\/a>|<(hr|p|h[3-6]|ul|ol|pre|div|th|td|blockquote) class="doc-[a-z]+( other)?"( start="\d+")?>|<br>|<a href="(https?:\/\/|mailto:)[^"<>\s]+" target="_blank" rel="noopener noreferrer">/

    for _ <- 1..3000 do
      doc = Enum.map_join(1..Enum.random(1..25), fn _ -> Enum.random(parts) end)
      rest = String.replace(html(doc) || "", own, "")
      refute rest =~ ~r/[<>"]/, "#{inspect(doc)} gives #{inspect(rest)}"
    end
  end

  describe "inline spans" do
    test "emphasis goes over lines and code, and the text of names and sums stays" do
      assert html("a *b\nc* **`d` e**") ==
               ~s(<p class="doc-p">a <em>b c</em> <strong><code>d</code> e</strong></p>)

      for text <- ["snake_case_name", "2 * 3 * 4", "a ** b", "~> 1.2 ~> 2", "`open"],
          do: assert(html(text) == ~s{<p class="doc-p">#{escape(text)}</p>})

      assert html("***a*** ~~b~~ \\*c\\*") ==
               ~s(<p class="doc-p"><em><strong>a</strong></em> <del>b</del> *c*</p>)

      assert html("`` a`b ``") =~ "<code>a`b</code>"
    end

    test "two spaces or a backslash at the end of a line break it" do
      assert html("a  \nb\\\nc\nd") == ~s(<p class="doc-p">a<br>b<br>c d</p>)
    end

    test "inline code, bold and italic" do
      assert html("use `foo`") =~ "use <code>foo</code>"
      assert html("**bold** here") =~ "<strong>bold</strong> here"
      assert html("an *italic* word") =~ "an <em>italic</em> word"
      assert html("an _italic_ word") =~ "an <em>italic</em> word"
    end

    test "emphasis markers inside a code span stay literal" do
      out = html("`a * b * c`")
      assert out =~ "<code>a * b * c</code>"
      refute out =~ "<em>"
    end
  end

  describe "HTML escaping (no injection)" do
    test "author angle brackets are escaped, never emitted as tags" do
      out = html("Danger <script>alert(1)</script> here")
      refute out =~ "<script>"
      assert out =~ "&lt;script&gt;"
    end

    test "code blocks escape their contents too" do
      out = html("```\n<b>not bold</b>\n```")
      refute out =~ "<b>not bold</b>"
      assert out =~ "&lt;b&gt;not bold&lt;/b&gt;"
    end

    test "ampersands are escaped" do
      assert html("Tom & Jerry") =~ "Tom &amp; Jerry"
    end
  end

  describe "fidelity guard (BT-2651 / BT-2652)" do
    # The in-repo doc pipeline is byte-faithful end to end (verified: valid UTF-8,
    # single `\n`). These lock that in so a future change can't reintroduce
    # mojibake or double-spaced code blocks. The HTTPClient corruption reported in
    # the IDE was a stale beamtalk-http build (see BT-2651/BT-2652, related
    # BT-2653), not an in-repo bug — so there is nothing to "repair" here, only to
    # guard against regression.
    test "non-ASCII characters render intact (no mojibake)" do
      out = html("HTTPClient — an é client 🚀")
      assert out =~ "—"
      assert out =~ "é"
      assert out =~ "🚀"
      # `â` is the tell-tale of UTF-8 bytes mis-decoded as latin1.
      refute out =~ "â"
    end

    test "non-ASCII inside a code block renders intact" do
      out = html("```\nresp ok  // ⇒ true\n```")
      assert out =~ "⇒"
      refute out =~ "â"
    end

    test "a single-newline multi-line code block stays single-spaced" do
      out = html("```\nresp := client get\nresp ok\n```")
      assert out =~ ~s(<pre class="doc-code"><code>resp := client get\nresp ok</code></pre>)
      # No blank line inserted between consecutive code lines.
      refute out =~ "resp := client get\n\nresp ok"
    end
  end
end
