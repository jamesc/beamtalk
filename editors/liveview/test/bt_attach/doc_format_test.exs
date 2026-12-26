# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.DocFormatTest do
  @moduledoc """
  Unit tests for the System Browser doc-comment renderer (BT-2558). Runs in the
  bare `mix test` lane — pure functions, no workspace node.
  """
  use ExUnit.Case, async: true

  alias BtAttach.DocFormat

  # Render to a plain string for assertions.
  defp html(doc) do
    case DocFormat.to_html(doc) do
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

  describe "inline spans" do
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
