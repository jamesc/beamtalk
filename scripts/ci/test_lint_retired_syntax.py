# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for lint_retired_syntax.py (BT-6178): each rule fires on a sample, stays quiet on the
current form, and the allowlist and per-block marker exempt what they should."""

import unittest

import lint_retired_syntax as lint

# rule id -> (retired sample, current form)
SAMPLES = {
    "list-no-commas": ("xs := #(1 2 3)", "xs := #(1, 2, 3)"),
    "single-quote-string": ("s := 'text'", 's := "text"'),
    "comma-string-join": ('s := "foo" , "bar"', 's := "foo" ++ "bar"'),
    "bare-map-key": ("m := #{x => 1}", "m := #{#x => 1}"),
    "print-nl": ("3 printNl", 'Transcript show: "3"'),
    "println": ('Transcript println: "x"', 'Transcript show: "x"'),
    "trace": ('Transcript trace: "x"', 'Transcript show: "x"'),
    "trace-cr": ('Transcript traceCr: "x"', 'Transcript show: "x"'),
    "class-state": ("classState: n = 0", "state: n = 0"),
    "dnu-no-args": ("doesNotUnderstand: msg =>\n  nil", "doesNotUnderstand: sel args: args =>\n  nil"),
    "object-state": ("Object subclass: Foo\n  state: n = 0", "Actor subclass: Foo\n  state: n = 0"),
}


def fenced(code, lang="beamtalk"):
    return "```" + lang + "\n" + code + "\n```\n"


def ids(hits):
    return sorted({h.rule.id for h in hits})


class Rules(unittest.TestCase):
    def test_every_rule_has_a_sample(self):
        self.assertEqual(sorted(SAMPLES), sorted([r.id for r in lint.RULES] + [lint.OBJECT_STATE.id]))

    def test_each_rule_fires_on_its_sample(self):
        for rid, (bad, _) in SAMPLES.items():
            with self.subTest(rule=rid):
                self.assertIn(rid, ids(lint.scan_markdown("a.md", fenced(bad))))

    def test_each_rule_is_quiet_on_the_current_form(self):
        for rid, (_, good) in SAMPLES.items():
            with self.subTest(rule=rid):
                self.assertEqual(ids(lint.scan_markdown("a.md", fenced(good))), [])

    def test_message_names_the_current_form(self):
        for r in lint.RULES + [lint.OBJECT_STATE]:
            with self.subTest(rule=r.id):
                self.assertRegex(r.message, r"`")

    def test_hit_reports_line_number_inside_file(self):
        h = lint.scan_markdown("a.md", "prose\n\n" + fenced("ok := 1\ns := 'x'"))
        self.assertEqual([x.line for x in h], [5])


class Precision(unittest.TestCase):
    def quiet(self, code):
        self.assertEqual(lint.scan_markdown("a.md", fenced(code)), [], code)

    def test_cons_and_keyword_items_are_not_lists_without_commas(self):
        self.quiet("#(h | t) := xs")
        self.quiet("#(Tuple withAll: #(#a, #b))")
        self.quiet("#(#(16 size: 8), #(p spec: #binary))")
        self.quiet("#(Actor(Counter, 0.500.0))")
        self.quiet("#()")
        self.quiet("#(1)")
        self.quiet("#(x size)")
        self.quiet("#(self name)")

    def test_retired_text_in_strings_and_comments_is_ignored(self):
        self.quiet('s := "it\'s printNl, \'x\', #(1 2)"')
        self.quiet("x := 1  // was printNl, 'x', classState:")

    def test_multi_line_string_text_is_not_code(self):
        self.quiet('s := "line one\nit\'s \'x\' printNl\nend"')

    def test_code_after_a_multi_line_string_is_still_checked(self):
        h = lint.scan_markdown("a.md", fenced('s := "a\nb" ++ \'x\''))
        self.assertEqual([x.rule.id for x in h], ["single-quote-string"])

    def test_double_quote_character_literal_does_not_open_a_string(self):
        h = lint.scan_markdown("a.md", fenced("c := $\"  printNl"))
        self.assertEqual([x.rule.id for x in h], ["print-nl"])

    def test_longer_closing_fence(self):
        self.assertEqual(lint.scan_markdown("a.md", "```beamtalk\nx := 1\n`````\ns := 'x'\n"), [])

    def test_symbols_and_map_with_symbol_keys(self):
        self.quiet("m := #{#x => 1, #y => 2}")
        self.quiet('m := #{"x" => 1}')
        self.quiet("sel := #at:put:")

    def test_comma_in_list_is_not_a_string_join(self):
        self.quiet('xs := #("a", "b")')

    def test_value_subclass_with_state_free_fields_is_fine(self):
        self.quiet("Value subclass: P\n  field: x = 0")

    def test_object_state_stops_at_next_class(self):
        self.quiet("Object subclass: A\n  size => 1\nActor subclass: B\n  state: n = 0")

    def test_only_beamtalk_fences_are_scanned(self):
        for lang in ("erlang", "text", "smalltalk", ""):
            self.assertEqual(lint.scan_markdown("a.md", fenced("s := 'x'", lang)), [])

    def test_list_echo_in_brackets_is_what_the_repl_prints(self):
        # `// => ["a","b"]` is the real echo (tests/learn checks it); not a retired form.
        self.quiet('"a,b" split: ","  // => ["a","b"]')


class Exemptions(unittest.TestCase):
    def test_block_marker_exempts_the_next_block_only(self):
        text = "<!-- retired-syntax: shows the old form -->\n" + fenced("s := 'x'") + fenced("t := 'y'")
        h = lint.scan_markdown("a.md", text)
        self.assertEqual([x.line for x in h], [6])

    def test_marker_beside_a_btskip_marker_still_exempts(self):
        text = "<!-- retired-syntax: old -->\n<!-- btskip: not run -->\n" + fenced("s := 'x'")
        self.assertEqual(lint.scan_markdown("a.md", text), [])

    def test_prose_between_marker_and_fence_ends_the_run(self):
        text = "<!-- retired-syntax: old -->\nprose\n" + fenced("s := 'x'")
        self.assertEqual(len(lint.scan_markdown("a.md", text)), 1)

    def test_allowlist_skips_listed_file_and_reports_stale(self):
        hits = lint.scan_markdown("docs/ADR/0001-x.md", fenced("s := 'x'"))
        rest, stale = lint.apply_allowlist(hits, [("docs/ADR/0001-*.md", "old"), ("docs/ADR/0002-*.md", "old")])
        self.assertEqual(rest, [])
        self.assertEqual(stale, ["docs/ADR/0002-*.md"])

    def test_unlisted_file_still_fails(self):
        hits = lint.scan_markdown("docs/x.md", fenced("s := 'x'"))
        rest, _ = lint.apply_allowlist(hits, [("docs/ADR/*.md", "old")])
        self.assertEqual(len(rest), 1)


class DocComments(unittest.TestCase):
    SRC = (
        "Object subclass: Foo\n"
        "  /// Does a thing.\n"
        "  /// ```beamtalk\n"
        "  /// x := 'a'\n"
        "  /// ```\n"
        "  bar => 1\n"
        "  s := 'not a doc comment'\n"
    )

    def test_fenced_block_in_doc_comment_reports_the_file_line(self):
        h = lint.scan_doc_comments("a.bt", self.SRC)
        self.assertEqual([(x.line, x.rule.id) for x in h], [(4, "single-quote-string")])

    def test_marker_in_doc_comment_exempts_block(self):
        src = self.SRC.replace("  /// ```beamtalk", "  /// <!-- retired-syntax: old -->\n  /// ```beamtalk")
        self.assertEqual(lint.scan_doc_comments("a.bt", src), [])

    def test_correct_doc_comment_passes(self):
        self.assertEqual(lint.scan_doc_comments("a.bt", self.SRC.replace("'a'", '"a"')), [])


if __name__ == "__main__":
    unittest.main()
