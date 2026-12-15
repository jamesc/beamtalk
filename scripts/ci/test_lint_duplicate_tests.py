# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for lint_duplicate_tests.py (BT-6321)."""
import os
import subprocess
import tempfile
import unittest

import lint_duplicate_tests as L

BODY = "    ?assertEqual({[<<\"a\">>, <<\"b\">>], <<>>}, some_mod:split(<<\"a\\nb\\n\">>))"


def erl(*tests):
    return "-module(m).\n" + "".join(f"\n{n}() ->\n{b}.\n" for n, b in tests)


class Extractors(unittest.TestCase):
    def test_erlang_ignores_comments_and_whitespace(self):
        src = erl(("a_test", BODY), ("b_test", "    %% note\n" + BODY.replace(", ", ",   ")))
        bodies = dict(L.erlang_tests(src))
        self.assertEqual(bodies["a_test"], bodies["b_test"])

    def test_erlang_string_contents_are_significant(self):
        src = erl(("a_test", BODY), ("b_test", BODY.replace("a\\nb", "a\\nc")))
        bodies = dict(L.erlang_tests(src))
        self.assertNotEqual(bodies["a_test"], bodies["b_test"])

    def test_erlang_percent_in_string_is_not_a_comment(self):
        src = erl(("a_test", '    ?assertEqual("50% off", f())'), ("b_test", '    ?assertEqual("50", f())'))
        bodies = dict(L.erlang_tests(src))
        self.assertNotEqual(bodies["a_test"], bodies["b_test"])

    def test_erlang_case_bodies_are_extracted(self):
        case = "-module(m).\nx_test() ->\n    case f() of\n        1 -> ok;\n        2 -> ok\n    end.\n"
        self.assertEqual([n for n, _ in L.erlang_tests(case)], ["x_test"])

    def test_erlang_only_zero_arity_test_functions(self):
        src = "-module(m).\nhelper() ->\n    ok.\nx_test(A) ->\n    A.\ny_test() ->\n    ok.\n"
        self.assertEqual([n for n, _ in L.erlang_tests(src)], ["y_test"])

    def test_rust_attributes_are_part_of_the_body(self):
        src = (
            "#[test]\nfn a() { f(1); }\n"
            "#[test]\n#[ignore]\nfn b() { f(1); }\n"
            "#[test]\nfn c() { // note\n  f( 1 ) ; }\n"
        )
        bodies = dict(L.rust_tests(src))
        self.assertEqual(sorted(bodies), ["a", "b", "c"])
        self.assertEqual(bodies["a"], bodies["c"])
        self.assertNotEqual(bodies["a"], bodies["b"])

    def test_rust_braces_in_strings_and_chars(self):
        src = '#[test]\nfn a() { let s = "}{"; let c = \'}\'; assert!(s.len() == 2); }\nfn not_a_test() {}\n'
        self.assertEqual([n for n, _ in L.rust_tests(src)], ["a"])

    def test_rust_non_test_functions_ignored(self):
        self.assertEqual(L.rust_tests("fn a() { f(1); }\n#[derive(Debug)]\nfn b() {}\n"), [])

    def test_bunit_methods_and_comments(self):
        src = (
            "TestCase subclass: T\n"
            "  testA =>\n    x := 1\n    self assert: x equals: 1\n\n"
            "  testB =>\n    // note\n    x := 1\n    self assert: x equals: 1\n"
            "  helper => 1\n"
        )
        bodies = dict(L.bunit_tests(src))
        self.assertEqual(sorted(bodies), ["testA", "testB"])
        self.assertEqual(bodies["testA"], bodies["testB"])

    def test_bunit_newline_separates_statements(self):
        src = "TestCase subclass: T\n  testA =>\n    a foo\n    bar\n  testB =>\n    a foo bar\n"
        bodies = dict(L.bunit_tests(src))
        self.assertNotEqual(bodies["testA"], bodies["testB"])

    def test_bunit_newline_next_to_a_string_separates_statements(self):
        src = 'TestCase subclass: T\n  testA =>\n    self foo: "a"\n    bar\n  testB =>\n    self foo: "a" bar\n'
        bodies = dict(L.bunit_tests(src))
        self.assertNotEqual(bodies["testA"], bodies["testB"])

    def test_bunit_double_slash_in_string_is_not_a_comment(self):
        src = 'TestCase subclass: T\n  testA =>\n    self assert: "http://a" equals: "x"\n  testB =>\n    self assert: "http:" equals: "x"\n'
        bodies = dict(L.bunit_tests(src))
        self.assertNotEqual(bodies["testA"], bodies["testB"])


BT = "TestCase subclass: T\n  testA =>\n    self assert: (Counter new increment) equals: 1\n"


class Repo(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = self.tmp.name
        subprocess.run(["git", "init", "-q"], cwd=self.root, check=True)

    def tearDown(self):
        self.tmp.cleanup()

    def write(self, rel, text):
        path = os.path.join(self.root, rel)
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path, "w", encoding="utf-8") as fh:
            fh.write(text)
        subprocess.run(["git", "add", rel], cwd=self.root, check=True)

    def groups(self):
        return L.find_groups(self.root)

    def test_groups_across_files_and_short_bodies_skipped(self):
        self.write("a_tests.erl", erl(("one_test", BODY), ("tiny_test", "    ok")))
        self.write("b_tests.erl", erl(("two_test", BODY), ("tiny2_test", "    ok")))
        groups = self.groups()
        self.assertEqual(len(groups), 1)
        (lang, _), members = next(iter(groups.items()))
        self.assertEqual(lang, "eunit")
        self.assertEqual([n for _, n in members], ["one_test", "two_test"])

    def test_generated_files_are_skipped(self):
        self.write("a_tests.erl", erl(("one_test", BODY)))
        self.write("b_tests.erl", "%% GENERATED by a script\n" + erl(("two_test", BODY)))
        self.assertEqual(self.groups(), {})

    def test_languages_do_not_mix(self):
        self.write("a.bt", "TestCase subclass: T\n  testA =>\n    self assert: (1 + 2 + 3 + 4) equals: 10\n")
        self.write("b.rs", "#[test]\nfn a() { self.assert(1 + 2 + 3 + 4, 10); }\n")
        self.assertEqual(self.groups(), {})

    def test_new_group_fails_and_allowlist_accepts_it(self):
        self.write("a_tests.erl", erl(("one_test", BODY)))
        self.write("b_tests.erl", erl(("two_test", BODY)))
        groups = self.groups()
        self.assertEqual(len(L.check(groups, {})), 1)
        (key,) = groups
        self.assertEqual(L.check(groups, {key: (1, 2)}), [])

    def test_stale_allowlist_entry_fails(self):
        self.write("a_tests.erl", erl(("one_test", BODY)))
        problems = L.check(self.groups(), {("eunit", "deadbeef0000"): (7, 2)})
        self.assertEqual(len(problems), 1)
        self.assertIn("stale", problems[0])

    def test_allowlist_parsing(self):
        self.write(L.ALLOWLIST, "# c\n\nrust | abc123 | 2 | because\n")
        self.assertEqual(L.read_allowlist(self.root), {("rust", "abc123"): (3, 2)})
        for bad in ("rust | abc123 | because\n", "rust | abc123 | two | why\n", "rust | abc | 2 | a\nrust | abc | 2 | b\n"):
            self.write(L.ALLOWLIST, bad)
            with self.assertRaises(SystemExit):
                L.read_allowlist(self.root)

    def test_new_copy_in_an_allowlisted_group_fails(self):
        for name in ("a", "b", "c"):
            self.write(f"{name}_tests.erl", erl((f"{name}_test", BODY)))
        groups = self.groups()
        (key,) = groups
        self.assertEqual(L.check(groups, {key: (1, 3)}), [])
        problems = L.check(groups, {key: (1, 2)})
        self.assertEqual(len(problems), 1)
        self.assertIn("3", problems[0])

    def test_same_body_in_another_project_is_not_a_copy(self):
        self.write("examples/one/test/c_test.bt", BT)
        self.write("examples/two/test/c_test.bt", BT)
        self.assertEqual(self.groups(), {})
        self.write("examples/one/test/d_test.bt", BT)
        self.assertEqual(len(self.groups()), 1)

    def test_same_crate_rust_copies_and_other_crates_do_not_mix(self):
        rs = "#[test]\nfn a() { assert_eq!(compute_something(1, 2, 3), 6); }\n"
        self.write("crates/x/src/a.rs", rs)
        self.write("crates/y/src/a.rs", rs)
        self.assertEqual(self.groups(), {})
        self.write("crates/x/src/b.rs", rs)
        self.assertEqual(len(self.groups()), 1)


if __name__ == "__main__":
    unittest.main()
