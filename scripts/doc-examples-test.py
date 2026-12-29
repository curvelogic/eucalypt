#!/usr/bin/env python3
"""Test scripts/test-doc-examples.py: each check passes and fails when it should.

Usage:
    python3 scripts/doc-examples-test.py [--eu PATH]

Each test writes a small docs/ tree and runs the script on it with a real eu.
"""

import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parent / "test-doc-examples.py"
EU: list[str] = []


def run(pages, *options):
    """Run the script on a docs tree; return (exit status, output)."""
    if isinstance(pages, str):
        pages = {"page.md": pages}
    with tempfile.TemporaryDirectory() as root:
        for name, text in pages.items():
            path = Path(root, "docs", name)
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text)
        result = subprocess.run(
            [sys.executable, str(SCRIPT), "--root", root, *EU, *options],
            capture_output=True, text=True, timeout=120)
    return result.returncode, result.stdout + result.stderr


def fence(info, *lines):
    return "\n".join([f"```{info}", *lines, "```", ""])


def pending(*pages):
    return "\n".join(["## Pages not yet converted", "",
                      *(f"- `docs/{page}`" for page in pages), ""])


class DocExamples(unittest.TestCase):
    def passes(self, pages, *expected):
        status, output = run(pages)
        self.assertEqual(status, 0, output)
        for text in expected:
            self.assertIn(text, output)

    def fails(self, pages, *expected):
        status, output = run(pages)
        self.assertEqual(status, 1, output)
        for text in expected:
            self.assertIn(text, output)

    # Outputs

    def test_output_block(self):
        page = fence("eu", "x: 1 + 1") + "\nprints\n\n" + fence("yaml", "x: 2")
        self.passes(page, "1 examples and 1 outputs tested")
        self.fails(page.replace("x: 2", "x: 3"), "docs/page.md:1",
                   "output on line 7", "differs")

    def test_output_layout_counts(self):
        self.fails(fence("eu", "x: [1]") + fence("yaml", "x:", "- 1"), "differs")

    def test_output_in_another_format(self):
        page = fence("eu", "x: 1") + fence("yaml", "x: 1") + fence("toml", "x = 1")
        self.passes(page, "2 outputs")
        self.fails(page.replace("x = 1", "x = 2"), "differs")

    def test_ellipsis_stands_for_lines(self):
        page = fence("eu", "a: 1 b: 2 c: 3") + fence("yaml", "...", "b: 2", "...")
        self.passes(page)
        self.fails(page.replace("b: 2\n...", "b: 9\n..."), "differs")

    def test_heading_separates_example_and_data(self):
        self.fails(fence("eu", "x: 1") + "\n## Next\n\n" + fence("yaml", "x: 1"),
                   "not the output of an example")

    def test_expression_alone(self):
        page = fence("eu", '"a" str.to-upper') + fence("yaml", "A")
        self.passes(page)
        self.fails(page.replace("\nA\n", "\nB\n"), "differs")
        self.fails(fence("eu", '"a" missing'), "unresolved")
        both = page.replace("upper", 'upper  # => "A"')
        self.passes(both)
        self.fails(both.replace('=> "A"', '=> "B"'), "value on line 1")
        self.passes(fence("eu", "{ doc: \"d\" }"))

    # Values beside `# =>`

    def test_value_of_expression(self):
        page = fence("eu", "xs: [3, 1]", "xs count   # => 2", "xs head  # => 3")
        self.passes(page)
        self.fails(page.replace("=> 3", "=> 4"), "value on line 3", "actual: 3")

    def test_value_of_declaration(self):
        page = fence("eu", 'x: "a" str.to-upper', '# => "A"')
        self.passes(page)
        self.fails(page.replace('"A"', '"B"'), 'actual: "A"')

    def test_value_distinguishes_symbol_and_string(self):
        self.fails(fence("eu", 'x: :a  # => "a"'), "differs")

    def test_value_over_several_lines(self):
        page = fence("eu", "x: {a: 1, b: 2}", "# => { a: 1,", "#      b: 2 }")
        self.passes(page)
        self.fails(page.replace("b: 2 }", "b: 3 }"), "differs")

    def test_value_after_metadata(self):
        page = fence("eu", "` { doc: \"d\" }", "x: 1 + 1  # => 2")
        self.passes(page)
        self.fails(page.replace("=> 2", "=> 3"), "differs")

    def test_value_that_cannot_be_checked(self):
        self.fails(fence("eu", "x: {", "  a: 1  # => 1", "}"),
                   "cannot be checked")
        self.fails(fence("eu", "f(x): x  # => 1"), "cannot be checked")

    def test_expression_without_a_value_is_run(self):
        self.fails(fence("eu", "x: 1", "x + nothing-here"), "unresolved")

    def test_arrow_in_a_string_is_not_a_value(self):
        self.passes(fence("eu", 'x: "a#=> b"'))

    # Failures and warnings

    def test_error(self):
        self.fails(fence("eu", "x: missing"), "exit status 1", "missing")

    def test_expected_error(self):
        page = fence("eu,fails", "x: missing") + fence(
            "text", "error: unresolved variable 'missing'", "...")
        self.passes(page)
        self.fails(page.replace("'missing'", "'other'"), "message differs")
        self.fails(fence("eu,fails", "x: 1"), "it succeeds")

    def test_warning(self):
        code = ["x: { a: 1 a: 2 }"]
        self.fails(fence("eu", *code), "unexpected warning", "duplicate key")
        self.passes(fence("eu,warns", *code))
        self.fails(fence("eu,warns", "x: 1"), "there is no warning")

    # Skipping

    def test_notest_needs_a_reason(self):
        page = fence("eu,notest", "x: missing")
        self.fails(page, "without a reason")
        self.passes("<!-- notest: a fragment -->\n" + page + fence("eu", "x: 1"),
                    "1 skipped with a reason")

    def test_reason_belongs_to_the_next_block_only(self):
        self.fails("<!-- notest: why -->\n\nprose\n\n"
                   + fence("eu,notest", "x: 1"), "without a reason")

    def test_fence_names(self):
        self.fails(fence("", "x"), "no fence name", "1 untagged")
        self.fails(fence("eucalypt", "x: 1"), "unknown fence name")
        self.fails(fence("eu,notset", "x: 1"), "unknown fence option")
        self.fails("```eu\nx: 1\n", "never closed")

    def test_misspelt_comment(self):
        self.fails("<!-- doctest setpu\nx: 1\n-->\n" + fence("eu", "y: 1"),
                   "comment not understood")

    # Context

    def test_setup(self):
        page = "<!-- doctest setup\nbase: 40\n-->\n" + fence(
            "eu", "x: base + 2") + fence("yaml", "x: 42")
        self.passes(page)
        self.fails(page + "<!-- doctest setup none -->\n"
                   + fence("eu", "x: base"), "docs/page.md:11", "unresolved")

    def test_continues(self):
        page = fence("eu", "base: 40") + fence(
            "eu,continues", "x: base + 2", "x  # => 42")
        self.passes(page)
        self.fails(page.replace(",continues", ""), "unresolved")

    def test_files(self):
        page = fence("yaml,file=data.yaml", "a: 1") + fence(
            "sh", "eu data.yaml") + fence("yaml", "a: 1")
        self.passes(page, "1 files")
        self.fails(page.replace("file=data", "file=other"), "could not read")
        self.passes("<!-- doctest file=data.yaml\na: 7\n-->\n" + fence(
            "eu", '{ import: "data.yaml" }', "b: a  # => 7"))
        self.fails(fence("yaml,file=../data.yaml", "a: 1")
                   + fence("eu", "x: 1"), "outside")

    def test_seed(self):
        self.passes(fence("eu,seed=1", "x: io.epoch-time number?"))

    def test_io(self):
        code = ['"echo hello" io.shell io.map(.exit-code)']
        self.passes(fence("eu,io", *code) + fence("yaml", "0"))
        self.fails(fence("eu", *code), "not permitted")

    # Shell examples

    def test_shell(self):
        page = fence("sh", "echo 'a: 1' | eu yaml@- -e 'a + 1'") + fence(
            "yaml", "2")
        self.passes(page)
        self.fails(page.replace("\n2\n", "\n3\n"), "differs")
        self.fails(fence("sh", "eu --no-such-option"), "exit status")

    def test_shell_runs_only_known_commands(self):
        page = fence("sh", "eu -e 1", "rm -rf x") + fence("eu", "x: 1")
        status, output = run(page, "--verbose")
        self.assertEqual(status, 0, output)
        self.assertIn("runs rm", output)
        self.passes(fence("sh", "eu -e '1' 2>&1"), "1 examples")

    def test_console(self):
        page = fence("console", "$ eu -e '1 + 1'", "---", "2", "$ eu -e 3", "3")
        self.passes(page)
        self.fails(page.replace("\n2\n", "\n4\n"), "differs")

    # Pages not yet converted

    def test_pending_page_waits(self):
        pages = {"page.md": fence("", "x") + fence("eu", "x: 1"),
                 "development/doc-examples.md": pending("page.md")}
        self.passes(pages, "1 problems on 1 pages")

    def test_pending_page_still_has_to_run(self):
        pages = {"page.md": fence("", "x") + fence("eu", "x: missing"),
                 "development/doc-examples.md": pending("page.md")}
        status, output = run(pages)
        self.assertEqual(status, 1, output)
        self.assertIn("exit status 1", output)
        self.assertNotIn("is converted", output)

    def test_converted_page_is_named(self):
        pages = {"page.md": fence("eu", "x: 1"),
                 "development/doc-examples.md": pending("page.md")}
        self.passes(pages, "is converted")
        pages["development/doc-examples.md"] = pending("gone.md")
        self.passes(pages, "does not exist")

    def test_excluded_pages(self):
        self.passes({"page.md": fence("eu", "x: 1"),
                     "superpowers/plan.md": fence("", "?")}, "1 blocks")

    def test_counts_add_up(self):
        _, output = run(fence("eu", "x: 1") + fence("yaml", "x: 1")
                        + fence("", "?") + fence("rust", "fn"))
        numbers = [int(n) for n in re.findall(
            r"(\d+) (?:blocks|examples|outputs|files|skipped|untagged)", output)]
        self.assertEqual(numbers, [4, 1, 1, 0, 1, 1], output)


if __name__ == "__main__":
    if "--eu" in sys.argv:
        at = sys.argv.index("--eu")
        EU = ["--eu", str(Path(sys.argv[at + 1]).resolve())]
        del sys.argv[at : at + 2]
    unittest.main()
