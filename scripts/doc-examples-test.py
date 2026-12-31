#!/usr/bin/env python3
"""Test scripts/test-doc-examples.py: each check passes and fails when it should.

Usage:
    python3 scripts/doc-examples-test.py [--eu PATH]

Each test writes a small docs/ tree and runs the script on it with a real eu.
"""

import os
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

    def test_output_of_a_failed_example_is_not_counted(self):
        page = fence("eu", "x: 1  # => 2") + fence("yaml", "x: 1")
        self.fails(page, "0 examples and 0 outputs tested",
                   "1 outputs not tested")
        self.passes(page.replace("=> 2", "=> 1"), "1 examples and 1 outputs")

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
        self.passes(fence("eu", 'x: "a # => b"'))
        self.passes(fence("eu", 'x: "a', '# => b"', 'y: 1  # => 1'))
        self.fails(fence("eu", 'x: "a # => b"  # => "c"'), "differs")

    def test_arrow_in_commented_out_code_is_not_a_value(self):
        self.passes(fence("eu", "x: 1", "# z: 3  # => 3"))
        self.fails(fence("eu", "x: 1  # one  # => 1"), "inside a comment")

    def test_value_missing(self):
        self.fails(fence("eu", "1 + 1  # =>", "# 3"), "no value after it")
        self.fails(fence("eu", "x: 1  # =>"), "no value after it")

    def test_expression_that_starts_with_a_minus(self):
        page = fence("eu", "-5 abs") + fence("yaml", "5")
        self.passes(page)
        self.fails(page.replace("\n5\n", "\n6\n"), "differs")

    # Failures and warnings

    def test_error(self):
        self.fails(fence("eu", "x: missing"), "exit status 1", "missing")

    def test_expected_error(self):
        page = fence("eu,fails", "x: missing") + fence(
            "text", "error: unresolved variable 'missing'", "...")
        self.passes(page)
        self.fails(page.replace("'missing'", "'other'"), "message differs")
        self.fails(fence("eu,fails", "x: 1"), "it succeeds")

    def test_expected_error_in_an_expression(self):
        self.passes(fence("eu,fails", "x: missing", "x + 1"))
        page = fence("eu,fails", "x: 1", "x + nothing") + fence(
            "text", "error: unresolved variable 'nothing'", "...")
        self.passes(page, "1 examples and 1 outputs")
        self.fails(page.replace("'nothing'", "'other'"), "message differs")
        self.fails(fence("eu,fails", "x: 1", "x + 1"), "it succeeds")
        self.fails(fence("eu,fails", "x: missing", "1 + 1  # => 3"),
                   "cannot be checked")

    def test_warning(self):
        code = ["x: [[1, 2]] block"]
        self.fails(fence("eu", *code), "unexpected warning",
                   "type mismatch calling 'block'")
        self.passes(fence("eu,warns", *code))
        self.fails(fence("eu,warns", "x: 1"), "there is no warning")

    def test_warning_is_not_looked_for_in_the_output(self):
        page = fence("eu", 'warning: "x"') + fence("yaml", "warning: x")
        self.passes(page)
        self.fails(page.replace("```eu", "```eu,warns"), "there is no warning")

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
        self.fails("<!--\nnotest: why -->\n" + fence("eu,notest", "x: 1"),
                   "on the line that opens")

    def test_comment_never_closed(self):
        page = fence("eu", "x: 1") + "<!-- todo\n\n" + fence("eu", "x: gone")
        self.fails(page, "docs/page.md:4", "comment is never closed")
        self.fails({"page.md": page,
                    "development/doc-examples.md": pending("page.md")},
                   "comment is never closed")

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

    def test_import_with_a_comment_after_it(self):
        page = "<!-- doctest file=lib.eu\na: 7\n-->\n" + fence(
            "eu", '{ import: "lib.eu" }  # the library', "b: a", "b + 1  # => 8")
        self.passes(page)
        self.fails(page.replace("=> 8", "=> 9"), "differs")

    def test_file_with_a_name_the_script_uses(self):
        for name in ("example.eu", "checks.eu", "before-1.eu"):
            self.passes(fence(f"eu,file={name}", "a: 1") + fence("eu", "c: 3")
                        + fence("eu,continues", f'{{ import: "{name}" }}',
                                "b: a + c  # => 4"))

    def test_seed(self):
        self.passes(fence("eu,seed=1", "x: io.epoch-time number?"))

    def test_io(self):
        code = ['"echo hello" io.shell io.map(.exit-code)']
        self.passes(fence("eu,io", *code) + fence("yaml", "0"))
        self.fails(fence("eu", *code), "not permitted")

    def test_value_of_an_io_action(self):
        page = fence("eu,io", '"echo hello" io.shell io.map(.exit-code)  # => 0',
                     "n: 1 + 1  # => 2")
        self.passes(page)
        self.fails(page.replace("=> 0", "=> 1"), "differs", "actual: 0")
        self.fails(page.replace("=> 2", "=> 3"), "differs", "actual: 2")

    def test_field_that_nothing_performs(self):
        page = fence("eu,io", 'a: "echo hello" io.shell', "1 + 1  # => 2")
        self.fails(page, "unexpected warning", "'a' was not performed")
        self.passes(page.replace("eu,io", "eu,io,warns"))

    # Shell examples

    def test_shell(self):
        page = fence("sh", "echo 'a: 1' | eu yaml@- -e 'a + 1'") + fence(
            "yaml", "2")
        self.passes(page)
        self.fails(page.replace("\n2\n", "\n3\n"), "differs")
        self.fails(fence("sh", "eu --no-such-option"), "exit status")
        self.fails(fence("sh,fails", "eu -e 1"), "it succeeds")

    def test_shell_runs_only_known_commands(self):
        page = fence("sh", "eu -e 1", "rm -rf x") + fence("eu", "x: 1")
        status, output = run(page, "--verbose")
        self.assertEqual(status, 0, output)
        self.assertIn("runs rm", output)
        self.passes(fence("sh", "eu -e '1' 2>&1"), "1 examples")

    def test_shell_finds_every_command(self):
        for code in ("echo \"$(rm x; id)\"", "echo \"`rm x`\"", "echo $(rm x)",
                     "echo \"a $(echo \"$(rm x)\")\"", "echo a \\\n| rm x",
                     "a=$(rm x) eu -e 1", "(rm x)", "echo $'\\'' | rm x",
                     "echo `echo a # b` ; rm x", "echo \\$'a\\' | rm x",
                     "echo \"`echo \\`rm x\\``\"", "echo a\\`; rm x",
                     "echo ${x:- #} ; rm x", 'echo "${x:-" #"}" ; rm x',
                     'echo "$\\\n(rm x)"', "echo a \\>& rm x",
                     "cat <<E\necho it's\nE\nrm x; echo '",
                     "echo \"\\\"\" | rm x"):
            self.passes(fence("sh", code) + fence("eu", "x: 1"),
                        "1 examples", "1 skipped")
        for code in ("echo \"$(echo a; echo b)\"", "echo 'a $(rm x)'",
                     "echo a \\\n  b", "echo 'a `b` $'", "echo \\$'a'",
                     "echo \"\\$(rm x)\""):
            self.passes(fence("sh", code), "1 examples")

    def test_timeout_stops_every_process(self):
        name = f"doctest-{os.getpid()}"
        for page in (fence("sh", f"cat /dev/zero {name} > /dev/null; echo"),
                     fence("console", f"$ cat /dev/zero {name} > /dev/null; echo")):
            status, output = run(page, "--timeout", "1")
            self.assertEqual(status, 1, output)
            self.assertIn("no result after 1s", output)
            running = subprocess.run(["ps", "-A", "-o", "args"],
                                     capture_output=True, text=True).stdout
            self.assertNotIn(name, running)

    def test_console_runs_only_known_commands(self):
        page = fence("console", "$ echo a \\", "  b; rm x") + fence("eu", "x: 1")
        self.passes(page, "1 examples", "1 skipped")
        self.passes(fence("console", "$ echo a \\", "  b", "a b"), "1 examples")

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

    def test_background_command_is_stopped(self):
        name = f"doctest-{os.getpid()}-after"
        self.passes(fence("sh", f"cat /dev/zero {name} > /dev/null 2>&1 &",
                          "echo a"), "1 examples")
        running = subprocess.run(["ps", "-A", "-o", "args"],
                                 capture_output=True, text=True).stdout
        self.assertNotIn(name, running)

    def test_output_that_is_not_utf8(self):
        self.fails(fence("sh", "printf '\\377'"), "not UTF-8")

    def test_shell_warning_sent_to_the_output(self):
        page = fence("sh", "eu -e '[[1, 2]] block' 2>&1")
        self.fails(page, "unexpected warning")
        self.passes(page.replace("```sh", "```sh,warns"))
        page = fence("sh,fails", "eu -e missing 2>&1") + fence(
            "text", "error: unresolved variable 'missing'", "...")
        self.passes(page)
        self.fails(page.replace("'missing'", "'other'"), "differs")

    def test_warning_in_an_expression(self):
        page = fence("eu", "x: 1", "[[1, 2]] block elements count  # => 1")
        self.fails(page, "unexpected warning")
        page = page.replace("```eu", "```eu,warns") + fence(
            "text", "warning: type mismatch calling 'block'", "...")
        self.passes(page, "1 outputs tested")
        self.fails(page.replace("'block'", "'blob'"), "message differs")

    def test_string_over_several_lines(self):
        page = fence("eu", '"a', "", 'b"  # => c"a\\n\\nb"')
        self.passes(page)
        self.fails(page.replace("\\n\\n", "\\n"), "differs")
        self.passes(fence("eu", '"a  ', 'b"  # => c"a  \\nb"'))

    def test_io_action_without_a_value_is_run(self):
        code = ["n: 1", '"exit 3" io.shell io.map(_ + 1)']
        self.fails(fence("eu,io", *code), "exit status 1")
        self.passes(fence("eu,io,fails", *code))
        self.passes(fence("eu,io", "n: 1", '"exit 3" io.shell'))

    def test_pending_page_that_does_not_end(self):
        for info in ("eu", "eu,fails"):
            status, output = run({
                "page.md": fence(info, "f(x): f(x)", "y: f(1)"),
                "development/doc-examples.md": pending("page.md"),
            }, "--timeout", "1")
            self.assertEqual(status, 1, output)
            self.assertIn("no result after 1s", output)

    def test_pending_page_enforces_only_running(self):
        def check(text, status):
            code, output = run({"page.md": text, "development/doc-examples.md":
                                pending("page.md")})
            self.assertEqual(code, status, output)

        setup = "<!-- doctest setup\nbase: 1\n-->\n"
        check(fence("eu,typo", "x: missing"), 1)
        check(fence("eu", "x:", "1 + 1"), 0)
        check(fence("eu,typo", "x: 1"), 0)
        check(fence("eu", "xs: iterate(+ 1, 0)", "take(3)"), 0)
        check(fence("eu,typo,notest", "x: missing"), 0)
        check(fence("eu,fails", "x: missing") + fence("text", "wrong"), 0)
        check(fence("eu,fails", "x: 1"), 1)
        check(setup + fence("eu", "x: base  # => 2"), 0)
        check(setup + fence("eu", "x: base + missing  # => 2"), 1)
        check(fence("eu", "base: 1") + fence(
            "eu,continues", "x: base", "x + 1  # => 3"), 0)
        check(fence("eu", "base: 1") + fence(
            "eu,continues", "x: base", "x + missing  # => 3"), 1)

    def test_converted_page_is_named(self):
        pages = {"page.md": fence("eu", "x: 1"),
                 "development/doc-examples.md": pending("page.md")}
        self.passes(pages, "is converted")
        pages["development/doc-examples.md"] = pending("gone.md")
        self.passes(pages, "does not exist")

    def test_excluded_pages(self):
        self.passes({"page.md": fence("eu", "x: 1"),
                     "reference/prelude/supplements/sets.md": fence("", "?")}, "1 blocks")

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
