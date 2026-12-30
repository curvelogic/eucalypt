#!/usr/bin/env python3
"""Test the examples in the documentation by running them.

Every fenced block in a page under docs/ (EXCLUDED apart) is run,
compared with what `eu` prints, saved for another example to read, or
skipped with a written reason. docs/development/doc-examples.md describes
the fence names, options and comments an author uses, and lists the pages
not yet converted.

Usage:
    python3 scripts/test-doc-examples.py [options] [PAGE...]

Options:
    --eu PATH       The eu binary (default: a build in target/, else PATH)
    --timeout N     Seconds allowed for each command (default: 10)
    --jobs N        Examples run at once (default: the number of CPUs)
    --verbose       Name every block and what became of it
    --problems      Show each problem on the pages not yet converted
    --file PAGE     The same as naming PAGE
"""

import argparse
import concurrent.futures
import contextlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
from collections import Counter
from dataclasses import dataclass, field
from pathlib import Path
from typing import Optional

PROJECT = Path(__file__).resolve().parent.parent

# The page that holds the conventions and the list of unconverted pages.
CONVENTIONS = "docs/development/doc-examples.md"
PENDING_HEADING = "## Pages not yet converted"

# Reports and plans, and text that `eu doc` copies into the prelude pages.
EXCLUDED = ("docs/superpowers/", "docs/reference/prelude/supplements/")

# Data formats: a block of one is an example's output, or a file, and never
# goes unexplained. The value is the `-x` format that writes it.
DATA = {
    "yaml": "yaml",
    "json": "json",
    "toml": "toml",
    "edn": "edn",
    "html": "html",
    "csv": None,
    "xml": None,
    "jsonl": None,
}
# Blocks that nothing here can run.
OTHER = {"rust", "js", "elisp", "lua", "markdown"}
KNOWN = {"eu", "sh", "console", "text"} | set(DATA) | OTHER

FLAGS = {"notest", "fails", "warns", "continues", "io"}
VALUES = {"seed", "file"}

# Commands a shell example may use and still be run.
SHELL_COMMANDS = {"eu", "echo", "printf", "cat"}

ANSI = re.compile(r"\x1b\[[0-9;]*m")
# A shell example that sends its messages to standard output.
MERGED = re.compile(r"2>&1|\|&|&>")
WARNING = re.compile(r"^warning(\[[^\]]*\])?:", re.M)
UNPERFORMED_CHECK = re.compile(
    r"^warning: the IO action 'doctest-actual-\d+' was not performed", re.M)
FENCE = re.compile(r"^(\s*)(`{3,}|~{3,})\s*(.*?)\s*$")
ARROW = re.compile(r"#\s*=>\s?(.*)$")
INSTRUCTION = re.compile(r"<!--\s*(doctest|notest)\b")
NAME = re.compile(r"^(?:[^\W\d][\w?!*-]*|'[^']+')$")


# ── Reading a page ───────────────────────────────────────────────────


@dataclass
class Block:
    """A fenced block, with what the page says about it."""

    page: str
    line: int
    lang: str
    options: dict
    code: str
    reason: Optional[str] = None  # from <!-- notest: … -->
    setup: str = ""  # from <!-- doctest setup … -->
    files: dict = field(default_factory=dict)  # files the page has shown
    output_of: Optional["Block"] = None
    outputs: list = field(default_factory=list)
    before: list = field(default_factory=list)  # code this one continues
    fault: Optional[str] = None  # wrong before anything is run
    unclosed: bool = False  # hides the rest of the page

    @property
    def label(self) -> str:
        return f"{self.page}:{self.line}"

    def has(self, flag: str) -> bool:
        return flag in self.options


def read_page(text: str, page: str) -> list[Block]:
    """Return the page's blocks, each paired with its output and files."""
    blocks: list[Block] = []
    files: dict = {}
    setup = ""
    reason = None
    example = None  # the example an output block would belong to
    previous = None  # the last eu block, for `continues`

    lines = text.split("\n")
    i = 0
    while i < len(lines):
        line = lines[i]
        number = i + 1

        if line.lstrip().startswith("<!--"):
            comment = [line]
            while "-->" not in lines[i] and i + 1 < len(lines):
                i += 1
                comment.append(lines[i])
            body = "\n".join(comment).strip()[4:].split("-->")[0]
            kind = body.strip()
            if "-->" not in lines[i]:
                blocks.append(Block(page, number, "", {}, "", unclosed=True,
                                    fault="comment is never closed"))
            elif (re.match(r"(doctest|notest)\b", kind)
                    and not INSTRUCTION.match(line.lstrip())):
                blocks.append(Block(page, number, "", {}, "", fault=(
                    f"put '{kind.split()[0]}' on the line that opens the "
                    "comment")))
            elif match := re.match(r"notest:\s*(.*)", kind, re.S):
                reason = " ".join(match.group(1).split())
            elif match := re.match(r"\s*doctest setup[ \t]*\n(.*)", body, re.S):
                setup = match.group(1).rstrip()
            elif re.match(r"doctest setup\s+none$", kind):
                setup = ""
            elif match := re.match(
                r"\s*doctest file=(\S+)[ \t]*\n(.*)", body, re.S
            ):
                files = {**files, match.group(1): match.group(2)}
            elif re.match(r"(doctest|notest)\b", kind):
                blocks.append(
                    Block(page, number, "", {}, "",
                          fault=f"comment not understood: {kind[:60]}")
                )
            i += 1
            continue

        fence = FENCE.match(line)
        if not fence:
            if re.match(r"#{1,6}\s", line):
                example = None
            if line.strip():
                reason = None
            i += 1
            continue

        indent, ticks, info = fence.groups()
        body = []
        i += 1
        closed = False
        while i < len(lines):
            end = FENCE.match(lines[i])
            if (end and not end.group(3) and end.group(2)[0] == ticks[0]
                    and len(end.group(2)) >= len(ticks)):
                closed = True
                break
            text_line = lines[i]
            if text_line.startswith(indent):
                text_line = text_line[len(indent):]
            body.append(text_line)
            i += 1
        i += 1

        lang, options, fault = read_info(info)
        if not closed:
            fault = "block is never closed"
        block = Block(page, number, lang, options, "\n".join(body),
                      reason, setup, fault=fault, unclosed=not closed)
        reason = None
        blocks.append(block)

        if name := options.get("file"):
            files = {**files, name: block.code + "\n"}
        block.files = files

        if block.has("continues"):
            if previous is None:
                block.fault = block.fault or "nothing for it to continue"
            else:
                block.before = previous.before + [previous.code]
        if lang == "eu":
            previous = block

        if lang in ("eu", "sh"):
            example = block
        elif lang == "console":
            example = None
        elif (lang in DATA or lang == "text") and example is not None:
            if not block.has("file") and not block.has("notest"):
                block.output_of = example
                example.outputs.append(block)

    return blocks


def read_info(info: str) -> tuple[str, dict, Optional[str]]:
    """Split a fence's info string into a name and its options."""
    lang, *rest = [part.strip() for part in info.split(",")]
    options: dict = {}
    fault = None
    if not lang:
        return "", options, "block has no fence name"
    if lang not in KNOWN:
        return lang, options, f"unknown fence name '{lang}'"
    for part in rest:
        key, equals, value = part.partition("=")
        if (key in FLAGS and not equals) or (key in VALUES and value):
            options[key] = value
        else:
            fault = fault or f"unknown fence option '{part}'"
    return lang, options, fault


# ── Splitting eucalypt source into declarations and expressions ──────


@dataclass
class Item:
    """A top-level declaration or expression, and its `# =>` value."""

    text: str
    first: int  # line within the block, from 0
    last: int
    expected: Optional[str] = None


def tokens(code: str):
    """Yield (kind, start, end) for the code's strings, comments and characters.

    The kinds are "string", which a quoted name counts as, "comment" and
    "code", which is always one character.
    """
    i = 0
    while i < len(code):
        char, end, kind = code[i], i + 1, "code"
        if char == '"':
            kind = "string"
            escapes = i > 0 and code[i - 1] in "ct"
            while end < len(code) and code[end] != '"':
                end += 2 if escapes and code[end] == "\\" else 1
            end = min(end + 1, len(code))
        elif char == "'" and (close := code.find("'", i + 1)) > 0:
            kind, end = "string", close + 1
        elif char == "#":
            kind = "comment"
            end = code.find("\n", i)
            end = end if end >= 0 else len(code)
        yield kind, i, end
        i = end


def scan(code: str):
    """Yield (index, character, depth) for code outside strings and comments."""
    depth = 0
    for kind, i, _ in tokens(code):
        if kind == "code":
            char = code[i]
            if char in ")]}›":
                depth -= 1
            yield i, char, depth
            if char in "([{‹":
                depth += 1


def balance(code: str) -> int:
    """Return how many brackets the code leaves open."""
    total = 0
    for _, char, _ in scan(code):
        total += (char in "([{‹") - (char in ")]}›")
    return total


@dataclass
class Line:
    """What a line of a block holds besides its text."""

    comment: Optional[int] = None  # the column where its comment starts
    quoted: bool = False  # it starts inside a string
    opens: int = 0  # brackets it opens, less those it closes


def layout(code: str) -> list[Line]:
    """Describe each line, reading strings that run over several."""
    lines = [Line() for _ in code.split("\n")]
    number = start = 0  # the line, and the index where it starts
    for kind, first, end in tokens(code):
        if kind == "comment":
            lines[number].comment = first - start
        elif kind == "code":
            char = code[first]
            lines[number].opens += (char in "([{‹") - (char in ")]}›")
        for i in range(first, end):
            if code[i] == "\n":
                number, start = number + 1, i + 1
                lines[number].quoted = kind == "string"
    return lines


def split_items(code: str) -> tuple[list[Item], list[str]]:
    """Split a block into top-level items, attaching each `# =>` value.

    Returns the items and a fault for each `# =>` that cannot be checked.
    """
    items: list[Item] = []
    faults: list[str] = []
    lines = code.split("\n")
    about = layout(code)
    depth = 0
    i = 0
    while i < len(lines):
        line = lines[i]
        number = i + 1
        column = about[i].comment
        comment = "" if column is None else line[column:]
        source = line[:column]
        arrow = ARROW.match(comment)
        if not arrow and source.strip() and re.search(r"\s#\s*=>", comment):
            faults.append(f"'# =>' on line {number} is inside a comment: put "
                          "it straight after the code")

        if source.strip() or about[i].quoted:
            if i + 1 == len(lines) or not about[i + 1].quoted:
                source = source.rstrip()  # or it is inside a string
            starts = (depth == 0 and not about[i].quoted
                      and not line[0].isspace() and line[0] not in ")]}›")
            metadata = items and items[-1].text.lstrip().startswith("`") and (
                declaration_name(items[-1].text) is None)
            if items and (not starts or metadata):
                items[-1].text += "\n" + source
                items[-1].last = i
            else:
                items.append(Item(source, i, i))
            depth = max(0, depth + about[i].opens)

        if arrow:
            value = arrow.group(1)
            # A value may run on over further comment lines.
            while balance(value) > 0 and i + 1 < len(lines):
                more = re.match(r"\s*#(\s.*)$", lines[i + 1])
                if not more:
                    break
                value += "\n" + more.group(1)
                i += 1
            if not value.strip():
                faults.append(f"'# =>' on line {number} has no value after it")
            elif depth > 0 or not items:
                faults.append(f"'# =>' on line {number} is inside a block or "
                              "list, so it cannot be checked")
            elif items[-1].expected is not None:
                faults.append(f"second '# =>' on line {number} for one item")
            else:
                items[-1].expected = value.strip()
        i += 1
    return items, faults


def declaration_name(text: str) -> Optional[str]:
    """Return what a declaration declares, or None for an expression."""
    start = 0
    for i, char, depth in scan(text):
        if depth == 0 and is_colon(text, i, char):
            return text[start:i].strip() or None
        if depth == 0 and char == "\n" and text.lstrip().startswith("`"):
            start = i  # the head follows its metadata, on a line of its own
    return None


def is_colon(text: str, i: int, char: str) -> bool:
    return char == ":" and (i + 1 == len(text) or text[i + 1].isspace())


@dataclass
class Program:
    """An eu block made ready to run."""

    source: str
    checks: list  # (line, expression, expected value)
    faults: list
    expression: Optional[str] = None  # the block, if it is one expression


def prepare(block: Block) -> Program:
    """Take the expressions out of a block of declarations.

    Newlines do not end a declaration, so `x: 1` followed by an expression on
    the next line is one declaration to eu. Pages write that to show a value,
    so each expression becomes a check of its own, evaluated with the
    declarations in scope. A block that is one expression is evaluated with
    `-e`, as a file that holds only an expression has it for its metadata.
    """
    items, faults = split_items(block.code)
    lines = block.code.split("\n")
    names = [declaration_name(item.text) for item in items]
    metadata = len(items) > 1 and is_block(items[0].text) and (
        items[0].expected is None)
    checks = []
    expression = None
    if len(items) == 1 and names[0] is None:
        if is_block(items[0].text):
            if items[0].expected is None:
                return Program(block.code + "\n", [], faults)
        else:
            expression = items[0].text

    for index, (item, name) in enumerate(zip(items, names)):
        if index == 0 and metadata:
            continue
        if name is None:
            checks.append((item.first, item.text, item.expected))
            for n in range(item.first, item.last + 1):
                lines[n] = ""
        elif item.expected is not None:
            if NAME.match(name):
                checks.append((item.first, name, item.expected))
            else:
                faults.append(f"'# =>' on line {item.last + 1} is beside a "
                              "function or operator, so it cannot be checked")
    return Program("\n".join(lines) + "\n", checks, faults, expression)


def is_block(text: str) -> bool:
    """Is this one block and nothing after it, such as unit metadata?"""
    closed = [i for i, char, depth in scan(text) if char == "}" and depth == 0]
    return text.startswith("{") and closed == [len(text.rstrip()) - 1]


# ── Running ──────────────────────────────────────────────────────────


class Problem(Exception):
    """What is wrong with a block, in words for its author."""


@dataclass
class Ran:
    status: int
    out: str
    err: str


class Runner:
    def __init__(self, eu: str, timeout: int):
        self.eu = eu
        self.timeout = timeout

    def run(self, command: list[str], cwd: str, merged: bool = False) -> Ran:
        env = {**os.environ, "NO_COLOR": "1",
               "PATH": os.path.dirname(self.eu) + os.pathsep
               + os.environ.get("PATH", "")}
        # In a group of its own, so that what bash started stops with it.
        with subprocess.Popen(
                command, cwd=cwd, env=env, text=True, start_new_session=True,
                stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT if merged else subprocess.PIPE
        ) as process:
            try:
                out, err = process.communicate(timeout=self.timeout)
            except subprocess.TimeoutExpired:
                raise Problem(f"no result after {self.timeout}s") from None
            except UnicodeDecodeError as error:
                raise Problem(f"its output is not UTF-8: {error}") from None
            finally:
                # Nothing may be left, or macOS may refuse as it is ending.
                with contextlib.suppress(ProcessLookupError, PermissionError):
                    os.killpg(process.pid, signal.SIGKILL)
        return Ran(process.returncode, ANSI.sub("", out),
                   ANSI.sub("", err or ""))


def check_status(block: Block, ran: Ran) -> None:
    """Fail an example that fails, unless the page says it does."""
    if ran.status != 0 and not block.has("fails"):
        raise Problem(f"exit status {ran.status}\n"
                      f"{(ran.err or ran.out).strip()}")


def check_warnings(block: Block, messages: list[str]) -> None:
    """Fail an example that warns when the page doesn't say so, or vice versa."""
    warned = [text for text in messages if WARNING.search(text)]
    if warned and not (block.has("warns") or block.has("fails")):
        raise Problem(f"unexpected warning\n{warned[0].strip()}")
    if block.has("warns") and not warned:
        raise Problem("marked 'warns', but there is no warning")


def tidy(text: str) -> list[str]:
    lines = [line.rstrip() for line in text.strip("\n").split("\n")]
    if lines and lines[0] == "---":
        lines = lines[1:]
    while lines and not lines[-1]:
        lines.pop()
    return lines


def matches(shown: list[str], actual: list[str]) -> bool:
    """Compare lines; a shown line of `...` stands for any lines at all."""
    if "..." not in [line.strip() for line in shown]:
        return shown == actual
    pattern = "".join(
        r"(?:.*\n)*?" if line.strip() == "..." else re.escape(line) + r"\n"
        for line in shown)
    return re.fullmatch(pattern, "".join(f"{l}\n" for l in actual)) is not None


def compare(shown: str, actual: str, what: str = "output") -> None:
    if not matches(tidy(shown), tidy(actual)):
        raise Problem(f"{what} differs from the page\n"
                      f"shown:\n{indent(shown)}\nactual:\n{indent(actual)}")


def indent(text: str) -> str:
    return "\n".join("  " + line for line in tidy(text))


def write_files(block: Block, directory: str) -> None:
    for name, content in block.files.items():
        path = Path(directory, name)
        if Path(directory).resolve() not in path.resolve().parents:
            raise Problem(f"file={name} is outside the example's directory")
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content)


def eu_command(block: Block, runner: Runner) -> list[str]:
    command = [runner.eu, "run"]
    if seed := block.options.get("seed"):
        command += ["--seed", seed]
    if block.has("io"):
        command.append("--allow-io")
    return command


def spare_name(block: Block, name: str) -> str:
    """Return the name, changed if the page has a file that is called it."""
    path = Path(name)
    n = 1
    while name in block.files:
        name = f"{path.stem}-{n}{path.suffix}"
        n += 1
    return name


def write_context(block: Block, directory: str) -> list[str]:
    """Write the setup and the code continued; return the files' names."""
    inputs = []
    for n, code in enumerate([block.setup, *block.before]):
        if code:
            inputs.append(spare_name(block, f"before-{n}.eu"))
            Path(directory, inputs[-1]).write_text(
                prepare(Block("", 0, "eu", {}, code)).source)
    return inputs


@dataclass
class Plan:
    """The commands that run an eu block."""

    main: Optional[list[str]]  # renders what the block declares
    checks: Optional[list[str]]  # evaluates its expressions and values
    actions: list[list[str]]  # each evaluates an expression by itself
    inputs: list[str]


def make_plan(block, program, runner, directory) -> Plan:
    """Write the block's files, and say how to run it.

    Drops from the program the check that running it makes needless.
    """
    inputs = write_context(block, directory)
    eu = eu_command(block, runner)
    main = None
    if program.expression:
        if block.outputs or program.checks[0][2] is None:
            main = [*eu, *inputs, f"-e={program.expression}"]
            program.checks = [c for c in program.checks if c[2] is not None]
    elif program.source.strip():
        name = block.options.get("file") or spare_name(block, "example.eu")
        Path(directory, name).write_text(program.source)
        inputs.append(name)
        main = [*eu, *inputs]
    checks = None
    actions = []
    if program.checks:
        checks = write_checks(block, program.checks, runner, inputs, directory)
        if block.has("io"):
            # An IO action runs only as the value of the whole program.
            actions = [[*eu, *inputs, f"-e={expression}"]
                       for _, expression, expected in program.checks
                       if expected is None]
    return Plan(main, checks, actions, inputs)


def test_eu(block: Block, runner: Runner, directory: str) -> None:
    program = prepare(block)
    if program.faults:
        raise Problem("\n".join(program.faults))
    if block.has("fails") and any(c[2] is not None for c in program.checks):
        raise Problem("marked 'fails', so its '# =>' cannot be checked")
    plan = make_plan(block, program, runner, directory)
    if block.outputs and not plan.main:
        raise Problem("shows an output, but has no declarations to render")

    rans = []  # each command with what came of it
    for command in (plan.main, plan.checks, *plan.actions):
        if command:
            rans.append((command, runner.run(command, directory)))
            check_status(block, rans[-1][1])
            if rans[-1][1].status != 0:
                break
    if block.has("fails"):
        rans = [(command, ran) for command, ran in rans if ran.status != 0]
        if not rans:
            raise Problem("marked 'fails', but it succeeds")
    # A check on an IO action is a field that nothing performs. `plan.actions`
    # and `check_values` run the action itself.
    check_warnings(block, [UNPERFORMED_CHECK.sub("", ran.err)
                           for _, ran in rans])

    for output in block.outputs:
        with_context(output, lambda o=output: compare_eu(
            block, o, rans, runner, directory))
    if plan.checks and not block.has("fails"):
        ran = next(ran for command, ran in rans if command is plan.checks)
        check_values(block, program.checks, ran, runner, plan.inputs,
                     directory)


def with_context(output: Block, action) -> None:
    try:
        action()
    except Problem as problem:
        raise Problem(f"output on line {output.line}: {problem}") from None


def compare_eu(block, output, rans, runner, directory) -> None:
    command, ran = rans[0]
    if output.lang == "text":
        if block.has("fails") or block.has("warns"):
            messages = [r.err for _, r in rans]
            compare(output.code, next(filter(WARNING.search, messages),
                                      messages[0])
                    if block.has("warns") else messages[0], "message")
            return
        fmt = "text"
    else:
        fmt = DATA[output.lang]
        if fmt is None:
            raise Problem(f"eu does not write {output.lang}")
    if fmt == "yaml":
        actual = ran.out
    else:
        again = runner.run([*command, "-x", fmt], directory)
        check_status(block, again)
        actual = again.out
    compare(output.code, actual)


def write_checks(block, checks, runner, inputs, directory) -> list[str]:
    """Write a file that evaluates the checks; return the command to run it."""
    parts = []
    for n, (_, expression, expected) in enumerate(checks):
        parts.append(f"doctest-actual-{n}: ({expression}\n)")
        if expected is not None:
            parts.append(f"doctest-shown-{n}: ({expected}\n)")
            parts.append(f"doctest-same-{n}: "
                         f"doctest-actual-{n} = doctest-shown-{n}")
    name = spare_name(block, "checks.eu")
    Path(directory, name).write_text("\n".join(parts) + "\n")
    return [*eu_command(block, runner), *inputs, name, "-x", "json"]


def check_values(block, checks, ran, runner, inputs, directory) -> None:
    """Compare the values that the checks gave with those on the page."""
    values = read_json(ran)
    if not isinstance(values, dict):
        raise Problem("its values cannot be read, so they are not checked")
    for n, (line, expression, expected) in enumerate(checks):
        if expected is None or values.get(f"doctest-same-{n}") is True:
            continue
        actual = values.get(f"doctest-actual-{n}")
        if block.has("io"):
            # It may be an IO action, which has no value until it is run.
            def evaluate(code):
                return read_json(runner.run(
                    [*eu_command(block, runner), *inputs, f"-e={code}",
                     "-x", "json"], directory))

            if evaluate(f"({expression}\n) io.map(= ({expected}\n))") is True:
                continue
            actual = evaluate(expression)
        raise Problem(
            f"value on line {line + 1} differs from the page\n"
            f"  {' '.join(expression.split())}\n"
            f"shown:  {expected}\n"
            f"actual: {json.dumps(actual, ensure_ascii=False)}")


def read_json(ran: Ran):
    """Return what a command printed, or None if it failed."""
    try:
        return json.loads(ran.out) if ran.status == 0 else None
    except ValueError:
        return None


# ── Shell examples ───────────────────────────────────────────────────


def shell_commands(code: str) -> list[str]:
    """Return the first word of every command in a shell example.

    Commands inside `$(…)` count, in double quotes as well. Backticks,
    `$'…'`, `${…}`, `$[…]`, here-documents, an escaped `>` and a line that
    goes on inside double quotes are not read: each gives a word that is no
    known command, so the example is skipped.
    """
    words: list[str] = []

    def commands(i: int, end: str) -> int:
        """Read commands up to the end character, and return its index."""
        word, first = "", True

        def finish():
            nonlocal word, first
            if word and first and not re.match(r"^\w+=", word):
                words.append(word)
                first = False
            word = ""

        while i < len(code) and code[i] != end:
            char = code[i]
            if code.startswith("$(", i):
                i = commands(i + 2, ")")
                word += "$()"
            elif char == '"':
                word += char
                i += 1
                while i < len(code) and code[i] != '"':
                    if code.startswith("$(", i):
                        i = commands(i + 2, ")")
                    elif code[i] == "`" or code[i : i + 2] in ("${", "$["):
                        words.append(code[i : i + 2])
                    elif code.startswith("\\\n", i):
                        words.append("\\")
                    elif code[i] == "\\":
                        i += 1
                    i += 1
            elif char == "'":
                word += char
                i += 1
                while i < len(code) and code[i] != "'":
                    i += 1
            elif char == "`" or code[i : i + 2] in ("$'", "${", "$["):
                words.append(code[i : i + 2])
                return len(code)
            elif code.startswith("<<", i):
                words.append("<<")
                return len(code)
            elif code.startswith("\\>", i):
                words.append("\\>")
                return len(code)
            elif char == "\\":
                i += 1
                word += code[i : i + 1].strip("\n")
            elif char == "#" and not word:
                while i + 1 < len(code) and code[i + 1] != "\n":
                    i += 1
            elif char == "&" and i and code[i - 1] == ">":
                word += char  # 2>&1 is not a new command
            elif char == "(":
                finish()
                i = commands(i + 1, ")")
                first = True
            elif char in "|;&\n)":
                finish()
                first = True
            elif char.isspace():
                finish()
            else:
                word += char
            i += 1
        finish()
        return i

    commands(0, "")
    return words


def other_command(code: str) -> Optional[str]:
    """Return a command the example uses that is not one we run."""
    for command in shell_commands(code):
        if command not in SHELL_COMMANDS:
            return command
    return None


def run_shell(code: str, runner: Runner, directory: str, merged=False) -> Ran:
    # The caller's eu binary may have another name.
    script = f'eu() {{ "{runner.eu}" "$@"; }}\nset -eo pipefail\n{code}\n'
    return runner.run(["bash", "-c", script], directory, merged)


def test_shell(block: Block, runner: Runner, directory: str) -> None:
    ran = run_shell(block.code, runner, directory)
    check_status(block, ran)
    if block.has("fails") and ran.status == 0:
        raise Problem("marked 'fails', but it succeeds")
    messages = ran.err
    if MERGED.search(block.code):
        messages += ran.out
    check_warnings(block, [messages])
    for output in block.outputs:
        message = output.lang == "text" and (
            block.has("fails") or block.has("warns"))
        with_context(output, lambda o=output: compare(
            o.code, messages if message else ran.out))


def console_steps(code: str) -> list[tuple[str, list[str]]]:
    """Split a transcript into its commands and the lines after each."""
    steps: list[tuple[str, list[str]]] = []
    for line in code.split("\n"):
        if line.startswith("$ "):
            steps.append((line[2:], []))
        elif not steps:
            raise Problem("a console block starts with '$ ' and a command")
        elif not steps[-1][1] and steps[-1][0].endswith("\\"):
            steps[-1] = (steps[-1][0] + "\n" + line, [])
        else:
            steps[-1][1].append(line)
    return steps


def test_console(block: Block, runner: Runner, directory: str) -> None:
    """Run each `$ command` and compare what follows it."""
    failed = False
    for command, shown in console_steps(block.code):
        ran = run_shell(command, runner, directory, merged=True)
        if ran.status and not block.has("fails"):
            raise Problem(f"exit status {ran.status}\n{ran.out.strip()}")
        failed = failed or ran.status != 0
        compare("\n".join(shown), ran.out, f"what '{command}' prints")
    if block.has("fails") and not failed:
        raise Problem("marked 'fails', but it succeeds")


# ── Deciding what becomes of each block ──────────────────────────────


@dataclass
class Result:
    block: Block
    status: str  # tested, skipped, file, output, unchecked, problem
    detail: str = ""
    broken: bool = False  # fails even on a page not yet converted


def skip_reason(block: Block) -> Optional[str]:
    """Return why a block is not run, or None if it is."""
    if block.has("notest"):
        return block.reason or ""
    if block.lang in OTHER:
        return f"{block.lang} code"
    if block.lang == "sh" and (command := other_command(block.code)):
        return f"runs {command}"
    if block.lang == "console":
        try:
            steps = console_steps(block.code)
        except Problem:
            return None  # running it reports the problem
        for code, _ in steps:
            if command := other_command(code):
                return f"runs {command}"
    return None


def test_block(block: Block, runner: Runner) -> Result:
    if block.fault:
        broken = block.unclosed or (
            block.lang == "eu" and not block.has("notest")
            and fails_alone(block, runner))
        return Result(block, "problem", block.fault, broken)
    if block.output_of is not None:
        source = block.output_of
        reason = None if source.fault else skip_reason(source)
        if reason is not None:
            return Result(block, "skipped", reason or "its example is skipped")
        return Result(block, "output")
    reason = skip_reason(block)
    if reason is not None:
        if not reason:
            return Result(block, "problem", "notest without a reason: put "
                          "<!-- notest: why --> above the block")
        return Result(block, "skipped", reason)
    if block.lang in DATA:
        if block.has("file"):
            return Result(block, "file")
        return Result(block, "problem", f"{block.lang} block is not the output "
                      "of an example: name it with file=, or say why not")
    if block.lang == "text":
        return Result(block, "skipped", "text")
    if not block.code.strip():
        return Result(block, "problem", "block is empty")

    test = {"eu": test_eu, "sh": test_shell, "console": test_console}
    directory = tempfile.mkdtemp(prefix="doctest-")
    try:
        write_files(block, directory)
        test[block.lang](block, runner, directory)
    except Problem as problem:
        return Result(block, "problem", str(problem),
                      block.lang == "eu" and fails_alone(block, runner))
    except Exception as error:  # name the page, and go on to the next block
        return Result(block, "problem", f"the script failed: {error!r}", True)
    finally:
        shutil.rmtree(directory, ignore_errors=True)
    return Result(block, "tested")


def fails_alone(block: Block, runner: Runner) -> bool:
    """Is this an eu block that does not run, or that wrongly does?

    This is the check that applies to a page not yet converted. It ignores
    values, warnings, messages and outputs, and reads the block either way:
    with its expressions evaluated apart, or just as it is written. A block
    without a declaration is not checked.
    """
    if not any(":" in line for line in block.code.split("\n")
               if not line.strip().startswith("#")):
        return False
    for way in (run_apart, run_as_written):
        try:
            if way(block, runner) != block.has("fails"):
                return False
        except Problem:  # such as no result in time: try the other way
            continue
    return True


def run_as_written(block: Block, runner: Runner) -> bool:
    """Does the block run as one file, after its setup?

    A declaration that runs on at the start of a line is read only this way.
    """
    with tempfile.TemporaryDirectory(prefix="doctest-") as directory:
        write_files(block, directory)
        name = spare_name(block, "example.eu")
        Path(directory, name).write_text(block.code + "\n")
        inputs = write_context(block, directory)
        command = [*eu_command(block, runner), *inputs, name]
        return runner.run(command, directory).status == 0


def run_apart(block: Block, runner: Runner) -> bool:
    """Do the block's declarations run, and then its expressions?"""
    program = prepare(block)
    program.checks = [(line, expression, None)
                      for line, expression, _ in program.checks]
    with tempfile.TemporaryDirectory(prefix="doctest-") as directory:
        write_files(block, directory)
        plan = make_plan(block, program, runner, directory)
        return all(runner.run(command, directory).status == 0
                   for command in (plan.main, plan.checks, *plan.actions)
                   if command)


def pending_pages(project: Path) -> set[str]:
    """Read the list of unconverted pages from the conventions page."""
    path = project / CONVENTIONS
    if not path.is_file():
        return set()
    text = path.read_text()
    if PENDING_HEADING not in text:
        return set()
    section = text.split(PENDING_HEADING, 1)[1].split("\n## ")[0]
    return set(re.findall(r"^- `(docs/[^`]+\.md)`", section, re.M))


def find_pages(project: Path) -> list[str]:
    """Return every page under docs/ but those in EXCLUDED."""
    pages = (path.relative_to(project).as_posix()
             for path in (project / "docs").rglob("*.md"))
    return sorted(page for page in pages if not page.startswith(EXCLUDED))


# ── The command ──────────────────────────────────────────────────────


def find_eu(given: Optional[str]) -> str:
    candidates = [given] if given else [
        str(PROJECT / "target" / "release" / "eu"),
        str(PROJECT / "target" / "debug" / "eu"),
        "eu",
    ]
    for candidate in candidates:
        if path := shutil.which(candidate):
            return os.path.abspath(path)
    sys.exit(f"Error: no eu binary at '{candidates[-1]}': use --eu PATH")


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Test the examples in the documentation")
    parser.add_argument("pages", nargs="*", metavar="PAGE")
    parser.add_argument("--file", action="append", default=[], metavar="PAGE")
    parser.add_argument("--eu", metavar="PATH")
    parser.add_argument("--timeout", type=int, default=10)
    parser.add_argument("--jobs", type=int, default=os.cpu_count() or 1)
    parser.add_argument("--verbose", "-v", action="store_true")
    parser.add_argument("--problems", action="store_true")
    parser.add_argument("--root", type=Path, default=PROJECT,
                        help=argparse.SUPPRESS)
    args = parser.parse_args()

    root = args.root.resolve()
    runner = Runner(find_eu(args.eu), args.timeout)
    every = find_pages(root)
    chosen = [os.path.relpath(Path(page).resolve(), root)
              for page in args.pages + args.file] or every
    if missing := [page for page in chosen if not (root / page).is_file()]:
        sys.exit(f"Error: no such page: {', '.join(missing)}")
    pending = pending_pages(root)

    blocks = [block for page in chosen
              for block in read_page((root / page).read_text(), page)]
    if not blocks:
        sys.exit("Error: no examples found")
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        results = list(pool.map(lambda b: test_block(b, runner), blocks))

    # An output was compared only if nothing went wrong with its example.
    became = {id(result.block): result.status for result in results}
    for result in results:
        if (result.status == "output"
                and became[id(result.block.output_of)] != "tested"):
            result.status = "unchecked"
            result.detail = "its example has a problem"

    failures = 0
    waiting: Counter = Counter()  # by page
    problems: Counter = Counter()
    counts: Counter = Counter()
    for result in results:
        block = result.block
        waits = (result.status == "problem" and block.page in pending
                 and not result.broken)
        status = "waiting" if waits else result.status
        counts[status] += 1
        waiting[block.page] += waits
        problems[block.page] += result.status == "problem"
        failed = status == "problem"
        failures += failed
        if failed or (waits and args.problems):
            print(f"{'FAIL' if failed else 'WAIT'}  {block.label}")
            for line in result.detail.split("\n"):
                print(f"      {line}")
        elif args.verbose:
            detail = result.detail.split("\n")[0]
            print(f"{status:10}{block.label}{'  ' + detail if detail else ''}")

    # Only a note: were it a failure, the fix to a page's last problem would
    # break another branch that merges beside it.
    for page in sorted(pending):
        if page not in every:
            print(f"NOTE  {CONVENTIONS} lists {page}, which does not exist")
        elif page in chosen and not problems[page]:
            print(f"NOTE  {page} is converted: remove it from the list in "
                  f"{CONVENTIONS}")

    untagged = sum(1 for r in results if not r.block.lang)
    print(f"\n{len(results)} blocks: {counts['tested']} examples and "
          f"{counts['output']} outputs tested, {counts['file']} files, "
          f"{counts['skipped']} skipped with a reason, {untagged} untagged")
    if counts["unchecked"]:
        print(f"{counts['unchecked']} outputs not tested, as their examples "
              "have problems")
    if counts["waiting"]:
        print(f"{counts['waiting']} problems on {len(+waiting)} pages not yet "
              "converted (--problems shows them)")
    print(f"{failures} failed" if failures else "All tests passed")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
