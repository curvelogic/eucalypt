#!/usr/bin/env python3
"""Corpus-parse equivalence check for the tree-sitter grammar (eu-wrf7, eu-2dxe).

Parses every .eu file in the "non-error-test" corpus (tests/harness/,
excluding tests/harness/errors/, plus lib/ and examples/aoc25/) with the
tree-sitter grammar and compares the pass/fail outcome against a checked-in
list of known/expected failures
(editors/tree-sitter-eucalypt/test/corpus-expected-failures.txt).

tests/harness/errors/ is deliberately excluded: the Rowan parser is
lossless/error-tolerant and defers rejection of those fixtures to later
compiler stages (verify/cook), so they are not meaningful tree-sitter
grammar divergences — see docs/superpowers/reports/2026-07-13-parser-equivalence-audit.md
section 1 for the full rationale.

Exit codes:
  0 - no new divergences (files not in the expected-failures list that now
      fail to parse). Files that were expected to fail but now parse
      successfully are reported as informational (the list should be
      pruned, but this does not fail the build) — this is the "ratchets
      down" mechanism the check is meant to encourage.
  1 - one or more NEW divergences found: a file outside the expected-
      failures list fails to parse with the current grammar. This is a
      genuine regression (or newly-discovered gap) and must be either
      fixed in the grammar or deliberately added to the expected-failures
      list with a reason.

With `--eu PATH`, the structure of each tree is then compared with that of the
rowan tree `eu dump ast` prints, and any difference also exits 1: a file can
parse without an error and still be misread. Without it, only the tree-sitter
side is exercised.

Either way the script assumes every corpus file is valid eucalypt (accepted by the Rowan parser) — that invariant is
enforced separately by the main `cargo test` / `eu test` harness run.
"""
import argparse
import os
import re
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor

REPO_ROOT = os.path.normpath(os.path.join(os.path.dirname(__file__), ".."))
GRAMMAR_DIR = os.path.join(REPO_ROOT, "editors", "tree-sitter-eucalypt")
EXPECTED_FAILURES_FILE = os.path.join(
    GRAMMAR_DIR, "test", "corpus-expected-failures.txt"
)

CORPUS_DIRS = [
    "lib",
    "tests/harness",
    "examples/aoc25",
]
EXCLUDE_PREFIXES = [
    "tests/harness/errors/",
]


def find_corpus_files():
    files = []
    for rel_dir in CORPUS_DIRS:
        abs_dir = os.path.join(REPO_ROOT, rel_dir)
        if not os.path.isdir(abs_dir):
            continue
        for dirpath, _dirnames, filenames in os.walk(abs_dir):
            for fname in filenames:
                if not fname.endswith(".eu"):
                    continue
                abspath = os.path.join(dirpath, fname)
                relpath = os.path.relpath(abspath, REPO_ROOT)
                if any(relpath.startswith(p) for p in EXCLUDE_PREFIXES):
                    continue
                files.append(relpath)
    return sorted(files)


def load_expected_failures():
    if not os.path.exists(EXPECTED_FAILURES_FILE):
        return set()
    expected = set()
    with open(EXPECTED_FAILURES_FILE, encoding="utf-8") as f:
        for line in f:
            line = line.split("#", 1)[0].strip()
            if line:
                expected.add(line)
    return expected


def parses_ok(relpath):
    abspath = os.path.join(REPO_ROOT, relpath)
    try:
        p = subprocess.run(
            ["tree-sitter", "parse", "-q", abspath],
            cwd=GRAMMAR_DIR,
            capture_output=True,
            text=True,
            timeout=30,
        )
        return p.returncode == 0
    except Exception as e:  # noqa: BLE001 - report as a failure, not a crash
        print(f"  (exception running tree-sitter on {relpath}: {e})", file=sys.stderr)
        return False


# ------------------------------------------------------------- structure
#
# Counting parse errors cannot see a misparse that has none: a grammar that
# reads `f(x): x` as an expression rather than a declaration reports fewer
# failures than one that rejects it (eu-2dxe). So, given an `eu` binary, the
# trees themselves are compared. Each parser's tree is reduced to an outline,
# the set of (kind, start byte, end byte) of the constructs both parsers
# have, and the outlines must be equal.
#
# The reductions below drop only what the two trees express differently:
#
# - the shape of the patterns in a declaration's head, where rowan has
#   ordinary lists, blocks and expressions. The head's extent, and the names
#   and operators in it, are compared;
# - the inside of string literals. scripts/check-highlighting-consistency.js
#   compares interpolations;
# - which expression an argument list applies to, which rowan does not
#   record: `f(x)` is a name followed by arguments there;
# - whitespace and comments at either end of a construct.

ROWAN_KINDS = {
    "COMMENT": "comment",
    "DECLARATION": "declaration",
    "DECL_META": "metadata",
    "BLOCK_META": "block metadata",
    "ARG_TUPLE": "arguments",
    "BLOCK": "block",
    "LIST": "list",
    "PAREN_EXPR": "parentheses",
    "BRACKET_EXPR": "brackets",
    "BRACKET_BLOCK": "brackets",
    "SOUP": "expression",
    "UNQUOTED_IDENTIFIER": "name",
    "SINGLE_QUOTE_IDENTIFIER": "name",
    "OPERATOR_IDENTIFIER": "operator",
    "NUMBER": "number",
    "SYMBOL": "symbol",
    "STRING": "string",
    "STRING_PATTERN": "string",
    "C_STRING": "string",
    "C_STRING_PATTERN": "string",
    "RAW_STRING": "string",
    "RAW_STRING_PATTERN": "string",
    "T_STRING": "string",
    "S_STRING": "string",
}

TREE_SITTER_KINDS = {
    "comment": "comment",
    "declaration": "declaration",
    "metadata": "metadata",
    "unit_metadata": "unit metadata",
    "block_metadata": "block metadata",
    "argument_list": "arguments",
    "block_argument": "arguments",
    "list_argument": "arguments",
    "block": "block",
    "list": "list",
    "paren_expr": "parentheses",
    "bracket_expr": "brackets",
    "soup": "expression",
    "identifier": "name",
    "quoted_identifier": "name",
    "operator": "operator",
    "number": "number",
    "symbol": "symbol",
    "string": "string",
    "docstring": "string",
    "c_string": "string",
    "r_string": "string",
    "t_string": "string",
    "s_string": "string",
}

# Compared inside a declaration's head
HEAD_KINDS = {"comment", "name", "operator"}
# Nothing is compared inside these
OPAQUE_KINDS = {"string", "symbol"}


# Not compared: these import puzzle inputs that are not in the repository, and
# `eu dump ast` prints nothing when an import cannot be read.
UNCOMPARED_PREFIXES = ["examples/aoc25/run/"]


class Node:
    def __init__(self, kind, start, end):
        self.kind = kind
        self.start = start
        self.end = end
        self.children = []


def build_tree(rows):
    """A tree from (depth, node) rows in document order."""
    stack = []
    root = None
    for depth, node in rows:
        del stack[depth:]
        if stack:
            stack[-1].children.append(node)
        elif root is None:
            root = node
        stack.append(node)
    return root


ROWAN_ROW = re.compile(r"^( *)([A-Z_]+) (\d+)\.\.(\d+)(?: \".*\")?$")


def rowan_tree(eu, relpath):
    """The rowan syntax tree, from `eu dump ast`, which prints every unit
    loaded, each under a `--- name ---` line and in no fixed order."""
    p = subprocess.run(
        [eu, "dump", "ast", relpath],
        cwd=REPO_ROOT,
        capture_output=True,
        text=True,
        encoding="utf-8",
        timeout=60,
    )
    if p.returncode != 0:
        raise RuntimeError(f"eu dump ast failed: {p.stderr.strip()}")
    rows = []
    wanted = False
    for line in p.stdout.split("\n"):
        if line.startswith("--- "):
            wanted = line == f"--- {relpath} ---"
        elif wanted and line:
            m = ROWAN_ROW.match(line)
            if not m:
                raise RuntimeError(f"unexpected line from eu dump ast: {line!r}")
            indent, kind, start, end = m.groups()
            rows.append((len(indent) // 2, Node(kind, int(start), int(end))))
    if not rows:
        raise RuntimeError("eu dump ast printed no tree for the file")
    return build_tree(rows)


TREE_SITTER_ROW = re.compile(
    r"^( *)(?:\w+: )?\((\w+) \[(\d+), (\d+)\] - \[(\d+), (\d+)\]\)*$"
)


def tree_sitter_tree(relpath, source):
    p = subprocess.run(
        ["tree-sitter", "parse", os.path.join(REPO_ROOT, relpath)],
        cwd=GRAMMAR_DIR,
        capture_output=True,
        text=True,
        encoding="utf-8",
        timeout=30,
    )
    if p.returncode != 0:
        raise RuntimeError("tree-sitter parse failed")
    line_starts = [0]
    for line in source.split(b"\n"):
        line_starts.append(line_starts[-1] + len(line) + 1)
    rows = []
    for line in p.stdout.split("\n"):
        if not line:
            continue
        m = TREE_SITTER_ROW.match(line)
        if not m:
            raise RuntimeError(f"unexpected line from tree-sitter parse: {line!r}")
        indent, kind, r0, c0, r1, c1 = m.groups()
        start = line_starts[int(r0)] + int(c0)
        end = line_starts[int(r1)] + int(c1)
        rows.append((len(indent) // 2, Node(kind, start, end)))
    return build_tree(rows)


def first_leaf(node):
    """The first token of a rowan node that is not trivia."""
    for child in node.children:
        if child.kind not in ("WHITESPACE", "COMMENT"):
            return first_leaf(child) if child.children else child
    return node


def rowan_kind(node, parent):
    """The outline kind of a rowan node, or None to leave it out."""
    if node.kind == "BLOCK_META" and parent.kind == "UNIT":
        return "unit metadata"
    if node.kind in ("BLOCK", "LIST") and first_leaf(node).kind.endswith("_APPLY"):
        return None  # f{...} and f[...]: the ARG_TUPLE stands for it
    if node.kind == "SOUP" and (
        parent.kind in ("DECL_META", "BLOCK_META")
        or (parent.kind == "ARG_TUPLE" and first_leaf(node).kind.endswith("_APPLY"))
    ):
        return None
    return ROWAN_KINDS.get(node.kind)


def tree_sitter_kind(node, _parent):
    return TREE_SITTER_KINDS.get(node.kind)


def outline(root, head_kind, kind_of, source):
    comments_from, comments_to = {}, {}
    found = []

    def visit(node, parent, in_head):
        if node.kind == head_kind and not in_head:
            found.append(("declaration head", node.start, node.end))
            in_head = True
        kind = kind_of(node, parent)
        if kind == "comment":
            comments_from[node.start] = node.end
            comments_to[node.end] = node.start
        if kind and (not in_head or kind in HEAD_KINDS):
            found.append((kind, node.start, node.end))
        if kind not in OPAQUE_KINDS:
            for child in node.children:
                visit(child, node, in_head)

    visit(root, None, False)

    def strip(kind, start, end):
        """The extent without whitespace and comments at either end."""
        if kind == "comment":
            return start, end
        while start < end:
            if start in comments_from:
                start = comments_from[start]
            elif end in comments_to:
                end = comments_to[end]
            else:
                text = source[start:end].decode("utf-8")
                left = end - len(text.lstrip().encode("utf-8"))
                right = start + len(text.rstrip().encode("utf-8"))
                if (left, right) == (start, end):
                    break
                start, end = left, max(left, right)
        return start, end

    stripped = ((k, *strip(k, s, e)) for k, s, e in found)
    return {(k, s, e) for k, s, e in stripped if s < e}


def structural_differences(eu, relpath):
    """The constructs only one parser finds, as readable lines."""
    with open(os.path.join(REPO_ROOT, relpath), "rb") as f:
        source = f.read()
    rowan = outline(rowan_tree(eu, relpath), "DECL_HEAD", rowan_kind, source)
    grammar = outline(
        tree_sitter_tree(relpath, source), "declaration_head", tree_sitter_kind, source
    )

    def describe(who, item):
        kind, start, end = item
        line = source.count(b"\n", 0, start) + 1
        text = " ".join(source[start:end].decode("utf-8").split())
        if len(text) > 60:
            text = text[:57] + "..."
        return f"{relpath}:{line}: only {who} has {kind} `{text}`"

    both = [(item, "rowan") for item in rowan - grammar]
    both += [(item, "tree-sitter") for item in grammar - rowan]
    both.sort(key=lambda pair: (pair[0][1], -pair[0][2], pair[0][0], pair[1]))
    return [describe(who, item) for item, who in both]


def check_structure(eu, files):
    """Compare every file's two trees; returns an exit code."""
    compared = [
        f for f in files if not any(f.startswith(p) for p in UNCOMPARED_PREFIXES)
    ]

    def compare(relpath):
        try:
            return structural_differences(eu, relpath)
        except Exception as e:  # noqa: BLE001 - report as a failure, not a crash
            return [f"{relpath}: could not compare: {e}"]

    with ThreadPoolExecutor(max_workers=os.cpu_count()) as pool:
        differing = [d for d in pool.map(compare, compared) if d]

    print(f"Trees compared with rowan's: {len(compared)}")
    if not differing:
        print("OK: tree-sitter's trees have the same structure as rowan's.")
        return 0

    print(f"FAIL: {len(differing)} file(s) parse without an error but to a "
          f"different structure:")
    for lines in differing:
        for line in lines[:10]:
            print(f"  {line}")
        if len(lines) > 10:
            print(f"  ... and {len(lines) - 10} more in this file")
    return 1


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--write-expected",
        action="store_true",
        help="Overwrite the expected-failures file with the files that "
        "currently fail to parse, instead of checking against it. Use "
        "when deliberately re-seeding the list.",
    )
    parser.add_argument(
        "--eu",
        metavar="PATH",
        help="An `eu` binary. Also compare the structure of each tree with "
        "the one it parses.",
    )
    args = parser.parse_args()

    corpus = find_corpus_files()
    if not corpus:
        print("error: no corpus files found — check REPO_ROOT/CORPUS_DIRS", file=sys.stderr)
        return 2

    # The first parse compiles the grammar; the rest can then share it.
    outcomes = [parses_ok(corpus[0])]
    with ThreadPoolExecutor(max_workers=os.cpu_count()) as pool:
        outcomes += pool.map(parses_ok, corpus[1:])
    failing = [f for f, ok in zip(corpus, outcomes) if not ok]

    if args.write_expected:
        os.makedirs(os.path.dirname(EXPECTED_FAILURES_FILE), exist_ok=True)
        with open(EXPECTED_FAILURES_FILE, "w", encoding="utf-8") as f:
            f.write(
                "# Files the tree-sitter grammar cannot currently parse, "
                "even though the Rowan\n"
                "# parser accepts them as valid eucalypt. Catalogued in\n"
                "# docs/superpowers/reports/2026-07-13-parser-equivalence-audit.md.\n"
                "# Regenerate with: python3 scripts/check-tree-sitter-corpus.py --write-expected\n"
                "# Prune entries as the underlying grammar gaps are fixed.\n"
            )
            for rel in failing:
                f.write(rel + "\n")
        print(f"Wrote {len(failing)} entries to {EXPECTED_FAILURES_FILE}")
        return 0

    expected = load_expected_failures()
    failing_set = set(failing)

    new_divergences = sorted(failing_set - expected)
    resolved = sorted(expected - failing_set)
    stale_entries = sorted(expected - set(corpus))

    print(f"Corpus files checked: {len(corpus)}")
    print(f"Currently failing to parse: {len(failing)}")
    print(f"Expected failures (seeded list): {len(expected)}")
    print()

    if resolved:
        print(f"INFO: {len(resolved)} previously-expected failure(s) now parse "
              f"successfully — consider pruning corpus-expected-failures.txt:")
        for r in resolved:
            print(f"  - {r}")
        print()

    if stale_entries:
        print(f"INFO: {len(stale_entries)} expected-failures entr(y/ies) no "
              f"longer exist in the corpus (renamed/removed file?):")
        for s in stale_entries:
            print(f"  - {s}")
        print()

    if new_divergences:
        print(f"FAIL: {len(new_divergences)} NEW divergence(s) — the tree-sitter "
              f"grammar rejects source the Rowan parser accepts, and this isn't "
              f"in the expected-failures list:")
        for d in new_divergences:
            print(f"  - {d}")
        print()
        print("Either fix the grammar, or if this is a deliberate/known gap, "
              "add the file to")
        print(f"  {os.path.relpath(EXPECTED_FAILURES_FILE, REPO_ROOT)}")
        print("with a comment explaining why.")
        return 1

    print("OK: no new tree-sitter grammar divergences.")
    if args.eu:
        print()
        parsed = [f for f in corpus if f not in failing_set]
        return check_structure(os.path.abspath(args.eu), parsed)
    return 0


if __name__ == "__main__":
    sys.exit(main())
