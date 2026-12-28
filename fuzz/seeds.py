#!/usr/bin/env python3
"""Write starting inputs for a fuzz target, taken from the repository's files.

Usage: fuzz/seeds.py TARGET DIR

A fuzzer that starts from real programs and data reaches far more of the code
than one that starts from nothing. Each input is named by its hash, so writing
into a corpus that already holds it changes nothing.
"""
import hashlib
import pathlib
import re
import subprocess
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent

# The first byte of a fuzz_loader input selects the format.
LOADER_FORMATS = {
    ".yaml": 0,
    ".yml": 0,
    ".json": 1,
    ".toml": 2,
    ".csv": 3,
    ".xml": 4,
    ".jsonl": 5,
    ".txt": 6,
}

# Larger files are slow to run and rarely reach anything smaller ones do not.
MAX_BYTES = 4096


def tracked(*patterns):
    out = subprocess.run(
        ["git", "ls-files", "-z", "--", *patterns],
        cwd=ROOT,
        check=True,
        capture_output=True,
    ).stdout
    for name in out.decode().split("\0"):
        if name and (ROOT / name).is_file():
            yield ROOT / name


def eu_files():
    for path in tracked("lib/*.eu", "tests/*.eu", "examples/*.eu"):
        yield path.read_bytes()


def type_strings():
    for source in eu_files():
        yield from re.findall(rb'type: s?"([^"\n]+)"', source)


def data_files():
    for path in tracked(*(f"*{ext}" for ext in LOADER_FORMATS)):
        yield bytes([LOADER_FORMATS[path.suffix]]) + path.read_bytes()


def programs():
    """Programs that can run with no prelude, and need nothing from outside."""
    for source in eu_files():
        if b"import:" not in source:
            yield source
    for path in tracked("fuzz/programs/*.eu"):
        yield path.read_bytes()


SOURCES = {
    "fuzz_type_dsl": type_strings,
    "fuzz_parser": eu_files,
    "fuzz_loader": data_files,
    "fuzz_evaluator": programs,
}


def main():
    if len(sys.argv) != 3 or sys.argv[1] not in SOURCES:
        sys.exit(f"usage: fuzz/seeds.py {{{','.join(SOURCES)}}} DIR")
    target, directory = sys.argv[1], pathlib.Path(sys.argv[2])
    directory.mkdir(parents=True, exist_ok=True)
    seeds = {s for s in SOURCES[target]() if 0 < len(s) <= MAX_BYTES}
    if not seeds:
        sys.exit(f"no seeds found for {target}")
    for seed in seeds:
        (directory / hashlib.sha1(seed).hexdigest()).write_bytes(seed)
    print(f"{len(seeds)} seeds for {target} in {directory}")


if __name__ == "__main__":
    main()
