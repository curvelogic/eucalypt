#!/usr/bin/env bash
# Generate the two files that give AI agents the user documentation:
#
#   llms.txt       an index: a link to each page, with its description
#   llms-full.txt  the text of every page
#
# docs/SUMMARY.md gives the pages, their order and the sections. A page's
# description is its own comment, `<!-- description: ... -->`, on one line.
#
# Usage: ./scripts/generate-llms-full.sh [output-directory]
# Default output directory: docs

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
DOC_DIR="$(cd "$SCRIPT_DIR/../docs" && pwd)"
OUT_DIR="${1:-$DOC_DIR}"
SITE="https://eucalypt.curvelogic.info/docs"

# "# Heading" for a section and "Title|path.md" for a page, in order
entries=$(sed -n -e '/^# Summary$/d' -e '/^# /p' \
    -e 's/.*\[\(.*\)\](\([^)]*\.md\)).*/\1|\2/p' "$DOC_DIR/SUMMARY.md")

failed=false
while IFS='|' read -r _ page; do
    [ -n "$page" ] || continue
    if [ ! -f "$DOC_DIR/$page" ]; then
        echo "error: docs/SUMMARY.md lists $page, which does not exist" >&2
        failed=true
    elif ! grep -q '^<!-- description: .* -->$' "$DOC_DIR/$page"; then
        echo "error: docs/$page has no <!-- description: ... --> line" >&2
        failed=true
    fi
done <<< "$entries"
if [ "$failed" = true ]; then
    exit 1
fi

index_entry() {
    local title=$1 page=$2 url description
    url=${page%.md}/
    url=${url%index/}
    # The first page is the front page
    if [ "$page" = welcome/index.md ]; then
        url=
    fi
    description=$(sed -n 's/^<!-- description: \(.*\) -->$/\1/p' "$DOC_DIR/$page")
    echo "- [$title]($SITE/$url): $description"
}

{
    cat <<'INTRO'
# Eucalypt

> Eucalypt is a tool and a functional language for generating, templating,
> rendering and processing structured data formats like YAML, JSON and TOML.

Eucalypt is written in Rust and distributed as a single binary (`eu`).
It features a concise native syntax for defining data, functions and
operators, a YAML embedding for in-place manipulation, facilities for
manipulating blocks and text, an ergonomic command line interface,
metadata annotations, and a prelude of built-in functions. It uses lazy
evaluation and purely functional semantics.
INTRO

    # The pages before the first section go at its head
    unplaced=""
    while IFS='|' read -r title page; do
        if [ -z "$page" ]; then
            printf '\n#%s\n\n%s' "$title" "$unplaced"
            unplaced=""
            in_section=true
        elif [ -z "${in_section:-}" ]; then
            unplaced+="$(index_entry "$title" "$page")"$'\n'
        else
            index_entry "$title" "$page"
        fi
    done <<< "$entries"
} > "$OUT_DIR/llms.txt"

{
    cat <<'INTRO'
# Eucalypt - Complete Documentation

> This file contains the complete eucalypt documentation concatenated
> into a single file for use by AI agents and coding assistants.
> Generated from the eucalypt documentation source.

INTRO

    first=true
    while IFS='|' read -r _ page; do
        [ -n "$page" ] || continue
        if [ "$first" = true ]; then
            first=false
        else
            printf '\n---\n\n'
        fi

        # Descriptions, and the comments that instruct test-doc-examples.py,
        # are not for readers.
        awk '/^[ \t]*<!--[ \t]*(description|doctest|notest)/ { skip = 1 }
             !skip
             /-->/ { skip = 0 }' "$DOC_DIR/$page"
    done <<< "$entries"
} > "$OUT_DIR/llms-full.txt"

echo "Generated $OUT_DIR/llms.txt and $OUT_DIR/llms-full.txt"
