#!/usr/bin/env bash
# Print the release notes for one version: its section of CHANGELOG.md,
# from the line after `## [VERSION]` up to the next `## [` heading, with
# leading and trailing blank lines removed.
#
# Usage: scripts/release-notes.sh VERSION [CHANGELOG]
#
# Exits non-zero with a message on stderr when the section is missing or
# empty, so a release job never falls back to other text silently.
set -euo pipefail

if [ $# -lt 1 ] || [ $# -gt 2 ]; then
  echo "usage: $0 VERSION [CHANGELOG]" >&2
  exit 2
fi

version="$1"
changelog="${2:-CHANGELOG.md}"

if [ ! -f "$changelog" ]; then
  echo "error: $changelog not found" >&2
  exit 1
fi

notes=$(awk -v heading="## [$version]" '
  index($0, "## [") == 1 {
    if (found) exit
    if (index($0, heading) == 1) { found = 1; next }
  }
  found { print }
  END { if (!found) exit 3 }
' "$changelog") || {
  status=$?
  if [ "$status" -eq 3 ]; then
    echo "error: no '## [$version]' section in $changelog" >&2
  fi
  exit 1
}

# Drop leading blank lines; command substitution drops trailing ones.
notes=$(printf '%s\n' "$notes" | sed -e '/./,$!d')

if [ -z "${notes//[[:space:]]/}" ]; then
  echo "error: the '## [$version]' section in $changelog is empty" >&2
  exit 1
fi

printf '%s\n' "$notes"
