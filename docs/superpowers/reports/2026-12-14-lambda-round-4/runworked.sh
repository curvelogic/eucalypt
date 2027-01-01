#!/bin/sh
# runworked.sh FILE BIN : evaluate r.wNN for every wNN in FILE separately.
# Prints "wNN | value" or "wNN | ERR <first error line>". Type warnings
# (which cover the whole file) are left out; run `eu check FILE` for them.
f=$1; b=$2; dir=$(dirname "$f")
for w in $(grep -oE '^  w[0-9]+[a-z]*' "$f" | tr -d ' '); do
  err=$(mktemp)
  out=$(cd "$dir" && NO_COLOR=1 timeout 60 "$b" "$(basename "$f")" -e "r.$w" -j 2>"$err")
  if [ $? -eq 0 ]; then echo "$w | $(echo "$out" | tr -d ' \n')"
  else echo "$w | ERR $(grep -m1 -E '^error' "$err")"; fi
  rm -f "$err"
done
