#!/bin/sh
# dump.sh BIN FILE... : the user file's section of `eu dump ast`, and its
# bindings from `eu dump desugared` and `eu dump cooked`.
b=$1; shift
for f in "$@"; do
  echo "== $f: $(cat "$f")"
  NO_COLOR=1 timeout 60 "$b" dump ast "$f" 2>&1 | awk -v f="--- $f ---" '/^--- /{p=($0==f); next} p && NF'
  for ph in desugared cooked; do
    echo "-- $ph"
    NO_COLOR=1 timeout 60 "$b" dump $ph "$f" 2>&1 > /tmp/dump.$$
    n=$(grep -n '^in let [a-z]* = ' /tmp/dump.$$ | tail -1 | cut -d: -f1)
    tail -n +"$n" /tmp/dump.$$; rm -f /tmp/dump.$$
  done
done
