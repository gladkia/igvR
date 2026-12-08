#!/bin/bash
# Queue one R file for driver.R and wait until it finished, or until it asked for a page
# (url.txt changed: the stage must load it before R can go on, so do not wait for done here).
#   r.sh <queue dir> <file.R>        exit 1 = this or the previous command failed in R
set -euo pipefail
Q=$1; F=$2
shopt -s nullglob; c=("$Q"/cmd-*.R); n=$(( ${#c[@]} + 1 ))
done_ok() {   # wait for done-NNN; fail if R reported an error
  local d; d=$(printf '%s/done-%03d' "$Q" "$1")
  for _ in $(seq 1200); do [ -f "$d" ] && break; sleep 0.1; done
  [ -f "$d" ] || { echo "timeout waiting for $d" >&2; exit 1; }
  [ "$(cat "$d")" = ok ] || { echo "R command $1 failed:" >&2; tail -5 "$Q/console.txt" >&2; exit 1; }
}
if [ "$n" -gt 1 ]; then done_ok $((n - 1)); fi
url0=$(cat "$Q/url.txt" 2>/dev/null || true)
cp "$F" "$Q/cmd.tmp"; mv "$Q/cmd.tmp" "$(printf '%s/cmd-%03d.R' "$Q" "$n")"
d=$(printf '%s/done-%03d' "$Q" "$n")
for _ in $(seq 1200); do
  [ -f "$d" ] && { done_ok "$n"; exit 0; }
  [ "$(cat "$Q/url.txt" 2>/dev/null || true)" != "$url0" ] && exit 0
  sleep 0.1
done
echo "timeout: $F" >&2; exit 1
