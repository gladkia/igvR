#!/bin/bash
# Demo film: igvR on igvShiny's widget, driven from a live R session (each step runs real R code from
# cmd/*.R; the film shows the R console next to the browser, so it proves the steps, not narrates them).
# Records with lc-film.py, a Playwright + Brave + ffmpeg film recorder (not public yet; LC_FILM = its path),
# scenario: scenariusz.json. Keep the mp4 out of git (Drive / release asset).
#   dev/film/nagraj.sh <output dir> [--shots] [--headed]
# Installs igvShiny and igvR from the local checkouts into FILM_LIB first, so the film shows those builds.
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
OUT=${1:?usage: nagraj.sh <output dir>}; shift
FILM=${LC_FILM:?set LC_FILM to the path of lc-film.py}
LIB=${FILM_LIB:-$HOME/.cache/igvr-film/lib}
SRC=${SRC:-$HOME/git/open-sourced}
[ -f "$FILM" ] || { echo "no lc-film.py at $FILM" >&2; exit 1; }
mkdir -p "$OUT" "$LIB"; OUT=$(cd "$OUT" && pwd)
for p in igvShiny igvR; do   # from /tmp: igvShiny's .Rprofile would redirect the install to its project library
  (cd /tmp && R_LIBS="$LIB" R CMD INSTALL --no-test-load "$SRC/$p" > "$OUT/install-$p.log" 2>&1) \
    || { echo "install $p failed: $OUT/install-$p.log" >&2; exit 1; }
  echo "$p $(git -C "$SRC/$p" rev-parse --short HEAD) $(grep '^Version:' "$SRC/$p/DESCRIPTION")"
done
Q="$OUT/q"; rm -rf "$Q"; mkdir -p "$Q"; cp "$HERE/stage.html" "$Q/"; : > "$Q/console.txt"
python3 -m http.server 8099 --bind 127.0.0.1 --directory "$Q" > "$Q/http.log" 2>&1 & HPID=$!
FILM_LIB="$LIB" Rscript --vanilla "$HERE/driver.R" "$Q" > "$Q/driver.log" 2>&1 & RPID=$!
trap 'kill $HPID $RPID 2>/dev/null; rm -f "$OUT/.env"' EXIT
for _ in $(seq 30); do curl -s -o /dev/null http://127.0.0.1:8099/stage.html && break; sleep 0.5; done
printf 'LC_URL=http://127.0.0.1:8099\nLC_USER=-\nLC_PASS=-\n' > "$OUT/.env"
uv run --no-project "$FILM" "$HERE/scenariusz.json" "$OUT" --env "$OUT/.env" --var "film=$HERE" --var "q=$Q" "$@"
