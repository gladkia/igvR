#!/usr/bin/env bash
# Check that the external assets igvR points at are still reachable.
#
# Ported from igvShiny (.github/scripts/check-asset-urls.sh, igvShiny#115).
# The demos and vignettes load tracks and genomes from hosts we do not control
# (igv.org, AWS, UCSC, ENCODE, raw.githubusercontent.com). Vignette code is not
# evaluated at build time, so nothing else notices when one of them starts to
# 404: the amp-ad VCFs behind vcfDemo.R were gone for months (#45).
#
# URLs are scraped from the sources rather than listed here, so the check
# cannot drift away from what the code actually requests.
#
# Usage: .github/scripts/check-asset-urls.sh [--markdown]
# Exit:  0 all reachable, 1 at least one failed, 2 the scrape itself is broken.

set -uo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)" || exit 1
cd "$repo_root" || exit 1

markdown=false
[[ "${1:-}" == "--markdown" ]] && markdown=true

# Sources that carry URLs a user's session fetches. explore/ is excluded:
# vendored igv.js builds with upstream's own URLs, and scratch work.
sources=(
  R
  inst/demos
  vignettes
)

# Placeholder and unreachable-by-design hosts used in documentation examples.
placeholder_re='^https?://(example\.org|127\.0\.0\.1|localhost|a\.bed|b\.bed|\.\.\.)'

# Attribution links in comments, not assets igv.js fetches. Their last segment
# looks like a file, so the scrape below keeps them, and bot-blocking hosts
# answer both HEAD and the ranged GET with 403 - a permanent false failure.
prose_re='^https?://(www\.elated\.com|www\.pnas\.org)/'

# Assembled at run time from a base URL plus a file name (sprintf in
# v02.customGenome.Rmd and inst/demos/customGenome.R), so the scrape only sees
# the directory. Listed in full.
composed_urls=(
  https://raw.githubusercontent.com/gladkia/igvR/master/inst/extdata/sarsGenome/Sars_cov_2.ASM985889v3.dna.toplevel.fa
  https://raw.githubusercontent.com/gladkia/igvR/master/inst/extdata/sarsGenome/Sars_cov_2.ASM985889v3.dna.toplevel.fa.fai
  https://raw.githubusercontent.com/gladkia/igvR/master/inst/extdata/sarsGenome/Sars_cov_2.ASM985889v3.101.gff3
)

# The URL scrape, for the given paths. A function so each source can be
# checked on its own below.
scrape() {
    grep -rhoE 'https?://[^"'"'"'`) ,]+' "$@" 2>/dev/null |
      sed -E 's/[.,;:)]+$//' |
      grep -vE "$placeholder_re" |
      grep -vE "$prose_re" |
      grep -vE '^https?://[^/]*%[ds]' |
      # Keep only URLs whose last segment looks like a file. Bare directories
      # (CRAN mirrors, S3 prefixes, base URLs) answer 403/404 by design and
      # would report as permanent failures.
      grep -E '^https?://[^/]+/' |
      grep -E '/[^/]+\.[A-Za-z0-9]+$'
}

# A missing or emptied source would shrink the scrape silently (grep's errors
# are discarded, and composed_urls alone would still pass): every source must
# yield checkable URLs of its own. Each one has some today.
for src in "${sources[@]}"; do
  if [[ -z "$(scrape "$src")" ]]; then
    echo "No checkable URLs in source $src — the scrape is broken, not the assets." >&2
    exit 2
  fi
done

# A composed URL the callers no longer build would keep probing an old asset:
# both its base and its quoted file name must still appear in a source.
for url in "${composed_urls[@]}"; do
  if ! grep -rqF "${url%/*}" "${sources[@]}" 2>/dev/null ||
     ! grep -rqF "\"${url##*/}\"" "${sources[@]}" 2>/dev/null; then
    echo "Composed URL $url is not built in any source any more — update composed_urls." >&2
    exit 2
  fi
done

# Read into an array without mapfile — macOS still ships bash 3.2.
urls=()
while IFS= read -r url; do
  urls+=("$url")
done < <(
  {
    scrape "${sources[@]}"
    printf '%s\n' "${composed_urls[@]}"
  } | sort -u
)

if [[ ${#urls[@]} -eq 0 ]]; then
  echo "No URLs found — the scrape is broken, not the assets." >&2
  exit 2
fi

failed=()

check_url() {
  local url="$1" code
  # HEAD first; some static hosts answer it with 403/405, so fall back to a
  # single-byte ranged GET before calling the asset dead.
  local ua="Mozilla/5.0 (compatible; igvR-asset-check/1.0)"
  code=$(curl -sSL -A "$ua" --max-time 30 -o /dev/null -w '%{http_code}' -I "$url" 2>/dev/null)
  if [[ "$code" =~ ^2 ]]; then
    echo "$code"
    return 0
  fi
  code=$(curl -sSL -A "$ua" --max-time 30 -o /dev/null -w '%{http_code}' -r 0-0 "$url" 2>/dev/null)
  echo "$code"
  [[ "$code" =~ ^2 ]]
}

printf 'Checking %d external asset URLs\n\n' "${#urls[@]}"

for url in "${urls[@]}"; do
  if code=$(check_url "$url"); then
    printf '  ok   %-6s %s\n' "$code" "$url"
  else
    printf '  FAIL %-6s %s\n' "${code:-000}" "$url"
    failed+=("${code:-000}|$url")
  fi
done

echo
if [[ ${#failed[@]} -eq 0 ]]; then
  printf 'All %d URLs reachable.\n' "${#urls[@]}"
  exit 0
fi

printf '%d of %d URLs unreachable.\n' "${#failed[@]}" "${#urls[@]}"

if $markdown; then
  {
    echo "| HTTP | URL |"
    echo "|------|-----|"
    for entry in "${failed[@]}"; do
      printf '| `%s` | %s |\n' "${entry%%|*}" "${entry#*|}"
    done
  } >"${ASSET_REPORT:-asset-url-report.md}"
fi

exit 1
