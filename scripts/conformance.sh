#!/usr/bin/env bash
# Conformance check between tinysol and Solidity.
#
# Runs the given Forge test files (default: all *.t.sol under contracts/ and regression/;
# a directory stands for all the *.t.sol files under it)
# both with `forge test` (actual Solidity/EVM) and with `tinysol test`,
# and compares the outcome of each test function.
#
# Usage: scripts/conformance.sh [-v] [file.t.sol | dir ...]
#   e.g. scripts/conformance.sh regression
#   -v   also show the failure reasons
#
# Tests listed in scripts/known_divergences.txt are expected to diverge
# (tinysol deliberately abstracts some aspects of the EVM): their mismatches
# are reported as "known" and do not count as failures.
#
# Exit status: 0 iff every test passes on both sides, except for known divergences.

set -euo pipefail
cd "$(dirname "$0")/.."

verbose=0
if [[ "${1:-}" == "-v" ]]; then verbose=1; shift; fi

[[ $# -gt 0 ]] || set -- contracts regression
files=()
for arg in "$@"; do
  if [[ -d $arg ]]; then
    mapfile -t -O "${#files[@]}" files < <(find "${arg%/}" -name '*.t.sol' | sort)
  else
    files+=("$arg")
  fi
done
[[ ${#files[@]} -gt 0 ]] || { echo "no test files found"; exit 1; }

for tool in forge jq dune; do
  command -v "$tool" >/dev/null || { echo "error: $tool not found in PATH"; exit 1; }
done

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# --- Solidity side -----------------------------------------------------------
# One row per test: <file>:<contract> TAB <test> TAB PASS|FAIL TAB <reason>
match=$(printf '%s,' "${files[@]}"); match="{${match%,}}"   # glob
if ! forge test --json --match-path "$match" >"$tmp/forge.json" 2>"$tmp/forge.err"; then
  # forge exits with 1 when some test fails: that is fine, as long as we got JSON
  if ! [[ -s "$tmp/forge.json" ]] || ! jq -e 'type == "object"' "$tmp/forge.json" >/dev/null 2>&1; then
    echo "error: forge test failed:"; cat "$tmp/forge.err" "$tmp/forge.json"; exit 1
  fi
fi
jq -r 'to_entries[] | .key as $suite | .value.test_results | to_entries[]
       | [$suite, (.key | sub("\\(.*$"; "")),
          (if .value.status == "Success" then "PASS" else "FAIL" end),
          ((.value.reason // "") | gsub("[\t\n]"; " "))] | @tsv' \
  "$tmp/forge.json" | sort >"$tmp/forge.tsv"

# --- tinysol side ------------------------------------------------------------
dune build 2>/dev/null
tinysol=_build/default/bin/main.exe
for f in "${files[@]}"; do
  "$tinysol" test "$f" 2>&1 || true
done | awk -F'\t' '
  /^Ran [0-9]+ tests for / { suite = $0; sub(/^Ran [0-9]+ tests for /, "", suite); next }
  /^\[PASS\] / { t = $0; sub(/^\[PASS\] /, "", t); sub(/\(\)$/, "", t); print suite "\t" t "\tPASS\t"; next }
  /^\[FAIL/ {
    t = $0; sub(/^.*\] /, "", t); sub(/\(\)$/, "", t)
    r = $0; sub(/^\[FAIL: /, "", r); sub(/\] [^ ]*$/, "", r)
    print suite "\t" t "\tFAIL\t" r; next }
  /^(Error in |Fatal error)/ { print "tinysol: " $0 > "/dev/stderr" }
' | sort >"$tmp/tinysol.tsv"

# --- comparison --------------------------------------------------------------
# join on "<file>:<contract>::<test>"
key() { awk -F'\t' '{print $1"::"$2"\t"$3"\t"$4}' "$1" | sort -t $'\t' -k1,1; }
join -t $'\t' -a1 -a2 -e MISSING -o 0,1.2,2.2,1.3,2.3 <(key "$tmp/forge.tsv") <(key "$tmp/tinysol.tsv") \
  >"$tmp/joined.tsv"

# known divergences: one key per line, comments start with #
known_file=scripts/known_divergences.txt
known=" "
if [[ -f $known_file ]]; then
  while read -r k _; do known+="$k "; done < <(sed 's/#.*//' "$known_file" | grep -v '^[[:space:]]*$')
fi
is_known() { [[ $known == *" $1 "* ]]; }

ok=0; mismatch=0; bothfail=0; knowndiv=0; stale=0
printf '%-60s %-8s %-8s %s\n' "TEST" "FORGE" "TINYSOL" "VERDICT"
while IFS=$'\t' read -r k fs ts fr tr; do
  if [[ $fs == PASS && $ts == PASS ]] && is_known "$k"; then verdict="ok (stale known divergence)"; ok=$((ok+1)); stale=$((stale+1))
  elif [[ $fs == PASS && $ts == PASS ]]; then verdict="ok"; ok=$((ok+1))
  elif [[ $fs == "$ts" ]]; then verdict="both fail"; bothfail=$((bothfail+1))
  elif is_known "$k" && [[ $fs != MISSING && $ts != MISSING ]]; then verdict="known divergence"; knowndiv=$((knowndiv+1))
  else verdict="MISMATCH"; mismatch=$((mismatch+1))
  fi
  printf '%-60s %-8s %-8s %s\n' "${k}" "$fs" "$ts" "$verdict"
  if [[ $verbose == 1 && $verdict != ok* ]]; then
    [[ $fs == FAIL ]] && printf '    forge:   %s\n' "$fr"
    [[ $ts == FAIL ]] && printf '    tinysol: %s\n' "$tr"
  fi
done <"$tmp/joined.tsv"

echo
echo "$ok ok, $mismatch mismatches, $bothfail failing on both sides, $knowndiv known divergences"
[[ $stale -eq 0 ]] || echo "warning: $stale known divergences no longer diverge: remove them from $known_file"
[[ $mismatch -eq 0 && $bothfail -eq 0 ]]
