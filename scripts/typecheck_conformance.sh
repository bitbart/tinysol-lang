#!/usr/bin/env bash
# Conformance check between the tinysol typechecker and the Solidity compiler.
#
# Each file under regression/typecheck/ (or given as argument) declares in its header
# the expected outcome of typechecking:
#   // expect: accept | reject              outcome of solc (and of tinysol)
#   // tinysol: accept | reject  (reason)   (optional) known divergence: outcome of tinysol
# The script typechecks each file with solc and with `tinysol typecheck` (a parse error
# counts as a rejection), and compares the outcomes with the expected ones.
#
# Usage: scripts/typecheck_conformance.sh [-v] [file.sol | dir ...]
#   -v   also show the error messages
#
# Exit status: 0 iff every file behaves as expected.

set -euo pipefail
cd "$(dirname "$0")/.."

verbose=0
if [[ "${1:-}" == "-v" ]]; then verbose=1; shift; fi

[[ $# -gt 0 ]] || set -- regression/typecheck
files=()
for arg in "$@"; do
  if [[ -d $arg ]]; then
    mapfile -t -O "${#files[@]}" files < <(find "${arg%/}" -name '*.sol' | sort)
  else
    files+=("$arg")
  fi
done
[[ ${#files[@]} -gt 0 ]] || { echo "no files found"; exit 1; }

for tool in solc dune; do
  command -v "$tool" >/dev/null || { echo "error: $tool not found in PATH"; exit 1; }
done
dune build 2>/dev/null
tinysol=_build/default/bin/main.exe

ok=0; mismatch=0; knowndiv=0; stale=0
printf '%-50s %-8s %-8s %-8s %s\n' "FILE" "EXPECT" "SOLC" "TINYSOL" "VERDICT"
for f in "${files[@]}"; do
  expect=$(sed -n 's|^// expect: *\([a-z]*\).*|\1|p' "$f" | head -1)
  tinyexp=$(sed -n 's|^// tinysol: *\([a-z]*\).*|\1|p' "$f" | head -1)
  [[ $expect == accept || $expect == reject ]] || { echo "$f: missing '// expect: accept|reject'"; exit 1; }

  if solc_out=$(solc "$f" 2>&1) && ! grep -q '^Error' <<<"$solc_out"; then solc=accept; else solc=reject; fi
  tiny_out=$("$tinysol" typecheck "$f" 2>&1 || true)
  if [[ -n $tiny_out ]] && ! grep -qv '^Typecheck ok$' <<<"$tiny_out"; then tiny=accept; else tiny=reject; fi

  if [[ $solc != "$expect" ]]; then verdict="MISMATCH (solc)"; mismatch=$((mismatch+1))
  elif [[ -n $tinyexp && $tiny == "$tinyexp" ]]; then verdict="known divergence"; knowndiv=$((knowndiv+1))
  elif [[ -n $tinyexp && $tiny == "$expect" ]]; then verdict="ok (stale known divergence)"; ok=$((ok+1)); stale=$((stale+1))
  elif [[ $tiny == "$expect" ]]; then verdict="ok"; ok=$((ok+1))
  else verdict="MISMATCH"; mismatch=$((mismatch+1))
  fi
  printf '%-50s %-8s %-8s %-8s %s\n' "${f#regression/typecheck/}" "$expect" "$solc" "$tiny" "$verdict"
  if [[ $verbose == 1 && $verdict != ok ]]; then
    [[ $solc == reject ]] && printf '    solc:    %s\n' "$(grep -m1 '^Error' <<<"$solc_out" || true)"
    [[ $tiny == reject ]] && printf '    tinysol: %s\n' "$(grep -m1 -v '^Typecheck ok$' <<<"$tiny_out" || true)"
  fi
done

echo
echo "$ok ok, $mismatch mismatches, $knowndiv known divergences"
[[ $stale -eq 0 ]] || echo "warning: $stale known divergences no longer diverge: remove their '// tinysol:' line"
[[ $mismatch -eq 0 ]]
