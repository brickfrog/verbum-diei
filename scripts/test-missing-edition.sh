#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
export GITHUB_OUTPUT="$scratch/output"
export VERBUM_DATE=2026-12-03
unset VERBUM_OVERRIDES
root="$scratch/published"

bash scripts/check-missing-edition.sh "$root"
test ! -e "$GITHUB_OUTPUT"

# Canonical HTML, JSON, and an old alias each independently stop recovery.
for file in "data/$VERBUM_DATE.json" "d/$VERBUM_DATE/index.html" "$VERBUM_DATE/index.html"; do
  mkdir -p "$root/$(dirname "$file")"
  printf original > "$root/$file"
  bash scripts/check-missing-edition.sh "$root"
  test "$(cat "$GITHUB_OUTPUT")" = 'skipped=true'
  test "$(cat "$root/$file")" = original
  rm "$GITHUB_OUTPUT" "$root/$file"
done

if VERBUM_DATE='' bash scripts/check-missing-edition.sh "$root"; then exit 1; fi
if VERBUM_DATE='../../test' bash scripts/check-missing-edition.sh "$root"; then exit 1; fi
if VERBUM_OVERRIDES='A=B' bash scripts/check-missing-edition.sh "$root"; then exit 1; fi
test ! -e "$GITHUB_OUTPUT"
