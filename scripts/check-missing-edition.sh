#!/usr/bin/env bash
# Only called by the missing-only workflow, after checking out gh-pages.
set -euo pipefail
date=${VERBUM_DATE:-}
published=${1:-.published}

if [[ ! $date =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ || -n ${VERBUM_OVERRIDES:-} ]]; then
  echo 'A missing-only recovery requires an exact YYYY-MM-DD date and no overrides.' >&2
  exit 1
fi

# Even one published artifact is enough to refuse an automatic overwrite.
# A partial or intentional correction needs an explicit ordinary manual run.
for file in "data/$date.json" "d/$date/index.html" "$date/index.html"; do
  if [[ -e "$published/$file" || -L "$published/$file" ]]; then
    echo "Preserving existing published files for $date."
    printf 'skipped=true\n' >> "${GITHUB_OUTPUT:?}"
    exit 0
  fi
done
echo "No published files for $date; proceeding with date-targeted recovery."
