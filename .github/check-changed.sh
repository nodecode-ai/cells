#!/usr/bin/env bash
# check-changed.sh --- run safety-lint, structural lint, and unit tests for every
# cell folder added or modified relative to BASE_REF (default: origin/main).
#
# usage: .github/check-changed.sh [BASE_REF]
set -euo pipefail

here="$(cd "$(dirname "$0")/.." && pwd)"
base="${1:-origin/main}"

cd "$here"
python3 .github/safety-lint.py
.github/lint.sh

mapfile -t folders < <(
  git diff --name-only "$base"...HEAD -- providers/ tools/ rooms/ \
    | awk -F/ 'NF>=2 {print $1 "/" $2}' \
    | sort -u
)

if [ "${#folders[@]}" -eq 0 ]; then
  echo "check-changed: no cell folders modified relative to $base"
  exit 0
fi

failed=0
for folder in "${folders[@]}"; do
  if [ ! -d "$folder" ]; then
    echo "check-changed: skip removed folder $folder"
    continue
  fi
  name="$(basename "$folder")"
  asd="$folder/$name.asd"
  if [ ! -f "$asd" ]; then
    echo "check-changed: FAIL $folder missing $asd" >&2
    failed=1
    continue
  fi
  if grep -qE "test-op|\"${name}/test\"" "$asd"; then
    echo "check-changed: testing $folder"
    if ! .github/test-cell.sh "$folder" "changed-$name"; then
      echo "check-changed: FAIL unit tests in $folder" >&2
      failed=1
    fi
  else
    echo "check-changed: note $folder has no test-op system in $asd"
  fi
done

exit "$failed"
