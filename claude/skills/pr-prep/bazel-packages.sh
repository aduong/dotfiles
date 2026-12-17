#!/usr/bin/env bash
# Prints //pkg:all for each Bazel package owning a file changed in base...head.
# Usage: bazel-packages.sh [base [head]]   (defaults: master, HEAD)
set -euo pipefail

base=${1:-master}
head=${2:-HEAD}

has_build() { git cat-file -e "$head:${1}BUILD.bazel" 2>/dev/null || git cat-file -e "$head:${1}BUILD" 2>/dev/null; }

git diff --name-only --diff-filter=d "$base...$head" | while read -r file; do
  dir=$(dirname "$file")
  while [[ $dir != . ]] && ! has_build "$dir/"; do
    dir=$(dirname "$dir")
  done
  if [[ $dir != . ]]; then
    echo "//$dir:all"
  elif has_build ''; then
    echo '//:all'
  fi
done | sort -u
