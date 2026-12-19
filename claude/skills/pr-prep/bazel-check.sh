#!/usr/bin/env bash
# Runs what CI runs (gazelle, bazel build with nogo, and bazel test) on the Bazel
# packages changed in base...head. Run from the worktree with head checked out.
# Usage: bazel-check.sh [base [head]]   (defaults: master, HEAD)
set -euo pipefail

base=${1:-master}
head=${2:-HEAD}
if [[ $(git rev-parse "$head") != $(git rev-parse HEAD) ]]; then
  echo "check out $head first: bazel builds the working tree" >&2
  exit 2
fi

mapfile -t packages < <("$(dirname "$0")/bazel-packages.sh" "$base" "$head")
if [[ ${#packages[@]} -eq 0 ]]; then
  echo "no Bazel packages changed"
  exit 0
fi

status=0
# CI fails when gazelle would change a BUILD file; it leaves the change here to amend.
dirs=("${packages[@]#//}")
dirs=("${dirs[@]%:all}")
bazel run //:gazelle -- "${dirs[@]}" || status=1
if ! git diff --quiet -- '*BUILD.bazel' '*BUILD'; then
  echo "gazelle changed BUILD files:" >&2
  git diff --stat -- '*BUILD.bazel' '*BUILD' >&2
  status=1
fi
bazel build --keep_going "${packages[@]}" || status=1
# Exit 4 means the packages have no test targets, which is not a failure.
bazel test --keep_going "${packages[@]}" || [[ $? -eq 4 ]] || status=1
echo "bazel-check $(git rev-parse --short=11 HEAD): $([[ $status -eq 0 ]] && echo pass || echo FAIL)"
exit $status
