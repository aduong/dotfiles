#!/usr/bin/env bash
# Renders a diagram headlessly at each level and prints how many edges it drew.
# A level that prints "failed" threw an error; open the page to see it.
# Usage: check.sh <diagram.html> [max-level]
set -euo pipefail

file=$(realpath "$1")
max_level=${2:-4}
chrome=$(command -v google-chrome || command -v chromium || command -v chromium-browser)

for level in $(seq 1 "$max_level"); do
  edges=$("$chrome" --headless=new --no-sandbox --disable-gpu --window-size=1500,1000 \
    --virtual-time-budget=2000 --dump-dom "file://$file#level=$level" 2>/dev/null \
    | grep -o 'data-edges="[0-9]*"' | grep -o '[0-9]*' || true)
  echo "level $level: ${edges:-failed} edges"
done
