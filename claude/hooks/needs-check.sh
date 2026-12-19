#!/usr/bin/env bash
# hook: Stop * 10
# Requires each interactive session to run `needs` once per stop, so `cs` can show what it needs; the rules are in needs_check.py.
exec python3 -I "$(dirname "$(readlink -f "$0")")/needs_check.py"
