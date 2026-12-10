#!/usr/bin/env bash
# At most once a day, remind about /claude-retro when the last one is over four weeks old.
set -euo pipefail

last_retro="$HOME/.claude/.last-retro"
stamp="$HOME/.claude/.last-retro-reminder"
reminder_after_days=28

[[ -f "$last_retro" ]] || exit 0
[[ "$(cat "$stamp" 2>/dev/null || true)" == "$(date +%F)" ]] && exit 0

days=$(( ( $(date +%s) - $(date -d "$(cat "$last_retro")" +%s) ) / 86400 ))
(( days > reminder_after_days )) || exit 0

date +%F > "$stamp"
msg="The last Claude retro was $days days ago. Mention this in one line at the end of your first response, suggesting /claude-retro."
jq -n --arg ctx "$msg" '{hookSpecificOutput: {hookEventName: "SessionStart", additionalContext: $ctx}}'
