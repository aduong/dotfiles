#!/usr/bin/env bash
# On the first session after a Claude Code update, ask the model to check
# ~/.claude/CLAUDE.md against its built-in system prompt.
set -euo pipefail

claudemd="$HOME/.claude/CLAUDE.md"
stamp="$HOME/.claude/.last-checked-version"

[[ -f "$claudemd" ]] || exit 0
version="$(claude --version 2>/dev/null | awk '{print $1}')"
[[ -n "$version" ]] || exit 0
[[ "$(cat "$stamp" 2>/dev/null || true)" == "$version" ]] && exit 0

echo "$version" > "$stamp"

msg="Claude Code is now version $version. Compare the instructions in $claudemd (loaded above) against your built-in system prompt. If any of them contradicts the built-in prompt, open your first response with one line naming the instruction and the conflict. If none do, do not mention this check."

jq -n --arg ctx "$msg" '{hookSpecificOutput: {hookEventName: "SessionStart", additionalContext: $ctx}}'
