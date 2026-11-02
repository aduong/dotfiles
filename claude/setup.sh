#!/usr/bin/env bash
# Links Claude Code user config and skills into ~/.claude and registers the SessionStart hook.

set -euo pipefail

script_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
claude_dir=~/.claude
settings=$claude_dir/settings.json
hook_cmd='~/.claude/hooks/check-claudemd-conflicts.sh 2>/dev/null || true'

log() {
  echo -n -e '\e[38;5;34m'
  echo -n "$@"
  echo -e '\e[0m'
}

link_files() {
  log 'linking CLAUDE.md and hooks'
  mkdir -p "$claude_dir/hooks"
  ln -f -s "$script_dir/CLAUDE.md" "$claude_dir/CLAUDE.md"
  ln -f -s "$script_dir/hooks/check-claudemd-conflicts.sh" "$claude_dir/hooks/"
}

link_skills() {
  log 'linking skills'
  mkdir -p "$claude_dir/skills"
  local skill dest
  for skill in "$script_dir"/skills/*/; do
    skill=${skill%/}
    dest=$claude_dir/skills/$(basename "$skill")
    if [[ -d $dest && ! -L $dest ]]; then
      echo "skipping $dest: a real directory is in the way; move it aside and rerun"
      continue
    fi
    ln -f -s -n "$skill" "$dest"
  done
}

register_hook() {
  [[ -e $settings ]] || echo '{}' > "$settings"
  if jq -e --arg cmd "$hook_cmd" '[.hooks.SessionStart[]?.hooks[]?.command] | index($cmd)' "$settings" > /dev/null; then
    log 'SessionStart hook already registered'
    return
  fi
  log 'registering SessionStart hook'
  local tmp
  tmp=$(mktemp)
  jq --arg cmd "$hook_cmd" '
    .hooks.SessionStart += [{
      matcher: "startup",
      hooks: [{type: "command", command: $cmd, timeout: 15}]
    }]' "$settings" > "$tmp"
  mv "$tmp" "$settings"
}

link_files
link_skills
register_hook
