#!/usr/bin/env bash
# Links Claude Code user config, skills, and scripts into place and registers the SessionStart hooks.

set -euo pipefail

script_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
claude_dir=~/.claude
settings=$claude_dir/settings.json

log() {
  echo -n -e '\e[38;5;34m'
  echo -n "$@"
  echo -e '\e[0m'
}

link_files() {
  log 'linking CLAUDE.md and hooks'
  mkdir -p "$claude_dir/hooks"
  ln -f -s "$script_dir/CLAUDE.md" "$claude_dir/CLAUDE.md"
  ln -f -s "$script_dir"/hooks/*.sh "$claude_dir/hooks/"
}

link_skills() {
  log 'linking skills'
  if [[ $(realpath "$claude_dir/skills" 2>/dev/null) == "$script_dir/skills" ]]; then
    return
  fi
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

# Links the pstack skills named in pstack-skills.txt into skills/, removes links to ones no
# longer named, and gitignores the links so pstack's files stay out of this repo.
link_pstack() {
  local list=$script_dir/pstack-skills.txt pstack=~/workspace/github/pstack/skills dest=$script_dir/skills
  [[ -f $list && -d $pstack ]] || return 0
  log 'linking pstack skills'
  local names link name
  names=$(sed 's/#.*//; s/[[:space:]]//g; /^$/d' "$list")
  for link in "$dest"/*; do
    if [[ -L $link && $(readlink "$link") == "$pstack"/* ]] && ! grep -qx "$(basename "$link")" <<< "$names"; then
      rm "$link"
    fi
  done
  echo '# Links to pstack skills, written by setup.sh from pstack-skills.txt.' > "$dest/.gitignore"
  for name in $names; do
    if [[ ! -d $pstack/$name ]]; then
      echo "no pstack skill named $name"
    elif [[ -e $dest/$name && ! -L $dest/$name ]]; then
      echo "skipping $name: one of your own skills has that name"
    else
      ln -f -s -n "$pstack/$name" "$dest/$name"
      echo "/$name" >> "$dest/.gitignore"
    fi
  done
}

link_bin() {
  log 'linking bin'
  mkdir -p ~/.local/bin
  local bin
  for bin in "$script_dir"/bin/*; do
    ln -f -s "$bin" ~/.local/bin/
  done
}

register_hooks() {
  local hook
  for hook in "$script_dir"/hooks/*.sh; do
    register_hook "~/.claude/hooks/$(basename "$hook") 2>/dev/null || true"
  done
}

register_hook() {
  local hook_cmd=$1
  [[ -e $settings ]] || echo '{}' > "$settings"
  if jq -e --arg cmd "$hook_cmd" '[.hooks.SessionStart[]?.hooks[]?.command] | index($cmd)' "$settings" > /dev/null; then
    log "already registered: $hook_cmd"
    return
  fi
  log "registering SessionStart hook: $hook_cmd"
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
link_pstack
link_bin
register_hooks
