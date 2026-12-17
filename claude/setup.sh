#!/usr/bin/env bash
# Links Claude Code user config, skills, and scripts into place and registers the hooks.

set -euo pipefail

script_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
claude_dir=~/.claude
settings=$claude_dir/settings.json
private_dir=${DOTFILES_PRIVATE:-~/workspace/dotfiles-private}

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

# Starts skills/.gitignore afresh; the link_* steps below add the links they write to it,
# keeping linked skills out of this repo.
reset_skill_ignores() {
  echo '# Links to pstack and private skills, written by setup.sh.' > "$script_dir/skills/.gitignore"
}

# Links the pstack skills named in pstack-skills.txt into skills/ and removes links to ones no
# longer named.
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

# Links the private overlay (work context kept out of this public repo) to ~/.claude/private and
# its skills into skills/.
link_private() {
  [[ -d $private_dir/claude ]] || return 0
  log 'linking private config'
  ln -f -s -n "$private_dir/claude" "$claude_dir/private"
  local skill name dest=$script_dir/skills
  for skill in "$private_dir"/claude/skills/*/; do
    skill=${skill%/}
    name=$(basename "$skill")
    if [[ -e $dest/$name && ! -L $dest/$name ]]; then
      echo "skipping private skill $name: a public skill has that name"
      continue
    fi
    ln -f -s -n "$skill" "$dest/$name"
    echo "/$name" >> "$dest/.gitignore"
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

# A hook's "# hook: <event> <matcher> <timeout>" line picks where it runs; without one it runs at startup.
register_hooks() {
  local hook event matcher timeout cmd
  for hook in "$script_dir"/hooks/*.sh; do
    event= matcher= timeout=
    read -r event matcher timeout < <(sed -n 's/^# hook: //p' "$hook") || true
    cmd="~/.claude/hooks/$(basename "$hook")"
    # A failing startup hook stays quiet; other hooks report failures to Claude through stderr and exit 2.
    [[ ${event:-SessionStart} == SessionStart ]] && cmd+=" 2>/dev/null || true"
    register_hook "$cmd" "${event:-SessionStart}" "${matcher:-startup}" "${timeout:-15}"
  done
}

# register_hook <command> <event> <matcher> <timeout>: adds the command to settings.json unless already there.
register_hook() {
  local hook_cmd=$1 event=$2 matcher=$3 timeout=$4
  [[ -e $settings ]] || echo '{}' > "$settings"
  if jq -e --arg cmd "$hook_cmd" --arg ev "$event" '[.hooks[$ev][]?.hooks[]?.command] | index($cmd)' "$settings" > /dev/null; then
    log "already registered: $hook_cmd"
    return
  fi
  log "registering $event hook: $hook_cmd"
  local tmp
  tmp=$(mktemp)
  jq --arg cmd "$hook_cmd" --arg ev "$event" --arg m "$matcher" --argjson t "$timeout" '
    .hooks[$ev] += [{
      matcher: $m,
      hooks: [{type: "command", command: $cmd, timeout: $t}]
    }]' "$settings" > "$tmp"
  mv "$tmp" "$settings"
}

link_files
reset_skill_ignores
link_pstack
link_private
link_skills
link_bin
register_hooks
