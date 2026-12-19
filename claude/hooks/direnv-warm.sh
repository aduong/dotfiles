#!/usr/bin/env bash
# hook: PostToolUse Bash 1800
# After a Bash command that runs `direnv allow`, builds the direnv environment of every .envrc
# allowed since the last run, so the first interactive `cd` into that directory doesn't wait on Nix.
set -uo pipefail

grep -q 'direnv allow' <<< "$(jq -r '.tool_input.command // empty')" || exit 0

allow_dir=~/.local/share/direnv/allow
state_dir=~/.cache/direnv-warm
mkdir -p "$state_dir"
stamp=$state_dir/last-run
exec 9> "$state_dir/lock"
flock 9

newer=(-mmin -60)
[[ -e $stamp ]] && newer=(-newer "$stamp")
next_stamp=$(mktemp "$state_dir/stamp.XXXXXX")

failed=0
while IFS= read -r -d '' record; do
  dir=$(dirname "$(cat "$record")")
  [[ -d $dir ]] || continue
  if ! out=$(cd "$dir" && direnv exec . true 2>&1); then
    printf 'direnv-warm: building the direnv environment in %s failed:\n%s\n' "$dir" "$(tail -n 20 <<< "$out")" >&2
    failed=1
  fi
done < <(find "$allow_dir" -type f "${newer[@]}" -print0)

mv "$next_stamp" "$stamp"
(( failed )) && exit 2
exit 0
