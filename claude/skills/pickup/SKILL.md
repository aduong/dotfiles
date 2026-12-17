---
name: pickup
description: Use when Adrian types /pickup or asks to take over a handoff note in this session. Claims an open note from ~/.claude/handoffs and continues its thread.
argument-hint: "[slug fragment]"
---

# Pickup

If the session's opening prompt says `ch` claimed the note for this session, `ch` has already claimed it and applied its name, model, effort, and directory: go straight to step 4.

1. List notes in `~/.claude/handoffs/*.md` with `status: open`, newest first. With an argument, take the newest whose filename contains it; otherwise take the newest. If several are open, name the others in one line.
2. Claim it: change `status: open` to `status: claimed` in its frontmatter.
3. Check the fit before continuing:
   - `name`, `model` or `effort` set and different from this session's: tell Adrian to run `/rename <name>`, `/model <model>` and `/effort <effort>` (only the ones that differ), and wait.
   - `cwd` different from this session's start directory: that repo's CLAUDE.md and project memory are not loaded here. Say so and suggest exiting and running `ch <slug>` instead; continue only if he says to.
4. Read the note and everything under "Read first", then continue from "Next step" under its working agreement.
