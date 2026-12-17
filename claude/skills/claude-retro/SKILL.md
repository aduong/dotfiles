---
name: claude-retro
description: Use when Adrian wants a retro on how he uses Claude Code: "/claude-retro", "claude retro", "how can I improve my usage of Claude", "look at my sessions for improvements". Mines recent transcripts, audits config and memory, scores the previous retro, and works through recommendations with him.
argument-hint: "[since YYYY-MM-DD]"
---

# Claude retro

Log: `~/.claude/private/workflow-optimizations.md` (TODOs at top, one dated section per retro). Last retro date: `~/.claude/.last-retro`.

Investigation is read-only: no command with side effects to learn what a tool does (`ghostty +new-window` opened windows when asked for help). Archive memories to `~/.claude/backups/` before removing them; the memory dirs are not under git.

## 0. Ask

Before mining, ask Adrian what stood out since the last retro, good or bad, and wait. Transcripts show corrections and interrupts but not what worked; his answer covers that. Weigh it as evidence alongside the data.

## 1. Mine

```sh
python3 -I ~/.claude/skills/claude-retro/mine.py --since "${since:-$(cat ~/.claude/.last-retro)}" --out /tmp/claude-retro
```

Read `stats.md` yourself. Do not read `messages/*.txt` in this session.

## 2. Read in parallel

One general-purpose subagent per `messages/<project>.txt` over ~5 KB (split files over ~100 KB by session halves). Brief each with the file path and this ask: recurring requests he retypes, corrections he makes to Claude, friction (interrupts, waiting on logins, re-explaining context), concepts he asks about repeatedly, and multi-session coordination problems. Each finding with counts and two or three verbatim quotes. Report patterns, not a summary of the work.

## 3. Inventory and verify

- User and project CLAUDE.md files, `~/.claude/settings.json` (autoMode environment, hooks, plugins), each repo's `.claude/settings*.json`, skills (user, project, plugin), every `~/.claude/projects/*/memory/`.
- Broken links: `find -L ~/.claude -maxdepth 2 -xtype l`, skills that should load but are missing from the available-skills list.
- Memories: check each project or TODO memory's claims against the repo (`git log origin/<default>`, `git grep`), not its age. Flag duplicates of CLAUDE.md or skills, and preferences that apply across repos but live in one project's memory.
- Contradictions between memories, CLAUDE.md, and the harness's own instructions.
- `~/.claude/private/areas.md`: propose areas, paths, keywords, or people to add, and stale ones to drop, from this period's sessions and his commits; confirm *(inferred)* entries with him.

## 4. Score the last retro

For each TODO and each change made last time: done or not, and whether it worked, from this period's data (skill invocation counts in `stats.md`, whether the retyped phrase or friction disappeared). A built-but-unused skill is a finding.

Score each trial in the Trials section of the user CLAUDE.md from the "Trial verdicts" in `stats.md` (his replies to "pstack check:") and the skills' invocation counts. Recommend keep, drop, or expand per skill; once he decides, edit the skills list (for pstack, `claude/pstack-skills.txt`, then `setup.sh`) and remove the trial's lines from CLAUDE.md.

## 5. Write up

Append `## Retro <today>` to the log: period and volume, what last retro's changes did, findings ranked by evidence (each with counts and the fix), and new TODOs added to the top list. Follow the `doc-critique` rules. Then present the recommendations to Adrian in the conversation and work through them one decision at a time; apply only what he approves.

## 6. Close

Write today's date to `~/.claude/.last-retro`. Tick finished TODOs.
