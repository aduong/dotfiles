---
name: history
description: Search Adrian's past Claude Code sessions. Use when he refers to past work without the context ("like we did for the installer", "a teammate's approach", "the wiki decision"), when you are about to ask him something past sessions may answer (why a choice was made, which branch, what was tried), when you are about to revisit or reverse a decision that may already have been made, when a handoff note's parent session has ended, or when he asks "what did we decide / discuss / do about X" or types /history.
argument-hint: "[question]"
---

# History

1. Update the text copy: `claude-history-sync`.
2. Search `~/.cache/claude-history/<project>/` in tiers, stopping when the question is settled:
   - `<date>-<session>.txt`: the conversation. Lines are `L<raw line> <date> <local time> <role>: <text>`; roles user, claude, tool, result, result!, peer <name>, summary, title. Headers give session, title, cwd, branches, time, raw path.
   - `<date>-<session>.results.txt`: every tool result in full (fetched docs, command output).
   - The raw JSONL named in `# raw`, only for a specific line (`sed -n '<n>p' <raw> | cut -c1-3000`), or as a last resort with `timeout 60` on every command.
3. Search like an investigator: obvious terms, then synonyms, identifiers, names, and dates; `rg -l`/`-c` before reading; narrow by project, date, role; read around hits with `-C`. Ignore hits in the current session's own file.
4. Forks replay their parent's history, so the same line appears in several sessions; cite the earliest and don't count replays as separate work. Dates in the copy are local time.
5. Later sessions supersede earlier ones. When a transcript contradicts a memory, trust the later transcript and say the memory needs updating.

## Report

- Answer with dates and session IDs, and `claude --resume <id>` when reopening a session would help.
- Always list the terms tried with hit counts. Say "not found with these terms", never "never discussed".
- When searching unprompted, say so in one line ("From the 2026-11-19 session: …") and keep going.
- When invoked by name, end with one line: "Found what you needed?"
