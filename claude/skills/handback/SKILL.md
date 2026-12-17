---
name: handback
description: Use when a session started from a handoff note is done with its thread and Adrian wants the results back in the parent: "/handback", "hand this back", "send this back to the parent".
argument-hint: "[note to the parent]"
---

# Handback

1. Find this session's note: the one under `~/.claude/handoffs/` it was started from (`ch` or `/pickup`). If unclear, ask.
2. Append to the note:

   ```markdown
   ## Outcome
   ### Decided
   <each decision with its reason>
   ### Changed
   <commits and branches, docs and memories updated, PRs, cluster or job state left behind>
   ### Open
   <unresolved questions and next steps, and what the parent should act on>
   ```

   Verify "Changed" (`git log`, `git status`, job status) rather than recalling it. Decisions already written into docs get a link, not a restatement. Include Adrian's argument, if any, under "Open".
3. Set `status: returned` in the frontmatter.
4. SendMessage to the note's `parent`: two or three lines saying what was settled and what needs the parent, then: "Details in <note path> under Outcome. Once absorbed, move the note to `~/.claude/handoffs/done/`." If the parent is not running, say so; the note is the record, and Adrian resumes the parent when ready.
5. Tell Adrian it was sent. This session can be closed.
