---
name: handoff
description: Use when Adrian wants to move a thread into a new session instead of forking: "hand this off", "/handoff", "start a new session for this". Writes a handoff note that `ch` or `/pickup` starts from.
argument-hint: "[--name N] [--model M] [--effort E] [thread]"
---

# Handoff

Write `~/.claude/handoffs/<YYYY-MM-DD>-<slug>.md` (create the directory if needed). `--name` names the child session; `[thread]` is a phrase for the thread, not a session name; without it, infer the thread from the recent conversation. Slug: 2–5 words from the thread.

## Note

```markdown
---
thread: <one line>
cwd: <absolute path the child should start in>
parent: <this session's name>
name: <only if --name given>
model: <only if --model given>
effort: <only if --effort given>
status: open
---

## Goal
## Decisions
<each with its reason>
## State
<branches, worktrees, uncommitted changes, PRs, running jobs, clusters touched>
## Open questions
## Next step
## Read first
<docs, memories, PRs, files: links, not copies>
## Working agreement
Ask <parent> by SendMessage when context is missing instead of guessing; if <parent> has ended, search its history with the history skill (its title is <parent>). Write decisions into the docs above as they are made.
```

- Write for a reader with none of this conversation. Under about 60 lines; link to durable docs instead of restating them.
- Verify state before writing it (`git status`, branch heads, job status), don't recall it.
- `parent` must be addressable: take this session's name from `ListAgents`, whose first line names this session. Ask Adrian to `/rename` it only if that gives no name.

## Finish

Reply with the note path and the start command: `ch` when this is the newest open note, else `ch <slug>`. Mention that `/pickup` in a plain `claude` session works too, but cannot apply `name`/`model`/`effort` itself.
