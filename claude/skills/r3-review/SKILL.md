---
name: r3-review
description: Use when the user wants to review a doc, plan, branch, or PR together through r3 ("review with r3", "publish to r3", "put it up on r3", "start r3 again"), or when an r3 comment notification arrives. Covers starting the review, the reply loop, and recovery after a restart or compaction.
argument-hint: "[doc path(s) | branch]"
---

# r3 review

`r3` is not on PATH: `R="npx -y @hyperlogue/r3@latest"`. Mechanics (kinds, capture flags, claim, publish, `--target`, reanchor, exit codes) live in `$R guide` and `$R guide <kind>`; read them once per session, do not restate them here.

## Start

- Docs: kind `files`, all requested docs in one artifact unless told otherwise ("put them on a single review").
- Branch or PR: kind `diff` against the branch's base. Before publishing code, check the branch's pr-prep record (see `/pr-prep`) shows every pass on its current commits; if a pass is missing, run it first. Simplicity alone is not enough. After the first publish, run `stage -C <worktree> r3`.
- Share the stable URL. Do not poll or announce waiting; notifications arrive in-session.

## Loop

- Fetch with context. A quote can be one word ("it"); locate it by its prefix/suffix.
- Apply a batch, publish one version for it, then reply once per thread quoting the new text, with `--target` where verified.
- Never resolve threads; he does.
- "Don't update the doc", "just a question", "don't change yet": reply in the thread only.
- Before writing an inference about code or a benchmark into an artifact, check the source (subagent for large sources).
- Design questions raised while reviewing code go into the thread, not into code comments.
- On a heading rename, update inbound links across the doc set and run the repo's link checker if one exists.
- After publishing a diff version: the patch's `diff --git` count must match `git diff --stat`, and the new text must be present. Concurrent rebases and failed `git branch -f` have published wrong or unchanged versions before.
- If the project keeps an integration branch in sync with PR branches (see project memory), land each fix on both.

## Recovery

After a reboot, server restart, or compaction: `$R listen <id>` again and `$R comment fetch <id>` by hand, since notifications may have been missed. If the CLI and server versions differ, ask before restarting the server.

## Reflection

When asked for a reflection, propose skill changes in the thread and apply only approved ones. Doc style rules go in the `doc-critique` skill; review-loop rules go here.
