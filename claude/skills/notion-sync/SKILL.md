---
name: notion-sync
description: Use only when Adrian explicitly asks to sync, publish, or push a local markdown design doc to Notion ("sync <doc> to notion"). Converts the Obsidian doc to its Notion copy, carries the page's inline comments over, shows what will change, and replaces the page body after he confirms.
argument-hint: "<doc.md>"
---

# Notion sync

Local Obsidian markdown is the source; the Notion page is the published copy for readers. Sync only the doc he names, only when he asks; never on your own initiative, never as a side effect of editing.

How Notion treats comments (tested 2026-12-01): `replace_content` diffs against the page and keeps unchanged blocks, and an inline comment survives exactly when its `<span discussion-urls="…">` wraps text in the new content; without it the comment is deleted, not resolved. Editing any cell of a table row recreates the row and detaches its comments. Page-level comments always survive.

## Target

The doc's frontmatter holds the page: `notion: <url>`. If missing, ask him for the URL and add the frontmatter (it is outside the converted body). Below, `$S=~/.claude/skills/notion-sync`, `$C=~/.cache/notion-sync/<page-id>`.

## Steps

1. Read the doc from disk now; he edits between syncs, so never reuse an earlier read or output.
2. Run the repo's link checker if it has one (`python3 -I analyses/checklinks.py <dir>` in api-analyses). Fix nothing in the doc without asking.
3. Convert: `python3 -I $S/md-to-notion.py <doc> > $C.body.md`. It keeps the first `##` heading up to `## Appendix` (no title, preamble, or appendices), removes **M**/**D**/**I** labels, turns `[text](#Heading)` into plain text, and normalizes tables. It exits non-zero on a leftover label or a `$` outside code (Notion renders `$…$` as math); report and stop.
4. Fetch the page (`notion-fetch`). Stop if it has child pages or databases. Write its `<content>` verbatim to `$C.fetched.md`.
5. Edits made in Notion: compare `$C.fetched.md` with tags stripped (`sed -E 's#</?span[^>]*>##g'`) to `$C.notion.md`, the same from after the last push. If they differ, someone edited the page directly; show the difference and stop, since the replace would overwrite it. With no `$C.notion.md` yet, show him the fetched page's opening and ask.
6. Carry comments: `python3 -I $S/carry-comments.py $C.fetched.md $C.body.md --out $C.push.md`. For each LOST, AMBIGUOUS, or AT RISK line, get the comment text (`notion-get-comments`) and show it with its phrase: LOST comments will be deleted, AMBIGUOUS ones too unless placed by hand, AT RISK ones sit in a changed table row.
7. Show what will change: `diff $C.last.md $C.body.md` (the body pushed last time). On a first sync, summarize the body instead.
8. Wait for his go-ahead, then `notion-update-page` with `replace_content` and `$C.push.md`. The page title stays as is and is not repeated in the body.
9. Verify: `notion-get-comments` shows the expected discussions (page-level plus those carried). Fetch again and save it with tags stripped to `$C.notion.md`; copy `$C.body.md` to `$C.last.md`. Report the page URL.

Paragraphs need a blank line between them: Notion joins lines separated by a single newline into one block.
