---
name: review-queue
description: Use when Adrian wants to work through PR reviews: "what needs review from me", "let's review some PRs", "review PR N", "any PRs I should know about", or "check out <reviewer>'s comments on PR N". Covers building the queue, a watch list of unrequested PRs relevant to his work, reviewing a teammate's PR, and responding to review comments on his own PRs.
argument-hint: "[PR number | 'comments' PR number]"
---

# Review queue

## Queue

`gh search prs --review-requested=@me --state=open` (all repos, direct and team requests; `gh pr list` sees only the current repo), plus his open PRs in any repo (`gh search prs --author=@me --state=open`) with unaddressed review comments. Table per PR: repo and number, author, title, size, age, requested of him or of a team, other reviewers and their state, and whether it blocks one of his stacks. Recommend an order, then go one PR at a time; move on only when he says so. Whether another reviewer's approval suffices is his call; show it, do not drop the PR.

## Watch list

After the queue, list open PRs he isn't asked to review that touch his work or interests. Summaries only, no review, unless he picks one.

1. **His areas:** the areas, paths, keywords, and people in `~/.claude/private/areas.md` (skip its "Not interested" list), plus his recent work, derived each run: top-level paths from his last 60 days of commits on the default branch (`git log --author=<his email> --since='60 days ago' --name-only`), the files his open branches and PRs change, and the Linear prefixes and component names in his recent PR titles (e.g. an issue prefix like `ABC-`, a component name).
2. **Candidates:** `gh pr list --state open --limit 300 --search "updated:>=<7 days ago> -review-requested:@me -author:@me -is:draft" --json number,title,author,files,updatedAt` (about 5 s for 300).
3. **Match and rank:** first PRs changing a file he changed recently, then a path in his areas, then an author from an area's people, then only a keyword in the title or body. Drop bot dependency bumps unless they touch his areas' dependencies (e.g. the Ceph image).
4. **Table**, at most 10 rows, ranked: PR (number and author), what it does (one line, from the title and body), why it's interesting to him (the concrete overlap: the area from areas.md, the file or path, the decision or design doc it relates to, or the stack it could conflict with).

## Reviewing a teammate's PR

- Read the PR body, the diff, and any design docs project memory points to for that area.
- Fetch existing review comments first (`gh api repos/<owner>/<repo>/pulls/<n>/comments`). Leave out anything a bot (e.g. `chatgpt-codex-connector[bot]`) or another reviewer already raised; a one-line pointer is fine only when it changes which fix to choose.
- Check the design against `~/.claude/skills/pr-prep/design-review.md`.
- If the PR adds or upgrades third-party dependencies, review them per `~/.claude/skills/pr-prep/dependency-review.md`, with a verdict per crate among the findings.
- Findings ranked by severity, each with a concrete failure sequence. Mark pre-existing issues and pre-alpha tradeoffs as such; he often accepts one-time costs at this stage.
- Answer his questions about unfamiliar code before pressing findings.
- Draft comment text for him to post. Never post, approve, or request changes yourself.

## Comments on his own PR

- Fetch the review threads. For each: what the reviewer asks, a recommendation (take, defer, push back) with the reason.
- Wait for his decisions, which usually arrive as a numbered list. Each taken change is its own commit, with the reason in the message where he asks. Draft thread replies for the ones he defers or pushes back on.
- Never push; name the branches that moved.
