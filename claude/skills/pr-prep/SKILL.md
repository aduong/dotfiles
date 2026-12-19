---
name: pr-prep
description: Use when getting a branch ready for review or for a PR: "pr prep", "get this into PR shape", "simplicity pass", "comment pass", "naming pass", "test pass", "commit pass", "commit message reduction", "pr pass", "draft the PR". With no argument, runs every pass in order; with pass names, runs only those.
argument-hint: "[simplicity|comments|naming|tests|commits|pr]... [branch]"
---

# PR prep

Scope: the current branch's commits against its base (the stack parent for a stacked branch, else the default branch). Passes, in order:

1. **simplicity**: fresh subagent reviews the diff for minimalism: unused or speculative flags, options, and abstractions; machinery for futures not yet decided; code a simpler design removes. Include manual resource management the language's scoping already handles: explicit `drop`s, early unlocks, manual closes or cleanups; ask whether it's needed at all, and if so restructure so scope does it (lock in the loop header, a block, a helper). Also apply [design-review.md](design-review.md). Don't flag a Go interface declared by its consumer, even if another package declares the same one; that is the convention. In the api repo, flag Go loops that a `lib/fp` helper makes shorter or clearer, including a small generic addition to `lib/fp`. Bring findings back as a table with columns #, Finding (with `file:line`), Recommendation, and Why, one row per finding, ordered by value. Apply the findings you agree with. Bring the rest to Adrian as a table with the reviewer's rows for the findings you disagree with or that need his call, your view in each row's Why cell; he often rejects some and asks to check a class of issue further. Report what you applied in one line per finding.
2. **comments**: fresh subagent audits comments against the CLAUDE.md comment bar. The subagent must not inherit this session's reasons for each comment. A comment about non-local behaviour becomes a design question for the PR or r3 thread, not a kept comment. A function doc that explains more than the function's contract: move the reason to the line it constrains or to the module doc, or drop it. Give the subagent the branch's commit messages: a comment that restates a reason a commit message gives is a drop, especially where sibling lines carry no comment.
3. **naming**: descriptive identifiers per CLAUDE.md; cite the precedent for any terse name kept.
4. **tests**: keep tests that pin behaviour a reviewer cares about; cut ones that restate the implementation, duplicate coverage, or pre-chew arithmetic. For each new test, name the change that would make it fail: if it would still pass with the fix or the property under test removed, it checks nothing, and it is rewritten before it counts as evidence. Each commit builds and its unit tests pass. In a Bazel repo, also run what CI runs, after the language-native checks: `~/.claude/skills/pr-prep/bazel-check.sh <base>` (bazel build and test on the changed packages) with each commit of a stack checked out (at least the tip), and again on every tip after an amend or rebase that changes code, before publishing it anywhere. `go vet`/`go test` skip nogo lints, and cargo in a build container has libraries the Bazel sandbox and CI lack; both have failed CI after passing locally. Bazel builds don't need the tilt lock.
5. **commits**: one logical change per commit, ordered for review; messages per [Commit messages](#commit-messages). Split non-functional refactors (renames, inlines, dead-code removal) into their own commits, separate from behaviour changes: before the functional change if it builds on them, after if it enables them. Rewrite history only on branches not yet approved; on approved branches, add commits.
6. **pr**: draft title and body from the commit messages. Adrian creates the PR himself. Write drafts to `$CLAUDE_JOB_DIR/tmp` (else `/tmp`), or, if they must persist across sessions, untracked at the root of the repo's main checkout; never in a directory above a checkout.
   - **Single commit:** title is the commit's title, body is the commit message's body. Add only what helps review beyond reading the commit: extra context, links to related artifacts (design doc, other PRs, tickets), the objection a reviewer is most likely to raise with its answer, a brief test plan.
   - **Several commits:** title and body summarize them, unless one commit is the main one; then its message drives the summary and the others are mentioned as supporting it.
   - **Size:** size the body to the change: a small change gets the commit body plus one-line template sections, with no objections or extra context.
   - **Template sections:** the repo's `.github/pull_request_template.md`, with the repo conventions in `~/.claude/private/pr-prep.md` when it exists.
     - **Test plan:** "Automated:" with the tests in the repo, then any manual testing (not captured in repo scripts or code) and its environment. List only runs on the final code; rerun manual checks after any change to the code or tests they cover.
     - **Rollout plan:** usually "Standard rollout for <component>"; spell out only special phasing or dependencies between deploys.
     - **Rollback:** usually just "Yes."; anything else is remarkable and needs instructions.

If the branch adds or upgrades third-party dependencies, review them per [dependency-review.md](dependency-review.md) alongside the simplicity pass, and bring the verdicts back with its findings.

Apply passes 2–5 directly, then report a punch list per pass. Never push; name the branches that moved.

Run all passes before any human review of code, Adrian's included (r3, a PR, a teammate). Record each finished pass per branch in the project's status or notes file (`<branch> <commit>: simplicity, comments, naming, tests, commits, pr`), and check that record before handing a branch to a reviewer. A rewrite that changes code invalidates the passes after simplicity; rerun them.

## Commit messages

The message as a whole is a summary that eases the reader into the diff: it puts them in the right frame of mind and gives enough context to start reading. A summary is briefer than what it summarizes; its brevity comes from that, not from a length limit. The bigger, more nuanced or more complex the change, the longer the message may be; the more mundane and inconsequential, the shorter. A mundane change gets one or two sentences: what it does, plus the one fact the diff can't show, e.g. "Log the git commit that the binary was built with on startup. The commit is determined at build time." Motivation and mechanism go in only when a reviewer can't infer them.

- **Title:** the functionality enabled or changed. If the commit is incomplete on its own, what it adds, and the body relates that to the functionality it serves. For a bug, the change in functionality that addresses it.
- **Body:** what is added or changed, detailed enough for someone familiar with this part of the codebase. Don't translate the diff into English: the diff already says what each step does. For a bug fix, open with the symptom, then the cause. Leave out other components' standard behaviour that follows from the change; keep only what answers the reviewer's likely objection.
- **Nuance the diff can't carry:** code comments stay local and don't describe non-local behaviour, so the commentary that ties the pieces together (how this part fits the others, and why it's shaped this way) lives in the message.
- **Other commits:** a message may reference past and future commits, e.g. "nothing calls this until the handover commit".
- **Issue:** prefix the title with the one issue the commit serves, e.g. `[ABC-40] …`. Related issues go at the end, as "Related: ABC-55", unless the body already names them.
- **Leave out:** incidents, test results, and notes on what is out of scope (they belong in the PR description); motivation a sibling commit already gives; anything a code comment says.
- **Rewrite, don't patch:** after reworking a commit (scope change, rename, split), rewrite its message from scratch against the final diff rather than editing the old message.
- **Subagents:** a subagent that writes commits gets a pointer to this section, not a paraphrase.
- **Wording:** state conditions plainly ("if the old process cannot hand over because a client holds locks, then …") rather than in compressed idioms ("costs that client …"). Present design choices as choices, not as the only option. Spell out domain shorthand ("data written into a mapping", not "stores").
