# Claude workflow optimizations

This is the log of Claude retros: periodic reviews of my Claude Code sessions for changes to skills, memory, instructions, and workflow. The `/claude-retro` skill runs one and appends a dated section; the TODO list below carries across retros.

## TODOs

- [x] Repair the `~/.claude/skills` symlink so that `doc-critique` and `prompt-critique` load.
- [ ] Add the personal dev cluster and r3 to the auto mode trust list.
- [x] Write the `/handoff` and `/pickup` skills and the `ch` script.
- [x] Write the `/handback` skill: the child appends an Outcome to the note, sets `status: returned`, and messages the parent, which moves the note to `~/.claude/handoffs/done/`.
- [x] Write the `/notion-sync` skill from the "sharedfs suspend/resume" session's converter: Obsidian doc to Notion page, with a diff, a check for edits made in Notion, and inline comments carried across each replace (`carry-comments.py`, tested 2026-12-01).
- [x] Run touched Bazel packages in `/pr-prep`'s tests pass (`bazel-packages.sh`), after two CI failures that local Go and cargo checks missed.
- [x] Add pstack's attack-the-premise, separate-before-serializing, encode-lessons-in-structure, and explain-the-number principles, and a candor rule, to CLAUDE.md.
- [x] Link 53 pstack skills from the mirror pinned at `0bd986b` (`~/workspace/github/pstack`, list in `claude/pstack-skills.txt`). Provenance: Lauren Tan's `cursor/plugins/pstack`, mirrored by Michael Ramos; the mirror's edits were reviewed.
- [ ] Score the pstack trial at the next retro: keep, drop, or expand by use and verdicts. Try `/poteto-mode` on one contained task first.
- [x] Collect feedback without relying on memory: a "pstack check:" prompt after pstack skills (Trials section of CLAUDE.md), whose replies `mine.py` lists as trial verdicts, and an opening "what stood out?" question in `/claude-retro`. An `fb:` tag was rejected, since it depends on remembering to use it.
- [ ] Write a reviewed-diff update path for pstack (`git diff 0bd986b origin/main -- skills`), as a script or a `/claude-retro` step.
- [x] Keep transcripts: `cleanupPeriodDays` set to 3650.
- [x] Build searchable session history: text view with a full tool-results tier (`claude/bin/claude-history-sync`), 19-case evaluation (`claude/history-eval/`), the `history` skill, and its CLAUDE.md line. See [Searchable session history](#Searchable%20session%20history).
- [ ] Update the api memory `sfs-key-redelivery-owned-by-relay-design`, which the 2026-11-11/12 tmpfs and LoadCredential design superseded.
- [ ] Check at the next retro whether Claude searches history unprompted in real sessions; the evaluation stated the rule to each subagent.
- [x] Write the `/claude-retro` skill, its `mine.py`, and the SessionStart reminder.
- [x] Write the `/r3-review` skill and retire the `r3-review-loop` memory into it.
- [x] Write the `/pr-prep` skill.
- [x] Write the `/review-queue` skill and retire the `pr-review-skip-codex-findings` memory into it.
- [ ] Replace the `main-checkout-commit-lock` procedure with an `sfs-restack` script.
- [x] Promote cross-repo preferences from the api project memory to user-level instructions.
- [x] Drop the duplicate comment rule from the `code-comment-bar` memory.
- [x] Remove `prefer-read-tool-over-shell`, since tool choice is left to the harness.
- [x] Prune the finished `sfs-daemon-restart-prevent-exit-2` and `clusterref-shared-constructor-todo` memories.
- [ ] Decide on `k8s-test-infra-initiative` and `mds-load-test-lab`.
- [x] Add a short "about me" note.
- [x] Remove the `doc-writing-conventions` memory in favour of the `doc-critique` skill.
- [ ] Find a better way to review code diffs than r3; the interdiff and persistent viewed marks are the deciding requirements, and Gerrit is the leading candidate. See [Code review](#Code%20review).
- [ ] Add a glossary and index to `analyses/sharedfs`.
- [ ] Add a credential preflight script.

## Retro 2026-11-23

These recommendations come from a review of 70 Claude Code sessions between 2026-10-27 and 2026-11-23, most of them SharedFS work in `renderinc/api`. Over that period the sessions made 13,250 Bash calls, spawned 147 subagents, exchanged 832 cross-session messages, and were interrupted 39 times.

### Configuration fixes

#### Skills symlink

`~/.claude/skills` pointed at `~/workspace/ai/skills`, which no longer exists, so neither dotfiles skill was loading and `setup.sh` could not link into it. The `doc-writing-conventions` memory refers to `doc-critique`, so docs were being written without the rubric it points to. This is fixed.

#### Auto mode trust list

The auto mode classifier denied 15 actions. Several were routine work on resources that are mine:

- `cat launch.sh && sed -n …` was denied as "Modify Shared Resources".
- `npx @hyperlogue/r3 --help` was denied as "Code from External", which blocked a tool I asked for in 22 messages.
- A cordon, a `ceph tell mds client evict`, and a `kubectl get` against `aws-us-west-2-1-dev-adrian` were denied as node lifecycle, workload interference, and secret-store writes.

The fix is to add the personal dev contexts (`aws-us-west-2-1-dev-adrian`, `gke_render-devs_us-west1-b_adrian`, the dev Ceph cluster at `ENV=dev CLUSTER_ID=aws-us-west-2-1`) and `npx @hyperlogue/r3` to `autoMode.environment` as trusted. Note also that the current `autoMode.environment` is written for `renderinc/api` but lives in user settings, so it applies to sessions in other repos as well.

### Skills

Each proposed skill replaces instructions I retype or a memory that has grown into a procedure.

| Skill | What it replaces |
|---|---|
| `/handoff` | Forking long sessions to start a new workstream. See [Handoffs instead of forks](#Handoffs%20instead%20of%20forks). |
| `/r3-review <doc or branch>` | Retyping "Run it with `npx @hyperlogue/r3@latest`. `r3 guide` will show how to use it." (six times), and the `r3-review-loop` memory, which loads only in the api project. |
| `/pr-prep` | Requesting passes one at a time: "simplicity pass", "comment, naming, test pass", "commit message reduction", "pr pass", "commit should have [SFS-10]". Commit message length came up in 17 messages. The skill runs the passes in order and brings simplicity findings back for discussion rather than applying them. |
| `/review-queue` | "Look into what currently needs review from me and prioritize", "exclude anything that the codex reviewer finds", and "check out Chuck's comments on PR N". |
| `sfs-restack` (script with a short skill) | The `main-checkout-commit-lock` memory, which has become a multi-step procedure with two recorded incidents: relay/7 reset to a mid-rebase commit, and r3 v13 publishing the wrong 38 files after a concurrent rebase. A `set -e` script fails where prose lets a session carry on. |

### Instructions and memory

The api project memory holds preferences that apply in every repo, so they do not load elsewhere: separate commits with brief messages, attribution when I have rewritten the text, never pushing and not printing push commands, the doc-writing conventions, and "do we need X?" wanting reasoning rather than an experiment. These belong in the user-level `CLAUDE.md` or a user-level memory.

The `code-comment-bar` memory repeats the "Code comments" section of `CLAUDE.md`. It should keep only what is specific to the api repo's `review-comments` skill.

The `prefer-read-tool-over-shell` memory is not followed (13,250 Bash calls against 388 Reads) and conflicts with auto mode's instruction to prefer Bash. My actual objection was to scripted edits, so the memory should say only that edits go through Edit rather than Python or `sed -i`. Doing so should also remove the 22 "File has not been read yet" errors that came from reading with Bash and then editing.

The api memory index has 33 entries. Candidates for removal are `sfs-daemon-restart-prevent-exit-2` (marked done), `clusterref-shared-constructor-todo`, `drive-layout-package-todo`, and possibly `mds-load-test-lab` and `k8s-test-infra-initiative`.

A short "about me" note would let explanations start at the right level: new to Rust and systemd, experienced in Go and infrastructure, uses Ghostty and Obsidian. Twelve messages began with "remind me", and whole sessions went to learning Rust modules and POSIX lock semantics.

### Workflow

#### Glossary and index for SharedFS

"What is MGR?" and "what are rebuilds?" were each asked in more than one session, and the "you're overseeing the design for sharedfs … read them and let's talk" prompt seeded at least four sessions. A glossary and an index in `analyses/sharedfs` would answer the first and replace most of the second.

#### Credential preflight

I logged into AWS, Vault, or SSO partway through a task at least five times. A script that checks `aws sts get-caller-identity` and `vault token lookup` before long operations would let a session ask for every login at once.

#### Handoffs instead of forks

Most sessions in the review were forks that replayed a long history: the same opening prompts appear in up to eight session files. A fork carries every token of its parent, including the dead ends, and I noted the cost once ("this is starting to get expensive"). A handoff carries only what the new session needs.

The design has four parts.

1. `/handoff [--model M] [--effort E] [thread]` is a user-level skill. The thread argument is a phrase describing the thread being chased, not a name, and it can be omitted, in which case the skill infers the thread from the recent conversation. The model and effort apply to the child and are recorded in the note. It writes `~/.claude/handoffs/<date>-<slug>.md`, with the slug derived from the thread, containing the goal, the decisions made so far and why, the current state (branches, worktrees, running jobs, PRs), open questions, the next step, and links to the docs and memories to read. It links to durable docs rather than copying them. It records the parent session's name so that the child can ask it questions; if the parent has no name yet, the skill asks for one, since long-lived parents are the sessions that are already settled.
2. The child starts in a new tab in one of two ways. `ch [slug]` (`claude/bin/ch`, linked into `~/.local/bin`) claims the newest open note, or the newest matching the slug, changes to its directory, and runs `claude` with the note's model and effort. Alternatively, `/pickup` in a plain `claude` session claims the note in place; it cannot change the running session's model or effort, so it tells me which `/model` and `/effort` to run, and it warns when the note's directory differs from the session's, since that repo's CLAUDE.md and project memory would not be loaded. Ghostty cannot open a tab running a command from outside: windows export a `new-tab` action over D-Bus, but it takes no command, and a session cannot tell which window it is in. A `bashrc` hook that runs a pending launch in the next new tab was rejected as too magical.
3. The child is named once the thread has shape, with `/rename <name>` inside the child. The name makes it addressable by SendMessage, which is how the named sessions ("sharedfs host review", "sharedfs mvp execute") already talk to each other. Before that, communication runs one way: the child can reach the parent, but the parent cannot reach the child. The handoff file keeps its slug; the file is a starting point, not the session's identity.
4. The parent stays alive as the reference. When the child is missing context, it asks the parent by name instead of guessing. When the thread is done, `/handback` in the child appends an Outcome section (decided, changed, open) to the note, sets `status: returned`, and sends the parent one short message pointing to it; the parent moves the note to `~/.claude/handoffs/done/` once absorbed, so the handoffs directory lists only live threads.

We lose the tacit context a fork carries: nuances that were discussed but never written down. Two habits offset this. Decisions get written into the design docs or memory when they are made rather than at handoff time, and the child asks the parent when unsure. Forking is still the better tool for a short side question that needs the full conversation and will end within the hour.

#### Code review

r3 works well for whole artifacts but less well for diffs. A diff artifact is a patch captured at publish time, and the SFS stacks are rebased often, so the published copy drifts from the branch: "make sure relay/4 in r3 is up-to-date", "i no longer see transport.rs", and v13 publishing the wrong 38 files after a concurrent rebase. Dropped connections ("r3 conn might've broken") added to it. Tools that read the diff from git at review time avoid the publish step entirely.

The "sharedfs suspend/resume" session added two requirements on 2026-11-30 that matter more for stacked commits than live diffs do:

1. An interdiff: what changed in a commit between two versions of it, after a rebase or amend.
2. Per-file or per-hunk "viewed" marks that persist across versions, so a re-review covers only what changed.

The other requirements are line-anchored threads that the agent reads and replies to through a CLI or API, with resolution left to me, and a local or self-hosted, cheap, private setup. Emacs integration, stacked commits, and a plain local Git repo without a forge are nice to have. Measured against requirements 1 and 2, none of the options in the first table below qualifies, since each reviews a single diff with no memory of earlier versions. The second table holds the candidates from that session's research, which came from documentation and READMEs only; nothing was installed.

| Option | Interdiff | Viewed marks | Threads | Drawbacks |
|---|---|---|---|---|
| [Gerrit](https://gerrit-review.googlesource.com/Documentation/concept-patch-sets.html) 3.14 in local Docker (H2 database, dev login) | Patch sets diff against each other. | Per-file "reviewed" flags, carried to a new patch set only when the file is identical. | The [REST API](https://gerrit-review.googlesource.com/Documentation/rest-api-changes.html) covers comments, replies, and the unresolved flag. Any user can resolve, so leaving resolution to me is a convention. | Per-file marks only; interdiffs after a rebase include "due to rebase" noise; thin Emacs support (gerrit.el has no inline review); a JVM server. Setup is one remote plus the commit-msg Change-Id hook, which survives `rebase --update-refs`; `git push gerrit HEAD:refs/for/master` publishes, and a stack becomes a relation chain. |
| r3 plus `git range-diff` and [tuicr](https://github.com/agavra/tuicr) | Through `git range-diff` or `jj interdiff`. | Hunk-level in tuicr, but they do not follow commits across rewrites. | r3 as today. | Review state split across two tools. |
| Extend r3 | A range-diff view keyed by Change-Id or subject. | Per-file state keyed by (Change-Id or subject, file blob). | r3 as today. | Only an option if r3's code is ours to change, in which case it may cost less than migrating. |

The research ruled out Phorge (weak inline-comment API; the author owns resolution), Critic (inactive, no API), git-appraise (no reply or resolve), Reviewable (hosted), code-review.el (forge-only, last pushed in 2024), revdiff (one-way annotations), diffx (the agent resolves threads), and jj on its own (interdiff only). Gerrit was its top pick.

The single-diff options considered earlier, none of them tried:

| Option | How comments reach Claude | Notes |
|---|---|---|
| Magit review into an org file | `SPC o r c` on a line in any Magit diff appends a `TODO` heading (file, line, quoted line, revision) to a review file under the worktree's git dir. Claude locates each comment by its quote, fixes or answers, replies as a child heading, and sets `WAITING`; I mark `DONE`. | About 40 lines of elisp plus a Magit mode for `/r3-review`. Always current, survives rebases, threads as org headings, no server. Loses r3's rendered view, so r3 stays for prose. |
| `REVIEW:` markers in code | I leave `REVIEW:` comments in the source while reading the diff in Magit; Claude greps, fixes, and removes them. | No tooling. No threads; answers come back in chat. Needs a pre-commit check so that markers are not committed. |
| [linemark](https://github.com/gdaybrice/linemark) | A Claude Code slash command opens a browser diff UI; comments return to the session as structured output. | Closest drop-in. One blocking call per round, no threaded replies. |
| [difit](https://github.com/yoshiko-pg/difit) | Local GitHub-style diff viewer (branch, commit, uncommitted, `--pr`); comments copy out as prompts with `file:line`. | Good UI, actively developed. Copy and paste back; the automated round trip exists only for the pi agent. Comments live in browser storage. |
| [revdiff](https://github.com/umputun/revdiff) | Terminal diff UI whose Claude Code plugin feeds annotations back. | Plugin lists tmux, kitty, and WezTerm, not Ghostty, so it may need tmux. |
| [claude-code-ide.el](https://github.com/manzaltu/claude-code-ide.el) | Claude runs inside Emacs and sees the editor selection. | Moves sessions out of Ghostty. |

A draft GitHub PR has the best diff UI but is visible to the team, which defeats reviewing before review.

## Searchable session history

Planned 2026-12-07. This came out of [The Bitter Lesson for Agent Memory](https://hatchery.build/blog/the-bitter-lesson-for-agent-memory) (Hatchery, 2026-12-02), which argues that letting a strong model search an immutable raw log at question time beats compressing history into memories up front. The post is a vendor's and its benchmarks test recall of conversation facts, not adherence to preferences, so CLAUDE.md and preference memories stay as they are; the plan applies only to facts and history.

Claude Code deleted transcripts after 30 days by default, and the sessions from 2026-10-27 to 2026-11-05 that the first retro mined were already gone. `cleanupPeriodDays` is now 3650. `~/.claude` is backed up; `.cache` is not.

We search by agentic grep, not a search system. Raw `rg` over the 511 MB of transcripts takes 0.1 to 0.25 s, but each JSONL match carries its whole record: "podspec" returned 46 lines and 692 KB, and "chuck" returned 23 MB. The conversation is about 6% of the bytes (user text 4.5 MB, assistant text 7.1 MB). Grep therefore runs over a derived text view rather than the raw records. SQLite FTS5 is deferred: ranking adds little at this size, it cannot bridge different wording, its tokenizer splits identifiers such as `adr/sfs/relay/3-host-daemon-locks`, and top-k results invite stopping early. It returns only if the evaluation shows relevant hits buried under too many matches.

The components:

1. A text view at `~/.cache/claude-history/<project>/<date>-<session>.txt`: one line per message with role, time, and text, tool calls summarized to one line, tool results truncated, and each line pointing to its session and its line in the raw JSONL. It is updated incrementally before each search and shares its parser with `mine.py`.
2. A model-invocable `/history` skill, with one line in CLAUDE.md: "Before asking me about past decisions or context, search history." It triggers when I reference past work without context, when Claude is about to ask something history may answer, when Claude is about to revisit a decision, and when a handoff child lacks context after its parent ended. It reports the terms it tried and the hit counts, and says "not found with these terms" rather than "never discussed". It mentions an unprompted search in one line and asks "found what you needed?" only when invoked by name.
3. A known-answer evaluation in the dotfiles: 15 to 20 seed questions from past "can you find it" requests, memories with an `originSessionId`, and this log, each with its expected sessions, required facts, and type (exact identifier, different wording for about half, time-based, synthesis across sessions, never discussed, and implied need that tests whether Claude searches at all). A fresh subagent answers each with only the skill's instructions, and the evaluation compares raw grep with the text view. Misses from real use become new cases.
4. Source-session pointers in `/handoff` and `/handback` notes.

Sessions that author the evaluation contain its answers and are excluded from the searched corpus. The first is this one, `9258cb0e-d128-4ff4-894a-41fd4e613ff3`.

### Evaluation, 2026-12-07 to 12-08

The 19 cases in `claude/history-eval/cases.yaml` ran once per method, each in a fresh subagent that had only the method's instructions (`text.md` or `raw.md`, plus `common.md`). Both methods answered 18 of 19, including all eight reworded cases, and in both implied tasks the subagent searched history and raised the earlier decision before acting. The text copy missed SeaweedFS, which appears only inside a Bash tool result that the copy truncated to 240 characters. The raw run on crate_universe pushed a broad search into the background and never reported. On the hardest questions the raw runs took 147 to 238 s and up to 21 tool calls; the text runs took 20 to 42 s and up to 11.

Raw transcripts carry UTC timestamps, so a raw "Nov 13" included the local evening of Nov 12; the text copy uses local time. One raw run picked up this evaluation's own subagent output when a search missed the exclusion, and raw transcripts also embed memory text, so they are a second channel for leaking answers.

The searches corrected four cases in the answer key: two came from memories that later sessions had superseded (key resend after a vmmanager restart, systemd testing in a container), one counted a fork's replayed history as new work (Nov 13), and one was the truncated tool result (SeaweedFS). The corrections are in `cases.yaml`, marked with their date.

As a result, the text copy now writes a second file per session, `<date>-<session>.results.txt`, with every tool result in full (47 MB beside the 20 MB of conversation), and `/history` searches the conversation, then the results, then the raw JSONL with `timeout 60` on each command. FTS5 stays deferred: no miss in either run was one that ranking would have fixed.
