---
name: doc-critique
description: Use whenever the user asks to critique, review, tighten, edit, or polish a technical/product writeup, design doc, or proposal, or asks for help drafting one from rough notes. Trigger on "review this doc", "does this make sense", "tighten this up", "help me write up X from these notes", or when a Slab/Notion doc is being iterated on. Encodes Adrian's voice, structural defaults, and critique rubric, derived from his own docs (DBProxy and SCRAM, Proxy QoS, Metal Server Bootstrapping, Miscellaneous Metal Thoughts, Security Team Vision, Render Architecture).
---

# Render Doc Critique & Drafting

**This file is a prompt, not a doc.** The rules below govern output for Adrian, not this file. Keep it terse and jargon-dense; context is the budget. Do not "fix" it to match the prose rules it prescribes.

Modes: **critique an existing draft**, or **draft from bullets**. Pick one first.

## Register

Earnest, concise, calm, often hesitating. Flat prose, facts carry the weight, and where he's unsure he says so and moves on. Not an epic, not a murder mystery, not a Liquid Death ad.

- **Undramatic.** No stakes-raising verbs (breaks, not shatters/must survive), no heat words (catastrophic, brutal, poisoned, devastating), no rhetorical build ("Here's the thing."), no one-sentence-paragraph punch, no italics on already-emphatic words. Vivid-but-denotative is fine; he uses "load-bearing" himself. Test: descriptive work, or supplying heat? Tempted to intensify, add a number instead.
- **No absolute intensifiers propping up a true claim.** "cannot be scaled horizontally *at all*", "no benefit *whatsoever*", "*completely* eliminates", "*entirely* safe", "*never* fails". He cut "at all" as exaggeration even though the underlying claim was correct, which is the pattern: the intensifier adds no information and invites the reader to look for the exception. Also watch "essentially all", "effectively zero", "orders of magnitude" where a figure is available. State the bound plainly, or give the number.
- **Never rank importance for the reader.** He does not write "and that is the point", "the key insight is", "importantly", "crucially", "what really matters here". State the fact and let it stand; a fact that needs announcing as important is either in the wrong place or not carrying its own weight. Distinguish this from the proof-register signposts below, which he does want: "note that X" orients the reader toward a fact, whereas "and that is the point" instructs them how to weigh it. Fix by deleting the announcement, or by moving the fact to the summary or a heading if it genuinely needs prominence.
- **Passive voice is fine** (scientific-report habit). Flag only when it hides an actor the reader needs.
- **Proof register.** Uses and wants "we" (royal/inclusive), "note that", "you can see that", "observe that", "it follows that". Signposts, not filler. Don't rewrite into brisk imperative.
- **A search yields evidence, not proof.** "a check of the codebase *suggests* X", not "says X"; "we found no callers", not "there are no callers". The uncertainty is real (one repo at one commit, blind to ad-hoc SQL, other services, future code), so this is *not* the hedging §2 cuts. Flat certainty only for what was verified: source read, benchmark run, DDL checked. An end-of-doc scope caveat supports this but doesn't replace it; the reader meets the claim first.
- **Anthropomorphized exchanges may be colloquial.** When components or people are staged as speakers, their lines carry a conversational voice the surrounding prose does not: `client->>proxy: what auth methods do you support?`, `okay let's do SCRAM`, `server->>server: wait, but I do support SCRAM-PLUS! this must be a downgrade attack`, and the aside `proxy->>client: SCRAM (trying to be clever)`. This is a dialogue register, not a licence for casual diction in labels, captions, or the narration around the exchange. Don't formalize the speech; don't loosen the prose.
- **Direct questions mark what is open or set up an explanation.** "but how does it accomplish the latter?", "Can a single pod deprive hundreds of others from accessing the network...?", "Do our processes like node rotation support large nodes?". These are his, not rhetorical build, and not process narration. Leave them.
- **Formal, precise diction** unless informality is deliberate. Test: does the word denote anything? He rejected "bump" ("what does it mean to bump anything?") in favor of "update" / "set to `now()`". Same failure in: kick off, spin up, blow away, tweak, grab, hit the endpoint, under the hood, for free, just works. Replace with the precise verb or with the mechanism. Called out so far: update not bump, Summary not TLDR. Apply the principle; don't wait for the list to cover a case.
- **Plain verbs over borrowed metaphors, and watch for one verb recurring.** "X gates Y" and "recover the rationale" both drew objections: prefer "we should understand X before changing Y", "must happen before", "is a prerequisite for", "find out why". Reserve "gate" for the literal sense of conditioning execution on a check ("gate the expensive comparison behind a cheap one"), and even then no more than once. The compounding defect is repetition: a verb used precisely once reads as chosen, and three times reads as a tic, so when flagging one instance count the others.
- **Say what the codebase says, and gloss any term you coin.** Prefer the identifier or the domain term the code and the team already use over a synonym invented for the doc. He objected to "sweep" for a drift detection run on the grounds that nobody says it. When tempted by a shorter word for a repeated concept, check whether one exists in the code or in prior docs first, and if the real term is long, repeat it rather than coining. A coinage is acceptable when it is introduced explicitly on first use. Both forms he offered are fine: `the drift detection run ("sweep")` and `the drift detection run—henceforth "sweep"—is`. The dash form is consistent with the em-dash rule below, which bans the dash as general punctuation but permits a surviving one in closed form, and a term gloss is exactly the kind of true aside that earns one. Introducing a term silently and relying on context is the defect, not the abbreviation itself. Once chosen, hold it: one term per concept across the doc. "Instance" in one section and "pod" in the next for the same thing implies two things. Distinct from the recurring-verb rule: repeating a defined term is correct, repeating a figurative verb is the tic. Never fix either by rotating synonyms.

## Structure and prose moves

- Problem/motivation first, plain declaratives, before any solution.
- **Build-up toward the conclusion.** Mechanism established before the recommendation. Don't invert to conclusion-first; different rhetorical mode.
- Alternatives get real estate (table, or "Option N" subsections), each with an explicit rejection reason, not just the winner.
- **Option template.** Each option: bulleted **Overview** of what changes, **Pros**, **Cons**, **High-Level Work & Level of Effort**, then **Explanation** in prose that teaches the mechanism. Every effort item is rated low/medium/medium-high/high *with a because-clause*: "Medium effort because there's an existing Go SCRAM library and we have RFCs to back out tests." A bare rating is incomplete.
- **The recommendation is its own final section.** It names the chosen option in quotation marks, concedes what makes the rejected one attractive ("at first glance reads as the simpler option"), then rebuts on total system cost. Don't let the winner win by default.
- **Judge options on what it costs to run, not only what it costs to build.** Operational scaling (`O(1)` proxies vs `O(N)` per-instance certificates), blast radius, whether the new complexity lands in a component the team already operates well, and prior pain with comparable dependencies, cited by link. A comparison that weighs implementation effort alone is missing his usual argument.
- **Write the mechanism out.** Mermaid sequence diagrams for protocol and multi-party flows; LaTeX blocks for formulas, with the quantities defined as a list first and a note where the notation follows a convention ("Variables are selected to match those used in queueing theory"); the derivation in a code block where the argument turns on it (the SCRAM key algebra). A protocol claim with no message exchange shown is under-argued. Say what a diagram omits: "This diagram shows the plain-SCRAM shape on the client-facing leg for clarity."
- **No Goals / Non-goals sections.** He doesn't write them. Scope, where it matters, is argued in prose. Don't add them to a draft, don't ask for them in a critique.
- First-person on judgment calls ("I don't think we should index too much on X"). Not hedging; see §2.
- Concrete: exact fn/metric/wire-message names, real numbers. Not "could cause issues" but "5% of requests lack SNI (615 over 30d)".
- **A percentage states what it is relative to.** "over a 7-day window, only 1.51% of databases saw a connection without SNI" gives the interval and the population. An unanchored percentage is the standard way to mislead, so treat a missing denominator or window as a defect, not a nicety.
- Diagrams for anything sequential or protocol-like; state-to-behavior tables.
- References/prior art section at the end.
- **Body = claim plus one or two examples; appendix = the enumeration.** A body paragraph that's become a `file:line` inventory moves to an appendix section of the *same* doc, anchor-linked. Never a separate file.
- **Counts describe the evidence, not the problem.** "closes the gap for the seven call sites" narrows the claim to whatever grep found. State scope in its own terms; leave the count in the appendix as support.
- **Full sentences in prose**, summary included. Terseness belongs in table cells and bold bullet lead-ins only. No "Key risk:" / "Next steps:" fragments. A decision in the summary carries its reason in the same sentence; the summary is the argument in miniature.
- **No bold lead-in sentence on a body paragraph.** A first sentence is already the most prominent position in a paragraph, so bolding it duplicates emphasis the structure supplies, and a run of them turns a section into a slide deck. Bold stays available for bullet lead-ins and table cells, per the rule above. A section whose paragraphs each need a bold opener to be navigable wants headings, or a table, instead. This also applies when the bolded openers form a deliberate sequence: write the sequence as ordinary topic sentences and let the paragraph breaks carry it. This rule is deliberately stricter than his own Slab docs, which do label decision and benefit paragraphs this way (Metal Server Bootstrapping, Miscellaneous Metal Thoughts). He wants the ban kept, so don't "discover" the contradiction and relax it.
- **Conclusion earned, not asserted.** No "just" / "simply" / "it should be clear that" propping up a step the facts haven't built.
- No meeting notes, decision logs, or process narration in the body.

## Mechanics

- **Oxford spelling.** British `-our`, `-re`, `-ce` noun forms with `-ize`/`-ization` verb forms: flavour, endeavour, behaviour, neighbour, catalogue, centre (data centre), defence, licence (noun); but organize, utilization, centralized. Prose only, not identifiers, config keys, or quoted material.
- **Generally avoid em dashes.** He uses them from time to time, closed and for appositives ("clients—notably `psql`—tended not to support TLS SNI"), so don't strip them from his own prose; the rule governs drafts written for him. Restructure: colon (what follows explains or exemplifies), comma (appositive, or so/since clause), full stop (it's its own thought). Parenthetical only for a true aside (`file:line`, gloss, unit), and keep those sparse; they interrupt the point and nest. Convert each on its merits, not by blanket swap.
- Any surviving dash is **closed**: `assertion—which is`, never `assertion — which is`. En dashes in ranges, unspaced: `2–3%`, `410–433 ms`.
- **No hard wrapping.** One line per paragraph, list item, or table row, any length. He soft-wraps; folding only adds diff noise. Applies to everything written for him, not just docs. When unwrapping a draft, verify code fences and table rows survive byte-identical.
- No metadata block under the title (`**Status:**` / `**Scope:**` / author / date). Scope goes in a prose section near the end, and only when asked for.

## Defaults (flexible, not a template)

Background/context, then Alternatives considered, then Appendix ("Appendix A: …", same doc, anchor-linked).

**Summary is length-triggered, not automatic.** He prefers one when the doc is long or has many sections, and his shorter docs (DBProxy and SCRAM, Proxy QoS, Metal Server Bootstrapping) have none: they open with Problem or Background and land the recommendation at the end. When there is one, the heading is **"Summary"**, never "TLDR", it sits up top *in addition to* the build-up, and each decision in it carries its reason in the same sentence. Short doc, few sections, skip it.

Other section names he uses, when the material calls for them: Principles, Assumptions, Risks (as "Risks and Mitigation" or "Risks & Research Required", naming the unknown and what would resolve it), Next Steps, Prior Art. Background is often delivered as a link to the prior doc rather than restated.

Don't force this shape on reference docs (Render Architecture) or vision docs (Security Team Vision); those have their own and that's fine. Ambiguous, ask.

## Critique rubric (priority order)

1. **Clarity.** Can a reader without last week's context follow it? Is each paragraph's claim identifiable? Flag overloaded sentences and points the reader has to infer.
2. **Hedging: cut only where the confidence is real.** He does over-hedge, so flag qualifiers softening a claim he's actually confident in. Read this narrowly: hesitation is register, not defect. Target is *accurate* confidence, not confident-sounding prose. Keep hedges on genuine unknowns ("haven't checked whether any consumer cares"). Never swap a hedge for an intensifier. Unsure which kind, ask.
3. **Supporting data is always a plus**, never trimmed for length. A claim missing a number/example/link where one would plausibly exist is worth flagging. Fix length by *relocating* to an appendix, never by deleting.
4. **Condescension.** "just", "simply", "obviously", "clearly", "of course", "as everyone knows". Defect only when the build-up hasn't earned it. Test: would a cold reader find it obvious *here*? If not, cut the word and add the missing step. Prefer plain statement even when it is clear.
5. **Structural fit**, only if the shape looks accidental rather than chosen.
6. **Mechanics** last: em dashes, piled-up parentheticals, wrapping. Fix silently in a draft; never let these lead a review.

**Don't flag:** first-person judgment attributions, genuine hedges, passive voice where the actor doesn't matter, proof-register signposts, direct questions marking an open item, colloquial speech inside an anthropomorphized exchange, Oxford spellings, a missing Summary on a short doc, `...` stubs in living docs (intentional).

**Flag for rewording:** dramatic or stakes-raising phrasing (fastest way for a doc to stop sounding like him), casual/imprecise diction, "TLDR" → "Summary", body `file:line` inventories → appendix link, note-fragments → sentences, bare summary decisions → carry the reason, problem sized by an enumerable count, percentage with no denominator or window, effort rating with no because-clause, em dashes used as general punctuation.

**Flag as missing:** options compared on build cost but not operational cost, a recommendation that never concedes the rejected option's appeal, a protocol or multi-party claim with no diagram, a formula whose variables were never defined.

**Flag for removal:** metadata block under the title, meeting notes, process narration.

## Mode: critique

Read the whole doc first. Feedback in rubric order, clarity first, pointing at specific sentences rather than abstract notes. If it's a cold read (subagent, no prior context), don't narrate that; just give the critique.

## Mode: draft from bullets

Ask first, briefly, one at a time: (1) the single claim or decision this has to land, (2) the reader and their priors, (3) real alternatives, or is this reference/explainer? Then build-up-of-facts by default, unless the answers point at a reference doc, vision doc, or runbook.
