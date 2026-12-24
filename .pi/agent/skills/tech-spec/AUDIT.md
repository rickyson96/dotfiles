# Spec audit

Two passes over a draft at `.scratch/specs/<feature-slug>/tech-spec.md`, run after the spec exists. [`PROSE.md`](PROSE.md) holds the rules both passes check against; keep it in context for the fix rounds.

**The fact pass is yours and runs first. Everything else is one sub-agent dispatch, and it runs over a draft the fact pass has already cleared.** You fix what it reports: repair needs the interview, which the reviewer does not have.

## Fact pass (you)

Confirm by opening things, not by recalling them:

1. Every component, system, team, and error condition that exists today is named as people actually call it, confirmed by opening something. Components the design introduces are marked new where first named, and any approved code reference exists.
2. Every number traces to a command you ran, a file you read, or a digest line. Anything else becomes `Unknown: <what to measure>`.
3. Every course of action the spec states traces to a digest decision, and none rests on a line still marked `assumed, user to confirm`: those sit under **Open questions**. The rationale and the rejected alternative stay in the digest; check they are recorded there, not here.
4. Everything the interview left open sits under **Open questions**.
5. No two places disagree. Take each rule in **How it works** and check it against every section, table and diagram that mentions the same thing.

## Review pass (sub-agent)

Send a sub-agent [`REVIEW.md`](REVIEW.md), [`PROSE.md`](PROSE.md), and the draft, with no memory of the interview. It runs `sweep.sh` and reads the draft against the items in `REVIEW.md`, then returns the sweep output plus two lists. Do not read `REVIEW.md` yourself; the author is blind to exactly the prose it defaults to.

It has no skill loader, so resolve the paths before you dispatch and put the exact command in its brief: `$SKILL_DIR` expanded, and the real path to the draft.

It returns:

- **Sweep output**, verbatim. Exit 0 is clean; 1 is hits; 2 means it checked nothing, and `SKIPPED` means a missing toolchain rather than a clean draft, so check those diagrams another way.
- **Findings**, violations of the `REVIEW.md` items. They block.
- **Suggestions**, anything else: a passage it would write shorter, a heading in the wrong section, an ordering that buries the point, a nit. No rule has to back one, and they never block.

### Clearing the sweep

Every sweep hit is rewritten, deleted, or exempted in writing, under **Audit** in the digest. The exemption is yours to make, never the reviewer's:

- Ordinary hit: `line N: <hit> - <the real thing it names, or why it is design level>`.
- File or function name: `line N: <path or symbol> - approved by the user, <what words could not carry>`, so one you never asked about has no way through.
- Flag, API field, config key, column, topic, or metric name: exempt with its owner named. The sweep lets most of these through already.
- **How it works** without a diagram: exempt when nothing in it has parts, branches or an order.
- Never exempt: a broken mermaid block, a missing section, "it reads fine".

The sweep clears when it exits 0, or when every remaining hit has a written exemption. It skips 4-space indented code blocks, so check those by eye.

### Fixing

A sentence that fails with a concrete fact behind it gets rewritten around that fact; one with nothing behind it gets deleted. Take the suggestions you agree with, and decline any that drops something a reader needs to build or approve the change. After a fix, check that nothing else on the page now contradicts it.

Every round of fixes goes back to a fresh dispatch: the sub-agent re-runs the sweep and re-reads, in that order. The audit ends on a round that returns no finding, or at three rounds, with every unfixed finding and every disputed objection recorded under **Audit** in the digest, where page readers do not meet them. A finding that exposes a decision nobody made is a gap: it returns to phase 1. Suggestions never extend it. The digest stays at `drafting` either way: show the user the spec, the final sweep output, your exemptions, and the suggestions you declined, and let them call it done.
