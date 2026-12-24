---
name: tech-spec
description: Interview the user to a shared understanding, then write the tech spec.
disable-model-invocation: true
---

# Tech spec

**Interview** until the user is satisfied, then **write** a page that product and engineers understand the first time they read it. Writing before the user says so is the failure that ruins this skill: a spec built on your guesses reads fine and is wrong.

Everything lives in `.scratch/specs/<feature-slug>/`: the running `tech-spec--<status>--digest.md`, the finished `tech-spec.md`, and later the plan that implements it. A repo that designates its own tracker still keeps these three here; only the tickets move.

## Phase 0: pick up what exists

Two inputs can arrive before the first question: text on the invocation line, and a directory in `.scratch/specs/`. List it before asking anything. A `<status>--digest.md` with no skill prefix is a legacy tech-spec digest: rename it to `tech-spec--<status>--digest.md`, with `specd` becoming `done`, before reading it. Then read every digest in the folder, yours and other skills', as the [`digest`](../digest/SKILL.md) skill says.

Older folders hold the spec as `spec.md`. With a tech-spec digest and no `tech-spec.md` beside it, that file is the spec: keep its name, and read `tech-spec.md` below as that file. When another skill's digest is there too, `spec.md` may be that skill's output, so ask whose it is.

Neither input counts as settled. A digest line, a pasted brief, a reviewer's verdict: each is a claim, whoever wrote it. Split them into claims and have the user confirm or strike each one. A confirmed line from another skill's digest stays in that file; any other confirmed claim goes to **Decisions**, or to **Context** when it is background rather than a call. A line struck from another skill's digest is corrected in that file, as the digest skill says; any other struck or unanswered claim goes on the frontier. A brief that covers problem, approach and rollout empties your frontier by sounding complete, and the questions you skip are the ones nobody answered.

Your own digest's status tells you where to go:

| Your digest | Go to |
| --- | --- |
| none | Create the directory, write `tech-spec--interviewing--digest.md`, start phase 1 |
| `tech-spec--interviewing--` | Phase 1. With a `tech-spec.md` beside it, read the **State** line: `writing blocked on <gaps>` is a phase 2 return, so interview those gaps and go back to writing; anything else is a phase 3 delta, so reopen only the subtree it names. Either way, if that subtree's frontier is already empty, post the digest, ask for the second key, then challenge |
| `tech-spec--settled--` | Phase 2 |
| `tech-spec--drafting--` | Read **Awaiting** first: rows mean the spec is out and the verdict is what it waits on. Then the **State** line for why it is parked, asking only if it is missing. A dead audit restarts at the audit, a rewrite at the rewrite, a landed verdict carries into phase 3 |
| `tech-spec--done--`, `tech-spec--stale--` | Phase 3 |

## Phase 1: interview

Map the spec as a **design tree**: every decision branches into the decisions hanging off it. Work it in **rounds**. The **frontier** is every decision whose prerequisites are settled, so you can ask it _now_ without guessing at answers you have not heard. Ask the whole frontier in one round, then wait.

```
❓ **Q1** - **<question title>**: <question body, may offer choices>

➡️ <your recommended answer>

---

❓ **Q2** - **<question title>**: <question body>

➡️ <your recommended answer>
```

Word each question so "yes" accepts your recommendation, and name the strongest case against that recommendation in the same breath. A question engineered for agreement collects agreement, which is not information.

Every round after the first opens with what last round produced, then any probes it earned, in one message with the new questions:

```
📝 **Recorded**: <the digest lines last round's answers produced, verbatim>

🔎 **P1** - <a probe, only when an answer earned one>

---

❓ **Q1** - **<question title>**: <question body>

➡️ <your recommended answer>
```

**Recorded** is the cheapest correction you will ever get: the user strikes a line in round three, before six decisions stand on it. Post the lines as they are written, not as you remember meaning them.

### Probe the answers that matter

A question fills a gap. A **probe** pushes on an answer you already have, before it is recorded, to check that it holds up. Probe an answer when any of these is true:

- **It is costly to undo**: which service owns something, an API, a migration, scope.
- **The user sounds unsure.**
- **It clashes** with an earlier answer or a recorded decision.

Record every other answer as it stands and move on. Pick the probe that fits:

- **Name the alternative they did not mention**, the simpler one and the do-nothing one first. "Why not just let the job fail and retry tomorrow?"
- **Invert it**: what would have to be true for the opposite choice to win?
- **Price it**: who does the work, what gets slower, what does this stop us doing later.
- **Ask what breaks if we skip it entirely.**
- **Name the collision**: quote the earlier line and ask which one holds.
- **Ask for the evidence** behind a stated fact, then go and check it yourself.
- **Strip the justification** when the answer is the one a thoughtful person is supposed to give: scalable, clean, standard, best practice. Ask what they would want if they never had to defend the choice to anyone.

**One probe, not an argument.** Stop when the answer bottoms out in something you can write down: a constraint, a measurement, a priority, or an explicit "this is my call". The user ends any probe by saying so. When more than two answers in a round earn one, probe the two that cost the most to undo and record the others.

**Probes ride the next round**, above the new frontier questions. An answer waiting on a probe is not settled, so it holds its branch: its children stay off the frontier, and it sits under **Open frontier** as `probing: <the answer>` until it bottoms out.

**A probed decision is settled once a named alternative was rejected.** You raise the alternative when the user does not, and the digest records which one and why it lost.

Finding **facts** is your job, never the user's: read the files, run the commands, send a sub-agent for slow digs. Only questions downstream of a running search wait; ask the rest now. The **decisions** are the user's: put each one to them and wait.

Each round reshapes the tree. Settled decisions push the frontier outward, so recompute it and ask again. A question that depends on another still open this round belongs to a later round.

### Visit every branch

Before the frontier can empty:

- The problem and who has it, in terms a person outside the room would recognise. "We need X" usually arrives as the shape of a solution; find the main problem under it.
- Success, and how it is measured.
- Scope, and what is explicitly out of it.
- The shape of the solution.
- Data and interface contracts.
- Failure modes, and how each is undone.
- Feature flags, rollout order, migration of what exists, and who checks it worked.

Four checks run whenever the feature has the thing they check:

- **A new rule**: who should own it? The service whose policy it is, which may not be the one where similar code already lives.
- **Roles or statuses**: walk each role through each status, including the waiting ones, and say what that person sees. An empty cell is a question.
- **"Reuse the existing X"**: open X and run every case through it, then bring back the cases where it does the wrong thing.
- **Scope someone else can veto**: who, and have they seen it? Settle that before asking anything that hangs off the scope.

**Context is a branch like any other, and the user will not volunteer it.** Anything you cannot define from the conversation is a gap you ask about: a term, a constraint stated as obvious, a system named without saying what it does, a "we always" with history behind it, a team named by role. Ask what each thing is really called, because the page uses that name.

"I don't know" is a real answer and closes its branch. Record it under **Unknowns** with what would settle it, then drop it from the frontier. Pressing for a decision the user cannot make buys an invented answer, which does more damage than a stated gap.

### When rounds stop closing branches

Once the problem, success and scope branches are settled, count consecutive rounds that close no branch. Before that the frontier is meant to grow. At three, put these readings to the user, because from inside the interview you cannot tell which it is:

- **This is more than one spec.** The branches belong to two trees. Name the slug each half would take, and interview them one at a time. The commonest cut is a repo boundary: branches about another codebase leave as a ticket there naming this slug and the decision, for that repo's own interview to confirm or strike in its phase 0. They do not become a spec written from here, because the facts that spec needs live in files nobody in this interview read.
- **Everything open hangs off one thing nobody settled.** Name it and make it the only question in the next round.
- **They cannot settle these.** Sweep them to **Unknowns** together, with what would settle each.
- **None of those: keep going.** The branches are real and the work is landing.

The choice is the user's alone. Only a round that closes a branch resets the count; every stalled round past the third asks again in a single line, `fifth round without closing a branch, still one spec?`, until the user says to stop asking, which you record as a decision. Put the stall on the **State** line, `interviewing since <date>: five rounds without closing a branch, user chose to keep going`, so a resumed session does not rediscover it.

### The two-key gate

The interview ends when both keys turn:

1. Your frontier is empty. Walk the branches and the four checks above and name each one before you claim it, and check that every decision that earned a probe names the alternative it beat.
2. The user says they are satisfied, answering a question you asked.

When the frontier empties, post your digest whole and ask whether anything is wrong or still open. Point at each line still marked `assumed, user to confirm`: a yes to the digest confirms only the assumptions you pointed at. Whatever they raise is a new branch: grow the tree, run a round, post again.

The second key is an explicit yes to that question. These are not that key:

- **Silence.** Nobody agreed to anything.
- **"Whatever you think."** They do not hold the decision either. Return with the two concrete options and ask them to pick one.
- **"Sounds good", "sure, go ahead".** Polite exit, not endorsement. Ask what they would change, and treat a second frictionless yes as a reason to re-read the digest for a decision you made on their behalf.
- **"Yes" to a digest you summarised rather than posted.** Post the lines.

### Challenge

Both keys turning means agreement, not correctness. Send a sub-agent every digest in the folder and nothing else, no transcript, to attack the design and report objections:

- A decision that does not follow from the context, facts and constraints above it.
- A costly-to-undo decision with an alternative nobody raised, the simpler one and the do-nothing one first.
- A decision resting on a struck fact, an unconfirmed assumption, or an **Unknown** nobody settled.
- Two decisions that contradict, or one that quietly reverses an earlier one.
- A failure mode, migration, caller, role or status the tree never visited.

Take each objection to the user rather than answering it yourself. An objection you can kill with a fact or a recorded decision is dead, and say so with the evidence. Everything else is a new branch: grow the tree, run a round, turn both keys again. The user decides which objections matter, including dismissing one outright.

Move to `settled` when a challenge returns nothing the user pursues, or after the second challenge either way: a fresh adversary can always find another angle.

### Persisting the digest

Follow the [`digest`](../digest/SKILL.md) skill for the file name, the required sections, the shared statuses, writing after every round, and reading or correcting other skills' digests.

On top of it, tech-spec requires:

- **Facts**, and they expire. On resume, re-run the cheap lookups. A struck fact returns every decision resting on it to the frontier. Under `stale`, the whole section expired. The digest keeps the path; the spec names the component.
- **`probing:` lines** in **Open frontier**: on resume, the line is the only thing that remembers the probe was owed.
- **Awaiting** whenever someone owes a verdict on the spec. Add the row when the spec goes out. A verdict that lands strikes its row and opens a phase 3 delta. When the rows and the State line disagree, the rows are right.
- **State** with a real reason under `drafting`: the status cannot tell a crashed audit from a deliberate pause.
- **Audit** once the audit has run: sweep exemptions, unfixed findings and disputed objections. They stay here, off the page.
- **The page's URL** in **Context** once the spec is published.

tech-spec's statuses add these conditions to the shared ones:

| File | Means |
| --- | --- |
| `tech-spec--interviewing--digest.md` | Rounds running, both keys not yet turned, including a draft blocked on gaps |
| `tech-spec--settled--digest.md` | Keys turned **and the challenge survived**, nothing written. Forced here with no challenge run, run the challenge before writing |
| `tech-spec--drafting--digest.md` | A `tech-spec.md` exists that nobody has cleared |
| `tech-spec--done--digest.md` | The audit ran out, nobody is still owed a verdict, and the user called it done |
| `tech-spec--stale--digest.md` | The world moved on; every line needs confirming again |

**Promotion to `done` takes three things: the audit has run, Awaiting is empty, and the user says so.** A clean audit alone promotes nothing: it clears the prose and the facts, not the content.

The user in the room is not the reviewer, so their "looks good" moves nothing while a row stands. When they call it done anyway, name who is still out and ask whether to promote without them. An override strikes the row and names them in the **State** line, because `done ... promoted without Yves` and a clean `done` resume differently.

## Phase 2: write

Read [`PROSE.md`](PROSE.md) before writing a word, and keep it in context for the phase. Leave [`AUDIT.md`](AUDIT.md) unread until a draft exists.

Write to `.scratch/specs/<feature-slug>/tech-spec.md`. This file is the page: what you write here is published as it stands, so it carries no notes to yourself and no header about being a copy.

The spec states what we will do. The reasoning behind it stays in the digest: no decision log, no alternatives considered, no account of what the interview rejected.

**Write from the digests, not from memory.** Open every digest in the folder and treat them as the only source: every claim traces to a digest line or a fact you checked. The interview is still in your context and it is the wrong input: it holds every alternative the probes killed, in the register of a chat. A sentence with no line behind it is yours, not the user's: cut it or move it to **Open questions**.

**Only confirmed lines are stated as settled.** A line still marked `assumed, user to confirm` goes to **Open questions** with the answer you propose, and so does every digest's **Unknowns**.

### Blocked writing returns to phase 1

You are blocked when the digest is silent on something a sentence needs, ambiguous between two readings that produce different designs, or contradicts itself. **Each gap is a branch that reopens the interview.** "It follows from the rest" is you deciding.

1. Write everything the digest does support, and leave the blocked parts out rather than guessing around them.
2. Collect the gaps as you go: one return carries the whole list, the way a round carries the whole frontier.
3. `mv` your digest to `tech-spec--interviewing--digest.md` with `interviewing since <date>: writing blocked on <the gaps>`.
4. Put the gaps to the user as a phase 1 round.
5. When the keys turn, record the answers in **Decisions**, return to phase 2, and write only the parts that were blocked. Challenge again only when the answers changed a decision rather than filling a hole.

A gap the user cannot settle goes to **Open questions** with what would settle it, which is what keeps this from looping.

### The page

One page for product and engineers, in this order, each a `##` heading except the TL;DR, which opens the page in bold. **Feature flags**, **API** and **Rollout** are dropped when the work has none. The other sections always appear; one with nothing to say is `None.` Each fact has one home, and other sections point to it by section name.

**TL;DR**: two to four sentences. What happens, to whom, and how it is switched on.

**Problem**: three sentences at most, the main problem first, told as what the user or the business runs into.

**Goals**: what this achieves, as points, then an **Out of scope** line.

**How it works**: what people see and what the system does, including what happens when something fails. Give each role and status its own bullet when they see different things. Draw the flow when it has parts, branches or an order. A limit that binds the work goes here, with what it rules out. This is the only section that explains behaviour.

**Feature flags**: a table of each flag, what it does, who it applies to and its default, with new ones marked.

**API**: for each route added or changed, what it is for, who may call it, the request with its headers, and a table of responses, what each means and what the caller does with it.

**Implementation details**: every change this work makes, grouped by component: each service, gateway, frontend, migration, flag setup. One short bullet per change, so an engineer finds their component and reads only that:

~~~md
### kyc-service

- Return `KYC_RENEWAL_NOT_ALLOWED` for merchants the renewal rules exclude. The renewal cron handles it too.
- Let "triggered by" hold `api-key:<key name>`.
- Hide the due date while enforcement is off.
~~~

Leave out what stays the same ("no new API"), the reasons, and behaviour **How it works** already covers. Design detail goes in a linked doc, and only when an engineer could not build the change without it.

**Risks**: a table, and nothing else. The second cell carries the undo: what gets rolled back, and what triggers it.

| Risk | What we do |
| --- | --- |

**Rollout**: numbered steps in release order, each saying what must come before it when the order matters.

**Acceptance criteria**: a table of what, how we check, and who checks. Write each as what the user of the product sees: a merchant, an ops reviewer, an API caller. Include what must stay exactly as it is today.

**Open questions**: everything unsettled, each with what would settle it and who it waits on.

### Then audit

Move your digest to `tech-spec--drafting--digest.md` the moment `tech-spec.md` exists, before the audit, with `drafting since <date>: written, audit not started`. Update that line whenever the draft stops moving, and when the user parks it, ask what they are waiting for: "out for review" and "out for Sam's verdict on the retry budget" restart differently.

Now read [`AUDIT.md`](AUDIT.md) and run both passes. You fix what they report. When the audit ends, update the **State** line with how it ended and leave the digest at `drafting`. The user promotes it.

### Then publish, when the user asks

The user edits `tech-spec.md`, and the page is published from it, so the two stay identical.

- **Publish on the user's word**, each time. Record the URL and add an **Awaiting** row for each reviewer.
- **Update a published page with in-place edits** to the parts that changed. Replacing the whole body detaches reviewers' comments from their text.
- **Pull from the page only when the user says they changed it.** The newer copy wins: bring their changes into `tech-spec.md`, correct the digest lines they overturn, then continue. When a publish is refused because the page moved, ask the user before going on.
- **Diagram sources stay in `tech-spec.md`** as Mermaid blocks. A pull can drop diagrams, so keep the local source.

### Then hand off

`done` ends this skill. What reads the spec next, where the plan and tickets go, and what the digest owes them is the project's business: read the pipeline doc the agent rules name, and end the turn with the next-step question it gives. Without one, stop at `done` and say so rather than inventing a chain.

Do not start planning in the turn that promotes the spec.

## Phase 3: refine

A written spec comes back because the user wants something changed, because a reviewer's verdict landed, or because `stale` says the world moved. Either way the spec on disk is the starting point, not a draft to replace.

Ask what changed, then work the **delta**: the decisions that answer touches, and everything downstream. Post only those digest lines for confirm-or-strike, and interview that subtree in phase 1 rounds, under the same two-key gate and challenge. Untouched decisions stay settled and unasked. A `stale` digest is the case where the delta is the whole tree.

Move your digest to `tech-spec--interviewing--digest.md` while delta rounds run, so the state never claims a spec is final while its decisions are open.

When the delta's keys turn, record the new calls in the digest's **Decisions** and rewrite the spec sections they touch. **Then read the rest of the page against the change**, diagrams and tables included, and fix every line that now contradicts it. Leave the other sentences alone: regenerating one nobody questioned invites fresh slop into audited prose. Then phase 2's ending applies in full: `drafting`, both `AUDIT.md` passes over the whole file, and the user's word before `done`.
