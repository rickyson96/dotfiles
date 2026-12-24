# Spec prose

**Optimise for a reader who understands it the first time.** The readers are product and engineers, on one page, and none of them know this change yet. Engineers skim harder than product does, so their sections need the most care: short bullets, one change each, easy to find.

**When readability and completeness pull apart, readability wins.** Cut the detail or link it, and keep whatever a reader needs to build or approve the change. The test for any line is the comment it would draw: "what is this?" or "can you elaborate?" means the line failed.

Every sentence carries a fact, a decision, or a constraint, and default model prose carries none of those, so it has to be driven out on purpose.

A spec settles **what changes, and what people see when it does**. The reasoning that produced it stays in the digest. A reader finishing it could write the ticket list and could not yet type the diff.

**Names a reader needs go in as they are**: routes, headers, flags, config keys, statuses, error codes. They belong where the reader acts on them, mostly **API**, **Feature flags** and **Implementation details**. File, function and class names belong to the tickets. One goes in only when the user approves it, after you have tried and failed to say it in words, and it then clears the sweep as an exemption recording the approval.

**Draw it before you write it.** Pick the carrier in this order, and fall to the next only when the one above cannot hold it:

1. **A diagram** for a flow with parts, arrows, or ordering.
2. **A table** for anything with rows: flags, responses, risks, states.
3. **Bullets** for anything you can list: rules, steps, conditions, consequences. Most of what reaches for a paragraph is a list nobody broke up.
4. **A paragraph**, last, for reasoning that breaks when you split it.

Prose that survives the filter stays short: one idea, a few sentences, no run-up. A paragraph is a claim and its consequence, not a tour. When it needs a third sentence of setup, the setup was a bullet. The sweep flags any paragraph over 80 words, and the cure is a figure, not shorter sentences. **Implementation details** is always bullets.

Read this file for its rules, not its register. It argues; a spec states.

## The voice

- **Declarative and active, with a named actor.** "The worker drops the job", never "the job will be dropped".
- **Concrete over characterising.** Named components, measured numbers, real error strings. "The order service drops the job after three retries", not "the relevant logic handles failures". Concrete means the reader knows what you point at.
- **Call each thing by its real name, the same one every time.** "kyc-service", not "the renewal service", which sends the reader looking for a service that does not exist. A new name of your own makes every later conversation translate between two vocabularies.
- **Well-known terms stay; unfamiliar ones get a few words at first use.** `OWNED` sub-account is what the team says, so it stands alone. "The `required_keys` step (logo, business phone, monthly transaction count)" explains itself. Explain only what is new or unfamiliar to one of the readers.
- **Describe code by its capability.** "Reuse the order service's retry handling", not "reuse `retryWithBackoff`".
- **Quantified or flagged.** A comparative carries its number ("about 400ms today, target under 50ms") or admits it has none ("Unknown: current p99, measure before deciding").
- **Benefits carry a mechanism.** "Callers stop handling `ECONNRESET` because the retry loop owns it" beats "improves reliability".
- **Plain about doubt.** An unknown or an unconfirmed assumption goes under **Open questions**, and a sentence that rests on one says so. Confident filler is worse than an admitted gap.
- **The plainest word that is still exact.** use before utilise, run before orchestrate, start before kick off, send before surface, fix before remediate. The reader should never stop to decode a word choice. Terms of art with no plain equivalent stay: idempotent, backpressure, quorum.
- **No metaphor where a literal verb exists.** "The loader stops accepting batches", not "the loader sheds load". A metaphor is a picture the reader has to translate, and two readers translate it differently.
- **Compact by default.** No sentence that carries nothing: no throat-clearing, no restatement, no transition announcing the next paragraph. Keep the antecedent and any number the reader acts on. Where a reader would undo the choice without knowing why, write the constraint that forced it, as a constraint: "the export window closes at 04:00", never "we chose nightly batching because".
- **No self-summary.** The first sentence under a heading states its content, not its purpose.

## Emoji

Emoji help a reader find their place and catch a warning. Put one where it adds meaning: a section heading (🚩 Feature flags), a role or status people scan for (🧑‍💻 Developer), a warning (⚠️). Ordinary bullets go without: the list is enough by itself.

## Diagrams

Anything with parts, arrows, or ordering goes in a Mermaid block rather than a paragraph:

- **Entities and their relations** - `erDiagram`. The default for a data model, over a table of foreign keys.
- **States and transitions** - `stateDiagram-v2`. The default for a lifecycle or status machine.
- **A call or message path across components** - `sequenceDiagram`.
- **Topology, dependencies, or branching flow** - `flowchart`.

Tables keep what is genuinely tabular: one row per thing, the same attributes on each. Fields that carry a decision, config keys with defaults, status strings with what each one means. A table of pairwise relationships is a diagram nobody drew.

Rules:

- Node and edge labels are the names people say out loud, held to the nameable test like any noun. A box reading "Service Layer" is a drawn abstraction.
- A label reads one way. "Renewal already open?" is a question; "Open renewal" could be a state or an action.
- Prose beside a diagram adds what the diagram cannot carry: what an edge means, what breaks when a node fails, the cardinality that surprised you.

A block that does not compile renders as an error box wherever the spec is read.

## The bans

| Banned | Write instead |
| --- | --- |
| A number you did not measure or read: latencies, percentages, throughputs, costs | The measurement with its source, or `Unknown: <what to measure>` |
| Actor-hiding passive: "it was decided", "will be handled", "is expected to be retried" | The actor: "we decided", "the retry loop handles it" |
| Unquantified intensifiers: significantly, dramatically, substantially, greatly, considerably, effectively, essentially, ultimately, largely, robustly | The number, or nothing |
| Benefit verbs with no checkable object: ensures, allows, enables, provides, facilitates, serves as, acts as, plays a role | The mechanism, or the failure it prevents |
| scalable, performant, efficient, optimal, clean, maintainable, **as the reason for a decision** | The property with its number or its mechanism |
| Antecedent-free demonstratives: "This approach", "This ensures", "This means" | The subject, named |
| Em dash, en dash, and friends, in prose | Hyphen, comma, colon, or two sentences |
| "Not just X, it's Y", "Rather than X, we Y", "Where X falls short, Y" | State Y. Delete the setup. |
| Padding triads: "fast, simple, and maintainable" | The one property that drove the decision |
| delve, leverage, seamless, crucial, pivotal, realm, testament, holistic, streamline, powerful, cutting-edge, best-in-class, game-changing, blazing-fast, world-class | The literal verb, the measurable property, or nothing |
| Showy verbs where a plain one exists: utilise, orchestrate, facilitate, remediate, surface, action, operationalise, ideate, unpack, double down | use, run, help, fix, send, do, start |
| Metaphor standing in for a mechanism: under the hood, moving parts, paper over, lift and shift, north star, guardrails, blast radius, source of truth | What literally happens, or the named component that holds it |
| `etc.`, "and more", "among others" closing a list | The rest of the list, or the rule that generates it |
| various, several, multiple, a number of, **where the count is knowable** | The count |
| simply, just, obviously, of course, straightforward | Nothing. The word only ever hides the hard part. |
| Connective scaffolding: Additionally, Moreover, Furthermore, That said, In order to | The next fact |
| Meta-talk: "This document covers", "This section describes", "It's worth noting", "At its core", "Let's dive into" | Delete the sentence. Start with the fact. |
| "It is generally recommended", "most teams", "industry standard" | The source, or the reasoning that stands without one |
| Stacked hedges: "may potentially", "could possibly help to" | One modal, or a commitment: "retries up to three times" |
| "In conclusion", "Overall, this approach", any closing paragraph that restates the document | End on the last fact |
| Bold-lead bullets whose body restates the lead | One line that says the thing once |
| An emoji on every bullet, or one that repeats the word beside it | The bullet alone |
| "No new API", "X is unchanged" in Implementation details | Nothing. That section lists changes |
| One thing under two names, or under a name nobody on the team uses | Its real name, every time |
| Rhetorical questions as section openers | The answer, stated |
| File paths, line numbers, function signatures, full type schemas, call-stack walkthroughs, anywhere, unless the user approved that reference | The component and what changes in it; the rest is the ticket's job |
| A function or class as the subject of a sentence | The capability, with its owner: "the order service's retry handling" |
| A Problem section arguing its case | The main problem in three sentences at most, as what the user or the business runs into |
| Deliberation: a decision log, "alternatives considered", "we chose X over Y because" | What we will do, stated. The reasoning lives in the digest |
| A risk written as prose | A row in the Risks table, with what we do about it |

The two **bold** rows are conditional: a violation only when justifying a decision or hiding a knowable count. "A\* is optimal given an admissible heuristic" is falsifiable and stays.

**Literal technical use is exempt.** A mutex *unlock*, a Kerberos *realm*, `just` the command runner, privilege *elevation*, blast radius where it is the team's term. The ban catches the word doing rhetorical work, not the word doing engineering work. An exempted hit stays in the spec, written down as an exemption. Deleting a true sentence to clear a grep is the worse outcome.

Four tests for what the table misses:

- **Disagreement test**, for sentences that judge, justify, or summarise: could a competent reviewer disagree *and settle it with evidence*? A sentence nobody could object to asserts nothing; a sentence nothing could settle is vibes. Delete both. Descriptive sentences are exempt: "the scheduler polls every 5s" is undisputable and load-bearing.
- **Nameable test**: could the reader ask a teammate about this sentence's nouns and be understood? Real components, services, teams, jobs, and error conditions pass. A capability phrase passes when a named component owns it ("the order service's retry handling") and fails when no owner is named ("the handling mechanism", "the orchestration layer").
- **Decidability test**, for every **Goals**, **Implementation details** and **Acceptance criteria** entry: could someone check that it happened? A goal names an outcome, an implementation bullet names one change in the component it sits under, and a criterion names what someone sees. Behaviour that has to stay as it is today passes as a goal or a criterion. Anything nobody could check decides nothing. Cut it.
- **Deliberation test**, for anything explaining a choice: does the sentence need a rejected option named to make sense? Then it belongs in the digest. A constraint holds whether or not this gets built; a justification does not.

