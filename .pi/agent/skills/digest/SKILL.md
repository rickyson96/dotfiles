---
name: digest
description: Records the user's answers from an interview or question-asking skill into `.scratch/specs/<slug>/<skill>--<status>--digest.md`. Use whenever a skill asks the user questions and needs to persist decisions, or reads another skill's digest.
---

# Digest

A **digest** records what the user settled while a skill questioned them: what they chose, what they dropped and why, what they know that no command returns. The next skill on the same work reads the answer instead of asking again.

Each skill owns its own digest. A fact lives only in the digest of the skill that settled it; every other skill reads it from there.

## Find the folder

All digests for one piece of work share `.scratch/specs/<slug>/`. Before the first question, list `.scratch/specs/` for folders about the same work, whichever skills' digests they hold:

- **None fits**: propose a slug for the user to confirm.
- **One fits**: ask "continue `<slug>`?".
- **Several fit**: list them and ask which, or whether this is new work.

Once the user names the folder, every later step happens inside it.

## Before the first question

1. **Your own digest** (`<your-skill>--*--digest.md`): continue from its **Open frontier**.
2. **Every other skill's digest in this folder**: post their live lines to the user as **one** confirm-or-strike batch, grouped by file. Struck lines (`~~...~~`) are history: post the line that superseded them instead.
3. Sort the replies:
   - **Confirmed**: stays in its file. Treat it as settled and ask nothing it answers. Cite it as `<file> #<number>`; never copy it.
   - **Struck or changed**: see [Correcting another skill's line](#correcting-another-skills-line).
   - **Unanswered**: goes on your Open frontier.

Done when every live line is confirmed, corrected, or on your frontier.

Digests in other folders stay unread. When one looks related, ask whether to read it; on a yes, its lines join the batch.

## Every round

Write the digest after every round, before asking the next: the user can strike a line only while nothing is built on it yet, the next skill sees only what was written, and you re-read the file rather than recall the conversation. Surviving a dead session is a side benefit.

Write lines in the user's words. A line they cannot recognise is a line they cannot strike.

Nothing the user says yes to lives only in the conversation. A summary you ask them to confirm (a restate, a one-pager, a recap) is a set of decisions, written in this order:

1. Write every line of it into the digest: in-scope items in Decisions or Context, out-of-scope items as `not doing X - because Y`, and items you inferred rather than heard as `not doing X - assumed, user to confirm`.
2. Post the summary as a copy of those lines, adding nothing.

The first write creates `<your-skill>--interviewing--digest.md`. The filename carries the status: `mv` the file whenever it changes.

## Format

These five sections are required:

```md
# <slug>

## State

<status> since <date>: <why it sits here, one line>

## Decisions

1. <the call> - <why, in one clause>; over <the alternative>, rejected because <the user's reason>

## Context

- <what a newcomer needs to know> - <the user's answer, in their terms>

## Unknowns

- <the question> - needs <what would settle it>

## Open frontier

- <question still unasked or unanswered>, or "none"
```

- **State** is the one line a later session cannot rebuild from the rest.
- **Decisions** hold what was chosen _and_ what was dropped, each with its reason. A concern the user dismissed is `not doing X - because Y`; an alternative they would not weigh is `declined to consider <alternative>`.
- **Context** is the user's knowledge, not the environment's: terms, history, constraints stated as obvious.
- **Unknowns**: questions nobody can settle now. They leave the frontier and are not asked again until what would settle them arrives.
- **Open frontier**: questions askable now and not yet answered. One the user has gone to research stays here ending `waiting on <what>`, and is not asked again until they return.

Add these when the skill does the thing:

- **Facts**: environment lookups, `<what is true> - <the lookup that proved it>, <date>`. A decision is not a fact, and neither is an unchecked user assertion.
- **Awaiting**: `<who> - <what they were asked>, out since <date>`, one row per named person owing a verdict on something already produced. The heading exists only while someone is out.
- **`probing: <the answer>`** in Open frontier, for skills that push back: an answer that is not a decision yet.
- **Skill-specific sections** for the skill's own state.

## Status

| Status | Means | Set by |
| --- | --- | --- |
| `interviewing` | Questions running; the user has not given a final yes | agent |
| `settled` | The user gave a final yes, and the skill still has an output file to write | agent |
| `drafting` | The skill's output exists and the user has not cleared it | agent |
| `done` | The user called it finished, or gave an explicit yes in a skill that writes no output file | the user, through either |
| `stale` | The world moved on; every line needs confirming again | user only |

`done` is the only finished status.

- An **output** is a file the skill writes as its product, apart from the digest. A confirmed summary is not one: it already lives in the digest and needs no separate save.
- A skill passes only through the statuses it can reach. One that writes an output stops at `drafting`, then asks whether to move to `done` and moves only on a yes. One with no output goes straight to `done` on the user's explicit yes, since that yes is them calling it finished; "sounds good" is not that yes.
- A skill's own instructions may add conditions to a status; the meaning here is the floor.
- The user can force any status. A skill with its own step for it runs that step; one without does only what the status means: on `settled` it stops asking and waits; on `drafting` with no output it says so and asks what the user wants; on `stale` it posts every line for confirm-or-strike.

## Correcting another skill's line

A line the user strikes or changes in another skill's digest is corrected **in that file**, once they confirm the new wording:

```md
3. ~~<old line>~~ (superseded by <your-skill>, <date>: <new line>)
```

That digest keeps its status, `done` included: the annotation is the record, and the new wording lives only there. Your own digest gains a line only for what was newly decided in your skill.
