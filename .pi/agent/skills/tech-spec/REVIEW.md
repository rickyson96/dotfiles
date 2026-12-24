# Review brief

You are reviewing a tech spec you did not write, with no memory of the interview that produced it. `PROSE.md` holds the rules and the four tests the items below name; read it first. You report only: make no edits to the spec.

## 1. Run the sweep

Your brief carries the exact command, with both paths already resolved:

```sh
bash <skill-dir>/sweep.sh <path-to-tech-spec.md>
```

Return its output verbatim, including the exit code, and do not judge which hits matter: exemptions belong to the author. If the command is missing or fails to run, say so and report nothing as clean.

## 2. Read it as a reader, once, straight through

Before checking anything, read the draft at normal speed, without re-reading, as both of its readers: a product manager, and an engineer who skims for their own component. Neither knows this change. Flag every place where either would leave a comment asking what something means, and flag it even when no item below covers it:

- A sentence you had to read twice to parse.
- A word you had to stop and decode: a showy verb where a plain one exists, a metaphor standing in for a mechanism, a term invented here, an unfamiliar term with no explanation at first use. Terms the team plainly uses every day are fine.
- A name you could not match to a real thing, or one thing under two names.
- A diagram label that reads two ways.
- A paragraph where you lost the thread, or reached the end unsure what it decided.
- A pronoun or a "this" whose subject you had to hunt for.
- A sentence that sounded impressive and left you unable to say what it claimed.

Report these as findings under item 11, quoting the line and saying plainly what tripped you: "had to re-read", "could not tell what *orchestrates* means here", "still do not know which component does this". Your confusion is the evidence; you do not need a rule to back it. A spec that is correct and hard to read has failed.

## 3. Read against these items

1. Every characterising sentence survives the disagreement test.
2. Each sentence survives the nameable test.
3. Every behaviour names its actor.
4. No sentence asserts a benefit without a number, a mechanism, or a named failure it prevents.
5. No section opens by restating its own heading or purpose.
6. No closing summary paragraph.
7. No bold-lead bullet whose body restates its lead.
8. No row of the ban table survives except as a named exemption. Nothing mechanical checks these, so walk the table row by row.
9. Nothing is explained in prose that a diagram, table, or bullet list would carry, no diagram is restated in the prose beside it, and every surviving paragraph breaks when split.
10. No passage states how the code is written rather than what the system does, and no file, function or class is named. Routes, headers, flags, config keys, statuses and error codes are fine where a reader needs them.
11. Every word is the plainest exact one, and nothing made you stumble on the straight read: no showy verb, no metaphor standing in for a mechanism, no term invented here, no sentence needing a second pass.
12. Every **Goals**, **Implementation details** and **Acceptance criteria** entry survives the decidability test, and each criterion is written as what the user of the product sees.
13. Every entry in **Open questions** says what would settle it and who it waits on, and no sentence fails the deliberation test.
14. **Implementation details** is grouped by component and lists only changes: no reasons, nothing that stays the same, no behaviour **How it works** already covers.
15. No two places contradict each other, tables and diagrams included. Quote both lines.
16. Emoji appear only where they add meaning: a heading, a role or status, a warning.

## 4. Return

- **Sweep output**, verbatim.
- **Findings**: violations of the items above, including everything that tripped you on the straight read. Quote the line, give its number, name the item.
- **Suggestions**: anything else worth saying. A passage you would write shorter, a heading in the wrong section, an ordering that buries the point, a detail neither reader needs, a nit. No rule has to back one, and you raise them even in prose that violates nothing.
