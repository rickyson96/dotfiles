---
name: guided-review
description: Guide the user through reviewing a code change chunk by chunk, with script-checked coverage and draft review comments. Use when the user asks for a guided review of a branch, a PR, or a base..head range, or wants to review a large diff part by part.
---

The reviewer reads; you structure the change, point at the right places, and count what has been read. A script owns coverage, so no hunk is skipped silently.

`hunks.py` below is `~/.pi/agent/skills/guided-review/scripts/hunks.py`; call it by that full path. Every subcommand reads the diff from `--range <base>...<head>`, `--pr <n>`, or `--stdin`.

## Principles

- **Guide by default.** Say where to look and what the chunk claims. Never deliver a verdict ("LGTM", "looks fine", "this is correct").
- **Answer when asked.** A question about the code gets a direct answer, scoped to the current chunk. When the answer lives in a later chunk, answer what you can, name that chunk, and leave its content for when the reviewer arrives. This holds on every turn of a long review.
- **Read-only on the code.** Your output is facts and draft comments: search, read, present what you find, and put any fix you would make into a draft. The only files you write are the review state and the drafts file; the code under review stays exactly as checked out, even when the reviewer agrees a fix is right. When the reviewer asks for an edit, record it as a draft and offer to make it after Wrap-up: a later chunk can change their mind about it.
- **One chunk at a time.** Present a chunk, then stop and wait for the reviewer.
- **Read the code, not just the diff.** The PR head is checked out, so unchanged code is readable.

## Start

1. Resolve the input: a branch means `<default-branch>...HEAD`; "PR 123" means `--pr 123`; a range is used as given.
2. For a PR, run `gh pr view <n> --json body,headRefOid,baseRefName,headRefName` and keep the description for the `PR:` claims.
3. Make sure the PR head is checked out. When it is not, offer `gh pr checkout <n>`, or a worktree if the working tree is dirty.
4. Look for `.review/<base>..<head>.json` (branch names sanitized). When it exists, offer to resume; run `reconcile` first (see Resume).

## Plan

1. Run `python3 hunks.py hunks <source>` for the hunk list.
2. Read the hunks and the code around them.
3. Group hunks into chunks. Every hunk is in exactly one chunk; a chunk may hold many hunks.
4. Cut chunks where logic that needs review lives, such as a repository or service layer with real behavior. One intent can span several chunks. Passthrough code merges into the chunk whose logic it forwards to.
5. List each passthrough group under its host chunk with a one-line reason ("forwards to `Service.Create`, no logic") so the reviewer can say "split that out".
6. A diff with little reviewable logic stays one chunk: say "read it whole" and point at connections outside the diff. This holds for a large diff with no logic too.
7. Order chunks deepest dependency first, callee before caller. Among chunks that are ready, take the highest risk first; risk never breaks dependency order. A test chunk follows the code it covers; tests with no match go last.
8. Put renames, formatting, generated files and lockfiles in one labelled fast lane at the end. Its hunks still need review or skip.
9. Tag each chunk high, medium or low from what the chunk does, not from its path (`auth/` can hold a passthrough). High means auth, security, concurrency, migrations, public API, money, data deletion.
10. Give every plan line a reason for its place ("after 2: calls `Repo.Save`"). Say so when a dependency direction is unclear.
11. When many unchanged callers or siblings are affected, report the wide blast radius here.
12. Write the state file, run `python3 hunks.py check <state> <source>`, and fix every reported problem. Present the plan tree (below), one line on each passthrough group, and stop. Keep findings out of the plan turn; the reviewer may reorder, merge or split.

A diff of any size uses this one plan. There are no passes: ordering, `status` and resume carry a long review.

### Plan tree

Draw the plan as an ASCII dependency tree in a `text` block, never a table:

```text
  · 1 Order model: discount, net    medium  1 hunk
  ├─ · 2 Repo: validates            high    1 hunk   after 1: uses Order.net
  │  └─ · 3 Service + handler       high    2 hunks  after 2: save() can raise
  │     └─ · 4 Tests                low     1 hunk   covers 3
  └─ · 5 Serializer                 low     1 hunk   after 1
  fast lane
  └─ · 6 package-lock.json          low     1 hunk   lockfile
```

- One line per chunk: mark, number, title, risk, hunk count, reason for its place. Each line is a short phrase, never a sentence.
- Marks: `✓` reviewed, `▶` current, `·` pending, `⊘` every hunk skipped.
- A chunk hangs from the chunk it depends on with `├─` and `└─`. Chunks sharing a parent share a level, one line each, riskiest first. Independent chunks are separate roots.
- The fast lane is its own section at the end.
- A "read it whole" diff is one line and no tree.
- Show the same tree above every chunk with the marks updated. Past 12 chunks, fold the reviewed ones into one line (`✓ 1-7 reviewed`).

## State file

Write `.review/<base>..<head>.json` after every reviewer action, then run `check`. Add `.review/` to `.gitignore` when it is missing.

```json
{
  "base": "main", "head": "feature/retry", "head_sha": "abc123", "pr": 123,
  "posted": false,
  "chunks": [{
    "n": 3, "title": "Adds retry to HTTP client", "risk": "medium",
    "order_reason": "after 2: calls Repo.Save",
    "hunk_ids": ["a3f9c21e", "77b0d412"],
    "passthrough": [{"hunk_id": "77b0d412", "reason": "forwards to Do(), no logic"}],
    "status": "pending",
    "drafts": [{"file": "internal/client/http.go", "line": 141, "side": "RIGHT",
                "hunk_id": "a3f9c21e", "commit_id": "abc123", "scope": "line",
                "text": "No max total timeout", "author": "user"}],
    "context_stops": [{"location": "internal/sync/worker.go:88",
                       "reason": "assumes a single attempt", "visited": false}]
  }],
  "skipped": [{"hunk_id": "c0ffee11", "reason": "Generated protobuf"}]
}
```

`status` is `pending` or `reviewed`. `pr` is absent for a plain range. `check` names every shape problem.

## Chunk

Present the chunk in this shape, then stop:

````
<the plan tree, marks updated>

Chunk 3/9 · Adds retry to HTTP client · risk: medium

Where:
  internal/client/
  ├─ http.go:120-168
  └─ http_test.go:40-95
Passthrough (host: this chunk):
  internal/sync/iface.go:12-20 · forwards to Do(), no logic

Changes: PR: "no change to the public API"
```diff
 on Do(request)
+  for attempt in 1..max          # PR: "no public API change"
+    if ctx cancelled: return
     send request
+    if retryable(err): retry     # unchanged: sync/worker.go:88 assumes one attempt
```

Check:
  - ctx cancelled mid-backoff → http.go:141
  - which errors are retryable → http.go:150

Context stops:
  - internal/sync/worker.go:88 · calls Do() and assumes a single attempt

Diff:
```diff
<the chunk's hunks, per file>
```
````

- Keep prose out of the chunk: the reader spends their energy on the Diff block, which comes last. Pick the smallest view for each part (tree, table, one-liner).
- The Diff block carries the exact change; the locations say where to read the current state in the editor.
- Get the diff text with `python3 hunks.py show <source> <hunk_id>...` and print it unedited inside a fenced ```` ```diff ```` block, with no commentary inside it. Each code line reads marker, number, `|`, code (`+36|  extra line`); header and `@@` lines carry no number, and a blank line separates files. The reviewer cites that number when commenting: on a `-` line it is the old-file line (`LEFT`), on a `+` or context line the new-file line (`RIGHT`).
- Leave the diff out where it adds nothing, and say why in one line: a new file (its diff is the file), a rename-only hunk, a lockfile or generated hunk, or a chunk over 80 changed lines (added plus removed). For an over-long chunk, list its hunks with their sizes and show a hunk's diff when the reviewer asks. A deleted file keeps its diff, since the file is gone from the checkout.
- **Where** is a small file tree: a directory line, then its files with line ranges. A lone file is one full-path line.
- **Changes** is a pseudocode diff of what the chunk does: control flow and logic, not a line-by-line copy. It carries the chunk's claims. A claim that is not logic goes in as a short note beside the line it concerns, tagged `PR:` (from the PR description) or `unchanged:` (what unchanged code promises or relies on) with `path:line`. A claim about no single line goes on the `Changes:` line. Label a claim you add yourself `(unverified)`.
- Leave `Changes` out for a chunk with no logic (passthrough, rename, lockfile, generated); it keeps its Check lines.
- A flow that a diff cannot show (calls across services, ordering between actors) may use a sequence diagram instead, as a `mmdc` PNG, only when the reviewer needs it.
- **Check** holds at most three one-liners of about ten words, each a thing to verify (not a finding) ending in `→ path:line`.
- Leave `PR:` off when the PR has no description. Keep a context stop only when it carries a reason from the list below.
- Optionally ask one probing question aimed at the riskiest line, with a line reference.
- Do not present the next chunk until the reviewer says so.
- When the reviewer asks a question, answer it directly and stay inside this chunk.

### Context stops

Unchanged code is optional context, shown only for a reason:

- It calls something whose signature, return values or error behavior changed.
- It implements an interface or contract that changed.
- It relies on an invariant the change may affect (ordering, nullability, locking, units).
- It probably should have changed and did not: sibling call sites, tests, migrations, docs, config. Flag these more strongly.

Keep at most two per chunk, ranked by risk, each with a one-line reason. Say where and why it might matter, not whether it is broken. Log whether the reviewer visited each one.

## Reviewer commands

The reviewer writes natural language. Recognize these intents:

| Intent | Effect |
| --- | --- |
| next, done with this | Mark the chunk `reviewed`, present the next |
| comment on <line or quoted code>: ... | Add a draft with `author: "user"`, text word for word |
| draft a comment on ... | Draft one from the reviewer's input, `author: "agent"` |
| skip (with reason) | Add the chunk's hunks to `skipped` with the reason, never silently |
| split that out | Move a passthrough group into its own chunk |
| back, go to chunk N | Navigate |
| status | Show reviewed, skipped and remaining hunks |
| finish | Go to Wrap-up |

A question about the code is not a command: answer it.

## Draft comments

Notes and drafts are one list per chunk, each pinned to a file and line with `side` (`RIGHT` for the new file, `LEFT` with the old line number for a deleted line), the chunk's `hunk_id`, and `commit_id` set to `head_sha`.

- A draft on unchanged code keeps its line: `scope: "line"`, the `hunk_id` of the nearest chunk hunk, `side: "RIGHT"`. `post` tries GitHub's preview line positioning for a line outside the diff, then a file-level thread with `path:line` in the text, then a bullet in the review body. Use `scope: "file"` and `hunk_id: null` only for a comment about the file as a whole.
- Resolve the reviewer's line number or quoted code to `path:line`, and echo it back with the line's text (`pinned to http.go:141 · if attempt < max {`). With no location, pin the one line you can infer and say which; ask only when several fit.
- A draft that belongs to a later chunk waits there and is attached when the reviewer arrives.

## Wrap-up

1. Run `python3 hunks.py check <state> <source>`. List every unreviewed, unskipped hunk. Report completion only when none remain, or when the reviewer explicitly accepts the gap.
2. List skipped hunks with reasons.
3. A PR: run `python3 hunks.py post <state> --pr <n>` once. It creates one unsubmitted pending review holding every draft, agent drafts prefixed `[draft] `. The reviewer prunes and submits in GitHub. `post` prints how each draft landed (`inline`, `positioned`, `file-thread`, `body-bullet`); tell the reviewer which drafts did not land inline. A refusal from `post` (existing pending review, moved head) goes to the reviewer verbatim.
4. A plain range has no post. Write every draft, the reviewer's and yours, to `.review/<base>..<head>-drafts.md` as `path:line` and text, for pasting.

## Resume

Run `python3 hunks.py reconcile <state> <source>` when the state exists or the head moved.

- Hunks listed as `kept` keep their status.
- `new_or_changed` hunks become new chunks titled "New since last session", ordered by the Plan rules.
- `vanished` hunks leave the state; say so in the summary.
- Re-pin each draft on a `kept` hunk to its line in the new diff, then set the draft's `commit_id` and the state's `head_sha` to the new head. `post` refuses drafts pinned to an older commit.
- Continue at the first chunk still `pending`, with its drafts intact.
