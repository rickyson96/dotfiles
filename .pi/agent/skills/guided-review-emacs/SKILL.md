---
name: guided-review-emacs
description: Emacs layer for guided-review. Load when a guided-review starts and the user works in Emacs.
---

Runs beside `guided-review`; only how a chunk's diff is shown changes.

## Diff

The diff goes to an Emacs buffer and is never retyped into a reply. Where `guided-review` prints `show` output, or the reviewer asks to see a hunk, call this from inside the repo:

```bash
emacsclient --eval "(ra/agent-review-show-diff \"$PI_ORCHESTRATION_TARGET\" <chunk-n> \"<base>...<head>\" \"<hunk_id>\" \"<hunk_id>\")"
```

`<chunk-n>` is the chunk's `n` in the state file. Each chunk gets its own buffer, so the reviewer can switch back to earlier diffs.

It takes a git range only. For a PR, run `~/.pi/agent/scripts/git-fetch-maybe` once and pass `origin/<baseRefName>...HEAD`.

The chunk's `Diff:` block is one line holding the returned string:

```
Diff: *agent-review diff: pilish-chat:~/project/ <3>* (2 hunks, +34 -8)
```

This holds for every chunk, including those over 80 changed lines. Read the diff yourself with `hunks.py show`. A failed call gets one line to the reviewer, then the `Diff` block as `guided-review` has it.

## Wrap-up

A PR, after `post` succeeds, show the pending review in `pr-review`, from inside the repo:

```bash
emacsclient --eval '(ra/agent-pr-review-open "<pr-url>")'
```

The reviewer prunes and submits there. Drafts the agent wrote carry a `[draft] ` prefix; tell the reviewer to strip it when they keep one. A failed call gets one line to the reviewer.
