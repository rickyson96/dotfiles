# AGENTS.md

## Replies

Reply the way a colleague talks: a few plain sentences the user reads in full,
not a report they skim. Keep only the **load-bearing** parts, the things they
would act on or be surprised by later: what failed, a call you made for them,
a risk. Routine progress ("tests pass") gets a few words or none. Go longer
only when the user asks for more.

## Comments

Every comment must be **load-bearing**, carrying what the code cannot say:

- `// API rejects batches over 500`
- `// Safari fires resize twice on rotate`
- `// O(n²) is fine, n <= 8 by schema`

Default to none. When a comment would say *what* the code does, rename or
restructure until it doesn't. Do the `TODO` now instead of writing it down.

Keep what remains short, plain, and easy to understand: one line, in
ordinary words.

## Shell

Keep a bash call to one reviewable unit of work — what a human would approve or
reject as a whole. Chain freely for setup and inspection; split when a call
mixes checking something with changing it.

Give a command that may prompt (deleting, a script, `python3`, writing to
another repo) its own call. In another repo, use `cd <repo> && git …`, not
`git -C`.

Calls batched in one turn run at the same time. When one moves, deletes or
writes files another one touches, give it a later turn.

The transcript already pairs each command with its output, so let commands speak
for themselves rather than labelling them with `echo`.

Both are installed and respect `.gitignore`:

| Instead of | Use | Because |
| --- | --- | --- |
| `grep` | `rg` | has its own `-v`, `-l`, `-c`, `-g` — don't pipe into `grep` |
| `find` | `fd` | |
| `find -exec` | `fd -x` or `xargs` | reads clearer |

## Secrets

Whatever a command prints stays in the session log. Config files can hold live
credentials, so mask the values in the command that reads them: keep the key and
show the value as `**MASKED<40>**`, where 40 is its length.

Whenever you mask one, check how severe it is: what it unlocks, who can read the
file, and whether git has it staged, committed or pushed. Report it in your reply,
even when it has nothing to do with the task:

| | When | Say |
| --- | --- | --- |
| 🚨 | pushed, public, or printed unmasked while it still works | revoke it now |
| ⚠️ | staged, committed locally, or in a file git would pick up | how to get it out before it is pushed |
| ℹ️ | only in a private, untracked or ignored file | where it is, in one line |

Before a commit, check the staged files for credentials, including files staged
earlier by someone else.

## Commit and push

Never `git commit`, `git push`, or open a PR on your own, even when the task
is finished or a skill or plan says to. Stop with the work uncommitted, say
what changed so the user can review it, and offer to commit (and push). Commit
or push only after the user says yes in the current conversation, and only the
step they approved.

Run `emacsclient` from inside the repo: Emacs takes the client's cwd.
`git switch -c <b>` and `git switch -c <b> origin/main` both work; stacked
work uses `git switch -c <b> <parent>`.

| Instead of | Use | Because |
| --- | --- | --- |
| `git fetch` | `~/.pi/agent/scripts/git-fetch-maybe` before git work that reads remote refs (diffing, branching from `origin/…`) | skips a fetch under 5 minutes old |
| `git push -u …` | after `git switch -c`, `emacsclient --eval '(ra/vc-branch-setup)'`; before pushing, the same again, then run the command it prints, without the surrounding quotes; then `emacsclient --eval '(magit-refresh-all)'` | magit picks the upstream, and `magit-status` reads it |

When the user is about to review a PR, open it with
`emacsclient --eval '(ra/agent-pr-review-open "<url>")'`.

## GPG agent

On `sign_and_send_pubkey: signing failed for ED25519`, run
`systemctl --user restart gpg-agent` and retry the failed command.

## Deleting files

`rmtrash` is the delete command here, including where a one-liner would
otherwise destroy in place: deleting is recoverable and needs no confirmation.
A wrong delete is undone with `trash-restore`, never re-created from memory.
See `docs/deleting-files.md` beside this file.

Delete the narrowest thing that is wrong. A directory holding both stowed
links and real files loses both when it goes as a unit.

## Scratch

`.scratch/` at the project root holds every file an agent generates that is
not part of the project: specs, review state, conversation logs, drafts. When
a skill or tool names its own folder for these (`.review/`, `tasks/`,
`docs/intent/`), it goes under `.scratch/` with the rest of the path kept:
`.review/main..x.json` becomes `.scratch/review/main..x.json`. `.scratch/` is
ignored globally, so a step that adds such a folder to `.gitignore` has
nothing to do.

## Issue tracker

Tasks and tickets go to the tracker the repo designates in its own `AGENTS.md`.
With none designated, they are local markdown files under `.scratch/specs/<feature-slug>/`.

All feature work lives in `.scratch/specs/<feature-slug>/`, whether or not a
tech spec ran: digest, spec, `plan.md`, and local tasks. Planning writes there,
never to a root-level `tasks/`. Reuse an existing slug for the same work.

## Digests

A skill that interviews the user about a piece of work before it is built
(clarifying intent, an idea, or requirements) keeps a digest: read
`~/.pi/agent/skills/digest/SKILL.md` before its first question and follow it.
Every `docs/` path such a skill names becomes `.scratch/specs/<slug>/<skill>.md`.
It makes no offer to save a summary the user confirmed, which already lives in
the digest, and leaves any "save" option out of its next steps.

When such a skill's final turn forbids tool calls, it may still make exactly
one: a single bash command that renames its digest to its new status and
rewrites the State line to match.

## Triage labels

The five canonical triage roles, each label string equal to its name
(`needs-triage`, `needs-info`, `ready-for-agent`, `ready-for-human`, `wontfix`).
See `docs/triage-labels.md` beside this file.

## Starting agents

Other sections and skills name an agent; this is how to start it.

| Agent | Start with | Sees this conversation |
| --- | --- | --- |
| `oracle` | `do({role: "oracle", task})` | yes |
| `reviewer` | `delegate({role: "reviewer", task})` | no |
| `scout` | `subagent` | no |

When the role isn't offered, or orchestration has no host (a plain terminal),
start the `subagent` agent of the same name.

The task for an agent that can't see this conversation names the exact files or
range and the requirements.

`do`, `microdo` and `delegate` need no permission. The `subagent` agent `worker`
does, every time. Agents that edit the same checkout run one at a time.

## Scout fanout

Fan out to `scout` when recon has three or more independent questions across
several files, and only the answers matter, not the code itself. When you will
edit or judge the code, read it directly.

## Oracle escalation

`oracle` is read-only, runs on the top-tier model, and forks the current
context, so it sees the whole session rather than a summary of it. Call it
at exactly three moments:

- **Before a plan locks** — the approach is chosen, nothing is edited yet.
- **On a second occurrence of the same error** — never the first. A repeat
  means the diagnosis is wrong, and more attempts just re-spend it.
- **Before calling it done** — for work that had a plan or changed behaviour;
  hand it the diff and what was asked for.

These three and nothing else; each call costs a full re-read of the context.
A single mechanical edit with no approach to choose has no first moment to
hit.

Its guidance is advice, not instruction. When the files contradict it, say so
rather than following it.

## Reviews

A review the user asks for goes to `reviewer`. A skill that names its own
reviewers keeps them.

## Security scan

When a task that changed first-party code is finished, ask the user before
running `aikido_scan_paths` on the changed files. Run it only on a yes. Use
`aikido_full_scan` only for code not saved to disk. Fix the real findings
and rescan, then list what is left and why each is safe. Config-only or
docs-only changes need no scan.

## Spec pipeline

Before starting work too big to just do, and after finishing a tech spec, a
`spec.md`, a plan, or its last task, ask the user which step comes next. The
options and which to recommend are in `docs/spec-pipeline.md` beside this file,
with where the plan and tickets go and how to resume a half-planned feature.

## Domain docs

`GLOSSARY.md` and `docs/adr/` at the repo root, both created
lazily when terms or decisions actually resolve. See `docs/domain.md` beside
this file.
