# Spec pipeline

What happens to a tech spec after it is written, and which skill reads what.

## Layout

One feature per directory. `/tech-spec` writes its digest and the spec to `.scratch/specs/<feature-slug>/`, beside any digest another skill wrote there first; the plan joins them. Every digest follows the `digest` skill. Tickets go wherever the repo's tracker lives, which is that same directory only when the repo designates local markdown:

| File | Written by | Holds |
| --- | --- | --- |
| `<skill>--<status>--digest.md` | each skill that questioned the user, `/tech-spec` included | what that skill settled: decisions with what each one beat, context, unknowns; tech-spec's also carries dated facts |
| `tech-spec.md` | `/tech-spec` | what we will do: one readable page for product and engineers, identical to the published page when there is one |
| `plan.md` | `planning-and-task-breakdown` | the implementation plan and an index of the tasks |
| one item per task | `planning-and-task-breakdown` | the task, its acceptance criteria, its verification step |

In older folders the tech spec is named `spec.md`. Read it as `tech-spec.md` when there is a tech-spec digest and no `tech-spec.md`. Beside a `tech-spec.md`, a `spec.md` is the agent's spec, written by another skill: `tech-spec.md` is for people, `spec.md` is for agents.

## Ask the next step

At each point below, ask the user one question: name the step you recommend, why in one clause, and the other options. Then end the turn. Start the step only after they pick it.

| Point | Recommend | Other options |
| --- | --- | --- |
| New work, other people need to agree on it | `/tech-spec`, which only the user can run | `spec-driven-development` |
| New work, only the user and the agent need to agree, too big to just start | `spec-driven-development` | `/tech-spec`, plan directly |
| `tech-spec.md` is `done` | `planning-and-task-breakdown` | an agent `spec.md` first, or stop here |
| `spec.md` approved | `planning-and-task-breakdown` | stop here |
| Plan and tasks approved | build the first task | stop here |
| All tasks built | `/code-review` | stop here |

Small, clear changes skip all of this: just do them.

After `tech-spec.md`, recommend an agent `spec.md` first only when you can name what the agent would be missing: a repo with no usable `AGENTS.md`, or technical detail that would clutter the page. Name it in the question. That `spec.md` holds only the missing part and links to `tech-spec.md` for the rest, and its writer reads `tech-spec.md` and the digests instead of interviewing the user again.

## Entering the pipeline

`tech-spec--done--digest.md` is the green light: the spec passed its audit and the user called it done. A `tech-spec--drafting--` digest has not been cleared by anyone, whatever the spec beside it looks like.

A `<status>--digest.md` with no skill prefix is a legacy tech-spec digest. Before reading anything, rename it to `tech-spec--<status>--digest.md`, with `specd` becoming `done`; a legacy `specd--digest.md` is then the green light.

By default, continue at `planning-and-task-breakdown`, not `spec-driven-development`. That second skill's Phase 1 is the interview `/tech-spec` already ran, its Phase 0 capability map is the same call as the interview's split, and its Phase 2 defers to `planning-and-task-breakdown` as canonical anyway.

Two defaults do not apply here. The plan goes to `.scratch/specs/<feature-slug>/plan.md`, not `tasks/plan.md`, and tasks go to the tracker the repo designates in its `AGENTS.md`, not `tasks/todo.md`.

## What each stage reads

When the folder also holds an agent's `spec.md`, every stage below reads it together with `tech-spec.md`. Where the two disagree, ask the user which holds.

- **The planner** reads `tech-spec.md` and every digest in the folder. **Implementation details** lists every change by component and is the starting point for the ticket breakdown; each ticket takes its acceptance criteria from the spec's. `## Facts` carries verified file paths with the date they were checked, and `## Context` carries the background and reasoning the spec leaves out to stay readable. Both are what turn a spec naming components into tasks naming files. Re-run a cheap lookup before building on a fact older than the branch.
- **The implementer** (`incremental-implementation`, `test-driven-development`) reads `tech-spec.md` and its own ticket. The digests are not needed and their rejected alternatives are not an invitation.
- **The reviewer** (`/code-review`) reads `tech-spec.md` as the spec axis.
- **Nobody reads the interview transcript.** The digests exist so they do not have to.

## Project-level facts live elsewhere

`tech-spec.md` carries no tech stack, commands, project structure, code style, testing strategy or boundaries. Those stand across every feature, so they belong in `CONSTRAINTS.md` and `AGENTS.md` and are read from there. Do not generate a `SPEC.md` to hold a second copy.

## Work that belongs to another repo

An interview settles things outside the repo it runs in. That material leaves as a ticket in the other repo, naming the slug and the decision, and that repo's own `/tech-spec` picks it up in Phase 0 as a claim to confirm or strike. It does not become a spec written from here: facts are repo-local and dated, and a spec for a repo nobody read is the guess the interview exists to prevent.

## Resuming

- **No `plan.md`:** planning never started. Re-enter from `tech-spec--done--`.
- **`plan.md` present:** its task index against what exists in the tracker shows how far it got. Unchecked tasks may be mid-build in another session, so never overwrite the plan or re-create tickets without asking.
- **The spec changed after tickets exist:** that is `/tech-spec` phase 3, and the tickets its delta touches are reconciled after the spec is rewritten, not before.
