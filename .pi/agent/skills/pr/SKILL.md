---
name: pr
description: "Use when writing or opening a PR: title, body, and before/after evidence."
metadata:
  credits:
    skill: show-me
    author: Dex Horthy
    organisation: Humanlayer
    url: "https://github.com/humanlayer/skills/blob/main/plugins/show-me/skills/show-me/SKILL.md"
---

Title format: `<feat|fix|chore>: <what the PR does>`. Use `chore` for refactors and cosmetic changes. An `AGENTS.md` may add a ticket prefix; follow it.

Use this template for writing the PR body:

````markdown
## Summary

<ticket line>

<diagram, diff-sketch, or tree>

<one line of motivation>

## Evidence

### Before

![<before: what it shows>](https://github.com/user-attachments/assets/<id>)

### After

![<after: what it shows>](https://github.com/user-attachments/assets/<id>)

### Diff

```diff
 POST https://api.example.com/invoices

-HTTP/1.1 500 Internal Server Error
-{"error": "amount required"}
+HTTP/1.1 400 Bad Request
+{"error": "amount must be positive"}
```

### Test

```diff
-FAIL rejects zero amount
+PASS rejects zero amount
```

## How to verify

1. <page, env, or feature flag to set up>
2. <action>
3. <what to look for>

## Merge Danger

**Door:** <one-way or two-way>

<optional: description>

**Blast Radius:** <one-word description>

<optional: potential ramifications of merge>

## Related

<PRs, docs>
````

Keep only the Evidence headings that apply: Before and After for visible UI, Diff for API calls, Test for tests. Omit the ticket line when there is no ticket, How to verify when Evidence already shows everything, and Related when there is nothing to link.

## Sections

Skip all preambles and keep prose brief. Use the user's domain language from `GLOSSARY.md`.

### Summary

The ticket line is one of:

- `Closes #<issue-number>` for a GitHub issue. GitHub closes it only when the PR merges into the default branch.
- The format an `AGENTS.md` defines for another tracker, such as Jira.

Take the ticket from the branch name (`123-fix-login`) or from the session. Never guess one.

Choose the visual from [`summary-views.md`](summary-views.md).

### Evidence

Concrete evidence that the change works: a before and after, plus the tests. Leave Test out when none exist.

**Visible UI change:** capture an image or a video of each of before and after, whichever shows the change better.

1. **Capture** locally, into `.scratch/`.
   - **Web:** use headless Chrome. Build Before from the base in a git worktree, so the working tree stays untouched.
   - **Login needed:** open a visible Chrome, go to the login page, and ask the user to sign in. Continue from that session once they say so. Never type or store their credentials.
   - **Test or sandbox accounts only:** capture nothing from a real merchant session. When only a real one is available, stop and ask.
   - Convert recordings to `.mp4`.
2. **Upload** only after the user has approved the PR; an upload publishes the file. GitHub has no documented API for this, but this endpoint works with the `gh` token. The token goes in through stdin so it stays out of the process list:

   ```sh
   RID=$(gh api repos/<owner>/<repo> --jq .id)
   gh auth token | sed 's/^/Authorization: Bearer /' | \
     curl -sS "https://uploads.github.com/user-attachments/assets?name=<file>&content_type=<mime>&repository_id=$RID" \
       -X POST -H @- -H "Accept: application/json" \
       --data-binary "@<file>" | jq -r '.url // .href'
   ```

3. **Embed** the returned link in the body.
4. **Capture impossible:** leave `<before: image or video of X>` and `<after: image or video of X>` for the user to fill.

Under a `###` heading, put each uploaded file on its own line with no bullet, prefix, or suffix:

- **Image** (`.png`, `.jpg`): `![<what it shows>](<url>)`. A bare link to an image stays a plain link.
- **Video** (`.mp4`): the bare URL. GitHub embeds a video only from a bare link, not from `![]()`.

**No visible UI change** (backend, config, refactor): skip capture. Under `### Diff`, show each changed API call as its own `diff` block in [verb.el](https://github.com/federicotdn/verb) format:

- The method and URL line is always there, as context when unchanged.
- Headers and bodies appear only when they changed or are needed to reproduce the request; leave out the rest, such as an unchanged `Content-Type`.
- One blank line between request and response; none between the status line and the body.
- `-` and `+` mark only the lines that changed.

````markdown
### Diff

```diff
 GET https://api.example.com/invoices/inv_123

 HTTP/1.1 200 OK
-Cache-Control: no-store
+Cache-Control: max-age=60
```
````

**Tests:** the test that now fails and passes, as its own `diff` block under `### Test`:

````markdown
### Test

```diff
-FAIL rejects zero amount
+PASS rejects zero amount
```
````

### How to verify

Two or three steps a reviewer can follow: which page, env, or feature flag, what to do, what to see. Name the variant when the app has several.

### Merge Danger

Describe whether it's a one-way or two-way door. You can walk back through two-way doors, but not one-way doors. A PR that is cheap to roll back is lower risk. Changes that involve destructive actions or hard-to-reverse decisions are one-way doors.

The blast radius is the potential impact or scope of the changes introduced by this PR. Consider all possibilities. Examples are layout shift, breakages for consumers, mobile responsiveness, etc.

## Slack review request

Post only after the PR is open, so there is a link to share.

**Never send anything without explicit approval of the draft.** Approval of the PR, or of an earlier draft, is not approval to send.

Draft:

```
**[PR Review]**
hi <team mentions> please help review this:
<pr link>
thank you! :thankyou:
```

- **Teams:** pick the ones whose code the PR touches, from this table only. When unsure which owns the change, ask.
- **Mentions:** a plain `@handle` does not ping in Slack. Show `@handle` in the draft so the user can read it, and swap each for `<!subteam^ID>` from the table only when sending.

| Group | ID |
| --- | --- |
| `@xda-customer-lifecycle-and-kyc` | `S0C32JH3N3Z` |
| `@xda-dashboard-platform` | `S0C3E0AJFM2` |
| `@xda-accounts-and-xenplatform` | `S0C4CAJ3AV6` |
| `@xda-channel-approval-and-activations` | `S0C3MKKTF6G` |

- **Channel:** ask in a plain chat reply, not a prompt tool, where to post, offering `#xp-dashy-accounts-pr-and-rollout` as the default. Post nowhere else without their answer.

Send flow:

1. Show the full draft in a code block, with `@handle` mentions and the channel it goes to, and ask for approval in a plain chat reply.
2. On any edit, show the whole updated draft again and ask again. Always ask against the latest draft, never a summary of the change.
3. Send only the text last approved, and only after an explicit yes. The only change allowed is swapping each `@handle` for its `<!subteam^ID>`.
