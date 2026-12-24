---
name: release-post
description: "Release post for Slack: draft a GitHub release's changelog as a Slack message, revise it with the user, then send."
---

Turn a repo's release notes into a Slack post. A Slack post cannot be unsent and pings people, so `slack_send_message` waits for the user's go-ahead (step 5).

Ask every question as a plain chat reply, from picking the release to the final go-ahead, so the user can answer in their own words.

## 1. Get the notes

Read `owner/repo` from `gh repo view`. Take the tag from the user, or the latest `gh release list` entry.

- Release exists: use `gh release view <tag>` body.
- Not yet published: use `gh api repos/<owner>/<repo>/releases/generate-notes -f tag_name=<new> -f target_commitish=<default branch> -f previous_tag_name=<latest>` (`<new>` is the latest tag bumped as the user said).
  Also create the GitHub release as a draft, so the post and the release share one set of notes: `gh release create <new> --draft --target <default branch> --title <new> --generate-notes --notes-start-tag <latest>`. A draft creates no tag and is not public; never publish it, the user does. Report its URL with the draft.

Done when every `* <title> by @<login> in <pr url>` line is parsed into title, login and URL.

## 2. Resolve authors

Map each distinct GitHub login to a Slack user ID.

1. `gh api users/<login>` gives a name and sometimes an email.
2. `slack_search_users` by that name or email.
3. Several Slack matches: compare the email on the PR's commits (`gh pr view <n> --json commits`).

Done when each login has one ID, or is marked unresolved. Write unresolved logins as plain `@login`.

## 3. Draft

Order entries `feat` first, then fixes, then everything else, keeping GitHub's order inside each group. Italicise each PR title with `*…*`, since titles often hold underscores (`_staging`) that would break `_…_`. Backticks inside a title stay as they are. Drop the New Contributors section.

`slack_send_message` reads the text as Markdown: `**…**` is bold, `*…*` italic, and a `---` line renders as a divider only with a blank line before it; directly under text it makes that text a heading.

```
**[<repo> <tag>]**

---

**What’s Changed**
• *<PR title>* by <@U…> in <pr url>

**Full Changelog**: <compare url>

---

<closing line>
thank you! :thankyou:
cc: <!subteam^S06KG9ZJQ4S> <!subteam^<team group ID>>
```

**Closing line.** When every PR is the user's own (`slack_read_user_profile` with no ID gives their Slack ID), write `I’m going to release this.` Otherwise add a second line: `Please help check and confirm whether your changes are ready to be released.`

**cc.** `@xp-dashy-accounts-on-shift` (`S06KG9ZJQ4S`) is always there, plus exactly one team group, chosen per post. Propose the group that owns the repo and flag it as your guess:

| Group | ID |
| --- | --- |
| `@xda-customer-lifecycle-and-kyc` | `S0C32JH3N3Z` |
| `@xda-dashboard-platform` | `S0C3E0AJFM2` |
| `@xda-accounts-and-xenplatform` | `S0C4CAJ3AV6` |
| `@xda-channel-approval-and-activations` | `S0C3MKKTF6G` |

## 4. Revise

Every reply until the post is sent ends with the full pending draft in a code block, and the channel name (default `#xp-dashy-accounts-pr-and-rollout`, ID `C06LFLGAF5F`). Show each mention as a readable `@name` (the Slack display name for a user, the group handle for a group) instead of its `<@U…>` or `<!subteam^…>` token, so the user can check each one.

Flag unresolved and multi-match logins and the team-group guess below the draft. The user answers, changes the draft, or says to post it. Apply each change and show the draft again.

## 5. Send

Send only when the user's latest message says to post it, and it comes after the draft you last showed them. A change that comes with or after "post it" cancels it: apply the change, show the draft, and wait for a fresh go-ahead.

Post the last draft shown, swapping each `@name` for its `<@U…>` or `<!subteam^…>` token and changing nothing else, with `slack_send_message` to the channel ID (look up any channel other than the default with `slack_search_channels`), then report the message link.
