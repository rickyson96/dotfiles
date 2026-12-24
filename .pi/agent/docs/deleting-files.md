# Deleting files

`rmtrash` takes GNU `rm`'s arguments and moves files to the trash. `rmtrash -d`
replaces `rmdir`.

## Restoring

`trash-list` shows everything trashed with its original path and time.
`trash-restore <path>` puts one back, listing the versions it holds and
prompting for an index, so pipe the number in:

```sh
printf '0\n' | trash-restore ~/docs
```

The index belongs to that invocation's list, not to the trash, so read the
list before choosing: deleting the same path twice gives two entries that
differ only by timestamp, and the newest is usually the one you just made.

Restoring refuses to overwrite, so clear the path first when something has
taken its place.

## What the permission layer already blocks

These need no remembering; the hook denies them with a reason:

- `rm`, `rmdir`, and their `/bin` and `/usr/bin` forms, redirected to `rmtrash`.
- `trash-rm` and `trash-empty`, which destroy what the trash exists to protect.
- Any path under `~/.local/share/Trash/`, in either `~` or absolute form. The
  files and their `.trashinfo` records live apart, so moving one by hand leaves
  the other behind. Verified against `mv` in both spellings, 2026-02.

The deny list enumerates spellings. A one-liner that destroys in place
(`find -delete`, `truncate -s0`, `: >`, `os.remove`) is not on it, which is why
`AGENTS.md` carries the norm as well as the config carrying the rules.
