# AGENTS.md

Personal dotfiles: Emacs configuration, shell setup, and Pi coding-agent configuration.

## Stow

This repo is the source of everything under `$HOME`. GNU stow links it there with `--target=~ --dir=. --no-folding` (`.stowrc`), so every file is its own symlink and no directory is shared by accident.

- **Write in `~/.dotfiles`.** A path like `~/.pi/agent/skills/tech-spec/SKILL.md` is a symlink, so editing it does land in the repo, but `git` commands only work from the repo.
- **A new file needs `stow -t "$HOME" .`** before anything in `$HOME` can see it. Creating it alone leaves it unlinked.
- **Deleting means deleting in the repo, then restowing.** `rmtrash` the repo file, then `stow -R -t "$HOME" .`; plain `stow` leaves the dangling link in `$HOME`.
- `.stow-global-ignore` keeps `README.org`, `Makefile`, `.stowrc`, this file and `docs/` out of `$HOME`.

Agent conventions that hold everywhere live in `.pi/agent/AGENTS.md` and the docs beside it, which stow links to `~/.pi/agent/`. This file is only for what is true of this repo.

## Issue tracker

This repo's tracker is local markdown. See `docs/agents/issue-tracker.md`.
