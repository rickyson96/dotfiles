---
name: describe-elisp-function
description: Look up an Emacs Lisp function's docstring and/or source definition via the running Emacs server. Use whenever you need to know what an Emacs function does, its signature, or its implementation — whether it's user-defined in this dotfiles config or part of a built-in/installed package. Do not use this for anything other than looking up function (or variable/macro) definitions.
---

# Describe an Emacs Lisp function

Always go through `emacsclient` against the user's running Emacs server — never grep
source by hand first, and never start a bare `emacs`/`emacs --batch` process.

Use `documentation` / `help-function-arglist`, not `describe-function` — `describe-function`
pops open a `*Help*` buffer in the user's live Emacs session, which is disruptive. The
commands below only return strings over `--eval` and touch nothing visible.

## Docstring

```sh
emacsclient --eval '(documentation (quote FUNCTION-NAME))'
```

The returned string ends with a `(fn ARGS...)` line giving the argument list when Emacs
knows it.

## Argument list (if not already in the docstring)

```sh
emacsclient --eval '(help-function-arglist (quote FUNCTION-NAME))'
```

## Full source definition

```sh
emacsclient --eval '
(with-current-buffer (car (find-function-noselect (quote FUNCTION-NAME)))
  (save-excursion
    (goto-char (cdr (find-function-noselect (quote FUNCTION-NAME))))
    (buffer-substring-no-properties (point) (progn (forward-sexp) (point)))))'
```

## Where it is defined

```sh
emacsclient --eval '(symbol-file (quote FUNCTION-NAME))'
```

Works the same way for variables (use `documentation-property` with `'variable-documentation`
instead of `documentation`, and `find-variable-noselect`) and macros. Report the docstring,
the file it lives in, and the source body. If the symbol is unbound, say so instead of
guessing. Never call `describe-function`, `describe-variable`, `find-function`, or any other
form that selects/displays a buffer or window in the user's Emacs — only `-noselect`/pure-data
variants.
