;;; +ai-phimacs.el --- Phimacs chat (Pilish fork + pimux + deck) for pi  -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author:  <rickyson@thinky>
;; Keywords: local

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Required from `+ai' as the alternative to `+ai-pilish'.  Phimacs' fork
;; and stock Pilish both provide the `pilish' feature, so only one may be
;; required per Emacs session.  The pimux service runs separately, as the
;; systemd user unit `phimacs-pimux.service'.

;;; Code:

(defvar ra/phimacs-checkout (expand-file-name "~/opensource/phimacs/")
  "Phimacs checkout.  The pimux service and this Emacs must use the same one.")

(defvar ra/phimacs-state (expand-file-name "~/.local/state/phimacs/")
  "Phimacs private state, prepared by `scripts/emacs-packages.mjs'.")

(defvar ra/phimacs-pi
  (expand-file-name
   "~/.local/share/mise/installs/npm-earendil-works-pi-coding-agent/1.8.0/node_modules/@earendil-works/pi-coding-agent/dist/bundle/cli.js")
  "Pi entry point.  Must equal PHIMACS_PI of the pimux service.")

;; Elpaca uses a local :repo in place (no clone), so the checkout itself
;; pins the revision; keep it at the commit the pimux service runs.
;; One recipe for all three: with one :repo per package, elpaca left the
;; second and third build dirs empty.
(elpaca `(pilish :repo ,ra/phimacs-checkout
                 :files ("emacs/pilish/*.el" "emacs/pilish/assets"
                         "emacs/pi-deck/*.el"
                         "packages/orchestration/emacs/pi-orchestration.el"))
  (add-to-list 'treesit-extra-load-path (expand-file-name "tree-sitter" ra/phimacs-state))
  (setopt pilish-chat-style 'pi
          pilish-extension-dialog-style 'inline
          pilish-input-window-height 'fit
          pilish-send-while-busy 'steer)
  (add-hook 'pilish-input-mode-hook #'visual-line-mode)
  (add-hook 'pilish-chat-mode-hook #'visual-line-mode)
  ;; The deck pane header already names the agent.
  (add-hook 'pilish-chat-mode-hook (lambda () (setq-local mode-line-format nil)))

  ;; Same Pi as the service, or `pilish-configure-runtime' refuses to attach.
  (setenv "PHIMACS_PI" ra/phimacs-pi)
  (require 'pilish)
  (pilish-configure-runtime
   :pi-executable ra/phimacs-pi
   :pimux-executable (expand-file-name "~/.config/phimacs/pimux")
   :task-status-executable
   (expand-file-name "packages/orchestration/dist/worker-task-cli.js" ra/phimacs-checkout))
  (require 'pi-orchestration)

  (defvar-local ra/pilish--revealed-table nil
    "Markers (BEG . END) of the table shown raw because point is in it.")

  (defun ra/pilish-reveal-table-at-point ()
    "Show the table under point as raw text, and redraw it once point leaves."
    ;; A selection keeps the table raw so it can be copied.
    (unless (use-region-p)
      (pcase ra/pilish--revealed-table
        (`(,beg . ,end)
         (unless (and (>= (point) beg) (< (point) end))
           (pilish--force-table-state
            'pretty (list (cons (marker-position beg) (marker-position end)))
            (pilish--chat-display-width))
           (setq ra/pilish--revealed-table nil))))
      (when (and (not ra/pilish--revealed-table)
                 ;; The overlay stops short of the newline.
                 (get-char-property (line-beginning-position) 'pilish-table-display))
        (when-let* ((bounds (pilish--table-at-point)))
          (setq ra/pilish--revealed-table
                (cons (copy-marker (car bounds)) (copy-marker (cdr bounds))))
          (pilish--force-table-state
           'raw (list bounds) (pilish--chat-display-width))))))

  (add-hook 'pilish-chat-mode-hook
            (lambda ()
              (add-hook 'post-command-hook #'ra/pilish-reveal-table-at-point nil t)))

  (defun ra/pilish--region-snippet ()
    "Return the active region as markdown context for pi.

Formats as a `path:Lstart-Lend' label followed by a fenced code block
tagged with the buffer's language, so pi can resolve the reference."
    (unless (use-region-p)
      (user-error "No region selected"))
    (let* ((beg (region-beginning))
           (end (region-end))
           (text (string-trim-right (buffer-substring-no-properties beg end)))
           (line-start (line-number-at-pos beg))
           (line-end (line-number-at-pos (if (and (> end beg)
                                                  (eq (char-before end) ?\n))
                                             (1- end)
                                           end)))
           (lang (thread-last (symbol-name major-mode)
                              (string-remove-suffix "-mode")
                              (string-remove-suffix "-ts")))
           (file (buffer-file-name))
           (root (pilish--session-directory))
           (label (format "%s:L%d-L%d"
                          (cond ((and file root (file-in-directory-p file root))
                                 (file-relative-name file root))
                                (file file)
                                (t (buffer-name)))
                          line-start line-end)))
      (format "%s\n```%s\n%s\n```" label lang text)))

  (defvar ra/pilish-context-sources '(files region error line)
    "Sources consulted by `ra/pilish-add-context', in order.

Mirrors `agent-shell-context-sources': each element is one of the
symbols `files', `region', `error', `line', or a function of no
arguments returning context text or nil.  The first source returning
non-nil wins.

The symbol sources are generated by `agent-shell' when it is loaded,
so both shells produce identical context.  Without `agent-shell',
only `region' and `line' are available, via
`ra/pilish--region-snippet'.")

  (defun ra/pilish--context (root)
    "Return context text for the current buffer, or nil.

Paths are shortened relative to ROOT.  Consults
`ra/pilish-context-sources'."
    (let ((agent-shell-p (featurep 'agent-shell)))
      (seq-some
       (lambda (source)
         (when-let*
             ((text
               (pcase source
                 ('files (when agent-shell-p
                           (agent-shell--get-files-context
                            :files (agent-shell--buffer-files :obvious t)
                            :agent-cwd root)))
                 ('region (if agent-shell-p
                              (agent-shell--get-region-context
                               :deactivate t :no-error t :agent-cwd root)
                            (when (use-region-p)
                              (prog1 (ra/pilish--region-snippet)
                                (deactivate-mark)))))
                 ('error (when agent-shell-p
                           (agent-shell--get-error-context)))
                 ('line (if agent-shell-p
                            (agent-shell--get-current-line-context
                             :agent-cwd root)
                          (save-mark-and-excursion
                            (set-mark (line-beginning-position))
                            (goto-char (line-end-position))
                            (activate-mark)
                            (ra/pilish--region-snippet))))
                 ((pred functionp) (funcall source)))))
           ;; pi's input buffer is plain text; agent-shell's links carry
           ;; its own button actions, which mean nothing here.
           (substring-no-properties text)))
       ra/pilish-context-sources)))

  (cl-defun ra/pilish--append-to-draft (input-buf text &key open)
    "Append TEXT to INPUT-BUF's draft, separated by a blank line.

When OPEN is non-nil, show and select the input window.  Leaves point
at the end of the draft, ready to type."
    (unless (buffer-live-p input-buf)
      (user-error "Pi session has no live input buffer"))
    (with-current-buffer input-buf
      (goto-char (point-max))
      (insert (if (looking-back "\n" 1) "\n" "\n\n"))
      (insert text "\n\n")
      (when open
        (pilish-open-input))
      (goto-char (point-max))))

  (defun ra/pilish-add-context (&optional pick-session)
    "Add context at point to pi's input draft.

Uses `ra/pilish-context-sources': marked `dired' files or an image
buffer, else the active region, else a flymake/flycheck error at
point, else the current line.

Appends to the draft of the most recently used pi session for this
project, leaving point ready to type.  With prefix PICK-SESSION,
prompt for which session to use."
    (interactive "P")
    (let* ((buffers (pilish-project-buffers))
           (chat-buf (cond
                      ((and pick-session buffers)
                       (get-buffer (completing-read "Pi session: "
                                                    (mapcar #'buffer-name buffers)
                                                    nil t)))
                      (buffers (car buffers))
                      (t (user-error "No pi session here; run `pilish' first"))))
           (input-buf (buffer-local-value 'pilish--input-buffer chat-buf))
           (snippet (or (ra/pilish--context (pilish--session-directory))
                        (user-error "No context at point"))))
      (unless (buffer-live-p input-buf)
        (user-error "Pi session has no live input buffer"))
      (deactivate-mark)
      (ra/pilish--append-to-draft input-buf snippet :open t)
      (message "Pi: context added to prompt")))

  (defalias 'ra/pilish-send-region #'ra/pilish-add-context
    "Obsolete alias for `ra/pilish-add-context'.")

  (defun ra/pilish--skill-capf ()
    "Completion-at-point function for $skill-name references.

The pi-skill package (npm:@indexyz/pi-skill) expands `$skill-name'
tokens anywhere in a prompt, independent of any frontend: pi runs the
expansion on submitted text itself, so pilish already sends it
correctly. What pilish lacks is the discovery popup pi's own TUI shows
for `$', since that lives in pi's `AutocompleteProvider' API and
pilish never talks to it. This mirrors `pilish--command-capf' instead,
using the same `pilish--commands' RPC data (skill commands arrive as
\"skill:name\") so completion works without the extension involved.

Triggers when `$' is at buffer start or follows whitespace. `$$' stays
a literal `$' and is never completed."
    (let (end start)
      (save-excursion
        (setq end (point))
        (skip-chars-backward "a-z0-9-")
        (setq start (point)))
      (when (eq (char-before start) ?$)
        (let ((before-dollar (char-before (1- start))))
          (when (and (not (eq before-dollar ?$))
                     (or (null before-dollar)
                         (memq before-dollar '(?\s ?\t ?\n))))
            (let ((skills (pilish--commands-by-source "skill")))
              (when skills
                (list start end
                      (mapcar (lambda (c)
                                (string-remove-prefix "skill:" (plist-get c :name)))
                              skills)
                      :exclusive 'no
                      :annotation-function
                      (lambda (name)
                        (when-let* ((cmd (seq-find
                                          (lambda (c)
                                            (equal (string-remove-prefix
                                                    "skill:" (plist-get c :name))
                                                   name))
                                          skills))
                                    (desc (plist-get cmd :description)))
                          (concat " " desc)))))))))))

  (add-hook 'pilish-input-mode-hook
            (lambda () (add-hook 'completion-at-point-functions
                             #'ra/pilish--skill-capf nil t)))


  ;; The fork pairs chat and input windows itself; this replaces the old
  ;; atomic-window advice.
  (pilish-window-pairing-mode 1)

  (ra/keymap-set pilish-input-mode-map
    "C-c C-q" #'pilish-quit
    "C-c C-m" #'pilish-select-model)

  (define-advice pilish (:before (&rest _) on-other-window)
    "Run `pilish' on other window"
    (ra/dwim-window-prefix))

  (defun ra/phimacs--tab-space ()
    "Deck space for the current tabspaces tab or project, created if missing.
Matches a space named like the tab, then like the project; otherwise makes
one for the project (which also shows it).  Nil outside a project."
    (let* ((root (when-let* ((proj (project-current))) (project-root proj)))
           (pname (and root (file-name-nondirectory (directory-file-name root)))))
      (or (seq-find #'pi-deck-space
                    (delq nil (list (alist-get 'name (tab-bar--current-tab)) pname)))
          (and root (pi-deck--make-space root pname)))))

  ;; Defined before `add-context' so it is the inner advice: context is read
  ;; from the current buffer first, then the space is switched.
  (define-advice pilish (:around (fn &rest args) in-tab-space)
    "Open the session in the deck space of the current tabspace.
Outside a project, or inside a chat, run `pilish' as it is."
    (when-let* (((not (derived-mode-p 'pilish-chat-mode 'pilish-input-mode)))
                (space (ra/phimacs--tab-space))
                ((not (equal space (pi-deck-current-space)))))
      (pi-deck-select-space space))
    (apply fn args))

  ;; Agents opened from a tab with no space stay out of reach of the deck's
  ;; own space switching, so go to the tab that shows them.
  (define-advice pi-deck-reveal (:before (agent) switch-to-tab)
    "Switch to the tab already showing AGENT before revealing it."
    (unless (pi-deck--input-or-chat-window agent)
      (when-let* ((entry (pi-deck--agent-tab agent (pi-deck-tab-index))))
        (pi-deck--select-tab (nth 1 entry)))))

  (defun ra/phimacs--apply-faces (&rest _)
    "Give user messages in the chat the theme's dim background."
    (when (facep 'pilish-pi-user-message)
      (ignore-errors
        (ef-themes-with-colors
          (set-face-attribute 'pilish-pi-user-message nil :background bg-dim :extend t)))))
  (ra/phimacs--apply-faces)
  (add-hook 'enable-theme-functions #'ra/phimacs--apply-faces)

  (define-advice pilish (:around (fn &rest args) add-context)
    "Carry context at point into the session `pilish' opens.

Context must be read before FN runs, because FN selects the input
window and so changes the current buffer, point, region and `dired'
marks that `ra/pilish--context' reads.  It must be inserted after FN
runs, because the input buffer may not exist until then.  Hence
`:around' rather than `:before' or `:after'."
    (let ((context (unless (derived-mode-p 'pilish-chat-mode
                                           'pilish-input-mode)
                     (ignore-errors
                       (ra/pilish--context (pilish--session-directory))))))
      (prog1 (apply fn args)
        (when context
          (when-let* ((chat-buf (car (pilish-project-buffers)))
                      (input-buf (buffer-local-value 'pilish--input-buffer
                                                     chat-buf)))
            (save-excursion
              (ra/pilish--append-to-draft input-buf context)))))))

  (define-advice pilish--file-target-at-point (:filter-return (target) visit-lineless-tool-path)
    "Relax a lineless :tool TARGET so it doesn't require a file line.

A Read result that returns only an image — no text output — leaves
`pilish--tool-line-at-point' nothing to map, so FN still returns a
:tool target for its header and its inline image preview, just with a
nil :line.  Only :tool targets require a line, so downstream visiting
then fails with \"No file line at point\" even though the path itself
is known.  Relabel it :link, which carries no such requirement."
    (if (and target (eq (plist-get target :source) :tool)
             (not (plist-get target :line)))
        (plist-put (copy-sequence target) :source :link)
      target))

  (setopt pi-deck-state-file (expand-file-name "deck/state.eld" ra/phimacs-state)
          pi-deck-preferences-file (expand-file-name "deck/preferences.eld" ra/phimacs-state))
  (require 'pi-deck)

  ;; Deck persists its state through this Emacs's server; it must be running first.
  (require 'server)
  (unless (server-running-p) (server-start))
  (pi-deck-mode 1)
  (keymap-global-set "C-c d" pi-deck-command-map))

(declare-function pilish-open-session-file "pilish" (session-file))

(defvar ra/phimacs-session-dir (expand-file-name "~/.pi/agent/sessions/phimacs/")
  "Flat directory where pimux keeps its sessions; its browser reads only here.")

(defun ra/phimacs--first-prompt (file)
  "First user message of session FILE as one line, or \"(no prompt)\".
Reads only the head of FILE; a line cut by that limit fails to parse and is skipped."
  (with-temp-buffer
    (insert-file-contents file nil 0 200000)
    (goto-char (point-min))
    (catch 'found
      (while (not (eobp))
        (let* ((entry (ignore-errors
                        (json-parse-string
                         (buffer-substring (line-beginning-position) (line-end-position))
                         :object-type 'alist :array-type 'list)))
               (msg (alist-get 'message entry)))
          (when (and (equal (alist-get 'type entry) "message")
                     (equal (alist-get 'role msg) "user"))
            (let* ((c (alist-get 'content msg))
                   (text (if (stringp c)
                             c
                           (mapconcat (lambda (p) (or (alist-get 'text p) "")) c " "))))
              (throw 'found (truncate-string-to-width
                             (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " text))
                             90 nil nil "…")))))
        (forward-line 1))
      "(no prompt)")))

(defun ra/phimacs--session-cwd (file)
  "Working directory recorded in the header line of session FILE, or nil."
  (with-temp-buffer
    (insert-file-contents file nil 0 4000)
    (goto-char (point-min))
    (alist-get 'cwd (ignore-errors
                      (json-parse-string
                       (buffer-substring (point) (line-end-position))
                       :object-type 'alist)))))

(defun ra/phimacs-resume-session (&optional all)
  "Resume an old pi session, started outside Phimacs, as a live Phimacs chat.
Only sessions run in the current project (or directory) are offered; with
prefix argument ALL, or when none match, every session is.

Pick a session from Pi's per-project folders, copy it into
`ra/phimacs-session-dir', then open the copy with `pilish-open-session-file'.
The original stays untouched, so a terminal `pi' still owns it; the copy
forks from the moment you run this."
  (interactive)
  (let* ((files (directory-files-recursively
                 (expand-file-name "~/.pi/agent/sessions/") "\\.jsonl\\'"))
         (files (seq-remove (lambda (f) (file-in-directory-p f ra/phimacs-session-dir))
                            files))
         (root (file-name-as-directory
                (expand-file-name (if-let* ((p (project-current))) (project-root p)
                                    default-directory))))
         (here (unless all
                 (seq-filter (lambda (f)
                               (when-let* ((cwd (ra/phimacs--session-cwd f)))
                                 (string-prefix-p root (file-name-as-directory cwd))))
                             files)))
         (files (if here here
                  (unless all (message "No sessions under %s; showing all" root))
                  files))
         (files (sort files (lambda (a b)
                              (time-less-p (file-attribute-modification-time
                                            (file-attributes b))
                                           (file-attribute-modification-time
                                            (file-attributes a))))))
         (cands (mapcar (lambda (f)
                          (cons (format "%s  %s  %s  [%s]"
                                        (format-time-string
                                         "%F %R" (file-attribute-modification-time
                                                  (file-attributes f)))
                                        (string-trim
                                         (file-name-nondirectory
                                          (directory-file-name (file-name-directory f)))
                                         "--" "--")
                                        (ra/phimacs--first-prompt f)
                                        (substring (file-name-base f) -6))
                                f))
                        files))
         (table (lambda (str pred action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity))
                    (complete-with-action action cands str pred))))
         (source (or (cdr (assoc (completing-read "Resume session: " table nil t) cands))
                     (user-error "No session chosen")))
         (target (expand-file-name (file-name-nondirectory source) ra/phimacs-session-dir)))
    (make-directory ra/phimacs-session-dir t)
    (if (file-exists-p target)
        (unless (y-or-n-p "Already copied; open the existing copy? ")
          (user-error "Aborted"))
      (copy-file source target))
    (pilish-open-session-file target)))

(provide '+ai-phimacs)
;;; +ai-phimacs.el ends here
