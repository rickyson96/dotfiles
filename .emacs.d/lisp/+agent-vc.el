;;; +agent-vc.el --- Version control commands for coding agents  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is not part of GNU Emacs

;;; Commentary:

;; Synchronous, non-prompting commands that agents call through `emacsclient'.
;; Network git stays in the agent's own shell, so nothing here may touch a remote.

;;; Code:

(defun ra/vc--origin-default-branch ()
  "Return the default branch of the origin remote, as \"origin/<name>\"."
  (unless (member "origin" (magit-list-remotes))
    (user-error "No `origin' remote"))
  (or (magit-main-branch "origin")
      (user-error "Cannot tell the default branch of `origin'")))

(defun ra/vc-branch-setup (&optional branch base)
  "Make magit read BRANCH's upstream and push-remote the way it would have set them.

BRANCH defaults to the current branch.  BASE is what BRANCH was cut
from; without it the current upstream stands in, so a branch cut from
a SHA or tag falls back to the default branch of `origin'.
`magit-branch-adjust-remote-upstream-alist' decides the final upstream.
Set repo-wide `remote.pushDefault' to origin when no push-remote resolves.

Return the shell command that pushes BRANCH, without `-u'."
  (interactive)
  (require 'magit)
  (unless (magit-toplevel)
    (user-error "Not in a git repository"))
  (let ((branch (or branch
                    (magit-get-current-branch)
                    (user-error "Detached HEAD: no branch to set up"))))
    (unless (magit-local-branch-p branch)
      (user-error "No local branch `%s'" branch))
    (unless (magit-get-upstream-branch branch)
      (magit-call-git "branch"
                      (concat "--set-upstream-to="
                              (if (and base (magit-branch-p base))
                                  base
                                (ra/vc--origin-default-branch)))
                      branch))
    ;; The alist maps a start point of origin/develop on to origin/main, so
    ;; feeding an upstream that is already an alist target back in would
    ;; flip it on the next run.
    (let ((upstream (substring-no-properties (magit-get-upstream-branch branch))))
      (unless (and (not base)
                   (assoc upstream magit-branch-adjust-remote-upstream-alist))
        (magit-branch-maybe-adjust-upstream branch (or base upstream))))
    (unless (magit-get-push-remote branch)
      (unless (member "origin" (magit-list-remotes))
        (user-error "No push remote and no `origin' remote"))
      (magit-set "origin" "remote.pushDefault"))
    (magit-refresh-all)
    (let* ((remote (substring-no-properties (magit-get-push-remote branch)))
           (name (shell-quote-argument branch))
           (command (format "git push -v %s refs/heads/%s:refs/heads/%s"
                            (shell-quote-argument remote) name name)))
      (when (called-interactively-p 'interactive)
        (message "%s" command))
      command)))

;; `forge-get-repository' with a host/owner/name list overwrites the stored
;; remote with its nil REMOTE argument, so read the row directly.
(defun ra/vc--forge-tracked-repository (host owner name)
  "Return the tracked forge repository for HOST, OWNER and NAME, or nil."
  (when-let* ((entry (forge--get-forge-host host))
              (id (caar (forge-sql [:select id :from repository
                                    :where (and (= forge $s1) (= owner $s2) (= name $s3))]
                                   (caddr entry) owner name)))
              (repo (forge-get-repository :id id))
              ((eq (oref repo condition) :tracked)))
    repo))

(defun ra/agent-pr-review-open (url)
  "Show the pull request at URL in `pr-review' in the selected frame.

If URL's repository is forge-tracked but forge's db lacks the pull
request, start an async `forge-pull' of that repository so that
`ra/pr-review-checkout' finds it; never wait for it.  An existing
buffer holding pending review threads is shown as is, since
refreshing it would ask whether to keep them.

Return the name of the `pr-review' buffer."
  (require 'pr-review)
  (require 'forge)
  (pcase-let ((`(,host ,owner ,name ,number)
               (or (pr-review-url-parse url)
                   (user-error "Not a pull request URL: %s" url))))
    (let* ((review-buffer (format "*pr-review %s/%s/%s*" owner name number))
           (existing (get-buffer review-buffer)))
      (if (and existing
               (buffer-local-value 'pr-review--pending-review-threads existing))
          (switch-to-buffer existing)
        (pr-review url))
      (when-let* ((repo (ra/vc--forge-tracked-repository host owner name))
                  ((not (forge-get-pullreq repo number))))
        (with-current-buffer review-buffer
          ;; The callback keeps forge from also running `git fetch'.
          (forge--pull repo #'ignore)))
      review-buffer)))

;;; Guided review

(defconst ra/agent-review--hunks-script
  "~/.pi/agent/skills/guided-review/scripts/hunks.py")

(defconst ra/agent-review--buffer-prefix "*agent-review diff")

(defun ra/agent-review--buffer-name (chat chunk)
  "Return the diff buffer name for CHUNK of the review in the buffer named CHAT."
  (format "%s: %s <%s>*"
          ra/agent-review--buffer-prefix
          (string-trim chat "\\*" "\\*")
          chunk))

(defun ra/agent-review--reuse-window (buffer alist)
  "Show BUFFER in a window already holding a review diff, per ALIST."
  (when-let* ((window (seq-find
                       (lambda (window)
                         (string-prefix-p ra/agent-review--buffer-prefix
                                          (buffer-name (window-buffer window))))
                       (window-list nil 'no-minibuffer))))
    (window--display-buffer buffer window 'reuse alist)))

(defun ra/agent-review--number-lines ()
  "Put each diff line's file line number in the left margin.
A removed line shows its old number, any other line its new one.
Overlays keep the text a valid patch, so `diff-goto-source' works.

Return (ADDED REMOVED WIDTH): line counts and the margin columns needed."
  (save-excursion
    (goto-char (point-min))
    (let ((added 0) (removed 0) (width 1) numbers old new)
      (while (not (eobp))
        (cond
         ((looking-at "@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)")
          (setq old (string-to-number (match-string 1))
                new (string-to-number (match-string 2))))
         ((looking-at "diff ")
          (setq old nil new nil))
         ((and new (memq (char-after) '(?\s ?+ ?-)))
          (let* ((char (char-after))
                 (number (number-to-string (if (eq char ?-) old new))))
            (push (cons (point) number) numbers)
            (setq width (max width (length number)))
            (pcase char
              (?+ (setq added (1+ added)))
              (?- (setq removed (1+ removed))))
            (unless (eq char ?+) (setq old (1+ old)))
            (unless (eq char ?-) (setq new (1+ new))))))
        (forward-line))
      (setq width (1+ width))
      (pcase-dolist (`(,position . ,number) numbers)
        (overlay-put
         (make-overlay position position)
         'before-string
         (propertize " " 'display
                     `((margin left-margin)
                       ,(propertize (string-pad number width nil t)
                                    'face 'line-number)))))
      (list added removed width))))

(defun ra/agent-review-show-diff (chat chunk range &rest hunk-ids)
  "Show HUNK-IDS of the git RANGE in a read-only `diff-mode' window on the right.
HUNK-IDS are the ids `hunks.py hunks' lists.
CHAT, the reviewing agent's chat buffer name, and CHUNK, its number in
the review plan, name the buffer, so earlier chunks stay around.

Return the buffer name with the hunk and changed line counts."
  (let ((root (or (locate-dominating-file default-directory ".git")
                  (user-error "Not in a git repository")))
        (buffer (get-buffer-create
                 (ra/agent-review--buffer-name chat chunk)))
        counts)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (fundamental-mode)
        (remove-overlays)
        (erase-buffer)
        (setq default-directory (expand-file-name root))
        (unless (eq 0 (apply #'process-file "python3" nil t nil
                             (expand-file-name ra/agent-review--hunks-script)
                             "show" "--raw" "--range" range hunk-ids))
          (error "%s" (string-trim (buffer-string))))
        (diff-mode)
        (setq counts (ra/agent-review--number-lines)
              left-margin-width (nth 2 counts)
              buffer-read-only t)
        (goto-char (point-min))))
    (when-let* ((window (display-buffer
                         buffer '((display-buffer-reuse-window
                                   ra/agent-review--reuse-window
                                   display-buffer-in-direction)
                                  ;; a side window cannot be split, so RET would land elsewhere
                                  (direction . rightmost)
                                  (window-width . 0.5)))))
      (set-window-margins window (nth 2 counts))
      (set-window-point window (point-min)))
    (format "%s (%d hunks, +%d -%d)"
            (buffer-name buffer) (length hunk-ids)
            (car counts) (cadr counts))))

(provide '+agent-vc)
;;; +agent-vc.el ends here
