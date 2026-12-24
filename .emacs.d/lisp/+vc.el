;;; +vc.el --- Controlling code versions inside Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is not part of GNU Emacs

;;; Commentary:

;;

;;; Code:

(elpaca transient
  (setopt transient-default-level 7)
  (ra/keymap-set transient-base-map
    "C-v" nil
    "C-M-v" nil))

(defconst ra/vc-fetch-max-age 300
  "Seconds `FETCH_HEAD' stays fresh; the same window as `git-fetch-maybe'.")

(defconst ra/vc-forge-pull-max-age 3600
  "Seconds since the last forge pull of a repository before pulling again.")

(defvar ra/vc-forge-last-pull (make-hash-table :test #'equal)
  "Map of repository toplevel to the `float-time' its last forge pull started.")

(defun ra/vc--fetch-due-p ()
  (let* ((fetch-head (magit-git-string "rev-parse" "--git-path" "FETCH_HEAD"))
         (attrs (and fetch-head (file-attributes (expand-file-name fetch-head)))))
    ;; A failed fetch still rewrites FETCH_HEAD, but empty.
    (or (null attrs)
        (zerop (file-attribute-size attrs))
        (> (float-time (time-since (file-attribute-modification-time attrs)))
           ra/vc-fetch-max-age))))

(defun ra/vc--forge-pull-due-p ()
  (let ((last (gethash (magit-toplevel) ra/vc-forge-last-pull)))
    (or (null last)
        (> (- (float-time) last) ra/vc-forge-pull-max-age))))

(defvar-local ra/vc--status-refresh-timer nil)
;; Re-visiting a status buffer re-runs its major mode, which kills locals.
(put 'ra/vc--status-refresh-timer 'permanent-local t)

(defun ra/vc-refresh-status-remotes (buffer)
  "Fetch all remotes and pull forge for BUFFER's repository, each if stale."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ra/vc--status-refresh-timer nil)
      (when (ra/vc--fetch-due-p)
        (magit-fetch-all nil))
      (when (and (ra/vc--forge-pull-due-p)
                 (forge-get-repository :tracked?))
        (puthash (magit-toplevel) (float-time) ra/vc-forge-last-pull)
        (forge--pull (forge-get-repository :tracked?))))))

(defun ra/vc-schedule-status-refresh ()
  "Schedule `ra/vc-refresh-status-remotes' for the current status buffer.
Runs from `magit-setup-buffer-hook', so on every visit but not on refreshes."
  ;; One pending timer per buffer: the async fetch has not rewritten FETCH_HEAD
  ;; yet, so a second timer would start a concurrent fetch.
  (when (and (derived-mode-p 'magit-status-mode)
             (not (memq ra/vc--status-refresh-timer timer-idle-list))
             (or (ra/vc--fetch-due-p) (ra/vc--forge-pull-due-p)))
    (setq ra/vc--status-refresh-timer
          (run-with-idle-timer 2 nil #'ra/vc-refresh-status-remotes (current-buffer)))))

(elpaca magit
  (setopt magit-prefer-remote-upstream t
          magit-branch-prefer-remote-upstream '("master" "develop" "production" "development" "staging" "dev" "main")
          magit-branch-adjust-remote-upstream-alist '(("origin/develop" . ("master" "main" "develop"))
                                                      ("origin/master" . ("master" "main"))
                                                      ("origin/main" . ("master" "main")))
          magit-revision-show-gravatars '("^Author:     " . "^Commit:     ")
          magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1
          auto-revert-buffer-list-filter #'magit-auto-revert-repository-buffer-p
          magit-diff-refine-hunk t
          magit-diff-fontify-hunk nil
          magit-commit-squash-confirm nil
          magit-process-apply-ansi-colors 'filter
          magit-module-sections-nested nil
          magit-clone-name-alist `(("\\`\\(?:github:\\|gh:\\)?\\([^:]+\\)\\'" "github.com" "github.user")
                                   ("\\`\\(?:gitlab:\\|gl:\\)\\([^:]+\\)\\'" "gitlab.com" "gitlab.user")
                                   ("\\`\\(?:sourcehut:\\|sh:\\)\\([^:]+\\)\\'" "git.sr.ht" "sourcehut.user")
                                   (,(rx bos (or "xendit:" "x:") (group (1+ (not (any ":")))) eos) "github.com" "xendit")))

  (ra/keymap-set project-prefix-map
    "m" #'magit-project-status)

  (with-eval-after-load 'ef-themes
    (ef-themes-with-colors
      (custom-theme-set-faces 'ef-cyprus
                              `(forge-pullreq-draft ((t (:foreground ,yellow-faint)))))))

  (with-eval-after-load 'magit
    (require 'forge)
    (add-hook 'magit-setup-buffer-hook #'ra/vc-schedule-status-refresh)
    (magit-add-section-hook 'magit-status-sections-hook
                            'magit-insert-modules
                            'magit-insert-unpulled-from-upstream
                            t))

  (define-advice magit-whitespace-disallowed (:override (&rest _) use-dash-instead)
    "Use `-' instead of beeping when space is not allowed"
    (insert "-"))

  (magit-wip-mode 1)

  (with-eval-after-load 'magit
    (transient-replace-suffix 'magit-branch 'magit-checkout
      '("b" "dwim" magit-branch-or-checkout))
    (transient-append-suffix 'magit-branch 'magit-branch-checkout
      '("y" "branch/revision" magit-checkout))
    (transient-append-suffix 'magit-fetch "-t"
      '("-u" "Unshallow repository" "--unshallow"))

    (ra/keymap-set magit-status-mode-map
      "M-RET" #'magit-diff-visit-file-other-window))

  ;; Taken from https://github.com/alphapapa/unpackaged.el#hydra
  (defhydra smerge-hydra
    (:color pink :hint nil :post (smerge-auto-leave))
    "
^Move^       ^Keep^               ^Diff^                 ^Other^
^^-----------^^-------------------^^---------------------^^-------
_n_ext       _b_ase               _<_: upper/base        _C_ombine
_p_rev       _u_pper              _=_: upper/lower       _r_esolve
^^           _l_ower              _>_: base/lower        _k_ill current
^^           _a_ll                _R_efine
^^           _RET_: current       _E_diff
"
    ("n" smerge-next)
    ("p" smerge-prev)
    ("b" smerge-keep-base)
    ("u" smerge-keep-upper)
    ("l" smerge-keep-lower)
    ("a" smerge-keep-all)
    ("RET" smerge-keep-current)
    ("\C-m" smerge-keep-current)
    ("<" smerge-diff-base-upper)
    ("=" smerge-diff-upper-lower)
    (">" smerge-diff-base-lower)
    ("R" smerge-refine)
    ("E" smerge-ediff)
    ("C" smerge-combine-with-next)
    ("r" smerge-resolve)
    ("k" smerge-kill-current)
    ("ZZ" (lambda ()
            (interactive)
            (save-buffer)
            (bury-buffer))
     "Save and bury buffer" :color blue)
    ("q" nil "cancel" :color blue)))

(require '+agent-vc)

(when (executable-find "delta")
  (elpaca magit-delta
    ;; (add-hook 'magit-mode-hook #'magit-delta-mode)
    (setopt magit-delta-hide-plus-minus-markers nil)))

(elpaca (magit-standup :host github :repo "function-artisans/magit-standup")
  (setopt magit-standup-repos '("~/projects/xendit")
          magit-standup-repos-max-depth 4
          magit-standup-link-package 'orgit))

(elpaca consult-git-log-grep
  (setopt consult-git-log-grep-open-function #'magit-show-commit))

(elpaca consult-gh
  (setopt consult-gh-show-preview t
          consult-gh-preview-key "M-t"
          consult-gh-repo-action #'consult-gh--repo-clone-action
          ;; consult-gh-default-interactive-command #'consult-gh-transient
          consult-gh-preview-major-mode nil
          consult-gh-group-dashboard-by :reason
          consult-gh-group-issues-by :repo
          consult-gh-group-prs-by :repo
          consult-gh-group-repos-by :user
          consult-gh-group-notifications-by :reason)
  (require 'consult-gh-transient))
(elpaca consult-gh-forge
  (with-eval-after-load 'consult-gh
    (consult-gh-forge-mode 1)))
(elpaca consult-gh-with-pr-review
  (with-eval-after-load 'consult-gh
    (consult-gh-with-pr-review-mode 1)))
(elpaca consult-gh-embark
  (with-eval-after-load 'consult-gh
    (consult-gh-embark-mode 1)))
(elpaca consult-gh-nerd-icons
  (with-eval-after-load 'consult-gh
    (consult-gh-nerd-icons-mode 1)))

(setopt ediff-window-setup-function 'ediff-setup-windows-plain
        ediff-split-window-function 'split-window-horizontally
        ediff-diff-options "-w"
        ediff-show-ancestor nil)

(defun ra/ediff-copy-both-to-C ()
  "`ediff' function to combine both on conflict merge.

Taken from: https://stackoverflow.com/a/29757750"
  (interactive)
  (ediff-copy-diff ediff-current-difference nil 'C nil
                   (concat
                    (ediff-get-region-contents ediff-current-difference 'A ediff-control-buffer)
                    (ediff-get-region-contents ediff-current-difference 'B ediff-control-buffer))))

(add-hook 'ediff-keymap-setup-hook (lambda ()
                                     (keymap-set ediff-mode-map
                                       "c" 'ra/ediff-copy-both-to-C)))

(add-hook 'ediff-startup-hook (lambda ()
                                (setopt ediff-long-help-message-merge "
p,DEL -previous diff |     | -vert/horiz split   |  x -copy buf X's region to C
n,SPC -next diff     |     h -highlighting       |  c -copy both region to C
    j -jump to diff  |     @ -auto-refinement    |  r -restore buf C's old diff
   gx -goto X's point|    ## -ignore whitespace  |  * -refine current region
  C-l -recenter      | #f/#h -focus/hide regions |  ! -update diff regions
  v/V -scroll up/dn  |     X -read-only in buf X |  + -combine diff regions
  </> -scroll lt/rt  |     m -wide display       | wx -save buf X
    ~ -swap variants |     s -shrink window C    | wd -save diff output
                     |  $$ -show clashes only    |  / -show/hide ancestor buff
                     |  $* -skip changed regions |  & -merge w/new default
")))

(elpaca magit-imerge)

(defun ra/forge-pull-github-notifications ()
  "Pull GitHub notifications from any buffer.
`forge-pull-notifications' takes the forge from the current buffer,
so it fails in a GitLab repository."
  (let ((default-directory "~/"))
    (condition-case err
        (progn
          (require 'forge)
          (forge--pull-notifications 'forge-github-repository "github.com"))
      (error (message "Pulling GitHub notifications failed: %s" (error-message-string err))))))

(defvar ra/forge-notifications-timer nil)
(elpaca forge
  (autoload #'forge-read-pullreq "forge")

  (defmacro ra/forge-custom-transient-commands (&optional inapt-if-not-pr append-to)
    "Custom transient commands for forge.
If INAPT-IF-NOT-PR is non-nil, then inapt the command if not in a pull request.
APPEND-TO is for stating which transient to be appended. Needed for cusotm value per transient."
    `["Custom Commands"
      ,@(remq
         nil
         `((";r" "Code Review" ra/review-forge-pr
            :transient transient--do-exit
            :inapt-if ,(##and inapt-if-not-pr (not (forge-current-pullreq))))
           (";c" "Checkout and Code Review" ra/checkout-and-review-forge-pr
            :transient transient--do-exit
            :inapt-if ,(##and inapt-if-not-pr (not (forge-current-pullreq))))
           ,(when (eq (eval append-to) 'topic-menu)
              '(";m" "Copy Dashboard PR Message" ra/dashboard-copy-mr-message
                :transient transient--do-exit
                :if-not (##not (forge-current-pullreq))))))])

  (with-eval-after-load 'forge-commands
    (transient-append-suffix 'forge-dispatch [0 -1] (ra/forge-custom-transient-commands))
    (transient-append-suffix 'forge-dispatch 'forge-merge
      `("/ k" "mark completed as done" forge-mark-completed-topics-as-done
        :if-not (##or (equal (forge-current-topic-type) 'topic)
                      (forge-current-topic)))))
  (with-eval-after-load 'forge-topic
    (transient-append-suffix 'forge-topic-menu [1 -1] (ra/forge-custom-transient-commands t 'topic-menu))
    (transient-append-suffix 'forge-topic-menu 'forge-request-changes
      `("/k" "mark completed as done" forge-mark-completed-topics-as-done
        :inapt-if (##or (equal (forge-current-topic-type) 'topic)
                        (forge-current-topic)))))

  ;; TODO probably upstream this?
  (defun ra/forge-post-eldoc-function (callback)
    "use `bug-reference--url-at-point' to display the bug url at point"
    (if-let* ((topic (forge-topic-at-point))
              (title (oref topic title))
              (num (oref topic number)))
      (format "%s %s"
              (propertize (format "#%s:" num) 'face 'bold)
              title)
      (bug-reference--url-at-point)))

  (defun ra/forge-post-setup ()
    "extra setup for `forge-post-mode'"
    (add-hook 'eldoc-documentation-functions #'ra/forge-post-eldoc-function nil t))

  (add-hook 'forge-post-mode-hook #'ra/forge-post-setup)

  (with-eval-after-load 'forge-core
    (push '("git.datacandy.com"               ; GITHOST
            "git.datacandy.com/api/v4"        ; APIHOST
            "git.datacandy.com"               ; WEBHOST and INSTANCE-ID
            forge-gitlab-repository)    ; CLASS
          forge-alist))

  (when (timerp ra/forge-notifications-timer)
    (cancel-timer ra/forge-notifications-timer))
  (setq ra/forge-notifications-timer
        (run-with-timer 3600 3600 #'ra/forge-pull-github-notifications)))

(elpaca orgit)
(elpaca orgit-forge)

(defun ra/diff-yank (beg end &optional with-marks)
  "yank diff but without the marks.
\\[universal-arguments] to use default yank"
  (interactive "r\nP")
  (let ((diff (buffer-substring-no-properties beg end)))
    (unless with-marks
      (setq diff (replace-regexp-in-string (rx bol "+") " " diff)))
    (kill-new diff)
    (setq deactivate-mark t)
    (when (called-interactively-p 'interactive)
      (indicate-copied-region))))

(with-eval-after-load 'diff-mode
  (ra/keymap-set diff-mode-shared-map
    "o" nil)
  (ra/keymap-set diff-mode-map
    "M-w" #'ra/diff-yank))

(elpaca agitate
  (add-hook 'diff-mode-hook #'agitate-diff-enable-outline-minor-mode)
  (advice-add #'vc-git-push :override #'agitate-vc-git-push-prompt-for-remote)
  (agitate-log-edit-informative-mode 1))

(elpaca diff-hl
  (with-eval-after-load 'diff-hl
    (ra/keymap-set diff-hl-mode-map
      "C-x v '" 'diff-hl-set-reference-rev))
  (global-diff-hl-mode 1))

(elpaca magit-todos
  (with-eval-after-load 'magit
    (magit-todos-mode 1)))

(elpaca git-timemachine)

(elpaca browse-at-remote)

(setopt vc-handled-backends '(Git))

(elpaca (closql :depth nil))

(elpaca (pr-review :host github :repo "blahgeek/emacs-pr-review")
  (with-eval-after-load 'pr-review
    (ra/keymap-set pr-review-mode-map
      "C-<return>" #'magit-diff-visit-file
      "C-c C-w" (cmd! (let ((url (alist-get 'url pr-review--pr-info)))
                        (kill-new url)
                        (message "Copied \"%s\"" url))))

    (defun ra/pr-review-revert-buffer-function (&optional _ignore-auto noconfirm)
      "revert buffer will try to run `pr-review-refresh'"
      (when (or noconfirm
                (y-or-n-p "Refresh PR?"))
        (pr-review-refresh)))
    (add-to-list 'pr-review-mode-hook (##setq-local revert-buffer-function #'ra/pr-review-revert-buffer-function))))

(defun ra/checkout-and-review-forge-pr (&optional pullreq)
  "Checkout using `forge-checkout-pullreq' and immediately start `pr-review' session."
  (interactive (list (or (forge-current-pullreq)
                         (forge-get-pullreq (forge-read-pullreq "Review pull-request: ")))))
  (let ((my-pr-p (or (string= (oref pullreq :author) "rickyson96")
                     (and (slot-exists-p pullreq :assignees)
                          (member (oref pullreq :assignees) "rickyson96")))))
    (magit-fetch-all-no-prune)
    (if my-pr-p
        (forge-checkout-pullreq pullreq)
      (magit-checkout (forge--pullreq-ref pullreq)))
    (diff-hl-set-reference-rev (oref pullreq :base-rev))
    (pr-review (forge-get-url pullreq))))

(defun ra/review-forge-pr (&optional pullreq)
  "Start `pr-review' with PULLREQ url."
  (interactive (list (or (forge-current-pullreq)
                         (forge-get-pullreq (forge-read-pullreq "Review pull-request: ")))))
  (pr-review (forge-get-url pullreq)))

;; HACK add clipboard copied url for pr-review consideration
(define-advice pr-review--find-url-in-buffer (:filter-return (result &rest _) consider-clipboard)
  "Consider clipboard url when finding url in buffer, in case it can't find
any"
  (or result
      (ignore-errors (current-kill 0 'do-not-move))))

(defun ra/pr-review-checkout ()
  "Checkout the branch of the current PR in `pr-review' buffer."
  (interactive)
  (cl-destructuring-bind (_ repo pr-num) pr-review--pr-path
    (if-let* ((dir (f-base (f-parent (magit-gitdir))))
              (_ (string= repo dir))
              (pullreq (forge-get-pullreq pr-num)))
        (forge-checkout-pullreq pullreq)
      (user-error "Not in the right repository"))))

(elpaca (emsg-blame :host github :repo "ISouthRain/emsg-blame")
  (setopt emsg-blame-background t))

(elpaca (dumb-diff :repo "~/opensource/dumb-diff"))

(defun ra/dumb-diff-text (t1 t2)
  "Diff T1 and T2 using `dumb-diff'"
  (interactive (list (read-string "String 1: ")
                     (read-string "String 2: ")))
  (require 'dumb-diff)
  (seq-do (##with-current-buffer (get-buffer-create (car %))
             (erase-buffer)
             (insert (cdr %)))
           `((,dumb-diff-buf1-name . ,t1)
             (,dumb-diff-buf2-name . ,t2)))
  (dumb-diff))

(elpaca diffview)

(defun ra/get-jira-url (&optional write-to-buffer)
  "gobit: copy formatted slack message to inform created mr"
  (interactive "p")
  (let* ((branch (magit-get-current-branch))
         (jira-regex (rx (zero-or-more nonl) (group "crypto-" (zero-or-more digit)) (zero-or-more nonl)))
         (jira-issue-match (string-match jira-regex branch))
         (jira-issue (match-string 1 branch))
         (jira-link (format "https://stockbit.atlassian.net/browse/%s" jira-issue)))
    (when write-to-buffer
      (insert jira-link))
    jira-link))

(defun ra/dashboard-copy-mr-message (target)
  "XDA: copy formatted slack message to inform created mr"
  (interactive (list (completing-read-multiple "Target: "
                                               '("xda-dashboard-platform"
                                                 "xda-accounts-and-xenplatform"
                                                 "xda-customer-lifecycle-and-kyc"
                                                 "xda-channel-approval-and-activations"))))
  (if-let ((pr (or (forge-post-at-point)
                   (forge-current-topic)
                   'pr-review))
           (url (if (eq pr 'pr-review)
                    (alist-get 'url pr-review--pr-info)
                  (forge-get-url pr)))
           (msg (format "**[PR Review]**\nhi @%s\nplease help review this pr: %s\nthanks! :thankyou:" (string-join target) url)))
      (kill-new msg)
    (message "fail to copy mr message")))

(provide '+vc)
;;; +vc.el ends here
