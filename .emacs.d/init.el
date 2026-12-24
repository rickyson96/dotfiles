;;; init.el --- The coded emacs configuration        -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <ricky.anderson2696@gmail.com>
;; Maintainer: Ricky Anderson <ricky.anderson2696@gmail.com>
;; Created: July 31, 2023
;; Keywords: local
;; Package-Requires: ((emacs "29.0"))

;; This file is not part of GNU Emacs

;;; Commentary:

;; This configurations mostly influenced by my experience with
;; configuring wasteland emacs, and few others:
;;  - doom-emacs: https://github.com/doomemacs/doomemacs
;;  - case duckworth: https://git.acdw.net/emacs/
;;  - system crafters youtube: https://youtube.com/@SystemCrafters

;; The last bankcruptcy is because I lost my site-lisp files.

;; Bankruptcy: 3

;;; Code:

(setopt gc-cons-threshold (* 2000 1000 1000)) ; 2GB gc-cons
(setq gc-cons-percentage 0.8)

;; Add our `lisp' folder to load-path so that emacs can search them.
(add-to-list 'load-path (locate-user-emacs-file "lisp"))

(defmacro ra/with-eval-after-load-files (files &rest body)
  "Run BODY after FILES are loaded."
  (declare (indent 1) (debug (form def-body)))
  (if-let ((file (cadr files))) ; escape '(x x) on macro which translates to (quote ((x x))) to (x x)
      `(with-eval-after-load ,(macroexp-quote (car file))
         (ra/with-eval-after-load-files ,(macroexp-quote (cdr file)) ,@body))
    (macroexp-progn body)))

(require '+elpaca)

(setopt delete-old-versions t
        version-control t)
(elpaca no-littering
  (require 'no-littering)
  (no-littering-theme-backups) ; setup no littering to theme backups variables
  (with-eval-after-load 'recentf
    (add-to-list 'recentf-exclude
                 (recentf-expand-file-name no-littering-var-directory))
    (add-to-list 'recentf-exclude
                 (recentf-expand-file-name no-littering-etc-directory))))

(elpaca org)
(elpaca compat)

;; load exec-path-from-shell before configuration, so that our config
;; can rely on newly setup PATH. Some package also depends on
;; environment variable like `lsp-mode'
(elpaca exec-path-from-shell
  (setopt exec-path-from-shell-arguments '("-l"))
  (when (daemonp)
    (require 'exec-path-from-shell)
    (dolist (var '("PATH"
                   "SSH_AUTH_SOCK"
                   "SSH_AGENT_PID"
                   "LANG"
                   "LC_ALL"
                   "LSP_USE_PLISTS"
                   "DISPLAY"
                   "WAYLAND_DISPLAY"
                   "RIPGREP_CONFIG_PATH"
                   "DOCKER_HOST"
                   "GUILE_LOAD_PATH"
                   "PI_SAVE_CONVERSATION_DIR"))
      (add-to-list 'exec-path-from-shell-variables var))

    (exec-path-from-shell-initialize))

  (unless (getenv "WAYLAND_DISPLAY")
    (setenv "WAYLAND_DISPLAY" "wayland-1")))

;; Not the llama you know
(elpaca llama
  (llama-fontify-mode +1))

(elpaca s)
(elpaca f)
(elpaca dash)
(elpaca uuidgen
  (autoload 'uuidgen "uuidgen")
  (autoload 'uuidgen-4 "uuidgen")

  (defun ra/insert-uuid ()
    "insert uuid to buffer using `uuidgen'"
    (interactive)
    (insert (uuidgen-4))))

;; we need to wait for `no-littering' to install so that further
;; installation can conform to the no-littering directories
(elpaca-wait)

(defmacro ra/configure-frame (name &rest body)
  "Macro for creating hook function for frame related configurations, which will not function
correctly when being run directly on startup.
This macro will add the corresponding hooks and then remove them on startup.

See https://emacs.stackexchange.com/questions/59791/font-and-frame-configuration-in-daemon-mode"
  (declare (indent defun))
  (macroexp-progn
   (mapcan (lambda (hook) (let ((name (intern (format "%s@%s" name hook))))
                            `((defun ,name (&rest _) ,@body
                                     (remove-hook ',hook #',name))
                              (add-hook ',hook #',name))))
           '(elpaca-after-init-hook server-after-make-frame-hook))))

(require '+defaults)

(elpaca xr)
(defun ra/xri (&optional string arg)
  "Interactively run `xr'. Used to check regexp at point.
ARG or \[universal-argument] for inserting the result to buffer."
  (interactive (list (if (use-region-p)
                         (buffer-substring-no-properties (use-region-beginning) (use-region-end))
                       (thing-at-point 'string t))
                     current-prefix-arg))
  (let ((result (xr (read-string "Regexp string: " string) 'verbose)))
    (if arg
        (let ((beg (or (use-region-beginning) (car (bounds-of-thing-at-point 'string))))
              (end (or (use-region-end) (cdr (bounds-of-thing-at-point 'string)))))
          (delete-region beg end)
          (insert (format "%S" result)))
      (prin1 result))))

(elpaca pcre2el)
(elpaca 0xc)
(elpaca el-patch)
(elpaca hmac
  (autoload 'hmac "hmac"))
(defun ra/hex-encode-string (string)
  "Hex encode STRING"
  (mapconcat (## format "%x" %) string))

(defun ra/keymap-set (keymap &rest pairs)
  "Bind multiple pairs of KEY/DEFINITION to KEYMAP using `keymap-set'.

\(fn KEYMAP [KEY DEFINITION]...)"
  (declare (indent defun))
  (unless (zerop (mod (length pairs) 2))
    (error "PAIRS must be pair of KEY/DEFINITION"))
  (if (and (not (keymapp keymap)) (seqp keymap))
      (seq-map (##apply #'ra/keymap-set %1 pairs) keymap)
    (let ((parsed-keymap (if (keymapp keymap)
                             keymap
                           (symbol-value keymap))))
      (seq-map (##keymap-set parsed-keymap (car %1) (cadr %1))
               (seq-split pairs 2)))))

(defmacro ra/cmd (&rest body)
  "Shorthand for (lambda () (interactive) ,@body)

Taken from https://github.com/doomemacs/doomemacs/blob/844a82c4a0cacbb5a1aa558c88675ba1a9ee80a3/lisp/doom-lib.el#L521"
  (declare (doc-string 1) (pure t) (side-effect-free t))
  `(lambda (&rest _) (interactive) ,@body))
(make-obsolete #'ra/cmd #'\#\# "23-06-2025")

(defalias 'cmd! #'ra/cmd
  "Aliases for `ra/cmd'. Enables short cmd! command inspired from doomemacs.
It's so that if ! is not emacs-lisp friendly anymore, we can just swap for the namespaced variant.

Use `cmd!!' instead.")
(make-obsolete #'cmd! #'cmd!! "23-06-2025")

(defmacro ra/cmd-2 (fn-or-interactive-spec &rest body)
  "Shorthand for (lambda () (interactive) ,@body)

Taken from https://github.com/doomemacs/doomemacs/blob/844a82c4a0cacbb5a1aa558c88675ba1a9ee80a3/lisp/doom-lib.el#L521
Improved with `llama' like syntax.

Previous usage: (ra/cmd (foo 1 2))
New usage: (ra/cmd-2 foo 1 2)
"
  (declare (pure t) (side-effect-free t))
  (let* ((interactive-spec (when (stringp fn-or-interactive-spec) fn-or-interactive-spec))
         (fn-and-body (if (stringp fn-or-interactive-spec)
                          `(,@body)
                        `(,fn-or-interactive-spec ,@body)))
         (orig (macroexpand-1 (macroexpand-1 `(## ,@fn-and-body)))))
    (nconc (butlast orig 1)
           (list `(interactive ,interactive-spec))
           (last orig))))

(defalias 'cmd!! #'ra/cmd-2
  "Aliases for `ra/cmd-2'. Enables short cmd!! command inspired from doomemacs.
It's so that if ! is not emacs-lisp friendly anymore, we can just swap for the namespaced variant.")

(defun ra/fbound-and-true-p (fn &rest args)
  "Return the result of FN called with ARGS."
  (and (fboundp fn) (apply fn args)))

(elpaca (define-repeat-map :repo "https://tildegit.org/acdw/define-repeat-map.el"))

(require '+ui)

(setopt bookmark-save-flag 1) ; auto save bookmark

;; (require '+project)
(setopt project-vc-extra-root-markers '(".project"))

(defun ra/magit-clone-tabspaces-auto-switch ()
  "Autoatically setup tabspaces project when cloning a repository with `magit-clone'."
  (let ((tabspaces-project-switch-commands #'ignore)
        (project--list (append `(,default-directory) 'project--list))))
  (tabspaces-open-or-create-project-and-workspace default-directory))
(with-eval-after-load 'magit
  (add-hook 'magit-post-clone-hook #'ra/magit-clone-tabspaces-auto-switch))

;; (defun ra/project-switch-dired-and-run-command)

(defun ra/consult-gh-clone-tabspaces-auto-switch (dir)
  "Autoatically setup tabspaces project when cloning a repository with `consult-gh'."
  (let ((tabspaces-project-switch-commands #'magit-status)
        (project--list (append dir 'project--list))))
  (tabspaces-open-or-create-project-and-workspace dir))
(with-eval-after-load 'consult-gh
  (add-hook 'consult-gh-repo-post-clone-hook #'ra/consult-gh-clone-tabspaces-auto-switch))

(require '+window)

(elpaca tabspaces
  (setopt tabspaces-use-filtered-buffers-as-default t
          tabspaces-keymap-prefix "C-c t"
          tab-bar-show nil
          tabspaces-initialize-project-with-todo nil)

  (tabspaces-mode 1)

  (ra/keymap-set tabspaces-mode-map
    "<remap> <project-switch-project>" #'tabspaces-open-or-create-project-and-workspace)

  (add-to-list 'tabspaces-project-switch-commands '(magit-project-status "Magit"))

  (with-eval-after-load 'marginalia
    (add-to-list 'marginalia-command-categories '(tabspaces-switch-or-create-workspace . tab)))

  ;; Filter Buffers for Consult-Buffer
  ;; Taken from https://github.com/mclear-tools/tabspaces

  (with-eval-after-load 'consult
    ;; hide full buffer list (still available with "b" prefix)
    (consult-customize consult-source-buffer :hidden t :default nil)
    ;; set consult-workspace buffer list
    (defvar consult--source-workspace
      (list :name     "Workspace Buffers"
            :narrow   ?w
            :history  'buffer-name-history
            :category 'buffer
            :state    #'consult--buffer-state
            :default  t
            :items    (lambda () (consult--buffer-query
                                  :predicate #'tabspaces--local-buffer-p
                                  :sort 'visibility
                                  :as #'buffer-name)))

      "Set workspace buffer list for consult-buffer.")
    (add-to-list 'consult-buffer-sources 'consult--source-workspace)))

(with-eval-after-load 'denote
  (setopt ibuffer-saved-filter-groups
	    `(("default"
           ("pilish" (name . ,(rx bos "*pilish" (1+ nonl) eos)))
           ("ghostel" (mode . ghostel-mode))
           ("verb results" (name . ,(rx bos "*HTTP " (1+ nonl) "*")))
		   ("dired" (mode . dired-mode))
		   ("magit" (name . "^magit"))
           ("org" (and (mode . org-mode)
                       (not (directory . ,denote-directory))))
		   ("planner" (or (name . "^\\*Calendar\\*$")
				          (name . "^\\*Org Agenda\\*")
                          (name . "^\\*Org Time Grid\\*")))
           ("emacs" (or (name . "^\\*scratch\\*$")
			            (name . "^\\*Messages\\*$")
                        (name . "^\\*Warnings\\*$")))
           ("helpful" (mode . helpful-mode))
           ("dotfiles" (directory . ,(expand-file-name "~/.dotfiles/")))
           ("project" (directory . ,(expand-file-name "~/projects/")))
           ("denote" (directory . ,denote-directory)))
          ("projection"))
        ibuffer-auto-mode t))

(add-hook 'ibuffer-hook
	      (##ibuffer-switch-to-saved-filter-groups "default"))

(autoload #'projection-ibuffer--filter-groups "projection-ibuffer")
(add-hook 'ibuffer-hook (##setf (cdr (assoc "projection" ibuffer-saved-filter-groups))
                                (projection-ibuffer--filter-groups)))

;; TODO setup this
(elpaca ibuffer-project)

(elpaca imenu-list)

(elpaca (treesit-fold :host github :repo "emacs-tree-sitter/treesit-fold")
  (global-treesit-fold-mode 1)
  (treesit-fold-line-comment-mode 1)
  (setopt treesit-fold-line-count-show t)

  (with-eval-after-load 'treesit-fold
    (add-to-list 'treesit-fold-range-alist '(jtsx-tsx-mode (export_clause . treesit-fold-range-seq)
			                                               (statement_block . treesit-fold-range-seq)
			                                               (object . treesit-fold-range-seq)
			                                               (array . treesit-fold-range-seq)
			                                               (comment . treesit-fold-range-c-like-comment)
			                                               (class_body . treesit-fold-range-seq)
			                                               (enum_body . treesit-fold-range-seq)
			                                               (named_imports . treesit-fold-range-seq)
			                                               (object_type . treesit-fold-range-seq))))

  (define-advice jtsx-jsx-electric-closing-element (:around (fn &rest _) fix-sp-extra-close)
    "Fix extra `>' caused by smartparens"
    (when (and (= (prefix-numeric-value current-prefix-arg) 1)
               (= (char-after) ?>)
      (delete-forward-char 1)))
    (funcall fn (prefix-numeric-value current-prefix-arg)))

  (ra/keymap-set (current-global-map)
    "M-z" nil
    "M-z z" #'treesit-fold-toggle
    "M-z M-z" #'treesit-fold-toggle
    "M-z c" #'treesit-fold-close
    "M-z o" #'treesit-fold-open
    "M-z C" #'treesit-fold-close-all
    "M-z O" #'treesit-fold-open-recursively
    "M-z k" #'treesit-fold-open-all))

(elpaca (treesitter-context :host github :repo "zbelial/treesitter-context.el")
  (with-eval-after-load 'ef-themes
    (ef-themes-with-colors
      (setopt treesitter-context-idle-time 1.0
              treesitter-context-frame-min-width 10
              treesitter-context-frame-min-height 1
              treesitter-context-background-color bg-main
              treesitter-context-border-color cyan-faint))))

(defun ra/topsy-beginning-of-defun ()
  "Same with `topsy--beginning-of-defun' but return empty string if it's the same with top buffer.
The goal is to not display any header if it's in the visible portion of the buffer"
  (when (> (window-start) 1)
    (save-excursion
      (goto-char (window-start))
      (let ((current-substr (buffer-substring (point) (pos-eol))))
        (beginning-of-defun)
        (font-lock-ensure (point) (pos-eol))
        (let ((beginning-defun-substr (buffer-substring (point) (pos-eol))))
          (if (string= current-substr beginning-defun-substr)
              ""
            beginning-defun-substr))))))

(elpaca topsy
  (mapc (##add-hook % #'topsy-mode)
        '(prog-mode-hook magit-section-mode-hook))

  (with-eval-after-load 'topsy
    (setf (alist-get 'emacs-lisp-mode topsy-mode-functions) #'ra/topsy-beginning-of-defun
          (alist-get nil topsy-mode-functions) #'ra/topsy-beginning-of-defun)))

(require '+completion)

(require '+ai)

(require '+intellisense)

(require '+edit)

;; Remote development
(setopt tramp-default-remote-shell "/bin/bash"
        enable-remote-dir-locals t
        remote-file-name-inhibit-locks nil
        remote-file-name-inhibit-cache 60
        tramp-ssh-controlmaster-options "")

(with-eval-after-load 'tramp
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  (add-to-list 'tramp-connection-properties '("/sshx:" "remote-shell" "/usr/bin/bash"))
  (add-to-list 'tramp-methods '("sshbash"
                                (tramp-login-program "ssh")
                                (tramp-login-args
                                 (("-l" "%u")
                                  ("-p" "%p")
                                  ("%c")
                                  ("-e" "none")
                                  ("%h")))
                                (tramp-async-args
                                 (("-q")))
                                (tramp-direct-async t)
                                (tramp-remote-shell "/bin/bash")
                                (tramp-remote-shell-login
                                 ("-l"))
                                (tramp-remote-shell-args
                                 ("-c")))))
;; (with-eval-after-load 'eat
;; (add-to-list 'eat-tramp-shells '("ssh" . "/bin/bash")))

;; Download file using emacs
;; (defun ra/download-file ()
;;   ""
;;   (interactive (let ((the-file-url (read-string "Test: ")))
;;               (read-string "Test2: " nil nil (parse the-file-url)))))

;; View mode
;; Enable view-mode on read-only buffer
(setopt view-read-only t)

;; (electric-pair-mode 1)
;; (show-paren-mode 1)
(elpaca smartparens
  (smartparens-global-mode 1)
  ;; still debating this between show-paren-mode
  (show-smartparens-global-mode 1)
  (setopt sp-highlight-pair-overlay nil
          sp-highlight-wrap-overlay nil
          sp-highlight-wrap-tag-overlay nil
          ;; Value taken from doomemacs
          sp-max-pair-length 10
          sp-max-prefix-length 100)

  (with-eval-after-load 'smartparens
    (require 'smartparens-config)

    ;; Snatched from doomemacs, remove harmless message
    (dolist (key '(:unmatched-expression :no-matching-tag))
      (setf (alist-get key sp-message-alist) nil))

    (add-hook 'eval-expression-minibuffer-setup-hook (defun ra/smartparens-eval-expression ()
                                                       "Enable smartparens in minibuffer"
                                                       (when smartparens-global-mode
                                                         (smartparens-mode 1))))

    ;; Disable pairs that don't work well with lisp on minibuffer
    (sp-local-pair '(minibuffer-mode minibuffer-inactive-mode) "'" nil :actions nil)
    (sp-local-pair '(minibuffer-mode minibuffer-inactive-mode) "`" nil :actions nil)))


(elpaca outshine
  (setopt outline-minor-mode-prefix "\C-c o"))

(when (executable-find "asdf")
  (elpaca (asdf :host github :repo "tabfugnic/asdf.el")
    (require 'asdf)
    (asdf-enable)))

(with-eval-after-load 're-builder
  (setopt reb-re-syntax 'string))

(elpaca casual-suite
  (with-eval-after-load 're-builder
    (ra/keymap-set reb-mode-map "M-r" #'casual-re-builder-tmenu)
    (ra/keymap-set reb-lisp-mode-map "M-r" #'casual-re-builder-tmenu))

  (add-hook 'calc-start-hook (defun ra/setup-calc-map ()
                               "Setup `calc-mode-map' on hook so that it doesn't get overwritten."
                               (ra/keymap-set calc-mode-map "C-o" #'casual-calc-tmenu)))

  (with-eval-after-load 'org-agenda
    (ra/keymap-set org-agenda-mode-map "C-o" #'casual-agenda-tmenu)))

(elpaca kurecolor
  (defun ra/kurecolor-hex-to-rgb ()
    "Hex `rgb' color at point or region to `rgb' color (float)."
    (interactive)
    (kurecolor-replace-current (##cl-destructuring-bind (r g b)
       (kurecolor-hex-to-rgb %1)
     (format "%f, %f, %f" r g b)))))

(elpaca colorful-mode
  (setopt colorful-use-prefix nil
          colorful-extra-color-keyword-functions '(colorful-add-hex-colors
                                                   (emacs-lisp-mode . colorful-add-color-names)
                                                   ((html-mode css-mode css-ts-mode) colorful-add-css-variables-colors
                                                    colorful-add-rgb-colors colorful-add-hsl-colors
                                                    colorful-add-oklab-oklch-colors colorful-add-color-names)
                                                   (latex-mode . colorful-add-latex-colors))))

(setopt isearch-lazy-count t
        isearch-repeat-on-direction-change t
        isearch-allow-motion t
        isearch-allow-scroll 'unlimited
        isearch-motion-changes-direction t
        isearch-wrap-pause 'no-ding
        isearch-yank-on-move nil
        search-exit-option t)

;; See https://karthinks.com/software/avy-can-do-anything
(defun ra/isearch-forward-other-window (prefix)
  "Function to isearch-forward in other-window."
  (interactive "P")
  (unless (one-window-p)
    (save-excursion
      (let ((next (if prefix -1 1)))
        (other-window next)
        (isearch-forward)
        (other-window (- next))))))

(defun ra/isearch-backward-other-window (prefix)
  "Function to isearch-backward in other-window."
  (interactive "P")
  (unless (one-window-p)
    (save-excursion
      (let ((next (if prefix 1 -1)))
        (other-window next)
        (isearch-backward)
        (other-window (- next))))))

(ra/keymap-set (current-global-map)
  "C-M-s" #'ra/isearch-forward-other-window
  "C-M-r" #'ra/isearch-backward-other-window)

(elpaca avy
  (ra/keymap-set (current-global-map)
    "C-z" #'avy-goto-char-timer)
  (ra/keymap-set isearch-mode-map
    "C-z" #'avy-isearch)

  ;; See https://karthinks.com/software/avy-can-do-anything
  (defun ra/avy-action-kill-whole-line (pt)
    "Avy action to kill whole line at PT."
    (save-excursion
      (goto-char pt)
      (kill-whole-line))
    (message "Killed: %s" (current-kill 0))
    (select-window (cdr (ring-ref avy-ring 0)))
    t)

  (defun ra/avy-action-copy-whole-line (pt)
    "Avy action to copy whole line at PT."
    (save-excursion
      (goto-char pt)
      (cl-destructuring-bind (start . end)
          (bounds-of-thing-at-point 'line)
        (copy-region-as-kill start end)))
    (select-window
     (cdr
      (ring-ref avy-ring 0)))
    t)

  (defun ra/avy-action-yank-whole-line (pt)
    "Avy action to yank whole line at PT."
    (ra/avy-action-copy-whole-line pt)
    (save-excursion (yank))
    t)

  (defun ra/avy-action-teleport-whole-line (pt)
    "Avy action to teleport or transpose whole line from PT."
    (ra/avy-action-kill-whole-line pt)
    (save-excursion (yank)) t)

  (defun ra/avy-action-mark-to-char (pt)
    "Avy action to mark from `point' to PT."
    (activate-mark)
    (goto-char pt))

  (defun ra/avy-action-embark (pt)
    "Avy action to run `embark-act' on PT."
    (goto-char pt)
    (embark-act))

  (defun ra/avy-action-embark-dwim (pt)
    "Avy action to run `embark-dwim' on PT."
    (goto-char pt)
    (embark-dwim))

  (defun ra/avy-action-kill-whole-line-and-move (pt)
    "Avy action to kill whole line at PT and then move to that line."
    (goto-char pt)
    (kill-whole-line)
    (point))

  (setopt avy-keys '(?u ?e ?o ?a ?p ?g ?h ?n ?s)
          avy-single-candidate-jump nil
          avy-dispatch-alist '((?c . avy-action-kill-move)
                               (?C . ra/avy-action-kill-whole-line-and-move)
                               (?k . avy-action-kill-stay)
                               (?K . ra/avy-action-kill-whole-line)
                               (?w . avy-action-copy)
                               (?W . ra/avy-action-copy-whole-line)
                               (?y . avy-action-yank)
                               (?Y . ra/avy-action-yank-whole-line)
                               (?t . avy-action-teleport)
                               (?T . ra/avy-action-teleport-whole-line)
                               (?m . avy-action-mark)
                               (?  . ra/avy-action-mark-to-char)
                               (?. . ra/avy-action-embark)
                               (?, . ra/avy-action-embark-dwim)
                               (?i . avy-action-ispell)
                               (?z . avy-action-zap-to-char))))

(elpaca clipetty
  (global-clipetty-mode))

(setopt which-key-show-early-on-C-h t
        which-key-idle-secondary-delay 0.01)
(which-key-mode 0)

(elpaca hydra)

(defun ra/string-inflection-capital-kebab (str)
  "FooBar => Foo-Bar"
  (setq str ()))
(elpaca string-inflection
  (with-eval-after-load 'embark
    (keymap-set embark-identifier-map "~" #'ra/transient-string-inflection))
  (require 'transient)

  (transient-define-prefix ra/transient-string-inflection ()
    "Transient menu for running string-inflection"
    ["String Inflection"
     [("s" "snake_case" string-inflection-underscore)
      ("k" "kebab-case" string-inflection-kebab-case)]
     [("p" "PascalCase" string-inflection-camelcase)
      ("c" "camelCase" string-inflection-lower-camelcase)]
     [("u" "UPPER_SNAKE_CASE" string-inflection-upcase)
      ("m" "Capital_Mix_Case" string-inflection-capital-snake-case)]]
    (interactive)
    (require 'string-inflection)
    (transient-setup 'ra/transient-string-inflection)))

(elpaca multi-line
  (defvar ra/multi-line-highlighting nil
    "Saves the state of `multi-line-highlight-current-candidates'")
  (define-advice multi-line-highlight-current-candidate (:after (&rest _) setq-highlight-var)
    "Set `ra/multi-line-highlighting' variable so that we know if it's currently active or not"
    (setq ra/multi-line-highlighting t))
  (define-advice multi-line-clear-highlights (:after (&rest _) setq-highlight-var)
    "Set `ra/multi-line-highlighting' variable so that we know if it's currently active or not"
    (setq ra/multi-line-highlighting nil)) (add-hook 'ra/keyboard-quit-hook #'multi-line-clear-highlights))

;; (elpaca (envrc :host github :repo "purcell/envrc")
;;   (setopt envrc-remote t)
;;   (envrc-global-mode 1))

(defun ra/mise-update-current-buffer (&optional cache)
  "Run `mise-update-buffer' on current buffer. Use \\[universal-argument] to force update cache."
  (interactive "P")
  (when cache
    (clrhash mise--cache))
  (mise-update-buffer (buffer-name (current-buffer))))

(elpaca mise
  (setopt mise-auto-propagate-commands '(shell-command-to-string
                                         process-lines
                                         async-shell-command
                                         org-babel-eval
                                         shell-command+
                                         dwim-shell-command
                                         apheleia-format-buffer
                                         magit-process-file))

  ;; Shells get this from mise's hook; without it every call from Emacs
  ;; misses env_cache and re-runs `gh auth token' (~0.3s) from project mise.toml
  ;; default value: `mise--call' ignores buffer-local `process-environment'
  (setq-default process-environment
                (cons (concat "__MISE_ENV_CACHE_KEY="
                              (base64-encode-string
                               (apply #'unibyte-string
                                      (cl-loop repeat 32 collect (random 256)))
                               t))
                      (default-value 'process-environment)))

  (global-mise-mode 1))

(elpaca makefile-executor)

(elpaca num3-mode
  (custom-set-faces '(num3-face-even ((t :underline t)))
                    '(num3-face-odd ((t :underline nil))))
  (add-hook 'calc-start-hook #'num3-mode))

(require '+vc)

(setopt tramp-histfile-override nil
        tramp-default-method "ssh"
        tramp-verbose 0)

(elpaca helpful
  (ra/keymap-set (current-global-map)
    "<remap> <describe-function>" #'helpful-callable
    "<remap> <describe-variable>" #'helpful-variable
    "<remap> <describe-key>" #'helpful-key
    "<remap> <describe-command>" #'helpful-command
    "<remap> <describe-symbol>" #'helpful-symbol))

(elpaca info-colors
  (add-hook 'Info-selection-hook #'info-colors-fontify-node))

(elpaca elisp-demos
  (advice-add 'helpful-update :after #'elisp-demos-advice-helpful-update))

(require '+lang)

(elpaca (mediator :host github :repo "dalanicolai/mediator")
  (with-eval-after-load 'embark
    (ra/keymap-set embark-file-map
      "O" #'mediator-open-file)))

;; Shell-command extensions
(elpaca shell-command+
  ;; TODO add directory changing for C-u on shell-command+
  ;; TODO integrate `shell-command+' with `dwim-shell-command'
  (ra/keymap-set (current-global-map)
    "M-!" #'shell-command+)

  (setopt shell-command+-prompt "Shell command+ in `%s': "))

(require '+apps)

(require '+toolbox)

(with-eval-after-load 'info
  (add-to-list 'Info-default-directory-list (file-truename "~/books")))

(require '+mappings)

(repeat-mode 1)

(elpaca gcmh
  (setopt gcmh-high-cons-threshold (* 1 500 1000 1000) ; 0.5GB
          gcmh-low-cons-threshold (* 32 1000 1000)   ; 64MB
          gcmh-idle-delay 5
          gc-cons-percentage 0.2)
  (gcmh-mode))

;;; init.el ends here
