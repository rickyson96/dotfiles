;;; +completion.el --- Completion in Emacs           -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is not part of GNU Emacs

;;; Commentary:

;; 

;;; Code:

(elpaca vertico
  (setopt vertico-multiform-commands '())

  (vertico-mode)
  (vertico-multiform-mode)

  (defun crm-indicator (args)
    (cons (format "[CRM%s] %s"
                  (replace-regexp-in-string
                   "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                   crm-separator)
                  (car args))
          (cdr args)))
  (advice-add #'completing-read-multiple :filter-args #'crm-indicator)

  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  (require 'vertico-directory)
  (ra/keymap-set vertico-map
    "RET" #'vertico-directory-enter
    "DEL" #'vertico-directory-delete-char
    "M-DEL" #'vertico-directory-delete-word
    "M-N" #'vertico-next-group
    "M-P" #'vertico-previous-group
    "C-z" #'vertico-quick-exit)
  (add-hook 'rfn-eshadow-update-overlay-hook #'vertico-directory-tidy)

  (set-face-attribute 'vertico-group-title nil :box nil :italic t))

(elpaca orderless
  (setopt completion-styles '(substring orderless partial-completion)
          completion-category-defaults nil
          completion-category-overrides '((file (styles basic partial-completion)))))

(elpaca marginalia
  (marginalia-mode)
  (add-to-list 'marginalia-prompt-categories '("Callable" . function))
  (add-to-list 'marginalia-censor-variables (rx "secret")))

(elpaca nerd-icons-completion
  (nerd-icons-completion-mode)
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

(elpaca consult
  (setopt register-preview-delay 0.5
          register-preview-function #'consult-register-format
          xref-show-xrefs-function #'consult-xref
          xref-show-definitions-function #'consult-xref
          consult-async-input-throttle 0.1
          consult-async-input-debounce 0.05
          consult-async-refresh-delay 0.05
          consult-narrow-key "<"
          consult-ripgrep-args "rg --hidden --glob=!.git --null --line-buffered --color=never --max-columns=1000 --path-separator /   --smart-case --no-heading --with-filename --line-number --search-zip")

  (add-hook 'completion-list-mode #'consult-preview-at-point-mode)

  (advice-add #'register-preview :override #'consult-register-window))

(defvar consult-recent-xref--xref-history nil
  "History for the `consult-recent-xref' results.")

;;;###autoload
(defun consult-recent-xref (&optional markers)
  "Jump to a marker in MARKERS list (defaults to `xref--history'.

The command supports preview of the currently selected marker position.
The symbol at point is added to the future history."
  (interactive)
  (consult--read
   (consult--global-mark-candidates
    (or markers (flatten-list xref--history)))
   :prompt "Go to Xref: "
   :annotate (consult--line-prefix)
   :category 'consult-location
   :sort nil
   :require-match t
   :lookup #'consult--lookup-location
   :history '(:input consult-recent-xref--xref-history)
   :add-history (thing-at-point 'symbol)
   :state (consult--jump-state)))

(elpaca browser-hist
  (setq browser-hist-default-browser 'qutebrowser))

(elpaca (consult-mu :host github :repo "armindarvish/consult-mu"))

(elpaca (consult-omni :host github :repo "armindarvish/consult-omni" :files (:defaults "sources/*.el"))
  (setopt consult-omni-sources-modules-to-load
         (list 'consult-omni-apps
                'consult-omni-brave-autosuggest
                'consult-omni-brave
                'consult-omni-browser-history
                'consult-omni-buffer
                'consult-omni-calc                ;; 'consult-omni-consult-notes
                'consult-omni-dict
                'consult-omni-elfeed
                'consult-omni-fd
                'consult-omni-gh
                'consult-omni-git-grep
                'consult-omni-gptel
                'consult-omni-line-multi
                'consult-omni-man
                'consult-omni-mu4e
                'consult-omni-notes
                'consult-omni-org-agenda
                'consult-omni-projects
                'consult-omni-ripgrep
                'consult-omni-ripgrep-all
                'consult-omni-stackoverflow
                'consult-omni-wikipedia
                'consult-omni-youtube))
  ;; (setopt consult-omni-multi-sources '(consult-omni-apps
  ;;                                      consult-omni-file
  ;;                                      consult-omni-buffer
  ;;                                      ;; "Bookmark"
  ;;                                      consult-omni-apps
  ;;                                      ;; "gptel"
  ;;                                      "Brave"
  ;;                                      "Dictionary"
  ;;                                      ;; "Google"
  ;;                                      "Wikipedia"
  ;;                                      "elfeed"
  ;;                                      ;; "mu4e"
  ;;                                      ;; "buffers text search"
  ;;                                      "Notes Search"
  ;;                                      "Org Agenda"
  ;;                                      "GitHub"
  ;;                                      "YouTube"
  ;;                                      "Invidious"))
  (setopt consult-omni-multi-sources (list "Apps"
                                           "File"
                                           "Buffer"
                                           "Notes Search"
                                           "Org Agenda")))
  ;; (require 'consult-omni-brave-autosuggest)
  (with-eval-after-load 'consult-omni
    (require 'consult-omni-sources)
    (require 'consult-omni-embark)
    (consult-omni-sources-load-modules))

;;;###autoload
(defun ra/replace-region-with-kill ()
  "Replace region content with kill-ring"
  (interactive)
  (when (use-region-p)
    (delete-active-region)
    (yank)))

;;;###autoload
(defun ra/replace-region-with-consult-yank-pop ()
  "Replace region content with kill-ring"
  (interactive)
  (when (use-region-p)
    (delete-active-region)
    (consult-yank-pop)))

;; TODO add embark elpaca integration?
(elpaca embark
  (setopt prefix-help-command #'embark-prefix-help-command)

  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))

  (with-eval-after-load 'embark
    (ra/keymap-set embark-region-map
      "R" #'reverse-region
      "r" #'ra/replace-region-with-kill)))

(elpaca embark-consult
  (add-hook 'embark-collect-mode #'consult-preview-at-point-mode))

(elpaca wgrep
  (autoload 'wgrep-change-to-wgrep-mode "wgrep" "" t)
  (with-eval-after-load 'grep
    (ra/keymap-set grep-mode-map
      "C-x C-q" #'wgrep-change-to-wgrep-mode)))

(ra/keymap-set occur-mode-map
  "C-x C-q" #'occur-edit-mode)

(provide '+completion)
;;; +completion.el ends here
