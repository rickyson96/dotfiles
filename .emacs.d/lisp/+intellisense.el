;;; +intellisense.el --- Intelligent in-buffer code-completions  -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is not part of GNU Emacs

;;; Commentary:

;;

;;; Code:

(setopt completion-ignore-case t
        read-file-name-completion-ignore-case t
        read-buffer-completion-ignore-case t

        xref-prompt-for-identifier '(not xref-find-definitions
                                         xref-find-definitions-other-window
                                         xref-find-definitions-other-frame
                                         xref-find-references))

(elpaca corfu
  (global-corfu-mode 1)
  (corfu-popupinfo-mode)
  (setopt tab-always-indent 'complete
          corfu-cycle t
          corfu-popupinfo-delay (cons nil 0.3))

  (with-eval-after-load 'corfu
    (global-completion-preview-mode)

    (setopt completion-preview-minimum-symbol-length 2
            completion-preview-idle-delay 0.02)

    (ra/keymap-set 'completion-preview-active-mode-map
      "M-n" #'completion-preview-next-candidate
      "M-p" #'completion-preview-prev-candidate
      "<remap> <forward-word>" #'completion-preview-insert-word
      "<remap> <forward-sexp>" #'completion-preview-insert-sexp)))

(elpaca cape
  (add-hook 'completion-at-point-functions #'cape-dabbrev 50))

(elpaca nerd-icons-corfu
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(elpaca capf-autosuggest
  (setopt capf-autosuggest-dwim-next-line nil
          capf-autosuggest-capf-functions '(capf-autosuggest-history-capf))
  (add-hook 'eshell-mode-hook #'capf-autosuggest-mode)
  (add-hook 'comint-mode-hook #'capf-autosuggest-mode))

(setopt eldoc-documentation-strategy #'eldoc-documentation-default
        ;; Set eldoc to only show single line on minibuffer
        ;; I use eldoc mainly to show function signature.
        ;; In depth documentation should only be show when requested.
        eldoc-echo-area-use-multiline-p 1
        eldoc-echo-area-display-truncation-message nil)

(elpaca dumb-jump
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
  (setopt dumb-jump-force-searcher 'rg
          ;; use completion-read instead of a separate buffer with candidates
          xref-show-definitions-function #'xref-show-definitions-completing-read)

  (with-eval-after-load 'dumb-jump
    ;; for CSS with -- as prefixes: css vars all starts with space
    (add-to-list 'dumb-jump-find-rules '(:language "javascript" :type "variable" :supports ("ag" "grep" "rg" "git-grep") :regex "[^a-zA-Z0-9\\?\\*-(]JJJ\\j"))))

(defmacro ra/xref-dumb-jump--wrap (body)
  "force xref dumb-jump"
  `(let ((xref-backend-functions '(dumb-jump-xref-activate t)))
     ,body))

(defun ra/xref-dumb-jump-find-definition (identifier)
  "Run `xref-find-definitions' with `dumb-jump' as the backend"
  (interactive (list (ra/xref-dumb-jump--wrap
                      (xref--read-identifier "Find definitions of: "))))
  (ra/xref-dumb-jump--wrap
   (xref-find-definitions identifier)))

(defun ra/xref-dumb-jump-find-references (identifier)
  "Run `xref-find-references' with `dumb-jump' as the backend"
  (interactive (list (ra/xref-dumb-jump--wrap
                      (xref--read-identifier "Find definitions of: "))))
  (ra/xref-dumb-jump--wrap
   (xref-find-references identifier)))

(defun ra/xref-dumb-jump-find-apropos (identifier)
  "Run `xref-find-apropos' with `dumb-jump' as the backend"
  (interactive (list (read-string
                      "Search for pattern (word list or regexp): "
                      nil 'xref--read-pattern-history
                      (ra/xref-dumb-jump--wrap
                       (xref-backend-identifier-at-point
                        (xref-find-backend))))))
  (ra/xref-dumb-jump--wrap
   (xref-find-apropos identifier)))

(elpaca deadgrep
  (with-eval-after-load 'deadgrep
    (ra/keymap-set deadgrep-mode-map
      "C-<return>" #'deadgrep-visit-result-other-window
      ;; loweracse all keys on deadgrep
      "s" #'deadgrep-search-term
      "t" #'deadgrep-cycle-search-type
      "c" #'deadgrep-cycle-search-case
      "f" #'deadgrep-cycle-files
      "d" #'deadgrep-directory
      "i" #'deadgrep-incremental)))

;; The idea comes from https://stegosaurusdormant.com/emacs-ripgrep/
;; problem is that I have issues with eat terminal, might need to fix it before we can use this
;; (with-eval-after-load 'grep
;;   (when (executable-find "rg")
;;     (mapc (## grep-apply-setting (car %1) (cdr %1))
;;           '((grep-find-command . ("rg --line-number --with-filename --no-heading --regexp='' $(git rev-parse --show-toplevel || pwd)" . 57))))))

(with-eval-after-load 'occur
  (ra/keymap-set occur-mode-map "C-x C-q" #'occur-edit-mode)
  (ra/keymap-set occur-edit-mode-map "C-x C-q" #'occur-cease-edit))

(elpaca lsp-mode
  (setopt lsp-idle-delay 0.3
          lsp-completion-provider :none
          lsp-keymap-prefix "C-c l"
          lsp-diagnostics-provider t
          lsp-inlay-hint-enable t
          lsp-enable-suggest-server-download nil
          lsp-eldoc-render-all t
          lsp-enable-on-type-formatting nil ; It often formats when it doesn't expected. e.g.: Remove recently inserted trailing comma
          lsp-headerline-breadcrumb-enable nil)

  (with-eval-after-load 'lsp-mode
    (ra/keymap-set lsp-mode-map
      "<remap> <display-local-help>" #'eldoc))

  (with-eval-after-load 'lsp-mode
    (set-face-attribute 'lsp-face-highlight-read nil :inherit 'bold :underline t))

  (defun ra/lsp-mode-setup-completion ()
    "Taken from corfu's wiki"
    (setf (alist-get 'styles (alist-get 'lsp-capf completion-category-defaults))
          '(orderless))
    (add-hook 'completion-at-point-functions #'lsp-completion-at-point -70 t))

  (add-hook 'lsp-completion-mode-hook #'ra/lsp-mode-setup-completion)
  (add-hook 'lsp-managed-mode-hook #'ra/tempel-setup-capf)
  (add-hook 'lsp-managed-mode-hook #'ra/tiny-setup-capf)

  ;; LSP Booster
  (defun lsp-booster--advice-json-parse (old-fn &rest args)
    "Try to parse bytecode instead of json."
    (or
     (when (equal (following-char) ?#)
       (let ((bytecode (read (current-buffer))))
         (when (byte-code-function-p bytecode)
           (funcall bytecode))))
     (apply old-fn args)))
  (advice-add (if (progn (require 'json)
                         (fboundp 'json-parse-buffer))
                  'json-parse-buffer
                'json-read)
              :around
              #'lsp-booster--advice-json-parse)

  (defun lsp-booster--advice-final-command (old-fn cmd &optional test?)
    "Prepend emacs-lsp-booster command to lsp CMD."
    (let ((orig-result (funcall old-fn cmd test?)))
      (if (and (not test?)                             ;; for check lsp-server-present?
               (not (file-remote-p default-directory)) ;; see lsp-resolve-final-command, it would add extra shell wrapper
               lsp-use-plists
               (not (functionp 'json-rpc-connection))  ;; native json-rpc
               (executable-find "emacs-lsp-booster"))
          (progn
            (message "Using emacs-lsp-booster for %s!" orig-result)
            (cons "emacs-lsp-booster" orig-result))
        orig-result)))
  (advice-add 'lsp-resolve-final-command :around #'lsp-booster--advice-final-command))

(elpaca consult-lsp)

(elpaca flymake)
(elpaca jsonrpc)
;; (elpaca project)
(elpaca eldoc)
(elpaca eglot
  (with-eval-after-load 'eglot
    (setopt eglot-autoshutdown t
            eglot-stay-out-of '(flymake))
    (add-hook 'eglot-managed-mode-hook #'ra/tempel-setup-capf)
    (add-hook 'eglot-managed-mode-hook #'ra/tiny-setup-capf)
    (add-hook 'eglot-managed-mode-hook #'flymake-mode)
    (add-hook 'eglot-managed-mode-hook (##add-hook 'flymake-diagnostic-functions #'eglot-flymake-backend nil t))
    (set-face-attribute 'eglot-highlight-symbol-face nil :underline t)))

(elpaca dape)

(cl-defun apheleia-lsp-organize-import-formatter (&key buffer scratch callback stdin &allow-other-keys)
  (with-current-buffer buffer
    (if-let ((_ (lsp-feature? "textDocument/codeAction"))
             (action (->> (lsp-get-or-calculate-code-actions "source.organizeImports")
                          lsp--select-action)))
        (-let* ((workspace-edit (cadr action))
                ((&WorkspaceEdit :document-changes?) workspace-edit)
                (document-changes (seq-reverse document-changes?)))
          (lsp--check-document-changes-version document-changes)
          (->> document-changes
               (seq-do (lambda (change)
                         (with-current-buffer scratch
                           (lsp--apply-text-edits (lsp:text-document-edit-edits change) 'code-action)))))))
    (funcall callback)))

(defun apheleia-lsp-formatter-buffer (buffer scratch)
  (with-current-buffer buffer
    (if (lsp-feature? "textDocument/formatting")
        (let ((edits (lsp-request
                      "textDocument/formatting"
                      (lsp--make-document-formatting-params))))
          (unless (seq-empty-p edits)
            (with-current-buffer scratch
              (lsp--apply-text-edits edits 'format)))))))

(cl-defun apheleia-lsp-formatter
    (&key buffer scratch formatter callback &allow-other-keys)
  (apheleia-lsp-formatter-buffer buffer scratch)
  (funcall callback))

(cl-defun apheleia-pyflakes
    (&key buffer scratch formatter callback &allow-other-keys)
  (let ((inhibit-message t))
    (with-current-buffer scratch
      (ignore-errors
        (python-fix-imports))))
  (funcall callback))

(elpaca apheleia
  ;; Apheleia LSP
  (with-eval-after-load 'apheleia-formatters
    (mapc (lambda (x)
            (add-to-list 'apheleia-formatters x))
          '((eslint . ("apheleia-npx" "eslint" "--fix" file))
            (eslintd . ("eslint_d" "--fix-to-stdout" "--stdin" "--stdin-filename" filepath))
            (lsp-format . apheleia-lsp-formatter)
            (lsp-organize . apheleia-lsp-organize-import-formatter)
            (pyflakes . apheleia-pyflakes)
            (biome-check . ("apheleia-npx" "biome" "check" "--write" "--stdin-file-path" filepath))))
    (setf (alist-get 'gofumpt apheleia-formatters) '("gofumpt" "-extra"))

    (setf (alist-get 'typescript-ts-mode apheleia-mode-alist) '(eslint prettier-typescript))
    (setf (alist-get 'tsx-ts-mode apheleia-mode-alist) '(eslintd prettier-typescript))
    (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(pyflakes black isort))
    (setf (alist-get 'go-ts-mode apheleia-mode-alist) '(gofumpt goimports))
    (setf (alist-get 'jsonian-mode apheleia-mode-alist) '(yq-json))))

(elpaca tempel
  (defun ra/tempel-setup-capf ()
    "Setup capf to try tempel first
Taken from tempel's readme"
    (add-hook 'completion-at-point-functions #'tempel-expand -80 t))
  (ra/tempel-setup-capf)
  (add-hook 'conf-mode-hook #'ra/tempel-setup-capf)
  (add-hook 'prog-mode-hook #'ra/tempel-setup-capf)
  (add-hook 'text-mode-hook #'ra/tempel-setup-capf)

  (defun ra/tempel-insert-template (elt)
    "Tempel elements that expands `t' for another template"
    (when (eq (car-safe elt) 't)
      (if-let (template (alist-get (cadr elt) (tempel--templates)))
          (cons 'l template)
        (message "Template %s not found" (cadr elt))
        nil)))

  (with-eval-after-load 'tempel
    (add-to-list 'tempel-user-elements #'ra/tempel-insert-template)

    (ra/keymap-set tempel-map
      "TAB" #'tempel-next
      "<backtab>" #'tempel-previous
      "M-n" #'tempel-next
      "M-p" #'tempel-previous
      "C-g" #'tempel-abort)))

(elpaca tempel-collection)

(elpaca (lsp-snippet :host github :repo "svaante/lsp-snippet")
  (when (featurep 'lsp-mode)
    (lsp-snippet-tempel-lsp-mode-init)))

(elpaca aggressive-indent
  (global-aggressive-indent-mode 0))

(elpaca eldoc-box)

(elpaca imenu-extra)

(defmacro ra/imenu-extra-setup-hook (hook imenu-pattern)
  "Add hook function to HOOK to setup imenu using `imenu-extra-auto-setup'
with IMENU-PATTERN"
  (let* ((hook-name (symbol-name hook))
         (name (format "%s@%s" "imenu-extra" hook-name))
         (sym (intern name)))
    (macroexp-progn `((defun ,sym ()
                        ,(format "Set up imenu-extra on %s" hook-name)
                        (imenu-extra-auto-setup ,imenu-pattern))
                      (add-hook ',hook #',sym)))))

(elpaca tiny
  ;; copied by studying `tempel-expand'
  (defun ra/tiny-capf ()
    "Completion that mimics `tiny-expand'"
    (require 'tiny)
    (when (tiny-mapconcat-parse)
      (list tiny-beg tiny-end
            (list (buffer-substring-no-properties tiny-beg tiny-end))
            :exclusive 'no
            :exit-function
            (##when (eq %2 'finished) (tiny-expand)))))

  (defun ra/tiny-setup-capf ()
    "Setup capf to try tiny first "
    (add-hook 'completion-at-point-functions #'ra/tiny-capf -90 t))

  (ra/tiny-setup-capf)
  (add-hook 'conf-mode-hook #'ra/tiny-setup-capf)
  (add-hook 'prog-mode-hook #'ra/tiny-setup-capf)
  (add-hook 'text-mode-hook #'ra/tiny-setup-capf))

(elpaca sideline
  (setopt sideline-order-left 'up
          sideline-order-right 'down))

(elpaca sideline-lsp)
(elpaca sideline-flymake
  (setopt sideline-flymake-display-mode 'point
          sideline-flymake-show-backend-name nil))
(elpaca (sideline-load-cost :host github :repo "emacs-sideline/sideline-load-cost"))

(setopt sideline-backends-left '(sideline-lsp))
(setopt sideline-backends-right '(sideline-flymake sideline-load-cost))

(defun ra/compile-multi-parse-package-json (runner &optional name)
  "Parse package.json file and format it to use with `compile-multi-config'.
This tries to find pnpm workspaces and parses the package.json file."
  (-flatten (seq-map (##if-let* ((_ (string-match (rx "pnpm -F " (group (1+ (not space)))) (cdr %)))
                                 (match (match-string 1 (cdr %)))
                                 (rem-namespace (replace-regexp-in-string (rx "@bss/") "" match))
                                 (check-dir (file-name-concat "apps" rem-namespace))
                                 (default-directory (file-name-concat default-directory check-dir)))
                         (ra/compile-multi-parse-package-json runner rem-namespace)
                       (cons (string-join (-flatten (list runner name (symbol-name (car %)))) ":")
                             (format "%s%s %s" runner (if name (format " %s" name) "") (car %))))
                     (let-alist (json-read-file "package.json") .scripts))))

(elpaca compile-multi
  (setopt compile-multi-config `(((file-exists-p ".stowrc")
                                  ("stow:stow" . ("stow" ".")))
                                 ((seq-every-p #'file-exists-p '("package.json" "pnpm-lock.yaml"))
                                  ,(##ra/compile-multi-parse-package-json "pnpm"))
                                 ((seq-every-p #'file-exists-p '("package.json" "package-lock.json"))
                                  ,(##ra/compile-multi-parse-package-json "npm run"))))
  (setopt compile-multi-default-directory (##project-root (project-current))
          compile-multi-annotate-limit 120))
(elpaca consult-compile-multi
  (with-eval-after-load 'consult
    (consult-compile-multi-mode 1)))
(elpaca compile-multi-embark
  (compile-multi-embark-mode 1))

(elpaca projection
  (ra/keymap-set ctl-x-map
    "P" projection-map))

(elpaca projection-multi
  (with-eval-after-load 'project
    (ra/keymap-set project-prefix-map
      "c" #'projection-multi-compile
      "C" #'project-compile
      "g" #'compile-multi-recompile)))
(elpaca projection-multi-embark
  (projection-multi-embark-setup-command-map))

(elpaca flymake-flycheck
  (add-hook 'flymake-mode-hook 'flymake-flycheck-auto))

(provide '+intellisense)
;;; +intellisense.el ends here
