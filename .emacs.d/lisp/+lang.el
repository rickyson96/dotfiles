;;; +lang.el --- Teach Emacs Various Languages       -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is part of GNU Emacs

;;; Commentary:

;;

;;; Code:

(require 'treesit)
(setopt treesit-font-lock-level 4)      ; more colors
;; TODO no mode remap
(cl-defmacro ra/treesitter-setup (language url &rest extra &allow-other-keys)
  "Setup Emacs's treesitter for LANGUAGE"
  (macroexp-progn
   `((add-to-list 'treesit-language-source-alist '(,language ,url ,@extra))
     (unless (treesit-language-available-p ',language)
       (treesit-install-language-grammar ',language))
     ;; (unless ,no-mode-remap
     ;;   (add-to-list 'major-mode-remap-alist '(,(intern (concat (symbol-name language) "-mode")) .
     ;;                                          ,(intern (concat (symbol-name language) "-ts-mode")))))
     )))

(elpaca (treesit-context :host github :repo "zbelial/treesitter-context.el")
  (setopt treesit-context-lines 5
          treesit-context-threshold 0.15))

(elpaca go-mode)
(elpaca gotest)
(elpaca go-tag)
(elpaca go-stacktracer)
(elpaca go-fill-struct)
(elpaca go-scratch)
(elpaca go-playground)
(ra/treesitter-setup go "https://github.com/tree-sitter/tree-sitter-go")
(with-eval-after-load 'go-mode
  (add-to-list 'auto-mode-alist `(,(rx ".go" eos) . go-ts-mode))
  (add-to-list 'interpreter-mode-alist '("go" . go-ts-mode)))

(add-to-list 'major-mode-remap-alist
             '(go-mode . go-ts-mode))

(add-hook 'go-ts-mode-hook #'eglot-ensure)
(add-hook 'go-ts-mode-hook #'apheleia-mode)

(with-eval-after-load 'go-ts-mode
  (ra/keymap-set go-ts-mode-map
    "C-c C-r" #'go-run
    "C-c C-l a" #'go-tag-add
    "C-c C-l k" #'go-tag-remove
    "C-c C-l r" #'go-tag-refresh
    "C-c C-t f" #'go-test-current-file
    "C-c C-t t" #'go-test-current-test
    "C-c C-t p" #'go-test-current-project))

;; Need to fix the &key and &rest behaviour
;; https://github.com/doomemacs/doomemacs/blob/07fca786154551f90f36535bfb21f8ca4abd5027/lisp/doom-lib.el#L754
;; https://emacs.stackexchange.com/questions/77647/how-do-i-properly-use-keyword-named-arguments-in-a-macro-with-cl-defmacro
(ra/treesitter-setup gomod "https://github.com/camdencheek/tree-sitter-go-mod")
(add-to-list 'treesit-language-source-alist '(gomod "https://github.com/camdencheek/tree-sitter-go-mod"))

(ra/treesitter-setup bash "https://github.com/tree-sitter/tree-sitter-bash")

(require '+lang-jsts)

(ra/treesitter-setup python "https://github.com/tree-sitter/tree-sitter-python")
;; (with-eval-after-load 'lsp-mode
;;   (lsp-register-custom-settings
;;    '(("python.pythonPath" "~/miniconda3/envs/atom-etl/bin/python")
;;      ("python.venvPath" "~/miniconda3/envs/atom-etl"))))
(elpaca lsp-pyright)
(setopt lsp-pylsp-plugins-rope-autoimport-enabled t
        lsp-pyright-langserver-command "basedpyright")
;; (add-hook 'python-ts-mode-hook (lambda ()
;;                                  (require 'lsp-pyright)
;;                                  (lsp-deferred)))
(add-hook 'python-ts-mode-hook #'eglot-ensure)
(add-hook 'python-ts-mode-hook #'apheleia-mode)

(defun ra/project-run-python ()
  "Call `run-python' on project root."
  (interactive)
  (let ((default-directory (project-root (project-current))))
    (call-interactively #'run-python)))

(setopt python-shell-interpreter "ipython"
        python-shell-interpreter-args "--simple-prompt")

(elpaca pip-requirements)
(when (executable-find "conda")
  (elpaca conda
    (conda-env-initialize-eshell)))
(elpaca anaconda-mode)
(elpaca code-cells
  (with-eval-after-load 'code-cells
    (ra/keymap-set code-cells-mode-map
      "n" (code-cells-speed-key 'code-cells-forward-cell)
      "p" (code-cells-speed-key 'code-cells-backward-cell)
      "e" (code-cells-speed-key 'code-cells-eval)
      "s" (code-cells-speed-key 'code-cells-eval-and-step)
      "b" (code-cells-speed-key 'code-cells-eval-whole-buffer)
      "C-c C-c" 'code-cells-eval
      "C-c C-b" 'code-cells-eval-whole-buffer))

  (setopt code-cells-boundary-regexp (rx bol (zero-or-more space) (one-or-more (syntax comment-start))
                                         (or (seq (zero-or-more (syntax whitespace)) "%" (group-n 1 (one-or-more "%")))
                                             (seq " In[" (zero-or-more (any space digit)) "]:")
                                             (seq (zero-or-more (syntax whitespace)) "COMMAND" (1+ nonl)))))

  (add-hook 'python-ts-mode-hook #'code-cells-mode))

(with-eval-after-load 'python
  (ra/keymap-set python-ts-mode-map
   "<remap> <run-python>" #'ra/project-run-python))

(require '+lang-org)

(require '+lang-web)

(elpaca php-mode)

;; TODO make markdown tab to autocomplete and `markdown-cycle' only works in normal mode
(setopt markdown-fontify-code-blocks-natively t
        markdown-wiki-link-fontify-missing t
        markdown-italic-underscore t
        markdown-asymmetric-header t
        markdown-gfm-additional-languages '("sh")
        markdown-make-gfm-checkboxes-buttons t
        markdown-fontify-whole-heading-line t)

(add-hook 'markdown-mode-hook #'variable-pitch-mode)

(with-eval-after-load 'markdown-mode
  (ra/keymap-set markdown-mode-map
    "C-x C-q" #'markdown-view-mode)
  (ra/keymap-set gfm-mode-map
    "C-x C-q" #'gfm-view-mode)

  (ra/keymap-set markdown-view-mode-map
    "C-x C-q" #'markdown-mode)
  (ra/keymap-set gfm-view-mode-map
    "C-x C-q" #'gfm-mode))

(add-to-list 'auto-mode-alist `(,(rx ".md" eos) . markdown-view-mode))
(add-to-list 'auto-mode-alist `(,(rx "README" (opt ".md") eos) . gfm-view-mode))

(elpaca grip-mode
  (setopt grip-use-mdopen t))

(with-eval-after-load 'meow
  (add-hook 'markdown-mode-hook (lambda () (markdown-toggle-markup-hiding 1)))
  (add-hook 'meow-insert-enter-hook (lambda ()
                                      (when (derived-mode-p 'markdown-mode)
                                        (markdown-toggle-markup-hiding -1)))))

(elpaca adoc-mode)

(ra/treesitter-setup json "https://github.com/tree-sitter/tree-sitter-json")
(elpaca jsonian
  ;; (add-hook 'jsonian-mode-hook #'lsp-deferred)
  (add-hook 'jsonian-mode-hook #'eglot-ensure)

  (with-eval-after-load 'lsp
	(add-to-list 'lsp-language-id-configuration '(jsonian-mode . "json"))
	(add-to-list 'lsp-language-id-configuration '(jsonian-c-mode . "jsonc")))

  (with-eval-after-load 'markdown-mode
    (add-to-list 'markdown-code-lang-modes '("json" . jsonian-mode)))

  (with-eval-after-load 'jsonian
    (ra/keymap-set jsonian-mode-map
      "M-g o" #'jsonian-find)
    (define-advice jsonian-format-region (:before (&rest _) with-region-or-buffer)
      "Run on buffer if region is not active"
      (interactive (if (use-region-p)
                       (list (region-beginning) (region-end) current-prefix-arg)
                     (list (point-min) (point-max) current-prefix-arg))))))

(defun ra/json-encode (plist)
  "JSON encode but use plist as the `json-object-type'"
  (let ((json-object-type 'plist))
    (json-encode plist)))

(elpaca (hjson :host github :repo "hjson/hjson-emacs" :main "hjson-mode.el"))
(elpaca jsonnet-mode)

(elpaca jq-mode
  (setopt jq-interactive-command "yq"
          jq-interactive-default-options "--prettyPrint --input-format json --output-format json"
          jq-interactive-font-lock-mode #'jsonian-mode)

  (with-eval-after-load 'jq-mode
    (ra/keymap-set jq-interactive-map
      "C-v" #'scroll-other-window
      "M-v" #'scroll-other-window-down))

  (defun ra/yq-interactively ()
    "`jq-interactively' but using yq for yaml files"
    (interactive)
    (let ((jq-interactive-command "yq")
          (jq-interactive-font-lock-mode #'yaml-ts-mode)
          (jq-interactive-default-options "")
          (jq-interactive-default-prompt "yq: "))
      (call-interactively #'jq-interactively))))

(ra/treesitter-setup yaml "https://github.com/ikatyang/tree-sitter-yaml")
(elpaca yaml-pro
  (autoload #'yaml-pro-ts-mode "yaml-pro" "" t)
  (add-hook 'yaml-ts-mode-hook #'yaml-pro-ts-mode)
  (add-to-list 'auto-mode-alist `(,(rx (or ".yml" ".yaml") eos) . yaml-ts-mode)))

(add-hook 'yaml-ts-mode-hook #'indent-bars-mode)
(add-hook 'yaml-ts-mode-hook #'eglot-ensure)
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(((yaml-ts-mode :language-id "yaml")) .
                 ("yaml-language-server" "--stdio"
                  :initializationOptions
                  ( :yaml ( :hover t
                            :completion t
                            :validate t
                            :customTags nil
                            :maxItemsComputed 5000
                            :schemaStore ( :enable t
                                           :url "https://schemastore.org/api/json/catalog.json")))))))

(elpaca dockerfile-mode)
(elpaca docker-compose-mode)
(setopt tramp-docker-program "podman")

(elpaca nix-mode)

(elpaca csv-mode
  (add-hook 'csv-mode-hook #'csv-align-mode)
  (setopt csv-align-style 'left
          csv-separators '("," "\t" "^"))

  (with-eval-after-load 'csv-mode
    (ef-themes-with-colors
      (custom-set-faces `(header-line ((,c ( :family "monospace"
                                             :box ( :line-width 4
                                                    :color ,bg-dim
                                                    :style nil)))))))))

;; Emacs Lisp
(elpaca (elispfl :host github :repo "cireu/elispfl")
  (elispfl-mode 1)
  (elispfl-ielm-mode 1))
(elpaca lisp-extra-font-lock
  (lisp-extra-font-lock-global-mode 1))
(elpaca pair-tree
  (with-eval-after-load 'pair-tree
    (ra/keymap-set pair-tree-mode-map
      "h" #'pair-tree-nav-up
      "n" #'pair-tree-nav-down
      "t" #'pair-tree-nav-right
      "p" #'pair-tree-nav-up)))
(elpaca macrostep)
(elpaca suggest)
(elpaca elisp-autofmt)

(elpaca geiser)
(elpaca geiser-guile)
(elpaca guix)

(elpaca (pdf-tools :host github :repo "vedang/pdf-tools"
                   ;; :remotes ("roll" :repo "dalanicolai/pdf-tools" :branch "pdf-roll")
                   )
  (pdf-loader-install)
  (setopt pdf-view-display-size 'fit-page)
  (with-eval-after-load 'pdf-view
    (ra/keymap-set pdf-view-mode-map
      "n" 'pdf-view-scroll-up-or-next-page
      "p" 'pdf-view-scroll-down-or-previous-page
      "v" 'pdf-view-next-page
      "V" 'pdf-view-previous-page)))

(elpaca (pdf-mode :host github :repo "mishoo/pdf-mode.el"))

(elpaca (image-roll :host github :repo "dalanicolai/image-roll.el"))

;; sudo file
(elpaca etc-sudoers-mode)

(elpaca fish-mode)
(add-hook 'sh-mode-hook #'eglot-ensure)

(add-to-list 'auto-mode-alist `(,(rx ".bash" eos) . bash-ts-mode))
(defun ra/bash-enable-ts ()
  "Enable treesitter for bash mode if `sh-shell' is `bash'."
  (interactive)
  (when (and (eq sh-shell 'bash)
             (not (derived-mode-p 'bash-ts-mode)))
    (bash-ts-mode)))

(add-to-list 'major-mode-remap-alist
             '(sh-mode . ra/bash-enable-ts))
(add-hook 'bash-ts-mode-hook #'apheleia-mode)

(elpaca flymake-shellcheck
  (add-hook 'sh-mode-hook #'flymake-shellcheck-load)
  (add-hook 'bash-ts-mode-hook #'flymake-shellcheck-load))

;; literate calc
(elpaca literate-calc-mode)

(elpaca systemd)

(elpaca dotenv-mode
  (add-to-list 'auto-mode-alist `(,(rx ".env" (? (or ".local"
                                                     ".test"))
                                       eos)
                                  . dotenv-mode)))

(elpaca mermaid-mode)

(elpaca git-modes
  (add-to-list 'auto-mode-alist `(,(rx "." (0+ nonl) "ignore" eos) . gitignore-mode)))

;; ansible
(elpaca ansible)
(elpaca ansible-doc)
(elpaca ansible-vault)
(elpaca poly-ansible)

(require '+lang-sql)
(elpaca caddyfile-mode
  (add-to-list 'auto-mode-alist `(,(rx "Caddyfile" eos) . caddyfile-mode))
  (add-to-list 'auto-mode-alist `(,(rx "caddy.conf" eos) . caddyfile-mode)))

(elpaca terraform-mode
  ;; (add-hook 'terraform-mode-hook #'lsp-deferred)
  (add-hook 'terraform-mode-hook #'eglot-ensure)
  (add-hook 'terraform-mode-hook #'apheleia-mode)
  (setq lsp-disabled-clients '(tfls)))
(elpaca terraform-doc)

;; https://christiantietze.de/posts/2024/01/emacs-sqlite-mode-open-sqlite-files-automatically/
(defun ra/sqlite-view-file-magically ()
  "Runs `sqlite-mode-open-file' on the file name visited by the
current buffer, killing it."
  (interactive)
  (require 'sqlite-mode)
  (let ((display-buffer-overriding-action '((display-buffer-same-window display-buffer-use-some-window))))
    (sqlite-mode-open-file buffer-file-name)))

(add-to-list 'magic-mode-alist '("SQLite format 3" . ra/sqlite-view-file-magically))

(defvar-local ra/sqlite-file-name "")
(define-advice sqlite-mode-open-file (:after (file &rest _) store-current-file-name)
  "Store current sqlite file name."
  (setq ra/sqlite-file-name file))

(elpaca with-simulated-input
  (autoload 'with-simulated-input "with-simulated-input"))

(defun ra/open-sql-sqlite ()
  "Open `sql-sqlite' on current `sqlite-mode' opened database."
  (interactive)
  (apply (macroexpand `(with-simulated-input ("M-h" "C-w" ,ra/sqlite-file-name "RET")
                         (sql-product-interactive
                          'sqlite
                          (generate-new-buffer-name
                           (format "SQLite: %s"
                                   (file-relative-name ,ra/sqlite-file-name (if (project-current)
                                                                               (project-root (project-current))
                                                                             default-directory)))))))))

(with-eval-after-load 'sqlite-mode
  (ra/keymap-set sqlite-mode-map
    "n" #'next-line
    "p" #'previous-line
    "e" #'ra/open-sql-sqlite
    "TAB" #'sqlite-mode-list-data))

;; disable dirvish preview from opening sqlite, so that magic viewer works properly
(with-eval-after-load 'dirvish
  (add-to-list 'dirvish-preview-disabled-exts "sqlite"))

(elpaca (soql-mode :host github :repo "nxtr/soql-mode"))

(provide '+lang)
;;; +lang.el ends here
