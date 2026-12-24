;;; +lang.el --- Teach Emacs Various Languages       -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is part of GNU Emacs

;;; Commentary:

;;

;;; Code:

(global-so-long-mode 1)
(with-eval-after-load 'so-long
  (setopt so-long-minor-modes (append (delq 'font-lock-mode so-long-minor-modes)
                                      '(smartparens-mode
                                        indent-bars-mode
                                        outline-minor-mode
                                        treesit-fold-mode
                                        undo-fu-session-mode
                                        auto-revert-mode
                                        aggressive-indent-mode
                                        ws-butler-mode
                                        eglot--managed-mode
                                        eldoc-mode
                                        jinx-mode
                                        spell-fu-mode
                                        diff-hl-mode
                                        page-break-lines-mode))
          so-long-action 'so-long-minor-mode
          so-long-target-modes (append so-long-target-modes '(taext-mode conf-mode))
          so-long-variable-overrides (append (assq-delete-all 'buffer-read-only so-long-variable-overrides)
                                             '((font-lock-maximum-decoration . 1)
                                               (save-place-alist . nil)
                                               (buffer-read-only . nil)))))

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

;; TODO make markdowntab to autocomplete and `markdown-cycle' only works in normal mode
(setopt markdown-fontify-code-blocks-natively t
        markdown-wiki-link-fontify-missing t
        markdown-italic-underscore t
        markdown-asymmetric-header t
        markdown-gfm-additional-languages '("sh")
        markdown-make-gfm-checkboxes-buttons t
        markdown-fontify-whole-heading-line t)

(add-hook 'markdown-mode-hook #'variable-pitch-mode)

(ra/treesitter-setup markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown/src")
(ra/treesitter-setup markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown-inline/src")
(with-eval-after-load 'markdown-mode
  (ra/keymap-set markdown-mode-map
    "C-x C-q" #'markdown-view-mode)
  (ra/keymap-set gfm-mode-map
    "C-x C-q" #'gfm-view-mode)

  (ra/keymap-set markdown-view-mode-map
    "C-x C-q" #'markdown-mode)
  (ra/keymap-set gfm-view-mode-map
    "C-x C-q" #'gfm-mode))

(ra/with-eval-after-load-files '(markdown-ts-mode ef-themes)
  (ef-themes-with-colors
    (seq-do (##set-face-attribute % nil :background bg-dim)
            '( markdown-ts-code-block-markup-hidden
               markdown-ts-in-code-block)))

  (ra/keymap-set markdown-ts-mode-map
    "<remap> <separedit>" #'ra/markdown-ts-separedit
    "C-x C-q" #'markdown-ts-view-mode)
  (ra/keymap-set markdown-ts-view-mode-map
    "C-x C-q" (ra/cmd-2 progn (markdown-ts-mode) (read-only-mode -1))))

(defun ra/markdown-ts-code-block-at-point ()
  "Return the fenced code block at point as a `separedit-dwim' block plist.
Point may be on the content or on either fence line."
  (when-let* ((block (treesit-parent-until
                      ;; A list item owns the indentation before an indented fence
                      (treesit-node-at (save-excursion (back-to-indentation) (point)) 'markdown)
                      (lambda (n) (equal (treesit-node-type n) "fenced_code_block"))
                      t))
              (content (treesit-search-subtree block "\\`code_fence_content\\'" nil nil 1)))
    ;; The mode lives on a font-lock overlay, absent if the block was never displayed
    (font-lock-ensure (treesit-node-start block) (treesit-node-end block))
    (list :beginning (treesit-node-start content)
          :end (save-excursion
                 (goto-char (treesit-node-end content))
                 (skip-chars-backward " \t")
                 (1- (point)))
          :lang-mode (markdown-ts-code-block-mode-at (treesit-node-start content))
          :indent-length (save-excursion
                           (goto-char (treesit-node-start block))
                           (current-column))
          :regexps '(:straight t))))

(defun ra/markdown-ts-blockquote-at-point ()
  "Return the outermost blockquote at point as a `separedit-dwim' block plist.
One level of \"> \" is stripped, so nested quotes open one level at a time."
  (let ((node (treesit-node-at (point) 'markdown))
        quote)
    (while node
      (when (equal (treesit-node-type node) "block_quote")
        (setq quote node))
      (setq node (treesit-node-parent node)))
    (when quote
      (list :beginning (save-excursion
                         (goto-char (treesit-node-start quote))
                         (line-beginning-position))
            ;; Keep the final newline: tree-sitter-markdown reads a closing fence at
            ;; end of buffer without one as code, so nested C-c ' would eat it
            :end (save-excursion
                   (goto-char (treesit-node-end quote))
                   (skip-chars-backward " \t\n")
                   (min (1+ (line-end-position)) (point-max)))
            :lang-mode 'markdown-ts-mode
            :regexps '(:straight t
                       :body "^[ \t]*>[ \t]?"
                       :delimiter-restore-fn ra/markdown-ts--restore-quote-prefix)))))

(defun ra/markdown-ts--restore-quote-prefix ()
  "Restore \"> \" on every line except the empty one after the final newline."
  (unless (eq (char-before (point-max)) ?\n)
    (save-excursion (goto-char (point-max)) (insert "\n")))
  (save-restriction
    (narrow-to-region (point-min) (1- (point-max)))
    (let ((separedit-remove-trailing-spaces-in-comment t))
      (separedit--restore-comment-delimiter))))

(defun ra/markdown-ts-separedit ()
  "Edit the blockquote or code block at point with `separedit', else fall back to it."
  (interactive)
  (separedit-dwim (unless (region-active-p)
                    (or (ra/markdown-ts-blockquote-at-point)
                        (ra/markdown-ts-code-block-at-point)))))

(autoload #'markdown-ts-view-mode "markdown-ts-mode" nil t)
(autoload #'markdown-ts-mode "markdown-ts-mode" nil t)

(with-eval-after-load 'markdown-mode
  (let ((ext '(".md" ".mdx" ".markdown")))
    (add-to-list 'auto-mode-alist (cons (rx-to-string `(seq (or ,@ext) eos)) 'markdown-ts-view-mode))))

(with-eval-after-load 'markdown-ts-mode
  (require 'markdown-ts-mode-x)
  (add-to-list 'major-mode-remap-alist '(markdown-mode . markdown-ts-mode))
  (add-to-list 'major-mode-remap-alist '(markdown-view-mode . markdown-ts-view-mode)))

(ra/with-eval-after-load-files '(ef-themes markdown-ts-mode)
  (cl-loop for i from 1 to 6
           for markdown-ts-heading = (intern (format "markdown-ts-heading-%d" i))
           for ef-heading = (intern (format (format "ef-themes-heading-%d" i)))
           do (set-face-attribute markdown-ts-heading nil :inherit ef-heading)))

(elpaca markdown-indent-mode
  (with-eval-after-load 'markdown-mode
    (add-hook 'markdown-mode-hook #'markdown-indent-mode))
  (with-eval-after-load 'markdown-ts-mode
    (add-hook 'markdown-ts-mode-hook #'markdown-indent-mode)
    (add-hook 'markdown-ts-view-mode-hook #'markdown-indent-mode)

    (setf (alist-get 'json markdown-ts-code-block-modes) '(jsonian-mode))))

(elpaca markdown-table-wrap
  (with-eval-after-load 'markdown-mode
    (add-hook 'markdown-mode-hook #'markdown-table-wrap-pretty-mode))
  (with-eval-after-load 'markdown-ts-mode
    (add-hook 'markdown-ts-view-mode-hook #'markdown-table-wrap-pretty-mode)))

(elpaca grip-mode
  (setopt grip-use-mdopen t))

(with-eval-after-load 'meow
  (add-hook 'meow-insert-enter-hook (##cond
                                     ((derived-mode-p 'gfm-view-mode) (gfm-mode))
                                     ((derived-mode-p 'markdown-view-mode) (markdown-mode))
                                     ((derived-mode-p 'markdown-mode) (markdown-toggle-markup-hiding -1)))))

(elpaca adoc-mode)

(ra/treesitter-setup json "https://github.com/tree-sitter/tree-sitter-json")
(elpaca jsonian
  ;; (add-hook 'jsonian-mode-hook #'lsp-deferred)
  (add-hook 'jsonian-mode-hook #'eglot-ensure)
  (add-hook 'jsonian-mode-hook (##setq-local page-delimiter "//\f"))

  (add-to-list 'auto-mode-alist `(,(rx ".ndjson" eos) . jsonian-mode))

  (ra/with-eval-after-load-files '(jsonian eglot)
    (add-to-list 'eglot-server-programs `(((jsonian-c-mode :language-id "jsonc")
                                           (jsonian-mode :language-id "json"))
                                          . ,(eglot-alternatives '(("vscode-json-language-server" "--stdio")
                                                                   ("vscode-json-languageserver" "--stdio")
                                                                   ("json-languageserver" "--stdio"))))))

  (with-eval-after-load 'lsp
	(add-to-list 'lsp-language-id-configuration '(jsonian-mode . "json"))
	(add-to-list 'lsp-language-id-configuration '(jsonian-c-mode . "jsonc")))

  (with-eval-after-load 'markdown-mode
    (add-to-list 'markdown-code-lang-modes '("json" . jsonian-mode))
    (add-to-list 'markdown-code-lang-modes '("bash" . bash-ts-mode)))

  (with-eval-after-load 'jsonian
    (ra/keymap-set jsonian-mode-map
      "M-g o" #'jsonian-find)
    (define-advice jsonian-format-region (:before (&rest _) with-region-or-buffer)
      "Run on buffer if region is not active"
      (interactive (if (use-region-p)
                       (list (region-beginning) (region-end) current-prefix-arg)
                     (list (point-min) (point-max) current-prefix-arg))))))

(elpaca flymake-json
  (add-hook 'jsonian-mode-hook #'flymake-json-load))

(defun ra/json-encode (plist)
  "JSON encode but use plist as the `json-object-type'"
  (let ((json-object-type 'plist))
    (json-encode plist)))

(elpaca (consult-jq :host github :repo "bigbuger/consult-jq")
  (setopt consult-jq-completion-styles '(basic partial-completion)
          consult-jq-json-buffer-mode #'jsonian-mode
          consult-jq-command "jq"
          consult-jq-path-query "completion_paths"))

(elpaca (hjson :host github :repo "hjson/hjson-emacs" :main "hjson-mode.el"))
(elpaca jsonnet-mode)

(elpaca jq-mode
  (setopt jq-interactive-command "jq"
          jq-interactive-default-options "--prettyPrint --input-format json --output-format json"
          jq-interactive-font-lock-mode #'jsonian-mode)

  (with-eval-after-load 'jq-mode
    (ra/keymap-set jq-interactive-map
      "C-v" #'scroll-other-window
      "M-v" #'scroll-other-window-down))

  (defun ra/yq-interactively ()
    "`jq-interactively' but using yq for yaml files"
    (interactive)
    (require 'jq-mode)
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
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((dockerfile-mode :language-id "docker")
                 ("docker-language-server" "start" "--stdio"
                  :initializationOptions))))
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
                                                    :style nil)))))))
    (ra/keymap-set csv-mode-map
      "C-c '" #'csv-nav-edit)))

(elpaca (csv-nav :host github :repo "emacsattic/csv-nav"))
(elpaca (rainbow-csv :host github :repo "emacs-vs/rainbow-csv")
  (add-hook 'csv-mode-hook #'rainbow-csv-mode))

;; Emacs Lisp
(defun ra/eval-expression (p)
  "`eval-expression' but use `pp-eval-expression' if called with \\[universal-argument]"
  (interactive "P")
  (if (equal p '(4))
      (call-interactively #'pp-eval-expression)
    (call-interactively #'eval-expression)))

(ra/keymap-set (current-global-map)
  "<remap> <eval-expression>" #'ra/eval-expression)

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
  (add-hook 'bash-ts-mode-hook #'flymake-shellcheck-load)
  (add-hook 'bash-ts-mode-hook #'flymake-mode))

;; lua
(ra/treesitter-setup lua "https://github.com/tree-sitter-grammars/tree-sitter-lua")
(add-to-list 'auto-mode-alist `(,(rx ".lua" eos) . lua-ts-mode))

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

(elpaca yuck-mode)

(elpaca protobuf-ts-mode
  (ra/treesitter-setup proto "https://github.com/mitchellh/tree-sitter-proto"))

(with-eval-after-load 'image-mode
  (ra/keymap-set image-mode-map
    "+" #'image-increase-size
    "-" #'image-decrease-size
    "<right>" (cmd!! image-forward-hscroll (or current-prefix-arg 4))
    "<left>" (cmd!! image-backward-hscroll (or current-prefix-arg 4))
    "<up>" (cmd!! image-previous-line (or current-prefix-arg 4))
    "<down>" (cmd!! image-next-line (or current-prefix-arg 4))))

(defvar ra/md-ts-native-modes
  '(("elisp" . emacs-lisp-mode)
    ("emacs-lisp" . emacs-lisp-mode)
    ("json" . jsonian-mode)
    ("diff" . diff-mode)
    ("org" . org-mode))
  "Code block languages `md-ts-mode' should fontify with a conventional mode.
Entries win over md-ts's own tree-sitter injection.  Other languages fall
back to `<lang>-mode' when md-ts has no tree-sitter mode for them.")

(defvar-local ra/md-ts--native-cache nil)

(defun ra/md-ts--ts-handled-p (lang)
  "Return non-nil when md-ts already highlights LANG through tree-sitter."
  (let* ((mapped (alist-get lang md-ts--code-block-language-map lang nil #'equal))
         (sym (if (symbolp mapped) mapped (intern (downcase mapped))))
         (mode (alist-get sym md-ts-code-block-source-mode-map)))
    (and mode (fboundp mode) (treesit-language-available-p sym))))

(defun ra/md-ts--native-mode (lang)
  (or (alist-get lang ra/md-ts-native-modes nil nil #'equal)
      (unless (ra/md-ts--ts-handled-p lang)
        (when-let* ((mode (intern-soft (concat (downcase lang) "-mode"))))
          (and (commandp mode) (not (memq mode minor-mode-list)) mode)))))

(defun ra/md-ts--native-faces (mode text)
  "Return (BEG END FACE) runs, 0-based, from fontifying TEXT in MODE."
  (with-temp-buffer
    (insert text)
    (delay-mode-hooks (funcall mode))
    (font-lock-ensure)
    (let ((pos (point-min)) runs)
      (while (< pos (point-max))
        (let ((next (next-single-property-change pos 'face nil (point-max))))
          (when-let* ((face (get-text-property pos 'face)))
            (push (list (1- pos) (1- next) face) runs))
          (setq pos next)))
      runs)))

;; Named without `ra/': tree-sitter rejects `/' in a query capture name.
(defun ra-md-ts--fontify-native (node override start end &rest _)
  "Fontify code_fence_content NODE with its language's conventional mode."
  (when-let* ((lang-node (treesit-search-subtree (treesit-node-parent node)
                                                 "\\`language\\'" nil nil 2))
              (mode (ra/md-ts--native-mode (treesit-node-text lang-node t)))
              ((fboundp mode))
              (beg (treesit-node-start node))
              (block-end (save-excursion
                           (goto-char (treesit-node-end node))
                           (skip-chars-backward " \t")
                           (point)))
              ((< beg block-end)))
    (with-demoted-errors "md-ts native fontify: %S"
      (let* ((key (cons mode (buffer-substring-no-properties beg block-end)))
             (cache (or ra/md-ts--native-cache
                        (setq ra/md-ts--native-cache
                              (make-hash-table :test #'equal))))
             (runs (or (gethash key cache)
                       ;; Streaming chat makes a new key per flush; stop unbounded growth.
                       (progn (when (> (hash-table-count cache) 200) (clrhash cache))
                              (puthash key (ra/md-ts--native-faces mode (cdr key))
                                       cache)))))
        (pcase-dolist (`(,b ,e ,face) runs)
          (treesit-fontify-with-override (+ beg b) (+ beg e) face
                                         override start end))))))

;; Named without `ra/': tree-sitter rejects `/' in a query capture name.
(defface ra-md-ts-code-block '((t :extend t))
  "Background for `md-ts-mode' source blocks, unlike `md-ts-code' which
also covers inline code.")

(defun ra/setup-md-ts-ef-themes-block ()
  "setup `ra-md-ts-code-block' after loading `ef-themes'"
  (ef-themes-with-colors
    (set-face-attribute 'ra-md-ts-code-block nil :background bg-dim)))

(with-eval-after-load 'ef-themes
  (add-hook 'ef-themes-post-load-hook #'ra/setup-md-ts-ef-themes-block))

(defun ra/md-ts-code-blocks ()
  ;; md-ts keeps its `code' rules last so `md-ts-code' layers under
  ;; everything; insert before them, as `md-ts--add-config-for-mode' does.
  ;; The background rule joins `code' so it stays last too; an earlier
  ;; :override t rule would otherwise replace it.
  (let ((code (seq-filter (lambda (s) (eq (nth 2 s) 'code))
                          treesit-font-lock-settings))
        (rest (seq-remove (lambda (s) (eq (nth 2 s) 'code))
                          treesit-font-lock-settings)))
    (setq-local treesit-font-lock-settings
                (append rest
                        (treesit-font-lock-rules
                         :language 'markdown
                         :feature 'native-code
                         :override t
                         '((code_fence_content) @ra-md-ts--fontify-native))
                        code
                        (treesit-font-lock-rules
                         :language 'markdown
                         :feature 'code
                         :override 'append
                         '((fenced_code_block) @ra-md-ts-code-block
                           (indented_code_block) @ra-md-ts-code-block)))))
  ;; A no-arg recompute would disable md-ts's `code', which it enables ad hoc.
  (treesit-font-lock-recompute-features '(native-code code)))

(with-eval-after-load 'md-ts-mode
  (dolist (alias '(("js" . javascript)
                   ("ts" . typescript)
                   ("shell" . bash)
                   ("zsh" . bash)
                   ("yml" . yaml)))
    (add-to-list 'md-ts--code-block-language-map alias))
  (add-hook 'md-ts-mode-hook #'ra/md-ts-code-blocks))

(provide '+lang)
;;; +lang.el ends here
