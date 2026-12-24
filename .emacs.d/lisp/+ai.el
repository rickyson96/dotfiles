;;; +ai.el --- AI Integration to Emacs               -*- lexical-binding: t; -*-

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

;;

;;; Code:

(defun my/gptel-remove-headings (beg end)
    (interactive "r")
    (when (derived-mode-p 'org-mode)
      (save-excursion
        (goto-char beg)
        (let ((largest-heading 99)
              heading-addition)
          (while-let ((_ (re-search-forward org-heading-regexp end t))
                      (heading-level (length (match-string 1))))
            (when (< (length (match-string 1)) largest-heading)
              (setq largest-heading heading-level)))
          (setq heading-addition (max 0 (1+ (- ra/gptel-org-conversation-heading-level largest-heading))))

          (goto-char beg)
          (while (re-search-forward org-heading-regexp end t)
            (let ((heading-level (+ (length (match-string 1)) heading-addition)))
              (forward-line 0)
              (delete-char (1+ (length (match-string 1))))
              (insert-and-inherit (format "%s " (make-string heading-level ?*)))))))))

;; (elpaca gptel
;;   (with-eval-after-load 'gptel
;;     (require 'gptel-integrations))
;;
;;   (setq ra/gptel-backends `((openrouter . ,(gptel-make-openai "OpenRouter"               ;Any name you want
;;                                             :host "openrouter.ai"
;;                                             :endpoint "/api/v1/chat/completions"
;;                                             :stream t
;;                                             :key (plist-get (car (auth-source-search :max 1
;;                                                                                      :host "openrouter.ai"
;;                                                                                      :user "andersonricky@proton.me^api-key"))
;;                                                             :secret)
;;                                             :models '(deepseek/deepseek-chat-v3-0324:free
;;                                                       mistralai/devstral-small:free)))
;;                             (gemini . ,(gptel-make-gemini "Gemini Pro Xendit"
;;                                         :key (plist-get (car (auth-source-search :host "gemini.google.com"
;;                                                                                  :user "ricky.anderson@xendit.co^api-key"))
;;                                                         :secret)
;;                                         :stream t))
;;                             (copilot . ,(gptel-make-gh-copilot "Copilot"))))
;;   (setopt gptel-default-mode #'org-mode
;;           gptel-model #'claude-3.7-sonnet-thought
;;           gptel-prompt-prefix-alist '((markdown-mode . "### ")
;;                                       (org-mode . "*** ")
;;                                       (text-mode . "### "))
;;
;;           gptel-backend (alist-get 'copilot ra/gptel-backends))
;;
;;   (defvar ra/gptel-org-conversation-heading-level 3)
;;
;;
;;   (add-hook 'gptel-post-response-functions #'my/gptel-remove-headings)
;;
;;
;;   ;; Tools taken from https://github.com/karthink/gptel/wiki/Tools-collection
;;   (defun my-gptel--edit_file (file-path file-edits)
;;     "In FILE-PATH, apply FILE-EDITS with pattern matching and replacing."
;;     (if (and file-path (not (string= file-path "")) file-edits)
;;         (with-current-buffer (get-buffer-create "*edit-file*")
;;           (erase-buffer)
;;           (insert-file-contents (expand-file-name file-path))
;;           (let ((inhibit-read-only t)
;;                 (case-fold-search nil)
;;                 (file-name (expand-file-name file-path))
;;                 (edit-success nil))
;;             ;; apply changes
;;             (dolist (file-edit (seq-into file-edits 'list))
;;               (when-let ((line-number (plist-get file-edit :line_number))
;;                          (old-string (plist-get file-edit :old_string))
;;                          (new-string (plist-get file-edit :new_string))
;;                          (is-valid-old-string (not (string= old-string ""))))
;;                 (goto-char (point-min))
;;                 (forward-line (1- line-number))
;;                 (when (search-forward old-string nil t)
;;                   (replace-match new-string t t)
;;                   (setq edit-success t))))
;;             ;; return result to gptel
;;             (if edit-success
;;                 (progn
;;                   ;; show diffs
;;                   (ediff-buffers (find-file-noselect file-name) (current-buffer))
;;                   (format "Successfully edited %s" file-name))
;;               (format "Failed to edited %s" file-name))))
;;       (format "Failed to edited %s" file-path)))
;;
;;   (add-to-list 'gptel-tools
;;                (gptel-make-tool
;;                 :function #'my-gptel--edit_file
;;                 :name "edit_file"
;;                 :description "Edit file with a list of edits, each edit contains a line-number,
;; a old-string and a new-string, new-string will replace the old-string at the specified line."
;;                 :args (list '(:name "file-path"
;;                                     :type string
;;                                     :description "The full path of the file to edit")
;;                             '(:name "file-edits"
;;                                     :type array
;;                                     :items (:type object
;;                                                   :properties
;;                                                   (:line_number
;;                                                    (:type integer :description "The line number of the file where edit starts.")
;;                                                    :old_string
;;                                                    (:type string :description "The old-string to be replaced.")
;;                                                    :new_string
;;                                                    (:type string :description "The new-string to replace old-string.")))
;;                                     :description "The list of edits to apply on the file"))
;;                 :category "filesystem"))
;;
;;   (add-to-list 'gptel-tools
;;                (gptel-make-tool
;;                 :function (lambda (command &optional working_dir)
;;                             (with-temp-message (format "Executing command: `%s`" command)
;;                               (let ((default-directory (if (and working_dir (not (string= working_dir "")))
;;                                                            (expand-file-name working_dir)
;;                                                          default-directory)))
;;                                 (shell-command-to-string command))))
;;                 :name "run_command"
;;                 :description "Executes a shell command and returns the output as a string. IMPORTANT: This tool allows execution of arbitrary code; user confirmation will be required before any command is run."
;;                 :args (list
;;                        '(:name "command"
;;                                :type string
;;                                :description "The complete shell command to execute.")
;;                        '(:name "working_dir"
;;                                :type string
;;                                :description "Optional: The directory in which to run the command. Defaults to the current directory if not specified."))
;;                 :category "command"
;;                 :confirm t
;;                 :include t))
;;
;;   (defun run_async_command (callback command)
;;     "Run COMMAND asynchronously and pass output to CALLBACK."
;;     (condition-case error
;;         (let ((buffer (generate-new-buffer " *async output*")))
;;           (with-temp-message (format "Running async command: %s" command)
;;             (async-shell-command command buffer nil))
;;           (let ((proc (get-buffer-process buffer)))
;;             (when proc
;;               (set-process-sentinel
;;                proc
;;                (lambda (process _event)
;;                  (unless (process-live-p process)
;;                    (with-current-buffer (process-buffer process)
;;                      (let ((output (buffer-substring-no-properties (point-min) (point-max))))
;;                        (kill-buffer (current-buffer))
;;                        (funcall callback output)))))))))
;;       (t
;;        ;; Handle any kind of error
;;        (funcall callback (format "An error occurred: %s" error)))))
;;
;;   (add-to-list 'gptel-tools
;;                (gptel-make-tool
;;                 :function #'run_async_command
;;                 :name "run_async_command"
;;                 :description "Run an async command."
;;                 :args (list
;;                        '(:name "command"
;;                                :type "string"
;;                                :description "Command to run."))
;;                 :category "command"
;;                 :async t
;;                 :include t))
;;
;;   (defun gptel-read-documentation (symbol)
;;     "Read the documentation for SYMBOL, which can be a function or variable."
;;     (let ((sym (intern symbol)))
;;       (cond
;;        ((fboundp sym)
;;         (documentation sym))
;;        ((boundp sym)
;;         (documentation-property sym 'variable-documentation))
;;        (t
;;         (format "No documentation found for %s" symbol)))))
;;
;;   (add-to-list 'gptel-tools
;;                (gptel-make-tool
;;                 :name "read_documentation"
;;                 :function #'gptel-read-documentation
;;                 :description "Read the documentation for a given function or variable"
;;                 :args (list '(:name "name"
;;                                     :type string
;;                                     :description "The name of the function or variable whose documentation is to be retrieved"))
;;                 :category "emacs"))
;;
;;   (gptel-make-preset 'gpt4coding
;;                      :description "A preset optimized for coding tasks"
;;                      :backend "Copilot"
;;                      :model 'claude-3.7-sonnet-thought
;;                      :system "You are an expert coding assistant. Your role is to provide high-quality code solutions, refactorings, and explanations."
;;                      :tools (mapcar (lambda (tool) (oref tool name)) gptel-tools))
;;   (gptel-make-preset 'websearch
;;                      :description "A preset for quick web searches"
;;                      :backend "Copilot"
;;                      :model 'gemini-2.5-pro-preview-06-05
;;                      :system "You are a web search assistant. Your role is to quickly find and summarize information from the web.")
;;
;;   (with-eval-after-load 'gptel
;;     (add-to-list 'gptel-directives '(mentor . "You are a large language model, a seasoned programmer, and a mentor. Provide succinct yet thorough explanations and point out caveats where applicable."))
;;     (add-to-list 'gptel-directives '(tech-compare . "I want you to act as a software developer tech reviewer. I will give you the name of a new piece of technology and you will provide me with an in-depth review - including pros, cons, features, and comparisons to other technologies on the market. I want you to also research on how overall market feels about the product. Please also outline any alternatives that's better, why it's better, and why it's percieved better by the market."))
;;     (ra/keymap-set gptel-mode-map
;;       "C-c C-g" #'gptel-abort)))
;;
;; (elpaca (llm-tool-collection :host github :repo "skissue/llm-tool-collection")
;;   (with-eval-after-load 'gptel
;;     (require 'llm-tool-collection)
;;     (mapcar (##add-to-list 'gptel-tools (apply #'gptel-make-tool %))
;;           (llm-tool-collection-get-all))))

(elpaca (acp :host github :repo "xenodium/acp.el")
  (setopt acp-logging-enabled t))

(elpaca agent-shell
  (autoload #'agent-shell-opencode-start-agent "agent-shell" nil t)
  (autoload #'agent-shell-anthropic-start-claude-code "agent-shell" nil t)
  (with-eval-after-load 'mise
    (define-advice agent-shell-opencode-start-agent (:around (fn &rest _) mise-propagate-env)
      "wrap `agent-shell-opencode-start-agent' with `mise-propagate-env'"
      (mise-propagate-env fn))
    (define-advice agent-shell-anthropic-start-claude-code (:around (fn &rest _) mise-propagate-env)
      "wrap `agent-shell-opencode-start-agent' with `mise-propagate-env'"
      (mise-propagate-env fn)))

  (setq agent-shell-mcp-servers
        '(((name . "notion")
           (type . "http")
           (headers . [])
           (url . "https://mcp.notion.com/mcp"))))

  (defvar ra/consult-source-agent-shell
    (list :name     "Agent Shells"
          :narrow   ?a
          :history  'buffer-name-history
          :category 'buffer
          :state    #'consult--buffer-state
          :hidden t
          :items    (lambda () (consult--buffer-query
                                :mode 'agent-shell-mode
                                :sort 'visibility
                                :as #'buffer-name)))

    "Kiro buffer list for consult-buffer.")

  (with-eval-after-load 'consult
    (add-to-list 'consult-buffer-sources 'ra/consult-source-agent-shell)))

(elpaca agent-recall
  (setopt agent-recall-search-paths '("~/projects")

          agent-recall-search-function 'deadgrep
          agent-recall-browse-sort 'modified-desc))

(elpaca (agent-review :host github :repo "nineluj/agent-review"))

(elpaca (agent-shell-attention :host github :repo "ultronozm/agent-shell-attention.el")
  (with-eval-after-load 'agent-shell
    (setopt agent-shell-attention-notify-function #'agent-shell-attention-notify-default)
    (agent-shell-attention-mode 1)))

;; Chat frontend: require exactly one of +ai-pilish or +ai-phimacs, then restart.
;; (require '+ai-pilish)
(require '+ai-phimacs)

(provide '+ai)
;;; +ai.el ends here
