;;; +edit.el --- editing related plugins             -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ricky Anderson

;; Author: Ricky Anderson <randerson@fedora>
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

(elpaca anzu
  (global-anzu-mode 1)
  (ra/keymap-set (current-global-map)
    "<remap> <query-replace>" #'anzu-query-replace
    "<remap> <query-replace-regexp>" #'anzu-query-replace-regexp)
  (ra/keymap-set isearch-mode-map
    "<remap> <isearch-query-replace>" #'anzu-isearch-query-replace
    "<remap> <isearch-query-replace-regexp>" #'anzu-isearch-query-replace-regexp))

(elpaca ialign
  (autoload 'ialign "ialign")
  (ra/keymap-set (current-global-map)
    "C-c |" #'ialign)
  (setopt ialign-initial-regexp "\\(\\s-*\\)"))

(elpaca substitute
  (require 'substitute)
  (setopt substitute-post-replace-functions #'substitute-report-operation)

  (defun ra/rename-symbol ()
    "Run rename symol based on context. Use `eglot-rename' when eglot is on,
otherwise, use `substitute-target-in-buffer'"
    (interactive)
    (call-interactively
     (cond ((and (fboundp 'eglot-managed-p) (eglot-managed-p)) #'eglot-rename)
           ((bound-and-true-p lsp-managed-mode) #'lsp-rename)
           (t #'substitute-target-in-buffer))))

  (defvar-keymap ra/substitute-map
    :doc "Keymap for substitute package"
    :prefix 'ra/substitute-map
    "," #'ra/rename-symbol
    "C-," #'ra/rename-symbol
    "n" #'substitute-target-below-point
    "p" #'substitute-target-above-point
    "d" #'substitute-target-in-defun
    "b" #'substitute-target-in-buffer))

(elpaca copy-as-format)

(elpaca easy-kill
 (ra/keymap-set (current-global-map)
    "<remap> <kill-ring-save>" #'easy-kill))

(elpaca easy-kill-extras
  (setopt easy-kill-alist '((?w word           " ")
                            (?s sexp           "\n")
                            (?l list           "\n")
                            (?f filename       "\n")
                            (?d defun          "\n\n")
                            (?D defun-name     " ")
                            (?e line           "\n")
                            (?h buffer "")
                            (?< buffer-before-point "")
                            (?> buffer-after-point "")
                            (?b buffer-file-name))))

(elpaca expand-region)
(elpaca multiple-cursors
  (with-eval-after-load 'multiple-cursors
    (ra/keymap-set mc/keymap
      "C->" #'mc/mark-next-like-this
      "C-<" #'mc/mark-prev-like-this)))

;; Rectangle functions
(defun ra/yank-rectangle-to-string (separator wrap-str)
  "Yank the `killed-rectangle', but do a `string-join' with separator
first, and wrap it in `wrap-str'."
  (interactive "sSeparator: \nsWrap each word with: ")
  (insert (string-join
           (mapcar (lambda (rect-str)
                     (format "%s%s%s"
                             wrap-str
                             (substring-no-properties rect-str)
                             wrap-str))
                   killed-rectangle)
           separator)))

(defun ra/kill-new-rectangle-to-string (separator wrap-str beg end)
  "`kill-new' on a rectangle, but do a `string-join' with separator
first, and wrap it in `wrap-str'."
  (interactive "sSeparator: \nsWrap each word with: \nr")
  (kill-new (string-join
             (mapcar (lambda (rect-str)
                       (format "%s%s%s"
                               wrap-str
                               (substring-no-properties rect-str)
                               wrap-str))
                     (extract-rectangle beg end))
             separator)))

;; (elpaca kmacro-x
;;   (ra/keymap-set (current-global-map)
;;  "C->" #'kmacro-x-mc-mark-next
;;  "C-<" #'kmacro-x-mc-mark-previous))

(elpaca iedit
  (defun ra/iedit-down-to-occurrence (beg end)
    "Start `iedit-mode' but only mark current and next occurrence."
    (interactive (list (if (use-region-p) (use-region-beginning) (car (bounds-of-thing-at-point 'symbol)))
                       (if (use-region-p) (use-region-end) (cdr (bounds-of-thing-at-point 'symbol)))))
    (if (bound-and-true-p iedit-mode)
        (iedit-expand-down-to-occurrence)
      (iedit-mode)
      (iedit-restrict-region beg end)))

  (defun ra/iedit-up-to-occurrence (beg end)
    "Start `iedit-mode' but only mark current and previous occurrence."
    (interactive (list (if (use-region-p) (use-region-beginning) (car (bounds-of-thing-at-point 'symbol)))
                       (if (use-region-p) (use-region-end) (cdr (bounds-of-thing-at-point 'symbol)))))
    (if (bound-and-true-p iedit-mode)
        (iedit-expand-up-to-occurrence)
      (iedit-mode)
      (iedit-restrict-region beg end)))

  (ra/keymap-set (current-global-map)
    "C-," #'iedit-mode
    "C->" #'ra/iedit-down-to-occurrence
    "C-<" #'ra/iedit-up-to-occurrence)

  (with-eval-after-load 'isearch
    (ra/keymap-set isearch-mode-map
      "C-," #'iedit-mode-from-isearch))

  (with-eval-after-load 'iedit-mode
    (with-eval-after-load '+mappings
      (defun ra/iedit-quit ()
        "Function to quit `iedit-mode'."
        (when iedit-mode
          (save-excursion
            (deactivate-mark)
            (iedit-mode))
          t))
      (add-hook 'ra/keyboard-quit-hook #'ra/iedit-quit 80))))

(elpaca crux
  (require 'crux)
  (ra/keymap-set (current-global-map)
    "<remap> <kill-whole-line>" #'crux-kill-whole-line)
  (crux-with-region-or-buffer indent-region)
  (crux-with-region-or-line kill-ring-save))

(elpaca mwim
  (ra/keymap-set (current-global-map)
    "<remap> <move-beginning-of-line>" #'mwim-beginning
    "<remap> <move-end-of-line>" #'mwim-end))

(elpaca separedit
  (ra/keymap-set (current-global-map)
    "C-c '" #'separedit)
  (setopt separedit-preserve-string-indentation t
          separedit-continue-fill-column t
          separedit-write-file-when-execute-save t)
  ;; super-save's idle commit re-adds stripped prefixes in the live edit buffer,
  ;; so the real commit then doubles them
  (defun ra/separedit-disable-super-save ()
    (setq-local super-save-handle-edit-indirect nil))
  (add-hook 'separedit-buffer-creation-hook #'ra/separedit-disable-super-save))

(elpaca move-text
  (defun indent-region-advice (&rest _)
    (let ((deactivate deactivate-mark))
      (if (region-active-p)
          (indent-region (region-beginning) (region-end))
        (indent-region (line-beginning-position) (line-end-position)))
      (setq deactivate-mark deactivate)))

  (advice-add 'move-text-up :after 'indent-region-advice)
  (advice-add 'move-text-down :after 'indent-region-advice)

  (defun ra/move-text-fix-eol (args)
    "fix move-text not marking eol when already marking the whole line"
    (cl-destructuring-bind (start end n) args
      (if (and start
               end
               (let ((point<mark (< (point) (mark)))
                     check)
                 (when (not point<mark) (exchange-point-and-mark))
                 (setq check (bolp))
                 (exchange-point-and-mark)
                 (and check
                      (eolp)
                      (not (bolp)))))
          (progn
            (forward-char 1)
            (list start (1+ end) n))
        (list start end n))))

  (define-advice move-text-up (:filter-args (args) fix-region-mark-eol)
    (ra/move-text-fix-eol args))
  (define-advice move-text-down (:filter-args (args) fix-region-mark-eol)
    (ra/move-text-fix-eol args)))

(provide '+edit)
;;; +edit.el ends here
