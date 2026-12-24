;;; +mappings-modal.el --- Modal Editing in Emacs    -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is not part of GNU Emacs

;;; Commentary:

;; Tried:
;;   Meow: very good, especially `beacon-mode', but not working
;;         great with puni, and missing mwim navigation goodies
;;         (look at https://github.com/meow-edit/meow/blob/master/TUTORIAL.org)
;;         we could maybe use (setq meow--kbd-* #'puni-*)
;;   XFK: it's so hard to make it work with my muscle memory. It feels
;;         like `meow' integrates better with emcas ecosystem


;;; Code:

(elpaca embrace
  (add-hook 'org-mode-hook #'embrace-org-mode-hook)
  ;; See https://github.com/meow-edit/meow/discussions/273#discussioncomment-3158654
  (defun embrace-markdown-mode-hook ()
    (require 'embrace)
    (dolist (lst '((?* "*" . "*")
                   (?\ "\\" . "\\")
                   (?$ "$" . "$")
                   (?/ "/" . "/")))
      (embrace-add-pair (car lst) (cadr lst) (cddr lst))))
  (add-hook 'markdown-mode-hook 'embrace-markdown-mode-hook))

(defun ra/meow-next-thing-or-extend (thing type n)
  "run `meow-next-thing', extend if called with `universal-argument'"
  (if (equal current-prefix-arg '(4))
      (thread-first (meow--make-selection `(expand . ,type) (point) (point))
                    (meow--select t)))
  (meow-next-thing thing type n))

;;;###autoload
(defun ra/meow-block-to-block (arg)
  "Run `meow-block' initially, and `meow-to-block' for next invocation"
  (interactive "P")
  (if meow--selection
      (meow-to-block arg)
    (meow-block arg)))

;;;###autoload
(defun ra/meow-next-word-expand (n)
  "`meow-next-word' but expand selection"
  (interactive "p")
  (unless (equal 'word (cdr (meow--selection-type)))
    (meow--cancel-selection))
  (thread-first (meow--make-selection '(expand . word)
                                      (if (region-active-p) (mark) (point))
                                      (point))
                (meow--select))
  (meow-next-word 1))

;;;###autoload
(defun ra/meow-yank-grab ()
  "Yank or replace region with secondary selection"
  (interactive)
  (let* ((rbeg (region-beginning))
         (rend (region-end))
         (str (meow--second-sel-get-string))
         ;; (next-marker (make-marker))
         )
    ;; (move-marker next-marker (overlay-end mouse-secondary-overlay))
    (when (region-active-p) (delete-region rbeg rend))
    (insert str)))

;;;###autoload
(defun ra/meow-right-or-expand (arg)
  "`meow-right', but expand on expansion and don't change the expansion type."
  (interactive "P")
  (let ((current-prefix-arg nil))
    (if arg
      (meow-right-expand)
    (meow-right))))

;;;###autoload
(defun ra/meow-left-or-expand (arg)
  "`meow-left', but expand on expansion and don't change the expansion type."
  (interactive "P")
  (let ((current-prefix-arg nil))
    (if arg (meow-left-expand) (meow-left))))

;;;###autoload
(defun ra/meow-next-or-expand (arg)
  "`meow-next', but expand on expansion and don't change the expansion type."
  (interactive "P")
  (unless (equal '(expand . char) (meow--selection-type))
    (meow--cancel-selection))
  (let ((current-prefix-arg nil))
    (pcase arg
      ('(4) (meow-next-expand 1))
      ('(8) (goto-char (point-max)))
      (_ (meow-next (prefix-numeric-value arg))))))

;;;###autoload
(defun ra/meow-prev-or-expand (arg)
  "`meow-prev', but expand on expansion and don't change the expansion type."
  (interactive "P")
  (unless (equal 'expand (car (meow--selection-type)))
    (meow--cancel-selection))
  (cond
   ((meow--with-universal-argument-p arg)
    (goto-char (point-min)))
   (t
    (setq this-command #'previous-line)
    (meow--execute-kbd-macro meow--kbd-backward-line))))

(defun ra/meow-forward-list ()
  (interactive)
  (condition-case err
      (ra/meow-next-thing-or-extend 'list 'list 1)
    (scan-error
     (backward-up-list)
     (ra/meow-next-thing-or-extend 'list 'list 1))))

(defun ra/meow-backward-list ()
  (interactive)
  (condition-case err
      (ra/meow-next-thing-or-extend 'list 'list -1)
    (scan-error
     (backward-up-list)
     (ra/meow-next-thing-or-extend 'list 'list -1))))

(defun ra/meow-mwim-beginning ()
  (interactive)
  (require 'mwim)
  (if (not (bolp))
      (mwim-beginning)
    (when (meow--selection-type) (previous-line))
    (mwim-beginning-of-line))
  (unless (equal '(expand . line) (meow--selection-type))
    (meow--cancel-selection)
    (thread-first
      (meow--make-selection '(expand . line) (pos-eol) (point) t)
      (meow--select t))))

(defun ra/meow-mwim-end ()
  (interactive)
  (require 'mwim)
  (if (not (eolp))
      (mwim-end)
    (when (meow--selection-type) (next-line))
    (mwim-end-of-line))
  (unless (equal '(expand . line) (meow--selection-type))
    (meow--cancel-selection)
    (thread-first
      (meow--make-selection '(expand . line) (pos-bol) (point) t)
      (meow--select t))))

(defmacro ra/meow--cancel-sel-cmd (fn-or-interactive-spec &rest body)
  "like `ra/cmd-2', but runs `meow--cancel-selection' first"
  `(ra/cmd-2 ,fn-or-interactive-spec (meow--cancel-selection) ,@body))

;;;###autoload
(defun meow-setup ()
  (el-patch-defun meow-change-save ()
    (interactive)
    (let ((select-enable-clipboard meow-use-clipboard))
      ((el-patch-swap when if) (and (meow--allow-modify-p) (region-active-p))
       (el-patch-wrap 1 0
         (progn
           (el-patch-add (setq this-command #'meow-change-save))
           (el-patch-wrap 1 0
             (meow--with-selection-fallback
              (kill-region (region-beginning) (region-end))
              (meow--switch-state 'insert)
              (setq-local meow--insert-pos (point))))))
       (el-patch-add
         (kill-region (point) (1+ (point)))
         (meow--switch-state 'insert)))))

  (setq meow-cheatsheet-layout meow-cheatsheet-layout-dvorak)
  (setopt meow--kbd-raise-sexp #'puni-raise)
  (ra/keymap-set mode-specific-map
    "?" #'meow-cheatsheet) ;; test
  ;; custom keybinding for motion state
  (meow-motion-define-key
   '("<escape>" . ignore)
   '("SPC" . nil)
   '("M-SPC" . meow-keypad))
  (ra/keymap-set meow-keypad-state-keymap
    "C-g" #'meow-keypad-quit)
  (meow-normal-define-key
   '("0" . meow-expand-0)
   '("9" . meow-expand-9)
   '("8" . meow-expand-8)
   '("7" . meow-expand-7)
   '("6" . meow-expand-6)
   '("5" . meow-expand-5)
   '("4" . meow-expand-4)
   '("3" . meow-expand-3)
   '("2" . meow-expand-2)
   '("1" . meow-expand-1)
   '("a" . ra/meow-mwim-beginning)
   '("A" . meow-M-x)
   '("b" . meow-back-word)
   '("B" . meow-back-symbol)
   '("c" . meow-change-save)
   '("C" . ra/meow-yank-grab)
   '("d" . meow-delete)
   '("D" . meow-backward-delete)
   '("e" . ra/meow-mwim-end)
   '("E" . meow-goto-line)
   `("f" . ,(ra/meow--cancel-sel-cmd embark-dwim))
   '("F" . embark-act)
   '("g" . meow-cancel-selection)
   '("G" . meow-grab)
   '("h" . ra/meow-left-or-expand)
   '("H" . ignore)
   '("i" . meow-insert)
   '("I" . meow-open-above)
   '("j" . meow-join)
   `("J" . ,(cmd!! meow-join -1))
   '("k" . meow-kill)
   '("K" . meow-save)
   '("l" . ignore)
   '("L" . ignore)
   '("m" . meow-mark-word)
   '("M" . meow-mark-symbol)
   '("n" . ra/meow-next-or-expand)
   '("N" . ra/meow-forward-list)
   '("o" . meow-open-below)
   '("O" . ra/switch-window)
   '("p" . ra/meow-prev-or-expand)
   '("P" . ra/meow-backward-list)
   '("q" . meow-quit) ;;potential remove
   '("r" . meow-replace)
   '("R" . meow-swap-grab)
   '("s" . meow-search)
   `("S" . embrace-commander)
   '("t" . ra/meow-right-or-expand)
   '("T" . ignore)
   '("u" . meow-block)
   '("U" . ra/meow-block-to-block)
   '("v" . meow-page-down)
   '("V" . meow-page-up)
   '("w" . meow-next-word)
   '("W" . meow-next-symbol)
   '("x" . "C-x")
   '("X" . meow-sync-grab)
   '("y" . meow-yank)
   '("Y" . meow-yank-pop)
   `("z" . meow-reverse)
   '("Z" . meow-pop-selection)
   `("C-z" . ,(ra/meow--cancel-sel-cmd avy-goto-char-timer))
   '("'" . ra/meow-kmacro)
   '("/" . meow-undo)
   '("?" . undo-fu-only-redo)
   '("\"" . meow-end-or-call-kmacro)
   '("-" . negative-argument)
   '("_" . meow-universal-argument)
   '(";" . meow-comment)
   '(":" . agent-shell)
   '("," . meow-bounds-of-thing)
   '("." . meow-inner-of-thing)
   '("<" . meow-beginning-of-thing)
   '(">" . meow-end-of-thing)
   '("!" . ra/shell-command)
   '("#" . eat-project-other-window)
   '("$" . ra/eshell-or-project-eshell)
   '("%" . meow-query-replace)
   '("<escape>" . ignore))
  (set-face-attribute 'meow-position-highlight-number nil :background "#005000" :foreground "#fcf7ef")
  (add-to-list 'meow-grab-fill-commands #'anzu-query-replace-regexp)
  (add-to-list 'meow-grab-fill-commands #'anzu-query-replace)
  (setopt meow-expand-hint-remove-delay 0
          meow-use-clipboard t))

;;;###autoload
(defun ra/meow-kmacro ()
  "Run kmacro function based on mode.
NORMAL: toggle kmacro state using `meow-start-kmacro' and `meow-end-or-call-kmacro'.
BEACON: toggle kmacro state using `meow-beacon-start' and `meow-end-or-call-kmacro'."
  (interactive)
  (cond ((and meow-beacon-mode meow--beacon-defining-kbd-macro) (meow-end-or-call-kmacro))
        (meow-beacon-mode (meow-beacon-start))
        (defining-kbd-macro (meow-end-or-call-kmacro))
        (t (meow-start-kmacro))))

(elpaca meow
  (require 'meow)
  (meow-setup)
  (meow-global-mode 1)

  (defvar ra/meow--macrostep-setup nil)

  (defun ra/meow--macrostep-hook-function ()
    "Switch meow state when entering/leaving macrostep-mode"
    (if (bound-and-true-p macrostep-mode)
        (meow--switch-to-motion)
      (meow--switch-to-normal)))

  (defun ra/meow--setup-macrostep (enable)
    "Setup macrostep. ENABLE non-nil means turn on shim."
    (setq ra/meow--macrostep-setup enable)
    (if enable
        (add-hook 'macrostep-mode-hook #'ra/meow--macrostep-hook-function)
      (remove-hook 'macrostep-mode-hook #'ra/meow--macrostep-hook-function)))

  (with-eval-after-load "macrostep" (ra/meow--setup-macrostep t))
  (add-hook 'ediff-mode-hook #'meow-motion-mode)

  (add-to-list 'meow-mode-state-list '(agent-shell-diff-mode . motion)))

(provide '+mappings-modal)
;;; +mappings-modal.el ends here
