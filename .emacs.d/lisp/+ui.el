;;; +ui.el --- UI Theming and Configuration           -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is not part of GNU Emacs

;;; Commentary:

;;

;;; Code:

(setopt cursor-type 'bar
        truncate-lines t)

(line-number-mode 1)
(column-number-mode 1)
(size-indication-mode 1)

(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)
(horizontal-scroll-bar-mode -1)

(setopt use-default-font-for-symbols nil
        face-font-rescale-alist '(("-cdac$" . 1.0)
                                  ("Sarasa" . 1.2)))

;; Test fonts
;; aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
;; iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii
;; 云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云云
;; 雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲雲
;; ㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞㄞ
;; ああああああああああああああああああああああああああああああああああああああああ
;; 가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가가
;; aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
;; ●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●●
;; ○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○○
;; ────────────────────────────────────────────────────────────────────────────────
;; ││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││││
;; ├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├├
;; └└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└└
;; The quick brown fox jumps over the lazy dog.‘’“”
;; ABC.DEF.GHI.JKL.MNO.PQRS.TUV.WXYZ abc.def.ghi.jkl.mno.pqrs.tuv.wxyz
;; !iIlL17|¦ ¢coO08BDQ $5SZ2zs ∂96µm float il1[]={1-2/3.4,5+6=7/8%90};
;; 1234567890 ,._-+= >< «¯-¬_» ~–÷+× {*}[]()<>`+-=$/#_%^@\&|~?'" !,.;:
;; G6Qg9q¶ Þẞðþſß ΓΔΛαβγδιλμνξπτυφχψ ЖЗКНРУЭЯавжзклмнруфчьыэя <= != ==

(defun ra/set-font (&optional frame)
  "Set font configurations. FRAME determine the frame to set the font"
  (set-face-font 'default "monospace-10" frame)
  ;; (set-fontset-font "fontset-default" 'unicode (font-spec :family "monospace") frame 'prepend)
  ;; (dolist  '(kana han cjk-misc hangul kanbun bopomofo))
  ;;    (set--font "fontset-default" charset
  ;;                      (font-spec :family "Sarasa Term SC")
  ;;                      frame 'prepend))
  )

(ra/set-font)

;; Big font mode, inspired by https://github.com/doomemacs/doomemacs/blob/master/lisp/lib/fonts.el#L163
(define-minor-mode ra/big-font-mode
  "Toggle big font mode."
  :init-value nil
  :global t
  :lighter " BIG"
  (if ra/big-font-mode
      (progn
        (set-face-attribute 'default nil :height 120)
        (set-face-attribute 'fixed-pitch nil :height 120))
    (progn
      (set-face-attribute 'default nil :height 100)
      (set-face-attribute 'fixed-pitch nil :height 100))))

(define-minor-mode ra/small-font-mode
  "Toggle big font mode."
  :init-value nil
  :global t
  :lighter " SMALL"
  (when ra/big-font-mode
    (ra/big-font-mode -1))
  (if ra/small-font-mode
      (progn
        (set-face-attribute 'default nil :height 80)
        (set-face-attribute 'fixed-pitch nil :height 80))
    (progn
      (set-face-attribute 'default nil :height 100)
      (set-face-attribute 'fixed-pitch nil :height 100))))

(add-hook 'after-make-frame-functions #'ra/set-font)

(elpaca ligature
  (ligature-set-ligatures t '("<---" "<--"  "<<-" "->>" "<-" "->" "-->" "--->" "<->" "<-->" "<--->" "<---->" "<!--"
                              "<==" "<===" "<=" "=>" "=>>" "==>" "===>" ">=" "<=>" "<==>" "<===>" "<====>" "<!---"
                              "<~~" "<~" "~>" "~~>" "::" ":::" "==" "!=" "===" "!=="
                              ":=" ":-" ":+" "<*" "<*>" "*>" "<|" "<|>" "|>" "+:" "-:" "=:" "<******>" "++" "+++"))
  (global-ligature-mode 1))

(elpaca nerd-icons
  (setopt nerd-icons-scale-factor 1
          nerd-icons-font-family "IosevraRelaxed Nerd Font"))

(elpaca visual-fill-column
  ;; modern width, always set-able using \\[set-fill-column] (C-x f)
  (setopt fill-column 120
		  visual-fill-column-enable-sensible-window-split t)
  (add-hook 'visual-line-mode-hook #'visual-fill-column-for-vline))

(elpaca (hl-todo :depth nil)
  (global-hl-todo-mode 1))
(elpaca consult-todo)

(elpaca ef-themes
  (setopt ef-themes-mixed-fonts t
          ef-themes-variable-pitch-ui t
          ef-themes-headings ; read the manual's entry or the doc string
          (quote ((0 variable-pitch 1.3)
                  (1 variable-pitch 1.3)
                  (2 variable-pitch 1.2)
                  (3 variable-pitch 1.1)
                  (t variable-pitch 1))))

  (with-eval-after-load 'org
    (set-face-attribute 'org-quote nil :slant 'italic))

  (defun my-ef-themes-hl-todo-faces ()
    "Configure `hl-todo-keyword-faces' with Ef themes colors.
The exact color values are taken from the active Ef theme.
Taken from: https://protesilaos.com/emacs/ef-themes#h:19c549dc-d13f-45c4-a727-3618591d5c4f"
    (ef-themes-with-colors
      (setopt hl-todo-keyword-faces
              `(("HOLD" . ,yellow)
                ("TODO" . ,red)
                ("NEXT" . ,blue)
                ("THEM" . ,magenta)
                ("PROG" . ,cyan-warmer)
                ("OKAY" . ,green-warmer)
                ("DONT" . ,yellow-warmer)
                ("FAIL" . ,red-warmer)
                ("BUG" . ,red-warmer)
                ("DONE" . ,green)
                ("NOTE" . ,blue-warmer)
                ("KLUDGE" . ,cyan)
                ("HACK" . ,cyan)
                ("TEMP" . ,red)
                ("FIXME" . ,red-warmer)
                ("XXX+" . ,red-warmer)
                ("REVIEW" . ,red)
                ("DEPRECATED" . ,yellow-faint)))))

  (defun ra/ef-themes-overrides ()
    "Override ef-themes face definitions."
    (my-ef-themes-hl-todo-faces)
    (ef-themes-with-colors
      (custom-set-faces `(header-line ((,c ( :family "monospace"
                                             :box ( :line-width 4
                                                    :color ,bg-dim
                                                    :style nil))))))
      (custom-set-faces `(mc/cursor-bar-face ((,c ( :height 1
                                                    :background ,(face-attribute 'cursor :background))))))))

  (add-hook 'ef-themes-post-load-hook #'ra/ef-themes-overrides)
  (add-hook 'csv-mode-hook #'ra/ef-themes-overrides)
  (add-hook 'sqlite-mode-hook #'ra/ef-themes-overrides)

  (mapc #'disable-theme custom-enabled-themes)
  (ef-themes-select 'ef-cyprus))

(elpaca doom-modeline
  (doom-modeline-mode 1)
  (setopt doom-modeline-height 24
          doom-modeline-bar-width 4
          doom-modeline-buffer-file-name-style 'truncate-with-project
          doom-modeline-indent-info t
          doom-modeline-total-line-number t
          doom-modeline-buffer-encoding 'nondefault))

;; (elpaca spacious-padding
;;   (setopt spacious-padding-widths '( :internal-border-width 15
;;                                      :header-line-width 4
;;                                      :mode-line-width 3
;;                                      :tab-width 4
;;                                      :right-divider-width 10
;;                                      :scroll-bar-width 1))
;;
;;   (add-hook 'after-make-frame-functions
;;             (lambda (frame)
;;               (let-alist (json-read-from-string
;;                           (shell-command-to-string "hyprctl -j getoption animations:enabled"))
;;                 (spacious-padding-mode (if (equal .bool t) 1 -1)))
;;
;;               (setq spacious-padding--internal-border-width 0
;;                     spacious-padding--right-divider-width 0))))

(elpaca (dired-plus :host github :repo "emacsmirror/dired-plus" :main "dired+.el"))

(defvar ra/dirvish-hide-details-attributes
  '(subtree-state nerd-icons collapse))
(defvar ra/dirvish-hide-details-previous-attributes
  nil)

(define-minor-mode ra/dirvish-hide-details-mode
  "Toggle dirvish-hide-details"
  :init-value nil
  :lighter " Dirvish-Hide-Details"
  :global t
  (if ra/dirvish-hide-details-mode
      (progn
        (setq ra/dirvish-hide-details-previous-attributes dirvish-attributes)
        (setq dirvish-attributes ra/dirvish-hide-details-attributes)
        (revert-buffer))
    (setq dirvish-attributes ra/dirvish-hide-details-previous-attributes)
    (revert-buffer)))

(elpaca (dirvish :host github :repo "latiagertrutis/dirvish")
  (dirvish-override-dired-mode)
  (dirvish-peek-mode)
  (setopt dirvish-quick-access-entries '(("h" "~/"                          "Home")
                                         ("d" "~/Downloads/"                "Downloads")
                                         ("v" "~/Videos/"                   "Videos")
                                         ("p" "~/Pictures/"                 "Pictures")
                                         ("m" "/mnt/"                       "Drives")
                                         ("t" "~/.local/share/Trash/files/" "TrashCan")
                                         (". ." "~/.dotfiles"               "Dotfiles")
                                         (". r" "~/.root-dotfiles"          "Root Dotfiles")))
  (setopt dirvish-mode-line-format '(:left (sort file-size symlink) :right (omit yank index))
          dirvish-header-line-format '(:left (path) :right (vc-info file-modes file-user))
          dirvish-attributes '(nerd-icons file-time file-size collapse subtree-state vc-state git-msg)
          dired-listing-switches "-l --almost-all --human-readable --group-directories-first --no-group"
          dirvish-reuse-session t
          dirvish-header-line-height '(20 . 25)
          dirvish-use-header-line 'global)

  (ra/keymap-set dirvish-mode-map
    "b" #'dired-up-directory
    "a" #'dirvish-quick-access
    "TAB" #'dirvish-subtree-toggle
    "M-f" #'dirvish-history-go-forward
    "M-b" #'dirvish-history-go-backward
    "M-l" #'dirvish-ls-switches-menu
    "M-m" #'dirvish-mark-menu
    "M-t" #'dirvish-layout-toggle
    "M-s" #'dirvish-setup-menu
    "M-e" #'dirvish-emerge-menu
    "j" #'dirvish-fd-jump

    "$" #'eshell
    "M-$" #'eshell
    "(" #'ra/dirvish-hide-details-mode

    "y" #'dirvish-yank-menu ; `dired-show-file-type' is accessible from `dirfish-file-info-menu'
    "N" #'dirvish-narrow    ; `dired-do-man' is less used command
    "^" #'dirvish-history-last
    "h" #'dirvish-history-jump ; `describe-mode' can be accessed from `help-map'
    "s" #'dirvish-quicksort    ; supersedes `dired-sort-toggle-or-edit'
    "v" #'dirvish-vc-menu      ; `dired-view-file' is superseded by preview and `dired-find-file'

    ;; if no marked files, similar to `dired-find-file'. We can have
    ;; both "f" and "F" key on single key, thus freeing one for
    ;; `dirvish-file-info-menu'.
    ;; Other than that, "RET" is also `dired-find-file'.
    "f" #'dired-do-find-marked-files
    "F" #'dirvish-file-info-menu))

(with-eval-after-load 'image-dired
  (setopt image-dired-cmd-create-thumbnail-options '("-s" "%w" "-o" "%t" "%f")
          image-dired-cmd-create-standard-thumbnail-options '("-s" "%w" "-o" "%t" "%f")
          image-dired-cmd-create-thumbnail-program "vipsthumbnail"))

(elpaca diredfl
  (add-hook 'dired-mode-hook #'diredfl-mode)
  (add-hook 'dirvish-directory-view-mode #'diredfl-mode)
  (with-eval-after-load 'diredfl (set-face-attribute 'diredfl-dir-name nil :bold t)))

(elpaca page-break-lines
  (setopt page-break-lines-modes '( emacs-lisp-mode lisp-mode scheme-mode compilation-mode outline-mode
                                    help-mode lisp-data-mode emacs-news-mode))
  (global-page-break-lines-mode 1))

(require '+ui-dashboard)

(elpaca hide-mode-line)

(elpaca breadcrumb
  (setopt breadcrumb-imenu-max-length 1.0)
  (with-eval-after-load 'breadcrumb
    (set-face-attribute 'breadcrumb-face nil :height 0.9)
    (set-face-attribute 'breadcrumb-imenu-leaf-face nil :height 0.9))

  (define-minor-mode ra/breadcrumb-local-mode ""
    :init-value nil
    (if ra/breadcrumb-local-mode (add-to-list 'header-line-format '(:eval (breadcrumb-imenu-crumbs)))
      (setq header-line-format (delete '(:eval (breadcrumb-imenu-crumbs)) header-line-format))))

  (define-globalized-minor-mode ra/breadcrumb-mode ra/breadcrumb-local-mode
    (lambda ()
      (unless (or (minibufferp)
                  (not (buffer-file-name))
                  (null (breadcrumb-project-crumbs)))
        (ra/breadcrumb-local-mode 1)))))

;; Zone (screensaver)
(define-advice zone (:around (orig-fn &rest _) "zone-all-buffer")
  (save-window-excursion
    (let ((op-win (car (window-list))))
      (mapc (lambda (w)
              (with-selected-window w
                (set-window-dedicated-p w nil)
                (switch-to-buffer "*zone*")))
            (cdr (window-list)))
      (with-selected-window op-win
        (set-window-dedicated-p op-win nil)
        (funcall orig-fn)))))

;; Disable zone
;; (add-hook 'server-after-make-frame-hook (lambda () (require 'zone) (zone-when-idle 900)))

(elpaca (commentize-conflict :host github :repo "zk-phi/commentize-conflict")
  (add-hook 'prog-mode-hook #'commentize-conflict-mode))

(elpaca (indent-bars :host github :repo "jdtsmith/indent-bars")
  (setopt indent-bars-treesit-support t
          indent-bars-treesit-ignore-blank-lines-types '("module")
          indent-bars-treesit-scope '((python function_definition class_definition for_statement
                                              if_statement with_statement while_statement)
                                      (yaml block_mapping))

          indent-bars-color '(highlight :face-bg t :blend 1.0)
          indent-bars-pattern ". . . . "
          indent-bars-width-frac 0.1
          indent-bars-pad-frac 0.1
          indent-bars-zigzag nil
          indent-bars-color-by-depth '(:regexp "outline-\\([0-9]+\\)" :blend 0.2)
          indent-bars-highlight-current-depth '(:pattern "." :blend 1) ; pump up the BG blend on current
          indent-bars-display-on-blank-lines t))

(elpaca emojify
  (setq emojify-emoji-set "twemoji-v2")

  (with-eval-after-load 'vertico
    (defvar +vertico-transform-functions nil)

    (cl-defmethod vertico--format-candidate :around
      (cand prefix suffix index start &context ((not +vertico-transform-functions) null))
      (dolist (fun (ensure-list +vertico-transform-functions))
        (setq cand (funcall fun cand)))
      (cl-call-next-method cand prefix suffix index start))

    (defun +vertico-emojify-candidate (cand)
      "Fix emojify candidates."
      (emojify-string cand))

    (mapcar (##add-to-list 'vertico-multiform-commands
                           `(,% grid (+vertico-transform-functions . +vertico-emojify-candidate)))
            '(emojify-insert-emoji
              slack-insert-emoji
              ra/slack-do-slack-insert-emoji-on-type
              slack-message-add-reaction))))
(elpaca emojify-logos)

(elpaca prism)

(elpaca treemacs
  (with-eval-after-load 'treemacs
    (treemacs-resize-icons 16)))
(elpaca treemacs-magit)
(elpaca project-treemacs)

;; (elpaca (lemon :host codeberg :repo "emacs-weirdware/lemon")
;;   (setopt lemon-monitors '(((lemon-battery)
;;                             (lemon-cpu-linux :display-opts '(:sparkline (:type gridded :lower-bound 0.0 :upper-bound 100.0)))
;;                             (lemon-memory-linux)
;;                             (lemon-time :display-opts '(:format "%a %b %d %H:%M")))))
;;   (lemon-mode 1))

(provide '+ui)
;;; +ui.el ends here
