;;; +elpaca.el --- Elpaca Package Manager            -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is not part of GNU Emacs

;;; Commentary:

;; 

;;; Code:

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

(ra/with-eval-after-load-files '(elpaca consult embark marginalia)
  (defvar-keymap embark-elpaca-map
    :doc "Embark actions for Elpaca packages."
    :parent embark-general-map
    "i" #'elpaca-info
    "u" #'elpaca-update
    "f" #'elpaca-fetch
    "r" #'elpaca-rebuild
    "d" #'elpaca-delete
    "b" #'elpaca-browse
    "v" #'elpaca-visit
    "l" #'elpaca-log
    "t" #'elpaca-try)
  (add-to-list 'embark-keymap-alist '(elpaca . embark-elpaca-map))

  (cl-loop for cmd in '( elpaca-info elpaca-update
                         elpaca-fetch elpaca-rebuild
                         elpaca-delete elpaca-browse
                         elpaca-visit)
           do (add-to-list 'marginalia-command-categories (cons cmd 'elpaca)))

  ;; elpaca-try uses `pkg MENU' as completion, which can't use our annotator
  ;; luckily using builtin annotator works so we'll use that
  (add-to-list 'marginalia-command-categories '(elpaca-try . elpaca-try))

  (defun ra/marginalia-elpaca-annotation (candidate)
    "Annotate Elpaca package CAND with status, source, and description."
    (let* ((cand (string-split candidate " "))
           (id (intern (car cand)))
           (item (elpaca-menu-item id))
           (e (elpaca-get id))
           (status (if e (symbol-name (elpaca<-status e)) "available"))
           (source (or (plist-get item :source) (cadr cand)))
           (desc (or (plist-get item :description) "-")))
      (marginalia--fields
       (status :face 'marginalia-on :truncate 12)
       (source :face 'marginalia-type :truncate 12)
       (desc :face 'marginalia-documentation :truncate 1.0))))

  (add-to-list 'marginalia-annotators
               `(elpaca ,#'ra/marginalia-elpaca-annotation builtin none))
  (add-to-list 'marginalia-annotators
               `(elpaca-try builtin none)))

(setopt elpaca-queue-limit 40)

;; (defun +elpaca-unload-seq (e) "Unload seq before continuing the elpaca build, then continue to build the recipe E."
;;        (and (featurep 'seq) (unload-feature 'seq t))
;;        (elpaca--continue-build e))
;;
;; (elpaca `(seq :build ,(append (butlast (if (file-exists-p (expand-file-name "seq" elpaca-builds-directory))
;;                                            elpaca--pre-built-steps
;;                                          elpaca-build-steps))
;;                               (list '+elpaca-unload-seq 'elpaca--activate-package))))

;; I put system-packages here because it's also package manager but systemwide.
(elpaca system-packages
  (with-eval-after-load 'system-packages
    (add-to-list 'system-packages-supported-package-managers
                 '(yay . ((default-sudo . nil)
                          (install . "yay -S")
                          (search . "yay -Ss")
                          (uninstall . "yay -Rns")
                          (update . "yay -Syu")
                          (clean-cache . "yay -Sc")
                          (change-log . "yay -Qc")
                          (log . "cat /var/log/pacman.log")
                          (get-info . "yay -Qi")
                          (get-info-remote . "yay -Si")
                          (list-files-provided-by . "yay -qQl")
                          (owning-file . "yay -Qo")
                          (owning-file-remote . "yay -F")
                          (verify-all-packages . "yay -Qkk")
                          (verify-all-dependencies . "yay -Dk")
                          (remove-orphaned . "yay -Yc")
                          (list-installed-packages . "yay -Qe")
                          (list-installed-packages-all . "yay -Q")
                          (list-dependencies-of . "yay -Qi")
                          (noconfirm . "--noconfirm"))))
    (setq system-packages-use-sudo nil
          system-packages-package-manager 'yay
          system-packages-noconfirm t)))

(provide '+elpaca)
;;; +elpaca.el ends here
