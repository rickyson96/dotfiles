;;; +apps.el --- Emacs Apps to Live Inside Emacs     -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Ricky Anderson

;; Author: Ricky Anderson <rickyson@thinky>
;; Keywords: local

;; This file is not part of GNU Emacs

;;; Commentary:

;;

;;; Code:

(defun ra/generate-totp-url (account key issuer)
  (interactive (let* ((account-raw (split-string (read-string "Account: ") ":"))
                      (key (string-replace " " "" (read-string "Key: ")))
                      (account (car (last account-raw)))
                      (issuer-from-acc (when (length= account-raw 2)
                                         (car account-raw)))
                      (issuer (read-string "Issuer: " issuer-from-acc)))
                 (list account key issuer)))
  (kill-new (format "otpauth://totp/%s?secret=%s&issuer=%s"
                    (string-join (remove "" (list issuer account)) ":")
                    key
                    issuer)))

(elpaca pass
  (defvar-keymap embark-password-store-actions
    :doc "Keymap for actions for password-store."
    :parent embark-general-map
    "c" #'password-store-copy
    "f" #'password-store-copy-field
    "i" #'password-store-insert
    "I" #'password-store-generate
    "r" #'password-store-rename
    "e" #'password-store-edit
    "k" #'password-store-remove
    "U" #'password-store-url)

  (with-eval-after-load 'embark
    (add-to-list 'embark-keymap-alist '(password-store . embark-password-store-actions)))

  ;; Either add a prompt classifier or overwrite password-store--completing-read
  (with-eval-after-load 'marginalia
    (add-to-list 'marginalia-prompt-categories `("Password entry:" . password-store)))

  (with-eval-after-load 'pass
    (ra/keymap-set pass-view-mode-map
      "<remap> <meow-quit>" #'kill-current-buffer)
    (ra/keymap-set pass-mode-map
      "S" #'ra/pass-symlink)

    ;; not working for generating new pass
    ;; (define-advice password-store--run-generate (:override (entry password-length &optional force no-symbols) run-inplace)
    ;;   "Add --in-place instead of --force so that it only replace first line"
    ;;   (password-store--run "generate"
    ;;                        (if force "--in-place")
    ;;                        (if no-symbols "--no-symbols")
    ;;                        entry
    ;;                        (number-to-string password-length)))
    ))

;; TODO upstream this?
(defun ra/pass-symlink (edit)
  "Relatively generate symlink entry at point.
By default, it'll try to symlink the parent directory.
EDIT means edit which directory or file to be symlinked."
  (interactive "P")
  (if-let* ((pass-entry (pass-closest-entry))
            (pass-dir (file-name-concat default-directory (file-name-directory pass-entry)))
            (entry (if edit
                       (read-file-name "Select dir/file to symlink: " pass-dir nil t (concat (file-name-nondirectory pass-entry) ".gpg"))
                     (file-name-concat default-directory (file-name-parent-directory pass-entry))))
            (symlink-name (read-file-name (format "Symlink %s to: " (propertize entry 'face 'bold)) (file-name-parent-directory entry))))

      (make-symbolic-link entry symlink-name 1)
    (message "No entry at point")))

(defun ra/scan-otp-uri (&optional direct-insert)
  "Scan otp-uri using `hyprshot' and put it in `kill-ring'"
  (interactive "P")
  (let* ((cmd (if direct-insert #'insert #'kill-new))
         (otp-raw (shell-command-to-string "hyprshot -rm region | zbarimg PNG:-"))
         (otp (car (split-string otp-raw)))
         (otp-split (split-string otp ":")))
    (funcall cmd (string-join (cdr otp-split) ":"))))

(auth-source-pass-enable)

(elpaca (eat :build (:not elpaca--compile-info)
             :pre-build ("make" "eat.info"))
  ;; (add-hook 'eat-exit-hook #'quit-window)
  (add-hook 'eshell-load-hook #'eat-eshell-mode)
  (eat-eshell-mode 1)
  (setopt eat-term-scrollback-size nil)

  (with-eval-after-load 'eat
    (ra/keymap-set eat-char-mode-map
      "C-M-g" 'eat-semi-char-mode
      "M-RET" 'eat-self-input
      "C-/" 'eat-self-input)
    (ra/keymap-set eat-semi-char-mode-map
      "C-x 3" (lambda ()
                (interactive)
                (let ((window (split-window nil nil 'right)))
                  (select-window window)
                  (with-selected-window window
                    (eat nil '(4)))))))

  (with-eval-after-load 'meow
    (add-hook 'meow-insert-exit-hook (lambda ()
                                       ;; (hide-mode-line-mode -1)
                                       (when (eq major-mode 'eat-mode)
                                         (eat-emacs-mode))))
    (add-hook 'meow-insert-enter-hook (lambda () (when (eq major-mode 'eat-mode)
                                                   ;; (hide-mode-line-mode -1)
                                                   (eat-semi-char-mode)))))

  ;; Taken from https://codeberg.org/akib/emacs-eat/issues/33#issuecomment-1127805
  ;; (define-advice compilation-start (:override (command &optional mode name-function highlight-regexp continue) eat-compilation-start)
  ;;   (let ((name-of-mode "compilation")
  ;;         (dir default-directory)
  ;;         outbuf)
  ;;     (if (or (not mode) (eq mode t))
  ;;         (setq mode #'compilation-minor-mode)
  ;;       (setq name-of-mode (replace-regexp-in-string "-mode\\'" "" (symbol-name mode))))
  ;;     (with-current-buffer
  ;;         (setq outbuf
  ;;               (get-buffer-create
  ;;                (compilation-buffer-name name-of-mode mode name-function)))
  ;;       (setq default-directory dir)
  ;;       (setq buffer-read-only nil)
  ;;       (erase-buffer)
  ;;       (compilation-insert-annotation
  ;;        "-*- mode: " name-of-mode
  ;;        "; default-directory: "
  ;;        (prin1-to-string (abbreviate-file-name default-directory))
  ;;        " -*-\n")
  ;;       (compilation-insert-annotation
  ;;        (format "%s started at %s\n\n"
  ;;                mode-name
  ;;                (substring (current-time-string) 0 19))
  ;;        command "\n")
  ;;       (eat-mode)
  ;;       (eat-exec outbuf "*compile*" shell-file-name nil (list "-lc" command))
  ;;       (run-hook-with-args 'compilation-start-hook (get-buffer-process outbuf))
  ;;       (eat-emacs-mode)
  ;;       (funcall mode)
  ;;       (setq next-error-last-buffer outbuf)
  ;;       (display-buffer outbuf '(nil (allow-no-window . t)))
  ;;       (when-let (w (get-buffer-window outbuf))
  ;;         (set-window-start w (point-min))))))
  )

(defun ra/ghostel-readonly-then-run-global-cmd ()
  "Enter ghostel readonly mode then run what's globally bound.

This detects current key, like `self-insert-command'"
  (interactive)
  (unless (memq ghostel--input-mode '(emacs copy))
    (ghostel-readonly-enter))

  (call-interactively (keymap-global-lookup (key-description (this-command-keys)))))

(elpaca ghostel
  (add-hook 'elpaca-after-init-hook #'ghostel-compile-global-mode)
  (add-hook 'elpaca-after-init-hook #'ghostel-comint-global-mode)

  (with-eval-after-load 'ghostel
    (setopt ghostel-keymap-exceptions (append ghostel-keymap-exceptions '("M-o" "M-v" "C-v" "C-M-o"))
            ghostel-readonly-default-mode 'emacs)
    (ra/keymap-set ghostel-mode-map
      "C-r" #'consult-ghostel-history
      "M-v" #'ra/ghostel-readonly-then-run-global-cmd
      "C-v" #'ra/ghostel-readonly-then-run-global-cmd))

  (ghostel-compile-global-mode 1)
  (ghostel-comint-global-mode 1))

(defun ra/ghostel-colorize-buffer (beg end)
  "Render ANSI escape codes between BEG and END using ghostel's VT parser.
Acts on the active region, or the whole buffer if there is none."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))
  (let* ((text (buffer-substring-no-properties beg end))
         ;; Temp buffer gives a fresh parser state each call and avoids
         ;; leaving a buffer-local `ghostel-comint--state' behind.
         (out (with-temp-buffer (ghostel-comint-filter text)))
         (inhibit-read-only t))
    ;; Keep colors from being wiped by font-lock in the target buffer.
    (when font-lock-mode
      (ghostel-comint--face-to-font-lock-face out))
    (save-excursion
      (goto-char beg)
      (delete-region beg end)
      (insert out))))

(elpaca (consult-ghostel :host github
                         :repo "dakra/ghostel"
                         :files ("extensions/consult-ghostel/*.el"))
  (with-eval-after-load 'ghostel
    (require 'consult-ghostel))

  (with-eval-after-load 'consult-ghostel
    (setopt ghostel-keymap-exceptions (append ghostel-keymap-exceptions '("C-r")))
   (setf (alist-get 'bash ghostel-shell-history-commands)
          "atuin history list --cmd-only --print0 --reverse false")

    (ra/keymap-set ghostel-mode-map
      "C-r" #'consult-ghostel-history)))

(defun ra/prettyping (host)
  "Run `prettyping' on `ghostel'"
  (interactive (list (completing-read "Host: " '("1.1.1.1" "8.8.8.8"))))
  (require 'ghostel)
  (let ((buffer (get-buffer-create "*prettyping*")))
    (ghostel-exec buffer "prettyping" (list host))
    (pop-to-buffer buffer)))

(require '+apps-eshell)

(setopt calc-multiplication-has-precedence nil)

(setopt proced-enable-color-flag t
        proced-auto-update-flag t
        proced-auto-update-interval 1
        proced-format 'short
        proced-show-remote-processes t)

(elpaca daemons
  (add-hook 'daemons-mode-hook #'eldoc-mode))

(defun ra/daemons-restart-gpg-agent ()
  "Restart `gpg-agent' using `daemons-restart'."
  (interactive)
  (require 'daemons)
  (let ((daemons-systemd-is-user t))
    (daemons-restart "gpg-agent")))

(elpaca journalctl-mode)

(elpaca bluetooth)

(elpaca trashed)

(elpaca elfeed
  (setopt elfeed-search-filter "@6-months-ago +unread -bulk -cve")
  (ra/setf-display-buffer-alist (rx "*elfeed" (0+ nonl) "*")
    `((display-buffer-in-tab)
      (tab-name . "*Elfeed*"))))
(elpaca elfeed-org
  (setopt rmh-elfeed-org-files '("~/org/elfeed.org"))
  (elfeed-org))
(elpaca elfeed-goodies
  (with-eval-after-load 'elfeed
    (elfeed-goodies/setup)))

(defun ra/denote-meeting-template ()
  "Command to create a meeting note for denote on `org-capture-template'"
  (lambda () (let ((denote-commands-for-new-notes (append denote-commands-for-new-notes '(denote-org-capture denote-org-capture-with-prompts)))
                   (denote-use-keywords '("paystone"))
                   (denote-org-capture-specifiers (string-join '(":Created: %T"
                                                                 ""
                                                                 "* Attendees%?"
                                                                 "** Me"
                                                                 "** "
                                                                 ""
                                                                 "* Notes"
                                                                 ""
                                                                 "* Action Items"
                                                                 "** TODO [#A] ")
                                                               "\n")))
               (denote-org-capture-with-prompts (not denote-use-title)))))

(defun ra/start-meeting ()
  "Use at org-agenda. Tries to open link at point and create a meeting note after that."
  (interactive)
  (unless (eq major-mode 'org-agenda-mode)
    (user-error "Need to be in org-agenda."))

  (org-agenda-open-link)
  (let* ((meeting-name (substring-no-properties (get-text-property (point) 'txt)))
         (denote-use-title (format "Meeting: %s" meeting-name)))
    (org-capture nil "m")))

(elpaca denote
  ;; (require 'denote-journal-extras)
  ;; (setopt denote-journal-extras-title-format 'day-date-month-year)

  (with-eval-after-load 'doct
    (setopt org-capture-templates (doct-add-to org-capture-templates
                                               '(("  Denote" :keys "n"
                                                  :file denote-last-path
                                                  :type plain
                                                  :template denote-org-capture
                                                  :no-save t
                                                  :immediate-finish nil
                                                  :kill-buffer t)
                                                 ("󰢧 Denote Meeting" :keys "m"
                                                  :file denote-last-path
                                                  :type plain
                                                  :template ra/denote-meeting-template
                                                  :no-save t
                                                  :immediate-finish nil
                                                  :kill-buffer t
                                                  :jump-to-captured t
                                                  :clock-in t
                                                  :clock-resume t))))))

(elpaca xeft
  (with-eval-after-load 'denote
    (setopt xeft-directory denote-directory
            xeft-default-extension ".org"
            xeft-ignore-extension '("iimg" "svg" "png" "xcf" "pdf"))))

(elpaca wordel)

(elpaca codespaces
  (require 'codespaces)
  (codespaces-setup))

(defmacro ra/verb-stored-body (name &optional jsonpath)
  "Get JSONPATH value from `verb-stored-response' with NAME.
Essentially does what `verb-json-get' but with `let-alist' syntax"
  `(let ((body (json-read-from-string
                (oref (verb-stored-response ,name) body))))
     (if ,(macroexp-quote jsonpath)
         (let-alist body ,jsonpath)
       body)))

(defun ra/verb-view-stored-response (name)
  "View stored response with NAME."
  (interactive (list (completing-read "Stored response: "
                                       (mapcar #'car verb--stored-responses))))
  (with-current-buffer-window (format "*verb response: %s*" name)
      #'display-buffer-other-window
      nil
    (insert (oref (verb-stored-response name) body))
    (jsonian-mode)))

(defmacro ra/verb-persist-var (key value)
  "Like `verb-var', but replace KEY with VALUE before returning the KEY, i.e.: use default and store."
  (macroexp-progn
   `((verb-set-var (symbol-name ',key) ,value)
     (verb-var ,key))))

(defun ra/verb-send-request-on-point (&optional arg)
  "Call `verb-send-request-on-point-display' for each org headings on region"
  (interactive "P")
  (if (not (use-region-p))
      (verb-send-request-on-point-display arg)
    (save-excursion
      (let ((end (use-region-end)))
        (goto-char (use-region-beginning))
        (deactivate-mark)
        (if arg
            (user-error "Cannot edit request while executing multiple requests")
          (while (re-search-forward org-heading-regexp end t)
            (org-fold-show-subtree)
            (redisplay)
            (verb-send-request-on-point-display arg)
            (org-fold-hide-subtree)))))))

(defmacro ra/verb-qs (&rest values)
  "short version of `verb-util-form-url-encode'.

\(fn [KEY VALUE]...)"
  (unless (zerop (mod (length values) 2))
    (error "VALUES must be pair of KEY/VALUE"))

  (let* ((string-values (seq-map (##format "%s" %1) values))
         (pairs (seq-split string-values 2))
         (queries (seq-map (##apply #'cons %1) pairs)))
    `(verb-util-form-url-encode ',queries)))

(elpaca verb
  (require '+verpass)
  (setopt verb-json-use-mode 'jsonian-mode
          verb-auto-show-headers-buffer nil
          verb-suppress-load-unsecure-prelude-warning t
          ;; NOTE: currently mostly working with json, so set the default to handling json
          ;;       probably will need to move this to function and use it as dir-local or something
          verb-default-content-type-handler `(,(##progn (jsonian-mode)
                                                        (call-interactively #'jsonian-format-region))))
  (with-eval-after-load 'org
    (ra/keymap-set verb-command-map
      "C-r" #'ra/verb-send-request-on-point)
    (ra/keymap-set org-mode-map
      "C-c C-r" verb-command-map))

  (with-eval-after-load 'mise
    (advice-add #'verb-send-request-on-point-other-window-stay :around #'mise-propagate-env)))

(elpaca curl-to-elisp)

(elpaca impostman)

(elpaca (mount :host github :repo "zellerin/mount-mode"))

(elpaca (noman :host github :repo "andykuszyk/noman.el")
  (autoload #'noman "noman" "Attempt to parse command line help for the command CMD" t))

(when (executable-find "wakatime-cli")
  (elpaca wakatime-mode
    (global-wakatime-mode 1)))

(setopt calc-algebraic-mode 1)
(setopt math-additional-units '((cfm "ft^3/min" "Cubic feet / meter")
                                (b nil "bit")
                                (B "8 * b" "byte")
                                (KiB "1024 * B" "KibiByte")
                                (MiB "1024 * KiB" "MibiByte")
                                (GiB "1024 * MiB" "GibiByte")
                                (TiB "1024 * GiB" "TebiByte")
                                (PiB "1024 * TiB" "PebiByte")
                                (EiB "1024 * PiB" "ExbiByte")
                                (ZiB "1024 * EiB" "ZebiByte")
                                (YiB "1024 * ZiB" "YobiByte")
                                (Kib "1024 * b" "KibiBit")
                                (Mib "1024 * Kib" "MibiBit")
                                (Gib "1024 * Mib" "GibiBit")
                                (Tib "1024 * Gib" "TebiBit")
                                (Pib "1024 * Tib" "PebiBit")
                                (Eib "1024 * Pib" "ExbiBit")
                                (Zib "1024 * Eib" "ZebiBit")
                                (Yib "1024 * Zib" "YobiBit")))
(setq math-units-table nil)
(elpaca (calc-currency :host github :repo "jws85/calc-currency")
  (autoload #'calc-currency-load "calc-currency")
  (add-hook 'calc-start-hook #'calc-currency-load))

(elpaca plz
  (autoload #'plz "plz"))
(elpaca plz-see
  (with-eval-after-load 'plz-see
    (add-to-list 'plz-see-content-type-alist `("\\`application/json" . ,(lambda ()
                                                                          (jsonian-format-region (point-min) (point-max))
                                                                          (jsonian-mode))))))
(defun ra/get-redirect-location (url)
  "Get the Location header on an URL, if any."
  (interactive "sURL: ")
  (unwind-protect
      (progn
        (advice-add 'plz--skip-redirect-headers :override #'ignore)
        (condition-case err
	        (let ((plz-curl-default-args '("--silent" "--compressed")))
	          (plz 'get url))
          (plz-error (alist-get 'location (plz-response-headers
								           (plz-error-response (caddr err)))))))
    (advice-remove 'plz--skip-redirect-headers #'ignore)))

(elpaca devdocs)

(elpaca (mu4e :host github :files ("mu4e/*.el" "build/mu4e/mu4e-meta.el" "build/mu4e/mu4e-config.el" "build/mu4e/mu4e.info") :repo "djcb/mu"
              :main "mu4e/mu4e.el"
              :tag "v1.14.3"
              :pre-build (("./autogen.sh" "-Dtests=disabled")
                          ("ninja" "-C" "build")
                          (make-symbolic-link (expand-file-name "./build/mu/mu")
                                              (expand-file-name "~/.local/bin/mu") 'ok-if-exists))
              :build (:not elpaca--compile-info)
              :post-build (("mu" "init" "--quiet" "--maildir" "/home/mail"
                            "--my-address=" "ricky.anderson2696@gmail.com"
                            "--my-address=" "ricky.anderson@xendit.co")
                           ("mu" "index" "--quiet")))
  (setopt mu4e-headers-draft-mark     '("D" . "󰏫 ")
          mu4e-headers-flagged-mark   '("F" . "󰈻 ")
          mu4e-headers-new-mark       '("N" . " ")
          mu4e-headers-passed-mark    '("P" . "❯ ")
          mu4e-headers-replied-mark   '("R" . "❮ ")
          mu4e-headers-seen-mark      '("S" . "󰄬 ")
          mu4e-headers-trashed-mark   '("T" . "󰩹 ")
          mu4e-headers-attach-mark    '("a" . "󰁦 ")
          mu4e-headers-encrypted-mark '("x" . "󰌾 ")
          mu4e-headers-signed-mark    '("s" . "󰌆 ")
          mu4e-headers-unread-mark    '("u" . "󰇮 ")
          mu4e-headers-list-mark      '("l" . " ")
          mu4e-headers-personal-mark  '("p" . " ")
          mu4e-headers-calendar-mark  '("c" . "󰃭 ")
          mu4e-headers-date-format "%d/%m %H:%M"
          mu4e-headers-time-format " 󰧞 %H:%M:%S"
          mu4e-headers-fields '((:human-date . 12) (:flags . 6) (:from-or-to . 20) (:mailing-list . 10) (:tags . 5) (:subject)))

  (ra/setf-display-buffer-alist (rx "*mu4e" (0+ nonl) "*")
    `((display-buffer-in-tab)
      (tab-name . "*Mu4e*")))
  ;; (setopt message-kill-buffer-on-exit t
  ;;         mu4e-update-interval 900
  ;;         mail-user-agent 'mu4e-user-agent
  ;;         mu4e-org-support t
  ;;         mu4e-maildir (expand-file-name "/home/mail")
  ;;         mu4e-attachment-dir "~/Downloads"
  ;;         mu4e-completing-read-function 'completing-read
  ;;         mu4e-compose-signature-auto-include nil
  ;;         mu4e-use-fancy-chars t
  ;;         mu4e-view-show-addresses t
  ;;         mu4e-view-show-images t
  ;;         mu4e-sent-messages-behavior 'sent
  ;;         mu4e-get-mail-command "mbsync -a"
  ;;         mu4e-change-filenames-when-moving t
  ;;         mu4e-confirm-quit nil
  ;;         mu4e-html2text-command  'mu4e-shr2text
  ;;         mu4e-context-policy 'pick-first
  ;;         mu4e-compose-context-policy 'always-ask
  ;;         mu4e-contexts (list
  ;;                        (make-mu4e-context
  ;;                         :name "personal"
  ;;                         :enter-func (lambda () (mu4e-message "Entering personal context"))
  ;;                         :leave-func (lambda () (mu4e-message "Leaving personal context"))
  ;;                         :match-func (lambda (msg)
  ;;                                       (when msg
  ;;                                         (mu4e-message-contact-field-matches
  ;;                                          msg '(:from :to :cc :bcc) "ricky.anderson2696@gmail.com")))
  ;;                         :vars `((user-mail-address .  "ricky.anderson2696@gmail.com")
  ;;                                 (user-full-name . "Ricky Anderson")
  ;;                                 (mu4e-compose-format-flowed . t)
  ;;                                 (mu4e-maildir . (file-name-concat (mu4e-root-maildir) user-mail-address))
  ;;                                 (mu4e-drafts-folder . "/[Gmail].Drafts")
  ;;                                 (mu4e-sent-folder . "/[Gmail].Sent Mail")
  ;;                                 (mu4e-trash-folder . "/[Gmail].Trash")
  ;;                                 (message-send-mail-function . smtpmail-send-it)
  ;;                                 (smtpmail-smtp-user . "ricky.anderson2696@gmail.com")
  ;;                                 ;; (smtpmail-auth-credentials . (expand-file-name "~/.authinfo.gpg"))
  ;;                                 (smtpmail-smtp-server . "smtp.gmail.com")
  ;;                                 (smtpmail-smtp-service . 587)
  ;;                                 (smtpmail-debug-info . t)
  ;;                                 (smtpmail-debug-verbose . t)))
  ;;                        (make-mu4e-context
  ;;                         :name "work"
  ;;                         :enter-func (lambda () (mu4e-message "Entering work context"))
  ;;                         :leave-func (lambda () (mu4e-message "Leaving work context"))
  ;;                         :match-func (lambda (msg)
  ;;                                       (when msg
  ;;                                         (mu4e-message-contact-field-matches
  ;;                                          msg '(:from :to :cc :bcc) "ricky.anderson@xendit.co")))
  ;;                         :vars `((user-mail-address .  "ricky.anderson@xendit.co")
  ;;                                 (user-full-name . "Ricky Anderson")
  ;;                                 (mu4e-drafts-folder . "/[Gmail].Drafts")
  ;;                                 (mu4e-sent-folder . "/[Gmail].Sent Mail")
  ;;                                 (mu4e-trash-folder . "/[Gmail].Trash")
  ;;                                 (mu4e-compose-format-flowed . t)
  ;;                                 (message-send-mail-function . smtpmail-send-it)
  ;;                                 (smtpmail-smtp-user . "ricky.anderson@xendit.co")
  ;;                                 ;; (smtpmail-auth-credentials . (expand-file-name "~/.authinfo.gpg"))
  ;;                                 (smtpmail-smtp-server . "smtp.gmail.com")
  ;;                                 (smtpmail-smtp-service . 587)
  ;;                                 (smtpmail-debug-info . t)
  ;;                                 (smtpmail-debug-verbose . t)))))
  )

(elpaca mu4easy
  (with-eval-after-load 'mu4e
    (setf (alist-get 'refile mu4e-marks)
      '(:char ("r" . "▶")
              :prompt "refile"
              :dyn-target (lambda (target msg) (mu4e-get-refile-folder msg))
              ;; Notice the special treatment for Gmail.
              :action (lambda (docid msg target)
                        (let ((maildir (mu4e-message-field msg :maildir)))
                          (if (string-match-p "Gmail\\|Google" maildir)
                              (mu4e--server-remove docid)
                            (mu4e--server-move docid (mu4e--mark-check-target target) "+S-u-N")))))))

  (cl-defmacro mu4easy-context (&key c-name maildir mail smtp
                                     (smtp-mail mail)
                                     (smtp-port 587)
                                     (smtp-type 'starttls)
                                     (sent-action 'sent)
                                     (name user-full-name)
                                     (sig user-full-name))
    (let ((inbox      (concat "/" maildir "/Inbox"))
          (sent       (concat "/" maildir "/Sent"))
          (trash      (concat "/" maildir "/Trash"))
          (refile     (concat "/" maildir "/Archive"))
          (draft      (concat "/" maildir "/Drafts")))

    `(make-mu4e-context
      :name ,c-name
      :match-func (lambda (msg)
                    (when msg
                      (string-match-p (concat "^/" ,maildir "/")
                                      (mu4e-message-field msg :maildir))))
      :vars '((user-mail-address . ,mail)
              (user-full-name . ,name)
              (mu4e-sent-folder . ,sent)
              (mu4e-drafts-folder . ,draft)
              (mu4e-trash-folder . ,trash)
              (mu4e-refile-folder . ,refile)
              (mu4e-sent-messages-behavior . ,sent-action)
              (smtpmail-stream-type . ,smtp-type)
              (smtpmail-smtp-service . ,smtp-port)
              (smtpmail-smtp-user . ,smtp-mail)
              (smtpmail-smtp-server . ,smtp)
              (smtpmail-debug-info . t)
              (smtpmail-debug-verbose . t)
              (mu4e-maildir-shortcuts .
                                      ((,inbox   . ?i)
                                       (,sent    . ?s)
                                       (,trash   . ?t)
                                       (,refile  . ?a)
                                       (,draft   . ?d)))))))

  (with-eval-after-load 'mu4easy
    (setopt mu4easy-bookmarks `(( :name  "Unread"
                                  :query "flag:unread AND maildir:/Inbox/"
                                  :key   ?u)
                                ( :name  "Inbox"
                                  :query ,mu4easy-inbox-query
                                  :key   ?i)
                                ( :name "Today"
                                  :query ,mu4easy-today-query
                                  :key   ?t)
                                ( :name "Flagged"
                                  :query "flag:flagged"
                                  :key   ?f)
                                ( :name "Tags"
                                  :query "tag://"
                                  :key   ?T)
                                ( :name "Trash"
                                  :query ,mu4easy-trash-query
                                  :key ?x
                                  :hide-unread t)
                                ( :name "Attachments"
                                  :query "mime:application/pdf or mime:image/jpg or mime:image/png"
                                  :key   ?a
                                  :hide-unread t))
            mu4easy-contexts '((mu4easy-context
                                :c-name    "personal"
                                :maildir   "ricky.anderson2696@gmail.com"
                                :mail      "hi@rickyson.dev"
                                :smtp      "smtp.gmail.com"
                                :smtp-mail "ricky.anderson2696@gmail.com"
                                :sent-action delete)
                               (mu4easy-context
                                :c-name  "work"
                                :maildir "ricky.anderson@xendit.co"
                                :mail    "ricky.anderson@xendit.co"
                                :smtp    "smtp.gmail.com"
                                :sent-action delete))
            mu4easy-signature "

Regards,

#+begin_signature
--
*Ricky Anderson*
#+end_signature"
            mu4easy-greeting "\nHi%s,\n\n"))

  (mu4easy-mode 1))

(setopt zoneinfo-style-world-list '(("Asia/Jakarta" "Indonesia")
                                    ("Asia/Makassar" "Bali")
                                    ("America/Halifax" "Atlantic")
                                    ("America/Los_Angeles" "Pacific")
                                    ("UTC" "UTC"))
        world-clock-time-format "%R %z (%Z) %t%A %d %B"
        world-clock-buffer-name "*world clock*")

(elpaca org-msg
  (setopt org-msg-options "html-postamble:nil H:5 num:nil ^:{} toc:nil author:nil email:nil \\n:t"
	      org-msg-startup "hidestars indent inlineimages"
	      org-msg-greeting-fmt "\nHi%s,\n\n"
	      org-msg-recipient-names '(("jeremy.compostella@gmail.com" . "Jérémy"))
	      org-msg-greeting-name-limit 3
	      org-msg-default-alternatives '((new		. (text html))
				                         (reply-to-html	. (text html))
				                         (reply-to-text	. (text)))
	      org-msg-convert-citation t
	      org-msg-signature "

 Regards,

 #+begin_signature
 --
 *Ricky Anderson*
 #+end_signature")
  (org-msg-mode))

(defvar ra/time-zones--15-min-rounding t
  "Enable 15 minute rounding on `time-zones' display")

(defun ra/time-zones-jump-to-date ()
  "Like `time-zones-jump-to-date' but without `fround'"
  (interactive)
  (require 'org)
  (time-zones--stop-timer)
  (setq time-zones--time-offset
        (float-time (time-subtract (org-read-date t t) (current-time)))
        ra/time-zones--15-min-rounding nil)
  (time-zones--refresh-display))

(defun ra/time-zones--get-display-time ()
  "Like `time-zones--get-display-time' but without snapping minutes to 15 minute intervals."
  (let ((base-time (time-add (current-time) time-zones--time-offset)))
    (if (or (zerop time-zones--time-offset)
            (not ra/time-zones--15-min-rounding))
        base-time
      (time-zones--round-to-15-minutes base-time))))

(elpaca time-zones
  (setopt time-zones-show-help nil
          time-zones-show-details t)
  (add-hook 'time-zones-mode-hook #'emojify-mode)
  (with-eval-after-load 'time-zones
    (advice-add #'time-zones-jump-to-date :override #'ra/time-zones-jump-to-date)
    (advice-add #'time-zones--get-display-time :override #'ra/time-zones--get-display-time)

    (define-advice time-zones-refresh (:after (&rest _) reset-15-minute-rounding)
      "Set `ra/time-zones--15-min-rounding' to t"
      (setq ra/time-zones--15-min-rounding t))))

(elpaca docker
  (setopt docker-command "docker"
          docker-container-default-sort-key '("Status" . t)))

(elpaca (ready-player :host github :repo "xenodium/ready-player")
  (require 'ready-player)
  (setopt ready-player-supported-video (delete "mpv" ready-player-supported-video))
  (ready-player-add-to-auto-mode-alist))

(elpaca (show-font :host github :repo "protesilaos/show-font"))

(elpaca tmr)

(elpaca leetcode)

(elpaca gt
  (require 'gt)
  (setopt gt-langs '(en id zh)
          gt-default-translator (gt-translator :taker (gt-taker :text 'word :prompt t)
                                               :engines (gt-google-engine)
                                               :render (gt-buffer-render))))

(elpaca (syncthing :host github :repo "KeyWeeUsr/emacs-syncthing")
  (setq syncthing-default-server-token "fWEeWbbvkqXXgixeTUWGCfcPxGyDhY9T"))
(elpaca (emacs-conflict :host github :repo "ibizaman/emacs-conflict")
  (autoload 'emacs-conflict-resolve-conflicts "emacs-conflict" "" t)
  (autoload 'emacs-conflict-show-conflicts-dired "emacs-conflict" "" t)
  (autoload 'emacs-conflict-resolve-conflict-dired "emacs-conflict" "" t))

(elpaca (iwd :host sourcehut :repo "leon_plickat/iwd-el")
  (autoload #'iwd "iwd" "Control iwd WLAN connections." t))

(elpaca (wile :host codeberg :repo "rahguzar/wile"))

(elpaca kdeconnect
  (with-eval-after-load 'kdeconnect
    (kdeconnect-update-kdeconnect-devices)))

(elpaca (debase :host codeberg :repo "emacs-weirdware/debase"))
(elpaca (discomfort :main nil :host codeberg :repo "emacs-weirdware/discomfort")
  (autoload #'discomfort "discomfort" "Block device handling from Emacs" t))

(elpaca esup)

(elpaca (hexrgb :host github :repo "emacsmirror/hexrgb"))
(elpaca (palette :host github :repo "emacsmirror/palette"))

(defun ra/linkmarks-capture ()
  "`linkmarks-capture' but directly select the template. TODO upstream this"
  (interactive)
  (linkmarks--setup)
  (org-capture nil "b"))

(elpaca (linkmarks :host github :repo "dustinlacewell/linkmarks")
  (setopt linkmarks-file (file-name-concat org-directory "linkmarks.org"))
  (ra/keymap-set (current-global-map)
    "<remap> <bookmark-jump>" #'linkmarks-select
    "<remap> <bookmark-set>" #'ra/linkmarks-capture))

(elpaca org-jira
  (setopt jiralib-url "https://banksampoerna.atlassian.net"
          jiralib-user "it.di2@banksampoerna.com"
          org-jira-custom-jqls
          '((:jql "project IN (BSSD) AND assignee = 'Ricky Anderson' AND status NOT IN (DONE) AND Sprint = EMPTY order by priority, created DESC"
                  :limit 20
                  :filename "bssd-backlog-assigned")
            (:jql "project IN (BSSD) AND assignee = 'Ricky Anderson' AND status NOT IN (DONE) AND Sprint != EMPTY order by priority, created DESC"
                  :limit 20
                  :filename "bssd-sprint-assigned")
            (:jql "project = BSSD AND issuetype = Task AND status was 'In Progress' during (2025-12-14, 2025-12-27) AND assignee = 'Ricky Anderson' order by created DESC"
                  :filename "bssd-biweekly")
            (:jql "project = BSSD AND issuetype = Task AND status was 'In Progress' during (2026-01-01, 2026-01-31) AND assignee = 'Ricky Anderson' order by created DESC"
                  :filename "bssd-monthly"))
          org-jira-jira-status-to-org-keyword-alist '(("To Do" . "TODO")
                                                      ("Blocked" . "BLOCKED")
                                                      ("In Progress" . "IN-PROGRESS")
                                                      ("QA FEEDBACK" . "FEEDBACK")
                                                      ("READY FOR TEST" . "QA")
                                                      ("CODE REVIEW" . "PR")
                                                      ("Testing" . "TESTING")
                                                      ("Done" . "DONE")
                                                      ("Won't Do" . "CNCL"))
          org-jira-progress-issue-flow '(("To Do" . "In Progress")
                                         ("In Progress" . "CODE REVIEW")
                                         ("CODE REVIEW" . "READY FOR TEST")
                                         ("QA FEEDBACK" . "In Progress"))))

(elpaca kubel
  (ra/with-eval-after-load-files '(ef-themes kubel)
    (ef-themes-with-colors
      (set-face-attribute 'kubel-status-terminating nil :foreground blue :weight 'bold)
      (set-face-attribute 'kubel-status-completed nil :foreground yellow :weight 'bold))))

(elpaca (aws :host github :repo "snowiow/aws.el")
  (setopt aws-login-method 'vault))

(elpaca monkeytype
  (with-eval-after-load 'monkeytype
    (add-to-list 'monkeytype-mode-hook (##text-scale-increase 2))))

;; eww
(with-eval-after-load 'eww
  (ra/keymap-set eww-mode-map
    "b" #'eww-browse-with-external-browser
    "m" #'eww-add-bookmark))

(elpaca slack
  (setopt slack-buffer-emojify t
          slack-prefer-current-team t)

  (defun ra/slack-edit-or-write-other-buffer ()
    "`slack-message-edit' if on a message, else `slack-message-write-another-buffer'"
    (interactive)
    (condition-case _
        (slack-message-edit)
      (error (slack-message-write-another-buffer))))

  (add-hook 'lui-mode-hook #'visual-line-mode)

  (defun ra/slack-message-do-fn-on-type (fn)
    "This is so that we can call FN when it's new word, else type plain key.
This should be used to map:
- `slack-message-embed-mention' to @
- `slack-message-embed-channel' to #
- `slack-insert-emoji' to :"
    (defalias (intern (format "ra/slack-do-%s-on-type" (symbol-name fn)))
      (lambda (&optional n)
        (interactive "p")
        (if (looking-back " " (1- (point)))
            (funcall fn)
          (self-insert-command n)))))

  (with-eval-after-load 'slack-message
    (set-face-attribute 'slack-message-output-text nil :family "Sans Serif"))

  (with-eval-after-load 'slack
    (add-hook 'slack-all-threads-buffer-mode-hook
               (##setq-local page-delimiter (rx bol (1+ "=") eol)))
    (slack-register-team
     :name "xendit"
     :token (auth-source-pick-first-password
             :host "xendit.slack.com"
             :user "ricky.anderson@xendit.co^token")
     :cookie (auth-source-pick-first-password
              :host "xendit.slack.com"
              :user "ricky.anderson@xendit.co^cookie")
     :default t
     :animate-image t
     :subscribed-channels '("wg-fe-tech", "xp-dashy-accounts-internal"))

    (add-hook 'slack-buffer-mode-hook (##add-hook 'yank-transform-functions #'ra/slack-yank-transform-function nil t))
    (add-hook 'slack-message-buffer-mode-hook (##add-hook 'yank-transform-functions #'ra/slack-yank-transform-function nil t))

    (ra/keymap-set lui-mode-map
      "S-<return>" #'newline)

    (ra/keymap-set slack-mode-map
      "@" (ra/slack-message-do-fn-on-type #'slack-message-embed-mention)
      "#" (ra/slack-message-do-fn-on-type #'slack-message-embed-channel)
      ":" (ra/slack-message-do-fn-on-type #'slack-insert-emoji)
      "C-c C-e" #'slack-insert-emoji
      "C-c C-r" #'slack-message-add-reaction
      "C-<return>" #'slack-thread-show-or-create)
    (ra/keymap-set slack-thread-message-buffer-mode-map
      "C-c '" #'ra/slack-edit-or-write-other-buffer
      "@" (ra/slack-message-do-fn-on-type #'slack-message-embed-mention)
      "#" (ra/slack-message-do-fn-on-type #'slack-message-embed-channel)
      ":" (ra/slack-message-do-fn-on-type #'slack-insert-emoji)
      "C-c C-e" #'slack-insert-emoji
      "C-c C-r" #'slack-message-add-reaction)
    (ra/keymap-set slack-message-buffer-mode-map
      "C-c '" #'ra/slack-edit-or-write-other-buffer)
    (ra/keymap-set slack-message-compose-buffer-mode-map
      "C-c '" #'slack-message-send-from-buffer)
    (ra/keymap-set slack-all-threads-buffer-mode-map
      "C-<return>" #'slack-thread-show-or-create)))

(defun ra/slack-open ()
  "Open slack, ask for what to open
Need to use transient so that we can have channel buffer shortcut when
we're visiting channel buffer"
  (interactive)
  (let* ((slack-open-type-alist `(("unread" . ,#'slack-select-unread-rooms)
                                  ("thread" . ,#'slack-all-threads)
                                  ("room" . ,#'slack-select-rooms)
                                  ("dm" . ,#'slack-im-open)
                                  ("channel" . ,#'slack-channel-select)
                                  ("groups" . ,#'slack-group-select)))
         (selected (completing-read "Open slack's: "
                                    (##if (eq %3 'metadata)
                                        `(metadata (display-sort-function . ,#'identity))
                                      (map-keys slack-open-type-alist))
                                    nil t)))
    (funcall (cdr (assoc selected slack-open-type-alist)))))

(defun ra/slack-schedule-message (channel-id text datetime)
  "Schedule TEXT to CHANNEL-ID in DATETIME as a draft.
DATETIME uses `org-read-date' and will default to 09:00 if no time was given"
  (interactive
   (list
    (oref (let ((team slack-current-team)) ;; TODO don't use slack-current-team in this buffer!
            (slack-room-select
             (cl-loop for team in (list team)
                      append (append (slack-team-ims team)
                                     (slack-team-groups team)
                                     (slack-team-channels team)))
             team))
          id)
    (read-string "Message: ")
    (org-read-date t nil nil "Schedule message at: "
                   (thread-last (ts-now)
                                (ts-adjust 'day 1)
                                (ts-apply :hour 9 :minute 0 :second 0)
                                ts-internal))))
  (let* ((team slack-current-team)
         (ts-date (ts-parse-org datetime))
         (ts-datetime (if org-time-was-given
                          ts-date
                        (ts-apply :hour 9 :minute 0 :second 0 ts-date)))
         (post-at (format "%d" (floor (ts-unix ts-datetime)))))
    (slack-schedule-message-request
     team
     channel-id
     text
     post-at
     (lambda (&rest data)
       (if (not (plist-get (plist-get data :data) :error))
           (progn
             (message "Message scheduled for %s" (format-time-string "%Y-%m-%d %H:%M:%S" (seconds-to-time (string-to-number post-at))))

             (when (and (derived-mode-p 'slack-scheduled-messages-buffer-mode)
                        (y-or-n-p "Refresh scheduled messages list? "))
               (slack-scheduled-messages-show)))
         (message "Failed to schedule message: %S" data))))))

  ;; slack transient
(defun ra/slack-message-at-point-p ()
  "Return non-nil if point is on a slack message."
  (and (bound-and-true-p slack-current-buffer)
       (ignore-errors (slack-get-ts))))

(defun ra/slack-im-buffer-p ()
  "Return non-nil if current slack buffer is a DM."
  (and (bound-and-true-p slack-current-buffer)
       (ignore-errors
         (cl-typep (slack-buffer-room slack-current-buffer) 'slack-im))))

(defun ra/slack-channel-buffer-p ()
  "Return non-nil if current slack buffer is a channel or group."
  (and (bound-and-true-p slack-current-buffer)
       (ignore-errors
         (let ((room (slack-buffer-room slack-current-buffer)))
           (or (cl-typep room 'slack-channel)
               (cl-typep room 'slack-group))))))

(defun ra/slack-unread-rooms-count ()
  "Return number of unmuted rooms with unread messages across all teams."
  (cl-loop with team = slack-current-team
           for room in (append (slack-team-ims team)
                               (slack-team-groups team)
                               (slack-team-channels team))
           if (slack-room-has-unread-p room team)
           count (not (slack-room-muted-p room team))))

(defun ra/slack-unread-threads (&optional callback)
  "Fetch unread threads for current team, call CALLBACK with results.
CALLBACK receives (total-unread-replies new-threads-count threads has-more)."
  (let ((team slack-current-team))
    (slack-subscriptions-thread-get-view
     team nil
     (or callback
         (lambda (total-unread threads-count threads _has-more)
           (message "Unread thread replies: %s, New threads: %s, Threads: %s"
                    total-unread threads-count (length threads)))))))

(defun ra/slack-yank-transform-function (string)
  "`yank-transform-function' to transform all @ to mentions"
  (let* ((team slack-current-team)
         (keyworkds (list (list "here" :name "here" :type 'keyword)
                          (list "channel" :name "channel" :type 'keyword)
                          (list "everynoe" :name "everyone" :type 'keyword)))
         (usergroups (mapcar #'(lambda (e) (list (oref e handle)
                                                 :id (oref e id)
                                                 :name (oref e handle)
                                                 :type 'usergroup))
                             (cl-remove-if #'slack-usergroup-deleted-p
                                           (oref team usergroups))))
         (alist (append keyworkds
                        ;; show on selection if user is active or not
                        (seq-map (##cons (car %1) (plist-put (cdr %1)
                                                             :name (slack-user--name (cdr %1) team)))
		                         (slack-user-name-alist
		                          slack-current-team
		                          :filter
		                          #'(lambda (users)
			                          (cl-remove-if #'slack-user-hidden-p users))))
                        usergroups))

         (start 0))
    (while (string-match (rx "@" (group (1+ (or word "-")))) string start)
      (if-let* ((word (match-string 1 string))
                (slack-data-match (cdr (seq-find (##equal (plist-get (cdr %) :name) word) alist)))
                (slack-replacement  (cl-destructuring-bind (display keyword)
                                        (cl-case (plist-get slack-data-match :type)
                                          (keyword
                                           (list (concat "@" (plist-get slack-data-match :name))
                                                 (format "<!%s>" (plist-get slack-data-match :name))))
                                          (usergroup
                                           (list (concat "@" (plist-get slack-data-match :name))
                                                 (format "<!subteam^%s>" (plist-get slack-data-match :id))))
                                          (t
                                           (list (concat "@" (slack-user--name slack-data-match team))
                                                 (plist-get slack-data-match :id))))
                                      (slack-propertize-mention-text 'slack-message-mention-face
                                                                     display
                                                                     keyword))))
        (setq string (replace-match slack-replacement t nil string)))
      (setq start (match-end 0)))
    string))

(with-eval-after-load 'transient
  (transient-define-prefix ra/slack-transient ()
    "Slack"
    [:description
     (lambda ()
       (if-let* ((_ (fboundp #'slack-team-counts-summary))
                 (counts (slack-team-counts-summary slack-current-team))
                 (ch (cdr (assq 'channel counts)))
                 (th (cdr (assq 'thread counts)))
                 (total (+ (cdr ch) (cdr th)))
                 (has-unreads (or (car ch) (car th))))
           (format "Slack (%s) %s\n"
                   (slack-team-name slack-current-team)
                   (if has-unreads
                       (propertize
                        (format "[%s]" total)
                        'face 'slack-modeline-has-unreads-face)
                     ""))
        "Slack\n"))
     ["Navigate"
      :if (##and (fboundp #'slack-team-counts-summary)
                 (slack-team-counts-summary slack-current-team))
      ("u" (lambda ()
             (if-let* ((count (ra/slack-unread-rooms-count))
                       (_ (> count 0)))
                 (format "Unread (%s)" (number-to-string count))
               "Unread"))
       slack-select-unread-rooms)
      ("t" (lambda ()
             (if-let* ((_ (fboundp #'slack-team-counts-summary))
                       (counts (slack-team-counts-summary slack-current-team))
                       (th (cdr (assq 'thread counts)))
                       (count (cdr th))
                       (_ (> count 0)))
                 (format "Threads (%s)"
                         (propertize (number-to-string count)
                                     'face 'slack-modeline-thread-has-unreads-face))
               "Threads"))
       slack-all-threads)
      ("r" "Rooms" slack-select-rooms)
      ("d" "DM" slack-im-open)
      ("c" "Channel" slack-channel-select)
      ("g" "Groups" slack-group-select)]
     ["Actions"
      :if (##and (fboundp #'slack-team-counts-summary)
                 (slack-team-counts-summary slack-current-team))
      ("/" "Search messages" slack-search-from-messages)
      ("?" "Search files" slack-search-from-files)
      ("f" "Find user" slack-user-select)
      ("s" "Scheduled messages" slack-scheduled-messages-show)
      ("M" "Schedule message" ra/slack-schedule-message)
      ("*" "Starred items" slack-stars-list)
      ("F" "Files" slack-file-list)
      ("a" "Activity feed" slack-activity-feed-show)
      ("l" "Open link/permalink" slack-open-url)]
     ["Status"
      :if (##and (fboundp #'slack-team-counts-summary)
                 (slack-team-counts-summary slack-current-team))
      ("z s" "Set status" slack-user-set-status)
      ("z r" "Reset status" slack-user-reset-status)
      ("z t" "Switch team" slack-change-current-team)
      ("z u" "Update modeline" slack-update-modeline)
      ("z k" "Kill all buffers" slack-kill-all-buffers)]
     ["Setup"
      ("S" "Start" slack-start)
      ("K" "Stop" slack-stop)]]
    [["Channel"
      :if ra/slack-channel-buffer-p
      ("C i" "Channel info" slack-show-channel-info)
      ("C t" "Set topic" slack-channel-set-topic)
      ("C p" "Set purpose" slack-channel-set-purpose)
      ("C m" "Members" slack-room-user-select)
      ("C P" "Pins list" slack-room-pins-list)
      ("C I" "Invite user" slack-channel-invite)
      ("C j" "Join channel" slack-channel-join)
      ("C l" "Leave channel" slack-channel-leave)]
     ["DM"
      :if ra/slack-im-buffer-p
      ("P" "View user profile" slack-room-user-select)
      ("Q" "Close DM" slack-im-close)
      ("G" "Start group DM" slack-group-mpim-open)]
     ["Message"
      :if ra/slack-message-at-point-p
      ("o" "Open thread" slack-thread-show-or-create)
      ("w" "Forward/share" slack-message-share)
      ("y" "Copy link" slack-message-copy-link)
      ("O" "Open in app" slack-jump-to-app)
      ("B" "Open in browser" slack-jump-to-browser)
      ("e" "Add reaction" slack-message-add-reaction)
      ("E" "Remove reaction" slack-message-remove-reaction)
      ("p" "Pin message" slack-message-pins-add)
      ("x" "Unpin message" slack-message-pins-remove)
      ("D" "Delete message" slack-message-delete)
      ("W" "Edit message" slack-message-edit)]]))

(elpaca ace-link
  (ace-link-setup-default))

(with-eval-after-load 'lui-mode
  (add-to-list 'lui-mode-hook #'emojify-mode))

;; Set default browser to `eww-browse-url'. To browse using default browser, just \\[eww-browse-with-external-browser]
;; (default `&') away this overrides `browse-url-default-browser' so that it still leverages the `browse-url-handlers'
;; mechanism
(define-advice browse-url-default-browser (:override (url &rest args) :prefer-eww)
  "prefer `eww-browse-url' when browsing with default browser"
  (eww-browse-url url args))

(defun ra/browse-url-github-non-forge-p (url)
  "Non-`forge' github links"
  (and (string-match-p (rx bos "https://github.com") url)
       (not (forge--browse-url-handler-predicate url))))

(defvar ra/main-browser-urls '( "reddit.com" "mermaid-js.github.io"
                                "mermaid.live" "youtube.com"
                                "accounts.google.com" "meet.google.com"
                                "slack.com" "datadoghq.com"
                                "atlassian.net")
  "Urls that should be opened in main browser using `browse-url-xdg-open'")

(setopt browse-url-browser-function #'browse-url-default-browser
        browse-url-secondary-browser-function #'browse-url-xdg-open
        browse-url-handlers `((,(rx bos "https://" (or "docs" "sheets" "slides") ".google.com") . ,#'browse-url-xdg-open)
                              (,(rx bos (or "http" "https") "://" (0+ nonl) (opt ".") (eval (cons 'or ra/main-browser-urls))) . ,#'browse-url-xdg-open)
                              (,#'ra/browse-url-github-non-forge-p . ,#'browse-url-xdg-open)))

(elpaca (firefox-cookies :host github :repo "https://github.com/DzmingLi/firefox-cookies.el" :rev "fab3f48837c96d3925c024fb2ad9a400ab54df76"))

(provide '+apps)
;;; +apps.el ends here
