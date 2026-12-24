;;; +toolbox.el --- Toolbox                          -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Ricky Anderson

;; Author: Ricky Anderson <randerson@thinky>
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

(elpaca dwim-shell-command
  (defun ra/sc-log-handpoint-terminal ()
    "Run \"adb logcat | grep App-Detailed-Logger\" on a separate buffer."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Handpoint: App-Detailed-Logger"
     "adb logcat | rg App-Detailed-Logger"
     :utils '("adb" "rg")
     :shell-util "sh"
     :shell-args "-c"
     :focus-now t
     :no-progress t))

  (defun ra/sc-connect-vpn ()
    "Connect to paystone vpn on emacs background instance."
    (interactive)
    (dwim-shell-command-on-marked-files
     "OpenVPN: Paystone"
     "pass show jumpcloud.com/randerson@paystone.com | sudo -S openvpn --config /home/randerson/Downloads/randerson.conf --auth-user-pass (echo -e \"randerson\n$(pass show jumpcloud.com/randerson@paystone.com | head -n1)\" | psub)"
     :utils '("fish" "openvpn" "pass")
     :shell-util "fish"
     :shell-args "-c"
     :no-progress t
     :error-autofocus nil))

  (defun ra/sc-stop-vpn ()
    "Stop vpn."
    (interactive)
    (with-current-buffer (get-buffer "*OpenVPN: Paystone*")
      (comint-interrupt-subjob)
      (kill-buffer)))

  (defun ra/copy-qr-from-clipboard-image ()
    "Copy qr content from clipboard qr image"
    (interactive)
    (dwim-shell-command-on-marked-files
     "Copy QR Content"
     "wl-paste | zbarimg PNG:- | cut -d: -f2- | wl-copy"
     :utils '("fish" "zbarimg" "wl-paste" "wl-copy")
     :shell-util "fish"
     :shell-args "-c"
     :error-autofocus nil))

  (defun ra/convert-video-to-mp4 ()
    "Convert video to mp4 using ffmpeg."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert Video to mp4"
     "ffmpeg -i '<<f>>' '<<fne>>.mp4'"
     :utils '("ffmpeg")))

  (defun ra/dragon ()
    "run `dragon' on current file"
    (interactive)
    (dwim-shell-command-on-marked-files
     "Drag and Drop on Files"
     "dragon-drop '<<*>>'"
     :utils '("dragon-drop")
     :silent-success t))

  (defun ra/restart-waybar ()
    "Restart waybar"
    (interactive)
    (dwim-shell-command-on-marked-files
     "Restart Waybar"
     "systemctl --user reload-or-restart waybar"
     :utils '("waybar")
     :silent-success t))

  (defun ra/expose-port (port)
    "Expose PORT via tailscale funnel"
    (interactive "nExpose Port: ")
    (dwim-shell-command-on-marked-files
     "Expose PORT via tailscale funnel"
     (format "sudo tailscale funnel %d" port)
     :utils '("tailscale")
     :focus-now t))

  (defun ra/convert-pdf-to-images (ask-density)
    "Convert video to mp4 using ffmpeg."
    (interactive "P")
    (let ((density 300))
      (when ask-density
        (setq density (read-number "Density: " 300)))
      (dwim-shell-command-on-marked-files
       "Convert pdf to images"
       (format "convert -density %s '<<f>>' '<<fne>>.jpg'" density)
       :utils '("convert"))))

  (defun ra/compile-qmk (side)
    (interactive (list (completing-read "Side: " '(left right nil) nil)))
    (let ((km "-km rickyson")
          (kb "-kb handwired/dactyl_manuform/5x6_5")
          (bl (pcase side
                ("left" "-bl avrdude-split-left")
                ("right" "-bl avrdude-split-right")))
          (cmd "qmk flash"))
      (dwim-shell-command-on-marked-files
       "Flash qmk keyboard"
       (format "qmk flash %s %s %s" km kb (or bl ""))
       :utils '("qmk")
       :focus-now t)))

  (defun ra/restart-waybar ()
    "Restart `waybar'"
    (interactive)
    (dwim-shell-command-on-marked-files
     "Restart waybar"
     "pkill -USR2 waybar"
     :utils "waybar"
     :silent-success t))

  (defun ra/combine-images ()
    "Combine multiple images using `magick'"
    (interactive)
    (dwim-shell-command-on-marked-files
     "Combine Images"
     (format "magick <<*>> +append combined-%s.jpg" (ra/iso8601-now-time))
     :utils "magick"
     :silent-success t))

  (autoload #'dwim-shell-command "dwim-shell-command")
  (autoload #'dwim-shell-command-on-marked-files "dwim-shell-command"))

(defun emacs-everywhere--app-info-linux-hyprland ()
  "Return information on the current active window, on a Linux Hyprland session."
  (require 'json)
  (let* ((json-string (emacs-everywhere--call "hyprctl" "-j" "activewindow"))
         (json-object (json-read-from-string json-string))
         (window-id (cdr (assoc 'address json-object)))
         (app-name (cdr (assoc 'class json-object)))
         (window-title (cdr (assoc 'title json-object)))
         (window-geometry (list (aref (cdr (assoc 'at json-object)) 0)
                                (aref (cdr (assoc 'at json-object)) 1)
                                (aref (cdr (assoc 'size json-object)) 0)
                                (aref (cdr (assoc 'size json-object)) 1))))
    (make-emacs-everywhere-app
     :id window-id
     :class app-name
     :title window-title
     :geometry window-geometry)))

(elpaca (emacs-everywhere :host github :repo "tecosaur/emacs-everywhere")
  (with-eval-after-load 'emacs-everywhere
    (setopt emacs-everywhere-system-configs (append '(((wayland . Hyprland)
                                                    :focus-command ("hyprctl" "dispatch" "'hl.dsp.focus({window = \"address:%w\"})'")
                                                    :info-function emacs-everywhere--app-info-linux-hyprland
                                                    :paste-command (("dotool") ("ydotool" "key" "42:1" "110:1" "42:0" "110:0")
		                                                            ("wtype" "-M" "Shift" "-P" "Insert" "-m" "Shift" "-p"
			                                                         "Insert"))
                                                    :copy-command ("bash" "-c" "wl-copy < %f")))
                                                    emacs-everywhere-system-configs))))


(defvar ra/iso8601-time-format "%FT%T%z"
  "ISO-8601 date format")
(defun ra/parse-date-from-unix (time &optional zone)
  "Parse time from unix to human readable format. `universal-argument' to define zone"
  (interactive (list (read-number "Unix Millis: ")
                     (when current-prefix-arg (read-string "Zone: " "UTC" nil '("UTC-7" "Asia/Jakarta")))))
  (when (> time (expt 10 10))
    (setq time (/ time 1000)))
  (let ((result (format-time-string "%Y-%m-%d %H:%M:%S %z" time zone)))
    (kill-new result)
    (message result)))

(defun ra/unix-now-time (&optional zone)
  "Get current unix time. `universal-argument' to define zone"
  (interactive (list (when current-prefix-arg (read-string "Zone: " "UTC" nil '("UTC-7" "Asia/Jakarta")))))
  (let ((result (format-time-string "%s%3N" (current-time) zone)))
    (kill-new result)
    (message result)))

(defun ra/iso8601-now-time (&optional zone)
  "Get current time in ISO-8601 format. `universal-argument' to define zone"
  (interactive (list (when current-prefix-arg (read-string "Zone: " "UTC" nil '("UTC-7" "Asia/Jakarta")))))
  (let ((result (format-time-string ra/iso8601-time-format (current-time) zone)))
    (kill-new result)
    (message result)))

(defun ra/iso8601-now-time-with-colon-zone (&optional zone)
  "Get current time in ISO-8601 format. `universal-argument' to define zone"
  (interactive (list (when current-prefix-arg (read-string "Zone: " "UTC" nil '("UTC-7" "Asia/Jakarta")))))
  (let* ((time-without-zone (format-time-string "%FT%T" (current-time) zone))
         (time-zone (format-time-string "%z" (current-time) zone))
         (format-time-zone (concat (substring time-zone 0 -2) ":" (substring time-zone -2)))
         (result (concat time-without-zone format-time-zone)))
    (kill-new result)
    (message result)))

(defun ra/url-encode-string (string)
  "URL encode STRING.

This function's main purpose is to remind me of encoding url in emacs is called `url-hexify-string'.

`url-encode-url' is for sanitizing url, not encoding the whole content into query param.
It works most of the time, but sometime, you want to encode stuff that's a valid url, you can't.

Example:
 (url-encode-url \"test@example.com\") => \"test@example.com\"
 (url-hexify-string \"test@example.com\") => \"test%40example.com\"
"
  (interactive (list (if (use-region-p)
                        (buffer-substring-no-properties (use-region-beginning) (use-region-end))
                      (read-string "String to encode: "))))
  (let ((encoded (url-hexify-string string)))
    (if (use-region-p)
        (progn
          (delete-region (use-region-beginning) (use-region-end))
          (insert encoded))
      (kill-new encoded)
      (message "Encoded: %s" encoded))))

(defun ra/url-decode-string (string)
  "URL encode STRING.

This function's main purpose is to remind me of encoding url in emacs is called `url-unhex-string'."
  (interactive (list (if (use-region-p)
                        (buffer-substring-no-properties (use-region-beginning) (use-region-end))
                      (read-string "String to dncode: "))))
  (let ((encoded (url-unhex-string string)))
    (if (use-region-p)
        (progn
          (delete-region (use-region-beginning) (use-region-end))
          (insert encoded))
      (kill-new encoded)
      (message "Encoded: %s" encoded))))

(defun ra/base64-decode (string)
  "base64 decode STRING interactively.

Under the hood, this uses `base64-decode-string'"
  (interactive (list (if (use-region-p)
                        (buffer-substring-no-properties (use-region-beginning) (use-region-end))
                      (read-string "String to decode: "))))
  (let ((encoded (base64-decode-string string)))
    (if (use-region-p)
        (progn
          (delete-region (use-region-beginning) (use-region-end))
          (insert encoded))
      (kill-new encoded)
      (with-current-buffer (get-buffer-create "*decoded base64 result*")
        (erase-buffer)
        (insert encoded)
        (display-buffer "*decoded base64 result*")))))

(defun ra/jwt-decode-string (string)
  "decode JWT token and parses the content.

This doesn't validate or verify JWT token"
  (when-let* ((parts (split-string string (rx ".")))
              (content (nth 1 parts)))
    (base64-decode-string content t)))

(defun ra/jwt-decode (string)
  "base64 decode STRING interactively.

Under the hood, this uses `ra/jwt-decode-string'"
  (interactive (list (if (use-region-p)
                        (buffer-substring-no-properties (use-region-beginning) (use-region-end))
                      (read-string "String to decode: "))))
  (let ((encoded (ra/jwt-decode-string string)))
    (if (use-region-p)
        (progn
          (delete-region (use-region-beginning) (use-region-end))
          (insert encoded))
      (kill-new encoded)
      (with-current-buffer (get-buffer-create "*decoded JWT result*")
        (erase-buffer)
        (insert encoded)
        (jsonian-mode)
        (jsonian-format-region (point-min) (point-max))
        (display-buffer "*decoded JWT result*")))))

(defun ra/minibuffer-on-frame (frame-name fn)
  (let ((frame (make-frame `((minibuffer . only)
                             (name . ,frame-name)
                             (height . 10)
                             (width . 80)))))
      (with-selected-frame frame
        (ra/set-font)
        (let ((minibuffer-exit-hook (append minibuffer-exit-hook `(,(##delete-frame frame)))))
          (funcall fn)))))

(defvar ra/dashboard-otps-table-list
  '(("stg-md-totp" "MD Staging")
    ("prod-md-totp" "MD Production")))

(defun ra/dashboard-otps--entries ()
  "Return list of (LABEL EMAIL SECRET) from the dashboard org tables."
  (with-current-buffer (find-file-noselect "/home/randerson/org/debug/xendit/dashboard.org")
    (mapcan (pcase-lambda (`(,table-name ,alias))
              (thread-last table-name
                           (org-babel-ref-resolve)
                           (seq-filter #'listp)
                           (cdr)
                           (mapcar (##cons (format "%s: %s" alias (car %1)) %1))))
            ra/dashboard-otps-table-list)))

(defun ra/get--dashboard-otps (email)
  "Return the current TOTP for EMAIL."
  (let ((secret (nth 2 (seq-find (##equal (nth 1 %) email)
                                 (ra/dashboard-otps--entries)))))
    (car (process-lines "oathtool" "--totp" "--base32" secret))))

(defun ra/copy-dashboard-otps (email)
  "Copy the current TOTP for EMAIL to the clipboard.
Interactively, prompt for EMAIL with `completing-read'."
  (interactive
   (let ((entries (ra/dashboard-otps--entries)))
     (list (nth 1 (assoc (completing-read "Get OTPs: " (mapcar #'car entries))
                         entries)))))
  (start-process "dashboard-otp-wl-copy"
                 "*dashboard-otp-copy*"
                 "wl-copy"
                 (ra/get--dashboard-otps email)))

(defun ra/get-dashboard-otps ()
  (ra/minibuffer-on-frame "dashboard-otps"
                          (lambda () (call-interactively #'ra/copy-dashboard-otps))))

(defun ra/get-totp (secret)
  "Get current totp value from SECRET"
  (interactive "sSecret: ")
  (let ((totp (shell-command-to-string (format "oathtool --totp --base32 %s" secret))))
    (kill-new totp)
    (message "TOTP Copied, value: %s" totp)))

(defun ra/xda--browse-ad (path)
  "`browse-url-xdg-open' to Admin Dashboard.
Path should contain 1 %s for inserting BID"
  (let ((ad-env-alist '(("production" . "https://admin-dashboard.tidnex.com")
                        ("staging" . "https://admin-dashboard-ui-stg-live.ap-southeast-1.stg.tidnex.dev"))))
    (browse-url-xdg-open
     (concat (cdr (assoc-string (completing-read "AD Env: " ad-env-alist nil t) ad-env-alist))
             (format path
                     (read-string "Business ID: "))))))

(defun ra/xda-browse-ad-customer-details ()
  "Browse AD customer details."
  (interactive)
  (ra/xda--browse-ad "/customer-details/%s"))

(defun ra/xda-browse-ad-account-management ()
  "Browse AD account management."
  (interactive)
  (ra/xda--browse-ad "/account-management/?q=%s&country_code=ALL&kyc_product_code=all_payment_gateway&offset=0&limit=10&pagination%%5Bpage_number%%5D=1&pagination%%5Bitems_per_page%%5D=10&sort%%5Bregistration_date%%5D=DESC"))

(defvar ra/xda-buddy-project-list
  '("xendit-dashboard-ui"
    "xendit-credentials-ui"
    "xendit-onboarding-cms-service"
    "xendit-kyc-service"
    "xendit-kyc-automation-service"
    "xendit-go-live-service"
    "xsh-dashboard-utils"
    "dashboard-gateway-platform"
    "xendit-dashboard-gateway"
    "channel-activation-ui"
    "xendit-onboarding-ui"
    "accounts-service"
    "dashboard-notification-center"
    "dashboard-ui-webhook"
    "dashboard-ui-api-experience"
    "xendit-admin-dashboard"
    "xendit-admin-dashboard-auth-service"
    "xendit-admin-dashboard-macro-template"
    "xendit-admin-dashboard-ui"
    "xendit-admin-dashboard-workflow-app"
    "xendit-admin-dashboard-ui-toolkit")
  "Buddy project lists")

(defun ra/xda-browse-buddy (project)
  "Browes XDA Buddy project's pipeline"
  (interactive (list (completing-read "Project: " ra/xda-buddy-project-list)))
  (browse-url-xdg-open (format "https://asia.buddy.works/xendit/%s/pipelines" project)))

(defvar ra/xda-bytebase-project-list
  '("xendit-kyc-service" "xendit-golive-service"
    "xendit-user-service" "user-activity-service")
  "Bytebase project lists")

(defun ra/xda-browse-bytebase-sql-query (project)
  "Browes XDA bytebase sql editor"
  (interactive (list (completing-read "Project: " ra/xda-bytebase-project-list)))
  (browse-url-xdg-open (format "https://bytebase.mgmt.tidnex.com/sql-editor/projects/%s" project)))

(defun ra/xda-browse-bytebase-issue (project)
  "Browes XDA bytebase issue"
  (interactive (list (completing-read "Project: " ra/xda-bytebase-project-list)))
  (browse-url-xdg-open (format "https://bytebase.mgmt.tidnex.com/projects/%s/issues" project)))

(provide '+toolbox)
;;; +toolbox.el ends here
