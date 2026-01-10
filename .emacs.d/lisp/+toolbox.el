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
     "pkill -SIGUSR2 waybar"
     :utils '("waybar")
     :silent-success t))

  (defun ra/expose-port (port)
    "Expose PORT via tailscale funnel"
    (interactive "nExpose Port: ")
    (dwim-shell-command-execute-script
     "Expose PORT via tailscale funnel"
     (format "sudo tailscale funnel %d" port)
     :utils '("tailscale")
     :focus-now t))

  (autoload #'dwim-shell-command "dwim-shell-command")
  (autoload #'dwim-shell-command-on-marked-files "dwim-shell-command"))

(elpaca (emacs-everywhere :host github :repo "tecosaur/emacs-everywhere"
                          :remotes ("wayland" :repo "zauster/emacs-everywhere")))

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


(provide '+toolbox)
;;; +toolbox.el ends here
