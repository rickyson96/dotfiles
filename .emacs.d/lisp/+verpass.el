;;; +verpass.el --- Verpass - Verb way of storing secret headers (pgpass way)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ricky Anderson

;; Author: Ricky Anderson <randerson@fedora>
;; Keywords: tools, convenience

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

(defgroup verpass nil
  "Verpass")

(defcustom verpass-file
  "~/.verpass"
  "Verpass file"
  :type 'file
  :group 'verpass)

(defcustom verpass-prompt-on-env-list
  '("production" "prod")
  "List of verpass env that prompt when sending requests")


(defun verpass-setup-request (rs)
  "Setup verpass for request RS on `verb'.

This is intended to be used in `Verb-Map-Request' header property.

:properties:
:Verb-Map-Request: verpass-setup-request
:end:"
  (unless (eql (file-modes verpass-file) #o600)
	(user-error "Verpass file `%s' file-mode should be 600" verpass-file))

  (with-current-buffer (find-file-noselect verpass-file)
	(goto-char (point-min))
	(thread-last (current-buffer)
				 (read)
				 (assoc-string "host")
				 (cadr))))

(provide '+verpass)
;;; +verpass.el ends here
