;;; chambel.el --- Unofficial UI on Emacs for chamber  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ricky Anderson

;; Author: Ricky Anderson <randerson@fedora>
;; Keywords: unix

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

(define-derived-mode chambel-list-service-mode 'tabulated-list-mode "CL-Services"
  )

(string-match (rx (group (minimal-match (0+ nonl))) (>= 2 space)) (shell-command-to-string "chamber list staging/live/payconfirm"))
(match-string 1 (shell-command-to-string "chamber list staging/live/payconfirm"))


(xr (rx unmatchable))


(provide 'chambel)
;;; chambel.el ends here
