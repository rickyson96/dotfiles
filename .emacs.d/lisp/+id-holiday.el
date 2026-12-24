;;; +id-holiday.el --- Indonesian Holiday            -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ricky Anderson

;; Author: Ricky Anderson <randerson@fedora>
;; Keywords: calendar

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

(eval-when-compile
  (require 'calendar)
  (require 'holiday))

(defvar id-holidays
  '((holiday-fixed 1 1 "New Year's Day")
	(holiday-fixed 3 19 "Bali's Day of Silence (Nyepi)")
	(holiday-fixed 6 1 "Pancasila's Day")
	(holiday-fixed 5 1 "International Labor Day")
	(holiday-fixed 8 17 "Independence Day")
	(holiday-fixed 12 25 "Christmas")
	(holiday-islamic 9 1 "Ramadan Begins")
	(holiday-islamic 10 1 "Eid al-Fitr")
	(holiday-islamic 12 10 "Eid al-Adha")
	(holiday-islamic 3 12 "Maulid Nabi Muhammad")
	(holiday-islamic 7 26 "Ascension of the Prophet Muhammad")
	(holiday-islamic-new-year)
	(holiday-chinese-new-year)
	(holiday-easter-etc 0 "Easter Sunday")
	(holiday-easter-etc -2 "Good Friay")
	(holiday-easter-etc 39 "Ascension Day"))
  "Indonesian holidays")

(define-advice holiday-islamic (:filter-args (args) one-day-offset)
  "Indonesia is GMT+7, while US is GMT-7. Computed islamic date usually are 1 day
behind. This tries to fix it. There might some case that this are wrong."
  (cl-destructuring-bind (month date year) args
	(list month (1+ date) year)))

(setopt calendar-holidays id-holidays)

(provide '+id-holiday)
;;; +id-holiday.el ends here
