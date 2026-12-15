;;; acpe-next-error.el --- Visit waiting acpe sessions with next-error  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Count sessions waiting on the user, that is sessions that are idle
;; or have a pending permission request, in the global mode line.
;; Clicking the count runs `next-error', which steps through them from
;; the session list, see `acpe-list'.

;;; Code:

(require 'acpe)

(defvar acpe-next-error-mode-line
  `(:eval
    (when-let* ((n (cl-count-if
                    (lambda (conn)
                      (and (buffer-live-p (acpe--output-buffer conn))
                           (acpe--waiting-p conn)))
                    acpe--connections))
                ((> n 0)))
      (propertize (format "[acpe %d]" n)
                  'help-echo "Sessions waiting on you\nmouse-1: next-error"
                  'mouse-face 'mode-line-highlight
                  'local-map ',(let ((map (make-sparse-keymap)))
                                 (define-key map [mode-line mouse-1]
                                             #'next-error)
                                 map))))
  "Mode line construct counting sessions waiting on the user.
Added to `global-mode-string' by `acpe-next-error-setup'.")
(put 'acpe-next-error-mode-line 'risky-local-variable t)

;;;###autoload
(defun acpe-next-error-setup ()
  "Count sessions waiting on the user in `global-mode-string'.
For `acpe-prompt-mode-hook'."
  (add-to-list 'global-mode-string 'acpe-next-error-mode-line t))

(provide 'acpe-next-error)
;;; acpe-next-error.el ends here
