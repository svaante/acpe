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

;; Make `next-error' (M-g n) and `previous-error' (M-g p) in an acpe
;; session buffer cycle through sessions waiting on the user, that is
;; sessions that are idle or have a pending permission request.
;; Sessions are visited from the most recently updated.  How many
;; sessions are waiting is shown in the global mode line.

;;; Code:

(require 'acpe)

(defvar acpe--next-error-last nil
  "Connection of the session last visited by `acpe--next-error'.")

(defun acpe--next-error-sessions ()
  "Return connections with a live buffer, the most recently updated first."
  (cl-sort (cl-remove-if-not
            (lambda (conn)
              (buffer-live-p (acpe--output-buffer conn)))
            (copy-sequence acpe--connections))
           (lambda (a b) (time-less-p b a))
           :key #'acpe--updated))

(defun acpe--next-error (n &optional reset)
  "Visit the Nth next session waiting on the user, for `next-error-function'.
A session is waiting if it is idle or a permission is pending.  Sessions
are visited from the most recently updated, wrapping around, starting
from the session in the selected window or the one visited last.  With
RESET, start from the first."
  (let* ((conns (acpe--next-error-sessions))
         (current (unless reset
                    (or (buffer-local-value 'acpe--connection (window-buffer))
                        acpe--next-error-last)))
         (pos (or (cl-position current conns) (if (< n 0) 0 -1)))
         (conn (and
                conns
                (cl-loop
                 with left = (abs n)
                 for i from (if (zerop n) 0 1) to (* (length conns) (max 1 left))
                 for conn = (nth (mod (+ pos (if (< n 0) (- i) i))
                                      (length conns))
                                 conns)
                 when (and (acpe--waiting-p conn)
                           (<= (cl-decf left) 0))
                 return conn))))
    (unless conn
      (user-error "No acpe session waiting"))
    (setq acpe--next-error-last conn)
    (pop-to-buffer (acpe--output-buffer conn)
                   '((display-buffer-reuse-window display-buffer-same-window)))))

(defun acpe-next-error-mouse (event)
  "Visit the next session waiting on the user, from a mode line EVENT."
  (interactive "e")
  (with-selected-window (posn-window (event-start event))
    (acpe--next-error 1)))

(defvar acpe-next-error-mode-line
  `(:eval
    (when-let* ((n (cl-count-if #'acpe--waiting-p (acpe--next-error-sessions)))
                ((> n 0)))
      (propertize (format "[acpe %d]" n)
                  'help-echo "Sessions waiting on you\nmouse-1: visit next"
                  'mouse-face 'mode-line-highlight
                  'local-map ',(let ((map (make-sparse-keymap)))
                                 (define-key map [mode-line mouse-1]
                                             #'acpe-next-error-mouse)
                                 map))))
  "Mode line construct counting sessions waiting on the user.
Added to `global-mode-string' by `acpe-next-error-setup'.")
(put 'acpe-next-error-mode-line 'risky-local-variable t)

(defun acpe--next-error-find-buffer (&rest _)
  "Return the current buffer, for `next-error-find-buffer-function'.
This makes `next-error' in a session buffer visit sessions, even after
another `next-error' buffer such as a grep was used."
  (current-buffer))

;;;###autoload
(defun acpe-next-error-setup ()
  "Make `next-error' in the current session buffer visit waiting sessions.
Also count waiting sessions in `global-mode-string'.  For
`acpe-prompt-mode-hook'."
  (setq-local next-error-function #'acpe--next-error
              next-error-find-buffer-function #'acpe--next-error-find-buffer)
  (add-to-list 'global-mode-string 'acpe-next-error-mode-line t))

(provide 'acpe-next-error)
;;; acpe-next-error.el ends here
