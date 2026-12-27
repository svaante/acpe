;;; acpe-waiting.el --- Visit acpe sessions waiting on the user  -*- lexical-binding: t -*-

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

;; C-c n and C-c p in session buffers visit the next and previous
;; session waiting on the user, in the order they started waiting.
;; With `repeat-mode', n and p keep going.  A permission request out
;; of view says how to get to it.

;;; Code:

(require 'acpe)

(defvar acpe--waiting-since (make-hash-table :test #'eq :weakness 'key)
  "Time each connection last started waiting on the user.")

;;;###autoload
(defun acpe-waiting-stamp (conn)
  "Record that CONN started waiting on the user now.
For `acpe-finished-hook' and `acpe-permission-hook'."
  (puthash conn (current-time) acpe--waiting-since))

(defun acpe--waiting-since (conn)
  "Return the time CONN started waiting, or nil if it never did."
  (or (gethash conn acpe--waiting-since)
      (and (acpe--waiting-p conn) (acpe--updated conn))))

;;;###autoload
(defun acpe-next-waiting (&optional n)
  "Visit the Nth next session waiting on the user.
A session is waiting if it is idle or a permission is pending.  They
are visited in the order they started waiting, so a session that just
finished or asked for permission comes last.  From a session that is
no longer waiting, continue from where it was; from another buffer,
start at the one that started waiting last and count back from there.
Signal an error past either end instead of wrapping around."
  (interactive "p")
  (let* ((n (or n 1))
         (since (and acpe--connection
                     (acpe--waiting-since acpe--connection)))
         (backward (or (< n 0) (null since)))
         (conns (cl-sort (cl-remove-if-not
                          (lambda (conn)
                            (and (buffer-live-p (acpe--output-buffer conn))
                                 (acpe--waiting-p conn)
                                 (or (null since)
                                     (if backward
                                         (time-less-p (acpe--waiting-since conn)
                                                      since)
                                       (time-less-p since
                                                    (acpe--waiting-since conn))))))
                          (copy-sequence acpe--connections))
                         (if backward (lambda (a b) (time-less-p b a)) #'time-less-p)
                         :key #'acpe--waiting-since))
         (conn (nth (1- (abs n)) conns)))
    (unless conn
      (user-error "No %s acpe session waiting"
                  (if backward "earlier" "later")))
    (pop-to-buffer (acpe--output-buffer conn)
                   '((display-buffer-reuse-window display-buffer-same-window)))))

;;;###autoload
(defun acpe-previous-waiting (&optional n)
  "Visit the Nth previous session waiting on the user.
See `acpe-next-waiting'."
  (interactive "p")
  (acpe-next-waiting (- (or n 1))))

(defvar-keymap acpe-waiting-repeat-map
  :doc "Repeat map for `acpe-next-waiting'/`acpe-previous-waiting'."
  :repeat t
  "n" #'acpe-next-waiting
  "p" #'acpe-previous-waiting)

;;;###autoload
(defun acpe-waiting-permission-message (conn)
  "Say how to visit CONN's permission request, unless it is in view.
For `acpe-permission-hook'."
  (unless (eq (window-buffer) (acpe--output-buffer conn))
    (message "acpe: %s needs permission, %s to visit"
             (or (acpe--title conn) (acpe--agent-name conn))
             (substitute-command-keys "\\[acpe-next-waiting]"))))

;;;###autoload
(with-eval-after-load 'acpe
  (dolist (map (list acpe-prompt-mode-map acpe-control-mode-map))
    (keymap-set map "C-c n" #'acpe-next-waiting)
    (keymap-set map "C-c p" #'acpe-previous-waiting)))

(provide 'acpe-waiting)
;;; acpe-waiting.el ends here
