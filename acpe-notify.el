;;; acpe-notify.el --- Desktop notifications for acpe sessions -*- lexical-binding: t -*-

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

;; Functions for `acpe-finished-hook' and `acpe-permission-hook' that
;; show a desktop notification when the agent finishes or asks for
;; permission, unless its session buffer is visible in a focused
;; frame.  On macOS it goes through AppleScript, elsewhere through
;; D-Bus, and without either it is shown in the echo area.

;;; Code:

(require 'acpe)

(declare-function notifications-notify "notifications")
(declare-function ns-do-applescript "nsfns.m")

(defun acpe--notify (conn body)
  "Show desktop notification BODY for CONN.
Do nothing if CONN's buffer is visible in a focused frame."
  (unless (when-let* ((buffer (acpe--output-buffer conn))
                      (window (get-buffer-window buffer 'visible)))
            (frame-focus-state (window-frame window)))
    (let ((title (format "acpe: %s" (or (acpe--title conn)
                                        (acpe--agent-name conn)))))
      (cond ((fboundp 'ns-do-applescript)
             (ns-do-applescript
              (format "display notification %S with title %S" body title)))
            ((featurep 'dbusbind)
             (require 'notifications)
             (notifications-notify :title title :body body :app-name "Emacs"))
            (t (message "%s: %s" title body))))))

;;;###autoload
(defun acpe-notify-finished (conn)
  "Notify that the agent on CONN finished.  For `acpe-finished-hook'."
  (acpe--notify conn "Finished"))

;;;###autoload
(defun acpe-notify-permission (conn)
  "Notify that the agent on CONN needs permission.
For `acpe-permission-hook'."
  (acpe--notify conn "Permission requested"))

(provide 'acpe-notify)
;;; acpe-notify.el ends here
