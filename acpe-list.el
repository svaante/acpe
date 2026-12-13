;;; acpe-list.el --- List acpe sessions  -*- lexical-binding: t -*-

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

;; A `tabulated-list-mode' menu of acpe sessions.
;;
;;   * M-x acpe-list to show all live sessions
;;   * C-u M-x acpe-list to also show stored sessions

;;; Code:

(require 'acpe)

(defun acpe--list-status (conn)
  "Return a propertized status string for CONN."
  (pcase-let ((`(,face ,label)
               (cond ((not (acpe--initialized-p conn))
                      '(shadow                    "Init"))
                     ((acpe--cancelling conn)
                      '(shadow                    "Stop"))
                     ((acpe--pending-permissions conn)
                      '(compilation-warning       "Perm"))
                     ((> (jsonrpc-continuation-count conn) 0)
                      '(compilation-mode-line-run "Busy"))
                     (t
                      '(compilation-info          "Idle")))))
    (propertize label 'font-lock-face face)))

(defvar acpe-list-max-entries 50)

(defvar-local acpe-list--show-inactive nil
  "Non-nil means also list stored sessions without a live connection.")

(defun acpe--list-entries ()
  "Return `tabulated-list-entries' for all live connections.
With `acpe-list--show-inactive', also include stored sessions.  The ID
of an entry is either a connection or a session store record."
  (append
   (mapcar
    (lambda (conn)
      (list conn
            (vector
             (acpe--list-status conn)
             (format-seconds "%Y, %D, %H, %M, %z%S ago"
                             (float-time (time-since (acpe--updated conn))))
             (if-let* ((dir (acpe--working-directory conn)))
                 (file-name-nondirectory (directory-file-name dir))
               "")
             (or (acpe--title conn) (acpe--last-prompt conn) "")
             (string-join (map-values (acpe-info conn)) " "))))
    acpe--connections)
   (when acpe-list--show-inactive
     (cl-loop
      with live = (mapcar #'acpe--session-id acpe--connections)
      for record in (take acpe-list-max-entries (acpe--session-store-read))
      for title = (plist-get record :firstPrompt)
      for prompt = (plist-get record :lastPrompt)
      unless (member (plist-get record :sessionId) live)
      collect
      (list record
            (vector
             (propertize "Off" 'font-lock-face 'shadow)
             (format-seconds "%Y, %D, %H, %M, %z%S ago"
                             (float-time (time-since (plist-get record :updatedAt))))
             (file-name-nondirectory
              (directory-file-name (plist-get record :workingDirectory)))
             (or title prompt "")
             (string-join (map-values (plist-get record :info)) " ")))))))

(defun acpe--list-updated (id)
  "Return the last update time of list entry ID."
  (if (cl-typep id 'acpe-connection)
      (acpe--updated id)
    (plist-get id :updatedAt)))

(defun acpe--list-updated-less-p (a b)
  "Return non-nil if entry A was updated more recently than entry B."
  (time-less-p (acpe--list-updated (car b)) (acpe--list-updated (car a))))

(defvar-keymap acpe-list-mode-map
  :doc "Keymap for `acpe-list-mode'."
  :parent tabulated-list-mode-map
  "RET"     #'acpe-list-visit-buffer
  "C-c C-c" #'acpe-list-accept
  "C-c C-k" #'acpe-list-cancel
  "C-c r"   #'acpe-list-rename)

(define-derived-mode acpe-list-mode tabulated-list-mode "Acpe Menu"
  "Major mode listing acpe sessions.
\\{acpe-list-mode-map}"
  (setq tabulated-list-format
        [("Status"    6 t)
         ("Updated"   15 acpe--list-updated-less-p)
         ("Directory" 25 t)
         ("Title"     50 t)
         ("Info"      0 t)])
  (setq tabulated-list-entries #'acpe--list-entries)
  (setq tabulated-list-sort-key '("Updated"))
  (setq-local quit-window-kill-buffer t)
  (tabulated-list-init-header))

(defun acpe-list-visit-buffer (&optional single)
  "Visit the session buffer at point.
If optional argument SINGLE is non-nil, then also ensure there is only
one window."
  (interactive "P")
  (when-let* ((id (tabulated-list-get-id)))
    (if (cl-typep id 'acpe-connection)
        (switch-to-buffer (acpe--output-buffer id))
      (acpe--session-visit (plist-get id :sessionId)))
    (when single
      (delete-other-windows))))

(defun acpe-list-accept ()
  "Accept the oldest pending permission for the session at point."
  (interactive)
  (when-let* ((conn (tabulated-list-get-id))
              ((cl-typep conn 'acpe-connection)))
    (acpe-accept conn)
    (revert-buffer)))

(defun acpe-list-rename (conn title)
  "Set the session title of CONN at point to TITLE."
  (interactive
   (let ((conn (tabulated-list-get-id)))
     (unless (cl-typep conn 'acpe-connection)
       (user-error "No live session at point"))
     (list conn (read-string "Session title: " (acpe--title conn)))))
  (acpe-rename conn title)
  (revert-buffer))

(defun acpe-list-cancel ()
  "Cancel the current turn for the session at point."
  (interactive)
  (when-let* ((conn (tabulated-list-get-id))
              ((cl-typep conn 'acpe-connection)))
    (acpe-cancel conn)
    (revert-buffer)))

;;;###autoload
(defun acpe-list (&optional show-inactive other-window-p)
  "Display a list of all active acpe sessions.
With prefix argument SHOW-INACTIVE, also list stored sessions without a
live connection, across all directories.
OTHER-WINDOW-P says to use another window."
  (interactive "P")
  (with-current-buffer (get-buffer-create "*acpe list*")
    (unless (derived-mode-p 'acpe-list-mode)
      (acpe-list-mode))
    (setq acpe-list--show-inactive show-inactive)
    (revert-buffer)
    (if other-window-p
        (pop-to-buffer (current-buffer) t)
      (switch-to-buffer (current-buffer)))))

(declare-function evil-make-overriding-map "ext:evil-core")

(with-eval-after-load 'evil
  (evil-make-overriding-map acpe-list-mode-map))

(provide 'acpe-list)

;;; acpe-list.el ends here
