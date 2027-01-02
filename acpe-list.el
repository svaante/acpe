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
;;   * C-u M-x acpe-list to also show stored sessions, and those that
;;     agents know of from other clients; g asks the agents again
;;   * s in the list to only show sessions in directories matching a regexp
;;
;; The list is a `next-error' buffer, like *grep*: M-g n and M-g p move
;; the overlay arrow to the next live session and display it.  Each M-x
;; acpe-list starts over from the top.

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
                     ((acpe--busy-p conn)
                      '(compilation-mode-line-run "Busy"))
                     (t
                      '(compilation-info          "Idle")))))
    (propertize label 'font-lock-face face)))

(defvar acpe-list-max-entries 50)

(defvar-local acpe-list--show-inactive nil
  "Non-nil means also list sessions without a live connection.
Those are stored ones and ones that agents have listed.")

(defvar-local acpe-list--directory-regexp nil
  "If non-nil, only list sessions whose directory matches this regexp.
`acpe-list' resets it.")

(defun acpe--list-directory (id)
  "Return the working directory of list entry ID."
  (if (cl-typep id 'acpe-connection)
      (acpe--working-directory id)
    (plist-get id :workingDirectory)))

(defun acpe--list-directory-name (dir)
  "Return the name DIR is shown with.
A remote DIR is marked with a leading italic @ as `mode-line-remote'
does, with DIR as its help echo."
  (let ((name (file-name-nondirectory (directory-file-name dir))))
    (if (file-remote-p dir)
        (propertize (concat (propertize "@" 'font-lock-face 'italic) name)
                    'help-echo (concat "Directory is remote: " dir))
      name)))

(defun acpe--list-since (time &optional suffix)
  "Return the time since TIME followed by SUFFIX, or \"\" if TIME is nil.
Only the largest unit is shown, the help echo has the rest."
  (if time
      (let ((seconds (float-time (time-since time))))
        (propertize
         (concat (car (split-string
                       (format-seconds "%yy %dd %hh %mm %z%ss" seconds)))
                 suffix)
         'help-echo
         (concat (format-seconds "%Y, %D, %H, %M, %z%S" seconds) suffix)))
    ""))

(defun acpe--list-entries ()
  "Return `tabulated-list-entries' for all live connections.
With `acpe-list--show-inactive', also include sessions without one.
With `acpe-list--directory-regexp', only those in a matching directory.
The ID of an entry is either a connection or a session store record."
  (cl-flet ((shown-p (id)
              (or (not acpe-list--directory-regexp)
                  (when-let* ((dir (acpe--list-directory id)))
                    (string-match-p acpe-list--directory-regexp
                                    (directory-file-name dir))))))
    (append
     (mapcar
      (lambda (conn)
        (list conn
              (vector
               (acpe--list-status conn)
               (acpe--list-since (acpe--updated conn) " ago")
               (acpe--list-since (acpe--created conn))
               (if-let* ((dir (acpe--working-directory conn)))
                   (acpe--list-directory-name dir)
                 "")
               (acpe--title-propertize
                (or (acpe--title conn) (acpe--last-prompt conn) "")
                (acpe--session-id conn))
               (string-join (map-values (acpe-info conn)) " "))))
      (seq-filter #'shown-p acpe--connections))
     (when acpe-list--show-inactive
       (cl-loop
        with live = (mapcar #'acpe--session-id acpe--connections)
        for record in (take acpe-list-max-entries
                            (seq-filter #'shown-p
                                        (acpe--session-store-read t)))
        for title = (plist-get record :firstPrompt)
        for prompt = (plist-get record :lastPrompt)
        unless (member (plist-get record :sessionId) live)
        collect
        (list record
              (vector
               (propertize "Off" 'font-lock-face 'shadow)
               (acpe--list-since (plist-get record :updatedAt) " ago")
               (acpe--list-since (plist-get record :createdAt))
               (acpe--list-directory-name (plist-get record :workingDirectory))
               (acpe--title-propertize (or title prompt "")
                                       (plist-get record :sessionId))
               (string-join (map-values (plist-get record :info)) " "))))))))

(defun acpe--list-updated (id)
  "Return the last update time of list entry ID, or 0 if unknown."
  (or (if (cl-typep id 'acpe-connection)
          (acpe--updated id)
        (plist-get id :updatedAt))
      0))

(defun acpe--list-updated-less-p (a b)
  "Return non-nil if entry A was updated more recently than entry B."
  (time-less-p (acpe--list-updated (car b)) (acpe--list-updated (car a))))

(defun acpe--list-created (id)
  "Return the creation time of list entry ID, or 0 if unknown."
  (or (if (cl-typep id 'acpe-connection)
          (acpe--created id)
        (plist-get id :createdAt))
      0))

(defun acpe--list-created-less-p (a b)
  "Return non-nil if entry A was created more recently than entry B."
  (time-less-p (acpe--list-created (car b)) (acpe--list-created (car a))))

(defvar-keymap acpe-list-mode-map
  :doc "Keymap for `acpe-list-mode'."
  :parent tabulated-list-mode-map
  "RET"     #'acpe-list-visit-buffer
  "C-c C-c" #'acpe-list-accept
  "C-c C-k" #'acpe-list-cancel
  "C-c r"   #'acpe-list-rename
  "d"       #'acpe-list-kill
  "s"       #'acpe-list-filter-directory
  "<remap> <revert-buffer>" #'acpe-list-revert)

(define-derived-mode acpe-list-mode tabulated-list-mode "Acpe Menu"
  "Major mode listing acpe sessions.
\\{acpe-list-mode-map}"
  (setq tabulated-list-format
        [("Status"    6 t)
         ("Updated"   9 acpe--list-updated-less-p)
         ("Age"       5 acpe--list-created-less-p)
         ("Directory" 20 t)
         ("Title"     50 t)
         ("Info"      0 t)])
  (setq tabulated-list-entries #'acpe--list-entries)
  (setq tabulated-list-sort-key '("Updated"))
  (setq-local quit-window-kill-buffer t)
  (setq tabulated-list-printer #'acpe--list-print-entry)
  (setq-local next-error-function #'acpe--list-next-error
              overlay-arrow-position (make-marker))
  (add-hook 'tabulated-list-revert-hook #'acpe--list-unset-arrow nil t)
  (tabulated-list-init-header))

(defvar-local acpe--list-next-error-last nil
  "Session last visited by `acpe--list-next-error'.
Its row is marked by `overlay-arrow-position'.  `acpe-list' resets it.")

(defun acpe--list-print-entry (id cols)
  "Print entry ID with COLS, for `tabulated-list-printer'.
Put the overlay arrow on the session last visited by `next-error'."
  (when (eq id acpe--list-next-error-last)
    (set-marker overlay-arrow-position (point)))
  (tabulated-list-print-entry id cols))

(defun acpe--list-unset-arrow ()
  "Remove the overlay arrow, for `tabulated-list-revert-hook'.
`acpe--list-print-entry' puts it back."
  (set-marker overlay-arrow-position nil))

(defun acpe--list-next-error (n &optional reset)
  "Move to the Nth next live session and display it.
For `next-error-function'.  Start from point when the list is in the
selected window, else from the overlay arrow, wrapping around.  With
RESET or without an arrow, start from the top."
  (when reset
    (setq acpe--list-next-error-last nil))
  (revert-buffer)
  (let* ((rows (save-excursion
                 (goto-char (point-min))
                 (cl-loop for id = (tabulated-list-get-id)
                          until (eobp)
                          when (cl-typep id 'acpe-connection)
                          collect (point)
                          do (forward-line 1))))
         (selected (eq (window-buffer) (current-buffer)))
         (here (cond (reset nil)
                     (selected (line-beginning-position))
                     (t (marker-position overlay-arrow-position))))
         (before (if here (cl-count-if (lambda (pos) (< pos here)) rows) 0)))
    (unless rows
      (user-error "No live acpe session"))
    (goto-char (nth (mod (+ before n (if (and (> n 0) (not (memq here rows)))
                                         -1 0))
                         (length rows))
                    rows))
    (setq acpe--list-next-error-last (tabulated-list-get-id))
    (set-marker overlay-arrow-position (point))
    (when-let* ((window (get-buffer-window)))
      (set-window-point window (point)))
    (pop-to-buffer (acpe--output-buffer acpe--list-next-error-last)
                   (if selected
                       '(nil (inhibit-same-window . t))
                     '((display-buffer-reuse-window
                        display-buffer-same-window))))))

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

(defun acpe-list-kill ()
  "Kill the session at point and its buffers.
That is its prompt buffer and its diff and plan buffers.  Killing the
prompt buffer shuts down the session, it can be reopened from the list
of stored sessions."
  (interactive)
  (let ((conn (tabulated-list-get-id)))
    (unless (cl-typep conn 'acpe-connection)
      (user-error "No live session at point"))
    (dolist (buffer (buffer-list))
      (when (eq (buffer-local-value 'acpe--connection buffer) conn)
        (kill-buffer buffer)))
    (revert-buffer)))

(defvar acpe-list--directory-history nil
  "Minibuffer history of `acpe-list-filter-directory'.")

(defun acpe-list-filter-directory (regexp)
  "Only list sessions whose working directory matches REGEXP.
An empty REGEXP lists sessions in all directories again."
  (interactive
   (list (read-regexp "List sessions in directories matching (empty for all)"
                      nil 'acpe-list--directory-history)))
  (setq acpe-list--directory-regexp (unless (string-empty-p regexp) regexp)
        mode-line-process (and acpe-list--directory-regexp
                               (format " [%s]" acpe-list--directory-regexp)))
  (revert-buffer))

(defun acpe--list-show-listed ()
  "Update the session list with the sessions agents have listed.
Point and the windows showing it stay at the same sessions.  Do nothing
if the list is gone or only shows live sessions."
  (when-let* ((buffer (get-buffer "*acpe list*"))
              ((buffer-local-value 'acpe-list--show-inactive buffer)))
    (with-current-buffer buffer
      (cl-labels
          ((session ()
             ;; The record of a session may have changed
             (let ((id (tabulated-list-get-id)))
               (if (cl-typep id 'acpe-connection)
                   id
                 (plist-get id :sessionId))))
           (place (point)
             (save-excursion
               (goto-char point)
               (list (session) (line-number-at-pos) (current-column))))
           (find (place)
             (pcase-let ((`(,session ,line ,column) place))
               (save-excursion
                 (goto-char (point-min))
                 (while (not (or (eobp) (equal (session) session)))
                   (forward-line 1))
                 ;; It can have been pushed off the end of the list
                 (when (eobp)
                   (goto-char (point-min))
                   (forward-line (1- line)))
                 (move-to-column column)
                 (point)))))
        (let ((here (place (point)))
              (windows (mapcar (lambda (window)
                                 (list window
                                       (place (window-point window))
                                       (and (> (window-start window) (point-min))
                                            (place (window-start window)))))
                               (get-buffer-window-list buffer nil t))))
          (revert-buffer)
          (goto-char (find here))
          (pcase-dolist (`(,window ,point ,start) windows)
            (set-window-point window (find point))
            (set-window-start window (if start (find start) (point-min)) t)))))))

(defun acpe--list-ask ()
  "Ask agents for sessions if the list shows more than live ones."
  (when acpe-list--show-inactive
    (acpe--listed-sessions-update acpe-list-max-entries
                                  #'acpe--list-show-listed)))

(defun acpe-list-revert ()
  "Update the list of sessions.
If it shows sessions without a live connection, also ask agents which
sessions they have.  Those show up as the agents answer."
  (interactive nil acpe-list-mode)
  (revert-buffer)
  (acpe--list-ask))

;;;###autoload
(defun acpe-list (&optional show-inactive other-window-p)
  "Display a list of all active acpe sessions.
With prefix argument SHOW-INACTIVE, also list sessions without a live
connection, across all directories.  Those are stored ones, and ones
that agents have from other clients, which show up as the agents answer.
OTHER-WINDOW-P says to use another window."
  (interactive "P")
  (with-current-buffer (get-buffer-create "*acpe list*")
    (unless (derived-mode-p 'acpe-list-mode)
      (acpe-list-mode))
    (setq acpe-list--show-inactive show-inactive
          acpe--list-next-error-last nil
          acpe-list--directory-regexp nil
          mode-line-process nil)
    (revert-buffer)
    (setq next-error-last-buffer (current-buffer))
    (if other-window-p
        (pop-to-buffer (current-buffer) t)
      (switch-to-buffer (current-buffer)))
    (acpe--list-ask)))

(declare-function evil-make-overriding-map "ext:evil-core")

(with-eval-after-load 'evil
  (evil-make-overriding-map acpe-list-mode-map))

(provide 'acpe-list)

;;; acpe-list.el ends here
