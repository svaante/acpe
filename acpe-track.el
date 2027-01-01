;;; acpe-track.el --- Follow the agent's directory and pull requests -*- lexical-binding: t -*-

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

;; Functions for `acpe-tool-call-functions' that pick things out of
;; the agent's tool calls:
;;
;;   * `acpe-dirtrack' makes the prompt buffer's `default-directory'
;;     follow the agent, like shell.el's dirtrack, so `shell',
;;     `find-file' and `vc-dir' start where the agent is working, such
;;     as a worktree.  `acpe-dirtrack-functions' decides which
;;     directories to follow.  It leaves remote sessions alone.
;;   * `acpe-prtrack' keeps the pull requests the agent creates, checks
;;     out or pushes to as buttons in the mode line.

;;; Code:

(require 'acpe)

(defcustom acpe-dirtrack-functions
  (list #'acpe--dirtrack-same-repository)
  "Functions deciding whether `acpe-dirtrack' should follow a directory.
Each function is called with the connection and the absolute directory
name, which ends in a slash.  The directory is followed only if all
functions return non-nil."
  :type 'hook
  :group 'acpe)

(defun acpe--dirtrack-command (command)
  "Return the absolute directory of the first `cd' in COMMAND, or nil.
The first `cd' is where the work happens; later ones are usually the
agent changing back."
  (when (and (stringp command)
             (string-match
              (rx (or bos (any ";&|\n"))
                  (* space)
                  (* (+ (any alnum "_")) "=" (* (not space)) (+ space))
                  "cd" (+ space)
                  (or (seq ?\" (group (+ (not ?\"))) ?\")
                      (seq ?' (group (+ (not ?'))) ?')
                      (group (+ (not (any space ";&|()")))))
                  (* space) (or (any ";&|\n") eos))
              command))
    (let ((dir (or (match-string 1 command)
                   (match-string 2 command)
                   (match-string 3 command))))
      (when (file-name-absolute-p dir)
        dir))))

;; Like shell.el, try to figure out where the f the agent went
;;;###autoload
(defun acpe-dirtrack (conn data)
  "Make CONN's prompt buffer `default-directory' follow the agent.
The directory is taken from the first of tool call DATA's locations,
or else from the first `cd' in its command, so commands like `shell',
`find-file' and `vc-dir' start where the agent is doing its work, such
as a worktree.  Sessions on remote hosts are not followed, as checking
directories through TRAMP blocks Emacs for each tool call.
For `acpe-tool-call-functions'."
  (when-let* (((not (file-remote-p (acpe--working-directory conn))))
              (buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when-let* ((dir
                   (if-let* ((path (plist-get (car (append (plist-get data :locations) nil))
                                              :path))
                             (path (acpe--file-name conn path)))
                       (if (file-directory-p path)
                           path
                         (file-name-directory path))
                     (when-let* ((dir (acpe--dirtrack-command
                                       (plist-get (plist-get data :rawInput)
                                                  :command))))
                       (acpe--file-name conn dir))))
                  (dir (file-name-as-directory (expand-file-name dir)))
                  ((not (equal dir default-directory)))
                  ((file-directory-p dir))
                  ((run-hook-with-args-until-failure 'acpe-dirtrack-functions
                                                     conn dir)))
        (setq default-directory dir)))))

(defun acpe--dirtrack-same-repository (conn dir)
  "Return non-nil if DIR is inside CONN's working directory or repository.
DIR is in the repository if it shares its git common directory with
the working directory, as worktrees of the same repository do."
  (cl-labels ((common-dir (dir)
                (let ((default-directory dir))
                  (with-temp-buffer
                    (when (eql (ignore-errors
                                 (process-file "git" nil t nil
                                               "rev-parse" "--git-common-dir"))
                               0)
                      (let ((common (string-trim (buffer-string))))
                        (file-name-as-directory
                         ;; An absolute name is local to the host of DIR
                         (if (file-name-absolute-p common)
                             (concat (file-remote-p dir) common)
                           (expand-file-name common dir)))))))))
    (let ((working-dir (acpe--working-directory conn)))
      (or (file-in-directory-p dir working-dir)
          (when-let* ((common (common-dir working-dir)))
            (equal common (common-dir dir)))))))

;;;###autoload
(defun acpe-prtrack (conn data)
  "Store the pull request a tool call DATA links to in CONN's info.
Look for a pull or merge request URL in the output of commands that
create, check out, view or push to one, and add a button browsing it
to the :prs string in `acpe-info', most recent first.
For `acpe-tool-call-functions'."
  (when-let* ((command (plist-get (plist-get data :rawInput) :command))
              ((stringp command))
              ((string-match-p
                (rx (or (seq "gh" (+ space) "pr" (+ space)
                             (or "create" "checkout" "view"))
                        (seq "glab" (+ space) "mr" (+ space)
                             (or "create" "checkout" "view"))
                        (seq "git" (+ space) "push"))
                    word-end)
                command))
              (output (plist-get data :rawOutput))
              (output (format "%s" output))
              ((string-match
                (rx "https://" (+ (not (any space "/"))) "/"
                    (+ (not space))
                    (or "/pull/" "/-/merge_requests/")
                    (group (+ digit)) word-end)
                output)))
    (let* ((url (match-string 0 output))
           ;; Unlike `buttonize', text buttons print readably, so they
           ;; survive the session store.
           (button (make-text-button (concat "#" (match-string 1 output)) nil
                                     'action #'browse-url
                                     'button-data url
                                     'help-echo url)))
      (setf (plist-get (acpe-info conn) :prs)
            (string-join (cons button
                               (delete button
                                       (split-string
                                        (or (plist-get (acpe-info conn) :prs) ""))))
                         " "))
      (acpe--prompt-update-mode-line conn))))

(provide 'acpe-track)
;;; acpe-track.el ends here
