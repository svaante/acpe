;;; acpe-consult.el --- Find acpe sessions with Consult  -*- lexical-binding: t -*-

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

;; M-x acpe-consult-ripgrep searches the transcripts of acpe sessions,
;; live or stored, with rg as you type, like `consult-ripgrep', and
;; visits the session of the hit, loading it if needed.  Hits are
;; grouped by session title, the most recently used first.
;;
;; Transcripts are those Claude Code writes, one JSON object per line,
;; in files named after their session ID.  Only the text of prompts and
;; replies is searched.

;;; Code:

(require 'acpe)

(defcustom acpe-consult-transcript-directory "~/.claude/projects/"
  "Directory of agent transcripts searched by `acpe-consult-ripgrep'."
  :type 'directory
  :group 'acpe)

(declare-function consult--read "ext:consult")
(declare-function consult--process-collection "ext:consult")
(declare-function consult--async-transform "ext:consult")
(declare-function consult--lookup-member "ext:consult")
(declare-function consult--prefix-group "ext:consult")
(declare-function consult--compile-regexp "ext:consult")
(declare-function consult--async-pipeline "ext:consult")

(defun acpe-consult--ripgrep-builder (input)
  "Return the rg command line finding INPUT in transcript text."
  (unless (string-blank-p input)
    (list "rg" "--smart-case" "--no-heading" "--line-number"
          "--only-matching" "--replace" "$1"
          "--glob" "*.jsonl" "--glob" "!**/subagents/**"
          ;; Lines of messages start with parentUuid, unlike what Claude
          ;; Code sends to the API.  Only match in their "text" strings,
          ;; and print INPUT with some context.
          (concat "^\\{\"parentUuid\".*?\"text\":\"(?:[^\"\\\\]|\\\\.)*?"
                  "((?:[^\"\\\\]|\\\\.){0,60}" input
                  "(?:[^\"\\\\]|\\\\.){0,60})")
          (expand-file-name acpe-consult-transcript-directory))))

(defun acpe-consult--highlight (input)
  "Return a function highlighting INPUT in candidates, ignoring case as rg."
  (consult--compile-regexp input 'emacs
                           (let (case-fold-search)
                             (not (string-match-p "[[:upper:]]" input)))))

(defun acpe-consult--ripgrep-format (sessions)
  "Return an async transform of rg output lines to candidates.
SESSIONS maps session IDs to their title and last update; other
sessions are dropped."
  (consult--async-transform
   (lambda (lines)
     (cl-loop
      for line in lines
      when (string-match "\\`\\(.*?\\.jsonl\\):\\([0-9]+\\):" line)
      for id = (file-name-base (match-string 1 line))
      for session = (gethash id sessions)
      when session
      collect
      (let ((text (substring line (match-end 0))))
        (propertize
         ;; The title is a prefix, as file names in `consult-grep',
         ;; so it can be matched and is hidden in its group
         (concat (car session) ":"
                 (string-replace
                  "\\\"" "\""
                  (replace-regexp-in-string "\\\\[nt]" " " text))
                 (propertize (concat " " id ":" (match-string 2 line))
                             'invisible t))
         'acpe-consult-id id
         'consult--prefix-group (car session)
         'acpe-consult-updated (cdr session)))))))

(defun acpe-consult--newer-p (a b)
  "Return non-nil if candidate A is from a later session than B.
Sessions updated at the same time are ordered by ID, to keep them
apart."
  (let ((updated-a (get-text-property 0 'acpe-consult-updated a))
        (updated-b (get-text-property 0 'acpe-consult-updated b)))
    (or (> updated-a updated-b)
        (and (= updated-a updated-b)
             (string< (get-text-property 0 'acpe-consult-id a)
                      (get-text-property 0 'acpe-consult-id b))))))

(defun acpe-consult--sort ()
  "Return an async function sorting candidates by session, latest first.
rg prints hits in no particular order across files, so each time some
arrive, all so far are sorted again and replace the previous ones."
  (lambda (sink)
    (let (candidates)
      (lambda (action)
        (pcase action
          ('flush
           (setq candidates nil)
           (funcall sink action))
          ((pred consp)
           ;; Stable, so hits in a session stay in transcript order
           (setq candidates
                 (sort (append candidates action) #'acpe-consult--newer-p))
           (funcall sink 'flush)
           (funcall sink (copy-sequence candidates)))
          (_ (funcall sink action)))))))

(defun acpe-consult--sessions ()
  "Return a hash table of session IDs to their title and last update."
  (let ((sessions (make-hash-table :test #'equal)))
    (dolist (record (acpe--session-store-read t))
      (let ((title (or (plist-get record :firstPrompt)
                       (plist-get record :lastPrompt))))
        (puthash (plist-get record :sessionId)
                 (cons (car (split-string (if (stringp title) title
                                            (plist-get record :sessionId))
                                          "\n"))
                       (or (plist-get record :updatedAt) 0))
                 sessions)))
    (dolist (conn acpe--connections)
      (when-let* ((id (acpe--session-id conn))
                  (title (or (acpe--title conn) (acpe--last-prompt conn))))
        (puthash id (cons (car (split-string title "\n"))
                          (if-let* ((updated (acpe--updated conn)))
                              (float-time updated)
                            (cdr (gethash id sessions '(nil . 0)))))
                 sessions)))
    sessions))

;;;###autoload
(defun acpe-consult-ripgrep ()
  "Visit an acpe session, live or stored, found by its transcript.
Search the text of prompts and replies in
`acpe-consult-transcript-directory' with rg as you type.  Hits are
grouped by session, the most recently used first."
  (interactive)
  (require 'consult)
  (let ((candidate
         (consult--read
          (consult--process-collection #'acpe-consult--ripgrep-builder
            :transform (consult--async-pipeline
                        (acpe-consult--ripgrep-format (acpe-consult--sessions))
                        (acpe-consult--sort))
            :highlight #'acpe-consult--highlight)
          :prompt "Transcripts: "
          :lookup #'consult--lookup-member
          :require-match t
          :category 'acpe-session
          :group #'consult--prefix-group
          :sort nil)))
    (acpe--session-visit (get-text-property 0 'acpe-consult-id candidate))))

(provide 'acpe-consult)

;;; acpe-consult.el ends here
