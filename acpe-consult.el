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
;; visits the session of the hit, loading it if needed.  There is one
;; hit per session, its first, grouped by session title, the most
;; recently used first.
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
(declare-function consult--async-highlight "ext:consult")
(declare-function consult--command-split "ext:consult")
(declare-function consult--join-regexps "ext:consult")

(defun acpe-consult--ripgrep-builder (input)
  "Return the rg command line finding INPUT in transcript text.
As in `consult-ripgrep', INPUT is regexps, optionally followed by
\" -- \" and rg flags, and the value is a pair of the command line and
a function highlighting the regexps."
  (pcase-let* ((`(,arg . ,flags) (consult--command-split input))
               (ignore-case
                (and (not (or (member "-s" flags)
                              (member "--case-sensitive" flags)))
                     (or (member "-i" flags) (member "--ignore-case" flags)
                         (let (case-fold-search)
                           (not (string-match-p "[[:upper:]]" arg))))))
               (`(,regexps . ,highlight)
                (consult--compile-regexp arg 'extended ignore-case))
               (char "(?:[^\"\\\\]|\\\\.)"))
    (when regexps
      (cons `("rg" ,(if ignore-case "--ignore-case" "--case-sensitive")
              ;; One hit per session, its first
              "--max-count=1"
              "--no-heading" "--line-number" "--only-matching"
              "--replace" "$1" "--glob" "*.jsonl" "--glob" "!**/subagents/**"
              ,@flags
              ;; Lines of messages start with parentUuid, unlike what
              ;; Claude Code sends to the API.  Only match in the text
              ;; of prompts and replies, not of tool results, and print
              ;; the match with some context.
              ,(concat "^\\{\"parentUuid\".*?"
                       "\"role\":\"(?:user|assistant)\",\"content\":"
                       "(?:\\[\\{\"type\":\"text\",\"text\":)?\""
                       char "*?(" char "{0,60}(?:"
                       (consult--join-regexps regexps 'extended)
                       ")" char "{0,60})")
              ,(expand-file-name acpe-consult-transcript-directory))
            highlight))))

(defun acpe-consult--unescape (text)
  "Return JSON string TEXT unescaped, with line breaks and tabs as spaces."
  (replace-regexp-in-string
   "\\\\\\(u[[:xdigit:]]\\{4\\}\\|.\\)"
   (lambda (escape)
     (pcase (aref escape 1)
       ((or ?n ?r ?t) " ")
       (?u (string (string-to-number (substring escape 2) 16)))
       (char (string char))))
   text t t))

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
                 (acpe-consult--unescape text)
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
arrive, they are merged into those so far, which they replace."
  (lambda (sink)
    (let (candidates)
      (lambda (action)
        (pcase action
          ('flush
           (setq candidates nil)
           (funcall sink action))
          ((pred consp)
           ;; Both stable, so hits in a session stay in transcript order
           (setq candidates
                 (cl-merge 'list candidates
                           (sort action #'acpe-consult--newer-p)
                           #'acpe-consult--newer-p))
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
                 (cons (or (car (split-string (if (stringp title) title "")
                                              "\n" t))
                           (plist-get record :sessionId))
                       (or (plist-get record :updatedAt) 0))
                 sessions)))
    (dolist (conn acpe--connections)
      (when-let* ((id (acpe--session-id conn))
                  (title (or (acpe--title conn) (acpe--last-prompt conn))))
        (puthash id (cons (or (car (split-string title "\n" t)) id)
                          (if-let* ((updated (acpe--updated conn)))
                              (float-time updated)
                            (cdr (gethash id sessions '(nil . 0)))))
                 sessions)))
    sessions))

;;;###autoload
(defun acpe-consult-ripgrep ()
  "Visit an acpe session, live or stored, found by its transcript.
Search the text of prompts and replies in
`acpe-consult-transcript-directory' with rg as you type.  There is
one hit per session, the most recently used first.  The input is as
for `consult-ripgrep', regexps optionally followed by \" -- \" and rg
flags, such as \"-m 5\" for more hits per session."
  (interactive)
  (require 'consult)
  (let ((candidate
         (consult--read
          (consult--process-collection #'acpe-consult--ripgrep-builder
            :transform (consult--async-pipeline
                        (acpe-consult--ripgrep-format (acpe-consult--sessions))
                        ;; Before sorting, which passes on all hits
                        ;; so far each time
                        (consult--async-highlight
                         #'acpe-consult--ripgrep-builder)
                        (acpe-consult--sort)))
          :prompt "Transcripts: "
          :lookup #'consult--lookup-member
          :require-match t
          :group #'consult--prefix-group
          :sort nil)))
    (acpe--session-visit (get-text-property 0 'acpe-consult-id candidate))))

(provide 'acpe-consult)

;;; acpe-consult.el ends here
